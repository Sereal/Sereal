/*
 * sereal._csereal: native Sereal decoder for the Python port.
 *
 * The pure Python decoder in sereal/decoder.py is the behavioural
 * specification. This module mirrors it value for value and, where
 * practical, error message for error message; when the two disagree, fix
 * this file. SrlDecoder calls decode() with itself as the first argument,
 * and its options are read afresh from that object on every call, so
 * changing an attribute or a settings entry behaves the same in both
 * implementations.
 *
 * Rare and policy-heavy constructs (regexp flags, v-string spelling,
 * object factories) call back into helpers that decoder.py registers with
 * setup(), so their rules live in one place.
 *
 * Nesting is bounded by SRL_MAX_RECURSION_DEPTH, the same limit the pure
 * Python decoder enforces, so recursion here never goes deeper than a few
 * hundred C frames.
 */
#define PY_SSIZE_T_CLEAN
#include <Python.h>
#include <stdint.h>
#include <string.h>
#include <limits.h>

/* Bundled codecs: csnappy from Python/shared/snappy and miniz from
 * Python/shared/miniz, both copied from Perl/shared. zstd comes from the
 * system library when setup.py finds one. */
#include "csnappy.h"
#include "miniz.h"
#ifdef SRL_HAVE_ZSTD
#include <zstd.h>
#endif
#include "srl_siphash.h"

#define SRL_MAX_RECURSION_DEPTH 200

#define SRL_MAGIC_V1 0x6c72733dU        /* "=srl" read little-endian */
#define SRL_MAGIC_V3 0x6c72f33dU        /* "=\xF3rl" read little-endian */

#define SRL_ENCODING_RAW                0
#define SRL_ENCODING_SNAPPY             1
#define SRL_ENCODING_SNAPPY_INCREMENTAL 2
#define SRL_ENCODING_ZLIB               3
#define SRL_ENCODING_ZSTD               4

#define SRL_TRACK_BIT               0x80
#define SRL_TYPE_POS_0              0
#define SRL_TYPE_NEG_16             16
#define SRL_TYPE_VARINT             32
#define SRL_TYPE_ZIGZAG             33
#define SRL_TYPE_FLOAT              34
#define SRL_TYPE_DOUBLE             35
#define SRL_TYPE_LONG_DOUBLE        36
#define SRL_TYPE_UNDEF              37
#define SRL_TYPE_BINARY             38
#define SRL_TYPE_STR_UTF8           39
#define SRL_TYPE_REFN               40
#define SRL_TYPE_REFP               41
#define SRL_TYPE_HASH               42
#define SRL_TYPE_ARRAY              43
#define SRL_TYPE_OBJECT             44
#define SRL_TYPE_OBJECTV            45
#define SRL_TYPE_ALIAS              46
#define SRL_TYPE_COPY               47
#define SRL_TYPE_WEAKEN             48
#define SRL_TYPE_REGEXP             49
#define SRL_TYPE_OBJECT_FREEZE      50
#define SRL_TYPE_OBJECTV_FREEZE     51
#define SRL_TYPE_NO                 52
#define SRL_TYPE_YES                53
#define SRL_TYPE_FLOAT_128          56
#define SRL_TYPE_CANONICAL_UNDEF    57
#define SRL_TYPE_FALSE              58
#define SRL_TYPE_TRUE               59
#define SRL_TYPE_NEG_VARINT         60
#define SRL_TYPE_EXTEND             62
#define SRL_TYPE_PAD                63
#define SRL_TYPE_ARRAYREF_0         64
#define SRL_TYPE_HASHREF_0          80
#define SRL_TYPE_SHORT_BINARY_0     96

#define SRL_EXT_DECLARE             1
#define SRL_EXT_VSTRING_BINARY      38
#define SRL_EXT_VSTRING_UTF8        39
#define SRL_EXT_UNDEF_DEADLY        255

/* Objects registered by decoder.py through setup(). */
static PyObject *SrlError;
static PyObject *Fallback;
static PyObject *PerlObjectType;
static PyObject *PerlReferenceType;
static PyObject *Float128Type;
static PyObject *build_regexp;
static PyObject *build_vstring;
static PyObject *default_object_factory;

static PyObject *s_settings, *s_header, *s_object_factory,
    *s_preserve_regexps, *s_preserve_references, *s_checksum_policy,
    *s_checksum_key, *s_require_checksum, *s_bin_mode_classic,
    *s_max_uncompressed_size, *s_version, *s_type, *s_class, *s_object,
    *s_classname, *s_data, *s_frozen, *s_scalar, *s_value, *s_name;

/* ------------------------------------------------------------------ */
/* Offset table: maps a tracked offset to a strong reference.          */

#define TT_EMPTY UINT64_MAX

typedef struct {
    uint64_t key;
    PyObject *val;
} tt_entry;

typedef struct {
    tt_entry *ents;
    size_t mask;
    size_t count;
} tt_table;

static size_t
tt_slot(uint64_t key, size_t mask)
{
    return (size_t)((key * UINT64_C(0x9E3779B97F4A7C15)) >> 17) & mask;
}

static void
tt_clear(tt_table *t)
{
    size_t i;
    if (!t->ents)
        return;
    for (i = 0; i <= t->mask; i++) {
        if (t->ents[i].key != TT_EMPTY)
            Py_DECREF(t->ents[i].val);
    }
    PyMem_Free(t->ents);
    t->ents = NULL;
    t->mask = 0;
    t->count = 0;
}

static int
tt_grow(tt_table *t)
{
    size_t old_size = t->ents ? t->mask + 1 : 0;
    size_t new_size = old_size ? old_size * 2 : 64;
    tt_entry *old = t->ents, *ents;
    size_t i;

    if (new_size > PY_SSIZE_T_MAX / sizeof(tt_entry)) {
        PyErr_NoMemory();
        return -1;
    }
    ents = PyMem_Malloc(new_size * sizeof(tt_entry));
    if (!ents) {
        PyErr_NoMemory();
        return -1;
    }
    for (i = 0; i < new_size; i++)
        ents[i].key = TT_EMPTY;
    t->ents = ents;
    t->mask = new_size - 1;
    for (i = 0; i < old_size; i++) {
        if (old[i].key != TT_EMPTY) {
            size_t j = tt_slot(old[i].key, t->mask);
            while (ents[j].key != TT_EMPTY)
                j = (j + 1) & t->mask;
            ents[j] = old[i];
        }
    }
    PyMem_Free(old);
    return 0;
}

static PyObject *
tt_get(const tt_table *t, uint64_t key)
{
    size_t j;
    if (!t->ents || key == TT_EMPTY)
        return NULL;
    j = tt_slot(key, t->mask);
    while (t->ents[j].key != TT_EMPTY) {
        if (t->ents[j].key == key)
            return t->ents[j].val;
        j = (j + 1) & t->mask;
    }
    return NULL;
}

/* Stores a new strong reference to val, replacing any earlier value. */
static int
tt_set(tt_table *t, uint64_t key, PyObject *val)
{
    size_t j;
    if (!t->ents || (t->count + 1) * 2 > t->mask + 1) {
        if (tt_grow(t) < 0)
            return -1;
    }
    j = tt_slot(key, t->mask);
    while (t->ents[j].key != TT_EMPTY) {
        if (t->ents[j].key == key) {
            PyObject *old = t->ents[j].val;
            Py_INCREF(val);
            t->ents[j].val = val;
            Py_DECREF(old);
            return 0;
        }
        j = (j + 1) & t->mask;
    }
    Py_INCREF(val);
    t->ents[j].key = key;
    t->ents[j].val = val;
    t->count++;
    return 0;
}

/* ------------------------------------------------------------------ */
/* Decoder state                                                        */

enum { FACTORY_DEFAULT, FACTORY_PERL_OBJECT, FACTORY_CALLABLE };

/* checksum.parse_policy normalizes every accepted spelling to one of
 * these names; POLICY_OTHER covers a value assigned after construction. */
enum { POLICY_OTHER, POLICY_DIE, POLICY_VERIFY_IF_AVAILABLE, POLICY_IGNORE,
       POLICY_IGNORE_WARN, POLICY_REQUIRE_V1, POLICY_REQUIRE_V2,
       POLICY_REQUIRE_V3 };

typedef struct {
    /* the buffer being read: the document, a decompressed body or the
     * header suffix */
    const unsigned char *start;
    const unsigned char *pos;
    const unsigned char *end;
    Py_ssize_t offset_base;
    Py_ssize_t value_start;
    int version;
    int doc_type;
    int is_protected;
    int depth;

    /* options read from the SrlDecoder instance */
    int bin_mode_classic;
    PyObject *max_uncompressed;     /* owned */
    int factory_mode;
    PyObject *object_factory;       /* borrowed */
    int preserve_regexps;
    int preserve_references;
    int policy;
    PyObject *policy_name;          /* owned */
    Py_buffer key;                  /* key.buf is NULL without a key */

    tt_table tracked;
    tt_table blessed;
    tt_table scalar_refs;
} srl_dec;

static PyObject *decode_bytes(srl_dec *d, int force_track,
                              PyObject *perl_object, int as_referent);

static void
dec_reset_tables(srl_dec *d)
{
    tt_clear(&d->tracked);
    tt_clear(&d->blessed);
    tt_clear(&d->scalar_refs);
}

/* Raises SrlError with a formatted message and returns NULL. */
static PyObject *
srl_error(const char *fmt, ...)
{
    PyObject *msg, *exc;
    va_list va;
    va_start(va, fmt);
    msg = PyUnicode_FromFormatV(fmt, va);
    va_end(va);
    if (!msg)
        return NULL;
    exc = PyObject_CallFunctionObjArgs(SrlError, msg, NULL);
    Py_DECREF(msg);
    if (exc) {
        PyErr_SetObject(SrlError, exc);
        Py_DECREF(exc);
    }
    return NULL;
}

#define REMAINING(d) ((Py_ssize_t)((d)->end - (d)->pos))
#define TELL(d) ((Py_ssize_t)((d)->pos - (d)->start))

static int
read_u8(srl_dec *d, unsigned int *out)
{
    if (d->pos >= d->end) {
        srl_error("unexpected end of input");
        return -1;
    }
    *out = *d->pos++;
    return 0;
}

static int
read_varint(srl_dec *d, uint64_t *out)
{
    uint64_t result = 0;
    unsigned int shift = 0;
    const unsigned char *p = d->pos;

    for (;;) {
        unsigned int i;
        if (p >= d->end) {
            d->pos = p;
            srl_error("unexpected end of input");
            return -1;
        }
        i = *p++;
        if (shift > 63 || (shift == 63 && i > 0x01)) {
            d->pos = p;
            srl_error("bad varint: varint too large");
            return -1;
        }
        result |= (uint64_t)(i & 0x7f) << shift;
        if (!(i & 0x80))
            break;
        shift += 7;
    }
    d->pos = p;
    *out = result;
    return 0;
}

/* Claims n bytes and returns a pointer to them. */
static const unsigned char *
read_exact(srl_dec *d, uint64_t n)
{
    const unsigned char *p = d->pos;
    if (n > (uint64_t)REMAINING(d)) {
        srl_error("unexpected end of input");
        return NULL;
    }
    d->pos += n;
    return p;
}

static PyObject *
require_version(srl_dec *d, int min_version, const char *name)
{
    if (d->version < min_version)
        return srl_error("%s requires protocol version %d", name, min_version);
    return Py_None;     /* any non-NULL marker */
}

/* Decodes bytes as UTF-8 or ASCII, reporting failures the way
 * SrlDocumentReader.read_str does. */
static PyObject *
decode_text(const unsigned char *p, Py_ssize_t n, int ascii)
{
    PyObject *s = ascii ? PyUnicode_DecodeASCII((const char *)p, n, NULL)
                        : PyUnicode_DecodeUTF8((const char *)p, n, NULL);
    if (!s && PyErr_ExceptionMatches(PyExc_UnicodeDecodeError)) {
        PyObject *type, *value, *tb;
        PyErr_Fetch(&type, &value, &tb);
        PyErr_NormalizeException(&type, &value, &tb);
        srl_error("bad string: invalid %s: %S", ascii ? "ascii" : "utf-8",
                  value ? value : Py_None);
        Py_XDECREF(type);
        Py_XDECREF(value);
        Py_XDECREF(tb);
    }
    return s;
}

static PyObject *
read_str(srl_dec *d, uint64_t n)
{
    const unsigned char *p = read_exact(d, n);
    if (!p)
        return NULL;
    return decode_text(p, (Py_ssize_t)n, 0);
}

static PyObject *
read_bin(srl_dec *d, uint64_t n)
{
    const unsigned char *p = read_exact(d, n);
    if (!p)
        return NULL;
    return PyBytes_FromStringAndSize((const char *)p, (Py_ssize_t)n);
}

static PyObject *
read_binary_payload(srl_dec *d, uint64_t n)
{
    return d->bin_mode_classic ? read_str(d, n) : read_bin(d, n);
}

static uint64_t
load_le64(const unsigned char *p)
{
    return ((uint64_t)p[0]) | ((uint64_t)p[1] << 8) |
           ((uint64_t)p[2] << 16) | ((uint64_t)p[3] << 24) |
           ((uint64_t)p[4] << 32) | ((uint64_t)p[5] << 40) |
           ((uint64_t)p[6] << 48) | ((uint64_t)p[7] << 56);
}

static uint32_t
load_le32(const unsigned char *p)
{
    return ((uint32_t)p[0]) | ((uint32_t)p[1] << 8) |
           ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

/* ------------------------------------------------------------------ */
/* Value decoding                                                       */

static PyObject *
tracked_item(srl_dec *d, uint64_t key)
{
    PyObject *item = tt_get(&d->tracked, key);
    if (!item)
        return srl_error("bad offset: %llu is not a tracked item",
                         (unsigned long long)key);
    Py_INCREF(item);
    return item;
}

static PyObject *
decode_refp(srl_dec *d, int alias)
{
    uint64_t key;
    PyObject *item;
    if (read_varint(d, &key) < 0)
        return NULL;
    item = tt_get(&d->blessed, key);
    if (!item && !alias)
        item = tt_get(&d->scalar_refs, key);
    if (item) {
        Py_INCREF(item);
        return item;
    }
    return tracked_item(d, key);
}

static PyObject *
decode_array(srl_dec *d, uint64_t ln, int tracked, uint64_t track_pos)
{
    PyObject *a;
    uint64_t i;

    /* every element takes at least one byte */
    if (ln > (uint64_t)REMAINING(d))
        return srl_error("bad array: count %llu exceeds remaining input",
                         (unsigned long long)ln);
    if (tracked) {
        /* Elements can refer back to a tracked list before it is full and
         * callbacks may see it, so it grows one element at a time like the
         * pure Python list does. */
        a = PyList_New(0);
        if (!a)
            return NULL;
        if (tt_set(&d->tracked, track_pos, a) < 0)
            goto fail;
        for (i = 0; i < ln; i++) {
            PyObject *item = decode_bytes(d, 0, NULL, 0);
            int rc;
            if (!item)
                goto fail;
            rc = PyList_Append(a, item);
            Py_DECREF(item);
            if (rc < 0)
                goto fail;
        }
        return a;
    }
    /* Nothing else refers to an untracked list until it is returned, and
     * keeping it away from the garbage collector until then means not even
     * gc.get_objects() in a callback can see its empty slots. */
    a = PyList_New((Py_ssize_t)ln);
    if (!a)
        return NULL;
    PyObject_GC_UnTrack(a);
    for (i = 0; i < ln; i++) {
        PyObject *item = decode_bytes(d, 0, NULL, 0);
        if (!item)
            goto fail;
        PyList_SET_ITEM(a, (Py_ssize_t)i, item);
    }
    PyObject_GC_Track(a);
    return a;
fail:
    Py_DECREF(a);
    return NULL;
}

static PyObject *
hash_key_error(PyObject *key)
{
    PyObject *name = PyObject_GetAttr((PyObject *)Py_TYPE(key), s_name);
    if (!name)
        return NULL;
    srl_error("bad hash key: unhashable %S", name);
    Py_DECREF(name);
    return NULL;
}

static PyObject *
decode_hash(srl_dec *d, uint64_t ln, int tracked, uint64_t track_pos)
{
    PyObject *h;
    uint64_t i;

    /* every key and every value takes at least one byte */
    if (ln > (uint64_t)REMAINING(d) / 2)
        return srl_error("bad hash: count %llu exceeds remaining input",
                         (unsigned long long)ln);
    h = PyDict_New();
    if (!h)
        return NULL;
    if (tracked && tt_set(&d->tracked, track_pos, h) < 0)
        goto fail;
    for (i = 0; i < ln; i++) {
        PyObject *key, *value;
        int rc;
        key = decode_bytes(d, 0, NULL, 0);
        if (!key)
            goto fail;
        if (PyObject_Hash(key) == -1) {
            if (PyErr_ExceptionMatches(PyExc_TypeError)) {
                PyErr_Clear();
                hash_key_error(key);
            }
            Py_DECREF(key);
            goto fail;
        }
        value = decode_bytes(d, 0, NULL, 0);
        if (!value) {
            Py_DECREF(key);
            goto fail;
        }
        rc = PyDict_SetItem(h, key, value);
        Py_DECREF(key);
        Py_DECREF(value);
        if (rc < 0)
            goto fail;
    }
    return h;
fail:
    Py_DECREF(h);
    return NULL;
}

static PyObject *
decode_short_binary(srl_dec *d, unsigned int tag)
{
    return read_binary_payload(d, tag & 31);
}

static PyObject *
decode_copy(srl_dec *d)
{
    Py_ssize_t tag_pos = TELL(d) - 1;
    Py_ssize_t copy_pos, curr_pos;
    const unsigned char *end = d->end;
    uint64_t offset;
    unsigned int tag;
    PyObject *result = NULL;

    if (read_varint(d, &offset) < 0)
        return NULL;
    if (offset > (uint64_t)PY_SSIZE_T_MAX / 2)
        copy_pos = tag_pos;     /* far out of range either way */
    else
        copy_pos = (Py_ssize_t)offset + d->offset_base;
    if (copy_pos < d->value_start || copy_pos >= tag_pos)
        return srl_error("bad copy tag: offset %llu is not before the copy tag",
                         (unsigned long long)offset);

    curr_pos = TELL(d);
    d->pos = d->start + copy_pos;
    /* Both the length prefix and the string payload must precede COPY. */
    d->end = d->start + tag_pos;
    tag = *d->pos++ & ~SRL_TRACK_BIT;
    if (tag >= SRL_TYPE_SHORT_BINARY_0) {
        result = decode_short_binary(d, tag);
    }
    else if (tag == SRL_TYPE_BINARY || tag == SRL_TYPE_STR_UTF8) {
        uint64_t n;
        if (read_varint(d, &n) == 0)
            result = tag == SRL_TYPE_BINARY ? read_binary_payload(d, n)
                                            : read_str(d, n);
    }
    else {
        srl_error("bad copy tag: target at offset %llu is not a string",
                  (unsigned long long)offset);
    }
    d->end = end;
    d->pos = d->start + curr_pos;
    return result;
}

static PyObject *
decode_object(srl_dec *d, unsigned int tag, int tracked, uint64_t track_pos,
              int frozen)
{
    PyObject *name, *data, *obj;

    if (tag == SRL_TYPE_OBJECT || tag == SRL_TYPE_OBJECT_FREEZE) {
        name = decode_bytes(d, 1, NULL, 0);
    }
    else {
        uint64_t key;
        if (read_varint(d, &key) < 0)
            return NULL;
        name = tracked_item(d, key);
    }
    if (!name)
        return NULL;

    if (d->factory_mode == FACTORY_PERL_OBJECT) {
        PyObject *args, *kwargs;
        args = PyTuple_Pack(1, name);
        Py_DECREF(name);
        if (!args)
            return NULL;
        kwargs = Py_BuildValue("{O:O}", s_frozen, frozen ? Py_True : Py_False);
        if (!kwargs) {
            Py_DECREF(args);
            return NULL;
        }
        obj = PyObject_Call(PerlObjectType, args, kwargs);
        Py_DECREF(args);
        Py_DECREF(kwargs);
        if (!obj)
            return NULL;
        if (tracked && tt_set(&d->blessed, track_pos, obj) < 0)
            goto fail_obj;
        /* Backreferences to the underlying hash or array denote the
         * blessed object. */
        data = decode_bytes(d, 0, obj, 0);
        if (!data)
            goto fail_obj;
        if (PyObject_SetAttr(obj, s_data, data) < 0) {
            Py_DECREF(data);
            goto fail_obj;
        }
        Py_DECREF(data);
        return obj;
    fail_obj:
        Py_DECREF(obj);
        return NULL;
    }

    data = decode_bytes(d, 0, NULL, 0);
    if (!data) {
        Py_DECREF(name);
        return NULL;
    }
    if (d->factory_mode == FACTORY_DEFAULT) {
        obj = PyDict_New();
        if (obj && (PyDict_SetItem(obj, s_class, name) < 0 ||
                    PyDict_SetItem(obj, s_object, data) < 0))
            Py_CLEAR(obj);
    }
    else {
        PyObject *args = PyTuple_New(0);
        PyObject *kwargs = args ? Py_BuildValue("{O:O,O:O}", s_classname, name,
                                                s_data, data) : NULL;
        obj = kwargs ? PyObject_Call(d->object_factory, args, kwargs) : NULL;
        Py_XDECREF(args);
        Py_XDECREF(kwargs);
    }
    Py_DECREF(name);
    Py_DECREF(data);
    return obj;
}

static PyObject *
decode_zigzag(srl_dec *d)
{
    uint64_t uv;
    if (read_varint(d, &uv) < 0)
        return NULL;
    return PyLong_FromLongLong((long long)((uv >> 1) ^ (0 - (uv & 1))));
}

static PyObject *
decode_extend(srl_dec *d)
{
    unsigned int tag;
    uint64_t n;
    const unsigned char *p;
    PyObject *spelling, *result;

    if (!require_version(d, 6, "EXTEND"))
        return NULL;
    if (read_u8(d, &tag) < 0)
        return NULL;
    if (tag == SRL_EXT_DECLARE)
        return srl_error("bad declaration: only allowed before the v7 body value");
    if (tag == SRL_EXT_UNDEF_DEADLY)
        Py_RETURN_NONE;
    if (tag != SRL_EXT_VSTRING_BINARY && tag != SRL_EXT_VSTRING_UTF8)
        return srl_error("bad EXTEND: unsupported extended tag %u", tag);
    if (read_varint(d, &n) < 0 || !(p = read_exact(d, n)))
        return NULL;
    spelling = decode_text(p, (Py_ssize_t)n, 1);
    if (!spelling)
        return NULL;
    result = PyObject_CallFunctionObjArgs(build_vstring,
            tag == SRL_EXT_VSTRING_UTF8 ? Py_True : Py_False, spelling, NULL);
    Py_DECREF(spelling);
    return result;
}

static PyObject *
decode_regexp(srl_dec *d)
{
    PyObject *pattern, *modifiers, *result;
    unsigned int flag_tag;

    pattern = decode_bytes(d, 0, NULL, 0);
    if (!pattern)
        return NULL;
    if (read_u8(d, &flag_tag) < 0)
        goto fail;
    if (!(PyUnicode_Check(pattern) || PyBytes_Check(pattern)) ||
            flag_tag < SRL_TYPE_SHORT_BINARY_0 || flag_tag >= SRL_TRACK_BIT) {
        srl_error("bad regexp: expected a pattern and short binary modifiers");
        goto fail;
    }
    modifiers = read_bin(d, flag_tag - SRL_TYPE_SHORT_BINARY_0);
    if (!modifiers)
        goto fail;
    result = PyObject_CallFunctionObjArgs(build_regexp, pattern, modifiers,
            d->preserve_regexps ? Py_True : Py_False, NULL);
    Py_DECREF(modifiers);
    Py_DECREF(pattern);
    return result;
fail:
    Py_DECREF(pattern);
    return NULL;
}

static PyObject *
decode_tag(srl_dec *d, unsigned int tag, int tracked, uint64_t track_pos,
           PyObject *perl_object)
{
    uint64_t n;
    const unsigned char *p;

    if (tag < SRL_TYPE_NEG_16)
        return PyLong_FromLong((long)tag);
    if (tag < SRL_TYPE_VARINT)
        return PyLong_FromLong((long)tag - 32);
    if (tag >= SRL_TYPE_SHORT_BINARY_0)
        return decode_short_binary(d, tag);
    if (tag >= SRL_TYPE_HASHREF_0)
        return decode_hash(d, tag & 15, tracked, track_pos);
    if (tag >= SRL_TYPE_ARRAYREF_0)
        return decode_array(d, tag & 15, tracked, track_pos);

    switch (tag) {
    case SRL_TYPE_FLOAT: {
        uint32_t bits;
        float f;
        if (!(p = read_exact(d, 4)))
            return NULL;
        bits = load_le32(p);
        memcpy(&f, &bits, sizeof f);
        return PyFloat_FromDouble((double)f);
    }
    case SRL_TYPE_DOUBLE: {
        uint64_t bits;
        double v;
        if (!(p = read_exact(d, 8)))
            return NULL;
        bits = load_le64(p);
        memcpy(&v, &bits, sizeof v);
        return PyFloat_FromDouble(v);
    }
    case SRL_TYPE_FLOAT_128: {
        PyObject *raw, *result;
        if (!require_version(d, 5, "FLOAT_128"))
            return NULL;
        if (!(raw = read_bin(d, 16)))
            return NULL;
        result = PyObject_CallFunctionObjArgs(Float128Type, raw, NULL);
        Py_DECREF(raw);
        return result;
    }
    case SRL_TYPE_LONG_DOUBLE:
        return srl_error("native LONG_DOUBLE is unsupported");
    case SRL_TYPE_VARINT:
        if (read_varint(d, &n) < 0)
            return NULL;
        return PyLong_FromUnsignedLongLong(n);
    case SRL_TYPE_ZIGZAG:
        return decode_zigzag(d);
    case SRL_TYPE_NEG_VARINT:
        if (!require_version(d, 6, "NEG_VARINT"))
            return NULL;
        if (read_varint(d, &n) < 0)
            return NULL;
        if (n == 0 || n > (UINT64_C(1) << 63))
            return srl_error("bad NEG_VARINT: magnitude out of range");
        if (n == (UINT64_C(1) << 63))
            return PyLong_FromLongLong(INT64_MIN);
        return PyLong_FromLongLong(-(long long)n);
    case SRL_TYPE_EXTEND:
        return decode_extend(d);
    case SRL_TYPE_UNDEF:
        Py_RETURN_NONE;
    case SRL_TYPE_BINARY:
        if (read_varint(d, &n) < 0)
            return NULL;
        return read_binary_payload(d, n);
    case SRL_TYPE_STR_UTF8:
        if (read_varint(d, &n) < 0)
            return NULL;
        return read_str(d, n);
    case SRL_TYPE_REFN:
        return decode_bytes(d, 0, perl_object, 1);
    case SRL_TYPE_REFP:
        return decode_refp(d, 0);
    case SRL_TYPE_HASH:
        if (read_varint(d, &n) < 0)
            return NULL;
        return decode_hash(d, n, tracked, track_pos);
    case SRL_TYPE_ARRAY:
        if (read_varint(d, &n) < 0)
            return NULL;
        return decode_array(d, n, tracked, track_pos);
    case SRL_TYPE_OBJECT:
    case SRL_TYPE_OBJECTV:
        return decode_object(d, tag, tracked, track_pos, 0);
    case SRL_TYPE_ALIAS:
        return decode_refp(d, 1);
    case SRL_TYPE_WEAKEN:
        return decode_bytes(d, 0, NULL, 0);
    case SRL_TYPE_OBJECT_FREEZE:
    case SRL_TYPE_OBJECTV_FREEZE:
        if (!require_version(d, 2, "OBJECT_FREEZE"))
            return NULL;
        return decode_object(d, tag, tracked, track_pos, 1);
    case SRL_TYPE_REGEXP:
        return decode_regexp(d);
    case SRL_TYPE_CANONICAL_UNDEF:
        if (!require_version(d, 3, "CANONICAL_UNDEF"))
            return NULL;
        Py_RETURN_NONE;
    case SRL_TYPE_FALSE:
        Py_RETURN_FALSE;
    case SRL_TYPE_TRUE:
        Py_RETURN_TRUE;
    case SRL_TYPE_NO:
    case SRL_TYPE_YES:
        if (!require_version(d, 5, "NO and YES"))
            return NULL;
        return PyBool_FromLong(tag == SRL_TYPE_YES);
    case SRL_TYPE_COPY:
        return decode_copy(d);
    default:
        return srl_error("bad tag: unsupported tag %u", tag);
    }
}

/* Mirrors SrlDecoder._decode_bytes. */
static PyObject *
decode_bytes(srl_dec *d, int force_track, PyObject *perl_object, int as_referent)
{
    unsigned int tag;
    int tracked = 0, bare_referent;
    uint64_t track_pos = 0;
    PyObject *cell = NULL, *item;

    do {
        if (d->pos >= d->end)
            return srl_error("unexpected end of input");
        tag = *d->pos++;
    } while ((tag & ~SRL_TRACK_BIT) == SRL_TYPE_PAD);

    if ((tag & SRL_TRACK_BIT) || force_track) {
        tag &= ~SRL_TRACK_BIT;
        tracked = 1;
        track_pos = (uint64_t)(TELL(d) - 1 - d->offset_base);
        if (perl_object && tt_set(&d->blessed, track_pos, perl_object) < 0)
            return NULL;
    }

    bare_referent = tag == SRL_TYPE_ARRAY || tag == SRL_TYPE_HASH
                    || tag == SRL_TYPE_REGEXP;
    if (perl_object && as_referent && !bare_referent) {
        if (PyObject_SetAttr(perl_object, s_scalar, Py_True) < 0)
            return NULL;
        perl_object = NULL;
        as_referent = 0;
    }
    if (d->preserve_references && (as_referent || tracked) && !bare_referent) {
        /* A bare array, hash or regexp already maps to a Python reference
         * type. */
        cell = PyObject_CallFunctionObjArgs(PerlReferenceType, NULL);
        if (!cell)
            return NULL;
        if (tracked && tt_set(&d->scalar_refs, track_pos, cell) < 0) {
            Py_DECREF(cell);
            return NULL;
        }
    }

    if (++d->depth > SRL_MAX_RECURSION_DEPTH) {
        Py_XDECREF(cell);
        return srl_error("bad document: nesting deeper than %d",
                         SRL_MAX_RECURSION_DEPTH);
    }
    item = decode_tag(d, tag, tracked, track_pos, perl_object);
    d->depth--;
    if (!item) {
        Py_XDECREF(cell);
        return NULL;
    }

    if (tracked && tt_set(&d->tracked, track_pos, item) < 0)
        goto fail;
    if (cell) {
        if (PyObject_SetAttr(cell, s_value, item) < 0)
            goto fail;
        if (as_referent) {
            Py_DECREF(item);
            return cell;
        }
        Py_DECREF(cell);
    }
    return item;
fail:
    Py_XDECREF(cell);
    Py_DECREF(item);
    return NULL;
}

/* ------------------------------------------------------------------ */
/* Documents                                                            */

static int
read_declaration(srl_dec *d)
{
    uint64_t n, kind;
    unsigned int format_id, storage_size;
    const unsigned char *payload;
    srl_dec sub;

    if (REMAINING(d) < 2)
        return 0;
    if (d->pos[0] != SRL_TYPE_EXTEND || d->pos[1] != SRL_EXT_DECLARE)
        return 0;
    d->pos += 2;
    if (read_varint(d, &n) < 0 || !(payload = read_exact(d, n)))
        return -1;
    sub.start = sub.pos = payload;
    sub.end = payload + n;
    if (read_varint(&sub, &kind) < 0)
        return -1;
    if (kind != 1 || REMAINING(&sub) != 2) {
        srl_error("bad declaration: unsupported kind or descriptor length");
        return -1;
    }
    format_id = sub.pos[0] & 0x7f;
    storage_size = sub.pos[1];
    if (!(format_id == 1 || format_id == 2 || format_id == 3 || format_id == 4
            || format_id == 127) || storage_size == 0) {
        srl_error("bad declaration: invalid native LONG_DOUBLE descriptor");
        return -1;
    }
    return 0;
}

static int
check_payload_end(srl_dec *d)
{
    if (d->is_protected && REMAINING(d)) {
        srl_error("checksummed payload contains trailing bytes");
        return -1;
    }
    return 0;
}

/* ------------------------------------------------------------------ */
/* Compressed bodies                                                    */

static int
check_uncompressed_limit(srl_dec *d, uint64_t size, const char *codec)
{
    PyObject *max = d->max_uncompressed, *size_obj;
    int enabled, over;

    enabled = PyObject_IsTrue(max);
    if (enabled <= 0)
        return enabled;
    size_obj = PyLong_FromUnsignedLongLong(size);
    if (!size_obj)
        return -1;
    over = PyObject_RichCompareBool(size_obj, max, Py_GT);
    Py_DECREF(size_obj);
    if (over < 0)
        return -1;
    if (over) {
        srl_error("bad %s payload: uncompressed size %llu exceeds limit %S",
                  codec, (unsigned long long)size, max);
        return -1;
    }
    return 0;
}

static const unsigned char *
read_compressed_slice(srl_dec *d, uint64_t compressed_len, const char *codec)
{
    if (compressed_len == 0) {
        srl_error("bad %s payload: empty compressed data", codec);
        return NULL;
    }
    if (compressed_len > (uint64_t)REMAINING(d)) {
        srl_error("bad %s payload: compressed size exceeds remaining input", codec);
        return NULL;
    }
    return read_exact(d, compressed_len);
}

/* Output buffer that grows towards a declared size, so a forged size in
 * a small document costs no more memory than the data really expands to. */
typedef struct {
    unsigned char *buf;
    size_t len;
    size_t cap;
} out_buf;

static int
out_grow(out_buf *o, size_t limit, size_t hint)
{
    size_t cap = o->cap ? o->cap * 2 : hint;
    unsigned char *buf;
    if (cap < 4096)
        cap = 4096;
    if (cap > limit)
        cap = limit;
    buf = PyMem_Realloc(o->buf, cap ? cap : 1);
    if (!buf) {
        PyErr_NoMemory();
        return -1;
    }
    o->buf = buf;
    o->cap = cap;
    return 0;
}

#define SIZE_LIMIT ((uint64_t)PY_SSIZE_T_MAX - 1)

/* Mirrors SrlDecoder._decompress_zlib: <uncompressed_len><compressed_len><blob> */
static int
decompress_zlib(srl_dec *d, out_buf *o)
{
    uint64_t uncompressed_len, compressed_len;
    const unsigned char *src;
    mz_stream strm;
    size_t limit;
    int status;

    if (read_varint(d, &uncompressed_len) < 0
            || check_uncompressed_limit(d, uncompressed_len, "zlib") < 0
            || read_varint(d, &compressed_len) < 0
            || !(src = read_compressed_slice(d, compressed_len, "zlib")))
        return -1;
    if (uncompressed_len == 0) {
        srl_error("bad zlib payload: empty uncompressed size");
        return -1;
    }
    if (uncompressed_len > SIZE_LIMIT) {
        srl_error("bad zlib payload: stream length mismatch or trailing data");
        return -1;
    }
    /* One spare byte shows whether the stream holds more than declared. */
    limit = (size_t)uncompressed_len + 1;

    memset(&strm, 0, sizeof strm);
    if (mz_inflateInit(&strm) != MZ_OK) {
        PyErr_NoMemory();
        return -1;
    }
    strm.next_in = src;
    strm.avail_in = (unsigned int)(compressed_len > UINT_MAX ? UINT_MAX : compressed_len);
    for (;;) {
        if (o->len == o->cap) {
            if (o->cap == limit)
                break;
            if (out_grow(o, limit, compressed_len < (1 << 20) ? (size_t)compressed_len * 4 : (1 << 22)) < 0) {
                mz_inflateEnd(&strm);
                return -1;
            }
        }
        strm.next_out = o->buf + o->len;
        strm.avail_out = (unsigned int)(o->cap - o->len > UINT_MAX ? UINT_MAX : o->cap - o->len);
        {
            unsigned int before = strm.avail_out;
            status = mz_inflate(&strm, MZ_SYNC_FLUSH);
            o->len += before - strm.avail_out;
        }
        if (status == MZ_STREAM_END)
            break;
        if (status == MZ_OK)
            continue;
        if (status == MZ_BUF_ERROR && o->len == o->cap)
            continue;
        if (status == MZ_BUF_ERROR)
            break;      /* input exhausted before the end of the stream */
        srl_error("bad zlib payload: Error %d while decompressing data: %s",
                  status, mz_error(status) ? mz_error(status) : "unknown error");
        mz_inflateEnd(&strm);
        return -1;
    }
    mz_inflateEnd(&strm);
    if (status != MZ_STREAM_END || strm.avail_in || compressed_len > UINT_MAX
            || o->len > uncompressed_len) {
        srl_error("bad zlib payload: stream length mismatch or trailing data");
        return -1;
    }
    if (o->len != uncompressed_len) {
        srl_error("bad zlib payload: declared %llu bytes, got %zu bytes",
                  (unsigned long long)uncompressed_len, o->len);
        return -1;
    }
    return 0;
}

/* Mirrors SrlDecoder._decompress_snappy for both snappy document types. */
static int
decompress_snappy(srl_dec *d, out_buf *o)
{
    uint64_t compressed_len, expected;
    const unsigned char *src;
    srl_dec sub;
    uint32_t header_len = 0, produced;
    int n, rc;

    if (d->doc_type == SRL_ENCODING_SNAPPY)
        compressed_len = (uint64_t)REMAINING(d);
    else if (read_varint(d, &compressed_len) < 0)
        return -1;
    if (!(src = read_compressed_slice(d, compressed_len, "snappy")))
        return -1;
    memset(&sub, 0, sizeof sub);
    sub.start = sub.pos = src;
    sub.end = src + compressed_len;
    if (read_varint(&sub, &expected) < 0
            || check_uncompressed_limit(d, expected, "snappy") < 0)
        return -1;
    if (compressed_len > UINT32_MAX) {
        srl_error("bad snappy payload: compressed data too large");
        return -1;
    }
    n = csnappy_get_uncompressed_length((const char *)src, (uint32_t)compressed_len,
                                        &header_len);
    /* Each snappy element emits at most 64 bytes for every byte read, so a
     * larger claim is corrupt and is rejected before allocating. */
    if (n < 0 || header_len != expected || expected / 64 > compressed_len) {
        srl_error("bad snappy payload: invalid input");
        return -1;
    }
    if (expected) {
        o->buf = PyMem_Malloc((size_t)expected);
        if (!o->buf) {
            PyErr_NoMemory();
            return -1;
        }
        o->cap = (size_t)expected;
    }
    produced = (uint32_t)expected;
    rc = csnappy_decompress_noheader((const char *)src + n,
                                     (uint32_t)compressed_len - (uint32_t)n,
                                     (char *)o->buf, &produced);
    if (rc != CSNAPPY_E_OK) {
        srl_error("bad snappy payload: invalid input (error %d)", rc);
        return -1;
    }
    o->len = produced;
    if (produced != expected) {
        srl_error("bad snappy payload: uncompressed size mismatch");
        return -1;
    }
    return 0;
}

#ifdef SRL_HAVE_ZSTD
/* Mirrors SrlDecoder._decompress_zstd: <compressed_len><one zstd frame> */
static int
decompress_zstd(srl_dec *d, out_buf *o)
{
    uint64_t compressed_len;
    unsigned long long expected;
    const unsigned char *src;
    size_t frame_len, limit, ret;
    ZSTD_DStream *zds;
    ZSTD_inBuffer in;
    ZSTD_outBuffer out;

    if (read_varint(d, &compressed_len) < 0
            || !(src = read_compressed_slice(d, compressed_len, "zstd")))
        return -1;
    expected = ZSTD_getFrameContentSize(src, (size_t)compressed_len);
    if (expected == ZSTD_CONTENTSIZE_ERROR) {
        srl_error("bad zstd payload: not a valid zstd frame");
        return -1;
    }
    if (expected == ZSTD_CONTENTSIZE_UNKNOWN || expected == 0) {
        srl_error("bad zstd payload: missing or empty frame content size");
        return -1;
    }
    if (check_uncompressed_limit(d, expected, "zstd") < 0)
        return -1;
    /* The payload is exactly one frame. */
    frame_len = ZSTD_findFrameCompressedSize(src, (size_t)compressed_len);
    if (ZSTD_isError(frame_len)) {
        srl_error("bad zstd payload: %s", ZSTD_getErrorName(frame_len));
        return -1;
    }
    if (frame_len != compressed_len || expected > SIZE_LIMIT) {
        srl_error("bad zstd payload: uncompressed size mismatch");
        return -1;
    }
    limit = (size_t)expected + 1;

    zds = ZSTD_createDStream();
    if (!zds) {
        PyErr_NoMemory();
        return -1;
    }
    in.src = src;
    in.size = frame_len;
    in.pos = 0;
    ret = 1;
    while (ret != 0) {
        if (o->len == o->cap) {
            if (o->cap == limit)
                break;
            if (out_grow(o, limit, frame_len < (1 << 20) ? frame_len * 8 : (1 << 23)) < 0) {
                ZSTD_freeDStream(zds);
                return -1;
            }
        }
        out.dst = o->buf;
        out.size = o->cap;
        out.pos = o->len;
        ret = ZSTD_decompressStream(zds, &out, &in);
        o->len = out.pos;
        if (ZSTD_isError(ret)) {
            srl_error("bad zstd payload: %s", ZSTD_getErrorName(ret));
            ZSTD_freeDStream(zds);
            return -1;
        }
        if (ret != 0 && in.pos == in.size && o->len < o->cap)
            break;      /* truncated frame */
    }
    ZSTD_freeDStream(zds);
    if (ret != 0 || o->len != expected) {
        srl_error("bad zstd payload: uncompressed size mismatch");
        return -1;
    }
    return 0;
}
#endif

static PyObject *
decode_body(srl_dec *d)
{
    Py_ssize_t header_size = TELL(d);
    out_buf body = {NULL, 0, 0};
    PyObject *value = NULL;
    int rc = 0;

    d->offset_base = d->version == 1 ? 0 : header_size - 1;
    if (d->doc_type != SRL_ENCODING_RAW) {
        if (d->doc_type == SRL_ENCODING_ZLIB)
            rc = decompress_zlib(d, &body);
#ifdef SRL_HAVE_ZSTD
        else if (d->doc_type == SRL_ENCODING_ZSTD)
            rc = decompress_zstd(d, &body);
#endif
        else
            rc = decompress_snappy(d, &body);
        if (rc < 0 || check_payload_end(d) < 0)
            goto done;
        d->start = d->pos = body.buf;
        d->end = body.buf + body.len;
        /* V1 offsets include the header even when only the decompressed
         * body remains. */
        d->offset_base = d->version == 1 ? -header_size : -1;
    }
    if (d->version == 7 && read_declaration(d) < 0)
        goto done;
    d->value_start = TELL(d);
    value = decode_bytes(d, 0, NULL, 0);
    if (value && check_payload_end(d) < 0)
        Py_CLEAR(value);
done:
    PyMem_Free(body.buf);
    return value;
}

static int
warn_user(const char *prefix, PyObject *reason)
{
    PyObject *msg = reason ? PyUnicode_FromFormat("%s%U", prefix, reason)
                           : PyUnicode_FromString(prefix);
    const char *text;
    int rc;
    if (!msg)
        return -1;
    text = PyUnicode_AsUTF8(msg);
    /* stacklevel 2 names the caller of SrlDecoder.decode, as the pure
     * Python decoder's warnings do */
    rc = text ? PyErr_WarnEx(PyExc_UserWarning, text, 2) : -1;
    Py_DECREF(msg);
    return rc;
}

/* Mirrors SrlDecoder._verify_checksum. The reader sits just after the
 * header suffix, at the checksum envelope. */
static int
verify_checksum(srl_dec *d)
{
    static const unsigned int tag_lengths[] = {8, 16, 16};
    unsigned int checksum_type;
    uint64_t tag_length, payload_length;
    const unsigned char *tag_start, *tag_end;
    PyObject *reason;
    int known_type, minimum;

    if (!d->key.buf && d->policy == POLICY_DIE) {
        srl_error("keyed checksum envelope requires a checksum_key");
        return -1;
    }
    if (read_u8(d, &checksum_type) < 0 || read_varint(d, &tag_length) < 0)
        return -1;
    known_type = checksum_type < 3;
    if (known_type && tag_length != tag_lengths[checksum_type]) {
        srl_error("invalid checksum length");
        return -1;
    }
    if (tag_length > (uint64_t)REMAINING(d)) {
        srl_error("unexpected end of input in checksum");
        return -1;
    }
    tag_start = d->pos;
    d->pos += tag_length;
    tag_end = d->pos;
    if (read_varint(d, &payload_length) < 0)
        return -1;
    if (payload_length != (uint64_t)REMAINING(d)) {
        srl_error("checksummed payload length mismatch");
        return -1;
    }
    if (d->policy == POLICY_IGNORE_WARN
            && warn_user("ignoring checksum authentication by request", NULL) < 0)
        return -1;
    if (d->policy == POLICY_IGNORE || d->policy == POLICY_IGNORE_WARN)
        return 0;
    if (!known_type || !d->key.buf) {
        int rc = -1;
        reason = !known_type
            ? PyUnicode_FromFormat("unsupported checksum type %u", checksum_type)
            : PyUnicode_FromString("keyed checksum envelope requires a checksum_key");
        if (!reason)
            return -1;
        if (d->policy == POLICY_VERIFY_IF_AVAILABLE)
            rc = warn_user("decoding without authentication: ", reason);
        else
            srl_error("%U", reason);
        Py_DECREF(reason);
        return rc;
    }
    minimum = d->policy == POLICY_REQUIRE_V1 ? 1
            : d->policy == POLICY_REQUIRE_V2 ? 2
            : d->policy == POLICY_REQUIRE_V3 ? 3 : 0;
    if ((int)checksum_type + 1 < minimum) {
        srl_error("checksum_policy %R requires checksum mode v%d or higher",
                  d->policy_name, minimum);
        return -1;
    }
    {
        srl_siphash_ctx ctx;
        unsigned char actual[16];
        unsigned int i, diff = 0;
        srl_siphash_init(&ctx, (const U8 *)d->key.buf, (U8)checksum_type);
        srl_siphash_update(&ctx, d->start, (size_t)(tag_start - d->start));
        srl_siphash_update(&ctx, tag_end, (size_t)(d->end - tag_end));
        if (checksum_type == SRL_CHECKSUM_VERSION_SIPHASH_2_4_64) {
            srl_u64 h = srl_siphash_final64(&ctx);
            for (i = 0; i < 8; i++)
                actual[i] = (unsigned char)(h >> (8 * i));
        }
        else {
            srl_siphash_final128(&ctx, actual);
        }
        /* constant time, like hmac.compare_digest */
        for (i = 0; i < tag_length; i++)
            diff |= actual[i] ^ tag_start[i];
        if (diff) {
            srl_error("checksum verification failed");
            return -1;
        }
    }
    return 0;
}

static int
set_header(PyObject *self, int version, int doc_type)
{
    PyObject *header = PyObject_GetAttr(self, s_header);
    PyObject *v, *t;
    int rc = -1;
    if (!header)
        return -1;
    v = PyLong_FromLong(version);
    t = PyLong_FromLong(doc_type);
    if (v && t && PyObject_SetItem(header, s_version, v) == 0
            && PyObject_SetItem(header, s_type, t) == 0)
        rc = 0;
    Py_XDECREF(v);
    Py_XDECREF(t);
    Py_DECREF(header);
    return rc;
}

/* Parses the header and, when asked, decodes the user metadata. On
 * success *metadata holds a new reference (None when absent). */
static int
decode_header(srl_dec *d, PyObject *self, int read_metadata,
              PyObject **metadata, int require_checksum)
{
    const unsigned char *p;
    uint32_t magic;
    unsigned int version_type;
    int version, doc_type;
    uint64_t suffix_size;
    const unsigned char *suffix;

    *metadata = NULL;
    if (!(p = read_exact(d, 4)))
        return -1;
    magic = load_le32(p);
    if (magic != SRL_MAGIC_V1 && magic != SRL_MAGIC_V3) {
        srl_error("bad header: invalid magic string");
        return -1;
    }
    if (read_u8(d, &version_type) < 0)
        return -1;
    version = version_type & 15;
    doc_type = (version_type >> 4) & 15;
    if (version < 1 || version > 7) {
        srl_error("bad header: unsupported protocol version %d", version);
        return -1;
    }
    if (magic != (version < 3 ? SRL_MAGIC_V1 : SRL_MAGIC_V3)) {
        srl_error("bad header: invalid magic string for protocol version %d",
                  version);
        return -1;
    }

    d->is_protected = version >= 6 && doc_type >= 8 && doc_type <= 12;
    if (d->is_protected) {
        doc_type -= 8;
    }
    else if (require_checksum) {
        srl_error("a keyed checksum is required");
        return -1;
    }
    if (doc_type == SRL_ENCODING_RAW
            || (doc_type == SRL_ENCODING_ZLIB && version >= 3)
            || doc_type == SRL_ENCODING_SNAPPY_INCREMENTAL
            || (doc_type == SRL_ENCODING_SNAPPY
                && (version == 1 || d->is_protected))) {
        /* supported */
    }
    else if (doc_type == SRL_ENCODING_ZSTD) {
        if (version < 4) {
            srl_error("bad header: unsupported document type %d for protocol version %d",
                      doc_type, version);
            return -1;
        }
    }
    else {
        srl_error("bad header: unsupported document type %d", doc_type);
        return -1;
    }
#ifndef SRL_HAVE_ZSTD
    if (doc_type == SRL_ENCODING_ZSTD) {
        /* built without libzstd: the pure Python decoder may have a zstd
         * binding */
        PyErr_SetNone(Fallback);
        return -1;
    }
#endif

    if (read_varint(d, &suffix_size) < 0)
        return -1;
    suffix = d->pos;
    if (suffix_size > (uint64_t)REMAINING(d)) {
        srl_error("unexpected end of input in header suffix");
        return -1;
    }
    d->pos += suffix_size;
    if (d->is_protected && verify_checksum(d) < 0)
        return -1;

    d->version = version;
    d->doc_type = doc_type;
    if (set_header(self, version, doc_type) < 0)
        return -1;

    if (read_metadata && version >= 2 && suffix_size && (suffix[0] & 1)) {
        srl_dec meta = *d;
        PyObject *value;
        meta.start = meta.pos = suffix + 1;
        meta.end = suffix + suffix_size;
        meta.offset_base = -1;
        meta.value_start = 0;
        meta.depth = 0;
        memset(&meta.tracked, 0, sizeof meta.tracked);
        memset(&meta.blessed, 0, sizeof meta.blessed);
        memset(&meta.scalar_refs, 0, sizeof meta.scalar_refs);
        value = decode_bytes(&meta, 0, NULL, 0);
        dec_reset_tables(&meta);
        if (!value)
            return -1;
        *metadata = value;
        return 0;
    }
    Py_INCREF(Py_None);
    *metadata = Py_None;
    return 0;
}

static int
read_flag(PyObject *obj, PyObject *name, int *out)
{
    PyObject *v = PyObject_GetAttr(obj, name);
    int r;
    if (!v)
        return -1;
    r = PyObject_IsTrue(v);
    Py_DECREF(v);
    if (r < 0)
        return -1;
    *out = r;
    return 0;
}

/* Reads the decoder options from the SrlDecoder instance. The returned
 * references in *settings and *factory keep the borrowed option objects
 * alive for the duration of the call. */
static int
load_options(srl_dec *d, PyObject *self, PyObject **settings,
             PyObject **factory, int *require_checksum)
{
    PyObject *v;

    *settings = PyObject_GetAttr(self, s_settings);
    if (!*settings)
        return -1;
    v = PyObject_GetItem(*settings, s_bin_mode_classic);
    if (!v)
        return -1;
    d->bin_mode_classic = PyObject_IsTrue(v);
    Py_DECREF(v);
    if (d->bin_mode_classic < 0)
        return -1;
    v = PyObject_GetItem(*settings, s_max_uncompressed_size);
    if (!v)
        return -1;
    d->max_uncompressed = v;

    *factory = PyObject_GetAttr(self, s_object_factory);
    if (!*factory)
        return -1;
    d->object_factory = *factory;
    if (*factory == PerlObjectType)
        d->factory_mode = FACTORY_PERL_OBJECT;
    else if (*factory == default_object_factory)
        d->factory_mode = FACTORY_DEFAULT;
    else
        d->factory_mode = FACTORY_CALLABLE;

    if (read_flag(self, s_preserve_regexps, &d->preserve_regexps) < 0
            || read_flag(self, s_preserve_references, &d->preserve_references) < 0
            || read_flag(self, s_require_checksum, require_checksum) < 0)
        return -1;

    d->policy_name = PyObject_GetAttr(self, s_checksum_policy);
    if (!d->policy_name)
        return -1;
    d->policy = POLICY_OTHER;
    if (PyUnicode_Check(d->policy_name)) {
        static const struct { const char *name; int policy; } names[] = {
            {"die", POLICY_DIE},
            {"verify_if_available", POLICY_VERIFY_IF_AVAILABLE},
            {"ignore", POLICY_IGNORE},
            {"ignore_warn", POLICY_IGNORE_WARN},
            {"require_v1", POLICY_REQUIRE_V1},
            {"require_v2", POLICY_REQUIRE_V2},
            {"require_v3", POLICY_REQUIRE_V3},
        };
        size_t i;
        for (i = 0; i < sizeof names / sizeof names[0]; i++) {
            if (PyUnicode_CompareWithASCIIString(d->policy_name, names[i].name) == 0) {
                d->policy = names[i].policy;
                break;
            }
        }
    }

    v = PyObject_GetAttr(self, s_checksum_key);
    if (!v)
        return -1;
    if (v != Py_None) {
        int rc = PyObject_GetBuffer(v, &d->key, PyBUF_SIMPLE);
        if (rc == 0 && d->key.len != 16) {
            PyBuffer_Release(&d->key);
            d->key.buf = NULL;
            rc = -1;
        }
        if (rc < 0) {
            PyErr_Clear();
            PyErr_SetString(PyExc_ValueError, "checksum_key must be exactly 16 bytes");
        }
        Py_DECREF(v);
        return rc;
    }
    Py_DECREF(v);
    return 0;
}

static PyObject *
csereal_decode(PyObject *module, PyObject *args)
{
    PyObject *self, *data, *settings = NULL, *factory = NULL;
    PyObject *metadata = NULL, *value = NULL, *result = NULL;
    int with_header, require_checksum = 0;
    Py_buffer view;
    srl_dec d;

    if (!SrlError) {
        PyErr_SetString(PyExc_RuntimeError, "sereal._csereal.setup() was not called");
        return NULL;
    }
    if (!PyArg_ParseTuple(args, "OOp:decode", &self, &data, &with_header))
        return NULL;
    if (PyObject_GetBuffer(data, &view, PyBUF_SIMPLE) < 0)
        return NULL;

    memset(&d, 0, sizeof d);
    d.start = d.pos = (const unsigned char *)view.buf;
    d.end = d.start + view.len;

    if (load_options(&d, self, &settings, &factory, &require_checksum) < 0)
        goto done;
    if (decode_header(&d, self, with_header, &metadata, require_checksum) < 0)
        goto done;
    value = decode_body(&d);
    if (!value)
        goto done;
    if (with_header) {
        result = PyTuple_Pack(2, metadata, value);
    }
    else {
        result = value;
        value = NULL;
    }
done:
    dec_reset_tables(&d);
    Py_XDECREF(d.max_uncompressed);
    Py_XDECREF(d.policy_name);
    if (d.key.buf)
        PyBuffer_Release(&d.key);
    Py_XDECREF(metadata);
    Py_XDECREF(value);
    Py_XDECREF(settings);
    Py_XDECREF(factory);
    PyBuffer_Release(&view);
    return result;
}

static PyObject *
csereal_setup(PyObject *module, PyObject *args)
{
    PyObject *err, *pobj, *pref, *f128, *re_fn, *vs_fn, *factory;
    if (!PyArg_ParseTuple(args, "OOOOOOO:setup", &err, &pobj, &pref, &f128,
                          &re_fn, &vs_fn, &factory))
        return NULL;
#define SET_GLOBAL(g, v) do { Py_INCREF(v); Py_XSETREF(g, v); } while (0)
    SET_GLOBAL(SrlError, err);
    SET_GLOBAL(PerlObjectType, pobj);
    SET_GLOBAL(PerlReferenceType, pref);
    SET_GLOBAL(Float128Type, f128);
    SET_GLOBAL(build_regexp, re_fn);
    SET_GLOBAL(build_vstring, vs_fn);
    SET_GLOBAL(default_object_factory, factory);
#undef SET_GLOBAL
    Py_RETURN_NONE;
}

static PyMethodDef csereal_methods[] = {
    {"decode", csereal_decode, METH_VARARGS,
     "decode(decoder, data, with_header) -> value or (metadata, value)\n\n"
     "Decodes one Sereal document using the options of the SrlDecoder\n"
     "instance passed as decoder. Raises Fallback for documents this\n"
     "build cannot decode, before any user-visible side effect."},
    {"setup", csereal_setup, METH_VARARGS,
     "Registers the Python classes and helpers the decoder builds values with."},
    {NULL, NULL, 0, NULL}
};

static struct PyModuleDef csereal_module = {
    PyModuleDef_HEAD_INIT, "sereal._csereal",
    "Native Sereal decoder used by sereal.decoder.SrlDecoder.",
    -1, csereal_methods
};

PyMODINIT_FUNC
PyInit__csereal(void)
{
    PyObject *m = PyModule_Create(&csereal_module);
    if (!m)
        return NULL;
#define INTERN(var, text) \
    if (!(var = PyUnicode_InternFromString(text))) goto fail
    INTERN(s_settings, "settings");
    INTERN(s_header, "header");
    INTERN(s_object_factory, "object_factory");
    INTERN(s_preserve_regexps, "preserve_regexps");
    INTERN(s_preserve_references, "preserve_references");
    INTERN(s_checksum_policy, "checksum_policy");
    INTERN(s_checksum_key, "checksum_key");
    INTERN(s_require_checksum, "require_checksum");
    INTERN(s_bin_mode_classic, "bin_mode_classic");
    INTERN(s_max_uncompressed_size, "max_uncompressed_size");
    INTERN(s_version, "version");
    INTERN(s_type, "type");
    INTERN(s_class, "class");
    INTERN(s_object, "object");
    INTERN(s_classname, "classname");
    INTERN(s_data, "data");
    INTERN(s_frozen, "frozen");
    INTERN(s_scalar, "scalar");
    INTERN(s_value, "value");
    INTERN(s_name, "__name__");
#undef INTERN
    Fallback = PyErr_NewExceptionWithDoc("sereal._csereal.Fallback",
        "Raised when a document needs the pure Python decoder.", NULL, NULL);
    if (!Fallback)
        goto fail;
    Py_INCREF(Fallback);
    if (PyModule_AddObject(m, "Fallback", Fallback) < 0) {
        Py_DECREF(Fallback);
        goto fail;
    }
    return m;
fail:
    Py_DECREF(m);
    return NULL;
}
