/*
 * Native Sereal encoder for sereal._csereal.
 *
 * The pure Python encoder in sereal/encoder.py is the behavioural
 * specification: for any value and options this file must produce the
 * same bytes, or raise the same error, as SrlEncoder._encode. When the two
 * disagree, fix this file. SrlEncoder.encode calls encode() with itself as
 * the first argument and the options are read from it on every call.
 *
 * Codecs other than Snappy and the rules for Float128, VString and regexps
 * are Python helpers that encoder.py registers with setup_encoder(), so
 * they live in one place. Snappy uses the bundled csnappy, as Perl does.
 *
 * Anything the C code cannot mirror exactly makes it give up and rerun
 * the whole call in pure Python: options that SrlEncoder.__init__ would
 * not accept, objects whose __class__ is not their type, and dict
 * subclasses whose items() yield something other than pairs. User code
 * that ran before the switch (subclass methods, properties) runs again.
 */
#define PY_SSIZE_T_CLEAN
#include <Python.h>
#include <stdint.h>
#include <string.h>

#include "csnappy.h"
#include "srl_siphash.h"
#include "srl_encoder.h"

#if PY_VERSION_HEX < 0x03090000
#define PyObject_CallOneArg(f, a) PyObject_CallFunctionObjArgs((f), (a), NULL)
#define PyObject_CallMethodNoArgs(o, n) PyObject_CallMethodObjArgs((o), (n), NULL)
#define PyObject_CallMethodOneArg(o, n, a) PyObject_CallMethodObjArgs((o), (n), (a), NULL)
#endif

#define SRL_MAX_RECURSION_DEPTH 200

#define SRL_TRACK_BIT           0x80
#define SRL_TYPE_VARINT         32
#define SRL_TYPE_ZIGZAG         33
#define SRL_TYPE_DOUBLE         35
#define SRL_TYPE_UNDEF          37
#define SRL_TYPE_BINARY         38
#define SRL_TYPE_STR_UTF8       39
#define SRL_TYPE_REFN           40
#define SRL_TYPE_REFP           41
#define SRL_TYPE_HASH           42
#define SRL_TYPE_ARRAY          43
#define SRL_TYPE_OBJECT         44
#define SRL_TYPE_COPY           47
#define SRL_TYPE_REGEXP         49
#define SRL_TYPE_OBJECT_FREEZE  50
#define SRL_TYPE_NO             52
#define SRL_TYPE_YES            53
#define SRL_TYPE_FALSE          58
#define SRL_TYPE_TRUE           59
#define SRL_TYPE_NEG_VARINT     60
#define SRL_TYPE_SHORT_BINARY_0 96

/* Return codes of the writers below. BAIL abandons the C encoder and
 * reruns the call in pure Python; no Python exception is set with it. */
#define OK    0
#define ERR  (-1)
#define BAIL (-2)

/* Objects registered by encoder.py through setup_encoder(). */
static PyObject *SrlError, *PerlObjectType, *PerlReferenceType,
    *Float128Type, *VStringType, *PerlRegexpType, *PatternType,
    *pure_encode, *float128_bytes, *vstring_bytes, *regexp_parts,
    *zlib_compress, *zstd_compress;

static PyObject *s_protocol_version, *s_compression, *s_checksum_key,
    *s_checksum_type, *s_value, *s_classname, *s_data, *s_frozen,
    *s_scalar, *s_class, *s_items, *s_encode, *s_utf8, *s_name,
    *s_raw, *s_snappy, *s_zlib, *s_zstd;

/* ------------------------------------------------------------------ */
/* Growable output buffer                                              */

typedef struct {
    unsigned char *data;
    size_t len;
    size_t cap;
} srl_buf;

static int
buf_grow(srl_buf *b, size_t need)
{
    size_t cap = b->cap ? b->cap : 256;
    unsigned char *p;
    if (need > (size_t)PY_SSIZE_T_MAX - b->len) {
        PyErr_NoMemory();
        return ERR;
    }
    while (cap - b->len < need) {
        if (cap > (size_t)PY_SSIZE_T_MAX / 2) {
            cap = (size_t)PY_SSIZE_T_MAX;
            break;
        }
        cap *= 2;
    }
    p = PyMem_Realloc(b->data, cap);
    if (!p) {
        PyErr_NoMemory();
        return ERR;
    }
    b->data = p;
    b->cap = cap;
    return OK;
}

#define RESERVE(b, n) \
    ((b)->cap - (b)->len >= (size_t)(n) ? OK : buf_grow((b), (size_t)(n)))

static inline void
put_u8(srl_buf *b, unsigned int c)
{
    b->data[b->len++] = (unsigned char)c;
}

/* Needs 10 bytes of room. */
static inline void
put_varint(srl_buf *b, uint64_t v)
{
    while (v >= 0x80) {
        b->data[b->len++] = (unsigned char)((v & 0x7f) | 0x80);
        v >>= 7;
    }
    b->data[b->len++] = (unsigned char)v;
}

static inline unsigned int
varint_size(uint64_t v)
{
    unsigned int n = 1;
    while (v >= 0x80) {
        v >>= 7;
        n++;
    }
    return n;
}

static int
put_bytes(srl_buf *b, const void *p, size_t n)
{
    if (RESERVE(b, n) < 0)
        return ERR;
    if (n)
        memcpy(b->data + b->len, p, n);
    b->len += n;
    return OK;
}

/* ------------------------------------------------------------------ */
/* Reference table: object -> body position of its tag. It holds a     */
/* strong reference to each object, so no id is reused while a document */
/* is written.                                                          */

typedef struct {
    PyObject *obj;
    size_t pos;
} rt_entry;

typedef struct {
    rt_entry *ents;
    size_t mask;
    size_t count;
} rt_table;

static inline size_t
rt_slot(const PyObject *obj, size_t mask)
{
    uint64_t h = (uint64_t)(uintptr_t)obj;
    return (size_t)((h * UINT64_C(0x9E3779B97F4A7C15)) >> 20) & mask;
}

static void
rt_clear(rt_table *t)
{
    size_t i;
    if (!t->ents)
        return;
    for (i = 0; i <= t->mask; i++)
        Py_XDECREF(t->ents[i].obj);
    PyMem_Free(t->ents);
    t->ents = NULL;
    t->mask = t->count = 0;
}

static int
rt_grow(rt_table *t)
{
    size_t old_size = t->ents ? t->mask + 1 : 0;
    size_t new_size = old_size ? old_size * 2 : 64;
    rt_entry *old = t->ents, *ents;
    size_t i;
    if (new_size > (size_t)PY_SSIZE_T_MAX / sizeof(rt_entry)) {
        PyErr_NoMemory();
        return ERR;
    }
    ents = PyMem_Calloc(new_size, sizeof(rt_entry));
    if (!ents) {
        PyErr_NoMemory();
        return ERR;
    }
    t->ents = ents;
    t->mask = new_size - 1;
    for (i = 0; i < old_size; i++) {
        if (old[i].obj) {
            size_t j = rt_slot(old[i].obj, t->mask);
            while (ents[j].obj)
                j = (j + 1) & t->mask;
            ents[j] = old[i];
        }
    }
    PyMem_Free(old);
    return OK;
}

static inline rt_entry *
rt_find(const rt_table *t, const PyObject *obj)
{
    size_t j;
    if (!t->count)
        return NULL;
    j = rt_slot(obj, t->mask);
    while (t->ents[j].obj) {
        if (t->ents[j].obj == obj)
            return &t->ents[j];
        j = (j + 1) & t->mask;
    }
    return NULL;
}

/* Inserts obj or replaces its position, as a dict assignment would. */
static int
rt_set(rt_table *t, PyObject *obj, size_t pos)
{
    size_t j;
    rt_entry *e = rt_find(t, obj);
    if (e) {
        e->pos = pos;
        return OK;
    }
    if (!t->ents || (t->count + 1) * 2 > t->mask + 1) {
        if (rt_grow(t) < 0)
            return ERR;
    }
    j = rt_slot(obj, t->mask);
    while (t->ents[j].obj)
        j = (j + 1) & t->mask;
    Py_INCREF(obj);
    t->ents[j].obj = obj;
    t->ents[j].pos = pos;
    t->count++;
    return OK;
}

/* ------------------------------------------------------------------ */
/* Key table: first body position of each exact str or exact bytes     */
/* hash key, compared by value as encoder.py's dict compares them. It  */
/* holds a strong reference to each key.                                */

typedef struct {
    PyObject *key;
    Py_hash_t hash;
    size_t pos;
} kt_entry;

typedef struct {
    kt_entry *ents;
    size_t mask;
    size_t count;
} kt_table;

static void
kt_clear(kt_table *t)
{
    size_t i;
    if (!t->ents)
        return;
    for (i = 0; i <= t->mask; i++)
        Py_XDECREF(t->ents[i].key);
    PyMem_Free(t->ents);
    t->ents = NULL;
    t->mask = t->count = 0;
}

static int
kt_grow(kt_table *t)
{
    size_t old_size = t->ents ? t->mask + 1 : 0;
    size_t new_size = old_size ? old_size * 2 : 64;
    kt_entry *old = t->ents, *ents;
    size_t i;
    if (new_size > (size_t)PY_SSIZE_T_MAX / sizeof(kt_entry)) {
        PyErr_NoMemory();
        return ERR;
    }
    ents = PyMem_Calloc(new_size, sizeof(kt_entry));
    if (!ents) {
        PyErr_NoMemory();
        return ERR;
    }
    t->ents = ents;
    t->mask = new_size - 1;
    for (i = 0; i < old_size; i++) {
        if (old[i].key) {
            size_t j = (size_t)old[i].hash & t->mask;
            while (ents[j].key)
                j = (j + 1) & t->mask;
            ents[j] = old[i];
        }
    }
    PyMem_Free(old);
    return OK;
}

/* a and b are both exact str or both exact bytes */
static inline int
kt_equal(PyObject *a, PyObject *b)
{
    if (a == b)
        return 1;
    if (PyUnicode_CheckExact(a)) {
        Py_ssize_t n = PyUnicode_GET_LENGTH(a);
        int kind = PyUnicode_KIND(a);
        return n == PyUnicode_GET_LENGTH(b) && kind == PyUnicode_KIND(b)
            && memcmp(PyUnicode_DATA(a), PyUnicode_DATA(b), (size_t)n * (size_t)kind) == 0;
    }
    return PyBytes_GET_SIZE(a) == PyBytes_GET_SIZE(b)
        && memcmp(PyBytes_AS_STRING(a), PyBytes_AS_STRING(b), (size_t)PyBytes_GET_SIZE(a)) == 0;
}

/* Finds key; when absent, inserts it at pos. Returns 1 and sets *found
 * when the key was there, 0 when it was inserted, ERR on failure. */
static int
kt_lookup_or_insert(kt_table *t, PyObject *key, size_t pos, size_t *found)
{
    Py_hash_t hash = PyObject_Hash(key);
    size_t j;
    if (hash == -1)
        return ERR;
    if (!t->ents || (t->count + 1) * 2 > t->mask + 1) {
        if (kt_grow(t) < 0)
            return ERR;
    }
    j = (size_t)hash & t->mask;
    while (t->ents[j].key) {
        if (t->ents[j].hash == hash && kt_equal(t->ents[j].key, key)) {
            *found = t->ents[j].pos;
            return 1;
        }
        j = (j + 1) & t->mask;
    }
    Py_INCREF(key);
    t->ents[j].key = key;
    t->ents[j].hash = hash;
    t->ents[j].pos = pos;
    t->count++;
    return 0;
}

/* ------------------------------------------------------------------ */
/* Encoder state: one per document part, like _BodyEncoder.            */

typedef struct {
    srl_buf buf;
    int version;
    uint64_t first_offset;
    rt_table refs;
    /* First positions of hash keys, keyed like encoder.py's
     * (type(key), key): exact str and exact bytes keys have a table each;
     * subclass keys go in a dict keyed by the tuple. */
    kt_table keys_str;
    kt_table keys_bytes;
    PyObject *keys_other;
} srl_enc;

static void
enc_free(srl_enc *e)
{
    PyMem_Free(e->buf.data);
    e->buf.data = NULL;
    e->buf.len = e->buf.cap = 0;
    rt_clear(&e->refs);
    kt_clear(&e->keys_str);
    kt_clear(&e->keys_bytes);
    Py_CLEAR(e->keys_other);
}

static int
srl_error(const char *fmt, ...)
{
    PyObject *msg, *exc;
    va_list va;
    va_start(va, fmt);
    msg = PyUnicode_FromFormatV(fmt, va);
    va_end(va);
    if (!msg)
        return ERR;
    exc = PyObject_CallFunctionObjArgs(SrlError, msg, NULL);
    Py_DECREF(msg);
    if (exc) {
        PyErr_SetObject(SrlError, exc);
        Py_DECREF(exc);
    }
    return ERR;
}

/* ------------------------------------------------------------------ */
/* Classification, in the order of the isinstance chain in             */
/* _BodyEncoder.write.                                                  */

enum {
    K_NONE, K_BOOL, K_INT, K_FLOAT, K_FLOAT128, K_VSTRING, K_OBJECT,
    K_REFERENCE, K_REGEXP, K_STR, K_BYTES, K_LIST, K_DICT, K_OTHER
};

static inline int
is_sub(PyTypeObject *t, PyObject *cls)
{
    return PyType_IsSubtype(t, (PyTypeObject *)cls);
}

/* Returns a K_ value, or BAIL when isinstance could answer differently
 * from the real type because __class__ is overridden. */
static int
classify(PyObject *v)
{
    PyTypeObject *t = Py_TYPE(v);
    PyObject *cls;

    if (v == Py_None) return K_NONE;
    if (t == &PyUnicode_Type) return K_STR;
    if (t == &PyLong_Type) return K_INT;
    if (t == &PyDict_Type) return K_DICT;
    if (t == &PyList_Type || t == &PyTuple_Type) return K_LIST;
    if (t == &PyBool_Type) return K_BOOL;
    if (t == &PyFloat_Type) return K_FLOAT;
    if (t == &PyBytes_Type) return K_BYTES;
    if ((PyObject *)t == PerlObjectType) return K_OBJECT;
    if ((PyObject *)t == PerlReferenceType) return K_REFERENCE;
    if ((PyObject *)t == PatternType || (PyObject *)t == PerlRegexpType) return K_REGEXP;
    if ((PyObject *)t == Float128Type) return K_FLOAT128;
    if ((PyObject *)t == VStringType) return K_VSTRING;

    cls = PyObject_GetAttr(v, s_class);
    if (!cls) {
        PyErr_Clear();
        return BAIL;
    }
    Py_DECREF(cls);
    if (cls != (PyObject *)t)
        return BAIL;

    if (PyLong_Check(v)) return K_INT;
    if (PyFloat_Check(v)) return K_FLOAT;
    if (is_sub(t, Float128Type)) return K_FLOAT128;
    if (is_sub(t, VStringType)) return K_VSTRING;
    if (is_sub(t, PerlObjectType)) return K_OBJECT;
    if (is_sub(t, PerlReferenceType)) return K_REFERENCE;
    if (is_sub(t, PatternType) || is_sub(t, PerlRegexpType)) return K_REGEXP;
    if (PyUnicode_Check(v)) return K_STR;
    if (PyBytes_Check(v)) return K_BYTES;
    if (PyList_Check(v) || PyTuple_Check(v)) return K_LIST;
    if (PyDict_Check(v)) return K_DICT;
    return K_OTHER;
}

/* ------------------------------------------------------------------ */
/* Scalars                                                             */

static int
write_integer(srl_enc *e, PyObject *v)
{
    srl_buf *b = &e->buf;
    int overflow;
    long long x = PyLong_AsLongLongAndOverflow(v, &overflow);

    if (RESERVE(b, 11) < 0)
        return ERR;
    if (!overflow) {
        if (x == -1 && PyErr_Occurred())
            return ERR;
        if (x >= -16 && x <= 15) {
            put_u8(b, (unsigned int)(x & 31));
        }
        else if (x >= 0) {
            put_u8(b, SRL_TYPE_VARINT);
            put_varint(b, (uint64_t)x);
        }
        else {
            uint64_t magnitude = (uint64_t)0 - (uint64_t)x;
            if (e->version >= 6) {
                put_u8(b, SRL_TYPE_NEG_VARINT);
                put_varint(b, magnitude);
            }
            else {
                put_u8(b, SRL_TYPE_ZIGZAG);
                put_varint(b, 2 * magnitude - 1);
            }
        }
        return OK;
    }
    if (overflow > 0) {
        unsigned long long u = PyLong_AsUnsignedLongLong(v);
        if (u == (unsigned long long)-1 && PyErr_Occurred()) {
            if (!PyErr_ExceptionMatches(PyExc_OverflowError))
                return ERR;
            PyErr_Clear();
        }
        else {
            put_u8(b, SRL_TYPE_VARINT);
            put_varint(b, (uint64_t)u);
            return OK;
        }
    }
    return srl_error("integer outside the Sereal 64-bit range");
}

static int
write_float(srl_enc *e, PyObject *v)
{
    srl_buf *b = &e->buf;
    if (RESERVE(b, 9) < 0)
        return ERR;
    put_u8(b, SRL_TYPE_DOUBLE);
#if PY_VERSION_HEX >= 0x030B0000
    if (PyFloat_Pack8(PyFloat_AS_DOUBLE(v), (char *)b->data + b->len, 1) < 0)
        return ERR;
#else
    if (_PyFloat_Pack8(PyFloat_AS_DOUBLE(v), b->data + b->len, 1) < 0)
        return ERR;
#endif
    b->len += 8;
    return OK;
}

/* The UTF-8 form of str v, as v.encode('utf-8'). *tmp receives a new
 * reference the caller releases when the bytes come from a subclass's
 * own encode method. */
static int
str_utf8(PyObject *v, const char **p, Py_ssize_t *n, PyObject **tmp)
{
    *tmp = NULL;
    if (PyUnicode_CheckExact(v)) {
        *p = PyUnicode_AsUTF8AndSize(v, n);
        return *p ? OK : ERR;
    }
    *tmp = PyObject_CallMethodOneArg(v, s_encode, s_utf8);
    if (!*tmp)
        return ERR;
    if (!PyBytes_CheckExact(*tmp)) {
        Py_CLEAR(*tmp);
        return BAIL;
    }
    *p = PyBytes_AS_STRING(*tmp);
    *n = PyBytes_GET_SIZE(*tmp);
    return OK;
}

/* len(v) for bytes v: a subclass may override __len__. */
static inline Py_ssize_t
bytes_len(PyObject *v)
{
    return PyBytes_CheckExact(v) ? PyBytes_GET_SIZE(v) : PyObject_Size(v);
}

static int
write_utf8(srl_enc *e, const char *p, Py_ssize_t n)
{
    srl_buf *b = &e->buf;
    if (RESERVE(b, 11 + (size_t)n) < 0)
        return ERR;
    put_u8(b, SRL_TYPE_STR_UTF8);
    put_varint(b, (uint64_t)n);
    memcpy(b->data + b->len, p, (size_t)n);
    b->len += (size_t)n;
    return OK;
}

/* bytes v, with n = len(v) */
static int
write_binary(srl_enc *e, PyObject *v, Py_ssize_t n)
{
    srl_buf *b = &e->buf;
    Py_ssize_t real = PyBytes_GET_SIZE(v);
    if (RESERVE(b, 11 + (size_t)real) < 0)
        return ERR;
    if (n < 32) {
        put_u8(b, SRL_TYPE_SHORT_BINARY_0 + (unsigned int)n);
    }
    else {
        put_u8(b, SRL_TYPE_BINARY);
        put_varint(b, (uint64_t)n);
    }
    memcpy(b->data + b->len, PyBytes_AS_STRING(v), (size_t)real);
    b->len += (size_t)real;
    return OK;
}

/* _BodyEncoder.write_string: v is known to be str or bytes. */
static int
write_string(srl_enc *e, PyObject *v)
{
    if (PyUnicode_Check(v)) {
        const char *p;
        Py_ssize_t n;
        PyObject *tmp;
        int rc = str_utf8(v, &p, &n, &tmp);
        if (rc == OK)
            rc = write_utf8(e, p, n);
        Py_XDECREF(tmp);
        return rc;
    }
    else {
        Py_ssize_t n = bytes_len(v);
        if (n < 0)
            return ERR;
        return write_binary(e, v, n);
    }
}

/* write_string for a value that encoder.py only checked with isinstance */
static int
write_checked_string(srl_enc *e, PyObject *v)
{
    int kind = classify(v);
    if (kind == BAIL)
        return BAIL;
    return write_string(e, v);
}

/* _BodyEncoder.write_key: a repeated key becomes a COPY of its first
 * occurrence when that is shorter. */
static int
write_key(srl_enc *e, PyObject *key)
{
    PyObject *tmp = NULL;
    int is_str = PyUnicode_Check(key), rc;
    const char *p = NULL;
    Py_ssize_t length;
    size_t first = 0;

    if (PyUnicode_CheckExact(key) || PyBytes_CheckExact(key)) {
        rc = kt_lookup_or_insert(is_str ? &e->keys_str : &e->keys_bytes, key, e->buf.len, &first);
        if (rc < 0)
            return ERR;
    }
    else {
        PyObject *lookup = PyTuple_Pack(2, (PyObject *)Py_TYPE(key), key), *found;
        if (!lookup)
            return ERR;
        if (!e->keys_other && !(e->keys_other = PyDict_New())) {
            Py_DECREF(lookup);
            return ERR;
        }
        found = PyDict_GetItemWithError(e->keys_other, lookup);
        if (found) {
            first = PyLong_AsSize_t(found);
            rc = 1;
        }
        else if (PyErr_Occurred()) {
            rc = ERR;
        }
        else {
            PyObject *pos = PyLong_FromSize_t(e->buf.len);
            rc = pos ? PyDict_SetItem(e->keys_other, lookup, pos) : ERR;
            Py_XDECREF(pos);
        }
        Py_DECREF(lookup);
        if (rc < 0)
            return ERR;
    }
    if (!rc)
        return write_string(e, key);

    {
        uint64_t offset = e->first_offset + first;
        if (is_str) {
            rc = str_utf8(key, &p, &length, &tmp);
            if (rc != OK)
                return rc;
        }
        else if ((length = bytes_len(key)) < 0) {
            return ERR;
        }
        if (varint_size(offset) < (uint64_t)length
                + (is_str || length >= 32 ? varint_size((uint64_t)length) : 0)) {
            Py_XDECREF(tmp);
            if (RESERVE(&e->buf, 11) < 0)
                return ERR;
            put_u8(&e->buf, SRL_TYPE_COPY);
            put_varint(&e->buf, offset);
            return OK;
        }
        if (is_str) {
            rc = write_utf8(e, p, length);
            Py_XDECREF(tmp);
            return rc;
        }
        return write_binary(e, key, length);
    }
}

/* Appends the bytes a helper returned. */
static int
write_helper_result(srl_enc *e, PyObject *result)
{
    Py_buffer view;
    int rc;
    if (!result)
        return ERR;
    if (PyObject_GetBuffer(result, &view, PyBUF_SIMPLE) < 0) {
        Py_DECREF(result);
        return ERR;
    }
    rc = put_bytes(&e->buf, view.buf, (size_t)view.len);
    PyBuffer_Release(&view);
    Py_DECREF(result);
    return rc;
}

static int
write_versioned(srl_enc *e, PyObject *helper, PyObject *v)
{
    PyObject *version = PyLong_FromLong(e->version), *result;
    if (!version)
        return ERR;
    result = PyObject_CallFunctionObjArgs(helper, v, version, NULL);
    Py_DECREF(version);
    return write_helper_result(e, result);
}

/* _BodyEncoder.write_regexp */
static int
write_regexp(srl_enc *e, PyObject *v)
{
    PyObject *parts = PyObject_CallOneArg(regexp_parts, v);
    int rc;
    if (!parts)
        return ERR;
    if (!PyTuple_CheckExact(parts) || PyTuple_GET_SIZE(parts) != 2) {
        Py_DECREF(parts);
        return BAIL;
    }
    if (RESERVE(&e->buf, 1) < 0) {
        Py_DECREF(parts);
        return ERR;
    }
    put_u8(&e->buf, SRL_TYPE_REGEXP);
    rc = write_checked_string(e, PyTuple_GET_ITEM(parts, 0));
    if (rc == OK)
        rc = write_checked_string(e, PyTuple_GET_ITEM(parts, 1));
    Py_DECREF(parts);
    return rc;
}

/* ------------------------------------------------------------------ */
/* References and containers                                           */

/* track is 0 when the caller knows v has no other reference: a container
 * whose only reference is its parent's cannot be reached twice, so it
 * needs no entry in the reference table. */
static int write_value(srl_enc *e, PyObject *v, int depth, int track);

/* _BodyEncoder.write_backreference: 1 when a REFP was written. */
static int
write_backreference(srl_enc *e, PyObject *v)
{
    rt_entry *ent = rt_find(&e->refs, v);
    if (!ent)
        return 0;
    if (ent->pos == e->buf.len)
        return srl_error("a scalar reference cannot be its own referent");
    if (RESERVE(&e->buf, 11) < 0)
        return ERR;
    e->buf.data[ent->pos] |= SRL_TRACK_BIT;
    put_u8(&e->buf, SRL_TYPE_REFP);
    put_varint(&e->buf, e->first_offset + ent->pos);
    return 1;
}

static int
write_pair(srl_enc *e, PyObject *key, PyObject *item, int depth, int track)
{
    int kind, rc;
    if (PyUnicode_CheckExact(key) || PyBytes_CheckExact(key)) {
        kind = K_STR;
    }
    else {
        kind = classify(key);
        if (kind == BAIL)
            return BAIL;
    }
    if (kind != K_STR && kind != K_BYTES)
        return srl_error("hash keys must be strings or bytes");
    rc = write_key(e, key);
    if (rc != OK)
        return rc;
    return write_value(e, item, depth + 1, track);
}

static int
write_dict_items(srl_enc *e, PyObject *v, int depth)
{
    int rc = OK;
    if (PyDict_CheckExact(v)) {
        Py_ssize_t pos = 0, size = PyDict_GET_SIZE(v);
        PyObject *key, *item;
        while (PyDict_Next(v, &pos, &key, &item)) {
            int track = Py_REFCNT(item) > 1;
            Py_INCREF(key);
            Py_INCREF(item);
            rc = write_pair(e, key, item, depth, track);
            Py_DECREF(key);
            Py_DECREF(item);
            if (rc != OK)
                return rc;
            if (PyDict_GET_SIZE(v) != size) {
                PyErr_SetString(PyExc_RuntimeError, "dictionary changed size during iteration");
                return ERR;
            }
        }
        return OK;
    }
    else {
        PyObject *items = PyObject_CallMethodNoArgs(v, s_items), *it, *pair;
        if (!items)
            return ERR;
        it = PyObject_GetIter(items);
        Py_DECREF(items);
        if (!it)
            return ERR;
        while ((pair = PyIter_Next(it))) {
            if (!PyTuple_CheckExact(pair) || PyTuple_GET_SIZE(pair) != 2)
                rc = BAIL;
            else
                rc = write_pair(e, PyTuple_GET_ITEM(pair, 0), PyTuple_GET_ITEM(pair, 1), depth, 1);
            Py_DECREF(pair);
            if (rc != OK)
                break;
        }
        Py_DECREF(it);
        if (rc == OK && PyErr_Occurred())
            rc = ERR;
        return rc;
    }
}

static int
write_sequence_items(srl_enc *e, PyObject *v, int depth)
{
    int rc = OK;
    if (PyList_CheckExact(v)) {
        Py_ssize_t i;
        /* The size is read on every step, as a list iterator does. */
        for (i = 0; i < PyList_GET_SIZE(v); i++) {
            PyObject *item = PyList_GET_ITEM(v, i);
            int track = Py_REFCNT(item) > 1;
            Py_INCREF(item);
            rc = write_value(e, item, depth + 1, track);
            Py_DECREF(item);
            if (rc != OK)
                return rc;
        }
        return OK;
    }
    if (PyTuple_CheckExact(v)) {
        Py_ssize_t i;
        for (i = 0; i < PyTuple_GET_SIZE(v); i++) {
            PyObject *item = PyTuple_GET_ITEM(v, i);
            rc = write_value(e, item, depth + 1, Py_REFCNT(item) > 1);
            if (rc != OK)
                return rc;
        }
        return OK;
    }
    {
        PyObject *it = PyObject_GetIter(v), *item;
        if (!it)
            return ERR;
        while ((item = PyIter_Next(it))) {
            rc = write_value(e, item, depth + 1, 1);
            Py_DECREF(item);
            if (rc != OK)
                break;
        }
        Py_DECREF(it);
        if (rc == OK && PyErr_Occurred())
            rc = ERR;
        return rc;
    }
}

/* _BodyEncoder.write_aggregate: v is a list, tuple or dict. */
static int
write_aggregate(srl_enc *e, PyObject *v, int is_dict, int depth, int track)
{
    srl_buf *b = &e->buf;
    Py_ssize_t n;
    if (track) {
        int rc = write_backreference(e, v);
        if (rc)
            return rc < 0 ? rc : OK;
    }
    if (RESERVE(b, 12) < 0)
        return ERR;
    put_u8(b, SRL_TYPE_REFN);
    if (track && rt_set(&e->refs, v, b->len) < 0)
        return ERR;
    put_u8(b, is_dict ? SRL_TYPE_HASH : SRL_TYPE_ARRAY);
    if (PyList_CheckExact(v))
        n = PyList_GET_SIZE(v);
    else if (PyTuple_CheckExact(v))
        n = PyTuple_GET_SIZE(v);
    else if (PyDict_CheckExact(v))
        n = PyDict_GET_SIZE(v);
    else if ((n = PyObject_Size(v)) < 0)
        return ERR;
    put_varint(b, (uint64_t)n);
    return is_dict ? write_dict_items(e, v, depth) : write_sequence_items(e, v, depth);
}

static int
write_reference(srl_enc *e, PyObject *v, int depth)
{
    PyObject *value;
    int rc = write_backreference(e, v);
    if (rc)
        return rc < 0 ? rc : OK;
    if (RESERVE(&e->buf, 1) < 0)
        return ERR;
    put_u8(&e->buf, SRL_TYPE_REFN);
    if (rt_set(&e->refs, v, e->buf.len) < 0)
        return ERR;
    value = PyObject_GetAttr(v, s_value);
    if (!value)
        return ERR;
    rc = write_value(e, value, depth + 1, 1);
    Py_DECREF(value);
    return rc;
}

/* classify() for a value encoder.py tests with isinstance */
static int
instance_kind(PyObject *v, int *kind)
{
    *kind = classify(v);
    return *kind == BAIL ? BAIL : OK;
}

/* _BodyEncoder.write_object */
static int
write_object(srl_enc *e, PyObject *obj, int depth)
{
    PyObject *classname = NULL, *data = NULL, *attr;
    int rc, frozen, scalar, kind;

    rc = write_backreference(e, obj);
    if (rc)
        return rc < 0 ? rc : OK;

    classname = PyObject_GetAttr(obj, s_classname);
    if (!classname)
        return ERR;
    if ((rc = instance_kind(classname, &kind)) != OK)
        goto done;
    if (kind != K_STR && kind != K_BYTES) {
        rc = srl_error("class name must be text or bytes");
        goto done;
    }
    rc = ERR;
    if (!(attr = PyObject_GetAttr(obj, s_frozen)))
        goto done;
    frozen = PyObject_IsTrue(attr);
    Py_DECREF(attr);
    if (frozen < 0)
        goto done;
    if (!(data = PyObject_GetAttr(obj, s_data)))
        goto done;
    if ((rc = instance_kind(data, &kind)) != OK)
        goto done;
    /* isinstance(obj.data, (list, tuple)) also holds for the namedtuples */
    if (frozen && (e->version < 2
                   || !(kind == K_LIST || kind == K_FLOAT128 || kind == K_VSTRING
                        || (kind == K_REGEXP && PyTuple_Check(data))))) {
        rc = srl_error("a frozen object requires an array and protocol version 2 or later");
        goto done;
    }
    rc = ERR;
    if (RESERVE(&e->buf, 1) < 0)
        goto done;
    put_u8(&e->buf, frozen ? SRL_TYPE_OBJECT_FREEZE : SRL_TYPE_OBJECT);
    if ((rc = write_string(e, classname)) != OK)
        goto done;
    rc = ERR;
    if (!(attr = PyObject_GetAttr(obj, s_scalar)))
        goto done;
    scalar = PyObject_IsTrue(attr);
    Py_DECREF(attr);
    if (scalar < 0)
        goto done;
    /* K_LIST and K_DICT already exclude Float128, VString and PerlRegexp */
    if (!scalar && (kind == K_LIST || kind == K_DICT)) {
        rt_entry *ent = rt_find(&e->refs, data);
        if (rt_set(&e->refs, obj, ent ? ent->pos : e->buf.len + 1) < 0)
            goto done;
        rc = write_aggregate(e, data, kind == K_DICT, depth, 1);
    }
    else {
        if (RESERVE(&e->buf, 1) < 0)
            goto done;
        put_u8(&e->buf, SRL_TYPE_REFN);
        if (rt_set(&e->refs, obj, e->buf.len) < 0)
            goto done;
        if (data == obj)
            rc = srl_error("a blessed scalar that refers to itself cannot be encoded");
        else if (kind == K_REGEXP)
            rc = write_regexp(e, data);
        else
            rc = write_value(e, data, depth + 1, 1);
    }
done:
    Py_XDECREF(classname);
    Py_XDECREF(data);
    return rc;
}

/* _BodyEncoder.write */
static int
write_value(srl_enc *e, PyObject *v, int depth, int track)
{
    srl_buf *b = &e->buf;
    int kind;

    if (depth >= SRL_MAX_RECURSION_DEPTH)
        return srl_error("nesting exceeds the encoder limit");
    kind = classify(v);
    switch (kind) {
    case K_STR:
        return write_string(e, v);
    case K_INT:
        return write_integer(e, v);
    case K_DICT:
        return write_aggregate(e, v, 1, depth, track);
    case K_LIST:
        return write_aggregate(e, v, 0, depth, track);
    case K_NONE:
        if (RESERVE(b, 1) < 0)
            return ERR;
        put_u8(b, SRL_TYPE_UNDEF);
        return OK;
    case K_BOOL:
        if (RESERVE(b, 1) < 0)
            return ERR;
        if (e->version >= 5)
            put_u8(b, v == Py_True ? SRL_TYPE_YES : SRL_TYPE_NO);
        else
            put_u8(b, v == Py_True ? SRL_TYPE_TRUE : SRL_TYPE_FALSE);
        return OK;
    case K_FLOAT:
        return write_float(e, v);
    case K_BYTES:
        return write_string(e, v);
    case K_FLOAT128:
        return write_versioned(e, float128_bytes, v);
    case K_VSTRING:
        return write_versioned(e, vstring_bytes, v);
    case K_OBJECT:
        return write_object(e, v, depth);
    case K_REFERENCE:
        return write_reference(e, v, depth);
    case K_REGEXP:
        if (RESERVE(b, 1) < 0)
            return ERR;
        put_u8(b, SRL_TYPE_REFN);
        return write_regexp(e, v);
    case BAIL:
        return BAIL;
    default: {
        PyObject *name = PyObject_GetAttr((PyObject *)Py_TYPE(v), s_name);
        if (!name)
            return ERR;
        srl_error("unsupported Python value of type %S", name);
        Py_DECREF(name);
        return ERR;
    }
    }
}

/* ------------------------------------------------------------------ */
/* Documents                                                           */

#define ENC_RAW    0
#define ENC_SNAPPY 2
#define ENC_ZLIB   3
#define ENC_ZSTD   4

typedef struct {
    int version;
    int encoding;
    Py_buffer key;      /* key.buf is NULL when unsigned */
    int checksum_type;
} srl_options;

/* Reads the options as SrlEncoder._encode would use them. Returns BAIL for
 * anything SrlEncoder.__init__ would not have accepted, so that pure
 * Python decides what happens. */
static int
load_options(PyObject *self, srl_options *o)
{
    PyObject *v;
    long n;
    int overflow;

    memset(o, 0, sizeof *o);
    if (!(v = PyObject_GetAttr(self, s_protocol_version)))
        goto bail;
    n = PyLong_CheckExact(v) ? PyLong_AsLongAndOverflow(v, &overflow) : 0;
    Py_DECREF(v);
    if (n < 1 || n > 7)
        goto bail;
    o->version = (int)n;

    if (!(v = PyObject_GetAttr(self, s_compression)))
        goto bail;
    if (!PyUnicode_CheckExact(v))
        o->encoding = -1;
    else if (PyUnicode_Compare(v, s_raw) == 0)
        o->encoding = ENC_RAW;
    else if (PyUnicode_Compare(v, s_snappy) == 0)
        o->encoding = ENC_SNAPPY;
    else if (PyUnicode_Compare(v, s_zlib) == 0)
        o->encoding = ENC_ZLIB;
    else if (PyUnicode_Compare(v, s_zstd) == 0)
        o->encoding = ENC_ZSTD;
    else
        o->encoding = -1;
    Py_DECREF(v);
    if (o->encoding < 0)
        goto bail;

    if (!(v = PyObject_GetAttr(self, s_checksum_key)))
        goto bail;
    if (v == Py_None) {
        Py_DECREF(v);
        return OK;
    }
    if (!PyBytes_CheckExact(v) || PyBytes_GET_SIZE(v) != 16
            || PyObject_GetBuffer(v, &o->key, PyBUF_SIMPLE) < 0) {
        Py_DECREF(v);
        goto bail;
    }
    Py_DECREF(v);

    if (!(v = PyObject_GetAttr(self, s_checksum_type)))
        goto bail;
    n = PyLong_CheckExact(v) ? PyLong_AsLongAndOverflow(v, &overflow) : -1;
    Py_DECREF(v);
    if (n < 0 || n > 2)
        goto bail;
    o->checksum_type = (int)n;
    return OK;

bail:
    PyErr_Clear();
    if (o->key.buf) {
        PyBuffer_Release(&o->key);
        o->key.buf = NULL;
    }
    return BAIL;
}

/* Calls a Python codec helper on the body; returns its bytes. */
static PyObject *
compress_with(PyObject *helper, const srl_buf *body)
{
    PyObject *data = PyBytes_FromStringAndSize((const char *)body->data, (Py_ssize_t)body->len);
    PyObject *result;
    if (!data)
        return NULL;
    result = PyObject_CallOneArg(helper, data);
    Py_DECREF(data);
    return result;
}

/* SrlEncoder._compress: replaces the contents of payload (which holds the
 * body) with the compressed form and its length prefixes. */
static int
compress_body(const srl_options *o, srl_buf *body, srl_buf *payload)
{
    if (o->encoding == ENC_SNAPPY) {
        uint64_t max = 32 + (uint64_t)body->len + body->len / 6;
        uint32_t written;
        void *workmem;
        if (body->len > UINT32_MAX || max > UINT32_MAX)
            return srl_error("document too large for snappy");
        if (RESERVE(payload, 10 + max) < 0)
            return ERR;
        if (!(workmem = PyMem_Malloc(CSNAPPY_WORKMEM_BYTES))) {
            PyErr_NoMemory();
            return ERR;
        }
        /* Compress after room for the length prefix, then move it down
         * once the length is known. */
        csnappy_compress((const char *)body->data, (uint32_t)body->len,
                         (char *)payload->data + 10, &written, workmem,
                         CSNAPPY_WORKMEM_BYTES_POWER_OF_TWO);
        PyMem_Free(workmem);
        put_varint(payload, written);
        memmove(payload->data + payload->len, payload->data + 10, written);
        payload->len += written;
        return OK;
    }
    else {
        PyObject *compressed = compress_with(o->encoding == ENC_ZLIB ? zlib_compress : zstd_compress, body);
        Py_buffer view;
        int rc;
        if (!compressed)
            return ERR;
        if (PyObject_GetBuffer(compressed, &view, PyBUF_SIMPLE) < 0) {
            Py_DECREF(compressed);
            return ERR;
        }
        rc = RESERVE(payload, 20 + (size_t)view.len);
        if (rc == OK) {
            if (o->encoding == ENC_ZLIB)
                put_varint(payload, body->len);
            put_varint(payload, (uint64_t)view.len);
            memcpy(payload->data + payload->len, view.buf, (size_t)view.len);
            payload->len += (size_t)view.len;
        }
        PyBuffer_Release(&view);
        Py_DECREF(compressed);
        return rc;
    }
}

static int
encode_document(const srl_options *o, PyObject *value, PyObject *header_data, PyObject **out)
{
    srl_buf header = {0}, payload = {0};
    srl_enc body;
    const srl_buf *final;
    int rc = ERR;

    memset(&body, 0, sizeof body);
    if (RESERVE(&header, 16) < 0)
        goto done;
    if (o->version < 3)
        memcpy(header.data, "=srl", 4);
    else
        memcpy(header.data, "=\xf3rl", 4);
    header.len = 4;
    put_u8(&header, (unsigned int)((o->encoding << 4) | o->version | (o->key.buf ? 0x80 : 0)));
    if (header_data == Py_None) {
        put_u8(&header, 0);
    }
    else {
        srl_enc meta;
        if (o->version < 2) {
            srl_error("header user data requires protocol version 2 or later");
            goto done;
        }
        memset(&meta, 0, sizeof meta);
        meta.version = o->version;
        meta.first_offset = 1;
        rc = write_value(&meta, header_data, 0, 1);
        if (rc == OK) {
            rc = RESERVE(&header, 11 + meta.buf.len);
            if (rc == OK) {
                put_varint(&header, 1 + (uint64_t)meta.buf.len);
                put_u8(&header, 1);
                memcpy(header.data + header.len, meta.buf.data, meta.buf.len);
                header.len += meta.buf.len;
            }
        }
        enc_free(&meta);
        if (rc != OK)
            goto done;
        rc = ERR;
    }

    /* V1 offsets count from the start of the document; later versions
     * count from one before the body. */
    body.version = o->version;
    body.first_offset = o->version == 1 ? header.len : 1;
    if ((rc = write_value(&body, value, 0, 1)) != OK)
        goto done;
    rc = ERR;
    /* Drop the tables before compressing: they can be large. */
    rt_clear(&body.refs);
    kt_clear(&body.keys_str);
    kt_clear(&body.keys_bytes);
    Py_CLEAR(body.keys_other);

    final = &body.buf;
    if (o->encoding != ENC_RAW) {
        if (compress_body(o, &body.buf, &payload) < 0)
            goto done;
        final = &payload;
    }

    {
        size_t tag_length = 0, total = header.len + final->len;
        unsigned char lenbuf[10];
        srl_buf length = {lenbuf, 0, sizeof lenbuf};
        unsigned char *p;
        PyObject *result;

        if (o->key.buf) {
            tag_length = o->checksum_type == 0 ? 8 : 16;
            put_varint(&length, final->len);
            total += 2 + tag_length + length.len;
        }
        if (total > (size_t)PY_SSIZE_T_MAX) {
            PyErr_NoMemory();
            goto done;
        }
        result = PyBytes_FromStringAndSize(NULL, (Py_ssize_t)total);
        if (!result)
            goto done;
        p = (unsigned char *)PyBytes_AS_STRING(result);
        memcpy(p, header.data, header.len);
        p += header.len;
        if (o->key.buf) {
            srl_siphash_ctx ctx;
            unsigned char *tag;
            *p++ = (unsigned char)o->checksum_type;
            *p++ = (unsigned char)tag_length;
            tag = p;
            p += tag_length;
            memcpy(p, length.data, length.len);
            p += length.len;
            memcpy(p, final->data, final->len);
            srl_siphash_init(&ctx, (const U8 *)o->key.buf, (U8)o->checksum_type);
            srl_siphash_update(&ctx, (const U8 *)PyBytes_AS_STRING(result), (size_t)(tag - (unsigned char *)PyBytes_AS_STRING(result)));
            srl_siphash_update(&ctx, tag + tag_length, length.len + final->len);
            if (o->checksum_type == SRL_CHECKSUM_VERSION_SIPHASH_2_4_64) {
                srl_u64 h = srl_siphash_final64(&ctx);
                unsigned int i;
                for (i = 0; i < 8; i++)
                    tag[i] = (unsigned char)(h >> (8 * i));
            }
            else {
                srl_siphash_final128(&ctx, tag);
            }
        }
        else if (final->len) {
            memcpy(p, final->data, final->len);
        }
        *out = result;
        rc = OK;
    }
done:
    PyMem_Free(header.data);
    PyMem_Free(payload.data);
    enc_free(&body);
    return rc;
}

PyObject *
csereal_encode(PyObject *module, PyObject *const *args, Py_ssize_t nargs)
{
    PyObject *self, *value, *header_data = Py_None, *result = NULL;
    srl_options o;
    int rc;

    if (!SrlError) {
        PyErr_SetString(PyExc_RuntimeError, "sereal._csereal.setup_encoder() was not called");
        return NULL;
    }
    if (nargs < 2 || nargs > 3) {
        PyErr_SetString(PyExc_TypeError, "encode(encoder, value, header_data=None)");
        return NULL;
    }
    self = args[0];
    value = args[1];
    if (nargs == 3)
        header_data = args[2];

    rc = load_options(self, &o);
    if (rc == OK) {
        rc = encode_document(&o, value, header_data, &result);
        if (o.key.buf)
            PyBuffer_Release(&o.key);
    }
    if (rc == BAIL) {
        PyErr_Clear();
        return PyObject_CallFunctionObjArgs(pure_encode, self, value, header_data, NULL);
    }
    return rc == OK ? result : NULL;
}

PyObject *
csereal_setup_encoder(PyObject *module, PyObject *args)
{
    PyObject *err, *pobj, *pref, *f128, *vstr, *pre, *pattern, *pure,
        *f128_fn, *vstr_fn, *re_fn, *zlib_fn, *zstd_fn;
    if (!PyArg_ParseTuple(args, "OOOOOOOOOOOOO:setup_encoder", &err, &pobj, &pref,
                          &f128, &vstr, &pre, &pattern, &pure, &f128_fn, &vstr_fn,
                          &re_fn, &zlib_fn, &zstd_fn))
        return NULL;
    if (!PyType_Check(pobj) || !PyType_Check(pref) || !PyType_Check(f128)
            || !PyType_Check(vstr) || !PyType_Check(pre) || !PyType_Check(pattern)) {
        PyErr_SetString(PyExc_TypeError, "setup_encoder() needs the value classes");
        return NULL;
    }
#define SET_GLOBAL(g, v) do { Py_INCREF(v); Py_XSETREF(g, v); } while (0)
    SET_GLOBAL(SrlError, err);
    SET_GLOBAL(PerlObjectType, pobj);
    SET_GLOBAL(PerlReferenceType, pref);
    SET_GLOBAL(Float128Type, f128);
    SET_GLOBAL(VStringType, vstr);
    SET_GLOBAL(PerlRegexpType, pre);
    SET_GLOBAL(PatternType, pattern);
    SET_GLOBAL(pure_encode, pure);
    SET_GLOBAL(float128_bytes, f128_fn);
    SET_GLOBAL(vstring_bytes, vstr_fn);
    SET_GLOBAL(regexp_parts, re_fn);
    SET_GLOBAL(zlib_compress, zlib_fn);
    SET_GLOBAL(zstd_compress, zstd_fn);
#undef SET_GLOBAL
    Py_RETURN_NONE;
}

int
csereal_encoder_init(void)
{
#define INTERN(var, text) \
    if (!(var = PyUnicode_InternFromString(text))) return -1
    INTERN(s_protocol_version, "protocol_version");
    INTERN(s_compression, "compression");
    INTERN(s_checksum_key, "checksum_key");
    INTERN(s_checksum_type, "checksum_type");
    INTERN(s_value, "value");
    INTERN(s_classname, "classname");
    INTERN(s_data, "data");
    INTERN(s_frozen, "frozen");
    INTERN(s_scalar, "scalar");
    INTERN(s_class, "__class__");
    INTERN(s_items, "items");
    INTERN(s_encode, "encode");
    INTERN(s_utf8, "utf-8");
    INTERN(s_name, "__name__");
    INTERN(s_raw, "raw");
    INTERN(s_snappy, "snappy");
    INTERN(s_zlib, "zlib");
    INTERN(s_zstd, "zstd");
#undef INTERN
    return 0;
}
