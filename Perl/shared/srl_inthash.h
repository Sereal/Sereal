/*    srl_inthash.h
 *
 *    Copyright (C) 2026 by Larry Wall and others
 *
 *    You may distribute under the terms of either the GNU General Public
 *    License or the Artistic License, as specified in the README file.
 */

/* A hash table keyed by integers, usually addresses, for code that maps
 * objects to data without the cost of string keys. It replaces the
 * separately chained pointer tables that core and several XS modules
 * carry, which allocate every entry.
 *
 * The entries sit in a dense array in insertion order, apart from
 * deletions, which move the last entry into the gap. A table of up to
 * SRL_INTHASH_SCAN_MAX entries has nothing else: lookups scan the entries,
 * which for one or two keys is cheaper than hashing. A larger table adds an
 * index, open addressed with linear probing. Each index slot is 32 bits:
 * the low bits hold the entry number plus one and the spare high bits a
 * tag from the key's hash. Most probes that reach another key are
 * rejected on the tag without loading its entry, and a lookup of a
 * missing key usually touches only the index.
 *
 * Storing and deleting allocate nothing unless an array grows. Deletion
 * shifts the rest of the probe run back over the emptied index slot
 * rather than leaving a tombstone, so a table that stores and deletes for
 * ever keeps short probes without rebuilding. Clearing a table that has
 * grown large after a much smaller last use frees its arrays, so a table
 * reused for many small jobs does not keep the memory of one big one.
 *
 * This is a bundled copy of inthash.h, with the INTHASH_ and inthash_
 * prefixes and the include guard renamed as that file asks of bundled
 * copies, so it cannot clash with a perl that provides the original.
 * To update it, take the new inthash.h and repeat the renames; the only
 * other change is the default for SRL_INTHASH_INLINE below, which uses
 * Sereal's own inline declaration.
 *
 * Usage rules:
 *
 *  - An entry pointer from srl_inthash_find, srl_inthash_lvalue or srl_inthash_store
 *    stays valid only until the next change to the table's keys: storing
 *    a new key, deleting, clearing or freeing it. Changing the value of an
 *    existing key moves nothing.
 *  - While iterating, the caller can change values, including through the
 *    entry it was given, and can delete the entry the iterator returned
 *    last. Any other change to the keys is an error. DEBUGGING builds
 *    check this, as do modules that define SRL_INTHASH_CHECK_ITERATION before
 *    including this file.
 *  - The table does not own its values. A caller that keeps references in
 *    it releases them before srl_inthash_clear or srl_inthash_free.
 *  - A thread clone rebuilds the table by iterating the original, since
 *    cloned keys are usually new addresses.
 */

#ifndef SRL_INTHASH_H_
#define SRL_INTHASH_H_

#if defined(DEBUGGING) && !defined(SRL_INTHASH_CHECK_ITERATION)
#  define SRL_INTHASH_CHECK_ITERATION
#endif

#ifndef SRL_INTHASH_INLINE
#  include "srl_inline.h"
#  define SRL_INTHASH_INLINE SRL_STATIC_INLINE
#endif

typedef struct srl_inthash_entry {
    UV          key;
    void        *value;
} SRL_INTHASH_ENTRY_t;

typedef struct srl_inthash {
    U32         *index;         /* 2**bits slots, 0 is empty; NULL while small */
    SRL_INTHASH_ENTRY_t *entries;
    UV          items;          /* entries in use */
    UV          allocated;      /* entries allocated */
    UV          limit;          /* rebuild the index before items exceed this;
                                 * without an index, the size reserved */
    UV          seed;
    U32         mask;           /* index slots - 1 */
    U32         high;           /* ~mask, the tag bits of a slot */
    U32         bits;           /* log2 of the index slots */
    U32         shift;          /* picks the home slot from the hash */
    U32         generation;     /* counts added and removed keys */
    U8          small_clears;   /* clears in a row that used little of the index */
} SRL_INTHASH_t;

typedef struct srl_inthash_iter {
    SRL_INTHASH_t   *table;
    UV          next;           /* entry to examine next */
    UV          last_key;       /* key of the entry returned last */
    U32         generation;     /* the table's, as last checked */
    bool        have_last;
} SRL_INTHASH_ITER_t;

/* Up to this many entries, lookups scan the entries and there is no
 * index. Probing an index costs about as much as scanning two entries,
 * so a larger scan pays only when lookups hit the same position each
 * time; when the position varies, the exit mispredicts. */
#ifndef SRL_INTHASH_SCAN_MAX
#  define SRL_INTHASH_SCAN_MAX 2
#endif

/* An index starts at 64 slots, room for 48 entries. With fewer slots,
 * two keys of a three-key table share a home slot about one time in
 * five, and when lookups alternate between keys the extra probe
 * mispredicts. At 64 slots that drops to about one in twenty, for 256
 * bytes of index. */
#define SRL_INTHASH_MIN_BITS 6

/* The index can grow to 2**31 slots, so a table holds at most about
 * 1.6 billion entries. */
#define SRL_INTHASH_MAX_BITS 31

/* Clearing frees the arrays of a table whose index has more slots than
 * this after SRL_INTHASH_SHRINK_AFTER uses in a row, each filling at most a
 * sixteenth of them. Waiting for several keeps a stream that alternates
 * large and small jobs from rebuilding the large table every time. */
#ifndef SRL_INTHASH_KEEP_SLOTS
#  define SRL_INTHASH_KEEP_SLOTS 4096
#endif
#ifndef SRL_INTHASH_SHRINK_AFTER
#  define SRL_INTHASH_SHRINK_AFTER 8
#endif

SRL_INTHASH_INLINE void
srl_inthash_too_large(void)
{
    dTHX;
    croak("panic: inthash table cannot grow further");
}

SRL_INTHASH_INLINE void
srl_inthash_memory_wrap(void)
{
#ifdef croak_memory_wrap
    croak_memory_wrap();
#else
    dTHX;
    croak("%s", PL_memory_wrap);
#endif
}

/* A slot the table knows is present was not found. */
SRL_INTHASH_INLINE void
srl_inthash_corrupt(void)
{
    dTHX;
    croak("panic: inthash index is corrupt");
}

/* The golden ratio, as a multiplier that spreads each bit of its operand
 * into the higher bits of the product. The 64-bit one is built from
 * halves because older perls and compilers lack UINT64_C. */
#define SRL_INTHASH_GOLDEN_32 0x9e3779b9U
#if UVSIZE == 8
#  define SRL_INTHASH_GOLDEN_UV (((UV)0x9e3779b9U << 32) | (UV)0x7f4a7c15U)
#else
#  define SRL_INTHASH_GOLDEN_UV ((UV)SRL_INTHASH_GOLDEN_32)
#endif

/* A value mixed into every table's seed. Perl 5.34 and later keep the
 * interpreter's random hash seed in words this can read. A bundled copy
 * for older perls can define this before including the file. */
#ifndef SRL_INTHASH_GLOBAL_SEED
#  ifdef PERL_HASH_SEED_WORDS
#    define SRL_INTHASH_GLOBAL_SEED ((UV)PL_hash_seed_w[0])
#  else
#    define SRL_INTHASH_GLOBAL_SEED 0
#  endif
#endif

/* Linear probing needs a hash that spreads nearby keys, since addresses
 * share their low bits and cluster. One multiply by the golden ratio
 * spreads each key bit upwards, and the home slot comes from the top
 * bits of the product. Fibonacci hashing, as this is, spreads runs and
 * strides of keys almost evenly there, where the low bits of the product
 * would cluster.
 *
 * A perl with 64-bit integers but 32-bit pointers folds the key to 32
 * bits first, since a 64-bit multiply is slow there and addresses fit in
 * 32 bits anyway. The full key is still compared on lookup, so the fold
 * costs only collisions between keys that differ above bit 31.
 *
 * The seed varies the layout between tables and between runs. It does
 * not protect a table from keys chosen to collide; a single multiply is
 * too weak for that whatever the seed. Code that takes keys from
 * untrusted input must bound them, as decoders do by input length. */
#if UVSIZE == 8 && PTRSIZE == 8
typedef UV SRL_INTHASH_HASH_t;
#  define SRL_INTHASH_HASH_BITS 64
#else
typedef U32 SRL_INTHASH_HASH_t;
#  define SRL_INTHASH_HASH_BITS 32
#endif

SRL_INTHASH_INLINE SRL_INTHASH_HASH_t
srl_inthash_hash(const SRL_INTHASH_t *table, UV key)
{
    UV x = key ^ table->seed;
#if UVSIZE == 8 && PTRSIZE == 8
    return x * SRL_INTHASH_GOLDEN_UV;
#else
    U32 y;
#  if UVSIZE == 8
    y = (U32)x ^ (U32)(x >> 32);
#  else
    y = (U32)x;
#  endif
    return y * SRL_INTHASH_GOLDEN_32;
#endif
}

/* A table's seed mixes its address with the global seed, over the full
 * width of a UV. */
SRL_INTHASH_INLINE UV
srl_inthash_seed_for(const SRL_INTHASH_t *table)
{
    UV x = PTR2UV(table) ^ SRL_INTHASH_GLOBAL_SEED;
    x *= SRL_INTHASH_GOLDEN_UV;
    return x ^ (x >> (UVSIZE * 4));
}

/* The index stays at most three quarters full. A module that values
 * lookup speed over memory can define SRL_INTHASH_HALF_LOAD to keep it at
 * most half full, which shortens probes for random and widely strided
 * keys. */
SRL_INTHASH_INLINE UV
srl_inthash_limit_for(U32 bits)
{
    const UV slots = (UV)1 << bits;
#ifdef SRL_INTHASH_HALF_LOAD
    return slots / 2;
#else
    return slots - slots / 4;
#endif
}

/* The fewest index bits that hold size entries. */
SRL_INTHASH_INLINE U32
srl_inthash_bits_for(UV size)
{
    U32 bits = SRL_INTHASH_MIN_BITS;
    while (srl_inthash_limit_for(bits) < size) {
        if (++bits > SRL_INTHASH_MAX_BITS)
            srl_inthash_too_large();
    }
    return bits;
}

/* A multiplicative hash mixes best into the top bits of its product, so
 * those choose the home slot. The tag needs other bits of the hash, in
 * the bits of a slot above the entry number. A 64-bit product has the
 * low half to spare, so its tag bits come straight from there under a
 * stored mask. A 32-bit hash has none, so the bits below the home slot
 * are shifted up into place. Each lookup computes both, so the table
 * stores the shift and the mask rather than derive them from bits. */
SRL_INTHASH_INLINE U32
srl_inthash_home(const SRL_INTHASH_t *table, SRL_INTHASH_HASH_t hash)
{
    return (U32)(hash >> table->shift);
}

SRL_INTHASH_INLINE U32
srl_inthash_tag(const SRL_INTHASH_t *table, SRL_INTHASH_HASH_t hash)
{
#if SRL_INTHASH_HASH_BITS == 64
    return (U32)hash & table->high;
#else
    return hash << table->bits;
#endif
}

SRL_INTHASH_INLINE UV
srl_inthash_slot_entry(const SRL_INTHASH_t *table, U32 slot)
{
    return (UV)(slot & table->mask) - 1;
}

/* Returns the position of the index slot holding exactly slot, searching
 * from hash's home slot. The slot must be present. Earlier slots in the
 * probe may have been cleared, so the search cannot stop at an empty
 * one, and it is bounded so a corrupt index panics instead of looping. */
SRL_INTHASH_INLINE U32
srl_inthash_index_locate(const SRL_INTHASH_t *table, SRL_INTHASH_HASH_t hash, U32 slot)
{
    U32 pos = srl_inthash_home(table, hash);
    U32 left = table->mask;
    while (table->index[pos] != slot) {
        if (!left--)
            srl_inthash_corrupt();
        pos = (pos + 1) & table->mask;
    }
    return pos;
}

SRL_INTHASH_INLINE void
srl_inthash_index_insert(SRL_INTHASH_t *table, SRL_INTHASH_HASH_t hash, UV entry)
{
    U32 pos = srl_inthash_home(table, hash);
    while (table->index[pos])
        pos = (pos + 1) & table->mask;
    table->index[pos] = srl_inthash_tag(table, hash) | (U32)(entry + 1);
}

/* Replaces the index with one of 2**bits slots and refills it from the
 * entries. The new index is allocated before the table changes, so a
 * failed allocation leaves the table as it was. */
SRL_INTHASH_INLINE void
srl_inthash_index_build(SRL_INTHASH_t *table, U32 bits)
{
    U32 *index;
    UV i;
    if (bits > SRL_INTHASH_MAX_BITS)
        srl_inthash_too_large();
    Newxz(index, (UV)1 << bits, U32);
    Safefree(table->index);
    table->index = index;
    table->bits = bits;
    table->shift = SRL_INTHASH_HASH_BITS - bits;
    table->mask = (U32)(((UV)1 << bits) - 1);
    table->high = ~table->mask;
    table->limit = srl_inthash_limit_for(bits);
    for (i = 0; i < table->items; ++i)
        srl_inthash_index_insert(table, srl_inthash_hash(table, table->entries[i].key), i);
}

/* Returns a table with room for at least size entries before it grows.
 * The constructor allocates only the table itself: the first store
 * allocates the room reserved. A failed allocation there leaves the
 * table, which the caller already owns, as it was, whereas a failure
 * here after a first allocation would leak it. */
SRL_INTHASH_INLINE SRL_INTHASH_t *
srl_inthash_new_size(UV size)
{
    SRL_INTHASH_t *table;

    /* Refuse a size that the first store could not allocate. */
    if (size > SRL_INTHASH_SCAN_MAX)
        (void)srl_inthash_bits_for(size);
    if (size > UV_MAX / sizeof(SRL_INTHASH_ENTRY_t))
        srl_inthash_memory_wrap();

    Newxz(table, 1, SRL_INTHASH_t);
    table->seed = srl_inthash_seed_for(table);
    table->limit = size;
    return table;
}

SRL_INTHASH_INLINE SRL_INTHASH_t *
srl_inthash_new(void)
{
    return srl_inthash_new_size(0);
}

SRL_INTHASH_INLINE UV
srl_inthash_count(const SRL_INTHASH_t *table)
{
    return table->items;
}

/* Returns the position of key in the entries, or table->items if it is
 * absent. Only for a table without an index. The scan always runs to the
 * end and selects the match arithmetically: where a hit lies varies from
 * lookup to lookup, so a branch on it would mispredict. */
SRL_INTHASH_INLINE UV
srl_inthash_scan(const SRL_INTHASH_t *table, UV key)
{
    UV i, found = table->items;
    for (i = 0; i < table->items; ++i)
        found ^= (found ^ i) & ((UV)0 - (UV)(table->entries[i].key == key));
    return found;
}

/* Probes for key. Returns its entry, or NULL with *posp set to the empty
 * slot where the probe ended, which is where key belongs if the index
 * does not change first. On a hit *posp is the slot holding key.
 *
 * XORing a slot with the probe's tag leaves the entry number plus one
 * when the tags match, and a value above the mask when they differ. An
 * empty slot leaves the tag itself, which could pass for an entry number
 * only if the tag were 0, and then it is 0, which no entry number plus
 * one is. So one compare both rejects other tags and decodes the entry.
 * It has to compare against the mask: testing that no tag bits remain
 * would accept an empty slot whose tag is just the bit above the mask,
 * since one less than that is the mask itself. */
SRL_INTHASH_INLINE SRL_INTHASH_ENTRY_t *
srl_inthash_index_probe(const SRL_INTHASH_t *table, UV key, SRL_INTHASH_HASH_t hash, U32 *posp)
{
    const U32 tag = srl_inthash_tag(table, hash);
    const U32 mask = table->mask;
    U32 pos = srl_inthash_home(table, hash);
    for (;;) {
        const U32 slot = table->index[pos];
        const U32 e = slot ^ tag;
        if (e - 1 < mask) {
            SRL_INTHASH_ENTRY_t * const entry = &table->entries[e - 1];
            if (entry->key == key) {
                *posp = pos;
                return entry;
            }
        }
        else if (!slot) {
            *posp = pos;
            return NULL;
        }
        pos = (pos + 1) & mask;
    }
}

/* Returns the entry for key, or NULL. */
SRL_INTHASH_INLINE SRL_INTHASH_ENTRY_t *
srl_inthash_find(SRL_INTHASH_t *table, UV key)
{
    U32 pos;
    if (!table->index) {
        const UV i = srl_inthash_scan(table, key);
        return i < table->items ? &table->entries[i] : NULL;
    }
    return srl_inthash_index_probe(table, key, srl_inthash_hash(table, key), &pos);
}

/* Returns the value for key, or NULL. Use srl_inthash_find to tell a NULL
 * value from a missing key. */
SRL_INTHASH_INLINE void *
srl_inthash_fetch(SRL_INTHASH_t *table, UV key)
{
    SRL_INTHASH_ENTRY_t * const entry = srl_inthash_find(table, key);
    return entry ? entry->value : NULL;
}

/* Returns the entry for key, adding the key with a NULL value if it is
 * new. Sets *is_new to say which, when is_new is not NULL. One probe
 * serves both the lookup and the insertion. */
SRL_INTHASH_INLINE SRL_INTHASH_ENTRY_t *
srl_inthash_lvalue(SRL_INTHASH_t *table, UV key, bool *is_new)
{
    SRL_INTHASH_HASH_t hash = 0;
    U32 pos = 0;
    SRL_INTHASH_ENTRY_t *entry;

    if (table->index) {
        hash = srl_inthash_hash(table, key);
        entry = srl_inthash_index_probe(table, key, hash, &pos);
        if (entry) {
            if (is_new)
                *is_new = FALSE;
            return entry;
        }
    }
    else {
        const UV i = srl_inthash_scan(table, key);
        if (i < table->items) {
            if (is_new)
                *is_new = FALSE;
            return &table->entries[i];
        }
    }

    /* A new key. Make room before changing anything, so a failed
     * allocation leaves the table as it was. The entries grow by half
     * again. A small table gains an index when it outgrows scanning, and
     * an index doubles when the new key would pass its load limit. */
    if (table->items == table->allocated) {
        SRL_INTHASH_ENTRY_t *entries = table->entries;
        UV size;
        if (!table->allocated) {
            /* The first store, which allocates any room reserved. */
            size = table->limit > 4 ? table->limit : 4;
        }
        else {
            UV more = table->allocated / 2;
            if (more < 4)
                more = 4;
            if (table->allocated > UV_MAX / sizeof(SRL_INTHASH_ENTRY_t) - more)
                srl_inthash_memory_wrap();
            size = table->allocated + more;
        }
        Renew(entries, size, SRL_INTHASH_ENTRY_t);
        table->entries = entries;
        table->allocated = size;
    }
    if (table->index) {
        /* The probe found the slot for the new key, unless the index has
         * to be rebuilt first. */
        if (table->items >= table->limit) {
            srl_inthash_index_build(table, table->bits + 1);
            srl_inthash_index_insert(table, hash, table->items);
        }
        else
            table->index[pos] = srl_inthash_tag(table, hash) | (U32)(table->items + 1);
    }
    else if (table->items >= SRL_INTHASH_SCAN_MAX || table->limit > SRL_INTHASH_SCAN_MAX) {
        /* The table has outgrown scanning, or reserved more than a scan
         * holds. Index the existing entries, then the new one. */
        const UV want = table->items + 1 > table->limit
                      ? table->items + 1 : table->limit;
        srl_inthash_index_build(table, srl_inthash_bits_for(want));
        srl_inthash_index_insert(table, srl_inthash_hash(table, key), table->items);
    }
    entry = &table->entries[table->items];
    entry->key = key;
    entry->value = NULL;
    table->items++;
    table->generation++;
    if (is_new)
        *is_new = TRUE;
    return entry;
}

/* Sets the value for key, adding the key if it is new, and returns its
 * entry. */
SRL_INTHASH_INLINE SRL_INTHASH_ENTRY_t *
srl_inthash_store(SRL_INTHASH_t *table, UV key, void *value)
{
    SRL_INTHASH_ENTRY_t * const entry = srl_inthash_lvalue(table, key, NULL);
    entry->value = value;
    return entry;
}

/* Empties index slot hole and closes the gap. Each later slot in the
 * probe run moves back into the hole unless its home slot lies after the
 * hole, where moving it would put it before the start of its own probe. */
SRL_INTHASH_INLINE void
srl_inthash_index_remove(SRL_INTHASH_t *table, U32 hole)
{
    const U32 mask = table->mask;
    U32 pos = hole;
    for (;;) {
        U32 slot, home;
        pos = (pos + 1) & mask;
        slot = table->index[pos];
        if (!slot)
            break;
        home = srl_inthash_home(table, srl_inthash_hash(table,
                   table->entries[srl_inthash_slot_entry(table, slot)].key));
        if (((pos - home) & mask) >= ((pos - hole) & mask)) {
            table->index[hole] = slot;
            hole = pos;
        }
    }
    table->index[hole] = 0;
}

/* Removes key. Returns whether it was present, and stores its value in
 * *valuep when valuep is not NULL. */
SRL_INTHASH_INLINE bool
srl_inthash_delete(SRL_INTHASH_t *table, UV key, void **valuep)
{
    UV entry, last;
    if (table->index) {
        U32 pos;
        const SRL_INTHASH_ENTRY_t * const found
            = srl_inthash_index_probe(table, key, srl_inthash_hash(table, key), &pos);
        if (!found)
            return FALSE;
        entry = (UV)(found - table->entries);
        srl_inthash_index_remove(table, pos);
    }
    else {
        entry = srl_inthash_scan(table, key);
        if (entry == table->items)
            return FALSE;
    }
    if (valuep)
        *valuep = table->entries[entry].value;

    /* Keep the entries dense: move the last one into the gap. Its index
     * slot holds its tag and entry number, so find it by that value
     * rather than by comparing keys. */
    last = table->items - 1;
    if (entry != last) {
        if (table->index) {
            const SRL_INTHASH_HASH_t hash = srl_inthash_hash(table, table->entries[last].key);
            const U32 tag = srl_inthash_tag(table, hash);
            const U32 pos = srl_inthash_index_locate(table, hash, tag | (U32)(last + 1));
            table->index[pos] = tag | (U32)(entry + 1);
        }
        table->entries[entry] = table->entries[last];
    }
    table->items--;
    table->generation++;
    return TRUE;
}

/* Empties a table that has entries or a large index, for srl_inthash_clear
 * below. */
SRL_INTHASH_INLINE void
srl_inthash_clear_used(SRL_INTHASH_t *table)
{
    /* Two, so a walk cannot mistake a clear for deleting its current
     * entry. An empty table has nothing a walk could notice. */
    if (table->items)
        table->generation += 2;
    if (table->index) {
        const UV slots = (UV)table->mask + 1;
        const bool small = slots > SRL_INTHASH_KEEP_SLOTS && table->items <= slots / 16;
        table->small_clears = small ? table->small_clears + 1 : 0;
        if (small && table->small_clears >= SRL_INTHASH_SHRINK_AFTER) {
            table->small_clears = 0;
            Safefree(table->index);
            Safefree(table->entries);
            table->index = NULL;
            table->entries = NULL;
            table->allocated = 0;
            table->bits = table->mask = table->high = table->shift = 0;
            table->limit = 0;
        }
        else if (table->items < slots / 32) {
            /* Each entry's slot holds its tag and number. */
            UV i;
            for (i = 0; i < table->items; ++i) {
                const SRL_INTHASH_HASH_t hash = srl_inthash_hash(table, table->entries[i].key);
                table->index[srl_inthash_index_locate(table, hash,
                    srl_inthash_tag(table, hash) | (U32)(i + 1))] = 0;
            }
        }
        else
            Zero(table->index, slots, U32);
    }
    table->items = 0;
}

/* Removes every entry. A table that has grown past SRL_INTHASH_KEEP_SLOTS
 * frees its arrays and starts small again after SRL_INTHASH_SHRINK_AFTER
 * clears in a row that each found at most a sixteenth of its index in
 * use; this only frees memory. Otherwise the arrays are kept, and only
 * the index slots in use are cleared when few are.
 *
 * An empty clear of a large table counts towards freeing it too, so a
 * table that once held many keys and afterwards is only cleared empty
 * does not keep its arrays for good.
 *
 * Callers often clear tables they never used, so the test for that sits
 * here, small enough to inline, while compilers tend to call the rest
 * out of line. Without an index the mask is 0, so an unused table costs
 * two compares. Clearing an empty table changes nothing a walk could
 * notice, so it does not count as a change. */
SRL_INTHASH_INLINE void
srl_inthash_clear(SRL_INTHASH_t *table)
{
    if (table->items || table->mask >= SRL_INTHASH_KEEP_SLOTS)
        srl_inthash_clear_used(table);
}

SRL_INTHASH_INLINE void
srl_inthash_free(SRL_INTHASH_t *table)
{
    if (!table)
        return;
    Safefree(table->index);
    Safefree(table->entries);
    Safefree(table);
}

/* Iteration walks the entries in order. Deleting the entry returned last
 * moves the final entry, which the walk has not reached, into its place,
 * so the walk looks at that position again. */
SRL_INTHASH_INLINE void
srl_inthash_iter_init(SRL_INTHASH_t *table, SRL_INTHASH_ITER_t *iter)
{
    iter->table = table;
    iter->next = 0;
    iter->last_key = 0;
    iter->generation = table->generation;
    iter->have_last = FALSE;
}

/* Returns the next entry, or NULL when the walk is complete. */
SRL_INTHASH_INLINE SRL_INTHASH_ENTRY_t *
srl_inthash_iter_next(SRL_INTHASH_ITER_t *iter)
{
    SRL_INTHASH_t * const table = iter->table;
#ifdef SRL_INTHASH_CHECK_ITERATION
    if (table->generation != iter->generation) {
        const bool deleted_last
            = iter->have_last && !srl_inthash_find(table, iter->last_key);
        if (table->generation != iter->generation + 1 || !deleted_last) {
            dTHX;
            croak("panic: inthash table changed during iteration");
        }
        iter->generation = table->generation;
    }
#endif
    if (iter->have_last && iter->next < table->items
        && table->entries[iter->next].key == iter->last_key)
        iter->next++;
    if (iter->next >= table->items) {
        iter->have_last = FALSE;
        return NULL;
    }
    iter->have_last = TRUE;
    iter->last_key = table->entries[iter->next].key;
    return &table->entries[iter->next];
}

#endif /* SRL_INTHASH_H_ */
