#pragma once

#include <base/types.h>
#include <base/arena.h>

// Helper Macros (internal use)

#ifdef __cplusplus
extern "C" {
#endif

#define _GV_CONCAT_IMPL(a, b) a##b
#define _GV_CONCAT(a, b) _GV_CONCAT_IMPL(a, b)

#define _GV_CONCAT3_IMPL(a, b, c) a##b##c
#define _GV_CONCAT3(a, b, c) _GV_CONCAT3_IMPL(a, b, c)

// The generated functions are `static inline`: a file that instantiates a
// type in a .c file and does not use every function must not get warnings.
#ifndef _GV_UNUSED
#if defined(__GNUC__) || defined(__clang__)
#define _GV_UNUSED __attribute__((unused))
#else
#define _GV_UNUSED
#endif
#endif

// Hashtable Definition Macro with Inlined Hash and Equality
//
// Before the macro, define NAME_HASH(key) (returning size_t) and
// NAME_EQUAL(key1, key2). It defines the struct NAME and the functions
// NAME_init, NAME_insert and NAME_get. A zero-initialized table
// (`NAME ht = {0};`) is empty and valid: the first insert allocates.
// NAME_insert returns a pointer to the stored value, valid until the next
// insert.
#define DEFINE_HASHTABLE_FOR_TYPES(KEY_TYPE, VALUE_TYPE, NAME) \
    typedef struct _GV_CONCAT3(NAME, _, Entry) { \
        KEY_TYPE key; \
        VALUE_TYPE value; \
        int occupied; \
    } _GV_CONCAT3(NAME, _, Entry); \
    \
    typedef struct NAME { \
        _GV_CONCAT3(NAME, _, Entry) *buckets; \
        size_t num_buckets; \
        size_t size; \
    } NAME; \
    \
    _GV_UNUSED static inline void _GV_CONCAT3(NAME, _, init)(Arena *arena, NAME *ht, size_t initial_buckets) { \
        ht->num_buckets = initial_buckets; \
        ht->size = 0; \
        ht->buckets = arena_new_array(arena, _GV_CONCAT3(NAME, _, Entry), initial_buckets); \
        for (size_t i = 0; i < initial_buckets; i++) { \
            ht->buckets[i].occupied = 0; \
        } \
    } \
    \
    _GV_UNUSED static inline VALUE_TYPE* _GV_CONCAT3(NAME, _, insert)(Arena *arena, NAME *ht, KEY_TYPE key, VALUE_TYPE value) { \
        if (ht->num_buckets == 0) { \
            _GV_CONCAT3(NAME, _, init)(arena, ht, 16); \
        } \
        if (ht->size >= 0.75 * ht->num_buckets) { \
            size_t new_num_buckets = ht->num_buckets * 2; \
            _GV_CONCAT3(NAME, _, Entry) *new_buckets = arena_new_array(arena, _GV_CONCAT3(NAME, _, Entry), new_num_buckets); \
            for (size_t i = 0; i < new_num_buckets; i++) { \
                new_buckets[i].occupied = 0; \
            } \
            for (size_t i = 0; i < ht->num_buckets; i++) { \
                if (ht->buckets[i].occupied) { \
                    KEY_TYPE existing_key = ht->buckets[i].key; \
                    VALUE_TYPE existing_value = ht->buckets[i].value; \
                    size_t hash_value = _GV_CONCAT3(NAME, _, HASH)(existing_key); \
                    size_t index = hash_value % new_num_buckets; \
                    while (new_buckets[index].occupied) { \
                        index = (index + 1) % new_num_buckets; \
                    } \
                    new_buckets[index].key = existing_key; \
                    new_buckets[index].value = existing_value; \
                    new_buckets[index].occupied = 1; \
                } \
            } \
            ht->buckets = new_buckets; \
            ht->num_buckets = new_num_buckets; \
        } \
        size_t hash_value = _GV_CONCAT3(NAME, _, HASH)(key); \
        size_t index = hash_value % ht->num_buckets; \
        while (ht->buckets[index].occupied) { \
            if (_GV_CONCAT3(NAME, _, EQUAL)(ht->buckets[index].key, key)) { \
                ht->buckets[index].value = value; \
                return &ht->buckets[index].value; \
            } \
            index = (index + 1) % ht->num_buckets; \
        } \
        ht->buckets[index].key = key; \
        ht->buckets[index].value = value; \
        ht->buckets[index].occupied = 1; \
        ht->size++; \
        return &ht->buckets[index].value; \
    } \
    \
    _GV_UNUSED static inline VALUE_TYPE* _GV_CONCAT3(NAME, _, get)(NAME *ht, KEY_TYPE key) { \
        if (ht->num_buckets == 0) return NULL; \
        size_t hash_value = _GV_CONCAT3(NAME, _, HASH)(key); \
        size_t index = hash_value % ht->num_buckets; \
        size_t start_index = index; \
        while (ht->buckets[index].occupied) { \
            if (_GV_CONCAT3(NAME, _, EQUAL)(ht->buckets[index].key, key)) { \
                return &ht->buckets[index].value; \
            } \
            index = (index + 1) % ht->num_buckets; \
            if (index == start_index) break; \
        } \
        return NULL; \
    }
#ifdef __cplusplus
}
#endif
