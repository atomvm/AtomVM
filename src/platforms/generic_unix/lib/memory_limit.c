/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Jalal Al-Rashdi <jssrom@users.noreply.github.com>
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *    http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

// This file needs the allocation functions of the C library
#undef malloc
#undef calloc
#undef realloc
#undef strdup
#undef free

#include "memory_limit.h"

#include <stdbool.h>
#include <stdlib.h>
#include <string.h>

#if defined(__APPLE__)
#include <malloc/malloc.h>
#define malloc_usable_size malloc_size
#elif defined(__FreeBSD__) || defined(__DragonFly__)
#include <malloc_np.h>
#else
#include <malloc.h>
#endif

#ifdef HAVE_ATOMIC
#include <stdatomic.h>
#define ATOMIC _Atomic
#define ATOMIC_COMPARE_EXCHANGE atomic_compare_exchange_weak
#else
// Without atomics SMP is disabled, so there is only one thread
#define ATOMIC
#define ATOMIC_COMPARE_EXCHANGE(object, expected, desired) \
    ((void) (expected), *(object) = (desired), true)
#endif

static size_t memory_limit = 0;
static size_t ATOMIC memory_used = 0;

void memory_limit_set(size_t limit)
{
    memory_limit = limit;
    memory_used = 0;
}

size_t memory_limit_get_used(void)
{
    return memory_used;
}

static bool memory_reserve(size_t size)
{
    size_t used = memory_used;
    do {
        if (used > memory_limit || size > memory_limit - used) {
            return false;
        }
    } while (!ATOMIC_COMPARE_EXCHANGE(&memory_used, &used, used + size));
    return true;
}

static void memory_release(size_t size)
{
    size_t used = memory_used;
    size_t new_used;
    do {
        // Memory allocated by other libraries, or before setting the limit, was not counted
        new_used = used > size ? used - size : 0;
    } while (!ATOMIC_COMPARE_EXCHANGE(&memory_used, &used, new_used));
}

static void *memory_count(void *ptr)
{
    if (ptr != NULL && !memory_reserve(malloc_usable_size(ptr))) {
        free(ptr);
        return NULL;
    }
    return ptr;
}

void *memory_limit_malloc(size_t size)
{
    if (memory_limit == 0) {
        return malloc(size);
    }
    if (size > memory_limit) {
        return NULL;
    }
    return memory_count(malloc(size));
}

void *memory_limit_calloc(size_t count, size_t size)
{
    if (memory_limit == 0) {
        return calloc(count, size);
    }
    if (size != 0 && count > memory_limit / size) {
        return NULL;
    }
    return memory_count(calloc(count, size));
}

void *memory_limit_realloc(void *ptr, size_t size)
{
    if (memory_limit == 0) {
        return realloc(ptr, size);
    }
    if (ptr == NULL) {
        return memory_limit_malloc(size);
    }

    // A successful realloc cannot be undone, so the additional memory is reserved before calling it
    size_t old_size = malloc_usable_size(ptr);
    size_t reserved = size > old_size ? size - old_size : 0;
    if (!memory_reserve(reserved)) {
        return NULL;
    }
    void *new_ptr = realloc(ptr, size);
    if (new_ptr == NULL) {
        // With size 0 the old block may have been freed
        memory_release(size == 0 ? old_size : reserved);
        return NULL;
    }

    size_t counted = old_size + reserved;
    size_t new_size = malloc_usable_size(new_ptr);
    if (new_size < counted) {
        memory_release(counted - new_size);
    } else {
        // The allocator may round the size up: the limit can be exceeded by these few bytes
        memory_used += new_size - counted;
    }
    return new_ptr;
}

void memory_limit_free(void *ptr)
{
    if (memory_limit != 0 && ptr != NULL) {
        memory_release(malloc_usable_size(ptr));
    }
    free(ptr);
}

char *memory_limit_strdup(const char *str)
{
    size_t size = strlen(str) + 1;
    char *copy = memory_limit_malloc(size);
    if (copy != NULL) {
        memcpy(copy, str, size);
    }
    return copy;
}
