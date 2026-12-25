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

/**
 * @file memory_limit.h
 * @brief Limit the memory that AtomVM can allocate
 *
 * @details AtomVM code is compiled with `memory_limit_wrap.h`, so all its allocations go through
 * the functions declared here. Memory that other libraries (such as MbedTLS) allocate for
 * themselves, memory mapped files and thread stacks are not counted.
 */

#ifndef _MEMORY_LIMIT_H_
#define _MEMORY_LIMIT_H_

#include <stddef.h>

#ifdef __cplusplus
extern "C" {
#endif

/**
 * @brief Set the maximum amount of memory that can be allocated
 *
 * @details Once the limit is reached, allocations fail as they do when a microcontroller runs out
 * of memory. This function must be called before starting any other thread. Memory that is already
 * allocated is not counted.
 *
 * @param limit the limit in bytes, or 0 for no limit
 */
void memory_limit_set(size_t limit);

/**
 * @brief Get the amount of memory counted against the limit
 *
 * @return the size in bytes, always 0 when there is no limit
 */
size_t memory_limit_get_used(void);

void *memory_limit_malloc(size_t size);
void *memory_limit_calloc(size_t count, size_t size);
void *memory_limit_realloc(void *ptr, size_t size);
void memory_limit_free(void *ptr);
char *memory_limit_strdup(const char *str);

#ifdef __cplusplus
}
#endif

#endif
