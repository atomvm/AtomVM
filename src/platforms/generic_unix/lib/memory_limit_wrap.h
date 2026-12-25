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
 * @file memory_limit_wrap.h
 * @brief Replace the allocation functions with the ones that enforce the memory limit
 *
 * @details The build system includes this header before anything else in every AtomVM source file.
 * It must not include other headers, since sources may define feature test macros such as
 * `_GNU_SOURCE`. The declarations in the C library headers are renamed as well, so they declare
 * the replacements.
 */

#ifndef _MEMORY_LIMIT_WRAP_H_
#define _MEMORY_LIMIT_WRAP_H_

// Function-like macros, since `malloc` is also the name of a function attribute
#define malloc(size) memory_limit_malloc(size)
#define calloc(count, size) memory_limit_calloc(count, size)
#define realloc(ptr, size) memory_limit_realloc(ptr, size)
#define strdup(str) memory_limit_strdup(str)
// Not function-like, since a pointer to `free` is also used
#define free memory_limit_free

#endif
