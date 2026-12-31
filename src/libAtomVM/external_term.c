/*
 * This file is part of AtomVM.
 *
 * Copyright 2017 Davide Bettio <davide@uninstall.it>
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

#include "external_term.h"

#include "context.h"
#include "list.h"

#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "bif.h"
#include "bitstring.h"
#include "defaultatoms.h"
#include "globalcontext.h"
#include "memory.h"
#include "module.h"
#include "nifs.h"
#include "resources.h"
#include "tempstack.h"
#include "term.h"
#include "unicode.h"
#include "utils.h"

#define NEW_FLOAT_EXT 70
#define NEW_PID_EXT 88
#define NEWER_REFERENCE_EXT 90
#define SMALL_INTEGER_EXT 97
#define INTEGER_EXT 98
#define ATOM_EXT 100
#define PID_EXT 103
#define SMALL_TUPLE_EXT 104
#define LARGE_TUPLE_EXT 105
#define NIL_EXT 106
#define STRING_EXT 107
#define LIST_EXT 108
#define BINARY_EXT 109
#define BIT_BINARY_EXT 77
#define SMALL_BIG_EXT 110
#define NEW_FUN_EXT 112
#define EXPORT_EXT 113
#define RECORD_EXT 67
#define MAP_EXT 116
#define ATOM_UTF8_EXT 118
#define SMALL_ATOM_UTF8_EXT 119
#define V4_PORT_EXT 120
#define INVALID_TERM_SIZE -1

#define NEW_FLOAT_EXT_SIZE 9
#define SMALL_INTEGER_EXT_SIZE 2
#define INTEGER_EXT_SIZE 5
#define SMALL_BIG_EXT_BASE_SIZE 3
#define ATOM_EXT_BASE_SIZE 3
#define STRING_EXT_BASE_SIZE 3
#define LIST_EXT_BASE_SIZE 5
#define BINARY_EXT_BASE_SIZE 5
#define BIT_BINARY_EXT_BASE_SIZE 6
#define MAP_EXT_BASE_SIZE 5
#define SMALL_ATOM_EXT_BASE_SIZE 2

// MAINTENANCE NOTE.  Range checking on the external term buffer is only performed in
// the calculate_heap_usage function, which will fail with an invalid term if there is
// insufficient space in the external term buffer (preventing reading off the end of the
// buffer).  The parse_external_terms function does NOT perform range checking, and MUST
// therefore always be preceeded by a call to calculate_heap_usage.

static term parse_external_terms(const uint8_t *external_term_buf, size_t *eterm_size, size_t stack_depth, bool copy, Heap *heap, GlobalContext *glb, external_term_read_opts_t opts);
static int calculate_heap_usage(const uint8_t *external_term_buf, size_t remaining, size_t *eterm_size, size_t *stack_depth, bool copy, external_term_read_opts_t opts, GlobalContext *glb);
static size_t compute_external_size(term t, GlobalContext *glb);
static int external_term_from_term(uint8_t **buf, size_t *len, term t, GlobalContext *glb);
static size_t serialize_term(uint8_t *buf, term t, GlobalContext *glb);

external_term_read_result_t external_term_validate_buf_raw(const void *buf, size_t buf_size,
    external_term_read_opts_t opts, size_t *required_heap, size_t *required_stack, size_t *bytes_read, GlobalContext *glb)
{
    size_t eterm_size = 0;
    size_t stack_depth = 0;
    int heap_usage = calculate_heap_usage(buf, buf_size, &eterm_size, &stack_depth, true, opts, glb);
    if (UNLIKELY(heap_usage < 0)) {
        return ExternalTermReadInvalid;
    }

    *bytes_read = eterm_size;
    *required_heap = heap_usage;
    *required_stack = stack_depth;

    return ExternalTermReadOk;
}

external_term_read_result_t external_term_deserialize_buf_raw(const void *buf, size_t buf_size,
    external_term_read_opts_t opts, size_t required_stack, Heap *heap, term *out_term, GlobalContext *glb)
{
    UNUSED(buf_size);

    size_t eterm_size = 0;
    term result = parse_external_terms(buf, &eterm_size, required_stack, true, heap, glb, opts);
    if (UNLIKELY(term_is_invalid_term(result))) {
        return ExternalTermReadInvalid;
    }

    *out_term = result;

    return ExternalTermReadOk;
}

term external_term_from_binary_with_roots(Context *ctx, size_t binary_ix, size_t offset, size_t *bytes_read, size_t num_roots, term *roots)
{
    if (!term_is_binary(roots[binary_ix])) {
        return term_invalid_term();
    }
    size_t binary_len = term_binary_size(roots[binary_ix]);
    if (binary_len <= offset) {
        return term_invalid_term();
    }
    const uint8_t *external_term_buf = (const uint8_t *) term_binary_data(roots[binary_ix]) + offset;
    if (UNLIKELY(external_term_buf[0] != EXTERNAL_TERM_TAG)) {
        return term_invalid_term();
    }
    size_t size = binary_len - offset;

    size_t eterm_size;
    size_t stack_depth = 0;
    int heap_usage = calculate_heap_usage(external_term_buf + 1, size - 1, &eterm_size, &stack_depth, true, ExternalTermReadNoOpts, ctx->global);
    if (heap_usage == INVALID_TERM_SIZE) {
        return term_invalid_term();
    }

    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_usage, num_roots, roots, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        fprintf(stderr, "Unable to ensure %i free words in heap\n", heap_usage);
        return term_invalid_term();
    }
    // Recompute external_term_buf
    external_term_buf = (const uint8_t *) term_binary_data(roots[binary_ix]) + offset;
    term result = parse_external_terms(external_term_buf + 1, &eterm_size, stack_depth, true, &ctx->heap, ctx->global, ExternalTermReadNoOpts);
    *bytes_read = eterm_size + 1;
    return result;
}

term external_term_from_const_literal(const void *external_term, size_t size, Context *ctx)
{
    const uint8_t *external_term_buf = external_term;
    if (UNLIKELY(external_term_buf[0] != EXTERNAL_TERM_TAG)) {
        return term_invalid_term();
    }
    size_t eterm_size;
    size_t stack_depth = 0;
    int heap_usage = calculate_heap_usage(external_term_buf + 1, size - 1, &eterm_size, &stack_depth, false, ExternalTermReadNoOpts, ctx->global);
    if (heap_usage == INVALID_TERM_SIZE) {
        return term_invalid_term();
    }
    // We need to allocate fragments as reading external terms from modules
    // is not accounted for by the compiler when it emits test_heap opcodes
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_usage) != MEMORY_GC_OK)) {
        return term_invalid_term();
    }
    term result = parse_external_terms(external_term_buf + 1, &eterm_size, stack_depth, false, &heap, ctx->global, ExternalTermReadNoOpts);
    memory_heap_append_heap(&ctx->heap, &heap);
    return result;
}

static int external_term_from_term(uint8_t **buf, size_t *len, term t, GlobalContext *glb)
{
    *len = compute_external_size(t, glb) + 1;
    *buf = malloc(*len);
    if (IS_NULL_PTR(*buf)) {
        fprintf(stderr, "Unable to allocate %zu bytes for externalized term.\n", *len);
        AVM_ABORT();
    }
    size_t k = serialize_term(*buf + 1, t, glb);
    *buf[0] = EXTERNAL_TERM_TAG;
    return k + 1;
}

term external_term_to_binary(Context *ctx, term t)
{
    //
    // convert
    //
    uint8_t *buf;
    size_t len;
    external_term_from_term(&buf, &len, t, ctx->global);
    //
    // Ensure enough free space in heap for binary
    //
    int size_in_terms = term_binary_heap_size(len);
    if (UNLIKELY(memory_ensure_free(ctx, size_in_terms) != MEMORY_GC_OK)) {
        fprintf(stderr, "Unable to ensure %i free words in heap\n", size_in_terms);
        return term_invalid_term();
    }
    //
    // create and return the binary
    //
    term binary = term_from_literal_binary((void *) buf, len, &ctx->heap, ctx->global);
    free(buf);
    return binary;
}

static size_t compute_external_size(term t, GlobalContext *glb)
{
    return serialize_term(NULL, t, glb);
}

static uint8_t get_num_bytes(avm_uint64_t val)
{
    uint8_t num_bytes = 0;
    while (val != 0) {
        val = val >> 8;
        ++num_bytes;
    }
    return num_bytes;
}

static void write_bytes(uint8_t *buf, avm_uint64_t val)
{
    uint8_t i = 0;
    while (val != 0) {
        uint8_t byte = val & 0xFF;
        buf[i] = byte;
        val = val >> 8;
        ++i;
    }
}

// STRING_EXT stores the length in 16 bits, so longer lists of bytes have to
// be encoded as LIST_EXT
static bool is_string_ext_list(term t)
{
    size_t len = 0;
    while (term_is_nonempty_list(t)) {
        if (!term_is_uint8(term_get_list_head(t)) || len == UINT16_MAX) {
            return false;
        }
        len++;
        t = term_get_list_tail(t);
    }
    return term_is_nil(t);
}

static size_t serialize_simple_term(uint8_t *buf, term t, GlobalContext *glb)
{
    if (term_is_uint8(t)) {
        if (!IS_NULL_PTR(buf)) {
            buf[0] = SMALL_INTEGER_EXT;
            buf[1] = term_to_uint8(t);
        }
        return 2;

    } else if (term_is_any_integer(t)) {
        if (term_is_integer(t) || term_boxed_size(t) <= BOXED_TERMS_REQUIRED_FOR_INT64) {
            avm_int64_t val = term_maybe_unbox_int64(t);
            if (val >= INT32_MIN && val <= INT32_MAX) {
                if (buf != NULL) {
                    buf[0] = INTEGER_EXT;
                    WRITE_32_UNALIGNED(buf + 1, (int32_t) val);
                }
                return INTEGER_EXT_SIZE;
            } else {
                avm_uint64_t unsigned_val = int64_safe_unsigned_abs(val);
                uint8_t num_bytes = get_num_bytes(unsigned_val);
                if (buf != NULL) {
                    buf[0] = SMALL_BIG_EXT;
                    buf[1] = num_bytes;
                    buf[2] = val < 0 ? 0x01 : 0x00;
                    write_bytes(buf + 3, unsigned_val);
                }
                return SMALL_BIG_EXT_BASE_SIZE + num_bytes;
            }
        } else {
            const intn_digit_t *bigint;
            size_t bigint_len;
            intn_integer_sign_t sign;
            term_to_bigint(t, &bigint, &bigint_len, &sign);
            size_t num_bytes = intn_required_unsigned_integer_bytes(bigint, bigint_len);
            if (buf != NULL) {
                buf[0] = SMALL_BIG_EXT;
                buf[1] = num_bytes;
                buf[2] = sign == IntNNegativeInteger ? 0x01 : 0x00;
                intn_to_integer_bytes(bigint, bigint_len, IntNPositiveInteger, IntnLittleEndian,
                    buf + 3, num_bytes);
            }
            return SMALL_BIG_EXT_BASE_SIZE + num_bytes;
        }

    } else if (term_is_float(t)) {
        if (!IS_NULL_PTR(buf)) {
            avm_float_t val = term_to_float(t);
            buf[0] = NEW_FLOAT_EXT;
            union
            {
                uint64_t intvalue;
                double doublevalue;
            } v;
            v.doublevalue = val;
            WRITE_64_UNALIGNED(buf + 1, v.intvalue);
        }
        return NEW_FLOAT_EXT_SIZE;

    } else if (term_is_atom(t)) {
        atom_index_t atom_index = term_to_atom_index(t);
        size_t atom_len;
        const uint8_t *atom_data = atom_table_get_atom_string(glb->atom_table, atom_index, &atom_len);
        if (UNLIKELY(atom_len >= 256)) {
            if (!IS_NULL_PTR(buf)) {
                buf[0] = ATOM_UTF8_EXT;
                buf[1] = atom_len >> 8;
                buf[2] = atom_len & 0xFF;
                memcpy(buf + 3, atom_data, atom_len);
            }
            return ATOM_EXT_BASE_SIZE + atom_len;
        } else {
            if (!IS_NULL_PTR(buf)) {
                buf[0] = SMALL_ATOM_UTF8_EXT;
                buf[1] = atom_len;
                memcpy(buf + 2, atom_data, atom_len);
            }
            return SMALL_ATOM_EXT_BASE_SIZE + atom_len;
        }
    } else if (term_is_nil(t)) {
        if (!IS_NULL_PTR(buf)) {
            buf[0] = NIL_EXT;
        }
        return 1;

    } else if (is_string_ext_list(t)) {
        if (!IS_NULL_PTR(buf)) {
            buf[0] = STRING_EXT;
        }
        size_t len = 0;
        size_t k = 3;
        term i = t;
        while (!term_is_nil(i)) {
            term e = term_get_list_head(i);
            if (!IS_NULL_PTR(buf)) {
                *(buf + k) = term_to_uint8(e);
            }
            ++k;
            i = term_get_list_tail(i);
            ++len;
        }
        if (!IS_NULL_PTR(buf)) {
            WRITE_16_UNALIGNED(buf + 1, len);
        }
        return k;

    } else if (term_is_bitstring(t)) {
        if (term_is_binary(t)) {
            size_t len = term_binary_size(t);
            if (!IS_NULL_PTR(buf)) {
                buf[0] = BINARY_EXT;
                const uint8_t *data = (const uint8_t *) term_binary_data(t);
                WRITE_32_UNALIGNED(buf + 1, len);
                memcpy(buf + 5, data, len);
            }
            return 5 + len;
        } else {
            size_t total_bits = term_bit_size(t);
            // ceil(total_bits / 8) without a `total_bits + 7` that could wrap
            size_t nbytes = total_bits / 8 + (total_bits % 8 != 0);
            uint8_t last_byte_bits = (uint8_t) (total_bits % 8);
            if (!IS_NULL_PTR(buf)) {
                buf[0] = BIT_BINARY_EXT;
                const uint8_t *data = (const uint8_t *) term_binary_data(t);
                WRITE_32_UNALIGNED(buf + 1, nbytes);
                buf[5] = last_byte_bits;
                memcpy(buf + 6, data, nbytes);
                buf[6 + nbytes - 1] &= (uint8_t) (0xFF << (8 - last_byte_bits));
            }
            return 6 + nbytes;
        }

    } else if (term_is_external_fun(t)) {
        if (!IS_NULL_PTR(buf)) {
            buf[0] = EXPORT_EXT;
        }
        size_t k = 1;
        const term *boxed_value = term_to_const_term_ptr(t);
        for (size_t i = 1; i <= 3; ++i) {
            term mfa = boxed_value[i];
            k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, mfa, glb);
        }
        return k;
    } else if (term_is_function(t)) {
        const term *boxed_value = term_to_const_term_ptr(t);
        size_t num_free = (((uintptr_t) boxed_value[0]) >> 6) - 2;
        // TODO: old_uniq is marked deprecated in OTP source likely to be removed in OTP29
        term module, old_uniq, old_index;
        uint32_t arity;
        uint32_t index = term_to_int32(boxed_value[2]);
        size_t free_index;
        if (term_is_atom(boxed_value[1])) {
            module = boxed_value[1];
            arity = term_to_int32(boxed_value[3]);
            old_index = boxed_value[4];
            old_uniq = boxed_value[5];
            free_index = 6;
            num_free -= 3;
        } else {
            Module *mod = (Module *) boxed_value[1];
            module = module_get_name(mod);
            uint32_t f_old_index, f_old_uniq;
            module_get_fun_arity_old_index_uniq(mod, index, &arity, &f_old_index, &f_old_uniq);
            old_uniq = term_from_int(f_old_uniq);
            old_index = term_from_int(f_old_index);
            free_index = 3;
        }

        if (!IS_NULL_PTR(buf)) {
            buf[0] = NEW_FUN_EXT;
            buf[5] = arity - num_free;
            bzero(buf + 6, 16);
            WRITE_32_UNALIGNED(buf + 22, index);
            WRITE_32_UNALIGNED(buf + 26, num_free);
        }
        size_t k = 1 + 4 + 1 + 16 + 4 + 4;
        k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, module, glb);
        k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, old_index, glb);
        k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, old_uniq, glb);
        k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, term_from_local_process_id(0), glb);
        // Handle arbitrarily nested free variables
        // TODO: also handle NEW_FUN_EXT
        for (size_t i = 0; i < num_free; i++) {
            k += serialize_term(IS_NULL_PTR(buf) ? NULL : buf + k, boxed_value[free_index + i], glb);
        }
        if (!IS_NULL_PTR(buf)) {
            WRITE_32_UNALIGNED(buf + 1, k - 1);
        }
        return k;
    } else if (term_is_local_pid(t)) {
        if (!IS_NULL_PTR(buf)) {
            buf[0] = NEW_PID_EXT;
        }
        size_t k = 1;
        term node_name = glb->node_name;
        uint32_t creation = node_name == NONODE_AT_NOHOST_ATOM ? 0 : glb->creation;
        k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, node_name, glb);
        if (!IS_NULL_PTR(buf)) {
            WRITE_32_UNALIGNED(buf + k, term_to_local_process_id(t));
            WRITE_32_UNALIGNED(buf + k + 4, 0); // serial is 0 for local pids
            WRITE_32_UNALIGNED(buf + k + 8, creation);
        }
        return k + 12;
    } else if (term_is_external_pid(t)) {
        if (!IS_NULL_PTR(buf)) {
            buf[0] = NEW_PID_EXT;
        }
        size_t k = 1;
        term node = term_get_external_node(t);
        k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, node, glb);
        if (!IS_NULL_PTR(buf)) {
            WRITE_32_UNALIGNED(buf + k, term_get_external_pid_process_id(t));
            WRITE_32_UNALIGNED(buf + k + 4, term_get_external_pid_serial(t));
            WRITE_32_UNALIGNED(buf + k + 8, term_get_external_node_creation(t));
        }
        return k + 12;
    } else if (term_is_local_port(t)) {
        if (!IS_NULL_PTR(buf)) {
            buf[0] = V4_PORT_EXT;
        }
        size_t k = 1;
        term node_name = glb->node_name;
        uint32_t creation = node_name == NONODE_AT_NOHOST_ATOM ? 0 : glb->creation;
        k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, node_name, glb);
        if (!IS_NULL_PTR(buf)) {
            WRITE_64_UNALIGNED(buf + k, term_to_local_process_id(t));
            WRITE_32_UNALIGNED(buf + k + 8, creation); // creation
        }
        return k + 12;
    } else if (term_is_external_port(t)) {
        if (!IS_NULL_PTR(buf)) {
            buf[0] = V4_PORT_EXT;
        }
        size_t k = 1;
        term node = term_get_external_node(t);
        k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, node, glb);
        if (!IS_NULL_PTR(buf)) {
            WRITE_64_UNALIGNED(buf + k, term_get_external_port_number(t));
            WRITE_32_UNALIGNED(buf + k + 8, term_get_external_node_creation(t));
        }
        return k + 12;
    } else if (term_is_local_reference(t)) {
        if (!IS_NULL_PTR(buf)) {
            buf[0] = NEWER_REFERENCE_EXT;
        }
        size_t k = 1;
        uint32_t len;
        if (term_is_resource_reference(t)) {
            len = 4;
        } else if (term_is_process_reference(t)) {
            len = 3;
        } else {
            len = 2;
        }
        if (!IS_NULL_PTR(buf)) {
            WRITE_16_UNALIGNED(buf + k, len);
        }
        k += 2;
        term node_name = glb->node_name;
        uint32_t creation = node_name == NONODE_AT_NOHOST_ATOM ? 0 : glb->creation;
        k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, node_name, glb);
        if (term_is_resource_reference(t)) {
            if (!IS_NULL_PTR(buf)) {
                WRITE_32_UNALIGNED(buf + k, creation);
                struct RefcBinary *refc_binary = term_resource_refc_binary_ptr(t);
                struct ResourceType *resource_type = refc_binary->resource_type;
                void *resource = refc_binary->data;
                uint64_t serialize_ref = resource_serialize(resource, resource_type);
                WRITE_64_UNALIGNED(buf + k + 4, ((uintptr_t) resource_type));
                WRITE_64_UNALIGNED(buf + k + 12, ((uintptr_t) serialize_ref));
            }
            return k + 20;
        } else if (term_is_process_reference(t)) {
            if (!IS_NULL_PTR(buf)) {
                uint64_t ticks = term_to_ref_ticks(t);
                uint32_t process_id = term_process_ref_to_process_id(t);
                WRITE_32_UNALIGNED(buf + k, creation);
                WRITE_64_UNALIGNED(buf + k + 4, ticks);
                WRITE_32_UNALIGNED(buf + k + 12, process_id);
            }
            return k + 16;
        } else {
            if (!IS_NULL_PTR(buf)) {
                uint64_t ticks = term_to_ref_ticks(t);
                WRITE_32_UNALIGNED(buf + k, creation);
                WRITE_64_UNALIGNED(buf + k + 4, ticks);
            }
            return k + 12;
        }
    } else if (term_is_external_reference(t)) {
        if (!IS_NULL_PTR(buf)) {
            buf[0] = NEWER_REFERENCE_EXT;
        }
        size_t k = 1;
        uint32_t len = term_get_external_reference_len(t);
        if (!IS_NULL_PTR(buf)) {
            WRITE_16_UNALIGNED(buf + k, len);
        }
        k += 2;
        term node = term_get_external_node(t);
        k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, node, glb);
        if (!IS_NULL_PTR(buf)) {
            WRITE_32_UNALIGNED(buf + k, term_get_external_node_creation(t));
        }
        k += 4;
        if (!IS_NULL_PTR(buf)) {
            const uint32_t *data = term_get_external_reference_words(t);
            for (uint32_t i = 0; i < len; i++) {
                WRITE_32_UNALIGNED(buf + k + (i * 4), data[i]);
            }
        }
        return k + (4 * len);
    } else {
        fprintf(stderr, "Unknown external term type: %" TERM_U_FMT "\n", t);
        AVM_ABORT();
    }
}

static inline void serialize_push(struct TempStack *temp_stack, term value)
{
    if (UNLIKELY(temp_stack_push(temp_stack, value) != TempStackOk)) {
        AVM_ABORT();
    }
}

static size_t serialize_term(uint8_t *buf, term t, GlobalContext *glb)
{
    struct TempStack temp_stack;
    if (UNLIKELY(temp_stack_init(&temp_stack) != TempStackOk)) {
        AVM_ABORT();
    }
    serialize_push(&temp_stack, t);
    size_t k = 0;

    while (!temp_stack_is_empty(&temp_stack)) {
        term cur = temp_stack_pop(&temp_stack);

        if (term_is_invalid_term(cur)) {
            // List continuation: the next entry is the cons cell to resume from.
            term cell = temp_stack_pop(&temp_stack);
            if (term_is_nonempty_list(cell)) {
                serialize_push(&temp_stack, term_get_list_tail(cell));
                serialize_push(&temp_stack, term_invalid_term());
                serialize_push(&temp_stack, term_get_list_head(cell));
            } else {
                // The (possibly improper) list tail is a value to serialize.
                serialize_push(&temp_stack, cell);
            }
            continue;
        }

        if (term_is_record(cur)) {
            const struct RecordDef *def = term_get_record_def(cur);
            size_t num_fields = def->num_fields;
            if (!IS_NULL_PTR(buf)) {
                buf[k] = RECORD_EXT;
                WRITE_32_UNALIGNED(buf + k + 1, (int32_t) num_fields);
                buf[k + 5] = def->is_exported ? 1 : 0;
            }
            k += 6;
            // Encoding order: module, name, field names, field values. Push in
            // reverse so they pop in that order.
            for (size_t i = num_fields; i >= 1; i--) {
                serialize_push(&temp_stack, term_get_record_value(cur, i - 1));
            }
            for (size_t i = num_fields; i >= 1; i--) {
                serialize_push(&temp_stack, def->fields[i - 1].name);
            }
            serialize_push(&temp_stack, def->name);
            serialize_push(&temp_stack, def->module);
        } else if (term_is_tuple(cur)) {
            size_t arity = term_get_tuple_arity(cur);
            if (!IS_NULL_PTR(buf)) {
                if (arity < 256) {
                    buf[k] = SMALL_TUPLE_EXT;
                    buf[k + 1] = (int8_t) arity;
                } else {
                    buf[k] = LARGE_TUPLE_EXT;
                    WRITE_32_UNALIGNED(buf + k + 1, (int32_t) arity);
                }
            }
            k += (arity < 256) ? 2 : 5;
            for (size_t i = arity; i >= 1; i--) {
                serialize_push(&temp_stack, term_get_tuple_element(cur, i - 1));
            }
        } else if (term_is_map(cur)) {
            size_t size = term_get_map_size(cur);
            if (!IS_NULL_PTR(buf)) {
                buf[k] = MAP_EXT;
                WRITE_32_UNALIGNED(buf + k + 1, size);
            }
            k += 5;
            // Encoding order: key 0, value 0, key 1, value 1, ... Push reversed.
            for (size_t i = size; i >= 1; i--) {
                serialize_push(&temp_stack, term_get_map_value(cur, i - 1));
                serialize_push(&temp_stack, term_get_map_key(cur, i - 1));
            }
        } else if (term_is_nonempty_list(cur) && !is_string_ext_list(cur)) {
            // Count elements and write the LIST_EXT header, then resume the cells
            // in order through a continuation.
            size_t len = 0;
            term i = cur;
            while (term_is_nonempty_list(i)) {
                len++;
                i = term_get_list_tail(i);
            }
            if (!IS_NULL_PTR(buf)) {
                buf[k] = LIST_EXT;
                WRITE_32_UNALIGNED(buf + k + 1, len);
            }
            k += 5;
            serialize_push(&temp_stack, cur);
            serialize_push(&temp_stack, term_invalid_term());
        } else {
            // Leaves and shallowly-nested kinds (incl. strings and nil).
            k += serialize_simple_term(IS_NULL_PTR(buf) ? NULL : buf + k, cur, glb);
        }
    }

    temp_stack_destroy(&temp_stack);
    return k;
}

static avm_uint64_t read_bytes(const uint8_t *buf, uint8_t num_bytes)
{
    avm_uint64_t value = 0;
    for (uint8_t i = 0; i < num_bytes; ++i) {
        value |= (((avm_uint64_t) buf[i]) << (i * 8));
    }
    return value;
}

// Validate that M:F/A names an existing BIF/NIF or exported function in a
// loaded module. Factored out of parse_simple_term so its 260-byte mfa
// buffer doesn't inflate that function's stack frame.
static bool safe_export_is_resolvable(
    GlobalContext *glb, atom_index_t m_idx, atom_index_t f_idx, int arity)
{
    char mfa[MAX_MFA_NAME_LEN];
    atom_table_write_mfa(glb->atom_table, mfa, sizeof(mfa), m_idx, f_idx, arity);
    if (bif_registry_get_handler(mfa) != NULL || nifs_get(mfa) != NULL) {
        return true;
    }
    Module *mod = globalcontext_get_module(glb, m_idx);
    return mod != NULL && module_search_exported_function(mod, f_idx, arity) != 0;
}

// Look up an external-term atom in the atom table without inserting it.
// Latin1 input (ATOM_EXT with non-ASCII bytes) is re-encoded to UTF-8.
static bool atom_exists_in_table(
    const uint8_t *atom_chars, uint16_t atom_len, bool is_utf8, GlobalContext *glb)
{
    if (is_utf8 || unicode_buf_is_ascii(atom_chars, atom_len)) {
        return !term_is_invalid_term(
            globalcontext_existing_atom_from_buf(glb, atom_chars, atom_len));
    }
    size_t required_buf_size = unicode_latin1_buf_size_as_utf8(atom_chars, atom_len);
    if (UNLIKELY(required_buf_size > 255)) {
        return false;
    }
    uint8_t utf8_buf[255];
    uint8_t *curr = utf8_buf;
    for (uint16_t i = 0; i < atom_len; i++) {
        size_t codepoint_size;
        bitstring_utf8_encode(atom_chars[i], curr, &codepoint_size);
        curr += codepoint_size;
    }
    return !term_is_invalid_term(
        globalcontext_existing_atom_from_buf(glb, utf8_buf, required_buf_size));
}

// Re-encode a latin1 ATOM_EXT to UTF-8 and insert into the atom table.
// Extracted into a helper so the 255-byte stack buffer is not charged to
// parse_simple_term's stack frame.
static term insert_latin1_atom_ext(
    const uint8_t *atom_chars, uint16_t atom_len, GlobalContext *glb)
{
    size_t required_buf_size = unicode_latin1_buf_size_as_utf8(atom_chars, atom_len);
    if (UNLIKELY(required_buf_size > 255)) {
        return term_invalid_term();
    }
    uint8_t utf8_buf[255];
    uint8_t *curr = utf8_buf;
    for (uint16_t i = 0; i < atom_len; i++) {
        size_t codepoint_size;
        // latin1 encoding is always successful
        bitstring_utf8_encode(atom_chars[i], curr, &codepoint_size);
        curr += codepoint_size;
    }
    return globalcontext_insert_atom_maybe_copy(glb, utf8_buf, required_buf_size, true);
}

static bool sort_decoded_map(term map, GlobalContext *glb)
{
    int size = term_get_map_size(map);
    for (int i = 1; i < size; i++) {
        term key = term_get_map_key(map, i);
        term value = term_get_map_value(map, i);
        int j = i - 1;
        while (j >= 0) {
            TermCompareResult result = term_compare(term_get_map_key(map, j), key, TermCompareExact, glb);
            if (UNLIKELY(result == TermCompareMemoryAllocFail || result == TermEquals)) {
                return false;
            }
            if (result != TermGreaterThan) {
                break;
            }
            term_set_map_assoc(map, j + 1, term_get_map_key(map, j), term_get_map_value(map, j));
            j--;
        }
        term_set_map_assoc(map, j + 1, key, value);
    }

    return true;
}

static term parse_bigint(
    const uint8_t *int_bytes, uint8_t int_len, bool is_negative, Heap *heap)
{
    intn_digit_t bigint[INTN_MAX_RES_LEN];
    int count = intn_from_integer_bytes(int_bytes, int_len, IntnLittleEndian, bigint, NULL);
    if (UNLIKELY(count < 0)) {
        // this means a bug, `calculate_heap_usage` already checks this
        AVM_ABORT();
    }

    intn_integer_sign_t sign = is_negative ? IntNNegativeInteger : IntNPositiveInteger;
    count = (int) intn_count_digits(bigint, count);
    if (intn_fits_int64(bigint, count, sign)) {
        return term_make_maybe_boxed_int64(intn_to_int64(bigint, count, sign), heap);
    }

    size_t intn_data_size;
    size_t rounded_res_len;
    term_bigint_size_requirements(count, &intn_data_size, &rounded_res_len);

    term bigint_term
        = term_create_uninitialized_bigint(intn_data_size, (term_integer_sign_t) sign, heap);
    term_initialize_bigint(bigint_term, bigint, count, rounded_res_len);

    return bigint_term;
}

static term parse_simple_term(const uint8_t *external_term_buf, size_t *eterm_size, bool copy, Heap *heap, GlobalContext *glb, external_term_read_opts_t opts)
{
    switch (external_term_buf[0]) {
        case NEW_FLOAT_EXT: {
            union
            {
                uint64_t intvalue;
                double doublevalue;
            } v;
            v.intvalue = READ_64_UNALIGNED(external_term_buf + 1);

            *eterm_size = NEW_FLOAT_EXT_SIZE;
            return term_from_float(v.doublevalue, heap);
        }

        case SMALL_INTEGER_EXT: {
            *eterm_size = 2;
            return term_from_int11(external_term_buf[1]);
        }

        case INTEGER_EXT: {
            int32_t value = READ_32_UNALIGNED(external_term_buf + 1);

            *eterm_size = 5;

            return term_make_maybe_boxed_int64(value, heap);
        }

        case SMALL_BIG_EXT: {
            uint8_t int_len = external_term_buf[1];
            uint8_t sign_byte = external_term_buf[2];
            const uint8_t *int_bytes = external_term_buf + 3;
            bool is_negative = sign_byte != 0x00;
            *eterm_size = SMALL_BIG_EXT_BASE_SIZE + int_len;

            if (int_len <= 8) {
                avm_uint64_t unsigned_value = read_bytes(int_bytes, int_len);
                if (!uint64_does_overflow_int64(unsigned_value, is_negative)) {
                    avm_int64_t value = int64_cond_neg_unsigned(is_negative, unsigned_value);
                    return term_make_maybe_boxed_int64(value, heap);
                }
            }

            // int_len > 8 || uint64_does_overflow_int64
            return parse_bigint(int_bytes, int_len, is_negative, heap);
        }

        case ATOM_EXT: {
            uint16_t atom_len = READ_16_UNALIGNED(external_term_buf + 1);

            if (UNLIKELY(atom_len > 255)) {
                return term_invalid_term();
            }

            const uint8_t *atom_chars = (const uint8_t *) (external_term_buf + ATOM_EXT_BASE_SIZE);
            term atom_term;
            if (LIKELY(unicode_buf_is_ascii(atom_chars, atom_len))) {
                atom_term = globalcontext_insert_atom_maybe_copy(
                    glb, atom_chars, atom_len, copy);
            } else {
                // need to re-encode latin1 to UTF-8
                atom_term = insert_latin1_atom_ext(atom_chars, atom_len, glb);
                if (UNLIKELY(term_is_invalid_term(atom_term))) {
                    return atom_term;
                }
            }

            *eterm_size = ATOM_EXT_BASE_SIZE + atom_len;
            return atom_term;
        }

        case NIL_EXT: {
            *eterm_size = 1;
            return term_nil();
        }

        case STRING_EXT: {
            uint16_t string_size = READ_16_UNALIGNED(external_term_buf + 1);
            *eterm_size = 3 + string_size;
            return term_from_string((uint8_t *) external_term_buf + 3, string_size, heap);
        }

        case BINARY_EXT: {
            uint32_t binary_size = READ_32_UNALIGNED(external_term_buf + 1);
            *eterm_size = 5 + binary_size;
            if (copy) {
                return term_from_literal_binary((uint8_t *) external_term_buf + 5, binary_size, heap, glb);
            } else {
                return term_from_const_binary((uint8_t *) external_term_buf + 5, binary_size, heap, glb);
            }
        }

        case BIT_BINARY_EXT: {
            uint32_t binary_size = READ_32_UNALIGNED(external_term_buf + 1);
            uint8_t last_byte_bits = external_term_buf[5];
            // last_byte_bits is the number of significant bits in the trailing
            // byte and must be in 1..8 (8 meaning byte-aligned), over at least
            // one byte. A zero length is what underflowed the size computation
            // in OTP (CVE-2026-54890); the fixed decoders reject it, as do we.
            if (UNLIKELY(last_byte_bits < 1 || last_byte_bits > 8 || binary_size == 0)) {
                return term_invalid_term();
            }
            *eterm_size = (size_t) BIT_BINARY_EXT_BASE_SIZE + (size_t) binary_size;
            term bin;
            if (copy) {
                bin = term_from_literal_binary((uint8_t *) external_term_buf + 6, binary_size, heap, glb);
            } else {
                bin = term_from_const_binary((uint8_t *) external_term_buf + 6, binary_size, heap, glb);
            }
            if (UNLIKELY(term_is_invalid_term(bin))) {
                return bin;
            }
            // 8 significant bits means byte-aligned.
            if (last_byte_bits == 8) {
                return bin;
            }
            return term_alloc_sub_binary_bits(bin, 0, binary_size - 1, last_byte_bits, heap);
        }

        case EXPORT_EXT: {
            size_t buf_pos = 1;
            size_t element_size;

            term m = parse_simple_term(external_term_buf + buf_pos, &element_size, copy, heap, glb, opts);
            if (UNLIKELY(term_is_invalid_term(m))) {
                return m;
            }
            buf_pos += element_size;

            term f = parse_simple_term(external_term_buf + buf_pos, &element_size, copy, heap, glb, opts);
            if (UNLIKELY(term_is_invalid_term(f))) {
                return f;
            }
            buf_pos += element_size;

            term a = parse_simple_term(external_term_buf + buf_pos, &element_size, copy, heap, glb, opts);
            if (UNLIKELY(term_is_invalid_term(a))) {
                return a;
            }
            buf_pos += element_size;

            if (UNLIKELY((opts & ExternalTermReadSafe) != 0)) {
                // Slightly stricter than OTP: a module that exists in OTP
                // only as an export-entry stub (never actually loaded)
                // would be rejected here, while OTP would accept it.
                if (UNLIKELY(!term_is_integer(a))) {
                    return term_invalid_term();
                }
                avm_int_t arity = term_to_int(a);
                if (UNLIKELY(arity < 0 || arity > 255)) {
                    return term_invalid_term();
                }
                atom_index_t m_idx = term_to_atom_index(m);
                atom_index_t f_idx = term_to_atom_index(f);
                if (!safe_export_is_resolvable(glb, m_idx, f_idx, arity)) {
                    return term_invalid_term();
                }
            }

            *eterm_size = buf_pos;
            return term_make_function_reference(m, f, a, heap);
        }

        case ATOM_UTF8_EXT: {
            uint16_t atom_len = READ_16_UNALIGNED(external_term_buf + 1);
            const uint8_t *atom_chars = external_term_buf + ATOM_EXT_BASE_SIZE;

            if (UNLIKELY(!unicode_is_valid_utf8_buf((const uint8_t *) atom_chars, atom_len))) {
                return term_invalid_term();
            }
            if (UNLIKELY(unicode_buf_utf8_len(atom_chars, atom_len) > 255)) {
                return term_invalid_term();
            }

            term atom_term = globalcontext_insert_atom_maybe_copy(glb, atom_chars, atom_len, copy);
            *eterm_size = ATOM_EXT_BASE_SIZE + atom_len;
            return atom_term;
        }

        case SMALL_ATOM_UTF8_EXT: {
            uint8_t atom_len = *(external_term_buf + 1);
            const uint8_t *atom_chars = external_term_buf + SMALL_ATOM_EXT_BASE_SIZE;

            if (UNLIKELY(!unicode_is_valid_utf8_buf((const uint8_t *) atom_chars, atom_len))) {
                return term_invalid_term();
            }

            term atom_term = globalcontext_insert_atom_maybe_copy(glb, atom_chars, atom_len, copy);
            *eterm_size = SMALL_ATOM_EXT_BASE_SIZE + atom_len;
            return atom_term;
        }

        case NEW_PID_EXT: {
            size_t node_size;
            term node = parse_simple_term(external_term_buf + 1, &node_size, copy, heap, glb, opts);
            if (UNLIKELY(!term_is_atom(node))) {
                return term_invalid_term();
            }
            uint32_t number = READ_32_UNALIGNED(external_term_buf + node_size + 1);
            uint32_t serial = READ_32_UNALIGNED(external_term_buf + node_size + 5);
            uint32_t creation = READ_32_UNALIGNED(external_term_buf + node_size + 9);
            *eterm_size = node_size + 13;
            if (node != NONODE_AT_NOHOST_ATOM) {
                term this_node = glb->node_name;
                uint32_t this_creation = this_node == NONODE_AT_NOHOST_ATOM ? 0 : glb->creation;
                if (node == this_node && creation == this_creation) {
                    return term_from_local_process_id(number);
                } else {
                    return term_make_external_process_id(node, number, serial, creation, heap);
                }
            } else {
                if (UNLIKELY(serial != 0 || creation != 0)) {
                    return term_invalid_term();
                }
                return term_from_local_process_id(number);
            }
        }

        case V4_PORT_EXT: {
            size_t node_size;
            term node = parse_simple_term(external_term_buf + 1, &node_size, copy, heap, glb, opts);
            if (UNLIKELY(!term_is_atom(node))) {
                return term_invalid_term();
            }
            uint64_t number = READ_64_UNALIGNED(external_term_buf + node_size + 1);
            uint32_t creation = READ_32_UNALIGNED(external_term_buf + node_size + 9);
            *eterm_size = node_size + 13;
            if (node != NONODE_AT_NOHOST_ATOM) {
                term this_node = glb->node_name;
                uint32_t this_creation = this_node == NONODE_AT_NOHOST_ATOM ? 0 : glb->creation;
                if (node == this_node && creation == this_creation) {
                    if (UNLIKELY(number > TERM_MAX_LOCAL_PROCESS_ID)) {
                        return term_invalid_term();
                    }
                    return term_port_from_local_process_id(number);
                } else {
                    return term_make_external_port_number(node, number, creation, heap);
                }
            } else {
                if (UNLIKELY(number > TERM_MAX_LOCAL_PROCESS_ID || creation != 0)) {
                    return term_invalid_term();
                }
                return term_port_from_local_process_id(number);
            }
        }

        case NEWER_REFERENCE_EXT: {
            uint16_t len = READ_16_UNALIGNED(external_term_buf + 1);
            size_t node_size;
            term node = parse_simple_term(external_term_buf + 3, &node_size, copy, heap, glb, opts);
            if (UNLIKELY(!term_is_atom(node))) {
                return term_invalid_term();
            }
            uint32_t creation = READ_32_UNALIGNED(external_term_buf + node_size + 3);
            uint32_t data[5];
            for (uint16_t i = 0; i < len; i++) {
                data[i] = READ_32_UNALIGNED(external_term_buf + node_size + 7 + (i * 4));
            }
            *eterm_size = node_size + 7 + (len * 4);
            if (node != NONODE_AT_NOHOST_ATOM || len != 2 || creation != 0) {
                term this_node = glb->node_name;
                uint32_t this_creation = this_node == NONODE_AT_NOHOST_ATOM ? 0 : glb->creation;
                if (len == 2 && node == this_node && creation == this_creation) {
                    uint64_t ticks = ((uint64_t) data[0]) << 32 | data[1];
                    return term_from_ref_ticks(ticks, heap);
                } else if (len == 3 && node == this_node && creation == this_creation) {
                    uint64_t ticks = ((uint64_t) data[0]) << 32 | data[1];
                    uint32_t process_id = data[2];
                    if (UNLIKELY(process_id == INVALID_PROCESS_ID || process_id > TERM_MAX_LOCAL_PROCESS_ID)) {
                        return term_invalid_term();
                    }
                    return term_make_process_reference(process_id, ticks, heap);
                } else if (len == 4 && node == this_node && creation == this_creation) {
                    // This is a resource
                    uint64_t resource_type_ptr = ((uint64_t) data[0]) << 32 | data[1];
                    uint64_t resource_serialize_ref = ((uint64_t) data[2]) << 32 | data[3];
                    return term_from_resource_type_and_serialize_ref(resource_type_ptr, resource_serialize_ref, heap, glb);
                } else {
                    return term_make_external_reference(node, len, data, creation, heap);
                }
            } else {
                uint64_t ticks = ((uint64_t) data[0]) << 32 | data[1];
                return term_from_ref_ticks(ticks, heap);
            }
        }

        default:
            return term_invalid_term();
    }
}

static inline void parse_push_slot(struct TempStack *stack, term *slot, bool *failed)
{
    *slot = term_nil();
    if (UNLIKELY(temp_stack_push(stack, (term) (uintptr_t) slot) != TempStackOk)) {
        *failed = true;
    }
}

static term parse_external_terms(const uint8_t *external_term_buf, size_t *eterm_size, size_t stack_depth, bool copy, Heap *heap, GlobalContext *glb, external_term_read_opts_t opts)
{
    struct TempStack temp_stack;
    // stack_depth comes from calculate_heap_usage(): pre-size the work stack so
    // it never has to grow during decoding.
    if (UNLIKELY(temp_stack_init_with_capacity(&temp_stack, stack_depth) != TempStackOk)) {
        return term_invalid_term();
    }

    term result = term_invalid_term();
    bool failed = false;
    parse_push_slot(&temp_stack, &result, &failed);
    size_t buf_pos = 0;

    while (!failed && !temp_stack_is_empty(&temp_stack)) {
        term entry = temp_stack_pop(&temp_stack);
        if ((entry & TERM_PRIMARY_MASK) == TERM_PRIMARY_BOXED) {
            // A map pushed beneath its key/value slots: all of them, and any
            // map nested in them, are decoded, so its keys can be sorted.
            if (UNLIKELY(!sort_decoded_map(entry, glb))) {
                failed = true;
            }
            continue;
        }
        term *dest = (term *) (uintptr_t) entry;
        const uint8_t *p = external_term_buf + buf_pos;
        switch (p[0]) {
            case SMALL_TUPLE_EXT:
            case LARGE_TUPLE_EXT: {
                size_t arity;
                if (p[0] == SMALL_TUPLE_EXT) {
                    arity = p[1];
                    buf_pos += 2;
                } else {
                    arity = READ_32_UNALIGNED(p + 1);
                    buf_pos += 5;
                }
                term tuple = term_alloc_tuple(arity, heap);
                *dest = tuple;
                term *base = term_to_term_ptr(tuple);
                // Push element slots in reverse so element 0 is decoded first.
                for (size_t i = arity; i >= 1 && !failed; i--) {
                    parse_push_slot(&temp_stack, &base[i], &failed);
                }
                break;
            }

            case LIST_EXT: {
                uint32_t list_len = READ_32_UNALIGNED(p + 1);
                buf_pos += 5;
                if (list_len == 0) {
                    parse_push_slot(&temp_stack, dest, &failed);
                    break;
                }
                term *cells = memory_heap_alloc(heap, (size_t) list_len * CONS_SIZE);
                *dest = term_list_from_list_ptr(cells);
                // Link the spine; the last cell's tail is filled by the parsed tail.
                for (uint32_t k = 0; k + 1 < list_len; k++) {
                    cells[k * CONS_SIZE + LIST_TAIL_INDEX]
                        = term_list_from_list_ptr(cells + (k + 1) * CONS_SIZE);
                }
                // Decode order: head 0, head 1, ..., head n-1, tail. Push reversed.
                parse_push_slot(&temp_stack, &cells[(list_len - 1) * CONS_SIZE + LIST_TAIL_INDEX], &failed);
                for (uint32_t k = list_len; k >= 1 && !failed; k--) {
                    parse_push_slot(&temp_stack, &cells[(k - 1) * CONS_SIZE + LIST_HEAD_INDEX], &failed);
                }
                break;
            }

            case MAP_EXT: {
                uint32_t size = READ_32_UNALIGNED(p + 1);
                buf_pos += 5;
                term map = term_alloc_map(size, heap);
                *dest = map;
                term *mbase = term_to_term_ptr(map);
                term *kbase = term_to_term_ptr(term_get_map_keys(map));
                size_t value_offset = term_get_map_value_offset();
                // Slots are aligned pointers, so the boxed map term is told apart
                // from them when popped.
                if (UNLIKELY(temp_stack_push(&temp_stack, map) != TempStackOk)) {
                    failed = true;
                    break;
                }
                // Decode order: key 0, value 0, key 1, value 1, ... Push reversed.
                for (uint32_t i = size; i >= 1 && !failed; i--) {
                    parse_push_slot(&temp_stack, &mbase[value_offset + (i - 1)], &failed);
                    if (!failed) {
                        parse_push_slot(&temp_stack, &kbase[(i - 1) + 1], &failed);
                    }
                }
                break;
            }

            case RECORD_EXT: {
                uint32_t num_fields = READ_32_UNALIGNED(p + 1);
                uint8_t exported_byte = p[5];
                if (UNLIKELY(exported_byte > 1)) {
                    failed = true;
                    break;
                }
                bool is_exported = exported_byte != 0;
                buf_pos += 6;

                // module, name and the field-name keys are shallow atoms; decode
                // and validate them here so only the field values go on the stack.
                size_t element_size = 0;
                term module_atom = parse_simple_term(external_term_buf + buf_pos, &element_size, copy, heap, glb, opts);
                if (UNLIKELY(term_is_invalid_term(module_atom)) || !term_is_atom(module_atom)) {
                    failed = true;
                    break;
                }
                buf_pos += element_size;

                term name_atom = parse_simple_term(external_term_buf + buf_pos, &element_size, copy, heap, glb, opts);
                if (UNLIKELY(term_is_invalid_term(name_atom)) || !term_is_atom(name_atom)) {
                    failed = true;
                    break;
                }
                buf_pos += element_size;

                const struct RecordDef *def
                    = module_find_record_def_global(glb, module_atom, name_atom);
                if (UNLIKELY(def == NULL || def->num_fields != num_fields
                        || def->is_exported != is_exported)) {
                    failed = true;
                    break;
                }

                for (uint32_t i = 0; i < num_fields; i++) {
                    term key = parse_simple_term(external_term_buf + buf_pos, &element_size, copy, heap, glb, opts);
                    if (UNLIKELY(term_is_invalid_term(key)) || key != def->fields[i].name) {
                        failed = true;
                        break;
                    }
                    buf_pos += element_size;
                }
                if (failed) {
                    break;
                }

                term record = term_alloc_record(def, num_fields, heap);
                *dest = record;
                term *rbase = term_to_term_ptr(record);
                // Field values are stored at rbase[2 .. 2 + num_fields - 1].
                for (size_t i = num_fields; i >= 1 && !failed; i--) {
                    parse_push_slot(&temp_stack, &rbase[1 + i], &failed);
                }
                break;
            }

            case NEW_FUN_EXT: {
                uint8_t arity = p[5];
                uint32_t index = READ_32_UNALIGNED(p + 22);
                uint32_t num_free = READ_32_UNALIGNED(p + 26);
                buf_pos += 30;

                // module, old_index, old_uniq and pid are shallow; decode them
                // here (the pid is only decoded to skip it). Free variables, which
                // may be arbitrarily nested, are filled via the work stack.
                size_t element_size = 0;
                term module = parse_simple_term(external_term_buf + buf_pos, &element_size, copy, heap, glb, opts);
                if (UNLIKELY(term_is_invalid_term(module))) {
                    failed = true;
                    break;
                }
                buf_pos += element_size;
                term old_index = parse_simple_term(external_term_buf + buf_pos, &element_size, copy, heap, glb, opts);
                if (UNLIKELY(term_is_invalid_term(old_index))) {
                    failed = true;
                    break;
                }
                buf_pos += element_size;
                // TODO: old_uniq is marked deprecated in OTP source likely to be removed in OTP29
                term old_uniq = parse_simple_term(external_term_buf + buf_pos, &element_size, copy, heap, glb, opts);
                if (UNLIKELY(term_is_invalid_term(old_uniq))) {
                    failed = true;
                    break;
                }
                buf_pos += element_size;
                // skip pid
                term skipped_pid = parse_simple_term(external_term_buf + buf_pos, &element_size, copy, heap, glb, opts);
                if (UNLIKELY(term_is_invalid_term(skipped_pid))) {
                    failed = true;
                    break;
                }
                buf_pos += element_size;

                Module *mod = globalcontext_get_module(glb, term_to_atom_index(module));
                if (!IS_NULL_PTR(mod)) {
                    uint32_t f_arity, f_old_index, f_old_uniq;
                    if (UNLIKELY(index >= module_get_funs_count(mod))) {
                        // the loaded module has no such fun, keep it unresolved
                        mod = NULL;
                    } else {
                        module_get_fun_arity_old_index_uniq(mod, index, &f_arity, &f_old_index, &f_old_uniq);
                        if (UNLIKELY(f_arity != (arity + num_free) || f_old_index != (uint32_t) term_to_int32(old_index) || f_old_uniq != (uint32_t) term_to_int32(old_uniq))) {
                            mod = NULL;
                        }
                    }
                }
                size_t size = BOXED_FUN_SIZE + num_free;
                if (IS_NULL_PTR(mod)) {
                    size += 3;
                }
                term *boxed_func = memory_heap_alloc(heap, size);
                boxed_func[0] = ((size - 1) << 6) | TERM_BOXED_FUN;
                size_t free_index;
                if (IS_NULL_PTR(mod)) {
                    boxed_func[1] = module;
                    boxed_func[3] = term_from_int(arity);
                    boxed_func[4] = old_index;
                    boxed_func[5] = old_uniq;
                    free_index = 6;
                } else {
                    boxed_func[1] = (term) mod;
                    free_index = 3;
                }
                boxed_func[2] = term_from_int(index);
                *dest = ((term) boxed_func) | TERM_PRIMARY_BOXED;
                for (size_t i = num_free; i >= 1 && !failed; i--) {
                    parse_push_slot(&temp_stack, &boxed_func[free_index + (i - 1)], &failed);
                }
                break;
            }

            default: {
                size_t element_size = 0;
                term value = parse_simple_term(p, &element_size, copy, heap, glb, opts);
                if (UNLIKELY(term_is_invalid_term(value))) {
                    failed = true;
                    break;
                }
                *dest = value;
                buf_pos += element_size;
                break;
            }
        }
    }

    temp_stack_destroy(&temp_stack);
    if (UNLIKELY(failed)) {
        return term_invalid_term();
    }
    *eterm_size = buf_pos;
    return result;
}

static int calculate_simple_heap_usage(const uint8_t *external_term_buf, size_t remaining, size_t *eterm_size, bool copy, external_term_read_opts_t opts, GlobalContext *glb)
{
    bool safe = (opts & ExternalTermReadSafe) != 0;
    if (UNLIKELY(remaining < 1)) {
        return INVALID_TERM_SIZE;
    }
    switch (external_term_buf[0]) {
        case NEW_FLOAT_EXT: {
            if (UNLIKELY(remaining < NEW_FLOAT_EXT_SIZE)) {
                return INVALID_TERM_SIZE;
            }
            *eterm_size = NEW_FLOAT_EXT_SIZE;
            return FLOAT_SIZE;
        }

        case SMALL_INTEGER_EXT: {
            if (UNLIKELY(remaining < SMALL_INTEGER_EXT_SIZE)) {
                return INVALID_TERM_SIZE;
            }
            *eterm_size = SMALL_INTEGER_EXT_SIZE;
            return 0;
        }

        case INTEGER_EXT: {
            if (UNLIKELY(remaining < INTEGER_EXT_SIZE)) {
                return INVALID_TERM_SIZE;
            }
            int32_t value = READ_32_UNALIGNED(external_term_buf + 1);
            *eterm_size = INTEGER_EXT_SIZE;
            return term_boxed_integer_size(value);
        }

        case SMALL_BIG_EXT: {
            size_t num_bytes = external_term_buf[1];
            if (UNLIKELY(remaining < (SMALL_BIG_EXT_BASE_SIZE + num_bytes)
                    || num_bytes > INTN_MAX_UNSIGNED_BYTES_SIZE)) {
                // This branch makes sure than any integer > 256 bits is rejected
                // a badarg will be raised from the caller.
                //
                // We raise badarg (not overflow) for integers > 256 bits because:
                // - overflow is for arithmetic operations exceeding capacity
                // - badarg is for invalid/unsupported serialized terms
                // This keeps error handling consistent across deserialization
                return INVALID_TERM_SIZE;
            }
            uint8_t sign = external_term_buf[2];
            bool is_negative = sign != 0x00;
            *eterm_size = SMALL_BIG_EXT_BASE_SIZE + num_bytes;

            if (LIKELY(num_bytes <= 8)) {
                avm_uint64_t unsigned_value = read_bytes(external_term_buf + 3, num_bytes);
                if (!uint64_does_overflow_int64(unsigned_value, is_negative)) {
                    // Compute the size with the sign as -2^27 or -2^59 can be encoded
                    // on 1 term while 2^27 and 2^59 respectively (32/64 bits) cannot.
                    avm_int64_t value = int64_cond_neg_unsigned(is_negative, unsigned_value);
                    return term_boxed_integer_size(value);
                }
            }

            // num_bytes > 8 bytes || uint64_does_overflow_int64
            size_t required_digits = intn_required_digits_for_unsigned_integer(num_bytes);
            size_t data_size;
            size_t unused_rounded_len;
            term_bigint_size_requirements(required_digits, &data_size, &unused_rounded_len);
            return BOXED_BIGINT_HEAP_SIZE(data_size);
        }

        case ATOM_UTF8_EXT:
        case ATOM_EXT: {
            if (UNLIKELY(remaining < ATOM_EXT_BASE_SIZE)) {
                return INVALID_TERM_SIZE;
            }
            uint16_t atom_len = READ_16_UNALIGNED(external_term_buf + 1);
            remaining -= ATOM_EXT_BASE_SIZE;
            if (UNLIKELY(remaining < atom_len)) {
                return INVALID_TERM_SIZE;
            }
            if (UNLIKELY(safe)) {
                if (!atom_exists_in_table(external_term_buf + ATOM_EXT_BASE_SIZE,
                        atom_len, external_term_buf[0] == ATOM_UTF8_EXT, glb)) {
                    return INVALID_TERM_SIZE;
                }
            }
            *eterm_size = ATOM_EXT_BASE_SIZE + atom_len;
            return 0;
        }

        case NIL_EXT: {
            if (UNLIKELY(remaining < 1)) {
                return INVALID_TERM_SIZE;
            }
            *eterm_size = 1;
            return 0;
        }

        case STRING_EXT: {
            if (UNLIKELY(remaining < STRING_EXT_BASE_SIZE)) {
                return INVALID_TERM_SIZE;
            }
            uint16_t string_size = READ_16_UNALIGNED(external_term_buf + 1);
            remaining -= STRING_EXT_BASE_SIZE;
            if (UNLIKELY(remaining < string_size)) {
                return INVALID_TERM_SIZE;
            }
            *eterm_size = STRING_EXT_BASE_SIZE + string_size;
            return string_size * 2;
        }

        case BINARY_EXT: {
            if (UNLIKELY(remaining < BINARY_EXT_BASE_SIZE)) {
                return INVALID_TERM_SIZE;
            }
            uint32_t binary_size = READ_32_UNALIGNED(external_term_buf + 1);
            remaining -= LIST_EXT_BASE_SIZE;
            if (UNLIKELY(remaining < binary_size)) {
                return INVALID_TERM_SIZE;
            }
            *eterm_size = BINARY_EXT_BASE_SIZE + binary_size;

#if TERM_BYTES == 4
            int size_in_terms = ((binary_size + 4 - 1) >> 2);
#elif TERM_BYTES == 8
            int size_in_terms = ((binary_size + 8 - 1) >> 3);
#else
#error
#endif

            if (copy && term_binary_size_is_heap_binary(binary_size)) {
                return 2 + size_in_terms;
            } else {
                return TERM_BOXED_REFC_BINARY_SIZE;
            }
        }

        case BIT_BINARY_EXT: {
            if (UNLIKELY(remaining < BIT_BINARY_EXT_BASE_SIZE)) {
                return INVALID_TERM_SIZE;
            }
            uint32_t binary_size = READ_32_UNALIGNED(external_term_buf + 1);
            uint8_t last_byte_bits = external_term_buf[5];
            // See BIT_BINARY_EXT in parse_external_terms: 1..8 significant bits
            // over at least one byte.
            if (UNLIKELY(last_byte_bits < 1 || last_byte_bits > 8 || binary_size == 0)) {
                return INVALID_TERM_SIZE;
            }
            remaining -= BIT_BINARY_EXT_BASE_SIZE;
            if (UNLIKELY(remaining < binary_size)) {
                return INVALID_TERM_SIZE;
            }
            *eterm_size = (size_t) BIT_BINARY_EXT_BASE_SIZE + (size_t) binary_size;

#if TERM_BYTES == 4
            int size_in_terms = ((binary_size + 4 - 1) >> 2);
#elif TERM_BYTES == 8
            int size_in_terms = ((binary_size + 8 - 1) >> 3);
#else
#error
#endif

            size_t words;
            if (copy && term_binary_size_is_heap_binary(binary_size)) {
                words = 2 + size_in_terms;
            } else {
                words = TERM_BOXED_REFC_BINARY_SIZE;
            }
            if (last_byte_bits < 8) {
                words += TERM_BOXED_SUB_BINARY_SIZE;
            }
            return words;
        }

        case EXPORT_EXT: {
            if (UNLIKELY(remaining < 1)) {
                return INVALID_TERM_SIZE;
            }
            int heap_usage = 1;
            int buf_pos = 1;
            remaining -= 1;
            for (int i = 0; i < 3; i++) {
                if (UNLIKELY(remaining < 1)) {
                    return INVALID_TERM_SIZE;
                }
                uint8_t tag = external_term_buf[buf_pos];
                bool ok_tag = (i < 2)
                    ? (tag == ATOM_EXT || tag == ATOM_UTF8_EXT || tag == SMALL_ATOM_UTF8_EXT)
                    : (tag == SMALL_INTEGER_EXT || tag == INTEGER_EXT);
                if (UNLIKELY(!ok_tag)) {
                    return INVALID_TERM_SIZE;
                }
                size_t element_size = 0;
                int u = calculate_simple_heap_usage(external_term_buf + buf_pos, remaining, &element_size, copy, opts, glb);
                if (UNLIKELY(u == INVALID_TERM_SIZE)) {
                    return INVALID_TERM_SIZE;
                }
                u += 1;
                heap_usage += u;
                buf_pos += element_size;
                if (UNLIKELY(remaining < element_size)) {
                    return INVALID_TERM_SIZE;
                }
                remaining -= element_size;
            }

            *eterm_size = buf_pos;
            return heap_usage;
        }

        case SMALL_ATOM_UTF8_EXT: {
            if (UNLIKELY(remaining < SMALL_ATOM_EXT_BASE_SIZE)) {
                return INVALID_TERM_SIZE;
            }
            uint8_t atom_len = *(external_term_buf + 1);
            remaining -= SMALL_ATOM_EXT_BASE_SIZE;
            if (UNLIKELY(remaining < atom_len)) {
                return INVALID_TERM_SIZE;
            }
            if (UNLIKELY(safe)) {
                if (!atom_exists_in_table(external_term_buf + SMALL_ATOM_EXT_BASE_SIZE,
                        atom_len, true, glb)) {
                    return INVALID_TERM_SIZE;
                }
            }
            *eterm_size = SMALL_ATOM_EXT_BASE_SIZE + atom_len;
            return 0;
        }

        case NEW_PID_EXT:
        case V4_PORT_EXT: {
            if (UNLIKELY(remaining < 1)) {
                return INVALID_TERM_SIZE;
            }
            remaining -= 1;
            int buf_pos = 1;
            size_t heap_size = EXTERNAL_PID_SIZE;
            size_t node_size = 0;
            int u = calculate_simple_heap_usage(external_term_buf + buf_pos, remaining, &node_size, copy, opts, glb);
            if (UNLIKELY(u == INVALID_TERM_SIZE)) {
                return INVALID_TERM_SIZE;
            }
            if (external_term_buf[1] == SMALL_ATOM_UTF8_EXT) {
                // Check if it's non-distributed node, in which case it's always a local pid
                if (external_term_buf[2] == strlen("nonode@nohost") && memcmp(external_term_buf + 3, "nonode@nohost", strlen("nonode@nohost")) == 0) {
                    heap_size = 0;
                }
                // If this is our node, but we're distributed, we'll allocate more memory and may not use it.
                // This way we're sure to not go out of bounds if distribution changes between now and when we deserialize
            } else if (UNLIKELY(external_term_buf[1] != ATOM_EXT
                           && external_term_buf[1] != ATOM_UTF8_EXT)) {
                return INVALID_TERM_SIZE;
            }
            buf_pos += node_size;
            remaining -= node_size;
            if (UNLIKELY(remaining < 3 * 4)) {
                return INVALID_TERM_SIZE;
            }
            *eterm_size = buf_pos + 12;
            return heap_size + u;
        }

        case NEWER_REFERENCE_EXT: {
            if (UNLIKELY(remaining < 3)) {
                return INVALID_TERM_SIZE;
            }
            remaining -= 3;
            int buf_pos = 3;
            uint16_t len = READ_16_UNALIGNED(external_term_buf + 1);
            if (UNLIKELY(len == 0 || len > 5)) {
                return INVALID_TERM_SIZE;
            }
            size_t heap_size = EXTERNAL_REF_SIZE(len);
            size_t node_size = 0;
            int u = calculate_simple_heap_usage(external_term_buf + buf_pos, remaining, &node_size, copy, opts, glb);
            if (UNLIKELY(u == INVALID_TERM_SIZE)) {
                return INVALID_TERM_SIZE;
            }
            bool is_nonode = false;
            if (external_term_buf[3] == SMALL_ATOM_UTF8_EXT) {
                is_nonode = external_term_buf[4] == strlen("nonode@nohost") && memcmp(external_term_buf + 5, "nonode@nohost", strlen("nonode@nohost")) == 0;
                // See above for pids
            } else if (UNLIKELY(external_term_buf[3] != ATOM_EXT
                           && external_term_buf[3] != ATOM_UTF8_EXT)) {
                return INVALID_TERM_SIZE;
            }
            buf_pos += node_size;
            remaining -= node_size;
            if (UNLIKELY(remaining < (size_t) ((len + 1) * 4))) {
                return INVALID_TERM_SIZE;
            }
            // Only a nonode@nohost reference with 2 words and creation 0 is always
            // decoded as a short local reference. Any other reference may be decoded
            // as an external reference, depending on the node and creation at decode
            // time, and EXTERNAL_REF_SIZE() is also enough for any local reference.
            if (is_nonode && len == 2 && READ_32_UNALIGNED(external_term_buf + buf_pos) == 0) {
                heap_size = TERM_BOXED_REFERENCE_SHORT_SIZE;
            }
            *eterm_size = buf_pos + 4 + (len * 4);
            return heap_size + u;
        }

        default:
            return INVALID_TERM_SIZE;
    }
}

static int calculate_heap_usage(const uint8_t *external_term_buf, size_t remaining, size_t *eterm_size, size_t *stack_depth, bool copy, external_term_read_opts_t opts, GlobalContext *glb)
{
    size_t buf_pos = 0;
    int heap_usage = 0;
    // Number of sub-terms still to be read. This equals, at every step, the
    // number of slots parse_external_terms() would have on its work stack, so
    // its peak value, plus the maps below, is the work-stack capacity the
    // parse needs.
    size_t pending = 1;
    size_t max_pending = 1;
    // parse_external_terms() also keeps each map on the work stack until its
    // keys are decoded and sorted; counting every map bounds those entries.
    size_t maps = 0;

    while (pending > 0) {
        if (UNLIKELY(remaining < 1)) {
            return INVALID_TERM_SIZE;
        }
        const uint8_t *p = external_term_buf + buf_pos;
        size_t children = 0;
        int term_heap;

        switch (p[0]) {
            case SMALL_TUPLE_EXT:
            case LARGE_TUPLE_EXT: {
                size_t arity;
                if (p[0] == SMALL_TUPLE_EXT) {
                    if (UNLIKELY(remaining < 2)) {
                        return INVALID_TERM_SIZE;
                    }
                    arity = p[1];
                    buf_pos += 2;
                    remaining -= 2;
                } else {
                    if (UNLIKELY(remaining < 5)) {
                        return INVALID_TERM_SIZE;
                    }
                    arity = READ_32_UNALIGNED(p + 1);
                    buf_pos += 5;
                    remaining -= 5;
                }
                if (UNLIKELY(remaining < arity)) {
                    return INVALID_TERM_SIZE;
                }
                // tuple instance: 1 header word + 1 word per element
                if (UNLIKELY(arity > (size_t) INT_MAX - 1)) {
                    return INVALID_TERM_SIZE;
                }
                term_heap = (int) (1 + arity);
                children = arity;
                break;
            }

            case LIST_EXT: {
                if (UNLIKELY(remaining < 5)) {
                    return INVALID_TERM_SIZE;
                }
                uint32_t list_len = READ_32_UNALIGNED(p + 1);
                buf_pos += 5;
                remaining -= 5;
                if (list_len == 0) {
                    term_heap = 0;
                    children = 1;
                    break;
                }
                if (UNLIKELY(remaining < (size_t) list_len + 1)) {
                    return INVALID_TERM_SIZE;
                }
                // one cons cell (2 words) per element
                if (UNLIKELY((size_t) list_len > ((size_t) INT_MAX) / 2)) {
                    return INVALID_TERM_SIZE;
                }
                term_heap = (int) (2 * (size_t) list_len);
                children = (size_t) list_len + 1; // elements + tail
                break;
            }

            case MAP_EXT: {
                if (UNLIKELY(remaining < 5)) {
                    return INVALID_TERM_SIZE;
                }
                uint32_t size = READ_32_UNALIGNED(p + 1);
                buf_pos += 5;
                remaining -= 5;
                if (UNLIKELY((size_t) size > remaining / 2)) {
                    return INVALID_TERM_SIZE;
                }
                // term_alloc_map(size) allocates the map box (2 + size words) and
                // the keys tuple (1 + size words) = 3 + 2*size words total, as given
                // by TERM_MAP_SIZE / term_map_size_in_terms().
                if (UNLIKELY((size_t) size > (((size_t) INT_MAX) - 3) / 2)) {
                    return INVALID_TERM_SIZE;
                }
                term_heap = (int) term_map_size_in_terms(size);
                children = 2 * (size_t) size; // key/value pairs
                maps++;
                break;
            }

            case RECORD_EXT: {
                if (UNLIKELY(remaining < 6)) {
                    return INVALID_TERM_SIZE;
                }
                uint32_t num_fields = READ_32_UNALIGNED(p + 1);
                buf_pos += 6;
                remaining -= 6;
                if (UNLIKELY(num_fields > (uint32_t) (INT_MAX / 4))) {
                    return INVALID_TERM_SIZE;
                }
                // module, name and the field-name keys are shallow atoms; decode
                // them inline so only the field values become pending.
                size_t inline_count = 2 + (size_t) num_fields;
                if (UNLIKELY(remaining < inline_count + num_fields)) {
                    return INVALID_TERM_SIZE;
                }
                int rec_heap = (int) (num_fields + 2); // record instance words
                for (size_t i = 0; i < inline_count; i++) {
                    size_t element_size = 0;
                    int u = calculate_simple_heap_usage(external_term_buf + buf_pos, remaining, &element_size, copy, opts, glb);
                    if (UNLIKELY(u == INVALID_TERM_SIZE)) {
                        return INVALID_TERM_SIZE;
                    }
                    if (UNLIKELY(remaining < element_size)) {
                        return INVALID_TERM_SIZE;
                    }
                    if (UNLIKELY(u > INT_MAX - rec_heap)) {
                        return INVALID_TERM_SIZE;
                    }
                    rec_heap += u;
                    buf_pos += element_size;
                    remaining -= element_size;
                }
                term_heap = rec_heap;
                children = num_fields; // field values
                break;
            }

            case NEW_FUN_EXT: {
                if (UNLIKELY(remaining < 30)) {
                    return INVALID_TERM_SIZE;
                }
                uint32_t len = READ_32_UNALIGNED(p + 1);
                uint32_t num_free = READ_32_UNALIGNED(p + 26);
                if (UNLIKELY(remaining < (size_t) len + 1)) {
                    return INVALID_TERM_SIZE;
                }
                buf_pos += 30;
                remaining -= 30;
                // If module doesn't match or exist, we'll need 3 more for arity, old_index and old_uniq
                size_t fun_overhead = (size_t) BOXED_FUN_SIZE + num_free + 3;
                if (UNLIKELY(fun_overhead > (size_t) INT_MAX)) {
                    return INVALID_TERM_SIZE;
                }
                int fun_heap = (int) fun_overhead;
                // validate module atom, old index, old uniq, pid (even when there
                // are no free variables, so that the `safe` flag check on the
                // module atom is enforced)
                for (int i = 0; i < 4; i++) {
                    if (UNLIKELY(remaining < 1)) {
                        return INVALID_TERM_SIZE;
                    }
                    uint8_t tag = (external_term_buf + buf_pos)[0];
                    bool ok_tag;
                    switch (i) {
                        case 0:
                            // module: atom
                            ok_tag = (tag == ATOM_EXT || tag == ATOM_UTF8_EXT
                                || tag == SMALL_ATOM_UTF8_EXT);
                            break;
                        case 1:
                        case 2:
                            // old_index, old_uniq: integer
                            ok_tag = (tag == SMALL_INTEGER_EXT || tag == INTEGER_EXT);
                            break;
                        default:
                            // pid: only NEW_PID_EXT is decoded by parse_external_terms
                            ok_tag = (tag == NEW_PID_EXT);
                            break;
                    }
                    if (UNLIKELY(!ok_tag)) {
                        return INVALID_TERM_SIZE;
                    }
                    size_t element_size = 0;
                    int u = calculate_simple_heap_usage(external_term_buf + buf_pos, remaining, &element_size, copy, opts, glb);
                    if (UNLIKELY(u == INVALID_TERM_SIZE)) {
                        return INVALID_TERM_SIZE;
                    }
                    if (UNLIKELY(remaining < element_size)) {
                        return INVALID_TERM_SIZE;
                    }
                    if (UNLIKELY(u > INT_MAX - fun_heap)) {
                        return INVALID_TERM_SIZE;
                    }
                    fun_heap += u;
                    buf_pos += element_size;
                    remaining -= element_size;
                }
                if (UNLIKELY(remaining < num_free)) {
                    return INVALID_TERM_SIZE;
                }
                term_heap = fun_heap;
                children = num_free; // free variables
                break;
            }

            default: {
                size_t element_size = 0;
                int u = calculate_simple_heap_usage(external_term_buf + buf_pos, remaining, &element_size, copy, opts, glb);
                if (UNLIKELY(u == INVALID_TERM_SIZE)) {
                    return INVALID_TERM_SIZE;
                }
                if (UNLIKELY(remaining < element_size)) {
                    return INVALID_TERM_SIZE;
                }
                term_heap = u;
                buf_pos += element_size;
                remaining -= element_size;
                children = 0;
                break;
            }
        }

        if (UNLIKELY(term_heap > INT_MAX - heap_usage)) {
            return INVALID_TERM_SIZE;
        }
        heap_usage += term_heap;
        pending = pending - 1 + children;
        if (pending > max_pending) {
            max_pending = pending;
        }
    }

    *eterm_size = buf_pos;
    *stack_depth = max_pending + maps;
    return heap_usage;
}

external_term_write_result_t external_term_compute_external_size_raw(
    term t, size_t *size, GlobalContext *glb)
{
    *size = compute_external_size(t, glb);

    return ExternalTermWriteOk;
}

external_term_write_result_t external_term_serialize_term_raw(term t, void *buf, GlobalContext *glb)
{
    serialize_term(buf, t, glb);

    return ExternalTermWriteOk;
}
