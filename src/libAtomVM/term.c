/*
 * This file is part of AtomVM.
 *
 * Copyright 2018,2019 Davide Bettio <davide@uninstall.it>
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

#include "term.h"

#include "atom.h"
#include "atom_table.h"
#include "context.h"
#include "defaultatoms.h"
#include "interop.h"
#include "intn.h"
#include "module.h"
#include "tempstack.h"
#include "utils.h"

#include <assert.h>
#include <ctype.h>
#include <inttypes.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>

// intn doesn't depend on term
_Static_assert(
    (int) TermPositiveInteger == (int) IntNPositiveInteger, "term/intn definition mismatch");
_Static_assert(
    (int) TermNegativeInteger == (int) IntNNegativeInteger, "term/intn definition mismatch");

// Make sure avm_int_t can always fit into size_t
_Static_assert(SIZE_MAX >= AVM_INT_MAX, "SIZE_MAX < AVM_INT_MAX is an unsupported configuration.");

// Fields of a local fun. A fun decoded by binary_to_term when its module was
// not loaded keeps the module name, arity, old index and old uniq in the fun,
// followed by the free variables, instead of a pointer to the module.
struct LocalFun
{
    term module_name;
    uint32_t index;
    uint32_t old_index;
    uint32_t old_uniq;
    uint32_t num_freeze;
    const term *freeze;
};

static void term_get_local_fun(const term *boxed_value, struct LocalFun *fun)
{
    fun->index = term_to_int32(boxed_value[2]);
    if (term_is_atom(boxed_value[1])) {
        fun->module_name = boxed_value[1];
        fun->old_index = term_to_int32(boxed_value[4]);
        fun->old_uniq = term_to_int32(boxed_value[5]);
        fun->num_freeze = term_get_size_from_boxed_header(boxed_value[0]) - 5;
        fun->freeze = boxed_value + 6;
    } else {
        const Module *fun_module = (const Module *) boxed_value[1];
        uint32_t arity;
        fun->module_name = module_get_name(fun_module);
        module_get_fun_arity_old_index_uniq(fun_module, fun->index, &arity, &fun->old_index, &fun->old_uniq);
        fun->num_freeze = module_get_fun_freeze(fun_module, fun->index);
        fun->freeze = boxed_value + 3;
    }
}

enum TermTypeIndex
{
    TERM_TYPE_INDEX_INVALID = 0,
    TERM_TYPE_INDEX_INTEGER = 1,
    TERM_TYPE_INDEX_FLOAT = 2,
    TERM_TYPE_INDEX_ATOM = 3,
    TERM_TYPE_INDEX_REFERENCE = 4,
    TERM_TYPE_INDEX_FUNCTION = 5,
    TERM_TYPE_INDEX_PORT = 6,
    TERM_TYPE_INDEX_PID = 7,
    TERM_TYPE_INDEX_TUPLE = 8,
    TERM_TYPE_INDEX_RECORD = 9,
    TERM_TYPE_INDEX_MAP = 10,
    TERM_TYPE_INDEX_NIL = 11,
    TERM_TYPE_INDEX_NON_EMPTY_LIST = 12,
    TERM_TYPE_INDEX_BINARY = 13,
};

struct FprintfFun
{
    PrinterFun base;
    FILE *stream;
};

struct SnprintfFun
{
    PrinterFun base;
    int size;
    char *buf;
};

const term empty_tuple = 0;

int fprintf_printer(PrinterFun *fun, const char *fmt, ...)
{
    int ret;

    va_list args;
    va_start(args, fmt);

    FILE *stream = CONTAINER_OF(fun, struct FprintfFun, base)->stream;
    ret = vfprintf(stream, fmt, args);

    va_end(args);

    return ret;
}

int snprintf_printer(PrinterFun *fun, const char *fmt, ...)
{
    int ret;

    va_list args;
    va_start(args, fmt);

    struct SnprintfFun *snpf = CONTAINER_OF(fun, struct SnprintfFun, base);
    ret = vsnprintf(snpf->buf, snpf->size, fmt, args);
    snpf->buf += ret;
    snpf->size -= ret;

    va_end(args);

    return ret;
}

void term_display(FILE *fd, term t, const Context *ctx)
{
    term_fprint(fd, t, ctx->global);
}

int term_fprint(FILE *stream, term t, const GlobalContext *global)
{
    struct FprintfFun fprintf_fun = {
        .base = {
            .print = fprintf_printer },
        .stream = stream
    };

    return term_funprint(&fprintf_fun.base, t, global);
}

int term_snprint(char *buf, size_t size, term t, const GlobalContext *global)
{
    struct SnprintfFun snprintf_fun = {
        .base = {
            .print = snprintf_printer },
        .buf = buf,
        .size = size
    };

    return term_funprint(&snprintf_fun.base, t, global);
}

int term_funprint(PrinterFun *fun, term t, const GlobalContext *global)
{
    if (term_is_atom(t)) {
        atom_index_t atom_index = term_to_atom_index(t);
        size_t atom_len;
        const uint8_t *atom_data = atom_table_get_atom_string(global->atom_table, atom_index, &atom_len);
        return fun->print(fun, "%.*s", (int) atom_len, atom_data);

    } else if (term_is_integer(t)) {
        avm_int_t iv = term_to_int(t);
        return fun->print(fun, AVM_INT_FMT, iv);

    } else if (term_is_nil(t)) {
        return fun->print(fun, "[]");

    } else if (term_is_nonempty_list(t)) {
        int is_printable = 1;
        term list_item = t;
        while (term_is_nonempty_list(list_item)) {
            term head = term_get_list_head(list_item);
            is_printable = is_printable && term_is_uint8(head) && isprint(term_to_uint8(head));
            list_item = term_get_list_tail(list_item);
        }
        // improper lists are not printable
        if (!term_is_nil(list_item)) {
            is_printable = 0;
        }

        if (is_printable) {
            int ok;
            char *printable = interop_list_to_string(t, &ok);
            if (LIKELY(ok)) {
                int ret = fun->print(fun, "\"%s\"", printable);
                free(printable);
                return ret;
            } else {
                return fun->print(fun, "???");
            }

        } else {
            int ret = fun->print(fun, "[");
            if (UNLIKELY(ret < 0)) {
                return ret;
            }
            int display_separator = 0;
            while (term_is_nonempty_list(t)) {
                if (display_separator) {
                    ret += fun->print(fun, ",");
                } else {
                    display_separator = 1;
                }

                int printed = term_funprint(fun, term_get_list_head(t), global);
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;
                t = term_get_list_tail(t);
            }
            if (!term_is_nil(t)) {
                int printed = fun->print(fun, "|");
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;

                printed = term_funprint(fun, t, global);
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;
            }
            int printed = fun->print(fun, "]");
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;
            return ret;
        }
    } else if (term_is_local_pid(t)) {
        int32_t process_id = term_to_local_process_id(t);
        return fun->print(fun, "<0.%" PRIu32 ".0>", process_id);

    } else if (term_is_external_pid(t)) {
        uint32_t node_atom_index = term_to_atom_index(term_get_external_node(t));
        uint32_t number = term_get_external_pid_process_id(t);
        uint32_t serial = term_get_external_pid_serial(t);
        // creation is not printed
        return fun->print(fun, "<%" PRIu32 ".%" PRIu32 ".%" PRIu32 ">", node_atom_index, number, serial);

    } else if (term_is_local_port(t)) {
        // Update also PORT_AS_CSTRING_LEN when changing this format string
        int32_t process_id = term_to_local_process_id(t);
        return fun->print(fun, "#Port<0.%" PRIu32 ">", process_id);

    } else if (term_is_external_port(t)) {
        // Update also PORT_AS_CSTRING_LEN when changing this format string
        uint32_t node_atom_index = term_to_atom_index(term_get_external_node(t));
        uint64_t number = term_get_external_port_number(t);
        // creation is not printed
        return fun->print(fun, "#Port<%" PRIu32 ".%" PRIu64 ">", node_atom_index, number);

    } else if (term_is_function(t)) {
        const term *boxed_value = term_to_const_term_ptr(t);

        if (term_is_external_fun(t)) {
            term module_atom = boxed_value[1];
            term function_atom = boxed_value[2];
            int arity = term_to_int(boxed_value[3]);

            atom_index_t module_atom_index = term_to_atom_index(module_atom);
            size_t module_name_len;
            const uint8_t *module_name = atom_table_get_atom_string(global->atom_table, module_atom_index, &module_name_len);

            atom_index_t function_atom_index = term_to_atom_index(function_atom);
            size_t function_name_len;
            const uint8_t *function_name = atom_table_get_atom_string(global->atom_table, function_atom_index, &function_name_len);

            // fun m:f/a
            int ret = fun->print(fun, "fun %.*s:%.*s/%i", (int) module_name_len, module_name,
                (int) function_name_len, function_name, arity);
            return ret;

        } else {
            struct LocalFun local_fun;
            term_get_local_fun(boxed_value, &local_fun);

            atom_index_t module_atom_index = term_to_atom_index(local_fun.module_name);
            size_t module_name_len;
            const uint8_t *module_name = atom_table_get_atom_string(global->atom_table, module_atom_index, &module_name_len);
            int ret = fun->print(fun, "#Fun<%.*s.%" PRIu32 ".%" PRIu32 ">", (int) module_name_len,
                module_name, local_fun.old_index, local_fun.old_uniq);
            return ret;
        }

    } else if (term_is_record(t)) {
        const struct RecordDef *def = term_get_record_def(t);
        atom_index_t mod_idx = term_to_atom_index(def->module);
        atom_index_t name_idx = term_to_atom_index(def->name);
        size_t mod_len = 0;
        const uint8_t *mod_str = atom_table_get_atom_string(global->atom_table, mod_idx, &mod_len);
        size_t name_len = 0;
        const uint8_t *name_str = atom_table_get_atom_string(global->atom_table, name_idx, &name_len);
        int ret = fun->print(fun, "#%.*s:%.*s{",
            (int) mod_len, mod_str, (int) name_len, name_str);
        if (UNLIKELY(ret < 0)) {
            return ret;
        }
        size_t num_fields = term_get_record_num_fields(t);
        for (size_t i = 0; i < num_fields; i++) {
            if (i != 0) {
                int printed = fun->print(fun, ",");
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;
            }
            atom_index_t key_idx = term_to_atom_index(def->fields[i].name);
            size_t key_len = 0;
            const uint8_t *key_str = atom_table_get_atom_string(global->atom_table, key_idx, &key_len);
            int printed = fun->print(fun, "%.*s=", (int) key_len, key_str);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;
            printed = term_funprint(fun, term_get_record_value(t, i), global);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;
        }
        int printed = fun->print(fun, "}");
        if (UNLIKELY(printed < 0)) {
            return printed;
        }
        ret += printed;
        return ret;

    } else if (term_is_tuple(t)) {
        int ret = fun->print(fun, "{");
        if (UNLIKELY(ret < 0)) {
            return ret;
        }

        int tuple_size = term_get_tuple_arity(t);
        for (int i = 0; i < tuple_size; i++) {
            if (i != 0) {
                int printed = fun->print(fun, ",");
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;
            }
            int printed = term_funprint(fun, term_get_tuple_element(t, i), global);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;
        }

        int printed = fun->print(fun, "}");
        if (UNLIKELY(printed < 0)) {
            return printed;
        }
        ret += printed;
        return ret;

    } else if (term_is_map(t)) {
        int ret = fun->print(fun, "#{");
        if (UNLIKELY(ret < 0)) {
            return ret;
        }

        int map_size = term_get_map_size(t);
        for (int i = 0; i < map_size; i++) {
            if (i != 0) {
                int printed = fun->print(fun, ",");
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;
            }
            int printed = term_funprint(fun, term_get_map_key(t, i), global);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;

            printed = fun->print(fun, "=>");
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;

            printed = term_funprint(fun, term_get_map_value(t, i), global);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;
        }

        int printed = fun->print(fun, "}");
        if (UNLIKELY(printed < 0)) {
            return printed;
        }
        ret += printed;
        return ret;

    } else if (term_is_bitstring(t)) {
        int len = term_binary_size(t);
        const unsigned char *binary_data = (const unsigned char *) term_binary_data(t);
        uint8_t trailing_bits = (uint8_t) (term_bit_size(t) % 8);

        // The empty binary has no printable form: OTP prints <<>>, not <<"">>.
        int is_printable = (trailing_bits == 0) && (len > 0);
        for (int i = 0; i < len; i++) {
            if (!isprint(binary_data[i])) {
                is_printable = 0;
                break;
            }
        }

        int ret = fun->print(fun, "<<");
        if (UNLIKELY(ret < 0)) {
            return ret;
        }

        if (is_printable) {
            int printed = fun->print(fun, "\"%.*s\"", len, binary_data);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;

        } else {
            int display_separator = 0;
            for (int i = 0; i < len; i++) {
                if (display_separator) {
                    int printed = fun->print(fun, ",");
                    if (UNLIKELY(printed < 0)) {
                        return printed;
                    }
                    ret += printed;
                } else {
                    display_separator = 1;
                }

                uint8_t c = (uint8_t) binary_data[i];
                int printed = fun->print(fun, "%i", (int) c);
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;
            }
        }
        if (trailing_bits != 0) {
            uint8_t trailing_value = (uint8_t) (binary_data[len] >> (8 - trailing_bits));
            int printed = fun->print(fun, "%s%u:%u", len != 0 ? "," : "",
                (unsigned int) trailing_value, (unsigned int) trailing_bits);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;
        }
        int printed = fun->print(fun, ">>");
        if (UNLIKELY(printed < 0)) {
            return printed;
        }
        ret += printed;
        return ret;

    } else if (term_is_resource_reference(t)) {
        // Update also REF_AS_CSTRING_LEN when changing this format string
        struct RefcBinary *refc_binary = term_resource_refc_binary_ptr(t);
        uint64_t resource_type_ptr = (uintptr_t) refc_binary->resource_type;
        uint64_t resource_ptr = (uintptr_t) refc_binary->data;
        return fun->print(fun, "#Ref<0.%" PRIu32 ".%" PRIu32 ".%" PRIu32 ".%" PRIu32 ">", (uint32_t) (resource_type_ptr >> 32), (uint32_t) resource_type_ptr, (uint32_t) (resource_ptr >> 32), (uint32_t) resource_ptr);

    } else if (term_is_process_reference(t)) {
        int32_t process_id = term_process_ref_to_process_id(t);
        uint64_t ref_ticks = term_to_ref_ticks(t);

        // Update also REF_AS_CSTRING_LEN when changing this format string
        return fun->print(fun, "#Ref<%" PRId32 ".%" PRIu32 ".%" PRIu32 ">", process_id, (uint32_t) (ref_ticks >> 32), (uint32_t) ref_ticks);
    } else if (term_is_local_reference(t)) {
        // Update also REF_AS_CSTRING_LEN when changing this format string
        uint64_t ref_ticks = term_to_ref_ticks(t);
        return fun->print(fun, "#Ref<0.%" PRIu32 ".%" PRIu32 ">", (uint32_t) (ref_ticks >> 32), (uint32_t) ref_ticks);

    } else if (term_is_external_reference(t)) {
        // Update also REF_AS_CSTRING_LEN when changing this format string
        uint32_t node_atom_index = term_to_atom_index(term_get_external_node(t));
        uint32_t len = term_get_external_reference_len(t);
        const uint32_t *data = term_get_external_reference_words(t);
        // creation is not printed
        int ret = fun->print(fun, "#Ref<%" PRIu32, node_atom_index);
        for (int i = len - 1; i >= 0; i--) {
            ret += fun->print(fun, ".%" PRIu32, data[i]);
        }
        ret += fun->print(fun, ">");
        return ret;

    } else if (term_is_boxed_integer(t)) {
        int size = term_boxed_size(t);
        switch (size) {
            case 1:
                return fun->print(fun, AVM_INT_FMT, term_unbox_int(t));

#if BOXED_TERMS_REQUIRED_FOR_INT64 == 2
            case 2:
                return fun->print(fun, AVM_INT64_FMT, term_unbox_int64(t));
#endif
            default: {
                const intn_digit_t *intn_data;
                size_t intn_data_len;
                intn_integer_sign_t sign;
                term_to_bigint(t, &intn_data, &intn_data_len, &sign);
                size_t unused_s_len;
                char *s = intn_to_string(intn_data, intn_data_len, sign, 10, &unused_s_len);
                if (IS_NULL_PTR(s)) {
                    return -1;
                }
                int print_res = fun->print(fun, "%s", s);
                free(s);
                return print_res;
            }
        }

    } else if (term_is_float(t)) {
        avm_float_t f = term_to_float(t);
        return fun->print(fun, AVM_FLOAT_FMT, f);

    } else {
        return fun->print(fun, "Unknown term type: %" TERM_U_FMT, t);
    }
}

static enum TermTypeIndex term_type_to_index(term t)
{
    switch (t & TERM_PRIMARY_MASK) {
        case TERM_PRIMARY_CP:
            // invalid term
            return TERM_TYPE_INDEX_INVALID;
        case TERM_PRIMARY_LIST:
            return TERM_TYPE_INDEX_NON_EMPTY_LIST;
        case TERM_PRIMARY_BOXED: {
            const term *boxed_value = term_to_const_term_ptr(t);

            switch (boxed_value[0] & TERM_BOXED_TAG_MASK) {
                case TERM_BOXED_TUPLE:
                    return TERM_TYPE_INDEX_TUPLE;
                case TERM_BOXED_RECORD:
                    return TERM_TYPE_INDEX_RECORD;
                case TERM_BOXED_POSITIVE_INTEGER:
                    return TERM_TYPE_INDEX_INTEGER;
                case TERM_BOXED_NEGATIVE_INTEGER:
                    return TERM_TYPE_INDEX_INTEGER;
                case TERM_BOXED_REF:
                    return TERM_TYPE_INDEX_REFERENCE;
                case TERM_BOXED_FUN:
                    return TERM_TYPE_INDEX_FUNCTION;
                case TERM_BOXED_FLOAT:
                    return TERM_TYPE_INDEX_FLOAT;
                case TERM_BOXED_REFC_BINARY:
                case TERM_BOXED_HEAP_BINARY:
                case TERM_BOXED_SUB_BINARY:
                    return TERM_TYPE_INDEX_BINARY;
                case TERM_BOXED_MAP:
                    return TERM_TYPE_INDEX_MAP;
                case TERM_BOXED_EXTERNAL_PID:
                    return TERM_TYPE_INDEX_PID;
                case TERM_BOXED_EXTERNAL_PORT:
                    return TERM_TYPE_INDEX_PORT;
                case TERM_BOXED_EXTERNAL_REF:
                    return TERM_TYPE_INDEX_REFERENCE;
                default:
                    UNREACHABLE();
            }
        } break;
        case TERM_PRIMARY_IMMED:
            switch (t & TERM_IMMED_TAG_MASK) {
                case TERM_PID_TAG:
                    return TERM_TYPE_INDEX_PID;
                case TERM_PORT_TAG:
                    return TERM_TYPE_INDEX_PORT;
                case TERM_IMMED2_TAG: {
                    switch (t & TERM_IMMED2_TAG_MASK) {
                        case TERM_IMMED2_ATOM:
                            return TERM_TYPE_INDEX_ATOM;
                        case TERM_NIL:
                            return TERM_TYPE_INDEX_NIL;
                        default:
                            UNREACHABLE();
                    }
                }
                case TERM_INTEGER_TAG:
                    return TERM_TYPE_INDEX_INTEGER;
                default:
                    UNREACHABLE();
            }
        default:
            UNREACHABLE();
    }
}

#define BEGIN_MAP_KEY TERM_RESERVED_MARKER(1)
#define END_MAP_KEY TERM_RESERVED_MARKER(0)

#define CMP_POP_AND_CONTINUE()               \
    other = temp_stack_pop(&temp_stack);     \
    if (other == BEGIN_MAP_KEY) {            \
        map_key_nesting++;                   \
        other = temp_stack_pop(&temp_stack); \
    } else if (other == END_MAP_KEY) {       \
        map_key_nesting--;                   \
        other = temp_stack_pop(&temp_stack); \
    }                                        \
    t = temp_stack_pop(&temp_stack);

TermCompareResult term_compare(term t, term other, TermCompareOpts opts, GlobalContext *global)
{
    struct TempStack temp_stack;
    if (UNLIKELY(temp_stack_init(&temp_stack) != TempStackOk)) {
        return TermCompareMemoryAllocFail;
    }

    if (UNLIKELY(temp_stack_push(&temp_stack, t) != TempStackOk)) {
        return TermCompareMemoryAllocFail;
    }
    if (UNLIKELY(temp_stack_push(&temp_stack, other) != TempStackOk)) {
        return TermCompareMemoryAllocFail;
    }

    TermCompareResult result = TermEquals;
    int map_key_nesting = 0;

    while (!temp_stack_is_empty(&temp_stack)) {
        if (t == other) {
            CMP_POP_AND_CONTINUE();

        } else {
            enum TermTypeIndex type_t = term_type_to_index(t);
            enum TermTypeIndex type_other = term_type_to_index(other);
            if (type_t == type_other) {
                switch (type_t) {
                    case TERM_TYPE_INDEX_INTEGER: {
                        if (term_is_integer(t) && term_is_integer(other)) {
                            avm_int_t t_int = term_to_int(t);
                            avm_int_t other_int = term_to_int(other);
                            // They cannot be equal
                            result = (t_int > other_int) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }

                        term_integer_sign_t t_sign;
                        size_t t_size;
                        if (term_is_boxed(t)) {
                            t_sign = term_boxed_integer_sign(t);
                            t_size = term_boxed_size(t);
                        } else {
                            t_sign = term_integer_sign_from_int(term_to_int(t));
                            t_size = 0;
                        }
                        term_integer_sign_t other_sign;
                        size_t other_size;
                        if (term_is_boxed(other)) {
                            other_sign = term_boxed_integer_sign(other);
                            other_size = term_boxed_size(other);
                        } else {
                            other_sign = term_integer_sign_from_int(term_to_int(other));
                            other_size = 0;
                        }

                        _Static_assert(
                            TermPositiveInteger < TermNegativeInteger, "Unexpected sign definition in term.h");
                        if (t_sign < other_sign) {
                            result = TermGreaterThan;
                            goto unequal;
                        } else if (t_sign > other_sign) {
                            result = TermLessThan;
                            goto unequal;
                        }

                        TermCompareResult more_digits_result;
                        TermCompareResult less_digits_result;
                        if (t_sign == TermPositiveInteger) {
                            more_digits_result = TermGreaterThan;
                            less_digits_result = TermLessThan;
                        } else {
                            more_digits_result = TermLessThan;
                            less_digits_result = TermGreaterThan;
                        }

                        if (t_size == other_size) {
                            const term *t_ptr = term_to_const_term_ptr(t);
                            const term *other_ptr = term_to_const_term_ptr(other);
                            if (t_size == 1) {
                                if (t_ptr[1] != other_ptr[1]) {
                                    result = (t_ptr[1] > other_ptr[1]) ? TermGreaterThan : TermLessThan;
                                    goto unequal;
                                }
#if BOXED_TERMS_REQUIRED_FOR_INT64 == 2
                            } else if (t_size == 2) {
                                avm_int64_t t64 = term_unbox_int64(t);
                                avm_int64_t other64 = term_unbox_int64(other);
                                if (t64 != other64) {
                                    result = (t64 > other64) ? TermGreaterThan : TermLessThan;
                                    goto unequal;
                                }
#endif
                            } else {
#if __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
                                // on 64-bit big endian systems, term size is 64 bit, so a term
                                // contains 2 intn_digit_t
                                // however inside a big integer digits are in "little endian" order
                                // so comparison cannot be directly done in 64-bit chunks
                                intn_digit_t *t_digits = (intn_digit_t *) t_ptr;
                                intn_digit_t *other_digits = (intn_digit_t *) other_ptr;
                                size_t digits_per_term = (sizeof(term) / sizeof(intn_digit_t));
                                size_t digit_count = (1 + t_size) * digits_per_term;
                                // t_digits[0] ... t_digits[digits_per_term - 1] is the boxed header
                                for (size_t i = digit_count - 1; i >= digits_per_term; i--) {
                                    if (t_digits[i] != other_digits[i]) {
                                        result = (t_digits[i] > other_digits[i]) ? more_digits_result
                                                                                 : less_digits_result;
                                        goto unequal;
                                    }
                                }
#elif __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
                                for (size_t i = t_size; i >= 1; i--) {
                                    if (t_ptr[i] != other_ptr[i]) {
                                        result = (t_ptr[i] > other_ptr[i]) ? more_digits_result
                                                                           : less_digits_result;
                                        goto unequal;
                                    }
                                }
#else
#error "Unsupported endianness"
#endif
                            }
                            CMP_POP_AND_CONTINUE();
                            break;

                        } else if (t_size > other_size) {
                            result = more_digits_result;
                            goto unequal;
                        } else {
                            result = less_digits_result;
                            goto unequal;
                        }
                    }

                    case TERM_TYPE_INDEX_REFERENCE: {
                        if (!term_is_external(t) && !term_is_external(other)) {
                            uint32_t len, other_len;
                            if (term_is_resource_reference(t)) {
                                len = 4;
                            } else if (term_is_process_reference(t)) {
                                len = 3;
                            } else {
                                len = 2;
                            }
                            if (term_is_resource_reference(other)) {
                                other_len = 4;
                            } else if (term_is_process_reference(other)) {
                                other_len = 3;
                            } else {
                                other_len = 2;
                            }
                            if (len == other_len) {
                                uint32_t data[len];
                                uint32_t other_data[len];
                                if (len == 2) {
                                    int64_t t_ticks = term_to_ref_ticks(t);
                                    data[0] = t_ticks >> 32;
                                    data[1] = (uint32_t) t_ticks;
                                    int64_t other_ticks = term_to_ref_ticks(other);
                                    other_data[0] = other_ticks >> 32;
                                    other_data[1] = (uint32_t) other_ticks;
                                } else if (len == 3) {
                                    int64_t t_ticks = term_to_ref_ticks(t);
                                    data[0] = t_ticks >> 32;
                                    data[1] = (uint32_t) t_ticks;
                                    data[2] = term_process_ref_to_process_id(t);
                                    int64_t other_ticks = term_to_ref_ticks(other);
                                    other_data[0] = other_ticks >> 32;
                                    other_data[1] = (uint32_t) other_ticks;
                                    other_data[2] = term_process_ref_to_process_id(other);
                                } else {
                                    // len == 4
                                    struct RefcBinary *refc = term_resource_refc_binary_ptr(t);
                                    uint64_t resource_type = (uintptr_t) refc->resource_type;
                                    uint64_t resource = (uintptr_t) refc->data;
                                    data[0] = resource_type >> 32;
                                    data[1] = (uint32_t) resource_type;
                                    data[2] = resource >> 32;
                                    data[3] = (uint32_t) resource;
                                    refc = term_resource_refc_binary_ptr(other);
                                    resource_type = (uintptr_t) refc->resource_type;
                                    resource = (uintptr_t) refc->data;
                                    other_data[0] = resource_type >> 32;
                                    other_data[1] = (uint32_t) resource_type;
                                    other_data[2] = resource >> 32;
                                    other_data[3] = (uint32_t) resource;
                                }
                                // Comparison is done in reverse order
                                for (int i = len - 1; i >= 0; i--) {
                                    if (data[i] != other_data[i]) {
                                        result = (data[i] > other_data[i]) ? TermGreaterThan : TermLessThan;
                                        goto unequal;
                                    }
                                }
                                CMP_POP_AND_CONTINUE();
                                break;
                            } else {
                                result = (len > other_len) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }
                        } else {
                            term node = term_is_external(t) ? term_get_external_node(t) : NONODE_AT_NOHOST_ATOM;
                            term other_node = term_is_external(other) ? term_get_external_node(other) : NONODE_AT_NOHOST_ATOM;
                            if (node == other_node) {
                                uint32_t creation = term_is_external(t) ? term_get_external_node_creation(t) : 0;
                                uint32_t other_creation = term_is_external(other) ? term_get_external_node_creation(other) : 0;
                                if (creation == other_creation) {
                                    uint32_t len, other_len;
                                    if (term_is_external(t)) {
                                        len = term_get_external_reference_len(t);
                                    } else if (term_is_resource_reference(t)) {
                                        len = 4;
                                    } else if (term_is_process_reference(t)) {
                                        len = 3;
                                    } else {
                                        len = 2;
                                    }
                                    if (term_is_external(other)) {
                                        other_len = term_get_external_reference_len(other);
                                    } else if (term_is_resource_reference(other)) {
                                        other_len = 4;
                                    } else if (term_is_process_reference(other)) {
                                        other_len = 3;
                                    } else {
                                        other_len = 2;
                                    }
                                    if (len == other_len) {
                                        const uint32_t *data;
                                        const uint32_t *other_data;
                                        if (len == 2) {
                                            uint32_t local_data[2];
                                            if (term_is_external(t)) {
                                                data = term_get_external_reference_words(t);
                                            } else {
                                                int64_t ref_ticks = term_to_ref_ticks(t);
                                                local_data[0] = ref_ticks >> 32;
                                                local_data[1] = (uint32_t) ref_ticks;
                                                data = local_data;
                                            }
                                            if (term_is_external(other)) {
                                                other_data = term_get_external_reference_words(other);
                                            } else {
                                                int64_t ref_ticks = term_to_ref_ticks(other);
                                                local_data[0] = ref_ticks >> 32;
                                                local_data[1] = (uint32_t) ref_ticks;
                                                other_data = local_data;
                                            }
                                        } else if (len == 3) {
                                            uint32_t local_data[3];
                                            if (term_is_external(t)) {
                                                data = term_get_external_reference_words(t);
                                            } else {
                                                int64_t ref_ticks = term_to_ref_ticks(t);
                                                local_data[0] = ref_ticks >> 32;
                                                local_data[1] = (uint32_t) ref_ticks;
                                                local_data[2] = term_process_ref_to_process_id(t);
                                                data = local_data;
                                            }
                                            if (term_is_external(other)) {
                                                other_data = term_get_external_reference_words(other);
                                            } else {
                                                int64_t ref_ticks = term_to_ref_ticks(other);
                                                local_data[0] = ref_ticks >> 32;
                                                local_data[1] = (uint32_t) ref_ticks;
                                                local_data[2] = term_process_ref_to_process_id(other);
                                                other_data = local_data;
                                            }
                                        } else {
                                            // len == 4 (one is a resource)
                                            uint32_t local_data[4];
                                            if (term_is_external(t)) {
                                                data = term_get_external_reference_words(t);
                                            } else {
                                                struct RefcBinary *refc = term_resource_refc_binary_ptr(t);
                                                uint64_t resource_type = (uintptr_t) refc->resource_type;
                                                uint64_t resource = (uintptr_t) refc->data;
                                                local_data[0] = resource_type >> 32;
                                                local_data[1] = (uint32_t) resource_type;
                                                local_data[2] = resource >> 32;
                                                local_data[3] = (uint32_t) resource;
                                                data = local_data;
                                            }
                                            if (term_is_external(other)) {
                                                other_data = term_get_external_reference_words(other);
                                            } else {
                                                struct RefcBinary *refc = term_resource_refc_binary_ptr(other);
                                                uint64_t resource_type = (uintptr_t) refc->resource_type;
                                                uint64_t resource = (uintptr_t) refc->data;
                                                local_data[0] = resource_type >> 32;
                                                local_data[1] = (uint32_t) resource_type;
                                                local_data[2] = resource >> 32;
                                                local_data[3] = (uint32_t) resource;
                                                other_data = local_data;
                                            }
                                        }
                                        // Comparison is done in reverse order
                                        for (int i = len - 1; i >= 0; i--) {
                                            if (data[i] != other_data[i]) {
                                                result = (data[i] > other_data[i]) ? TermGreaterThan : TermLessThan;
                                                goto unequal;
                                            }
                                        }
                                        CMP_POP_AND_CONTINUE();
                                        break;
                                    } else {
                                        result = (len > other_len) ? TermGreaterThan : TermLessThan;
                                        goto unequal;
                                    }
                                } else {
                                    result = (creation > other_creation) ? TermGreaterThan : TermLessThan;
                                    goto unequal;
                                }
                            } else {
                                t = node;
                                other = other_node;
                                break;
                            }
                        }
                    }
                    case TERM_TYPE_INDEX_FUNCTION: {
                        if (term_is_external_fun(t) && term_is_external_fun(other)) {
                            const term *boxed_value = term_to_const_term_ptr(t);
                            term module_atom = boxed_value[1];
                            term function_atom = boxed_value[2];
                            term arity = boxed_value[3];

                            const term *other_boxed_value = term_to_const_term_ptr(other);
                            term other_module_atom = other_boxed_value[1];
                            term other_function_atom = other_boxed_value[2];
                            term other_arity = other_boxed_value[3];

                            if (temp_stack_push(&temp_stack, arity) != TempStackOk
                                || temp_stack_push(&temp_stack, other_arity) != TempStackOk
                                || temp_stack_push(&temp_stack, function_atom) != TempStackOk
                                || temp_stack_push(&temp_stack, other_function_atom) != TempStackOk) {
                                return TermCompareMemoryAllocFail;
                            }

                            t = module_atom;
                            other = other_module_atom;
                        } else if (!term_is_external_fun(t) && !term_is_external_fun(other)) {
                            struct LocalFun local_fun;
                            term_get_local_fun(term_to_const_term_ptr(t), &local_fun);
                            atom_index_t module_atom_index = term_to_atom_index(local_fun.module_name);

                            struct LocalFun other_local_fun;
                            term_get_local_fun(term_to_const_term_ptr(other), &other_local_fun);
                            atom_index_t other_module_atom_index = term_to_atom_index(other_local_fun.module_name);

                            int module_cmp_result = atom_table_cmp_using_atom_index(
                                global->atom_table, module_atom_index, other_module_atom_index);

                            if (module_cmp_result != 0) {
                                result = (module_cmp_result > 0) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }

                            uint32_t fun_index = local_fun.index;
                            uint32_t other_fun_index = other_local_fun.index;

                            if (fun_index != other_fun_index) {
                                result = (fun_index > other_fun_index) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }

                            uint32_t old_uniq = local_fun.old_uniq;
                            uint32_t other_old_uniq = other_local_fun.old_uniq;

                            if (old_uniq != other_old_uniq) {
                                result = (old_uniq > other_old_uniq) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }

                            uint32_t num_freeze = local_fun.num_freeze;
                            uint32_t other_num_freeze = other_local_fun.num_freeze;

                            if (num_freeze != other_num_freeze) {
                                result = (num_freeze > other_num_freeze) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            } else if (num_freeze == 0) {
                                CMP_POP_AND_CONTINUE();
                            } else {
                                for (uint32_t i = num_freeze - 1; i >= 1; i--) {
                                    if (temp_stack_push(&temp_stack, local_fun.freeze[i]) != TempStackOk
                                        || temp_stack_push(&temp_stack, other_local_fun.freeze[i]) != TempStackOk) {
                                        return TermCompareMemoryAllocFail;
                                    }
                                }

                                t = local_fun.freeze[0];
                                other = other_local_fun.freeze[0];
                            }

                        } else {
                            result = term_is_external_fun(t) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }

                        break;
                    }
                    case TERM_TYPE_INDEX_NON_EMPTY_LIST: {
                        term t_tail = term_get_list_tail(t);
                        term other_tail = term_get_list_tail(other);
                        // invalid term is used as a term lower than any other
                        // so "a" < "ab" -> true can be implemented.
                        if (term_is_nil(t_tail)) {
                            t_tail = term_invalid_term();
                        }
                        if (term_is_nil(other_tail)) {
                            other_tail = term_invalid_term();
                        }
                        if (UNLIKELY(temp_stack_push(&temp_stack, t_tail) != TempStackOk)) {
                            return TermCompareMemoryAllocFail;
                        }
                        if (UNLIKELY(temp_stack_push(&temp_stack, other_tail) != TempStackOk)) {
                            return TermCompareMemoryAllocFail;
                        }
                        t = term_get_list_head(t);
                        other = term_get_list_head(other);
                        break;
                    }
                    case TERM_TYPE_INDEX_TUPLE: {
                        int tuple_size = term_get_tuple_arity(t);
                        int other_tuple_size = term_get_tuple_arity(other);

                        if (tuple_size != other_tuple_size) {
                            result = (tuple_size > other_tuple_size) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }

                        if (tuple_size > 0) {
                            for (int i = tuple_size - 1; i >= 1; i--) {
                                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_tuple_element(t, i))
                                        != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_tuple_element(other, i))
                                        != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                            }
                            t = term_get_tuple_element(t, 0);
                            other = term_get_tuple_element(other, 0);

                        } else {
                            CMP_POP_AND_CONTINUE();
                        }
                        break;
                    }
                    case TERM_TYPE_INDEX_RECORD: {
                        const struct RecordDef *def_t = term_get_record_def(t);
                        const struct RecordDef *def_o = term_get_record_def(other);
                        if (def_t != def_o) {
                            if (def_t->module != def_o->module) {
                                TermCompareResult atom_cmp = term_compare(
                                    def_t->module, def_o->module, opts, global);
                                if (atom_cmp == TermCompareMemoryAllocFail) {
                                    return TermCompareMemoryAllocFail;
                                }
                                result = atom_cmp;
                                goto unequal;
                            }
                            if (def_t->name != def_o->name) {
                                TermCompareResult atom_cmp = term_compare(
                                    def_t->name, def_o->name, opts, global);
                                if (atom_cmp == TermCompareMemoryAllocFail) {
                                    return TermCompareMemoryAllocFail;
                                }
                                result = atom_cmp;
                                goto unequal;
                            }
                            if (def_t->is_exported != def_o->is_exported) {
                                // false < true
                                result = def_t->is_exported ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }
                            if (def_t->num_fields != def_o->num_fields) {
                                result = (def_t->num_fields > def_o->num_fields)
                                    ? TermGreaterThan
                                    : TermLessThan;
                                goto unequal;
                            }
                            for (size_t i = 0; i < def_t->num_fields; i++) {
                                if (def_t->fields[i].name != def_o->fields[i].name) {
                                    TermCompareResult key_cmp = term_compare(
                                        def_t->fields[i].name, def_o->fields[i].name, opts, global);
                                    if (key_cmp == TermCompareMemoryAllocFail) {
                                        return TermCompareMemoryAllocFail;
                                    }
                                    result = key_cmp;
                                    goto unequal;
                                }
                            }
                        }

                        size_t n = term_get_record_num_fields(t);
                        if (n > 0) {
                            for (size_t i = n - 1; i >= 1; i--) {
                                if (UNLIKELY(temp_stack_push(&temp_stack,
                                                 term_get_record_value(t, i))
                                        != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                                if (UNLIKELY(temp_stack_push(&temp_stack,
                                                 term_get_record_value(other, i))
                                        != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                            }
                            t = term_get_record_value(t, 0);
                            other = term_get_record_value(other, 0);
                        } else {
                            CMP_POP_AND_CONTINUE();
                        }
                        break;
                    }
                    case TERM_TYPE_INDEX_BINARY: {
                        size_t t_bits = term_bit_size(t);
                        size_t other_bits = term_bit_size(other);

                        const unsigned char *t_data = (const unsigned char *) term_binary_data(t);
                        const unsigned char *other_data = (const unsigned char *) term_binary_data(other);

                        size_t cmp_bits = (t_bits > other_bits) ? other_bits : t_bits;
                        size_t cmp_bytes = cmp_bits / 8;

                        int memcmp_result = memcmp(t_data, other_data, cmp_bytes);
                        if (memcmp_result != 0) {
                            result = (memcmp_result > 0) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }
                        // Compare the trailing partial byte over its valid bits only.
                        size_t rem_bits = cmp_bits % 8;
                        if (rem_bits != 0) {
                            unsigned char mask = (unsigned char) (0xFF << (8 - rem_bits));
                            unsigned char tb = t_data[cmp_bytes] & mask;
                            unsigned char ob = other_data[cmp_bytes] & mask;
                            if (tb != ob) {
                                result = (tb > ob) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }
                        }
                        if (t_bits == other_bits) {
                            CMP_POP_AND_CONTINUE();
                            break;
                        } else {
                            result = (t_bits > other_bits) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }
                    }
                    case TERM_TYPE_INDEX_MAP: {
                        int t_size = term_get_map_size(t);
                        int other_size = term_get_map_size(other);

                        if (t_size != other_size) {
                            result = (t_size > other_size) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }
                        if (t_size > 0) {
                            for (int i = t_size - 1; i >= 1; i--) {
                                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_map_value(t, i))
                                        != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_map_value(other, i))
                                        != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                                if (UNLIKELY(
                                        temp_stack_push(&temp_stack, END_MAP_KEY) != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                                if (UNLIKELY(
                                        temp_stack_push(&temp_stack, term_get_map_key(t, i)) != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_map_key(other, i))
                                        != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                                if (UNLIKELY(
                                        temp_stack_push(&temp_stack, BEGIN_MAP_KEY) != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                            }
                            if (UNLIKELY(temp_stack_push(&temp_stack, term_get_map_value(t, 0)) != TempStackOk)) {
                                return TermCompareMemoryAllocFail;
                            }
                            if (UNLIKELY(temp_stack_push(&temp_stack, term_get_map_value(other, 0)) != TempStackOk)) {
                                return TermCompareMemoryAllocFail;
                            }
                            map_key_nesting++;
                            if (UNLIKELY(temp_stack_push(&temp_stack, END_MAP_KEY) != TempStackOk)) {
                                return TermCompareMemoryAllocFail;
                            }
                            t = term_get_map_key(t, 0);
                            other = term_get_map_key(other, 0);
                        } else {
                            CMP_POP_AND_CONTINUE();
                            break;
                        }
                    } break;
                    case TERM_TYPE_INDEX_FLOAT: {
                        avm_float_t t_float = term_to_float(t);
                        avm_float_t other_float = term_to_float(other);
                        if (t_float == other_float) {
                            CMP_POP_AND_CONTINUE();
                            break;
                        } else {
                            result = (t_float > other_float) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }
                    } break;
                    case TERM_TYPE_INDEX_ATOM: {
                        int t_atom_index = term_to_atom_index(t);
                        int other_atom_index = term_to_atom_index(other);

                        // it cannot be equal since we check for term equality as first thing
                        // so let's ignore 0
                        int atom_cmp_result = atom_table_cmp_using_atom_index(
                            global->atom_table, t_atom_index, other_atom_index);
                        result = (atom_cmp_result > 0) ? TermGreaterThan : TermLessThan;
                        goto unequal;
                    }
                    case TERM_TYPE_INDEX_PID: {
                        uint32_t process_id = term_is_external(t) ? term_get_external_pid_process_id(t) : (uint32_t) term_to_local_process_id(t);
                        uint32_t other_process_id = term_is_external(other) ? term_get_external_pid_process_id(other) : (uint32_t) term_to_local_process_id(other);
                        if (process_id == other_process_id) {
                            uint32_t serial = term_is_external(t) ? term_get_external_pid_serial(t) : 0;
                            uint32_t other_serial = term_is_external(other) ? term_get_external_pid_serial(other) : 0;
                            if (serial == other_serial) {
                                term node = term_is_external(t) ? term_get_external_node(t) : NONODE_AT_NOHOST_ATOM;
                                term other_node = term_is_external(other) ? term_get_external_node(other) : NONODE_AT_NOHOST_ATOM;
                                if (node == other_node) {
                                    uint32_t creation = term_is_external(t) ? term_get_external_node_creation(t) : 0;
                                    uint32_t other_creation = term_is_external(other) ? term_get_external_node_creation(other) : 0;
                                    if (creation == other_creation) {
                                        CMP_POP_AND_CONTINUE();
                                        break;
                                    } else {
                                        result = (creation > other_creation) ? TermGreaterThan : TermLessThan;
                                        goto unequal;
                                    }
                                } else {
                                    t = node;
                                    other = other_node;
                                    break;
                                }
                            } else {
                                result = (serial > other_serial) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }
                        } else {
                            result = (process_id > other_process_id) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }
                    }
                    case TERM_TYPE_INDEX_PORT: {
                        term node = term_is_external(t) ? term_get_external_node(t) : NONODE_AT_NOHOST_ATOM;
                        term other_node = term_is_external(other) ? term_get_external_node(other) : NONODE_AT_NOHOST_ATOM;
                        if (node == other_node) {
                            uint32_t creation = term_is_external(t) ? term_get_external_node_creation(t) : 0;
                            uint32_t other_creation = term_is_external(other) ? term_get_external_node_creation(other) : 0;
                            if (creation == other_creation) {
                                uint64_t port_number = term_is_external(t) ? term_get_external_port_number(t) : (uint64_t) term_to_local_process_id(t);
                                uint64_t other_port_number = term_is_external(other) ? term_get_external_port_number(other) : (uint64_t) term_to_local_process_id(other);
                                if (port_number == other_port_number) {
                                    CMP_POP_AND_CONTINUE();
                                    break;
                                } else {
                                    result = (port_number > other_port_number) ? TermGreaterThan : TermLessThan;
                                    goto unequal;
                                }
                            } else {
                                result = (creation > other_creation) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }
                        } else {
                            t = node;
                            other = other_node;
                            break;
                        }
                    }
                    default:
                        UNREACHABLE();
                }
            } else if ((((type_t == TERM_TYPE_INDEX_FLOAT && type_other == TERM_TYPE_INDEX_INTEGER)
                           || (type_t == TERM_TYPE_INDEX_INTEGER && type_other == TERM_TYPE_INDEX_FLOAT)))
                && ((opts & TermCompareExact) != TermCompareExact) && (map_key_nesting == 0)) {
                avm_float_t t_float = term_conv_to_float(t);
                avm_float_t other_float = term_conv_to_float(other);
                if (t_float == other_float) {
                    CMP_POP_AND_CONTINUE();
                } else {
                    result = (t_float > other_float) ? TermGreaterThan : TermLessThan;
                    break;
                }
            } else {
                result = (type_t > type_other) ? TermGreaterThan : TermLessThan;
                break;
            }
        }
    }

unequal:
    temp_stack_destroy(&temp_stack);

    return result;
}

void term_get_function_mfa(term fun, term *m, term *f, term *a)
{
    TERM_DEBUG_ASSERT(term_is_fun(fun));

    const term *boxed_value = term_to_const_term_ptr(fun);
    if (term_is_external_fun(fun)) {
        if (m != NULL) {
            *m = boxed_value[1];
        }
        if (f != NULL) {
            *f = boxed_value[2];
        }
        if (a != NULL) {
            *a = boxed_value[3];
        }
        return;
    }
    if (term_is_atom(boxed_value[1])) {
        // fun decoded when its module was not loaded, its name is not known
        if (m != NULL) {
            *m = boxed_value[1];
        }
        if (f != NULL) {
            *f = term_nil();
        }
        if (a != NULL) {
            *a = boxed_value[3];
        }
        return;
    }

    Module *module = (Module *) boxed_value[1];
    if (m != NULL) {
        *m = module_get_name(module);
    }
    if (f != NULL) {
        uint32_t fun_index = term_to_int32(boxed_value[2]);

        uint32_t label, arity, n_freeze;
        module_get_fun(module, fun_index, &label, &arity, &n_freeze);

        atom_index_t fun_name;
        bool has_local_name = module_get_function_from_label(module, label, &fun_name, (int *) &arity);

        *f = has_local_name ? term_from_atom_index(fun_name) : term_nil();
    }
    if (a != NULL) {
        uint32_t fun_index = term_to_int32(boxed_value[2]);

        uint32_t label, arity, n_freeze;
        module_get_fun(module, fun_index, &label, &arity, &n_freeze);
        TERM_DEBUG_ASSERT(arity <= 255);

        *a = term_from_int11((int16_t) arity);
    }
}

term term_alloc_refc_binary(size_t size, bool is_const, Heap *heap, GlobalContext *glb)
{
    if (UNLIKELY(size > TERM_MAX_BINARY_SIZE)) {
        return term_invalid_term();
    }
    term *boxed_value = memory_heap_alloc(heap, TERM_BOXED_REFC_BINARY_SIZE);
    boxed_value[0] = ((TERM_BOXED_REFC_BINARY_SIZE - 1) << 6) | TERM_BOXED_REFC_BINARY;
    boxed_value[1] = (term) size;
    boxed_value[2] = (term) is_const ? RefcBinaryIsConst : RefcNoFlags;
    term ret = ((term) boxed_value) | TERM_PRIMARY_BOXED;
    if (is_const) {
        boxed_value[3] = (term) NULL;
        // TODO Consider making const refc binaries 4 words instead of 6
        boxed_value[4] = term_nil(); // mso_list is not used
        boxed_value[5] = term_nil(); // for const binaries
    } else {
        struct RefcBinary *refc = refc_binary_create_refc(size);
        if (IS_NULL_PTR(refc)) {
            // TODO propagate error to callers of this function, e.g., as an invalid term
            fprintf(stderr, "memory_create_refc_binary: Unable to allocate %zu bytes for refc_binary.\n", size);
            return term_invalid_term();
        }
        boxed_value[3] = (term) refc;
        refc->ref_count = 1; // added to mso list, increment ref count
        heap->root->mso_list = term_list_init_prepend(boxed_value + REFC_BINARY_CONS_OFFSET, ret, heap->root->mso_list);
        synclist_append(&glb->refc_binaries, &refc->head);
    }
    return ret;
}

term term_from_refc_binary(struct RefcBinary *refc, Heap *heap, GlobalContext *glb)
{
    term *boxed_value = memory_heap_alloc(heap, TERM_BOXED_REFC_BINARY_SIZE);
    boxed_value[0] = ((TERM_BOXED_REFC_BINARY_SIZE - 1) << 6) | TERM_BOXED_REFC_BINARY;
    boxed_value[1] = (term) refc->size;
    boxed_value[2] = RefcNoFlags;
    boxed_value[3] = (term) refc;
    term ret = ((term) boxed_value) | TERM_PRIMARY_BOXED;
    refc->ref_count = 1; // this heap's MSO list owns it from here
    heap->root->mso_list = term_list_init_prepend(boxed_value + REFC_BINARY_CONS_OFFSET, ret, heap->root->mso_list);
    synclist_append(&glb->refc_binaries, &refc->head);
    return ret;
}

term term_reuse_binary(term src, size_t size, Heap *heap, GlobalContext *glb)
{
    if (term_is_sub_binary(src)) {
        // OTP compiler only emits private_append for bitstrings with offset at 0
        assert(term_get_sub_binary_offset(src) == 0);
        src = term_get_sub_binary_ref(src);
    }
    if (term_is_refc_binary(src) && !term_refc_binary_is_const(src)) {
        term *boxed_value = term_to_term_ptr(src);
        struct RefcBinary *old_refc = (struct RefcBinary *) boxed_value[3];
        size_t old_size = old_refc->size;

        // Only reuse if refcount is 1 (only this term references it)
        if (old_refc->ref_count == 1) {
            // Lock the list of refc binaries while we're trying to realloc.
            struct ListHead *refc_binaries = synclist_wrlock(&glb->refc_binaries);

            // Remove from list before realloc because realloc might move the memory
            list_remove(&old_refc->head);

            // Realloc to new size.
            size_t n = sizeof(struct RefcBinary) + size;
            struct RefcBinary *new_refc = realloc(old_refc, n);
            if (IS_NULL_PTR(new_refc)) {
                // Re-add to list before unlocking
                // Some versions of gcc don't know that if allocation fails,
                // original pointer is still valid
#pragma GCC diagnostic push
#if (defined(__GNUC__) && !defined(__clang__) && __GNUC__ >= 12)
#pragma GCC diagnostic ignored "-Wuse-after-free"
#endif
                list_append(refc_binaries, &old_refc->head);
#pragma GCC diagnostic pop
                synclist_unlock(&glb->refc_binaries);
                fprintf(stderr, "term_reuse_binary: Unable to reallocate %zu bytes for refc_binary.\n", size);
                return term_invalid_term();
            }

            // Update size
            new_refc->size = size;

            // Zero the new part if size increased
            if (LIKELY(size > old_size)) {
                memset((char *) &new_refc->data + old_size, 0, size - old_size);
            }

            // Update the boxed value to point to the new refc BEFORE unlocking
            // so other threads see a consistent state
            boxed_value[1] = (term) size;
            boxed_value[3] = (term) new_refc;

            // Re-add to list after realloc (whether pointer changed or not)
            list_append(refc_binaries, &new_refc->head);

            // Unlock the list of refc binaries
            synclist_unlock(&glb->refc_binaries);

            // Return the same term (boxed_value pointer hasn't changed)
            return src;
        }
    }
    // Not a refc binary or it's a const refc binary - create a new one
    size_t src_size = term_binary_size(src);
    term t = term_create_empty_binary(size, heap, glb);
    if (UNLIKELY(term_is_invalid_term(t))) {
        return t;
    }
    // Copy the source data (up to the smaller of src_size and size)
    size_t copy_size = src_size < size ? src_size : size;
    memcpy((void *) term_binary_data(t), (void *) term_binary_data(src), copy_size);
    return t;
}

static term find_binary(term binary_or_state)
{
    term t = binary_or_state;
    while (term_is_match_state(t) || term_is_sub_binary(t)) {
        if (term_is_match_state(t)) {
            t = term_get_match_state_binary(t);
        } else { // term_is_sub_binary
            t = term_get_sub_binary_ref(t);
        }
    }
    return t;
}

term term_alloc_sub_binary(term binary_or_state, size_t offset, size_t len, Heap *heap)
{
    return term_alloc_sub_binary_bits(binary_or_state, offset, len, 0, heap);
}

// boxed[2] packs the byte offset and the trailing bit count in a single word.
// Binaries are capped at TERM_MAX_BINARY_SIZE bytes so that no valid offset can
// be truncated by the shift, and so that term_bit_size cannot wrap.
_Static_assert(((TERM_MAX_BINARY_SIZE << 3) | 0x7) >> 3 == TERM_MAX_BINARY_SIZE,
    "the largest binary offset must round-trip through the packed encoding");
_Static_assert(TERM_MAX_BINARY_SIZE <= (SIZE_MAX - 7) / 8,
    "term_bit_size must not overflow for the largest binary");

term term_alloc_sub_binary_bits(term binary_or_state, size_t offset, size_t len, uint8_t trailing_bits, Heap *heap)
{
    term *boxed = memory_heap_alloc(heap, TERM_BOXED_SUB_BINARY_SIZE);
    term binary = find_binary(binary_or_state);

    boxed[0] = ((TERM_BOXED_SUB_BINARY_SIZE - 1) << 6) | TERM_BOXED_SUB_BINARY;
    boxed[1] = (term) len;
    boxed[2] = (term) ((offset << 3) | trailing_bits);
    boxed[3] = binary;

    return ((term) boxed) | TERM_PRIMARY_BOXED;
}

term term_get_map_assoc(term map, term key, GlobalContext *glb)
{
    int pos = term_find_map_pos(map, key, glb);
    if (pos == TERM_MAP_NOT_FOUND) {
        return term_invalid_term();
    } else if (UNLIKELY(pos == TERM_MAP_MEMORY_ALLOC_FAIL)) {
        // TODO: do not AVM_ABORT, return out of memory error
        AVM_ABORT();
    }
    return term_get_map_value(map, pos);
}

avm_float_t term_conv_to_float(term t)
{
    if (term_is_float(t)) {
        return term_to_float(t);
    } else if (term_is_integer(t)) {
        return term_to_int(t);
    } else if (term_is_boxed_integer(t)) {
        size_t boxed_size = term_boxed_size(t);
        switch (boxed_size) {
            case 0:
                UNREACHABLE();
            case 1:
                return term_unbox_int(t);
#if BOXED_TERMS_REQUIRED_FOR_INT64 == 2
            case 2:
                return term_unbox_int64(t);
#endif
            default: {
                const intn_digit_t *num;
                size_t num_len;
                intn_integer_sign_t num_sign;
                term_to_bigint(t, &num, &num_len, &num_sign);

                return intn_to_double(num, num_len, num_sign);
            }
        }
    } else {
        UNREACHABLE();
    }
}

term term_from_resource_type_and_serialize_ref(uint64_t resource_type_ptr, uint64_t resource_serialize_key, Heap *heap, GlobalContext *glb)
{
#if UINTPTR_MAX == UINT32_MAX
    if ((resource_type_ptr >> 32) == 0) {
#endif
        struct ResourceType *resource_type = NULL;
        void *resource_ptr = NULL;
        struct ListHead *item;
        struct ListHead *resource_types = synclist_rdlock(&glb->resource_types);
        LIST_FOR_EACH (item, resource_types) {
            resource_type = GET_LIST_ENTRY(item, struct ResourceType, head);
            if ((uint64_t) (uintptr_t) resource_type == resource_type_ptr) {
                break;
            }
            resource_type = NULL;
        }
        synclist_unlock(&glb->resource_types);
        if (resource_type) {
            resource_ptr = resource_unserialize(resource_type, resource_serialize_key);
            if (resource_ptr) {
                return term_from_resource(resource_ptr, heap);
            }
        }
#if UINTPTR_MAX == UINT32_MAX
    }
#endif
    // Return a local ref as a stale resource
    uint64_t ref_ticks = globalcontext_get_ref_ticks(glb);
    return term_from_ref_ticks(ref_ticks, heap);
}

term term_from_resource_binary(void *obj, const void *data, size_t size, Heap *heap, GlobalContext *glb)
{
    struct ResourceBinary *resource_binary = enif_alloc_resource(glb->resource_binary_resource_type, sizeof(struct ResourceBinary));
    resource_binary->managing_resource = refc_binary_from_data(obj);
    resource_binary->data = data;

    struct RefcBinary *refc = refc_binary_from_data(resource_binary);
    term *boxed_value = memory_heap_alloc(heap, TERM_BOXED_REFC_BINARY_SIZE);
    boxed_value[0] = ((TERM_BOXED_REFC_BINARY_SIZE - 1) << 6) | TERM_BOXED_REFC_BINARY;
    boxed_value[1] = (term) size;
    boxed_value[2] = (term) RefcBinaryIsResourceManaged;
    boxed_value[3] = (term) refc;
    term ret = ((term) boxed_value) | TERM_PRIMARY_BOXED;
    // Add the resource to the mso list
    refc_binary_add_refcount(refc, 1);
    heap->root->mso_list = term_list_init_prepend(boxed_value + REFC_BINARY_CONS_OFFSET, ret, heap->root->mso_list);
    refc_binary_increment_refcount(resource_binary->managing_resource);

    refc_binary_decrement_refcount(refc, glb);
    return ret;
}
