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

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "nifs.h"

#include <errno.h>
#include <fenv.h>
#include <limits.h>
#include <math.h>
#include <stdbool.h>
#include <stdio.h>
#include <string.h>
#include <time.h>

#include "atom_table.h"
#include "avm_version.h"
#include "avmpack.h"
#include "bif.h"
#include "bitstring.h"
#include "context.h"
#include "defaultatoms.h"
#include "dictionary.h"
#include "dist_nifs.h"
#include "erl_nif_priv.h"
#include "ets.h"
#include "external_term.h"
#include "float_utils.h"
#include "globalcontext.h"
#include "interop.h"
#include "intn.h"
#include "jit.h"
#include "mailbox.h"
#include "memory.h"
#include "module.h"
#include "platform_nifs.h"
#include "port.h"
#include "posix_nifs.h"
#include "scheduler.h"
#include "smp.h"
#include "stacktrace.h"
#include "synclist.h"
#include "sys.h"
#include "tempstack.h"
#include "term.h"
#include "term_typedef.h"
#include "unicode.h"
#include "unlocalized.h"
#include "utils.h"
#ifdef WITH_ZLIB
#include "zlib.h"
#endif

#define FLOAT_BUF_SIZE DOUBLE_WRITE_TO_ASCII_BUF_LEN

#define RAISE(a, b)                               \
    do {                                          \
        term _tmp_a = (a);                        \
        term _tmp_b = (b);                        \
        context_set_exception_class(ctx, _tmp_a); \
        ctx->exception_reason = _tmp_b;           \
        return term_invalid_term();               \
    } while (0)

#define RAISE_WITH_STACKTRACE(a, b, c)            \
    do {                                          \
        term _tmp_a = (a);                        \
        term _tmp_b = (b);                        \
        term _tmp_c = (c);                        \
        context_set_exception_class(ctx, _tmp_a); \
        ctx->exception_reason = _tmp_b;           \
        ctx->exception_stacktrace = _tmp_c;       \
        return term_invalid_term();               \
    } while (0)

/**
 * @brief Validate a NIF argument and raise badarg error if validation fails.
 *
 * This macro validates an argument from the argv array using a provided verification function.
 * If validation fails, it raises a badarg error and tells the VM that function arguments
 * can be added to the stacktrace.
 *
 * IMPORTANT: Because this macro sets the EXCEPTION_USE_LIVE_REGS_FLAG, all NIF parameters
 * (argv) must contain valid terms when this macro is used. Therefore:
 * - Use this macro BEFORE any garbage collection operations, OR
 * - Ensure all arguments (argv) have been used as GC roots if GC has occurred
 *
 * @param out Variable to receive the validated argument value (must be a term lvalue)
 * @param index Index into the argv array (0-based) to validate
 * @param verify_function Validation function that takes a term and returns bool
 *                        (e.g., term_is_any_integer, term_is_binary, term_is_list)
 *
 * Implicit parameters (must be in scope):
 * @param argv The NIF arguments array (term argv[])
 * @param ctx The execution context (Context *ctx)
 *
 * @note On validation failure, this macro:
 *       - Sets exception class to ERROR_ATOM with EXCEPTION_USE_LIVE_REGS_FLAG
 *       - Sets exception reason to BADARG_ATOM
 *       - Returns term_invalid_term() immediately
 *
 * @note The EXCEPTION_USE_LIVE_REGS_FLAG tells the stacktrace builder that x registers
 *       (which contain the function arguments) are valid and should be included in the
 *       stacktrace for better error reporting.
 */
#define VALIDATE_ARG(out, index, verify_function)                       \
    do {                                                                \
        term _tmp_var = argv[index];                                    \
        if (UNLIKELY(!verify_function(_tmp_var))) {                     \
            context_set_exception_class_use_live_flag(ctx, ERROR_ATOM); \
            ctx->exception_reason = BADARG_ATOM;                        \
            return term_invalid_term();                                 \
        }                                                               \
        out = _tmp_var;                                                 \
    } while (0)

#ifndef MAX
#define MAX(x, y) (((x) > (y)) ? (x) : (y))
#endif

#define NOT_FOUND (0xFF)

#ifdef ENABLE_ADVANCED_TRACE
static const char *const trace_calls_atom = ATOM_STR("\xB", "trace_calls");
static const char *const trace_call_args_atom = ATOM_STR("\xF", "trace_call_args");
static const char *const trace_returns_atom = ATOM_STR("\xD", "trace_returns");
static const char *const trace_send_atom = ATOM_STR("\xA", "trace_send");
static const char *const trace_receive_atom = ATOM_STR("\xD", "trace_receive");
#endif

static NativeHandlerResult process_echo_mailbox(Context *ctx);
static NativeHandlerResult process_console_mailbox(Context *ctx);

static term make_list_from_utf8_buf(const uint8_t *buf, size_t buf_len, Context *ctx);
static term make_list_from_ascii_buf(const uint8_t *buf, size_t len, Context *ctx);
static bool is_valid_pattern(term t);

static term nif_binary_at_2(Context *ctx, int argc, term argv[]);
static term nif_binary_copy(Context *ctx, int argc, term argv[]);
static term nif_binary_first_1(Context *ctx, int argc, term argv[]);
static term nif_binary_last_1(Context *ctx, int argc, term argv[]);
static term nif_binary_part_3(Context *ctx, int argc, term argv[]);
static term nif_binary_split(Context *ctx, int argc, term argv[]);
static term nif_binary_replace(Context *ctx, int argc, term argv[]);
static term nif_binary_match(Context *ctx, int argc, term argv[]);
static term nif_binary_longest_common_prefix_1(Context *ctx, int argc, term argv[]);
static term nif_calendar_system_time_to_universal_time_2(Context *ctx, int argc, term argv[]);
static term nif_os_getenv_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_delete_element_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_atom_to_binary(Context *ctx, int argc, term argv[]);
static term nif_erlang_atom_to_list_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_binary_to_atom_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_binary_to_float_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_binary_to_integer(Context *ctx, int argc, term argv[]);
static term nif_erlang_binary_to_list_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_bitstring_to_list_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_binary_to_existing_atom_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_concat_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_display_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_display_string(Context *ctx, int argc, term argv[]);
static term nif_erlang_erase_0(Context *ctx, int argc, term argv[]);
static term nif_erlang_erase_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_error(Context *ctx, int argc, term argv[]);
static term nif_erlang_exit(Context *ctx, int argc, term argv[]);
static term nif_erlang_exit_signal_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_make_fun_3(Context *ctx, int argc, term argv[]);
static term nif_erlang_make_ref_0(Context *ctx, int argc, term argv[]);
static term nif_erlang_make_tuple_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_insert_element_3(Context *ctx, int argc, term argv[]);
static term nif_erlang_integer_to_binary_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_integer_to_list_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_is_process_alive_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_link(Context *ctx, int argc, term argv[]);
static term nif_erlang_float_to_binary(Context *ctx, int argc, term argv[]);
static term nif_erlang_float_to_list(Context *ctx, int argc, term argv[]);
static term nif_erlang_list_to_binary_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_list_to_integer(Context *ctx, int argc, term argv[]);
static term nif_erlang_list_to_float_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_monotonic_time_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_iolist_size_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_iolist_to_binary_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_open_port_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_register_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_unregister_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_send_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_setelement_3(Context *ctx, int argc, term argv[]);
// static term nif_erlang_spawn_opt(Context *ctx, int argc, term argv[]);
static term nif_erlang_spawn_fun_opt(Context *ctx, int argc, term argv[]);
static term nif_erlang_whereis_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_system_time_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_tuple_to_list_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_list_to_tuple_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_universaltime_0(Context *ctx, int argc, term argv[]);
static term nif_erlang_localtime(Context *ctx, int argc, term argv[]);
static term nif_erlang_timestamp_0(Context *ctx, int argc, term argv[]);
static term nif_erts_debug_flat_size(Context *ctx, int argc, term argv[]);
static term nif_erts_internal_cmp_term(Context *ctx, int argc, term argv[]);
static term nif_erlang_process_flag(Context *ctx, int argc, term argv[]);
static term nif_erlang_processes(Context *ctx, int argc, term argv[]);
static term nif_erlang_process_info(Context *ctx, int argc, term argv[]);
static term nif_erlang_fun_info_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_get_0(Context *ctx, int argc, term argv[]);
static term nif_erlang_get_keys(Context *ctx, int argc, term argv[]);
static term nif_erlang_put_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_system_info(Context *ctx, int argc, term argv[]);
static term nif_erlang_system_flag(Context *ctx, int argc, term argv[]);
static term nif_erlang_binary_to_term(Context *ctx, int argc, term argv[]);
static term nif_erlang_term_to_binary(Context *ctx, int argc, term argv[]);
static term nif_erlang_split_binary(Context *ctx, int argc, term argv[]);
static term nif_erlang_throw(Context *ctx, int argc, term argv[]);
static term nif_erlang_raise(Context *ctx, int argc, term argv[]);
static term nif_ets_new(Context *ctx, int argc, term argv[]);
static term nif_ets_lookup(Context *ctx, int argc, term argv[]);
static term nif_ets_lookup_element(Context *ctx, int argc, term argv[]);
static term nif_ets_member(Context *ctx, int argc, term argv[]);
static term nif_ets_insert(Context *ctx, int argc, term argv[]);
static term nif_ets_insert_new(Context *ctx, int argc, term argv[]);
static term nif_ets_update_element(Context *ctx, int argc, term argv[]);
static term nif_ets_update_counter(Context *ctx, int argc, term argv[]);
static term nif_ets_take(Context *ctx, int argc, term argv[]);
static term nif_ets_delete(Context *ctx, int argc, term argv[]);
static term nif_ets_delete_object(Context *ctx, int argc, term argv[]);
static term nif_erlang_pid_to_list(Context *ctx, int argc, term argv[]);
static term nif_erlang_port_to_list(Context *ctx, int argc, term argv[]);
static term nif_erlang_ref_to_list(Context *ctx, int argc, term argv[]);
static term nif_erlang_fun_to_list(Context *ctx, int argc, term argv[]);
static term nif_erlang_function_exported(Context *ctx, int argc, term argv[]);
static term nif_erlang_is_builtin(Context *ctx, int argc, term argv[]);
static term nif_erlang_garbage_collect(Context *ctx, int argc, term argv[]);
static term nif_erlang_group_leader(Context *ctx, int argc, term argv[]);
static term nif_erlang_get_module_info(Context *ctx, int argc, term argv[]);
static term nif_erlang_setnode_2(Context *ctx, int argc, term argv[]);
static term nif_erlang_memory(Context *ctx, int argc, term argv[]);
static term nif_erlang_monitor(Context *ctx, int argc, term argv[]);
static term nif_erlang_demonitor(Context *ctx, int argc, term argv[]);
static term nif_erlang_list_to_bitstring_1(Context *ctx, int argc, term argv[]);
static term nif_erlang_unlink(Context *ctx, int argc, term argv[]);
static term nif_atomvm_add_avm_pack_binary(Context *ctx, int argc, term argv[]);
static term nif_atomvm_add_avm_pack_file(Context *ctx, int argc, term argv[]);
static term nif_atomvm_close_avm_pack(Context *ctx, int argc, term argv[]);
static term nif_atomvm_get_start_beam(Context *ctx, int argc, term argv[]);
static term nif_atomvm_read_priv(Context *ctx, int argc, term argv[]);
static term nif_atomvm_get_creation(Context *ctx, int argc, term argv[]);
static term nif_console_print(Context *ctx, int argc, term argv[]);
static term nif_console_print_err(Context *ctx, int argc, term argv[]);
static term nif_base64_encode(Context *ctx, int argc, term argv[]);
static term nif_base64_decode(Context *ctx, int argc, term argv[]);
static term nif_base64_encode_to_string(Context *ctx, int argc, term argv[]);
static term nif_base64_decode_to_string(Context *ctx, int argc, term argv[]);
static term nif_code_all_available(Context *ctx, int argc, term argv[]);
static term nif_code_all_loaded(Context *ctx, int argc, term argv[]);
static term nif_code_load_abs(Context *ctx, int argc, term argv[]);
static term nif_code_load_binary(Context *ctx, int argc, term argv[]);
static term nif_code_ensure_loaded(Context *ctx, int argc, term argv[]);
static term nif_code_get_object_code(Context *ctx, int argc, term argv[]);
static term nif_code_server_is_loaded(Context *ctx, int argc, term argv[]);
static term nif_code_server_resume(Context *ctx, int argc, term argv[]);
#ifndef AVM_NO_JIT
static term nif_code_server_code_chunk(Context *ctx, int argc, term argv[]);
static term nif_code_server_atom_resolver(Context *ctx, int argc, term argv[]);
static term nif_code_server_literal_resolver(Context *ctx, int argc, term argv[]);
static term nif_code_server_type_resolver(Context *ctx, int argc, term argv[]);
static term nif_code_server_import_resolver(Context *ctx, int argc, term argv[]);
static term nif_code_server_set_native_code(Context *ctx, int argc, term argv[]);
#endif
static term nif_erlang_loaded(Context *ctx, int argc, term argv[]);
static term nif_erlang_module_loaded(Context *ctx, int argc, term argv[]);
static term nif_erlang_nif_error(Context *ctx, int argc, term argv[]);
#ifndef AVM_NO_JIT
static term nif_jit_backend_module(Context *ctx, int argc, term argv[]);
static term nif_jit_variant(Context *ctx, int argc, term argv[]);
#endif
static term nif_lists_reverse(Context *ctx, int argc, term argv[]);
static term nif_lists_flatten(Context *ctx, int argc, term argv[]);
static term nif_lists_keyfind(Context *ctx, int argc, term argv[]);
static term nif_lists_keymember(Context *ctx, int argc, term argv[]);
static term nif_lists_member(Context *ctx, int argc, term argv[]);
static term nif_maps_from_keys(Context *ctx, int argc, term argv[]);
static term nif_maps_next(Context *ctx, int argc, term argv[]);
static term nif_maps_take(Context *ctx, int argc, term argv[]);
static term nif_unicode_characters_to_list(Context *ctx, int argc, term argv[]);
static term nif_unicode_characters_to_binary(Context *ctx, int argc, term argv[]);
static term nif_erlang_lists_subtract(Context *ctx, int argc, term argv[]);
static term nif_erlang_crc32(Context *ctx, int argc, term argv[]);
static term nif_erlang_crc32_combine_3(Context *ctx, int argc, term argv[]);
static term nif_erlang_alias(Context *ctx, int argc, term argv[]);
static term nif_erlang_unalias(Context *ctx, int argc, term argv[]);
static term nif_zlib_compress_1(Context *ctx, int argc, term argv[]);

#define DECLARE_MATH_NIF_FUN(moniker) \
    static term nif_math_##moniker(Context *ctx, int argc, term argv[]);

DECLARE_MATH_NIF_FUN(cos)
DECLARE_MATH_NIF_FUN(acos)
DECLARE_MATH_NIF_FUN(acosh)
DECLARE_MATH_NIF_FUN(asin)
DECLARE_MATH_NIF_FUN(asinh)
DECLARE_MATH_NIF_FUN(atan)
DECLARE_MATH_NIF_FUN(atan2)
DECLARE_MATH_NIF_FUN(atanh)
DECLARE_MATH_NIF_FUN(ceil)
DECLARE_MATH_NIF_FUN(cosh)
DECLARE_MATH_NIF_FUN(exp)
DECLARE_MATH_NIF_FUN(floor)
DECLARE_MATH_NIF_FUN(fmod)
DECLARE_MATH_NIF_FUN(log)
DECLARE_MATH_NIF_FUN(log10)
DECLARE_MATH_NIF_FUN(log2)
DECLARE_MATH_NIF_FUN(pow)
DECLARE_MATH_NIF_FUN(sin)
DECLARE_MATH_NIF_FUN(sinh)
DECLARE_MATH_NIF_FUN(sqrt)
DECLARE_MATH_NIF_FUN(tan)
DECLARE_MATH_NIF_FUN(tanh)

static const struct Nif binary_at_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_binary_at_2
};

static const struct Nif binary_copy_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_binary_copy
};

static const struct Nif binary_first_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_binary_first_1
};

static const struct Nif binary_last_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_binary_last_1
};

static const struct Nif binary_part_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_binary_part_3
};

static const struct Nif binary_split_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_binary_split
};

static const struct Nif binary_replace_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_binary_replace
};

static const struct Nif binary_match_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_binary_match
};

static const struct Nif binary_longest_common_prefix_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_binary_longest_common_prefix_1
};

static const struct Nif make_ref_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_make_ref_0
};

static const struct Nif atom_to_binary_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_atom_to_binary
};

static const struct Nif atom_to_list_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_atom_to_list_1
};

static const struct Nif binary_to_atom_1_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_binary_to_atom_1
};

static const struct Nif binary_to_float_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_binary_to_float_1
};

static const struct Nif binary_to_integer_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_binary_to_integer
};

static const struct Nif binary_to_list_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_binary_to_list_1
};

static const struct Nif bitstring_to_list_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_bitstring_to_list_1
};

static const struct Nif binary_to_existing_atom_1_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_binary_to_existing_atom_1
};

static const struct Nif delete_element_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_delete_element_2
};

static const struct Nif display_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_display_1
};

static const struct Nif display_string_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_display_string
};

static const struct Nif erase_0_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_erase_0
};

static const struct Nif erase_1_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_erase_1
};

static const struct Nif error_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_error
};

static const struct Nif exit_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_exit
};

static const struct Nif exit_signal_2_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_exit_signal_2
};

static const struct Nif insert_element_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_insert_element_3
};

static const struct Nif integer_to_binary_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_integer_to_binary_2
};

static const struct Nif integer_to_list_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_integer_to_list_2
};

static const struct Nif float_to_binary_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_float_to_binary
};

static const struct Nif float_to_list_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_float_to_list
};

static const struct Nif fun_info_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_fun_info_2
};

static const struct Nif is_process_alive_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_is_process_alive_1
};

static const struct Nif list_to_binary_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_list_to_binary_1
};

static const struct Nif list_to_integer_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_list_to_integer
};

static const struct Nif list_to_float_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_list_to_float_1
};

static const struct Nif list_to_tuple_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_list_to_tuple_1
};

static const struct Nif iolist_size_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_iolist_size_1
};

static const struct Nif iolist_to_binary_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_iolist_to_binary_1
};

static const struct Nif open_port_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_open_port_2
};

static const struct Nif make_tuple_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_make_tuple_2
};

static const struct Nif register_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_register_2
};

static const struct Nif unregister_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_unregister_1
};

static const struct Nif spawn_opt_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_spawn_opt
};

static const struct Nif spawn_fun_opt_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_spawn_fun_opt
};

static const struct Nif send_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_send_2
};

static const struct Nif setelement_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_setelement_3
};

static const struct Nif whereis_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_whereis_1
};

static const struct Nif concat_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_concat_2
};

static const struct Nif monotonic_time_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_monotonic_time_1
};

static const struct Nif system_time_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_system_time_1
};

static const struct Nif universaltime_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_universaltime_0
};

static const struct Nif localtime_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_localtime
};

static const struct Nif timestamp_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_timestamp_0
};

static const struct Nif system_time_to_universal_time_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_calendar_system_time_to_universal_time_2
};

const struct Nif os_getenv_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_os_getenv_1
};

static const struct Nif tuple_to_list_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_tuple_to_list_1
};

static const struct Nif flat_size_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erts_debug_flat_size
};

static const struct Nif erts_internal_cmp_term_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erts_internal_cmp_term
};

static const struct Nif process_flag_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_process_flag
};

static const struct Nif processes_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_processes
};

static const struct Nif process_info_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_process_info
};

static const struct Nif get_0_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_get_0
};

static const struct Nif get_keys_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_get_keys
};

static const struct Nif put_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_put_2
};

static const struct Nif system_info_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_system_info
};

static const struct Nif system_flag_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_system_flag
};

static const struct Nif binary_to_term_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_binary_to_term
};

static const struct Nif term_to_binary_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_term_to_binary
};

static const struct Nif split_binary_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_split_binary
};

static const struct Nif throw_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_throw
};

static const struct Nif pid_to_list_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_pid_to_list
};

static const struct Nif port_to_list_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_port_to_list
};

static const struct Nif ref_to_list_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_ref_to_list
};

static const struct Nif fun_to_list_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_fun_to_list
};

static const struct Nif function_exported_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_function_exported
};
static const struct Nif is_builtin_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_is_builtin
};

static const struct Nif garbage_collect_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_garbage_collect
};

static const struct Nif make_fun_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_make_fun_3
};

static const struct Nif memory_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_memory
};

static const struct Nif monitor_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_monitor
};

static const struct Nif demonitor_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_demonitor
};

static const struct Nif link_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_link
};

static const struct Nif unlink_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_unlink
};

static const struct Nif group_leader_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_group_leader
};

static const struct Nif get_module_info_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_get_module_info
};

static const struct Nif setnode_2_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_setnode_2
};

static const struct Nif raise_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_raise
};

static const struct Nif ets_new_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ets_new
};

static const struct Nif ets_insert_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ets_insert
};

static const struct Nif ets_insert_new_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ets_insert_new
};

static const struct Nif ets_lookup_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ets_lookup
};

static const struct Nif ets_lookup_element_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ets_lookup_element
};

static const struct Nif ets_member_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ets_member
};

static const struct Nif ets_update_element_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ets_update_element
};

static const struct Nif ets_update_counter_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ets_update_counter
};

static const struct Nif ets_take_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ets_take
};

static const struct Nif ets_delete_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ets_delete
};

static const struct Nif ets_delete_object_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ets_delete_object
};

static const struct Nif atomvm_add_avm_pack_binary_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_atomvm_add_avm_pack_binary
};
static const struct Nif atomvm_add_avm_pack_file_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_atomvm_add_avm_pack_file
};
static const struct Nif atomvm_close_avm_pack_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_atomvm_close_avm_pack
};
static const struct Nif atomvm_get_start_beam_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_atomvm_get_start_beam
};
static const struct Nif atomvm_read_priv_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_atomvm_read_priv
};
static const struct Nif atomvm_get_creation_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_atomvm_get_creation
};
static const struct Nif console_print_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_console_print
};
static const struct Nif console_print_err_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_console_print_err
};
static const struct Nif base64_encode_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_base64_encode
};
static const struct Nif base64_decode_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_base64_decode
};
static const struct Nif base64_encode_to_string_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_base64_encode_to_string
};
static const struct Nif base64_decode_to_string_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_base64_decode_to_string
};
static const struct Nif code_all_available_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_all_available
};
static const struct Nif code_all_loaded_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_all_loaded
};
static const struct Nif code_load_abs_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_load_abs
};
static const struct Nif code_load_binary_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_load_binary
};
static const struct Nif code_ensure_loaded_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_ensure_loaded
};

static const struct Nif code_get_object_code_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_get_object_code
};

static const struct Nif code_server_is_loaded_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_server_is_loaded
};
static const struct Nif code_server_resume_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_server_resume
};

#ifndef AVM_NO_JIT
static const struct Nif code_server_code_chunk_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_server_code_chunk
};
static const struct Nif code_server_atom_resolver_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_server_atom_resolver
};
static const struct Nif code_server_literal_resolver_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_server_literal_resolver
};
static const struct Nif code_server_type_resolver_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_server_type_resolver
};
static const struct Nif code_server_import_resolver_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_server_import_resolver
};
static const struct Nif code_server_set_native_code_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_code_server_set_native_code
};
#endif
static const struct Nif erlang_loaded_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_loaded
};

static const struct Nif module_loaded_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_module_loaded
};

static const struct Nif nif_error_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_nif_error
};

#ifndef AVM_NO_JIT
static const struct Nif jit_backend_module_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_jit_backend_module
};

static const struct Nif jit_variant_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_jit_variant
};
#endif

static const struct Nif lists_reverse_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_lists_reverse
};
static const struct Nif maps_from_keys_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_maps_from_keys
};
static const struct Nif maps_next_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_maps_next
};
static const struct Nif maps_take_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_maps_take
};
static const struct Nif unicode_characters_to_list_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_unicode_characters_to_list
};
static const struct Nif unicode_characters_to_binary_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_unicode_characters_to_binary
};
static const struct Nif erlang_lists_subtract_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_lists_subtract
};
static const struct Nif lists_flatten_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_lists_flatten
};
static const struct Nif lists_member_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_lists_member
};
static const struct Nif lists_keymember_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_lists_keymember
};
static const struct Nif lists_keyfind_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_lists_keyfind
};
static const struct Nif list_to_bitstring_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_list_to_bitstring_1
};
static const struct Nif crc32_1_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_crc32
};
static const struct Nif crc32_2_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_crc32
};
static const struct Nif crc32_combine_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_crc32_combine_3
};
static const struct Nif erlang_alias_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_alias
};
static const struct Nif erlang_unalias_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_unalias
};
static const struct Nif zlib_compress_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_zlib_compress_1
};

#define DEFINE_MATH_NIF(moniker)                     \
    static const struct Nif math_##moniker##_nif = { \
        .base.type = NIFFunctionType,                \
        .nif_ptr = nif_math_##moniker                \
    };

DEFINE_MATH_NIF(cos)
DEFINE_MATH_NIF(acos)
DEFINE_MATH_NIF(acosh)
DEFINE_MATH_NIF(asin)
DEFINE_MATH_NIF(asinh)
DEFINE_MATH_NIF(atan)
DEFINE_MATH_NIF(atan2)
DEFINE_MATH_NIF(atanh)
DEFINE_MATH_NIF(ceil)
DEFINE_MATH_NIF(cosh)
DEFINE_MATH_NIF(exp)
DEFINE_MATH_NIF(floor)
DEFINE_MATH_NIF(fmod)
DEFINE_MATH_NIF(log)
DEFINE_MATH_NIF(log10)
DEFINE_MATH_NIF(log2)
DEFINE_MATH_NIF(pow)
DEFINE_MATH_NIF(sin)
DEFINE_MATH_NIF(sinh)
DEFINE_MATH_NIF(sqrt)
DEFINE_MATH_NIF(tan)
DEFINE_MATH_NIF(tanh)

// Handle optional nifs
#if HAVE_OPEN && HAVE_CLOSE
#define IF_HAVE_OPEN_CLOSE(expr) (expr)
#if HAVE_EXECVE
#define IF_HAVE_EXECVE(expr) (expr)
#else
#define IF_HAVE_EXECVE(expr) NULL
#endif
#else
#define IF_HAVE_OPEN_CLOSE(expr) NULL
#define IF_HAVE_EXECVE(expr) NULL
#endif
#if HAVE_KILL
#define IF_HAVE_KILL(expr) (expr)
#else
#define IF_HAVE_KILL(expr) NULL
#endif
#if HAVE_OPEN && HAVE_CLOSE && HAVE_LSEEK
#define IF_HAVE_LSEEK(expr) (expr)
#else
#define IF_HAVE_LSEEK(expr) NULL
#endif
#if HAVE_OPEN && HAVE_CLOSE && HAVE_PREAD
#define IF_HAVE_PREAD(expr) (expr)
#else
#define IF_HAVE_PREAD(expr) NULL
#endif
#if HAVE_OPEN && HAVE_CLOSE && HAVE_PWRITE
#define IF_HAVE_PWRITE(expr) (expr)
#else
#define IF_HAVE_PWRITE(expr) NULL
#endif
#if HAVE_OPEN && HAVE_CLOSE && HAVE_FSYNC
#define IF_HAVE_FSYNC(expr) (expr)
#else
#define IF_HAVE_FSYNC(expr) NULL
#endif
#if HAVE_OPEN && HAVE_CLOSE && HAVE_FTRUNCATE
#define IF_HAVE_FTRUNCATE(expr) (expr)
#else
#define IF_HAVE_FTRUNCATE(expr) NULL
#endif
#if HAVE_MKFIFO
#define IF_HAVE_MKFIFO(expr) (expr)
#else
#define IF_HAVE_MKFIFO(expr) NULL
#endif
#if HAVE_MKDIR
#define IF_HAVE_MKDIR(expr) (expr)
#else
#define IF_HAVE_MKDIR(expr) NULL
#endif
#if HAVE_UNLINK
#define IF_HAVE_UNLINK(expr) (expr)
#else
#define IF_HAVE_UNLINK(expr) NULL
#endif
#if HAVE_RMDIR
#define IF_HAVE_RMDIR(expr) (expr)
#else
#define IF_HAVE_RMDIR(expr) NULL
#endif
#if HAVE_RENAME
#define IF_HAVE_RENAME(expr) (expr)
#else
#define IF_HAVE_RENAME(expr) NULL
#endif
#if HAVE_STAT
#define IF_HAVE_STAT(expr) (expr)
#else
#define IF_HAVE_STAT(expr) NULL
#endif
#if HAVE_OPEN && HAVE_CLOSE && HAVE_FSTAT
#define IF_HAVE_FSTAT(expr) (expr)
#else
#define IF_HAVE_FSTAT(expr) NULL
#endif
#if HAVE_CLOCK_SETTIME
#define IF_HAVE_CLOCK_SETTIME_OR_SETTIMEOFDAY(expr) (expr)
#elif HAVE_SETTIMEOFDAY
#define IF_HAVE_CLOCK_SETTIME_OR_SETTIMEOFDAY(expr) (expr)
#else
#define IF_HAVE_CLOCK_SETTIME_OR_SETTIMEOFDAY(expr) NULL
#endif
#if HAVE_OPENDIR && HAVE_READDIR && HAVE_CLOSEDIR
#define IF_HAVE_OPENDIR_READDIR_CLOSEDIR(expr) (expr)
#else
#define IF_HAVE_OPENDIR_READDIR_CLOSEDIR(expr) NULL
#endif
#if defined(HAVE_GETCWD) && defined(HAVE_PATH_MAX)
#define IF_HAVE_GETCWD_PATHMAX(expr) (expr)
#else
#define IF_HAVE_GETCWD_PATHMAX(expr) NULL
#endif
#if HAVE_OPEN && HAVE_CLOSE && HAVE_TCGETATTR
#define IF_HAVE_TCGETATTR(expr) (expr)
#else
#define IF_HAVE_TCGETATTR(expr) NULL
#endif
#ifndef AVM_NO_JIT
#define IF_HAVE_JIT(expr) (expr)
#else
#define IF_HAVE_JIT(expr) NULL
#endif

// Ignore warning caused by gperf generated code
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wmissing-field-initializers"
#pragma GCC diagnostic ignored "-Wunused-parameter"
#include "nifs_hash.h"
#pragma GCC diagnostic pop

const struct Nif *nifs_get(const char *mfa)
{
    const NifNameAndNifPtr *nameAndPtr = nif_in_word_set(mfa, strlen(mfa));
    if (!nameAndPtr) {
        return platform_nifs_get_nif(mfa);
    }

    return nameAndPtr->nif;
}

// clang-format off
static inline term make_maybe_boxed_int64(Context *ctx, avm_int64_t value)
{
    #if BOXED_TERMS_REQUIRED_FOR_INT64 == 2
        if ((value < AVM_INT_MIN) || (value > AVM_INT_MAX)) {
            if (UNLIKELY(memory_ensure_free_opt(ctx, BOXED_INT64_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            return term_make_boxed_int64(value, &ctx->heap);
        }
    #endif

    if ((value < MIN_NOT_BOXED_INT) || (value > MAX_NOT_BOXED_INT)) {
        if (UNLIKELY(memory_ensure_free_opt(ctx, BOXED_INT_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return term_make_boxed_int(value, &ctx->heap);
    } else {
        return term_from_int(value);
    }
}
// clang-format on

static term nif_erlang_iolist_size_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    size_t size;
    switch (interop_iolist_size(argv[0], &size)) {
        case InteropOk:
            return term_from_int(size);
        case InteropMemoryAllocFail:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        case InteropBadArg:
            RAISE_ERROR(BADARG_ATOM);
        default:
            RAISE_ERROR(BADARG_ATOM);
    }
}

static term nif_erlang_iolist_to_binary_1(Context *ctx, int argc, term argv[])
{
    term t = argv[0];
    if (term_is_binary(t)) {
        return t;
    }

    return nif_erlang_list_to_binary_1(ctx, argc, argv);
}

static term nif_erlang_open_port_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term port_name_tuple = argv[0];
    VALIDATE_VALUE(port_name_tuple, term_is_tuple);
    term opts = argv[1];
    if (UNLIKELY(!term_is_list(opts) && !term_is_map(opts))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (UNLIKELY(term_get_tuple_arity(port_name_tuple) != 2)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    term t = term_get_tuple_element(port_name_tuple, 1);
    // TODO: validate port name
    int ok;
    char *driver_name = interop_term_to_string(t, &ok);
    if (UNLIKELY(!ok)) {
        // TODO: handle atoms here
        RAISE_ERROR(BADARG_ATOM);
    }

    Context *new_ctx = NULL;

    if (!strcmp("echo", driver_name)) {
        new_ctx = context_new(ctx->global);
        new_ctx->native_handler = process_echo_mailbox;

    } else if (!strcmp("console", driver_name)) {
        new_ctx = context_new(ctx->global);
        new_ctx->native_handler = process_console_mailbox;
    }

    if (!new_ctx) {
        new_ctx = sys_create_port(ctx->global, driver_name, opts);
    }

    free(driver_name);

    if (!new_ctx) {
        RAISE_ERROR(BADARG_ATOM);
    } else {
        return term_port_from_local_process_id(new_ctx->process_id);
    }
}

static term nif_erlang_register_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term reg_name_term = argv[0];
    VALIDATE_VALUE(reg_name_term, term_is_atom);
    term pid_or_port_term = argv[1];
    VALIDATE_VALUE(pid_or_port_term, term_is_local_pid_or_port);

    int atom_index = term_to_atom_index(reg_name_term);
    int32_t pid = term_to_local_process_id(pid_or_port_term);

    // pid must be existing, not already registered, and not the atom undefined.
    if (UNLIKELY(!globalcontext_process_exists(ctx->global, pid))
        || reg_name_term == UNDEFINED_ATOM
        || !globalcontext_register_process(ctx->global, atom_index, pid_or_port_term)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    return TRUE_ATOM;
}

static term nif_erlang_unregister_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term reg_name_term = argv[0];
    VALIDATE_VALUE(reg_name_term, term_is_atom);

    int atom_index = term_to_atom_index(reg_name_term);

    bool unregistered = globalcontext_unregister_process(ctx->global, atom_index);
    if (UNLIKELY(!unregistered)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    return TRUE_ATOM;
}

static term nif_erlang_whereis_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term reg_name_term = argv[0];
    VALIDATE_VALUE(reg_name_term, term_is_atom);

    int atom_index = term_to_atom_index(reg_name_term);

    return globalcontext_get_registered_process(ctx->global, atom_index);
}

static NativeHandlerResult process_echo_mailbox(Context *ctx)
{
    NativeHandlerResult result = NativeContinue;

    Message *msg = mailbox_first(&ctx->mailbox);
    term pid = term_get_tuple_element(msg->message, 0);
    term val = term_get_tuple_element(msg->message, 1);

    if (val == CLOSE_ATOM) {
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, &pid, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            // Not much we can do.
            return NativeTerminate;
        }
        result = NativeTerminate;
        term reply = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(reply, 0, term_port_from_local_process_id(ctx->process_id));
        term_put_tuple_element(reply, 1, CLOSED_ATOM);
        port_send_message(ctx->global, pid, reply);
    } else {
        port_send_message(ctx->global, pid, val);
    }

    mailbox_remove_message(&ctx->mailbox, &ctx->heap);

    return result;
}

static bool is_tagged_tuple(term t, term tag, int size)
{
    return term_is_tuple(t) && term_get_tuple_arity(t) == size && term_get_tuple_element(t, 0) == tag;
}

static NativeHandlerResult process_console_message(Context *ctx, term msg)
{
    // msg is not in the port's heap
    NativeHandlerResult result = NativeContinue;
    if (UNLIKELY(memory_ensure_free_opt(ctx, MAX(TUPLE_SIZE(3), 2 * TUPLE_SIZE(2)), MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        fprintf(stderr, "Unable to allocate sufficient memory for console driver.\n");
        AVM_ABORT();
    }

    GenMessage gen_message;

    if (term_is_tuple(msg) && term_get_tuple_arity(msg) == 2 && term_get_tuple_element(msg, 1) == CLOSE_ATOM) {
        result = NativeTerminate;
        term pid = term_get_tuple_element(msg, 0);
        term reply = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(reply, 0, term_port_from_local_process_id(ctx->process_id));
        term_put_tuple_element(reply, 1, CLOSED_ATOM);
        port_send_message(ctx->global, pid, reply);
    } else if (is_tagged_tuple(msg, IO_REQUEST_ATOM, 4)) {
        term pid = term_get_tuple_element(msg, 1);
        term ref = term_get_tuple_element(msg, 2);
        term req = term_get_tuple_element(msg, 3);

        if (is_tagged_tuple(req, PUT_CHARS_ATOM, 3)) {
            term chars = term_get_tuple_element(req, 2);
            int ok;
            char *str = interop_term_to_string(chars, &ok);
            if (ok) {
                printf("%s", str);
                free(str);

                term reply = term_alloc_tuple(3, &ctx->heap);
                term_put_tuple_element(reply, 0, IO_REPLY_ATOM);
                term_put_tuple_element(reply, 1, ref);
                term_put_tuple_element(reply, 2, OK_ATOM);

                port_send_message(ctx->global, pid, reply);
            }
        }

    } else if (port_parse_gen_message(msg, &gen_message) == GenCallMessage) {
        term pid = gen_message.pid;
        term ref = gen_message.ref;
        term cmd = gen_message.req;

        if (term_is_atom(cmd) && cmd == FLUSH_ATOM) {
            fflush(stdout);
            port_send_reply(ctx, pid, ref, OK_ATOM);
        } else if (term_is_tuple(cmd) && term_get_tuple_arity(cmd) == 2) {
            term cmd_name = term_get_tuple_element(cmd, 0);
            if (cmd_name == PUTS_ATOM) {
                int ok;
                char *str = interop_term_to_string(term_get_tuple_element(cmd, 1), &ok);
                if (UNLIKELY(!ok)) {
                    term error = port_create_error_tuple(ctx, BADARG_ATOM);
                    port_send_reply(ctx, pid, ref, error);
                } else {
                    printf("%s", str);
                    port_send_reply(ctx, pid, ref, OK_ATOM);
                }
                free(str);
            } else {
                term error = port_create_error_tuple(ctx, BADARG_ATOM);
                port_send_reply(ctx, pid, ref, error);
            }
        } else {
            port_send_reply(ctx, pid, ref, port_create_error_tuple(ctx, BADARG_ATOM));
        }
    } else {
        fprintf(stderr, "WARNING: Invalid port command.  Unable to send reply");
    }

    return result;
}

static NativeHandlerResult process_console_mailbox(Context *ctx)
{
    NativeHandlerResult result = NativeContinue;
    while (result == NativeContinue) {
        Message *message = mailbox_first(&ctx->mailbox);
        if (message == NULL) {
            break;
        }
        term msg = message->message;

        result = process_console_message(ctx, msg);

        mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    }

    return result;
}

static term parse_monitor_opts(Context *ctx, term monitor_opts, bool *is_alias, context_monitor_alias_type_t *alias_type)
{
    *is_alias = false;
    while (term_is_nonempty_list(monitor_opts)) {
        term option = term_get_list_head(monitor_opts);
        if (term_is_tuple(option) && term_get_tuple_arity(option) == 2 && term_get_tuple_element(option, 0) == ALIAS_ATOM) {
            *is_alias = true;
            switch (term_get_tuple_element(option, 1)) {
                case EXPLICIT_UNALIAS_ATOM:
                    *alias_type = ContextMonitorAliasExplicitUnalias;
                    break;
                case DEMONITOR_ATOM:
                    *alias_type = ContextMonitorAliasDemonitor;
                    break;
                case REPLY_DEMONITOR_ATOM:
                    *alias_type = ContextMonitorAliasReplyDemonitor;
                    break;
                default:
                    RAISE_ERROR(BADARG_ATOM);
            }
        } else if (term_is_tuple(option) && term_get_tuple_arity(option) == 2 && term_get_tuple_element(option, 0) == TAG_ATOM) {
            RAISE_ERROR(UNSUPPORTED_ATOM);
        } else {
            RAISE_ERROR(BADARG_ATOM);
        }

        monitor_opts = term_get_list_tail(monitor_opts);
    }

    if (UNLIKELY(!term_is_nil(monitor_opts))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    return OK_ATOM;
}

// Common handling of spawn/1, spawn/3, spawn_opt/2, spawn_opt/4
// opts_term is [] for spawn/1,3
static term do_spawn(Context *ctx, Context *new_ctx, size_t arity, size_t n_freeze, term opts_term)
{
    term min_heap_size_term = interop_proplist_get_value(opts_term, MIN_HEAP_SIZE_ATOM);
    term max_heap_size_term = interop_proplist_get_value(opts_term, MAX_HEAP_SIZE_ATOM);
    term link_term = interop_proplist_get_value(opts_term, LINK_ATOM);
    term monitor_term = interop_proplist_get_value_default(opts_term, MONITOR_ATOM, term_invalid_term());
    term heap_growth_strategy = interop_proplist_get_value_default(opts_term, ATOMVM_HEAP_GROWTH_ATOM, BOUNDED_FREE_ATOM);
    term request_term = interop_proplist_get_value_default(opts_term, REQUEST_ATOM, UNDEFINED_ATOM);
    term group_leader;
    bool valid_request = false;

    if (LIKELY(request_term == UNDEFINED_ATOM)) {
        group_leader = ctx->group_leader;
    } else if (term_is_tuple(request_term) && (term_get_tuple_arity(request_term) >= 5)) {
        valid_request = true;
        group_leader = term_get_tuple_element(request_term, 3);
    } else {
        context_destroy(new_ctx);
        RAISE_ERROR(BADARG_ATOM);
    }

    if (min_heap_size_term != term_nil()) {
        if (UNLIKELY(!term_is_integer(min_heap_size_term))) {
            // Context was not scheduled yet, we can destroy it.
            context_destroy(new_ctx);
            RAISE_ERROR(BADARG_ATOM);
        }
        new_ctx->has_min_heap_size = 1;
        new_ctx->min_heap_size = term_to_int(min_heap_size_term);
    }
    if (max_heap_size_term != term_nil()) {
        if (UNLIKELY(!term_is_integer(max_heap_size_term))) {
            context_destroy(new_ctx);
            RAISE_ERROR(BADARG_ATOM);
        }
        new_ctx->has_max_heap_size = 1;
        new_ctx->max_heap_size = term_to_int(max_heap_size_term);
    }

    if (new_ctx->has_min_heap_size && new_ctx->has_max_heap_size) {
        if (new_ctx->min_heap_size > new_ctx->max_heap_size) {
            context_destroy(new_ctx);
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    int size = 0;
    for (uint32_t i = 0; i < n_freeze; i++) {
        size += memory_estimate_usage(new_ctx->x[i + arity - n_freeze]);
    }
    size += memory_estimate_usage(group_leader);
    if (UNLIKELY(memory_ensure_free_opt(new_ctx, size, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        // TODO: new process should be terminated, however a new pid is returned anyway
        fprintf(stderr, "Unable to allocate sufficient memory to spawn process.\n");
        AVM_ABORT();
    }
    new_ctx->group_leader = memory_copy_term_tree(&new_ctx->heap, group_leader);
    for (uint32_t i = 0; i < arity; i++) {
        new_ctx->x[i] = memory_copy_term_tree(&new_ctx->heap, new_ctx->x[i]);
    }

    switch (heap_growth_strategy) {
        case BOUNDED_FREE_ATOM:
            new_ctx->heap_growth_strategy = BoundedFreeHeapGrowth;
            break;
        case MINIMUM_ATOM:
            new_ctx->heap_growth_strategy = MinimumHeapGrowth;
            break;
        case FIBONACCI_ATOM:
            new_ctx->heap_growth_strategy = FibonacciHeapGrowth;
            break;
        default:
            context_destroy(new_ctx);
            RAISE_ERROR(BADARG_ATOM);
    }
    RefData ref_data;
    bool is_spawn_monitor = false;
    bool is_alias = false;
    context_monitor_alias_type_t alias_type;
    term new_pid = term_from_local_process_id(new_ctx->process_id);

    // Do every fallible step before publishing any side effect: destroying a never-published
    // new_ctx would send the caller a spurious {'EXIT', Pid, normal} for a spawn that raised.
    struct Monitor *new_link = NULL;
    struct Monitor *self_link = NULL;
    struct Monitor *alias_monitor = NULL;
    struct Monitor *new_monitor = NULL;
    struct Monitor *self_monitor = NULL;

    if (link_term == TRUE_ATOM) {
        new_link = monitor_link_new(term_from_local_process_id(ctx->process_id));
        if (IS_NULL_PTR(new_link)) {
            context_destroy(new_ctx);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        self_link = monitor_link_new(new_pid);
        if (IS_NULL_PTR(self_link)) {
            monitor_destroy(new_link);
            context_destroy(new_ctx);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
    }
    if (monitor_term == TRUE_ATOM) {
        monitor_term = term_nil();
    }
    if (term_is_list(monitor_term)) {
        is_spawn_monitor = true;

        if (UNLIKELY(term_is_invalid_term(parse_monitor_opts(ctx, monitor_term, &is_alias, &alias_type)))) {
            monitor_destroy(new_link);
            monitor_destroy(self_link);
            context_destroy(new_ctx);
            return term_invalid_term();
        }
        if (is_alias) {
            ref_data = (RefData){ .ref_ticks = globalcontext_get_ref_ticks(ctx->global), .process_id = ctx->process_id };
            alias_monitor = monitor_alias_new(ref_data.ref_ticks, alias_type);
            if (IS_NULL_PTR(alias_monitor)) {
                monitor_destroy(new_link);
                monitor_destroy(self_link);
                context_destroy(new_ctx);
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
        } else {
            ref_data = (RefData){ .ref_ticks = globalcontext_get_ref_ticks(ctx->global), .process_id = INVALID_PROCESS_ID };
        }

        new_monitor = monitor_new(term_from_local_process_id(ctx->process_id), ref_data.ref_ticks,
            is_alias ? CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS : CONTEXT_MONITOR_MONITORED_LOCAL);
        if (IS_NULL_PTR(new_monitor)) {
            monitor_destroy(new_link);
            monitor_destroy(self_link);
            monitor_destroy(alias_monitor);
            context_destroy(new_ctx);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        self_monitor = monitor_new(new_pid, ref_data.ref_ticks, CONTEXT_MONITOR_MONITORING_LOCAL);
        if (IS_NULL_PTR(self_monitor)) {
            monitor_destroy(new_link);
            monitor_destroy(self_link);
            monitor_destroy(alias_monitor);
            monitor_destroy(new_monitor);
            context_destroy(new_ctx);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        // Reserve before publishing (see above). GC here is safe: new_pid and ref_data are immediates.
        int ref_size = is_alias ? TERM_BOXED_REFERENCE_PROCESS_SIZE : TERM_BOXED_REFERENCE_SHORT_SIZE;
        int res_size = ref_size + TUPLE_SIZE(2);
        if (UNLIKELY(memory_ensure_free_opt(ctx, res_size, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            monitor_destroy(new_link);
            monitor_destroy(self_link);
            monitor_destroy(alias_monitor);
            monitor_destroy(self_monitor);
            monitor_destroy(new_monitor);
            context_destroy(new_ctx);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
    } else if (UNLIKELY(!term_is_invalid_term(monitor_term))) {
        // {monitor, BadTerm} where BadTerm is neither a list nor 'true': raise badarg like OTP
        // instead of spawning an unmonitored process.
        monitor_destroy(new_link);
        monitor_destroy(self_link);
        context_destroy(new_ctx);
        RAISE_ERROR(BADARG_ATOM);
    }

    // Nothing can fail from here on. Publish in order so the entries keep their relative position
    // in the monitor lists. context_add_monitor on new_ctx is safe because it is not started yet.
    if (new_link != NULL) {
        context_add_monitor(new_ctx, new_link, false);
        context_add_monitor(ctx, self_link, false);
    }
    if (is_spawn_monitor) {
        context_add_monitor(new_ctx, new_monitor, false);
        context_add_monitor(ctx, self_monitor, false);
        if (is_alias) {
            context_add_monitor(ctx, alias_monitor, false);
        }
    }

    if (is_spawn_monitor) {
        scheduler_init_ready(new_ctx);

        term ref = term_from_ref_data(&ref_data, &ctx->heap);

        term process_ref_tuple = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(process_ref_tuple, 0, new_pid);
        term_put_tuple_element(process_ref_tuple, 1, ref);

        return process_ref_tuple;
    } else if (UNLIKELY(valid_request)) {
        // Handling of spawn_request
        // spawn_request requires that the reply is enqueued before
        // any message from the spawned process

        term dhandle = term_get_tuple_element(request_term, 0);
        term request_ref = term_get_tuple_element(request_term, 1);
        term request_from = term_get_tuple_element(request_term, 2);
        term request_opts = term_get_tuple_element(request_term, 4);
        monitor_term = interop_proplist_get_value(request_opts, MONITOR_ATOM);
        // TODO handle link with external nodes
        // link_term = interop_proplist_get_value(request_opts, LINK_ATOM);

        void *rsrc_obj_ptr;
        if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), dhandle, ctx->global->dist_connection_resource_type, &rsrc_obj_ptr))) {
            RAISE_ERROR(BADARG_ATOM);
        }
        struct DistConnection *conn_obj = (struct DistConnection *) rsrc_obj_ptr;

        dist_spawn_reply(request_ref, request_from, false, monitor_term != term_nil(), new_pid, conn_obj, ctx->global);

        // Also setup monitor, if any.
        if (monitor_term != term_nil()) {
            dist_monitor(conn_obj, request_from, new_pid, request_ref, ctx);
        }

        scheduler_init_ready(new_ctx);
        return new_pid;
    } else {
        scheduler_init_ready(new_ctx);
        return new_pid;
    }
}

static term nif_erlang_spawn_fun_opt(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term fun_term = argv[0];
    term opts_term = argv[1];
    VALIDATE_VALUE(fun_term, term_is_function);
    VALIDATE_VALUE(opts_term, term_is_list);

    const term *boxed_value = term_to_const_term_ptr(fun_term);
    Module *fun_module;
    uint32_t label;
    uint32_t arity;
    uint32_t n_freeze;
    bool apply_fun = term_is_external_fun(fun_term);
    if (!apply_fun) {
        fun_module = (Module *) boxed_value[1];
        uint32_t fun_index = term_to_int32(boxed_value[2]);
        module_get_fun(fun_module, fun_index, &label, &arity, &n_freeze);
        apply_fun = arity != n_freeze;
    }
    if (apply_fun) {
        // Apply external and nonzero-arity funs in the child, like OTP. This
        // also handles BIFs and undefined exports without failing the caller.
        term erlang = globalcontext_make_atom(ctx->global, ATOM_STR("\x6", "erlang"));
        term apply = globalcontext_make_atom(ctx->global, ATOM_STR("\x5", "apply"));
        fun_module = globalcontext_get_module(ctx->global, term_to_atom_index(erlang));
        if (IS_NULL_PTR(fun_module)) {
            RAISE_ERROR(UNDEF_ATOM);
        }
        label = module_search_exported_function(fun_module, term_to_atom_index(apply), 2);
        if (UNLIKELY(label == 0)) {
            RAISE_ERROR(UNDEF_ATOM);
        }
        arity = 2;
        n_freeze = 2;
    }

    Context *new_ctx = context_new(ctx->global);
    context_update_flags(new_ctx, ~Spawning, Spawning);
    if (apply_fun) {
        new_ctx->x[0] = fun_term;
        new_ctx->x[1] = term_nil();
    } else {
        for (uint32_t i = 0; i < n_freeze; i++) {
            new_ctx->x[i + arity - n_freeze] = boxed_value[i + 3];
        }
    }

    new_ctx->saved_module = fun_module;
#ifndef AVM_NO_JIT
    if (fun_module->native_code) {
#ifdef JIT_JUMPTABLE_IS_DATA
        // WASM: store (label + 1) encoding; schedule_in resolves per-thread func ptr
        new_ctx->saved_function_ptr = (NativeContinuation) (label + 1);
#else
        new_ctx->saved_function_ptr = module_get_native_entry_point(fun_module, label);
#endif
    } else {
#endif
#ifndef AVM_NO_EMU
        new_ctx->saved_ip = fun_module->labels[label];
#else
    if (UNLIKELY(jit_trap_and_load(new_ctx, fun_module, label) != TRAP_AND_LOAD_OK)) {
        mailbox_send_term_signal(new_ctx, KillSignal, UNDEF_ATOM);
    }
#endif
#ifndef AVM_NO_JIT
    }
#endif
    new_ctx->cp = module_address(fun_module->module_index, fun_module->end_instruction_ii);

    return do_spawn(ctx, new_ctx, arity, n_freeze, opts_term);
}

term nif_erlang_spawn_opt(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term module_term = argv[0];
    term function_term = argv[1];
    term args_term = argv[2];
    term opts_term = argv[3];
    VALIDATE_VALUE(module_term, term_is_atom);
    VALIDATE_VALUE(function_term, term_is_atom);
    VALIDATE_VALUE(args_term, term_is_list);
    VALIDATE_VALUE(opts_term, term_is_list);

    Context *new_ctx = context_new(ctx->global);
    context_update_flags(new_ctx, ~Spawning, Spawning);

    Module *found_module = globalcontext_get_module(ctx->global, term_to_atom_index(module_term));
    if (UNLIKELY(!found_module)) {
        return UNDEFINED_ATOM;
    }

    int proper;
    int args_len = term_list_length(argv[2], &proper);
    if (UNLIKELY(!proper)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    int label = module_search_exported_function(found_module, term_to_atom_index(argv[1]), args_len);
    // TODO: fail here if no function has been found
    if (UNLIKELY(label == 0)) {
        AVM_ABORT();
    }
    new_ctx->saved_module = found_module;
#ifndef AVM_NO_JIT
    if (found_module->native_code) {
#ifdef JIT_JUMPTABLE_IS_DATA
        // WASM: store (label + 1) encoding; schedule_in resolves per-thread func ptr
        new_ctx->saved_function_ptr = (NativeContinuation) (label + 1);
#else
        new_ctx->saved_function_ptr = module_get_native_entry_point(found_module, label);
#endif
    } else {
#endif
#ifndef AVM_NO_EMU
        new_ctx->saved_ip = found_module->labels[label];
#else
    if (UNLIKELY(jit_trap_and_load(new_ctx, found_module, label) != TRAP_AND_LOAD_OK)) {
        return UNDEFINED_ATOM;
    }
#endif
#ifndef AVM_NO_JIT
    }
#endif
    new_ctx->cp = module_address(found_module->module_index, found_module->end_instruction_ii);

    // TODO: check available registers count
    int reg_index = 0;

    size_t min_heap_size = 0;
    term min_heap_size_term = interop_proplist_get_value(opts_term, MIN_HEAP_SIZE_ATOM);
    if (min_heap_size_term != term_nil()) {
        if (UNLIKELY(!term_is_integer(min_heap_size_term))) {
            // Context was not scheduled yet, we can destroy it.
            context_destroy(new_ctx);
            RAISE_ERROR(BADARG_ATOM);
        }
        min_heap_size = term_to_int(min_heap_size_term);
        new_ctx->has_min_heap_size = true;
        new_ctx->min_heap_size = min_heap_size;
    }

    while (term_is_nonempty_list(args_term)) {
        new_ctx->x[reg_index] = term_get_list_head(args_term);
        reg_index++;

        args_term = term_get_list_tail(args_term);
        if (!term_is_list(args_term)) {
            context_destroy(new_ctx);
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    return do_spawn(ctx, new_ctx, reg_index, reg_index, opts_term);
}

static term nif_erlang_send_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    term target = argv[0];
    GlobalContext *glb = ctx->global;

    if (UNLIKELY(term_is_external_pid(argv[0]) || term_is_tuple(argv[0]))) {
        return dist_send_message(argv[0], argv[1], ctx);
    } else if (term_is_local_pid_or_port(target)) {
        int32_t local_process_id = term_to_local_process_id(target);

        globalcontext_send_message(glb, local_process_id, argv[1]);

    } else if (term_is_atom(target)) {
        // We need to hold a lock on the processes_table until the message is sent to avoid a race condition,
        // otherwise the receiving process could be killed at any point between checking it is registered,
        // obtaining its process_id, and sending the message, any of which would lead to crashes or incorrect
        // behavior that does not match OTP.
        struct ListHead *dummy = synclist_rdlock(&glb->processes_table);
        UNUSED(dummy);
        int atom_index = term_to_atom_index(target);

        term pid_or_port = globalcontext_get_registered_process(glb, atom_index);
        if (UNLIKELY(pid_or_port == UNDEFINED_ATOM)) {
            synclist_unlock(&glb->processes_table);
            RAISE_ERROR(BADARG_ATOM);
        }

        int32_t local_process_id = term_to_local_process_id(pid_or_port);
        Context *p = globalcontext_get_process_nolock(glb, local_process_id);
        if (IS_NULL_PTR(p)) {
            synclist_unlock(&glb->processes_table);
            RAISE_ERROR(BADARG_ATOM);
        }

        globalcontext_send_message_nolock(glb, local_process_id, argv[1]);
        synclist_unlock(&glb->processes_table);
    } else if (UNLIKELY(!term_is_reference(target))) {
        RAISE_ERROR(BADARG_ATOM);
    } else if (term_is_process_reference(target)) {
        int32_t process_id = term_process_ref_to_process_id(target);
        globalcontext_send_message_to_alias(glb, process_id, target, argv[1]);
    }
    // else: a non-local-process reference is silently dropped, as OTP drops a send to a
    // non-active-alias reference.
    // TODO: route sends to external references over distribution. Outbound distributed aliases are
    // unsupported, so the message is currently lost.

    return argv[1];
}

static term nif_erlang_is_process_alive_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_local_pid);
    int local_process_id = term_to_local_process_id(argv[0]);
    bool process_exists = globalcontext_process_exists(ctx->global, local_process_id);

    return process_exists ? TRUE_ATOM : FALSE_ATOM;
}

static term nif_erlang_concat_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term prepend_list = argv[0];

    if (UNLIKELY(!term_is_nonempty_list(prepend_list))) {
        if (term_is_nil(prepend_list)) {
            return argv[1];

        } else {
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    int proper;
    int len = term_list_length(prepend_list, &proper);
    if (UNLIKELY(!proper)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, len * 2, argc, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    // GC might have changed all pointers
    prepend_list = argv[0];
    term append_list = argv[1];

    term t = prepend_list;
    term list_begin = term_nil();
    term *prev_term = NULL;

    while (term_is_nonempty_list(t)) {
        term head = term_get_list_head(t);

        term *new_list_item = term_list_alloc(&ctx->heap);

        if (prev_term) {
            prev_term[0] = term_list_from_list_ptr(new_list_item);
        } else {
            list_begin = term_list_from_list_ptr(new_list_item);
        }

        prev_term = new_list_item;
        new_list_item[1] = head;

        t = term_get_list_tail(t);
    }

    if (prev_term) {
        prev_term[0] = append_list;
    }

    return list_begin;
}

term nif_erlang_make_ref_0(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);

    // a ref is 64 bits, hence 8 bytes
    if (UNLIKELY(memory_ensure_free_opt(ctx, TERM_BOXED_REFERENCE_SHORT_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    uint64_t ref_ticks = globalcontext_get_ref_ticks(ctx->global);

    return term_from_ref_ticks(ref_ticks, &ctx->heap);
}

term nif_erlang_monotonic_time_1(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);

    term unit;
    if (argc == 0) {
        unit = NATIVE_ATOM;
    } else {
        unit = argv[0];
    }

    struct timespec ts;
    sys_monotonic_time(&ts);

    if (unit == SECOND_ATOM) {
        return make_maybe_boxed_int64(ctx, ts.tv_sec);

    } else if (unit == MILLISECOND_ATOM) {
        return make_maybe_boxed_int64(ctx, ((int64_t) ts.tv_sec) * 1000UL + ts.tv_nsec / 1000000UL);

    } else if (unit == MICROSECOND_ATOM) {
        return make_maybe_boxed_int64(ctx, ((int64_t) ts.tv_sec) * 1000000UL + ts.tv_nsec / 1000UL);

    } else if (unit == NANOSECOND_ATOM || unit == NATIVE_ATOM) {
        return make_maybe_boxed_int64(ctx, ((int64_t) ts.tv_sec) * INT64_C(1000000000) + ts.tv_nsec);

    } else {
        RAISE_ERROR(BADARG_ATOM);
    }
}

term nif_erlang_system_time_1(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);

    term unit;
    if (argc == 0) {
        unit = NATIVE_ATOM;
    } else {
        unit = argv[0];
    }

    struct timespec ts;
    sys_time(&ts);

    if (unit == SECOND_ATOM) {
        return make_maybe_boxed_int64(ctx, ts.tv_sec);

    } else if (unit == MILLISECOND_ATOM) {
        return make_maybe_boxed_int64(ctx, ((int64_t) ts.tv_sec) * 1000UL + ts.tv_nsec / 1000000UL);

    } else if (unit == MICROSECOND_ATOM) {
        return make_maybe_boxed_int64(ctx, ((int64_t) ts.tv_sec) * 1000000UL + ts.tv_nsec / 1000UL);

    } else if (unit == NANOSECOND_ATOM || unit == NATIVE_ATOM) {
        return make_maybe_boxed_int64(ctx, ((int64_t) ts.tv_sec) * INT64_C(1000000000) + ts.tv_nsec);

    } else {
        RAISE_ERROR(BADARG_ATOM);
    }
}

static term build_datetime_from_tm(Context *ctx, struct tm *broken_down_time)
{
    // 4 = size of date/time tuple, 3 size of date time tuple
    if (UNLIKELY(memory_ensure_free_opt(ctx, 3 + 4 + 4, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term date_tuple = term_alloc_tuple(3, &ctx->heap);
    term time_tuple = term_alloc_tuple(3, &ctx->heap);
    term date_time_tuple = term_alloc_tuple(2, &ctx->heap);

    term_put_tuple_element(date_tuple, 0, term_from_int11(1900 + broken_down_time->tm_year));
    term_put_tuple_element(date_tuple, 1, term_from_int11(broken_down_time->tm_mon + 1));
    term_put_tuple_element(date_tuple, 2, term_from_int11(broken_down_time->tm_mday));

    term_put_tuple_element(time_tuple, 0, term_from_int11(broken_down_time->tm_hour));
    term_put_tuple_element(time_tuple, 1, term_from_int11(broken_down_time->tm_min));
    term_put_tuple_element(time_tuple, 2, term_from_int11(broken_down_time->tm_sec));

    term_put_tuple_element(date_time_tuple, 0, date_tuple);
    term_put_tuple_element(date_time_tuple, 1, time_tuple);

    return date_time_tuple;
}

term nif_erlang_universaltime_0(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);

    struct timespec ts;
    sys_time(&ts);

    struct tm broken_down_time;
    return build_datetime_from_tm(ctx, gmtime_r(&ts.tv_sec, &broken_down_time));
}

// setenv leaks the prior "TZ=value" string on overwrite (unbounded on
// newlib/picolibc, bounded on glibc; some putenv impls leak similarly).
// See: https://github.com/espressif/esp-idf/issues/3046
//
// Workaround: under env_spinlock, briefly swap environ to a minimal
// {"TZ=...", NULL} array around tzset()/localtime_r(), then restore.
// During the swap, any code reading environ without env_spinlock (e.g.
// a concurrent posix_spawn) will see only the TZ entry.
//
// Define AVM_TZ_USE_SETENV_FALLBACK=1 to opt into the (leaky) setenv
// path on platforms that don't expose a writable environ.
#ifndef AVM_TZ_USE_SETENV_FALLBACK
#define AVM_TZ_USE_SETENV_FALLBACK 0
#endif

#if !AVM_TZ_USE_SETENV_FALLBACK
extern char **environ;
#endif

static struct tm *tzstr_localtime_r(
    const time_t *timer, struct tm *result, const char *tzstr, GlobalContext *global)
{
#ifdef AVM_NO_SMP
    UNUSED(global);
#endif
    errno = 0;

    struct tm *localtime;

#if !AVM_TZ_USE_SETENV_FALLBACK
    char *tz_env_entry = NULL;
    if (tzstr) {
        size_t tz_len = strlen(tzstr);
        tz_env_entry = malloc(tz_len + 4); // "TZ=" + tzstr + '\0'
        if (UNLIKELY(tz_env_entry == NULL)) {
            errno = ENOMEM;
            return NULL;
        }
        memcpy(tz_env_entry, "TZ=", 3);
        memcpy(tz_env_entry + 3, tzstr, tz_len + 1);
    }

    SMP_SPINLOCK_LOCK(&global->env_spinlock);
    if (tzstr) {
        char *tz_environ[] = { tz_env_entry, NULL };
        char **saved_environ = environ;
        environ = tz_environ;
        tzset();
        localtime = localtime_r(timer, result);
        environ = saved_environ;
        tzset();
    } else {
        tzset();
        localtime = localtime_r(timer, result);
    }
    SMP_SPINLOCK_UNLOCK(&global->env_spinlock);

    free(tz_env_entry);
#else
    SMP_SPINLOCK_LOCK(&global->env_spinlock);
    if (tzstr) {
        char *oldtz_env = getenv("TZ");
        char *oldtz = NULL;
        if (oldtz_env) {
            oldtz = strdup(oldtz_env);
            if (UNLIKELY(oldtz == NULL)) {
                SMP_SPINLOCK_UNLOCK(&global->env_spinlock);
                errno = ENOMEM;
                return NULL;
            }
        }
        setenv("TZ", tzstr, 1);
        tzset();
        localtime = localtime_r(timer, result);
        if (oldtz) {
            setenv("TZ", oldtz, 1);
            free(oldtz);
        } else {
            unsetenv("TZ");
        }
        tzset();
    } else {
        tzset();
        localtime = localtime_r(timer, result);
    }
    SMP_SPINLOCK_UNLOCK(&global->env_spinlock);
#endif

    return localtime;
}

term nif_erlang_localtime(Context *ctx, int argc, term argv[])
{
    char *tz;
    if (argc == 1) {
        int ok;
        tz = interop_term_to_string(argv[0], &ok);
        if (UNLIKELY(!ok)) {
            RAISE_ERROR(BADARG_ATOM);
        }
    } else {
        tz = NULL;
    }

    struct timespec ts;
    sys_time(&ts);

    struct tm storage;
    struct tm *localtime = tzstr_localtime_r(&ts.tv_sec, &storage, tz, ctx->global);
    int localtime_errno = errno;

    free(tz);

    if (UNLIKELY(localtime == NULL)) {
        if (localtime_errno == ENOMEM) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        RAISE_ERROR(BADARG_ATOM);
    }

    return build_datetime_from_tm(ctx, localtime);
}

term nif_erlang_timestamp_0(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);
    UNUSED(argv);

    if (UNLIKELY(memory_ensure_free_opt(ctx, 4, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term timestamp_tuple = term_alloc_tuple(3, &ctx->heap);

    struct timespec ts;
    sys_time(&ts);

    term_put_tuple_element(timestamp_tuple, 0, term_from_int28(ts.tv_sec / 1000000));
    term_put_tuple_element(timestamp_tuple, 1, term_from_int28(ts.tv_sec % 1000000));
    term_put_tuple_element(timestamp_tuple, 2, term_from_int28(ts.tv_nsec / 1000));

    return timestamp_tuple;
}

static inline int64_t floor_div_i64(int64_t a, int64_t b)
{
    int64_t q = a / b;
    int64_t r = a % b;
    if (r < 0) {
        q -= 1;
    }
    return q;
}

term nif_calendar_system_time_to_universal_time_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    if (UNLIKELY(!term_is_int64(argv[0]))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    avm_int64_t value = term_to_int64(argv[0]);

    int64_t divisor;
    if (argv[1] == SECOND_ATOM) {
        divisor = 1;
    } else if (argv[1] == MILLISECOND_ATOM) {
        divisor = 1000;
    } else if (argv[1] == MICROSECOND_ATOM) {
        divisor = 1000000;
    } else if (argv[1] == NANOSECOND_ATOM || argv[1] == NATIVE_ATOM) {
        divisor = INT64_C(1000000000);
    } else if (term_is_int64(argv[1])) {
        divisor = term_to_int64(argv[1]);
        if (UNLIKELY(divisor <= 0)) {
            RAISE_ERROR(BADARG_ATOM);
        }
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }

    int64_t secs = (divisor == 1) ? value : floor_div_i64(value, divisor);
    time_t t_sec = (time_t) secs;
    if (UNLIKELY((int64_t) t_sec != secs)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    struct tm broken_down_time;
    struct tm *tm_res = gmtime_r(&t_sec, &broken_down_time);
    if (UNLIKELY(IS_NULL_PTR(tm_res) || broken_down_time.tm_year < INT16_MIN + 1900
            || broken_down_time.tm_year > INT16_MAX - 1900)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    return build_datetime_from_tm(ctx, tm_res);
}

static term nif_os_getenv_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term result;
    term env_var_list = argv[0];
    VALIDATE_VALUE(env_var_list, term_is_list);

    interop_utf8_string_result_t utf8_result;
    char *env_var = interop_list_to_utf8_string(env_var_list, NULL, &utf8_result);
    if (UNLIKELY(IS_NULL_PTR(env_var))) {
        if (utf8_result == InteropUTF8StringMemoryAllocFail) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_SPINLOCK_LOCK(&ctx->global->env_spinlock);

    const char *env_var_value_tmp = getenv(env_var);
    free(env_var);

    if (IS_NULL_PTR(env_var_value_tmp)) {
        SMP_SPINLOCK_UNLOCK(&ctx->global->env_spinlock);
        return FALSE_ATOM;
    }

    char *env_var_value = strdup(env_var_value_tmp);

    SMP_SPINLOCK_UNLOCK(&ctx->global->env_spinlock);

    if (IS_NULL_PTR(env_var_value)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    size_t env_value_len = strlen(env_var_value);

    if (UNLIKELY(memory_ensure_free_opt(ctx, LIST_SIZE(env_value_len, 1), MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        free(env_var_value);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    result = interop_bytes_to_list(env_var_value, env_value_len, &ctx->heap);
    free(env_var_value);
    return result;
}

static term nif_erlang_make_tuple_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_integer);

    avm_int_t count_elem = term_to_int(argv[0]);

    if (UNLIKELY((count_elem < 0) || (count_elem > ((1 << 24) - 1)))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(count_elem), 1, argv + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term new_tuple = term_alloc_tuple(count_elem, &ctx->heap);

    term element = argv[1];

    for (int i = 0; i < count_elem; i++) {
        term_put_tuple_element(new_tuple, i, element);
    }

    return new_tuple;
}

static term nif_erlang_insert_element_3(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_integer);
    VALIDATE_VALUE(argv[1], term_is_tuple);

    // indexes are 1 based
    avm_int_t insert_index = term_to_int(argv[0]) - 1;

    int old_tuple_size = term_get_tuple_arity(argv[1]);

    if (UNLIKELY((insert_index > old_tuple_size) || (insert_index < 0))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int new_tuple_size = old_tuple_size + 1;
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, new_tuple_size + 1, 2, argv + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term new_tuple = term_alloc_tuple(new_tuple_size, &ctx->heap);

    term old_tuple = argv[1];
    term new_element = argv[2];

    int src_elements_shift = 0;
    for (int i = 0; i < new_tuple_size; i++) {
        if (i == insert_index) {
            src_elements_shift = 1;
            term_put_tuple_element(new_tuple, i, new_element);
        } else {
            term_put_tuple_element(new_tuple, i, term_get_tuple_element(old_tuple, i - src_elements_shift));
        }
    }

    return new_tuple;
}

static term nif_erlang_delete_element_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_integer);
    VALIDATE_VALUE(argv[1], term_is_tuple);

    // indexes are 1 based
    avm_int_t delete_index = term_to_int(argv[0]) - 1;

    int old_tuple_size = term_get_tuple_arity(argv[1]);

    if (UNLIKELY((delete_index >= old_tuple_size) || (delete_index < 0))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int new_tuple_size = old_tuple_size - 1;
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, new_tuple_size + 1, 1, argv + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term new_tuple = term_alloc_tuple(new_tuple_size, &ctx->heap);

    term old_tuple = argv[1];

    int src_elements_shift = 0;
    for (int i = 0; i < new_tuple_size; i++) {
        if (i == delete_index) {
            src_elements_shift = 1;
        }
        term_put_tuple_element(new_tuple, i, term_get_tuple_element(old_tuple, i + src_elements_shift));
    }

    return new_tuple;
}

static term nif_erlang_setelement_3(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_integer);
    VALIDATE_VALUE(argv[1], term_is_tuple);

    // indexes are 1 based
    avm_int_t replace_index = term_to_int(argv[0]) - 1;

    int tuple_size = term_get_tuple_arity(argv[1]);

    if (UNLIKELY((replace_index >= tuple_size) || (replace_index < 0))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (UNLIKELY(memory_ensure_free_with_roots(ctx, tuple_size + 1, 2, argv + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term new_tuple = term_alloc_tuple(tuple_size, &ctx->heap);

    term old_tuple = argv[1];
    for (int i = 0; i < tuple_size; i++) {
        term_put_tuple_element(new_tuple, i, term_get_tuple_element(old_tuple, i));
    }

    term value = argv[2];
    term_put_tuple_element(new_tuple, replace_index, value);

    return new_tuple;
}

static term nif_erlang_tuple_to_list_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_tuple);

    int tuple_size = term_get_tuple_arity(argv[0]);

    if (UNLIKELY(memory_ensure_free_with_roots(ctx, tuple_size * 2, 1, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term tuple = argv[0];
    term prev = term_nil();

    for (int i = tuple_size - 1; i >= 0; i--) {
        prev = term_list_prepend(term_get_tuple_element(tuple, i), prev, &ctx->heap);
    }

    return prev;
}

static term nif_erlang_list_to_tuple_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_list);

    int proper;
    avm_int_t len = term_list_length(argv[0], &proper);
    if (UNLIKELY(!proper)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(len), 1, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term tuple = term_alloc_tuple(len, &ctx->heap);

    term l = argv[0];
    for (int i = 0; i < len; i++) {
        term element = term_get_list_head(l);
        term_put_tuple_element(tuple, i, element);
        l = term_get_list_tail(l);
    }

    return tuple;
}

static term nif_erlang_binary_to_atom_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term error_reason;
    term result = binary_to_atom(ctx, argv[0], UTF8_ATOM, true, &error_reason);
    if (UNLIKELY(term_is_invalid_term(result))) {
        RAISE_ERROR(error_reason);
    }
    return result;
}

// This make_bigint version doesn't do any overflow check and it doesn't normalize integers
// These contraints are ok for parse_integer, since it checks this before calling make_bigint
static term make_bigint(Context *ctx, const intn_digit_t bigres[], size_t bigres_len, intn_integer_sign_t sign)
{
    size_t intn_data_size;
    size_t rounded_res_len;
    term_bigint_size_requirements(bigres_len, &intn_data_size, &rounded_res_len);

    if (UNLIKELY(memory_ensure_free(ctx, BOXED_BIGINT_HEAP_SIZE(intn_data_size)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term bigres_term
        = term_create_uninitialized_bigint(intn_data_size, (term_integer_sign_t) sign, &ctx->heap);
    term_initialize_bigint(bigres_term, bigres, bigres_len, rounded_res_len);

    return bigres_term;
}

static term parse_integer(
    Context *ctx, const char *bin_data, size_t bin_data_size, unsigned int base)
{
    int64_t value;
    int parse_res
        = int64_parse_ascii_buf(bin_data, bin_data_size, base, BufToInt64NoOptions, &value);
    if (parse_res == (int) bin_data_size) {
        return make_maybe_boxed_int64(ctx, value);
    } else if (parse_res > 0) {
        intn_digit_t tmp_parsed[INTN_MAX_RES_LEN];
        intn_integer_sign_t parsed_sign;
        int parsed_digits = intn_parse(bin_data, bin_data_size, base, tmp_parsed, &parsed_sign);
        if (parsed_digits <= 0) {
            RAISE_ERROR(BADARG_ATOM);
        }
        return make_bigint(ctx, tmp_parsed, parsed_digits, parsed_sign);
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }
}

static term nif_erlang_binary_to_integer(Context *ctx, int argc, term argv[])
{
    term bin_term = argv[0];
    VALIDATE_VALUE(bin_term, term_is_binary);

    uint8_t base = 10;

    if (argc == 2) {
        term int_term = argv[1];
        VALIDATE_VALUE(int_term, term_is_uint8);
        base = term_to_uint8(int_term);
    }

    if (UNLIKELY((base < 2) || (base > 36))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    const char *bin_data = term_binary_data(bin_term);
    size_t bin_data_size = term_binary_size(bin_term);

    return parse_integer(ctx, bin_data, bin_data_size, base);
}

static term parse_float(Context *ctx, const char *buf, int len)
{
    avm_float_t fvalue;
    if (UNLIKELY(unlocalized_strto_avm_float(buf, len, &fvalue) != 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (UNLIKELY(memory_ensure_free_opt(ctx, FLOAT_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    return term_from_float(fvalue, &ctx->heap);
}

static term nif_erlang_binary_to_float_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term bin_term = argv[0];
    VALIDATE_VALUE(bin_term, term_is_binary);

    const char *bin_data = term_binary_data(bin_term);
    int bin_data_size = term_binary_size(bin_term);

    return parse_float(ctx, bin_data, bin_data_size);
}

static term nif_erlang_list_to_float_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term t = argv[0];
    VALIDATE_VALUE(t, term_is_list);

    int proper;
    int len = term_list_length(t, &proper);
    if (UNLIKELY(!proper)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int ok;
    char *string = interop_list_to_string(argv[0], &ok);
    if (UNLIKELY(!ok)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    term res_term = parse_float(ctx, string, len);

    free(string);

    return res_term;
}

static term nif_erlang_binary_to_list_1(Context *ctx, int argc, term argv[])
{
    VALIDATE_VALUE(argv[0], term_is_binary);
    return nif_erlang_bitstring_to_list_1(ctx, argc, argv);
}

static term nif_erlang_bitstring_to_list_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term value = argv[0];
    VALIDATE_VALUE(value, term_is_bitstring);

    int bin_size = term_binary_size(value);
    uint8_t trailing_bits = (uint8_t) (term_bit_size(value) % 8);

    size_t heap_needed = (size_t) bin_size * 2;
    if (trailing_bits != 0) {
        heap_needed += term_binary_heap_size(1) + TERM_BOXED_SUB_BINARY_SIZE + CONS_SIZE;
    }
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_needed, 1, &value, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    const uint8_t *bin_data = (const uint8_t *) term_binary_data(value);

    term prev = term_nil();
    if (trailing_bits != 0) {
        term tbin = term_create_empty_binary(1, &ctx->heap, ctx->global);
        ((uint8_t *) term_binary_data(tbin))[0] = bin_data[bin_size];
        term tsub = term_alloc_sub_binary_bits(tbin, 0, 0, trailing_bits, &ctx->heap);
        prev = term_list_prepend(tsub, prev, &ctx->heap);
    }
    for (int i = bin_size - 1; i >= 0; i--) {
        prev = term_list_prepend(term_from_int11(bin_data[i]), prev, &ctx->heap);
    }

    return prev;
}

static term nif_erlang_binary_to_existing_atom_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term error_reason;
    term result = binary_to_atom(ctx, argv[0], UTF8_ATOM, false, &error_reason);
    if (UNLIKELY(term_is_invalid_term(result))) {
        RAISE_ERROR(error_reason);
    }
    return result;
}

static term nif_erlang_atom_to_binary(Context *ctx, int argc, term argv[])
{
    term atom_term = argv[0];
    VALIDATE_VALUE(atom_term, term_is_atom);

    term encoding = (argc == 1) ? UTF8_ATOM : argv[1];

    GlobalContext *glb = ctx->global;

    atom_index_t atom_index = term_to_atom_index(atom_term);
    size_t atom_len;
    const uint8_t *atom_data = atom_table_get_atom_string(glb->atom_table, atom_index, &atom_len);

    bool encode_to_latin1 = false;
    if (encoding == LATIN1_ATOM) {
        if (UNLIKELY(!unicode_buf_is_ascii(atom_data, atom_len))) {
            encode_to_latin1 = true;
        }
    } else if (UNLIKELY(encoding != UTF8_ATOM) && (encoding != UNICODE_ATOM)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (LIKELY(!encode_to_latin1)) {
        if (UNLIKELY(memory_ensure_free_opt(ctx, TERM_BOXED_REFC_BINARY_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return term_from_const_binary(atom_data, atom_len, &ctx->heap, glb);
    } else {
        size_t encoded_len = 0;
        size_t in_pos = 0;
        while (in_pos < atom_len) {
            size_t codepoint_size;
            uint32_t codepoint;
            if (UNLIKELY(unicode_utf8_decode(
                             &atom_data[in_pos], atom_len - in_pos, &codepoint, &codepoint_size)
                        != UnicodeTransformDecodeSuccess
                    || (codepoint > 255))) {
                RAISE_ERROR(BADARG_ATOM);
            }
            encoded_len++;
            in_pos += codepoint_size;
        }
        if (UNLIKELY(memory_ensure_free_opt(ctx, term_binary_heap_size(encoded_len), MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        term binary = term_create_uninitialized_binary(encoded_len, &ctx->heap, glb);
        char *binary_data = (char *) term_binary_data(binary);
        in_pos = 0;
        for (size_t i = 0; i < encoded_len; i++) {
            size_t codepoint_size;
            uint32_t codepoint;
            unicode_utf8_decode(&atom_data[in_pos], atom_len - in_pos, &codepoint, &codepoint_size);
            binary_data[i] = (char) codepoint;
            in_pos += codepoint_size;
        }
        return binary;
    }
}

static term make_list_from_utf8_buf(const uint8_t *buf, size_t buf_len, Context *ctx)
{
    size_t u8len = unicode_buf_utf8_len(buf, buf_len);
    bool is_latin1 = buf_len == u8len;

    size_t list_len = is_latin1 ? buf_len : u8len;

    if (UNLIKELY(
            memory_ensure_free_opt(ctx, list_len * CONS_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term prev = term_nil();

    if (is_latin1) {
        prev = interop_bytes_to_list(buf, buf_len, &ctx->heap);

    } else {
        uint32_t *codepoints = malloc(u8len * sizeof(uint32_t));
        if (IS_NULL_PTR(codepoints)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        const uint8_t *u_in = buf;
        for (size_t i = 0; i < u8len; i++) {
            size_t codepoint_size;
            enum UnicodeTransformDecodeResult result
                = unicode_utf8_decode(u_in, buf_len, &codepoints[i], &codepoint_size);
            if (UNLIKELY((result != UnicodeTransformDecodeSuccess)
                    || !unicode_is_valid_codepoint(codepoints[i]))) {
                AVM_ABORT();
            }
            u_in += codepoint_size;
        }

        for (int i = u8len - 1; i >= 0; i--) {
            prev = term_list_prepend(term_from_int(codepoints[i]), prev, &ctx->heap);
        }
        free(codepoints);
    }

    return prev;
}

static term nif_erlang_atom_to_list_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term atom_term = argv[0];
    VALIDATE_VALUE(atom_term, term_is_atom);

    atom_index_t atom_index = term_to_atom_index(atom_term);
    size_t atom_len;
    const uint8_t *atom_data = atom_table_get_atom_string(ctx->global->atom_table, atom_index, &atom_len);

    return make_list_from_utf8_buf(atom_data, atom_len, ctx);
}

// The return value of this function is used just to check if it failed or not
// using a term instead of a bool allows using VALIDATE_VALUE & RAISE_ERROR
static term integer_to_buf(Context *ctx, int argc, term argv[], char *tmp_buf, size_t tmp_buf_size,
    char **int_buf, size_t *int_len, bool *needs_cleanup)
{
    *needs_cleanup = false;

    term value;
    VALIDATE_ARG(value, 0, term_is_any_integer);
    avm_int_t base = 10;
    if (argc > 1) {
        VALIDATE_VALUE(argv[1], term_is_integer);
        base = term_to_int(argv[1]);
        if (UNLIKELY(base < 2 || base > 36)) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    _Static_assert(sizeof(intptr_t) >= sizeof(avm_int_t), "Cast to intptr_t is not safe");

    if (term_is_integer(value)) {
        avm_int_t int_val = term_to_int(value);
        size_t wlen = intptr_write_to_ascii_buf(int_val, base, tmp_buf + tmp_buf_size);
        *int_len = wlen;
        *int_buf = tmp_buf + tmp_buf_size - wlen;
    } else {
        switch (term_boxed_size(value)) {
            case 0:
                UNREACHABLE();
            case 1: {
                avm_int_t int_val = term_unbox_int(value);
                size_t wlen = intptr_write_to_ascii_buf(int_val, base, tmp_buf + tmp_buf_size);
                *int_len = wlen;
                *int_buf = tmp_buf + tmp_buf_size - wlen;
                break;
            }
#if BOXED_TERMS_REQUIRED_FOR_INT64 == 2
            case 2: {
                avm_int64_t int64_val = term_unbox_int64(value);
                size_t wlen = int64_write_to_ascii_buf(int64_val, base, tmp_buf + tmp_buf_size);
                *int_len = wlen;
                *int_buf = tmp_buf + tmp_buf_size - wlen;
                break;
            }
#endif
            default: {
                const intn_digit_t *intn_buf;
                size_t intn_buf_len;
                intn_integer_sign_t sign;
                term_to_bigint(value, &intn_buf, &intn_buf_len, &sign);
                *int_buf = intn_to_string(intn_buf, intn_buf_len, sign, base, int_len);
                *needs_cleanup = true;
            }
        }
    }

    // `[]` is just a dummy return value, everything valid is fine
    return term_nil();
}

static term nif_erlang_integer_to_binary_2(Context *ctx, int argc, term argv[])
{
    size_t tmp_buf_size = INT64_WRITE_TO_ASCII_BUF_LEN;
    char tmp_buf[tmp_buf_size];

    char *int_buf;
    size_t int_len;
    bool needs_cleanup;
    if (UNLIKELY(term_is_invalid_term(integer_to_buf(
            ctx, argc, argv, tmp_buf, tmp_buf_size, &int_buf, &int_len, &needs_cleanup)))) {
        return term_invalid_term();
    }

    if (UNLIKELY(memory_ensure_free_opt(ctx, term_binary_heap_size(int_len), MEMORY_CAN_SHRINK)
            != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term ret = term_from_literal_binary(int_buf, int_len, &ctx->heap, ctx->global);

    if (needs_cleanup) {
        free(int_buf);
    }

    return ret;
}

static term nif_erlang_integer_to_list_2(Context *ctx, int argc, term argv[])
{
    size_t tmp_buf_size = INT64_WRITE_TO_ASCII_BUF_LEN;
    char tmp_buf[tmp_buf_size];

    char *int_buf;
    size_t int_len;
    bool needs_cleanup;
    if (UNLIKELY(term_is_invalid_term(integer_to_buf(
            ctx, argc, argv, tmp_buf, tmp_buf_size, &int_buf, &int_len, &needs_cleanup)))) {
        return term_invalid_term();
    }

    term ret = make_list_from_ascii_buf((uint8_t *) int_buf, int_len, ctx);

    if (needs_cleanup) {
        free(int_buf);
    }

    return ret;
}

static int format_float(term value, float_format_t format, int precision, char *out_buf)
{
    avm_float_t float_value = term_to_float(value);
    return avm_float_write_to_ascii_buf(float_value, format, precision, out_buf);
}

static int get_float_format_opts(term opts, float_format_t *format, int *precision)
{
    term t = opts;
    bool has_compact = false;

    while (term_is_nonempty_list(t)) {
        term head = term_get_list_head(t);

        if (term_is_tuple(head) && term_get_tuple_arity(head) == 2) {
            term val_term = term_get_tuple_element(head, 1);
            if (!term_is_integer(val_term)) {
                return 0;
            }
            avm_int_t val = term_to_int(val_term);

            switch (term_get_tuple_element(head, 0)) {
                case DECIMALS_ATOM:
                    if (val < 0 || val > 253) {
                        return 0;
                    }
                    *format = FloatFormatDecimals;
                    *precision = val;
                    break;
                case SCIENTIFIC_ATOM:
                    if (val < 0 || val > 249) {
                        return 0;
                    }
                    *format = FloatFormatScientific;
                    *precision = val;
                    break;
                default:
                    return 0;
            }

        } else if (head == DEFAULTATOMS_COMPACT_ATOM) {
            has_compact = true;

        } else if (head == SHORT_ATOM) {
            *format = FloatFormatShort;

        } else {
            return 0;
        }

        t = term_get_list_tail(t);
        if (!term_is_list(t)) {
            return 0;
        }
    }

    if (has_compact && *format == FloatFormatDecimals) {
        *format = FloatFormatDecimalsCompact;
    }

    return 1;
}

static term nif_erlang_float_to_binary(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term float_term = argv[0];
    VALIDATE_VALUE(float_term, term_is_float);

    float_format_t format = FloatFormatScientific;
    int precision = 20;

    if (argc == 2) {
        term opts = argv[1];
        VALIDATE_VALUE(opts, term_is_list);
        if (UNLIKELY(!get_float_format_opts(opts, &format, &precision))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    char float_buf[FLOAT_BUF_SIZE];
    int len = format_float(float_term, format, precision, float_buf);
    if (UNLIKELY(len < 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (UNLIKELY(memory_ensure_free_opt(ctx, term_binary_heap_size(len), MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    return term_from_literal_binary(float_buf, len, &ctx->heap, ctx->global);
}

static term nif_erlang_float_to_list(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term float_term = argv[0];
    VALIDATE_VALUE(float_term, term_is_float);

    float_format_t format = FloatFormatScientific;
    int precision = 20;

    if (argc == 2) {
        term opts = argv[1];
        VALIDATE_VALUE(opts, term_is_list);
        if (UNLIKELY(!get_float_format_opts(opts, &format, &precision))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    char float_buf[FLOAT_BUF_SIZE];
    int len = format_float(float_term, format, precision, float_buf);
    if (UNLIKELY(len < 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    return make_list_from_ascii_buf((uint8_t *) float_buf, len, ctx);
}

static term iolist_to_buffer(term list, char **buf, size_t *size)
{
    *buf = NULL;
    *size = 0;

    size_t bin_size;
    switch (interop_iolist_size(list, &bin_size)) {
        case InteropOk:
            break;
        case InteropMemoryAllocFail:
            return OUT_OF_MEMORY_ATOM;
        case InteropBadArg:
            return BADARG_ATOM;
    }

    if (bin_size == 0) {
        return OK_ATOM;
    }

    char *bin_buf = NULL;
    bin_buf = malloc(bin_size * sizeof(char));
    if (IS_NULL_PTR(bin_buf)) {
        return OUT_OF_MEMORY_ATOM;
    }

    switch (interop_write_iolist(list, bin_buf)) {
        case InteropOk:
            break;
        case InteropMemoryAllocFail:
            free(bin_buf);
            return OUT_OF_MEMORY_ATOM;
        case InteropBadArg:
            free(bin_buf);
            return BADARG_ATOM;
    }

    *buf = bin_buf;
    *size = bin_size;
    return OK_ATOM;
}

static term nif_erlang_list_to_binary_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term t = argv[0];
    VALIDATE_VALUE(t, term_is_list);

    char *bin_buf = NULL;
    char *alloc_ptr = NULL;
    size_t bin_size = 0;

    term status = iolist_to_buffer(t, &bin_buf, &bin_size);
    if (UNLIKELY(status != OK_ATOM)) {
        RAISE_ERROR(status);
    }
    bool allocated = bin_size > 0;
    if (allocated) {
        alloc_ptr = bin_buf;
    } else {
        bin_buf = "";
        bin_size = 0;
    }

    if (UNLIKELY(memory_ensure_free(ctx, term_binary_heap_size(bin_size)) != MEMORY_GC_OK)) {
        free(alloc_ptr);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term bin_res = term_from_literal_binary(bin_buf, bin_size, &ctx->heap, ctx->global);

    free(alloc_ptr);
    return bin_res;
}

static term nif_erlang_list_to_integer(Context *ctx, int argc, term argv[])
{
    avm_int_t base = 10;
    if (argc == 2) {
        term t = argv[1];
        VALIDATE_VALUE(t, term_is_integer);
        base = term_to_int(t);
        if (UNLIKELY(base < 2 || base > 36)) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    VALIDATE_VALUE(argv[0], term_is_nonempty_list);

    int ok;
    char *int_as_string = interop_list_to_string(argv[0], &ok);
    if (UNLIKELY(!ok)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    // The validated byte list can contain NUL; the parser must see all bytes.
    int proper;
    size_t int_as_string_len = term_list_length(argv[0], &proper);
    term res = parse_integer(ctx, int_as_string, int_as_string_len, base);
    free(int_as_string);
    return res;
}

static term nif_erlang_display_1(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);

    term_display(stdout, argv[0], ctx);
    printf("\n");
    fflush(stdout);

    return TRUE_ATOM;
}

static term display_string_flush(Context *ctx, FILE *fd)
{
    errno = 0;
    if (UNLIKELY(fflush(fd) == EOF)) {
        int err = errno ? errno : EIO;
        clearerr(fd);
        RAISE_ERROR(posix_errno_to_term(err, ctx->global));
    }

    return TRUE_ATOM;
}

static term display_string_write(Context *ctx, FILE *fd, const void *buf, size_t len)
{
    errno = 0;
    if (len > 0) {
        size_t written = fwrite(buf, 1, len, fd);
        if (UNLIKELY(written != len)) {
            int err = errno ? errno : EIO;
            clearerr(fd);
            RAISE_ERROR(posix_errno_to_term(err, ctx->global));
        }
    }

    return display_string_flush(ctx, fd);
}

static term nif_erlang_display_string(Context *ctx, int argc, term argv[])
{
    term device = (argc == 1) ? STDERR_ATOM : argv[0];
    term string = argv[argc - 1];

    FILE *fd;

    if (device == STDOUT_ATOM) {
        fd = stdout;
    } else if (device == STDERR_ATOM) {
        fd = stderr;
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (term_is_binary(string)) {
        size_t len = term_binary_size(string);
        return display_string_write(ctx, fd, term_binary_data(string), len);
    } else if (term_is_nil(string)) {
        return display_string_flush(ctx, fd);
    } else if (term_is_list(string)) {
        size_t len;
        interop_utf8_string_result_t utf8_result;
        char *buf = interop_list_to_utf8_string(string, &len, &utf8_result);
        if (UNLIKELY(IS_NULL_PTR(buf))) {
            switch (utf8_result) {
                case InteropUTF8StringBadArg:
                    RAISE_ERROR(BADARG_ATOM);
                case InteropUTF8StringMemoryAllocFail:
                default:
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
        }

        term result = display_string_write(ctx, fd, buf, len);
        free(buf);
        return result;
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }
}

// process_flag/3 work on a subset of flags, target is locked.
static term nif_erlang_process_flag_3(Context *ctx, Context *target, term flag, term value)
{
#ifdef ENABLE_ADVANCED_TRACE
    if (flag == globalcontext_make_atom(ctx->global, trace_calls_atom)) {
        if (value == TRUE_ATOM) {
            target->trace_calls = 1;
            return OK_ATOM;
        } else if (value == FALSE_ATOM) {
            target->trace_calls = 0;
            return OK_ATOM;
        }
    } else if (flag == globalcontext_make_atom(ctx->global, trace_call_args_atom)) {
        if (value == TRUE_ATOM) {
            target->trace_call_args = 1;
            return OK_ATOM;
        } else if (value == FALSE_ATOM) {
            target->trace_call_args = 0;
            return OK_ATOM;
        }
    } else if (flag == globalcontext_make_atom(ctx->global, trace_returns_atom)) {
        if (value == TRUE_ATOM) {
            target->trace_returns = 1;
            return OK_ATOM;
        } else if (value == FALSE_ATOM) {
            target->trace_returns = 0;
            return OK_ATOM;
        }
    } else if (flag == globalcontext_make_atom(ctx->global, trace_send_atom)) {
        if (value == TRUE_ATOM) {
            target->trace_send = 1;
            return OK_ATOM;
        } else if (value == FALSE_ATOM) {
            target->trace_send = 0;
            return OK_ATOM;
        }
    } else if (flag == globalcontext_make_atom(ctx->global, trace_receive_atom)) {
        if (value == TRUE_ATOM) {
            target->trace_receive = 1;
            return OK_ATOM;
        } else if (value == FALSE_ATOM) {
            target->trace_receive = 0;
            return OK_ATOM;
        }
    }
#else
    UNUSED(target);
    UNUSED(flag);
    UNUSED(value);
#endif

    RAISE_ERROR(BADARG_ATOM);
}

static term nif_erlang_process_flag(Context *ctx, int argc, term argv[])
{
    term flag;
    term value;

    if (argc == 2) {
        flag = argv[0];
        value = argv[1];

        // flags that only work with process_flag/2
        switch (flag) {
            case TRAP_EXIT_ATOM: {
                term prev = ctx->trap_exit ? TRUE_ATOM : FALSE_ATOM;
                switch (value) {
                    case FALSE_ATOM:
                        ctx->trap_exit = false;
                        break;
                    case TRUE_ATOM:
                        ctx->trap_exit = true;
                        break;
                    default:
                        RAISE_ERROR(BADARG_ATOM);
                }
                return prev;
            }
        }

        // TODO: check erlang:process_flag/3 implementation
        return nif_erlang_process_flag_3(ctx, ctx, flag, value);
    } else if (argc == 3) {
        term pid = argv[0];
        flag = argv[1];
        value = argv[2];

        VALIDATE_VALUE(pid, term_is_local_pid);
        int local_process_id = term_to_local_process_id(pid);
        Context *target = globalcontext_get_process_lock(ctx->global, local_process_id);
        if (IS_NULL_PTR(target)) {
            RAISE_ERROR(BADARG_ATOM);
        }
        term result = nif_erlang_process_flag_3(ctx, target, flag, value);
        globalcontext_get_process_unlock(ctx->global, target);
        return result;
    } else {
        AVM_ABORT();
    }
}

typedef void *(*context_iterator)(Context *ctx, void *accum);

static void *nif_increment_context_count(Context *ctx, void *accum)
{
    UNUSED(ctx);

    return (void *) ((size_t) accum + 1);
}

static void *nif_increment_port_count(Context *ctx, void *accum)
{
    if (ctx->native_handler) {
        return (void *) ((size_t) accum + 1);
    } else {
        return accum;
    }
}

struct ContextAccumulator
{
    Context *ctx;
    term result;
};

static void *nif_cons_context(Context *ctx, void *p)
{
    struct ContextAccumulator *accum = (struct ContextAccumulator *) p;
    accum->result = term_list_prepend(term_from_local_process_id(ctx->process_id), accum->result, &accum->ctx->heap);
    return (void *) accum;
}

static void *nif_iterate_processes(GlobalContext *glb, context_iterator fun, void *accum)
{
    struct ListHead *item;
    struct ListHead *processes_table = synclist_rdlock(&glb->processes_table);
    LIST_FOR_EACH (item, processes_table) {
        Context *p = GET_LIST_ENTRY(item, Context, processes_table_head);
        accum = fun(p, accum);
    }
    synclist_unlock(&glb->processes_table);
    return accum;
}

static size_t nif_num_processes(GlobalContext *glb)
{
    return (size_t) nif_iterate_processes(glb, nif_increment_context_count, NULL);
}

static size_t nif_num_ports(GlobalContext *glb)
{
    return (size_t) nif_iterate_processes(glb, nif_increment_port_count, NULL);
}

static term nif_list_processes(Context *ctx)
{
    struct ContextAccumulator accum;
    accum.ctx = ctx;
    accum.result = term_nil();
    nif_iterate_processes(ctx->global, nif_cons_context, (void *) &accum);
    return accum.result;
}

static term nif_erlang_processes(Context *ctx, int argc, term argv[])
{
    UNUSED(argv);
    UNUSED(argc);

    size_t num_processes = nif_num_processes(ctx->global);
    if (memory_ensure_free_opt(ctx, 2 * num_processes, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    return nif_list_processes(ctx);
}

static term nif_erlang_process_info(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term pid = argv[0];
    VALIDATE_VALUE(pid, term_is_local_pid);

    // OTP compatibility: the second argument is validated before the target
    // aliveness is considered, so a dead pid with an invalid argument is a
    // badarg, not undefined.
    size_t list_len = 0;
    if (!term_is_list(argv[1])) {
        if (UNLIKELY(!context_is_valid_process_info_key(argv[1]))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    } else {
        term l = argv[1];
        for (; term_is_nonempty_list(l); l = term_get_list_tail(l), list_len++) {
            if (UNLIKELY(!context_is_valid_process_info_key(term_get_list_head(l)))) {
                RAISE_ERROR(BADARG_ATOM);
            }
        }
        if (UNLIKELY(!term_is_nil(l))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    int local_process_id = term_to_local_process_id(pid);
    Context *target = globalcontext_get_process_lock(ctx->global, local_process_id);
    if (IS_NULL_PTR(target)) {
        return UNDEFINED_ATOM;
    }

    if (!term_is_list(argv[1])) {
        term item = argv[1];
        term ret = term_invalid_term();
        if (ctx == target) {
            size_t term_size;
            // NOLINT(allocations-without-ensure-free) NULL heap call, only computes size
            if (UNLIKELY(!context_get_process_info(ctx, NULL, &term_size, item, NULL))) {
                globalcontext_get_process_unlock(ctx->global, target);
                RAISE_ERROR(BADARG_ATOM);
            }
            if (UNLIKELY(
                    memory_ensure_free_opt(ctx, term_size, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                globalcontext_get_process_unlock(ctx->global, target);
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            if (UNLIKELY(!context_get_process_info(ctx, &ret, NULL, item, &ctx->heap))) {
                globalcontext_get_process_unlock(ctx->global, target);
                RAISE_ERROR(ret);
            }
            // return [] when unregistered (BEAM compatibility)
            if (item == REGISTERED_NAME_ATOM && term_is_nil(term_get_tuple_element(ret, 1))) {
                ret = term_nil();
            }
        } else {
            if (UNLIKELY(!mailbox_send_process_info_request_signal(
                    target, ctx->process_id, ProcessInfoSingle, &item, 1))) {
                globalcontext_get_process_unlock(ctx->global, target);
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            context_update_flags(ctx, ~NoFlags, Trap);
        }
        globalcontext_get_process_unlock(ctx->global, target);
        return ret;
    }

    term item_list = argv[1];

    if (list_len == 0) {
        globalcontext_get_process_unlock(ctx->global, target);
        return term_nil();
    }

    term *items_alloc = malloc(list_len * sizeof(term));
    if (IS_NULL_PTR(items_alloc)) {
        globalcontext_get_process_unlock(ctx->global, target);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term l = item_list;
    for (size_t i = 0; i < list_len; i++) {
        items_alloc[i] = term_get_list_head(l);
        l = term_get_list_tail(l);
    }

    const term *items = items_alloc;
    size_t items_len = list_len;

    if (ctx != target) {
        if (UNLIKELY(!mailbox_send_process_info_request_signal(
                target, ctx->process_id, ProcessInfoList, items, items_len))) {
            free(items_alloc);
            globalcontext_get_process_unlock(ctx->global, target);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        context_update_flags(ctx, ~NoFlags, Trap);
        free(items_alloc);
        globalcontext_get_process_unlock(ctx->global, target);
        return term_invalid_term();
    }

    size_t total_size = 0;
    for (size_t i = 0; i < items_len; i++) {
        size_t item_size;
        // NOLINT(allocations-without-ensure-free) NULL heap call, only computes size
        if (UNLIKELY(!context_get_process_info(ctx, NULL, &item_size, items[i], NULL))) {
            free(items_alloc);
            globalcontext_get_process_unlock(ctx->global, target);
            RAISE_ERROR(BADARG_ATOM);
        }
        if (UNLIKELY(item_size > MEMORY_HEAP_MAX_TERMS - CONS_SIZE
                || item_size + CONS_SIZE > MEMORY_HEAP_MAX_TERMS - total_size)) {
            free(items_alloc);
            globalcontext_get_process_unlock(ctx->global, target);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        total_size += item_size + CONS_SIZE;
    }

    if (UNLIKELY(memory_ensure_free_opt(ctx, total_size, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        free(items_alloc);
        globalcontext_get_process_unlock(ctx->global, target);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    // Atoms in `items` are immediate, safe after GC
    term ret = term_nil();
    for (size_t i = items_len; i-- > 0;) {
        term item_result;
        if (UNLIKELY(!context_get_process_info(ctx, &item_result, NULL, items[i], &ctx->heap))) {
            free(items_alloc);
            globalcontext_get_process_unlock(ctx->global, target);
            RAISE_ERROR(item_result);
        }

        ret = term_list_prepend(item_result, ret, &ctx->heap);
    }

    free(items_alloc);
    globalcontext_get_process_unlock(ctx->global, target);
    return ret;
}

static term nif_erlang_system_info(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    term key = argv[0];

    if (!term_is_atom(key)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (key == PROCESS_COUNT_ATOM) {
        return term_from_int28(nif_num_processes(ctx->global));
    }
    if (key == PORT_COUNT_ATOM) {
        return term_from_int28(nif_num_ports(ctx->global));
    }
    if (key == ATOM_COUNT_ATOM) {
        return term_from_int28(atom_table_count(ctx->global->atom_table));
    }
    if (key == WORDSIZE_ATOM) {
        return term_from_int28(TERM_BYTES);
    }
    if (key == MACHINE_ATOM) {
        if (memory_ensure_free_opt(ctx, (sizeof("ATOM") - 1) * 2, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return term_from_string((const uint8_t *) "ATOM", sizeof("ATOM") - 1, &ctx->heap);
    }
    if (key == AVM_FLOATSIZE_ATOM) {
        return term_from_int11(sizeof(avm_float_t));
    }
    if (key == SYSTEM_ARCHITECTURE_ATOM) {
        size_t len = sizeof(SYSTEM_ARCHITECTURE_STRING) - 1;
        if (memory_ensure_free_opt(ctx, term_binary_heap_size(len), MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return term_from_literal_binary((const uint8_t *) SYSTEM_ARCHITECTURE_STRING, len, &ctx->heap, ctx->global);
    }
    if (key == ATOMVM_VERSION_ATOM) {
        size_t len = strlen(ATOMVM_VERSION);
        if (memory_ensure_free_opt(ctx, term_binary_heap_size(len), MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return term_from_literal_binary((const uint8_t *) ATOMVM_VERSION, len, &ctx->heap, ctx->global);
    }
    if (key == SYSTEM_VERSION_ATOM) {
        char system_version[256];
#ifndef AVM_NO_SMP
        snprintf(system_version, sizeof(system_version), "AtomVM %s [%d-bit] [smp:%d:%d]\n", ATOMVM_VERSION, TERM_BYTES * 8, ctx->global->online_schedulers, smp_get_online_processors());
#else
        snprintf(system_version, sizeof(system_version), "AtomVM %s [%d-bit] [nosmp]\n", ATOMVM_VERSION, TERM_BYTES * 8);
#endif
        // snprintf returns the length the string would have had: past the
        // buffer, for a long version
        size_t len = strlen(system_version);
        if (UNLIKELY(memory_ensure_free_opt(ctx, len * CONS_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return interop_bytes_to_list(system_version, len, &ctx->heap);
    }
    if (key == REFC_BINARY_INFO_ATOM) {
        fprintf(stderr, "WARNING: The refc_binary_info system info tag is deprecated.  Use erlang:memory(binary) instead.\n");
        term ret = refc_binary_create_binary_info(ctx);
        if (term_is_invalid_term(ret)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return ret;
    }
    // For distribution, we report a gullible OTP version
    if (key == OTP_RELEASE_ATOM) {
        if (UNLIKELY(memory_ensure_free_opt(ctx, strlen(DIST_OTP_RELEASE) * CONS_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return interop_bytes_to_list(DIST_OTP_RELEASE, strlen(DIST_OTP_RELEASE), &ctx->heap);
    }
    if (key == BREAK_IGNORED_ATOM) {
        return TRUE_ATOM;
    }
    if (key == SCHEDULERS_ATOM) {
#ifndef AVM_NO_SMP
        return term_from_int11(smp_get_online_processors());
#else
        return term_from_int11(1);
#endif
    }
    if (key == SCHEDULERS_ONLINE_ATOM) {
#ifndef AVM_NO_SMP
        return term_from_int11(ctx->global->online_schedulers);
#else
        return term_from_int11(1);
#endif
    }
    if (key == EMU_FLAVOR_ATOM) {
#ifndef AVM_NO_EMU
        return EMU_ATOM;
#else
        // Only say jit if emu is disabled. Precompiled execution with jit
        // disabled should return emu
        return JIT_ATOM;
#endif
    }
    return sys_get_info(ctx, key);
}

static term nif_erlang_system_flag(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    term key = argv[0];
    term value = argv[1];

    if (!term_is_atom(key)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (key == BACKTRACE_DEPTH_ATOM) {
        VALIDATE_VALUE(value, term_is_int64);
        int64_t depth = term_to_int64(value);
        if (depth < 0) {
            RAISE_ERROR(BADARG_ATOM);
        }
        int new_value = depth > MAX_BACKTRACE_DEPTH ? MAX_BACKTRACE_DEPTH : (int) depth;
        int old_value = ctx->global->backtrace_depth;
#ifndef AVM_NO_SMP
        while (!ATOMIC_COMPARE_EXCHANGE_WEAK_INT(&ctx->global->backtrace_depth, &old_value, new_value)) {
        }
#else
        ctx->global->backtrace_depth = new_value;
#endif
        return term_from_int11(old_value);
    }

#ifndef AVM_NO_SMP
    if (key == SCHEDULERS_ONLINE_ATOM) {
        VALIDATE_VALUE(value, term_is_integer);
        int old_value = 0;
        int new_value = term_to_int(value);
        int nb_processors = smp_get_online_processors();
        if (UNLIKELY(new_value < 1) || UNLIKELY(new_value > nb_processors)) {
            RAISE_ERROR(BADARG_ATOM);
        }
        while (!ATOMIC_COMPARE_EXCHANGE_WEAK_INT(&ctx->global->online_schedulers, &old_value, new_value)) {
        };
        return term_from_int11(old_value);
    }
#else
    UNUSED(value);
#endif
    RAISE_ERROR(BADARG_ATOM);
}

static term nif_erlang_binary_to_term(Context *ctx, int argc, term argv[])
{
    if (argc == 2 && !term_is_list(argv[1])) {
        RAISE_ERROR(BADARG_ATOM);
    }
    term binary = argv[0];
    if (!term_is_binary(binary)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    uint8_t return_used = 0;
    external_term_read_opts_t read_opts = ExternalTermReadNoOpts;
    if (argc == 2) {
        term opts = argv[1];
        while (term_is_nonempty_list(opts)) {
            term opt = term_get_list_head(opts);
            if (opt == USED_ATOM) {
                return_used = 1;
            } else if (opt == SAFE_ATOM) {
                read_opts |= ExternalTermReadSafe;
            } else {
                RAISE_ERROR(BADARG_ATOM);
            }
            opts = term_get_list_tail(opts);
        }
        if (!term_is_nil(opts)) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    GlobalContext *glb = ctx->global;

    size_t required_heap;
    size_t required_stack;
    size_t bytes_read;
    external_term_read_result_t res = external_term_validate_buf(term_binary_data(binary),
        term_binary_size(binary), read_opts, &required_heap, &required_stack, &bytes_read, glb);
    if (UNLIKELY(res != ExternalTermReadOk)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (return_used) {
        required_heap += TUPLE_SIZE(2);
    }
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, required_heap, 1, &binary, MEMORY_CAN_SHRINK)
            != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term dst;
    res = external_term_deserialize_buf(term_binary_data(binary), term_binary_size(binary),
        read_opts, required_stack, &ctx->heap, &dst, glb);
    if (UNLIKELY(res != ExternalTermReadOk)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (return_used) {
        term ret = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(ret, 0, dst);
        term_put_tuple_element(ret, 1, term_from_int(bytes_read));
        return ret;
    } else {
        return dst;
    }
}

// AtomVM's external term encoding is already deterministic and always uses
// NEW_FLOAT_EXT (minor_version >= 1).  `compressed' is accepted but ignored:
// the uncompressed encoding is a valid external term that any
// binary_to_term can read.
static bool is_valid_term_to_binary_option(Context *ctx, term opt)
{
    if (term_is_atom(opt)) {
        return globalcontext_is_term_equal_to_atom_string(ctx->global, opt, ATOM_STR("\xD", "deterministic"))
            || globalcontext_is_term_equal_to_atom_string(ctx->global, opt, ATOM_STR("\xA", "compressed"));
    }
    if (term_is_tuple(opt) && term_get_tuple_arity(opt) == 2) {
        term name = term_get_tuple_element(opt, 0);
        term value = term_get_tuple_element(opt, 1);
        if (!term_is_integer(value)) {
            return false;
        }
        avm_int_t int_value = term_to_int(value);
        if (globalcontext_is_term_equal_to_atom_string(ctx->global, name, ATOM_STR("\xD", "minor_version"))) {
            return int_value >= 0 && int_value <= 2;
        }
        if (globalcontext_is_term_equal_to_atom_string(ctx->global, name, ATOM_STR("\xA", "compressed"))) {
            return int_value >= 0 && int_value <= 9;
        }
    }
    return false;
}

static term nif_erlang_term_to_binary(Context *ctx, int argc, term argv[])
{
    term t = argv[0];
    if (argc == 2) {
        term options = argv[1];
        while (term_is_nonempty_list(options)) {
            if (UNLIKELY(!is_valid_term_to_binary_option(ctx, term_get_list_head(options)))) {
                RAISE_ERROR(BADARG_ATOM);
            }
            options = term_get_list_tail(options);
        }
        if (UNLIKELY(!term_is_nil(options))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }
    term ret = external_term_to_binary(ctx, t);
    if (term_is_invalid_term(ret)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    return ret;
}

static term nif_erlang_split_binary(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term bin_term = argv[0];
    term pos_term = argv[1];

    VALIDATE_VALUE(bin_term, term_is_bitstring);
    VALIDATE_VALUE(pos_term, term_is_integer);

    int32_t size = term_binary_size(bin_term);
    avm_int_t pos = term_to_int(pos_term);

    if (UNLIKELY((pos < 0) || (pos > size))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    uint8_t trailing_bits = (uint8_t) (term_bit_size(bin_term) % 8);

    size_t second_part_heap_size = trailing_bits == 0
        ? term_sub_binary_heap_size(bin_term, size - pos)
        : TERM_BOXED_SUB_BINARY_SIZE;
    size_t alloc_heap_size = term_sub_binary_heap_size(bin_term, pos) + second_part_heap_size + TUPLE_SIZE(2);
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, alloc_heap_size, 1, &bin_term, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term sub_binary_a = term_maybe_create_sub_binary(bin_term, 0, pos, &ctx->heap, ctx->global);
    term sub_binary_b;
    if (trailing_bits == 0) {
        sub_binary_b = term_maybe_create_sub_binary(bin_term, pos, size - pos, &ctx->heap, ctx->global);
    } else {
        // only a sub-binary can carry trailing bits
        size_t offset = term_get_sub_binary_offset(bin_term);
        sub_binary_b = term_alloc_sub_binary_bits(bin_term, offset + pos, size - pos, trailing_bits, &ctx->heap);
    }
    term tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple, 0, sub_binary_a);
    term_put_tuple_element(tuple, 1, sub_binary_b);
    return tuple;
}

static term nif_binary_at_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term bin_term = argv[0];
    term pos_term = argv[1];

    VALIDATE_VALUE(bin_term, term_is_binary);
    VALIDATE_VALUE(pos_term, term_is_integer);

    int32_t size = term_binary_size(bin_term);
    avm_int_t pos = term_to_int(pos_term);

    if (UNLIKELY((pos < 0) || (pos >= size))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    return term_from_int11((uint8_t) term_binary_data(bin_term)[pos]);
}

static term nif_binary_copy(Context *ctx, int argc, term argv[])
{
    term bin_term = argv[0];
    VALIDATE_VALUE(bin_term, term_is_binary);

    size_t count = 1;

    if (argc == 2) {
        term count_term = argv[1];
        VALIDATE_VALUE(count_term, term_is_uint64);
        uint64_t count_value = term_to_uint64(count_term);
        if (UNLIKELY(count_value > SIZE_MAX)) {
            RAISE_ERROR(BADARG_ATOM);
        }
        count = count_value;
    }

    size_t size = term_binary_size(bin_term);
    if (size == 0) {
        count = 0;
    } else if (UNLIKELY(count != 0 && count >= SIZE_MAX / 8 / size)) {
        RAISE_ERROR(SYSTEM_LIMIT_ATOM);
    }
    size_t dest_size = size * count;

    size_t alloc_heap_size = term_binary_heap_size(dest_size);
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, alloc_heap_size, 1, &bin_term, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term result = term_create_uninitialized_binary(dest_size, &ctx->heap, ctx->global);
    uint8_t *dest = (uint8_t *) term_binary_data(result);
    const void *src = (const void *) term_binary_data(bin_term);
    for (size_t i = 0; i < count; i++) {
        memcpy((void *) dest, src, size);
        dest += size;
    }
    return result;
}

static term nif_binary_first_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term bin_term = argv[0];

    VALIDATE_VALUE(bin_term, term_is_binary);

    if (UNLIKELY(term_binary_size(bin_term) == 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    return term_from_int11((uint8_t) term_binary_data(bin_term)[0]);
}

static term nif_binary_last_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term bin_term = argv[0];

    VALIDATE_VALUE(bin_term, term_is_binary);

    int size = term_binary_size(bin_term);

    if (UNLIKELY(size == 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    return term_from_int11((uint8_t) term_binary_data(bin_term)[size - 1]);
}

static term nif_binary_part_3(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    term pattern_term = argv[0];
    term pos_term = argv[1];
    term len_term = argv[2];
    VALIDATE_VALUE(pattern_term, term_is_binary);
    VALIDATE_VALUE(pos_term, term_is_integer);
    VALIDATE_VALUE(len_term, term_is_integer);

    avm_int_t pos = term_to_int(pos_term);
    avm_int_t len = term_to_int(len_term);
    BinaryPosLen slice;
    if (UNLIKELY(!term_normalize_binary_pos_len(pattern_term, pos, len, &slice))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    size_t heap_size = term_sub_binary_heap_size(pattern_term, slice.len);
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_size, 1, &pattern_term, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    return term_maybe_create_sub_binary(pattern_term, slice.pos, slice.len, &ctx->heap, ctx->global);
}

typedef struct
{
    const char *data;
    size_t size;
} SplitPattern;

static void init_split_patterns(term pattern_term, SplitPattern *patterns, size_t *shortest_pattern_length)
{
    size_t shortest = SIZE_MAX;

    if (term_is_binary(pattern_term)) {
        patterns[0].data = term_binary_data(pattern_term);
        patterns[0].size = term_binary_size(pattern_term);
        shortest = patterns[0].size;
    } else {
        size_t index = 0;
        term list = pattern_term;
        while (term_is_nonempty_list(list)) {
            term pattern = term_get_list_head(list);
            patterns[index].data = term_binary_data(pattern);
            patterns[index].size = term_binary_size(pattern);
            if (patterns[index].size < shortest) {
                shortest = patterns[index].size;
            }
            list = term_get_list_tail(list);
            index++;
        }
    }

    *shortest_pattern_length = shortest;
}

static const char *find_pattern(const char *binary, size_t binary_size, const SplitPattern *patterns,
    size_t pattern_count, size_t *matched_pattern_index)
{
    const char *best_match = NULL;
    size_t best_match_size = 0;
    size_t best_match_index = 0;

    for (size_t i = 0; i < pattern_count; i++) {
        size_t pattern_size = patterns[i].size;
        if (binary_size < pattern_size) {
            continue;
        }

        const char *candidate = memmem(binary, binary_size, patterns[i].data, pattern_size);
        if (candidate == NULL) {
            continue;
        }

        if (best_match == NULL || candidate < best_match || (candidate == best_match && pattern_size > best_match_size)) {
            best_match = candidate;
            best_match_size = pattern_size;
            best_match_index = i;
        }
    }

    if (best_match != NULL) {
        *matched_pattern_index = best_match_index;
    }

    return best_match;
}

static inline bool term_is_empty_binary(term t)
{
    return term_is_binary(t) && term_binary_size(t) == 0;
}

static term trim_split_result(term list, bool trim, bool trim_all)
{
    if (trim_all) {
        term trimmed_list = term_nil();
        term prev_kept = term_nil();
        bool has_prev_kept = false;

        term cursor = list;
        while (term_is_nonempty_list(cursor)) {
            term head = term_get_list_head(cursor);
            term next = term_get_list_tail(cursor);

            if (!term_is_empty_binary(head)) {
                if (!has_prev_kept) {
                    trimmed_list = cursor;
                } else {
                    term_get_list_ptr(prev_kept)[LIST_TAIL_INDEX] = cursor;
                }
                prev_kept = cursor;
                has_prev_kept = true;
            }

            cursor = next;
        }

        if (has_prev_kept) {
            term_get_list_ptr(prev_kept)[LIST_TAIL_INDEX] = term_nil();
        }

        return trimmed_list;
    }

    if (trim) {
        term last_non_empty = term_nil();
        bool has_last_non_empty = false;

        term cursor = list;
        while (term_is_nonempty_list(cursor)) {
            if (!term_is_empty_binary(term_get_list_head(cursor))) {
                last_non_empty = cursor;
                has_last_non_empty = true;
            }
            cursor = term_get_list_tail(cursor);
        }

        if (!has_last_non_empty) {
            return term_nil();
        }

        term_get_list_ptr(last_non_empty)[LIST_TAIL_INDEX] = term_nil();
    }

    return list;
}

static term nif_binary_split(Context *ctx, int argc, term argv[])
{
    term bin_term = argv[0];
    term pattern_term = argv[1];

    VALIDATE_VALUE(bin_term, term_is_binary);
    VALIDATE_VALUE(pattern_term, is_valid_pattern);

    size_t bin_size = term_binary_size(bin_term);
    BinaryPosLen scope = { .pos = 0, .len = bin_size };
    bool global = false;
    bool trim = false;
    bool trim_all = false;
    if (argc == 3) {
        term options = argv[2];
        if (UNLIKELY(!term_is_list(options))) {
            RAISE_ERROR(BADARG_ATOM);
        }
        // Match BEAM semantics and ignore an improper tail after a valid
        // option prefix, e.g. [global | foo].
        while (term_is_nonempty_list(options)) {
            term head = term_get_list_head(options);
            switch (head) {
                case GLOBAL_ATOM:
                    global = true;
                    break;
                case TRIM_ATOM:
                    trim = true;
                    break;
                case TRIM_ALL_ATOM:
                    trim_all = true;
                    break;
                default: {
                    if (UNLIKELY(!term_is_tuple(head) || term_get_tuple_arity(head) != 2
                            || term_get_tuple_element(head, 0) != SCOPE_ATOM)) {
                        RAISE_ERROR(BADARG_ATOM);
                    }
                    term range = term_get_tuple_element(head, 1);
                    if (UNLIKELY(!term_is_tuple(range) || term_get_tuple_arity(range) != 2)) {
                        RAISE_ERROR(BADARG_ATOM);
                    }
                    term pos = term_get_tuple_element(range, 0);
                    term len = term_get_tuple_element(range, 1);
                    if (UNLIKELY(!term_is_integer(pos) || !term_is_integer(len)
                            || !term_normalize_binary_pos_len(bin_term, term_to_int(pos), term_to_int(len), &scope))) {
                        RAISE_ERROR(BADARG_ATOM);
                    }
                    break;
                }
            }
            options = term_get_list_tail(options);
        }
    }

    size_t pattern_count = 1;
    if (term_is_list(pattern_term)) {
        int proper = 0;
        pattern_count = term_list_length(pattern_term, &proper);
        if (UNLIKELY(!proper)) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    SplitPattern *patterns = malloc(sizeof(SplitPattern) * pattern_count);
    if (IS_NULL_PTR(patterns)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    size_t shortest_pattern_length = 0;
    init_split_patterns(pattern_term, patterns, &shortest_pattern_length);

    const char *bin_data = term_binary_data(bin_term);

    // Count segments first to allocate memory once.
    size_t num_segments = 1;
    const char *temp_bin_data = bin_data + scope.pos;
    size_t temp_bin_size = scope.len;
    size_t segment_start = 0;
    size_t heap_size = 0;
    do {
        size_t matched_pattern_index = 0;
        const char *found = find_pattern(temp_bin_data, temp_bin_size, patterns, pattern_count, &matched_pattern_index);
        if (!found) {
            break;
        }
        num_segments++;
        heap_size += CONS_SIZE + term_sub_binary_heap_size(argv[0], (found - bin_data) - segment_start);
        size_t next_search_offset = (found - temp_bin_data) + patterns[matched_pattern_index].size;
        temp_bin_data += next_search_offset;
        temp_bin_size -= next_search_offset;
        segment_start = temp_bin_data - bin_data;
    } while (global && temp_bin_size >= shortest_pattern_length);

    heap_size += CONS_SIZE + term_sub_binary_heap_size(argv[0], bin_size - segment_start);

    term result_list = term_nil();

    size_t needed_heap_size = num_segments == 1 ? LIST_SIZE(1, 0) : heap_size;
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, needed_heap_size, 2, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        free(patterns);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    if (num_segments == 1) {
        result_list = term_list_prepend(argv[0], result_list, &ctx->heap);
        free(patterns);
        return trim_split_result(result_list, trim, trim_all);
    }

    // Allocate list first
    for (size_t index_segments = 0; index_segments < num_segments; index_segments++) {
        result_list = term_list_prepend(term_nil(), result_list, &ctx->heap);
    }

    // Reset pointers after allocation / possible GC.
    bin_data = term_binary_data(argv[0]);
    init_split_patterns(argv[1], patterns, &shortest_pattern_length);

    term list_cursor = result_list;
    temp_bin_data = bin_data + scope.pos;
    temp_bin_size = scope.len;
    segment_start = 0;
    term *list_ptr = term_get_list_ptr(list_cursor);
    do {
        size_t matched_pattern_index = 0;
        const char *found = find_pattern(temp_bin_data, temp_bin_size, patterns, pattern_count, &matched_pattern_index);

        if (found) {
            term tok = term_maybe_create_sub_binary(argv[0], segment_start, (found - bin_data) - segment_start, &ctx->heap, ctx->global);
            list_ptr[LIST_HEAD_INDEX] = tok;

            list_cursor = list_ptr[LIST_TAIL_INDEX];
            list_ptr = term_get_list_ptr(list_cursor);

            size_t next_search_offset = (found - temp_bin_data) + patterns[matched_pattern_index].size;
            temp_bin_data += next_search_offset;
            temp_bin_size -= next_search_offset;
            segment_start = temp_bin_data - bin_data;
        }

        if (!found || !global) {
            term rest = term_maybe_create_sub_binary(argv[0], segment_start, bin_size - segment_start, &ctx->heap, ctx->global);
            list_ptr[LIST_HEAD_INDEX] = rest;
            break;
        }
    } while (!term_is_nil(list_cursor));

    free(patterns);

    return trim_split_result(result_list, trim, trim_all);
}

static term nif_binary_replace(Context *ctx, int argc, term argv[])
{
    term bin_term = argv[0];
    term pattern = argv[1];
    term replacement = argv[2];
    term options = argc == 4 ? argv[3] : term_nil();

    VALIDATE_VALUE(bin_term, term_is_binary);
    VALIDATE_VALUE(pattern, term_is_binary);
    VALIDATE_VALUE(replacement, term_is_binary);
    VALIDATE_VALUE(options, term_is_list);

    bool global = false;
    while (term_is_nonempty_list(options)) {
        term head = term_get_list_head(options);
        if (LIKELY(head == GLOBAL_ATOM)) {
            global = true;
        } else {
            RAISE_ERROR(BADARG_ATOM);
        }
        options = term_get_list_tail(options);
    }

    VALIDATE_VALUE(options, term_is_nil);

    size_t bin_size = term_binary_size(bin_term);
    size_t pattern_size = term_binary_size(pattern);
    size_t repl_size = term_binary_size(replacement);

    if (UNLIKELY(pattern_size == 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (bin_size < pattern_size) {
        return bin_term;
    }

    const char *bin_data = term_binary_data(bin_term);
    const char *pattern_data = term_binary_data(pattern);
    const char *repl_data = term_binary_data(replacement);

    int pattern_n = 0;
    const char *sub_bin = bin_data;
    size_t sub_bin_size = bin_size;
    while (sub_bin_size >= pattern_size) {
        const char *found_pattern = memmem(sub_bin, sub_bin_size, pattern_data, pattern_size);
        if (found_pattern == NULL) {
            break;
        }
        ++pattern_n;
        if (!global) {
            break;
        }
        size_t found_offset = found_pattern - sub_bin;
        sub_bin_size -= found_offset + pattern_size;
        sub_bin = found_pattern + pattern_size;
    }
    size_t result_size = bin_size + pattern_n * (repl_size - pattern_size);

    size_t size_binary = term_binary_heap_size(result_size);
    term roots[3] = { bin_term, pattern, replacement };
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, size_binary, 3, roots, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    // update pointers after possible GC
    bin_term = roots[0];
    pattern = roots[1];
    replacement = roots[2];
    bin_data = term_binary_data(bin_term);
    pattern_data = term_binary_data(pattern);
    repl_data = term_binary_data(replacement);

    term result_binary = term_create_uninitialized_binary(result_size, &ctx->heap, ctx->global);
    char *result_data = (char *) term_binary_data(result_binary);

    size_t bin_idx = 0;
    size_t result_idx = 0;
    while (bin_idx <= bin_size - pattern_size) {
        bool pattern_found = memcmp(bin_data + bin_idx, pattern_data, pattern_size) == 0;
        if (pattern_found) {
            memcpy(result_data + result_idx, repl_data, repl_size);
            result_idx += repl_size;
            bin_idx += pattern_size;
            if (!global) {
                break;
            }
        } else {
            result_data[result_idx] = bin_data[bin_idx];
            ++result_idx;
            ++bin_idx;
        }
    }

    bool has_leftover = bin_idx < bin_size;
    if (has_leftover) {
        // result_idx is not updated, we don't need it
        memcpy(result_data + result_idx, bin_data + bin_idx, bin_size - bin_idx);
    }

    return result_binary;
}

static bool get_binary_scope_slice(term binary, term options, BinaryPosLen *scope_slice)
{
    size_t size = term_binary_size(binary);
    if (UNLIKELY(!term_normalize_binary_pos_len(binary, 0, (avm_int_t) size, scope_slice))) {
        return false;
    }

    while (term_is_nonempty_list(options)) {
        term head = term_get_list_head(options);
        // BEAM ignores improper lists so we don't check for it
        if (UNLIKELY(!term_is_tuple(head) || term_get_tuple_arity(head) != 2 || term_get_tuple_element(head, 0) != SCOPE_ATOM)) {
            return false;
        }

        term scope_opt = term_get_tuple_element(head, 1);
        if (UNLIKELY(!term_is_tuple(scope_opt) || term_get_tuple_arity(scope_opt) != 2)) {
            return false;
        }

        term pos_term = term_get_tuple_element(scope_opt, 0);
        term len_term = term_get_tuple_element(scope_opt, 1);
        if (UNLIKELY(!term_is_integer(pos_term) || !term_is_integer(len_term))) {
            return false;
        }

        avm_int_t pos = term_to_int(pos_term);
        avm_int_t len = term_to_int(len_term);
        if (UNLIKELY(!term_normalize_binary_pos_len(binary, pos, len, scope_slice))) {
            return false;
        }
        options = term_get_list_tail(options);
    }
    return true;
}

static bool is_valid_pattern(term t)
{
    if (term_is_binary(t)) {
        return term_binary_size(t) > 0;
    }

    if (!term_is_nonempty_list(t)) {
        return false;
    }

    while (term_is_nonempty_list(t)) {
        term pattern_term = term_get_list_head(t);
        if (UNLIKELY(!term_is_binary(pattern_term))) {
            return false;
        }
        if (UNLIKELY(term_binary_size(pattern_term) == 0)) {
            return false;
        }
        t = term_get_list_tail(t);
    }
    bool proper = term_is_nil(t);
    if (UNLIKELY(!proper)) {
        return false;
    }
    return true;
}

static BinaryPosLen find_pattern_in_binary(term binary_term, BinaryPosLen scope_slice, term pattern_term)
{
    const char *binary = term_binary_data(binary_term) + scope_slice.pos;
    size_t size = scope_slice.len;
    const char *pattern = term_binary_data(pattern_term);
    size_t pattern_size = term_binary_size(pattern_term);

    BinaryPosLen pattern_slice = term_nomatch_binary_pos_len();
    const char *sub_binary = memmem(binary, size, pattern, pattern_size);
    if (sub_binary != NULL) {
        pattern_slice.len = pattern_size;
        pattern_slice.pos = (sub_binary - binary) + scope_slice.pos;
    }
    return pattern_slice;
}

static BinaryPosLen select_earlier_slice(BinaryPosLen old_slice, BinaryPosLen new_slice)
{
    if (term_is_nomatch_binary_pos_len(new_slice)) {
        return old_slice;
    }
    if (term_is_nomatch_binary_pos_len(old_slice)) {
        return new_slice;
    }
    if (new_slice.pos < old_slice.pos) {
        return new_slice;
    }
    if (new_slice.pos == old_slice.pos && new_slice.len > old_slice.len) {
        return new_slice;
    }
    return old_slice;
}

static term nif_binary_match(Context *ctx, int argc, term argv[])
{
    term binary_term = argv[0];
    term pattern_or_patterns_term = argv[1];
    term options_term = argc == 3 ? argv[2] : term_nil();

    VALIDATE_VALUE(binary_term, term_is_binary);
    VALIDATE_VALUE(options_term, term_is_list);
    VALIDATE_VALUE(pattern_or_patterns_term, is_valid_pattern);

    BinaryPosLen scope_slice;
    if (UNLIKELY(!get_binary_scope_slice(binary_term, options_term, &scope_slice))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    BinaryPosLen match_slice = term_nomatch_binary_pos_len();
    if (term_is_binary(pattern_or_patterns_term)) {
        term pattern_term = pattern_or_patterns_term;
        match_slice = find_pattern_in_binary(binary_term, scope_slice, pattern_term);
    } else {
        term patterns = pattern_or_patterns_term;
        while (term_is_nonempty_list(patterns)) {
            term pattern_term = term_get_list_head(patterns);
            BinaryPosLen new_match_slice = find_pattern_in_binary(binary_term, scope_slice, pattern_term);
            match_slice = select_earlier_slice(match_slice, new_match_slice);
            patterns = term_get_list_tail(patterns);
        }
    }

    if (term_is_nomatch_binary_pos_len(match_slice)) {
        return NOMATCH_ATOM;
    }

    if (UNLIKELY(memory_ensure_free_opt(ctx, TUPLE_SIZE(2), MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term result_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(result_tuple, 0, term_from_int(match_slice.pos));
    term_put_tuple_element(result_tuple, 1, term_from_int(match_slice.len));
    return result_tuple;
}

static term nif_binary_longest_common_prefix_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term list = argv[0];
    VALIDATE_VALUE(list, term_is_nonempty_list);

    term first_term = term_get_list_head(list);
    VALIDATE_VALUE(first_term, term_is_binary);

    size_t prefix_len = term_binary_size(first_term);
    const uint8_t *first_data = (const uint8_t *) term_binary_data(first_term);

    term rest = term_get_list_tail(list);
    while (term_is_nonempty_list(rest)) {
        term bin_term = term_get_list_head(rest);
        VALIDATE_VALUE(bin_term, term_is_binary);

        size_t bin_size = term_binary_size(bin_term);
        const uint8_t *bin_data = (const uint8_t *) term_binary_data(bin_term);
        size_t max_common = (bin_size < prefix_len) ? bin_size : prefix_len;

        size_t common = 0;
        while (common < max_common && first_data[common] == bin_data[common]) {
            common++;
        }
        prefix_len = common;

        rest = term_get_list_tail(rest);
    }

    VALIDATE_VALUE(rest, term_is_nil);

    return term_from_int(prefix_len);
}

static term nif_erlang_throw(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    RAISE(THROW_ATOM, argv[0]);
}

static term nif_erlang_raise(Context *ctx, int argc, term argv[])
{
    term ex_class = argv[0];
    if (UNLIKELY(ex_class != ERROR_ATOM && ex_class != LOWERCASE_EXIT_ATOM && ex_class != THROW_ATOM)) {
        return BADARG_ATOM;
    }
    if (argc == 2) {
        RAISE(ex_class, argv[1]);
    } else {
#ifndef AVM_CREATE_STACKTRACES
        // catch supplies undefined when stacktrace creation is disabled.
        // Keep that value usable for re-raising without accepting other atoms.
        if (argv[2] == UNDEFINED_ATOM) {
            RAISE_WITH_STACKTRACE(ex_class, argv[1], argv[2]);
        }
#endif
        // Accept the frame forms allowed by OTP, but reject malformed frames
        // and improper stack lists before changing exception state.
        term stack = argv[2];
        size_t stack_len = 0;
        size_t heap_needed = 0;
        size_t depth = ctx->global->backtrace_depth;
        if (depth == 0) {
            depth = 1;
        }
        while (term_is_nonempty_list(stack)) {
            term frame = term_get_list_head(stack);
            if (!term_is_tuple(frame)) {
                return BADARG_ATOM;
            }
            term location = term_nil();
            switch (term_get_tuple_arity(frame)) {
                case 2:
                    if (!term_is_function(term_get_tuple_element(frame, 0))) {
                        return BADARG_ATOM;
                    }
                    if (stack_len < depth) {
                        heap_needed += TUPLE_SIZE(3);
                    }
                    break;
                case 3:
                    if (term_is_function(term_get_tuple_element(frame, 0))) {
                        location = term_get_tuple_element(frame, 2);
                    } else if (!term_is_atom(term_get_tuple_element(frame, 0)) || !term_is_atom(term_get_tuple_element(frame, 1))) {
                        return BADARG_ATOM;
                    } else {
                        if (stack_len < depth) {
                            heap_needed += TUPLE_SIZE(4);
                        }
                    }
                    break;
                case 4:
                    if (!term_is_atom(term_get_tuple_element(frame, 0)) || !term_is_atom(term_get_tuple_element(frame, 1))) {
                        return BADARG_ATOM;
                    }
                    location = term_get_tuple_element(frame, 3);
                    break;
                default:
                    return BADARG_ATOM;
            }
            if (!term_is_list(location)) {
                return BADARG_ATOM;
            }
            stack_len++;
            stack = term_get_list_tail(stack);
        }
        if (!term_is_nil(stack)) {
            return BADARG_ATOM;
        }
        if (heap_needed != 0 || stack_len > depth) {
            if (stack_len > depth) {
                stack_len = depth;
            }
            heap_needed += stack_len * CONS_SIZE;
            if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_needed, argc, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            // Add empty locations to legacy frames, preserving order and the
            // caller's list. Modern frames need no allocation or modification.
            stack = argv[2];
            term normalized_stack = term_nil();
            term *tail = &normalized_stack;
            for (size_t i = 0; i < stack_len; i++) {
                term frame = term_get_list_head(stack);
                int arity = term_get_tuple_arity(frame);
                if (arity == 2 || (arity == 3 && term_is_atom(term_get_tuple_element(frame, 0)))) {
                    term normalized_frame = term_alloc_tuple(arity + 1, &ctx->heap);
                    for (int i = 0; i < arity; i++) {
                        term_put_tuple_element(normalized_frame, i, term_get_tuple_element(frame, i));
                    }
                    term_put_tuple_element(normalized_frame, arity, term_nil());
                    frame = normalized_frame;
                }
                *tail = term_list_prepend(frame, term_nil(), &ctx->heap);
                tail = &term_get_list_ptr(*tail)[LIST_TAIL_INDEX];
                stack = term_get_list_tail(stack);
            }
            argv[2] = normalized_stack;
        }
        RAISE_WITH_STACKTRACE(ex_class, argv[1], argv[2]);
    }
}

static term nif_ets_new(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term name = argv[0];
    term options = argv[1];

    VALIDATE_VALUE(name, term_is_atom);
    VALIDATE_VALUE(options, term_is_list);

    bool is_named = false;
    size_t key_index = 0;
    ets_table_access_t access = EtsTableAccessProtected;
    ets_table_type_t type = EtsTableSet;

    term opts = options;
    while (term_is_nonempty_list(opts)) {
        term opt = term_get_list_head(opts);
        if (term_is_atom(opt)) {
            if (globalcontext_is_term_equal_to_atom_string(ctx->global, opt, ATOM_STR("\xB", "named_table"))) {
                is_named = true;
            } else if (globalcontext_is_term_equal_to_atom_string(ctx->global, opt, ATOM_STR("\x7", "private"))) {
                access = EtsTableAccessPrivate;
            } else if (globalcontext_is_term_equal_to_atom_string(ctx->global, opt, ATOM_STR("\x6", "public"))) {
                access = EtsTableAccessPublic;
            } else if (globalcontext_is_term_equal_to_atom_string(ctx->global, opt, ATOM_STR("\x9", "protected"))) {
                // Default access; does not override explicit private/public in OTP.
            } else if (globalcontext_is_term_equal_to_atom_string(ctx->global, opt, ATOM_STR("\x3", "set"))
                || globalcontext_is_term_equal_to_atom_string(ctx->global, opt, ATOM_STR("\xB", "ordered_set"))) {
                // Default type (ordered_set accepted for compatibility); does not override bag/duplicate_bag in OTP.
            } else if (globalcontext_is_term_equal_to_atom_string(ctx->global, opt, ATOM_STR("\x3", "bag"))) {
                type = EtsTableBag;
            } else if (globalcontext_is_term_equal_to_atom_string(ctx->global, opt, ATOM_STR("\xD", "duplicate_bag"))) {
                type = EtsTableDuplicateBag;
            } else if (globalcontext_is_term_equal_to_atom_string(ctx->global, opt, ATOM_STR("\xA", "compressed"))) {
                // Accepted for OTP compatibility.
            } else {
                RAISE_ERROR(BADARG_ATOM);
            }
        } else if (term_is_tuple(opt) && term_get_tuple_arity(opt) == 2) {
            term key = term_get_tuple_element(opt, 0);
            term val = term_get_tuple_element(opt, 1);
            if (globalcontext_is_term_equal_to_atom_string(ctx->global, key, ATOM_STR("\x6", "keypos"))) {
                if (UNLIKELY(!term_is_pos_int(val))) {
                    RAISE_ERROR(BADARG_ATOM);
                }
                key_index = term_to_int(val) - 1;
            } else if (globalcontext_is_term_equal_to_atom_string(ctx->global, key, ATOM_STR("\x4", "heir"))) {
                if (UNLIKELY(!globalcontext_is_term_equal_to_atom_string(ctx->global, val, ATOM_STR("\x4", "none")))) {
                    RAISE_ERROR(BADARG_ATOM);
                }
            } else if (globalcontext_is_term_equal_to_atom_string(ctx->global, key, ATOM_STR("\x11", "write_concurrency"))) {
                if (UNLIKELY(!atom_is_boolean(val)
                        && !globalcontext_is_term_equal_to_atom_string(ctx->global, val, ATOM_STR("\x4", "auto")))) {
                    RAISE_ERROR(BADARG_ATOM);
                }
            } else if (globalcontext_is_term_equal_to_atom_string(ctx->global, key, ATOM_STR("\x10", "read_concurrency"))
                || globalcontext_is_term_equal_to_atom_string(ctx->global, key, ATOM_STR("\x16", "decentralized_counters"))) {
                if (UNLIKELY(!atom_is_boolean(val))) {
                    RAISE_ERROR(BADARG_ATOM);
                }
            } else {
                RAISE_ERROR(BADARG_ATOM);
            }
        } else if (term_is_tuple(opt) && term_get_tuple_arity(opt) == 3) {
            term key = term_get_tuple_element(opt, 0);
            term pid = term_get_tuple_element(opt, 1);
            if (UNLIKELY(!globalcontext_is_term_equal_to_atom_string(ctx->global, key, ATOM_STR("\x4", "heir"))
                    || !term_is_pid(pid))) {
                RAISE_ERROR(BADARG_ATOM);
            }
        } else {
            RAISE_ERROR(BADARG_ATOM);
        }
        opts = term_get_list_tail(opts);
    }
    if (UNLIKELY(!term_is_nil(opts))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    term table = term_invalid_term();

    ets_result_t result = ets_create_table_maybe_gc(
        name,
        is_named,
        type,
        access,
        key_index,
        &table,
        ctx);

    switch (result) {
        case EtsOk:
            return table;
        case EtsTableNameExists:
            RAISE_ERROR(BADARG_ATOM);
        case EtsAllocationError:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        default:
            UNREACHABLE();
    }
}

static inline bool is_ets_table_id(term t)
{
    return term_is_reference(t) || term_is_atom(t);
}

static term nif_ets_insert(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term name_or_ref = argv[0];
    term entry = argv[1];

    VALIDATE_VALUE(name_or_ref, is_ets_table_id);

    ets_result_t result = ets_insert(name_or_ref, entry, false, ctx);

    switch (result) {
        case EtsOk:
            return TRUE_ATOM;
        case EtsBadAccess:
        case EtsBadEntry:
            RAISE_ERROR(BADARG_ATOM);
        case EtsAllocationError:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        default:
            UNREACHABLE();
    }
}

static term nif_ets_insert_new(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term name_or_ref = argv[0];
    term entry = argv[1];

    VALIDATE_VALUE(name_or_ref, is_ets_table_id);

    ets_result_t result = ets_insert(name_or_ref, entry, true, ctx);

    switch (result) {
        case EtsOk:
            return TRUE_ATOM;
        case EtsKeyExists:
            return FALSE_ATOM;
        case EtsBadAccess:
        case EtsBadEntry:
            RAISE_ERROR(BADARG_ATOM);
        case EtsAllocationError:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        default:
            UNREACHABLE();
    }
}

static term nif_ets_lookup(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term name_or_ref = argv[0];
    term key = argv[1];

    VALIDATE_VALUE(name_or_ref, is_ets_table_id);

    term ret = term_invalid_term();

    ets_result_t result = ets_lookup_maybe_gc(name_or_ref, key, &ret, ctx);

    switch (result) {
        case EtsOk:
            return ret;
        case EtsTupleNotExists:
            return term_nil();
        case EtsBadAccess:
            RAISE_ERROR(BADARG_ATOM);
        case EtsAllocationError:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        default:
            UNREACHABLE();
    }
}

static term nif_ets_update_element(Context *ctx, int argc, term argv[])
{
    term name_or_ref = argv[0];
    term key = argv[1];
    term element_spec = argv[2];

    VALIDATE_VALUE(name_or_ref, is_ets_table_id);

    term default_tuple = term_invalid_term();
    if (argc == 4) {
        default_tuple = argv[3];
        VALIDATE_VALUE(default_tuple, term_is_tuple);
    }

    ets_result_t result = ets_update_element(name_or_ref, key, element_spec, default_tuple, ctx);

    switch (result) {
        case EtsOk:
            return TRUE_ATOM;
        case EtsTupleNotExists:
            return FALSE_ATOM;
        case EtsBadAccess:
        case EtsBadEntry:
            RAISE_ERROR(BADARG_ATOM);
        case EtsAllocationError:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        default:
            UNREACHABLE();
    }
}

static term nif_ets_update_counter(Context *ctx, int argc, term argv[])
{
    term name_or_ref = argv[0];
    term key = argv[1];
    term operation = argv[2];

    VALIDATE_VALUE(name_or_ref, is_ets_table_id);

    term default_tuple = term_invalid_term();
    if (argc == 4) {
        default_tuple = argv[3];
        VALIDATE_VALUE(default_tuple, term_is_tuple);
    }

    term ret = term_invalid_term();

    ets_result_t result = ets_update_counter_maybe_gc(name_or_ref, key, operation, default_tuple, &ret, ctx);

    switch (result) {
        case EtsOk:
            return ret;
        case EtsBadAccess:
        case EtsBadEntry:
        case EtsTupleNotExists:
            RAISE_ERROR(BADARG_ATOM);
        case EtsAllocationError:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        case EtsOverflow:
            RAISE_ERROR(OVERFLOW_ATOM);
        default:
            UNREACHABLE();
    }
}

static term nif_ets_take(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term name_or_ref = argv[0];
    term key = argv[1];

    VALIDATE_VALUE(name_or_ref, is_ets_table_id);

    term ret = term_invalid_term();

    ets_result_t result = ets_take_maybe_gc(name_or_ref, key, &ret, ctx);

    switch (result) {
        case EtsOk:
            return ret;
        case EtsTupleNotExists:
            return term_nil();
        case EtsBadAccess:
            RAISE_ERROR(BADARG_ATOM);
        case EtsAllocationError:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        default:
            UNREACHABLE();
    }
}

static term nif_ets_lookup_element(Context *ctx, int argc, term argv[])
{
    term name_or_ref = argv[0];
    term key = argv[1];
    term pos = argv[2];

    VALIDATE_VALUE(name_or_ref, is_ets_table_id);
    VALIDATE_VALUE(pos, term_is_pos_int);

    size_t index = term_to_int(pos) - 1;

    term default_value = term_invalid_term();
    if (argc == 4) {
        default_value = argv[3];
    }

    term ret = term_invalid_term();

    ets_result_t result = ets_lookup_element_maybe_gc(name_or_ref, key, index, &ret, ctx);

    switch (result) {
        case EtsOk:
            return ret;
        case EtsTupleNotExists:
            if (!term_is_invalid_term(default_value)) {
                return default_value;
            }
            RAISE_ERROR(BADARG_ATOM);
        case EtsBadAccess:
        case EtsBadIndex:
            RAISE_ERROR(BADARG_ATOM);
        case EtsAllocationError:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        default:
            UNREACHABLE();
    }
}

static term nif_ets_member(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term name_or_ref = argv[0];
    term key = argv[1];

    VALIDATE_VALUE(name_or_ref, is_ets_table_id);

    ets_result_t result = ets_member(name_or_ref, key, ctx);

    switch (result) {
        case EtsOk:
            return TRUE_ATOM;
        case EtsTupleNotExists:
            return FALSE_ATOM;
        case EtsBadAccess:
            RAISE_ERROR(BADARG_ATOM);
        case EtsAllocationError:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        default:
            UNREACHABLE();
    }
}

static term nif_ets_delete(Context *ctx, int argc, term argv[])
{
    term name_or_ref = argv[0];

    VALIDATE_VALUE(name_or_ref, is_ets_table_id);

    ets_result_t result;

    if (argc == 1) {
        result = ets_delete_table(name_or_ref, ctx);
    } else {
        result = ets_delete(name_or_ref, argv[1], ctx);
    }

    switch (result) {
        case EtsOk:
            return TRUE_ATOM;
        case EtsBadAccess:
            RAISE_ERROR(BADARG_ATOM);
        case EtsAllocationError:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        default:
            UNREACHABLE();
    }
}

static term nif_ets_delete_object(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term name_or_ref = argv[0];
    term tuple = argv[1];

    VALIDATE_VALUE(name_or_ref, is_ets_table_id);
    VALIDATE_VALUE(tuple, term_is_tuple);

    ets_result_t result = ets_delete_object(name_or_ref, tuple, ctx);

    switch (result) {
        case EtsOk:
            return TRUE_ATOM;
        case EtsBadAccess:
        case EtsBadEntry:
            RAISE_ERROR(BADARG_ATOM);
        case EtsAllocationError:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        default:
            UNREACHABLE();
    }
}

static term nif_erts_debug_flat_size(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);

    unsigned long terms_count;

    terms_count = memory_estimate_usage(argv[0]);

    return term_from_int28(terms_count);
}

static term nif_erts_internal_cmp_term(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term a = argv[0];
    term b = argv[1];

    TermCompareResult result = term_compare(a, b, TermCompareExact, ctx->global);
    if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    switch (result) {
        case TermLessThan:
            return term_from_int11(-1);
        case TermGreaterThan:
            return term_from_int11(1);
        case TermEquals:
            return term_from_int11(0);
        default:
            UNREACHABLE();
    }
}

static term make_list_from_ascii_buf(const uint8_t *buf, size_t len, Context *ctx)
{
    if (UNLIKELY(memory_ensure_free_opt(ctx, len * CONS_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    return interop_bytes_to_list(buf, len, &ctx->heap);
}

static term nif_erlang_pid_to_list(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term t = argv[0];
    VALIDATE_VALUE(t, term_is_pid);

    char buf[PID_AS_CSTRING_LEN];
    int str_len = term_snprint(buf, PID_AS_CSTRING_LEN, t, ctx->global);
    if (UNLIKELY(str_len < 0)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    return make_list_from_ascii_buf((uint8_t *) buf, str_len, ctx);
}

static term nif_erlang_port_to_list(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term t = argv[0];
    VALIDATE_VALUE(t, term_is_port);

    char buf[PORT_AS_CSTRING_LEN];
    int str_len = term_snprint(buf, PORT_AS_CSTRING_LEN, t, ctx->global);
    if (UNLIKELY(str_len < 0)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    return make_list_from_ascii_buf((uint8_t *) buf, str_len, ctx);
}

static term nif_erlang_ref_to_list(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term t = argv[0];
    VALIDATE_VALUE(t, term_is_reference);

    char buf[REF_AS_CSTRING_LEN];
    int str_len = term_snprint(buf, REF_AS_CSTRING_LEN, t, ctx->global);
    if (UNLIKELY(str_len < 0)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    return make_list_from_ascii_buf((uint8_t *) buf, str_len, ctx);
}

static term nif_erlang_fun_to_list(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term t = argv[0];
    VALIDATE_VALUE(t, term_is_function);

    // when using NULL, required buffer size will be returned
    int str_len = term_snprint(NULL, 0, t, ctx->global);
    if (UNLIKELY(str_len < 0)) {
        // TODO: change to internal error or something like that
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    int buf_len = str_len + 1;

    char *buf = malloc(buf_len);
    if (IS_NULL_PTR(buf)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    int ret = term_snprint(buf, buf_len, t, ctx->global);
    if (UNLIKELY(ret < 0)) {
        // TODO: change to internal error or something like that
        free(buf);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    // it looks like unicode is not supported right now for module names but it looks like a
    // compiler limitation rather than a BEAM limitation, so let's assume that one day they might
    // be unicode.
    term list = make_list_from_utf8_buf((uint8_t *) buf, str_len, ctx);

    free(buf);
    return list;
}

static term nif_erlang_function_exported(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term module = argv[0];
    term function = argv[1];
    term arity_term = argv[2];

    VALIDATE_VALUE(module, term_is_atom);
    VALIDATE_VALUE(function, term_is_atom);
    VALIDATE_VALUE(arity_term, term_is_integer);

    atom_index_t module_name_ix = term_to_atom_index(module);
    atom_index_t function_name_ix = term_to_atom_index(function);

    avm_int_t arity = term_to_int(arity_term);

    char mfa[MAX_MFA_NAME_LEN];
    atom_table_write_mfa(ctx->global->atom_table, mfa, sizeof(mfa), module_name_ix, function_name_ix, arity);

    const struct ExportedFunction *bif = bif_registry_get_handler(mfa);
    if (bif) {
        return TRUE_ATOM;
    }

    struct Nif *nif = (struct Nif *) nifs_get(mfa);
    if (nif) {
        return TRUE_ATOM;
    }

    Module *target_module = globalcontext_get_module(ctx->global, module_name_ix);
    if (IS_NULL_PTR(target_module)) {
        return FALSE_ATOM;
    }

    int target_label = module_search_exported_function(target_module, function_name_ix, arity);
    if (target_label == 0) {
        return FALSE_ATOM;
    }

    return TRUE_ATOM;
}

static term nif_erlang_is_builtin(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term module = argv[0];
    term function = argv[1];
    term arity_term = argv[2];

    VALIDATE_VALUE(module, term_is_atom);
    VALIDATE_VALUE(function, term_is_atom);
    VALIDATE_VALUE(arity_term, term_is_integer);

    atom_index_t module_name_ix = term_to_atom_index(module);
    atom_index_t function_name_ix = term_to_atom_index(function);

    avm_int_t arity = term_to_int(arity_term);

    char mfa[MAX_MFA_NAME_LEN];
    atom_table_write_mfa(ctx->global->atom_table, mfa, sizeof(mfa), module_name_ix, function_name_ix, arity);

    // A function is a builtin iff it is implemented natively in AtomVM, i.e.
    // registered as a BIF or a NIF. Unlike function_exported/3, a function
    // exported by a loaded (Erlang) module is not a builtin.
    if (bif_registry_get_handler(mfa) != NULL || nifs_get(mfa) != NULL) {
        return TRUE_ATOM;
    }

    return FALSE_ATOM;
}

static term nif_erlang_garbage_collect(Context *ctx, int argc, term argv[])
{
    if (argc == 0) {
        if (UNLIKELY(memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
    } else {
        // argc == 1
        term t = argv[0];
        VALIDATE_VALUE(t, term_is_local_pid);

        int local_id = term_to_local_process_id(t);
        Context *target = globalcontext_get_process_lock(ctx->global, local_id);

        if (IS_NULL_PTR(target)) {
            return FALSE_ATOM;
        }

        if (target == ctx) {
            globalcontext_get_process_unlock(ctx->global, target);
            if (UNLIKELY(memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
        } else {
            // We cannot garbage collect another message, yet we will return
            // true anyway.
            mailbox_send_empty_body_signal(target, GCSignal);
            globalcontext_get_process_unlock(ctx->global, target);
        }
    }

    return TRUE_ATOM;
}

// TODO: WORKAROUND: this function also implements erlang:error/3, but it ignores Args and Options
// since we don't have required machinery to make use of them
static term nif_erlang_error(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term r = argv[0];

    RAISE_ERROR(r);
}

static term nif_erlang_exit(Context *ctx, int argc, term argv[])
{
    if (argc == 1) {
        term reason = argv[0];
        RAISE(LOWERCASE_EXIT_ATOM, reason);
    } else {
        term target_process = argv[0];
        VALIDATE_VALUE(target_process, term_is_local_pid_or_port);
        term reason = argv[1];
        GlobalContext *glb = ctx->global;
        Context *target = globalcontext_get_process_lock(glb, term_to_local_process_id(target_process));
        bool self_is_signaled = false;
        if (LIKELY(target)) {
            if (reason == KILL_ATOM) {
                mailbox_send_term_signal(target, KillSignal, KILLED_ATOM);
                self_is_signaled = target == ctx;
            } else {
                if (target->trap_exit) {
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(3), 1, &reason, MEMORY_NO_SHRINK) != MEMORY_GC_OK)) {
                        globalcontext_get_process_unlock(glb, target);
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }

                    term info_tuple = term_alloc_tuple(3, &ctx->heap);
                    term_put_tuple_element(info_tuple, 0, EXIT_ATOM);
                    term self_pid;
                    if (ctx->native_handler != NULL) {
                        self_pid = term_port_from_local_process_id(ctx->process_id);
                    } else {
                        self_pid = term_from_local_process_id(ctx->process_id);
                    }
                    term_put_tuple_element(info_tuple, 1, self_pid);
                    term_put_tuple_element(info_tuple, 2, reason);
                    mailbox_send(target, info_tuple);
                } else if (ctx == target) {
                    mailbox_send_term_signal(target, KillSignal, reason);
                    self_is_signaled = target == ctx;
                } else if (reason != NORMAL_ATOM) {
                    mailbox_send_term_signal(target, KillSignal, reason);
                    self_is_signaled = target == ctx;
                } // else there is no effect
            }
            globalcontext_get_process_unlock(glb, target);
        }
        if (self_is_signaled) {
            context_update_flags(ctx, ~NoFlags, Trap);
            return term_invalid_term();
        }
        return TRUE_ATOM;
    }
}

static term nif_erlang_exit_signal_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    term destination = argv[0];
    if (UNLIKELY(!term_is_local_pid_or_port(destination) && !term_is_reference(destination))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    // Plain and inactive references are valid destinations, but deliver nothing.
    if (term_is_reference(destination) && !term_is_process_reference(destination)) {
        return TRUE_ATOM;
    }
    int32_t process_id = term_is_process_reference(destination)
        ? term_process_ref_to_process_id(destination)
        : term_to_local_process_id(destination);
    Context *target = globalcontext_get_process_lock(ctx->global, process_id);
    if (target) {
        term reason = argv[1];
        if (target->native_handler != NULL) {
            // Ports do not trap exits or own aliases.
            if (!term_is_reference(destination) && reason != NORMAL_ATOM) {
                mailbox_send_term_signal(target, KillSignal, reason == KILL_ATOM ? KILLED_ATOM : reason);
            }
        } else {
            BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(2) + TUPLE_SIZE(3), temp_heap)
            term info = term_alloc_tuple(3, &temp_heap);
            term_put_tuple_element(info, 0, EXIT_ATOM);
            term_put_tuple_element(info, 1, term_from_local_process_id(ctx->process_id));
            term_put_tuple_element(info, 2, reason);
            term envelope = term_alloc_tuple(2, &temp_heap);
            term_put_tuple_element(envelope, 0, term_is_reference(destination) ? destination : UNDEFINED_ATOM);
            term_put_tuple_element(envelope, 1, info);
            mailbox_send_term_signal(target, ExitSignal, envelope);
            END_WITH_STACK_HEAP(temp_heap, ctx->global)
        }
        globalcontext_get_process_unlock(ctx->global, target);
    }
    // In particular, do not trap a self-sender as exit/2 does: reception is asynchronous.
    return TRUE_ATOM;
}

static term nif_erlang_make_fun_3(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term module_term = argv[0];
    term function_term = argv[1];
    term arity_term = argv[2];

    VALIDATE_VALUE(module_term, term_is_atom);
    VALIDATE_VALUE(function_term, term_is_atom);
    VALIDATE_VALUE(arity_term, term_is_uint8);

    if (UNLIKELY(memory_ensure_free_opt(ctx, FUNCTION_REFERENCE_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    return term_make_function_reference(module_term, function_term, arity_term, &ctx->heap);
}

static term nif_erlang_fun_info_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    term fun = argv[0];
    term key = argv[1];

    VALIDATE_VALUE(fun, term_is_fun);
    VALIDATE_VALUE(key, term_is_atom);

    term value;
    switch (key) {
        case MODULE_ATOM: {
            term module_name;
            term_get_function_mfa(fun, &module_name, NULL, NULL);
            value = module_name;
            break;
        }
        case NAME_ATOM: {
            term function_name;
            term_get_function_mfa(fun, NULL, &function_name, NULL);
            value = function_name;
            break;
        }

        case ARITY_ATOM: {
            term arity;
            term_get_function_mfa(fun, NULL, NULL, &arity);
            value = arity;
            break;
        }

        case TYPE_ATOM:
            value = term_is_external_fun(fun) ? EXTERNAL_ATOM : LOCAL_ATOM;
            break;

        case ENV_ATOM:
            // TODO: implement env: env is mocked here and always return []
            value = term_nil();
            break;

        default:
            RAISE_ERROR(BADARG_ATOM);
    }

    term roots[2] = { key, value };
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 2, roots, MEMORY_CAN_SHRINK)
            != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    key = roots[0];
    value = roots[1];

    term fun_info_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(fun_info_tuple, 0, key);
    term_put_tuple_element(fun_info_tuple, 1, value);
    return fun_info_tuple;
}

static term nif_erlang_get_0(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);

    term result = term_nil();
    size_t size = 0;
    struct ListHead *dictionary = &ctx->dictionary;
    struct ListHead *item;
    LIST_FOR_EACH (item, dictionary) {
        size++;
    }
    if (UNLIKELY(memory_ensure_free(ctx, LIST_SIZE(size, TUPLE_SIZE(2))) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    LIST_FOR_EACH (item, dictionary) {
        struct DictEntry *dict_entry = GET_LIST_ENTRY(item, struct DictEntry, head);
        term tuple = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(tuple, 0, dict_entry->key);
        term_put_tuple_element(tuple, 1, dict_entry->value);
        result = term_list_prepend(tuple, result, &ctx->heap);
    }

    return result;
}

static term nif_erlang_get_keys(Context *ctx, int argc, term argv[])
{
    size_t size = 0;
    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->dictionary) {
        size++;
    }
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, LIST_SIZE(size, 0), argc, argv,
                     MEMORY_CAN_SHRINK)
            != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term result = term_nil();
    LIST_FOR_EACH (item, &ctx->dictionary) {
        struct DictEntry *entry = GET_LIST_ENTRY(item, struct DictEntry, head);
        if (argc == 1) {
            TermCompareResult comparison = term_compare(entry->value, argv[0], TermCompareExact, ctx->global);
            if (UNLIKELY(comparison == TermCompareMemoryAllocFail)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            if (comparison != TermEquals) {
                continue;
            }
        }
        result = term_list_prepend(entry->key, result, &ctx->heap);
    }
    return result;
}

static term nif_erlang_put_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term old;
    DictionaryFunctionResult result = dictionary_put(&ctx->dictionary, argv[0], argv[1], &old, ctx->global);
    if (UNLIKELY(result != DictionaryOk)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    return old;
}

static term nif_erlang_erase_0(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term result = nif_erlang_get_0(ctx, argc, argv);
    if (LIKELY(!term_is_invalid_term(result))) {
        dictionary_destroy(&ctx->dictionary);
        list_init(&ctx->dictionary);
    }

    return result;
}

static term nif_erlang_erase_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term old;
    DictionaryFunctionResult result = dictionary_erase(&ctx->dictionary, argv[0], &old, ctx->global);
    if (UNLIKELY(result != DictionaryOk)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    return old;
}

static term nif_erlang_memory(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term type = argv[0];
    VALIDATE_VALUE(type, term_is_atom);

    if (type == BINARY_ATOM) {
        size_t size = refc_binary_total_size(ctx);
        size_t term_size = term_boxed_integer_size(size);
        if (UNLIKELY(memory_ensure_free_opt(ctx, term_size, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return term_make_maybe_boxed_int64(size, &ctx->heap);
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }
}

static term nif_erlang_monitor(Context *ctx, int argc, term argv[])
{
    term object_type = argv[0];
    term target_proc = argv[1];
    term options = argc == 3 ? argv[2] : term_nil();
    term target_pid;
    size_t target_proc_size = 0;
    bool is_alias;
    context_monitor_alias_type_t alias_type;

    if (object_type != PROCESS_ATOM && object_type != PORT_ATOM) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (UNLIKELY(term_is_invalid_term(parse_monitor_opts(ctx, options, &is_alias, &alias_type)))) {
        return term_invalid_term();
    }
    if (term_is_atom(target_proc)) {
        target_pid = globalcontext_get_registered_process(ctx->global, term_to_atom_index(target_proc));
        target_proc_size = TUPLE_SIZE(2);
    } else {
        target_pid = target_proc;
    }

    // Direct targets must have the requested type even when self or already dead.
    // A registered name belonging to the other type instead reports noproc.
    if ((object_type == PROCESS_ATOM && !term_is_local_pid(target_pid)) || (object_type == PORT_ATOM && !term_is_local_port(target_pid))) {
        if (!term_is_atom(target_proc)) {
            RAISE_ERROR(BADARG_ATOM);
        }
        target_pid = UNDEFINED_ATOM;
    }

    Context *target;
    // Some compilers cannot tell that local_process_id is always set before it is used below
    int32_t local_process_id = INVALID_PROCESS_ID;
    if (UNLIKELY(target_pid == UNDEFINED_ATOM)) {
        target = NULL;
    } else {
        local_process_id = term_to_local_process_id(target_pid);
        // Monitoring self installs nothing, like OTP: no monitor and (with {alias, _}) no alias, so
        // sends to the returned ref are dropped and unalias/1, demonitor(Ref, [info]) return false.
        if (UNLIKELY(local_process_id == ctx->process_id)) {
            if (UNLIKELY(memory_ensure_free_opt(ctx, TERM_BOXED_REFERENCE_SHORT_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            uint64_t ref_ticks = globalcontext_get_ref_ticks(ctx->global);
            return term_from_ref_ticks(ref_ticks, &ctx->heap);
        }

        target = globalcontext_get_process_lock(ctx->global, local_process_id);
    }

    int ref_size = is_alias ? TERM_BOXED_REFERENCE_PROCESS_SIZE : TERM_BOXED_REFERENCE_SHORT_SIZE;

    if (IS_NULL_PTR(target)) {
        int res_size = ref_size + TUPLE_SIZE(5) + target_proc_size;
        RefData ref_data = { .ref_ticks = globalcontext_get_ref_ticks(ctx->global), .process_id = is_alias ? ctx->process_id : INVALID_PROCESS_ID };
        // The monitor is immediately removed by the noproc DOWN, so only an explicit_unalias alias
        // stays active (demonitor / reply_demonitor would be deactivated right away, as at a DOWN).
        struct Monitor *alias_monitor = NULL;
        if (is_alias && alias_type == ContextMonitorAliasExplicitUnalias) {
            alias_monitor = monitor_alias_new(ref_data.ref_ticks, alias_type);
            if (IS_NULL_PTR(alias_monitor)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
        }
        if (UNLIKELY(memory_ensure_free_opt(ctx, res_size, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            monitor_destroy(alias_monitor);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        if (alias_monitor != NULL) {
            context_add_monitor(ctx, alias_monitor, false);
        }
        term ref = term_from_ref_data(&ref_data, &ctx->heap);
        term down_message_tuple = term_alloc_tuple(5, &ctx->heap);
        term_put_tuple_element(down_message_tuple, 0, DOWN_ATOM);
        term_put_tuple_element(down_message_tuple, 1, ref);
        term_put_tuple_element(down_message_tuple, 2, object_type);
        if (term_is_atom(target_proc)) {
            term target_proc_tuple = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(target_proc_tuple, 0, target_proc);
            term_put_tuple_element(target_proc_tuple, 1, ctx->global->node_name);
            term_put_tuple_element(down_message_tuple, 3, target_proc_tuple);
        } else {
            term_put_tuple_element(down_message_tuple, 3, target_proc);
        }
        term_put_tuple_element(down_message_tuple, 4, NOPROC_ATOM);
        mailbox_send(ctx, down_message_tuple);
        return ref;
    }

    RefData ref_data;
    struct Monitor *alias_monitor = NULL;
    if (is_alias) {
        ref_data = (RefData){ .ref_ticks = globalcontext_get_ref_ticks(ctx->global), .process_id = ctx->process_id };
        alias_monitor = monitor_alias_new(ref_data.ref_ticks, alias_type);
        if (IS_NULL_PTR(alias_monitor)) {
            globalcontext_get_process_unlock(ctx->global, target);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
    } else {
        ref_data = (RefData){ .ref_ticks = globalcontext_get_ref_ticks(ctx->global), .process_id = INVALID_PROCESS_ID };
    }
    struct Monitor *self_monitor;
    if (term_is_atom(target_proc)) {
        self_monitor = monitor_registeredname_monitor_new(local_process_id, target_proc, ref_data.ref_ticks);
    } else {
        self_monitor = monitor_new(target_pid, ref_data.ref_ticks, CONTEXT_MONITOR_MONITORING_LOCAL);
    }
    if (IS_NULL_PTR(self_monitor)) {
        globalcontext_get_process_unlock(ctx->global, target);
        monitor_destroy(alias_monitor);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term monitoring_pid = term_from_local_process_id(ctx->process_id);
    struct Monitor *other_monitor = monitor_new(monitoring_pid, ref_data.ref_ticks,
        is_alias ? CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS : CONTEXT_MONITOR_MONITORED_LOCAL);
    if (IS_NULL_PTR(other_monitor)) {
        monitor_destroy(alias_monitor);
        monitor_destroy(self_monitor);
        globalcontext_get_process_unlock(ctx->global, target);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    // Reserve the result reference *before* publishing any monitor/alias state, so an OOM here
    // cannot leave the target with a queued MonitorSignal while the caller gets an exception and
    // never receives the reference. GC here is safe: the monitor structs hold only immediates.
    if (UNLIKELY(memory_ensure_free_opt(ctx, ref_size, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        monitor_destroy(alias_monitor);
        monitor_destroy(self_monitor);
        monitor_destroy(other_monitor);
        globalcontext_get_process_unlock(ctx->global, target);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    mailbox_send_monitor_signal(target, MonitorSignal, other_monitor);
    globalcontext_get_process_unlock(ctx->global, target);

    context_add_monitor(ctx, self_monitor, false);
    if (is_alias) {
        context_add_monitor(ctx, alias_monitor, false);
    }

    return term_from_ref_data(&ref_data, &ctx->heap);
}

static term nif_erlang_demonitor(Context *ctx, int argc, term argv[])
{
    term ref = argv[0];
    bool flush = false;
    bool info = false;

    if (argc == 2) {
        term options = argv[1];
        while (term_is_nonempty_list(options)) {
            term option = term_get_list_head(options);
            if (option == FLUSH_ATOM) {
                flush = true;
            } else if (option == INFO_ATOM) {
                info = true;
            } else {
                RAISE_ERROR(BADARG_ATOM);
            }
            options = term_get_list_tail(options);
        }
        VALIDATE_VALUE(options, term_is_nil);
    }

    VALIDATE_VALUE(ref, term_is_local_reference);
    uint64_t ref_ticks = term_to_ref_ticks(ref);

    bool is_monitoring;
    term monitor_pid = context_get_monitor_pid(ctx, ref_ticks, &is_monitoring);
    bool result;
    // An incoming monitor is not ours to remove, but flush still applies to our mailbox.
    if (UNLIKELY(term_is_invalid_term(monitor_pid) || !is_monitoring)) {
        result = false;
    } else {
        context_demonitor(ctx, ref_ticks);
        int local_process_id = term_to_local_process_id(monitor_pid);
        Context *target = globalcontext_get_process_lock(ctx->global, local_process_id);
        if (target) {
            mailbox_send_ref_signal(target, DemonitorSignal, ref_ticks);
            globalcontext_get_process_unlock(ctx->global, target);
        }
        result = true;
    }
    if (flush && !result) {
        mailbox_send_ref_signal(ctx, info ? FlushInfoMonitorSignal : FlushMonitorSignal, ref_ticks);
        context_update_flags(ctx, ~NoFlags, Trap);
        return term_invalid_term();
    }

    return !info || result ? TRUE_ATOM : FALSE_ATOM;
}

static term nif_erlang_link(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term target_pid = argv[0];

    if (target_pid == term_from_local_process_id(ctx->process_id)) {
        return TRUE_ATOM;
    }

    if (term_is_local_pid_or_port(target_pid)) {
        int local_process_id = term_to_local_process_id(target_pid);
        Context *target = globalcontext_get_process_lock(ctx->global, local_process_id);
        if (IS_NULL_PTR(target)) {
            if (ctx->trap_exit) {
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(3), 1, &target_pid, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                term message = term_alloc_tuple(3, &ctx->heap);
                term_put_tuple_element(message, 0, EXIT_ATOM);
                term_put_tuple_element(message, 1, target_pid);
                term_put_tuple_element(message, 2, NOPROC_ATOM);
                mailbox_send(ctx, message);
                return TRUE_ATOM;
            }
            RAISE_ERROR(NOPROC_ATOM);
        }

        struct Monitor *self_link = monitor_link_new(target_pid);
        if (IS_NULL_PTR(self_link)) {
            globalcontext_get_process_unlock(ctx->global, target);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        term self_pid = term_from_local_process_id(ctx->process_id);
        struct Monitor *other_link = monitor_link_new(self_pid);
        if (IS_NULL_PTR(other_link)) {
            globalcontext_get_process_unlock(ctx->global, target);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        if (UNLIKELY(!context_add_monitor(ctx, self_link, true))) {
            globalcontext_get_process_unlock(ctx->global, target);
            monitor_destroy(other_link);
            return TRUE_ATOM;
        }

        mailbox_send_monitor_signal(target, MonitorSignal, other_link);
        globalcontext_get_process_unlock(ctx->global, target);

        return TRUE_ATOM;
    } else if (term_is_external_pid(target_pid)) {
        struct Monitor *self_link = monitor_link_new(target_pid);
        if (IS_NULL_PTR(self_link)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        if (UNLIKELY(!context_add_monitor(ctx, self_link, false))) {
            return TRUE_ATOM;
        }

        term self_pid = term_from_local_process_id(ctx->process_id);
        return dist_send_link(self_pid, target_pid, ctx);
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }
}

static term nif_erlang_unlink(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term target_pid = argv[0];

    if (term_is_local_pid_or_port(target_pid)) {
        uint64_t unlink_id;
        if (UNLIKELY(!context_set_unlink_id(ctx, target_pid, &unlink_id))) {
            return TRUE_ATOM;
        }

        int local_process_id = term_to_local_process_id(target_pid);
        Context *target = globalcontext_get_process_lock(ctx->global, local_process_id);
        if (IS_NULL_PTR(target)) {
            // A dead peer may already have queued a linked exit.
            context_unlink_ack(ctx, target_pid, unlink_id);
            return TRUE_ATOM;
        }

        term self_pid = term_from_local_process_id(ctx->process_id);
        mailbox_send_immediate_ref_signal(target, UnlinkIDSignal, self_pid, unlink_id);
        globalcontext_get_process_unlock(ctx->global, target);
    } else if (term_is_external_pid(target_pid)) {
        uint64_t unlink_id;
        if (UNLIKELY(!context_set_unlink_id(ctx, target_pid, &unlink_id))) {
            return TRUE_ATOM;
        }
        term self_pid = term_from_local_process_id(ctx->process_id);
        dist_send_unlink_id(unlink_id, self_pid, target_pid, ctx);
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }

    return TRUE_ATOM;
}

static term nif_erlang_group_leader(Context *ctx, int argc, term argv[])
{
    if (argc == 0) {
        // Hack: group leader is not mandatory in AtomVM, so self is returned when it is not set.
        // self PID is recognized from libraries as "no group leader set".
        if (ctx->group_leader == term_from_local_process_id(INVALID_PROCESS_ID)) {
            return term_from_local_process_id(ctx->process_id);
        } else {
            return ctx->group_leader;
        }

    } else {
        term leader = argv[0];
        term pid = argv[1];
        VALIDATE_VALUE(pid, term_is_local_pid);
        VALIDATE_VALUE(leader, term_is_pid);

        int local_process_id = term_to_local_process_id(pid);
        if (ctx->process_id == local_process_id) {
            // use a synchronous approach when updating group leader for this process
            if (term_is_local_pid(leader)) {
                ctx->group_leader = leader;
            } else {
                size_t leader_term_size = memory_estimate_usage(leader);
                if (UNLIKELY(memory_ensure_free_with_roots(
                                 ctx, leader_term_size, 1, &leader, MEMORY_CAN_SHRINK)
                        != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                ctx->group_leader = memory_copy_term_tree(&ctx->heap, leader);
            }
        } else {
            Context *target = globalcontext_get_process_lock(ctx->global, local_process_id);
            if (IS_NULL_PTR(target)) {
                RAISE_ERROR(BADARG_ATOM);
            }

            // always use signals when changing group leader of another context
            // this will avoid any heap access during GC and in general avoids a number
            // of annoying situations
            // this will be async
            mailbox_send_term_signal(target, SetGroupLeaderSignal, leader);

            globalcontext_get_process_unlock(ctx->global, target);
        }
        return TRUE_ATOM;
    }
}

static term nif_erlang_get_module_info(Context *ctx, int argc, term argv[])
{
    VALIDATE_VALUE(argv[0], term_is_atom);
    if (argc == 2) {
        VALIDATE_VALUE(argv[1], term_is_atom);
    }
    term module = argv[0];
    Module *target_module = globalcontext_get_module(ctx->global, term_to_atom_index(module));
    if (IS_NULL_PTR(target_module)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (argc == 2) {
        term key = argv[1];
        if (key == MODULE_ATOM) {
            return argv[0];
        }
        if (key == ATTRIBUTES_ATOM || key == COMPILE_ATOM) {
            return term_nil();
        }
        if (key != EXPORTS_ATOM) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }
    size_t info_size = module_get_exported_functions_list_size(target_module);
    if (argc == 1) {
        info_size += 4 * (TUPLE_SIZE(2) + CONS_SIZE);
    }
    if (UNLIKELY(memory_ensure_free(ctx, info_size) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term exports = module_get_exported_functions(target_module, &ctx->heap);
    if (argc == 2) {
        return exports;
    }
    term result = term_nil();

    term compile_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(compile_tuple, 0, COMPILE_ATOM);
    term_put_tuple_element(compile_tuple, 1, term_nil());
    result = term_list_prepend(compile_tuple, result, &ctx->heap);

    term attributes_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(attributes_tuple, 0, ATTRIBUTES_ATOM);
    term_put_tuple_element(attributes_tuple, 1, term_nil());
    result = term_list_prepend(attributes_tuple, result, &ctx->heap);

    term exports_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(exports_tuple, 0, EXPORTS_ATOM);
    term_put_tuple_element(exports_tuple, 1, exports);
    result = term_list_prepend(exports_tuple, result, &ctx->heap);

    term module_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(module_tuple, 0, MODULE_ATOM);
    term_put_tuple_element(module_tuple, 1, module);
    result = term_list_prepend(module_tuple, result, &ctx->heap);

    return result;
}

static term nif_erlang_setnode_2(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_atom);
    VALIDATE_VALUE(argv[1], term_is_any_integer);

    avm_int64_t creation = term_maybe_unbox_int64(argv[1]);
    if (UNLIKELY(creation < 0 || creation > ((avm_int64_t) 1) << 32)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    term netkernel_pid = globalcontext_get_registered_process(ctx->global, NET_KERNEL_ATOM_INDEX);
    if (UNLIKELY(netkernel_pid == UNDEFINED_ATOM)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int32_t netkernel_local_process_id = term_to_local_process_id(netkernel_pid);
    Context *net_kernel = globalcontext_get_process_lock(ctx->global, netkernel_local_process_id);
    if (IS_NULL_PTR(net_kernel)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    // Take advantage of the lock on net_kernel process
    if (UNLIKELY(ctx->global->node_name != NONODE_AT_NOHOST_ATOM)) {
        globalcontext_get_process_unlock(ctx->global, net_kernel);
        RAISE_ERROR(BADARG_ATOM);
    }
    ctx->global->node_name = argv[0];
    ctx->global->creation = (uint32_t) creation;

    context_update_flags(net_kernel, ~NoFlags, Distribution);
    globalcontext_get_process_unlock(ctx->global, net_kernel);

    return TRUE_ATOM;
}

struct RefcBinaryAVMPack
{
    struct AVMPackData base;
    struct RefcBinary *refc;
};

static void refc_binary_avm_pack_destructor(struct AVMPackData *obj, GlobalContext *global);

static const struct AVMPackInfo refc_binary_avm_pack_info = {
    .destructor = refc_binary_avm_pack_destructor
};

static void refc_binary_avm_pack_destructor(struct AVMPackData *obj, GlobalContext *global)
{
    struct RefcBinaryAVMPack *refc_bin_avm = CONTAINER_OF(obj, struct RefcBinaryAVMPack, base);
    refc_binary_decrement_refcount(refc_bin_avm->refc, global);
    free(obj);
}

// AtomVM extension
static term nif_atomvm_add_avm_pack_binary(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term binary = argv[0];
    if (!term_is_binary(binary)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    term opts = argv[1];
    if (!term_is_list(argv[1])) {
        RAISE_ERROR(BADARG_ATOM);
    }

    size_t bin_size = term_binary_size(binary);

    if (UNLIKELY(!avmpack_is_complete(term_binary_data(binary), bin_size))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    term name = interop_kv_get_value_default(opts, ATOM_STR("\x4", "name"), UNDEFINED_ATOM, ctx->global);
    if (!term_is_atom(name)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    struct AVMPackData *avmpack_data = NULL;
    if (term_is_refc_binary(binary)) {
        if (!term_refc_binary_is_const(binary)) {
            struct RefcBinaryAVMPack *refc_bin_avm = malloc(sizeof(struct RefcBinaryAVMPack));
            if (IS_NULL_PTR(refc_bin_avm)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            avmpack_data_init(&refc_bin_avm->base, &refc_binary_avm_pack_info, bin_size);
            refc_bin_avm->base.data = (const uint8_t *) term_binary_data(binary);
            struct RefcBinary *refc_bin = (struct RefcBinary *) term_refc_binary_ptr(binary);
            refc_binary_increment_refcount(refc_bin);
            refc_bin_avm->refc = refc_bin;

            avmpack_data = &refc_bin_avm->base;

        } else {
            struct ConstAVMPack *const_avm = malloc(sizeof(struct ConstAVMPack));
            if (IS_NULL_PTR(const_avm)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            avmpack_data_init(&const_avm->base, &const_avm_pack_info, bin_size);
            const_avm->base.data = (const uint8_t *) term_binary_data(binary);

            avmpack_data = &const_avm->base;
        }

    } else {
        uint8_t *allocated_data = malloc(bin_size);
        if (IS_NULL_PTR(allocated_data)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        memcpy(allocated_data, term_binary_data(binary), bin_size);

        struct InMemoryAVMPack *in_memory_avm = malloc(sizeof(struct InMemoryAVMPack));
        if (IS_NULL_PTR(in_memory_avm)) {
            free(allocated_data);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        avmpack_data_init(&in_memory_avm->base, &in_memory_avm_pack_info, bin_size);
        in_memory_avm->base.data = (const uint8_t *) allocated_data;

        avmpack_data = &in_memory_avm->base;
    }

    if (name != UNDEFINED_ATOM) {
        avmpack_data->name_atom_id = term_to_atom_index(name);
    }

    synclist_append(&ctx->global->avmpack_data, &avmpack_data->avmpack_head);

    return OK_ATOM;
}

static term open_avm_error_tuple(Context *ctx, enum OpenAVMResult result)
{
    term reason = UNDEFINED_ATOM;
    switch (result) {
        case AVM_OPEN_FAILED_ALLOC:
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            break;
        case AVM_OPEN_INVALID:
            reason = INVALID_AVM_ATOM;
            break;
        case AVM_OPEN_CANNOT_OPEN:
            reason = globalcontext_make_atom(ctx->global, ATOM_STR("\xB", "cannot_open"));
            break;
        case AVM_OPEN_CANNOT_READ:
            reason = globalcontext_make_atom(ctx->global, ATOM_STR("\xB", "cannot_read"));
            break;
        case AVM_OPEN_NOT_SUPPORTED:
            reason = globalcontext_make_atom(ctx->global, ATOM_STR("\xD", "not_supported"));
            break;
        case AVM_OPEN_OK:
            UNREACHABLE();
    }
    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term error_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(error_tuple, 0, ERROR_ATOM);
    term_put_tuple_element(error_tuple, 1, reason);

    return error_tuple;
}

// AtomVM extension
static term nif_atomvm_add_avm_pack_file(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term abs_term = argv[0];

    term opts = argv[1];
    if (!term_is_list(argv[1])) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int ok;
    char *abs = interop_list_to_string(abs_term, &ok);
    if (UNLIKELY(!ok)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    struct AVMPackData *avmpack_data;
    enum OpenAVMResult result = sys_open_avm_from_file(ctx->global, abs, &avmpack_data);
    if (UNLIKELY(result != AVM_OPEN_OK)) {
        free(abs);
        return open_avm_error_tuple(ctx, result);
    }

    term name = interop_kv_get_value_default(opts, ATOM_STR("\x4", "name"), UNDEFINED_ATOM, ctx->global);
    if (!term_is_atom(name)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (name != UNDEFINED_ATOM) {
        avmpack_data->name_atom_id = term_to_atom_index(name);
    }
    synclist_prepend(&ctx->global->avmpack_data, &avmpack_data->avmpack_head);

    return OK_ATOM;
}

static term nif_atomvm_close_avm_pack(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term name = argv[0];
    if (UNLIKELY(!term_is_atom(name))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int name_atom_id = term_to_atom_index(name);

    struct ListHead *open_avm_packs = synclist_wrlock(&ctx->global->avmpack_data);
    struct ListHead *item;
    struct ListHead *tmp;
    bool found = false;
    MUTABLE_LIST_FOR_EACH (item, tmp, open_avm_packs) {
        struct AVMPackData *avmpack_data = GET_LIST_ENTRY(item, struct AVMPackData, avmpack_head);
        if (avmpack_data->name_atom_id == name_atom_id) {
            if (UNLIKELY(avmpack_data->in_use)) {
                return ERROR_ATOM;
            }
            found = true;
            list_remove(&avmpack_data->avmpack_head);
            avmpack_data_destroy(avmpack_data, ctx->global);
        }
    }
    synclist_unlock(&ctx->global->avmpack_data);

    if (UNLIKELY(!found)) {
        return ERROR_ATOM;
    }

    return OK_ATOM;
}

// AtomVM extension
static term nif_atomvm_get_start_beam(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term name = argv[0];
    if (UNLIKELY(!term_is_atom(name))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int name_atom_id = term_to_atom_index(name);

    struct ListHead *open_avm_packs = synclist_wrlock(&ctx->global->avmpack_data);
    struct ListHead *item;
    LIST_FOR_EACH (item, open_avm_packs) {
        struct AVMPackData *avmpack_data = GET_LIST_ENTRY(item, struct AVMPackData, avmpack_head);
        if (avmpack_data->name_atom_id == name_atom_id) {
            uint32_t size;
            const void *beam;
            const char *module_name;
            if (!avmpack_find_section_by_flag(avmpack_data->data, avmpack_data->size,
                    BEAM_START_FLAG, BEAM_START_FLAG, &beam, &size, &module_name)) {
                synclist_unlock(&ctx->global->avmpack_data);
                if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                term no_start = globalcontext_make_atom(ctx->global, ATOM_STR("\xD", "no_start_beam"));
                term result = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(result, 0, ERROR_ATOM);
                term_put_tuple_element(result, 1, no_start);
                return result;
            }

            int module_name_len = strlen(module_name);
            int needed = TUPLE_SIZE(2) + term_binary_heap_size(module_name_len);
            if (UNLIKELY(memory_ensure_free(ctx, needed) != MEMORY_GC_OK)) {
                synclist_unlock(&ctx->global->avmpack_data);
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            term start_bin = term_from_literal_binary(module_name, module_name_len, &ctx->heap, ctx->global);
            term result = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(result, 0, OK_ATOM);
            term_put_tuple_element(result, 1, start_bin);
            synclist_unlock(&ctx->global->avmpack_data);
            return result;
        }
    }
    synclist_unlock(&ctx->global->avmpack_data);

    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term not_found = globalcontext_make_atom(ctx->global, ATOM_STR("\x12", "avm_pack_not_found"));
    term result = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(result, 0, ERROR_ATOM);
    term_put_tuple_element(result, 1, not_found);
    return result;
}

// AtomVM extension
static term nif_atomvm_read_priv(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term app_term = argv[0];
    term path_term = argv[1];
    VALIDATE_VALUE(app_term, term_is_atom);

    GlobalContext *glb = ctx->global;

    if (UNLIKELY(synclist_is_empty(&glb->avmpack_data))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    atom_index_t atom_index = term_to_atom_index(app_term);
    size_t app_len;
    const uint8_t *app_data = atom_table_get_atom_string(glb->atom_table, atom_index, &app_len);

    int ok;
    char *path = interop_term_to_string(path_term, &ok);
    if (UNLIKELY(!ok)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (UNLIKELY(!path)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    int complete_path_len = app_len + strlen("/priv/") + strlen(path) + 1;
    char *complete_path = malloc(complete_path_len);
    snprintf(complete_path, complete_path_len, "%.*s/priv/%s", (int) app_len, app_data, path);
    free(path);

    const void *bin_data;
    uint32_t size;
    struct ListHead *item;
    term result = UNDEFINED_ATOM;
    bool invalid_pack = false;
    struct ListHead *avmpack_data = synclist_rdlock(&glb->avmpack_data);
    LIST_FOR_EACH (item, avmpack_data) {
        struct AVMPackData *avmpack_data = GET_LIST_ENTRY(item, struct AVMPackData, avmpack_head);
        bool prev_in_use = avmpack_data->in_use;
        avmpack_data->in_use = true;
        if (avmpack_find_section_by_name(
                avmpack_data->data, avmpack_data->size, complete_path, &bin_data, &size)) {
            // A normal file is <<Size:32, Data>>
            if (UNLIKELY(size < sizeof(uint32_t))) {
                avmpack_data->in_use = prev_in_use;
                invalid_pack = true;
                break;
            }
            uint32_t file_size = READ_32_UNALIGNED(bin_data);
            if (UNLIKELY(file_size > size - sizeof(uint32_t))) {
                avmpack_data->in_use = prev_in_use;
                invalid_pack = true;
                break;
            }
            free(complete_path);
            complete_path = NULL;
            if (UNLIKELY(memory_ensure_free_opt(ctx, TERM_BOXED_REFC_BINARY_SIZE, MEMORY_CAN_SHRINK)
                    != MEMORY_GC_OK)) {
                avmpack_data->in_use = prev_in_use;
                synclist_unlock(&glb->avmpack_data);
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            result = term_from_const_binary(
                (const uint8_t *) bin_data + sizeof(uint32_t), file_size, &ctx->heap, ctx->global);
            break;
        }
        avmpack_data->in_use = prev_in_use;
    }
    synclist_unlock(&glb->avmpack_data);

    free(complete_path);

    if (UNLIKELY(invalid_pack)) {
        RAISE_ERROR(INVALID_AVM_ATOM);
    }

    return result;
}

// AtomVM extension, equivalent to erts_internal:get_creation/0
static term nif_atomvm_get_creation(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);

    if (UNLIKELY(memory_ensure_free_opt(ctx, term_boxed_integer_size(ctx->global->creation), MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    return term_make_maybe_boxed_int64(ctx->global->creation, &ctx->heap);
}

static term console_print_to(FILE *stream, Context *ctx, term argv[])
{
    term t = argv[0];
    if (term_is_binary(t)) {
        const char *data = term_binary_data(t);
        size_t n = term_binary_size(t);
        fwrite(data, 1, n, stream);
        fflush(stream);
    } else {
        size_t size;
        switch (interop_iolist_size(t, &size)) {
            case InteropOk:
                break;
            case InteropMemoryAllocFail:
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            case InteropBadArg:
                RAISE_ERROR(BADARG_ATOM);
        }
        if (size == 0) {
            fflush(stream);
            return OK_ATOM;
        }
        char *buf = malloc(size);
        if (IS_NULL_PTR(buf)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        switch (interop_write_iolist(t, buf)) {
            case InteropOk:
                break;
            case InteropMemoryAllocFail:
                free(buf);
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            case InteropBadArg:
                free(buf);
                RAISE_ERROR(BADARG_ATOM);
        }
        fwrite(buf, 1, size, stream);
        fflush(stream);
        free(buf);
    }
    return OK_ATOM;
}

static term nif_console_print(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    return console_print_to(stdout, ctx, argv);
}

static term nif_console_print_err(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    return console_print_to(stderr, ctx, argv);
}

// clang-format off
static const char b64_table[64] = {'A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'I', 'J',
                                   'K', 'L', 'M', 'N', 'O', 'P', 'Q', 'R', 'S', 'T',
                                   'U', 'V', 'W', 'X', 'Y', 'Z', 'a', 'b', 'c', 'd',
                                   'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n',
                                   'o', 'p', 'q', 'r', 's', 't', 'u', 'v', 'w', 'x',
                                   'y', 'z', '0', '1', '2', '3', '4', '5', '6', '7',
                                   '8', '9', '+', '/'};

static const char b64_table_urlsafe[64] = {'A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'I', 'J',
                                           'K', 'L', 'M', 'N', 'O', 'P', 'Q', 'R', 'S', 'T',
                                           'U', 'V', 'W', 'X', 'Y', 'Z', 'a', 'b', 'c', 'd',
                                           'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n',
                                           'o', 'p', 'q', 'r', 's', 't', 'u', 'v', 'w', 'x',
                                           'y', 'z', '0', '1', '2', '3', '4', '5', '6', '7',
                                           '8', '9', '-', '_'};
// clang-format on

// per https://tools.ietf.org/rfc/rfc4648.txt

// Support for iolists is an AtomVM extension;
// the original base64 implementation accepts only byte lists
// TODO: Evaluate whether this extension is worthwhile
static term base64_encode(Context *ctx, int argc, term argv[], bool return_binary)
{
    term src = argv[0];

    bool emit_padding = true;
    bool urlsafe = false;
    if (argc == 2) {
        term opts = argv[1];
        if (UNLIKELY(!term_is_map(opts))) {
            RAISE_ERROR(BADARG_ATOM);
        }
        term padding_val = interop_kv_get_value_default(
            opts, ATOM_STR("\x7", "padding"), TRUE_ATOM, ctx->global);
        emit_padding = (padding_val != FALSE_ATOM);
        term mode_val = interop_kv_get_value_default(
            opts, ATOM_STR("\x4", "mode"), UNDEFINED_ATOM, ctx->global);
        urlsafe = globalcontext_is_term_equal_to_atom_string(
            ctx->global, mode_val, ATOM_STR("\x7", "urlsafe"));
    }

    size_t src_size;
    uint8_t *src_pos = NULL, *src_buf = NULL;
    if (term_is_binary(src)) {
        src_size = term_binary_size(src);
        if (src_size == 0) {
            return return_binary ? src : term_nil();
        }
    } else if (term_is_list(src)) {
        switch (interop_iolist_size(src, &src_size)) {
            case InteropOk:
                break;
            case InteropMemoryAllocFail:
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            case InteropBadArg:
                RAISE_ERROR(BADARG_ATOM);
        }
        if (src_size == 0) {
            if (return_binary) {
                if (UNLIKELY(memory_ensure_free_opt(ctx, term_binary_heap_size(0), MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                return term_create_empty_binary(0, &ctx->heap, ctx->global);
            } else {
                return term_nil();
            }
        }
        src_buf = malloc(src_size);
        if (IS_NULL_PTR(src_buf)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        switch (interop_write_iolist(src, (char *) src_buf)) {
            case InteropOk:
                break;
            case InteropMemoryAllocFail:
                free(src_buf);
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            case InteropBadArg:
                free(src_buf);
                RAISE_ERROR(BADARG_ATOM);
        }
        src_pos = src_buf;
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }
    size_t dst_size = (4 * src_size) / 3;
    size_t pad = 0;
    switch (src_size % 3) {
        case 0:
            break;
        case 1:
            pad = 2;
            dst_size++;
            break;
        case 2:
            pad = 1;
            dst_size++;
            break;
    }
    size_t dst_size_with_pad = emit_padding ? dst_size + pad : dst_size;
    const char *table = urlsafe ? b64_table_urlsafe : b64_table;
    size_t heap_free = return_binary ? term_binary_heap_size(dst_size_with_pad)
                                     : 2 * dst_size_with_pad;
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_free, 1, &src, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        free(src_buf);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    // src may have been invalidated by GC
    if (term_is_binary(src)) {
        src_pos = (uint8_t *) term_binary_data(src);
    }
    term dst;
    uint8_t *dst_pos;
    if (return_binary) {
        dst = term_create_empty_binary(dst_size_with_pad, &ctx->heap, ctx->global);
        dst_pos = (uint8_t *) term_binary_data(dst);
    } else {
        dst = term_invalid_term();
        dst_pos = malloc(dst_size_with_pad);
        if (IS_NULL_PTR(dst_pos)) {
            free(src_buf);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
    }
    for (size_t i = 0; i < dst_size; ++i) {
        uint8_t accum = 0;
        switch (i & 0x03) {
            case 0:
                dst_pos[i] = table[(*src_pos) >> 2];
                break;
            case 1:
                accum = ((*src_pos) & 0x03) << 4;
                src_pos++;
                if (i < dst_size - 1) {
                    accum |= ((*src_pos) & 0xF0) >> 4;
                }
                dst_pos[i] = table[accum];
                break;
            case 2:
                accum = ((*src_pos) & 0x0F) << 2;
                src_pos++;
                if (i < dst_size - 1) {
                    accum |= ((*src_pos) & 0xC0) >> 6;
                }
                dst_pos[i] = table[accum];
                break;
            case 3:
                dst_pos[i] = table[(*src_pos) & 0x3F];
                src_pos++;
                break;
        }
    }
    free(src_buf);
    if (emit_padding) {
        for (size_t i = 0; i < pad; ++i) {
            dst_pos[dst_size + i] = '=';
        }
    }
    if (!return_binary) {
        dst = term_from_string(dst_pos, dst_size_with_pad, &ctx->heap);
        free(dst_pos);
    }
    return dst;
}

static inline uint8_t find_index(uint8_t c)
{
    if ('A' <= c && c <= 'Z') {
        return c - 'A';
    } else if ('a' <= c && c <= 'z') {
        return 26 + (c - 'a');
    } else if ('0' <= c && c <= '9') {
        return 52 + (c - '0');
    } else if (c == '+') {
        return 62;
    } else if (c == '/') {
        return 63;
    } else {
        return NOT_FOUND;
    }
}

// RFC 4648 Section 5: URL and filename safe alphabet ('-' and '_' replace '+' and '/')
static inline uint8_t find_index_urlsafe(uint8_t c)
{
    if ('A' <= c && c <= 'Z') {
        return c - 'A';
    } else if ('a' <= c && c <= 'z') {
        return 26 + (c - 'a');
    } else if ('0' <= c && c <= '9') {
        return 52 + (c - '0');
    } else if (c == '-') {
        return 62;
    } else if (c == '_') {
        return 63;
    } else {
        return NOT_FOUND;
    }
}

// Support for iolists is an AtomVM extension;
// the original base64 implementation accepts only byte lists
// TODO: Evaluate whether this extension is worthwhile
static term base64_decode(Context *ctx, int argc, term argv[], bool return_binary)
{
    term src = argv[0];

    bool require_padding = true;
    bool urlsafe = false;
    if (argc == 2) {
        term opts = argv[1];
        if (UNLIKELY(!term_is_map(opts))) {
            RAISE_ERROR(BADARG_ATOM);
        }
        term padding_val = interop_kv_get_value_default(
            opts, ATOM_STR("\x7", "padding"), TRUE_ATOM, ctx->global);
        require_padding = (padding_val != FALSE_ATOM);
        term mode_val = interop_kv_get_value_default(
            opts, ATOM_STR("\x4", "mode"), UNDEFINED_ATOM, ctx->global);
        urlsafe = globalcontext_is_term_equal_to_atom_string(
            ctx->global, mode_val, ATOM_STR("\x7", "urlsafe"));
    }

    size_t src_size;
    uint8_t *src_pos, *src_buf = NULL;
    if (term_is_binary(src)) {
        src_size = term_binary_size(src);
        if (src_size == 0) {
            return return_binary ? src : term_nil();
        }
        // length % 4 == 1 is never valid base64 (padded or unpadded)
        if (src_size % 4 == 1) {
            RAISE_ERROR(BADARG_ATOM);
        }
        // without padding option, input must be a multiple of 4
        if (require_padding && src_size % 4 != 0) {
            RAISE_ERROR(BADARG_ATOM);
        }
        src_pos = (uint8_t *) term_binary_data(src);
    } else if (term_is_list(src)) {
        switch (interop_iolist_size(src, &src_size)) {
            case InteropOk:
                break;
            case InteropMemoryAllocFail:
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            case InteropBadArg:
                RAISE_ERROR(BADARG_ATOM);
        }
        if (src_size == 0) {
            if (return_binary) {
                if (UNLIKELY(memory_ensure_free_opt(ctx, term_binary_heap_size(0), MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                return term_create_empty_binary(0, &ctx->heap, ctx->global);
            } else {
                return term_nil();
            }
        }
        // length % 4 == 1 is never valid base64 (padded or unpadded)
        if (src_size % 4 == 1) {
            RAISE_ERROR(BADARG_ATOM);
        }
        // without padding option, input must be a multiple of 4
        if (require_padding && src_size % 4 != 0) {
            RAISE_ERROR(BADARG_ATOM);
        }
        src_buf = malloc(src_size);
        if (IS_NULL_PTR(src_buf)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        switch (interop_write_iolist(src, (char *) src_buf)) {
            case InteropOk:
                break;
            case InteropMemoryAllocFail:
                free(src_buf);
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            case InteropBadArg:
                free(src_buf);
                RAISE_ERROR(BADARG_ATOM);
        }
        src_pos = src_buf;
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }

    // count explicit '=' padding characters at the end of the input (at most 2)
    size_t explicit_pad = 0;
    if (src_pos[src_size - 1] == '=') {
        explicit_pad = (src_size >= 2 && src_pos[src_size - 2] == '=') ? 2 : 1;
    }
    size_t n = src_size - explicit_pad;
    size_t rem = n % 4;
    // rem == 1 is never valid base64; rem == 0 forbids any trailing '=';
    // rem == 3 allows at most one trailing '='; require_padding requires length % 4 == 0
    if (rem == 1 || (rem == 0 && explicit_pad != 0)
        || (rem == 3 && explicit_pad > 1)
        || (require_padding && src_size % 4 != 0)) {
        free(src_buf);
        RAISE_ERROR(BADARG_ATOM);
    }
    size_t dst_size = (n / 4) * 3 + (rem == 0 ? 0 : rem - 1);
    size_t heap_free = return_binary ? term_binary_heap_size(dst_size)
                                     : 2 * dst_size;
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_free, 1, &src, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        free(src_buf);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term dst = term_invalid_term();
    uint8_t *dst_pos, *dst_buf = NULL;
    if (return_binary) {
        dst = term_create_empty_binary(dst_size, &ctx->heap, ctx->global);
        dst_pos = (uint8_t *) term_binary_data(dst);
    } else {
        dst_buf = malloc(dst_size);
        if (IS_NULL_PTR(dst_buf)) {
            free(src_buf);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        dst_pos = dst_buf;
    }
    if (term_is_binary(src)) {
        src_pos = (uint8_t *) term_binary_data(src);
    }
    // iterate over real (non-'=') source characters only
    for (size_t i = 0; i < n; ++i) {
        uint8_t octet = urlsafe ? find_index_urlsafe(src_pos[i]) : find_index(src_pos[i]);
        if (octet == NOT_FOUND) {
            free(src_buf);
            free(dst_buf);
            RAISE_ERROR(BADARG_ATOM);
        }
        switch (i & 0x03) {
            case 0:
                *dst_pos = octet << 2;
                break;
            case 1:
                *dst_pos |= octet >> 4;
                if (i < n - 1) {
                    dst_pos++;
                    *dst_pos = (octet & 0x0F) << 4;
                }
                break;
            case 2:
                *dst_pos |= (octet & 0xFC) >> 2;
                if (i < n - 1) {
                    dst_pos++;
                    *dst_pos = (octet & 0x03) << 6;
                }
                break;
            case 3:
                *dst_pos |= octet;
                dst_pos++;
                break;
        }
    }
    free(src_buf);
    if (!return_binary) {
        dst = term_from_string(dst_buf, dst_size, &ctx->heap);
        free(dst_buf);
    }
    return dst;
}

static term nif_base64_encode(Context *ctx, int argc, term argv[])
{
    return base64_encode(ctx, argc, argv, true);
}

static term nif_base64_decode(Context *ctx, int argc, term argv[])
{
    return base64_decode(ctx, argc, argv, true);
}

static term nif_base64_encode_to_string(Context *ctx, int argc, term argv[])
{
    return base64_encode(ctx, argc, argv, false);
}

static term nif_base64_decode_to_string(Context *ctx, int argc, term argv[])
{
    return base64_decode(ctx, argc, argv, false);
}

static term nif_code_all_loaded(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);

    term result = term_nil();
    int loaded_modules_count = ctx->global->loaded_modules_count;
    if (UNLIKELY(memory_ensure_free(ctx, LIST_SIZE(loaded_modules_count, TUPLE_SIZE(2))) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    for (int ix = 0; ix < loaded_modules_count; ix++) {
        Module *module = globalcontext_get_module_by_index(ctx->global, ix);
        term module_tuple = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(module_tuple, 0, module_get_name(module));
        term_put_tuple_element(module_tuple, 1, UNDEFINED_ATOM);
        result = term_list_prepend(module_tuple, result, &ctx->heap);
    }

    return result;
}

struct CodeAllAvailableAcc
{
    Context *ctx;
    struct AVMPackData *avmpack_data;
    term result;
    size_t acc_count;
};

static void *nif_code_all_available_fold(void *accum, const void *section_ptr, uint32_t section_size, const void *beam_ptr, uint32_t flags, const char *section_name)
{
    UNUSED(section_ptr);
    UNUSED(section_size);
    UNUSED(beam_ptr);
    UNUSED(flags);

    struct CodeAllAvailableAcc *acc = (struct CodeAllAvailableAcc *) accum;
    size_t section_name_len = strlen(section_name);
    if (flags & BEAM_CODE_FLAG && section_name_len > 5 && section_name_len < 260) {
        size_t module_name_len = section_name_len - 5;
        if (memcmp(".beam", section_name + module_name_len, 5) == 0) {
            bool loaded;
            if (acc->avmpack_data->in_use) {
                // Check if module is loaded
                atom_index_t module_name_ix;
                enum AtomTableEnsureAtomResult ensure_result = atom_table_ensure_atom(acc->ctx->global->atom_table, (const uint8_t *) section_name, module_name_len, AtomTableAlreadyExisting, &module_name_ix);
                if (UNLIKELY(ensure_result != AtomTableEnsureAtomOk)) {
                    loaded = false;
                } else {
                    Module *loaded_module = globalcontext_get_module(acc->ctx->global, module_name_ix);
                    loaded = loaded_module != NULL;
                }
            } else {
                loaded = false;
            }
            if (!loaded) {
                acc->acc_count++;
                if (!term_is_invalid_term(acc->result)) {
                    term module_tuple = term_alloc_tuple(3, &acc->ctx->heap);
                    term_put_tuple_element(module_tuple, 0, term_from_const_binary(section_name, module_name_len, &acc->ctx->heap, acc->ctx->global));
                    term_put_tuple_element(module_tuple, 1, UNDEFINED_ATOM);
                    term_put_tuple_element(module_tuple, 2, FALSE_ATOM);
                    acc->result = term_list_prepend(module_tuple, acc->result, &acc->ctx->heap);
                }
            }
        }
    }
    return accum;
}

static term nif_code_all_available(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);

    // We return the list of loaded modules and all modules that are
    // found in loaded avm packs.
    struct ListHead *item;
    struct ListHead *avmpack_data = synclist_rdlock(&ctx->global->avmpack_data);
    struct CodeAllAvailableAcc acc;
    acc.ctx = ctx;
    acc.result = term_invalid_term();
    acc.acc_count = 0;
    LIST_FOR_EACH (item, avmpack_data) {
        struct AVMPackData *avmpack_data = GET_LIST_ENTRY(item, struct AVMPackData, avmpack_head);
        acc.avmpack_data = avmpack_data;
        avmpack_fold(&acc, avmpack_data->data, avmpack_data->size, nif_code_all_available_fold);
    }

    size_t available_count = acc.acc_count + ctx->global->loaded_modules_count;

    if (UNLIKELY(memory_ensure_free(ctx, LIST_SIZE(available_count, TUPLE_SIZE(3) + TERM_BOXED_REFC_BINARY_SIZE)) != MEMORY_GC_OK)) {
        synclist_unlock(&ctx->global->avmpack_data);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    // List may be incomplete if modules are loaded while we are iterating on them
    acc.acc_count = 0;
    acc.result = term_nil();
    LIST_FOR_EACH (item, avmpack_data) {
        struct AVMPackData *avmpack_data = GET_LIST_ENTRY(item, struct AVMPackData, avmpack_head);
        acc.avmpack_data = avmpack_data;
        avmpack_fold(&acc, avmpack_data->data, avmpack_data->size, nif_code_all_available_fold);
    }
    synclist_unlock(&ctx->global->avmpack_data);

    size_t loaded_count = ctx->global->loaded_modules_count;
    size_t max_loaded = (acc.acc_count <= available_count) ? available_count - acc.acc_count : 0;
    if (loaded_count < max_loaded) {
        max_loaded = loaded_count;
    }
    for (size_t ix = 0; ix < max_loaded; ix++) {
        Module *module = globalcontext_get_module_by_index(ctx->global, ix);
        if (IS_NULL_PTR(module)) {
            continue;
        }
        term module_tuple = term_alloc_tuple(3, &ctx->heap);
        term module_atom = module_get_name(module);
        atom_index_t module_atom_ix = term_to_atom_index(module_atom);
        size_t module_atom_len;
        const uint8_t *data = atom_table_get_atom_string(ctx->global->atom_table, module_atom_ix, &module_atom_len);
        term module_name_binary = term_from_const_binary(data, module_atom_len, &ctx->heap, ctx->global);
        term_put_tuple_element(module_tuple, 0, module_name_binary);
        term_put_tuple_element(module_tuple, 1, UNDEFINED_ATOM);
        term_put_tuple_element(module_tuple, 2, TRUE_ATOM);
        acc.result = term_list_prepend(module_tuple, acc.result, &ctx->heap);
    }

    return acc.result;
}

static term nif_code_load_abs(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term abs_term = argv[0];

    int ok;
    char *abs = interop_list_to_string(abs_term, &ok);
    if (UNLIKELY(!ok)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    char *path = malloc(strlen(abs) + strlen(".beam") + 1);
    if (IS_NULL_PTR(path)) {
        free(abs);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    strcpy(path, abs);
    strcat(path, ".beam");

    Module *new_module = sys_load_module_from_file(ctx->global, path);
    free(abs);
    free(path);
    if (IS_NULL_PTR(new_module)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    if (UNLIKELY(globalcontext_insert_module(ctx->global, new_module) < 0)) {
        return ERROR_ATOM;
    }

    term module_name = module_get_atom_term_by_id(new_module, 1);

    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term result = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(result, 0, MODULE_ATOM);
    term_put_tuple_element(result, 1, module_name);

    return result;
}

static term nif_code_load_binary(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term module_name = argv[0];
    if (UNLIKELY(!term_is_atom(module_name))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    term file_name = argv[1];
    UNUSED(file_name);

    term binary = argv[2];
    if (UNLIKELY(!term_is_binary(binary))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    const uint8_t *data;
    size_t bin_size = term_binary_size(binary);
    if (term_is_refc_binary(binary)) {
        if (!term_refc_binary_is_const(binary)) {
            // TODO: track this and decrement when we free the Module
            refc_binary_increment_refcount((struct RefcBinary *) term_refc_binary_ptr(binary));
        }
        data = (const uint8_t *) term_binary_data(binary);
    } else {
        uint8_t *allocated_data = malloc(bin_size);
        if (IS_NULL_PTR(allocated_data)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        memcpy(allocated_data, term_binary_data(binary), bin_size);
        data = allocated_data;
    }

    Module *new_module = module_new_from_iff_binary(ctx->global, data, bin_size);
    if (IS_NULL_PTR(new_module)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    new_module->module_platform_data = NULL;

    if (UNLIKELY(globalcontext_insert_module(ctx->global, new_module) < 0)) {
        return ERROR_ATOM;
    }

    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term result = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(result, 0, MODULE_ATOM);
    term_put_tuple_element(result, 1, module_name);

    return result;
}

static const char *const embedded_atom = ATOM_STR("\x8", "embedded");

static term nif_code_ensure_loaded(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term module_atom = argv[0];
    if (UNLIKELY(!term_is_atom(module_atom))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    Module *found_module = globalcontext_get_module(ctx->global, term_to_atom_index(module_atom));

    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term result = term_alloc_tuple(2, &ctx->heap);

    if (UNLIKELY(!found_module)) {
        term_put_tuple_element(result, 0, ERROR_ATOM);
        term_put_tuple_element(result, 1, globalcontext_make_atom(ctx->global, embedded_atom));
    } else {
        term_put_tuple_element(result, 0, MODULE_ATOM);
        term_put_tuple_element(result, 1, module_atom);
    }

    return result;
}

static term nif_code_get_object_code(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    term module_atom = argv[0];
    VALIDATE_VALUE(module_atom, term_is_atom);

    size_t module_name_len;
    const uint8_t *module_name = atom_table_get_atom_string(
        ctx->global->atom_table, term_to_atom_index(module_atom), &module_name_len);

    size_t filename_size = module_name_len + strlen(".beam") + 1;
    char *module_file_name = malloc(filename_size);
    if (IS_NULL_PTR(module_file_name)) {
        return ERROR_ATOM;
    }
    memcpy(module_file_name, module_name, module_name_len);
    strcpy(module_file_name + module_name_len, ".beam");
    // TODO: fix this, make this NIF work like on the BEAM.
    //
    // Our NIF returns a valid module also for modules loaded from a binary with code:load_binary/3.
    //
    // On the BEAM, it opens a file from the filesystem, regardless if it is a valid .beam module.
    // So on the BEAM it cannot find on the filesystem the modules loaded from binaries,
    // and it fails.
    // Basically, on the BEAM this NIF is more about loading a file from the loader search path.
    Module *module = globalcontext_get_module(ctx->global, term_to_atom_index(module_atom));

    if (UNLIKELY(!module)) {
        free(module_file_name);
        return ERROR_ATOM;
    }
    size_t result_size = TUPLE_SIZE(3) + term_binary_heap_size(module->binary_size)
        + LIST_SIZE(filename_size - 1, 1);
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, result_size, 1, &module_atom, MEMORY_CAN_SHRINK)
            != MEMORY_GC_OK)) {
        free(module_file_name);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    // Note: this assumes constness of module->binary and could be use-after-free if we allowed
    // changing module bitcode at runtime.
    // TODO: update this code when module unloading will be supported.
    term binary = term_from_literal_binary(
        (void *) module->binary, module->binary_size, &ctx->heap, ctx->global);
    // TODO: this code has to be changed to return the complete path
    term filename_term
        = term_from_string((const uint8_t *) module_file_name, filename_size - 1, &ctx->heap);
    term result = term_alloc_tuple(3, &ctx->heap);

    term_put_tuple_element(result, 0, module_atom);
    term_put_tuple_element(result, 1, binary);
    term_put_tuple_element(result, 2, filename_term);

    free(module_file_name);
    return result;
}

static term nif_code_server_is_loaded(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    term module_atom = argv[0];
    if (UNLIKELY(!term_is_atom(module_atom))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    Module *found_module = globalcontext_get_module(ctx->global, term_to_atom_index(module_atom));

    if (UNLIKELY(!found_module)) {
        return FALSE_ATOM;
    }

#ifdef AVM_NO_EMU
    if (IS_NULL_PTR(found_module->native_code)) {
        return FALSE_ATOM;
    }
#endif
    return TRUE_ATOM;
}

static term nif_code_server_resume(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    term process_pid = argv[0];
    if (UNLIKELY(!term_is_pid(process_pid))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    term load_result = argv[1];

    Context *target = globalcontext_get_process_lock(ctx->global, term_to_local_process_id(process_pid));
    if (IS_NULL_PTR(target)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (load_result == OK_ATOM) {
        mailbox_send_empty_body_signal(target, CodeServerResumeSignal);
    } else {
        mailbox_send_immediate_signal(target, TrapExceptionSignal, load_result);
    }

    globalcontext_get_process_unlock(ctx->global, target);

    return TRUE_ATOM;
}

#ifndef AVM_NO_JIT
static term nif_code_server_code_chunk(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    VALIDATE_VALUE(argv[0], term_is_atom);

    term module_name = argv[0];
    Module *mod = globalcontext_get_module(ctx->global, term_to_atom_index(module_name));
    if (IS_NULL_PTR(mod)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    size_t code_size = ENDIAN_SWAP_32(mod->code->size);
    const void *code = &mod->code->info_size;
    if (UNLIKELY(memory_ensure_free_opt(ctx, TERM_BOXED_REFC_BINARY_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    return term_from_const_binary(code, code_size, &ctx->heap, ctx->global);
}

static term nif_code_server_atom_resolver(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    VALIDATE_VALUE(argv[0], term_is_atom);
    VALIDATE_VALUE(argv[1], term_is_integer);

    term module_name = argv[0];
    Module *mod = globalcontext_get_module(ctx->global, term_to_atom_index(module_name));
    if (IS_NULL_PTR(mod)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    int local_atom_id = term_to_int(argv[1]);
    return module_get_atom_term_by_id(mod, local_atom_id);
}

static term nif_code_server_literal_resolver(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    VALIDATE_VALUE(argv[0], term_is_atom);
    VALIDATE_VALUE(argv[1], term_is_integer);

    term module_name = argv[0];
    Module *mod = globalcontext_get_module(ctx->global, term_to_atom_index(module_name));
    if (IS_NULL_PTR(mod)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    int literal_index = term_to_int(argv[1]);
    return module_load_literal(mod, literal_index, ctx);
}

static term nif_code_server_type_resolver(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    VALIDATE_VALUE(argv[0], term_is_atom);
    VALIDATE_VALUE(argv[1], term_is_integer);

    term module_name = argv[0];
    Module *mod = globalcontext_get_module(ctx->global, term_to_atom_index(module_name));
    if (IS_NULL_PTR(mod)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int type_index = term_to_int(argv[1]);
    return module_get_type_by_index(mod, type_index, ctx);
}

static term nif_code_server_import_resolver(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    VALIDATE_VALUE(argv[0], term_is_atom);
    VALIDATE_VALUE(argv[1], term_is_integer);

    term module_name = argv[0];
    Module *mod = globalcontext_get_module(ctx->global, term_to_atom_index(module_name));
    if (IS_NULL_PTR(mod)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    int import_index = term_to_int(argv[1]);

    // Get the imported function entry at the given index
    if (IS_NULL_PTR(mod->imported_funcs) || import_index < 0) {
        RAISE_ERROR(BADARG_ATOM);
    }

    // Parse the import table to get the module, function, and arity
    // Import table format: each entry is 12 bytes (module_atom_index, function_atom_index, arity)
    const uint8_t *import_table = mod->import_table;
    if (IS_NULL_PTR(import_table)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int functions_count = READ_32_UNALIGNED(import_table + 8);
    if (import_index >= functions_count) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int local_module_atom_index = READ_32_UNALIGNED(import_table + import_index * 12 + 12);
    int local_function_atom_index = READ_32_UNALIGNED(import_table + import_index * 12 + 4 + 12);
    uint32_t arity = READ_32_UNALIGNED(import_table + import_index * 12 + 8 + 12);

    term module_atom = module_get_atom_term_by_id(mod, local_module_atom_index);
    term function_atom = module_get_atom_term_by_id(mod, local_function_atom_index);
    term arity_term = term_from_int(arity);

    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(3)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term result = term_alloc_tuple(3, &ctx->heap);
    term_put_tuple_element(result, 0, module_atom);
    term_put_tuple_element(result, 1, function_atom);
    term_put_tuple_element(result, 2, arity_term);

    return result;
}

static term nif_code_server_set_native_code(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_atom);
    VALIDATE_VALUE(argv[1], term_is_integer);

    avm_int_t labels_count = term_to_int(argv[1]);

    term module_name = argv[0];
    Module *mod = globalcontext_get_module(ctx->global, term_to_atom_index(module_name));
    if (IS_NULL_PTR(mod)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    ModuleNativeEntryPoint entry_point = jit_stream_entry_point(ctx, argv[2]);
    if (IS_NULL_PTR(entry_point)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_MODULE_LOCK(mod);
    if (mod->native_code == NULL) {
        module_set_native_code(mod, labels_count, entry_point);
    }
    SMP_MODULE_UNLOCK(mod);

    sys_set_cache_native_code(ctx->global, mod, JIT_FORMAT_VERSION, entry_point, labels_count);

    return OK_ATOM;
}
#endif

static term nif_erlang_loaded(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);

    term result = term_nil();
    int loaded_modules_count = ctx->global->loaded_modules_count;
    if (UNLIKELY(memory_ensure_free(ctx, LIST_SIZE(loaded_modules_count, 0)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    for (int ix = 0; ix < loaded_modules_count; ix++) {
        Module *module = globalcontext_get_module_by_index(ctx->global, ix);
        result = term_list_prepend(module_get_name(module), result, &ctx->heap);
    }

    return result;
}

static term nif_erlang_module_loaded(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term module_atom = argv[0];
    VALIDATE_VALUE(module_atom, term_is_atom);

    atom_index_t module_name_ix = term_to_atom_index(module_atom);
    Module *module = globalcontext_get_module(ctx->global, module_name_ix);

    return module != NULL ? TRUE_ATOM : FALSE_ATOM;
}

static term nif_erlang_nif_error(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);

    RAISE_ERROR(UNDEF_ATOM);
}

#ifndef AVM_NO_JIT
static term nif_jit_backend_module(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);
    UNUSED(argv);

#if JIT_ARCH_TARGET == JIT_ARCH_X86_64
    return JIT_X86_64_ATOM;
#elif JIT_ARCH_TARGET == JIT_ARCH_AARCH64
    return JIT_AARCH64_ATOM;
#elif JIT_ARCH_TARGET == JIT_ARCH_ARMV6M
    return JIT_ARMV6M_ATOM;
#elif JIT_ARCH_TARGET == JIT_ARCH_RISCV32
    return JIT_RISCV32_ATOM;
#elif JIT_ARCH_TARGET == JIT_ARCH_RISCV64
    return JIT_RISCV64_ATOM;
#elif JIT_ARCH_TARGET == JIT_ARCH_ARM32
    return JIT_ARM32_ATOM;
#elif JIT_ARCH_TARGET == JIT_ARCH_WASM32
    return JIT_WASM32_ATOM;
#elif JIT_ARCH_TARGET == JIT_ARCH_XTENSA
    return JIT_XTENSA_ATOM;
#else
#error Unknown JIT target
#endif
}

static term nif_jit_variant(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);
    UNUSED(argv);

    int variant = JIT_VARIANT_PIC;
#ifdef AVM_USE_SINGLE_PRECISION
    variant |= JIT_VARIANT_FLOAT32;
#endif
#ifdef AVM_JIT_THUMB2
    variant |= JIT_VARIANT_THUMB2;
#endif
    return term_from_int(variant);
}
#endif

static term nif_lists_reverse(Context *ctx, int argc, term argv[])
{
    // Compared to erlang version, compute the length of the list and allocate
    // at once the space for the reverse.
    int proper;
    size_t len = term_list_length(argv[0], &proper);
    if (UNLIKELY(!proper)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (UNLIKELY(memory_ensure_free_with_roots(ctx, len * CONS_SIZE, argc, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term result = term_nil();
    if (argc == 2) {
        result = argv[1];
    }
    term list_crsr = argv[0];
    while (!term_is_nil(list_crsr)) {
        // term is a proper list as verified above
        term *list_ptr = term_get_list_ptr(list_crsr);
        result = term_list_prepend(list_ptr[LIST_HEAD_INDEX], result, &ctx->heap);
        list_crsr = list_ptr[LIST_TAIL_INDEX];
    }
    return result;
}

// assumption: size is at least 1
static int sort_keys_uniq(term *keys, int size, GlobalContext *global)
{
    int k = size;
    while (1 < k) {
        int max_pos = 0;
        for (int i = 1; i < k; i++) {
            term t_max = keys[max_pos];
            term t = keys[i];
            // TODO: not sure if exact is the right choice here
            TermCompareResult result = term_compare(t, t_max, TermCompareExact, global);
            if (result == TermGreaterThan) {
                max_pos = i;
            } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
                return -1;
            }
        }
        if (max_pos != k - 1) {
            term tmp = keys[k - 1];
            keys[k - 1] = keys[max_pos];
            keys[max_pos] = tmp;
        }
        k--;
        // keys[k..size] sorted
    }

    int j = 1;
    term last_seen = keys[0];
    for (int i = 1; i < size; i++) {
        TermCompareResult result = term_compare(keys[i], last_seen, TermCompareExact, global);
        if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
            return -1;
        } else if (result != TermEquals) {
            last_seen = keys[i];
            keys[j] = last_seen;
            j++;
        }
    }

    return j;
}

static term nif_maps_from_keys(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_list);

    if (term_is_nil(argv[0])) {
        int required_size = TUPLE_SIZE(0) + TERM_MAP_SIZE(0);
        if (UNLIKELY(memory_ensure_free_opt(ctx, required_size, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return term_alloc_map_maybe_shared(0, term_invalid_term(), &ctx->heap);
    }

    int proper;
    avm_int_t len = term_list_length(argv[0], &proper);
    if (UNLIKELY(!proper)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int required_size = TUPLE_SIZE(len) + TERM_MAP_SHARED_SIZE(len);
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, required_size, 2, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term keys_tuple = term_alloc_tuple(len, &ctx->heap);

    term l = argv[0];
    for (int i = 0; i < len; i++) {
        term element = term_get_list_head(l);
        term_put_tuple_element(keys_tuple, i, element);
        l = term_get_list_tail(l);
    }

    term *keys = term_to_term_ptr(keys_tuple);
    int uniq = sort_keys_uniq(keys + 1, len, ctx->global);
    if (UNLIKELY(uniq < 0)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (len != uniq) {
        term_truncate_boxed(keys_tuple, uniq, &ctx->heap);
        len = uniq;
    }

    term value = argv[1];

    term map = term_alloc_map_maybe_shared(len, keys_tuple, &ctx->heap);
    for (int i = 0; i < len; i++) {
        term_set_map_value(map, i, value);
    }

    return map;
}

static term nif_maps_next(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    if (argv[0] == NONE_ATOM) {
        return NONE_ATOM;
    }

    term iterator = argv[0];
    if (term_is_tuple(iterator) && term_get_tuple_arity(iterator) == 3) {
        return iterator;
    }
    VALIDATE_VALUE(iterator, term_is_nonempty_list);

    term post = term_get_list_head(iterator);
    if (UNLIKELY(!term_is_integer(post) && !term_is_list(post))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    term map = term_get_list_tail(iterator);
    VALIDATE_VALUE(map, term_is_map);

    int pos;
    if (term_is_integer(post)) {
        int size = term_get_map_size(map);
        avm_int_t requested_pos = term_to_int(post);
        if (UNLIKELY(requested_pos < 0 || requested_pos > size)) {
            RAISE_ERROR(BADARG_ATOM);
        }
        if (requested_pos == size) {
            return NONE_ATOM;
        }
        pos = (int) requested_pos;
    } else if (term_is_nil(post)) {
        return NONE_ATOM;
    } else {
        term remaining_keys = post;
        pos = TERM_MAP_NOT_FOUND;
        while (term_is_nonempty_list(remaining_keys)) {
            int key_pos = term_find_map_pos(map, term_get_list_head(remaining_keys), ctx->global);
            if (UNLIKELY(key_pos == TERM_MAP_MEMORY_ALLOC_FAIL)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            if (UNLIKELY(key_pos == TERM_MAP_NOT_FOUND)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            if (pos == TERM_MAP_NOT_FOUND) {
                pos = key_pos;
            }
            remaining_keys = term_get_list_tail(remaining_keys);
        }
        if (UNLIKELY(!term_is_nil(remaining_keys))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    if (UNLIKELY(memory_ensure_free_with_roots(ctx, 6, 1, &iterator, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    // recompute all the terms we need (after possible GC)
    map = term_get_list_tail(iterator);
    post = term_get_list_head(iterator);
    term key = term_get_map_key(map, pos);
    term value = term_get_map_value(map, pos);
    term next_pos;
    if (term_is_integer(post)) {
        next_pos = term_from_int(pos + 1);
    } else {
        next_pos = term_get_list_tail(post);
    }

    term next_iterator = term_list_prepend(next_pos, map, &ctx->heap);
    term ret = term_alloc_tuple(3, &ctx->heap);
    term_put_tuple_element(ret, 0, key);
    term_put_tuple_element(ret, 1, value);
    term_put_tuple_element(ret, 2, next_iterator);

    return ret;
}

static term nif_maps_take(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term key = argv[0];
    term map = argv[1];

    if (UNLIKELY(!term_is_map(map))) {
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, &map, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        term err = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(err, 0, BADMAP_ATOM);
        term_put_tuple_element(err, 1, map);
        RAISE_ERROR(err);
    }

    int pos = term_find_map_pos(map, key, ctx->global);
    if (pos == TERM_MAP_MEMORY_ALLOC_FAIL) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (pos == TERM_MAP_NOT_FOUND) {
        return ERROR_ATOM;
    }

    int old_size = term_get_map_size(map);
    int new_size = old_size - 1;

    // Allocate space for new map + result tuple {Value, NewMap}
    size_t heap_needed = term_map_size_in_terms(new_size) + TUPLE_SIZE(2);
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_needed, 2, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    // Recompute after possible GC
    key = argv[0];
    map = argv[1];
    pos = term_find_map_pos(map, key, ctx->global);
    if (pos == TERM_MAP_MEMORY_ALLOC_FAIL) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term value = term_get_map_value(map, pos);

    // Create new map without the key
    term new_map = term_alloc_map(new_size, &ctx->heap);
    for (int i = 0, j = 0; i < old_size; i++) {
        if (i != pos) {
            term_set_map_assoc(new_map, j, term_get_map_key(map, i), term_get_map_value(map, i));
            j++;
        }
    }

    // Return {Value, NewMap}
    term result = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(result, 0, value);
    term_put_tuple_element(result, 1, new_map);

    return result;
}

static bool encoding_from_atom(term encoding_atom, enum CharDataEncoding *encoding)
{
    switch (encoding_atom) {
        case LATIN1_ATOM:
            *encoding = Latin1Encoding;
            return true;
        case UTF8_ATOM:
        case UNICODE_ATOM:
            *encoding = UTF8Encoding;
            return true;
        default:
            return false;
    }
}

static term nif_unicode_characters_to_list(Context *ctx, int argc, term argv[])
{
    enum CharDataEncoding in_encoding = UTF8Encoding;
    bool has_in_encoding = argc == 2;
    if (has_in_encoding) {
        term in_encoding_atom = argv[1];
        if (UNLIKELY(!encoding_from_atom(in_encoding_atom, &in_encoding))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }
    size_t size;
    size_t rest_size;
    enum UnicodeConversionResult conv_result = interop_chardata_to_bytes_size(argv[0], &size, &rest_size, in_encoding, UCS4NativeEncoding);
    if (UNLIKELY(conv_result == UnicodeMemoryAllocFail)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (UNLIKELY(conv_result == UnicodeBadArg)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    size_t len = size / sizeof(uint32_t);
    uint32_t *chars = malloc(size);
    // fun fact: malloc(size) when size is 0, on some platforms may return NULL, causing a failure here
    // so in order to avoid out_of_memory (while having plenty of memory) let's treat size==0 as a
    // special case
    if (UNLIKELY((chars == NULL) && (size != 0))) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    size_t needed_terms = CONS_SIZE * len;
    if (UNLIKELY(conv_result == UnicodeError || conv_result == UnicodeIncompleteTransform)) {
        needed_terms += rest_size + TUPLE_SIZE(3);
    }
    if (UNLIKELY(conv_result == UnicodeBadArg)) {
        free(chars);
        RAISE_ERROR(BADARG_ATOM);
    }
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, needed_terms, 1, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        free(chars);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term rest;
    conv_result = interop_chardata_to_bytes(argv[0], (uint8_t *) chars, &rest, in_encoding, UCS4NativeEncoding, &ctx->heap);
    if (UNLIKELY(conv_result == UnicodeMemoryAllocFail)) {
        free(chars);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term result = term_nil();
    uint32_t *crsr = chars + len - 1;
    for (size_t index_list = len; index_list > 0; index_list--) {
        result = term_list_prepend(term_from_int(*crsr--), result, &ctx->heap);
    }
    free(chars);
    if (LIKELY(conv_result == UnicodeOk)) {
        return result;
    }
    term result_tuple = term_alloc_tuple(3, &ctx->heap);
    term_put_tuple_element(result_tuple, 0, conv_result == UnicodeError ? ERROR_ATOM : INCOMPLETE_ATOM);
    term_put_tuple_element(result_tuple, 1, result);
    term_put_tuple_element(result_tuple, 2, rest);
    return result_tuple;
}

static term nif_unicode_characters_to_binary(Context *ctx, int argc, term argv[])
{
    enum CharDataEncoding in_encoding = UTF8Encoding;
    enum CharDataEncoding out_encoding = UTF8Encoding;
    bool has_in_encoding = argc > 1;
    bool has_out_encoding = argc == 3;
    if (has_in_encoding) {
        term in_encoding_atom = argv[1];
        if (UNLIKELY(!encoding_from_atom(in_encoding_atom, &in_encoding))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }
    if (has_out_encoding) {
        term out_encoding_atom = argv[2];
        if (UNLIKELY(!encoding_from_atom(out_encoding_atom, &out_encoding))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }
    size_t len;
    size_t rest_size;
    enum UnicodeConversionResult conv_result = interop_chardata_to_bytes_size(argv[0], &len, &rest_size, in_encoding, out_encoding);
    if (UNLIKELY(conv_result == UnicodeMemoryAllocFail)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (UNLIKELY(conv_result == UnicodeBadArg)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    size_t needed_terms = term_binary_heap_size(len);
    if (UNLIKELY(conv_result == UnicodeError || conv_result == UnicodeIncompleteTransform)) {
        needed_terms += TUPLE_SIZE(3) + rest_size;
    }
    if (UNLIKELY(conv_result == UnicodeBadArg)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, needed_terms, 1, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term result = term_create_uninitialized_binary(len, &ctx->heap, ctx->global);
    uint8_t *binary_data = (uint8_t *) term_binary_data(result);
    term rest;
    conv_result = interop_chardata_to_bytes(argv[0], binary_data, &rest, in_encoding, out_encoding, &ctx->heap);
    if (UNLIKELY(conv_result == UnicodeMemoryAllocFail)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (LIKELY(conv_result == UnicodeOk)) {
        return result;
    }
    term result_tuple = term_alloc_tuple(3, &ctx->heap);
    term_put_tuple_element(result_tuple, 0, conv_result == UnicodeError ? ERROR_ATOM : INCOMPLETE_ATOM);
    term_put_tuple_element(result_tuple, 1, result);
    term_put_tuple_element(result_tuple, 2, rest);
    return result_tuple;
}

static term nif_erlang_lists_subtract(Context *ctx, int argc, term argv[])
{
    UNUSED(argc)

    term list1 = argv[0];
    term list2 = argv[1];

    VALIDATE_VALUE(list1, term_is_list);
    VALIDATE_VALUE(list2, term_is_list);

    int proper;
    int len = term_list_length(list1, &proper);
    if (UNLIKELY(!proper)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int proper2;
    term_list_length(list2, &proper2);
    if (UNLIKELY(!proper2)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (term_is_nil(list1)) {
        return term_nil();
    }

    if (term_is_nil(list2)) {
        return list1;
    }

    term *cons = malloc(len * sizeof(term));
    if (IS_NULL_PTR(cons)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    int i = 0;
    term list = list1;

    while (!term_is_nil(list)) {
        cons[i] = list;
        list = term_get_list_tail(list);
        i++;
    }

    int last_filtered_idx = -1;

    while (!term_is_nil(list2)) {
        term to_nullify = term_get_list_head(list2);

        for (int i = 0; i < len; i++) {
            if (term_is_invalid_term(cons[i])) {
                continue;
            }
            term item = term_get_list_head(cons[i]);
            TermCompareResult cmp_result = term_compare(to_nullify, item, TermCompareExact, ctx->global);

            if (UNLIKELY(cmp_result == TermCompareMemoryAllocFail)) {
                free(cons);
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            if (cmp_result == TermEquals) {
                if (last_filtered_idx < i) {
                    last_filtered_idx = i;
                }
                cons[i] = term_invalid_term();
                break;
            }
        }
        list2 = term_get_list_tail(list2);
    }

    if (last_filtered_idx == -1) {
        free(cons);
        return list1;
    }

    term result;
    if (last_filtered_idx < len - 1) {
        // GC including new tail which is at last_filtered_idx + 1 (last_filtered_idx was filtered)
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, (last_filtered_idx + 1) * CONS_SIZE, last_filtered_idx + 2, cons, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            free(cons);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        result = cons[last_filtered_idx + 1];
    } else {
        // if last_filtered_idx == len -1, tail is nil
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, (last_filtered_idx + 1) * CONS_SIZE, last_filtered_idx, cons, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            free(cons);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        result = term_nil();
    }

    for (int i = last_filtered_idx - 1; i >= 0; i--) {
        if (!term_is_invalid_term(cons[i])) {
            term item = term_get_list_head(cons[i]);
            result = term_list_prepend(item, result, &ctx->heap);
        }
    }

    free(cons);
    return result;
}

static term nif_lists_flatten(Context *ctx, int argc, term argv[])
{
    UNUSED(argc)

    // Compute resulting list length, as well as the length of the reusable tail
    size_t result_len = 0;
    size_t tail_len = 0;
    term list = argv[0];

    if (term_is_nil(list)) {
        return list;
    }

    if (UNLIKELY(!term_is_nonempty_list(list))) {
        RAISE_ERROR(FUNCTION_CLAUSE_ATOM);
    }

    struct TempStack temp_stack;
    if (UNLIKELY(temp_stack_init(&temp_stack) != TempStackOk)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (UNLIKELY(temp_stack_push(&temp_stack, list) != TempStackOk)) {
        temp_stack_destroy(&temp_stack);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    while (!temp_stack_is_empty(&temp_stack)) {
        term t = temp_stack_pop(&temp_stack);

        tail_len = 0;

        do {
            term t_head = term_get_list_head(t);
            term t_tail = term_get_list_tail(t);
            // OTP rejects improper tails with function_clause.
            if (!term_is_list(t_tail)) {
                temp_stack_destroy(&temp_stack);
                RAISE_ERROR(FUNCTION_CLAUSE_ATOM);
            }

            if (term_is_nonempty_list(t_head)) {
                tail_len = 0;
                if (term_is_nonempty_list(t_tail)) {
                    if (UNLIKELY(temp_stack_push(&temp_stack, t_tail) != TempStackOk)) {
                        temp_stack_destroy(&temp_stack);
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                }
                t = t_head;
            } else {
                if (term_is_nil(t_head)) {
                    tail_len = 0;
                } else {
                    result_len++;
                    tail_len++;
                }
                t = t_tail;
            }
        } while (!term_is_nil(t));
    }

    // Allocate flattened list and build it.
    if (result_len > tail_len) {
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, CONS_SIZE * (result_len - tail_len), 1, &list, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            temp_stack_destroy(&temp_stack);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
    }

    term result = term_nil();
    term *prev_term = NULL;

    if (UNLIKELY(temp_stack_push(&temp_stack, list) != TempStackOk)) {
        temp_stack_destroy(&temp_stack);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    while (!temp_stack_is_empty(&temp_stack)) {
        term t = temp_stack_pop(&temp_stack);

        do {
            term t_head = term_get_list_head(t);
            term t_tail = term_get_list_tail(t);
            if (term_is_nonempty_list(t_head)) {
                if (term_is_nonempty_list(t_tail)) {
                    if (UNLIKELY(temp_stack_push(&temp_stack, t_tail) != TempStackOk)) {
                        temp_stack_destroy(&temp_stack);
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                }
                t = t_head;
            } else {
                if (!term_is_nil(t_head)) {
                    // Append the tail of original list
                    if (result_len == tail_len) {
                        if (prev_term) {
                            prev_term[0] = t;
                        } else {
                            result = t;
                        }
                        break;
                    }

                    // NOLINT(allocations-without-ensure-free) ensure_free was called when result_len > tail_len, and this path is only reached in that case
                    term *new_list_item = term_list_alloc(&ctx->heap);
                    if (prev_term) {
                        prev_term[0] = term_list_from_list_ptr(new_list_item);
                    } else {
                        result = term_list_from_list_ptr(new_list_item);
                    }
                    prev_term = new_list_item;
                    new_list_item[0] = term_nil();
                    new_list_item[1] = t_head;

                    result_len--;
                }
                t = t_tail;
            }
        } while (!term_is_nil(t));
    }

    temp_stack_destroy(&temp_stack);
    return result;
}

static term nif_lists_member(Context *ctx, int argc, term argv[])
{
    UNUSED(argc)
    term elem = argv[0];
    term list = argv[1];

    while (term_is_nonempty_list(list)) {
        term head = term_get_list_head(list);

        TermCompareResult cmp_result = term_compare(head, elem, TermCompareExact, ctx->global);

        if (cmp_result == TermEquals) {
            return TRUE_ATOM;
        }

        if (UNLIKELY(cmp_result == TermCompareMemoryAllocFail)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        list = term_get_list_tail(list);
    }

    VALIDATE_VALUE(list, term_is_nil);

    return FALSE_ATOM;
}

static term nif_lists_keymember(Context *ctx, int argc, term argv[])
{
    term result = nif_lists_keyfind(ctx, argc, argv);
    if (UNLIKELY(term_is_invalid_term(result))) {
        return result;
    }
    return result == FALSE_ATOM ? FALSE_ATOM : TRUE_ATOM;
}

static term nif_lists_keyfind(Context *ctx, int argc, term argv[])
{
    UNUSED(argc)
    term key = argv[0];
    term n = argv[1];
    term tuple_list = argv[2];

    VALIDATE_VALUE(n, term_is_integer);

    avm_int_t n_pos = term_to_int(n);

    if (n_pos <= 0) {
        RAISE_ERROR(BADARG_ATOM);
    }

    // OTP's immediate-integer key fast path compares float fields after a
    // binary64 conversion, even when rounding differs from general equality.
    bool integer_key = term_is_int(key);
    double float_key = integer_key ? (double) term_to_int(key) : 0.0;

    while (term_is_nonempty_list(tuple_list)) {
        term tuple = term_get_list_head(tuple_list);

        if (!term_is_tuple(tuple)) {
            tuple_list = term_get_list_tail(tuple_list);
            continue;
        }

        int tuple_size = term_get_tuple_arity(tuple);

        if (n_pos > tuple_size) {
            tuple_list = term_get_list_tail(tuple_list);
            continue;
        }

        term nth_element = term_get_tuple_element(tuple, n_pos - 1);

        if (integer_key && term_is_float(nth_element)) {
            if ((double) term_to_float(nth_element) == float_key) {
                return tuple;
            }
        } else {
            TermCompareResult cmp_result = term_compare(nth_element, key, TermCompareNoOpts, ctx->global);
            if (cmp_result == TermEquals) {
                return tuple;
            }
            if (UNLIKELY(cmp_result == TermCompareMemoryAllocFail)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
        }

        tuple_list = term_get_list_tail(tuple_list);
    }

    VALIDATE_VALUE(tuple_list, term_is_nil);

    return FALSE_ATOM;
}

enum BitstringFoldResult
{
    BitstringFoldOk,
    BitstringFoldMemoryAllocFail,
    BitstringFoldBadArg,
    BitstringFoldSystemLimit
};

static enum BitstringFoldResult fold_bitstring_append(term t, uint8_t *dst, size_t *bits)
{
    size_t n = term_bit_size(t);
    // The list may reference the same large bitstring several times, so the
    // total can overflow even for a short list.
    if (UNLIKELY(n > SIZE_MAX - *bits)) {
        return BitstringFoldSystemLimit;
    }
    if (dst && n != 0) {
        bitstring_copy_bits(dst, *bits, (const uint8_t *) term_binary_data(t), n);
    }
    *bits += n;
    return BitstringFoldOk;
}

// Walks a list of bytes and bitstrings, measuring it in bits and, when dst is
// not NULL, copying it there. Bytes are only accepted as list elements, while
// an improper tail may be a bitstring: `[1 | <<2>>]' is valid but `[1 | 2]' is
// not.
static enum BitstringFoldResult fold_bitstring_list(term t, uint8_t *dst, size_t *total_bits)
{
    size_t bits = 0;
    struct TempStack temp_stack;
    if (UNLIKELY(temp_stack_init(&temp_stack) != TempStackOk)) {
        return BitstringFoldMemoryAllocFail;
    }
    // t is always in tail position here: the stack holds the tails of the
    // lists we descended into, and they are resumed in tail position too.
    for (;;) {
        if (term_is_nonempty_list(t)) {
            term head = term_get_list_head(t);
            if (term_is_integer(head)) {
                avm_int_t value = term_to_int(head);
                if (UNLIKELY(value < 0 || value > UCHAR_MAX)) {
                    temp_stack_destroy(&temp_stack);
                    return BitstringFoldBadArg;
                }
                if (dst) {
                    uint8_t byte = (uint8_t) value;
                    bitstring_copy_bits(dst, bits, &byte, 8);
                }
                // A list of integers long enough to overflow `bits` cannot be
                // built: its cons cells alone would not fit in memory. Only
                // the bitstring case needs an overflow check.
                bits += 8;
            } else if (term_is_bitstring(head)) {
                enum BitstringFoldResult result = fold_bitstring_append(head, dst, &bits);
                if (UNLIKELY(result != BitstringFoldOk)) {
                    temp_stack_destroy(&temp_stack);
                    return result;
                }
            } else if (term_is_list(head)) {
                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_list_tail(t)) != TempStackOk)) {
                    temp_stack_destroy(&temp_stack);
                    return BitstringFoldMemoryAllocFail;
                }
                t = head;
                continue;
            } else {
                temp_stack_destroy(&temp_stack);
                return BitstringFoldBadArg;
            }
            t = term_get_list_tail(t);
        } else if (term_is_bitstring(t)) {
            enum BitstringFoldResult result = fold_bitstring_append(t, dst, &bits);
            if (UNLIKELY(result != BitstringFoldOk)) {
                temp_stack_destroy(&temp_stack);
                return result;
            }
            if (temp_stack_is_empty(&temp_stack)) {
                break;
            }
            t = temp_stack_pop(&temp_stack);
        } else if (term_is_nil(t)) {
            if (temp_stack_is_empty(&temp_stack)) {
                break;
            }
            t = temp_stack_pop(&temp_stack);
        } else {
            temp_stack_destroy(&temp_stack);
            return BitstringFoldBadArg;
        }
    }
    temp_stack_destroy(&temp_stack);
    *total_bits = bits;
    return BitstringFoldOk;
}

static term nif_erlang_list_to_bitstring_1(Context *ctx, int argc, term argv[])
{
    VALIDATE_VALUE(argv[0], term_is_list);

    size_t total_bits;
    enum BitstringFoldResult result = fold_bitstring_list(argv[0], NULL, &total_bits);
    if (UNLIKELY(result != BitstringFoldOk)) {
        RAISE_ERROR(result == BitstringFoldBadArg
                ? BADARG_ATOM
                : (result == BitstringFoldSystemLimit ? SYSTEM_LIMIT_ATOM : OUT_OF_MEMORY_ATOM));
    }

    size_t whole_bytes = total_bits / 8;
    uint8_t trailing_bits = (uint8_t) (total_bits % 8);
    size_t alloc_bytes = whole_bytes + (trailing_bits != 0 ? 1 : 0);
    if (UNLIKELY(alloc_bytes > TERM_MAX_BINARY_SIZE)) {
        RAISE_ERROR(SYSTEM_LIMIT_ATOM);
    }
    size_t heap_size = term_binary_heap_size(alloc_bytes)
        + (trailing_bits != 0 ? TERM_BOXED_SUB_BINARY_SIZE : 0);
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_size, argc, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term bin = term_create_empty_binary(alloc_bytes, &ctx->heap, ctx->global);
    if (UNLIKELY(term_is_invalid_term(bin))) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (total_bits != 0) {
        result = fold_bitstring_list(argv[0], (uint8_t *) term_binary_data(bin), &total_bits);
        if (UNLIKELY(result != BitstringFoldOk)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
    }
    if (trailing_bits != 0) {
        return term_alloc_sub_binary_bits(bin, 0, whole_bytes, trailing_bits, &ctx->heap);
    }
    return bin;
}

#ifndef WITH_ZLIB
static uint32_t crc32_uint(uint32_t crc, const uint8_t *data, size_t len)
{
    crc = ~crc;
    for (size_t i = 0; i < len; i++) {
        crc ^= data[i];
        for (int j = 0; j < 8; j++) {
            crc = (crc >> 1) ^ (0xEDB88320 & -(crc & 1));
        }
    }
    return ~crc;
}

static uint32_t crc32_combine_uint(uint32_t crc1, uint32_t crc2, size_t len2)
{
    uint32_t even[32];
    uint32_t odd[32];

    if (len2 == 0) {
        return crc1;
    }

    odd[0] = 0xEDB88320;
    uint32_t row = 1;
    for (int n = 1; n < 32; n++) {
        odd[n] = row;
        row <<= 1;
    }

    for (int n = 0; n < 32; n++) {
        even[n] = 0;
        for (int k = 0; k < 32; k++) {
            if (odd[n] & ((uint32_t) 1 << k)) {
                even[n] ^= odd[k];
            }
        }
    }

    for (int n = 0; n < 32; n++) {
        odd[n] = 0;
        for (int k = 0; k < 32; k++) {
            if (even[n] & ((uint32_t) 1 << k)) {
                odd[n] ^= even[k];
            }
        }
    }

    do {
        for (int n = 0; n < 32; n++) {
            even[n] = 0;
            for (int k = 0; k < 32; k++) {
                if (odd[n] & ((uint32_t) 1 << k)) {
                    even[n] ^= odd[k];
                }
            }
        }
        if (len2 & 1) {
            uint32_t tmp = 0;
            for (int k = 0; k < 32; k++) {
                if (crc1 & ((uint32_t) 1 << k)) {
                    tmp ^= even[k];
                }
            }
            crc1 = tmp;
        }
        len2 >>= 1;

        if (len2 == 0) {
            break;
        }

        for (int n = 0; n < 32; n++) {
            odd[n] = 0;
            for (int k = 0; k < 32; k++) {
                if (even[n] & ((uint32_t) 1 << k)) {
                    odd[n] ^= even[k];
                }
            }
        }
        if (len2 & 1) {
            uint32_t tmp = 0;
            for (int k = 0; k < 32; k++) {
                if (crc1 & ((uint32_t) 1 << k)) {
                    tmp ^= odd[k];
                }
            }
            crc1 = tmp;
        }
        len2 >>= 1;
    } while (len2 != 0);

    return crc1 ^ crc2;
}
#endif

static term nif_erlang_crc32(Context *ctx, int argc, term argv[])
{
    uint32_t old_crc_val = 0;
    term data;

    if (argc == 2) {
        term old_crc_term = argv[0];
        VALIDATE_VALUE(old_crc_term, term_is_uint32);
        old_crc_val = term_to_uint32(old_crc_term);
        data = argv[1];
    } else {
        data = argv[0];
    }

    const void *data_ptr;
    size_t data_size;
    char *alloc_ptr = NULL;

    if (LIKELY(term_is_binary(data))) {
        data_ptr = term_binary_data(data);
        data_size = term_binary_size(data);

    } else if (LIKELY(term_is_list(data) || term_is_nil(data))) {
        char *buf = NULL;
        term status = iolist_to_buffer(data, &buf, &data_size);
        if (UNLIKELY(status != OK_ATOM)) {
            RAISE_ERROR(status);
        }
        data_ptr = buf;
        alloc_ptr = buf;

    } else {
        RAISE_ERROR(BADARG_ATOM);
    }

    uint32_t crc = old_crc_val;
    if (data_size > 0) {
#ifdef WITH_ZLIB
        uLong zcrc = old_crc_val;
        const Bytef *p = (const Bytef *) data_ptr;
        size_t remaining = data_size;

        while (remaining > UINT_MAX) {
            zcrc = crc32(zcrc, p, UINT_MAX);
            p += UINT_MAX;
            remaining -= UINT_MAX;
        }
        crc = (uint32_t) crc32(zcrc, p, (uInt) remaining);
#else
        crc = crc32_uint(old_crc_val, data_ptr, data_size);
#endif
    }
    free(alloc_ptr);

    return make_maybe_boxed_int64(ctx, crc);
}

static term nif_erlang_crc32_combine_3(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term crc1_term = argv[0];
    term crc2_term = argv[1];
    term size2_term = argv[2];

    VALIDATE_VALUE(crc1_term, term_is_uint32);
    VALIDATE_VALUE(crc2_term, term_is_uint32);
    uint32_t crc1_val = term_to_uint32(crc1_term);
    uint32_t crc2_val = term_to_uint32(crc2_term);

    VALIDATE_VALUE(size2_term, term_is_uint32);
    uint32_t size2_val = term_to_uint32(size2_term);
#ifdef WITH_ZLIB
    uLong crc = crc32_combine(crc1_val, crc2_val, (z_off_t) size2_val);
#else
    uint32_t crc = crc32_combine_uint(crc1_val, crc2_val, size2_val);
#endif

    return make_maybe_boxed_int64(ctx, crc);
}

static term nif_erlang_alias(Context *ctx, int argc, term argv[])
{
    // The reply option reuses the reply_demonitor machinery: with no monitor to remove, the alias
    // is deactivated when the first message via it is delivered.
    context_monitor_alias_type_t alias_type = ContextMonitorAliasExplicitUnalias;
    if (argc == 1) {
        term opts = argv[0];
        VALIDATE_VALUE(opts, term_is_list);
        while (term_is_nonempty_list(opts)) {
            term option = term_get_list_head(opts);
            if (option == EXPLICIT_UNALIAS_ATOM) {
                alias_type = ContextMonitorAliasExplicitUnalias;
            } else if (option == REPLY_ATOM) {
                alias_type = ContextMonitorAliasReplyDemonitor;
            } else if (UNLIKELY(option == PRIORITY_ATOM)) {
                RAISE_ERROR(UNSUPPORTED_ATOM);
            } else {
                RAISE_ERROR(BADARG_ATOM);
            }
            opts = term_get_list_tail(opts);
        }
        if (UNLIKELY(!term_is_nil(opts))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    if (UNLIKELY(memory_ensure_free_opt(ctx, TERM_BOXED_REFERENCE_PROCESS_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    RefData ref_data = { .ref_ticks = globalcontext_get_ref_ticks(ctx->global), .process_id = ctx->process_id };
    term process_ref = term_from_ref_data(&ref_data, &ctx->heap);
    struct Monitor *monitor = monitor_alias_new(ref_data.ref_ticks, alias_type);
    if (IS_NULL_PTR(monitor)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    context_add_monitor(ctx, monitor, false);
    return process_ref;
}

static term nif_erlang_unalias(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term process_ref = argv[0];
    VALIDATE_VALUE(process_ref, term_is_reference);
    if (UNLIKELY(!term_is_local_reference(process_ref))) {
        // An external reference cannot be an alias of the calling process: return false like
        // OTP, instead of raising badarg.
        return FALSE_ATOM;
    }
    uint64_t ref_ticks = term_to_ref_ticks(process_ref);

    struct MonitorAlias *alias = context_find_alias(ctx, ref_ticks);
    if (IS_NULL_PTR(alias)) {
        return FALSE_ATOM;
    } else {
        context_unalias(ctx, alias);
        return TRUE_ATOM;
    }
}

#ifdef WITH_ZLIB
static term nif_zlib_compress_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc)

    char *input_buf = NULL;
    size_t input_size = 0;
    char *alloc_ptr = NULL;

    term input = argv[0];
    if (LIKELY(term_is_list(input))) {
        term status = iolist_to_buffer(input, &input_buf, &input_size);
        if (UNLIKELY(status != OK_ATOM)) {
            RAISE_ERROR(status);
        }

        bool allocated = input_size > 0;
        if (allocated) {
            alloc_ptr = input_buf;
        } else {
            input_buf = "";
            input_size = 0;
        }
    } else if (LIKELY(term_is_binary(input))) {
        input_buf = (char *) term_binary_data(input);
        input_size = term_binary_size(input);
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }

    // to_allocate is an upper bound for compression size
    // changes to actual size after calling compress
    uLong to_allocate = compressBound(input_size);
    // TODO: use `to_allocate` binary directly instead of allocating a buffer
    // Currently not possible, there's no way to shrink backing buffer for the binary
    Bytef *output_buf = malloc(to_allocate);
    if (IS_NULL_PTR(output_buf)) {
        free(alloc_ptr);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    int z_ret = compress(output_buf, &to_allocate, (const Bytef *) input_buf, input_size);
    free(alloc_ptr);
    if (UNLIKELY(z_ret != Z_OK)) {
        free(output_buf);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    if (UNLIKELY(memory_ensure_free(ctx, term_binary_heap_size(to_allocate)) != MEMORY_GC_OK)) {
        free(output_buf);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term bin_res = term_from_literal_binary(output_buf, to_allocate, &ctx->heap, ctx->global);

    free(output_buf);
    return bin_res;
}
#endif
#ifndef WITH_ZLIB
static term nif_zlib_compress_1(Context *ctx, int argc, term argv[])
{
    UNUSED(argc)
    UNUSED(argv)
    UNUSED(ctx)
    fprintf(stderr, "Error: zlib library needed to use zlib:compress/1\n");
    RAISE_ERROR(UNDEFINED_ATOM);
}
#endif

//
// MAINTENANCE NOTE: Exception handling for fp operations using math
// error handling is designed to be thread-safe, as errors are specified
// to be stored as thread-local data.  The maybe_clear_exception and
// clear_exception functions must ONLY be called within the execution
// extent of a single Nif call, in order to guarantee thread-safety.
//

typedef avm_float_t (*unary_math_f)(avm_float_t x);
typedef avm_float_t (*binary_math_f)(avm_float_t x, avm_float_t y);

static void maybe_clear_exceptions(void)
{
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
    feclearexcept(FE_DIVBYZERO | FE_INVALID);
#endif
}

static term get_exception(avm_float_t f)
{
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
    UNUSED(f)
    if (fetestexcept(FE_DIVBYZERO | FE_INVALID)) {
        return BADARITH_ATOM;
    } else {
        return OK_ATOM;
    }
#else
    return !isfinite(f) ? BADARITH_ATOM : OK_ATOM;
#endif
}

static term math_unary_op(Context *ctx, term x_term, unary_math_f f)
{
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
#endif
    avm_float_t x = term_conv_to_float(x_term);
    maybe_clear_exceptions();
    avm_float_t y = f(x);
    term exception = get_exception(y);
    if (exception != OK_ATOM) {
        return exception;
    }

    if (UNLIKELY(memory_ensure_free_opt(ctx, FLOAT_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        return OUT_OF_MEMORY_ATOM;
    }
    return term_from_float(y, &ctx->heap);
}

static term math_binary_op(Context *ctx, term x_term, term y_term, binary_math_f f)
{
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
#endif
    avm_float_t x = term_conv_to_float(x_term);
    avm_float_t y = term_conv_to_float(y_term);
    maybe_clear_exceptions();
    avm_float_t z = f(x, y);
    term exception = get_exception(z);
    if (exception != OK_ATOM) {
        return exception;
    }

    if (UNLIKELY(memory_ensure_free_opt(ctx, FLOAT_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        return OUT_OF_MEMORY_ATOM;
    }
    return term_from_float(z, &ctx->heap);
}

#ifdef AVM_USE_SINGLE_PRECISION
#define MATH_OP_FUNCTION_NAME(moniker) moniker##f
#else
#define MATH_OP_FUNCTION_NAME(moniker) moniker
#endif

#define DEFINE_UNARY_MATH_OP(moniker)                                   \
    static avm_float_t math_##moniker(avm_float_t x)                    \
    {                                                                   \
        return MATH_OP_FUNCTION_NAME(moniker)(x);                       \
    }                                                                   \
                                                                        \
    static term nif_math_##moniker(Context *ctx, int argc, term argv[]) \
    {                                                                   \
        UNUSED(argc);                                                   \
        VALIDATE_VALUE(argv[0], term_is_number);                        \
        term t = math_unary_op(ctx, argv[0], math_##moniker);           \
        if (term_is_atom(t)) {                                          \
            RAISE_ERROR(t);                                             \
        } else {                                                        \
            return t;                                                   \
        }                                                               \
    }

#define DEFINE_BINARY_MATH_OP(moniker)                                  \
    static avm_float_t math_##moniker(avm_float_t x, avm_float_t y)     \
    {                                                                   \
        return MATH_OP_FUNCTION_NAME(moniker)(x, y);                    \
    }                                                                   \
                                                                        \
    static term nif_math_##moniker(Context *ctx, int argc, term argv[]) \
    {                                                                   \
        UNUSED(argc);                                                   \
        VALIDATE_VALUE(argv[0], term_is_number);                        \
        VALIDATE_VALUE(argv[1], term_is_number);                        \
        term t = math_binary_op(ctx, argv[0], argv[1], math_##moniker); \
        if (term_is_atom(t)) {                                          \
            RAISE_ERROR(t);                                             \
        } else {                                                        \
            return t;                                                   \
        }                                                               \
    }

DEFINE_UNARY_MATH_OP(cos)
DEFINE_UNARY_MATH_OP(acos)
DEFINE_UNARY_MATH_OP(acosh)
DEFINE_UNARY_MATH_OP(asin)
DEFINE_UNARY_MATH_OP(asinh)
DEFINE_UNARY_MATH_OP(atan)
DEFINE_BINARY_MATH_OP(atan2)
DEFINE_UNARY_MATH_OP(atanh)
DEFINE_UNARY_MATH_OP(ceil)
DEFINE_UNARY_MATH_OP(cosh)
DEFINE_UNARY_MATH_OP(exp)
DEFINE_UNARY_MATH_OP(floor)
DEFINE_BINARY_MATH_OP(fmod)
DEFINE_UNARY_MATH_OP(log)
DEFINE_UNARY_MATH_OP(log10)
DEFINE_UNARY_MATH_OP(log2)
DEFINE_BINARY_MATH_OP(pow)
DEFINE_UNARY_MATH_OP(sin)
DEFINE_UNARY_MATH_OP(sinh)
DEFINE_UNARY_MATH_OP(sqrt)
DEFINE_UNARY_MATH_OP(tan)
DEFINE_UNARY_MATH_OP(tanh)
