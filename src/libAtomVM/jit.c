/*
 * This file is part of AtomVM.
 *
 * Copyright 2025 Paul Guyot <pguyot@kallisys.net>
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

#include "jit.h"
#include "memory.h"

#ifndef AVM_NO_JIT

#include "bif.h"
#include "bitstring.h"
#include "context.h"
#include "debug.h"
#include "defaultatoms.h"
#include "dist_nifs.h"
#include "module.h"
#include "nifs.h"
#include "scheduler.h"
#include "stacktrace.h"
#include "term.h"
#include "utils.h"

#include <math.h>
#include <stddef.h>
#ifndef AVM_NO_JIT_DWARF
#include <stdlib.h>
#include <string.h>

#if TERM_BYTES == 4
// ELF32 structures
typedef struct
{
    unsigned char e_ident[16];
    uint16_t e_type;
    uint16_t e_machine;
    uint32_t e_version;
    uint32_t e_entry;
    uint32_t e_phoff;
    uint32_t e_shoff;
    uint32_t e_flags;
    uint16_t e_ehsize;
    uint16_t e_phentsize;
    uint16_t e_phnum;
    uint16_t e_shentsize;
    uint16_t e_shnum;
    uint16_t e_shstrndx;
} Elf_Ehdr;

typedef struct
{
    uint32_t sh_name;
    uint32_t sh_type;
    uint32_t sh_flags;
    uint32_t sh_addr;
    uint32_t sh_offset;
    uint32_t sh_size;
    uint32_t sh_link;
    uint32_t sh_info;
    uint32_t sh_addralign;
    uint32_t sh_entsize;
} Elf_Shdr;

#elif TERM_BYTES == 8
// ELF64 structures
typedef struct
{
    unsigned char e_ident[16];
    uint16_t e_type;
    uint16_t e_machine;
    uint32_t e_version;
    uint64_t e_entry;
    uint64_t e_phoff;
    uint64_t e_shoff;
    uint32_t e_flags;
    uint16_t e_ehsize;
    uint16_t e_phentsize;
    uint16_t e_phnum;
    uint16_t e_shentsize;
    uint16_t e_shnum;
    uint16_t e_shstrndx;
} Elf_Ehdr;

typedef struct
{
    uint32_t sh_name;
    uint32_t sh_type;
    uint64_t sh_flags;
    uint64_t sh_addr;
    uint64_t sh_offset;
    uint64_t sh_size;
    uint32_t sh_link;
    uint32_t sh_info;
    uint64_t sh_addralign;
    uint64_t sh_entsize;
} Elf_Shdr;

#else
#error TERM_BYTES should be 4 or 8
#endif

// ELF symbol type extraction
#define ELF_ST_TYPE(info) ((info) &0xf)

#endif

// #define ENABLE_TRACE
#include "trace.h"

// Verify matching atom index in default_atoms.hrl
_Static_assert(OK_ATOM_INDEX == 2, "OK_ATOM_INDEX is 2 in libs/jit/src/default_atoms.hrl ");
_Static_assert(ERROR_ATOM_INDEX == 3, "ERROR_ATOM_INDEX is 3 in libs/jit/src/default_atoms.hrl ");
_Static_assert(BADARG_ATOM_INDEX == 4, "BADARG_ATOM_INDEX is 4 in libs/jit/src/default_atoms.hrl ");
_Static_assert(BADARITH_ATOM_INDEX == 5, "BADARITH_ATOM_INDEX is 5 in libs/jit/src/default_atoms.hrl ");
_Static_assert(BADFUN_ATOM_INDEX == 6, "BADFUN_ATOM_INDEX is 6 in libs/jit/src/default_atoms.hrl ");
_Static_assert(FUNCTION_CLAUSE_ATOM_INDEX == 7, "FUNCTION_CLAUSE_ATOM_INDEX is 7 in libs/jit/src/default_atoms.hrl ");
_Static_assert(TRY_CLAUSE_ATOM_INDEX == 8, "TRY_CLAUSE_ATOM_INDEX is 8 in libs/jit/src/default_atoms.hrl ");
_Static_assert(OUT_OF_MEMORY_ATOM_INDEX == 9, "OUT_OF_MEMORY_ATOM_INDEX is 9 in libs/jit/src/default_atoms.hrl ");
_Static_assert(BADMATCH_ATOM_INDEX == 10, "BADMATCH_ATOM_INDEX is 10 in libs/jit/src/default_atoms.hrl ");
_Static_assert(CASE_CLAUSE_ATOM_INDEX == 11, "CASE_CLAUSE_ATOM_INDEX is 11 in libs/jit/src/default_atoms.hrl ");
_Static_assert(IF_CLAUSE_ATOM_INDEX == 12, "IF_CLAUSE_ATOM_INDEX is 12 in libs/jit/src/default_atoms.hrl ");
_Static_assert(THROW_ATOM_INDEX == 13, "THROW_ATOM_INDEX is 13 in libs/jit/src/default_atoms.hrl ");
_Static_assert(UNSUPPORTED_ATOM_INDEX == 14, "UNSUPPORTED_ATOM_INDEX is 14 in libs/jit/src/default_atoms.hrl ");
_Static_assert(ALL_ATOM_INDEX == 15, "ALL_ATOM_INDEX is 15 in libs/jit/src/default_atoms.hrl ");
_Static_assert(LOWERCASE_EXIT_ATOM_INDEX == 16, "LOWERCASE_EXIT_ATOM_INDEX is 16 in libs/jit/src/default_atoms.hrl ");
_Static_assert(BADRECORD_ATOM_INDEX == 17, "BADRECORD_ATOM_INDEX is 17 in libs/jit/src/default_atoms.hrl ");
_Static_assert(SYSTEM_LIMIT_ATOM_INDEX == 18, "SYSTEM_LIMIT_ATOM_INDEX is 18 in libs/jit/src/default_atoms.hrl ");
_Static_assert(EXTERNAL_ATOM_INDEX == 19, "EXTERNAL_ATOM_INDEX is 19 in libs/jit/src/default_atoms.hrl ");

// Verify n_words constants in primitives.hrl
_Static_assert(
    CALL_EXT_NO_DEALLOC == -1, "CALL_EXT_NO_DEALLOC is -1 in libs/jit/src/primitives.hrl");
_Static_assert(
    CALL_EXT_NO_DEALLOC_MFA == -2, "CALL_EXT_NO_DEALLOC_MFA is -2 in libs/jit/src/primitives.hrl");

// Verify offsets in jit_x86_64.erl
#if JIT_ARCH_TARGET == JIT_ARCH_X86_64 || JIT_ARCH_TARGET == JIT_ARCH_AARCH64 || JIT_ARCH_TARGET == JIT_ARCH_RISCV64
_Static_assert(offsetof(Context, e) == 0x28, "ctx->e is 0x28 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(Context, x) == 0x30, "ctx->x is 0x30 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(Context, cp) == 0xB8, "ctx->cp is 0xB8 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(Context, fr) == 0xC0, "ctx->fr is 0xC0 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(Context, bs) == 0xC8, "ctx->bs is 0xC8 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(Context, bs_offset) == 0xD0, "ctx->bs_offset is 0xD0 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");

_Static_assert(offsetof(JITState, module) == 0x0, "jit_state->module is 0x0 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(JITState, continuation) == 0x8, "jit_state->continuation is 0x8 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(JITState, remaining_reductions) == 0x10, "jit_state->remaining_reductions is 0x10 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
#elif JIT_ARCH_TARGET == JIT_ARCH_ARMV6M || JIT_ARCH_TARGET == JIT_ARCH_ARM32 || JIT_ARCH_TARGET == JIT_ARCH_RISCV32 || JIT_ARCH_TARGET == JIT_ARCH_WASM32 || JIT_ARCH_TARGET == JIT_ARCH_XTENSA
_Static_assert(offsetof(Context, e) == 0x14, "ctx->e is 0x14 in 32-bit backends");
_Static_assert(offsetof(Context, x) == 0x18, "ctx->x is 0x18 in 32-bit backends");
_Static_assert(offsetof(Context, cp) == 0x5C, "ctx->cp is 0x5C in 32-bit backends");
_Static_assert(offsetof(Context, fr) == 0x60, "ctx->fr is 0x60 in 32-bit backends");
_Static_assert(offsetof(Context, bs) == 0x64, "ctx->bs is 0x64 in 32-bit backends");
_Static_assert(offsetof(Context, bs_offset) == 0x68, "ctx->bs_offset is 0x68 in 32-bit backends");

_Static_assert(offsetof(JITState, module) == 0x0, "jit_state->module is 0x0 in 32-bit backends");
_Static_assert(offsetof(JITState, continuation) == 0x4, "jit_state->continuation is 0x4 in 32-bit backends");
_Static_assert(offsetof(JITState, remaining_reductions) == 0x8, "jit_state->remaining_reductions is 0x8 in 32-bit backends");
#if JIT_ARCH_TARGET == JIT_ARCH_XTENSA
_Static_assert(offsetof(JITState, code_base) == 0xC, "jit_state->code_base is 0xC in jit/src/jit_xtensa.erl");
#endif

#else
#error Unknown jit target
#endif

#ifdef AVM_USE_SINGLE_PRECISION
_Static_assert(sizeof(avm_float_t) == 0x4, "sizeof(avm_float_t) is 0x4 for single precision");
#else
_Static_assert(sizeof(avm_float_t) == 0x8, "sizeof(avm_float_t) is 0x8 for double precision");
#endif

// Convert a label number to a continuation value for jit_state->continuation.
// For WASM (JIT_JUMPTABLE_IS_DATA), stores (label + 1) encoding that the
// dispatch loop converts to a function pointer.
// For other archs, stores the actual function pointer directly.
#ifdef JIT_JUMPTABLE_IS_DATA
#define JIT_CONTINUATION_FOR_LABEL(mod, label) ((NativeContinuation) ((label) + 1))
#else
#define JIT_CONTINUATION_FOR_LABEL(mod, label) module_get_native_entry_point(mod, label)
#endif

#define PROCESS_MAYBE_TRAP_RETURN_VALUE(return_value, offset) \
    if (term_is_invalid_term(return_value)) {                 \
        if (UNLIKELY(!context_get_flags(ctx, Trap))) {        \
            return jit_handle_error(ctx, jit_state, offset);  \
        } else {                                              \
            return jit_schedule_wait_cp(ctx, jit_state);      \
        }                                                     \
    }

#define PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value, offset)              \
    if (term_is_invalid_term(return_value)) {                                   \
        if (UNLIKELY(!context_get_flags(ctx, Trap))) {                          \
            return jit_handle_error(ctx, jit_state, offset);                    \
        } else {                                                                \
            return jit_schedule_wait_cp(jit_return(ctx, jit_state), jit_state); \
        }                                                                       \
    }

#define PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST_MFA(return_value, offset, m, i, a)           \
    if (term_is_invalid_term(return_value)) {                                             \
        if (UNLIKELY(!context_get_flags(ctx, Trap))) {                                    \
            term module_atom;                                                             \
            term function_atom;                                                           \
            module_get_imported_function_module_and_name_atoms(                           \
                (m), (i), &module_atom, &function_atom);                                  \
            ctx->exception_stacktrace = stacktrace_create_raw_mfa(ctx, jit_state->module, \
                (offset), module_atom, function_atom, (a));                               \
            return jit_handle_error(ctx, jit_state, 0);                                   \
        } else {                                                                          \
            return jit_schedule_wait_cp(jit_return(ctx, jit_state), jit_state);           \
        }                                                                                 \
    }

#ifndef MIN
#define MIN(X, Y) ((X) < (Y) ? (X) : (Y))
#endif

static void destroy_extended_registers(Context *ctx, unsigned int live)
{
    struct ListHead *item;
    struct ListHead *tmp;
    MUTABLE_LIST_FOR_EACH (item, tmp, &ctx->extended_x_regs) {
        struct ExtendedRegister *ext_reg = GET_LIST_ENTRY(item, struct ExtendedRegister, head);
        if (ext_reg->index >= live) {
            list_remove(item);
            free(ext_reg);
        }
    }
}

static void jit_trim_live_regs(Context *ctx, uint32_t live)
{
    TRACE("jit_trim_live_regs: ctx->process_id = %" PRId32 ", live = %" PRIu32 "\n", ctx->process_id, live);
    if (UNLIKELY(!list_is_empty(&ctx->extended_x_regs))) {
        destroy_extended_registers(ctx, live);
    }
}

#define TRIM_LIVE_REGS(live_regs_no)        \
    jit_trim_live_regs(ctx, live_regs_no);  \
    if (UNLIKELY(live_regs_no > MAX_REG)) { \
        live_regs_no = MAX_REG;             \
    }

// Update jit_state->module and jit_state->continuation
static Context *jit_return(Context *ctx, JITState *jit_state)
{
    int module_index = ctx->cp >> 24;
    TRACE("jit_return: ctx->cp = %d, module_index = %d, offset = %d\n", (int) ctx->cp, module_index, (int) (ctx->cp & 0xFFFFFF) >> 2);
    Module *mod = globalcontext_get_module_by_index(ctx->global, module_index);

    // Native case
#ifndef AVM_NO_EMU
    if (mod->native_code == NULL) {
        // return to emulated
        const uint8_t *code = mod->code->code;
        const uint8_t *pc = code + ((ctx->cp & 0xFFFFFF) >> 2);
        jit_state->continuation_pc = pc;
    } else {
#endif
#ifdef JIT_JUMPTABLE_IS_DATA
        // WASM: continuation stores (label + 1) for the dispatch loop to convert.
        int label = ((ctx->cp & 0xFFFFFF) >> 2) / JIT_JUMPTABLE_ENTRY_SIZE;
        TRACE("jit_return: cp=0x%x mod=%d label=%d\n", (unsigned) ctx->cp, module_index, label);
        jit_state->continuation = (NativeContinuation) (label + 1);
#else
    uintptr_t native_pc = (uintptr_t) mod->native_code + ((ctx->cp & 0xFFFFFF) >> 2);
    jit_state->continuation = (NativeContinuation) native_pc;
#endif
#ifndef AVM_NO_EMU
    }
#endif
    jit_state->module = mod;
    return ctx;
}

static Context *jit_terminate_context(Context *ctx, JITState *jit_state)
{
    TRACE("jit_terminate_context: ctx->process_id = %" PRId32 "\n", ctx->process_id);
    TRACE("-- Code execution finished for %" PRId32 "--\n", ctx->process_id);
    GlobalContext *global = ctx->global;
    if (ctx->leader) {
        scheduler_stop_all(global);
    }
    scheduler_terminate(ctx);
    jit_state->remaining_reductions = 0;
    return scheduler_run(global);
}

static Context *jit_handle_error(Context *ctx, JITState *jit_state, int offset)
{
    TRACE("jit_handle_error: ctx->process_id = %" PRId32 ", offset = %d\n", ctx->process_id, offset);
    if (offset || term_is_invalid_term(ctx->exception_stacktrace)
        || term_is_list(ctx->exception_stacktrace)) {
        ctx->exception_stacktrace = stacktrace_create_raw(ctx, jit_state->module, offset);
    }

    // Copy exception fields to x registers
    ctx->x[0] = context_exception_class(ctx);
    ctx->x[1] = ctx->exception_reason;
    ctx->x[2] = ctx->exception_stacktrace;

    int target_label = context_get_catch_label(ctx, &jit_state->module);
    if (target_label) {
        if (jit_state->module->native_code) {
            // catch label is in native code.
            jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(jit_state->module, target_label);
        } else {
            // Native case
            // jit_state->continuation = jit_state->module->labels[target_label];

            // JIT case
            // (catch label necessarily is native)
            assert(false);
        }
        return ctx;
    }

    // Do not print crash dump if reason is normal or shutdown.
#ifdef AVM_PRINT_PROCESS_CRASH_DUMPS
    if (ctx->x[0] != LOWERCASE_EXIT_ATOM || (ctx->x[1] != NORMAL_ATOM && ctx->x[1] != SHUTDOWN_ATOM)) {
        context_dump(ctx);
    }
#endif

    if (ctx->x[0] == LOWERCASE_EXIT_ATOM) {
        ctx->exit_reason = ctx->x[1];
    } else {
        bool throw = ctx->x[0] == THROW_ATOM;

        int exit_reason_tuple_size = (throw ? TUPLE_SIZE(2) : 0) + TUPLE_SIZE(2);
        if (memory_ensure_free_with_roots(ctx, exit_reason_tuple_size, 1, ctx->x + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
            ctx->exit_reason = OUT_OF_MEMORY_ATOM;
        } else {
            term error_term;
            if (throw) {
                error_term = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(error_term, 0, NOCATCH_ATOM);
                term_put_tuple_element(error_term, 1, ctx->x[1]);
            } else {
                // error
                error_term = ctx->x[1];
            }

            term exit_reason_tuple = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(exit_reason_tuple, 0, error_term);
            term_put_tuple_element(exit_reason_tuple, 1, term_nil());
            ctx->exit_reason = exit_reason_tuple;
        }
    }

    return jit_terminate_context(ctx, jit_state);
}

static void set_error(Context *ctx, JITState *jit_state, int offset, term error_term)
{
    context_set_exception_class(ctx, ERROR_ATOM);
    ctx->exception_reason = error_term;
    if (offset) {
        ctx->exception_stacktrace
            = stacktrace_create_raw(ctx, jit_state->module, offset);
    } else {
        ctx->exception_stacktrace = term_invalid_term();
    }
}

static Context *jit_raise_error(Context *ctx, JITState *jit_state, int offset, term error_type_atom)
{
    TRACE("jit_raise_error: ctx->process_id = %" PRId32 ", offset = %d\n", ctx->process_id, offset);
    set_error(ctx, jit_state, offset, error_type_atom);
    return jit_handle_error(ctx, jit_state, 0);
}

static Context *jit_raise_error_mfa(
    Context *ctx, JITState *jit_state, int offset, int function_atom_index, int arity)
{
    TRACE("jit_raise_error_mfa: ctx->process_id = %" PRId32 ", offset = %d\n", ctx->process_id,
        offset);
    term module_atom = module_get_name(jit_state->module);
    term function_atom = module_get_atom_term_by_id(jit_state->module, function_atom_index);
    context_set_exception_class_use_live_flag(ctx, ERROR_ATOM);
    ctx->exception_reason = FUNCTION_CLAUSE_ATOM;
    ctx->exception_stacktrace = stacktrace_create_raw_mfa(
        ctx, jit_state->module, offset, module_atom, function_atom, arity);
    return jit_handle_error(ctx, jit_state, 0);
}

static const struct RecordDef *jit_resolve_record_id(Context *ctx, JITState *jit_state, term id, term src)
{
    // Like ERTS, an update ignores id.
    if (term_is_record(src)) {
        return term_get_record_def(src);
    }
    if (!term_is_nil(src)) {
        return NULL;
    }
    if (term_is_atom(id)) {
        return module_find_record_def(jit_state->module, id);
    }
    if (term_is_tuple(id) && term_get_tuple_arity(id) == 2) {
        // Like ERTS, creating a record with a {Module, Name} id requires it
        // to be exported.
        const struct RecordDef *def = module_find_record_def_global(ctx->global,
            term_get_tuple_element(id, 0),
            term_get_tuple_element(id, 1));
        return (def != NULL && def->is_exported) ? def : NULL;
    }
    return NULL;
}

static uint32_t jit_record_def_arity(Context *ctx, JITState *jit_state, term id, term src)
{
    const struct RecordDef *def = jit_resolve_record_id(ctx, jit_state, id, src);
    if (def == NULL) {
        return 0;
    }
    return (uint32_t) def->num_fields;
}

static uint32_t jit_record_field_pos(term src, term field_name)
{
    if (!term_is_record(src)) {
        return 0;
    }
    const struct RecordDef *def = term_get_record_def(src);
    for (size_t i = 0; i < def->num_fields; i++) {
        if (def->fields[i].name == field_name) {
            return (uint32_t) (i + 2);
        }
    }
    return 0;
}

static uint32_t jit_is_record_of(term src, term mod_atom, term name_atom)
{
    if (!term_is_record(src)) {
        return 0;
    }
    const struct RecordDef *def = term_get_record_def(src);
    return (def->module == mod_atom && def->name == name_atom) ? 1 : 0;
}

static uint32_t jit_is_record_accessible(Context *ctx, JITState *jit_state, term src, term scope)
{
    UNUSED(ctx);
    if (!term_is_record(src)) {
        return 0;
    }
    const struct RecordDef *def = term_get_record_def(src);
    if (def->is_exported) {
        return 1;
    }
    if (scope != EXTERNAL_ATOM && module_get_name(jit_state->module) == def->module) {
        return 1;
    }
    return 0;
}

static term jit_get_record_field(Context *ctx, JITState *jit_state, uint32_t fail_label, term src, term id, term field)
{
    UNUSED(jit_state);
    return record_get_field(ctx, fail_label, src, id, field);
}

/**
 * @brief JIT-resolved put_record variant.
 *
 * The JIT-compile-time RecordResolver has already mapped each provided field's
 * name to a 1-based boxed-array position (counting the def-pointer slot, so the
 * first field is position 2 — matching jit_record_field_pos's return values).
 *
 * kv is laid out as alternating (position, value) words: kv[2j] is the
 * position as a raw integer (written directly by the JIT via
 * move_to_array_element, not a small-int term), kv[2j+1] is the term value.
 */
/*
 * num_pairs_and_fail packs the number of key/value pairs in bits 1.. and, in
 * bit 0, whether the instruction has a fail label. With a fail label, errors
 * return term_invalid_term() without raising, as the generated code jumps to
 * the fail label and x registers are not GC roots here.
 */
static term jit_put_record_resolved(Context *ctx, JITState *jit_state, uint32_t name_atom_index, term src, uint32_t num_pairs_and_fail, term *kv)
{
    uint32_t num_pairs = num_pairs_and_fail >> 1;
    bool has_fail_label = (num_pairs_and_fail & 1) != 0;
    Module *current_mod = jit_state->module;
    term name = module_get_atom_term_by_id(current_mod, (int) name_atom_index);
    const struct RecordDef *def = module_find_record_def(current_mod, name);
    // atomvm_packbeam < 0.8.3 drops the Recs chunk
    if (UNLIKELY(def == NULL)) {
        if (has_fail_label) {
            return term_invalid_term();
        }
        return raise_badrecord(ctx, term_is_nil(src) ? name : src);
    }

    if (UNLIKELY(!term_is_nil(src) && !term_is_record(src))) {
        if (has_fail_label) {
            return term_invalid_term();
        }
        return raise_badrecord(ctx, src);
    }
    if (!term_is_nil(src) && term_get_record_def(src) != def) {
        if (has_fail_label) {
            return term_invalid_term();
        }
        return raise_badrecord(ctx, src);
    }

    size_t num_fields = def->num_fields;
    term dst = term_alloc_record(def, num_fields, &ctx->heap);

    if (term_is_nil(src)) {
        for (size_t i = 0; i < num_fields; i++) {
            term_put_record_value(dst, i, term_nil());
        }
        for (size_t i = 0; i < num_fields; i++) {
            if (def->fields[i].default_encoded == NULL) {
                continue;
            }
            term default_val = module_decode_record_default(
                current_mod, ctx, def->fields[i].default_encoded);
            if (UNLIKELY(term_is_invalid_term(default_val))) {
                if (has_fail_label) {
                    return term_invalid_term();
                }
                set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                return term_invalid_term();
            }
            term_put_record_value(dst, i, default_val);
        }
    } else {
        for (size_t i = 0; i < num_fields; i++) {
            term_put_record_value(dst, i, term_get_record_value(src, i));
        }
    }

    for (uint32_t j = 0; j < num_pairs; j++) {
        size_t pos = (size_t) kv[j * 2];
        term value = kv[j * 2 + 1];
        TERM_DEBUG_ASSERT(pos >= 2 && pos < num_fields + 2);
        term_put_record_value(dst, pos - 2, value);
    }

    return dst;
}

static term jit_put_record(Context *ctx, JITState *jit_state, term id, term src, uint32_t num_pairs_and_fail, term *kv)
{
    uint32_t num_pairs = num_pairs_and_fail >> 1;
    bool has_fail_label = (num_pairs_and_fail & 1) != 0;
    const struct RecordDef *def = jit_resolve_record_id(ctx, jit_state, id, src);
    if (UNLIKELY(def == NULL)) {
        if (has_fail_label) {
            return term_invalid_term();
        }
        return raise_badrecord(ctx, term_is_nil(src) ? id : src);
    }

    Module *owning_mod = globalcontext_get_module(
        ctx->global, term_to_atom_index(def->module));
    if (UNLIKELY(owning_mod == NULL)) {
        if (has_fail_label) {
            return term_invalid_term();
        }
        return raise_badrecord(ctx, id);
    }

    size_t num_fields = def->num_fields;
    term dst = term_alloc_record(def, num_fields, &ctx->heap);

    if (term_is_nil(src)) {
        for (size_t i = 0; i < num_fields; i++) {
            term_put_record_value(dst, i, term_nil());
        }
        for (size_t i = 0; i < num_fields; i++) {
            if (def->fields[i].default_encoded == NULL) {
                continue;
            }
            term default_val = module_decode_record_default(
                owning_mod, ctx, def->fields[i].default_encoded);
            if (UNLIKELY(term_is_invalid_term(default_val))) {
                if (has_fail_label) {
                    return term_invalid_term();
                }
                set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                return term_invalid_term();
            }
            term_put_record_value(dst, i, default_val);
        }
    } else {
        for (size_t i = 0; i < num_fields; i++) {
            term_put_record_value(dst, i, term_get_record_value(src, i));
        }
    }

    for (uint32_t j = 0; j < num_pairs; j++) {
        term field_name = kv[j * 2];
        term value = kv[j * 2 + 1];
        size_t k = 0;
        while (k < num_fields && def->fields[k].name != field_name) {
            k++;
        }
        if (UNLIKELY(k == num_fields)) {
            if (has_fail_label) {
                return term_invalid_term();
            }
            return raise_badfield(ctx, def, term_to_atom_index(field_name));
        }
        term_put_record_value(dst, k, value);
    }

    if (term_is_nil(src)) {
        // A field without a default must be provided.
        for (size_t i = 0; i < num_fields; i++) {
            if (def->fields[i].default_encoded != NULL) {
                continue;
            }
            bool provided = false;
            for (uint32_t j = 0; j < num_pairs && !provided; j++) {
                provided = kv[j * 2] == def->fields[i].name;
            }
            if (!provided) {
                if (has_fail_label) {
                    return term_invalid_term();
                }
                return raise_novalue(ctx, def, term_to_atom_index(def->fields[i].name));
            }
        }
    }

    return dst;
}

static Context *jit_raise_error_tuple(Context *ctx, JITState *jit_state, int offset, term error_atom, term arg1)
{
    TRACE("jit_raise_error_tuple: ctx->process_id = %" PRId32 ", offset = %d\n", ctx->process_id, offset);
    // We can gc as we are raising
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, &arg1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        set_error(ctx, jit_state, offset, OUT_OF_MEMORY_ATOM);
        return jit_handle_error(ctx, jit_state, 0);
    }

    term new_error_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(new_error_tuple, 0, error_atom);
    term_put_tuple_element(new_error_tuple, 1, arg1);

    set_error(ctx, jit_state, offset, new_error_tuple);
    return jit_handle_error(ctx, jit_state, 0);
}

static Context *jit_raise(Context *ctx, JITState *jit_state, term stacktrace, term exc_value)
{
    TRACE("jit_raise: ctx->process_id = %" PRId32 "\n", ctx->process_id);
    context_set_exception_class(ctx, stacktrace_exception_class(stacktrace));
    ctx->exception_reason = exc_value;
    ctx->exception_stacktrace = stacktrace;
    return jit_handle_error(ctx, jit_state, 0);
}

static Context *jit_raw_raise(Context *ctx, JITState *jit_state)
{
    TRACE("jit_raw_raise: ctx->process_id = %" PRId32 "\n", ctx->process_id);
    context_set_exception_class(ctx, ctx->x[0]);
    ctx->exception_reason = ctx->x[1];
    ctx->exception_stacktrace = ctx->x[2];
    return jit_handle_error(ctx, jit_state, 0);
}

static Context *jit_schedule_next_cp(Context *ctx, JITState *jit_state)
{
    TRACE("jit_schedule_next_cp: ctx->process_id = %" PRId32 "\n", ctx->process_id);
    ctx->saved_function_ptr = jit_state->continuation;
    ctx->saved_module = jit_state->module;
    jit_state->remaining_reductions = 0;
    return scheduler_next(ctx->global, ctx);
}

static Context *jit_schedule_wait_cp(Context *ctx, JITState *jit_state)
{
    TRACE("jit_schedule_wait_cp: ctx->process_id = %" PRId32 "\n", ctx->process_id);
    ctx->saved_function_ptr = jit_state->continuation;
    ctx->saved_module = jit_state->module;
    jit_state->remaining_reductions = 0;
    return scheduler_wait(ctx);
}

enum TrapAndLoadResult jit_trap_and_load(Context *ctx, Module *mod, uint32_t label)
{
    term code_server_pid = globalcontext_get_registered_process(ctx->global, CODE_SERVER_ATOM_INDEX);
    int code_server_process_id = 0;
    if (term_is_local_pid(code_server_pid)) {
        code_server_process_id = term_to_local_process_id(code_server_pid);
    } else {
        return TRAP_AND_LOAD_CODE_SERVER_NOT_FOUND;
    }
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(3), heap);
    term code_server_tuple = term_alloc_tuple(3, &heap);
    term_put_tuple_element(code_server_tuple, 0, LOAD_ATOM);
    term_put_tuple_element(code_server_tuple, 1, module_get_name(mod));
    term_put_tuple_element(code_server_tuple, 2, term_from_local_process_id(ctx->process_id));
    globalcontext_send_message(ctx->global, code_server_process_id, code_server_tuple);
    END_WITH_STACK_HEAP(heap, ctx->global);
    ctx->saved_module = mod;
    // We exceptionally store the label in this field, used by context_process_code_server_resume_signal
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpedantic"
    ctx->saved_function_ptr = (NativeContinuation) (uintptr_t) label;
#pragma GCC diagnostic pop
    context_update_flags(ctx, ~NoFlags, Trap);
    return TRAP_AND_LOAD_OK;
}

static Context *jit_call_ext(Context *ctx, JITState *jit_state, int offset, int arity, int index, int n_words)
{
    TRACE("jit_call_ext: arity=%d index=%d n_words=%d\n", arity, index, n_words);
    const struct ExportedFunction *func = module_resolve_function(jit_state->module, index, ctx->global);
    if (IS_NULL_PTR(func)) {
        return jit_raise_error(ctx, jit_state, 0, UNDEF_ATOM);
    }

    switch (func->type) {
        case NIFFunctionType: {
            const struct Nif *nif = EXPORTED_FUNCTION_TO_NIF(func);
            term return_value = nif->nif_ptr(ctx, arity, ctx->x);
            if (UNLIKELY(term_is_invalid_term(return_value))) {
                if (n_words == CALL_EXT_NO_DEALLOC_MFA) {
                    // CALL_EXT_NO_DEALLOC_MFA uses MFA enriched error handling
                    // like the emulator's
                    // PROCESS_MAYBE_TRAP_RETURN_VALUE_RESTORE_PC_INDEX_ARITY.
                    PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST_MFA(
                        return_value, offset, jit_state->module, index, arity);
                } else {
                    // CALL_EXT_NO_DEALLOC (CALL_EXT_ONLY) or n_words >= 0
                    // (CALL_EXT_LAST) use the regular error path.
                    PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value, offset);
                }
            }
            ctx->x[0] = return_value;

            // We deallocate after (instead of before) as a
            // workaround for issue
            // https://github.com/erlang/otp/issues/7152
            if (n_words >= 0) {
                ctx->cp = ctx->e[n_words];
                ctx->e += (n_words + 1);
            }

            if (ctx->heap.root->next) {
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, ctx->x, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK)) {
                    return jit_raise_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                }
            }
            if ((long) ctx->cp == -1) {
                return 0;
            }

            return jit_return(ctx, jit_state);
        }
        case ModuleFunction: {
            // In the non-nif case, we can deallocate before
            // (and it doesn't matter as the code below does
            // not access ctx->e or ctx->cp)

            if (n_words >= 0) {
                ctx->cp = ctx->e[n_words];
                ctx->e += (n_words + 1);
            }

            // Native case
            // return to emulated
            // jit_state->module = jump->target;
            // jit_state->continuation = jit_state->module->labels[jump->label];

            // JIT case
            SMP_MODULE_LOCK(jit_state->module);
            const struct ModuleFunction *jump = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(func);
            if (jump->target->native_code == NULL) {
                SMP_MODULE_UNLOCK(jit_state->module);
                if (UNLIKELY(jit_trap_and_load(ctx, jump->target, jump->label) != TRAP_AND_LOAD_OK)) {
                    set_error(ctx, jit_state, 0, UNDEF_ATOM);
                    return jit_handle_error(ctx, jit_state, 0);
                }
                return scheduler_wait(ctx);
            } else {
                int target_label = jump->label;
                // Fix exported function for next call, if any
#ifndef JIT_JUMPTABLE_IS_DATA
                // label and entry_point are union, wasm uses label
                ((struct ModuleFunction *) jump)->entry_point = module_get_native_entry_point(jump->target, target_label);
#endif
                ((struct ModuleFunction *) jump)->base.type = ModuleNativeFunction;
                SMP_MODULE_UNLOCK(jit_state->module);

                jit_state->module = jump->target;
                jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(jump->target, target_label);
            }
            break;
        }
        case ModuleNativeFunction: {
            if (n_words >= 0) {
                ctx->cp = ctx->e[n_words];
                ctx->e += (n_words + 1);
            }

            const struct ModuleFunction *jump = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(func);
            jit_state->module = jump->target;
#ifdef JIT_JUMPTABLE_IS_DATA
            jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(jump->target, jump->label);
#else
            jit_state->continuation = jump->entry_point;
#endif
            break;
        }
        case BIFFunctionType: {
            if (n_words >= 0) {
                ctx->cp = ctx->e[n_words];
                ctx->e += (n_words + 1);
            }

            const struct Bif *bif = EXPORTED_FUNCTION_TO_BIF(func);
            term return_value;
            switch (arity) {
                case 0:
                    return_value = bif->bif0_ptr(ctx);
                    break;
                case 1:
                    return_value = bif->bif1_ptr(ctx, 0, ctx->x[0]);
                    break;
                case 2:
                    return_value = bif->bif2_ptr(ctx, 0, ctx->x[0], ctx->x[1]);
                    break;
                case 3:
                    return_value = bif->bif3_ptr(ctx, 0, ctx->x[0], ctx->x[1], ctx->x[2]);
                    break;
                default:
                    fprintf(stderr, "Invalid arity %" PRIu32 " for bif\n", (uint32_t) arity);
                    AVM_ABORT();
            }
            PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value, offset);
            ctx->x[0] = return_value;

            return jit_return(ctx, jit_state);
        }
        case GCBIFFunctionType: {
            // Support compilers < OTP28 that generate CALL_EXT_ONLY or CALL_EXT_LAST
            // for binary_to_(existing_)atom/1,2 and list_to_(existing_)atom/1
            // functions.
            // Regular CALL_EXT_ONLYs to those functions are generated as well
            // even on OTP28, so it is required to allow calling them using
            // CALL_EXT_ONLY even on OTP28: BIFs are used for try ... catch.
            if (n_words >= 0) {
                ctx->cp = ctx->e[n_words];
                ctx->e += (n_words + 1);
            }

            const struct GCBif *gcbif = EXPORTED_FUNCTION_TO_GCBIF(func);
            term return_value;
            switch (arity) {
                case 1:
                    return_value = gcbif->gcbif1_ptr(ctx, 0, 0, ctx->x[0]);
                    break;
                case 2:
                    return_value = gcbif->gcbif2_ptr(ctx, 0, 0, ctx->x[0], ctx->x[1]);
                    break;
                default:
                    fprintf(stderr, "Invalid arity %" PRIu32 " for bif\n", (uint32_t) arity);
                    AVM_ABORT();
            }
            PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value, offset);
            ctx->x[0] = return_value;

            return jit_return(ctx, jit_state);
        }
        default: {
            AVM_ABORT();
        }
    }
    return ctx;
}

static term jit_module_get_atom_term_by_id(JITState *jit_state, int atom_index)
{
    TRACE("jit_module_get_atom_term_by_id: atom_index=%d\n", atom_index);
    return module_get_atom_term_by_id(jit_state->module, atom_index);
}

static bool jit_allocate(Context *ctx, JITState *jit_state, uint32_t stack_need, uint32_t heap_need, uint32_t live)
{
    TRACE("jit_allocate: ENTRY ctx=%p jit_state=%p stack_need=%" PRIu32 " heap_need=%" PRIu32 " live=%" PRIu32 "\n", (void *) ctx, (void *) jit_state, stack_need, heap_need, live);
    if (ctx->heap.root->next || ((ctx->heap.heap_ptr + heap_need > ctx->e - (stack_need + 1)))) {
        TRIM_LIVE_REGS(live);
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_need + stack_need + 1, live, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
            return false;
        }
    }
    ctx->e -= stack_need + 1;
    ctx->e[stack_need] = ctx->cp;
    return true;
}

static BifImpl0 jit_get_imported_bif(JITState *jit_state, uint32_t bif)
{
    TRACE("jit_get_imported_bif: bif=%" PRIu32 "\n", bif);
    const struct ExportedFunction *exported_bif = jit_state->module->imported_funcs[bif];
    const BifImpl0 result = EXPORTED_FUNCTION_TO_BIF(exported_bif)->bif0_ptr;
    return result;
}

static bool jit_deallocate(Context *ctx, JITState *jit_state, uint32_t n_words)
{
    TRACE("jit_deallocate: n_words=%" PRIu32 "\n", n_words);
    ctx->cp = ctx->e[n_words];
    ctx->e += n_words + 1;
    // Hopefully, we only need x[0]
    if (ctx->heap.root->next) {
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, ctx->x, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK)) {
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
            return false;
        }
    }
    return true;
}

static TermCompareResult jit_term_compare(Context *ctx, JITState *jit_state, term t, term other, TermCompareOpts opts)
{
    TermCompareResult result = term_compare(t, other, opts, ctx->global);
    if (UNLIKELY(result == 0)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
    }
    TRACE("jit_term_compare: t=0x%lx other=0x%lx opts=%d result=%d\n", (unsigned long) t, (unsigned long) other, opts, result);
    return result;
}

static bool jit_test_heap(Context *ctx, JITState *jit_state, uint32_t heap_need, uint32_t live_registers)
{
    TRACE("jit_test_heap: heap_need=%" PRIu32 " live_registers=%" PRIu32 "\n", heap_need, live_registers);
    size_t heap_free = context_avail_free_memory(ctx);
    // if we need more heap space than is currently free, then try to GC the needed space
    if (heap_free < heap_need) {
        TRIM_LIVE_REGS(live_registers);
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_need, live_registers, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
            return false;
        }
        // otherwise, there is enough space for the needed heap, but there might
        // more more than necessary.  In that case, try to shrink the heap.
    } else if (heap_free > heap_need * HEAP_NEED_GC_SHRINK_THRESHOLD_COEFF) {
        TRIM_LIVE_REGS(live_registers);
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_need * (HEAP_NEED_GC_SHRINK_THRESHOLD_COEFF / 2), live_registers, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            TRACE("Unable to ensure free memory.  heap_need=%" PRIu32 "\n", heap_need);
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
            return false;
        }
    }
    return true;
}

static term jit_put_list(Context *ctx, term head, term tail)
{
    TRACE("jit_put_list: head=%p tail=%p\n", (void *) head, (void *) tail);
    term *list_elem = term_list_alloc(&ctx->heap);
    return term_list_init_prepend(list_elem, head, tail);
}

static term jit_module_load_literal(Context *ctx, JITState *jit_state, int index)
{
    TRACE("jit_module_load_literal: index=%d\n", index);
    return module_load_literal(jit_state->module, index, ctx);
}

static term jit_alloc_boxed_integer_fragment(Context *ctx, avm_int64_t value)
{
    TRACE("jit_alloc_boxed_integer_fragment: value=%lld\n", (long long) value);
#if BOXED_TERMS_REQUIRED_FOR_INT64 > 1
    if ((value < AVM_INT_MIN) || (value > AVM_INT_MAX)) {
        Heap heap;
        if (UNLIKELY(memory_init_heap(&heap, BOXED_INT64_SIZE) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        memory_heap_append_heap(&ctx->heap, &heap);

        return term_make_boxed_int64(value, &heap);
    }
#endif
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, BOXED_INT_SIZE) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    memory_heap_append_heap(&ctx->heap, &heap);

    return term_make_boxed_int(value, &heap);
}

static term maybe_alloc_boxed_integer_fragment(Context *ctx, avm_int64_t value)
{
#if BOXED_TERMS_REQUIRED_FOR_INT64 > 1
    if ((value < AVM_INT_MIN) || (value > AVM_INT_MAX)) {
        Heap heap;
        if (UNLIKELY(memory_init_heap(&heap, BOXED_INT64_SIZE) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        memory_heap_append_heap(&ctx->heap, &heap);

        return term_make_boxed_int64(value, &heap);
    } else
#endif
        if ((value < MIN_NOT_BOXED_INT) || (value > MAX_NOT_BOXED_INT)) {
        Heap heap;
        if (UNLIKELY(memory_init_heap(&heap, BOXED_INT_SIZE) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        memory_heap_append_heap(&ctx->heap, &heap);

        return term_make_boxed_int(value, &heap);
    } else {
        return term_from_int(value);
    }
}

static term jit_alloc_big_integer_fragment(
    Context *ctx, size_t digits_len, term_integer_sign_t sign)
{
    TRACE("jit_alloc_big_integer_fragment: len=%lu sign=%i\n", (unsigned long) digits_len,
        (int) sign);
    Heap heap;

    size_t intn_data_size;
    size_t rounded_res_len;
    term_bigint_size_requirements(digits_len, &intn_data_size, &rounded_res_len);

    if (UNLIKELY(memory_init_heap(&heap, BOXED_BIGINT_HEAP_SIZE(intn_data_size)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term bigint_term
        = term_create_uninitialized_bigint(intn_data_size, (term_integer_sign_t) sign, &heap);
    // Assumption: here we assume that bigints have standard boxed term layout
    // This code might need to be updated when changing bigint memory layout
    void *digits_mem = (void *) (term_to_const_term_ptr(bigint_term) + 1);
    // TODO: optimize: just initialize space that will not be used
    memset(digits_mem, 0, intn_data_size * sizeof(term));

    memory_heap_append_heap(&ctx->heap, &heap);

    return bigint_term;
}

static term jit_term_alloc_tuple(Context *ctx, uint32_t size)
{
    TRACE("jit_term_alloc_tuple: size=%" PRIu32 "\n", size);
    return term_alloc_tuple(size, &ctx->heap);
}

static term jit_term_alloc_fun(Context *ctx, JITState *jit_state, uint32_t fun_index, uint32_t numfree)
{
    TRACE("jit_term_alloc_fun: fun_index=%" PRIu32 " numfree=%" PRIu32 "\n", fun_index, numfree);
    size_t size = numfree + BOXED_FUN_SIZE;
    term *boxed_func = memory_heap_alloc(&ctx->heap, size);

    boxed_func[0] = ((size - 1) << 6) | TERM_BOXED_FUN;
    boxed_func[1] = (term) jit_state->module;
    boxed_func[2] = term_from_int(fun_index);
    return ((term) boxed_func) | TERM_PRIMARY_BOXED;
}

static bool jit_send(Context *ctx, JITState *jit_state)
{
    TRACE("jit_send: recipient=%p message=%p\n", (void *) ctx->x[0], (void *) ctx->x[1]);
    term recipient_term = ctx->x[0];
    if (UNLIKELY(term_is_external_pid(recipient_term) || term_is_tuple(recipient_term))) {
        term return_value = dist_send_message(recipient_term, ctx->x[1], ctx);
        if (UNLIKELY(term_is_invalid_term(return_value))) {
            return false;
        }
        ctx->x[0] = return_value;
    } else if (term_is_local_pid_or_port(recipient_term)) {
        int local_process_id = term_to_local_process_id(recipient_term);
        globalcontext_send_message(ctx->global, local_process_id, ctx->x[1]);
        ctx->x[0] = ctx->x[1];
    } else if (term_is_atom(recipient_term)) {
        recipient_term = globalcontext_get_registered_process(ctx->global, term_to_atom_index(recipient_term));
        if (UNLIKELY(recipient_term == UNDEFINED_ATOM)) {
            set_error(ctx, jit_state, 0, BADARG_ATOM);
            return false;
        }
        int local_process_id = term_to_local_process_id(recipient_term);
        globalcontext_send_message(ctx->global, local_process_id, ctx->x[1]);
        ctx->x[0] = ctx->x[1];
    } else if (UNLIKELY(!term_is_reference(recipient_term))) {
        set_error(ctx, jit_state, 0, BADARG_ATOM);
        return false;
    } else if (term_is_process_reference(recipient_term)) {
        int32_t process_id = term_process_ref_to_process_id(recipient_term);
        globalcontext_send_message_to_alias(ctx->global, process_id, recipient_term, ctx->x[1]);
        ctx->x[0] = ctx->x[1];
    } else {
        // Drop the send but still return the message in x0, as OTP does for a non-active-alias
        // reference. Outbound distributed aliases are unsupported.
        ctx->x[0] = ctx->x[1];
    }

    return true;
}

static term *jit_extended_register_ptr(Context *ctx, unsigned int index)
{
    TRACE("jit_extended_register_ptr: index=%u\n", index);
    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->extended_x_regs) {
        struct ExtendedRegister *ext_reg = GET_LIST_ENTRY(item, struct ExtendedRegister, head);
        if (ext_reg->index == index) {
            return &ext_reg->value;
        }
    }
    struct ExtendedRegister *new_ext_reg = malloc(sizeof(struct ExtendedRegister));
    new_ext_reg->index = index;
    new_ext_reg->value = term_nil();
    list_append(&ctx->extended_x_regs, &new_ext_reg->head);

    return &new_ext_reg->value;
}

static Context *jit_process_signal_messages(Context *ctx, JITState *jit_state)
{
    TRACE("jit_process_signal_messages\n");
    MailboxMessage *signal_message = mailbox_process_outer_list(ctx);
    bool handle_error = false;
    bool reprocess_outer = false;
    while (signal_message) {
        switch (signal_message->type) {
            case KillSignal: {
                struct TermSignal *kill_signal
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                context_process_kill_signal(ctx, kill_signal);
                break;
            }
            case GCSignal: {
                if (UNLIKELY(memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK)) {
                    set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                    handle_error = true;
                }
                break;
            }
            case ProcessInfoRequestSignal: {
                struct ProcessInfoRequestSignal *request_signal
                    = CONTAINER_OF(signal_message, struct ProcessInfoRequestSignal, base);
                context_process_process_info_request_signal(ctx, request_signal, false);
                break;
            }
            case TrapAnswerSignal: {
                struct TermSignal *trap_answer
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                context_process_signal_trap_answer(ctx, trap_answer);
                break;
            }
            case TrapExceptionSignal: {
                struct ImmediateSignal *trap_exception
                    = CONTAINER_OF(signal_message, struct ImmediateSignal, base);
                context_update_flags(ctx, ~Trap, NoFlags);
                set_error(ctx, jit_state, 0, trap_exception->immediate);
                handle_error = true;
                break;
            }
            case FlushMonitorSignal:
            case FlushInfoMonitorSignal: {
                struct RefSignal *flush_signal
                    = CONTAINER_OF(signal_message, struct RefSignal, base);
                bool info = signal_message->type == FlushInfoMonitorSignal;
                context_process_flush_monitor_signal(ctx, flush_signal->ref_ticks, info);
                break;
            }
            case SetGroupLeaderSignal: {
                struct TermSignal *group_leader
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                if (UNLIKELY(!context_process_signal_set_group_leader(ctx, group_leader))) {
                    set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                    handle_error = true;
                }
                break;
            }
            case UnlinkIDSignal: {
                struct ImmediateRefSignal *immediate_ref_signal
                    = CONTAINER_OF(signal_message, struct ImmediateRefSignal, base);
                context_ack_unlink(ctx, immediate_ref_signal->immediate, immediate_ref_signal->ref_ticks, false);
                break;
            }
            case UnlinkIDAckSignal: {
                struct ImmediateRefSignal *immediate_ref_signal
                    = CONTAINER_OF(signal_message, struct ImmediateRefSignal, base);
                context_unlink_ack(ctx, immediate_ref_signal->immediate, immediate_ref_signal->ref_ticks);
                break;
            }
            case UnlinkRemoteIDSignal: {
                struct TermSignal *term_signal
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                uint64_t unlink_id = term_maybe_unbox_int64(term_get_tuple_element(term_signal->signal_term, 0));
                term remote_pid = term_get_tuple_element(term_signal->signal_term, 1);
                context_ack_unlink(ctx, remote_pid, unlink_id, false);
                break;
            }
            case UnlinkRemoteIDAckSignal: {
                struct TermSignal *term_signal
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                uint64_t unlink_id = term_maybe_unbox_int64(term_get_tuple_element(term_signal->signal_term, 0));
                term remote_pid = term_get_tuple_element(term_signal->signal_term, 1);
                context_unlink_ack(ctx, remote_pid, unlink_id);
                break;
            }
            case LinkExitSignal: {
                struct TermSignal *link_exit_signal
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                if (context_process_link_exit_signal(ctx, link_exit_signal)) {
                    reprocess_outer = true;
                }
                break;
            }
            case MonitorSignal: {
                struct MonitorPointerSignal *monitor_signal
                    = CONTAINER_OF(signal_message, struct MonitorPointerSignal, base);
                context_add_monitor(ctx, monitor_signal->monitor);
                break;
            }
            case DemonitorSignal: {
                struct RefSignal *ref_signal
                    = CONTAINER_OF(signal_message, struct RefSignal, base);
                context_demonitor(ctx, ref_signal->ref_ticks);
                break;
            }
            case MonitorDownSignal: {
                struct TermSignal *monitor_down_signal
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                context_process_monitor_down_signal(ctx, monitor_down_signal);
                reprocess_outer = true;
                break;
            }
            case CodeServerResumeSignal: {
#ifdef JIT_JUMPTABLE_IS_DATA
                // WASM: saved_function_ptr contains raw label (set by jit_trap_and_load)
                // Save it before context_process_code_server_resume_signal converts it
                uint32_t resume_label = (uint32_t) ctx->saved_function_ptr;
#endif
                context_process_code_server_resume_signal(ctx);
#ifdef JIT_JUMPTABLE_IS_DATA
                // WASM: continuation expects (label + 1) encoding
                jit_state->continuation = (NativeContinuation) (resume_label + 1);
#else
                jit_state->continuation = ctx->saved_function_ptr;
#endif
                break;
            }
            case AliasMessageSignal:
            case NormalMessage: {
                UNREACHABLE();
            }
        }
        MailboxMessage *next = signal_message->next;
        mailbox_message_dispose(signal_message, &ctx->heap);
        signal_message = next;
        if (UNLIKELY(reprocess_outer && signal_message == NULL)) {
            reprocess_outer = false;
            signal_message = mailbox_process_outer_list(ctx);
        }
    }
    if (context_get_flags(ctx, Killed)) {
        return jit_terminate_context(ctx, jit_state);
    }
    if (handle_error) {
        return jit_handle_error(ctx, jit_state, 0);
    }
    if (context_get_flags(ctx, Trap)) {
        return jit_schedule_wait_cp(ctx, jit_state);
    }
    return ctx;
}

static term jit_mailbox_peek(Context *ctx)
{
    TRACE("jit_mailbox_peek: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    ctx->mailbox.receive_has_match_clauses = true;
    term out = term_invalid_term();
    mailbox_peek(ctx, &out);
    return out;
}

static void jit_mailbox_remove_message(Context *ctx)
{
    TRACE("jit_mailbox_remove_message: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    ctx->mailbox.receive_has_match_clauses = false;
}

static void jit_timeout(Context *ctx)
{
    TRACE("jit_timeout: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    context_update_flags(ctx, ~WaitingTimeoutExpired, NoFlags);
    ctx->mailbox.receive_has_match_clauses = false;
    mailbox_reset(&ctx->mailbox);
}

static void jit_mailbox_next(Context *ctx)
{
    TRACE("jit_mailbox_next: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    mailbox_next(&ctx->mailbox);
}

static void jit_cancel_timeout(Context *ctx)
{
    TRACE("jit_cancel_timeout: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    if (context_get_flags(ctx, WaitingTimeout | WaitingTimeoutExpired)) {
        scheduler_cancel_timeout(ctx);
    }
}

static void jit_clear_timeout_flag(Context *ctx)
{
    TRACE("jit_clear_timeout_flag: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    context_update_flags(ctx, ~WaitingTimeoutExpired, NoFlags);
}

static Context *jit_wait_timeout(Context *ctx, JITState *jit_state, term timeout, int label)
{
    TRACE("jit_wait_timeout: timeout=%p label=%d\n", (void *) timeout, label);
    avm_int64_t t = 0;
    if (term_is_any_integer(timeout)) {
        t = term_maybe_unbox_int64(timeout);
        if (UNLIKELY(t < 0)) {
            return jit_raise_error(ctx, jit_state, 0, TIMEOUT_VALUE_ATOM);
        }
    } else if (UNLIKELY(timeout != INFINITY_ATOM)) {
        return jit_raise_error(ctx, jit_state, 0, TIMEOUT_VALUE_ATOM);
    }

    Context *r = jit_process_signal_messages(ctx, jit_state);
    if (r != ctx) {
        return r;
    }

    int needs_to_wait = 0;
    if (context_get_flags(ctx, WaitingTimeout | WaitingTimeoutExpired) == 0) {
        if (timeout != INFINITY_ATOM) {
            scheduler_set_timeout(ctx, t);
        }
        needs_to_wait = 1;
    } else if (context_get_flags(ctx, WaitingTimeout) != 0) {
        needs_to_wait = 1;
    }
    // else: WaitingTimeoutExpired -- fall through to timeout.
    // Any messages in the mailbox are left for the next receive.

    if (needs_to_wait) {
        // Signal processing may have moved messages to the inner list.
        // If there are match clauses (loop_rec was executed), jump to
        // loop_rec to scan them.
        if (ctx->mailbox.receive_has_match_clauses && mailbox_has_next(&ctx->mailbox)) {
            jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(jit_state->module, label);
            return ctx;
        }
        return jit_schedule_wait_cp(ctx, jit_state);
    }
    // else: timer expired, fall through to timeout
    // jit_state->continuation already points to the trap handler code
    return ctx;
}

static Context *jit_wait_timeout_trap_handler(Context *ctx, JITState *jit_state, int label)
{
    TRACE("jit_wait_timeout_trap_handler: label=%d\n", label);
    if (UNLIKELY(!mailbox_has_next(&ctx->mailbox))) {
        // No message is here.
        // We were signaled for another reason.
        jit_state->remaining_reductions = 0; // force schedule_in
        return scheduler_wait(ctx);
    }

    // Messages available, jump to loop_rec to scan them.
    jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(jit_state->module, label);
    return ctx;
}

static bool maybe_call_native(Context *ctx, atom_index_t module_name, atom_index_t function_name, int arity,
    term *return_value)
{
    char mfa[MAX_MFA_NAME_LEN];
    atom_table_write_mfa(ctx->global->atom_table, mfa, sizeof(mfa), module_name, function_name, arity);
    const struct ExportedFunction *exported_bif = bif_registry_get_handler(mfa);
    if (exported_bif) {
        if (exported_bif->type == GCBIFFunctionType) {
            const struct GCBif *gcbif = EXPORTED_FUNCTION_TO_GCBIF(exported_bif);
            switch (arity) {
                case 1: {
                    *return_value = gcbif->gcbif1_ptr(ctx, 0, 0, ctx->x[0]);
                    return true;
                }
                case 2: {
                    *return_value = gcbif->gcbif2_ptr(ctx, 0, 0, ctx->x[0], ctx->x[1]);
                    return true;
                }
                case 3: {
                    *return_value = gcbif->gcbif3_ptr(ctx, 0, 0, ctx->x[0], ctx->x[1], ctx->x[2]);
                    return true;
                }
            }
        } else {
            const struct Bif *bif = EXPORTED_FUNCTION_TO_BIF(exported_bif);
            switch (arity) {
                case 0: {
                    *return_value = bif->bif0_ptr(ctx);
                    return true;
                }
                case 1: {
                    *return_value = bif->bif1_ptr(ctx, 0, ctx->x[0]);
                    return true;
                }
                case 2: {
                    *return_value = bif->bif2_ptr(ctx, 0, ctx->x[0], ctx->x[1]);
                    return true;
                }
                case 3: {
                    *return_value = bif->bif3_ptr(ctx, 0, ctx->x[0], ctx->x[1], ctx->x[2]);
                    return true;
                }
            }
        }
    }

    struct Nif *nif = (struct Nif *) nifs_get(mfa);
    if (nif) {
        *return_value = nif->nif_ptr(ctx, arity, ctx->x);
        return true;
    }

    return false;
}

#define MAXI(A, B) ((A > B) ? (A) : (B))
#define MINI(A, B) ((A > B) ? (B) : (A))

static Context *jit_call_fun(Context *ctx, JITState *jit_state, int offset, term fun, unsigned int args_count)
{
    TRACE("jit_call_fun: fun=%p args_count=%u\n", (void *) fun, args_count);
    Module *fun_module;
    unsigned int fun_arity;
    uint32_t n_freeze = 0;
    uint32_t label;
    const term *boxed_value = term_to_const_term_ptr(fun);
    term index_or_function = boxed_value[2];
    if (term_is_atom(index_or_function)) {
        term module = boxed_value[1];
        fun_arity = term_to_int(boxed_value[3]);
        atom_index_t module_name = term_to_atom_index(module);
        atom_index_t function_name = term_to_atom_index(index_or_function);
        term return_value;
        if (maybe_call_native(ctx, module_name, function_name, fun_arity, &return_value)) {
            PROCESS_MAYBE_TRAP_RETURN_VALUE(return_value, offset);
            ctx->x[0] = return_value;
            if (ctx->heap.root->next) {
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, ctx->x, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK)) {
                    return jit_raise_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                }
            }
            return jit_return(ctx, jit_state);
        } else {
            fun_module = globalcontext_get_module(ctx->global, module_name);
            if (IS_NULL_PTR(fun_module)) {
                set_error(ctx, jit_state, 0, UNDEF_ATOM);
                return jit_handle_error(ctx, jit_state, 0);
            }
            label = module_search_exported_function(fun_module, function_name, fun_arity);
            if (UNLIKELY(label == 0)) {
                set_error(ctx, jit_state, 0, UNDEF_ATOM);
                return jit_handle_error(ctx, jit_state, 0);
            }
        }
    } else {
        if (term_is_atom(boxed_value[1])) {
            set_error(ctx, jit_state, 0, UNDEF_ATOM);
            return jit_handle_error(ctx, jit_state, 0);
        }
        fun_module = (Module *) boxed_value[1];
        uint32_t fun_index = term_to_int(index_or_function);
        uint32_t fun_arity_and_freeze;
        module_get_fun(fun_module, fun_index, &label, &fun_arity_and_freeze, &n_freeze);
        fun_arity = fun_arity_and_freeze - n_freeze;
    }
    if (UNLIKELY(args_count != fun_arity)) {
        return jit_raise_error(ctx, jit_state, 0, BADARITY_ATOM);
    }
    uint32_t lim_freeze = MINI(fun_arity + n_freeze, MAX_REG);
    for (uint32_t i = fun_arity; i < lim_freeze; i++) {
        ctx->x[i] = boxed_value[i - fun_arity + 3];
    }
    uint32_t ext_fun_arity = MAXI(fun_arity, MAX_REG);
    for (uint32_t i = ext_fun_arity; i < fun_arity + n_freeze; i++) {
        term *ext_reg = jit_extended_register_ptr(ctx, i);
        *ext_reg = boxed_value[i - fun_arity + 3];
    }
    if (fun_module->native_code) {
        // JIT case
        jit_state->module = fun_module;
        jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(jit_state->module, label);
    } else {
        // Native case
        // jit_state->module = fun_module;
        // jit_state->continuation = jit_state->module->labels[label];

        // JIT case
        if (UNLIKELY(jit_trap_and_load(ctx, fun_module, label) != TRAP_AND_LOAD_OK)) {
            set_error(ctx, jit_state, 0, UNDEF_ATOM);
            return jit_handle_error(ctx, jit_state, 0);
        }
        return scheduler_wait(ctx);
    }
    return ctx;
}

static term jit_term_from_float(Context *ctx, int freg)
{
    TRACE("jit_term_from_float: freg=%d -- float = %f\n", freg, ctx->fr[freg]);
    return term_from_float(ctx->fr[freg], &ctx->heap);
}

static void jit_term_conv_to_float(Context *ctx, term t, int freg)
{
    TRACE("jit_term_conv_to_float: t=%p freg=%d\n", (void *) t, freg);
    ctx->fr[freg] = term_conv_to_float(t);
}

static bool jit_fadd(Context *ctx, int freg1, int freg2, int freg3)
{
    TRACE("jit_fadd: freg1=%d [%f] freg2=%d [%f] freg3=%d\n", freg1, ctx->fr[freg1], freg2, ctx->fr[freg2], freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
    feclearexcept(FE_OVERFLOW);
#endif
    ctx->fr[freg3] = ctx->fr[freg1] + ctx->fr[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
    if (fetestexcept(FE_OVERFLOW)) {
        return false;
    }
#else
    if (!isfinite(ctx->fr[freg3])) {
        return false;
    }
#endif
    return true;
}

static bool jit_fsub(Context *ctx, int freg1, int freg2, int freg3)
{
    TRACE("jit_fsub: freg1=%d freg2=%d freg3=%d\n", freg1, freg2, freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
    feclearexcept(FE_OVERFLOW);
#endif
    ctx->fr[freg3] = ctx->fr[freg1] - ctx->fr[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
    if (fetestexcept(FE_OVERFLOW)) {
        return false;
    }
#else
    if (!isfinite(ctx->fr[freg3])) {
        return false;
    }
#endif
    return true;
}

static bool jit_fmul(Context *ctx, int freg1, int freg2, int freg3)
{
    TRACE("jit_fmul: freg1=%d freg2=%d freg3=%d\n", freg1, freg2, freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
    feclearexcept(FE_OVERFLOW);
#endif
    ctx->fr[freg3] = ctx->fr[freg1] * ctx->fr[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
    if (fetestexcept(FE_OVERFLOW)) {
        return false;
    }
#else
    if (!isfinite(ctx->fr[freg3])) {
        return false;
    }
#endif
    return true;
}

static bool jit_fdiv(Context *ctx, int freg1, int freg2, int freg3)
{
    TRACE("jit_fdiv: freg1=%d freg2=%d freg3=%d\n", freg1, freg2, freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
    feclearexcept(FE_OVERFLOW | FE_DIVBYZERO);
#endif
    ctx->fr[freg3] = ctx->fr[freg1] / ctx->fr[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
    if (fetestexcept(FE_OVERFLOW | FE_DIVBYZERO)) {
        return false;
    }
#else
    if (!isfinite(ctx->fr[freg3])) {
        return false;
    }
#endif
    return true;
}

static void jit_fnegate(Context *ctx, int freg1, int freg2)
{
    TRACE("jit_fnegate: freg1=%d freg2=%d\n", freg1, freg2);
    ctx->fr[freg2] = -ctx->fr[freg1];
}

static bool jit_catch_end(Context *ctx, JITState *jit_state)
{
    TRACE("jit_catch_end\n");
    // C.f. https://www.erlang.org/doc/reference_manual/expressions.html#catch-and-throw
    if (!context_has_pending_exception(ctx)) {
        return true;
    }
    switch (term_to_atom_index(context_exception_class(ctx))) {
        case THROW_ATOM_INDEX:
            ctx->x[0] = ctx->x[1];
            break;

        case ERROR_ATOM_INDEX: {
            ctx->x[2] = stacktrace_build(ctx, &ctx->x[2], 3);
            // MEMORY_CAN_SHRINK because catch_end is classified as gc in beam_ssa_codegen.erl
            if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2) * 2, 2, ctx->x + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                return false;
            }
            term reason_tuple = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(reason_tuple, 0, ctx->x[1]);
            term_put_tuple_element(reason_tuple, 1, ctx->x[2]);
            term exit_tuple = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(exit_tuple, 0, EXIT_ATOM);
            term_put_tuple_element(exit_tuple, 1, reason_tuple);
            ctx->x[0] = exit_tuple;

            break;
        }
        case LOWERCASE_EXIT_ATOM_INDEX: {
            // MEMORY_CAN_SHRINK because catch_end is classified as gc in beam_ssa_codegen.erl
            if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, ctx->x + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                return false;
            }
            term exit_tuple = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(exit_tuple, 0, EXIT_ATOM);
            term_put_tuple_element(exit_tuple, 1, ctx->x[1]);
            ctx->x[0] = exit_tuple;

            break;
        }
    }
    context_clear_exception(ctx);
    return true;
}

static void jit_try_case(Context *ctx)
{
    TRACE("jit_try_case\n");
    context_clear_exception(ctx);
}

static bool jit_memory_ensure_free_with_roots(Context *ctx, JITState *jit_state, int sz, int live, int flags)
{
    TRACE("jit_memory_ensure_free_with_roots: sz=%d live=%d flags=%d\n", sz, live, flags);
    if (flags == JIT_MEMORY_GC_IF_NEEDED) {
        if (context_avail_free_memory(ctx) >= (size_t) sz) {
            return true;
        }
        flags = MEMORY_CAN_SHRINK;
    }
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, sz, live, ctx->x, flags) != MEMORY_GC_OK)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        return false;
    }
    return true;
}

static term jit_term_alloc_bin_match_state(Context *ctx, term src, int slots)
{
    TRACE("jit_term_alloc_bin_match_state: src=%p slots=%d\n", (void *) src, slots);
    return term_alloc_bin_match_state(src, slots, &ctx->heap);
}

static term make_bigint_from_digits(
    Context *ctx, JITState *jit_state, intn_digit_t *bigint, intn_integer_sign_t sign, int count)
{
    count = (int) intn_count_digits(bigint, count);
    if (intn_fits_int64(bigint, count, sign)) {
        term t = maybe_alloc_boxed_integer_fragment(ctx, intn_to_int64(bigint, count, sign));
        if (UNLIKELY(term_is_invalid_term(t))) {
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
            return FALSE_ATOM;
        }
        return t;
    }

    size_t intn_data_size;
    size_t rounded_res_len;
    term_bigint_size_requirements(count, &intn_data_size, &rounded_res_len);

    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, BOXED_BIGINT_HEAP_SIZE(intn_data_size)) != MEMORY_GC_OK)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        return FALSE_ATOM;
    }

    term bigint_term
        = term_create_uninitialized_bigint(intn_data_size, (term_integer_sign_t) sign, &heap);
    term_initialize_bigint(bigint_term, bigint, count, rounded_res_len);

    memory_heap_append_heap(&ctx->heap, &heap);

    return bigint_term;
}

static term extract_bigint(Context *ctx, JITState *jit_state, const uint8_t *bytes,
    size_t bytes_size, intn_from_integer_options_t opts)
{
    intn_integer_sign_t sign;
    intn_digit_t bigint[INTN_MAX_RES_LEN];
    int count = intn_from_integer_bytes(bytes, bytes_size, opts, bigint, &sign);
    // count will be always >= 0, caller ensures that bits <= INTN_MAX_UNSIGNED_BITS_SIZE

    return make_bigint_from_digits(ctx, jit_state, bigint, sign, count);
}

static term jit_bitstring_extract_integer(
    Context *ctx, JITState *jit_state, term *bin_ptr, size_t offset, size_t n, int bs_flags)
{
    TRACE("jit_bitstring_extract_integer: bin_ptr=%p offset=%d n=%d bs_flags=%d\n",
        (void *) bin_ptr, (int) offset, (int) n, bs_flags);
    if (n <= 64) {
        union maybe_unsigned_int64 value;
        bool status = bitstring_extract_integer(
            (term) (((uintptr_t) bin_ptr) | TERM_PRIMARY_BOXED), offset, n, bs_flags, &value);
        if (UNLIKELY(!status)) {
            return FALSE_ATOM;
        }

        term t;
        if ((bs_flags & SignedInteger) || (value.u <= INT64_MAX)) {
            t = maybe_alloc_boxed_integer_fragment(ctx, value.s);
        } else {
            intn_digit_t int_buf[INTN_UINT64_LEN];
            intn_from_uint64(value.u, int_buf);
            t = make_bigint_from_digits(
                ctx, jit_state, int_buf, IntNPositiveInteger, INTN_UINT64_LEN);
        }

        if (UNLIKELY(term_is_invalid_term(t))) {
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        }

        return t;
    } else {
        term bs_bin = (term) (((uintptr_t) bin_ptr) | TERM_PRIMARY_BOXED);
        size_t capacity_bits = term_bit_size(bs_bin);
        if (offset > capacity_bits || capacity_bits - offset < (size_t) n) {
            return FALSE_ATOM;
        }
        if (n <= INTN_MAX_UNSIGNED_BITS_SIZE) {
            uint8_t int_bytes[INTN_MAX_UNSIGNED_BITS_SIZE / 8];
            size_t int_bytes_size;
            bool status = bitstring_extract_bigint_bytes(bs_bin, offset, n, bs_flags, int_bytes, &int_bytes_size);
            assert(status);
            UNUSED(status);
            return extract_bigint(ctx, jit_state, int_bytes, int_bytes_size,
                bitstring_flags_to_intn_opts(bs_flags));
        }
        set_error(ctx, jit_state, 0, UNSUPPORTED_ATOM);
        return term_invalid_term();
    }
}

static term jit_bitstring_extract_float(Context *ctx, JITState *jit_state, term *match_state_ptr, size_t n, int bs_flags, int live)
{
    TRACE("jit_bitstring_extract_float: match_state_ptr=%p n=%d bs_flags=%d live=%d\n", (void *) match_state_ptr, (int) n, bs_flags, live);
    avm_int_t offset = (avm_int_t) match_state_ptr[2];
    avm_float_t value;
    bool status;
    switch (n) {
        case 16:
            status = bitstring_extract_f16(match_state_ptr[1], offset, n, bs_flags, &value);
            break;
        case 32:
            status = bitstring_extract_f32(match_state_ptr[1], offset, n, bs_flags, &value);
            break;
        case 64:
            status = bitstring_extract_f64(match_state_ptr[1], offset, n, bs_flags, &value);
            break;
        default:
            status = false;
    }
    if (UNLIKELY(!status)) {
        return FALSE_ATOM;
    }
    match_state_ptr[2] = (term) (offset + n);
    TRIM_LIVE_REGS(live);
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, FLOAT_SIZE, live, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        return term_invalid_term();
    }
    return term_from_float(value, &ctx->heap);
}

static size_t jit_term_sub_binary_heap_size(term *bin_ptr, size_t size)
{
    term binary = (term) (((uintptr_t) bin_ptr) | TERM_PRIMARY_BOXED);
    TRACE("jit_term_sub_binary_heap_size: binary=%p size=%d\n", (void *) binary, (int) size);
    return term_sub_binary_heap_size(binary, size);
}

static term jit_term_maybe_create_sub_binary(Context *ctx, term binary, size_t offset, size_t len)
{
    TRACE("jit_term_maybe_create_sub_binary: binary=%p offset=%d len=%d\n", (void *) binary, (int) offset, (int) len);
    return term_maybe_create_sub_binary(binary, offset, len, &ctx->heap, ctx->global);
}

static size_t jit_bitstring_get_tail_heap_size(term *bs_bin_ptr, size_t bs_offset)
{
    term bs_bin = (term) (((uintptr_t) bs_bin_ptr) | TERM_PRIMARY_BOXED);
    return bitstring_get_tail_heap_size(bs_bin, bs_offset);
}

static term jit_bs_create_bin_wrap(Context *ctx, term byte_binary, size_t total_bits)
{
    if (total_bits % 8 == 0) {
        return byte_binary;
    }
    return term_alloc_sub_binary_bits(byte_binary, 0, total_bits / 8, (uint8_t) (total_bits % 8), &ctx->heap);
}

static term jit_bitstring_create_tail(Context *ctx, term bs_bin, size_t bs_offset)
{
    return bitstring_get_tail(bs_bin, bs_offset, &ctx->heap, ctx->global);
}

static size_t jit_bitstring_slice_heap_size(term *bs_bin_ptr, size_t offset, size_t len_bits)
{
    term bs_bin = (term) (((uintptr_t) bs_bin_ptr) | TERM_PRIMARY_BOXED);
    return bitstring_slice_heap_size(bs_bin, offset, len_bits);
}

// Heap is assumed already reserved (see jit_bitstring_slice_heap_size); does not GC.
static term jit_bitstring_slice(Context *ctx, term bs_bin, size_t offset, size_t len_bits)
{
    return bitstring_slice(bs_bin, offset, len_bits, &ctx->heap, ctx->global);
}

static bool jit_bitstring_is_multiple_of(size_t bits, size_t unit)
{
    return unit != 0 && bits % unit == 0;
}

static int jit_term_find_map_pos(Context *ctx, term map, term key)
{
    return term_find_map_pos(map, key, ctx->global);
}

static int jit_bitstring_utf8_size(avm_int_t c)
{
    size_t utf8_size;
    if (UNLIKELY(!bitstring_utf8_size(c, &utf8_size))) {
        return 0;
    }
    return utf8_size;
}

static int jit_bitstring_utf16_size(avm_int_t c)
{
    size_t utf16_size;
    if (UNLIKELY(!bitstring_utf16_size(c, &utf16_size))) {
        return 0;
    }
    return utf16_size;
}

static term jit_term_create_empty_binary(Context *ctx, size_t len)
{
    TRACE("jit_term_create_empty_binary: len=%d\n", (int) len);
    return term_create_empty_binary(len, &ctx->heap, ctx->global);
}

static term jit_term_reuse_binary(Context *ctx, term src, size_t len)
{
    TRACE("jit_term_reuse_binary: src=0x%lx, len=%d\n", src, (int) len);
    return term_reuse_binary(src, len, &ctx->heap, ctx->global);
}

static int jit_decode_flags_list(Context *ctx, JITState *jit_state, term flags)
{
    int flags_value = 0;
    while (term_is_nonempty_list(flags)) {
        switch (term_get_list_head(flags)) {
            case NATIVE_ATOM:
                flags_value |= NativeEndianInteger;
                break;
            case LITTLE_ATOM:
                flags_value |= LittleEndianInteger;
                break;
            case SIGNED_ATOM:
                flags_value |= SignedInteger;
                break;
            default:
                set_error(ctx, jit_state, 0, BADARG_ATOM);
                return -1;
        }
        flags = term_get_list_tail(flags);
    }
    if (UNLIKELY(!term_is_nil(flags))) {
        set_error(ctx, jit_state, 0, BADARG_ATOM);
        return -1;
    }
    return flags_value;
}

static int jit_bitstring_insert_utf8(term bin, size_t offset, avm_int_t c)
{
    size_t byte_size;
    bool result = bitstring_insert_utf8(bin, offset, c, &byte_size);
    if (UNLIKELY(!result)) {
        return 0;
    }
    return byte_size;
}

static int jit_bitstring_insert_utf16(term bin, size_t offset, avm_int_t c, enum BitstringFlags flags)
{
    size_t byte_size;
    bool result = bitstring_insert_utf16(bin, offset, c, flags, &byte_size);
    if (UNLIKELY(!result)) {
        return 0;
    }
    return byte_size;
}

static bool jit_bitstring_insert_integer(term bin, size_t offset, term value, size_t n, enum BitstringFlags flags)
{
    if (term_is_int(value) || term_boxed_size(value) <= BOXED_TERMS_REQUIRED_FOR_INT64) {
        avm_uint64_t int_value = term_maybe_unbox_int64(value);
        return bitstring_insert_integer(bin, offset, int_value, n, flags);
    }

    const intn_digit_t *big_src_value = NULL;
    size_t big_len = 0;
    intn_integer_sign_t big_sign;

    term_to_bigint(value, &big_src_value, &big_len, &big_sign);

    return bitstring_insert_bigint(bin, offset, big_src_value, big_len, big_sign, n, flags);
}

static bool jit_bitstring_insert_float(term bin, size_t offset, term value, size_t n, enum BitstringFlags flags)
{
    avm_float_t float_value = term_conv_to_float(value);
    if (UNLIKELY(!isfinite(float_value))) {
        return false;
    }
    if (n == 16) {
        return bitstring_insert_f16(bin, offset, float_value, flags);
    } else if (n == 32) {
        return bitstring_insert_f32(bin, offset, float_value, flags);
    } else {
        return bitstring_insert_f64(bin, offset, float_value, flags);
    }
}

static void jit_bitstring_copy_module_str(Context *ctx, JITState *jit_state, term bin, size_t offset, int str_id, size_t len)
{
    TRACE("jit_bitstring_copy_module_str: bin=%p offset=%d str_id=%d len=%d\n", (void *) bin, (int) offset, str_id, (int) len);
    UNUSED(ctx);
    uint8_t *dst = (uint8_t *) term_binary_data(bin);
    size_t remaining = 0;
    const uint8_t *str = module_get_str(jit_state->module, str_id, &remaining);
    bitstring_copy_bits(dst, offset, str, len);
}

static size_t jit_bitstring_copy_binary(term t, size_t offset, term src, term size)
{
    TRACE("jit_bitstring_copy_binary: t=%p offset=%d src=%p size=%p\n", (void *) t, (int) offset, (void *) src, (void *) size);
    uint8_t *dst = (uint8_t *) term_binary_data(t);
    const uint8_t *bin = (const uint8_t *) term_binary_data(src);
    size_t copy_bits = term_bit_size(src);
    if (size != ALL_ATOM) {
        copy_bits = (size_t) term_to_int(size);
    }
    bitstring_copy_bits(dst, offset, bin, copy_bits);
    return copy_bits;
}

static Context *jit_apply(Context *ctx, JITState *jit_state, int offset, term module, term function, unsigned int arity)
{
    TRACE("jit_apply: module=%p function=%p arity=%u\n", (void *) module, (void *) function, arity);
    atom_index_t module_name = term_to_atom_index(module);
    atom_index_t function_name = term_to_atom_index(function);

    term native_return;
    if (maybe_call_native(ctx, module_name, function_name, arity, &native_return)) {
        PROCESS_MAYBE_TRAP_RETURN_VALUE(native_return, offset);
        ctx->x[0] = native_return;
        if (ctx->heap.root->next) {
            if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, ctx->x, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK)) {
                return jit_raise_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
            }
        }
        return jit_return(ctx, jit_state);
    } else {
        Module *target_module = globalcontext_get_module(ctx->global, module_name);
        if (IS_NULL_PTR(target_module)) {
            set_error(ctx, jit_state, 0, UNDEF_ATOM);
            return jit_handle_error(ctx, jit_state, 0);
        }
        int target_label = module_search_exported_function(target_module, function_name, arity);
        if (target_label == 0) {
            set_error(ctx, jit_state, 0, UNDEF_ATOM);
            return jit_handle_error(ctx, jit_state, 0);
        }
        if (target_module->native_code) {
            // catch label is in native code.
            jit_state->module = target_module;
            jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(jit_state->module, target_label);
        } else {
            // Native case
            // jit_state->module = target_module;
            // jit_state->continuation = jit_state->module->labels[target_label];

            // JIT case
            if (UNLIKELY(jit_trap_and_load(ctx, target_module, target_label) != TRAP_AND_LOAD_OK)) {
                set_error(ctx, jit_state, 0, UNDEF_ATOM);
                return jit_handle_error(ctx, jit_state, 0);
            }
            return scheduler_wait(ctx);
        }
        return ctx;
    }
}

static void *jit_malloc(Context *ctx, JITState *jit_state, size_t sz)
{
    TRACE("jit_malloc: sz=%d\n", (int) sz);
    void *ptr = malloc(sz);
    if (IS_NULL_PTR(ptr)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
    }
    return ptr;
}

static bool sort_kv_pairs(term *kv, int size, GlobalContext *global)
{
    int k = size;
    while (1 < k) {
        int max_pos = 0;
        for (int i = 1; i < k; i++) {
            term t_max = kv[max_pos * 2];
            term t = kv[i * 2];
            // TODO: not sure if exact is the right choice here
            TermCompareResult result = term_compare(t, t_max, TermCompareExact, global);
            if (result == TermGreaterThan) {
                max_pos = i;
            } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
                return false;
            }
        }
        if (max_pos != k - 1) {
            term i_key = kv[(k - 1) * 2];
            term i_val = kv[((k - 1) * 2) + 1];
            kv[(k - 1) * 2] = kv[max_pos * 2];
            kv[((k - 1) * 2) + 1] = kv[(max_pos * 2) + 1];
            kv[max_pos * 2] = i_key;
            kv[(max_pos * 2) + 1] = i_val;
        }
        k--;
        // kv[k..size] sorted
    }

    return true;
}

static term jit_put_map_assoc(Context *ctx, JITState *jit_state, term src, size_t new_entries, size_t num_elements, term *kv)
{
    TRACE("jit_put_map_assoc: src=%p new_entries=%d num_elements=%d\n", (void *) src, (int) new_entries, (int) num_elements);
    size_t src_size = term_get_map_size(src);
    size_t new_map_size = src_size + new_entries;
    bool is_shared = new_entries == 0;
    //
    //
    //
    if (UNLIKELY(!sort_kv_pairs(kv, num_elements, ctx->global))) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        return term_invalid_term();
    }
    //
    // Create a new map of the requested size and stitch src
    // and kv together into new map.  Both src and kv are sorted.
    //
    term map = term_alloc_map_maybe_shared(new_map_size, is_shared ? term_get_map_keys(src) : term_invalid_term(), &ctx->heap);
    size_t src_pos = 0;
    uint32_t kv_pos = 0;
    for (size_t j = 0; j < new_map_size; j++) {
        if (src_pos >= src_size) {
            term new_key = kv[2 * kv_pos];
            term new_value = kv[(2 * kv_pos) + 1];
            term_set_map_assoc(map, j, new_key, new_value);
            kv_pos++;
        } else if (kv_pos >= num_elements) {
            term src_key = term_get_map_key(src, src_pos);
            term src_value = term_get_map_value(src, src_pos);
            term_set_map_assoc(map, j, src_key, src_value);
            src_pos++;
        } else {
            term src_key = term_get_map_key(src, src_pos);
            term new_key = kv[2 * kv_pos];
            // TODO: not sure if exact is the right choice here
            switch (term_compare(src_key, new_key, TermCompareExact, ctx->global)) {
                case TermLessThan: {
                    term src_value = term_get_map_value(src, src_pos);
                    term_set_map_assoc(map, j, src_key, src_value);
                    src_pos++;
                    break;
                }

                case TermGreaterThan: {
                    term new_value = kv[(2 * kv_pos) + 1];
                    term_set_map_assoc(map, j, new_key, new_value);
                    kv_pos++;
                    break;
                }

                case TermEquals: {
                    term new_value = kv[(2 * kv_pos) + 1];
                    term_set_map_assoc(map, j, src_key, new_value);
                    src_pos++;
                    kv_pos++;
                    break;
                }

                case TermCompareMemoryAllocFail: {
                    set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                    return term_invalid_term();
                }
            }
        }
    }
    return map;
}

static avm_int_t jit_module_get_fun_arity(Module *fun_module, uint32_t fun_index)
{
    uint32_t fun_label;
    uint32_t fun_arity_and_freeze;
    uint32_t fun_n_freeze;

    module_get_fun(fun_module, fun_index, &fun_label, &fun_arity_and_freeze, &fun_n_freeze);
    return fun_arity_and_freeze - fun_n_freeze;
}

static bool jit_bitstring_match_module_str(Context *ctx, JITState *jit_state, term bs_bin, size_t bs_offset, int str_id, size_t bits)
{
    UNUSED(ctx);
    size_t remaining = 0;
    const uint8_t *str = module_get_str(jit_state->module, str_id, &remaining);

    size_t capacity_bits = term_bit_size(bs_bin);
    if (bs_offset > capacity_bits || capacity_bits - bs_offset < MIN(remaining * 8, bits)) {
        return false;
    }

    if (bits % 8 == 0 && bs_offset % 8 == 0) {
        avm_int_t bytes = bits / 8;
        avm_int_t byte_offset = bs_offset / 8;

        if (memcmp(term_binary_data(bs_bin) + byte_offset, str, MIN(remaining, (unsigned int) bytes)) != 0) {
            return false;
        }
        return true;
    }

    // Compare unaligned bits
    const uint8_t *bs_str = (const uint8_t *) term_binary_data(bs_bin) + (bs_offset / 8);
    uint8_t bin_bit_offset = 7 - (bs_offset - (8 * (bs_offset / 8)));
    uint8_t str_bit_offset = 7;
    size_t remaining_bits = bits;
    while (remaining_bits > 0) {
        uint8_t str_ch = *str;
        uint8_t bin_ch = *bs_str;
        uint8_t str_ch_bit = (str_ch >> str_bit_offset) & 1;
        uint8_t bin_ch_bit = (bin_ch >> bin_bit_offset) & 1;
        if (str_ch_bit ^ bin_ch_bit) {
            return false;
        }
        if (str_bit_offset) {
            str_bit_offset--;
        } else {
            str_bit_offset = 7;
            str++;
        }
        if (bin_bit_offset) {
            bin_bit_offset--;
        } else {
            bin_bit_offset = 7;
            bs_str++;
        }
        remaining_bits--;
    }
    return true;
}

static term jit_bitstring_get_utf8(term src)
{
    term src_bin = term_get_match_state_binary(src);
    avm_int_t offset_bits = term_get_match_state_offset(src);

    uint32_t val = 0;
    size_t out_size = 0;
    bool is_valid = bitstring_match_utf8(src_bin, (size_t) offset_bits, &val, &out_size);

    if (!is_valid) {
        return term_invalid_term();
    } else {
        term_set_match_state_offset(src, offset_bits + (out_size * 8));
        return term_from_int(val);
    }
}

static term jit_bitstring_get_utf16(term src, int flags_value)
{
    term src_bin = term_get_match_state_binary(src);
    avm_int_t offset_bits = term_get_match_state_offset(src);

    int32_t val = 0;
    size_t out_size = 0;
    bool is_valid = bitstring_match_utf16(src_bin, (size_t) offset_bits, &val, &out_size, flags_value);

    if (!is_valid) {
        return term_invalid_term();
    } else {
        term_set_match_state_offset(src, offset_bits + (out_size * 8));
        return term_from_int(val);
    }
}

static term jit_bitstring_get_utf32(term src, int flags_value)
{
    term src_bin = term_get_match_state_binary(src);
    avm_int_t offset_bits = term_get_match_state_offset(src);

    int32_t val = 0;
    bool is_valid = bitstring_match_utf32(src_bin, (size_t) offset_bits, &val, flags_value);

    if (!is_valid) {
        return term_invalid_term();
    } else {
        term_set_match_state_offset(src, offset_bits + 32);
        return term_from_int(val);
    }
}

static term term_copy_map(Context *ctx, term src)
{
    size_t src_size = term_get_map_size(src);
    term map = term_alloc_map_maybe_shared(src_size, term_get_map_keys(src), &ctx->heap);
    for (size_t j = 0; j < src_size; ++j) {
        term_set_map_assoc(map, j, term_get_map_key(src, j), term_get_map_value(src, j));
    }
    return map;
}

static term jit_stacktrace_build(Context *ctx)
{
    return stacktrace_build(ctx, ctx->x, 1);
}

const ModuleNativeInterface module_native_interface = {
    jit_raise_error,
    jit_return,
    jit_schedule_next_cp,
    jit_module_get_atom_term_by_id,
    jit_call_ext,
    jit_allocate,
    jit_handle_error,
    jit_trim_live_regs,
    jit_get_imported_bif,
    jit_deallocate,
    jit_terminate_context,
    jit_term_compare,
    jit_test_heap,
    jit_put_list,
    jit_module_load_literal,
    jit_alloc_boxed_integer_fragment,
    jit_term_alloc_tuple,
    jit_send,
    jit_extended_register_ptr,
    jit_raise_error_tuple,
    jit_term_alloc_fun,
    jit_process_signal_messages,
    jit_mailbox_peek,
    jit_mailbox_remove_message,
    jit_timeout,
    jit_mailbox_next,
    jit_cancel_timeout,
    jit_clear_timeout_flag,
    jit_raise,
    jit_schedule_wait_cp,
    jit_wait_timeout,
    jit_wait_timeout_trap_handler,
    jit_call_fun,
    context_get_flags,
    context_ensure_fpregs,
    jit_term_from_float,
    term_is_number,
    jit_term_conv_to_float,
    jit_fadd,
    jit_fsub,
    jit_fmul,
    jit_fdiv,
    jit_fnegate,
    jit_catch_end,
    jit_memory_ensure_free_with_roots,
    jit_term_alloc_bin_match_state,
    jit_bitstring_extract_integer,
    jit_term_sub_binary_heap_size,
    jit_term_maybe_create_sub_binary,
    jit_term_find_map_pos,
    jit_bitstring_utf8_size,
    jit_bitstring_utf16_size,
    jit_term_create_empty_binary,
    jit_decode_flags_list,
    jit_bitstring_insert_utf8,
    jit_bitstring_insert_utf16,
    bitstring_insert_utf32,
    jit_bitstring_insert_integer,
    jit_bitstring_copy_module_str,
    jit_bitstring_copy_binary,
    jit_apply,
    jit_malloc,
    free,
    jit_put_map_assoc,
    jit_bitstring_extract_float,
    jit_module_get_fun_arity,
    jit_bitstring_match_module_str,
    jit_bitstring_get_utf8,
    jit_bitstring_get_utf16,
    jit_bitstring_get_utf32,
    term_copy_map,
    jit_stacktrace_build,
    jit_term_reuse_binary,
    jit_alloc_big_integer_fragment,
    jit_bitstring_insert_float,
    jit_raw_raise,
    jit_raise_error_mfa,
    jit_try_case,
    jit_bitstring_get_tail_heap_size,
    jit_bitstring_create_tail,
    jit_bs_create_bin_wrap,
    jit_bitstring_slice_heap_size,
    jit_bitstring_slice,
    jit_bitstring_is_multiple_of,
    jit_record_def_arity,
    jit_record_field_pos,
    jit_put_record,
    jit_is_record_of,
    jit_is_record_accessible,
    jit_get_record_field,
    jit_put_record_resolved
};

#endif

#ifndef AVM_NO_JIT_DWARF

// GDB JIT interface structures and constants
typedef enum
{
    JIT_NOACTION = 0,
    JIT_REGISTER_FN,
    JIT_UNREGISTER_FN
} jit_actions_t;

struct jit_code_entry
{
    struct jit_code_entry *next_entry;
    struct jit_code_entry *prev_entry;
    const char *symfile_addr;
    uint64_t symfile_size;
};

struct jit_descriptor
{
    uint32_t version;
    uint32_t action_flag;
    struct jit_code_entry *relevant_entry;
    struct jit_code_entry *first_entry;
};

// Global GDB JIT interface descriptor
// This must have C linkage and specific symbol names for GDB to find it
struct jit_descriptor __jit_debug_descriptor = { 1, 0, NULL, NULL };

// GDB sets breakpoint on this function to be notified of new JIT code
void __attribute__((noinline)) __jit_debug_register_code(void)
{
    // GDB will set a breakpoint here
}

void jit_debug_register_code(Module *mod, const void *native_code, size_t native_size, ModuleNativeEntryPoint entry_point)
{
    UNUSED(mod);

    if (!native_code || native_size < 8) {
        return;
    }

    // Parse the NativeCodeChunk header to find where the ELF starts
    // READ_32_UNALIGNED reads big-endian and converts to native
    const uint8_t *data = (const uint8_t *) native_code;
    uint32_t info_size = READ_32_UNALIGNED(data);

    if (info_size + 4 > native_size) {
        return;
    }

    // The ELF is embedded right after the info header
    const uint8_t *elf_start = data + 4 + info_size;
    size_t remaining = native_size - (4 + info_size);

    if (remaining < sizeof(Elf_Ehdr)) {
        return;
    }

    // Check for ELF magic
    if (elf_start[0] != 0x7f || elf_start[1] != 'E' || elf_start[2] != 'L' || elf_start[3] != 'F') {
        return;
    }

    // Compute ELF size from its headers using memcpy to avoid unaligned access
    // (elf_start may not be properly aligned for struct access on Xtensa)
    Elf_Ehdr ehdr_copy;
    memcpy(&ehdr_copy, elf_start, sizeof(Elf_Ehdr));
    size_t elf_size = ehdr_copy.e_shoff + (size_t) ehdr_copy.e_shnum * ehdr_copy.e_shentsize;
    if (elf_size > remaining) {
        return;
    }

    // Relocation data follows the ELF: [count:32/little][offset0:32/little]...
    // These are byte offsets within the ELF of DWARF address fields that need
    // load_address added. Symbol addresses are NOT included — LLDB auto-relocates
    // those via .text sh_addr.
    const uint8_t *reloc_data = elf_start + elf_size;
    size_t reloc_remaining = remaining - elf_size;
    uint32_t reloc_count = 0;
    const uint32_t *reloc_offsets = NULL;

    if (reloc_remaining >= 4) {
        memcpy(&reloc_count, reloc_data, 4);
        if (reloc_remaining >= 4 + (size_t) reloc_count * 4) {
            reloc_offsets = (const uint32_t *) (reloc_data + 4);
        } else {
            reloc_count = 0;
        }
    }

    // Make a writable copy of the ELF for patching.
    // malloc returns aligned memory, so struct access on patched_elf is safe.
    uint8_t *patched_elf = (uint8_t *) malloc(elf_size);
    if (!patched_elf) {
        return;
    }
    memcpy(patched_elf, elf_start, elf_size);

    uintptr_t load_address = (uintptr_t) entry_point;

    // Patch .text section header: set sh_addr to load_address.
    // LLDB uses this to auto-relocate symbol table addresses.
    // Use memcpy to handle potentially unaligned section headers on Xtensa.
    uint8_t *shdrs_base = patched_elf + ehdr_copy.e_shoff;
    for (int i = 0; i < ehdr_copy.e_shnum; i++) {
        Elf_Shdr shdr;
        memcpy(&shdr, shdrs_base + (size_t) i * ehdr_copy.e_shentsize, sizeof(Elf_Shdr));
        if (shdr.sh_type == 1 && (shdr.sh_flags & 6) == 6) {
            shdr.sh_addr = load_address;
            memcpy(shdrs_base + (size_t) i * ehdr_copy.e_shentsize, &shdr, sizeof(Elf_Shdr));
            break;
        }
    }

    // Apply DWARF address relocations: add load_address to each listed offset
    for (uint32_t i = 0; i < reloc_count; i++) {
        uint32_t offset;
        memcpy(&offset, &reloc_offsets[i], 4);
        if (offset + TERM_BYTES <= elf_size) {
#if TERM_BYTES == 8
            uint64_t val;
            memcpy(&val, patched_elf + offset, 8);
            val += load_address;
            memcpy(patched_elf + offset, &val, 8);
#else
            uint32_t val;
            memcpy(&val, patched_elf + offset, 4);
            val += (uint32_t) load_address;
            memcpy(patched_elf + offset, &val, 4);
#endif
        }
    }

    // Register with GDB/LLDB JIT interface
    struct jit_code_entry *entry = malloc(sizeof(struct jit_code_entry));
    if (!entry) {
        free(patched_elf);
        return;
    }

    entry->next_entry = NULL;
    entry->prev_entry = NULL;
    entry->symfile_addr = (const char *) patched_elf;
    entry->symfile_size = elf_size;

    if (__jit_debug_descriptor.first_entry) {
        __jit_debug_descriptor.first_entry->prev_entry = entry;
        entry->next_entry = __jit_debug_descriptor.first_entry;
    }
    __jit_debug_descriptor.first_entry = entry;

    __jit_debug_descriptor.action_flag = JIT_REGISTER_FN;
    __jit_debug_descriptor.relevant_entry = entry;
    __jit_debug_register_code();
}

void jit_debug_unregister_code(Context *ctx, Module *mod)
{
    UNUSED(ctx);
    UNUSED(mod);

    // TODO: Implement unregistration
    // Need to store the jit_code_entry pointer in the module structure
    // and retrieve it here to properly unregister
}

#endif // AVM_NO_JIT_DWARF
