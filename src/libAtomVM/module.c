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

// #define ENABLE_TRACE

#include "module.h"

#include "atom.h"
#include "atom_table.h"
#include "bif.h"
#include "context.h"
#include "defaultatoms.h"
#include "external_term.h"
#include "globalcontext.h"
#include "iff.h"
#include "intn.h"
#include "jit.h"
#include "list.h"
#include "nifs.h"
#include "smp.h"
#include "sys.h"
#include "term.h"
#include "utils.h"

#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef ENABLE_TRACE
#include "debug.h"
#endif

#include "trace.h"

#ifdef WITH_ZLIB
#include <zlib.h>
#endif

// BEAM Types version from OTP source code:
// lib/compiler/src/beam_types.hrl
#define BEAM_TYPES_VERSION_V3 3
#define BEAM_TYPES_VERSION_V4 4

// BEAM Type constants from OTP source code:
// lib/compiler/src/beam_types.erl
#define BEAM_TYPE_ATOM (1 << 0)
#define BEAM_TYPE_BITSTRING (1 << 1)
#define BEAM_TYPE_CONS (1 << 2)
#define BEAM_TYPE_FLOAT (1 << 3)
#define BEAM_TYPE_FUN (1 << 4)
#define BEAM_TYPE_INTEGER (1 << 5)
#define BEAM_TYPE_MAP (1 << 6)
#define BEAM_TYPE_NIL (1 << 7)
#define BEAM_TYPE_PID (1 << 8)
#define BEAM_TYPE_PORT (1 << 9)
#define BEAM_TYPE_REFERENCE (1 << 10)
#define BEAM_TYPE_TUPLE (1 << 11)
#define BEAM_TYPE_RECORD (1 << 12) // v4 only

// v3 flag bits (OTP 27/28)
#define BEAM_TYPE_V3_HAS_LOWER_BOUND (1 << 12)
#define BEAM_TYPE_V3_HAS_UPPER_BOUND (1 << 13)
#define BEAM_TYPE_V3_HAS_UNIT (1 << 14)
#define BEAM_TYPE_V3_BITS_MASK 0xFFF
// v4 flag bits (OTP 29+)
#define BEAM_TYPE_V4_HAS_LOWER_BOUND (1 << 13)
#define BEAM_TYPE_V4_HAS_UPPER_BOUND (1 << 14)
#define BEAM_TYPE_V4_HAS_UNIT (1 << 15)
#define BEAM_TYPE_V4_BITS_MASK 0x1FFF

#define LITT_UNCOMPRESSED_SIZE_OFFSET 8
#define LITT_HEADER_SIZE 12

#define CHECK_FREE_SPACE(space, error)           \
    if ((size_t) ((pos + space) - data) > len) { \
        fprintf(stderr, error);                  \
        return;                                  \
    }

static bool module_are_literals_compressed(const uint8_t *litT);
#ifdef WITH_ZLIB
static void *module_uncompress_literals(const uint8_t *litT, int size);
#endif
static struct LiteralEntry *module_build_literals_table(const void *literalsBuf);
#ifndef AVM_NO_EMU
static void module_add_label(Module *mod, int index, const uint8_t *ptr);
#endif
static enum ModuleLoadResult module_build_imported_functions_table(Module *this_module, uint8_t *table_data, GlobalContext *glb);
static void module_parse_line_table(Module *mod, const uint8_t *data, size_t len);

struct LineRefOffset
{
    struct ListHead head;
    unsigned int offset;
};

#ifdef ENABLE_TRACE
typedef struct
{
    int reg_type;
    int index;
} dreg_t;

typedef dreg_t dreg_gc_safe_t;

#define DEST_REGISTER(reg) dreg_t reg

#define T_DEST_REG(dreg) \
    reg_type_c((dreg).reg_type), (int) ((dreg).index)

#define T_DEST_REG_GC_SAFE(dreg) T_DEST_REG(dreg)
#else

#define DEST_REGISTER(...)

#endif

// This macro does not decode all cases but cases we actually observe in opcodes
// below. More specific decoding is performed when we know the type of the
// argument
#define DECODE_COMPACT_TERM(dest_term, decode_pc)                                                                                   \
    {                                                                                                                               \
        uint8_t first_byte = *(decode_pc)++;                                                                                        \
        switch (first_byte & 0xF) {                                                                                                 \
            case COMPACT_LARGE_LITERAL:                                                                                             \
            case COMPACT_LITERAL:                                                                                                   \
                switch (((first_byte) >> 3) & 0x3) {                                                                                \
                    case 0:                                                                                                         \
                    case 2:                                                                                                         \
                        dest_term = term_from_int4(first_byte >> 4);                                                                \
                        break;                                                                                                      \
                                                                                                                                    \
                    case 1:                                                                                                         \
                        dest_term = term_from_int(((first_byte & 0xE0) << 3) | *(decode_pc)++);                                     \
                        break;                                                                                                      \
                                                                                                                                    \
                    case 3: {                                                                                                       \
                        uint8_t sz = (first_byte >> 5) + 2;                                                                         \
                        avm_int_t val = 0;                                                                                          \
                        for (uint8_t vi = 0; vi < sz; vi++) {                                                                       \
                            val <<= 8;                                                                                              \
                            val |= *(decode_pc)++;                                                                                  \
                        }                                                                                                           \
                        dest_term = term_from_int(val);                                                                             \
                        break;                                                                                                      \
                    }                                                                                                               \
                    default:                                                                                                        \
                        UNREACHABLE(); /* help gcc 8.4 */                                                                           \
                }                                                                                                                   \
                break;                                                                                                              \
                                                                                                                                    \
            case COMPACT_INTEGER:                                                                                                   \
                switch (((first_byte) >> 3) & 0x3) {                                                                                \
                    case 0:                                                                                                         \
                    case 2:                                                                                                         \
                        break;                                                                                                      \
                                                                                                                                    \
                    default:                                                                                                        \
                        fprintf(stderr, "Operand not a small integer: %x, or unsupported encoding\n", (first_byte));                \
                        AVM_ABORT();                                                                                                \
                        break;                                                                                                      \
                }                                                                                                                   \
                break;                                                                                                              \
                                                                                                                                    \
            case COMPACT_ATOM:                                                                                                      \
            case COMPACT_XREG:                                                                                                      \
            case COMPACT_YREG:                                                                                                      \
                break;                                                                                                              \
                                                                                                                                    \
            case COMPACT_EXTENDED:                                                                                                  \
                switch (first_byte) {                                                                                               \
                    case COMPACT_EXTENDED_LITERAL: {                                                                                \
                        uint8_t first_extended_byte = *(decode_pc)++;                                                               \
                        switch (((first_extended_byte) >> 3) & 0x3) {                                                               \
                            case 0:                                                                                                 \
                            case 2:                                                                                                 \
                                break;                                                                                              \
                                                                                                                                    \
                            case 1:                                                                                                 \
                                (decode_pc)++;                                                                                      \
                                break;                                                                                              \
                                                                                                                                    \
                            case 3: {                                                                                               \
                                uint8_t sz = (first_extended_byte >> 5) + 2;                                                        \
                                decode_pc += sz;                                                                                    \
                                break;                                                                                              \
                            }                                                                                                       \
                            default:                                                                                                \
                                UNREACHABLE(); /* help gcc 8.4 */                                                                   \
                        }                                                                                                           \
                        break;                                                                                                      \
                    }                                                                                                               \
                    case COMPACT_EXTENDED_TYPED_REGISTER: {                                                                         \
                        uint8_t reg_byte = *(decode_pc)++;                                                                          \
                        switch (reg_byte & 0x0F) {                                                                                  \
                            case COMPACT_XREG:                                                                                      \
                            case COMPACT_YREG:                                                                                      \
                                break;                                                                                              \
                            case COMPACT_LARGE_XREG:                                                                                \
                            case COMPACT_LARGE_YREG:                                                                                \
                                (decode_pc)++;                                                                                      \
                                break;                                                                                              \
                            default:                                                                                                \
                                fprintf(stderr, "Unexpected reg byte %x @ %" PRIuPTR "\n",                                          \
                                    (int) reg_byte, (uintptr_t) ((decode_pc) -1));                                                  \
                                AVM_ABORT();                                                                                        \
                        }                                                                                                           \
                        int type_index;                                                                                             \
                        DECODE_LITERAL(type_index, decode_pc)                                                                       \
                        UNUSED(type_index);                                                                                         \
                        break;                                                                                                      \
                    }                                                                                                               \
                    default:                                                                                                        \
                        fprintf(stderr, "Unexpected extended %x @ %" PRIuPTR "\n", (int) first_byte, (uintptr_t) ((decode_pc) -1)); \
                        AVM_ABORT();                                                                                                \
                        break;                                                                                                      \
                }                                                                                                                   \
                break;                                                                                                              \
                                                                                                                                    \
            case COMPACT_LARGE_INTEGER:                                                                                             \
            case COMPACT_LARGE_ATOM:                                                                                                \
                switch (first_byte & COMPACT_LARGE_IMM_MASK) {                                                                      \
                    case COMPACT_11BITS_VALUE:                                                                                      \
                        (decode_pc)++;                                                                                              \
                        break;                                                                                                      \
                    case COMPACT_NBITS_VALUE: {                                                                                     \
                        int sz = (first_byte >> 5) + 2;                                                                             \
                        if (LIKELY(sz <= 8)) {                                                                                      \
                            (decode_pc) += sz;                                                                                      \
                        } else {                                                                                                    \
                            (decode_pc) += decode_nbits_integer(NULL, (decode_pc), NULL);                                           \
                        }                                                                                                           \
                        break;                                                                                                      \
                    }                                                                                                               \
                    default:                                                                                                        \
                        assert((first_byte & 0x30) != COMPACT_LARGE_INTEGER);                                                       \
                        break;                                                                                                      \
                }                                                                                                                   \
                break;                                                                                                              \
                                                                                                                                    \
            case COMPACT_LARGE_XREG:                                                                                                \
            case COMPACT_LARGE_YREG:                                                                                                \
                (decode_pc)++;                                                                                                      \
                break;                                                                                                              \
                                                                                                                                    \
            default:                                                                                                                \
                fprintf(stderr, "unknown compact term type: %i\n", ((first_byte) &0xF));                                            \
                AVM_ABORT();                                                                                                        \
                break;                                                                                                              \
        }                                                                                                                           \
    }

#define DECODE_EXTENDED_LIST_TAG(decode_pc)                                                    \
    {                                                                                          \
        if ((*(decode_pc)++) != COMPACT_EXTENDED_LIST) {                                       \
            fprintf(stderr, "Unexpected operand, expected a list, got %x\n", (decode_pc)[-1]); \
            AVM_ABORT();                                                                       \
        }                                                                                      \
    }

#define DECODE_NIL(decode_pc)                                                               \
    {                                                                                       \
        if ((*(decode_pc)++) != COMPACT_ATOM) {                                             \
            fprintf(stderr, "Unexpected operand, expected nil, got %x\n", (decode_pc)[-1]); \
            AVM_ABORT();                                                                    \
        }                                                                                   \
    }

#ifdef ENABLE_TRACE

#define DECODE_DEST_REGISTER(dreg, decode_pc)                                 \
    {                                                                         \
        uint8_t first_byte = *(decode_pc)++;                                  \
        uint8_t reg_type = first_byte & 0xF;                                  \
        (dreg).reg_type = reg_type;                                           \
        switch (reg_type) {                                                   \
            case COMPACT_XREG:                                                \
            case COMPACT_YREG:                                                \
                (dreg).index = first_byte >> 4;                               \
                break;                                                        \
            case COMPACT_LARGE_XREG:                                          \
            case COMPACT_LARGE_YREG:                                          \
                (dreg).index = (((first_byte & 0xE0) << 3) | *(decode_pc)++); \
                break;                                                        \
            default:                                                          \
                AVM_ABORT();                                                  \
        }                                                                     \
    }

#else /* ENABLE_TRACE */

#define DECODE_DEST_REGISTER(dreg, decode_pc) \
    {                                         \
        uint8_t first_byte = *(decode_pc)++;  \
        uint8_t reg_type = first_byte & 0xF;  \
        switch (reg_type) {                   \
            case COMPACT_XREG:                \
            case COMPACT_YREG:                \
                break;                        \
            case COMPACT_LARGE_XREG:          \
            case COMPACT_LARGE_YREG:          \
                (decode_pc)++;                \
                break;                        \
            default:                          \
                AVM_ABORT();                  \
        }                                     \
    }

#endif /* ENABLE_TRACE */

#define DECODE_FP_REGISTER(freg, decode_pc)                                                            \
    {                                                                                                  \
        if ((*(decode_pc)++) != COMPACT_EXTENDED_FP_REGISTER) {                                        \
            fprintf(stderr, "Unexpected operand, expected an fp register, got %x\n", (decode_pc)[-1]); \
            AVM_ABORT();                                                                               \
        }                                                                                              \
        DECODE_LITERAL(freg, decode_pc);                                                               \
        if (freg > MAX_REG) {                                                                          \
            fprintf(stderr, "FP register index %u > MAX_REG = %d\n", (unsigned) freg, MAX_REG);        \
            AVM_ABORT();                                                                               \
        }                                                                                              \
    }

#define DECODE_VALUE32(val, decode_pc)                                                              \
    {                                                                                               \
        uint8_t first_byte = *(decode_pc)++;                                                        \
        switch (((first_byte) >> 3) & 0x3) {                                                        \
            case 0:                                                                                 \
            case 2:                                                                                 \
                val = first_byte >> 4;                                                              \
                break;                                                                              \
                                                                                                    \
            case 1:                                                                                 \
                val = ((first_byte & 0xE0) << 3) | *(decode_pc)++;                                  \
                break;                                                                              \
                                                                                                    \
            case 3: {                                                                               \
                uint8_t sz = (first_byte >> 5) + 2;                                                 \
                if (sz > 4) {                                                                       \
                    fprintf(stderr, "Unexpected operand, expected a literal of at most 4 bytes\n"); \
                    AVM_ABORT();                                                                    \
                }                                                                                   \
                val = 0;                                                                            \
                for (uint8_t vi = 0; vi < sz; vi++) {                                               \
                    val <<= 8;                                                                      \
                    val |= *(decode_pc)++;                                                          \
                }                                                                                   \
                break;                                                                              \
            }                                                                                       \
            default:                                                                                \
                UNREACHABLE(); /* help gcc 8.4 */                                                   \
        }                                                                                           \
    }

#define DECODE_ATOM(atom, decode_pc)                                                      \
    {                                                                                     \
        if (UNLIKELY((*(decode_pc) &0x7) != COMPACT_ATOM)) {                              \
            fprintf(stderr, "Unexpected operand, expected an atom (%x)\n", *(decode_pc)); \
            AVM_ABORT();                                                                  \
        }                                                                                 \
        uint32_t atom_ix;                                                                 \
        DECODE_VALUE32(atom_ix, decode_pc);                                               \
        atom = module_get_atom_term_by_id(mod, atom_ix);                                  \
    }

#define DECODE_LABEL(label, decode_pc)                                                    \
    {                                                                                     \
        if (UNLIKELY((*(decode_pc) &0x7) != COMPACT_LABEL)) {                             \
            fprintf(stderr, "Unexpected operand, expected a label (%x)\n", *(decode_pc)); \
            AVM_ABORT();                                                                  \
        }                                                                                 \
        DECODE_VALUE32(label, decode_pc);                                                 \
    }

#define DECODE_ATOM_OR_LABEL(atom, label, decode_pc)                                                   \
    {                                                                                                  \
        if ((*(decode_pc) &0x7) != COMPACT_ATOM) {                                                     \
            if (UNLIKELY((*(decode_pc) &0x7) != COMPACT_LABEL)) {                                      \
                fprintf(stderr, "Unexpected operand, expected an atom or label (%x)\n", *(decode_pc)); \
                AVM_ABORT();                                                                           \
            }                                                                                          \
            atom = term_invalid_term();                                                                \
            DECODE_VALUE32(label, decode_pc);                                                          \
        } else {                                                                                       \
            uint32_t atom_ix;                                                                          \
            DECODE_VALUE32(atom_ix, decode_pc);                                                        \
            atom = module_get_atom_term_by_id(mod, atom_ix);                                           \
        }                                                                                              \
    }

#define DECODE_LITERAL(literal, decode_pc)                                                  \
    {                                                                                       \
        if (UNLIKELY((*(decode_pc) &0x7) != COMPACT_LITERAL)) {                             \
            fprintf(stderr, "Unexpected operand, expected a literal (%x)\n", *(decode_pc)); \
            AVM_ABORT();                                                                    \
        }                                                                                   \
        DECODE_VALUE32(literal, decode_pc);                                                 \
    }

#define DECODE_XREG(reg, decode_pc)                                                         \
    {                                                                                       \
        if (UNLIKELY((*(decode_pc) &0x7) != COMPACT_XREG)) {                                \
            fprintf(stderr, "Unexpected operand, expected an xreg (%x)\n", *(decode_pc));   \
            AVM_ABORT();                                                                    \
        }                                                                                   \
        DECODE_VALUE32(reg, decode_pc);                                                     \
        if (reg > MAX_REG) {                                                                \
            fprintf(stderr, "Register index %u > MAX_REG = %d\n", (unsigned) reg, MAX_REG); \
            AVM_ABORT();                                                                    \
        }                                                                                   \
    }

#define DECODE_YREG(reg, decode_pc)                                                      \
    {                                                                                    \
        if (UNLIKELY((*(decode_pc) &0x7) != COMPACT_YREG)) {                             \
            fprintf(stderr, "Unexpected operand, expected a yreg (%x)\n", *(decode_pc)); \
            AVM_ABORT();                                                                 \
        }                                                                                \
        DECODE_VALUE32(reg, decode_pc);                                                  \
    }

#define IS_EXTENDED_ALLOCATOR(decode_pc) \
    (*decode_pc) == COMPACT_EXTENDED_ALLOCATION_LIST

#define DECODE_ALLOCATOR_LIST(need, decode_pc)                                      \
    if (IS_EXTENDED_ALLOCATOR(decode_pc)) {                                         \
        need = 0;                                                                   \
        (decode_pc)++; /* skip list tag */                                          \
        uint32_t list_size;                                                         \
        DECODE_LITERAL(list_size, (decode_pc));                                     \
        uint32_t allocator_tag;                                                     \
        uint32_t allocator_size;                                                    \
        for (uint32_t j = 0; j < list_size; j++) {                                  \
            DECODE_LITERAL(allocator_tag, (decode_pc));                             \
            DECODE_LITERAL(allocator_size, (decode_pc));                            \
            if (allocator_tag == COMPACT_EXTENDED_ALLOCATOR_LIST_TAG_FLOATS) {      \
                allocator_size *= FLOAT_SIZE;                                       \
            } else if (allocator_tag == COMPACT_EXTENDED_ALLOCATOR_LIST_TAG_FUNS) { \
                allocator_size *= BOXED_FUN_SIZE;                                   \
            }                                                                       \
            need += allocator_size;                                                 \
        }                                                                           \
    } else {                                                                        \
        DECODE_LITERAL(need, decode_pc);                                            \
    }

#ifndef AVM_NO_EMU

static size_t decode_nbits_integer(Context *ctx, const uint8_t *encoded, term *out_term)
{
    UNUSED(ctx);
    UNUSED(out_term);

    const uint8_t *new_encoded = encoded;
    uint32_t len;
    DECODE_LITERAL(len, new_encoded);
    // TODO: check this: actually should be enough: len = *(new_encoded)++ >> 4;
    // it seems that likely range is something like from 9 (9 + 0) to 24 (9 + 15)
    // that is 192 bits integer

    len += 9;

    return (new_encoded - encoded) + len;
}

// About X macro: https://en.wikipedia.org/wiki/X_macro
#define X_OPCODE(op_name, num, lower_name, signature) \
    signature,

#define X_OPCODE_HANDLER(op_name, num, lower_name, signature) \
    signature,

#define X_OPCODE_REMOVED(op_name, num, lower_name) \
    NULL,

#define X_OPCODE_SKIP(...) \
    NULL,

static const char *const opcode_signatures[] = {
    NULL,
#include "opcodes.def"
};

#undef X_OPCODE
#undef X_OPCODE_HANDLER
#undef X_OPCODE_REMOVED
#undef X_OPCODE_SKIP

#define OPCODE_SIGNATURES_LEN (sizeof(opcode_signatures) / sizeof(opcode_signatures[0]))

#ifdef ENABLE_TRACE

#define X_OPCODE(op_name, num, lower_name, signature) \
    #lower_name,

#define X_OPCODE_HANDLER(op_name, num, lower_name, signature) \
    #lower_name,

#define X_OPCODE_REMOVED(op_name, num, lower_name) \
    #lower_name,

#define X_OPCODE_SKIP(...) \
    NULL,

static const char *const opcode_names[] = {
    NULL,
#include "opcodes.def"
};

#undef X_OPCODE
#undef X_OPCODE_HANDLER
#undef X_OPCODE_REMOVED
#undef X_OPCODE_SKIP

#endif /* ENABLE_TRACE */

typedef void (*label_opcode_handler_t)(Module *mod, struct ListHead *line_refs,
    const uint8_t **current_pc, int arg_index, uint32_t u32_arg);

static void handle_fmove_opcode(Module *mod, struct ListHead *line_refs, const uint8_t **current_pc,
    int arg_index, uint32_t u32_arg)
{
    UNUSED(mod);
    UNUSED(line_refs);
    UNUSED(arg_index);
    UNUSED(u32_arg);

    const uint8_t *pc = *current_pc;
    if (*pc == COMPACT_EXTENDED_FP_REGISTER) {
        uint32_t freg;
        DECODE_FP_REGISTER(freg, pc);
        UNUSED(freg);
        DEST_REGISTER(dreg);
        DECODE_DEST_REGISTER(dreg, pc);

    } else {
        term src;
        DECODE_COMPACT_TERM(src, pc);
        UNUSED(src);
        uint32_t freg;
        DECODE_FP_REGISTER(freg, pc);
        UNUSED(freg);
    }
    *current_pc = pc;
}

static void handle_bs_match_opcode(Module *mod, struct ListHead *line_refs,
    const uint8_t **current_pc, int arg_index, uint32_t u32_arg)
{
    UNUSED(mod);
    UNUSED(line_refs);
    UNUSED(u32_arg);

    if (arg_index != 2) {
        return;
    }

    const uint8_t *pc = *current_pc;
    DECODE_EXTENDED_LIST_TAG(pc);
    int list_len;
    DECODE_LITERAL(list_len, pc);
    int j = 0;
    while (j < list_len) {
        term command;
        DECODE_ATOM(command, pc);
        j++;
        uint32_t tmp;
        term t;
        DEST_REGISTER(dreg);

        UNUSED(tmp);
        UNUSED(t);
        switch (command) {
            case ENSURE_AT_LEAST_ATOM:
                DECODE_LITERAL(tmp, pc);
                j++;
                DECODE_LITERAL(tmp, pc);
                j++;
                break;
            case ENSURE_EXACTLY_ATOM:
                DECODE_LITERAL(tmp, pc);
                j++;
                break;
            case INTEGER_ATOM:
                DECODE_LITERAL(tmp, pc);
                j++;
                DECODE_COMPACT_TERM(t, pc);
                j++;
                DECODE_COMPACT_TERM(t, pc);
                j++;
                DECODE_LITERAL(tmp, pc);
                j++;
                DECODE_DEST_REGISTER(dreg, pc);
                j++;
                break;
            case BINARY_ATOM:
                DECODE_LITERAL(tmp, pc);
                j++;
                DECODE_COMPACT_TERM(t, pc);
                j++;
                DECODE_LITERAL(tmp, pc);
                j++;
                DECODE_LITERAL(tmp, pc);
                j++;
                DECODE_DEST_REGISTER(dreg, pc);
                j++;
                break;
            case GET_TAIL_ATOM:
                DECODE_LITERAL(tmp, pc);
                j++;
                DECODE_LITERAL(tmp, pc);
                j++;
                DECODE_DEST_REGISTER(dreg, pc);
                j++;
                break;
            case EQUAL_COLON_EQUAL_ATOM:
                DECODE_NIL(pc);
                j++;
                DECODE_LITERAL(tmp, pc);
                j++;
                DECODE_LITERAL(tmp, pc);
                j++;
                break;
            case SKIP_ATOM:
                DECODE_LITERAL(tmp, pc);
                j++;
                break;
            default:
                fprintf(stderr, "bs_match loader: unknown command %i\n",
                    (int) term_to_atom_index(command));
                AVM_ABORT();
        }
    }
    *current_pc = pc;
}

static void handle_label_opcode(Module *mod, struct ListHead *line_refs, const uint8_t **current_pc,
    int arg_index, uint32_t u32_arg)
{
    UNUSED(line_refs);
    UNUSED(arg_index);

    module_add_label(mod, u32_arg, *current_pc);
}

static void handle_line_opcode(Module *mod, struct ListHead *line_refs, const uint8_t **current_pc,
    int arg_index, uint32_t u32_arg)
{
    UNUSED(arg_index);
    UNUSED(u32_arg);

    const uint8_t *pc = *current_pc;
    unsigned int offset = pc - mod->code->code;
    uint32_t line_ref;
    DECODE_LITERAL(line_ref, pc);
    *current_pc = pc;

    module_insert_line_ref_offset(mod, line_refs, line_ref, offset);
}

#define X_OPCODE(op_name, num, lower_name, signature) \
    NULL,

#define X_OPCODE_HANDLER(op_name, num, lower_name, signature) \
    handle_##lower_name##_opcode,

#define X_OPCODE_REMOVED(op_name, num, lower_name) \
    NULL,

#define X_OPCODE_SKIP(...) \
    NULL,

static label_opcode_handler_t const opcode_handlers[] = {
    NULL,
#include "opcodes.def"
};

#undef X_OPCODE
#undef X_OPCODE_HANDLER
#undef X_OPCODE_REMOVED
#undef X_OPCODE_SKIP

static int parse_core_chunk(Module *mod, struct ListHead *line_refs)
{
    TRACE("-- Loading code\n");
    SMP_MODULE_LOCK(mod);
    const uint8_t *code = mod->code->code;
    const uint8_t *pc = code;

    while (1) {
        uint8_t opcode = *pc++;

        if (UNLIKELY(opcode >= OPCODE_SIGNATURES_LEN)) {
            fprintf(stderr, "missing opcode: %i\n", (int) opcode);
            AVM_ABORT();
        }

        const char *opcode_signature = opcode_signatures[opcode];

        TRACE("%s", opcode_names[opcode]);

        if (opcode_signature == NULL) {
            fprintf(stderr, "missing opcode: %i\n", (int) opcode);
            AVM_ABORT();
        }

        uint32_t u32_arg = 0;

        int arg_index = 0;
        int list_remaining = 0;
        int loop_start = 0;

        while (opcode_signature[arg_index]) {
            switch (opcode_signature[arg_index]) {
                case '[': /* list loop: decode extended list tag + count */ {
                    DECODE_EXTENDED_LIST_TAG(pc);
                    DECODE_LITERAL(list_remaining, pc);
                    TRACE(" [%i]", list_remaining);
                    arg_index++;
                    loop_start = arg_index;
                    int body_len = 0;
                    while (opcode_signature[arg_index + body_len] != ']') {
                        body_len++;
                    }
                    if (list_remaining == 0) {
                        arg_index += body_len + 1;
                    } else if (body_len > 1 && (list_remaining % body_len) != 0) {
                        fprintf(stderr, "Invalid list length %i, not a multiple of %i\n",
                            list_remaining, body_len);
                        AVM_ABORT();
                    }
                    continue;
                }

                case ']': /* end list: jump back if items remain */ {
                    if (list_remaining > 0) {
                        arg_index = loop_start;
                    } else {
                        arg_index++;
                    }
                    continue;
                }

                case 's': /* source term */
                case 'c': /* constant */ {
                    term t;
                    DECODE_COMPACT_TERM(t, pc);
                    UNUSED(t);
                    TRACE(" s");
                    break;
                }

                case 'd': /* destination register */
                case 'S': /* source register */ {
                    DEST_REGISTER(dreg);
                    DECODE_DEST_REGISTER(dreg, pc);
                    TRACE(" %c%i", T_DEST_REG(dreg));
                    break;
                }

                case 'x': /* x register */ {
                    uint32_t reg;
                    DECODE_XREG(reg, pc);
                    USED_BY_TRACE(reg);
                    TRACE(" x%u", reg);
                    break;
                }

                case 'y': /* y register */ {
                    uint32_t reg;
                    DECODE_YREG(reg, pc);
                    USED_BY_TRACE(reg);
                    TRACE(" y%u", reg);
                    break;
                }

                case 'a': /* atom */ {
                    term atom;
                    DECODE_ATOM(atom, pc);
                    USED_BY_TRACE(atom);
                    TRACE(" a%lu", (unsigned long) term_to_atom_index(atom));
                    break;
                }

                case 'j': /* fail label (0 allowed) */
                case 'f': /* fail label (non-zero) */ {
                    DECODE_LABEL(u32_arg, pc);
                    TRACE(" f%u", u32_arg);
                    break;
                }

                case 'm': /* atom or label */ {
                    term atom;
                    uint32_t label = 0;
                    DECODE_ATOM_OR_LABEL(atom, label, pc);
                    UNUSED(atom);
                    USED_BY_TRACE(label);
                    TRACE(" m%u", label);
                    break;
                }

                case 't': /* small word (12 bits) */
                case 'I': /* wider word (32 bits) */
                case 'A': /* arity */
                case 'P': /* tuple/byte offset */
                case 'Q': /* stack/frame offset */
                case 'e': /* export/import index */
                case 'b': /* BIF index */
                case 'F': /* fun/lambda index */ {
                    DECODE_LITERAL(u32_arg, pc);
                    TRACE(" %c%u", opcode_signature[arg_index], u32_arg);
                    break;
                }

                case 'l': /* floating point register */ {
                    uint32_t reg;
                    DECODE_FP_REGISTER(reg, pc);
                    USED_BY_TRACE(reg);
                    TRACE(" l%u", reg);
                    break;
                }

                case 'z': /* allocator list */ {
                    uint32_t need;
                    DECODE_ALLOCATOR_LIST(need, pc);
                    USED_BY_TRACE(need);
                    TRACE(" z%u", need);
                    break;
                }

                case '$': /* end of code section */ {
                    SMP_MODULE_UNLOCK(mod);
                    return pc - code - 1;
                }

                case '-': /* handler placeholder */ {
                    break;
                }

                default: {
                    fprintf(stderr, "unknown signature: %c\n", opcode_signature[arg_index]);
                    AVM_ABORT();
                }
            }

            list_remaining--;

            label_opcode_handler_t opcode_handler = opcode_handlers[opcode];
            if (opcode_handler) {
                opcode_handler(mod, line_refs, &pc, arg_index, u32_arg);
            }

            arg_index++;
        }
        TRACE("\n");
    }

    return 0;
}

#endif /* AVM_NO_EMU */

static enum ModuleLoadResult module_populate_atoms_table(Module *this_module, uint8_t *table_data, GlobalContext *glb)
{
    int atoms_count = READ_32_UNALIGNED(table_data + 8);

    enum EnsureAtomsOpt ensure_opts = EnsureAtomsNoOpts;
    if (atoms_count < 0) {
        ensure_opts = EnsureLongEncoding;
        atoms_count = -atoms_count;
    }

    const char *current_atom = (const char *) table_data + 12;

    this_module->local_atoms_to_global_table = calloc(atoms_count + 1, sizeof(int));
    if (IS_NULL_PTR(this_module->local_atoms_to_global_table)) {
        fprintf(stderr, "Cannot allocate memory while loading module (line: %i).\n", __LINE__);
        return MODULE_ERROR_FAILED_ALLOCATION;
    }

    enum AtomTableEnsureAtomResult ensure_result = atom_table_ensure_atoms(
        glb->atom_table, current_atom, atoms_count, this_module->local_atoms_to_global_table + 1, ensure_opts);
    switch (ensure_result) {
        case AtomTableEnsureAtomAllocFail: {
            fprintf(stderr, "Cannot allocate memory while loading module (line: %i).\n", __LINE__);
            return MODULE_ERROR_FAILED_ALLOCATION;
        }
        case AtomTableEnsureAtomInvalidLen:
        case AtomTableEnsureAtomNotFound: {
            return MODULE_ERROR_INVALID;
        }
        case AtomTableEnsureAtomOk: {
            return MODULE_LOAD_OK;
        }
        default:
            UNREACHABLE();
    }
}

static inline size_t record_value32_byte_len(uint8_t first_byte)
{
    switch ((first_byte >> 3) & 0x3) {
        case 0:
        case 2:
            return 1;
        case 1:
            return 2;
        case 3: {
            uint8_t sz = (first_byte >> 5) + 2;
            if (sz > 4) {
                return 0;
            }
            return (size_t) (1u + sz);
        }
        default:
            return 0;
    }
}

// Decode a small compact-encoded literal (as used for the length of extended
// integers). Returns false if it doesn't fit the 1 or 2 bytes forms.
static inline bool record_decode_small_literal(const uint8_t *pc, const uint8_t *pc_end, uint32_t *value, size_t *byte_len)
{
    if (UNLIKELY(pc >= pc_end)) {
        return false;
    }
    switch ((pc[0] >> 3) & 0x3) {
        case 0:
        case 2:
            *value = pc[0] >> 4;
            *byte_len = 1;
            return true;
        case 1:
            if (UNLIKELY(pc_end - pc < 2)) {
                return false;
            }
            *value = ((uint32_t) (pc[0] & 0xE0) << 3) | pc[1];
            *byte_len = 2;
            return true;
        default:
            return false;
    }
}

static inline size_t record_compact_term_byte_len(const uint8_t *pc, const uint8_t *pc_end)
{
    if (UNLIKELY(pc >= pc_end)) {
        return 0;
    }
    uint8_t first_byte = *pc;
    switch (first_byte & 0xF) {
        case COMPACT_LARGE_LITERAL:
        case COMPACT_LITERAL: {
            switch ((first_byte >> 3) & 0x3) {
                case 0:
                case 2:
                    return 1;
                case 1:
                    return 2;
                case 3: {
                    uint8_t sz = (first_byte >> 5) + 2;
                    return (size_t) (1u + sz);
                }
                default:
                    return 0;
            }
        }
        case COMPACT_INTEGER:
        case COMPACT_ATOM:
        case COMPACT_XREG:
        case COMPACT_YREG:
            return 1;
        case COMPACT_EXTENDED:
            if (first_byte == COMPACT_EXTENDED_LITERAL) {
                if (UNLIKELY((size_t) (pc_end - pc) < 2)) {
                    return 0;
                }
                size_t inner = record_value32_byte_len(pc[1]);
                if (inner == 0) {
                    return 0;
                }
                return 1u + inner;
            }
            return 0; // other extended tags not expected in record defaults
        case COMPACT_LARGE_INTEGER:
        case COMPACT_LARGE_ATOM:
            switch (first_byte & COMPACT_LARGE_IMM_MASK) {
                case COMPACT_11BITS_VALUE:
                    return 2;
                case COMPACT_NBITS_VALUE: {
                    int sz = (first_byte >> 5) + 2;
                    if (sz > 8) {
                        // Extended integer: 9 + N bytes, N as a compact literal
                        // following the first byte.
                        if ((first_byte & 0xF) != COMPACT_LARGE_INTEGER) {
                            return 0;
                        }
                        uint32_t extra;
                        size_t len_bytes;
                        if (!record_decode_small_literal(pc + 1, pc_end, &extra, &len_bytes)) {
                            return 0;
                        }
                        return 1u + len_bytes + 9u + extra;
                    }
                    return (size_t) (1u + sz);
                }
                default:
                    return 0;
            }
        case COMPACT_LARGE_XREG:
        case COMPACT_LARGE_YREG:
            return 2;
        default:
            return 0;
    }
}

#define RECS_RANGE_CHECK_VALUE(decode_pc, pc_end, expected_tag, fail_label)    \
    do {                                                                       \
        if (UNLIKELY((decode_pc) >= (pc_end)                                   \
                || (*(decode_pc) &0x7) != (expected_tag))) {                   \
            goto fail_label;                                                   \
        }                                                                      \
        size_t _len = record_value32_byte_len(*(decode_pc));                   \
        if (UNLIKELY(_len == 0 || (size_t) ((pc_end) - (decode_pc)) < _len)) { \
            goto fail_label;                                                   \
        }                                                                      \
    } while (0)

static enum ModuleLoadResult module_load_records_table(Module *mod, const uint8_t *recs_chunk, unsigned long recs_size)
{
    mod->records_count = 0;
    mod->records_table = NULL;

    if (recs_chunk == NULL || recs_size < 12) {
        return MODULE_LOAD_OK;
    }

    const uint8_t *pc = recs_chunk + IFF_SECTION_HEADER_SIZE;
    const uint8_t *pc_end = recs_chunk + IFF_SECTION_HEADER_SIZE + recs_size;
    pc += 4; // skip version
    uint32_t num_records = READ_32_UNALIGNED(pc);
    pc += 4;
    pc += 4; // skip total fields count

    if (num_records == 0) {
        return MODULE_LOAD_OK;
    }

    if (UNLIKELY(num_records > (recs_size - 12) / 5)) {
        fprintf(stderr, "Error: Recs chunk claims %u records but is only %lu bytes.\n",
            (unsigned) num_records, recs_size);
        return MODULE_ERROR_INVALID;
    }

    // Write through a non-const local during load; publish to the
    // const-qualified mod->records_table once fully initialized so a
    // failed/partial load leaves the module with records_count == 0
    // and module_destroy has nothing to walk.
    struct RecordDef *table = calloc(num_records, sizeof(struct RecordDef));
    if (IS_NULL_PTR(table)) {
        return MODULE_ERROR_FAILED_ALLOCATION;
    }

    term module_atom = module_get_name(mod);
    for (uint32_t r = 0; r < num_records; r++) {
        if (UNLIKELY(pc >= pc_end)) {
            goto truncated;
        }
        // Skip the synthetic call_last opcode byte (5).
        pc++;

        term record_name;
        RECS_RANGE_CHECK_VALUE(pc, pc_end, COMPACT_ATOM, truncated);
        DECODE_ATOM(record_name, pc);
        table[r].module = module_atom;
        table[r].name = record_name;

        term exported_atom;
        RECS_RANGE_CHECK_VALUE(pc, pc_end, COMPACT_ATOM, truncated);
        DECODE_ATOM(exported_atom, pc);
        table[r].is_exported = (exported_atom == TRUE_ATOM);

        if (UNLIKELY(pc >= pc_end || *pc != COMPACT_EXTENDED_LIST)) {
            goto truncated;
        }
        pc++; // skip extended_list tag

        uint32_t list_count;
        RECS_RANGE_CHECK_VALUE(pc, pc_end, COMPACT_LITERAL, truncated);
        DECODE_LITERAL(list_count, pc);

        // list_count counts both names and defaults (name, default pairs).
        if (UNLIKELY(list_count % 2 != 0)) {
            goto truncated;
        }
        size_t num_fields = list_count / 2;
        struct RecordFieldDef *fields = NULL;
        if (num_fields > 0) {
            if (UNLIKELY(num_fields > (size_t) (pc_end - pc) / 2)) {
                goto truncated;
            }
            fields = calloc(num_fields, sizeof(struct RecordFieldDef));
            if (IS_NULL_PTR(fields)) {
                goto alloc_failed;
            }
            table[r].fields = fields;
        }
        table[r].num_fields = num_fields;

        for (size_t f = 0; f < num_fields; f++) {
            term field_name;
            RECS_RANGE_CHECK_VALUE(pc, pc_end, COMPACT_ATOM, truncated);
            DECODE_ATOM(field_name, pc);
            fields[f].name = field_name;

            if (UNLIKELY(pc >= pc_end)) {
                goto truncated;
            }
            if (*pc == 0) {
                fields[f].default_encoded = NULL;
                pc++;
            } else {
                size_t default_len = record_compact_term_byte_len(pc, pc_end);
                if (UNLIKELY(default_len == 0
                        || (size_t) (pc_end - pc) < default_len)) {
                    goto truncated;
                }
                fields[f].default_encoded = pc;
                pc += default_len;
            }
        }
    }

    mod->records_table = table;
    mod->records_count = num_records;
    return MODULE_LOAD_OK;

truncated:
    fprintf(stderr, "Error: Recs chunk truncated or malformed.\n");
    for (uint32_t r = 0; r < num_records; r++) {
        free((struct RecordFieldDef *) table[r].fields);
    }
    free(table);
    return MODULE_ERROR_INVALID;

alloc_failed:
    for (uint32_t r = 0; r < num_records; r++) {
        free((struct RecordFieldDef *) table[r].fields);
    }
    free(table);
    return MODULE_ERROR_FAILED_ALLOCATION;
}

#undef RECS_RANGE_CHECK_VALUE

const struct RecordDef *module_find_record_def(const Module *mod, term record_name)
{
    for (size_t i = 0; i < mod->records_count; i++) {
        if (mod->records_table[i].name == record_name) {
            return &mod->records_table[i];
        }
    }
    return NULL;
}

const struct RecordDef *module_find_record_def_global(
    GlobalContext *global, term module_name, term record_name)
{
    if (!term_is_atom(module_name) || !term_is_atom(record_name)) {
        return NULL;
    }
    Module *mod = globalcontext_get_module(global, term_to_atom_index(module_name));
    if (mod == NULL) {
        return NULL;
    }
    return module_find_record_def(mod, record_name);
}

// Decode an extended (more than 8 bytes) integer default. The encoding was
// validated by record_compact_term_byte_len when loading the table.
static term module_decode_record_default_bigint(Context *ctx, const uint8_t *pc)
{
    uint32_t extra;
    size_t len_bytes;
    // Bounds were checked at load time, any end pointer large enough does.
    if (UNLIKELY(!record_decode_small_literal(pc + 1, pc + 3, &extra, &len_bytes))) {
        return term_invalid_term();
    }
    size_t bytes_size = 9u + extra;
    const uint8_t *bytes = pc + 1 + len_bytes;

    intn_integer_sign_t sign;
    intn_digit_t bigint[INTN_MAX_RES_LEN];
    int count = intn_from_integer_bytes(bytes, bytes_size, IntnSigned, bigint, &sign);
    if (UNLIKELY(count < 0)) {
        return term_invalid_term();
    }
    count = (int) intn_count_digits(bigint, (size_t) count);

    Heap heap;
    if (intn_fits_int64(bigint, (size_t) count, sign)) {
        int64_t value = intn_to_int64(bigint, (size_t) count, sign);
        size_t boxed_size = term_boxed_integer_size(value);
        if (boxed_size == 0) {
            return term_from_int((avm_int_t) value);
        }
        if (UNLIKELY(memory_init_heap(&heap, boxed_size) != MEMORY_GC_OK)) {
            return term_invalid_term();
        }
        memory_heap_append_heap(&ctx->heap, &heap);
        return term_make_maybe_boxed_int64(value, &heap);
    }

    size_t intn_data_size;
    size_t rounded_res_len;
    term_bigint_size_requirements((size_t) count, &intn_data_size, &rounded_res_len);
    if (UNLIKELY(memory_init_heap(&heap, BOXED_BIGINT_HEAP_SIZE(intn_data_size)) != MEMORY_GC_OK)) {
        return term_invalid_term();
    }
    term bigint_term = term_create_uninitialized_bigint(intn_data_size, (term_integer_sign_t) sign, &heap);
    term_initialize_bigint(bigint_term, bigint, (size_t) count, rounded_res_len);
    memory_heap_append_heap(&ctx->heap, &heap);
    return bigint_term;
}

// Allocates via heap fragments (memory_heap_append_heap), not GC. Callers
// (OP_PUT_RECORD, bif_records_get_definition_2, jit_put_record) rely on this
// so terms already produced in the same loop remain valid across iterations.
term module_decode_record_default(Module *mod, Context *ctx, const uint8_t *pc)
{
    uint8_t b0 = pc[0];
    switch (b0 & 0xF) {
        case COMPACT_LITERAL:
        case COMPACT_INTEGER:
            switch ((b0 >> 3) & 0x3) {
                case 0:
                case 2:
                    return term_from_int(b0 >> 4);
                case 1:
                    return term_from_int(((avm_int_t) (b0 & 0xE0) << 3) | pc[1]);
                case 3: {
                    uint8_t sz = (b0 >> 5) + 2;
                    avm_int_t val = 0;
                    for (uint8_t vi = 0; vi < sz; vi++) {
                        val = (val << 8) | pc[1 + vi];
                    }
                    return term_from_int(val);
                }
                default:
                    UNREACHABLE();
            }
        case COMPACT_ATOM:
            if (b0 == COMPACT_ATOM) {
                return term_nil();
            }
            return module_get_atom_term_by_id(mod, b0 >> 4);
        case COMPACT_LARGE_ATOM:
            if ((b0 & COMPACT_LARGE_IMM_MASK) == COMPACT_11BITS_VALUE) {
                return module_get_atom_term_by_id(mod, ((b0 & 0xE0) << 3) | pc[1]);
            }
            if ((b0 & COMPACT_LARGE_IMM_MASK) == COMPACT_NBITS_VALUE) {
                size_t sz = (size_t) ((b0 >> 5) + 2);
                // Atom indices are 32-bit; longer encodings cannot resolve.
                if (sz > 4) {
                    return term_invalid_term();
                }
                unsigned int index = 0;
                for (size_t i = 0; i < sz; i++) {
                    index = (index << 8) | pc[1 + i];
                }
                return module_get_atom_term_by_id(mod, (int) index);
            }
            return term_invalid_term();
        case COMPACT_LARGE_INTEGER:
            if ((b0 & COMPACT_LARGE_IMM_MASK) == COMPACT_11BITS_VALUE) {
                return term_from_int(((avm_int_t) (b0 & 0xE0) << 3) | pc[1]);
            }
            if ((b0 & COMPACT_LARGE_IMM_MASK) == COMPACT_NBITS_VALUE) {
                size_t sz = (size_t) ((b0 >> 5) + 2);
                if (sz > 8) {
                    return module_decode_record_default_bigint(ctx, pc);
                }
                // Big-endian signed: sign-extend from MSB.
                avm_int64_t value = (int8_t) pc[1];
                for (size_t i = 1; i < sz; i++) {
                    value = (avm_int64_t) ((uint64_t) value << 8) | pc[1 + i];
                }
                size_t boxed_size = term_boxed_integer_size(value);
                if (boxed_size == 0) {
                    return term_from_int((avm_int_t) value);
                }
                Heap heap;
                if (UNLIKELY(memory_init_heap(&heap, boxed_size) != MEMORY_GC_OK)) {
                    return term_invalid_term();
                }
                memory_heap_append_heap(&ctx->heap, &heap);
                return term_make_maybe_boxed_int64(value, &heap);
            }
            return term_invalid_term();
        case COMPACT_EXTENDED:
            if (b0 == COMPACT_EXTENDED_LITERAL) {
                uint8_t b1 = pc[1];
                int index;
                switch ((b1 >> 3) & 0x3) {
                    case 0:
                    case 2:
                        index = b1 >> 4;
                        break;
                    case 1:
                        index = ((b1 & 0xE0) << 3) | pc[2];
                        break;
                    case 3: {
                        int sz = (b1 >> 5) + 2;
                        index = 0;
                        for (int i = 0; i < sz; i++) {
                            index = (index << 8) | pc[2 + i];
                        }
                        break;
                    }
                    default:
                        UNREACHABLE();
                }
                return module_load_literal(mod, index, ctx);
            }
            return term_invalid_term();
        default:
            return term_invalid_term();
    }
}

static enum ModuleLoadResult module_build_imported_functions_table(Module *this_module, uint8_t *table_data, GlobalContext *glb)
{
    int functions_count = READ_32_UNALIGNED(table_data + 8);

    this_module->imported_funcs = calloc(functions_count, sizeof(struct ExportedFunction *));
    if (IS_NULL_PTR(this_module->imported_funcs)) {
        fprintf(stderr, "Cannot allocate memory while loading module (line: %i).\n", __LINE__);
        return MODULE_ERROR_FAILED_ALLOCATION;
    }

    for (int i = 0; i < functions_count; i++) {
        int local_module_atom_index = READ_32_UNALIGNED(table_data + i * 12 + 12);
        int local_function_atom_index = READ_32_UNALIGNED(table_data + i * 12 + 4 + 12);
        atom_index_t module_atom = this_module->local_atoms_to_global_table[local_module_atom_index];
        atom_index_t function_atom = this_module->local_atoms_to_global_table[local_function_atom_index];
        uint32_t arity = READ_32_UNALIGNED(table_data + i * 12 + 8 + 12);
        char mfa[MAX_MFA_NAME_LEN];
        atom_table_write_mfa(glb->atom_table, mfa, sizeof(mfa), module_atom, function_atom, arity);

        const struct ExportedFunction *bif = bif_registry_get_handler(mfa);

        if (bif) {
            this_module->imported_funcs[i] = bif;
        } else {
            this_module->imported_funcs[i] = &nifs_get(mfa)->base;
        }

        if (!this_module->imported_funcs[i]) {
            struct UnresolvedFunctionCall *unresolved = malloc(sizeof(struct UnresolvedFunctionCall));
            if (IS_NULL_PTR(unresolved)) {
                fprintf(stderr, "Cannot allocate memory while loading module (line: %i).\n", __LINE__);
                return MODULE_ERROR_FAILED_ALLOCATION;
            }
            unresolved->base.type = UnresolvedFunctionCall;
            unresolved->module_atom_index = this_module->local_atoms_to_global_table[local_module_atom_index];
            unresolved->function_atom_index = this_module->local_atoms_to_global_table[local_function_atom_index];
            unresolved->arity = arity;

            this_module->imported_funcs[i] = &unresolved->base;
        }
    }

    return MODULE_LOAD_OK;
}

#ifdef ENABLE_ADVANCED_TRACE
void module_get_imported_function_module_and_name(const Module *this_module, int index, AtomString *module_atom, AtomString *function_atom, GlobalContext *glb)
{
    const uint8_t *table_data = (const uint8_t *) this_module->import_table;
    int functions_count = READ_32_UNALIGNED(table_data + 8);

    if (UNLIKELY(index > functions_count)) {
        AVM_ABORT();
    }
    int local_module_atom_index = READ_32_UNALIGNED(table_data + index * 12 + 12);
    int local_function_atom_index = READ_32_UNALIGNED(table_data + index * 12 + 4 + 12);
    *module_atom = module_get_atom_string_by_id(this_module, local_module_atom_index, glb);
    *function_atom = module_get_atom_string_by_id(this_module, local_function_atom_index, glb);
}
#endif

void module_get_imported_function_module_and_name_atoms(
    const Module *this_module, int index, term *module_atom, term *function_atom)
{
    const uint8_t *table_data = (const uint8_t *) this_module->import_table;
    int functions_count = READ_32_UNALIGNED(table_data + 8);

    if (UNLIKELY(index >= functions_count)) {
        AVM_ABORT();
    }
    int local_module_atom_index = READ_32_UNALIGNED(table_data + index * 12 + 12);
    int local_function_atom_index = READ_32_UNALIGNED(table_data + index * 12 + 4 + 12);

    *module_atom
        = term_from_atom_index(this_module->local_atoms_to_global_table[local_module_atom_index]);
    *function_atom
        = term_from_atom_index(this_module->local_atoms_to_global_table[local_function_atom_index]);
}

bool module_get_function_from_label(Module *this_module, int label, atom_index_t *function_name, int *arity)
{
#if defined(JIT_JUMPTABLE_IS_DATA) && !defined(AVM_NO_JIT)
    // WASM: resolve continuation labels to their parent BEAM label using the
    // cont_label_map stored in the metadata block.
    if (this_module->native_code) {
        const uint8_t *metadata = jit_wasm_get_lines_metadata((const void *) this_module->native_code);
        if (!IS_NULL_PTR(metadata)) {
            // Skip past lines data to reach cont_label_map
            uint16_t lines_count = metadata[0] | (metadata[1] << 8);
            const uint8_t *cont_map_ptr = metadata + 2 + lines_count * 6;
            uint16_t cont_map_count = cont_map_ptr[0] | (cont_map_ptr[1] << 8);
            cont_map_ptr += 2;
            for (uint16_t i = 0; i < cont_map_count; i++) {
                uint16_t cont_label = cont_map_ptr[0] | (cont_map_ptr[1] << 8);
                uint16_t beam_label = cont_map_ptr[2] | (cont_map_ptr[3] << 8);
                cont_map_ptr += 4;
                if (cont_label == label) {
                    label = beam_label;
                    break;
                }
            }
        }
    }
#endif

    int best_label = -1;
    const uint8_t *export_table_data = (const uint8_t *) this_module->export_table;
    int exports_count = READ_32_UNALIGNED(export_table_data + 8);
    for (int export_index = exports_count - 1; export_index >= 0; export_index--) {
        int fun_atom_index = READ_32_UNALIGNED(export_table_data + (export_index * 12) + 12);
        int fun_arity = READ_32_UNALIGNED(export_table_data + (export_index * 12) + 4 + 12);
        int fun_label = READ_32_UNALIGNED(export_table_data + (export_index * 12) + 8 + 12);
        if (fun_label <= label && best_label < fun_label) {
            best_label = fun_label;
            *arity = fun_arity;
            *function_name = this_module->local_atoms_to_global_table[fun_atom_index];
        }
    }

    const uint8_t *local_table_data = (const uint8_t *) this_module->local_table;
    int locals_count = READ_32_UNALIGNED(local_table_data + 8);
    for (int local_index = locals_count - 1; local_index >= 0; local_index--) {
        int fun_atom_index = READ_32_UNALIGNED(local_table_data + (local_index * 12) + 12);
        int fun_arity = READ_32_UNALIGNED(local_table_data + (local_index * 12) + 4 + 12);
        int fun_label = READ_32_UNALIGNED(local_table_data + (local_index * 12) + 8 + 12);
        if (fun_label <= label && best_label < fun_label) {
            best_label = fun_label;
            *arity = fun_arity;
            *function_name = this_module->local_atoms_to_global_table[fun_atom_index];
        }
    }
    if (UNLIKELY(best_label == -1)) {
        // Couldn't find the function.
        return false;
    }
    return true;
}

size_t module_get_exported_functions_count(Module *this_module)
{
    const uint8_t *table_data = (const uint8_t *) this_module->export_table;
    size_t functions_count = READ_32_UNALIGNED(table_data + 8);
    return functions_count;
}

uint32_t module_search_exported_function(Module *this_module, atom_index_t func_name, int func_arity)
{
    size_t functions_count = module_get_exported_functions_count(this_module);

    const uint8_t *table_data = (const uint8_t *) this_module->export_table;
    for (unsigned int i = 0; i < functions_count; i++) {
        int local_atom_id = READ_32_UNALIGNED(table_data + i * 12 + 12);
        int32_t arity = READ_32_UNALIGNED(table_data + i * 12 + 4 + 12);
        if (func_arity == arity) {
            atom_index_t function_atom_ix = this_module->local_atoms_to_global_table[local_atom_id];
            if (func_name == function_atom_ix) {
                uint32_t label = READ_32_UNALIGNED(table_data + i * 12 + 8 + 12);
                return label;
            }
        }
    }

    return 0;
}

term module_get_exported_functions(Module *this_module, Heap *heap)
{
    size_t functions_count = module_get_exported_functions_count(this_module);
    term result_list = term_nil();

    const uint8_t *table_data = (const uint8_t *) this_module->export_table;
    for (unsigned int i = 0; i < functions_count; i++) {
        int local_atom_id = READ_32_UNALIGNED(table_data + i * 12 + 12);
        atom_index_t function_atom_ix = this_module->local_atoms_to_global_table[local_atom_id];
        int32_t arity = READ_32_UNALIGNED(table_data + i * 12 + 4 + 12);
        term function_tuple = term_alloc_tuple(2, heap);
        term_put_tuple_element(function_tuple, 0, term_from_atom_index(function_atom_ix));
        term_put_tuple_element(function_tuple, 1, term_from_int(arity));
        result_list = term_list_prepend(function_tuple, result_list, heap);
    }
    return result_list;
}

#ifndef AVM_NO_EMU
static void module_add_label(Module *mod, int index, const uint8_t *ptr)
{
    mod->labels[index] = ptr;
}
#endif

Module *module_new_from_iff_binary(GlobalContext *global, const void *iff_binary, unsigned long size)
{
    uint8_t *beam_file = (void *) iff_binary;

    unsigned long offsets[MAX_OFFS];
    unsigned long sizes[MAX_SIZES];
    scan_iff(beam_file, size, offsets, sizes);

    Module *mod = malloc(sizeof(Module));
    if (IS_NULL_PTR(mod)) {
        fprintf(stderr, "Error: Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        return NULL;
    }
    memset(mod, 0, sizeof(Module));

    mod->module_index = -1;

#ifndef AVM_NO_SMP
    mod->mutex = smp_mutex_create();
#endif

    if (UNLIKELY(module_populate_atoms_table(mod, beam_file + offsets[AT8U], global) != MODULE_LOAD_OK)) {
        fprintf(stderr, "Error: Failed to populate atoms table: %s:%i.\n", __FILE__, __LINE__);
        module_destroy(mod);
        return NULL;
    }

    if (UNLIKELY(module_build_imported_functions_table(mod, beam_file + offsets[IMPT], global) != MODULE_LOAD_OK)) {
        fprintf(stderr, "Error: Failed to build imported functions table: %s:%i.\n", __FILE__, __LINE__);
        module_destroy(mod);
        return NULL;
    }

    if (offsets[CODE]) {
        mod->code = (CodeChunk *) (beam_file + offsets[CODE]);
    }
    mod->import_table = beam_file + offsets[IMPT];
    mod->export_table = beam_file + offsets[EXPT];
    mod->local_table = beam_file + offsets[LOCT];
    mod->atom_table = beam_file + offsets[AT8U];
    mod->fun_table = offsets[FUNT] ? beam_file + offsets[FUNT] : NULL;
    mod->str_table = beam_file + offsets[STRT];
    mod->str_table_len = sizes[STRT];
    mod->binary = beam_file;
    mod->binary_size = size;
#ifndef AVM_NO_JIT
    if (offsets[AVMN]) {
        NativeCodeChunk *native_code = (NativeCodeChunk *) (beam_file + offsets[AVMN]);
        // Check compatibility
        if (ENDIAN_SWAP_16(native_code->version) != JIT_FORMAT_VERSION) {
            fprintf(stderr, "Unknown native code chunk version (%d)\n", ENDIAN_SWAP_16(native_code->version));
        } else {
            bool arch_found = false;
            for (int arch_index = 0; arch_index < ENDIAN_SWAP_16(native_code->architectures_count); arch_index++) {
                uint16_t runtime_variant = JIT_VARIANT_PIC;
#ifdef AVM_USE_SINGLE_PRECISION
                runtime_variant |= JIT_VARIANT_FLOAT32;
#endif
#ifdef AVM_JIT_THUMB2
                runtime_variant |= JIT_VARIANT_THUMB2;
#endif
                if (ENDIAN_SWAP_16(native_code->architectures[arch_index].architecture) == JIT_ARCH_TARGET && ENDIAN_SWAP_16(native_code->architectures[arch_index].variant) == runtime_variant) {
                    arch_found = true;
                    size_t arch_offset = ENDIAN_SWAP_32(native_code->architectures[arch_index].offset);
                    size_t arch_code_size;
                    if (arch_index + 1 < ENDIAN_SWAP_16(native_code->architectures_count)) {
                        arch_code_size = ENDIAN_SWAP_32(native_code->architectures[arch_index + 1].offset) - arch_offset;
                    } else {
                        size_t code_section_size = ENDIAN_SWAP_32(native_code->size) - sizeof(native_code->info_size) - ENDIAN_SWAP_32(native_code->info_size);
                        arch_code_size = code_section_size - arch_offset;
                    }
                    size_t header_offset = ENDIAN_SWAP_32(native_code->info_size) + arch_offset + sizeof(native_code->info_size);
                    const uint8_t *arch_code = (const uint8_t *) &native_code->info_size + header_offset;
                    ModuleNativeEntryPoint module_entry_point = sys_map_native_code(arch_code, arch_code_size);
                    module_set_native_code(mod, ENDIAN_SWAP_32(native_code->labels), module_entry_point);

#ifndef AVM_NO_JIT_DWARF
                    // Register debug info with debugger (will check for embedded ELF)
                    const void *chunk_start = (const uint8_t *) &native_code->info_size;
                    size_t chunk_size = ENDIAN_SWAP_32(native_code->size);
                    jit_debug_register_code(mod, chunk_start, chunk_size, module_entry_point);
#endif
                    break;
                }
            }
            if (mod->native_code == NULL) {
                if (arch_found) {
                    fprintf(stderr, "Native code chunk found but it could not be mapped for execution\n");
                } else {
                    fprintf(stderr, "Native code chunk found but no compatible architecture or variant found\n");
                }
            }
        }
    } else {
        ModuleNativeEntryPoint module_entry_point;
        uint32_t labels;
        uint16_t version;
        if (sys_get_cache_native_code(global, mod, &version, &module_entry_point, &labels) && version == JIT_FORMAT_VERSION) {
            module_set_native_code(mod, labels, module_entry_point);
        }
    }
#endif

#if !defined(AVM_NO_JIT) && !defined(AVM_NO_EMU)
    if (mod->native_code == NULL) {
#endif
#ifndef AVM_NO_EMU
        uint32_t num_labels = ENDIAN_SWAP_32(mod->code->labels);
        mod->labels = calloc(num_labels, sizeof(void *));
        if (IS_NULL_PTR(mod->labels)) {
            fprintf(stderr, "Error: Null module labels: %s:%i.\n", __FILE__, __LINE__);
            module_destroy(mod);
            return NULL;
        }
#endif
#if !defined(AVM_NO_JIT) && !defined(AVM_NO_EMU)
    }
#endif

    module_parse_line_table(mod, beam_file + offsets[LINT] + 8, sizes[LINT]);

    if (offsets[LITT]) {
        if (!module_are_literals_compressed(beam_file + offsets[LITT])) {
            mod->literals_data = beam_file + offsets[LITT] + LITT_HEADER_SIZE;
            mod->free_literals_data = 0;

        } else {
#ifdef WITH_ZLIB
            mod->literals_data = module_uncompress_literals(beam_file + offsets[LITT], sizes[LITT]);
            if (IS_NULL_PTR(mod->literals_data)) {
                module_destroy(mod);
                return NULL;
            }
            mod->free_literals_data = 1;
#else
            fprintf(stderr, "Error: zlib required to uncompress literals.\n");
            module_destroy(mod);
            return NULL;
#endif
        }

        mod->literals_table = module_build_literals_table(mod->literals_data);

    } else if (offsets[LITU]) {
        mod->literals_data = beam_file + offsets[LITU] + IFF_SECTION_HEADER_SIZE;
        mod->literals_table = module_build_literals_table(mod->literals_data);
        mod->free_literals_data = 0;

    } else {
        mod->literals_data = NULL;
        mod->literals_table = NULL;
        mod->free_literals_data = 0;
    }

    if (offsets[TYPE]) {
        mod->types_data = beam_file + offsets[TYPE] + IFF_SECTION_HEADER_SIZE;
    } else {
        mod->types_data = NULL;
    }

    const uint8_t *recs_chunk = offsets[RECS] ? beam_file + offsets[RECS] : NULL;
    if (UNLIKELY(module_load_records_table(mod, recs_chunk, sizes[RECS]) != MODULE_LOAD_OK)) {
        fprintf(stderr, "Error: Failed to load native records table: %s:%i.\n", __FILE__, __LINE__);
        module_destroy(mod);
        return NULL;
    }

#ifndef AVM_NO_JIT
    if (mod->native_code == NULL) {
#endif
#ifndef AVM_NO_EMU
        struct ListHead line_refs;
        list_init(&line_refs);
        mod->end_instruction_ii = parse_core_chunk(mod, &line_refs);

        // Create the list of offsets if the module has line informations.
        if (mod->line_refs_table != NULL) {
            // Compute the size of the list
            size_t num_offsets = 0;
            struct ListHead *item = line_refs.next;
            while (item != &line_refs) {
                num_offsets++;
                item = item->next;
            }
            if (num_offsets > 0) {
                mod->line_refs_offsets = malloc(num_offsets * sizeof(unsigned int));
                if (IS_NULL_PTR(mod->line_refs_offsets)) {
                    fprintf(stderr, "Warning: Unable to allocate space for line refs offset, module has %zu offsets.  Line information in stacktraces may be missing\n", num_offsets);
                } else {
                    size_t index = 0;
                    item = line_refs.next;
                    while (item != &line_refs) {
                        struct LineRefOffset *offset = CONTAINER_OF(item, struct LineRefOffset, head);
                        mod->line_refs_offsets[index] = offset->offset;
                        index++;
                        item = item->next;
                    }
                    mod->line_refs_offsets_count = num_offsets;
                }
            }
        }
        // Empty the list
        while (!list_is_empty(&line_refs)) {
            struct ListHead *item = line_refs.next;
            list_remove(item);
            struct LineRefOffset *previous_ref_offset = GET_LIST_ENTRY(item, struct LineRefOffset, head);
            free(previous_ref_offset);
        }
#endif
#ifndef AVM_NO_JIT
    }
#endif

    return mod;
}

COLD_FUNC void module_destroy(Module *module)
{
#ifndef AVM_NO_JIT_DWARF
    // Unregister DWARF debug info from debugger if it was registered
    jit_debug_unregister_code(NULL, module);
#endif

    free(module->labels);
    free(module->imported_funcs);
    free(module->literals_table);
    free(module->local_atoms_to_global_table);
    free(module->line_refs_offsets);
    for (size_t i = 0; i < module->records_count; i++) {
        free((struct RecordFieldDef *) module->records_table[i].fields);
    }
    free((struct RecordDef *) module->records_table);
    if (module->free_literals_data) {
        free(module->literals_data);
    }
#ifndef AVM_NO_JIT
    if (module->native_code) {
        sys_release_native_code(module->native_code);
    }
#endif
#ifndef AVM_NO_SMP
    smp_mutex_destroy(module->mutex);
#endif
    free(module);
}

static bool module_are_literals_compressed(const uint8_t *litT)
{
    uint32_t required_buf_size = READ_32_UNALIGNED(litT + LITT_UNCOMPRESSED_SIZE_OFFSET);
    return (required_buf_size != 0);
}

#ifdef WITH_ZLIB
static void *module_uncompress_literals(const uint8_t *litT, int size)
{
    unsigned int required_buf_size = READ_32_UNALIGNED(litT + LITT_UNCOMPRESSED_SIZE_OFFSET);

    uint8_t *outBuf = malloc(required_buf_size);
    if (IS_NULL_PTR(outBuf)) {
        fprintf(stderr, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        return NULL;
    }

    z_stream infstream;
    infstream.zalloc = Z_NULL;
    infstream.zfree = Z_NULL;
    infstream.opaque = Z_NULL;
    infstream.avail_in = (uInt) (size - IFF_SECTION_HEADER_SIZE);
    infstream.next_in = (Bytef *) (litT + LITT_HEADER_SIZE);
    infstream.avail_out = (uInt) required_buf_size;
    infstream.next_out = (Bytef *) outBuf;

    int ret = inflateInit(&infstream);
    if (ret != Z_OK) {
        fprintf(stderr, "Failed inflateInit\n");
        return NULL;
    }
    ret = inflate(&infstream, Z_NO_FLUSH);
    if (ret != Z_OK) {
        fprintf(stderr, "Failed inflate\n");
        return NULL;
    }
    inflateEnd(&infstream);

    return outBuf;
}
#endif

static struct LiteralEntry *module_build_literals_table(const void *literalsBuf)
{
    uint32_t terms_count = READ_32_UNALIGNED(literalsBuf);

    const uint8_t *pos = (const uint8_t *) literalsBuf + sizeof(uint32_t);

    struct LiteralEntry *literals_table = calloc(terms_count, sizeof(struct LiteralEntry));
    if (IS_NULL_PTR(literals_table)) {
        fprintf(stderr, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        return NULL;
    }
    for (uint32_t i = 0; i < terms_count; i++) {
        uint32_t term_size = READ_32_UNALIGNED(pos);
        literals_table[i].size = term_size;
        literals_table[i].data = pos + sizeof(uint32_t);

        pos += term_size + sizeof(uint32_t);
    }

    return literals_table;
}

term module_load_literal(Module *mod, int index, Context *ctx)
{
    term t = external_term_from_const_literal(mod->literals_table[index].data, mod->literals_table[index].size, ctx);
    if (UNLIKELY(term_is_invalid_term(t))) {
        fprintf(stderr, "Either OOM or invalid term while reading literals_table[%i] from module\n", index);
    }
    return t;
}

term module_get_type_by_index(const Module *mod, int type_index, Context *ctx)
{
    if (IS_NULL_PTR(mod->types_data)) {
        // No Type chunk available, return 'any'
        return globalcontext_make_atom(ctx->global, ATOM_STR("\x3", "any"));
    }

    const uint8_t *types_data = (const uint8_t *) mod->types_data;

    // Parse Type chunk header: Version:32, Count:32
    uint32_t version = READ_32_UNALIGNED(types_data);
    uint32_t count = READ_32_UNALIGNED(types_data + 4);

    // Check if version is supported
    if (version != BEAM_TYPES_VERSION_V3 && version != BEAM_TYPES_VERSION_V4) {
        return globalcontext_make_atom(ctx->global, ATOM_STR("\x3", "any"));
    }

    // Check bounds
    if (type_index >= (int) count) {
        return globalcontext_make_atom(ctx->global, ATOM_STR("\x3", "any"));
    }

    uint16_t has_lower_bound_mask;
    uint16_t has_upper_bound_mask;
    uint16_t has_unit_mask;
    uint16_t type_bits_mask;
    if (version == BEAM_TYPES_VERSION_V4) {
        has_lower_bound_mask = BEAM_TYPE_V4_HAS_LOWER_BOUND;
        has_upper_bound_mask = BEAM_TYPE_V4_HAS_UPPER_BOUND;
        has_unit_mask = BEAM_TYPE_V4_HAS_UNIT;
        type_bits_mask = BEAM_TYPE_V4_BITS_MASK;
    } else {
        has_lower_bound_mask = BEAM_TYPE_V3_HAS_LOWER_BOUND;
        has_upper_bound_mask = BEAM_TYPE_V3_HAS_UPPER_BOUND;
        has_unit_mask = BEAM_TYPE_V3_HAS_UNIT;
        type_bits_mask = BEAM_TYPE_V3_BITS_MASK;
    }

    // Skip to type data
    const uint8_t *type_entries = types_data + 8;
    const uint8_t *pos = type_entries;

    // Skip to the requested type index
    for (int i = 0; i < type_index; i++) {
        uint16_t type_bits = READ_16_UNALIGNED(pos);
        pos += 2;

        // Skip extra data if present
        if (type_bits & has_lower_bound_mask) {
            pos += 8;
        }
        if (type_bits & has_upper_bound_mask) {
            pos += 8;
        }
        if (type_bits & has_unit_mask) {
            pos += 1;
        }
    }

    // Read the target type
    uint16_t type_bits = READ_16_UNALIGNED(pos);
    pos += 2;

    // Parse extra data for bounds and unit
    int64_t lower_bound = INT64_MIN;
    int64_t upper_bound = INT64_MAX;
    uint8_t unit = 1;
    bool has_lower = false;
    bool has_upper = false;

    if (type_bits & has_lower_bound_mask) {
        lower_bound = (int64_t) READ_64_UNALIGNED(pos);
        pos += 8;
        has_lower = true;
    }
    if (type_bits & has_upper_bound_mask) {
        upper_bound = (int64_t) READ_64_UNALIGNED(pos);
        pos += 8;
        has_upper = true;
    }
    if (type_bits & has_unit_mask) {
        unit = *pos + 1; // Stored as unit-1
        pos += 1;
    }

    // Decode type based on TypeBits (matching jit_precompile.erl exact pattern matching)
    // From OTP source code: lib/compiler/src/beam_types.erl decode_type function
    uint16_t type_pattern = type_bits & type_bits_mask;

    switch (type_pattern) {
        case BEAM_TYPE_ATOM:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x6", "t_atom"));

        case BEAM_TYPE_BITSTRING:
            if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
                return globalcontext_make_atom(ctx->global, ATOM_STR("\x3", "any"));
            }
            term type_tuple = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(type_tuple, 0, globalcontext_make_atom(ctx->global, ATOM_STR("\xE", "t_bs_matchable")));
            term_put_tuple_element(type_tuple, 1, term_from_int11(unit));
            return type_tuple;

        case BEAM_TYPE_CONS:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x6", "t_cons"));

        case BEAM_TYPE_FLOAT:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x7", "t_float"));

        case BEAM_TYPE_FUN:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x5", "t_fun"));

        case (BEAM_TYPE_FLOAT | BEAM_TYPE_INTEGER):
            // {t_number, {LowerBound, UpperBound}}
            if (has_lower || has_upper) {
                size_t heap_size = TUPLE_SIZE(2) + TUPLE_SIZE(2);
                if (has_lower && (lower_bound < MIN_NOT_BOXED_INT || lower_bound > MAX_NOT_BOXED_INT)) {
                    heap_size += BOXED_INT64_SIZE;
                }
                if (has_upper && (upper_bound < MIN_NOT_BOXED_INT || upper_bound > MAX_NOT_BOXED_INT)) {
                    heap_size += BOXED_INT64_SIZE;
                }
                if (UNLIKELY(memory_ensure_free(ctx, heap_size) != MEMORY_GC_OK)) {
                    return globalcontext_make_atom(ctx->global, ATOM_STR("\x3", "any"));
                }
                term bounds_tuple = term_alloc_tuple(2, &ctx->heap);

                if (has_lower) {
                    term_put_tuple_element(bounds_tuple, 0, term_make_maybe_boxed_int64(lower_bound, &ctx->heap));
                } else {
                    term_put_tuple_element(bounds_tuple, 0, globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "-inf")));
                }

                if (has_upper) {
                    term_put_tuple_element(bounds_tuple, 1, term_make_maybe_boxed_int64(upper_bound, &ctx->heap));
                } else {
                    term_put_tuple_element(bounds_tuple, 1, globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "+inf")));
                }

                term type_tuple = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(type_tuple, 0, globalcontext_make_atom(ctx->global, ATOM_STR("\x8", "t_number")));
                term_put_tuple_element(type_tuple, 1, bounds_tuple);
                return type_tuple;
            }
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x8", "t_number"));

        case BEAM_TYPE_INTEGER:
            if (has_lower || has_upper) {
                size_t heap_size = TUPLE_SIZE(2) + TUPLE_SIZE(2);
                if (has_lower && (lower_bound < MIN_NOT_BOXED_INT || lower_bound > MAX_NOT_BOXED_INT)) {
                    heap_size += BOXED_INT64_SIZE;
                }
                if (has_upper && (upper_bound < MIN_NOT_BOXED_INT || upper_bound > MAX_NOT_BOXED_INT)) {
                    heap_size += BOXED_INT64_SIZE;
                }
                if (UNLIKELY(memory_ensure_free(ctx, heap_size) != MEMORY_GC_OK)) {
                    return globalcontext_make_atom(ctx->global, ATOM_STR("\x3", "any"));
                }
                term bounds_tuple = term_alloc_tuple(2, &ctx->heap);

                if (has_lower) {
                    term_put_tuple_element(bounds_tuple, 0, term_make_maybe_boxed_int64(lower_bound, &ctx->heap));
                } else {
                    term_put_tuple_element(bounds_tuple, 0, globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "-inf")));
                }

                if (has_upper) {
                    term_put_tuple_element(bounds_tuple, 1, term_make_maybe_boxed_int64(upper_bound, &ctx->heap));
                } else {
                    term_put_tuple_element(bounds_tuple, 1, globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "+inf")));
                }

                term type_tuple = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(type_tuple, 0, globalcontext_make_atom(ctx->global, ATOM_STR("\x9", "t_integer")));
                term_put_tuple_element(type_tuple, 1, bounds_tuple);
                return type_tuple;
            }
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x9", "t_integer"));

        case BEAM_TYPE_MAP:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x5", "t_map"));

        case BEAM_TYPE_NIL:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x3", "nil"));

        case (BEAM_TYPE_NIL | BEAM_TYPE_CONS):
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x6", "t_list"));

        case BEAM_TYPE_PID:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x3", "pid"));

        case BEAM_TYPE_PORT:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "port"));

        case BEAM_TYPE_REFERENCE:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x9", "reference"));

        case BEAM_TYPE_TUPLE:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x7", "t_tuple"));

        case BEAM_TYPE_RECORD:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x8", "t_record"));

        default:
            // Default fallback for any other combination or union types
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x3", "any"));
    }
}

#ifndef AVM_NO_JIT
ModuleNativeEntryPoint module_get_native_entry_point(Module *module, int exported_label)
{
#ifdef JIT_JUMPTABLE_IS_DATA
    // WASM: entry_point is not used by the dispatch loop (it uses
    // JIT_CONTINUATION_FOR_LABEL which stores label+1 and resolves
    // per-thread function pointers lazily). Return NULL if the module
    // hasn't been JIT-compiled yet — the caller will store this but
    // never dereference it.
    if (!module->native_code) {
        return NULL;
    }
    return jit_wasm_get_entry_point((const void *) module->native_code, exported_label);
#else
    assert(module->native_code);
    return (ModuleNativeEntryPoint) (((const uint8_t *) module->native_code) + JIT_JUMPTABLE_OFFSET + JIT_JUMPTABLE_ENTRY_SIZE * exported_label);
#endif
}
#endif

static const struct ExportedFunction *module_create_function(Module *found_module, int exported_label)
{
#ifndef AVM_NO_JIT
    if (found_module->native_code) {
        struct ModuleFunction *mfunc = malloc(sizeof(struct ModuleFunction));
        if (IS_NULL_PTR(mfunc)) {
            fprintf(stderr, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
            return NULL;
        }
        mfunc->base.type = ModuleNativeFunction;
        mfunc->target = found_module;
#ifdef JIT_JUMPTABLE_IS_DATA
        // WASM: the dispatch loop uses label (via JIT_CONTINUATION_FOR_LABEL)
        // to resolve per-thread function pointers lazily.
        // label and entry_point share a union, so don't write entry_point.
        mfunc->label = exported_label;
#else
        // entry_point overwrites label in the union
        mfunc->entry_point = module_get_native_entry_point(found_module, exported_label);
#endif

        return &mfunc->base;
    } else {
#endif
        struct ModuleFunction *mfunc = malloc(sizeof(struct ModuleFunction));
        if (IS_NULL_PTR(mfunc)) {
            fprintf(stderr, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
            return NULL;
        }
        mfunc->base.type = ModuleFunction;
        mfunc->target = found_module;
        mfunc->label = exported_label;

        return &mfunc->base;
#ifndef AVM_NO_JIT
    }
#endif
}

const struct ExportedFunction *module_resolve_function0(Module *mod, int import_table_index, struct UnresolvedFunctionCall *unresolved, GlobalContext *glb)
{
    Module *found_module = globalcontext_get_module(glb, unresolved->module_atom_index);

    if (LIKELY(found_module != NULL)) {
        int exported_label = module_search_exported_function(found_module, unresolved->function_atom_index, unresolved->arity);
        if (exported_label == 0) {
            char buf[MAX_MFA_NAME_LEN];
            atom_table_write_mfa(glb->atom_table, buf, MAX_MFA_NAME_LEN, unresolved->module_atom_index, unresolved->function_atom_index, unresolved->arity);
            fprintf(stderr, "Warning: function %s cannot be resolved.\n", buf);
            return NULL;
        }
        const struct ExportedFunction *exported_function = module_create_function(found_module, exported_label);
        if (IS_NULL_PTR(exported_function)) {
            return NULL;
        }
        mod->imported_funcs[import_table_index] = exported_function;
        free(unresolved);
        return exported_function;
    } else {
        size_t atom_string_len;
        const uint8_t *atom_string_data = atom_table_get_atom_string(glb->atom_table, unresolved->module_atom_index, &atom_string_len);
        fprintf(stderr, "Warning: module %.*s cannot be resolved.\n", (int) atom_string_len, atom_string_data);
        return NULL;
    }
}

static bool module_check_line_refs(Module *mod, const uint8_t **data, size_t len)
{
    // assert pos >= *data
    const uint8_t *pos = *data;
    size_t i = 0;
    while (i < mod->line_refs_count) {
        if ((size_t) (pos - *data) > len) {
            fprintf(stderr, "Invalid line_ref: expected tag.\n");
            return false;
        }
        uint8_t tag = *pos;
        switch (tag & 0x0F) {
            case COMPACT_INTEGER: {
                ++i;
                ++pos;
                break;
            }
            case COMPACT_LARGE_INTEGER: {
                ++pos;
                switch (tag & COMPACT_LARGE_IMM_MASK) {
                    case COMPACT_11BITS_VALUE: {
                        ++pos;
                        break;
                    }
                    case COMPACT_NBITS_VALUE: {
                        int sz = (tag >> 5) + 2;
                        if (UNLIKELY(sz > 4)) {
                            fprintf(stderr, "Invalid line_ref: expected extended int with sz <= 4 (line number <= 2^31)");
                            return false;
                        }
                        pos += sz;
                        break;
                    }
                    default:
                        fprintf(stderr, "Invalid line_ref: expected extended int -- tag = %u", (unsigned int) tag);
                        return false;
                }
                if ((size_t) (pos - *data) > len) {
                    fprintf(stderr, "Invalid line_ref: expected extended int.\n");
                    return false;
                }
                ++i;
                break;
            }
            case COMPACT_ATOM: {
                uint16_t location_ix = ((tag & 0xF0) >> 4);
                if (location_ix > mod->locations_count) {
                    fprintf(stderr, "Invalid line_ref: location_ix = %d is greater than locations_count = %d.\n", (int) location_ix, (int) mod->locations_count);
                    return false;
                }
                ++pos;
                break;
            }
            case COMPACT_LARGE_ATOM: {
                // We don't support more than 11bits (2048) locations.
                if (UNLIKELY((tag & COMPACT_LARGE_IMM_MASK) != COMPACT_11BITS_VALUE)) {
                    fprintf(stderr, "Invalid line_ref: location_ix is larger than 2048.\n");
                    return false;
                }
                uint16_t high_order_3_bits = (tag & 0xE0);
                ++pos;
                if ((size_t) (pos - *data) > len) {
                    fprintf(stderr, "Invalid line_ref: expected extended atom.\n");
                    return false;
                }
                uint8_t next_byte = *pos;
                uint16_t location_ix = ((high_order_3_bits << 3) | next_byte);
                if (location_ix > mod->locations_count) {
                    fprintf(stderr, "Invalid line_ref: location_ix = %d is greater than locations_count = %d.\n", (int) location_ix, (int) mod->locations_count);
                    return false;
                }
                ++pos;
                break;
            }
            default:
                fprintf(stderr, "Unsupported line_ref tag: %u\n", tag);
                return false;
        }
    }

    *data = pos;
    return true;
}

static bool module_check_locations(Module *mod, const uint8_t *data, size_t len)
{
    const uint8_t *pos = data;
    for (size_t i = 1; i <= mod->locations_count; i++) {
        if ((size_t) ((pos + 2) - data) > len) {
            fprintf(stderr, "Invalid filename: expected 16-bit size.\n");
            return false;
        }
        uint16_t size = READ_16_UNALIGNED(pos);
        pos += 2;
        if ((size_t) ((pos + size) - data) > len) {
            fprintf(stderr, "Invalid filename: expected filename data (%u bytes).\n", size);
            return false;
        }
        pos += size;
    }

    return true;
}

static bool module_get_line_ref(Module *mod, uint16_t line_ref, uint32_t *out_line, uint16_t *out_location)
{
    // First is undefined
    if (line_ref == 0) {
        *out_line = 0;
        *out_location = 0;
        return true;
    }

    const uint8_t *pos = mod->line_refs_table;
    uint16_t location_ix = 0;
    size_t i = 1;
    while (i <= mod->line_refs_count) {
        uint8_t tag = *pos;
        switch (tag & 0x0F) {
            case COMPACT_INTEGER: {
                if (i == line_ref) {
                    uint32_t line_idx = ((tag & 0xF0) >> 4);
                    *out_line = line_idx;
                    *out_location = location_ix;
                    return true;
                }
                ++i;
                ++pos;
                break;
            }
            case COMPACT_LARGE_INTEGER: {
                uint32_t line_idx;
                switch (tag & COMPACT_LARGE_IMM_MASK) {
                    case COMPACT_11BITS_VALUE: {
                        uint16_t high_order_3_bits = (tag & 0xE0);
                        line_idx = ((high_order_3_bits << 3) | pos[1]);
                        pos += 2;
                        break;
                    }
                    case COMPACT_NBITS_VALUE: {
                        pos++;
                        int sz = (tag >> 5) + 2;
                        line_idx = 0;
                        for (int i = 0; i < sz; i++) {
                            line_idx = line_idx * 256 + pos[i];
                        }
                        pos += sz;
                        break;
                    }
                    default:
                        UNREACHABLE();
                }
                if (i == line_ref) {
                    *out_line = line_idx;
                    *out_location = location_ix;
                    return true;
                }
                ++i;
                break;
            }
            case COMPACT_ATOM: {
                location_ix = ((tag & 0xF0) >> 4);
                ++pos;
                break;
            }
            case COMPACT_LARGE_ATOM: {
                uint16_t high_order_3_bits = (tag & 0xE0);
                location_ix = ((high_order_3_bits << 3) | pos[1]);
                pos += 2;
                break;
            }
            default:
                UNREACHABLE();
        }
    }

    return false;
}

static bool module_get_location(Module *mod, uint16_t location_ix, size_t *filename_len, const uint8_t **filename)
{
    // 0 is module.erl
    if (location_ix == 0) {
        *filename_len = 0;
        if (filename) {
            *filename = NULL;
        }
        return true;
    }

    const uint8_t *pos = mod->locations_table;
    for (size_t i = 1; i <= mod->locations_count; i++) {
        uint16_t size = READ_16_UNALIGNED(pos);
        pos += 2;
        if (i == location_ix) {
            *filename_len = size;
            if (filename) {
                *filename = pos;
            }
            return true;
        }
        pos += size;
    }

    return false;
}

static void module_parse_line_table(Module *mod, const uint8_t *data, size_t len)
{
    if (len == 0) {
        mod->line_refs_count = 0;
        mod->line_refs_table = NULL;
        mod->locations_count = 0;
        mod->locations_table = NULL;
        return;
    }

    const uint8_t *pos = data;

    CHECK_FREE_SPACE(4, "Error reading Line chunk: version\n");
    uint32_t version = READ_32_UNALIGNED(pos);
    if (UNLIKELY(version != 0)) {
        fprintf(stderr, "Warning: Unsupported line version %" PRIu32 ". Line information in stacktraces may be missing\n", version);
        return;
    }
    pos += 4;

    CHECK_FREE_SPACE(4, "Error reading Line chunk: flags\n");
    uint32_t _flags = READ_32_UNALIGNED(pos);
    UNUSED(_flags);
    pos += 4;

    CHECK_FREE_SPACE(4, "Error reading Line chunk: num_instr\n");
    uint32_t _num_instr = READ_32_UNALIGNED(pos);
    UNUSED(_num_instr);
    pos += 4;

    CHECK_FREE_SPACE(4, "Error reading Line chunk: num_refs\n");
    mod->line_refs_count = READ_32_UNALIGNED(pos);
    pos += 4;

    CHECK_FREE_SPACE(4, "Error reading Line chunk: num_filenames\n");
    mod->locations_count = READ_32_UNALIGNED(pos);
    pos += 4;

    mod->line_refs_table = pos;

    if (UNLIKELY(!module_check_line_refs(mod, &pos, len - (pos - data)))) {
        mod->line_refs_count = 0;
        mod->line_refs_table = NULL;
        mod->locations_count = 0;
        mod->locations_table = NULL;
        return;
    }

    mod->locations_table = pos;

    if (UNLIKELY(!module_check_locations(mod, pos, len - (pos - data)))) {
        mod->line_refs_count = 0;
        mod->line_refs_table = NULL;
        mod->locations_count = 0;
        mod->locations_table = NULL;
    }
}

void module_insert_line_ref_offset(Module *mod, struct ListHead *line_refs, uint32_t line_ref, int offset)
{
    if (IS_NULL_PTR(mod->line_refs_table) || line_ref == 0) {
        return;
    }
    struct LineRefOffset *ref_offset = malloc(sizeof(struct LineRefOffset));
    if (IS_NULL_PTR(ref_offset)) {
        size_t num_refs = 0;
        // Empty the list
        while (!list_is_empty(line_refs)) {
            struct ListHead *item = line_refs->next;
            list_remove(item);
            struct LineRefOffset *previous_ref_offset = GET_LIST_ENTRY(item, struct LineRefOffset, head);
            free(previous_ref_offset);
            num_refs++;
        }
        fprintf(stderr, "Warning: Unable to allocate space for an additional line ref offset (we had %zu).  Line information in stacktraces may be missing\n", num_refs);
        // Give up having line numbers for this module.
        mod->line_refs_table = NULL;
        return;
    }
    ref_offset->offset = offset;
    list_append(line_refs, &ref_offset->head);
}

static bool module_find_line_ref(Module *mod, uint16_t line_ref, uint32_t *line, size_t *filename_len, const uint8_t **filename)
{
    uint16_t location_ix;
    if (UNLIKELY(!module_get_line_ref(mod, line_ref, line, &location_ix))) {
        return false;
    }
    return module_get_location(mod, location_ix, filename_len, filename);
}

bool module_find_line(Module *mod, size_t offset, uint32_t *line, size_t *filename_len, const uint8_t **filename)
{
    size_t i;
#ifndef AVM_NO_JIT
    if (mod->native_code) {
#ifdef JIT_JUMPTABLE_IS_DATA
        // WASM: lines data is stored in the JITWasmHeader metadata.
        // Both line offsets and query offsets use label * JTE_SIZE format.
        {
            const uint8_t *lines_data = jit_wasm_get_lines_metadata((const void *) mod->native_code);
            if (IS_NULL_PTR(lines_data)) {
                return false;
            }
            size_t lines_count = lines_data[0] | (lines_data[1] << 8);
            if (lines_count == 0) {
                return false;
            }
            const uint8_t *entry = lines_data + 2;
            uint16_t prev_line_ref = 0;
            for (i = 0; i < lines_count; i++) {
                uint16_t line_ref = entry[0] | (entry[1] << 8);
                uint32_t ref_offset = entry[2] | (entry[3] << 8) | (entry[4] << 16) | (entry[5] << 24);
                entry += 6;
                if (offset == ref_offset) {
                    return module_find_line_ref(mod, line_ref, line, filename_len, filename);
                } else if (i == 0 && offset < ref_offset) {
                    return false;
                } else if (offset < ref_offset) {
                    return module_find_line_ref(mod, prev_line_ref, line, filename_len, filename);
                }
                prev_line_ref = line_ref;
            }
            return module_find_line_ref(mod, prev_line_ref, line, filename_len, filename);
        }

#else
#if JIT_ARCH_TARGET == JIT_ARCH_XTENSA
        struct JITState temp_jit_state = { .code_base = (const void *) mod->native_code };
        ModuleNativeEntryPoint label0_entry = module_get_native_entry_point(mod, 0);
        const uint8_t *labels_and_lines = (const uint8_t *) label0_entry(NULL, &temp_jit_state, NULL);
#else
        const uint8_t *labels_and_lines = (const uint8_t *) mod->native_code(NULL, NULL, NULL);
#endif
        int labels_count = READ_16_UNALIGNED(labels_and_lines);
        labels_and_lines += 2 + labels_count * 6;
        size_t lines_count = READ_16_UNALIGNED(labels_and_lines);
        if (lines_count == 0) {
            return false;
        }
        labels_and_lines += 2;
        uint16_t prev_line_ref = 0;
        for (i = 0; i < lines_count; i++) {
            uint16_t line_ref = READ_16_UNALIGNED(labels_and_lines);
            labels_and_lines += 2;
            uint32_t ref_offset = READ_32_UNALIGNED(labels_and_lines);
            labels_and_lines += 4;
            if (offset == ref_offset) {
                return module_find_line_ref(mod, line_ref, line, filename_len, filename);
            } else if (i == 0 && offset < ref_offset) {
                return false;
            } else if (offset < ref_offset) {
                return module_find_line_ref(mod, prev_line_ref, line, filename_len, filename);
            }
            prev_line_ref = line_ref;
        }
        return module_find_line_ref(mod, prev_line_ref, line, filename_len, filename);
#endif /* !JIT_JUMPTABLE_IS_DATA */
    } else {
#if defined(AVM_NO_EMU)
        return false;
#endif
#endif
#ifndef AVM_NO_EMU
        uint32_t line_ref;
        unsigned int ref_offset;
        const uint8_t *ref_pc;
        if (IS_NULL_PTR(mod->line_refs_offsets) || UNLIKELY(mod->line_refs_offsets_count == 0)) {
            return false;
        }
        for (i = 0; i < mod->line_refs_offsets_count; i++) {
            ref_offset = mod->line_refs_offsets[i];
            if (offset == ref_offset) {
                ref_pc = &mod->code->code[ref_offset];
                DECODE_LITERAL(line_ref, ref_pc);
                return module_find_line_ref(mod, line_ref, line, filename_len, filename);
            } else if (i == 0 && offset < ref_offset) {
                return false;
            } else if (offset < ref_offset) {
                ref_offset = mod->line_refs_offsets[i - 1];
                ref_pc = &mod->code->code[ref_offset];
                DECODE_LITERAL(line_ref, ref_pc);
                return module_find_line_ref(mod, line_ref, line, filename_len, filename);
            }
        }
        ref_offset = mod->line_refs_offsets[i - 1];
        ref_pc = &mod->code->code[ref_offset];
        DECODE_LITERAL(line_ref, ref_pc);
        return module_find_line_ref(mod, line_ref, line, filename_len, filename);
#endif
#ifndef AVM_NO_JIT
    }
#endif
}

COLD_FUNC void module_cp_to_label_offset(term cp, Module **cp_mod, int *label, size_t *l_off, size_t *out_mod_offset, GlobalContext *global)
{
    Module *mod = globalcontext_get_module_by_index(global, ((uintptr_t) cp) >> 24);
    size_t mod_offset = (cp & 0xFFFFFF) >> 2;
    if (out_mod_offset) {
        *out_mod_offset = mod_offset;
    }

    if (cp_mod) {
        *cp_mod = mod;
    }

#ifndef AVM_NO_JIT
    if (mod->native_code) {
#ifdef JIT_JUMPTABLE_IS_DATA
        // WASM: label is directly encoded in the CP offset
        // mod_offset = label * JIT_JUMPTABLE_ENTRY_SIZE
        if (label) {
            *label = (int) (mod_offset / JIT_JUMPTABLE_ENTRY_SIZE);
        }
        if (l_off) {
            *l_off = 0;
        }
#else
#if JIT_ARCH_TARGET == JIT_ARCH_XTENSA
        // C11 6.7.9 §21 : this is safe
        struct JITState temp_jit_state = { .code_base = (const void *) mod->native_code };
        ModuleNativeEntryPoint label0_entry = module_get_native_entry_point(mod, 0);
        const uint8_t *labels_and_lines = (const uint8_t *) label0_entry(NULL, &temp_jit_state, NULL);
#else
        const uint8_t *labels_and_lines = (const uint8_t *) mod->native_code(NULL, NULL, NULL);
#endif
        int labels_count = READ_16_UNALIGNED(labels_and_lines);
        labels_and_lines += 2;
        uint32_t label_offset = 0;
        uint16_t label_id = 0;
        while (labels_count > 0) {
            uint16_t new_label_id = READ_16_UNALIGNED(labels_and_lines);
            labels_and_lines += 2;
            uint32_t new_label_offset = READ_32_UNALIGNED(labels_and_lines);
            labels_and_lines += 4;
            if (new_label_offset > mod_offset) {
                if (label) {
                    *label = label_id;
                }
                if (l_off) {
                    *l_off = mod_offset - label_offset;
                }
                return;
            }
            if (new_label_offset == mod_offset) {
                if (label) {
                    *label = new_label_id;
                }
                if (l_off) {
                    *l_off = 0;
                }
                return;
            }
            label_id = new_label_id;
            label_offset = new_label_offset;
            labels_count--;
        }
        if (label) {
            *label = label_id;
        }
        if (l_off) {
            *l_off = 0;
        }
#endif
#endif
#if !defined(AVM_NO_JIT) && !defined(AVM_NO_EMU)
    } else {
#endif
#ifndef AVM_NO_EMU
        uint8_t *code = &mod->code->code[0];
        int labels_count = ENDIAN_SWAP_32(mod->code->labels);

        int i = 1;
        const uint8_t *l = mod->labels[1];
        while (mod_offset > (size_t) (l - code)) {
            i++;
            if (i >= labels_count) {
                // last label + 1 is reserved for end of module.
                if (label) {
                    *label = i;
                }
                if (l_off) {
                    *l_off = 0;
                }
                return;
            }
            l = mod->labels[i];
        }

        if (label) {
            *label = i - 1;
        }
        if (l_off) {
            *l_off = mod_offset - (mod->labels[i - 1] - code);
        }
#endif
#ifndef AVM_NO_JIT
    }
#endif
}

uint32_t module_label_code_offset(Module *mod, int label)
{
#ifndef AVM_NO_JIT
    if (mod->native_code) {
#ifdef JIT_JUMPTABLE_IS_DATA
        return (uint32_t) label * JIT_JUMPTABLE_ENTRY_SIZE;
#else
#if JIT_ARCH_TARGET == JIT_ARCH_XTENSA
        struct JITState temp_jit_state = { .code_base = (const void *) mod->native_code };
        ModuleNativeEntryPoint label0_entry = module_get_native_entry_point(mod, 0);
        const uint8_t *labels_and_lines = (const uint8_t *) label0_entry(NULL, &temp_jit_state, NULL);
#else
        const uint8_t *labels_and_lines = (const uint8_t *) mod->native_code(NULL, NULL, NULL);
#endif
        int labels_count = READ_16_UNALIGNED(labels_and_lines);
        labels_and_lines += 2;
        while (labels_count > 0) {
            uint16_t label_id = READ_16_UNALIGNED(labels_and_lines);
            labels_and_lines += 2;
            if (label_id == label) {
                return READ_32_UNALIGNED(labels_and_lines);
            } else {
                labels_and_lines += 4;
            }
            labels_count--;
        }
        return 0;
#endif
    } else {
#endif
        uint8_t *code = &mod->code->code[0];
        return mod->labels[label] - code;
#ifndef AVM_NO_JIT
    }
#endif
}

#ifndef AVM_NO_JIT
void module_set_native_code(Module *mod, uint32_t labels_count, ModuleNativeEntryPoint entry_point)
{
    mod->native_code = entry_point;
    // Extra function is OP_INT_CALL_END
    mod->end_instruction_ii = JIT_JUMPTABLE_OFFSET + JIT_JUMPTABLE_ENTRY_SIZE * labels_count;
}
#endif
