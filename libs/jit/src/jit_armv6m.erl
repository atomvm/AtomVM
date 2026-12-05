%
% This file is part of AtomVM.
%
% Copyright 2025 Paul Guyot <pguyot@kallisys.net>
%
% Licensed under the Apache License, Version 2.0 (the "License");
% you may not use this file except in compliance with the License.
% You may obtain a copy of the License at
%
%    http://www.apache.org/licenses/LICENSE-2.0
%
% Unless required by applicable law or agreed to in writing, software
% distributed under the License is distributed on an "AS IS" BASIS,
% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
% See the License for the specific language governing permissions and
% limitations under the License.
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(jit_armv6m).

-export([
    word_size/0,
    new/3,
    stream/1,
    offset/1,
    flush/1,
    debugger/1,
    used_regs/1,
    available_regs/1,
    free_native_registers/2,
    assert_all_native_free/1,
    jump_table/2,
    update_branches/1,
    call_primitive/3,
    call_primitive_last/3,
    call_primitive_with_cp/3,
    return_if_not_equal_to_ctx/2,
    jump_to_label/2,
    jump_to_continuation/2,
    jump_to_offset/2,
    if_block/3,
    if_else_block/4,
    shift_right/3,
    shift_right_arith/3,
    shift_left/3,
    move_to_vm_register/3,
    move_to_native_register/2,
    move_to_native_register/3,
    move_to_cp/2,
    move_array_element/4,
    move_to_array_element/4,
    move_to_array_element/5,
    set_bs/2,
    copy_to_native_register/2,
    get_array_element/3,
    increment_sp/2,
    set_continuation_to_label/2,
    set_continuation_to_offset/1,
    continuation_entry_point/1,
    get_module_index/1,
    get_module_catch_labels_base/1,
    get_module/1,
    get_cp_module/1,
    get_cp_offset/1,
    and_/3,
    or_/3,
    add/3,
    sub/3,
    mul/3,
    decrement_reductions_and_maybe_schedule_next/1,
    call_or_schedule_next/2,
    call_only_or_schedule_next/2,
    call_func_ptr/3,
    return_labels_and_lines/2,
    add_label/2,
    add_label/3,
    xor_/3
]).

-ifdef(JIT_DWARF).
-export([
    dwarf_opcode/2,
    dwarf_label/2,
    dwarf_function/3,
    dwarf_line/2,
    dwarf_variables/2,
    dwarf_ctx_register/0
]).
-endif.

-compile([warnings_as_errors]).

-include_lib("jit.hrl").

-include("primitives.hrl").
-include("term.hrl").

-ifdef(JIT_DWARF).
-include("jit_dwarf.hrl").
-endif.

%-define(ASSERT(Expr), true = Expr).
-define(ASSERT(Expr), ok).

%% ARMv6-M AAPCS32 ABI: r0-r3 are used for argument passing and return value.
%% r0-r1 form a double-word for 64-bit returns, additional args passed on stack.
%% r4-r11 are callee-saved registers (must be preserved across calls),
%% r12 (IP) is intra-procedure-call scratch register,
%% r13 (SP) is stack pointer,
%% r14 (LR) is link register,
%% r15 (PC) is program counter.
%%
%% Registers used by the JIT backend (ARMv6-M Thumb):
%%   - Argument/return: r0-r3
%%   - Callee-saved: r4-r11 (must preserve)
%%   - Scratch: r12 (IP) - intra-procedure call
%%   - Stack pointer: r13 (SP)
%%   - Link register: r14 (LR)
%%   - Program counter: r15 (PC)
%%
%% Note: ARMv6-M Thumb instructions are mostly 16-bit with limited
%% register access (many instructions only work with r0-r7).
%%
%% For more details, refer to the AAPCS32 Procedure Call Standard.

-type armv6m_register() ::
    r0
    | r1
    | r2
    | r3
    | r4
    | r5
    | r6
    | r7
    | r8
    | r9
    | r10
    | r11
    | r12
    | r13
    | r14
    | r15.

-define(IS_GPR(Reg),
    (Reg =:= r0 orelse Reg =:= r1 orelse Reg =:= r2 orelse Reg =:= r3 orelse Reg =:= r4 orelse
        Reg =:= r5 orelse Reg =:= r6 orelse Reg =:= r7 orelse Reg =:= r8 orelse Reg =:= r9 orelse
        Reg =:= r10 orelse Reg =:= r11 orelse Reg =:= r12 orelse Reg =:= r13 orelse Reg =:= r14 orelse
        Reg =:= r15)
).

%% Low registers (r0-r7) are the only ones usable as the operand of the
%% Thumb-2 cbz/cbnz compare-and-branch instructions.
-define(IS_LOW_REGISTER(Reg),
    (Reg =:= r0 orelse Reg =:= r1 orelse Reg =:= r2 orelse Reg =:= r3 orelse Reg =:= r4 orelse
        Reg =:= r5 orelse Reg =:= r6 orelse Reg =:= r7)
).

-type stream() :: any().
-type branch_type() ::
    {adr, armv6m_register()} | b_w | {far_branch, non_neg_integer(), armv6m_register()}.

-record(state, {
    stream_module :: module(),
    stream :: stream(),
    offset :: non_neg_integer(),
    branches :: #{integer() | reference() => [{non_neg_integer(), branch_type()}]},
    jump_table_start :: non_neg_integer(),
    labels :: #{integer() | reference() => integer()},
    variant :: non_neg_integer(),
    literal_pool :: [{non_neg_integer(), armv6m_register(), non_neg_integer()}],
    regs :: jit_regs:regs(),
    thumb2 :: boolean()
}).

-type state() :: #state{}.
-type immediate() :: non_neg_integer().
-type vm_register() ::
    {x_reg, non_neg_integer()} | {y_reg, non_neg_integer()} | {ptr, armv6m_register()}.
-type value() :: immediate() | vm_register() | armv6m_register() | {ptr, armv6m_register()}.
-type arg() :: ctx | jit_state | offset | value() | {free, value()} | {avm_int64_t, integer()}.

-type maybe_free_armv6m_register() ::
    {free, armv6m_register()} | armv6m_register().

-type condition() ::
    {armv6m_register(), '<', integer()}
    | {maybe_free_armv6m_register(), '<', armv6m_register()}
    | {integer(), '<', maybe_free_armv6m_register()}
    | {maybe_free_armv6m_register(), '==', integer()}
    | {maybe_free_armv6m_register(), '!=', armv6m_register() | integer()}
    | {'(int)', maybe_free_armv6m_register(), '==', integer()}
    | {'(int)', maybe_free_armv6m_register(), '!=', armv6m_register() | integer()}
    | {'(bool)', maybe_free_armv6m_register(), '==', false}
    | {'(bool)', maybe_free_armv6m_register(), '!=', false}
    | {'(unsigned)', maybe_free_armv6m_register(), '<', armv6m_register()}
    | {maybe_free_armv6m_register(), '&', non_neg_integer(), '!=', integer()}
    | {{free, armv6m_register()}, '==', {free, armv6m_register()}}.

% ctx->e is 0x28
% ctx->x is 0x30
-define(CTX_REG, r0).
-define(NATIVE_INTERFACE_REG, r2).
-define(Y_REGS, {?CTX_REG, 16#14}).
-define(X_REG(N), {?CTX_REG, 16#18 + (N * 4)}).
% ?CP holds the low word (offset << 2), ?CP_MODULE holds the high word (Module*).
-define(CP, {?CTX_REG, 16#5C}).
-define(CP_MODULE, {?CTX_REG, 16#60}).
-define(FP_REGS, {?CTX_REG, 16#64}).
-define(BS, {?CTX_REG, 16#68}).
-define(BS_OFFSET, {?CTX_REG, 16#6C}).
% JITSTATE is on stack, accessed via stack offset
% These macros now expect a register that contains the jit_state pointer
-define(JITSTATE_MODULE(Reg), {Reg, 0}).
-define(JITSTATE_CONTINUATION(Reg), {Reg, 16#4}).
-define(JITSTATE_REDUCTIONCOUNT(Reg), {Reg, 16#8}).
-define(PRIMITIVE(N), {?NATIVE_INTERFACE_REG, N * 4}).
-define(MODULE_INDEX(ModuleReg), {ModuleReg, 0}).
-define(MODULE_CATCH_LABELS_BASE(ModuleReg), {ModuleReg, 4}).

-define(JUMP_TABLE_ENTRY_SIZE, 12).
-define(JUMP_TABLE_ENTRY_SIZE_THUMB2, 6).

%% ARMv6-M register mappings

%% IP can be used as an additional scratch register
-define(IP_REG, r12).

%% Stack offset for function prolog: push {r1,r4,r5,r6,r7,lr}
%% r1 (JITSTATE_REG) is at SP+0 after push
-define(STACK_OFFSET_JITSTATE, 0).

-define(IS_SINT8_T(X), is_integer(X) andalso X >= -128 andalso X =< 127).
-define(IS_SINT32_T(X), is_integer(X) andalso X >= -16#80000000 andalso X < 16#80000000).
-define(IS_UINT8_T(X), is_integer(X) andalso X >= 0 andalso X =< 255).
-define(IS_UINT32_T(X), is_integer(X) andalso X >= 0 andalso X < 16#100000000).
-define(IS_SIGNED_OR_UNSIGNED_INT32_T(X),
    is_integer(X) andalso X >= -16#80000000 andalso X < 16#100000000
).

%% ARMv6-M register allocation:
%% - r0: context pointer (reserved)
%% - r1, r3: available (r1 saved/restored, r3 can be parameter)
%% - r2: parameter register (not available for scratch)
%% - r4-r7: callee-saved (saved/restored on entry/exit)
%% - r8-r11: high registers, limited Thumb access
%% - r12: intra-procedure call scratch
%% - r13 (SP), r14 (LR), r15 (PC): special purpose
%% Reorder to match AArch64 test expectations (r7 first)
-define(PARAMETER_REGS, [r0, r1, r2, r3]).

-define(REG_BIT_R0, (1 bsl 0)).
-define(REG_BIT_R1, (1 bsl 1)).
-define(REG_BIT_R2, (1 bsl 2)).
-define(REG_BIT_R3, (1 bsl 3)).
-define(REG_BIT_R4, (1 bsl 4)).
-define(REG_BIT_R5, (1 bsl 5)).
-define(REG_BIT_R6, (1 bsl 6)).
-define(REG_BIT_R7, (1 bsl 7)).
-define(REG_BIT_R8, (1 bsl 8)).
-define(REG_BIT_R9, (1 bsl 9)).
-define(REG_BIT_R10, (1 bsl 10)).
-define(REG_BIT_R11, (1 bsl 11)).
-define(REG_BIT_R12, (1 bsl 12)).
-define(REG_BIT_R13, (1 bsl 13)).
-define(REG_BIT_R14, (1 bsl 14)).
-define(REG_BIT_R15, (1 bsl 15)).

-define(AVAILABLE_REGS_MASK,
    (?REG_BIT_R7 bor ?REG_BIT_R6 bor ?REG_BIT_R5 bor ?REG_BIT_R4 bor ?REG_BIT_R3 bor ?REG_BIT_R1)
).
-define(SCRATCH_REGS_MASK,
    (?REG_BIT_R7 bor ?REG_BIT_R6 bor ?REG_BIT_R5 bor ?REG_BIT_R4 bor ?REG_BIT_R3 bor
        ?REG_BIT_R2 bor ?REG_BIT_R1 bor ?REG_BIT_R0 bor ?REG_BIT_R12)
).

-include("jit_backend_dwarf_impl.hrl").

%%-----------------------------------------------------------------------------
%% @doc Return the word size in bytes, i.e. the sizeof(term) i.e.
%% sizeof(uintptr_t)
%%
%% C code equivalent is:
%% #if UINTPTR_MAX == UINT32_MAX
%%    #define TERM_BYTES 4
%% #elif UINTPTR_MAX == UINT64_MAX
%%    #define TERM_BYTES 8
%% #else
%%    #error "Term size must be either 32 bit or 64 bit."
%% #endif
%%
%% @end
%% @return Word size in bytes
%%-----------------------------------------------------------------------------
-spec word_size() -> 4 | 8.
word_size() -> 4.

%%-----------------------------------------------------------------------------
%% @doc Create a new backend state for provided variant, module and stream.
%% @end
%% @param Variant JIT variant to use (currently ?JIT_VARIANT_PIC)
%% @param StreamModule module to stream instructions
%% @param Stream stream state
%% @return New backend state
%%-----------------------------------------------------------------------------
-spec new(any(), module(), stream()) -> state().
new(Variant, StreamModule, Stream) ->
    #state{
        stream_module = StreamModule,
        stream = Stream,
        branches = #{},
        jump_table_start = 0,
        offset = StreamModule:offset(Stream),
        labels = #{},
        variant = Variant,
        literal_pool = [],
        regs = jit_regs:new(?AVAILABLE_REGS_MASK, 0),
        thumb2 = (Variant band ?JIT_VARIANT_THUMB2) =/= 0
    }.

%%-----------------------------------------------------------------------------
%% @doc Access the stream object.
%% @end
%% @param State current backend state
%% @return The stream object
%%-----------------------------------------------------------------------------
-spec stream(state()) -> stream().
stream(#state{stream = Stream}) ->
    Stream.

%%-----------------------------------------------------------------------------
%% @doc Get the current offset in the stream
%% @end
%% @param State current backend state
%% @return The current offset
%%-----------------------------------------------------------------------------
-spec offset(state()) -> non_neg_integer().
offset(#state{stream_module = StreamModule, stream = Stream}) ->
    StreamModule:offset(Stream).

%%-----------------------------------------------------------------------------
%% @doc Flush the current state, e.g. literal pools
%% @end
%% @param State current backend state
%% @return The flushed state
%%-----------------------------------------------------------------------------
-spec flush(state()) -> state().
flush(#state{} = State) ->
    flush_literal_pool(State).

%%-----------------------------------------------------------------------------
%% @doc Emit a debugger of breakpoint instruction. This is used for debugging
%% and not in production.
%% @end
%% @param State current backend state
%% @return The updated backend state
%%-----------------------------------------------------------------------------
-spec debugger(state()) -> state().
debugger(#state{stream_module = StreamModule, stream = Stream0} = State) ->
    Stream1 = StreamModule:append(Stream0, jit_armv6m_asm:bkpt(0)),
    State#state{stream = Stream1}.

%% Native-register allocation bookkeeping (used_regs/1, available_regs/1,
%% free_native_registers/2, free_native_register/2, assert_all_native_free/1,
%% first_avail/1, mask_to_list/1, args_regs/1, prepare_call_scratch/1) is shared
%% across the register-based backends and flows through jit_regs.
-define(FIRST_AVAIL_REGS, [r7, r6, r5, r4, r3, r1]).
-define(MASK_TO_LIST_REGS, ?FIRST_AVAIL_REGS).
-define(JITSTATE_ARG_REG, jit_state).
-include("jit_backend_regs_impl.hrl").

%%-----------------------------------------------------------------------------
%% @doc Emit the jump table at the beginning of the module. Branches will be
%% updated afterwards with update_branches/2. Emit branches for labels from
%% 0 (special entry for lines and labels information) to LabelsCount included
%% (special entry for OP_INT_CALL_END).
%%
%% On ARMv6-M (Thumb-1), each jump table entry is 12 bytes:
%% ```
%% ldr r3, pc+4
%% push {r1, r4, r5, r6, r7, lr}
%% add pc, pc, r3
%% nop()
%% offset_to_label0
%% ```
%%
%% On ARMv7-M/ARMv8-M (Thumb-2 variant), each jump table entry is 6 bytes:
%% ```
%% push {r1, r4, r5, r6, r7, lr}
%% b.w offset_to_label0
%% ```
%%
%% @end
%% @param State current backend state
%% @param LabelsCount number of labels in the module.
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec jump_table(state(), pos_integer()) -> state().
jump_table(#state{stream_module = StreamModule, stream = Stream0} = State, LabelsCount) ->
    JumpTableStart = StreamModule:offset(Stream0),
    jump_table0(State#state{jump_table_start = JumpTableStart}, 0, LabelsCount).

jump_table0(State, N, LabelsCount) when N > LabelsCount ->
    State;
jump_table0(
    #state{stream_module = StreamModule, stream = Stream0, thumb2 = true} = State,
    N,
    LabelsCount
) ->
    % Thumb-2 jump table entry: push + b.w (6 bytes)
    I1 = jit_armv6m_asm:push([r1, r4, r5, r6, r7, lr]),
    % Placeholder b.w - will be patched by update_branches
    I2 = <<16#FFFF:16, 16#FFFF:16>>,

    JumpEntry = <<I1/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, JumpEntry),

    jump_table0(State#state{stream = Stream1}, N + 1, LabelsCount);
jump_table0(
    #state{stream_module = StreamModule, stream = Stream0} = State,
    N,
    LabelsCount
) ->
    % ARMv6-M jump table entry: ldr + push + add pc + nop + literal (12 bytes)
    I1 = jit_armv6m_asm:ldr(r3, {pc, 4}),
    I2 = jit_armv6m_asm:push([r1, r4, r5, r6, r7, lr]),
    I3 = jit_armv6m_asm:add(pc, r3),
    I4 = jit_armv6m_asm:nop(),

    JumpEntry = <<I1/binary, I2/binary, I3/binary, I4/binary, 16#FFFFFFFF:32>>,
    Stream1 = StreamModule:append(Stream0, JumpEntry),

    jump_table0(State#state{stream = Stream1}, N + 1, LabelsCount).

%%-----------------------------------------------------------------------------
%% @doc Patch a single branch in the stream
%% @end
%% @param StreamModule stream module
%% @param Stream stream state
%% @param Offset offset of the branch to patch
%% @param Type type of the branch
%% @param LabelOffset target label offset
%% @return Updated stream
%%-----------------------------------------------------------------------------
-spec patch_branch(module(), stream(), non_neg_integer(), any(), non_neg_integer()) -> stream().
patch_branch(StreamModule, Stream, Offset, Type, LabelOffset) ->
    Rel = LabelOffset - Offset,
    NewInstr =
        case Type of
            {adr, Reg} when Rel rem 4 =:= 0 -> jit_armv6m_asm:adr(Reg, Rel);
            {adr, Reg} when Rel rem 4 =:= 2 -> jit_armv6m_asm:adr(Reg, Rel + 2);
            b_w ->
                jit_armv7m_asm:b_w(Rel - 4);
            {far_branch, Size, TempReg} ->
                % Check if branch can now be optimized to near branch
                if
                    Rel >= -2044 andalso Rel =< 2050 andalso (Rel rem 2) =:= 0 ->
                        % Optimize to near branch: b + nops to fill original size
                        DirectBranch = jit_armv6m_asm:b(Rel),
                        % Fill remaining bytes with NOPs
                        NopCount = (Size - 2) div 2,
                        Nops = <<<<(jit_armv6m_asm:nop())/binary>> || _ <- lists:seq(1, NopCount)>>,
                        <<DirectBranch/binary, Nops/binary>>;
                    true ->
                        % Keep far branch sequence, calculate correct ldr immediate and update literal

                        % Set thumb bit for bx instruction - target address must be odd for Thumb mode
                        % So we substract 1 less
                        % ldr requires align PC
                        % add rx, pc doesn't and reads pc+4 whatever the alignment

                        case {TempReg, Size} of
                            {?IP_REG, 18} ->
                                % 18-byte sequence with alignment
                                % Unaligned
                                I1 = jit_armv6m_asm:push([r0]),
                                % Aligned
                                I2 = jit_armv6m_asm:ldr(r0, {pc, 8}),
                                I3 = jit_armv6m_asm:mov(?IP_REG, r0),
                                I4 = jit_armv6m_asm:pop([r0]),
                                I5 = jit_armv6m_asm:add(?IP_REG, pc),
                                I6 = jit_armv6m_asm:bx(?IP_REG),
                                I7 = jit_armv6m_asm:nop(),
                                RelativeOffset = LabelOffset - Offset - 11,
                                I8 = <<RelativeOffset:32/little>>,
                                <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary, I6/binary,
                                    I7/binary, I8/binary>>;
                            {?IP_REG, 16} ->
                                % 16-byte sequence without alignment
                                % Aligned
                                I1 = jit_armv6m_asm:push([r0]),
                                % Unaligned
                                I2 = jit_armv6m_asm:ldr(r0, {pc, 8}),
                                I3 = jit_armv6m_asm:mov(?IP_REG, r0),
                                I4 = jit_armv6m_asm:pop([r0]),
                                I5 = jit_armv6m_asm:add(?IP_REG, pc),
                                I6 = jit_armv6m_asm:bx(?IP_REG),
                                RelativeOffset = LabelOffset - Offset - 11,
                                I7 = <<RelativeOffset:32/little>>,
                                <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary, I6/binary,
                                    I7/binary>>;
                            {_, 12} ->
                                % 12-byte sequence with alignment
                                % Aligned
                                I1 = jit_armv6m_asm:ldr(TempReg, {pc, 4}),
                                I2 = jit_armv6m_asm:add(TempReg, pc),
                                I3 = jit_armv6m_asm:bx(TempReg),
                                I4 = jit_armv6m_asm:nop(),
                                RelativeOffset = LabelOffset - Offset - 5,
                                I5 = <<RelativeOffset:32/little>>,
                                <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary>>;
                            {_, 10} ->
                                % 10-byte sequence without alignment
                                % Unaligned
                                I1 = jit_armv6m_asm:ldr(TempReg, {pc, 4}),
                                I2 = jit_armv6m_asm:add(TempReg, pc),
                                I3 = jit_armv6m_asm:bx(TempReg),
                                RelativeOffset = LabelOffset - Offset - 5,
                                I4 = <<RelativeOffset:32/little>>,
                                <<I1/binary, I2/binary, I3/binary, I4/binary>>
                        end
                end
        end,
    StreamModule:replace(Stream, Offset, NewInstr).

%%-----------------------------------------------------------------------------
%% @doc Patch all branches targeting a specific label and return remaining branches
%% @end
%% @param StreamModule stream module
%% @param Stream stream state
%% @param TargetLabel label to patch branches for
%% @param LabelOffset offset of the target label
%% @param Branches list of pending branches
%% @return {UpdatedStream, RemainingBranches}
%%-----------------------------------------------------------------------------
-spec patch_branches_for_label(
    module(),
    stream(),
    integer() | reference(),
    non_neg_integer(),
    #{integer() | reference() => [{non_neg_integer(), branch_type()}]}
) ->
    {stream(), #{integer() | reference() => [{non_neg_integer(), branch_type()}]}}.
patch_branches_for_label(StreamModule, Stream, TargetLabel, LabelOffset, Branches) ->
    case Branches of
        #{TargetLabel := BrList} ->
            Stream1 = lists:foldl(
                fun({Offset, Type}, AccStream) ->
                    patch_branch(StreamModule, AccStream, Offset, Type, LabelOffset)
                end,
                Stream,
                BrList
            ),
            {Stream1, maps:remove(TargetLabel, Branches)};
        _ ->
            {Stream, Branches}
    end.

%%-----------------------------------------------------------------------------
%% @doc Rewrite stream to update all branches for labels.
%% @end
%% @param State current backend state
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec update_branches(state()) -> state().
update_branches(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        branches = Branches,
        labels = Labels
    } = State
) ->
    Stream1 = maps:fold(
        fun(Label, BrList, AccStream) ->
            #{Label := LabelOffset} = Labels,
            lists:foldl(
                fun({Offset, Type}, AccStream2) ->
                    patch_branch(StreamModule, AccStream2, Offset, Type, LabelOffset)
                end,
                AccStream,
                BrList
            )
        end,
        Stream0,
        Branches
    ),
    State#state{stream = Stream1, branches = #{}}.

%%-----------------------------------------------------------------------------
%% @doc Generate code to load a primitive function pointer into a register
%% @param Primitive index to the primitive to call
%% @param TargetReg register to load the function pointer into
%% @return Binary instruction sequence
%%-----------------------------------------------------------------------------
-spec load_primitive_ptr(non_neg_integer(), armv6m_register()) -> binary().
load_primitive_ptr(Primitive, TargetReg) ->
    case Primitive of
        0 ->
            jit_armv6m_asm:ldr(TargetReg, {?NATIVE_INTERFACE_REG, 0});
        N when N * 4 =< 124 ->
            jit_armv6m_asm:ldr(TargetReg, {?NATIVE_INTERFACE_REG, N * 4});
        N when N * 4 < 256 ->
            % Can encode N * 4 directly in movs instruction (8-bit immediate limit)
            I1 = jit_armv6m_asm:movs(TargetReg, N * 4),
            I2 = jit_armv6m_asm:ldr(TargetReg, {?NATIVE_INTERFACE_REG, TargetReg}),
            <<I1/binary, I2/binary>>;
        N ->
            % For very large primitive numbers, load N and shift left by 2 (multiply by 4)
            I1 = jit_armv6m_asm:movs(TargetReg, N),
            I2 = jit_armv6m_asm:lsls(TargetReg, TargetReg, 2),
            I3 = jit_armv6m_asm:ldr(TargetReg, {?NATIVE_INTERFACE_REG, TargetReg}),
            <<I1/binary, I2/binary, I3/binary>>
    end.

%%-----------------------------------------------------------------------------
%% @doc Emit a call (call with return) to a primitive with arguments. This
%% function converts arguments and pass them following the backend ABI
%% convention. It also saves scratch registers we need to preserve.
%% @end
%% @param State current backend state
%% @param Primitive index to the primitive to call
%% @param Args arguments to pass to the primitive
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec call_primitive(state(), non_neg_integer(), [arg()]) -> {state(), armv6m_register()}.
call_primitive(
    #state{regs = Regs0} = State,
    Primitive,
    Args
) ->
    Available = jit_regs:available_regs(Regs0),
    call_primitive_impl(Available, State, Primitive, Args).

call_primitive_impl(0, State, Primitive, Args) ->
    call_func_ptr(State, {primitive, Primitive}, Args);
call_primitive_impl(
    Available,
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Primitive,
    Args
) ->
    % Use a low register for LDR since ARM Thumb LDR only works with low registers
    TempReg = first_avail(Available),
    TempBit = reg_bit(TempReg),
    PrepCall = load_primitive_ptr(Primitive, TempReg),
    Stream1 = StreamModule:append(Stream0, PrepCall),
    Regs1 = jit_regs:alloc_reg(
        jit_regs:invalidate_reg(Regs0, TempReg),
        TempBit
    ),
    StateCall = State#state{
        stream = Stream1,
        regs = Regs1
    },
    call_func_ptr(StateCall, {free, TempReg}, Args).

%%-----------------------------------------------------------------------------
%% @doc Emit a jump (call without return) to a primitive with arguments. This
%% function converts arguments and pass them following the backend ABI
%% convention.
%% @end
%% @param State current backend state
%% @param Primitive index to the primitive to call
%% @param Args arguments to pass to the primitive
%% @return Updated backend state
%%-----------------------------------------------------------------------------
call_primitive_last(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State0,
    Primitive,
    Args
) ->
    % We need a register for the function pointer that should not be used as a parameter
    % Since we're not returning, we can use all scratch registers except
    % registers used for parameters
    #{temp := Temp, available_mask := AvailableRegs1, used_mask := UsedRegs} =
        prepare_call_scratch(Args),
    PrepCall = load_primitive_ptr(Primitive, Temp),
    Stream1 = StreamModule:append(Stream0, PrepCall),

    State1 = State0#state{
        stream = Stream1,
        regs = jit_regs:set_masks(
            jit_regs:invalidate_reg(State0#state.regs, Temp),
            AvailableRegs1,
            UsedRegs
        )
    },

    % Preprocess offset special arg
    Args1 = lists:map(
        fun(Arg) ->
            case Arg of
                offset -> StreamModule:offset(Stream1);
                _ -> Arg
            end
        end,
        Args
    ),

    % Handle arguments differently for 5+ arguments - use direct call without register preservation
    State4 =
        case Args1 of
            [Arg1, Arg2, Arg3, Arg4, Arg5 | Arg6L] ->
                State2 =
                    case Arg6L of
                        [Arg6] ->
                            set_stack_args(State1, Arg5, Arg6);
                        [] ->
                            set_stack_args(State1, Arg5, undefined)
                    end,
                State3 = set_registers_args(State2, [Arg1, Arg2, Arg3, Arg4], 8),
                #state{stream = Stream2} = State3,
                % Call the function pointer directly
                Call = jit_armv6m_asm:blx(Temp),
                Stream3 = StreamModule:append(Stream2, Call),
                % Deallocate stack space that was allocated for 5+ arguments
                DeallocateArgs = jit_armv6m_asm:add(sp, sp, 8),
                Stream4 = StreamModule:append(Stream3, DeallocateArgs),
                % Return: pop prolog registers and return
                PopCode = jit_armv6m_asm:pop([r1, r4, r5, r6, r7, pc]),
                Stream5 = StreamModule:append(Stream4, PopCode),
                State3#state{stream = Stream5};
            [FirstArg, jit_state | ArgsT] ->
                % For 4 or fewer args, use tail call
                ArgsForTailCall = [FirstArg, jit_state_tail_call | ArgsT],
                State2 = set_registers_args(State1, ArgsForTailCall, 0),
                tail_call_with_jit_state_registers_only(State2, Temp)
        end,
    State5 = State4#state{
        regs = jit_regs:set_masks(
            jit_regs:unreachable(State4#state.regs),
            ?AVAILABLE_REGS_MASK,
            0
        )
    },
    flush_literal_pool(State5).

%%-----------------------------------------------------------------------------
%% @doc Tail call to address in register, restoring prolog registers including
%% jit_state in r1. Only use when target function expects jit_state as second parameter.
%% Function prolog saves: push {r1,r4,r5,r6,r7,lr}
%% @end
%% @param State current backend state
%% @param Reg register containing the target address
%% @return Updated backend state
%%-----------------------------------------------------------------------------
tail_call_with_jit_state_registers_only(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State,
    Reg
) ->
    % Standard tail call for 4 or fewer arguments
    % First restore LR from stack (so target function can return properly)
    % Choose temp register to avoid conflict with Reg
    TempReg =
        case Reg of
            r7 -> r6;
            _ -> r7
        end,
    % Load saved LR to temp
    RestoreLRToTemp = jit_armv6m_asm:ldr(TempReg, {sp, 20}),
    % Store function pointer (pipeline friendly)
    OverwriteLR = jit_armv6m_asm:str(Reg, {sp, 20}),
    % Move saved LR to LR register
    RestoreLR = jit_armv6m_asm:mov(lr, TempReg),
    % Pop prolog registers: {r1,r4,r5,r6,r7,lr} where lr is now target address
    % This restores jit_state in r1 and branches to target via pc
    PopCode = jit_armv6m_asm:pop([r1, r4, r5, r6, r7, pc]),

    Code = <<RestoreLRToTemp/binary, OverwriteLR/binary, RestoreLR/binary, PopCode/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    State#state{stream = Stream1}.

%%-----------------------------------------------------------------------------
%% @doc Emit a return of a value if it's not equal to ctx.
%% This logic is used to break out to the scheduler, typically after signal
%% messages have been processed.
%% @end
%% @param State current backend state
%% @param Reg register to compare to (should be {free, Reg} as it's always freed)
%% @return Updated backend state
%%-----------------------------------------------------------------------------
return_if_not_equal_to_ctx(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {free, Reg}
) ->
    I1 = jit_armv6m_asm:cmp(Reg, ?CTX_REG),
    I3 =
        case Reg of
            % Return value is already in r0
            r0 -> <<>>;
            % Move to r0 (return register)
            _ -> jit_armv6m_asm:mov(r0, Reg)
        end,
    I4 = jit_armv6m_asm:pop([r1, r4, r5, r6, r7, pc]),
    I2 = jit_armv6m_asm:bcc(eq, 2 + byte_size(I3) + byte_size(I4)),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary, I4/binary>>),
    RegBit = reg_bit(Reg),
    State#state{
        stream = Stream1,
        regs = jit_regs:free_reg(Regs0, RegBit)
    }.

%%-----------------------------------------------------------------------------
%% @doc Emit a jump to a label. The offset of the relocation is saved and will
%% be updated with `update_branches/2`.
%% @end
%% @param State current backend state
%% @param Label to jump to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
jump_to_label(
    #state{stream_module = StreamModule, stream = Stream0, labels = Labels} = State0, Label
) ->
    LabelLookupResult =
        case Labels of
            #{Label := LabelOffset} -> {Label, LabelOffset};
            _ -> false
        end,
    Offset = StreamModule:offset(Stream0),
    {State1, CodeBlock} = branch_to_label_code(State0, Offset, Label, LabelLookupResult),
    Stream1 = StreamModule:append(Stream0, CodeBlock),
    %% After unconditional jump, register tracking is dead until next label
    State2 = State1#state{stream = Stream1, regs = jit_regs:unreachable(State1#state.regs)},
    flush_literal_pool(State2).

jump_to_offset(#state{stream_module = StreamModule, stream = Stream0} = State, TargetOffset) ->
    Offset = StreamModule:offset(Stream0),
    CodeBlock = branch_to_offset_code(State, Offset, TargetOffset),
    Stream1 = StreamModule:append(Stream0, CodeBlock),
    State2 = State#state{stream = Stream1, regs = jit_regs:unreachable(State#state.regs)},
    flush_literal_pool(State2).

%%-----------------------------------------------------------------------------
%% @doc Jump to address in continuation pointer register
%% The continuation points to a function prologue, so we need to compute
%% the target address using PIC and use function epilogue to jump.
%% @end
%% @param State current backend state
%% @param {free, OffsetReg} register containing the offset value
%% @return Updated backend state
%%-----------------------------------------------------------------------------
jump_to_continuation(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0,
        offset = BaseOffset
    } = State0,
    {free, OffsetReg}
) ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    % ARM v6-M PIC implementation using one temp register:
    % 1. Use ADR to get PC into temp register
    % 2. Add PC to OffsetReg to get intermediate value
    % 3. Load base offset immediate into temp
    % 4. Add base offset to get final target address
    % 5. Use function epilogue pattern to jump

    AdrOffset = StreamModule:offset(Stream0),
    % ADR Temp, +4 stores PC+4 in Temp
    I1 = jit_armv6m_asm:adr(Temp, 4),

    % Add PC to OffsetReg: OffsetReg = OffsetReg + PC
    I2 = jit_armv6m_asm:adds(OffsetReg, OffsetReg, Temp),

    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),

    % PC is aligned down to 4-byte boundary
    AdrPC = (AdrOffset + 4) band (bnot 3),

    % Calculate what we need to add: BaseOffset - AdrPC + 1 for thumb bit
    ImmediateValue = BaseOffset - AdrPC + 1,

    % Generate mov_immediate to load the calculated base offset into Temp
    State1 = mov_immediate(State0#state{stream = Stream1}, Temp, ImmediateValue),

    % Add base offset to get final target address: OffsetReg = OffsetReg + BaseOffset
    I3 = jit_armv6m_asm:adds(OffsetReg, OffsetReg, Temp),

    % Function epilogue pattern:
    % Load saved LR to temp register (LR is at sp+20)
    I4 = jit_armv6m_asm:ldr(Temp, {sp, 20}),
    % Store target address to LR position on stack
    I5 = jit_armv6m_asm:str(OffsetReg, {sp, 20}),
    % Move saved LR to LR register
    I6 = jit_armv6m_asm:mov(lr, Temp),
    % Pop prolog registers: {r1,r4,r5,r6,r7,lr} where lr is now target address
    % This restores jit_state in r1 and branches to target via pc
    I7 = jit_armv6m_asm:pop([r1, r4, r5, r6, r7, pc]),

    Code = <<I3/binary, I4/binary, I5/binary, I6/binary, I7/binary>>,
    Stream2 = StreamModule:append(State1#state.stream, Code),
    % Free all registers as this is a terminal instruction
    State2 = State1#state{
        stream = Stream2,
        regs = jit_regs:set_masks(
            jit_regs:unreachable(State1#state.regs),
            ?AVAILABLE_REGS_MASK,
            0
        )
    },
    flush_literal_pool(State2).

branch_to_offset_code(#state{thumb2 = true}, Offset, TargetOffset) ->
    % Thumb-2: b.w has +-16MB range, always sufficient
    % b.w offset is relative to PC (instruction address + 4)
    Rel = TargetOffset - (Offset + 4),
    jit_armv7m_asm:b_w(Rel);
branch_to_offset_code(_State, Offset, TargetOffset) when
    TargetOffset - Offset =< 2050, TargetOffset - Offset >= -2044
->
    % Near branch: use direct B instruction
    Rel = TargetOffset - Offset,
    jit_armv6m_asm:b(Rel);
branch_to_offset_code(
    #state{regs = Regs}, Offset, TargetOffset
) ->
    Available = jit_regs:available_regs(Regs),
    Available =/= 0 orelse error(no_available_registers),
    TempReg = first_avail(Available),
    % Far branch: use register-based sequence, need temporary register
    if
        Offset rem 4 =:= 0 ->
            % Aligned
            I1 = jit_armv6m_asm:ldr(TempReg, {pc, 4}),
            I2 = jit_armv6m_asm:add(TempReg, pc),
            I3 = jit_armv6m_asm:bx(TempReg),
            % Unaligned : need nop
            I4 = jit_armv6m_asm:nop(),
            LiteralValue = TargetOffset - Offset - 5,
            I5 = <<LiteralValue:32/little>>,
            <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary>>;
        true ->
            % Unaligned
            I1 = jit_armv6m_asm:ldr(TempReg, {pc, 4}),
            I2 = jit_armv6m_asm:add(TempReg, pc),
            I3 = jit_armv6m_asm:bx(TempReg),
            LiteralValue = TargetOffset - Offset - 5,
            I4 = <<LiteralValue:32/little>>,
            <<I1/binary, I2/binary, I3/binary, I4/binary>>
    end.

branch_to_label_code(State, Offset, Label, {Label, LabelOffset}) ->
    CodeBlock = branch_to_offset_code(State, Offset, LabelOffset),
    {State, CodeBlock};
branch_to_label_code(
    #state{branches = Branches, thumb2 = true} = State0, Offset, Label, false
) ->
    CodeBlock = <<16#FFFF:16, 16#FFFF:16>>,
    BrEntry = {Offset, b_w},
    State1 = State0#state{branches = Branches#{Label => [BrEntry | maps:get(Label, Branches, [])]}},
    {State1, CodeBlock};
branch_to_label_code(#state{regs = Regs} = State0, Offset, Label, false) ->
    branch_to_label_code_impl(jit_regs:available_regs(Regs), State0, Offset, Label).

branch_to_label_code_impl(0, #state{branches = Branches} = State0, Offset, Label) ->
    SequenceSize =
        if
            Offset rem 4 =/= 0 ->
                % Unaligned
                I1 = jit_armv6m_asm:push([r0]),
                % Aligned
                I2 = jit_armv6m_asm:ldr(r0, {pc, 8}),
                I3 = jit_armv6m_asm:mov(?IP_REG, r0),
                I4 = jit_armv6m_asm:pop([r0]),
                I5 = jit_armv6m_asm:add(?IP_REG, pc),
                I6 = jit_armv6m_asm:bx(?IP_REG),
                % Unaligned : need nop
                I7 = jit_armv6m_asm:nop(),
                % Placeholder offset
                I8 = <<0:32/little>>,
                Seq =
                    <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary, I6/binary, I7/binary,
                        I8/binary>>,
                byte_size(Seq);
            true ->
                % Aligned
                I1 = jit_armv6m_asm:push([r0]),
                % Unaligned
                I2 = jit_armv6m_asm:ldr(r0, {pc, 8}),
                I3 = jit_armv6m_asm:mov(?IP_REG, r0),
                I4 = jit_armv6m_asm:pop([r0]),
                I5 = jit_armv6m_asm:add(?IP_REG, pc),
                I6 = jit_armv6m_asm:bx(?IP_REG),
                % Placeholder offset
                I7 = <<0:32/little>>,
                Seq =
                    <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary, I6/binary, I7/binary>>,
                byte_size(Seq)
        end,
    % Add relocation entry
    CodeBlock = binary:copy(<<16#FF>>, SequenceSize),
    BrEntry = {Offset, {far_branch, SequenceSize, ?IP_REG}},
    State1 = State0#state{branches = Branches#{Label => [BrEntry | maps:get(Label, Branches, [])]}},
    {State1, CodeBlock};
branch_to_label_code_impl(Available, #state{branches = Branches} = State0, Offset, Label) ->
    TempReg = first_avail(Available),
    SequenceSize =
        if
            Offset rem 4 =:= 0 ->
                % Aligned
                I1 = jit_armv6m_asm:ldr(TempReg, {pc, 4}),
                I2 = jit_armv6m_asm:add(TempReg, pc),
                I3 = jit_armv6m_asm:bx(TempReg),
                % Unaligned : need nop
                I4 = jit_armv6m_asm:nop(),
                % Placeholder offset
                I5 = <<0:32/little>>,
                Seq = <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary>>,
                byte_size(Seq);
            true ->
                % Unaligned
                I1 = jit_armv6m_asm:ldr(TempReg, {pc, 4}),
                I2 = jit_armv6m_asm:add(TempReg, pc),
                I3 = jit_armv6m_asm:bx(TempReg),
                % Placeholder offset
                I4 = <<0:32/little>>,
                Seq = <<I1/binary, I2/binary, I3/binary, I4/binary>>,
                byte_size(Seq)
        end,
    % Add relocation entry
    CodeBlock = binary:copy(<<16#FF>>, SequenceSize),
    BrEntry = {Offset, {far_branch, SequenceSize, TempReg}},
    State1 = State0#state{branches = Branches#{Label => [BrEntry | maps:get(Label, Branches, [])]}},
    {State1, CodeBlock}.

%%-----------------------------------------------------------------------------
%% @doc Emit an if block, i.e. emit a test of a condition and conditionnally
%% execute a block.
%% @end
%% @param State current backend state
%% @param Cond condition to test
%% @param BlockFn function to emit the block that may be executed
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec if_block(state(), condition() | {'and', [condition()]}, fun((state()) -> state())) -> state().
if_block(
    #state{stream_module = StreamModule} = State0,
    {'and', CondList},
    BlockFn
) ->
    {Replacements, State1} = lists:foldl(
        fun(Cond, {AccReplacements, AccState}) ->
            Offset = StreamModule:offset(AccState#state.stream),
            {NewAccState, CC, ReplaceDelta} = if_block_cond(AccState, Cond),
            {[{Offset + ReplaceDelta, CC} | AccReplacements], NewAccState}
        end,
        {[], State0},
        CondList
    ),
    State2 = BlockFn(State1),
    Stream2 = State2#state.stream,
    OffsetAfter = StreamModule:offset(Stream2),
    Stream3 = lists:foldl(
        fun({ReplacementOffset, CC}, AccStream) ->
            BranchOffset = OffsetAfter - ReplacementOffset,
            NewBranchInstr = rewrite_cond_branch(CC, BranchOffset),
            StreamModule:replace(AccStream, ReplacementOffset, NewBranchInstr)
        end,
        Stream2,
        Replacements
    ),
    MergedRegs = jit_regs:merge(
        State1#state.regs, State2#state.regs, ?AVAILABLE_REGS_MASK
    ),
    State2#state{stream = Stream3, regs = MergedRegs};
if_block(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    Cond,
    BlockFn
) ->
    Offset = StreamModule:offset(Stream0),
    {State1, CC, BranchInstrOffset} = if_block_cond(State0, Cond),
    State2 = BlockFn(State1),
    Stream2 = State2#state.stream,
    OffsetAfter = StreamModule:offset(Stream2),
    %% Patch the conditional branch instruction to jump to the end of the block
    BranchOffset = OffsetAfter - (Offset + BranchInstrOffset),
    NewBranchInstr = rewrite_cond_branch(CC, BranchOffset),
    Stream3 = StreamModule:replace(Stream2, Offset + BranchInstrOffset, NewBranchInstr),
    MergedRegs = jit_regs:merge(
        State1#state.regs, State2#state.regs, ?AVAILABLE_REGS_MASK
    ),
    State2#state{stream = Stream3, regs = MergedRegs}.

%%-----------------------------------------------------------------------------
%% @doc Emit an if else block, i.e. emit a test of a condition and
%% conditionnally execute a block or another block.
%% @end
%% @param State current backend state
%% @param Cond condition to test
%% @param BlockTrueFn function to emit the block that is executed if condition is true
%% @param BlockFalseFn function to emit the block that is executed if condition is false
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec if_else_block(state(), condition(), fun((state()) -> state()), fun((state()) -> state())) ->
    state().
if_else_block(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    Cond,
    BlockTrueFn,
    BlockFalseFn
) ->
    Offset = StreamModule:offset(Stream0),
    {State1, CC, BranchInstrOffset} = if_block_cond(State0, Cond),
    State2 = BlockTrueFn(State1),
    Stream2 = State2#state.stream,
    %% Emit unconditional branch to skip the else block (will be replaced)
    ElseJumpOffset = StreamModule:offset(Stream2),
    ?ASSERT(byte_size(jit_armv6m_asm:b(0)) =:= 2),
    ElseJumpInstr = <<16#FFFF:16>>,
    Stream3 = StreamModule:append(Stream2, ElseJumpInstr),
    %% Else block starts here.
    OffsetAfter = StreamModule:offset(Stream3),
    %% Patch the conditional branch to jump to the else block
    ElseBranchOffset = OffsetAfter - (Offset + BranchInstrOffset),
    NewBranchInstr = rewrite_cond_branch(CC, ElseBranchOffset),
    Stream4 = StreamModule:replace(Stream3, Offset + BranchInstrOffset, NewBranchInstr),
    %% Build the else block
    StateElse = State2#state{
        stream = Stream4,
        regs = State1#state.regs
    },
    State3 = BlockFalseFn(StateElse),
    Stream5 = State3#state.stream,
    OffsetFinal = StreamModule:offset(Stream5),
    %% Patch the unconditional branch to jump to the end
    FinalJumpOffset = OffsetFinal - ElseJumpOffset,
    NewElseJumpInstr = jit_armv6m_asm:b(FinalJumpOffset),
    Stream6 = StreamModule:replace(Stream5, ElseJumpOffset, NewElseJumpInstr),
    MergedRegs = jit_regs:merge(
        State2#state.regs, State3#state.regs, ?AVAILABLE_REGS_MASK
    ),
    State3#state{stream = Stream6, regs = MergedRegs}.

%% @private
%% Regenerate the conditional branch that skips an if-block, given the patched
%% offset. Atom conditions use the Thumb-1 bcc; the cbz/cbnz tuples (only
%% produced for the thumb2 variant) use the fused compare-and-branch.
-spec rewrite_cond_branch(
    jit_armv6m_asm:cc() | {cbz | cbnz, armv6m_register()}, integer()
) -> binary().
rewrite_cond_branch({cbz, Reg}, Offset) ->
    jit_armv7m_asm:cbz(Reg, Offset);
rewrite_cond_branch({cbnz, Reg}, Offset) ->
    jit_armv7m_asm:cbnz(Reg, Offset);
rewrite_cond_branch(CC, Offset) when is_atom(CC) ->
    jit_armv6m_asm:bcc(CC, Offset).

-spec if_block_cond(state(), condition()) ->
    {
        state(),
        jit_armv6m_asm:cc() | {tbz | tbnz, atom(), 0..63} | {cbz | cbnz, armv6m_register()},
        non_neg_integer()
    }.
%% Handle {Val, '<', Reg} which means "Val < Reg" or "Reg > Val"
%% For immediate value 0-255
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {Val, '<', RegOrTuple}
) when is_integer(Val), Val >= 0, Val =< 255 ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_armv6m_asm:cmp(Reg, Val),
    %% Branch if less than or equal (to skip the block when Val >= Reg)
    I2 = jit_armv6m_asm:bcc(le, 0),
    Code = <<I1/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, le, byte_size(I1)};
%% Handle {Val, '<', Reg} for values > 255, need to load into temp register
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {Val, '<', RegOrTuple}
) when is_integer(Val) ->
    Available = jit_regs:available_regs(Regs0),
    Available =/= 0 orelse error(no_available_registers),
    Temp = first_avail(Available),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    Offset0 = StreamModule:offset(Stream0),
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    Offset1 = StreamModule:offset(Stream1),
    I1 = jit_armv6m_asm:cmp(Reg, Temp),
    %% Branch if less than or equal (to skip the block when Val >= Reg)
    I2 = jit_armv6m_asm:bcc(le, 0),
    Code = <<I1/binary, I2/binary>>,
    Stream2 = StreamModule:append(Stream1, Code),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, le, Offset1 - Offset0 + byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0, {RegOrTuple, '<', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% Compare register with 0
    I1 = jit_armv6m_asm:cmp(Reg, 0),
    %% Branch if positive (N flag clear)
    CC = pl,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(pl, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFF:16>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '<', Val}
) when is_integer(Val), Val >= 0, Val =< 255 ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_armv6m_asm:cmp(Reg, Val),
    % ge = greater than or equal
    CC = ge,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFF:16>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {RegOrTuple, '<', Val}
) when is_integer(Val) ->
    Available = jit_regs:available_regs(Regs0),
    Available =/= 0 orelse error(no_available_registers),
    Temp = first_avail(Available),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    Offset0 = StreamModule:offset(Stream0),
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    Offset1 = StreamModule:offset(Stream1),
    I1 = jit_armv6m_asm:cmp(Reg, Temp),
    % ge = greater than or equal
    CC = ge,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, 16#FFFF:16>>),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, CC, Offset1 - Offset0 + byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    {Val, '<', RegOrTuple}
) when is_integer(Val) ->
    Available = jit_regs:available_regs(Regs0),
    Available =/= 0 orelse error(no_available_registers),
    Temp = first_avail(Available),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    State1 = mov_immediate(State0, Temp, Val),
    Stream0 = State1#state.stream,
    I1 = jit_armv6m_asm:cmp(Reg, Temp),
    % le = less than or equal (branch when Val >= Reg, i.e., NOT Val < Reg)
    CC = le,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFF:16>>),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream1, regs = Regs2},
    {State3, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {'(unsigned)', RegOrTuple, '<', RegB}
) when is_atom(RegB) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_armv6m_asm:cmp(Reg, RegB),
    % cs (aka hs) = greater than or equal, unsigned
    CC = cs,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFF:16>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '<', RegB}
) when is_atom(RegB) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_armv6m_asm:cmp(Reg, RegB),
    % ge = greater than or equal
    CC = ge,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFF:16>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, thumb2 = Thumb2} = State0,
    {RegOrTuple, '==', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% Skip the block when Reg is non-zero.
    {Code, CC, Delta} =
        case Thumb2 andalso ?IS_LOW_REGISTER(Reg) of
            true ->
                %% Fused compare-and-branch (cbnz) replaces cmp #0 + bne
                ?ASSERT(byte_size(jit_armv7m_asm:cbnz(Reg, 4)) =:= 2),
                {<<16#FFFF:16>>, {cbnz, Reg}, 0};
            false ->
                I1 = jit_armv6m_asm:cmp(Reg, 0),
                ?ASSERT(byte_size(jit_armv6m_asm:bcc(ne, 0)) =:= 2),
                {<<I1/binary, 16#FFFF:16>>, ne, byte_size(I1)}
        end,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, Delta};
%% Delegate (int) forms to regular forms since we only have 32-bit words
if_block_cond(State, {'(int)', RegOrTuple, '==', 0}) ->
    if_block_cond(State, {RegOrTuple, '==', 0});
if_block_cond(State, {'(int)', RegOrTuple, '==', Val}) when is_integer(Val) ->
    if_block_cond(State, {RegOrTuple, '==', Val});
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, thumb2 = Thumb2} = State0,
    {RegOrTuple, '!=', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% Skip the block when Reg is zero.
    {Code, CC, Delta} =
        case Thumb2 andalso ?IS_LOW_REGISTER(Reg) of
            true ->
                %% Fused compare-and-branch (cbz) replaces cmp #0 + beq
                ?ASSERT(byte_size(jit_armv7m_asm:cbz(Reg, 4)) =:= 2),
                {<<16#FFFF:16>>, {cbz, Reg}, 0};
            false ->
                I1 = jit_armv6m_asm:cmp(Reg, 0),
                ?ASSERT(byte_size(jit_armv6m_asm:bcc(eq, 0)) =:= 2),
                {<<I1/binary, 16#FFFF:16>>, eq, byte_size(I1)}
        end,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, Delta};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '!=', Val}
) when (is_integer(Val) andalso Val >= 0 andalso Val =< 255) orelse ?IS_GPR(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_armv6m_asm:cmp(Reg, Val),
    CC = eq,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFF:16>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(State, {'(int)', RegOrTuple, '!=', Val}) when is_integer(Val) ->
    if_block_cond(State, {RegOrTuple, '!=', Val});
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '==', Val}
) when is_integer(Val) andalso Val >= 0 andalso Val =< 255 ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_armv6m_asm:cmp(Reg, Val),
    CC = ne,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFF:16>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {{free, RegA}, '==', {free, RegB}}
) ->
    % Compare two free registers: cmp RegA, RegB; beq <target>
    I1 = jit_armv6m_asm:cmp(RegA, RegB),
    CC = ne,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFF:16>>),
    State1 = State0#state{stream = Stream1},
    State2 = if_block_free_reg({free, RegA}, State1),
    State3 = if_block_free_reg({free, RegB}, State2),
    {State3, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {RegOrTuple, '==', Val}
) when is_integer(Val) ->
    Available = jit_regs:available_regs(Regs0),
    Available =/= 0 orelse error(no_available_registers),
    Temp = first_avail(Available),
    Offset0 = StreamModule:offset(Stream0),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    Offset1 = StreamModule:offset(Stream1),
    I1 = jit_armv6m_asm:cmp(Reg, Temp),
    CC = ne,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, 16#FFFF:16>>),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, CC, Offset1 - Offset0 + byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {RegOrTuple, '!=', Val}
) when is_integer(Val) ->
    Available = jit_regs:available_regs(Regs0),
    Available =/= 0 orelse error(no_available_registers),
    Temp = first_avail(Available),
    Offset0 = StreamModule:offset(Stream0),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    Offset1 = StreamModule:offset(Stream1),
    I1 = jit_armv6m_asm:cmp(Reg, Temp),
    CC = eq,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, 16#FFFF:16>>),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, CC, Offset1 - Offset0 + byte_size(I1)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {'(bool)', RegOrTuple, '==', false}
) ->
    Available = jit_regs:available_regs(Regs0),
    Available =/= 0 orelse error(no_available_registers),
    Temp = first_avail(Available),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % Test bit 0: shift bit 0 to MSB and branch if positive (bit was 0/false)
    I1 = jit_armv6m_asm:lsls(Temp, Reg, 31),
    % branch if negative (bit was 1/true)
    CC = mi,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFF:16>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream1, regs = Regs1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {'(bool)', RegOrTuple, '!=', false}
) ->
    Available = jit_regs:available_regs(Regs0),
    Available =/= 0 orelse error(no_available_registers),
    Temp = first_avail(Available),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % Test bit 0: shift bit 0 to MSB and branch if negative (bit was 1/true)
    I1 = jit_armv6m_asm:lsls(Temp, Reg, 31),
    % branch if positive (bit was 0/false)
    CC = pl,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFF:16>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    Regs1b = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream1, regs = Regs1b},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {RegOrTuple, '&', Val, '!=', 0}
) ->
    Available = jit_regs:available_regs(Regs0),
    Available =/= 0 orelse error(no_available_registers),
    Temp = first_avail(Available),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % Test bits - optimize for low bits masks that can use lsls
    {TestCode, BranchCond} =
        case bit_test_optimization(Val) of
            {low_bits_mask, BitCount} ->
                % Low bits mask: use lsls to shift high bits away
                ShiftAmount = 32 - BitCount,
                TestCode0 = jit_armv6m_asm:lsls(Temp, Reg, ShiftAmount),
                % branch if zero (no low bit was set)
                {TestCode0, eq};
            no_optimization ->
                % General case: use mov+tst
                TestCode0 = jit_armv6m_asm:movs(Temp, Val),
                TestCode1 = jit_armv6m_asm:tst(Reg, Temp),
                {<<TestCode0/binary, TestCode1/binary>>, eq}
        end,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(BranchCond, 0)) =:= 2),
    Code = <<TestCode/binary, 16#FFFF:16>>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    Regs1c = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream1, regs = Regs1c},
    {State2, BranchCond, byte_size(TestCode)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {Reg, '&', 16#F, '!=', 16#F}
) when ?IS_GPR(Reg) ->
    Available = jit_regs:available_regs(Regs0),
    Available =/= 0 orelse error(no_available_registers),
    Temp = first_avail(Available),
    % Special case Reg & ?TERM_IMMED_TAG_MASK != ?TERM_INTEGER_TAG
    I1 = jit_armv6m_asm:mvns(Temp, Reg),
    % 32 - 4
    I2 = jit_armv6m_asm:lsls(Temp, Temp, 28),
    CC = eq,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, 16#FFFF:16>>),
    Regs1d = jit_regs:invalidate_reg(State0#state.regs, Temp),
    State1 = State0#state{stream = Stream1, regs = Regs1d},
    {State1, CC, byte_size(I1) + byte_size(I2)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State0,
    {{free, Reg} = RegTuple, '&', 16#F, '!=', 16#F}
) when ?IS_GPR(Reg) ->
    % Special case Reg & ?TERM_IMMED_TAG_MASK != ?TERM_INTEGER_TAG
    I1 = jit_armv6m_asm:mvns(Reg, Reg),
    % 32 - 4
    I2 = jit_armv6m_asm:lsls(Reg, Reg, 28),
    CC = eq,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, 16#FFFF:16>>),
    Regs1 = jit_regs:invalidate_reg(State0#state.regs, Reg),
    State1 = State0#state{stream = Stream1, regs = Regs1},
    State2 = if_block_free_reg(RegTuple, State1),
    {State2, CC, byte_size(I1) + byte_size(I2)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {Reg, '&', Mask, '!=', Val}
) when ?IS_GPR(Reg) ->
    Available = jit_regs:available_regs(Regs0),
    Available =/= 0 orelse error(no_available_registers),
    Temp = first_avail(Available),
    TempBit = reg_bit(Temp),
    AT = Available band (bnot TempBit),
    % AND with mask
    OffsetBefore = StreamModule:offset(Stream0),
    I1 = jit_armv6m_asm:mov(Temp, Reg),
    Stream1 = StreamModule:append(Stream0, I1),
    State1 = State0#state{stream = Stream1},
    {State2, Temp} = and_(
        State1#state{regs = jit_regs:set_available_regs(Regs0, AT)}, {free, Temp}, Mask
    ),
    Stream2 = State2#state.stream,
    % Compare with value
    I2 = jit_armv6m_asm:cmp(Temp, Val),
    Stream3 = StreamModule:append(Stream2, I2),
    OffsetAfter = StreamModule:offset(Stream3),
    CC = eq,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream4 = StreamModule:append(Stream3, <<16#FFFF:16>>),
    Regs3 = jit_regs:invalidate_reg(State2#state.regs, Temp),
    Regs4 = jit_regs:set_available_regs(
        Regs3, jit_regs:available_regs(State2#state.regs) bor TempBit
    ),
    State3 = State2#state{stream = Stream4, regs = Regs4},
    {State3, CC, OffsetAfter - OffsetBefore};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State0,
    {{free, Reg} = RegTuple, '&', Mask, '!=', Val}
) when ?IS_GPR(Reg) ->
    % AND with mask
    OffsetBefore = StreamModule:offset(Stream0),
    {State1, Reg} = and_(State0, RegTuple, Mask),
    Stream1 = State1#state.stream,
    % Compare with value
    I2 = jit_armv6m_asm:cmp(Reg, Val),
    Stream2 = StreamModule:append(Stream1, I2),
    OffsetAfter = StreamModule:offset(Stream2),
    CC = eq,
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(CC, 0)) =:= 2),
    Stream3 = StreamModule:append(Stream2, <<16#FFFF:16>>),
    State3 = State1#state{stream = Stream3},
    State4 = if_block_free_reg(RegTuple, State3),
    {State4, CC, OffsetAfter - OffsetBefore}.

-spec if_block_free_reg(armv6m_register() | {free, armv6m_register()}, state()) -> state().
if_block_free_reg({free, Reg}, State0) ->
    #state{regs = Regs0} = State0,
    Bit = reg_bit(Reg),
    State0#state{regs = jit_regs:free_reg(Regs0, Bit)};
if_block_free_reg(Reg, State0) when ?IS_GPR(Reg) ->
    State0.

%% Helper function to determine if a bit test can be optimized using lsls
-spec bit_test_optimization(non_neg_integer()) ->
    {low_bits_mask, non_neg_integer()} | no_optimization.
% ?TERM_PRIMARY_MASK
bit_test_optimization(16#3) -> {low_bits_mask, 2};
%
bit_test_optimization(16#7) -> {low_bits_mask, 3};
% ?TERM_IMMED_TAG_MASK
bit_test_optimization(16#F) -> {low_bits_mask, 4};
% ?TERM_BOXED_TAG_MASK or ?TERM_IMMED2_TAG_MASK
bit_test_optimization(16#3F) -> {low_bits_mask, 6};
bit_test_optimization(_) -> no_optimization.

%%-----------------------------------------------------------------------------
%% @doc Emit a shift register right by a fixed number of bits, effectively
%% dividing it by 2^Shift
%% @param State current state
%% @param Reg register to shift
%% @param Shift number of bits to shift
%% @return new state
%%-----------------------------------------------------------------------------
-spec shift_right(#state{}, maybe_free_armv6m_register(), non_neg_integer()) ->
    {#state{}, armv6m_register()}.
shift_right(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {free, Reg}, Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    I = jit_armv6m_asm:lsrs(Reg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
shift_right(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    Avail = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Avail),
    Bit = reg_bit(ResultReg),
    I = jit_armv6m_asm:lsrs(ResultReg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:alloc_reg(
        jit_regs:invalidate_reg(Regs0, ResultReg),
        Bit
    ),
    {
        State#state{
            stream = Stream1,
            regs = Regs1
        },
        ResultReg
    }.

-spec shift_right_arith(#state{}, maybe_free_armv6m_register(), non_neg_integer()) ->
    {#state{}, armv6m_register()}.
shift_right_arith(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {free, Reg}, Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    I = jit_armv6m_asm:asrs(Reg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
shift_right_arith(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    Avail = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Avail),
    Bit = reg_bit(ResultReg),
    I = jit_armv6m_asm:asrs(ResultReg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:alloc_reg(
        jit_regs:invalidate_reg(Regs0, ResultReg),
        Bit
    ),
    {
        State#state{
            stream = Stream1,
            regs = Regs1
        },
        ResultReg
    }.

%%-----------------------------------------------------------------------------
%% @doc Emit a shift register left by a fixed number of bits, effectively
%% multiplying it by 2^Shift
%% @param State current state
%% @param Reg register to shift
%% @param Shift number of bits to shift
%% @return new state
%%-----------------------------------------------------------------------------
shift_left(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Shift
) when
    is_atom(Reg)
->
    I = jit_armv6m_asm:lsls(Reg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Emit a call to a function pointer with arguments. This function converts
%% arguments and passes them following the backend ABI convention.
%% @end
%% @param State current backend state
%% @param FuncPtrTuple either {free, Reg} or {primitive, PrimitiveIndex}
%% @param Args arguments to pass to the function
%% @return Updated backend state and return register
%%-----------------------------------------------------------------------------
-spec call_func_ptr(state(), {free, armv6m_register()} | {primitive, non_neg_integer()}, [arg()]) ->
    {state(), armv6m_register()}.
call_func_ptr(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    FuncPtrTuple,
    Args
) ->
    AvailableRegs0Mask = jit_regs:available_regs(Regs0),
    UsedRegs0Mask = jit_regs:used_regs(Regs0),
    FreeRegs = lists:flatmap(
        fun
            ({free, {ptr, Reg}}) -> [Reg];
            ({free, Reg}) when is_atom(Reg) -> [Reg];
            (_) -> []
        end,
        [FuncPtrTuple | Args]
    ),
    FreeMask = regs_to_mask(FreeRegs),
    UsedRegs1Mask = UsedRegs0Mask band (bnot FreeMask),
    SavedRegsBase = [?CTX_REG, ?NATIVE_INTERFACE_REG | mask_to_list(UsedRegs1Mask)],

    % Calculate available registers for potential padding
    FreeGPMask = FreeMask band ?AVAILABLE_REGS_MASK,
    AvailableRegs1Mask = FreeGPMask bor AvailableRegs0Mask,

    % Add padding register if odd number to maintain 8-byte stack alignment per ARM AAPCS
    % Prefer the func ptr register for padding since it's being freed anyway
    {SavedRegs, PaddingReg} =
        case (length(SavedRegsBase) rem 2) =:= 1 of
            true when AvailableRegs1Mask =/= 0 ->
                PaddingReg0 =
                    case FuncPtrTuple of
                        {free, FPR} ->
                            case AvailableRegs1Mask band reg_bit(FPR) =/= 0 of
                                true -> FPR;
                                false when FreeGPMask =/= 0 -> first_avail(FreeGPMask);
                                false -> first_avail(AvailableRegs0Mask)
                            end;
                        _ when FreeGPMask =/= 0 ->
                            first_avail(FreeGPMask);
                        _ ->
                            first_avail(AvailableRegs0Mask)
                    end,
                {SavedRegsBase ++ [PaddingReg0], PaddingReg0};
            _ ->
                {SavedRegsBase, undefined}
        end,

    Stream1 = push_registers(SavedRegs, StreamModule, Stream0),

    % Set up arguments following ARM AAPCS calling convention
    % First four args are passed in r0-r4, but 5th and 6th are passed
    % on the stack.
    Args1 = lists:map(
        fun(Arg) ->
            case Arg of
                offset -> StreamModule:offset(Stream1);
                _ -> Arg
            end
        end,
        Args
    ),
    {RegArgs0, StackArgs} =
        case Args1 of
            [Arg1, Arg2, Arg3, Arg4 | StackArgs0] -> {[Arg1, Arg2, Arg3, Arg4], StackArgs0};
            _ -> {Args, []}
        end,
    RegArgsRegs = lists:flatmap(fun arg_to_reg_list/1, RegArgs0),
    StackArgsRegs = lists:flatmap(fun arg_to_reg_list/1, StackArgs),
    AllArgsRegsMask = regs_to_mask(RegArgsRegs ++ StackArgsRegs),

    % We pushed registers to stack, so we can use these registers we saved
    % and the currently available registers to push values to the stack.
    SetArgsPushStackMask = (UsedRegs1Mask band (bnot AllArgsRegsMask)) bor AvailableRegs0Mask,
    State1 = State0#state{
        regs = jit_regs:set_masks(
            Regs0,
            SetArgsPushStackMask,
            ?AVAILABLE_REGS_MASK band (bnot SetArgsPushStackMask)
        ),
        stream = Stream1
    },
    State2 =
        case StackArgs of
            [] -> State1;
            [Arg5] -> set_stack_args(State1, Arg5, undefined);
            [Arg5, Args6] -> set_stack_args(State1, Arg5, Args6)
        end,

    SetArgsMask = jit_regs:available_regs(State2#state.regs),
    ParameterRegs = parameter_regs(RegArgs0),
    ParamMask = regs_to_mask(ParameterRegs),
    RegArgsRegsMask = regs_to_mask(RegArgsRegs),
    {Stream3, SetArgsAvailMask, FuncPtrReg, RegArgs} =
        case FuncPtrTuple of
            {free, FuncPtrReg0} ->
                FuncPtrReg0Bit = reg_bit(FuncPtrReg0),
                % If FuncPtrReg is in parameter regs, we must swap it with a free reg.
                case ParamMask band FuncPtrReg0Bit =/= 0 of
                    true ->
                        AvailNotParam = SetArgsMask band (bnot ParamMask),
                        case AvailNotParam of
                            0 ->
                                % Swap with a reg used in RegArgs0
                                % that is not in ParameterRegs
                                NewArgReg = first_avail(SetArgsMask),
                                FuncPtrReg1 = first_avail(RegArgsRegsMask band (bnot ParamMask)),
                                FuncPtrReg1Bit = reg_bit(FuncPtrReg1),
                                MovInstr1 = jit_armv6m_asm:mov(NewArgReg, FuncPtrReg1),
                                MovInstr2 = jit_armv6m_asm:mov(FuncPtrReg1, FuncPtrReg0),
                                SetArgsAvailMask1 =
                                    (SetArgsMask band (bnot FuncPtrReg1Bit)) bor FuncPtrReg0Bit,
                                RegArgs1 = replace_reg(RegArgs0, FuncPtrReg1, NewArgReg),
                                {
                                    StreamModule:append(
                                        State2#state.stream, <<MovInstr1/binary, MovInstr2/binary>>
                                    ),
                                    SetArgsAvailMask1,
                                    FuncPtrReg1,
                                    RegArgs1
                                };
                            _ ->
                                FuncPtrReg1 = first_avail(AvailNotParam),
                                FuncPtrReg1Bit = reg_bit(FuncPtrReg1),
                                MovInstr = jit_armv6m_asm:mov(FuncPtrReg1, FuncPtrReg0),
                                SetArgsAvailMask1 =
                                    (SetArgsMask band (bnot FuncPtrReg1Bit)) bor FuncPtrReg0Bit,
                                {
                                    StreamModule:append(State2#state.stream, MovInstr),
                                    SetArgsAvailMask1,
                                    FuncPtrReg1,
                                    RegArgs0
                                }
                        end;
                    false ->
                        SetArgsAvailMask1 = SetArgsMask band (bnot FuncPtrReg0Bit),
                        {State2#state.stream, SetArgsAvailMask1, FuncPtrReg0, RegArgs0}
                end;
            {primitive, Primitive} ->
                FuncPtrReg0 = first_avail(SetArgsMask band (bnot ParamMask)),
                FuncPtrReg0Bit = reg_bit(FuncPtrReg0),
                SetArgsAvailMask1 = SetArgsMask band (bnot FuncPtrReg0Bit),
                PrepCall = load_primitive_ptr(Primitive, FuncPtrReg0),
                Stream2 = StreamModule:append(State2#state.stream, PrepCall),
                {Stream2, SetArgsAvailMask1, FuncPtrReg0, RegArgs0}
        end,

    State3 = State2#state{
        regs = jit_regs:set_masks(
            State2#state.regs,
            SetArgsAvailMask,
            ?AVAILABLE_REGS_MASK band (bnot SetArgsAvailMask)
        ),
        stream = Stream3
    },

    StackOffset =
        case StackArgs of
            [] -> length(SavedRegs) * 4;
            _ -> length(SavedRegs) * 4 + 8
        end,
    State4 = set_registers_args(State3, RegArgs, ParameterRegs, StackOffset),
    Stream4 = State4#state.stream,

    % Call the function pointer (using BLX for call with return)
    Call = jit_armv6m_asm:blx(FuncPtrReg),
    Stream5 = StreamModule:append(Stream4, Call),

    % For result, we need a free register (including FuncPtrReg) but ideally
    % not the one used for padding. If none are available (all 8 registers
    % were pushed to the stack), we write the result to the stack position
    % of FuncPtrReg
    {Stream6, UsedRegs2Mask, ResultReg} =
        case {length(SavedRegs), FuncPtrTuple} of
            {8, {free, ResultFPReg0}} ->
                % Registers exhausted: use FuncPtrReg which is free after the call
                StoreResultStackOffset0 = jit_armv6m_asm:reg_to_num(ResultFPReg0) * 4,
                StoreResult0 = jit_armv6m_asm:str(r0, {sp, StoreResultStackOffset0}),
                {
                    StreamModule:append(Stream5, StoreResult0),
                    UsedRegs1Mask bor reg_bit(ResultFPReg0),
                    ResultFPReg0
                };
            {8, _} when PaddingReg =/= undefined ->
                % Use PaddingReg which was saved just for alignment
                StoreResultStackOffset1 = jit_armv6m_asm:reg_to_num(PaddingReg) * 4,
                StoreResult1 = jit_armv6m_asm:str(r0, {sp, StoreResultStackOffset1}),
                {
                    StreamModule:append(Stream5, StoreResult1),
                    UsedRegs1Mask bor reg_bit(PaddingReg),
                    PaddingReg
                };
            {_, {free, ResultFPReg1}} when ResultFPReg1 =/= PaddingReg ->
                % FuncPtrReg is free after the call and not saved, use it for result
                MoveResult0 = jit_armv6m_asm:mov(ResultFPReg1, r0),
                {
                    StreamModule:append(Stream5, MoveResult0),
                    UsedRegs1Mask bor reg_bit(ResultFPReg1),
                    ResultFPReg1
                };
            _ ->
                PaddingRegBit =
                    case PaddingReg of
                        undefined -> 0;
                        _ -> reg_bit(PaddingReg)
                    end,
                AvailForResultMask =
                    AvailableRegs1Mask band (bnot (UsedRegs1Mask bor PaddingRegBit)),
                ResultReg0 = first_avail(AvailForResultMask),
                MoveResult0 = jit_armv6m_asm:mov(ResultReg0, r0),
                {
                    StreamModule:append(Stream5, MoveResult0),
                    UsedRegs1Mask bor reg_bit(ResultReg0),
                    ResultReg0
                }
        end,

    % Deallocate stack space if we allocated it for 5+ arguments
    Stream7 =
        case length(Args) >= 5 of
            true ->
                DeallocateArgs = jit_armv6m_asm:add(sp, 8),
                StreamModule:append(Stream6, DeallocateArgs);
            false ->
                Stream6
        end,

    Stream8 = pop_registers(lists:reverse(SavedRegs), StreamModule, Stream7),

    ResultRegBit = reg_bit(ResultReg),
    AvailableRegs3Mask = (AvailableRegs1Mask band (bnot ResultRegBit)) band ?AVAILABLE_REGS_MASK,
    Regs1 = jit_regs:set_masks(
        jit_regs:invalidate_all(State0#state.regs),
        AvailableRegs3Mask,
        UsedRegs2Mask
    ),
    {
        State4#state{
            stream = Stream8,
            regs = Regs1
        },
        ResultReg
    }.

arg_to_reg_list({free, {ptr, Reg}}) -> [Reg];
arg_to_reg_list({free, Reg}) when is_atom(Reg) -> [Reg];
arg_to_reg_list(Reg) when is_atom(Reg) -> [Reg];
arg_to_reg_list(_) -> [].

push_registers(SavedRegs, StreamModule, Stream0) when length(SavedRegs) > 0 ->
    StreamModule:append(Stream0, jit_armv6m_asm:push(SavedRegs));
push_registers([], _StreamModule, Stream0) ->
    Stream0.

pop_registers(SavedRegs, StreamModule, Stream0) when length(SavedRegs) > 0 ->
    Stream1 = StreamModule:append(Stream0, jit_armv6m_asm:pop(SavedRegs)),
    Stream1;
pop_registers([], _StreamModule, Stream0) ->
    Stream0.

%% @doc Handle 5th and optionally 6th arguments on stack.
%% For 5 args: push 5th arg at sp+0 with 4-byte padding at sp+4 for 8-byte alignment
%% For 6 args: push 5th arg at sp+0, 6th arg at sp+4 (2×4 bytes = 8-byte aligned, no padding)
set_stack_args(
    #state{stream_module = StreamModule, stream = Stream0} = State0, Arg5, Arg6
) ->
    % Decrement stack pointer by 8 bytes once
    I1 = jit_armv6m_asm:sub(sp, sp, 8),
    Stream1 = StreamModule:append(Stream0, I1),

    % Handle Arg6 if present (goes at sp+4)
    State1 =
        case Arg6 of
            undefined ->
                % 5 arguments: no 6th arg to handle
                State0#state{stream = Stream1};
            {free, Reg6} when is_atom(Reg6) ->
                % 6 arguments: Arg6 is already in native register, store directly and free
                I2 = jit_armv6m_asm:str(Reg6, {sp, 4}),
                StreamB = StreamModule:append(Stream1, I2),
                free_native_register(State0#state{stream = StreamB}, Reg6);
            _ ->
                % 6 arguments: store Arg6 at sp+4
                % Handle {free, NonNativeReg} by unwrapping
                ActualArg6 =
                    case Arg6 of
                        {free, InnerArg6} -> InnerArg6;
                        Other6 -> Other6
                    end,
                {StateA, Reg6} = move_to_native_register(
                    State0#state{stream = Stream1}, ActualArg6
                ),
                StreamA = StateA#state.stream,
                I2 = jit_armv6m_asm:str(Reg6, {sp, 4}),
                StreamB = StreamModule:append(StreamA, I2),
                free_native_register(StateA#state{stream = StreamB}, Reg6)
        end,

    % Handle Arg5 (always present, always goes at sp+0)
    State2 =
        case Arg5 of
            {free, Reg5} when is_atom(Reg5) ->
                % Arg5 is already in native register, store directly and free
                I3 = jit_armv6m_asm:str(Reg5, {sp, 0}),
                Stream3 = StreamModule:append(State1#state.stream, I3),
                free_native_register(State1#state{stream = Stream3}, Reg5);
            _ ->
                % Move Arg5 to register, store, and free
                % Handle {free, NonNativeReg} by unwrapping
                ActualArg5 =
                    case Arg5 of
                        {free, InnerArg5} -> InnerArg5;
                        Other5 -> Other5
                    end,
                {StateTemp, Reg5} = move_to_native_register(State1, ActualArg5),
                StreamTemp = StateTemp#state.stream,
                I3 = jit_armv6m_asm:str(Reg5, {sp, 0}),
                Stream3 = StreamModule:append(StreamTemp, I3),
                free_native_register(StateTemp#state{stream = Stream3}, Reg5)
        end,
    State2.

set_registers_args(State0, Args, StackOffset) ->
    ParamRegs = parameter_regs(Args),
    set_registers_args(State0, Args, ParamRegs, StackOffset).

set_registers_args(
    #state{regs = Regs0} = State0,
    Args,
    ParamRegs,
    StackOffset
) ->
    UsedRegsMask = jit_regs:used_regs(Regs0),
    ArgsRegs = args_regs(Args),
    ParamMask = regs_to_mask(ParamRegs),
    ArgsMask = regs_to_mask(ArgsRegs),
    AvailableScratchMask =
        ?SCRATCH_REGS_MASK band (bnot (ParamMask bor ArgsMask bor UsedRegsMask)),
    AvailableScratchGP = mask_to_list(AvailableScratchMask),
    State1 = set_registers_args0(
        State0, Args, ArgsRegs, ParamRegs, AvailableScratchGP, StackOffset
    ),
    Stream1 = State1#state.stream,
    NewUsedMask = lists:foldl(
        fun
            ({free, {ptr, Reg}}, AccUsed) -> AccUsed band (bnot reg_bit(Reg));
            ({free, Reg}, AccUsed) when is_atom(Reg) -> AccUsed band (bnot reg_bit(Reg));
            (_, AccUsed) -> AccUsed
        end,
        UsedRegsMask,
        Args
    ),
    State1#state{
        stream = Stream1,
        regs = jit_regs:set_masks(
            State1#state.regs,
            ?AVAILABLE_REGS_MASK band (bnot (ParamMask bor NewUsedMask)),
            ParamMask bor NewUsedMask
        )
    }.

parameter_regs(Args) ->
    parameter_regs0(Args, ?PARAMETER_REGS, []).

% AAPCS32: 64-bit arguments require double-word alignment (even register number)
parameter_regs0([], _, Acc) ->
    lists:reverse(Acc);
parameter_regs0([{avm_int64_t, _} | T], [r0, r1 | Rest], Acc) ->
    parameter_regs0(T, Rest, [r1, r0 | Acc]);
parameter_regs0([{avm_int64_t, _} | T], [r1, r2, r3 | Rest], Acc) ->
    parameter_regs0(T, Rest, [r3, r2 | Acc]);
parameter_regs0([{avm_int64_t, _} | T], [r2, r3 | Rest], Acc) ->
    parameter_regs0(T, Rest, [r3, r2 | Acc]);
parameter_regs0([_Other | T], [Reg | Rest], Acc) ->
    parameter_regs0(T, Rest, [Reg | Acc]).

replace_reg(Args, Reg1, Reg2) ->
    replace_reg0(Args, Reg1, Reg2, []).

replace_reg0([Reg | T], Reg, Replacement, Acc) ->
    lists:reverse(Acc, [Replacement | T]);
replace_reg0([{free, Reg} | T], Reg, Replacement, Acc) ->
    lists:reverse(Acc, [Replacement | T]);
replace_reg0([Other | T], Reg, Replacement, Acc) ->
    replace_reg0(T, Reg, Replacement, [Other | Acc]).

set_registers_args0(State, [], [], [], _AvailGP, _StackOffset) ->
    State;
set_registers_args0(State, [{free, FreeVal} | ArgsT], ArgsRegs, ParamRegs, AvailGP, StackOffset) ->
    set_registers_args0(State, [FreeVal | ArgsT], ArgsRegs, ParamRegs, AvailGP, StackOffset);
set_registers_args0(
    State, [ctx | ArgsT], [?CTX_REG | ArgsRegs], [?CTX_REG | ParamRegs], AvailGP, StackOffset
) ->
    set_registers_args0(State, ArgsT, ArgsRegs, ParamRegs, AvailGP, StackOffset);
% Handle 64-bit arguments that need two registers according to AAPCS32
set_registers_args0(
    State,
    [{avm_int64_t, Value} | ArgsT],
    ArgsRegs,
    ParamRegs,
    AvailGP,
    StackOffset
) when is_integer(Value) ->
    LowPart = Value band 16#FFFFFFFF,
    HighPart = (Value bsr 32) band 16#FFFFFFFF,
    set_registers_args0(
        State, [LowPart, HighPart | ArgsT], [imm | ArgsRegs], ParamRegs, AvailGP, StackOffset
    );
% ctx is special as we need it to access x_reg/y_reg/fp_reg and we don't
% want to replace it
set_registers_args0(
    State, [Arg | ArgsT], [_ArgReg | ArgsRegs], [?CTX_REG | ParamRegs], AvailGP, StackOffset
) ->
    ?ASSERT(not lists:member(?CTX_REG, ArgsRegs)),
    State1 = set_registers_args1(State, Arg, ?CTX_REG, StackOffset),
    set_registers_args0(State1, ArgsT, ArgsRegs, ParamRegs, AvailGP, StackOffset);
set_registers_args0(
    #state{stream_module = StreamModule} = State0,
    [Arg | ArgsT],
    [_ArgReg | ArgsRegsT],
    [ParamReg | ParamRegsT],
    AvailGP,
    StackOffset
) ->
    case lists:member(ParamReg, ArgsRegsT) of
        false ->
            State1 = set_registers_args1(State0, Arg, ParamReg, StackOffset),
            set_registers_args0(State1, ArgsT, ArgsRegsT, ParamRegsT, AvailGP, StackOffset);
        true ->
            [Avail | AvailGPT] = AvailGP,
            I = jit_armv6m_asm:mov(Avail, ParamReg),
            Stream1 = StreamModule:append(State0#state.stream, I),
            State1 = set_registers_args1(
                State0#state{stream = Stream1}, Arg, ParamReg, StackOffset
            ),
            NewArgsT = replace_reg(ArgsT, ParamReg, Avail),
            set_registers_args0(
                State1, NewArgsT, ArgsRegsT, ParamRegsT, AvailGPT, StackOffset
            )
    end.

set_registers_args1(State, Reg, Reg, _Offset) ->
    State;
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State, jit_state, ParamReg, StackOffset
) ->
    JitStateOffset = ?STACK_OFFSET_JITSTATE + StackOffset,
    I = jit_armv6m_asm:ldr(ParamReg, {sp, JitStateOffset}),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
% For tail calls, jit_state will be restored by pop - skip generating load instruction
set_registers_args1(State, jit_state_tail_call, r1, _StackOffset) ->
    State;
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State,
    {x_reg, extra},
    Reg,
    _StackOffset
) ->
    I = jit_armv6m_asm:ldr(Reg, ?X_REG(?MAX_REG)),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State, {x_reg, X}, Reg, _StackOffset
) ->
    I = jit_armv6m_asm:ldr(Reg, ?X_REG(X)),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State, {ptr, Source}, Reg, _StackOffset
) ->
    I = jit_armv6m_asm:ldr(Reg, {Source, 0}),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{regs = Regs} = State,
    {y_reg, X},
    Reg,
    _StackOffset
) ->
    AvailRegs = jit_regs:available_regs(Regs),
    ldr_y_reg(State, Reg, X, AvailRegs);
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State, ArgReg, Reg, _StackOffset
) when
    ?IS_GPR(ArgReg)
->
    I = jit_armv6m_asm:mov(Reg, ArgReg),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(State, Value, Reg, _StackOffset) when ?IS_SIGNED_OR_UNSIGNED_INT32_T(Value) ->
    mov_immediate(State, Reg, Value).

%%-----------------------------------------------------------------------------
%% @doc Emit a move to a vm register (x_reg, y_reg, fpreg or a pointer on x_reg)
%% from an immediate, a native register or another vm register.
%% @end
%% @param State current backend state
%% @param Src value to move to vm register
%% @param Dest vm register to move to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec move_to_vm_register(state(), Src :: value() | vm_register(), Dest :: vm_register()) ->
    state().
move_to_vm_register(#state{regs = Regs0} = State, Src, Dest) ->
    VmLoc = jit_regs:vm_dest_to_contents(Dest, ?MAX_REG),
    Regs1 =
        case VmLoc of
            unknown -> Regs0;
            _ -> jit_regs:invalidate_vm_loc(Regs0, VmLoc)
        end,
    State1 = move_to_vm_register_emit(State#state{regs = Regs1}, Src, Dest),
    case {Src, VmLoc} of
        {Reg, Contents} when is_atom(Reg), Contents =/= unknown ->
            #state{regs = Regs2} = State1,
            State1#state{regs = jit_regs:set_contents(Regs2, Reg, Contents)};
        _ ->
            State1
    end.

% Native register to VM register
move_to_vm_register_emit(State0, Src, {x_reg, extra}) when is_atom(Src) ->
    I1 = jit_armv6m_asm:str(Src, ?X_REG(?MAX_REG)),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, I1),
    State0#state{stream = Stream1};
move_to_vm_register_emit(State0, Src, {x_reg, X}) when is_atom(Src) ->
    I1 = jit_armv6m_asm:str(Src, ?X_REG(X)),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, I1),
    State0#state{stream = Stream1};
move_to_vm_register_emit(State0, Src, {ptr, Reg}) when is_atom(Src) ->
    I1 = jit_armv6m_asm:str(Src, {Reg, 0}),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, I1),
    State0#state{stream = Stream1};
move_to_vm_register_emit(
    #state{regs = Regs0} = State0, Src, {y_reg, Y}
) when
    is_atom(Src)
->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp1)),
    Code = str_y_reg(Src, Y, Temp1, AT),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, Code),
    % str_y_reg clobbers Temp1, and for large offsets also clobbers first_avail(AT)
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp1),
    Regs2 =
        case AT of
            0 -> Regs1;
            _ -> jit_regs:invalidate_reg(Regs1, first_avail(AT))
        end,
    State0#state{stream = Stream1, regs = Regs2};
% Source is an integer to y_reg (optimized: ldr first, then movs)
move_to_vm_register_emit(
    #state{regs = Regs0} = State0, N, {y_reg, Y}
) when
    is_integer(N), N >= 0, N =< 255
->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Avail1 = Avail band (bnot reg_bit(Temp1)),
    Temp2 = first_avail(Avail1),
    AT = Avail1 band (bnot reg_bit(Temp2)),
    I1 = jit_armv6m_asm:movs(Temp2, N),
    YCode = str_y_reg(Temp2, Y, Temp1, AT),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, <<I1/binary, YCode/binary>>),
    Regs1 = jit_regs:set_contents(jit_regs:invalidate_reg(Regs0, Temp1), Temp2, {imm, N}),
    % str_y_reg may clobber first_avail(AT) for large offsets
    Regs2 =
        case AT of
            0 -> Regs1;
            _ -> jit_regs:invalidate_reg(Regs1, first_avail(AT))
        end,
    State0#state{stream = Stream1, regs = Regs2};
% Source is an integer (0-255 for movs, negative values need different handling)
move_to_vm_register_emit(State0, N, Dest) when
    is_integer(N), N >= 0, N =< 255
->
    with_temp(
        State0,
        fun(StateT, Temp, _AT) ->
            I1 = jit_armv6m_asm:movs(Temp, N),
            Stream1 = (StateT#state.stream_module):append(StateT#state.stream, I1),
            move_to_vm_register(StateT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {imm, N}) end
    );
%% Handle large values using simple literal pool (branch-over pattern)
move_to_vm_register_emit(State0, N, Dest) when
    is_integer(N)
->
    with_temp(
        State0,
        fun(StateT, Temp, _AT) ->
            State1 = mov_immediate(StateT, Temp, N),
            move_to_vm_register(State1, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {imm, N}) end
    );
% Source is a VM register
move_to_vm_register_emit(State0, {x_reg, extra}, Dest) ->
    with_temp(
        State0,
        fun(StateT, Temp, _AT) ->
            I1 = jit_armv6m_asm:ldr(Temp, ?X_REG(?MAX_REG)),
            Stream1 = (StateT#state.stream_module):append(StateT#state.stream, I1),
            move_to_vm_register(StateT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {x_reg, ?MAX_REG}) end
    );
move_to_vm_register_emit(State0, {x_reg, X}, Dest) ->
    with_temp(
        State0,
        fun(StateT, Temp, _AT) ->
            I1 = jit_armv6m_asm:ldr(Temp, ?X_REG(X)),
            Stream1 = (StateT#state.stream_module):append(StateT#state.stream, I1),
            move_to_vm_register(StateT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {x_reg, X}) end
    );
move_to_vm_register_emit(State0, {ptr, Reg}, Dest) ->
    with_temp(
        State0,
        fun(StateT, Temp, _AT) ->
            I1 = jit_armv6m_asm:ldr(Temp, {Reg, 0}),
            Stream1 = (StateT#state.stream_module):append(StateT#state.stream, I1),
            move_to_vm_register(StateT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:invalidate_reg(Regs, Temp) end
    );
move_to_vm_register_emit(State0, {y_reg, Y}, Dest) ->
    with_temp(
        State0,
        fun(StateT, Temp, AT) ->
            State0a = ldr_y_reg(StateT, Temp, Y, AT),
            move_to_vm_register(State0a, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {y_reg, Y}) end
    );
% term_to_float
move_to_vm_register_emit(
    #state{
        stream_module = StreamModule,
        regs = Regs0,
        stream = Stream0,
        variant = Variant
    } =
        State0,
    {free, {ptr, Reg, 1}},
    {fp_reg, F}
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Temp2 = first_avail(Avail band (bnot reg_bit(Temp1))),
    I1 = jit_armv6m_asm:ldr(Temp1, ?FP_REGS),
    I2 = jit_armv6m_asm:ldr(Temp2, {Reg, 4}),
    case Variant band ?JIT_VARIANT_FLOAT32 of
        0 ->
            % Double precision: write both 32-bit parts
            I3 = jit_armv6m_asm:str(Temp2, {Temp1, F * 8}),
            I4 = jit_armv6m_asm:ldr(Temp2, {Reg, 8}),
            I5 = jit_armv6m_asm:str(Temp2, {Temp1, F * 8 + 4}),
            Code = <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary>>;
        _ ->
            % Single precision: write only first 32-bit part
            I3 = jit_armv6m_asm:str(Temp2, {Temp1, F * 4}),
            Code = <<I1/binary, I2/binary, I3/binary>>
    end,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = free_native_register(State0, Reg),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Temp1), Temp2),
    State1#state{stream = Stream1, regs = Regs1}.

-spec with_temp(
    state(),
    fun((state(), armv6m_register(), non_neg_integer()) -> state()),
    fun((jit_regs:regs(), armv6m_register()) -> jit_regs:regs())
) -> state().
with_temp(#state{regs = Regs0} = State0, EmitFun, ContentsFun) ->
    AR0 = jit_regs:available_regs(Regs0),
    Temp = first_avail(AR0),
    AT = AR0 band (bnot reg_bit(Temp)),
    State1 = EmitFun(State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, AT),
    Regs1 = jit_regs:set_available_regs(ContentsFun(State1#state.regs, Temp), AR0),
    State1#state{regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Emit a move of an array element (reg[x]) to a vm or a native register.
%% @end
%% @param State current backend state
%% @param Reg base register of the array
%% @param Index index in the array, as an integer or a native register
%% @param Dest vm or native register to move to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec move_array_element(
    state(),
    armv6m_register(),
    non_neg_integer() | armv6m_register(),
    vm_register() | armv6m_register()
) -> state().
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    Reg,
    Index,
    {x_reg, X}
) when X < ?MAX_REG andalso is_atom(Reg) andalso is_integer(Index) andalso Index * 4 =< 124 ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_armv6m_asm:ldr(Temp, {Reg, Index * 4}),
    I2 = jit_armv6m_asm:str(Temp, ?X_REG(X)),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {x_reg, X}),
    Regs2 = jit_regs:set_contents(Regs1, Temp, {x_reg, X}),
    State#state{stream = Stream1, regs = Regs2};
move_array_element(
    #state{stream_module = StreamModule, regs = Regs0} =
        State,
    Reg,
    Index,
    {x_reg, X}
) when X < ?MAX_REG andalso is_atom(Reg) andalso is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Temp2 = first_avail(Avail band (bnot reg_bit(Temp1))),
    % For large offsets, use max offset (124) in ldr + remainder in temp register
    Offset = Index * 4,
    LdrOffset = 124,
    Remainder = Offset - LdrOffset,
    % Load offset remainder into temp register and add to base
    State1 = mov_immediate(State, Temp1, Remainder),
    Stream1 = State1#state.stream,
    % add Temp1, Reg (Temp1 = Temp1 + Reg)
    I1 = jit_armv6m_asm:add(Temp1, Reg),
    % ldr Temp2, [Temp1, #124]
    I2 = jit_armv6m_asm:ldr(Temp2, {Temp1, LdrOffset}),
    % str Temp2, [r0, #X*4]
    I3 = jit_armv6m_asm:str(Temp2, ?X_REG(X)),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_vm_loc(State1#state.regs, {x_reg, X}),
    Regs2 = jit_regs:invalidate_reg(Regs1, Temp1),
    Regs3 = jit_regs:set_contents(Regs2, Temp2, {x_reg, X}),
    State1#state{stream = Stream2, regs = Regs3};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    Reg,
    Index,
    {ptr, Dest}
) when is_atom(Reg) andalso is_integer(Index) andalso Index * 4 =< 124 ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_armv6m_asm:ldr(Temp, {Reg, Index * 4}),
    I2 = jit_armv6m_asm:str(Temp, {Dest, 0}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State#state{stream = Stream1, regs = Regs1};
move_array_element(
    #state{stream_module = StreamModule, regs = Regs0} =
        State,
    Reg,
    Index,
    {ptr, Dest}
) when is_atom(Reg) andalso is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    % For large offsets, use max offset (124) in ldr + remainder in temp register
    Offset = Index * 4,
    LdrOffset = 124,
    Remainder = Offset - LdrOffset,
    % Load offset remainder into temp register and add to base
    State1 = mov_immediate(State, Temp, Remainder),
    Stream1 = State1#state.stream,
    I1 = jit_armv6m_asm:add(Temp, Reg),
    I2 = jit_armv6m_asm:ldr(Temp, {Temp, LdrOffset}),
    I3 = jit_armv6m_asm:str(Temp, {Dest, 0}),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State1#state{stream = Stream2, regs = Regs1};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    Reg,
    Index,
    {y_reg, Y}
) when is_atom(Reg) andalso is_integer(Index) andalso Index * 4 =< 124 ->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Avail1 = Avail band (bnot reg_bit(Temp1)),
    Temp2 = first_avail(Avail1),
    AT = Avail1 band (bnot reg_bit(Temp2)),
    I1 = jit_armv6m_asm:ldr(Temp2, {Reg, Index * 4}),
    YCode = str_y_reg(Temp2, Y, Temp1, AT),
    Code = <<I1/binary, YCode/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {y_reg, Y}),
    Regs2 = jit_regs:invalidate_reg(Regs1, Temp1),
    Regs3 = jit_regs:invalidate_reg(Regs2, Temp2),
    State#state{stream = Stream1, regs = Regs3};
move_array_element(
    #state{
        stream_module = StreamModule, regs = Regs0
    } =
        State,
    Reg,
    Index,
    {y_reg, Y}
) when is_atom(Reg) andalso is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Avail1 = Avail band (bnot reg_bit(Temp1)),
    Temp2 = first_avail(Avail1),
    AT = Avail1 band (bnot reg_bit(Temp2)),
    % For large offsets, use max offset (124) in ldr + remainder in temp register
    Offset = Index * 4,
    LdrOffset = 124,
    Remainder = Offset - LdrOffset,
    State1 = mov_immediate(State, Temp2, Remainder),
    Stream1 = State1#state.stream,
    I1 = jit_armv6m_asm:add(Temp2, Reg),
    I2 = jit_armv6m_asm:ldr(Temp2, {Temp2, LdrOffset}),
    YCode = str_y_reg(Temp2, Y, Temp1, AT),
    Code = <<I1/binary, I2/binary, YCode/binary>>,
    Stream2 = StreamModule:append(Stream1, Code),
    Regs1 = jit_regs:invalidate_vm_loc(State1#state.regs, {y_reg, Y}),
    Regs2 = jit_regs:invalidate_reg(Regs1, Temp1),
    Regs3 = jit_regs:invalidate_reg(Regs2, Temp2),
    State1#state{stream = Stream2, regs = Regs3};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    {free, Reg},
    Index,
    {y_reg, Y}
) when is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    I1 = jit_armv6m_asm:ldr(Reg, {Reg, Index * 4}),
    YCode = str_y_reg(Reg, Y, Temp, AT),
    Code = <<I1/binary, YCode/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {y_reg, Y}),
    Regs2 = jit_regs:invalidate_reg(Regs1, Reg),
    Regs3 = jit_regs:invalidate_reg(Regs2, Temp),
    State#state{stream = Stream1, regs = Regs3};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Index, Dest
) when is_atom(Dest) andalso is_integer(Index) ->
    I1 = jit_armv6m_asm:ldr(Dest, {Reg, Index * 4}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Dest),
    State#state{stream = Stream1, regs = Regs1};
move_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    {free, IndexReg},
    {x_reg, X}
) when X < ?MAX_REG andalso is_atom(IndexReg) ->
    I1 = jit_armv6m_asm:lsls(IndexReg, IndexReg, 2),
    I2 = jit_armv6m_asm:ldr(IndexReg, {Reg, IndexReg}),
    I3 = jit_armv6m_asm:str(IndexReg, ?X_REG(X)),
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {x_reg, X}),
    Regs2 = jit_regs:free_reg(
        jit_regs:invalidate_reg(Regs1, IndexReg),
        Bit
    ),
    State#state{
        stream = Stream1,
        regs = Regs2
    };
move_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    {free, IndexReg},
    {ptr, PtrReg}
) when is_atom(IndexReg) ->
    I1 = jit_armv6m_asm:lsls(IndexReg, IndexReg, 2),
    I2 = jit_armv6m_asm:ldr(IndexReg, {Reg, IndexReg}),
    I3 = jit_armv6m_asm:str(IndexReg, {PtrReg, 0}),
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:free_reg(
        jit_regs:invalidate_reg(Regs0, IndexReg),
        Bit
    ),
    State#state{
        stream = Stream1,
        regs = Regs1
    };
move_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    {free, IndexReg},
    {y_reg, Y}
) when is_atom(IndexReg) ->
    AvailableRegs0 = jit_regs:available_regs(Regs0),
    I1 = jit_armv6m_asm:lsls(IndexReg, IndexReg, 2),
    I2 = jit_armv6m_asm:ldr(IndexReg, {Reg, IndexReg}),
    Temp = first_avail(AvailableRegs0),
    TempBit = reg_bit(Temp),
    AT = AvailableRegs0 band (bnot TempBit),
    Code = str_y_reg(IndexReg, Y, Temp, AT),
    I3 = Code,
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(
        Stream0, <<I1/binary, I2/binary, I3/binary>>
    ),
    Regs1 = jit_regs:invalidate_reg(Regs0, IndexReg),
    Regs2 = jit_regs:invalidate_vm_loc(Regs1, {y_reg, Y}),
    Regs3 = jit_regs:free_reg(
        jit_regs:invalidate_reg(Regs2, Temp),
        Bit
    ),
    State#state{
        stream = Stream1,
        regs = Regs3
    }.

%% @doc move reg[x] to a vm or native register
-spec get_array_element(state(), armv6m_register() | {free, armv6m_register()}, non_neg_integer()) ->
    {state(), armv6m_register()}.
get_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {free, Reg},
    Index
) when Index * 4 =< 124 ->
    I1 = jit_armv6m_asm:ldr(Reg, {Reg, Index * 4}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
get_array_element(
    #state{
        stream_module = StreamModule,
        regs = Regs0
    } = State,
    {free, Reg},
    Index
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    % For large offsets, split into ldr immediate (max 124) + remainder in temp register
    Offset = Index * 4,
    Remainder = Offset - 124,
    State1 = mov_immediate(State, Temp, Remainder),
    Stream1 = State1#state.stream,
    I1 = jit_armv6m_asm:add(Reg, Temp),
    I2 = jit_armv6m_asm:ldr(Reg, {Reg, 124}),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Reg),
    Regs2 = jit_regs:invalidate_reg(Regs1, Temp),
    {State1#state{stream = Stream2, regs = Regs2}, Reg};
get_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    Index
) when Index * 4 =< 124 ->
    Avail = jit_regs:available_regs(Regs0),
    ElemReg = first_avail(Avail),
    ElemBit = reg_bit(ElemReg),
    I1 = jit_armv6m_asm:ldr(ElemReg, {Reg, Index * 4}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary>>),
    Regs1 = jit_regs:alloc_reg(
        jit_regs:invalidate_reg(Regs0, ElemReg),
        ElemBit
    ),
    {
        State#state{
            stream = Stream1,
            regs = Regs1
        },
        ElemReg
    };
get_array_element(
    #state{
        stream_module = StreamModule,
        regs = Regs0
    } = State,
    Reg,
    Index
) ->
    Avail = jit_regs:available_regs(Regs0),
    ElemReg = first_avail(Avail),
    ElemBit = reg_bit(ElemReg),
    Avail1 = Avail band (bnot ElemBit),
    Temp = first_avail(Avail1),
    % For large offsets, split into ldr immediate (max 124) + remainder in temp register
    Offset = Index * 4,
    Remainder = Offset - 124,
    % Load offset remainder into temp register
    State1 = mov_immediate(State, Temp, Remainder),
    Stream1 = State1#state.stream,
    I1 = jit_armv6m_asm:add(Temp, Reg),
    I2 = jit_armv6m_asm:ldr(ElemReg, {Temp, 124}),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, ElemReg),
    Regs2 = jit_regs:alloc_reg(
        jit_regs:invalidate_reg(Regs1, Temp),
        ElemBit
    ),
    {
        State1#state{
            stream = Stream2,
            regs = Regs2
        },
        ElemReg
    }.

%% @doc move an integer, a vm or native register to reg[x]
-spec move_to_array_element(
    state(), integer() | vm_register() | armv6m_register(), armv6m_register(), non_neg_integer()
) -> state().
move_to_array_element(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    ValueReg,
    Reg,
    Index
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(Reg) andalso is_integer(Index) andalso Index < 32 ->
    I1 = jit_armv6m_asm:str(ValueReg, {Reg, Index * 4}),
    Stream1 = StreamModule:append(Stream0, I1),
    State0#state{stream = Stream1};
move_to_array_element(
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    ValueReg,
    Reg,
    Index
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(Reg) andalso is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    % For large offsets, split into str immediate (max 124) + remainder in temp register
    Offset = Index * 4,
    Remainder = Offset - 124,
    % Load offset remainder into temp register
    State1 = mov_immediate(State0, Temp, Remainder),
    Stream1 = State1#state.stream,
    I1 = jit_armv6m_asm:add(Temp, Reg),
    I2 = jit_armv6m_asm:str(ValueReg, {Temp, 124}),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State1#state{stream = Stream2, regs = Regs1};
move_to_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0,
    ValueReg,
    Reg,
    IndexReg
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(Reg) andalso ?IS_GPR(IndexReg) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_armv6m_asm:mov(Temp, IndexReg),
    I2 = jit_armv6m_asm:lsls(Temp, Temp, 2),
    I3 = jit_armv6m_asm:str(ValueReg, {Reg, Temp}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State0#state{stream = Stream1, regs = Regs1};
move_to_array_element(
    State0,
    Value,
    Reg,
    Index
) when not ?IS_GPR(Value) andalso ?IS_GPR(Reg) ->
    {State1, Temp} = copy_to_native_register(State0, Value),
    State2 = move_to_array_element(State1, Temp, Reg, Index),
    free_native_register(State2, Temp).

move_to_array_element(
    State,
    Value,
    BaseReg,
    IndexReg,
    Offset
) when is_integer(IndexReg) andalso is_integer(Offset) andalso Offset div 8 =:= 0 ->
    move_to_array_element(State, Value, BaseReg, IndexReg + (Offset div 8));
move_to_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    ValueReg,
    BaseReg,
    IndexReg,
    Offset
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(IndexReg) andalso is_integer(Offset) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_armv6m_asm:adds(Temp, IndexReg, Offset),
    I2 = jit_armv6m_asm:lsls(Temp, Temp, 2),
    I3 = jit_armv6m_asm:str(ValueReg, {BaseReg, Temp}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State#state{stream = Stream1, regs = Regs1};
move_to_array_element(
    State0,
    Value,
    BaseReg,
    IndexReg,
    Offset
) ->
    {State1, ValueReg} = copy_to_native_register(State0, Value),
    Temp = first_avail(jit_regs:available_regs(State1#state.regs)),
    I1 = jit_armv6m_asm:adds(Temp, IndexReg, Offset),
    I2 = jit_armv6m_asm:lsls(Temp, Temp, 2),
    I3 = jit_armv6m_asm:str(ValueReg, {BaseReg, Temp}),
    Stream1 = (State1#state.stream_module):append(
        State1#state.stream, <<I1/binary, I2/binary, I3/binary>>
    ),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream1, regs = Regs1},
    free_native_register(State2, ValueReg).

-spec move_to_native_register(state(), value() | cp) -> {state(), armv6m_register()}.
move_to_native_register(State, Reg) when ?IS_GPR(Reg) ->
    {State, Reg};
move_to_native_register(#state{regs = Regs} = State, Value) ->
    Contents = jit_regs:value_to_contents(Value, ?MAX_REG),
    case Contents =/= unknown andalso jit_regs:find_reg_with_contents(Regs, Contents) of
        {ok, CachedReg} ->
            Bit = reg_bit(CachedReg),
            Used = jit_regs:used_regs(Regs),
            Avail = jit_regs:available_regs(Regs),
            case Used band Bit of
                0 ->
                    case Avail band Bit of
                        0 ->
                            move_to_native_register_emit(State, Value, Contents);
                        _ ->
                            {
                                State#state{
                                    regs = jit_regs:alloc_reg(Regs, Bit)
                                },
                                CachedReg
                            }
                    end;
                _ ->
                    {State, CachedReg}
            end;
        _ ->
            move_to_native_register_emit(State, Value, Contents)
    end.

move_to_native_register_emit(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    cp,
    Contents
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    Bit = reg_bit(Reg),
    I1 = jit_armv6m_asm:ldr(Reg, ?CP),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        Reg
    };
move_to_native_register_emit(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    {ptr, Reg},
    _Contents
) when is_atom(Reg) ->
    I1 = jit_armv6m_asm:ldr(Reg, {Reg, 0}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
move_to_native_register_emit(
    #state{
        regs = Regs0
    } = State0,
    Imm,
    Contents
) when
    is_integer(Imm)
->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    Bit = reg_bit(Reg),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    State1 = State0#state{
        regs = jit_regs:alloc_reg(Regs1, Bit)
    },
    {move_to_native_register(State1, Imm, Reg), Reg};
move_to_native_register_emit(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {x_reg, extra},
    Contents
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    Bit = reg_bit(Reg),
    I1 = jit_armv6m_asm:ldr(Reg, ?X_REG(?MAX_REG)),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        Reg
    };
move_to_native_register_emit(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {x_reg, X},
    Contents
) when
    X < ?MAX_REG
->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    Bit = reg_bit(Reg),
    I1 = jit_armv6m_asm:ldr(Reg, ?X_REG(X)),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        Reg
    };
move_to_native_register_emit(
    #state{
        regs = Regs0
    } = State,
    {y_reg, Y},
    Contents
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    Bit = reg_bit(Reg),
    AvailT = Avail band (bnot Bit),
    State1 = ldr_y_reg(
        State#state{regs = jit_regs:alloc_reg(Regs0, Bit)},
        Reg,
        Y,
        AvailT
    ),
    Regs1 = jit_regs:set_contents(State1#state.regs, Reg, Contents),
    {
        State1#state{regs = Regs1},
        Reg
    };
move_to_native_register_emit(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {fp_reg, F},
    _Contents
) ->
    Avail = jit_regs:available_regs(Regs0),
    RegA = first_avail(Avail),
    BitA = reg_bit(RegA),
    Avail1 = Avail band (bnot BitA),
    RegB = first_avail(Avail1),
    BitB = reg_bit(RegB),
    I1 = jit_armv6m_asm:ldr(RegB, ?FP_REGS),
    I2 = jit_armv6m_asm:ldr(RegA, {RegB, F * 8}),
    I3 = jit_armv6m_asm:ldr(RegB, {RegB, F * 8 + 4}),
    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs0, BitA bor BitB)
        },
        {fp, RegA, RegB}
    }.

-spec move_to_native_register(state(), value(), armv6m_register()) -> state().
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, RegSrc, RegDst
) when is_atom(RegSrc) ->
    I = jit_armv6m_asm:mov(RegDst, RegSrc),
    Stream1 = StreamModule:append(Stream0, I),
    SrcContents = jit_regs:get_contents(Regs0, RegSrc),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, SrcContents),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(State, ValSrc, RegDst) when is_integer(ValSrc) ->
    State1 = mov_immediate(State, RegDst, ValSrc),
    #state{regs = Regs0} = State1,
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {imm, ValSrc}),
    State1#state{regs = Regs1};
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {ptr, Reg}, RegDst
) when ?IS_GPR(Reg) ->
    I1 = jit_armv6m_asm:ldr(RegDst, {Reg, 0}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, RegDst),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    {x_reg, extra},
    RegDst
) ->
    I1 = jit_armv6m_asm:ldr(RegDst, ?X_REG(?MAX_REG)),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {x_reg, extra}),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {x_reg, X}, RegDst
) when
    X < ?MAX_REG
->
    I1 = jit_armv6m_asm:ldr(RegDst, ?X_REG(X)),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {x_reg, X}),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{regs = Regs} = State,
    {y_reg, Y},
    RegDst
) ->
    AT = jit_regs:available_regs(Regs),
    State1 = ldr_y_reg(State, RegDst, Y, AT),
    #state{regs = Regs0} = State1,
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {y_reg, Y}),
    State1#state{regs = Regs1};
move_to_native_register(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State,
    {fp_reg, F},
    {fp, RegA, RegB}
) ->
    I1 = jit_armv6m_asm:ldr(RegB, ?FP_REGS),
    I2 = jit_armv6m_asm:ldr(RegA, {RegB, F * 8}),
    I3 = jit_armv6m_asm:ldr(RegB, {RegB, F * 8 + 4}),
    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    State#state{stream = Stream1}.

-spec copy_to_native_register(state(), value()) -> {state(), armv6m_register()}.
copy_to_native_register(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg
) when is_atom(Reg) ->
    Avail = jit_regs:available_regs(Regs0),
    SaveReg = first_avail(Avail),
    SaveBit = reg_bit(SaveReg),
    I1 = jit_armv6m_asm:mov(SaveReg, Reg),
    Stream1 = StreamModule:append(Stream0, I1),
    SrcContents = jit_regs:get_contents(Regs0, Reg),
    Regs1 = jit_regs:set_contents(Regs0, SaveReg, SrcContents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, SaveBit)
        },
        SaveReg
    };
copy_to_native_register(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {ptr, Reg}
) when is_atom(Reg) ->
    Avail = jit_regs:available_regs(Regs0),
    SaveReg = first_avail(Avail),
    SaveBit = reg_bit(SaveReg),
    I1 = jit_armv6m_asm:ldr(SaveReg, {Reg, 0}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, SaveReg),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, SaveBit)
        },
        SaveReg
    };
copy_to_native_register(State, Reg) ->
    move_to_native_register(State, Reg).

move_to_cp(
    #state{regs = Regs0} = State,
    {y_reg, Y}
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    AvailT = Avail band (bnot reg_bit(Reg)),
    % The saved cp spans two slots: y[Y] = offset word (-> ?CP), y[Y+1] = Module*
    % (-> ?CP_MODULE). Copy both into ctx->cp.
    State1 = ldr_y_reg(State, Reg, Y, AvailT),
    SM = State1#state.stream_module,
    Stream1 = SM:append(State1#state.stream, jit_armv6m_asm:str(Reg, ?CP)),
    State2 = ldr_y_reg(State1#state{stream = Stream1}, Reg, Y + 1, AvailT),
    Stream2 = SM:append(State2#state.stream, jit_armv6m_asm:str(Reg, ?CP_MODULE)),
    State2#state{stream = Stream2}.

increment_sp(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    Offset
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    I1 = jit_armv6m_asm:ldr(Reg, ?Y_REGS),
    I2 = jit_armv6m_asm:adds(Reg, Offset * 4),
    I3 = jit_armv6m_asm:str(Reg, ?Y_REGS),
    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1}.

set_continuation_to_label(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        offset = JumpTableOffset,
        regs = Regs0
    } = State,
    Label
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Temp2 = first_avail(Avail band (bnot reg_bit(Temp1))),
    % Calculate jump table entry offset
    EntrySize =
        case State#state.thumb2 of
            true -> ?JUMP_TABLE_ENTRY_SIZE_THUMB2;
            false -> ?JUMP_TABLE_ENTRY_SIZE
        end,
    JumpTableEntryOffset = (Label * EntrySize) + JumpTableOffset,

    AdrOffset = StreamModule:offset(Stream0),
    % ADR Temp, +.4 means we're storing PC value in Temp1.
    % For example, if AdrOffset is 0x0808034c, Temp1 will contain 0x08080350
    I1 = jit_armv6m_asm:adr(Temp1, 4),
    Stream1 = StreamModule:append(Stream0, I1),

    AdrPC = (AdrOffset + 4) band (bnot 3),

    % Calculate what we need to load: JumpTableEntryOffset - AdrPC + 1 (for thumb bit)
    ImmediateValue = JumpTableEntryOffset + 1 - AdrPC,

    % Generate mov_immediate to load the calculated offset
    State1 = mov_immediate(State#state{stream = Stream1}, Temp2, ImmediateValue),

    % Add PC + offset (with thumb bit set), load jit_state, and store continuation
    I2 = jit_armv6m_asm:adds(Temp2, Temp2, Temp1),
    I3 = jit_armv6m_asm:ldr(Temp1, {sp, ?STACK_OFFSET_JITSTATE}),
    I4 = jit_armv6m_asm:str(Temp2, ?JITSTATE_CONTINUATION(Temp1)),

    Code = <<I2/binary, I3/binary, I4/binary>>,
    Stream2 = StreamModule:append(State1#state.stream, Code),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State#state.regs, Temp1), Temp2),
    State1#state{stream = Stream2, regs = Regs1}.

%% @doc Set the contination to a given offset
%% Return a reference so the offset will be updated with update_branches
%% This is only used with OP_WAIT_TIMEOUT and the offset is after the current
%% code and not too far, so on Thumb we can use adr instruction.
set_continuation_to_offset(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        branches = Branches,
        regs = Regs0
    } = State
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    TempJitState = first_avail(Avail band (bnot reg_bit(Temp))),
    OffsetRef = make_ref(),
    Offset = StreamModule:offset(Stream0),
    ?ASSERT(byte_size(jit_armv6m_asm:adr(Temp, 4)) =:= 2),
    I1 = <<16#FFFF:16>>,
    BrEntry = {Offset, {adr, Temp}},
    % Set thumb bit (LSB = 1) by adding 1 to the 4-byte aligned address
    I2 = jit_armv6m_asm:adds(Temp, Temp, 1),
    % Load jit_state pointer from stack, then store continuation
    I3 = jit_armv6m_asm:ldr(TempJitState, {sp, ?STACK_OFFSET_JITSTATE}),
    I4 = jit_armv6m_asm:str(Temp, ?JITSTATE_CONTINUATION(TempJitState)),
    Code = <<I1/binary, I2/binary, I3/binary, I4/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), TempJitState),
    {
        State#state{stream = Stream1, branches = Branches#{OffsetRef => [BrEntry]}, regs = Regs1},
        OffsetRef
    }.

%% @doc Implement a continuation entry point.
%% TODO: push r4-r7 and lr
-spec continuation_entry_point(#state{}) -> #state{}.
continuation_entry_point(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State
) ->
    % Align if required.
    Offset = StreamModule:offset(Stream0),
    Stream1 =
        case Offset rem 4 of
            0 -> Stream0;
            2 -> StreamModule:append(Stream0, <<0:16>>)
        end,
    Prolog = jit_armv6m_asm:push([r1, r4, r5, r6, r7, lr]),
    Stream2 = StreamModule:append(Stream1, Prolog),
    State#state{stream = Stream2}.

get_module_index(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    Avail1 = Avail band (bnot RegBit),
    TempJitState = first_avail(Avail1),
    % Load jit_state pointer from stack, then load module
    I1a = jit_armv6m_asm:ldr(TempJitState, {sp, ?STACK_OFFSET_JITSTATE}),
    I1b = jit_armv6m_asm:ldr(Reg, ?JITSTATE_MODULE(TempJitState)),
    I2 = jit_armv6m_asm:ldr(Reg, ?MODULE_INDEX(Reg)),
    Code = <<I1a/binary, I1b/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, TempJitState),
    Regs2 = jit_regs:set_contents(Regs1, Reg, module_index),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs2, RegBit)
        },
        Reg
    }.

%% @doc Load the catch id of the current module's label 0 into a native register.
get_module_catch_labels_base(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    Avail1 = Avail band (bnot RegBit),
    TempJitState = first_avail(Avail1),
    % Load jit_state pointer from stack, then load module
    I1a = jit_armv6m_asm:ldr(TempJitState, {sp, ?STACK_OFFSET_JITSTATE}),
    I1b = jit_armv6m_asm:ldr(Reg, ?JITSTATE_MODULE(TempJitState)),
    I2 = jit_armv6m_asm:ldr(Reg, ?MODULE_CATCH_LABELS_BASE(Reg)),
    Code = <<I1a/binary, I1b/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, TempJitState),
    Regs2 = jit_regs:set_contents(Regs1, Reg, catch_labels_base),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs2, RegBit)
        },
        Reg
    }.

%% @doc Load the current module pointer (jit_state->module) into a register.
get_module(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    Avail1 = Avail band (bnot RegBit),
    TempJitState = first_avail(Avail1),
    I1a = jit_armv6m_asm:ldr(TempJitState, {sp, ?STACK_OFFSET_JITSTATE}),
    I1b = jit_armv6m_asm:ldr(Reg, ?JITSTATE_MODULE(TempJitState)),
    Code = <<I1a/binary, I1b/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, TempJitState), Reg),
    Regs2 = jit_regs:alloc_reg(Regs1, RegBit),
    {State#state{stream = Stream1, regs = Regs2}, Reg}.

%% @doc Load the Module pointer stored in ctx->cp (?CP_MODULE) into a register.
get_cp_module(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    I = jit_armv6m_asm:ldr(Reg, ?CP_MODULE),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    Regs2 = jit_regs:alloc_reg(Regs1, RegBit),
    {State#state{stream = Stream1, regs = Regs2}, Reg}.

%% @doc Load the offset word (offset << 2) stored in ctx->cp (?CP) into a register.
get_cp_offset(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    I = jit_armv6m_asm:ldr(Reg, ?CP),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    Regs2 = jit_regs:alloc_reg(Regs1, RegBit),
    {State#state{stream = Stream1, regs = Regs2}, Reg}.
%% @doc Perform an AND of a register with an immediate.
%% JIT currentl calls this with two values: ?TERM_PRIMARY_CLEAR_MASK (-4) to
%% clear bits and ?TERM_BOXED_TAG_MASK (0x3F). We can avoid any literal pool
%% by using BICS for -4.
and_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {free, Reg},
    SrcReg
) when
    is_atom(SrcReg)
->
    I = jit_armv6m_asm:ands(Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State0#state{stream = Stream1, regs = Regs1}, Reg};
and_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {free, Reg},
    16#FFFFFF
) ->
    I1 = jit_armv6m_asm:lsls(Reg, Reg, 8),
    I2 = jit_armv6m_asm:lsrs(Reg, Reg, 8),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State0#state{stream = Stream1, regs = Regs1}, Reg};
and_(
    #state{regs = Regs0} = State0,
    {free, Reg},
    Val
) when is_integer(Val) ->
    Avail = jit_regs:available_regs(Regs0),
    and_imm_impl(Avail, State0, Reg, Val);
and_(
    #state{stream_module = StreamModule, regs = Regs0} =
        State0,
    Reg,
    ?TERM_PRIMARY_CLEAR_MASK
) ->
    Avail = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Avail),
    ResultBit = reg_bit(ResultReg),
    I1 = jit_armv6m_asm:lsrs(ResultReg, Reg, 2),
    I2 = jit_armv6m_asm:lsls(ResultReg, ResultReg, 2),
    Stream1 = StreamModule:append(State0#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, ResultReg),
    {
        State0#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, ResultBit)
        },
        ResultReg
    }.

and_imm_impl(
    Avail,
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) when Avail =/= 0 andalso Val < 0 andalso Val >= -256 ->
    Temp = first_avail(Avail),
    TempBit = reg_bit(Temp),
    AT = Avail band (bnot TempBit),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, bnot (Val)
    ),
    Stream1 = State1#state.stream,
    I = jit_armv6m_asm:bics(Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    {
        State1#state{
            stream = Stream2,
            regs = jit_regs:set_available_regs(Regs1, AT bor TempBit)
        },
        Reg
    };
and_imm_impl(
    Avail,
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) when Avail =/= 0 ->
    Temp = first_avail(Avail),
    TempBit = reg_bit(Temp),
    AT = Avail band (bnot TempBit),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = jit_armv6m_asm:ands(Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    {
        State1#state{
            stream = Stream2,
            regs = jit_regs:set_available_regs(Regs1, AT bor TempBit)
        },
        Reg
    };
and_imm_impl(
    0,
    #state{stream_module = StreamModule} = State0,
    Reg,
    Val
) when Val < 0 andalso Val >= -256 ->
    % No available registers, use r0 as temp and save it to r12
    Stream0 = State0#state.stream,
    % Save r0 to r12
    Save = jit_armv6m_asm:mov(?IP_REG, r0),
    Stream1 = StreamModule:append(Stream0, Save),
    % Load immediate value into r0
    State1 = mov_immediate(State0#state{stream = Stream1}, r0, bnot (Val)),
    Stream2 = State1#state.stream,
    % Perform BICS operation
    I = jit_armv6m_asm:bics(Reg, r0),
    Stream3 = StreamModule:append(Stream2, I),
    % Restore r0 from r12
    Restore = jit_armv6m_asm:mov(r0, ?IP_REG),
    Stream4 = StreamModule:append(Stream3, Restore),
    Regs1 = jit_regs:invalidate_reg(State0#state.regs, Reg),
    {State0#state{stream = Stream4, regs = Regs1}, Reg};
and_imm_impl(
    0,
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) ->
    % No available registers, use r0 as temp and save it to r12
    Stream0 = State0#state.stream,
    % Save r0 to r12
    Save = jit_armv6m_asm:mov(?IP_REG, r0),
    Stream1 = StreamModule:append(Stream0, Save),
    % Load immediate value into r0
    State1 = mov_immediate(State0#state{stream = Stream1}, r0, Val),
    Stream2 = State1#state.stream,
    % Perform ANDS operation
    I = jit_armv6m_asm:ands(Reg, r0),
    Stream3 = StreamModule:append(Stream2, I),
    % Restore r0 from r12
    Restore = jit_armv6m_asm:mov(r0, ?IP_REG),
    Stream4 = StreamModule:append(Stream3, Restore),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State0#state{stream = Stream4, regs = Regs1}, Reg}.

or_(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, SrcReg) when
    is_atom(SrcReg)
->
    I = jit_armv6m_asm:orrs(Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
or_(
    #state{regs = Regs0} = State0,
    Reg,
    Val
) ->
    or_imm_impl(jit_regs:available_regs(Regs0), State0, Reg, Val).

or_imm_impl(
    Avail,
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) when Avail =/= 0 ->
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = jit_armv6m_asm:orrs(Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    State1#state{
        stream = Stream2,
        regs = jit_regs:set_available_regs(Regs1, Avail)
    };
or_imm_impl(
    0,
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) ->
    % No available registers, use r0 as temp and save it to r12
    Stream0 = State0#state.stream,
    Save = jit_armv6m_asm:mov(?IP_REG, r0),
    Stream1 = StreamModule:append(Stream0, Save),
    State1 = mov_immediate(State0#state{stream = Stream1}, r0, Val),
    Stream2 = State1#state.stream,
    I = jit_armv6m_asm:orrs(Reg, r0),
    Stream3 = StreamModule:append(Stream2, I),
    Restore = jit_armv6m_asm:mov(r0, ?IP_REG),
    Stream4 = StreamModule:append(Stream3, Restore),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream4, regs = Regs1}.

xor_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, SrcReg
) when
    is_atom(SrcReg)
->
    I = jit_armv6m_asm:eors(Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
xor_(
    #state{regs = Regs0} = State0,
    Reg,
    Val
) ->
    xor_imm_impl(jit_regs:available_regs(Regs0), State0, Reg, Val).

xor_imm_impl(
    Avail,
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) when Avail =/= 0 ->
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = jit_armv6m_asm:eors(Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    State1#state{
        stream = Stream2,
        regs = jit_regs:set_available_regs(Regs1, Avail)
    };
xor_imm_impl(
    0,
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) ->
    % No available registers, use r0 as temp and save it to r12
    Stream0 = State0#state.stream,
    Save = jit_armv6m_asm:mov(?IP_REG, r0),
    Stream1 = StreamModule:append(Stream0, Save),
    State1 = mov_immediate(State0#state{stream = Stream1}, r0, Val),
    Stream2 = State1#state.stream,
    I = jit_armv6m_asm:eors(Reg, r0),
    Stream3 = StreamModule:append(Stream2, I),
    Restore = jit_armv6m_asm:mov(r0, ?IP_REG),
    Stream4 = StreamModule:append(Stream3, Restore),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream4, regs = Regs1}.

add(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, Val) when
    (Val >= 0 andalso Val =< 255) orelse is_atom(Val)
->
    I = jit_armv6m_asm:adds(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
add(#state{stream_module = StreamModule, regs = Regs0} = State0, Reg, Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = jit_armv6m_asm:adds(Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    State1#state{
        stream = Stream2,
        regs = jit_regs:set_available_regs(Regs1, Avail)
    }.

mov_immediate(#state{stream_module = StreamModule, stream = Stream0} = State, Reg, Val) when
    Val >= 0 andalso Val =< 255
->
    I = jit_armv6m_asm:movs(Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
mov_immediate(
    #state{stream_module = StreamModule, stream = Stream0, thumb2 = true} = State, Reg, Val
) when
    Val > 255 andalso Val =< 65535
->
    I = jit_armv7m_asm:movw(Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
mov_immediate(
    #state{stream_module = StreamModule, stream = Stream0, thumb2 = true} = State, Reg, Val
) when
    ?IS_SIGNED_OR_UNSIGNED_INT32_T(Val)
->
    UVal = Val band 16#FFFFFFFF,
    Lo16 = UVal band 16#FFFF,
    Hi16 = (UVal bsr 16) band 16#FFFF,
    I1 = jit_armv7m_asm:movw(Reg, Lo16),
    I2 = jit_armv7m_asm:movt(Reg, Hi16),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    State#state{stream = Stream1};
mov_immediate(#state{stream_module = StreamModule, stream = Stream0} = State, Reg, Val) when
    Val >= -255 andalso Val < 0
->
    I1 = jit_armv6m_asm:movs(Reg, -Val),
    I2 = jit_armv6m_asm:negs(Reg, Reg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    State#state{stream = Stream1};
%% Values that can be represented as (0-255) + (0-255)
mov_immediate(#state{stream_module = StreamModule, stream = Stream0} = State, Reg, Val) when
    Val > 255 andalso Val =< 510
->
    % Val = 255 + (Val - 255) where both are in 0-255
    Add = Val - 255,
    I1 = jit_armv6m_asm:movs(Reg, 255),
    I2 = jit_armv6m_asm:adds(Reg, Reg, Add),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    State#state{stream = Stream1};
%% Values where ~Val is a byte (inverted byte using MVN)
%% Only handle -256, since -255 to -1 are already covered by negs clause above
mov_immediate(#state{stream_module = StreamModule, stream = Stream0} = State, Reg, Val) when
    Val =:= -256
->
    % ~(-256) = 255, use MVN
    I1 = jit_armv6m_asm:movs(Reg, 255),
    I2 = jit_armv6m_asm:mvns(Reg, Reg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    State#state{stream = Stream1};
%% Values that can be represented as (1-255) << N where N is 1-31
mov_immediate(#state{stream_module = StreamModule, stream = Stream0} = State, Reg, Val) when
    Val > 510 andalso Val =< 16#7FFFFFFF
->
    % Try to express as a shifted 8-bit value
    case find_shifted_byte(Val) of
        {ok, Byte, Shift} ->
            I1 = jit_armv6m_asm:movs(Reg, Byte),
            I2 = jit_armv6m_asm:lsls(Reg, Reg, Shift),
            Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
            State#state{stream = Stream1};
        not_encodable ->
            % Fall back to literal pool
            mov_immediate_literal_pool(State, Reg, Val)
    end;
mov_immediate(
    #state{} = State, Reg, Val
) ->
    % Fall back to literal pool for all other cases
    mov_immediate_literal_pool(State, Reg, Val).

%% Helper to add value to literal pool
mov_immediate_literal_pool(
    #state{stream_module = StreamModule, stream = Stream0, literal_pool = LP} = State0, Reg, Val
) ->
    LdrInstructionAddr = StreamModule:offset(Stream0),
    ?ASSERT(byte_size(jit_armv6m_asm:ldr(Reg, {pc, 0})) =:= 2),
    Stream1 = StreamModule:append(Stream0, <<16#FFFF:16>>),
    State1 = State0#state{stream = Stream1, literal_pool = [{LdrInstructionAddr, Reg, Val} | LP]},
    maybe_flush_literal_pool(State1).

%% Find if a value can be encoded as (0-255) << N
find_shifted_byte(Val) when Val > 255, Val =< 16#7FFFFFFF ->
    find_shifted_byte(Val, 1, 31).

find_shifted_byte(_Val, Shift, MaxShift) when Shift > MaxShift ->
    not_encodable;
find_shifted_byte(Val, Shift, MaxShift) ->
    case Val band ((1 bsl Shift) - 1) of
        0 ->
            % Lower bits are zero, check if upper bits fit in a byte
            ShiftedDown = Val bsr Shift,
            if
                ShiftedDown >= 0 andalso ShiftedDown =< 255 ->
                    {ok, ShiftedDown, Shift};
                true ->
                    find_shifted_byte(Val, Shift + 1, MaxShift)
            end;
        _ ->
            find_shifted_byte(Val, Shift + 1, MaxShift)
    end.

maybe_flush_literal_pool(#state{literal_pool = []} = State) ->
    State;
maybe_flush_literal_pool(
    #state{stream_module = StreamModule, stream = Stream0, literal_pool = LP} = State
) ->
    % Determine the offset of the last item.
    Offset = StreamModule:offset(Stream0),
    {Addr, _, _} = lists:last(LP),
    % Heuristically set the threshold at 512 (half the range of ldr inst.).
    % bigint.beam currently requires 663 or lower to compile.
    if
        Offset - Addr > 512 ->
            NbLiterals = length(LP),
            Continuation = NbLiterals * 4 + 4 - (Offset rem 4),
            Stream1 = StreamModule:append(Stream0, jit_armv6m_asm:b(Continuation)),
            Stream2 =
                if
                    Offset rem 4 =:= 0 ->
                        StreamModule:append(Stream1, <<16#FFFF:16>>);
                    true ->
                        Stream1
                end,
            flush_literal_pool(State#state{stream = Stream2});
        true ->
            State
    end.

flush_literal_pool(#state{literal_pool = []} = State) ->
    State;
flush_literal_pool(
    #state{stream_module = StreamModule, stream = Stream0, literal_pool = LP} = State
) ->
    % Align
    Offset = StreamModule:offset(Stream0),
    Stream1 =
        if
            Offset rem 4 =:= 0 -> Stream0;
            true -> StreamModule:append(Stream0, <<0:16>>)
        end,
    % Lay all values and update ldr instructions
    Stream2 = lists:foldl(
        fun({LdrInstructionAddr, Reg, Val}, AccStream) ->
            LiteralPosition = StreamModule:offset(AccStream),
            LdrPC = (LdrInstructionAddr band (bnot 3)) + 4,
            LiteralOffset = LiteralPosition - LdrPC,
            LdrInstruction = jit_armv6m_asm:ldr(Reg, {pc, LiteralOffset}),
            AccStream1 = StreamModule:append(AccStream, <<Val:32/little>>),
            StreamModule:replace(
                AccStream1, LdrInstructionAddr, LdrInstruction
            )
        end,
        Stream1,
        lists:reverse(LP)
    ),
    State#state{stream = Stream2, literal_pool = []}.

sub(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val) when
    (Val >= 0 andalso Val =< 255) orelse is_atom(Val)
->
    I1 = jit_armv6m_asm:subs(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1};
sub(#state{stream_module = StreamModule, regs = Regs0} = State0, Reg, Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = jit_armv6m_asm:subs(Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    State1#state{
        stream = Stream2,
        regs = jit_regs:set_available_regs(Regs1, Avail)
    }.

-spec mul(state(), armv6m_register(), integer() | armv6m_register()) -> state().
mul(State, _Reg, 1) ->
    State;
mul(State, Reg, 2) ->
    shift_left(State, Reg, 1);
mul(#state{regs = Regs0} = State, Reg, 3) ->
    Temp = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_armv6m_asm:lsls(Temp, Reg, 1),
    I2 = jit_armv6m_asm:adds(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State, Reg, 4) ->
    shift_left(State, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 5) ->
    Temp = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_armv6m_asm:lsls(Temp, Reg, 2),
    I2 = jit_armv6m_asm:adds(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State0, Reg, 6) ->
    State1 = mul(State0, Reg, 3),
    mul(State1, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 7) ->
    Temp = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_armv6m_asm:lsls(Temp, Reg, 3),
    I2 = jit_armv6m_asm:subs(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State, Reg, 8) ->
    shift_left(State, Reg, 3);
mul(#state{regs = Regs0} = State, Reg, 9) ->
    Temp = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_armv6m_asm:lsls(Temp, Reg, 3),
    I2 = jit_armv6m_asm:adds(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State0, Reg, 10) ->
    State1 = mul(State0, Reg, 5),
    mul(State1, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 15) ->
    Temp = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_armv6m_asm:lsls(Temp, Reg, 4),
    I2 = jit_armv6m_asm:subs(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State, Reg, 16) ->
    shift_left(State, Reg, 4);
mul(State, Reg, 32) ->
    shift_left(State, Reg, 5);
mul(State, Reg, 64) ->
    shift_left(State, Reg, 6);
mul(
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) when is_integer(Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    TempBit = reg_bit(Temp),
    AT = Avail band (bnot TempBit),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = jit_armv6m_asm:muls(Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Temp), Reg),
    State1Avail = jit_regs:available_regs(State1#state.regs),
    State1#state{
        stream = Stream2,
        regs = jit_regs:set_available_regs(Regs1, State1Avail bor TempBit)
    };
mul(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, DestReg, SrcReg
) when is_atom(SrcReg) ->
    I = jit_armv6m_asm:muls(DestReg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, DestReg),
    State#state{stream = Stream1, regs = Regs1}.

%%
%% Analysis of AArch64 pattern and ARM Thumb mapping:
%%
%% AArch64 layout (from call_ext_only_test):
%%   0x0-0x8:  Decrement reductions, store back
%%   0xc:      b.ne 0x20   ; Branch if reductions != 0 to continuation
%%   0x10-0x1c: adr/str/ldr/br sequence for scheduling next process
%%   0x20:     [CONTINUATION POINT] - Actual function starts here
%%
%% ARM Thumb equivalent should be:
%%   0x0-0x6:  Decrement reductions, store back
%%   0x8:      bne continuation_after_prolog ; Branch OVER the prolog if reductions != 0
%%   0xa-0x?:  adr/str/ldr/blx sequence for scheduling
%%   continuation: push {r1,r4-r7,lr}        ; PROLOG (only executed when scheduled)
%%   continuation_after_prolog: [actual function body]
%%
%% Key insight: When reductions != 0, we branch PAST the prolog directly to the function.
%% When reductions == 0, we schedule next process, and when we resume, we execute the prolog
%% then continue to the function body.
%%
-spec decrement_reductions_and_maybe_schedule_next(state()) -> state().
decrement_reductions_and_maybe_schedule_next(
    #state{
        stream_module = StreamModule, stream = Stream0, regs = Regs0
    } = State0
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    TempJitState = first_avail(Avail band (bnot reg_bit(Temp))),
    % Load jit_state pointer from stack
    I0 = jit_armv6m_asm:ldr(TempJitState, {sp, ?STACK_OFFSET_JITSTATE}),
    % Load reduction count
    I1 = jit_armv6m_asm:ldr(Temp, ?JITSTATE_REDUCTIONCOUNT(TempJitState)),
    % Decrement reduction count
    I2 = jit_armv6m_asm:subs(Temp, Temp, 1),
    % Store back the decremented value
    I3 = jit_armv6m_asm:str(Temp, ?JITSTATE_REDUCTIONCOUNT(TempJitState)),
    Stream1 = StreamModule:append(Stream0, <<I0/binary, I1/binary, I2/binary, I3/binary>>),
    BNEOffset = StreamModule:offset(Stream1),
    % Branch if reduction count is not zero
    ?ASSERT(byte_size(jit_armv6m_asm:bcc(ne, 0)) =:= 2),
    I4 = <<16#FFFF:16>>,
    % Set continuation to the next instruction
    ADROffset = BNEOffset + byte_size(I4),
    ?ASSERT(byte_size(jit_armv6m_asm:adr(Temp, 4)) =:= 2),
    I5 = <<16#FFFF:16>>,
    I6 = jit_armv6m_asm:adds(Temp, Temp, 1),
    I7 = jit_armv6m_asm:str(Temp, ?JITSTATE_CONTINUATION(TempJitState)),
    % Append the instructions to the stream
    Stream2 = StreamModule:append(Stream1, <<I4/binary, I5/binary, I6/binary, I7/binary>>),
    State1 = State0#state{stream = Stream2},
    State2 = call_primitive_last(State1, ?PRIM_SCHEDULE_NEXT_CP, [ctx, jit_state]),
    % Add the prolog at the continuation point (where scheduled execution resumes)
    #state{stream = Stream3} = State2,
    CurrentOffset = StreamModule:offset(Stream3),
    % Ensure continuation point is 4-byte aligned by adding NOP if necessary
    {AlignedContinuationOffset, Stream3_5} =
        case CurrentOffset rem 4 of
            % Already 4-byte aligned
            0 ->
                {CurrentOffset, Stream3};
            2 ->
                % Add NOP to achieve 4-byte alignment
                NOPPadded = StreamModule:append(Stream3, jit_armv6m_asm:nop()),
                {StreamModule:offset(NOPPadded), NOPPadded};
            _ ->
                error({unexpected_alignment, CurrentOffset})
        end,
    Prolog = jit_armv6m_asm:push([r1, r4, r5, r6, r7, lr]),
    Stream4 = StreamModule:append(Stream3_5, Prolog),
    % Calculate offsets for rewriting
    ContinuationAfterPrologOffset = StreamModule:offset(Stream4),
    % Rewrite the branch to skip over the prolog (branch to continuation_after_prolog)
    NewI4 = jit_armv6m_asm:bcc(ne, ContinuationAfterPrologOffset - BNEOffset),
    % Rewrite the adr to point to the aligned continuation point (prolog location)
    % The ADR instruction uses PC aligned down to 4-byte boundary
    ADRAlignedOffset = ADROffset band (bnot 3),
    ADRImmediate = AlignedContinuationOffset - ADRAlignedOffset,
    NewI5 = jit_armv6m_asm:adr(Temp, ADRImmediate),
    Stream5 = StreamModule:replace(
        Stream4, BNEOffset, <<NewI4/binary, NewI5/binary>>
    ),
    %% schedule_next clobbers caller-saved regs; invalidate cache at continuation.
    State2#state{stream = Stream5, regs = jit_regs:invalidate_all(State1#state.regs)}.

-spec call_or_schedule_next(state(), non_neg_integer()) -> state().
call_or_schedule_next(State0, Label) ->
    {State1, RewriteOffset, TempReg} = set_cp(State0),
    State2 = call_only_or_schedule_next(State1, Label),
    rewrite_cp_offset(State2, RewriteOffset, TempReg).

call_only_or_schedule_next(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    Label
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    TempJitState = first_avail(Avail band (bnot reg_bit(Temp))),
    % Load jit_state pointer from stack
    I0 = jit_armv6m_asm:ldr(TempJitState, {sp, ?STACK_OFFSET_JITSTATE}),
    % Load reduction count
    I1 = jit_armv6m_asm:ldr(Temp, ?JITSTATE_REDUCTIONCOUNT(TempJitState)),
    % Decrement reduction count
    I2 = jit_armv6m_asm:subs(Temp, Temp, 1),
    % Store back the decremented value
    I3 = jit_armv6m_asm:str(Temp, ?JITSTATE_REDUCTIONCOUNT(TempJitState)),
    Stream1 = StreamModule:append(Stream0, <<I0/binary, I1/binary, I2/binary, I3/binary>>),
    % Use trampoline technique: branch if zero (eq) to skip over the long branch
    % If not zero, we want to continue execution at Label
    % If zero, we want to fall through to scheduling code

    % Look up label once to avoid duplicate lookup in helper
    LabelLookupResult =
        case State0#state.labels of
            #{Label := LabelOffset0} -> {Label, LabelOffset0};
            _ -> false
        end,

    BccOffset = StreamModule:offset(Stream1),

    State4 =
        case LabelLookupResult of
            {Label, LabelOffset} ->
                % Label is known, check if we can optimize the conditional branch
                % After bcc instruction
                Rel = LabelOffset - BccOffset,

                if
                    Rel >= -252 andalso Rel =< 258 andalso (Rel rem 2) =:= 0 ->
                        % Near branch: use direct conditional branch

                        % Branch if NOT zero (ne)
                        I4 = jit_armv6m_asm:bcc(ne, Rel),
                        Stream2 = StreamModule:append(Stream1, I4),
                        State0#state{stream = Stream2};
                    true ->
                        % Far branch: use trampoline with helper
                        % Get the code block size for the far branch sequence that will follow
                        FarSeqOffset = BccOffset + 2,
                        {State1, FarCodeBlock} = branch_to_label_code(
                            State0, FarSeqOffset, Label, LabelLookupResult
                        ),
                        FarSeqSize = byte_size(FarCodeBlock),
                        % Skip over the far branch sequence if zero (eq)
                        I4 = jit_armv6m_asm:bcc(eq, FarSeqSize + 2),
                        Stream2 = StreamModule:append(Stream1, I4),
                        Stream3 = StreamModule:append(Stream2, FarCodeBlock),
                        State1#state{stream = Stream3}
                end;
            false ->
                % Label not known, get the far branch size for the skip
                FarSeqOffset = BccOffset + 2,
                {State1, FarCodeBlock} = branch_to_label_code(State0, FarSeqOffset, Label, false),
                FarSeqSize = byte_size(FarCodeBlock),
                I4 = jit_armv6m_asm:bcc(eq, FarSeqSize + 2),
                Stream2 = StreamModule:append(Stream1, I4),
                Stream3 = StreamModule:append(Stream2, FarCodeBlock),
                State1#state{stream = Stream3}
        end,
    State5 = set_continuation_to_label(State4, Label),
    call_primitive_last(State5, ?PRIM_SCHEDULE_NEXT_CP, [ctx, jit_state]).

call_primitive_with_cp(State0, Primitive, Args) ->
    {State1, RewriteOffset, TempReg} = set_cp(State0),
    State2 = call_primitive_last(State1, Primitive, Args),
    rewrite_cp_offset(State2, RewriteOffset, TempReg).

-spec set_cp(state()) -> {state(), non_neg_integer(), armv6m_register()}.
set_cp(State0) ->
    % cp is two words: store the Module pointer (jit_state->module) at ?CP_MODULE,
    % and the return offset << 2 at ?CP (patched by rewrite_cp_offset below).
    {#state{stream_module = StreamModule, stream = Stream0} = State1, ModReg} =
        get_module(State0),
    IModStore = jit_armv6m_asm:str(ModReg, ?CP_MODULE),
    Stream1 = StreamModule:append(Stream0, IModStore),
    State2 = free_native_register(State1#state{stream = Stream1}, ModReg),
    AvailRegs = jit_regs:available_regs(State2#state.regs),
    % Get a temporary register to hold the offset value
    TempReg = first_avail(AvailRegs),
    Offset = StreamModule:offset(Stream1),
    % Placeholder for the offset load instruction (patched by rewrite_cp_offset)
    I1 = <<16#FFFF:16>>,
    MOVOffset = Offset,
    I2 = jit_armv6m_asm:str(TempReg, ?CP),
    Code = <<I1/binary, I2/binary>>,
    Stream2 = StreamModule:append(Stream1, Code),
    State3 = State2#state{stream = Stream2},
    {State3, MOVOffset, TempReg}.

-spec rewrite_cp_offset(state(), non_neg_integer(), armv6m_register()) -> state().
rewrite_cp_offset(
    #state{stream_module = StreamModule, stream = Stream0, offset = CodeOffset} = State0,
    RewriteOffset,
    TempReg
) ->
    CurrentOffset = StreamModule:offset(Stream0),
    AlignedOffset = (CurrentOffset + 3) band (bnot 3),
    PaddingSize = AlignedOffset - CurrentOffset,
    % Execution should resume at an aligned offset

    Delta0 = AlignedOffset - CodeOffset,
    OffsetImm0 = Delta0 bsl 2,

    % Check if offset fits in movs immediate (0-255)
    {NewMoveInstr, Stream1} =
        if
            OffsetImm0 =< 255 ->
                PaddedStream =
                    if
                        PaddingSize > 0 ->
                            StreamModule:append(Stream0, <<0:16>>);
                        true ->
                            Stream0
                    end,
                {jit_armv6m_asm:movs(TempReg, OffsetImm0), PaddedStream};
            true ->
                % Need to emit literal pool with proper alignment
                Delta1 = Delta0 + 4,
                OffsetImm1 = Delta1 bsl 2,
                % Emit the 32-bit literal to point to position after
                % the pool
                StreamWithLiteral = StreamModule:append(
                    Stream0, <<0:(PaddingSize * 8), OffsetImm1:32/little>>
                ),

                % Compute PC-relative offset for ldr instruction
                PCValue = (RewriteOffset + 4) band (bnot 3),
                PCRelOffset = AlignedOffset - PCValue,
                LdrInstr = jit_armv6m_asm:ldr(TempReg, {pc, PCRelOffset}),
                {LdrInstr, StreamWithLiteral}
        end,
    Stream2 = StreamModule:replace(Stream1, RewriteOffset, NewMoveInstr),
    Prolog = jit_armv6m_asm:push([r1, r4, r5, r6, r7, lr]),
    Stream3 = StreamModule:append(Stream2, Prolog),
    State0#state{stream = Stream3}.

set_bs(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0,
    TermReg
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_armv6m_asm:str(TermReg, ?BS),
    I2 = jit_armv6m_asm:movs(Temp, 0),
    I3 = jit_armv6m_asm:str(Temp, ?BS_OFFSET),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State0#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @param State current state
%% @param SortedLines line information, sorted by offset
%% @doc Build labels and line tables and encode a function that returns it.
%% In this case, the function returns the effective address of what immediately
%% follows.
%% @end
%% @return New state
%%-----------------------------------------------------------------------------
return_labels_and_lines(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        labels = Labels
    } = State,
    SortedLines
) ->
    SortedLabels = lists:keysort(2, [
        {Label, LabelOffset}
     || {Label, LabelOffset} <- maps:to_list(Labels), is_integer(Label)
    ]),

    % Check if current offset is 4-byte aligned
    CurrentOffset = StreamModule:offset(Stream0),

    {I1, Padding} =
        case CurrentOffset rem 4 of
            0 ->
                % Aligned - use offset 4
                {jit_armv6m_asm:adr(r0, 4), <<>>};
            _ ->
                % Unaligned - use offset 8 with 2-byte padding
                {jit_armv6m_asm:adr(r0, 8), <<0:16>>}
        end,
    I2 = jit_armv6m_asm:pop([r1, r4, r5, r6, r7, pc]),
    LabelsTable = <<<<Label:16, Offset:32>> || {Label, Offset} <- SortedLabels>>,
    LinesTable = <<<<Line:16, Offset:32>> || {Line, Offset} <- SortedLines>>,
    Stream1 = StreamModule:append(
        Stream0,
        <<I1/binary, I2/binary, Padding/binary, (length(SortedLabels)):16, LabelsTable/binary,
            (length(SortedLines)):16, LinesTable/binary>>
    ),
    State#state{stream = Stream1}.

%% Helper function to generate str instruction with y_reg offset, handling large offsets
str_y_reg(SrcReg, Y, TempReg, _AvailMask) when Y * 4 =< 124 ->
    % Small offset - use immediate addressing
    I1 = jit_armv6m_asm:ldr(TempReg, ?Y_REGS),
    I2 = jit_armv6m_asm:str(SrcReg, {TempReg, Y * 4}),
    <<I1/binary, I2/binary>>;
str_y_reg(SrcReg, Y, TempReg1, AvailMask) when AvailMask =/= 0 ->
    % Large offset - use register arithmetic with second available register
    TempReg2 = first_avail(AvailMask),
    Offset = Y * 4,
    I1 = jit_armv6m_asm:ldr(TempReg1, ?Y_REGS),
    I2 = jit_armv6m_asm:movs(TempReg2, Offset),
    I3 = jit_armv6m_asm:add(TempReg2, TempReg1),
    I4 = jit_armv6m_asm:str(SrcReg, {TempReg2, 0}),
    <<I1/binary, I2/binary, I3/binary, I4/binary>>;
str_y_reg(SrcReg, Y, TempReg1, 0) ->
    % Large offset - no additional registers available, use IP_REG as second temp
    Offset = Y * 4,
    I1 = jit_armv6m_asm:ldr(TempReg1, ?Y_REGS),
    I2 = jit_armv6m_asm:mov(?IP_REG, TempReg1),
    I3 = jit_armv6m_asm:movs(TempReg1, Offset),
    I4 = jit_armv6m_asm:add(TempReg1, ?IP_REG),
    I5 = jit_armv6m_asm:str(SrcReg, {TempReg1, 0}),
    <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary>>.

%% Helper function to generate ldr instruction with y_reg offset, handling large offsets
ldr_y_reg(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    DstReg,
    Y,
    AvailMask
) when AvailMask =/= 0, Y * 4 =< 124 ->
    % Small offset - use immediate addressing
    TempReg = first_avail(AvailMask),
    I1 = jit_armv6m_asm:ldr(TempReg, ?Y_REGS),
    I2 = jit_armv6m_asm:ldr(DstReg, {TempReg, Y * 4}),
    Code = <<I1/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, DstReg), TempReg),
    State#state{stream = Stream1, regs = Regs1};
ldr_y_reg(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    DstReg,
    Y,
    AvailMask
) when AvailMask =/= 0 ->
    % Large offset - use DstReg as second temp register for arithmetic
    TempReg = first_avail(AvailMask),
    Offset = Y * 4,
    I1 = jit_armv6m_asm:ldr(TempReg, ?Y_REGS),
    I2 = jit_armv6m_asm:movs(DstReg, Offset),
    I3 = jit_armv6m_asm:add(DstReg, TempReg),
    I4 = jit_armv6m_asm:ldr(DstReg, {DstReg, 0}),
    Code = <<I1/binary, I2/binary, I3/binary, I4/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, DstReg), TempReg),
    State#state{stream = Stream1, regs = Regs1};
ldr_y_reg(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, DstReg, Y, 0
) when
    Y * 4 =< 124
->
    % Small offset, no registers available - use DstReg as temp
    I1 = jit_armv6m_asm:ldr(DstReg, ?Y_REGS),
    I2 = jit_armv6m_asm:ldr(DstReg, {DstReg, Y * 4}),
    Code = <<I1/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, DstReg),
    State#state{stream = Stream1, regs = Regs1};
ldr_y_reg(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, DstReg, Y, 0
) ->
    % Large offset, no registers available - use IP_REG as temp register
    % Note: IP_REG (r12) can only be used with mov, not ldr directly
    Offset = Y * 4,
    I1 = jit_armv6m_asm:ldr(DstReg, ?Y_REGS),
    I2 = jit_armv6m_asm:mov(?IP_REG, DstReg),
    I3 = jit_armv6m_asm:movs(DstReg, Offset),
    I4 = jit_armv6m_asm:add(DstReg, ?IP_REG),
    I5 = jit_armv6m_asm:ldr(DstReg, {DstReg, 0}),
    Code = <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, DstReg),
    State#state{stream = Stream1, regs = Regs1}.

reg_bit(r0) -> ?REG_BIT_R0;
reg_bit(r1) -> ?REG_BIT_R1;
reg_bit(r2) -> ?REG_BIT_R2;
reg_bit(r3) -> ?REG_BIT_R3;
reg_bit(r4) -> ?REG_BIT_R4;
reg_bit(r5) -> ?REG_BIT_R5;
reg_bit(r6) -> ?REG_BIT_R6;
reg_bit(r7) -> ?REG_BIT_R7;
reg_bit(r8) -> ?REG_BIT_R8;
reg_bit(r9) -> ?REG_BIT_R9;
reg_bit(r10) -> ?REG_BIT_R10;
reg_bit(r11) -> ?REG_BIT_R11;
reg_bit(r12) -> ?REG_BIT_R12;
reg_bit(r13) -> ?REG_BIT_R13;
reg_bit(r14) -> ?REG_BIT_R14;
reg_bit(r15) -> ?REG_BIT_R15.

regs_to_mask([]) -> 0;
regs_to_mask([ctx | T]) -> regs_to_mask(T);
regs_to_mask([imm | T]) -> regs_to_mask(T);
regs_to_mask([jit_state | T]) -> regs_to_mask(T);
regs_to_mask([offset | T]) -> regs_to_mask(T);
regs_to_mask([stack | T]) -> regs_to_mask(T);
regs_to_mask([Reg | T]) -> reg_bit(Reg) bor regs_to_mask(T).

%%-----------------------------------------------------------------------------
%% @doc Add a label at the current offset. Eventually align it with a nop.
%% @end
%% @param State current backend state
%% @param Label the label number or reference
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec add_label(state(), integer() | reference()) -> state().
add_label(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Label) ->
    Offset0 = StreamModule:offset(Stream0),
    Regs1 = jit_regs:invalidate_all(Regs0),
    {State1, Offset1} =
        if
            Offset0 rem 4 =:= 0 ->
                {State0#state{regs = Regs1}, Offset0};
            true ->
                Stream1 = StreamModule:append(Stream0, jit_armv6m_asm:nop()),
                {State0#state{stream = Stream1, regs = Regs1}, Offset0 + 2}
        end,
    add_label(State1, Label, Offset1).

%%-----------------------------------------------------------------------------
%% @doc Add a label at a specific offset
%% @end
%% @param State current backend state
%% @param Label the label number or reference
%% @param Offset the explicit offset for this label
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec add_label(state(), integer() | reference(), integer()) -> state().
add_label(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        jump_table_start = JumpTableStart,
        branches = Branches,
        labels = Labels,
        thumb2 = Thumb2
    } = State,
    Label,
    LabelOffset
) when is_integer(Label) ->
    Stream1 =
        case Thumb2 of
            true ->
                % Thumb-2 jump table entry is 6 bytes:
                % - push {...} (2 bytes) at offset 0
                % - b.w <offset> (4 bytes) at offset 2
                JumpTableEntryStart = JumpTableStart + Label * ?JUMP_TABLE_ENTRY_SIZE_THUMB2,
                BranchInstrOffset = JumpTableEntryStart + 2,
                % b.w offset is relative to instruction address + 4
                BranchPC = BranchInstrOffset + 4,
                RelativeOffset = LabelOffset - BranchPC,
                BranchBytes = jit_armv7m_asm:b_w(RelativeOffset),
                StreamModule:replace(Stream0, BranchInstrOffset, BranchBytes);
            false ->
                % ARMv6-M jump table entry is 12 bytes:
                % - ldr r3, [pc, 4] (2 bytes) at offset 0
                % - push {...} (2 bytes) at offset 2
                % - add pc, r3 (2 bytes) at offset 4
                % - nop (2 bytes) at offset 6
                % - data (4 bytes) at offset 8
                JumpTableEntryStart = JumpTableStart + Label * ?JUMP_TABLE_ENTRY_SIZE,
                DataOffset = JumpTableEntryStart + 8,
                AddInstrOffset = JumpTableEntryStart + 4,
                % Calculate offset from 'add pc, r3' instruction to target label
                % When 'add pc, r3' executes, PC reads as AddInstrOffset + 4
                % Result goes through BXWritePC, so bit 0 must be 1 for Thumb mode
                AddPC = AddInstrOffset + 4,
                RelativeOffset = LabelOffset - AddPC + 1,
                DataBytes = <<RelativeOffset:32/little>>,
                StreamModule:replace(Stream0, DataOffset, DataBytes)
        end,

    % Eagerly patch any branches targeting this label
    {Stream2, RemainingBranches} = patch_branches_for_label(
        StreamModule,
        Stream1,
        Label,
        LabelOffset,
        Branches
    ),

    State#state{
        stream = Stream2, branches = RemainingBranches, labels = Labels#{Label => LabelOffset}
    };
add_label(#state{labels = Labels} = State, Label, Offset) ->
    State#state{labels = Labels#{Label => Offset}}.

-ifdef(JIT_DWARF).
%%-----------------------------------------------------------------------------
%% @doc Return the DWARF register number for the ctx parameter
%% @returns The DWARF register number where ctx is passed (r0 in ARM)
%% @end
%%-----------------------------------------------------------------------------
-spec dwarf_ctx_register() -> non_neg_integer().
dwarf_ctx_register() ->
    ?DWARF_R0_REG_ARMV6M.

-spec dwarf_register_number(atom()) -> non_neg_integer().
dwarf_register_number(r0) -> 0;
dwarf_register_number(r1) -> 1;
dwarf_register_number(r2) -> 2;
dwarf_register_number(r3) -> 3;
dwarf_register_number(r4) -> 4;
dwarf_register_number(r5) -> 5;
dwarf_register_number(r6) -> 6;
dwarf_register_number(r7) -> 7;
dwarf_register_number(r8) -> 8;
dwarf_register_number(r9) -> 9;
dwarf_register_number(r10) -> 10;
dwarf_register_number(r11) -> 11;
dwarf_register_number(r12) -> 12;
dwarf_register_number(r13) -> 13;
dwarf_register_number(r14) -> 14;
dwarf_register_number(r15) -> 15.
-endif.
