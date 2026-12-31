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

-module(jit_tests).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-include("jit/include/jit.hrl").
-include("jit/src/term.hrl").
-include("jit/src/default_atoms.hrl").
-include("jit/src/primitives.hrl").

%% Called with the name of the module, for the compiler not to know the result
-export([opaque/1]).

-define(CODE_CHUNK_0,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 177, 0, 0, 0, 7, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 0,
        1, 32, 64, 50, 3, 19, 1, 48, 153, 0, 2, 18, 66, 0, 1, 64, 64, 18, 3, 78, 16, 0, 1, 80, 153,
        0, 2, 18, 66, 16, 1, 96, 64, 3, 19, 64, 18, 3, 78, 32, 16, 3>>
).

% Code chunk with typed register from test_term_to_int.erl
% Contains bs_get_binary2 opcode with typed register that uses term_to_int optimization
-define(CODE_CHUNK_1,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 182, 0, 0, 0, 4, 0, 0, 0, 1, 1, 16, 153, 16, 2, 18, 34, 32,
        1, 32, 45, 21, 19, 166, 53, 3, 32, 35, 117, 53, 87, 35, 16, 48, 87, 19, 32, 16, 0, 19, 182,
        53, 35, 23, 32, 50, 0, 64, 19, 3, 19, 1, 48, 153, 32, 72, 3, 3>>
).
-define(ATU8_CHUNK_1,
    <<255, 255, 255, 253, 8, 16, 116, 101, 115, 116, 95, 116, 101, 114, 109, 95, 116, 111, 95, 105,
        110, 116, 144, 101, 120, 116, 114, 97, 99, 116, 95, 105, 224, 101, 110, 115, 117, 114, 101,
        95, 101, 120, 97, 99, 116, 108, 121>>
).
-define(TYPE_CHUNK_1,
    <<0, 0, 0, 3, 0, 0, 0, 3, 15, 255, 0, 2, 0, 32>>
).

% Code chunk with typed register from test_call_simple.erl
% Contains call_fun2 opcode with typed register that uses verify_is_function optimization
-define(CODE_CHUNK_2,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 3, 0, 0, 0, 1, 1, 16, 153, 16, 2, 18, 34, 32,
        1, 32, 77, 21, 19, 12, 0, 32, 153, 32, 178, 50, 16, 87, 19, 16, 18, 0, 19, 3>>
).
-define(ATU8_CHUNK_2,
    <<255, 255, 255, 253, 8, 16, 116, 101, 115, 116, 95, 99, 97, 108, 108, 95, 115, 105, 109, 112,
        108, 101, 144, 116, 101, 115, 116, 95, 99, 97, 108, 108, 96, 117, 110, 115, 97, 102, 101>>
).
-define(TYPE_CHUNK_2,
    <<0, 0, 0, 3, 0, 0, 0, 2, 15, 255, 0, 16>>
).

% Code chunk from bool_min2.erl - tests tail-call cache optimization
% This module has multiple return opcodes which trigger the tail-call cache:
% - The first return creates a cached implementation
% - Subsequent returns use jump_to_offset to jump back to the cached code
-define(CODE_CHUNK_3,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B2, 16#00,
        16#00, 16#00, 16#09, 16#00, 16#00, 16#00, 16#03, 16#01, 16#10, 16#99, 16#10, 16#02, 16#12,
        16#22, 16#00, 16#01, 16#20, 16#0C, 16#10, 16#00, 16#AC, 16#17, 16#10, 16#04, 16#40, 16#32,
        16#23, 16#40, 16#32, 16#33, 16#40, 16#32, 16#13, 16#40, 16#42, 16#43, 16#40, 16#32, 16#03,
        16#99, 16#20, 16#04, 16#50, 16#45, 16#04, 16#10, 16#65, 16#40, 16#03, 16#04, 16#40, 16#42,
        16#23, 16#40, 16#42, 16#33, 16#40, 16#32, 16#13, 16#40, 16#42, 16#43, 16#40, 16#42, 16#03,
        16#99, 16#30, 16#04, 16#50, 16#45, 16#04, 16#10, 16#65, 16#99, 16#20, 16#7D, 16#05, 16#10,
        16#00, 16#57, 16#04, 16#10, 16#57, 16#03, 16#10, 16#03, 16#12, 16#10, 16#13, 16#01, 16#30,
        16#99, 16#40, 16#02, 16#12, 16#72, 16#50, 16#01, 16#40, 16#99, 16#50, 16#0B, 16#05, 16#10,
        16#03, 16#13, 16#03, 16#0B, 16#05, 16#10, 16#23, 16#33, 16#13, 16#0B, 16#05, 16#20, 16#57,
        16#03, 16#20, 16#57, 16#13, 16#20, 16#03, 16#0A, 16#05, 16#30, 16#43, 16#13, 16#0B, 16#05,
        16#20, 16#57, 16#03, 16#20, 16#57, 16#13, 16#20, 16#03, 16#13, 16#01, 16#50, 16#99, 16#60,
        16#02, 16#12, 16#B2, 16#10, 16#01, 16#60, 16#3B, 16#03, 16#55, 16#17, 16#40, 16#32, 16#85,
        16#42, 16#75, 16#01, 16#70, 16#40, 16#11, 16#03, 16#13, 16#01, 16#80, 16#40, 16#01, 16#03,
        16#13, 16#03>>
).
-define(ATU8_CHUNK_3,
    <<16#FF, 16#FF, 16#FF, 16#F5, 16#90, 16#62, 16#6F, 16#6F, 16#6C, 16#5F, 16#6D, 16#69, 16#6E,
        16#32, 16#50, 16#73, 16#74, 16#61, 16#72, 16#74, 16#50, 16#66, 16#61, 16#6C, 16#73, 16#65,
        16#40, 16#74, 16#72, 16#75, 16#65, 16#60, 16#65, 16#72, 16#6C, 16#61, 16#6E, 16#67, 16#10,
        16#2B, 16#10, 16#66, 16#30, 16#61, 16#6E, 16#64, 16#20, 16#6F, 16#72, 16#30, 16#6E, 16#6F,
        16#74, 16#B0, 16#6F, 16#6E, 16#65, 16#5F, 16#69, 16#66, 16#5F, 16#74, 16#72, 16#75, 16#65>>
).
-define(TYPE_CHUNK_3,
    <<16#00, 16#00, 16#00, 16#03, 16#00, 16#00, 16#00, 16#03, 16#0F, 16#FF, 16#30, 16#20, 16#00,
        16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00,
        16#00, 16#01, 16#00, 16#01>>
).
-define(LINE_CHUNK_3,
    <<16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#07, 16#00,
        16#00, 16#00, 16#06, 16#00, 16#00, 16#00, 16#00, 16#41, 16#51, 16#61, 16#81, 16#91, 16#B1>>
).

-ifdef(JIT_DWARF).
compile_stream_setup(CodeChunk) ->
    compile_stream_setup_for_backend(jit_x86_64, CodeChunk).

compile_stream_setup_for_backend(Backend, CodeChunk) ->
    Arch = backend_to_arch(Backend),
    Stream0 = jit_dwarf:new(Backend, test_module, jit_stream_binary, 0),
    <<16:32, 0:32, _OpcodeMax:32, LabelsCount:32, _FunctionsCount:32, _Opcodes/binary>> = CodeChunk,
    Stream1 = jit_dwarf:append(
        Stream0, jit:beam_chunk_header(LabelsCount, Arch, ?JIT_VARIANT_PIC)
    ),
    Stream2 = Backend:new(?JIT_VARIANT_PIC, jit_dwarf, Stream1),
    {LabelsCount, Stream2}.

compile_stream_finalize(Stream3) ->
    compile_stream_finalize_for_backend(jit_x86_64, Stream3).

compile_stream_finalize_for_backend(Backend, Stream3) ->
    DwarfStream = Backend:stream(Stream3),
    jit_dwarf:stream(DwarfStream).
-else.
compile_stream_setup(CodeChunk) ->
    compile_stream_setup_for_backend(jit_x86_64, CodeChunk).

compile_stream_setup_for_backend(Backend, CodeChunk) ->
    Arch = backend_to_arch(Backend),
    Stream0 = jit_stream_binary:new(0),
    <<16:32, 0:32, _OpcodeMax:32, LabelsCount:32, _FunctionsCount:32, _Opcodes/binary>> = CodeChunk,
    Stream1 = jit_stream_binary:append(
        Stream0, jit:beam_chunk_header(LabelsCount, Arch, ?JIT_VARIANT_PIC)
    ),
    Stream2 = Backend:new(?JIT_VARIANT_PIC, jit_stream_binary, Stream1),
    {LabelsCount, Stream2}.

compile_stream_finalize(Stream3) ->
    compile_stream_finalize_for_backend(jit_x86_64, Stream3).

compile_stream_finalize_for_backend(Backend, Stream3) ->
    Backend:stream(Stream3).
-endif.

compile_minimal_x86_64_test() ->
    {LabelsCount, Stream2} = compile_stream_setup(?CODE_CHUNK_0),
    {_LabelsCount, Stream3} = jit:compile(
        ?CODE_CHUNK_0,
        fun(_) -> undefined end,
        fun(_) -> undefined end,
        fun(_) -> any end,
        fun(_) -> undefined end,
        fun(_) -> false end,
        fun(_) -> undefined end,
        jit_x86_64,
        Stream2
    ),
    Stream4 = compile_stream_finalize(Stream3),
    <<16:32, LabelsCount:32, ?JIT_FORMAT_VERSION:16, 1:16, ?JIT_ARCH_X86_64:16, ?JIT_VARIANT_PIC:16,
        0:32, Code/binary>> = Stream4,
    {JumpTable, _} = split_binary(Code, (LabelsCount + 1) * 5),
    ok = check_x86_64_jt(JumpTable),
    <<16#E9, LabelsLinesTable0:32/little, _/binary>> = JumpTable,
    {_, LabelsLinesCode0} = split_binary(Code, LabelsLinesTable0 + 5),
    {LabelsLinesCode, LabelsLinesTable} = split_binary(LabelsLinesCode0, 8),
    % 48 8d 05 01 00 00 00 	lea    0x1(%rip),%rax
    % c3                   	retq
    <<16#48, 16#8D, 16#05, 1:32/little, 16#C3>> = LabelsLinesCode,
    {ok, LinesTable} = check_labels_table(LabelsCount, LabelsLinesTable),
    ok = check_lines_table(LinesTable),
    ok.

check_x86_64_jt(<<>>) -> ok;
check_x86_64_jt(<<16#e9, _Offset:32/little, Tail/binary>>) -> check_x86_64_jt(Tail);
check_x86_64_jt(Bin) -> {unexpected, Bin}.

check_labels_table(LabelsCount, <<LabelsCount:16, Labels:(LabelsCount * 6)/binary, Rest/binary>>) ->
    ok = check_labels_table0(1, Labels),
    {ok, Rest}.

check_labels_table0(_, <<>>) -> ok;
check_labels_table0(N, <<N:16, _Offset:32, Rest/binary>>) -> check_labels_table0(N + 1, Rest).

check_lines_table(<<LinesCount:16, _Lines:(LinesCount * 6)/binary>>) -> ok.

backend_to_arch(jit_x86_64) -> ?JIT_ARCH_X86_64;
backend_to_arch(jit_aarch64) -> ?JIT_ARCH_AARCH64;
backend_to_arch(jit_armv6m) -> ?JIT_ARCH_ARMV6M;
backend_to_arch(jit_riscv32) -> ?JIT_ARCH_RISCV32;
backend_to_arch(jit_riscv64) -> ?JIT_ARCH_RISCV64;
backend_to_arch(jit_arm32) -> ?JIT_ARCH_ARM32;
backend_to_arch(jit_xtensa) -> ?JIT_ARCH_XTENSA.

compile_stream_for_backend(Backend, CodeChunk, AtomChunk, TypeChunk) ->
    compile_stream_for_backend(Backend, CodeChunk, AtomChunk, TypeChunk, fun(_) ->
        {test, test, 2}
    end).

compile_stream_for_backend(Backend, CodeChunk, AtomChunk, TypeChunk, ImportResolver) ->
    {LabelsCount, Stream2} = compile_stream_setup_for_backend(Backend, CodeChunk),

    AtomResolver = jit_precompile:atom_resolver(AtomChunk),
    LiteralResolver = fun(_) -> test_literal end,
    TypeResolver = jit_precompile:type_resolver(TypeChunk),
    DebugResolver = fun(_) -> false end,

    RecordResolver = fun(_) -> undefined end,

    % Compile with typed register support
    {LabelsCount, Stream3} = jit:compile(
        CodeChunk,
        AtomResolver,
        LiteralResolver,
        TypeResolver,
        ImportResolver,
        DebugResolver,
        RecordResolver,
        Backend,
        Stream2
    ),
    compile_stream_finalize_for_backend(Backend, Stream3).

term_to_int_verify_is_match_state_typed_optimization_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?CODE_CHUNK_1, ?ATU8_CHUNK_1, ?TYPE_CHUNK_1
    ),

    % The size is typed as an unbounded integer (possibly a bignum), so
    % term_to_int does NOT blindly untag x[1]; that unsafe optimized form,
    % emitted only for a small-integer range, would be:
    % 15c:	4c 8b 5f 38          	mov    0x38(%rdi),%r11
    % 160:	49 c1 fb 04          	sar    $0x4,%r11

    % Instead it keeps the immediate-tag check and untags with an arithmetic
    % shift (sar), so a negative size stays negative:
    % 15c:	4c 8b 5f 38          	mov    0x38(%rdi),%r11
    % 160:	4d 89 da             	mov    %r11,%r10
    % 163:	41 80 e2 0f          	and    $0xf,%r10b
    % 167:	41 80 fa 0f          	cmp    $0xf,%r10b
    % 16b:	74 05                	je     0x172
    % 16d:	e9 ab 00 00 00       	jmpq   0x21d
    % 172:	49 c1 fb 04          	sar    $0x4,%r11
    ?assertMatch(
        {_, _},
        binary:match(
            CompiledCode,
            <<16#4c, 16#8b, 16#5f, 16#38, 16#4d, 16#89, 16#da, 16#41, 16#80, 16#e2, 16#0f, 16#41,
                16#80, 16#fa, 16#0f, 16#74, 16#05>>
        )
    ),
    % the untag is an arithmetic shift (sar), not a logical one (shr)
    ?assertMatch({_, _}, binary:match(CompiledCode, <<16#49, 16#c1, 16#fb, 16#04>>)),
    ?assertEqual(nomatch, binary:match(CompiledCode, <<16#49, 16#c1, 16#eb, 16#04>>)),

    % Check call to bs_start_match3 is followed by a skip of verify_is_boxed
    % The register value cache eliminates the redundant load after the store,
    % since %rax already holds the value.
    %   48 8b 77 30          	mov    0x30(%rdi),%rsi
    %   31 d2                	xor    %edx,%edx
    %   ff d0                	callq  *%rax
    %   5a                   	pop    %rdx
    %   5e                   	pop    %rsi
    %   5f                   	pop    %rdi
    %   48 89 47 40          	mov    %rax,0x40(%rdi)
    %   48 83 e0 fc          	and    $0xfffffffffffffffc,%rax

    % As opposed to (without typed optimization, verify_is_boxed would be emitted):
    %   48 8b 77 30          	mov    0x30(%rdi),%rsi
    %   31 d2                	xor    %edx,%edx
    %   ff d0                	callq  *%rax
    %   5a                   	pop    %rdx
    %   5e                   	pop    %rsi
    %   5f                   	pop    %rdi
    %   48 89 47 40          	mov    %rax,0x40(%rdi)
    %   49 89 c3             	mov    %rax,%r11
    %   41 80 e3 03          	and    $0x3,%r11b
    %   41 80 fb 02          	cmp    $0x2,%r11b
    %   74 0f                	je     <skip>
    %   48 8b 02             	mov    (%rdx),%rax
    %   ba xx xx 00 00       	mov    $0x...,%edx
    %   b9 xx xx 00 00       	mov    $0x...,%ecx
    %   ff e0                	jmpq   *%rax
    %   48 83 e0 fc          	and    $0xfffffffffffffffc,%rax
    ?assertMatch(
        {_, 19},
        binary:match(
            CompiledCode,
            <<16#48, 16#8b, 16#77, 16#30, 16#31, 16#d2, 16#ff, 16#d0, 16#5a, 16#5e, 16#5f, 16#48,
                16#89, 16#47, 16#40, 16#48, 16#83, 16#e0, 16#fc>>
        )
    ),

    ok.

verify_is_function_typed_optimization_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?CODE_CHUNK_2, ?ATU8_CHUNK_2, ?TYPE_CHUNK_2
    ),

    % Check that call to allocate is directly followed by the building the cp
    % for call
    % b6:	48 8b 42 10          	mov    0x10(%rdx),%rax
    % ba:	ff e0                	jmpq   *%rax
    % bc:	48 8b 47 38          	mov    0x38(%rdi),%rax
    % c0:	4c 8b 1e             	mov    (%rsi),%r11
    % c3:	45 8b 1b             	mov    (%r11),%r11d
    % c6:	49 c1 e3 18          	shl    $0x18,%r11
    % ...

    % As opposed to:
    % b6:	48 8b 42 10          	mov    0x10(%rdx),%rax
    % ba:	ff e0                	jmpq   *%rax
    % bc:	48 8b 47 38          	mov    0x38(%rdi),%rax
    % c0:	49 89 c3             	mov    %rax,%r11
    % c3:	4d 89 da             	mov    %r11,%r10
    % c6:	41 80 e2 03          	and    $0x3,%r10b
    % ca:	41 80 fa 02          	cmp    $0x2,%r10b
    % ce:	74 1a                	je     0xea
    % d0:	48 8b 82 98 00 00 00 	mov    0x98(%rdx),%rax
    % d7:	48 c7 c2 d7 00 00 00 	mov    $0xd7,%rdx
    % de:	48 c7 c1 8b 01 00 00 	mov    $0x18b,%rcx
    % e5:	4d 89 d8             	mov    %r11,%r8
    % e8:	ff e0                	jmpq   *%rax
    % ea:	49 83 e3 fc          	and    $0xfffffffffffffffc,%r11
    % ee:	4d 8b 1b             	mov    (%r11),%r11
    % f1:	4d 89 da             	mov    %r11,%r10
    % f4:	41 80 e2 3f          	and    $0x3f,%r10b
    % f8:	41 80 fa 14          	cmp    $0x14,%r10b
    % fc:	74 1a                	je     0x118
    % fe:	48 8b 82 98 00 00 00 	mov    0x98(%rdx),%rax
    % 105:	48 c7 c2 05 01 00 00 	mov    $0x105,%rdx
    % 10c:	48 c7 c1 8b 01 00 00 	mov    $0x18b,%rcx
    % 113:	4d 89 d8             	mov    %r11,%r8
    % 116:	ff e0                	jmpq   *%rax
    % 118:	4c 8b 1e             	mov    (%rsi),%r11
    % 11b:	45 8b 1b             	mov    (%r11),%r11d
    % 11e:	49 c1 e3 18          	shl    $0x18,%r11
    % ...

    ?assertMatch(
        {_, 20},
        binary:match(
            CompiledCode,
            <<16#48, 16#8b, 16#42, 16#10, 16#ff, 16#e0, 16#48, 16#8b, 16#47, 16#38, 16#4c, 16#8b,
                16#1e, 16#45, 16#8b, 16#1b, 16#49, 16#c1, 16#e3, 16#18>>
        )
    ),
    ok.

tail_call_cache_armv6m_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_armv6m, ?CODE_CHUNK_3, ?ATU8_CHUNK_3, ?TYPE_CHUNK_3
    ),

    % PRIM_RETURN (primitive index 1) tail call pattern on armv6m:
    %   ldr  r7, [r2, #4]   ; load PRIM_RETURN function pointer
    %   ldr  r6, [sp, #20]  ; load saved LR
    %   str  r7, [sp, #20]  ; store function ptr as return address
    %   mov  lr, r6         ; restore LR
    %   pop  {r1,r4,r5,r6,r7,pc}  ; tail call via popped PC
    ReturnPattern =
        <<16#6857:16/little, 16#9e05:16/little, 16#9705:16/little, 16#46b6:16/little,
            16#bdf2:16/little>>,

    % The PRIM_RETURN pattern must appear exactly once in the compiled code.
    % The module has multiple OP_RETURN opcodes, so if caching works,
    % subsequent returns jump back to the first instance instead of
    % duplicating the tail call sequence.
    {Pos, Len} = binary:match(CompiledCode, ReturnPattern),
    % Verify there is no second occurrence after the first one
    ?assertEqual(
        nomatch,
        binary:match(CompiledCode, ReturnPattern, [
            {scope, {Pos + Len, byte_size(CompiledCode) - Pos - Len}}
        ])
    ),
    ok.

small_integer_bounds_test_() ->
    [
        ?_assertEqual({-(1 bsl 59), (1 bsl 59) - 1}, jit:small_integer_bounds(jit_x86_64)),
        ?_assertEqual({-(1 bsl 27), (1 bsl 27) - 1}, jit:small_integer_bounds(jit_armv6m))
    ].

%% BEAM types format version 3 (OTP < 29). Bound/unit flags live at bits
%% 12/13/14; type bits are 0..11.
type_resolver_v3_test_() ->
    IntLowerBoundEntry = <<((1 bsl 5) bor (1 bsl 12)):16, 2:64/signed>>,
    Chunk = <<3:32, 1:32, IntLowerBoundEntry/binary>>,
    R = jit_precompile:type_resolver(Chunk),
    [?_assertEqual({t_integer, {2, '+inf'}}, R(0))].

%% BEAM types format version 4 (OTP >= 29). v4 inserts BEAM_TYPE_RECORD at bit
%% 12, pushing the bound/unit flags up to bits 13/14/15; type bits are 0..12.
%% Mirrors src/libAtomVM/module.c which already handles both versions.
type_resolver_v4_test_() ->
    %% t_integer with lower bound 2, no upper bound.
    IntLowerBound = <<((1 bsl 5) bor (1 bsl 13)):16, 2:64/signed>>,
    %% t_integer with both bounds {2, 100}.
    IntBothBounds = <<((1 bsl 5) bor (1 bsl 13) bor (1 bsl 14)):16, 2:64/signed, 100:64/signed>>,
    %% t_bitstring with unit (HAS_UNIT at bit 15), unit byte stores unit-1.
    BitstringUnit = <<((1 bsl 1) bor (1 bsl 15)):16, 0:8>>,
    %% Plain atom, no extra bytes.
    AtomEntry = <<(1 bsl 0):16>>,
    Chunk =
        <<4:32, 4:32, IntLowerBound/binary, IntBothBounds/binary, BitstringUnit/binary,
            AtomEntry/binary>>,
    R = jit_precompile:type_resolver(Chunk),
    [
        ?_assertEqual({t_integer, {2, '+inf'}}, R(0)),
        ?_assertEqual({t_integer, {2, 100}}, R(1)),
        ?_assertEqual({t_bs_matchable, 1}, R(2)),
        ?_assertEqual(t_atom, R(3))
    ].

is_small_integer_range_test_() ->
    [
        % Both ranges within 32-bit small integer bounds
        ?_assert(jit:is_small_integer_range({0, 100}, {-50, 50}, jit_armv6m)),
        % Both ranges within 64-bit small integer bounds
        ?_assert(jit:is_small_integer_range({0, 100}, {-50, 50}, jit_x86_64)),
        % At the exact boundary for 32-bit
        ?_assert(
            jit:is_small_integer_range(
                {-(1 bsl 27), (1 bsl 27) - 1}, {0, 0}, jit_armv6m
            )
        ),
        % Exceeding boundary for 32-bit
        ?_assertNot(
            jit:is_small_integer_range(
                {-(1 bsl 27) - 1, 0}, {0, 0}, jit_armv6m
            )
        ),
        ?_assertNot(
            jit:is_small_integer_range(
                {0, (1 bsl 27)}, {0, 0}, jit_armv6m
            )
        ),
        % Second range exceeding boundary
        ?_assertNot(
            jit:is_small_integer_range(
                {0, 0}, {0, (1 bsl 27)}, jit_armv6m
            )
        ),
        % Unbounded range (atom bounds like '-inf'/'+inf')
        ?_assertNot(jit:is_small_integer_range({'-inf', 100}, {0, 50}, jit_x86_64)),
        ?_assertNot(jit:is_small_integer_range({0, '+inf'}, {0, 50}, jit_x86_64)),
        % At the exact boundary for 64-bit
        ?_assert(
            jit:is_small_integer_range(
                {-(1 bsl 59), (1 bsl 59) - 1}, {0, 0}, jit_x86_64
            )
        ),
        ?_assertNot(
            jit:is_small_integer_range(
                {-(1 bsl 59) - 1, 0}, {0, 0}, jit_x86_64
            )
        )
    ].

% Code chunk for byte_size inline test.
% Equivalent to: f(X) when is_binary(X) -> byte_size(X).
%
% Bytecodes:
%   label 1
%   line 0
%   func_info atom_1, atom_2, 1
%   label 2
%   is_binary label_1, x[0]
%   gc_bif1 label_0, 1, 0, typed_x[0]:t_bitstring(8), x[0]
%   return
%   int_call_end
-define(CODE_CHUNK_4,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 182, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 153, 0, 2, 18, 34, 16,
        1, 32, 53, 21, 3, 124, 5, 16, 0, 16#57, 3, 0, 3, 19, 3>>
).
-define(ATU8_CHUNK_4,
    <<255, 255, 255, 254, 224, 116, 101, 115, 116, 95, 98, 121, 116, 101, 95, 115, 105, 122, 101,
        16, 102>>
).
% Type chunk for byte_size inline test.
% Version 3, 1 entry: t_bitstring with unit=8
-define(TYPE_CHUNK_4,
    <<0, 0, 0, 3, 0, 0, 0, 1, 16#40, 16#02, 7>>
).

byte_size_inline_binary_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_CHUNK_4,
        ?ATU8_CHUNK_4,
        ?TYPE_CHUNK_4,
        fun(_) -> {erlang, byte_size, 1} end
    ),

    % When is_binary guard precedes gc_bif1 byte_size, the JIT inlines
    % the operation. The inline code:
    %   1. Strips the primary tag (and $0xfc)
    %   2. Reads boxed_value[1] (the byte size)
    %   3. Encodes as tagged integer (shl $4, or $0xf)
    %
    % The shl $4 + or $0xf pattern is distinctive to the inline path.
    % In the non-inlined path, a function pointer call would appear instead.
    %
    % Inline sequence on rax:
    %   48 83 e0 fc    and    $0xfffffffffffffffc,%rax
    %   48 8b 40 08    mov    0x8(%rax),%rax
    %   48 c1 e0 04    shl    $0x4,%rax
    %   48 83 c8 0f    or     $0xf,%rax
    ?assertMatch(
        {_, 16},
        binary:match(
            CompiledCode,
            <<16#48, 16#83, 16#e0, 16#fc, 16#48, 16#8b, 16#40, 16#08, 16#48, 16#c1, 16#e0, 16#04,
                16#48, 16#83, 16#c8, 16#0f>>
        )
    ),
    ok.

%%-----------------------------------------------------------------------------
%% Tuple fusion tests
%%
%% Test that is_tuple + test_arity + get_tuple_element sequences are fused
%% into a single operation that loads the register, strips the tag, and loads
%% the header only once.
%%
%% The distinctive fused pattern on x86_64 is:
%%   48 83 e0 fc    and  $-4,%rax           (strip tag)
%%   4c 8b 18       mov  (%rax),%r11        (header into separate register)
%%
%% In the unfused code, move_array_element loads the header into the SAME
%% register as the pointer:
%%   48 83 e0 fc    and  $-4,%rax
%%   48 8b 00       mov  (%rax),%rax        (header overwrites pointer)
%%-----------------------------------------------------------------------------

% is_tuple + test_arity + single get_tuple_element
% f({A, _B}) -> A.
-define(FUSE_CODE_1,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B1, 16#00,
        16#00, 16#00, 16#03, 16#00, 16#00, 16#00, 16#01, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#39, 16#15, 16#03, 16#3A, 16#15, 16#03, 16#20, 16#42, 16#03, 16#00, 16#03,
        16#13, 16#03>>
).
-define(FUSE_ATU8_1,
    <<16#FF, 16#FF, 16#FF, 16#FE, 16#A0, 16#74, 16#65, 16#73, 16#74, 16#5F, 16#66, 16#75, 16#73,
        16#65, 16#31, 16#10, 16#66>>
).

% is_tuple + test_arity + multiple get_tuple_elements
% f({A, B, C}) -> {C, B, A}. (just the destructuring part)
-define(FUSE_CODE_2,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B1, 16#00,
        16#00, 16#00, 16#03, 16#00, 16#00, 16#00, 16#01, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#39, 16#15, 16#03, 16#3A, 16#15, 16#03, 16#30, 16#42, 16#03, 16#00, 16#13,
        16#42, 16#03, 16#10, 16#23, 16#42, 16#03, 16#20, 16#03, 16#13, 16#03>>
).
-define(FUSE_ATU8_2,
    <<16#FF, 16#FF, 16#FF, 16#FE, 16#A0, 16#74, 16#65, 16#73, 16#74, 16#5F, 16#66, 16#75, 16#73,
        16#65, 16#32, 16#10, 16#66>>
).

% is_tuple + test_arity only (no get_tuple_element)
-define(FUSE_CODE_3,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B1, 16#00,
        16#00, 16#00, 16#03, 16#00, 16#00, 16#00, 16#01, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#39, 16#15, 16#03, 16#3A, 16#15, 16#03, 16#20, 16#13, 16#03>>
).
-define(FUSE_ATU8_3,
    <<16#FF, 16#FF, 16#FF, 16#FE, 16#A0, 16#74, 16#65, 16#73, 16#74, 16#5F, 16#66, 16#75, 16#73,
        16#65, 16#33, 16#10, 16#66>>
).

% is_tuple + test_arity with different fail labels + get_tuple_element
-define(FUSE_CODE_4,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B1, 16#00,
        16#00, 16#00, 16#04, 16#00, 16#00, 16#00, 16#01, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#39, 16#15, 16#03, 16#3A, 16#35, 16#03, 16#20, 16#42, 16#03, 16#00, 16#03,
        16#13, 16#01, 16#30, 16#40, 16#32, 16#03, 16#13, 16#03>>
).
-define(FUSE_ATU8_4,
    <<16#FF, 16#FF, 16#FF, 16#FD, 16#A0, 16#74, 16#65, 16#73, 16#74, 16#5F, 16#66, 16#75, 16#73,
        16#65, 16#34, 16#10, 16#66, 16#50, 16#66, 16#61, 16#6C, 16#73, 16#65>>
).

% is_tuple alone (no test_arity follows) - should NOT fuse
-define(FUSE_CODE_5,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B1, 16#00,
        16#00, 16#00, 16#03, 16#00, 16#00, 16#00, 16#01, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#39, 16#15, 16#03, 16#13, 16#03>>
).
-define(FUSE_ATU8_5,
    <<16#FF, 16#FF, 16#FF, 16#FE, 16#A0, 16#74, 16#65, 16#73, 16#74, 16#5F, 16#66, 16#75, 16#73,
        16#65, 16#35, 16#10, 16#66>>
).

%% Code that is compiled at run time, with a stream that changes in place, has to be
%% the same as the one that is compiled before. Decoding an extended register, like
%% x17 here, emits code: the compiler must not do it for the instructions that it
%% looks at but does not fuse.
extended_register_not_fused_in_place_test_() ->
    IsTuple = <<57, 16#15, 16#53>>,
    IsTupleX17 = <<57, 16#15, 16#0B, 17>>,
    TestArity = <<58, 16#15, 16#53, 16#20>>,
    TestArityX17 = <<58, 16#15, 16#0B, 17, 16#20>>,
    GetElementX17 = <<66, 16#0B, 17, 16#10, 16#03>>,
    GetElementX17X17 = <<66, 16#0B, 17, 16#10, 16#0B, 17>>,
    GetElementX3X17 = <<66, 16#33, 16#10, 16#0B, 17>>,
    Bodies = [
        <<IsTuple/binary, TestArityX17/binary>>,
        <<IsTuple/binary, TestArity/binary, GetElementX17/binary>>,
        <<IsTuple/binary, TestArity/binary, GetElementX3X17/binary>>,
        % Here x17 is not the same tuple after the first get_tuple_element
        <<IsTupleX17/binary, TestArityX17/binary, GetElementX17X17/binary, GetElementX17/binary>>
    ],
    [
        {atom_to_list(Backend), fun() ->
            % label 1, the instructions, return, int_call_end
            Opcodes = <<1, 16#10, Body/binary, 19, 3>>,
            CodeChunk = <<16:32, 0:32, 182:32, 2:32, 1:32, Opcodes/binary>>,
            Code = compile_with_stream(jit_stream_binary, Backend, CodeChunk),
            Stream = compile_with_stream(jit_stream_inplace_mock, Backend, CodeChunk),
            ?assertEqual(Code, jit_stream_inplace_mock:to_binary(Stream))
        end}
     || Backend <- in_place_backends(),
        Body <- Bodies
    ].

%% The address of an extended register is in a native register until the element of
%% the tuple is written there: these are too many for all to be computed first.
many_extended_registers_test_() ->
    IsTuple = <<57, 16#15, 16#53>>,
    TestArity = <<58, 16#15, 16#53, 16#D0>>,
    TestArityOtherLabel = <<58, 16#25, 16#53, 16#D0>>,
    GetElements = <<
        <<66, 16#53, (Element bsl 4), 16#0B, (15 + Element)>>
     || Element <- lists:seq(1, 12)
    >>,
    [
        {atom_to_list(Backend), fun() ->
            % label 1, label 2, the instructions, return, int_call_end
            Opcodes =
                <<1, 16#10, 1, 16#20, IsTuple/binary, Test/binary, GetElements/binary, 19, 3>>,
            CodeChunk = <<16:32, 0:32, 182:32, 3:32, 1:32, Opcodes/binary>>,
            Code = compile_with_stream(jit_stream_binary, Backend, CodeChunk),
            Stream = compile_with_stream(jit_stream_inplace_mock, Backend, CodeChunk),
            ?assertEqual(Code, jit_stream_inplace_mock:to_binary(Stream))
        end}
     || Backend <- in_place_backends(),
        Test <- [TestArity, TestArityOtherLabel]
    ].

%% The record is known not to have the field that is read to x17
unknown_record_field_in_place_test_() ->
    IsRecord = <<187, 16#15, 16#03, 16#12, 16#22>>,
    GetField = <<191, 16#05, 16#03, 16#22, 16#42, 16#0B, 17>>,
    % label 1, the instructions, return, int_call_end
    Opcodes = <<1, 16#10, IsRecord/binary, GetField/binary, 19, 3>>,
    CodeChunk = <<16:32, 0:32, 191:32, 2:32, 1:32, Opcodes/binary>>,
    AtomResolver = fun(Index) -> element(Index, {test, pair, a, unknown}) end,
    RecordResolver = fun(pair) -> #{fields => [a], is_exported => false} end,
    [
        {atom_to_list(Backend), fun() ->
            [Code, Stream] = [
                compile_with_stream(
                    StreamModule, Backend, CodeChunk, AtomResolver, RecordResolver
                )
             || StreamModule <- [jit_stream_binary, jit_stream_inplace_mock]
            ],
            ?assertEqual(Code, jit_stream_inplace_mock:to_binary(Stream))
        end}
     || Backend <- in_place_backends()
    ].

compile_with_stream(StreamModule, Backend, CodeChunk) ->
    Undefined = fun(_) -> undefined end,
    compile_with_stream(StreamModule, Backend, CodeChunk, Undefined, Undefined).

compile_with_stream(StreamModule, Backend, CodeChunk, AtomResolver, RecordResolver) ->
    {ProxyModule, Stream0} = new_stream(StreamModule, Backend),
    State0 = Backend:new(?JIT_VARIANT_PIC, ProxyModule, Stream0),
    {_LabelsCount, State1} = jit:compile(
        CodeChunk,
        AtomResolver,
        fun(_) -> undefined end,
        fun(_) -> any end,
        fun(_) -> undefined end,
        fun(_) -> false end,
        RecordResolver,
        Backend,
        State0
    ),
    proxied_stream(Backend:stream(State1)).

-ifdef(JIT_DWARF).
%% The wasm32 backend has no debug information
in_place_backends() ->
    [jit_aarch64, jit_arm32, jit_armv6m, jit_riscv32, jit_riscv64, jit_x86_64, jit_xtensa].

new_stream(StreamModule, Backend) ->
    {jit_dwarf, jit_dwarf:new(Backend, test_module, StreamModule, 0)}.

proxied_stream(Stream) -> jit_dwarf:stream(Stream).
-else.
in_place_backends() ->
    [
        jit_aarch64,
        jit_arm32,
        jit_armv6m,
        jit_riscv32,
        jit_riscv64,
        jit_wasm32,
        jit_x86_64,
        jit_xtensa
    ].

new_stream(StreamModule, _Backend) ->
    {StreamModule, StreamModule:new(0)}.

proxied_stream(Stream) -> Stream.
-endif.

%% The same with code that runs. This module is compiled at run time when AtomVM
%% runs these tests with just in time compilation. T5, that is in x5, is already in
%% a native register for the second test, and T17, that is in x17, is read after it.
extended_register_not_fused_run_test_() ->
    A = ?MODULE:opaque({a, 5}),
    B = ?MODULE:opaque({b, 42}),
    C = ?MODULE:opaque({c, 42, extra}),
    [
        ?_assertEqual(
            42, element_of_x17(0, 1, 2, 3, 4, A, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, B)
        ),
        ?_assertEqual(
            42, arity_of_x17(0, 1, 2, 3, 4, A, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, B)
        ),
        ?_assertEqual(
            {other, C}, arity_of_x17(0, 1, 2, 3, 4, A, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, C)
        )
    ].

opaque(X) -> X.

%% Each element goes to the x register of its number, as the tuple stays in x0
many_extended_registers_run_test() ->
    Tuple = list_to_tuple(lists:seq(1, 35)),
    ?assertEqual(Tuple, elements_to_x35(?MODULE:opaque(Tuple))).

%% erlfmt-ignore
elements_to_x35({
    X1, X2, X3, X4, X5, X6, X7,
    X8, X9, X10, X11, X12, X13, X14,
    X15, X16, X17, X18, X19, X20, X21,
    X22, X23, X24, X25, X26, X27, X28,
    X29, X30, X31, X32, X33, X34, X35
} = Tuple) ->
    all_x35(
        Tuple,
        X1, X2, X3, X4, X5, X6, X7,
        X8, X9, X10, X11, X12, X13, X14,
        X15, X16, X17, X18, X19, X20, X21,
        X22, X23, X24, X25, X26, X27, X28,
        X29, X30, X31, X32, X33, X34, X35
    ).

%% erlfmt-ignore
all_x35(
    Tuple,
    1, 2, 3, 4, 5, 6, 7,
    8, 9, 10, 11, 12, 13, 14,
    15, 16, 17, 18, 19, 20, 21,
    22, 23, 24, 25, 26, 27, 28,
    29, 30, 31, 32, 33, 34, 35
) ->
    Tuple.

%% is_tuple and test_arity of x5, then get_tuple_element from x17
element_of_x17(_, _, _, _, _, T5, _, _, _, _, _, _, _, _, _, _, _, {_, Y}) when T5 =/= 0 ->
    case T5 of
        {_, _} -> Y;
        _ -> {other, T5}
    end.

%% is_tuple of x5, then test_arity of x17
arity_of_x17(_, _, _, _, _, T5, _, _, _, _, _, _, _, _, _, _, _, T17) when
    is_tuple(T17), T5 =/= 0, is_tuple(T5)
->
    case T17 of
        {_, Y} -> Y;
        _ -> {other, T17}
    end.

fuse_tuple_single_get_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_CODE_1, ?FUSE_ATU8_1, <<>>
    ),
    % Fused: strip tag + load header into separate register
    %   48 83 e0 fc    and  $-4,%rax
    %   4c 8b 18       mov  (%rax),%r11
    ?assertMatch(
        {_, _},
        binary:match(CompiledCode, <<16#48, 16#83, 16#e0, 16#fc, 16#4c, 16#8b, 16#18>>)
    ),
    % Fused: element 0 loaded using kept untagged pointer
    %   4c 8b 58 08    mov  0x8(%rax),%r11
    ?assertMatch(
        {_, _},
        binary:match(CompiledCode, <<16#4c, 16#8b, 16#58, 16#08>>)
    ),
    ok.

fuse_tuple_multi_get_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_CODE_2, ?FUSE_ATU8_2, <<>>
    ),
    % Fused: strip + header into separate register
    ?assertMatch(
        {_, _},
        binary:match(CompiledCode, <<16#48, 16#83, 16#e0, 16#fc, 16#4c, 16#8b, 16#18>>)
    ),
    % All three elements loaded from the same untagged pointer:
    %   4c 8b 58 08    mov  0x8(%rax),%r11     (element 0 -> x[1])
    %   4c 89 5f 38    mov  %r11,0x38(%rdi)
    %   4c 8b 58 10    mov  0x10(%rax),%r11    (element 1 -> x[2])
    %   4c 89 5f 40    mov  %r11,0x40(%rdi)
    %   4c 8b 58 18    mov  0x18(%rax),%r11    (element 2 -> x[0])
    ?assertMatch(
        {_, _},
        binary:match(
            CompiledCode,
            <<16#4c, 16#8b, 16#58, 16#08, 16#4c, 16#89, 16#5f, 16#38, 16#4c, 16#8b, 16#58, 16#10,
                16#4c, 16#89, 16#5f, 16#40, 16#4c, 16#8b, 16#58, 16#18>>
        )
    ),
    ok.

fuse_tuple_arity_only_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_CODE_3, ?FUSE_ATU8_3, <<>>
    ),
    % Fused: strip + header into separate register (even without get_tuple_element)
    ?assertMatch(
        {_, _},
        binary:match(CompiledCode, <<16#48, 16#83, 16#e0, 16#fc, 16#4c, 16#8b, 16#18>>)
    ),
    ok.

fuse_tuple_diff_labels_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_CODE_4, ?FUSE_ATU8_4, <<>>
    ),
    % Fused: strip + header into separate register
    ?assertMatch(
        {_, _},
        binary:match(CompiledCode, <<16#48, 16#83, 16#e0, 16#fc, 16#4c, 16#8b, 16#18>>)
    ),
    ok.

no_fuse_tuple_alone_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_CODE_5, ?FUSE_ATU8_5, <<>>
    ),
    % Unfused: header loaded into SAME register (rax) since no need to keep ptr
    %   48 83 e0 fc    and  $-4,%rax
    %   48 8b 00       mov  (%rax),%rax
    ?assertMatch(
        {_, _},
        binary:match(CompiledCode, <<16#48, 16#83, 16#e0, 16#fc, 16#48, 16#8b, 16#00>>)
    ),
    % The fused pattern should NOT appear
    ?assertEqual(
        nomatch,
        binary:match(CompiledCode, <<16#48, 16#83, 16#e0, 16#fc, 16#4c, 16#8b, 16#18>>)
    ),
    ok.

fuse_tuple_armv6m_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_armv6m, ?FUSE_CODE_1, ?FUSE_ATU8_1, <<>>
    ),
    % Fused: header loaded into r6 while r7 keeps the untagged pointer
    %   43b7    bics  r7, r6       (strip tag, r7 = untagged ptr)
    %   683e    ldr   r6, [r7, #0] (header into r6)
    ?assertMatch(
        {_, _},
        binary:match(CompiledCode, <<16#b7, 16#43, 16#3e, 16#68>>)
    ),
    % Element loaded using kept r7
    %   687e    ldr   r6, [r7, #4]
    ?assertMatch(
        {_, _},
        binary:match(CompiledCode, <<16#7e, 16#68>>)
    ),
    ok.

%% Every backend must be able to emit an unsigned comparison. This is the
%% condition bs_create_bin uses to detect that a bit size accumulation wrapped,
%% and a backend that cannot encode it fails at code generation time, not at
%% compile time: jit_tests has no bs_create_bin coverage, so nothing else here
%% would catch it.
if_block_unsigned_less_than_test_() ->
    Backends = [
        jit_aarch64,
        jit_x86_64,
        jit_riscv32,
        jit_riscv64,
        jit_arm32,
        jit_armv6m,
        jit_xtensa,
        jit_wasm32
    ],
    [
        {atom_to_list(Backend), fun() ->
            State0 = Backend:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, RegA} = Backend:move_to_native_register(State0, {x_reg, 0}),
            {State2, RegB} = Backend:move_to_native_register(State1, {x_reg, 1}),
            %% Emitting is the assertion: a backend that cannot encode this
            %% condition raises function_clause here rather than returning.
            State3 = Backend:if_block(State2, {'(unsigned)', RegA, '<', RegB}, fun(BSt0) ->
                Backend:move_to_vm_register(BSt0, 0, {x_reg, 2})
            end),
            ?assert(is_tuple(State3))
        end}
     || Backend <- Backends
    ].

%% update_record_id with the id in a literal: x18 = x18#Id{f = x19}
update_record_extended_registers_test_() ->
    AtomChunk = <<-3:32/signed, 16#40, "test", 16#10, "f", 16#50, "reuse">>,
    Id = <<16#47, 0>>,
    X18 = <<16#0B, 18>>,
    X19 = <<16#0B, 19>>,
    Update =
        <<193, 16#05, 16#32, Id/binary, X18/binary, X18/binary, 16#08, 20, 16#17, 16#20, 16#22,
            X19/binary>>,
    % label 1, update_record_id, return, int_call_end
    Opcodes = <<1, 16#10, Update/binary, 19, 3>>,
    CodeChunk = <<16:32, 0:32, 193:32, 2:32, 1:32, Opcodes/binary>>,
    [
        {atom_to_list(Backend), fun() ->
            ?assert(is_binary(compile_stream_for_backend(Backend, CodeChunk, AtomChunk, <<>>)))
        end}
     || Backend <- [jit_aarch64, jit_armv6m, jit_x86_64]
    ].

%% put_record with 40 live values: only those in ctx->x are roots
put_record_live_x86_64_test() ->
    AtomChunk = <<-2:32/signed, 16#40, "test", 16#10, "f">>,
    % label 1, put_record #Id{}, return, int_call_end
    Opcodes = <<1, 16#10, 189, 16#05, 16#47, 0, 16#02, 16#03, 16#08, 40, 16#17, 16#00, 19, 3>>,
    CodeChunk = <<16:32, 0:32, 189:32, 2:32, 1:32, Opcodes/binary>>,
    Code = compile_stream_for_backend(jit_x86_64, CodeChunk, AtomChunk, <<>>),
    % mov ecx, Live
    ?assertMatch({_, _}, binary:match(Code, <<16#B9, 16:32/little>>)),
    ?assertEqual(nomatch, binary:match(Code, <<16#B9, 40:32/little>>)).

%% The bits of a binary that are compared with a literal are read as an integer
%% that, on 32 bits, is boxed from 2^27 on. The value of a boxed integer is read from
%% memory, once it is known that the integer is boxed.
bs_match_boxed_literal_arm32_test() ->
    ?assertNot(checks_boxed_arm32(16#7FFFFFF)),
    ?assert(checks_boxed_arm32(16#8000000)),
    ?assert(checks_boxed_arm32(16#7FFFFFFF)).

%% mov Mask, #3
%% and Tag, Tag, Mask
%% cmp Tag, #2
checks_boxed_arm32(Literal) ->
    Code = compile_bs_match_literals(jit_arm32, [{31, Literal}]),
    Registers = [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11, r12, lr],
    Checks = [
        <<
            (jit_arm32_asm:mov(al, Mask, 3))/binary,
            (jit_arm32_asm:and_(al, Tag, Tag, Mask))/binary,
            (jit_arm32_asm:cmp(al, Tag, 2))/binary
        >>
     || Mask <- Registers, Tag <- Registers, Mask =/= Tag
    ],
    binary:match(Code, Checks) =/= nomatch.

%% The OTP compiler splits literals in groups of 31 bits at most: a larger one is
%% also matched as several groups, so it needs the code of all of them.
bs_match_large_literal_test_() ->
    [
        {atom_to_list(Backend), fun() ->
            Size = fun(Literals) -> byte_size(compile_bs_match_literals(Backend, Literals)) end,
            High = 16#7FFFFFF0,
            Low = 16#7FFFFFF1,
            OneGroup = Size([{31, High}]),
            SecondGroup = Size([{31, High}, {31, Low}]) - OneGroup,
            ?assert(Size([{62, (High bsl 31) bor Low}]) - OneGroup > SecondGroup div 2)
        end}
     || Backend <- [
            jit_aarch64, jit_arm32, jit_armv6m, jit_riscv32, jit_riscv64, jit_x86_64, jit_xtensa
        ]
    ].

%% Groups are compared in order, and the last one has the last bits
bs_match_64_bits_literal_test() ->
    Literal = 16#7123456789ABCDEF,
    <<High:31, Low:31, _:2>> = <<Literal:64>>,
    Code = compile_bs_match_literals(jit_x86_64, [{64, Literal}]),
    LastBitFlipped = compile_bs_match_literals(jit_x86_64, [{64, Literal bxor 1}]),
    {HighPos, 4} = binary:match(Code, <<High:32/little>>),
    {LowPos, 4} = binary:match(Code, <<Low:32/little>>),
    ?assert(HighPos < LowPos),
    ?assertEqual(byte_size(Code), byte_size(LastBitFlipped)),
    LastPos = binary:longest_common_prefix([Code, LastBitFlipped]),
    ?assert(LowPos + 4 =< LastPos),
    ?assertEqual({3, 2}, {binary:at(Code, LastPos), binary:at(LastBitFlipped, LastPos)}).

bs_match_too_large_literal_test() ->
    % mov ecx, badarg; jmp rax
    Badarg = <<16#B9, ?BADARG_ATOM:32/little, 16#FF, 16#E0>>,
    % mov r11, [rdx + primitive]
    Extract = <<16#4C, 16#8B, 16#9A, (?PRIM_BITSTRING_EXTRACT_INTEGER * 8):32/little>>,
    Valid = compile_bs_match_literals(jit_x86_64, [{64, 0}]),
    TooLarge = compile_bs_match_literals(jit_x86_64, [{65, 0}]),
    ?assertMatch({_, _}, binary:match(Valid, Extract)),
    ?assertEqual(nomatch, binary:match(Valid, Badarg)),
    ?assertEqual(nomatch, binary:match(TooLarge, Extract)),
    ?assertMatch({_, _}, binary:match(TooLarge, Badarg)).

-ifndef(JIT_DWARF).
%% The number of locals does not depend on that of the literals
bs_match_boxed_literal_wasm32_test() ->
    Locals = fun(N) ->
        % bs_match x0, {'=:=', nil, 31, 2^27}
        Match = <<182, 16#15, 3, 16#17, 16#40, 16#32, 2, 8, 31, 16#58, 16#8000000:32>>,
        Opcodes = <<1, 16, (binary:copy(Match, N))/binary, 19, 3>>,
        CodeChunk = <<16:32, 0:32, 182:32, 2:32, 1:32, Opcodes/binary>>,
        State0 = jit_wasm32:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
        {_LabelsCount, State1} = jit:compile(
            CodeChunk,
            fun(3) -> '=:=' end,
            fun(_) -> undefined end,
            fun(_) -> any end,
            fun(_) -> undefined end,
            fun(_) -> false end,
            fun(_) -> undefined end,
            jit_wasm32,
            State0
        ),
        length(jit_wasm32:available_regs(State1))
    end,
    ?assertEqual(Locals(1), Locals(12)).
-endif.

%% {bs_match,{f,1},{x,0},{commands,[{'=:=',nil,Size,Literal}, ...]}}
compile_bs_match_literals(Backend, Literals) ->
    AtomChunk = <<-3:32/signed, 16#40, "test", 16#10, "f", 16#30, "=:=">>,
    Commands = <<
        case Size of
            31 -> <<16#32, 16#02, 16#08, Size, 16#58, Literal:32>>;
            _ -> <<16#32, 16#02, 16#08, Size, 16#D8, Literal:64>>
        end
     || {Size, Literal} <- Literals
    >>,
    % label 1, bs_match, return, int_call_end
    Opcodes =
        <<1, 16#10, 182, 16#15, 16#03, 16#17, (length(Literals) bsl 6), Commands/binary, 19, 3>>,
    CodeChunk = <<16:32, 0:32, 182:32, 2:32, 1:32, Opcodes/binary>>,
    compile_stream_for_backend(Backend, CodeChunk, AtomChunk, <<>>).
