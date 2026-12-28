%
% This file is part of AtomVM.
%
% Copyright 2026 Paul Guyot <pguyot@kallisys.net>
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

-module(test_bs_create_bin_accum).

-export([start/0, create_many/18, last/18]).

start() ->
    ok = test_int_utf8(),
    ok = test_int_float(),
    ok = test_many_registers(),
    0.

test_int_utf8() ->
    %% <<42:8, 65/utf8>> = <<42, 65>>
    %% 65 = 'A', 1 byte in UTF-8
    <<42, 65>> = test_bs_create_bin_accum_asm:create_int_utf8(id(42), id(65), id(1)),
    %% <<42:16, 12450/utf8>> = <<0, 42, 227, 130, 162>>
    %% 12450 is a 3-byte UTF-8 character
    <<0, 42, 227, 130, 162>> = test_bs_create_bin_accum_asm:create_int_utf8(
        id(42), id(12450), id(2)
    ),
    ok.

test_int_float() ->
    %% <<42:8, 3.14:64/float>>
    Bin = test_bs_create_bin_accum_asm:create_int_float(id(42), id(3.14), id(64), id(1)),
    9 = byte_size(Bin),
    <<42, F:64/float>> = Bin,
    true = (F > 3.13),
    true = (F < 3.15),
    ok.

test_many_registers() ->
    {<<"ab", "x", 16:6, "abcd">>, 2} = ?MODULE:create_many(
        1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, <<"abcdef">>, 2
    ),
    ok =
        try
            ?MODULE:create_many(
                1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, <<"abc">>, 2
            ),
            fail
        catch
            error:badarg -> ok
        end,
    ok.

%% The source, the size and the destination are in x16 and x17
create_many(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, B, S) when
    is_binary(B)
->
    ?MODULE:last(
        A1,
        A2,
        A3,
        A4,
        A5,
        A6,
        A7,
        A8,
        A9,
        A10,
        A11,
        A12,
        A13,
        A14,
        A15,
        A16,
        <<B:S/binary, "x", A16:S/integer-unit:3, B:S/binary-unit:16>>,
        S
    ).

last(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, B, S) ->
    {B, S}.

id(X) -> X.
