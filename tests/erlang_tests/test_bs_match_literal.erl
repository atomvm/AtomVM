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

%% The compiler joins literal segments and matches them 31 bits at a time. On a
%% 32-bit system, some of these integers are immediate terms, up to 2^27 - 1, and
%% the others are boxed: each literal is matched with data of both kinds.
%%
%% There is a function for each literal: with several clauses, the compiler
%% matches what they have in common first, and the groups of bits are smaller.
-module(test_bs_match_literal).

-export([start/0, id/1]).

start() ->
    ok = test_31_bits(),
    ok = test_strings(),
    ok = test_signed_and_little(),
    ok = test_several_groups(),
    0.

%% The values around those where the kind of the integer changes, with each other
test_31_bits() ->
    Matches = [
        {0, fun match_0/1},
        {1, fun match_1/1},
        {16#7FFFFFE, fun match_7fffffe/1},
        {16#7FFFFFF, fun match_7ffffff/1},
        {16#8000000, fun match_8000000/1},
        {16#8000001, fun match_8000001/1},
        {16#FFFFFFF, fun match_fffffff/1},
        {16#10000000, fun match_10000000/1},
        {16#7FFFFFFF, fun match_7fffffff/1}
    ],
    [
        ok = test_31_bits(Pattern, Match, Value)
     || {Pattern, Match} <- Matches, {Value, _} <- Matches
    ],
    ok.

test_31_bits(Pattern, Match, Value) ->
    Expected = Pattern =:= Value,
    Expected = Match(?MODULE:id(<<Value:31, 1:1>>)),
    ok.

match_0(<<0:31, _/bits>>) -> true;
match_0(_) -> false.

match_1(<<1:31, _/bits>>) -> true;
match_1(_) -> false.

match_7fffffe(<<16#7FFFFFE:31, _/bits>>) -> true;
match_7fffffe(_) -> false.

match_7ffffff(<<16#7FFFFFF:31, _/bits>>) -> true;
match_7ffffff(_) -> false.

match_8000000(<<16#8000000:31, _/bits>>) -> true;
match_8000000(_) -> false.

match_8000001(<<16#8000001:31, _/bits>>) -> true;
match_8000001(_) -> false.

match_fffffff(<<16#FFFFFFF:31, _/bits>>) -> true;
match_fffffff(_) -> false.

match_10000000(<<16#10000000:31, _/bits>>) -> true;
match_10000000(_) -> false.

match_7fffffff(<<16#7FFFFFFF:31, _/bits>>) -> true;
match_7fffffff(_) -> false.

%% The last bit of these literals is a group of its own: data is also matched that
%% only differs in this one, or in the one before
test_strings() ->
    [true | OtherThanTrue] = [
        match_true(?MODULE:id(Bin))
     || Bin <- [<<"true">>, <<"trud">>, <<"trug">>, <<1, 2, 3, 4, 5>>, <<0:32>>, <<16#1F8B0800:32>>]
    ],
    [false, false, false, false, false] = OtherThanTrue,
    [true | OtherThanGzip] = [
        match_gzip(?MODULE:id(Bin))
     || Bin <- [
            <<16#1F, 16#8B, 8, 0, 5>>,
            <<16#1F, 16#8B, 8, 1, 5>>,
            <<16#1F, 16#8B, 8, 2, 5>>,
            <<1, 2, 3, 4, 5>>,
            <<0:32>>,
            <<"true">>
        ]
    ],
    [false, false, false, false, false] = OtherThanGzip,
    ok.

match_true(<<"true", _/binary>>) -> true;
match_true(_) -> false.

match_gzip(<<16#1F, 16#8B, 8, 0, _/binary>>) -> true;
match_gzip(_) -> false.

%% Negative and little-endian literals are the bits that they are made of
test_signed_and_little() ->
    true = match_signed(?MODULE:id(<<-2:32, 0>>)),
    false = match_signed(?MODULE:id(<<-3:32, 0>>)),
    false = match_signed(?MODULE:id(<<2:32, 0>>)),
    true = match_little(?MODULE:id(<<16#78, 16#56, 16#34, 16#12>>)),
    false = match_little(?MODULE:id(<<16#12, 16#34, 16#56, 16#78>>)),
    false = match_little(?MODULE:id(<<1, 2, 3, 4>>)),
    ok.

match_signed(<<-2:32/signed, _/binary>>) -> true;
match_signed(_) -> false.

match_little(<<16#12345678:32/little, _/binary>>) -> true;
match_little(_) -> false.

test_several_groups() ->
    {match, <<"!">>} = match_several_groups(?MODULE:id(<<"0123456789abcdef!">>)),
    nomatch = match_several_groups(?MODULE:id(<<"0123456789abcdeF!">>)),
    nomatch = match_several_groups(?MODULE:id(<<"0123", 0, 0, 0, 0, "89abcdef!">>)),
    nomatch = match_several_groups(?MODULE:id(<<0:128, "!">>)),
    nomatch = match_several_groups(?MODULE:id(<<"0123456789">>)),
    true = match_64_bits(?MODULE:id(<<16#F000000000000001:64, 0>>)),
    false = match_64_bits(?MODULE:id(<<16#F000000000000000:64, 0>>)),
    false = match_64_bits(?MODULE:id(<<16#7000000000000001:64, 0>>)),
    false = match_64_bits(?MODULE:id(<<1:64, 0>>)),
    ok.

match_several_groups(<<"0123456789abcdef", Rest/binary>>) -> {match, Rest};
match_several_groups(_) -> nomatch.

match_64_bits(<<16#F000000000000001:64, _/binary>>) -> true;
match_64_bits(_) -> false.

id(X) -> X.
