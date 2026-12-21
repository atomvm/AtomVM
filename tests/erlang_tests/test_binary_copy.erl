%
% This file is part of AtomVM.
%
% Copyright 2024 Paul Guyot <pguyot@kallisys.net>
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

-module(test_binary_copy).

-export([start/0, copy/2]).

start() ->
    ok = test_copy1(),
    ok = test_copy2(),
    ok = test_copy_bad_count(),
    0.

test_copy1() ->
    <<>> = binary:copy(<<>>),
    <<"foo">> = binary:copy(<<"foo">>),
    ok.

test_copy2() ->
    <<>> = binary:copy(<<>>, 1),
    <<"foo">> = binary:copy(<<"foo">>, 1),
    <<>> = binary:copy(<<"foo">>, 0),
    <<"foofoo">> = binary:copy(<<"foo">>, 2),
    ok.

test_copy_bad_count() ->
    ok = expect_error(badarg, fun() -> ?MODULE:copy(<<"foo">>, -1) end),
    case {get_otp_version(), erlang:system_info(wordsize)} of
        {OTP, _} when is_integer(OTP) andalso OTP < 27 ->
            % OTP 26 does not check this overflow either
            ok;
        {_, 8} ->
            % 64 bytes times this count wraps around to 64 on 64-bit builds
            ok = expect_error(system_limit, fun() ->
                ?MODULE:copy(<<0:512>>, 16#400000000000001)
            end);
        {_, 4} ->
            ok = expect_error(system_limit, fun() -> ?MODULE:copy(<<0:512>>, 16#4000001) end)
    end,
    ok.

copy(Bin, Count) ->
    binary:copy(Bin, Count).

get_otp_version() ->
    case erlang:system_info(machine) of
        "BEAM" -> list_to_integer(erlang:system_info(otp_release));
        _ -> atomvm
    end.

expect_error(Class, F) ->
    try
        F(),
        fail
    catch
        error:Class -> ok
    end.
