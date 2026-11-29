%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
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

-module(test_crypto).

-export([test/0, get_bad/0]).

test() ->
    case has_crypto() of
        {true, Info} ->
            ok = test_md5(),
            case find_openssl_or_mbedtls_ver(Info, 16#03000000) of
                true ->
                    ok = test_crypto_init_arity3();
                false ->
                    ok
            end;
        false ->
            ok
    end,
    ok.

has_crypto() ->
    try
        {true, crypto:info_lib()}
    catch
        error:undef ->
            false
    end.

find_openssl_or_mbedtls_ver([], _RVer) ->
    false;
find_openssl_or_mbedtls_ver([{<<"OpenSSL">>, _, _} | _T], _RVer) ->
    true;
find_openssl_or_mbedtls_ver([{<<"mbedtls">>, Ver, _} | _T], RVer) when Ver >= RVer ->
    true;
find_openssl_or_mbedtls_ver([_ | T], RVer) ->
    find_openssl_or_mbedtls_ver(T, RVer).

get_bad() ->
    123.

test_md5() ->
    ExpAbc = <<144, 1, 80, 152, 60, 210, 79, 176, 214, 150, 63, 125, 40, 225, 127, 114>>,
    ExpEmpty = <<212, 29, 140, 217, 143, 0, 178, 4, 233, 128, 9, 152, 236, 248, 66, 126>>,
    ExpAbc = erlang:md5(<<"abc">>),
    ExpEmpty = erlang:md5(<<>>),
    ExpAbc = erlang:md5("abc"),
    ExpAbc = erlang:md5([<<"a">>, [$b, <<"c">>]]),
    ExpAbc = erlang:md5([<<"ab">> | <<"c">>]),
    exp_badarg =
        try
            erlang:md5(?MODULE:get_bad())
        catch
            error:badarg -> exp_badarg
        end,
    exp_badarg =
        try
            erlang:md5(<<1:1>>)
        catch
            error:badarg -> exp_badarg
        end,
    ok.

test_crypto_init_arity3() ->
    Key16 = <<0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15>>,
    EncryptState = crypto:crypto_init(aes_128_ecb, Key16, true),
    true = is_reference(EncryptState),
    C1 = crypto:crypto_update(EncryptState, <<"01234567">>),
    C2 = crypto:crypto_update(EncryptState, <<"89ABCDEF">>),
    C3 = crypto:crypto_final(EncryptState),
    Expected = crypto:crypto_one_time(aes_128_ecb, Key16, <<"0123456789ABCDEF">>, true),
    Expected = <<C1/binary, C2/binary, C3/binary>>,

    exp_err =
        try
            crypto:crypto_init(aes_128_cbc, Key16, true)
        catch
            error:{badarg, {File, Line}, _} when is_list(File) andalso is_integer(Line) ->
                exp_err
        end,
    ok.
