%
% This file is part of AtomVM.
%
% Copyright 2018 Davide Bettio <davide@uninstall.it>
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

-module(test_element).

-export([start/0, f/2, g/1]).

start() ->
    % Indexes that do not fit 32 bits must not wrap around to a valid index
    ok = expect_badarg(fun() -> ?MODULE:f({a}, (1 bsl 32) + 1) end),
    ok = expect_badarg(fun() -> ?MODULE:f({a, b}, 1 bsl 32) end),
    f({1, hello}, g(0)) + f({1, 2, world}, g(2)) + f({4}, g(0)).

expect_badarg(Fun) ->
    try Fun() of
        Result -> {unexpected, Result}
    catch
        error:badarg -> ok
    end.

f(X, N) ->
    element(N, X).

g(0) ->
    1;
g(N) ->
    g(N - 1) * N.
