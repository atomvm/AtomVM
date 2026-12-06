%
% This file is part of AtomVM.
%
% Copyright 2026 Gabriel Mancini <gabriel.mancini@gmail.com>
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

-module(test_nvs).

-export([start/0]).

-define(NAMESPACE, test_nvs).
-define(READS, 500).

start() ->
    ok = esp:nvs_put_binary(?NAMESPACE, present, <<"value">>),
    <<"value">> = esp:nvs_get_binary(?NAMESPACE, present),
    undefined = esp:nvs_get_binary(?NAMESPACE, missing),
    % Each nvs_open allocates a handle: a read of a missing key must close it,
    % or the free heap shrinks with every read.
    Before = read_missing(?READS),
    After = read_missing(?READS),
    ok = esp:nvs_put_binary(?NAMESPACE, survivor, <<"keep">>),
    ok = esp:nvs_erase_key(?NAMESPACE, present),
    undefined = esp:nvs_get_binary(?NAMESPACE, present),
    ok = esp:nvs_erase_key(?NAMESPACE, present),
    <<"keep">> = esp:nvs_get_binary(?NAMESPACE, survivor),
    ok = esp:nvs_erase_all(?NAMESPACE),
    undefined = esp:nvs_get_binary(?NAMESPACE, survivor),
    case Before - After of
        Lost when Lost < 4096 -> ok;
        Lost -> {leaked, Lost}
    end.

read_missing(0) ->
    erlang:garbage_collect(),
    erlang:system_info(esp32_free_heap_size);
read_missing(N) ->
    undefined = esp:nvs_get_binary(?NAMESPACE, missing),
    read_missing(N - 1).
