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

-module(test_net_slow_dns).

-export([start/0, resolve/2]).

%% The test harness points lwIP at DNS servers that never answer (see
%% test_net_slow_dns in test_main.c), so every lookup waits for all of lwIP's
%% retries, several seconds.
start() ->
    ok = test_others_run_while_resolving(),
    ok.

%% lwIP has room for 4 queries at a time, more than the schedulers: if the nif
%% blocked, every scheduler would be stuck until the lookups time out. Other
%% processes must keep running, and one lookup more is told to try again.
test_others_run_while_resolving() ->
    Start = erlang:monotonic_time(millisecond),
    Hosts = [
        "slow1.atomvm.invalid",
        "slow2.atomvm.invalid",
        "slow3.atomvm.invalid",
        "slow4.atomvm.invalid"
    ],
    Pids = [spawn(?MODULE, resolve, [self(), Host]) || Host <- Hosts],
    ok = wait_ready(Pids),
    % Let the queries reach the lwIP thread
    receive
    after 100 -> ok
    end,
    Parent = self(),
    Pinger = spawn(fun() ->
        receive
            ping -> Parent ! pong
        end
    end),
    Pinger ! ping,
    receive
        pong -> ok
    end,
    true = erlang:monotonic_time(millisecond) - Start < 1000,
    {error, eaiagain} = net:getaddrinfo_nif("slow5.atomvm.invalid", undefined),
    [{error, eaifail}, {error, eaifail}, {error, eaifail}, {error, eaifail}] = [
        receive
            {Pid, Result} -> Result
        end
     || Pid <- Pids
    ],
    ok.

wait_ready([]) ->
    ok;
wait_ready([Pid | Pids]) ->
    receive
        {ready, Pid} -> wait_ready(Pids)
    end.

resolve(Parent, Host) ->
    Parent ! {ready, self()},
    Parent ! {self(), net:getaddrinfo_nif(Host, undefined)}.
