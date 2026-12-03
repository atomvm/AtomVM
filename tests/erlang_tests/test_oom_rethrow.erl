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

% A rethrow must not abort the VM when there was no memory for the stacktrace.
% Each worker has a bounded heap and fills it with a different number of
% cells before raising, so that some of them run out exactly while the raw
% stacktrace is allocated. Such a worker may die of it, but the VM keeps
% running, and a worker that gets to catch the exception sees its class.
%
% The workers are neither monitored nor linked: the signal for a process that
% dies with a full heap is built on that heap, and the VM aborts when it does
% not fit, which is a separate limitation.

-module(test_oom_rethrow).

-export([start/0, worker/1, fail/1]).

-define(MAX_HEAP, 256).

start() ->
    ok = sweep(0),
    receive
        rethrow_seen -> 0
    after 0 -> error(no_successful_rethrow)
    end.

sweep(?MAX_HEAP) ->
    ok;
sweep(Cells) ->
    Pid = spawn_opt(?MODULE, worker, [{self(), Cells}], [{max_heap_size, ?MAX_HEAP}]),
    ok = wait_exit(Pid, 1),
    sweep(Cells + 1).

% Without a monitor, the exit is polled for, and less and less often: under
% valgrind, which runs one thread at a time, polling every millisecond left
% the worker so little time that the test took half an hour.
wait_exit(Pid, Interval) ->
    receive
        wrong_exception -> wrong_exception
    after Interval ->
        case is_process_alive(Pid) of
            true -> wait_exit(Pid, min(Interval * 2, 500));
            false -> no_wrong_exception()
        end
    end.

no_wrong_exception() ->
    receive
        wrong_exception -> wrong_exception
    after 0 -> ok
    end.

worker({Parent, Cells}) ->
    Data = fill(Cells, []),
    rethrow(Data, Parent),
    % Data stays alive across the raise.
    Cells = length(Data),
    ok.

fill(0, Acc) -> Acc;
fill(N, Acc) -> fill(N - 1, [N | Acc]).

% The inner try only catches throws: the compiler rethrows anything else
% with the raise instruction, which reads the class from the stacktrace.
rethrow(Data, Parent) ->
    try
        try
            ?MODULE:fail(Data)
        catch
            throw:_ -> thrown
        end
    of
        _ -> Parent ! wrong_exception
    catch
        error:boom -> Parent ! rethrow_seen;
        error:out_of_memory -> ok;
        _:_ -> Parent ! wrong_exception
    end.

fail(_Data) ->
    error(boom).
