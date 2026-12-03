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

% A process that dies with a full heap must not take the VM with it: the
% signal to the processes that monitor it or are linked to it must not need
% room on that heap. Each worker has a bounded heap and fills it with a
% different number of cells before it dies, so that some of them die with
% almost nothing left.

-module(test_oom_exit_signal).

-export([start/0, monitored/0, linked/0, worker/1]).

-define(MAX_HEAP, 256).

start() ->
    ok = monitored(),
    ok = linked(),
    0.

monitored() ->
    ok = monitored(fail, 0),
    monitored(exit_with_data, 0).

monitored(_How, ?MAX_HEAP) ->
    ok;
monitored(How, Cells) ->
    {Pid, Ref} = spawn_opt(?MODULE, worker, [{How, Cells}], [
        monitor, {max_heap_size, ?MAX_HEAP}
    ]),
    receive
        {'DOWN', Ref, process, Pid, Reason} -> ok = expected(How, Cells, Reason)
    after 5000 ->
        error({missing_down, How, Cells})
    end,
    monitored(How, Cells + 1).

linked() ->
    TrapExit = process_flag(trap_exit, true),
    ok = linked(fail, 0),
    ok = linked(exit_with_data, 0),
    true = process_flag(trap_exit, TrapExit),
    ok.

linked(_How, ?MAX_HEAP) ->
    ok;
linked(How, Cells) ->
    Pid = spawn_opt(?MODULE, worker, [{How, Cells}], [link, {max_heap_size, ?MAX_HEAP}]),
    receive
        {'EXIT', Pid, Reason} -> ok = expected(How, Cells, Reason)
    after 5000 ->
        error({missing_exit, How, Cells})
    end,
    linked(How, Cells + 1).

% The reason may live on the heap of the process that died: it must arrive
% whole. A worker may also run out of memory before it gets to exit.
expected(exit_with_data, Cells, {data, Data}) -> check_data(Data, Cells);
% This small worker has room to construct its reason; do not accept OOM here.
expected(exit_with_data, 1, Other) -> {unexpected, Other};
expected(fail, _Cells, {boom, _Stacktrace}) -> ok;
expected(fail, _Cells, boom) -> ok;
expected(_How, _Cells, out_of_memory) -> ok;
expected(_How, _Cells, {out_of_memory, _}) -> ok;
expected(_How, _Cells, killed) -> ok;
expected(_How, _Cells, Other) -> {unexpected, Other}.

check_data(Data, Cells) ->
    Data = fill(Cells, []),
    ok.

worker({How, Cells}) ->
    Data = fill(Cells, []),
    ok = die(How, Data),
    % Data stays alive until the process dies.
    Cells = length(Data),
    ok.

die(fail, _Data) -> error(boom);
die(exit_with_data, Data) -> exit({data, Data}).

fill(0, Acc) -> Acc;
fill(N, Acc) -> fill(N - 1, [N | Acc]).
