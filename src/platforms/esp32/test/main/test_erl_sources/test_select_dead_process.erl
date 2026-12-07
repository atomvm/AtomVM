%
% This file is part of AtomVM.
%
% Copyright 2026 AtomVM contributors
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

-module(test_select_dead_process).

-export([start/0]).

-define(ATTEMPTS, 300).
-define(ARMED_FDS, 6).

start() ->
    {ok, WrFd} = atomvm:posix_open("/pipe/0", [o_wronly]),
    {ok, DrainFd} = atomvm:posix_open("/pipe/0", [o_rdonly]),
    ReadFds = lists:map(
        fun(_) ->
            {ok, Fd} = atomvm:posix_open("/pipe/0", [o_rdonly]),
            Fd
        end,
        lists:seq(1, ?ARMED_FDS)
    ),
    Ref = make_ref(),
    loop(WrFd, DrainFd, ReadFds, Ref, 0),
    lists:foreach(fun(Fd) -> ok = atomvm:posix_close(Fd) end, ReadFds),
    ok = atomvm:posix_close(WrFd),
    ok = atomvm:posix_close(DrainFd),
    ok.

loop(_WrFd, _DrainFd, _ReadFds, _Ref, ?ATTEMPTS) ->
    io:format("~p: survived ~p select notification race attempts~n", [?MODULE, ?ATTEMPTS]);
loop(WrFd, DrainFd, ReadFds, Ref, N) ->
    case N rem 25 of
        0 -> io:format("~p: attempt ~p~n", [?MODULE, N]);
        _ -> ok
    end,
    Parent = self(),
    {Victim, MRef} = spawn_monitor(
        fun() ->
            lists:foreach(
                fun(Fd) -> ok = atomvm:posix_select_read(Fd, self(), Ref) end,
                ReadFds
            ),
            Parent ! {armed, self()},
            receive
            after infinity -> ok
            end
        end
    ),
    receive
        {armed, Victim} -> ok;
        {'DOWN', MRef, process, Victim, Reason} -> erlang:error({select_setup_failed, Reason})
    after 5000 ->
        exit(Victim, kill),
        erlang:error(select_setup_timeout)
    end,
    {ok, 1} = atomvm:posix_write(WrFd, <<42>>),
    exit(Victim, kill),
    receive
        {'DOWN', MRef, process, Victim, killed} -> ok;
        {'DOWN', MRef, process, Victim, OtherReason} -> erlang:error({unexpected_exit, OtherReason})
    after 5000 ->
        erlang:error(select_teardown_timeout)
    end,
    {ok, <<42>>} = atomvm:posix_read(DrainFd, 1),
    timer:sleep(1),
    loop(WrFd, DrainFd, ReadFds, Ref, N + 1).
