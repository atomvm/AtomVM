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

-module(test_wifi_scan_dead_process).

-behaviour(gen_server).

-export([start/0]).

-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-define(TICK_MS, 250).
-define(KILL_GRACE_TICKS, 20).
-define(SCAN_TIMEOUT_TICKS, 120).
-define(MAX_ATTEMPTS, 3).

start() ->
    case erlang:system_info(esp32_chip_info) of
        #{model := Model} when Model =:= esp32_s2; Model =:= esp32_h2 ->
            io:format("test_wifi_scan_dead_process skipped on this platform.~n"),
            ok;
        _ ->
            {ok, Pid} = gen_server:start({local, ?MODULE}, ?MODULE, [], []),
            MRef = erlang:monitor(process, Pid),
            receive
                {'DOWN', MRef, process, Pid, normal} ->
                    ok;
                {'DOWN', MRef, process, Pid, Reason} ->
                    erlang:error({?MODULE, Reason})
            end
    end.

-record(state, {
    phase :: scanning | killed,
    net_pid :: pid(),
    ticks = 0,
    attempts = 1
}).

init([]) ->
    erlang:send_after(?TICK_MS, self(), tick),
    case network:start([{sta, [managed, {scan_done, self()}]}]) of
        {ok, NetPid} ->
            ok = network:wifi_scan([{dwell, 50}]),
            {ok, #state{phase = scanning, net_pid = NetPid}};
        {error, Reason} ->
            {stop, {network_start_failed, Reason}, undefined}
    end.

handle_call(_Request, _From, State) ->
    {reply, {error, unknown_call}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({scan_results, {error, Reason}}, #state{phase = scanning} = State) ->
    {stop, {control_scan_failed, Reason}, State};
handle_info(
    {scan_results, Results}, #state{phase = scanning, net_pid = NetPid} = State
) ->
    io:format("test_wifi_scan_dead_process: first scan completed: ~p~n", [scan_summary(Results)]),
    ok = network:wifi_scan([{dwell, 50}]),
    exit(NetPid, kill),
    io:format("test_wifi_scan_dead_process: network gen_server killed mid-scan~n"),
    {noreply, State#state{phase = killed, ticks = 0}};
handle_info(
    {scan_results, _Results},
    #state{phase = killed, net_pid = OldOwner, attempts = Attempts} = State
) when Attempts < ?MAX_ATTEMPTS ->
    io:format(
        "test_wifi_scan_dead_process: results arrived before the kill (~p), retrying: ~p~n",
        [scan_summary(_Results), Attempts]
    ),
    OldOwnerMRef = erlang:monitor(process, OldOwner),
    receive
        {'DOWN', OldOwnerMRef, process, OldOwner, _} -> ok
    after 5000 ->
        erlang:error(old_owner_stop_timeout)
    end,
    case network:start([{sta, [managed, {scan_done, self()}]}]) of
        {ok, NetPid} ->
            ok = network:wifi_scan([{dwell, 50}]),
            exit(NetPid, kill),
            {noreply, State#state{ticks = 0, attempts = Attempts + 1, net_pid = NetPid}};
        {error, Reason} ->
            {stop, {retry_start_failed, Reason}, State}
    end;
handle_info({scan_results, _Results}, #state{phase = killed} = State) ->
    {stop, scan_race_attempts_exhausted, State};
handle_info(tick, #state{phase = scanning, ticks = Ticks} = State) ->
    io:format("tick ~p~n", [Ticks]),
    _Pid = spawn(fun() -> ok end),
    case Ticks >= ?SCAN_TIMEOUT_TICKS of
        true ->
            {stop, scan_timeout, State};
        false ->
            erlang:send_after(?TICK_MS, self(), tick),
            {noreply, State#state{ticks = Ticks + 1}}
    end;
handle_info(tick, #state{phase = killed, ticks = Ticks} = State) ->
    io:format("tick ~p~n", [Ticks]),
    _Pid = spawn(fun() -> ok end),
    case Ticks >= ?KILL_GRACE_TICKS of
        true ->
            io:format(
                "test_wifi_scan_dead_process: survived ~p ticks after killing the network "
                "gen_server mid-scan: the VM is alive.~n",
                [Ticks + 1]
            ),
            {stop, normal, State};
        false ->
            erlang:send_after(?TICK_MS, self(), tick),
            {noreply, State#state{ticks = Ticks + 1}}
    end;
handle_info(Any, State) ->
    io:format("test_wifi_scan_dead_process: unexpected message: ~p~n", [Any]),
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

scan_summary({error, Reason}) ->
    {error, Reason};
scan_summary({Num, _Networks}) ->
    {Num, networks}.
