%
% This file is part of AtomVM.
%
% Copyright 2019-2021 Fred Dushin <fred@dushin.net>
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

-module(test_timer).

-export([test/0]).

-include("etest.hrl").

test() ->
    ok = test_timer(),
    ok = test_timer_loop(),
    ok = test_timer_badargs(),
    ok = test_infinity(),
    ok = test_send_after_2(),
    ok = test_send_after_3(),
    ok = test_apply_after(),
    ok = test_send_interval_2(),
    ok = test_send_interval_3(),
    ok = test_pid_interval_outlives_creator(),
    ok = test_name_interval(),
    ok = test_apply_interval(),
    ok = test_interval_owner_exit(),
    ok = test_interval_badarg(),
    ok = test_interval_atomvm_limits(),
    ok = test_cancel_send_after(),
    ok = test_cancel_apply_after(),
    ok.

test_timer() ->
    T0 = erlang:monotonic_time(millisecond),
    ok = timer:sleep(101),
    T1 = erlang:monotonic_time(millisecond),
    ok = etest:assert_true((T1 - T0) >= 101),
    ok.

test_timer_loop() ->
    Self = self(),
    spawn(fun() ->
        Self ! ready,
        timer:sleep(50),
        Self ! noise
    end),
    receive
        ready ->
            ok
    end,
    ok = timer_loop(5).

timer_loop(0) ->
    receive
        noise ->
            ok;
        SomethingElse ->
            {error, SomethingElse}
    end;
timer_loop(I) ->
    T0 = erlang:monotonic_time(millisecond),
    ok = timer:sleep(101),
    T1 = erlang:monotonic_time(millisecond),
    ok = etest:assert_true((T1 - T0) >= 101),
    timer_loop(I - 1).

test_timer_badargs() ->
    {'EXIT', {timeout_value, _}} = (catch timer:sleep(-1)),
    {'EXIT', {timeout_value, _}} = (catch timer:sleep(not_infinity)),
    ok.

test_infinity() ->
    Self = self(),
    Pid = spawn(fun() ->
        Self ! ok,
        timer:sleep(infinity)
    end),
    receive
        ok ->
            ok = etest:assert_true(erlang:is_process_alive(Pid))
    end.

test_send_after_2() ->
    {ok, _TRef} = timer:send_after(500, hello),
    ok =
        receive
            hello -> {error, too_early}
        after 250 ->
            ok
        end,
    ok =
        receive
            hello -> ok
        after 10000 ->
            {error, timeout}
        end.

test_send_after_3() ->
    Self = self(),
    {ok, _TRef} = timer:send_after(500, Self, hello_dest),
    ok =
        receive
            hello_dest -> {error, too_early}
        after 250 ->
            ok
        end,
    ok =
        receive
            hello_dest -> ok
        after 10000 ->
            {error, timeout}
        end.

test_apply_after() ->
    Self = self(),
    {ok, _TRef} = timer:apply_after(500, erlang, send, [Self, apply_result]),
    ok =
        receive
            apply_result -> {error, too_early}
        after 250 ->
            ok
        end,
    ok =
        receive
            apply_result -> ok
        after 10000 ->
            {error, timeout}
        end.

test_send_interval_2() ->
    {ok, TRef} = timer:send_interval(100, tick2),
    ok = expect_ticks(tick2, 3),
    {ok, cancel} = timer:cancel(TRef),
    ok = flush(tick2),
    ok = expect_no_tick(tick2, 300).

test_send_interval_3() ->
    {ok, TRef} = timer:send_interval(100, self(), tick3),
    ok = expect_ticks(tick3, 3),
    {ok, cancel} = timer:cancel(TRef),
    ok = flush(tick3),
    ok = expect_no_tick(tick3, 300).

% The timer belongs to the destination pid, not to the process that created it.
test_pid_interval_outlives_creator() ->
    Dest = self(),
    {Creator, MRef} = spawn_opt(
        fun() -> Dest ! {self(), timer:send_interval(25, Dest, pid_tick)} end,
        [monitor]
    ),
    {ok, TRef} =
        receive
            {Creator, Result} -> Result
        after 5000 -> {error, timeout}
        end,
    ok =
        receive
            {'DOWN', MRef, process, Creator, normal} -> ok
        after 5000 -> {error, timeout}
        end,
    ok = flush(pid_tick),
    ok = expect_ticks(pid_tick, 2),
    {ok, cancel} = timer:cancel(TRef),
    % Canceling a stopped timer is harmless
    {ok, cancel} = timer:cancel(TRef),
    ok = flush(pid_tick),
    ok.

% The timer belongs to the process that had the name when it started, but each
% tick goes to the process that has the name at that time.
test_name_interval() ->
    Self = self(),
    Name = test_timer_interval_dest,
    Owner = spawn(fun() -> forward_ticks(Self) end),
    true = register(Name, Owner),
    {Creator, MRef} = spawn_opt(
        fun() -> {ok, _TRef} = timer:send_interval(25, Name, name_tick) end,
        [monitor]
    ),
    ok =
        receive
            {'DOWN', MRef, process, Creator, normal} -> ok
        after 5000 -> {error, timeout}
        end,
    % The timer outlives its creator
    ok = flush({forwarded, name_tick}),
    ok = expect_ticks({forwarded, name_tick}, 2),
    % It keeps running while nothing has the name
    true = unregister(Name),
    ok = timer:sleep(100),
    true = register(Name, Self),
    ok = expect_ticks(name_tick, 2),
    % It stops with its owner, even though the name is still taken
    Owner ! stop,
    ok = await_no_more_ticks(name_tick, 300, 20),
    true = unregister(Name),
    ok = flush({forwarded, name_tick}),
    ok.

forward_ticks(Pid) ->
    receive
        stop ->
            ok;
        Tick ->
            Pid ! {forwarded, Tick},
            forward_ticks(Pid)
    end.

test_apply_interval() ->
    Self = self(),
    {ok, TRef} = timer:apply_interval(100, erlang, send, [Self, apply_tick]),
    ok = expect_ticks(apply_tick, 3),
    {ok, cancel} = timer:cancel(TRef),
    ok = await_no_more_ticks(apply_tick, 300, 20).

test_interval_owner_exit() ->
    Self = self(),
    {Pid, MRef} = spawn_opt(
        fun() ->
            {ok, _TRef} = timer:apply_interval(50, erlang, send, [Self, owner_tick])
        end,
        [monitor]
    ),
    ok =
        receive
            {'DOWN', MRef, process, Pid, normal} -> ok
        after 5000 -> {error, timeout}
        end,
    ok = await_no_more_ticks(owner_tick, 300, 20).

test_interval_badarg() ->
    {error, badarg} = timer:send_interval(-1, badarg_tick),
    {error, badarg} = timer:send_interval(not_a_time, self(), badarg_tick),
    {error, badarg} = timer:apply_interval(-1, erlang, send, [self(), badarg_tick]),
    {error, badarg} = timer:cancel(not_a_tref),
    ok.

% OTP returns `{ok, TRef}' in these cases.
test_interval_atomvm_limits() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        _ ->
            ok = test_interval_external_pid(),
            ok = test_interval_time_limit()
    end.

test_interval_external_pid() ->
    Pid = binary_to_term(<<131, 88, 119, 14, "test@test_node", 1:32, 0:32, 1:32>>),
    {error, badarg} = timer:send_interval(10, Pid, external_tick),
    ok.

test_interval_time_limit() ->
    Max = 16#FFFFFFFF,
    {ok, TRef} = timer:send_interval(Max, max_tick),
    {ok, cancel} = timer:cancel(TRef),
    {error, badarg} = timer:send_interval(Max + 1, too_long_tick),
    {error, badarg} = timer:send_interval(Max + 1, self(), too_long_tick),
    {error, badarg} = timer:apply_interval(Max + 1, erlang, send, [self(), too_long_tick]),
    ok.

test_cancel_send_after() ->
    {ok, TRef} = timer:send_after(200, canceled_msg),
    {ok, cancel} = timer:cancel(TRef),
    ok = expect_no_tick(canceled_msg, 400).

% Canceled timers must not leave processes behind.
test_cancel_apply_after() ->
    Before = erlang:system_info(process_count),
    lists:foreach(
        fun(_) ->
            {ok, TRef} = timer:apply_after(60000, erlang, send, [self(), canceled_apply]),
            {ok, cancel} = timer:cancel(TRef)
        end,
        lists:seq(1, 8)
    ),
    ok = await_process_count(Before, 100),
    ok = expect_no_tick(canceled_apply, 0).

await_process_count(Max, Retries) ->
    case erlang:system_info(process_count) of
        Count when Count =< Max ->
            ok;
        Count when Retries =:= 0 ->
            {error, {expected_at_most, Max, got, Count}};
        _ ->
            timer:sleep(10),
            await_process_count(Max, Retries - 1)
    end.

expect_ticks(_Tick, 0) ->
    ok;
expect_ticks(Tick, N) ->
    receive
        Tick -> expect_ticks(Tick, N - 1)
    after 5000 ->
        {error, {timeout, Tick, N}}
    end.

expect_no_tick(Tick, Timeout) ->
    receive
        Tick -> {error, {unexpected, Tick}}
    after Timeout ->
        ok
    end.

% Processes spawned before the timer stopped may still send a few ticks, however
% late they are scheduled. A timer that is still running never goes quiet.
await_no_more_ticks(Tick, _Quiet, 0) ->
    {error, {still_ticking, Tick}};
await_no_more_ticks(Tick, Quiet, MaxTicks) ->
    receive
        Tick -> await_no_more_ticks(Tick, Quiet, MaxTicks - 1)
    after Quiet ->
        ok
    end.

flush(Tick) ->
    receive
        Tick -> flush(Tick)
    after 0 ->
        ok
    end.
