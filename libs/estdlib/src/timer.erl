%
% This file is part of AtomVM.
%
% Copyright 2018-2021 Davide Bettio <davide@uninstall.it>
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

%%-----------------------------------------------------------------------------
%% @doc An implementation of the Erlang/OTP timer interface.
%%
%% This module implements a strict subset of the Erlang/OTP timer
%% interface.
%% @end
%%-----------------------------------------------------------------------------
-module(timer).

-export([
    sleep/1,
    send_after/2,
    send_after/3,
    apply_after/4,
    send_interval/2,
    send_interval/3,
    apply_interval/4,
    cancel/1
]).

-export_type([tref/0]).

-type tref() :: reference() | {interval, pid()}.

%% The longest timeout `receive ... after' takes in Erlang/OTP
-define(MAX_INTERVAL, 16#FFFFFFFF).

%%-----------------------------------------------------------------------------
%% @param Timeout number of milliseconds to sleep or `infinity'
%% @returns `ok'
%%
%% @doc Pauses the execution of the current process for a given number of
%%      milliseconds, or forever, using `infinity' as the parameter.
%% @end
%%-----------------------------------------------------------------------------
-spec sleep(Timeout :: timeout()) -> ok.
sleep(Timeout) ->
    receive
    after Timeout ->
        ok
    end.

%%-----------------------------------------------------------------------------
%% @param Time time in milliseconds after which to send the message.
%% @param Message the message to send to the calling process.
%% @returns `{ok, TRef}' where `TRef' is a reference to the timer.
%%
%% @doc Sends `Message' to the calling process after `Time' milliseconds.
%% @end
%%-----------------------------------------------------------------------------
-spec send_after(Time :: non_neg_integer(), Message :: term()) -> {ok, reference()}.
send_after(Time, Message) ->
    TRef = timer_manager:send_after(Time, self(), Message),
    {ok, TRef}.

%%-----------------------------------------------------------------------------
%% @param Time time in milliseconds after which to send the message.
%% @param Pid the process to which to send the message.
%% @param Message the message to send.
%% @returns `{ok, TRef}' where `TRef' is a reference to the timer.
%%
%% @doc Sends `Message' to `Pid' after `Time' milliseconds.
%% @end
%%-----------------------------------------------------------------------------
-spec send_after(Time :: non_neg_integer(), Pid :: pid() | atom(), Message :: term()) ->
    {ok, reference()}.
send_after(Time, Pid, Message) ->
    TRef = timer_manager:send_after(Time, Pid, Message),
    {ok, TRef}.

%%-----------------------------------------------------------------------------
%% @param Time time in milliseconds after which to apply the function.
%% @param Module the module of the function to apply.
%% @param Function the function to apply.
%% @param Arguments the arguments to pass to the function.
%% @returns `{ok, TRef}' where `TRef' is a reference to the timer.
%%
%% @doc Applies `Module:Function(Arguments)' after `Time' milliseconds.
%% @end
%%-----------------------------------------------------------------------------
-spec apply_after(
    Time :: non_neg_integer(), Module :: module(), Function :: atom(), Arguments :: [term()]
) -> {ok, reference()}.
apply_after(Time, Module, Function, Arguments) ->
    TRef = timer_manager:apply_after(Time, fun() -> apply(Module, Function, Arguments) end),
    {ok, TRef}.

%%-----------------------------------------------------------------------------
%% @param Time interval in milliseconds between messages, at most `16#FFFFFFFF'.
%% @param Message the message to send to the calling process.
%% @returns `{ok, TRef}' where `TRef' can be passed to {@link cancel/1},
%%          or `{error, badarg}' if `Time' is out of range.
%%
%% @doc Sends `Message' to the calling process every `Time' milliseconds.
%%
%% The timer stops when the calling process exits or when it is canceled
%% with {@link cancel/1}.
%% @end
%%-----------------------------------------------------------------------------
-spec send_interval(Time :: non_neg_integer(), Message :: term()) ->
    {ok, tref()} | {error, badarg}.
send_interval(Time, Message) ->
    send_interval(Time, self(), Message).

%%-----------------------------------------------------------------------------
%% @param Time interval in milliseconds between messages, at most `16#FFFFFFFF'.
%% @param Dest the process (local pid or registered name) to which to send the
%%        message.
%% @param Message the message to send.
%% @returns `{ok, TRef}' where `TRef' can be passed to {@link cancel/1},
%%          or `{error, badarg}' if `Time' is out of range or `Dest' is not a
%%          local pid or a name.
%%
%% @doc Sends `Message' to `Dest' every `Time' milliseconds.
%%
%% The timer stops when the destination process exits or when it is canceled
%% with {@link cancel/1}. If `Dest' is a name, that is the process registered
%% with it when the timer starts, and each message goes to the process that has
%% the name at that time.
%% @end
%%-----------------------------------------------------------------------------
-spec send_interval(Time :: non_neg_integer(), Dest :: pid() | atom(), Message :: term()) ->
    {ok, tref()} | {error, badarg}.
send_interval(Time, Dest, Message) when is_pid(Dest); is_atom(Dest) ->
    % The timer process monitors Dest, which raises for a pid that isn't local
    try erlang:monitor(process, Dest) of
        MRef ->
            erlang:demonitor(MRef, [flush]),
            start_interval(Time, Dest, {send, Dest, Message})
    catch
        error:badarg -> {error, badarg}
    end;
send_interval(_Time, _Dest, _Message) ->
    {error, badarg}.

%%-----------------------------------------------------------------------------
%% @param Time interval in milliseconds between applications, at most
%%        `16#FFFFFFFF'.
%% @param Module the module of the function to apply.
%% @param Function the function to apply.
%% @param Arguments the arguments to pass to the function.
%% @returns `{ok, TRef}' where `TRef' can be passed to {@link cancel/1},
%%          or `{error, badarg}' if `Time' is out of range.
%%
%% @doc Spawns a process evaluating `Module:Function(Arguments)' every
%%      `Time' milliseconds, whether or not previously spawned processes
%%      have finished.
%%
%% The timer stops when the calling process exits or when it is canceled
%% with {@link cancel/1}.
%% @end
%%-----------------------------------------------------------------------------
-spec apply_interval(
    Time :: non_neg_integer(), Module :: module(), Function :: atom(), Arguments :: [term()]
) -> {ok, tref()} | {error, badarg}.
apply_interval(Time, Module, Function, Arguments) when
    is_atom(Module), is_atom(Function), is_list(Arguments)
->
    start_interval(Time, self(), {apply, Module, Function, Arguments});
apply_interval(_Time, _Module, _Function, _Arguments) ->
    {error, badarg}.

%%-----------------------------------------------------------------------------
%% @param TRef a timer reference returned by {@link send_after/2},
%%        {@link send_after/3}, {@link apply_after/4}, {@link send_interval/2},
%%        {@link send_interval/3} or {@link apply_interval/4}.
%% @returns `{ok, cancel}', or `{error, badarg}' if `TRef' is not a timer
%%          reference.
%%
%% @doc Cancels a timer. Once this function returns, a canceled interval
%%      timer does not fire anymore.
%% @end
%%-----------------------------------------------------------------------------
-spec cancel(TRef :: tref()) -> {ok, cancel} | {error, badarg}.
cancel({interval, Pid}) when is_pid(Pid) ->
    MRef = erlang:monitor(process, Pid),
    Pid ! {cancel, self(), MRef},
    receive
        {MRef, canceled} -> ok;
        {'DOWN', MRef, process, Pid, _Reason} -> ok
    end,
    erlang:demonitor(MRef, [flush]),
    {ok, cancel};
cancel(TRef) when is_reference(TRef) ->
    _ = erlang:cancel_timer(TRef),
    {ok, cancel};
cancel(_TRef) ->
    {error, badarg}.

%%=============================================================================
%% internal functions

%% @private
start_interval(Time, Owner, Action) when
    is_integer(Time), Time >= 0, Time =< ?MAX_INTERVAL
->
    Pid = spawn(fun() ->
        MRef = erlang:monitor(process, Owner),
        interval_loop(MRef, Time, erlang:monotonic_time(millisecond) + Time, Action)
    end),
    {ok, {interval, Pid}};
start_interval(_Time, _Owner, _Action) ->
    {error, badarg}.

%% @private
%% Deadlines are absolute so that the interval does not drift.
interval_loop(MRef, Time, Deadline, Action) ->
    Wait = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {cancel, From, Ref} ->
            From ! {Ref, canceled};
        {'DOWN', MRef, process, _Pid, _Reason} ->
            ok
    after Wait ->
        fire(Action),
        interval_loop(MRef, Time, Deadline + Time, Action)
    end.

%% @private
fire({send, Dest, Message}) ->
    % An unregistered name must not stop the timer
    catch Dest ! Message;
fire({apply, Module, Function, Arguments}) ->
    spawn(fun() -> apply(Module, Function, Arguments) end).
