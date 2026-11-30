% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(sys_ops).

-export([observe/2]).
-export([system_continue/3, system_terminate/4, system_code_change/4]).

observe(Op, Args0) ->
    Args = binary_to_term(term_to_binary(Args0)),
    Captured = {captured, Args, <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            {ok, run_op(Op, Args)}
        catch
            Class:Reason -> {exception, Class, norm(Reason)}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Args, Captured}.

run_op(debug_options, [Opts]) ->
    Debug = sys:debug_options(Opts),
    {is_list(Debug), length(Debug)};
run_op(handle_debug, [Opts, Event]) ->
    Self = self(),
    Debug = sys:debug_options(Opts),
    Debug1 = sys:handle_debug(
        Debug,
        fun(Dev, Ev, St) -> Self ! {dbg, Dev, Ev, St} end,
        {state, 1},
        Event
    ),
    Events = drain_dbg(),
    {Debug1 =:= Debug, Events};
run_op(direct_get_replace_state, [InitState]) ->
    Self = self(),
    {Pid, Mon} = spawn_target(Self, InitState),
    G1 = sys:get_state(Pid),
    R1 = sys:replace_state(Pid, fun({n, X}) -> {n, X + 10} end),
    R2 = sys:replace_state(Pid, fun({n, X}) -> {n, X * 2} end, 1000),
    G2 = sys:get_state(Pid, 1000),
    RBad =
        try
            sys:replace_state(Pid, fun({n, 999}) -> ok end)
        catch
            C:Reason -> {exc, C, norm(Reason)}
        end,
    G3 = sys:get_state(Pid),
    ok = stop_target(Pid, Mon),
    {G1, R1, R2, G2, RBad, G3};
run_op(callback_get_replace_state, [InitVal]) ->
    Self = self(),
    {Pid, Mon} = spawn_cb_target(Self, {wrapped, InitVal}),
    G1 = sys:get_state(Pid),
    R1 = sys:replace_state(Pid, fun(X) -> {updated, X} end),
    G2 = sys:get_state(Pid),
    RBadFun =
        try
            sys:replace_state(Pid, fun(999) -> nope end)
        catch
            C1:Reason1 -> {exc, C1, norm(Reason1)}
        end,
    RBadRet =
        try
            sys:replace_state(Pid, fun(_) -> force_bad_return end)
        catch
            C2:Reason2 -> {exc, C2, norm(Reason2)}
        end,
    G3 = sys:get_state(Pid),
    ok = stop_target(Pid, Mon),
    {G1, R1, G2, RBadFun, RBadRet, G3};
run_op(get_status_running_suspended, [InitState]) ->
    Self = self(),
    {Pid, Mon} = spawn_target(Self, InitState),
    {status, P1, {module, M1}, [Dict1, Sys1, Parent1, _Dbg1, Misc1]} = sys:get_status(Pid),
    ok = sys:suspend(Pid),
    {status, P2, {module, M2}, [Dict2, Sys2, Parent2, _Dbg2, Misc2]} = sys:get_status(Pid, 1000),
    ok = sys:resume(Pid, 1000),
    ok = stop_target(Pid, Mon),
    {
        {P1 =:= Pid, M1, is_list(Dict1), Sys1, Parent1 =:= Self, Misc1},
        {P2 =:= Pid, M2, is_list(Dict2), Sys2, Parent2 =:= Self, Misc2}
    };
run_op(suspend_resume_defers_msgs, []) ->
    Self = self(),
    {Pid, Mon} = spawn_target(Self, state0),
    Pid ! {ping, Self},
    Before = await_pong(Pid),
    ok = sys:suspend(Pid),
    Pid ! {ping, Self},
    %% Round-trip system message so target is guaranteed to be inside suspend_loop
    state0 = sys:get_state(Pid),
    WhileSuspended =
        receive
            {pong, Pid} -> unexpected
        after 0 -> deferred
        end,
    ok = sys:resume(Pid),
    AfterResume = await_pong(Pid),
    ok = stop_target(Pid, Mon),
    {Before, WhileSuspended, AfterResume};
run_op(change_code_lifecycle, []) ->
    Self = self(),
    {Pid, Mon} = spawn_cb_target(Self, {wrapped, v0}),
    RunningRes = sys:change_code(Pid, mod_x, "1.0", ok_extra),
    ok = sys:suspend(Pid),
    ErrRes = sys:change_code(Pid, mod_x, "1.0", return_err, 1000),
    StateAfterErr = sys:get_state(Pid),
    OkRes = sys:change_code(Pid, mod_x, "2.0", ok_extra),
    ok = sys:resume(Pid),
    StateAfterOk = sys:get_state(Pid),
    ok = stop_target(Pid, Mon),
    {norm(RunningRes), ErrRes, StateAfterErr, OkRes, StateAfterOk};
run_op(trace_events, []) ->
    Self = self(),
    {Pid, Mon} = spawn_target(Self, state0),
    state0 = sys:get_state(Pid),
    NoneBefore = drain_events(),
    ok = sys:trace(Pid, true),
    state0 = sys:get_state(Pid),
    AfterOn = drain_events(),
    ok = sys:trace(Pid, false, 1000),
    AfterOffCmd = drain_events(),
    state0 = sys:get_state(Pid),
    NoneAfter = drain_events(),
    ok = stop_target(Pid, Mon),
    {NoneBefore, AfterOn, AfterOffCmd, NoneAfter};
run_op(terminate_custom, [Reason]) ->
    Self = self(),
    {Pid, Mon} = spawn_target(Self, state0),
    ok = sys:terminate(Pid, Reason, 1000),
    Down =
        receive
            {'DOWN', Mon, process, Pid, R} -> R
        after 2000 -> timeout
        end,
    Down;
run_op(parent_exit_while_suspended, [Reason]) ->
    Caller = self(),
    {ParentPid, PMon} = spawn_monitor(fun() ->
        Self = self(),
        Child = spawn_link(fun() -> sys_ops_cb:loop(Self, [], {wrapped, 1}) end),
        ok = sys:suspend(Child),
        Caller ! {child_ready, Child},
        receive
            die -> exit(Reason)
        end
    end),
    Child =
        receive
            {child_ready, C} -> C
        after 2000 -> error(no_child)
        end,
    CMon = monitor(process, Child),
    ParentPid ! die,
    PDown =
        receive
            {'DOWN', PMon, process, ParentPid, R1} -> R1
        after 2000 -> timeout
        end,
    CDown =
        receive
            {'DOWN', CMon, process, Child, R2} -> R2
        after 2000 -> timeout
        end,
    {PDown, CDown};
run_op(dead_target_mfa, [Api]) ->
    Unreg = lynx_sys_unregistered_proc,
    Fun = fun(X) -> X end,
    case Api of
        get_state1 -> sys:get_state(Unreg);
        get_state2 -> sys:get_state(Unreg, 50);
        get_status1 -> sys:get_status(Unreg);
        get_status2 -> sys:get_status(Unreg, 50);
        suspend1 -> sys:suspend(Unreg);
        suspend2 -> sys:suspend(Unreg, 50);
        resume1 -> sys:resume(Unreg);
        resume2 -> sys:resume(Unreg, 50);
        terminate2 -> sys:terminate(Unreg, custom);
        terminate3 -> sys:terminate(Unreg, custom, 50);
        trace2 -> sys:trace(Unreg, true);
        trace3 -> sys:trace(Unreg, true, 50);
        change_code4 -> sys:change_code(Unreg, m, v, e);
        change_code5 -> sys:change_code(Unreg, m, v, e, 50);
        replace_state2 -> sys:replace_state(Unreg, Fun);
        replace_state3 -> sys:replace_state(Unreg, Fun, 50)
    end.

spawn_target(Parent, State) ->
    spawn_monitor(fun() -> loop(Parent, [], State) end).

spawn_cb_target(Parent, State) ->
    spawn_monitor(fun() -> sys_ops_cb:loop(Parent, [], State) end).

stop_target(Pid, Mon) ->
    ok = sys:terminate(Pid, normal),
    receive
        {'DOWN', Mon, process, Pid, normal} -> ok
    after 2000 -> error(stop_timeout)
    end.

loop(Parent, Debug, State) ->
    receive
        {system, From, Msg} ->
            sys:handle_debug(
                Debug,
                fun(Dev, Ev, EvSt) -> Parent ! {sys_ev, Dev, Ev, EvSt} end,
                State,
                Msg
            ),
            sys:handle_system_msg(Msg, From, Parent, ?MODULE, Debug, State);
        {ping, From} ->
            From ! {pong, self()},
            loop(Parent, Debug, State)
    end.

system_continue(Parent, Debug, State) ->
    loop(Parent, Debug, State).

system_terminate(Reason, _Parent, _Debug, _State) ->
    exit(Reason).

system_code_change(State, _Mod, _Vsn, _Extra) ->
    {ok, State}.

await_pong(Pid) ->
    receive
        {pong, Pid} -> pong
    after 2000 -> timeout
    end.

drain_dbg() ->
    receive
        {dbg, Dev, Ev, St} -> [{Dev, Ev, St} | drain_dbg()]
    after 0 -> []
    end.

drain_events() ->
    receive
        {sys_ev, Dev, Ev, St} -> [{Dev, Ev, St} | drain_events()]
    after 0 -> []
    end.

norm(P) when is_pid(P) -> pid;
norm(R) when is_reference(R) -> ref;
norm(F) when is_function(F) -> fun_norm;
norm(L) when is_list(L) -> [norm(X) || X <- L];
norm(T) when is_tuple(T) -> list_to_tuple([norm(X) || X <- tuple_to_list(T)]);
norm(M) when is_map(M) -> maps:from_list([{norm(K), norm(V)} || {K, V} <- maps:to_list(M)]);
norm(X) -> X.
