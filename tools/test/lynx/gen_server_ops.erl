% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(gen_server_ops).

-export([observe/2]).
-export([
    init/1,
    handle_continue/2,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    code_change/3,
    terminate/2
]).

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

run_op(start_modes, [Mode, Named]) ->
    Self = self(),
    run_isolated(true, fun() ->
        NameOpt =
            case Named of
                unnamed -> none;
                Atom -> {local, Atom}
            end,
        {Kind, Pid, MRef} = start_helper(Mode, NameOpt, {ok_val, #{val => 10, log => [], waiter => Self}}),
        Pong = gen_server:call(Pid, get_val),
        Dup =
            case NameOpt of
                none -> no_dup;
                {local, N} -> norm(gen_server:start({local, N}, ?MODULE, {ok_val, #{val => 0, log => []}}, []))
            end,
        RegOk =
            case NameOpt of
                none -> true;
                {local, N2} -> whereis(N2) =:= Pid
            end,
        StopTarget =
            case NameOpt of
                none -> Pid;
                {local, N3} -> N3
            end,
        ok = gen_server:stop(StopTarget),
        AfterDown =
            case MRef of
                none ->
                    Mon = monitor(process, Pid),
                    receive
                        {'DOWN', Mon, process, Pid, R} -> R
                    after 2000 -> timeout
                    end;
                _ ->
                    receive
                        {'DOWN', MRef, process, Pid, R} -> R
                    after 2000 -> timeout
                    end
            end,
        NameCleared =
            case NameOpt of
                none -> true;
                {local, N4} -> whereis(N4) =:= undefined
            end,
        {Kind, Pong, Dup, RegOk, AfterDown, NameCleared}
    end);
run_op(init_outcomes, [Mode, InitSpec]) ->
    run_isolated(true, fun() ->
        norm(start_raw(Mode, InitSpec))
    end);
run_op(call_paths, [Kind]) ->
    {ok, Pid} = gen_server:start(?MODULE, {ok_val, #{val => 5, log => [], waiter => self()}}, []),
    Res =
        case Kind of
            sync_reply -> gen_server:call(Pid, {add, 3});
            deferred_reply -> gen_server:call(Pid, {defer_add, 4});
            call_stop_reply ->
                Mon = monitor(process, Pid),
                R = gen_server:call(Pid, {stop_reply, normal, bye_val}),
                D = await_down(Mon, Pid),
                {R, D};
            call_stop_noreply ->
                Mon = monitor(process, Pid),
                R =
                    try
                        gen_server:call(Pid, {stop_noreply, custom_reason})
                    catch
                        C:E -> {exc, C, norm(E)}
                    end,
                D = await_down(Mon, Pid),
                {R, D};
            call_bad_return ->
                Mon = monitor(process, Pid),
                R =
                    try
                        gen_server:call(Pid, bad_return)
                    catch
                        C:E -> {exc, C, norm(E)}
                    end,
                D = await_down(Mon, Pid),
                {R, D};
            call_crash ->
                Mon = monitor(process, Pid),
                R =
                    try
                        gen_server:call(Pid, {exit_reason, boom})
                    catch
                        C:E -> {exc, C, norm(E)}
                    end,
                D = await_down(Mon, Pid),
                {R, D};
            call_timeout ->
                try
                    gen_server:call(Pid, never_reply, 20)
                catch
                    C:E -> {exc, C, norm(E)}
                end
        end,
    stop_if_alive(Pid),
    Res;
run_op(call_mfa_dead, [Which, TargetKind]) ->
    Target =
        case TargetKind of
            unreg -> lynx_gs_unreg_name;
            dead ->
                {ok, P} = gen_server:start(?MODULE, {ok_val, #{val => 0, log => []}}, []),
                ok = gen_server:stop(P),
                P
        end,
    case Which of
        call2 -> gen_server:call(Target, ping);
        call3 -> gen_server:call(Target, ping, 100);
        stop1 -> gen_server:stop(Target);
        stop3 -> gen_server:stop(Target, custom, 100)
    end;
run_op(cast_and_info_order, []) ->
    {ok, Pid} = gen_server:start(?MODULE, {ok_val, #{val => 0, log => []}}, []),
    ok = gen_server:cast(Pid, {log, c1}),
    ok = gen_server:cast(Pid, {log, c2}),
    Pid ! {log, i1},
    ok = gen_server:cast(Pid, {log, c3}),
    Pid ! {log, i2},
    Log = gen_server:call(Pid, get_log),
    ok = gen_server:stop(Pid),
    ok = gen_server:cast(lynx_gs_unreg_name, ignored_cast),
    {length(Log), lists:sort(Log)};
run_op(cast_info_bad_returns, [Kind]) ->
    {ok, Pid} = gen_server:start(?MODULE, {ok_val, #{val => 0, log => []}}, []),
    Mon = monitor(process, Pid),
    case Kind of
        cast_bad -> ok = gen_server:cast(Pid, bad_return);
        info_bad -> Pid ! bad_return;
        cont_bad -> ok = gen_server:cast(Pid, {cont_bad});
        cast_stop -> ok = gen_server:cast(Pid, {stop, cast_stopped});
        info_stop -> Pid ! {stop, info_stopped}
    end,
    await_down(Mon, Pid);
run_op(integer_timeouts, [Source]) ->
    Self = self(),
    Res =
        case Source of
            init_zero ->
                {ok, Pid} = gen_server:start(?MODULE, {init_timeout, 0, Self}, []),
                Msg = await_timeout_msg(Pid),
                ok = gen_server:stop(Pid),
                Msg;
            call_zero ->
                {ok, Pid} = gen_server:start(?MODULE, {ok_val, #{val => 0, log => [], waiter => Self}}, []),
                ok = gen_server:call(Pid, {reply_timeout, 0}),
                Msg = await_timeout_msg(Pid),
                ok = gen_server:stop(Pid),
                Msg;
            cast_zero ->
                {ok, Pid} = gen_server:start(?MODULE, {ok_val, #{val => 0, log => [], waiter => Self}}, []),
                ok = gen_server:cast(Pid, {noreply_timeout, 0}),
                Msg = await_timeout_msg(Pid),
                ok = gen_server:stop(Pid),
                Msg;
            info_zero ->
                {ok, Pid} = gen_server:start(?MODULE, {ok_val, #{val => 0, log => [], waiter => Self}}, []),
                Pid ! {trigger_timeout, 0},
                Msg = await_timeout_msg(Pid),
                ok = gen_server:stop(Pid),
                Msg
        end,
    Res;
run_op(continue_paths, [Source]) ->
    Self = self(),
    InitState = #{val => 1, log => [], waiter => Self},
    {ok, Pid} =
        case Source of
            from_init ->
                gen_server:start(?MODULE, {init_continue, {chain, [a, b], InitState}}, []);
            _ ->
                gen_server:start(?MODULE, {ok_val, InitState}, [])
        end,
    case Source of
        from_init ->
            ok;
        from_call_reply ->
            replied = gen_server:call(Pid, {continue_reply, [c1, c2]});
        from_call_noreply ->
            ok = gen_server:call(Pid, {continue_noreply, [n1, n2]});
        from_cast ->
            ok = gen_server:cast(Pid, {continue_chain, [k1, k2]});
        from_info ->
            Pid ! {continue_chain, [m1, m2]};
        from_continue_stop ->
            ok = gen_server:cast(Pid, continue_stop)
    end,
    case Source of
        from_continue_stop ->
            Mon = monitor(process, Pid),
            await_down(Mon, Pid);
        _ ->
            Log = gen_server:call(Pid, get_log),
            ok = gen_server:stop(Pid),
            Log
    end;
run_op(stop_crash_in_terminate, []) ->
    {ok, Pid} = gen_server:start(?MODULE, {ok_val, #{val => 0, log => [], crash_term => true}}, []),
    Mon = monitor(process, Pid),
    StopRes =
        try
            gen_server:stop(Pid)
        catch
            C:R -> {exc, C, norm(R)}
        end,
    D = await_down(Mon, Pid),
    {StopRes, D};
run_op(sys_integration, []) ->
    {ok, Pid} = gen_server:start(?MODULE, {ok_val, #{val => 10, log => []}}, []),
    S0 = sys:get_state(Pid),
    S1 = sys:replace_state(Pid, fun(M) -> M#{val := maps:get(val, M) + 5} end),
    V1 = gen_server:call(Pid, get_val),
    {status, P, {module, Mod}, [_Dict, SysState, _, _, _]} = sys:get_status(Pid),
    ok = sys:suspend(Pid),
    SuspCall =
        try
            gen_server:call(Pid, get_val, 30)
        catch
            C:R -> {exc, C, norm(R)}
        end,
    ok = sys:change_code(Pid, ?MODULE, "v1", {set_val, 99}),
    ok = sys:resume(Pid),
    V2 = gen_server:call(Pid, get_val),
    ok = gen_server:stop(Pid),
    {maps:get(val, S0), maps:get(val, S1), V1, {P =:= Pid, Mod, SysState}, SuspCall, V2}.

start_helper(start, NameOpt, Arg) ->
    {ok, Pid} = start_raw(start, {NameOpt, Arg}),
    {start, Pid, none};
start_helper(start_link, NameOpt, Arg) ->
    {ok, Pid} = start_raw(start_link, {NameOpt, Arg}),
    {start_link, Pid, none};
start_helper(start_monitor, NameOpt, Arg) ->
    {ok, {Pid, Ref}} = start_raw(start_monitor, {NameOpt, Arg}),
    {start_monitor, Pid, Ref};
start_helper(gen_start_link, none, Arg) ->
    {ok, Pid} = gen:start(gen_server, link, ?MODULE, Arg, []),
    {gen_start_link, Pid, none};
start_helper(gen_start_monitor, {local, Name}, Arg) ->
    {ok, {Pid, Ref}} = gen:start(gen_server, monitor, {local, Name}, ?MODULE, Arg, []),
    {gen_start_monitor, Pid, Ref}.

start_raw(start, {none, Arg}) -> gen_server:start(?MODULE, Arg, []);
start_raw(start, {{local, N}, Arg}) -> gen_server:start({local, N}, ?MODULE, Arg, []);
start_raw(start, Arg) -> gen_server:start(?MODULE, Arg, []);
start_raw(start_link, {none, Arg}) -> gen_server:start_link(?MODULE, Arg, []);
start_raw(start_link, {{local, N}, Arg}) -> gen_server:start_link({local, N}, ?MODULE, Arg, []);
start_raw(start_link, Arg) -> gen_server:start_link(?MODULE, Arg, []);
start_raw(start_monitor, {none, Arg}) -> gen_server:start_monitor(?MODULE, Arg, []);
start_raw(start_monitor, {{local, N}, Arg}) -> gen_server:start_monitor({local, N}, ?MODULE, Arg, []);
start_raw(start_monitor, Arg) -> gen_server:start_monitor(?MODULE, Arg, []);
start_raw(gen_nolink, Arg) -> gen:start(gen_server, nolink, ?MODULE, Arg, []);
start_raw(gen_link, Arg) -> gen:start(gen_server, link, ?MODULE, Arg, []);
start_raw(gen_monitor, Arg) -> gen:start(gen_server, monitor, ?MODULE, Arg, []).

init({ok_val, Map}) ->
    {ok, Map};
init({init_timeout, Ms, Waiter}) ->
    {ok, #{val => 0, log => [], waiter => Waiter}, Ms};
init({init_continue, {chain, Items, Map}}) ->
    {ok, Map, {continue, {chain, Items}}};
init(ignore_me) ->
    ignore;
init({stop, Reason}) ->
    {stop, Reason};
init(bad_init) ->
    not_a_valid_init;
init({throw_me, Term}) ->
    throw(Term).

handle_continue({chain, []}, State) ->
    {noreply, State};
handle_continue({chain, [H | T]}, #{log := Log} = State) ->
    {noreply, State#{log => Log ++ [{cont, H}]}, {continue, {chain, T}}};
handle_continue({reply_chain, [H | T], From}, #{log := Log} = State) ->
    gen_server:reply(From, ok),
    {noreply, State#{log => Log ++ [{cont, H}]}, {continue, {chain, T}}};
handle_continue(stop_now, State) ->
    {stop, normal, State};
handle_continue(bad_cont, _State) ->
    bogus_cont.

handle_call(get_val, _From, #{val := V} = State) ->
    {reply, V, State};
handle_call(get_log, _From, #{log := L} = State) ->
    {reply, L, State};
handle_call({add, N}, _From, #{val := V} = State) ->
    NV = V + N,
    {reply, NV, State#{val := NV}};
handle_call({defer_add, N}, From, #{val := V} = State) ->
    NV = V + N,
    gen_server:reply(From, {deferred, NV}),
    {noreply, State#{val := NV}};
handle_call({stop_reply, R, Reply}, _From, State) ->
    {stop, R, Reply, State};
handle_call({stop_noreply, R}, _From, State) ->
    {stop, R, State};
handle_call(bad_return, _From, _State) ->
    bogus_call;
handle_call({exit_reason, R}, _From, State) ->
    exit(R),
    {reply, unreachable, State};
handle_call(never_reply, _From, State) ->
    {noreply, State};
handle_call({reply_timeout, Ms}, _From, State) ->
    {reply, ok, State, Ms};
handle_call({continue_reply, Items}, _From, State) ->
    {reply, replied, State, {continue, {chain, Items}}};
handle_call({continue_noreply, Items}, From, State) ->
    {noreply, State, {continue, {reply_chain, Items, From}}}.

handle_cast({log, Item}, #{log := Log} = State) ->
    {noreply, State#{log := Log ++ [Item]}};
handle_cast(bad_return, _State) ->
    bogus_cast;
handle_cast({cont_bad}, State) ->
    {noreply, State, {continue, bad_cont}};
handle_cast({stop, R}, State) ->
    {stop, R, State};
handle_cast({noreply_timeout, Ms}, State) ->
    {noreply, State, Ms};
handle_cast({continue_chain, Items}, State) ->
    {noreply, State, {continue, {chain, Items}}};
handle_cast(continue_stop, State) ->
    {noreply, State, {continue, stop_now}}.

handle_info(timeout, #{waiter := Waiter} = State) ->
    Waiter ! {server_timeout, self()},
    {noreply, State};
handle_info({log, Item}, #{log := Log} = State) ->
    {noreply, State#{log := Log ++ [Item]}};
handle_info(bad_return, _State) ->
    bogus_info;
handle_info({stop, R}, State) ->
    {stop, R, State};
handle_info({trigger_timeout, Ms}, State) ->
    {noreply, State, Ms};
handle_info({continue_chain, Items}, State) ->
    {noreply, State, {continue, {chain, Items}}}.

code_change(_OldVsn, State, {set_val, V}) ->
    {ok, State#{val := V}}.

terminate(_Reason, #{crash_term := true}) ->
    error(term_boom);
terminate(_Reason, _State) ->
    ok.

await_timeout_msg(Pid) ->
    receive
        {server_timeout, Pid} -> timed_out
    after 2000 -> no_timeout
    end.

await_down(Mon, Pid) ->
    receive
        {'DOWN', Mon, process, Pid, Reason} -> norm(Reason)
    after 2000 -> timeout
    end.

stop_if_alive(Pid) ->
    case is_process_alive(Pid) of
        true ->
            Mon = monitor(process, Pid),
            try gen_server:stop(Pid) catch _:_ -> exit(Pid, kill) end,
            await_down(Mon, Pid),
            ok;
        false ->
            ok
    end.

run_isolated(TrapExit, Fun) ->
    Parent = self(),
    {Pid, Ref} = spawn_monitor(fun() ->
        process_flag(trap_exit, TrapExit),
        Res =
            try
                {ok, Fun()}
            catch
                C:R -> {exc, C, norm(R)}
            end,
        Left = drain_msgs(),
        Parent ! {iso_done, self(), Res, Left}
    end),
    receive
        {iso_done, Pid, Res, Left} ->
            normal =
                receive
                    {'DOWN', Ref, process, Pid, R} -> R
                after 2000 -> timeout
                end,
            {Res, norm(Left)};
        {'DOWN', Ref, process, Pid, Reason} ->
            {killed, norm(Reason)}
    after 5000 ->
        exit(Pid, kill),
        receive
            {'DOWN', Ref, process, Pid, _} -> ok
        after 1000 -> ok
        end,
        timeout
    end.

drain_msgs() ->
    receive
        {'EXIT', P, R} -> [{'EXIT', P, R} | drain_msgs()];
        {'DOWN', _, _, _, _} = M -> [M | drain_msgs()]
    after 20 -> []
    end.

norm(P) when is_pid(P) -> pid;
norm(R) when is_reference(R) -> ref;
norm({error, {Reason, St}}) when is_list(St) orelse St =:= undefined ->
    {error, {norm(Reason), stack}};
norm({Reason, St}) when is_list(St) ->
    {norm(Reason), stack};
norm(L) when is_list(L) -> [norm(X) || X <- L];
norm(T) when is_tuple(T) -> list_to_tuple([norm(X) || X <- tuple_to_list(T)]);
norm(M) when is_map(M) -> maps:from_list([{norm(K), norm(V)} || {K, V} <- maps:to_list(M)]);
norm(X) -> X.
