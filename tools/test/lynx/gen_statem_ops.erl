% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(gen_statem_ops).

-export([observe/2]).
-export([callback_mode/0, init/1, idle/3, active/3, locked/3, terminate/3]).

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

run_op(start_named_and_dup, [Mode, Name]) ->
    undefined = whereis(Name),
    {ok, Pid} = start_sm(Mode, {local, Name}, {ok, self()}),
    Dup = start_sm(Mode, {local, Name}, {ok, self()}),
    RegMatch = (whereis(Name) =:= Pid),
    Pong = gen_statem:call(Name, ping),
    ok =
        case Mode of
            start -> gen_statem:stop(Name);
            start_link -> gen_statem:stop(Name, normal, 1000)
        end,
    undefined = whereis(Name),
    {RegMatch, Pong, norm(Dup), whereis(Name)};
run_op(init_outcomes, [Mode, Spec]) ->
    run_isolated(true, fun() ->
        norm(start_sm(Mode, none, Spec))
    end);
run_op(transitions_and_replies, []) ->
    {ok, Pid} = gen_statem:start(?MODULE, {ok, self()}, []),
    R1 = gen_statem:call(Pid, ping),
    R2 = gen_statem:call(Pid, single_action_reply),
    R3 = gen_statem:call(Pid, {go_active, defer}),
    ok = gen_statem:cast(Pid, {add, 7}),
    Pid ! {add_info, 3},
    R4 = gen_statem:call(Pid, lock),
    R5 = gen_statem:call(Pid, status),
    ok = gen_statem:cast(Pid, unlock),
    R6 = gen_statem:call(Pid, status),
    ok = gen_statem:stop(Pid),
    {R1, R2, R3, R4, R5, R6};
run_op(state_timeout_fires, [Source]) ->
    Self = self(),
    InitSpec =
        case Source of
            from_init -> {init_timeout, 20, Self};
            from_state -> {ok, Self}
        end,
    {ok, Pid} = gen_statem:start(?MODULE, InitSpec, []),
    case Source of
        from_init ->
            ok;
        from_state ->
            ok = gen_statem:call(Pid, {go_active_timeout, 20})
    end,
    Fired =
        receive
            {timeout_fired, StateName} -> {fired, StateName}
        after 2000 -> timeout
        end,
    Final = gen_statem:call(Pid, status),
    ok = gen_statem:stop(Pid),
    {Fired, Final};
run_op(state_timeout_cancelled, [Source]) ->
    Self = self(),
    InitSpec =
        case Source of
            from_init -> {init_timeout, 40, Self};
            from_state -> {ok, Self}
        end,
    {ok, Pid} = gen_statem:start(?MODULE, InitSpec, []),
    case Source of
        from_init ->
            ok;
        from_state ->
            ok = gen_statem:call(Pid, {go_active_timeout, 40})
    end,
    ok = gen_statem:cast(Pid, abort_to_locked),
    Status1 = gen_statem:call(Pid, status),
    NoFire =
        receive
            {timeout_fired, _} -> unexpected
        after 100 -> cancelled
        end,
    Status2 = gen_statem:call(Pid, status),
    ok = gen_statem:stop(Pid),
    {Status1, NoFire, Status2};
run_op(stop_callbacks, [Kind]) ->
    Self = self(),
    {ok, Pid} = gen_statem:start(?MODULE, {ok, Self}, []),
    Mon = monitor(process, Pid),
    Res =
        case Kind of
            stop_2 ->
                ok = gen_statem:cast(Pid, {stop, normal}),
                no_reply;
            stop_3 ->
                ok = gen_statem:cast(Pid, {stop_data, custom_r, 99}),
                no_reply;
            stop_and_reply_3 ->
                gen_statem:call(Pid, {stop_and_reply3, normal, farewell});
            stop_and_reply_4 ->
                gen_statem:call(Pid, {stop_and_reply4, custom_r, {bye, 42}, 77});
            stop_and_reply_single ->
                gen_statem:call(Pid, {stop_and_reply_single, normal, single_bye})
        end,
    Down =
        receive
            {'DOWN', Mon, process, Pid, DReason} -> DReason
        after 2000 -> timeout
        end,
    TermMsg =
        receive
            {terminated, TR, TState, TData} -> {TR, TState, TData}
        after 2000 -> no_term
        end,
    {Res, Down, TermMsg};
run_op(dead_and_error_mfa, [Which, TargetKind]) ->
    Target =
        case TargetKind of
            unreg -> lynx_gsm_unreg_name;
            dead ->
                {ok, P} = gen_statem:start(?MODULE, {ok, self()}, []),
                ok = gen_statem:stop(P),
                P
        end,
    case Which of
        call2 -> gen_statem:call(Target, ping);
        call3 -> gen_statem:call(Target, ping, 100);
        stop1 -> gen_statem:stop(Target);
        stop3 -> gen_statem:stop(Target, custom, 100);
        cast2 -> gen_statem:cast(Target, ping)
    end;
run_op(call_timeout, []) ->
    {ok, Pid} = gen_statem:start(?MODULE, {ok, self()}, []),
    Res =
        try
            gen_statem:call(Pid, never_reply, 20)
        catch
            C:R -> {exc, C, norm(R)}
        end,
    ok = gen_statem:stop(Pid),
    Res;
run_op(start_link_crash, []) ->
    run_isolated(true, fun() ->
        {ok, Pid} = gen_statem:start_link(?MODULE, {ok, self()}, []),
        ok = gen_statem:cast(Pid, crash),
        receive
            {'EXIT', Pid, Reason} -> norm(Reason)
        after 2000 -> timeout
        end
    end).

start_sm(start, none, Arg) -> gen_statem:start(?MODULE, Arg, []);
start_sm(start, NameOpt, Arg) -> gen_statem:start(NameOpt, ?MODULE, Arg, []);
start_sm(start_link, none, Arg) -> gen_statem:start_link(?MODULE, Arg, []);
start_sm(start_link, NameOpt, Arg) -> gen_statem:start_link(NameOpt, ?MODULE, Arg, []).

callback_mode() -> state_functions.

init({ok, Waiter}) ->
    {ok, idle, #{sum => 0, waiter => Waiter, timeouts => 0}};
init({init_timeout, Ms, Waiter}) ->
    {ok, active, #{sum => 0, waiter => Waiter, timeouts => 0}, [{state_timeout, Ms, fired}]};
init(ignore_me) ->
    ignore;
init({stop, Reason}) ->
    {stop, Reason};
init(bad_init) ->
    bogus_statem_init.

idle({call, From}, ping, Data) ->
    {next_state, idle, Data, [{reply, From, pong}]};
idle({call, From}, single_action_reply, Data) ->
    {next_state, idle, Data, {reply, From, single_ok}};
idle({call, From}, {go_active, defer}, Data) ->
    gen_statem:reply(From, active_deferred),
    {next_state, active, Data};
idle({call, From}, {go_active_timeout, Ms}, Data) ->
    {next_state, active, Data, [{reply, From, ok}, {state_timeout, Ms, fired}]};
idle({call, From}, status, Data) ->
    {next_state, idle, Data, [{reply, From, {idle, maps:get(sum, Data), maps:get(timeouts, Data)}}]};
idle({call, From}, never_reply, Data) ->
    _ = From,
    {next_state, idle, Data};
idle(cast, {stop, Reason}, _Data) ->
    {stop, Reason};
idle(cast, {stop_data, Reason, Val}, Data) ->
    {stop, Reason, Data#{sum := Val}};
idle(cast, crash, _Data) ->
    exit(statem_crash);
idle({call, From}, {stop_and_reply3, Reason, Reply}, Data) ->
    _ = Data,
    {stop_and_reply, Reason, [{reply, From, Reply}]};
idle({call, From}, {stop_and_reply4, Reason, Reply, Val}, Data) ->
    {stop_and_reply, Reason, [{reply, From, Reply}], Data#{sum := Val}};
idle({call, From}, {stop_and_reply_single, Reason, Reply}, Data) ->
    _ = Data,
    {stop_and_reply, Reason, {reply, From, Reply}}.

active(cast, {add, N}, #{sum := S} = Data) ->
    {next_state, active, Data#{sum := S + N}};
active(info, {add_info, N}, #{sum := S} = Data) ->
    {next_state, active, Data#{sum := S + N}};
active(cast, abort_to_locked, Data) ->
    {next_state, locked, Data};
active({call, From}, lock, Data) ->
    {next_state, locked, Data, [{reply, From, locked_ok}]};
active(state_timeout, fired, #{waiter := Waiter, timeouts := T} = Data) ->
    Waiter ! {timeout_fired, active},
    {next_state, idle, Data#{timeouts := T + 1}}.

locked({call, From}, status, Data) ->
    {next_state, locked, Data, [{reply, From, {locked, maps:get(sum, Data), maps:get(timeouts, Data)}}]};
locked(cast, unlock, Data) ->
    {next_state, idle, Data};
locked(state_timeout, _Msg, #{waiter := Waiter, timeouts := T} = Data) ->
    Waiter ! {timeout_fired, locked},
    {next_state, locked, Data#{timeouts := T + 1}}.

terminate(Reason, StateName, #{waiter := Waiter, sum := S}) ->
    Waiter ! {terminated, norm(Reason), StateName, S},
    ok.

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
        Parent ! {iso_done, self(), Res}
    end),
    receive
        {iso_done, Pid, Res} ->
            normal =
                receive
                    {'DOWN', Ref, process, Pid, R} -> R
                after 2000 -> timeout
                end,
            Res;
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
