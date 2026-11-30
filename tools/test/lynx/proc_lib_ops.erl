% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(proc_lib_ops).

-export([observe/2]).
-export([
    spawn_worker/2,
    start_ack2/2,
    start_ack1/1,
    start_fail2/2,
    start_fail3/2,
    start_crash/1,
    start_hang/1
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

run_op(spawn1, [Val]) ->
    Self = self(),
    Pid = proc_lib:spawn(fun() -> spawn_worker(Self, Val) end),
    {Anc, IC, Links} = await_worker(Pid, Self),
    {Anc, is_tuple(IC) andalso tuple_size(IC) =:= 3, Links};
run_op(spawn3, [Val]) ->
    Self = self(),
    Pid = proc_lib:spawn(?MODULE, spawn_worker, [Self, Val]),
    await_worker(Pid, Self);
run_op(spawn_link1, [Val]) ->
    Self = self(),
    Pid = proc_lib:spawn_link(fun() -> spawn_worker(Self, Val) end),
    {Anc, IC, Links} = await_worker(Pid, Self),
    {Anc, is_tuple(IC) andalso tuple_size(IC) =:= 3, Links};
run_op(spawn_link3, [Val]) ->
    Self = self(),
    Pid = proc_lib:spawn_link(?MODULE, spawn_worker, [Self, Val]),
    await_worker(Pid, Self);
run_op(ancestors_inherited, [Tag]) ->
    Parent = self(),
    run_isolated(false, fun() ->
        Dummy = spawn(fun() ->
            receive
                stop -> ok
            end
        end),
        put('$ancestors', [Dummy]),
        Self = self(),
        {ok, IC, Anc} = proc_lib:start(?MODULE, start_ack2, [Self, Tag]),
        Child = receive_child(Self),
        stop_child(Child),
        Dummy ! stop,
        erase('$ancestors'),
        {IC, [X =:= Dummy || X <- tl(Anc)], hd(Anc) =:= Self, Anc =:= [Self, Dummy], Parent =/= Self}
    end);
run_op(start3_ack2, [Tag]) ->
    Self = self(),
    {ok, IC, Anc} = proc_lib:start(?MODULE, start_ack2, [Self, Tag]),
    Child = receive_child(Self),
    Alive = is_process_alive(Child),
    {links, Links} = process_info(Child, links),
    stop_child(Child),
    {{ok, IC, Anc =:= [Self | parent_ancestors()]}, Alive, Links};
run_op(start3_ack1, [Tag]) ->
    Self = self(),
    Ret = proc_lib:start(?MODULE, start_ack1, [Self]),
    Child = receive_child(Self),
    stop_child(Child),
    {Tag, Ret};
run_op(start4_timeout, [Ms]) ->
    proc_lib:start(?MODULE, start_hang, [self()], Ms);
run_op(start5_link, [Tag]) ->
    run_isolated(false, fun() ->
        Self = self(),
        {ok, IC, Anc} = proc_lib:start(?MODULE, start_ack2, [Self, Tag], infinity, [link]),
        Child = receive_child(Self),
        {links, Links} = process_info(Child, links),
        unlink(Child),
        stop_child(Child),
        {{ok, IC, Anc =:= [Self]}, Links =:= [Self]}
    end);
run_op(start5_bad_monitor, [Opt]) ->
    proc_lib:start(?MODULE, start_hang, [self()], infinity, [Opt]);
run_op(start_link3_ack2, [Tag]) ->
    run_isolated(false, fun() ->
        Self = self(),
        {ok, IC, Anc} = proc_lib:start_link(?MODULE, start_ack2, [Self, Tag]),
        Child = receive_child(Self),
        {links, Links} = process_info(Child, links),
        unlink(Child),
        stop_child(Child),
        {{ok, IC, Anc =:= [Self]}, Links =:= [Self]}
    end);
run_op(start_link3_ack1, [Tag]) ->
    run_isolated(false, fun() ->
        Self = self(),
        Ret = proc_lib:start_link(?MODULE, start_ack1, [Self]),
        Child = receive_child(Self),
        unlink(Child),
        stop_child(Child),
        {Tag, Ret}
    end);
run_op(start_link4_timeout, [Ms]) ->
    run_isolated(false, fun() ->
        proc_lib:start_link(?MODULE, start_hang, [self()], Ms)
    end);
run_op(start_link5_bad_monitor, [Opt]) ->
    proc_lib:start_link(?MODULE, start_hang, [self()], infinity, [Opt]);
run_op(start_link_init_fail2, [Ret]) ->
    run_isolated(true, fun() ->
        proc_lib:start_link(?MODULE, start_fail2, [Ret, {exit, normal}])
    end);
run_op(start_link_init_fail3, [Ret]) ->
    run_isolated(true, fun() ->
        proc_lib:start_link(?MODULE, start_fail3, [Ret, {exit, normal}])
    end);
run_op(start_link_crash, [Spec]) ->
    run_isolated(true, fun() ->
        norm(proc_lib:start_link(?MODULE, start_crash, [Spec]))
    end);
run_op(start_monitor3_ack, [Tag]) ->
    Self = self(),
    {{ok, IC, Anc}, MonRef} = proc_lib:start_monitor(?MODULE, start_ack2, [Self, Tag]),
    Child = receive_child(Self),
    stop_child(Child),
    Down =
        receive
            {'DOWN', MonRef, process, Child, Reason} -> Reason
        after 2000 -> timeout
        end,
    {{ok, IC, Anc =:= [Self | parent_ancestors()]}, is_reference(MonRef), Down};
run_op(start_monitor_init_fail2, [Ret]) ->
    run_isolated(true, fun() ->
        {Res, MonRef} = proc_lib:start_monitor(?MODULE, start_fail2, [Ret, {exit, normal}]),
        Down =
            receive
                {'DOWN', MonRef, process, _, R} -> R
            after 2000 -> timeout
            end,
        {Res, is_reference(MonRef), Down}
    end);
run_op(start_monitor_init_fail3, [Ret]) ->
    run_isolated(true, fun() ->
        {Res, MonRef} = proc_lib:start_monitor(?MODULE, start_fail3, [Ret, {exit, normal}]),
        Down =
            receive
                {'DOWN', MonRef, process, _, R} -> R
            after 2000 -> timeout
            end,
        {Res, is_reference(MonRef), Down}
    end);
run_op(start_monitor_crash, [Spec]) ->
    run_isolated(true, fun() ->
        {Res, MonRef} = proc_lib:start_monitor(?MODULE, start_crash, [Spec]),
        Down =
            receive
                {'DOWN', MonRef, process, _, R} -> R
            after 2000 -> timeout
            end,
        norm({Res, is_reference(MonRef), Down})
    end);
run_op(start_monitor4_timeout, [Ms]) ->
    run_isolated(true, fun() ->
        {Res, MonRef} = proc_lib:start_monitor(?MODULE, start_hang, [self()], Ms),
        Down =
            receive
                {'DOWN', MonRef, process, _, R} -> R
            after 2000 -> timeout
            end,
        {Res, is_reference(MonRef), Down}
    end);
run_op(start_monitor5_link_timeout, [Ms]) ->
    run_isolated(false, fun() ->
        {Res, MonRef} = proc_lib:start_monitor(?MODULE, start_hang, [self()], Ms, [link]),
        Down =
            receive
                {'DOWN', MonRef, process, _, R} -> R
            after 2000 -> timeout
            end,
        {Res, is_reference(MonRef), Down}
    end);
run_op(start_monitor5_bad_monitor, [Opt]) ->
    proc_lib:start_monitor(?MODULE, start_hang, [self()], infinity, [Opt]).

spawn_worker(Parent, Val) ->
    {links, Links} = process_info(self(), links),
    Parent ! {worker_info, self(), get('$ancestors'), get('$initial_call'), Links, Val},
    ok.

start_ack2(Parent, Tag) ->
    Parent ! {child_pid, self()},
    proc_lib:init_ack(Parent, {ok, get('$initial_call'), get('$ancestors')}),
    receive
        {stop, From} -> From ! {stopped, self(), Tag}
    end.

start_ack1(Parent) ->
    Parent ! {child_pid, self()},
    proc_lib:init_ack({ok, ack1_done}),
    receive
        {stop, From} -> From ! {stopped, self(), ok}
    end.

start_fail2(Ret, Exc) ->
    proc_lib:init_fail(Ret, Exc).

start_fail3(Ret, Exc) ->
    [Parent | _] = get('$ancestors'),
    proc_lib:init_fail(Parent, Ret, Exc).

start_crash({Class, Reason, Stack}) ->
    erlang:raise(Class, Reason, Stack).

start_hang(_Parent) ->
    receive
        quit -> ok
    end.

await_worker(Pid, Self) ->
    Mon = monitor(process, Pid),
    {Anc, IC, Links} =
        receive
            {worker_info, Pid, A, I, L, _V} -> {A, I, L}
        after 2000 -> error(worker_timeout)
        end,
    receive
        {'DOWN', Mon, process, Pid, normal} -> ok
    after 2000 -> error(down_timeout)
    end,
    {Anc =:= [Self | parent_ancestors()], IC, [P =:= Self || P <- Links]}.

parent_ancestors() ->
    case get('$ancestors') of
        undefined -> [];
        L when is_list(L) -> L
    end.

receive_child(Self) ->
    receive
        {child_pid, P} -> P
    after 2000 ->
        error({no_child_pid, Self})
    end.

stop_child(Child) ->
    Mon = monitor(process, Child),
    Child ! {stop, self()},
    receive
        {stopped, Child, _} -> ok
    after 2000 -> error(stop_timeout)
    end,
    receive
        {'DOWN', Mon, process, Child, normal} -> ok
    after 2000 -> error(down_timeout)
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
        Leftover = drain_mailbox(),
        Parent ! {iso_done, self(), Res, Leftover}
    end),
    receive
        {iso_done, Pid, Res, Leftover} ->
            normal =
                receive
                    {'DOWN', Ref, process, Pid, Reason} -> Reason
                after 2000 -> timeout
                end,
            {Res, norm(Leftover)};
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

drain_mailbox() ->
    receive
        Msg -> [Msg | drain_mailbox()]
    after 30 -> []
    end.

norm(P) when is_pid(P) -> pid;
norm(R) when is_reference(R) -> ref;
norm({error, {Reason, St}}) when is_list(St) orelse St =:= undefined ->
    {error, {norm(Reason), stack}};
norm({error, {error, Reason, St}}) when is_list(St) ->
    {error, {error, norm(Reason), stack}};
norm(L) when is_list(L) -> [norm(X) || X <- L];
norm(T) when is_tuple(T) -> list_to_tuple([norm(X) || X <- tuple_to_list(T)]);
norm(M) when is_map(M) -> maps:from_list([{norm(K), norm(V)} || {K, V} <- maps:to_list(M)]);
norm(X) -> X.
