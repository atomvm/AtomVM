% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(gen_event_ops).

-export([observe/2]).
-export([init/1, handle_event/2, terminate/2]).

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

run_op(start0, []) ->
    {ok, Pid} = gen_event:start(),
    Alive = is_process_alive(Pid),
    Stop = gen_event:stop(Pid),
    AfterStop = wait_stopped(Pid),
    {is_pid(Pid), Alive, Stop, AfterStop};
run_op(start2_named, [Name]) ->
    undefined = whereis(Name),
    {ok, Pid} = gen_event:start({local, Name}, []),
    Dup = gen_event:start({local, Name}, []),
    RegMatch = (whereis(Name) =:= Pid),
    ok = gen_event:stop(Name),
    ok = wait_stopped(Pid),
    undefined = whereis(Name),
    {RegMatch, norm(Dup), whereis(Name)};
run_op(start_link0, []) ->
    run_isolated(false, fun() ->
        {ok, Pid} = gen_event:start_link(),
        {links, Links} = process_info(Pid, links),
        Self = self(),
        unlink(Pid),
        ok = gen_event:stop(Pid),
        ok = wait_stopped(Pid),
        {is_pid(Pid), Links =:= [Self]}
    end);
run_op(start_link2_named, [Name]) ->
    undefined = whereis(Name),
    {ok, Pid} = gen_event:start_link({local, Name}, []),
    RegMatch = (whereis(Name) =:= Pid),
    ok = gen_event:stop(Name),
    ok = wait_stopped(Pid),
    undefined = whereis(Name),
    {RegMatch, whereis(Name)};
run_op(add_handler_errors, []) ->
    {ok, Pid} = gen_event:start(),
    R1 = gen_event:add_handler(Pid, gen_event_aux, {error, bad_init}),
    R2 = gen_event:add_handler(Pid, gen_event_aux, {throw, boom_init}),
    ok = gen_event:stop(Pid),
    ok = wait_stopped(Pid),
    {R1, R2};
run_op(notify_and_sync_order, [Evs]) ->
    Self = self(),
    {ok, Pid} = gen_event:start(),
    ok = gen_event:add_handler(Pid, ?MODULE, {Self, []}),
    ok = gen_event:add_handler(Pid, gen_event_aux, {ok, Self}),
    lists:foreach(
        fun({Kind, Ev}) ->
            case Kind of
                notify -> ok = gen_event:notify(Pid, {record, Ev});
                sync -> ok = gen_event:sync_notify(Pid, {record, Ev})
            end
        end,
        Evs
    ),
    %% Sync barrier guarantees all async notifies preceding it were handled
    ok = gen_event:sync_notify(Pid, noop),
    EventsSeen = collect_events(),
    ok = gen_event:stop(Pid),
    ok = wait_stopped(Pid),
    Terms = collect_terminates(),
    {EventsSeen, Terms};
run_op(delete_handler_cases, []) ->
    Self = self(),
    {ok, Pid} = gen_event:start(),
    Missing1 = gen_event:delete_handler(Pid, ?MODULE, cleanup),
    ok = gen_event:add_handler(Pid, ?MODULE, {Self, []}),
    ok = gen_event:sync_notify(Pid, {record, a}),
    DelOk = gen_event:delete_handler(Pid, ?MODULE, {ret, custom_val}),
    Missing2 = gen_event:delete_handler(Pid, ?MODULE, cleanup),
    ok = gen_event:add_handler(Pid, ?MODULE, {Self, []}),
    DelThrow = gen_event:delete_handler(Pid, ?MODULE, throw_term),
    Missing3 = gen_event:delete_handler(Pid, ?MODULE, cleanup),
    ok = gen_event:stop(Pid),
    ok = wait_stopped(Pid),
    {Missing1, DelOk, Missing2, DelThrow, Missing3, collect_terminates()};
run_op(handle_event_removal, [Mode]) ->
    Self = self(),
    {ok, Pid} = gen_event:start(),
    ok = gen_event:add_handler(Pid, ?MODULE, {Self, []}),
    ok = gen_event:add_handler(Pid, gen_event_aux, {ok, Self}),
    ok = gen_event:sync_notify(Pid, Mode),
    %% Confirm remaining aux handler still receives events while primary was removed
    ok = gen_event:sync_notify(Pid, {record, after_mode}),
    DelAfter = gen_event:delete_handler(Pid, ?MODULE, after_check),
    ok = gen_event:stop(Pid),
    ok = wait_stopped(Pid),
    {DelAfter, collect_events(), collect_terminates()};
run_op(stop_dead_and_unreg, [Unreg]) ->
    {ok, Pid} = gen_event:start(),
    ok = gen_event:stop(Pid),
    ok = wait_stopped(Pid),
    DeadStop =
        try
            gen_event:stop(Pid)
        catch
            C1:R1 -> {exc, C1, R1}
        end,
    UnregStop =
        try
            gen_event:stop(Unreg)
        catch
            C2:R2 -> {exc, C2, R2}
        end,
    {DeadStop, UnregStop}.

%% callbacks for ?MODULE
init({Parent, InitEvents}) ->
    {ok, {Parent, InitEvents}}.

handle_event({record, Tag}, {Parent, Events}) ->
    Parent ! {main_event, Tag},
    {ok, {Parent, [Tag | Events]}};
handle_event(noop, State) ->
    {ok, State};
handle_event(remove_handler, _State) ->
    remove_handler;
handle_event(bad_return, _State) ->
    bogus_handler_return;
handle_event(do_throw, _State) ->
    throw(handler_threw);
handle_event(do_exit, _State) ->
    exit(handler_exited);
handle_event(do_error, _State) ->
    error(handler_errored).

terminate({ret, Val}, {Parent, Events}) ->
    Parent ! {main_terminated, {ret, Val}, lists:reverse(Events)},
    Val;
terminate(throw_term, _State) ->
    throw(terminate_threw);
terminate(Arg, {Parent, Events}) ->
    Parent ! {main_terminated, norm(Arg), lists:reverse(Events)},
    ok.

wait_stopped(Pid) ->
    Mon = monitor(process, Pid),
    receive
        {'DOWN', Mon, process, Pid, _} -> ok
    after 2000 -> error(wait_stopped_timeout)
    end.

collect_events() ->
    receive
        {aux_event, Tag} -> [{aux, Tag} | collect_events()];
        {main_event, Tag} -> [{main, Tag} | collect_events()]
    after 0 -> []
    end.

collect_terminates() ->
    receive
        {aux_terminated, Arg, Evs} -> [{aux_term, norm(Arg), Evs} | collect_terminates()];
        {main_terminated, Arg, Evs} -> [{main_term, norm(Arg), Evs} | collect_terminates()]
    after 0 -> []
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
norm({error, {'EXIT', {Reason, St}}}) when is_list(St) orelse St =:= undefined ->
    {error, {'EXIT', {norm(Reason), stack}}};
norm(L) when is_list(L) -> [norm(X) || X <- L];
norm(T) when is_tuple(T) -> list_to_tuple([norm(X) || X <- tuple_to_list(T)]);
norm(M) when is_map(M) -> maps:from_list([{norm(K), norm(V)} || {K, V} <- maps:to_list(M)]);
norm(X) -> X.
