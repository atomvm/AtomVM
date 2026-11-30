% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(supervisor_ops).

-export([observe/2]).
-export([init/1, child_start/1]).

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

run_op(start_and_named, [Named]) ->
    run_isolated(true, fun() ->
        Name =
            case Named of
                unnamed -> none;
                A -> A
            end,
        {ok, Sup} =
            case Name of
                none -> supervisor:start_link(?MODULE, empty);
                _ ->
                    undefined = whereis(Name),
                    supervisor:start_link({local, Name}, ?MODULE, empty)
            end,
        Dup =
            case Name of
                none -> no_dup;
                _ -> norm(supervisor:start_link({local, Name}, ?MODULE, empty))
            end,
        Which = supervisor:which_children(Sup),
        Count = supervisor:count_children(Sup),
        ok = stop_sup(Sup),
        NameCleared =
            case Name of
                none -> true;
                _ -> whereis(Name) =:= undefined
            end,
        {Which, Count, Dup, NameCleared}
    end);
run_op(init_variants, [Variant]) ->
    run_isolated(true, fun() ->
        Self = self(),
        case Variant of
            ignore ->
                supervisor:start_link(?MODULE, ignore);
            bad_return ->
                supervisor:start_link(?MODULE, bad_return);
            failed_cleanup ->
                Reg = lynx_sup_cleanup_reg,
                undefined = whereis(Reg),
                Res = supervisor:start_link(?MODULE, {failed_cleanup, Reg}),
                Cleared = (whereis(Reg) =:= undefined),
                {norm(Res), Cleared};
            {Style, Restart} ->
                {ok, Sup} = supervisor:start_link(?MODULE, {Style, Restart, Self}),
                C1 = await_child_start(c1),
                Which = norm(supervisor:which_children(Sup)),
                Count = supervisor:count_children(Sup),
                ok = stop_sup(Sup),
                {is_pid(C1), Which, Count}
        end
    end);
run_op(start_child_outcomes, [Kind]) ->
    run_isolated(true, fun() ->
        Self = self(),
        {ok, Sup} = supervisor:start_link(?MODULE, empty),
        R =
            case Kind of
                worker_with_info ->
                    supervisor:start_child(Sup, #{
                        id => cw, start => {?MODULE, child_start, [{info, Self, cw, tag1}]},
                        restart => permanent, shutdown => brutal_kill
                    });
                perm_ignore_dup ->
                    R1 = supervisor:start_child(Sup, #{
                        id => cp, start => {?MODULE, child_start, [ignore]},
                        restart => permanent, shutdown => brutal_kill
                    }),
                    R2 = supervisor:start_child(Sup, #{
                        id => cp, start => {?MODULE, child_start, [ignore]},
                        restart => permanent, shutdown => brutal_kill
                    }),
                    {R1, R2};
                temp_ignore ->
                    supervisor:start_child(Sup, #{
                        id => ct, start => {?MODULE, child_start, [ignore]},
                        restart => temporary, shutdown => brutal_kill
                    });
                already_started ->
                    {ok, _} = supervisor:start_child(Sup, #{
                        id => ca, start => {?MODULE, child_start, [{worker, Self, ca}]},
                        restart => permanent, shutdown => brutal_kill
                    }),
                    supervisor:start_child(Sup, #{
                        id => ca, start => {?MODULE, child_start, [{worker, Self, ca}]},
                        restart => permanent, shutdown => brutal_kill
                    });
                {start_err, ErrMode} ->
                    case supervisor:start_child(Sup, #{
                        id => ce, start => {?MODULE, child_start, [ErrMode]},
                        restart => permanent, shutdown => brutal_kill
                    }) of
                        {error, {Reason, Spec}} when is_tuple(Spec) orelse is_map(Spec) ->
                            {err_2tuple, norm(Reason)}
                    end;
                sub_supervisor ->
                    supervisor:start_child(Sup, #{
                        id => sub_s, start => {supervisor, start_link, [?MODULE, empty]},
                        restart => permanent, shutdown => infinity, type => supervisor
                    })
            end,
        Which = norm(supervisor:which_children(Sup)),
        Count = supervisor:count_children(Sup),
        ok = stop_sup(Sup),
        {norm(R), Which, Count}
    end);
run_op(child_lifecycle, []) ->
    run_isolated(true, fun() ->
        Self = self(),
        {ok, Sup} = supervisor:start_link(?MODULE, empty),
        {ok, C1} = supervisor:start_child(Sup, #{
            id => w1, start => {?MODULE, child_start, [{worker, Self, w1}]},
            restart => permanent, shutdown => brutal_kill, type => worker
        }),
        C1 = await_child_start(w1),
        RestartRunning = supervisor:restart_child(Sup, w1),
        DeleteRunning = supervisor:delete_child(Sup, w1),
        TermMissing = supervisor:terminate_child(Sup, missing_id),
        RestartMissing = supervisor:restart_child(Sup, missing_id),
        DeleteMissing = supervisor:delete_child(Sup, missing_id),
        ok = supervisor:terminate_child(Sup, w1),
        TermAgain = supervisor:terminate_child(Sup, w1),
        WStopped = norm(supervisor:which_children(Sup)),
        CStopped = supervisor:count_children(Sup),
        {ok, C2} = supervisor:restart_child(Sup, w1),
        C2 = await_child_start(w1),
        ok = supervisor:terminate_child(Sup, w1),
        ok = supervisor:delete_child(Sup, w1),
        WDeleted = supervisor:which_children(Sup),
        ok = stop_sup(Sup),
        {
            RestartRunning, DeleteRunning, TermMissing, RestartMissing, DeleteMissing,
            TermAgain, WStopped, CStopped, C1 =/= C2, WDeleted
        }
    end);
run_op(restart_policy, [Policy, ExitReason]) ->
    run_isolated(true, fun() ->
        Self = self(),
        {ok, Sup} = supervisor:start_link(?MODULE, empty),
        {ok, C1} = supervisor:start_child(Sup, #{
            id => c1, start => {?MODULE, child_start, [{worker, Self, c1}]},
            restart => Policy, shutdown => brutal_kill, type => worker
        }),
        C1 = await_child_start(c1),
        Mon = monitor(process, C1),
        C1 ! {exit_with, ExitReason},
        receive {'DOWN', Mon, process, C1, _} -> ok after 2000 -> error(no_down) end,
        ExpectedRestart =
            case Policy of
                permanent -> true;
                temporary -> false;
                transient ->
                    not (ExitReason =:= normal orelse ExitReason =:= shutdown
                         orelse (is_tuple(ExitReason) andalso tuple_size(ExitReason) =:= 2
                                 andalso element(1, ExitReason) =:= shutdown))
            end,
        case ExpectedRestart of
            true ->
                C2 = await_child_start(c1),
                Which = norm(supervisor:which_children(Sup)),
                Count = supervisor:count_children(Sup),
                ok = stop_sup(Sup),
                {restarted, C2 =/= C1, Which, Count};
            false ->
                wait_until_inactive_or_deleted(Sup, c1, Policy, 40),
                Which = norm(supervisor:which_children(Sup)),
                Count = supervisor:count_children(Sup),
                Del = supervisor:delete_child(Sup, c1),
                ok = stop_sup(Sup),
                {not_restarted, Which, Count, Del}
        end
    end);
run_op(one_for_all_cascade, [KillWhich]) ->
    run_isolated(true, fun() ->
        Self = self(),
        {ok, Sup} = supervisor:start_link(?MODULE, {one_for_all_mix, Self}),
        Perm1 = await_child_start(perm),
        Trans1 = await_child_start(trans),
        Temp1 = await_child_start(temp),
        case KillWhich of
            kill_perm ->
                M1 = monitor(process, Perm1),
                M2 = monitor(process, Trans1),
                M3 = monitor(process, Temp1),
                Perm1 ! {exit_with, crash},
                receive {'DOWN', M1, process, Perm1, _} -> ok after 2000 -> error(m1) end,
                receive {'DOWN', M2, process, Trans1, _} -> ok after 2000 -> error(m2) end,
                receive {'DOWN', M3, process, Temp1, _} -> ok after 2000 -> error(m3) end,
                Perm2 = await_child_start(perm),
                Trans2 = await_child_start(trans),
                NoTemp =
                    receive
                        {child_started, temp, _} -> unexpected
                    after 40 -> no_temp_restart
                    end,
                Which = norm(supervisor:which_children(Sup)),
                Count = supervisor:count_children(Sup),
                ok = stop_sup(Sup),
                {Perm2 =/= Perm1, Trans2 =/= Trans1, NoTemp, Which, Count};
            shutdown_trans ->
                M = monitor(process, Trans1),
                Trans1 ! {exit_with, shutdown},
                receive {'DOWN', M, process, Trans1, _} -> ok after 2000 -> error(mt) end,
                wait_until_inactive_or_deleted(Sup, trans, transient, 40),
                PermAlive = is_process_alive(Perm1),
                TempAlive = is_process_alive(Temp1),
                Which = norm(supervisor:which_children(Sup)),
                Count = supervisor:count_children(Sup),
                ok = stop_sup(Sup),
                {PermAlive, TempAlive, Which, Count}
        end
    end);
run_op(max_intensity_shutdown, [Intensity]) ->
    run_isolated(true, fun() ->
        Self = self(),
        {ok, Sup} = supervisor:start_link(?MODULE, {intensity_test, Intensity, Self}),
        SupMon = monitor(process, Sup),
        C1 = await_child_start(iw),
        crash_n_times(C1, Intensity + 1),
        SupDown =
            receive
                {'DOWN', SupMon, process, Sup, R} -> R
            after 2000 -> timeout
            end,
        SupDown
    end).

crash_n_times(_Pid, 0) ->
    ok;
crash_n_times(Pid, N) ->
    M = monitor(process, Pid),
    Pid ! {exit_with, crash},
    receive {'DOWN', M, process, Pid, _} -> ok after 2000 -> error(no_crash_down) end,
    case N of
        1 -> ok;
        _ ->
            Next = await_child_start(iw),
            crash_n_times(Next, N - 1)
    end.

init(empty) ->
    {ok, {#{strategy => one_for_one, intensity => 5, period => 60}, []}};
init(ignore) ->
    ignore;
init(bad_return) ->
    bogus_sup_init;
init({failed_cleanup, Reg}) ->
    {ok, {#{strategy => one_for_one, intensity => 1, period => 5}, [
        #{id => good, start => {?MODULE, child_start, [{reg, Reg}]},
          restart => permanent, shutdown => brutal_kill},
        #{id => bad, start => {?MODULE, child_start, [{error, bad_child}]},
          restart => permanent, shutdown => brutal_kill}
    ]}};
init({tuple_style, Restart, Parent}) ->
    {ok, {{one_for_one, 5, 60}, [
        {c1, {?MODULE, child_start, [{worker, Parent, c1}]}, Restart, brutal_kill, worker, [?MODULE]}
    ]}};
init({map_style, Restart, Parent}) ->
    {ok, {#{strategy => one_for_one, intensity => 5, period => 60}, [
        #{id => c1, start => {?MODULE, child_start, [{worker, Parent, c1}]},
          restart => Restart, shutdown => brutal_kill}
    ]}};
init({one_for_all_mix, Parent}) ->
    {ok, {#{strategy => one_for_all, intensity => 5, period => 60}, [
        #{id => perm, start => {?MODULE, child_start, [{worker, Parent, perm}]},
          restart => permanent, shutdown => brutal_kill},
        #{id => trans, start => {?MODULE, child_start, [{worker, Parent, trans}]},
          restart => transient, shutdown => brutal_kill},
        #{id => temp, start => {?MODULE, child_start, [{worker, Parent, temp}]},
          restart => temporary, shutdown => brutal_kill}
    ]}};
init({intensity_test, Intensity, Parent}) ->
    {ok, {#{strategy => one_for_one, intensity => Intensity, period => 60}, [
        #{id => iw, start => {?MODULE, child_start, [{worker, Parent, iw}]},
          restart => permanent, shutdown => brutal_kill}
    ]}}.

child_start(ignore) ->
    ignore;
child_start({error, Reason}) ->
    {error, Reason};
child_start(bad_ret) ->
    not_valid_child;
child_start(raise_err) ->
    error(child_crashed);
child_start({reg, Name}) ->
    Pid = spawn_link(fun() ->
        true = register(Name, self()),
        receive
            stop -> ok
        end
    end),
    {ok, Pid};
child_start({info, Parent, Tag, Info}) ->
    Pid = spawn_link(fun() ->
        Parent ! {child_started, Tag, self()},
        receive
            {exit_with, R} -> exit(R);
            stop -> ok
        end
    end),
    {ok, Pid, Info};
child_start({worker, Parent, Tag}) ->
    Pid = spawn_link(fun() ->
        Parent ! {child_started, Tag, self()},
        receive
            {exit_with, R} -> exit(R);
            stop -> ok
        end
    end),
    {ok, Pid}.

await_child_start(Tag) ->
    receive
        {child_started, Tag, Pid} -> Pid
    after 2000 -> error({child_start_timeout, Tag})
    end.

wait_until_inactive_or_deleted(_Sup, _Id, _Policy, 0) ->
    ok;
wait_until_inactive_or_deleted(Sup, Id, Policy, N) ->
    Which = supervisor:which_children(Sup),
    Done =
        case {Policy, lists:keyfind(Id, 1, Which)} of
            {temporary, false} -> true;
            {transient, {Id, undefined, _, _}} -> true;
            _ -> false
        end,
    case Done of
        true -> ok;
        false ->
            timer:sleep(5),
            wait_until_inactive_or_deleted(Sup, Id, Policy, N - 1)
    end.

stop_sup(Sup) ->
    Mon = monitor(process, Sup),
    unlink(Sup),
    exit(Sup, shutdown),
    receive
        {'DOWN', Mon, process, Sup, _} -> ok
    after 2000 -> error(stop_sup_timeout)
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
norm({'EXIT', {Reason, St}}) when is_list(St) orelse St =:= undefined ->
    {'EXIT', norm(Reason)};
norm(L) when is_list(L) -> [norm(X) || X <- L];
norm(T) when is_tuple(T) -> list_to_tuple([norm(X) || X <- tuple_to_list(T)]);
norm(M) when is_map(M) -> maps:from_list([{norm(K), norm(V)} || {K, V} <- maps:to_list(M)]);
norm(X) -> X.
