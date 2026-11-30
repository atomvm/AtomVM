%
% This file is part of AtomVM.
%
% Copyright 2022 Fred Dushin <fred@dushin.net>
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

-module(test_supervisor).

-export([start/0, test/0, init/1, start_link/1, child_start/1]).

start() ->
    ok = test().

test() ->
    ok = test_basic_supervisor(),
    ok = test_map_supervisor(),
    ok = test_start_child(),
    ok = test_start_child_ping_pong(),
    ok = test_supervisor_order(),
    ok = test_terminate_delete_child(),
    ok = test_terminate_timeout(),
    ok = test_which_children(),
    ok = test_count_children(),
    ok = test_one_for_all(),
    ok = test_crash_limits(),
    ok = try_again_restart(),
    ok = try_again_restart_shutdown(),
    ok = try_again_one_for_all(),
    ok = test_failed_child_cleanup_releases_names(),
    ok = test_forged_restart_message(),
    ok = test_restart_survives_messages_one_for_all(),
    ok = test_retry_survives_messages_one_for_one(),
    ok = test_init_ignore(),
    ok = test_transient_shutdown_and_normal_kept(),
    ok = test_temporary_ignore_not_kept(),
    ok.

test_basic_supervisor() ->
    {ok, SupPid} = supervisor:start_link(?MODULE, {test_basic_supervisor, self()}),
    ok = test_ping_pong(SupPid).

test_map_supervisor() ->
    {ok, SupPid} = supervisor:start_link(?MODULE, {test_map_supervisor, self()}),
    ok = test_ping_pong(SupPid).

test_start_child_ping_pong() ->
    {ok, SupPid} = supervisor:start_link(?MODULE, {test_no_child, self()}),
    supervisor:start_child(SupPid, #{
        id => test_child,
        start => {ping_pong_server, start_link, [self()]},
        restart => transient,
        shutdown => brutal_kill,
        type => worker,
        modules => [
            ping_pong_server
        ]
    }),
    ok = test_ping_pong(SupPid).

test_start_child() ->
    {ok, SupPid} = supervisor:start_link(?MODULE, {test_no_child, self()}),
    {ok, undefined} = supervisor:start_child(SupPid, #{
        id => child_ignore, start => {?MODULE, child_start, [ignore]}
    }),
    {error, already_present} = supervisor:start_child(SupPid, #{
        id => child_ignore, start => {?MODULE, child_start, [ignore]}
    }),
    {ok, Pid} = supervisor:start_child(SupPid, #{
        id => child_start, start => {?MODULE, child_start, [start]}
    }),
    {error, {already_started, Pid}} = supervisor:start_child(SupPid, #{
        id => child_start, start => {?MODULE, child_start, [start]}
    }),
    {error, {child_error, _ChildRecord1}} = supervisor:start_child(SupPid, #{
        id => child_error, start => {?MODULE, child_start, [error]}
    }),
    {error, {fail, _ChildRecord2}} = supervisor:start_child(SupPid, #{
        id => child_error, start => {?MODULE, child_start, [fail]}
    }),
    {error, {{'EXIT', _Error}, _ChildRecord3}} = supervisor:start_child(SupPid, #{
        id => child_error, start => {?MODULE, child_start, [raise]}
    }),
    {ok, _InfoPid, info} = supervisor:start_child(SupPid, #{
        id => child_info, start => {?MODULE, child_start, [info]}
    }),
    unlink(SupPid),
    exit(SupPid, shutdown),
    ok.

test_count_children() ->
    % Test with no children - all counts should be zero
    {ok, SupPid} = supervisor:start_link(?MODULE, {test_no_child, self()}),
    [{specs, 0}, {active, 0}, {supervisors, 0}, {workers, 0}] = supervisor:count_children(SupPid),

    % Add a worker child and verify counts
    {ok, ChildPid} = supervisor:start_child(SupPid, #{
        id => test_worker,
        start => {ping_pong_server, start_link, [self()]},
        restart => permanent,
        shutdown => 5000,
        type => worker
    }),

    % Receive message sent back so it won't be left for another test to receive erroneously.
    ChildPid = get_and_test_server(),

    % Check count_children with one active worker
    [{specs, 1}, {active, 1}, {supervisors, 0}, {workers, 1}] = supervisor:count_children(SupPid),

    % Add a supervisor child with no children and verify counts
    {ok, _SupervisorPid} = supervisor:start_child(SupPid, #{
        id => test_supervisor,
        start => {supervisor, start_link, [?MODULE, {test_no_child, self()}]},
        restart => permanent,
        shutdown => infinity,
        type => supervisor
    }),

    % Check count_children with one worker and one supervisor
    [{specs, 2}, {active, 2}, {supervisors, 1}, {workers, 1}] = supervisor:count_children(SupPid),

    % Terminate the worker child - spec remains but child becomes inactive
    ok = supervisor:terminate_child(SupPid, test_worker),
    [{specs, 2}, {active, 1}, {supervisors, 1}, {workers, 1}] = supervisor:count_children(SupPid),

    % Delete the worker child - removes the spec completely
    ok = supervisor:delete_child(SupPid, test_worker),
    [{specs, 1}, {active, 1}, {supervisors, 1}, {workers, 0}] = supervisor:count_children(SupPid),

    % Terminate the supervisor child - spec remains but child becomes inactive
    ok = supervisor:terminate_child(SupPid, test_supervisor),
    [{specs, 1}, {active, 0}, {supervisors, 1}, {workers, 0}] = supervisor:count_children(SupPid),

    % Delete the supervisor child - removes the spec completely
    ok = supervisor:delete_child(SupPid, test_supervisor),
    [{specs, 0}, {active, 0}, {supervisors, 0}, {workers, 0}] = supervisor:count_children(SupPid),

    unlink(SupPid),
    exit(SupPid, shutdown),
    ok.

test_terminate_delete_child() ->
    {ok, SupPid} = supervisor:start_link(?MODULE, {test_no_child, self()}),
    {ok, Pid} = supervisor:start_child(SupPid, #{
        id => child_start, start => {?MODULE, child_start, [start]}
    }),
    {error, not_found} = supervisor:terminate_child(SupPid, Pid),
    {error, running} = supervisor:delete_child(SupPid, child_start),
    ok = supervisor:terminate_child(SupPid, child_start),
    ok = supervisor:delete_child(SupPid, child_start),
    {error, not_found} = supervisor:delete_child(SupPid, child_start),
    unlink(SupPid),
    exit(SupPid, shutdown),
    ok.

test_terminate_timeout() ->
    {ok, SupPid} = supervisor:start_link(?MODULE, {test_no_child, self()}),
    Self = self(),
    {ok, Pid} = supervisor:start_child(SupPid, #{
        id => child_start, start => {?MODULE, child_start, [{trap_exit, Self}]}, shutdown => 500
    }),
    receive
        {Pid, ready} -> ok
    end,
    ok = supervisor:terminate_child(SupPid, child_start),
    ok =
        receive
            {Pid, {SupPid, shutdown}} -> ok
        after 1000 -> timeout
        end,
    {ok, Pid2} = supervisor:restart_child(SupPid, child_start),
    receive
        {Pid2, ready} -> ok
    end,
    Pid2 ! ok,
    ok = supervisor:terminate_child(SupPid, child_start),
    ok =
        receive
            {Pid2, {SupPid, shutdown}} -> ok
        after 1000 -> timeout
        end,
    ok = supervisor:delete_child(SupPid, child_start),
    {ok, Pid3} = supervisor:start_child(SupPid, #{
        id => child_start, start => {?MODULE, child_start, [{trap_exit, Self}]}, shutdown => 500
    }),
    receive
        {Pid3, ready} -> ok
    end,
    unlink(SupPid),
    exit(SupPid, shutdown),
    ok =
        receive
            {Pid3, {SupPid, shutdown}} -> ok
        after 1000 -> timeout
        end,
    ok.

child_start(ignore) ->
    ignore;
child_start({exitable, Parent, Tag}) ->
    Pid = spawn_link(fun() ->
        Parent ! {exitable_started, Tag, self()},
        receive
            {exit_with, Reason} -> exit(Reason);
            ok -> ok
        end
    end),
    {ok, Pid};
child_start(start) ->
    Pid = spawn_link(fun() ->
        receive
            ok -> ok
        end
    end),
    {ok, Pid};
child_start(info) ->
    Pid = spawn_link(fun() ->
        receive
            ok -> ok
        end
    end),
    {ok, Pid, info};
child_start(error) ->
    {error, child_error};
child_start(fail) ->
    fail;
child_start({register_then_idle, Name}) ->
    Pid = spawn_link(fun() ->
        true = register(Name, self()),
        receive
            ok -> ok
        end
    end),
    {ok, Pid};
child_start({trap_exit, Parent}) ->
    Pid = spawn_link(fun() ->
        process_flag(trap_exit, true),
        Parent ! {self(), ready},
        receive
            {'EXIT', From, Reason} -> Parent ! {self(), {From, Reason}}
        end,
        receive
            ok -> ok
        end
    end),
    {ok, Pid};
child_start({get_permission, Arbitrator, Parent, Ref}) ->
    Arbitrator ! {can_start, self()},
    CanStart =
        receive
            {do_start, Start} -> Start
        after 2000 ->
            {timeout, arbitrator}
        end,
    case CanStart of
        true ->
            Pid = spawn_link(fun() ->
                receive
                    stop -> ok
                end
            end),
            Parent ! {Ref, Pid},
            {ok, Pid};
        false ->
            {error, start_denied};
        Error ->
            {error, Error}
    end.

arbitrator_start(Deny) when is_integer(Deny) ->
    receive
        {can_start, From} ->
            From ! {do_start, true}
    end,
    arbitrator(Deny).

arbitrator(Deny) ->
    Allow =
        if
            Deny =< 0 -> true;
            true -> false
        end,
    receive
        {can_start, From} ->
            From ! {do_start, Allow},
            arbitrator(Deny - 1);
        shutdown ->
            ok
    end.

%% Grants the first Auto start requests, then hands each request to Parent,
%% which answers it with {answer, Allow}.
gate(Parent, Auto) ->
    receive
        {can_start, From} when Auto > 0 ->
            From ! {do_start, true},
            gate(Parent, Auto - 1);
        {can_start, From} ->
            Parent ! {gate, self()},
            receive
                {answer, Allow} -> From ! {do_start, Allow}
            end,
            gate(Parent, 0);
        stop ->
            ok
    end.

%% Wait until the supervisor is blocked asking Gate for permission, queue a
%% call to the supervisor, then let the start proceed with Allow.
hold_gate_with_pending_call(SupPid, Gate, Allow) ->
    receive
        {gate, Gate} -> ok
    after 2000 -> error({timeout, gate})
    end,
    Tag = make_ref(),
    SupPid ! {'$gen_call', {self(), Tag}, which_children},
    Gate ! {answer, Allow},
    receive
        {Tag, Children} when is_list(Children) -> ok
    after 2000 -> error({timeout, which_children})
    end.

wait_for_new_registered(Name, OldPid, 0) ->
    error({timeout, Name, OldPid});
wait_for_new_registered(Name, OldPid, N) ->
    case whereis(Name) of
        Pid when is_pid(Pid) andalso Pid =/= OldPid ->
            Pid;
        _ ->
            timer:sleep(50),
            wait_for_new_registered(Name, OldPid, N - 1)
    end.

test_ping_pong(SupPid) ->
    Pid1 = get_and_test_server(),
    gen_server:cast(Pid1, {crash, test}),
    Pid2 = get_and_test_server(),
    MonitorRef1 = erlang:monitor(process, Pid2),
    ok = gen_server:call(Pid2, {stop, abnormal}),
    receive
        {'DOWN', MonitorRef1, process, Pid2, abnormal} -> ok
    end,
    Pid3 = get_and_test_server(),
    MonitorRef2 = erlang:monitor(process, Pid3),
    ok = gen_server:call(Pid3, {stop, normal}),
    receive
        {'DOWN', MonitorRef2, process, Pid3, normal} -> ok
    end,
    no_restart =
        receive
            {ping_pong_server_ready, Pid4} ->
                Pid4
        after 100 -> no_restart
        end,
    unlink(SupPid),
    exit(SupPid, shutdown),
    ok.

get_and_test_server() ->
    Pid =
        receive
            {ping_pong_server_ready, ReadyServer} ->
                ReadyServer
        after 2000 -> throw(timeout)
        end,
    pong = gen_server:call(Pid, ping),
    Pid.

start_link(Parent) ->
    supervisor:start_link(?MODULE, {test_basic_supervisor, Parent}).

init(test_ignore) ->
    ignore;
init({test_init_temp_ignore}) ->
    {ok, {#{strategy => one_for_one, intensity => 5, period => 60}, [
        #{
            id => temp_ignore,
            start => {?MODULE, child_start, [ignore]},
            restart => temporary,
            shutdown => brutal_kill
        }
    ]}};
init({test_basic_supervisor, Parent}) ->
    ChildSpecs = [
        {test_child, {ping_pong_server, start_link, [Parent]}, transient, brutal_kill, worker, [
            ping_pong_server
        ]}
    ],
    {ok, {{one_for_one, 10000, 3600}, ChildSpecs}};
init({test_map_supervisor, Parent}) ->
    ChildSpecs = [
        #{
            id => test_child,
            start => {ping_pong_server, start_link, [Parent]},
            restart => transient,
            shutdown => brutal_kill,
            type => worker,
            modules => [
                ping_pong_server
            ]
        }
    ],
    {ok, {#{strategy => one_for_one, intensity => 10000, period => 3600}, ChildSpecs}};
init({test_supervisor_order, Parent}) ->
    ChildSpecs = [
        {ready_1, {notify_init_server, start_link, [{Parent, ready_1}]}, transient, brutal_kill,
            worker, [
                notify_init_server
            ]},
        {ready_2, {notify_init_server, start_link, [{Parent, ready_2}]}, transient, brutal_kill,
            worker, [
                notify_init_server
            ]}
    ],
    {ok, {{one_for_one, 10000, 3600}, ChildSpecs}};
init({test_no_child, _Parent}) ->
    {ok, {#{strategy => one_for_one, intensity => 10000, period => 3600}, []}};
init({test_one_for_all, Parent}) ->
    ChildSpecs = [
        #{
            id => ping_pong_1,
            start => {ping_pong_server, start_link, [Parent]},
            restart => permanent,
            shutdown => brutal_kill,
            type => worker,
            modules => [ping_pong_server]
        },
        #{
            id => ping_pong_2,
            start => {ping_pong_server, start_link, [Parent]},
            restart => transient,
            shutdown => brutal_kill,
            type => worker,
            modules => [ping_pong_server]
        },
        #{
            id => ready_0,
            start => {notify_init_server, start_link, [{Parent, ready_0}]},
            restart => temporary,
            shutdown => brutal_kill,
            type => worker,
            modules => [notify_init_server]
        }
    ],
    {ok, {#{strategy => one_for_all, intensity => 10000, period => 3600}, ChildSpecs}};
init({test_crash_limits, Intensity, Period, Parent}) ->
    ChildSpec = [
        #{
            id => test_child,
            start => {ping_pong_server, start_link, [Parent]},
            restart => transient,
            shutdown => brutal_kill,
            type => worker,
            modules => [ping_pong_server]
        }
    ],
    {ok, {#{strategy => one_for_one, intensity => Intensity, period => Period}, ChildSpec}};
init({test_try_again, Arbitrator, Parent, Ref}) ->
    ChildSpec = [
        #{
            id => finicky_child,
            start => {?MODULE, child_start, [{get_permission, Arbitrator, Parent, Ref}]},
            restart => permanent,
            shutdown => brutal_kill,
            type => worker,
            modules => [?MODULE]
        }
    ],
    {ok, {#{strategy => one_for_one, intensity => 5, period => 10}, ChildSpec}};
init({test_failed_child_cleanup, RegisterName}) ->
    %% First child registers a name and idles. Second child returns {error,_}
    %% so start_children fails. The supervisor must terminate the first child
    %% before stopping, otherwise its registered name leaks past init failure.
    ChildSpecs = [
        #{
            id => good_child,
            start => {?MODULE, child_start, [{register_then_idle, RegisterName}]},
            restart => permanent,
            shutdown => brutal_kill,
            type => worker
        },
        #{
            id => bad_child,
            start => {?MODULE, child_start, [error]},
            restart => permanent,
            shutdown => brutal_kill,
            type => worker
        }
    ],
    {ok, {#{strategy => one_for_one, intensity => 1, period => 5}, ChildSpecs}};
init({test_restart_stall, Strategy, Gate, Parent, Ref, Name}) ->
    ChildSpecs = [
        #{
            id => gated,
            start => {?MODULE, child_start, [{get_permission, Gate, Parent, Ref}]},
            restart => permanent,
            shutdown => brutal_kill
        },
        #{
            id => idle,
            start => {?MODULE, child_start, [{register_then_idle, Name}]},
            restart => permanent,
            shutdown => brutal_kill
        }
    ],
    {ok, {#{strategy => Strategy, intensity => 10, period => 10}, ChildSpecs}};
init({test_retry_one_for_all, Arbitrator, Parent, Ref}) ->
    ChildSpec = [
        #{
            id => ping,
            start => {ping_pong_server, start_link, [Parent]},
            restart => permanent,
            shutdown => brutal_kill,
            type => worker,
            modules => [ping_pong_server]
        },
        #{
            id => crashy_child,
            start => {?MODULE, child_start, [{get_permission, Arbitrator, Parent, Ref}]},
            restart => permanent,
            shutdown => brutal_kill,
            type => worker,
            modules => [?MODULE]
        }
    ],
    {ok, {#{strategy => one_for_all, intensity => 5, period => 10}, ChildSpec}}.

test_supervisor_order() ->
    {ok, SupPid} = supervisor:start_link(?MODULE, {test_supervisor_order, self()}),
    ready_1 =
        receive
            Msg1 ->
                Msg1
        after 1000 ->
            {error, {timeout, ready_1}}
        end,
    ready_2 =
        receive
            Msg2 ->
                Msg2
        after 1000 ->
            {error, {timeout, ready_2}}
        end,
    unlink(SupPid),
    exit(SupPid, shutdown),
    ok.

test_which_children() ->
    % Test with no children
    {ok, SupPid} = supervisor:start_link(?MODULE, {test_no_child, self()}),
    [] = supervisor:which_children(SupPid),

    % Add a child and test
    {ok, ChildPid} = supervisor:start_child(SupPid, #{
        id => test_child,
        start => {ping_pong_server, start_link, [self()]},
        restart => permanent,
        shutdown => 5000,
        type => worker
    }),

    % Receive message sent back so it won't be left for another test to receive erroneously.
    ChildPid = get_and_test_server(),

    % Check which_children returns the child info
    [{test_child, ChildPid, worker, [ping_pong_server]}] = supervisor:which_children(SupPid),
    true = is_pid(ChildPid),

    % Terminate the child and check it shows as undefined
    ok = supervisor:terminate_child(SupPid, test_child),
    [{test_child, undefined, worker, [ping_pong_server]}] = supervisor:which_children(SupPid),

    % Delete the child and check empty list
    ok = supervisor:delete_child(SupPid, test_child),
    [] = supervisor:which_children(SupPid),

    unlink(SupPid),
    exit(SupPid, shutdown),
    ok.

test_one_for_all() ->
    {ok, SupPid} = supervisor:start_link({local, allforone}, ?MODULE, {test_one_for_all, self()}),
    % Collect startup message from permanent ping_pong_server
    Server_1 = get_and_test_server(),
    % Collect startup message from transient ping_pong_server
    Server_2 = get_and_test_server(),
    % Collect startup message from temporary notify_init_server
    ready_0 =
        receive
            Msg1 -> Msg1
        after 1000 -> error({timeout, {start, ready_0}})
        end,

    [{specs, 3}, {active, 3}, {supervisors, 0}, {workers, 3}] = supervisor:count_children(SupPid),

    %% Monitor transient Server_2 to make sure it is stopped, and restarted when
    %% permanent Server_1 is shutdown.
    MonRef = monitor(process, Server_2),
    ok = gen_server:call(Server_1, {stop, test_crash}),
    %% Server_2 should exit before the first child is restarted, but exit messages from
    %% monitored processes may take some time to be received so we may get the message
    %% from the first restarted child first.
    First =
        receive
            {'DOWN', MonRef, process, Server_2, killed} ->
                down;
            {ping_pong_server_ready, Restart1} when is_pid(Restart1) ->
                ready
        after 1000 ->
            error({timeout, restart_after_crash})
        end,
    ok =
        case First of
            down ->
                receive
                    {ping_pong_server_ready, Restart_1} when is_pid(Restart_1) -> ok
                after 1000 ->
                    error({timeout, restart_after_crash})
                end;
            ready ->
                receive
                    {'DOWN', MonRef, process, Server_2, killed} -> ok
                after 1000 ->
                    error({timeout, restart_after_crash})
                end
        end,

    demonitor(MonRef, [flush]),

    % Collect startup message from restarted transient ping_pong_server child
    _Restart_2 = get_and_test_server(),
    % Make sure temporary notify_init_server is not restarted
    no_start =
        receive
            ready_0 -> error({error, restarted_temporary})
        after 1000 -> no_start
        end,

    % Ensure correct number of children
    [{specs, 2}, {active, 2}, {supervisors, 0}, {workers, 2}] = supervisor:count_children(SupPid),

    unlink(SupPid),
    exit(SupPid, shutdown),
    ok.

%% A message must never carry an executable child specification: start MFAs
%% are read from the supervisor's own state, so a forged internal message
%% cannot make a supervisor call an arbitrary function.
test_forged_restart_message() ->
    {ok, SupPid} = supervisor:start_link(?MODULE, {test_no_child, self()}),
    undefined = whereis(forged_child),
    %% #child{} as a raw tuple: pid, id, start, restart, shutdown, type, modules
    Forged =
        {child, {restarting, self()}, forged_id,
            {?MODULE, child_start, [{register_then_idle, forged_child}]}, permanent, brutal_kill,
            worker, [?MODULE]},
    SupPid ! {restart_many_children, [Forged]},
    SupPid ! {'$atomvm_restart_many_children', [Forged]},
    SupPid ! '$atomvm_restart_many_children',
    SupPid ! '$atomvm_try_again_restart',
    %% Round-trip a call so the messages above have been handled.
    [] = supervisor:which_children(SupPid),
    undefined = whereis(forged_child),
    unlink(SupPid),
    exit(SupPid, shutdown),
    ok.

%% A message reaching the supervisor while it restarts children one by one
%% must not cancel the restart of the remaining children.
test_restart_survives_messages_one_for_all() ->
    Self = self(),
    Gate = spawn(fun() -> gate(Self, 1) end),
    Ref = make_ref(),
    Name = test_restart_survives_messages,
    {ok, SupPid} = supervisor:start_link(
        ?MODULE, {test_restart_stall, one_for_all, Gate, Self, Ref, Name}
    ),
    Gated1 = wait_child_pid(Ref, gated),
    Idle1 = wait_for_new_registered(Name, undefined, 20),
    exit(Idle1, kill),
    %% gated restarts first; a call arrives while it is starting
    ok = hold_gate_with_pending_call(SupPid, Gate, true),
    Gated2 = wait_child_pid(Ref, gated),
    true = Gated2 =/= Gated1,
    _Idle2 = wait_for_new_registered(Name, Idle1, 20),
    unlink(SupPid),
    exit(SupPid, shutdown),
    Gate ! stop,
    ok.

%% A message reaching the supervisor while a child fails to restart must not
%% cancel the retry.
test_retry_survives_messages_one_for_one() ->
    Self = self(),
    Gate = spawn(fun() -> gate(Self, 1) end),
    Ref = make_ref(),
    Name = test_retry_survives_messages,
    {ok, SupPid} = supervisor:start_link(
        ?MODULE, {test_restart_stall, one_for_one, Gate, Self, Ref, Name}
    ),
    Gated1 = wait_child_pid(Ref, gated),
    exit(Gated1, kill),
    %% the restart is denied while a call is pending
    ok = hold_gate_with_pending_call(SupPid, Gate, false),
    %% the retry must still come
    receive
        {gate, Gate} -> Gate ! {answer, true}
    after 2000 -> error({timeout, retry})
    end,
    Gated2 = wait_child_pid(Ref, gated),
    true = Gated2 =/= Gated1,
    unlink(SupPid),
    exit(SupPid, shutdown),
    Gate ! stop,
    ok.

test_failed_child_cleanup_releases_names() ->
    process_flag(trap_exit, true),
    Name = test_failed_child_cleanup_good,
    undefined = whereis(Name),
    %% Bad child returns {error, _}; good child registers Name. Supervisor
    %% start must fail AND release the registered name before returning.
    Result = supervisor:start_link(?MODULE, {test_failed_child_cleanup, Name}),
    {error, {shutdown, {failed_to_start_child, bad_child, child_error}}} = Result,
    undefined = whereis(Name),
    process_flag(trap_exit, false),
    ok.

test_crash_limits() ->
    %% Trap exits so this test doesn't shutdown with the supervisor
    process_flag(trap_exit, true),
    Intensity = 2,
    Period = 5,
    {ok, SupPid} = supervisor:start_link(
        {local, test_crash_limits}, ?MODULE, {test_crash_limits, Intensity, Period, self()}
    ),
    Pid1 = get_ping_pong_pid(),
    gen_server:call(Pid1, {stop, test_crash1}),
    Pid2 = get_ping_pong_pid(),
    gen_server:cast(Pid2, {crash, test_crash2}),
    Pid3 = get_ping_pong_pid(),
    %% Wait until period expires so we can test that stale shutdowns are purged from the shutdown list
    timer:sleep(6000),

    gen_server:call(Pid3, {stop, test_crash3}),
    Pid4 = get_ping_pong_pid(),
    gen_server:cast(Pid4, {crash, test_crash4}),
    Pid5 = get_ping_pong_pid(),

    %% The next crash will reach the restart threshold and shutdown the supervisor
    gen_server:call(Pid5, {stop, test_crash5}),

    %% Test supervisor has exited
    ok =
        receive
            {'EXIT', SupPid, shutdown} ->
                ok
        after 2000 ->
            error({supervisor_not_stopped, reached_max_restart_intensity})
        end,
    process_flag(trap_exit, false),

    %% Test child crashed and was not restarted
    ok =
        try gen_server:call(Pid5, ping) of
            pong -> error(not_stopped, Pid5)
        catch
            exit:{noproc, _MFA} -> ok
        end,
    ok =
        try get_ping_pong_pid() of
            Pid6 when is_pid(Pid6) ->
                error({child_restarted, reached_max_restart_intensity})
        catch
            throw:timeout ->
                ok
        end,

    ok =
        try erlang:process_info(SupPid, links) of
            {links, Links} when is_list(Links) ->
                error({not_stopped, reached_max_restart_intensity});
            undefined ->
                ok
        catch
            error:badarg ->
                ok
        end,
    ok.

get_ping_pong_pid() ->
    receive
        {ping_pong_server_ready, Pid} -> Pid
    after 2000 -> throw(timeout)
    end.

try_again_restart() ->
    process_flag(trap_exit, true),

    %% Intensity is 5, use the arbitrator to prevent the child from restarting
    %% 3 times. With the other child, we'll have 4 restarts, and this should not
    % exit the supervisor due to intensity.
    Arbitrator1 = erlang:spawn(fun() -> arbitrator_start(3) end),
    Ref1 = make_ref(),
    {ok, SupPid1} = supervisor:start_link(
        {local, try_again_test1}, ?MODULE, {test_try_again, Arbitrator1, self(), Ref1}
    ),
    ChildPid = wait_child_pid(Ref1, "ChildPid"),

    ChildMonitor = monitor(process, ChildPid),
    ChildPid ! stop,
    normal =
        receive
            {'DOWN', ChildMonitor, process, ChildPid, ChildReason} -> ChildReason
        after 5000 -> timeout
        end,

    ChildPid1 = wait_child_pid(Ref1, "ChildPid1"),
    ChildMonitor1 = monitor(process, ChildPid1),
    ChildPid1 ! stop,
    normal =
        receive
            {'DOWN', ChildMonitor1, process, ChildPid1, ChildReason1} -> ChildReason1
        after 5000 -> timeout
        end,

    ArbitratorMonitor1 = monitor(process, Arbitrator1),
    Arbitrator1 ! shutdown,
    normal =
        receive
            {'DOWN', ArbitratorMonitor1, process, Arbitrator1, ArbitratorReason1} ->
                ArbitratorReason1
        after 5000 -> timeout
        end,
    exit(SupPid1, normal),
    normal =
        receive
            {'EXIT', SupPid1, Reason} ->
                Reason
        after 5000 ->
            error({supervisor_not_stopped, normal})
        end,

    process_flag(trap_exit, false),
    ok.

try_again_restart_shutdown() ->
    process_flag(trap_exit, true),

    %% Intensity is 5, use the arbitrator to prevent the child from restarting
    %% 4 times. With the other child, we'll have 4 restarts, so the supervisor
    %% will shutdown due to intensity
    Arbitrator1 = erlang:spawn(fun() -> arbitrator_start(4) end),
    Ref = make_ref(),
    {ok, SupPid1} = supervisor:start_link(
        {local, try_again_test1}, ?MODULE, {test_try_again, Arbitrator1, self(), Ref}
    ),
    ChildPid = wait_child_pid(Ref, "ChildPid"),

    ChildMonitor = monitor(process, ChildPid),
    ChildPid ! stop,
    normal =
        receive
            {'DOWN', ChildMonitor, process, ChildPid, ChildReason} -> ChildReason
        after 5000 -> timeout
        end,

    ChildPid1 = wait_child_pid(Ref, "ChildPid1"),
    ChildMonitor1 = monitor(process, ChildPid1),
    ChildPid1 ! stop,
    normal =
        receive
            {'DOWN', ChildMonitor1, process, ChildPid1, ChildReason1} -> ChildReason1
        after 5000 -> timeout
        end,

    ArbitratorMonitor1 = monitor(process, Arbitrator1),
    Arbitrator1 ! shutdown,
    normal =
        receive
            {'DOWN', ArbitratorMonitor1, process, Arbitrator1, ArbitratorReason1} ->
                ArbitratorReason1
        after 5000 -> timeout
        end,
    shutdown =
        receive
            {'EXIT', SupPid1, Reason} ->
                Reason
        after 5000 ->
            error({supervisor_not_stopped, normal})
        end,

    process_flag(trap_exit, false),
    ok.

try_again_one_for_all() ->
    process_flag(trap_exit, true),

    %% Test one_for_all
    %%  child 2 uses arbitrator to deny 4 restart attempts, succeeding on the 5th.
    Arbitrator3 = erlang:spawn(fun() -> arbitrator_start(4) end),
    Ref = make_ref(),
    {ok, SupPid3} = supervisor:start_link(
        {local, try_again_test3}, ?MODULE, {test_retry_one_for_all, Arbitrator3, self(), Ref}
    ),

    {Ping1, _Crashy1} = wait_ping_server_and_child_pid(Ref),

    %% this will require 6 restarts (1 to restart ping + 4 denied attempts for
    %% crashy and succeed on the 5th)
    gen_server:call(Ping1, {stop, normal}),

    %% Crashy will restart without error since the deny count was reached after
    %% first time it was stopped
    {Ping2, _Crashy2} = wait_ping_server_and_child_pid(Ref),

    %% this will surely exceed the limit
    ok = gen_server:call(Ping2, {stop, normal}),

    %% ping_pong_server has 2000ms timeout, we need to wait longer.
    shutdown =
        receive
            {'EXIT', SupPid3, Reason} ->
                Reason
        after 5000 ->
            error({supervisor_not_stopped, one_for_all_restarts_exceeded})
        end,
    Arbitrator3 ! shutdown,

    process_flag(trap_exit, false),
    ok.

wait_child_pid(Ref, Name) ->
    receive
        {Ref, Pid} when is_pid(Pid) ->
            Pid;
        {'EXIT', _, shutdown} ->
            error({unexpected, supervisor_shutdown});
        {'EXIT', _, _} ->
            wait_child_pid(Ref, Name)
    after 1000 ->
        error({timeout, no_child_pid, Name})
    end.

%% In the case where we have one_for_all, process all `ping_pong_server_ready`
%% messages until we get the crashy `pid()` message which means the crashy
%% process eventually started. Last `ping_pong_server_ready` will be received.
wait_ping_server_and_child_pid(Ref) ->
    wait_ping_server_and_child_pid0(Ref, undefined, undefined).

wait_ping_server_and_child_pid0(Ref, PingPongPid, ChildPid) ->
    Timeout =
        if
            is_pid(PingPongPid) andalso is_pid(ChildPid) -> 0;
            true -> 2000
        end,
    receive
        {ping_pong_server_ready, NewPingPongPid} ->
            wait_ping_server_and_child_pid0(Ref, NewPingPongPid, ChildPid);
        {Ref, NewChildPid} when is_pid(NewChildPid) ->
            wait_ping_server_and_child_pid0(Ref, PingPongPid, NewChildPid);
        {'EXIT', _, shutdown} ->
            error({unexpected, supervisor_shutdown});
        {'EXIT', _, _} ->
            wait_ping_server_and_child_pid0(Ref, PingPongPid, ChildPid)
    after Timeout ->
        if
            is_pid(PingPongPid) andalso is_pid(ChildPid) ->
                {PingPongPid, ChildPid};
            is_pid(PingPongPid) ->
                error({timeout, no_child_pid, crashy});
            is_pid(ChildPid) ->
                error({timeout, no_child_pid, ping_pong_server});
            true ->
                error({timeout, no_child_pid, either})
        end
    end.

test_init_ignore() ->
    ignore = supervisor:start_link(?MODULE, test_ignore),
    ok.

test_transient_shutdown_and_normal_kept() ->
    Self = self(),
    {ok, SupPid} = supervisor:start_link(?MODULE, {test_no_child, Self}),
    lists:foreach(
        fun(Reason) ->
            Id = {transient_child, Reason},
            Spec = #{
                id => Id,
                start => {?MODULE, child_start, [{exitable, Self, Id}]},
                restart => transient,
                shutdown => brutal_kill,
                type => worker,
                modules => [?MODULE]
            },
            {ok, C1} = supervisor:start_child(SupPid, Spec),
            receive
                {exitable_started, Id, C1} -> ok
            after 1000 -> error({no_start, Id})
            end,
            Mon = monitor(process, C1),
            C1 ! {exit_with, Reason},
            receive
                {'DOWN', Mon, process, C1, _} -> ok
            after 1000 -> error({no_down, Id})
            end,
            [{Id, undefined, worker, [?MODULE]}] = supervisor:which_children(SupPid),
            [{specs, 1}, {active, 0}, {supervisors, 0}, {workers, 1}] =
                supervisor:count_children(SupPid),
            no_restart =
                receive
                    {exitable_started, Id, _} -> unexpected_restart
                after 50 -> no_restart
                end,
            {ok, C2} = supervisor:restart_child(SupPid, Id),
            true = is_pid(C2) andalso C2 =/= C1,
            receive
                {exitable_started, Id, C2} -> ok
            after 1000 -> error({no_restart, Id})
            end,
            Mon2 = monitor(process, C2),
            C2 ! {exit_with, normal},
            receive
                {'DOWN', Mon2, process, C2, normal} -> ok
            after 1000 -> error({no_down2, Id})
            end,
            [{Id, undefined, worker, [?MODULE]}] = supervisor:which_children(SupPid),
            ok = supervisor:delete_child(SupPid, Id),
            [] = supervisor:which_children(SupPid)
        end,
        [normal, shutdown, {shutdown, reason}]
    ),
    unlink(SupPid),
    exit(SupPid, shutdown),
    ok.

test_temporary_ignore_not_kept() ->
    {ok, Sup1} = supervisor:start_link(?MODULE, {test_init_temp_ignore}),
    [] = supervisor:which_children(Sup1),
    unlink(Sup1),
    exit(Sup1, shutdown),

    {ok, Sup2} = supervisor:start_link(?MODULE, {test_no_child, self()}),
    {ok, undefined} = supervisor:start_child(Sup2, #{
        id => temp_ignore_dyn,
        start => {?MODULE, child_start, [ignore]},
        restart => temporary,
        shutdown => brutal_kill
    }),
    [] = supervisor:which_children(Sup2),
    unlink(Sup2),
    exit(Sup2, shutdown),
    ok.
