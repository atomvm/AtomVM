%
% This file is part of AtomVM.
%
% Copyright 2019-2022 Fred Dushin <fred@dushin.net>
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

-module(test_gen_tcp).

-export([test/0]).

-include("etest.hrl").

test() ->
    ok = test_echo_server(),
    ok = test_echo_server(true),
    ok = test_listen_connect_parameters(),
    ok = test_connect_parameters(),
    ok = test_connect_bad_address(),
    ok = test_tcp_double_close(),
    ok = test_close_listen_socket_on_owner_exit(),
    ok = test_controlling_process_owner_exit(),
    ok = test_socket_backend_accepted_survives_listen_close(),
    ok = test_socket_backend_controlling_process_owner_exit(),
    ok = test_socket_backend_accepted_owner_exit(),
    ok = test_inet_backend_accepted_owner_exit(),
    case erlang:system_info(machine) of
        "ATOM" ->
            ok = test_send_backpressure(),
            ok = test_recv_negative_length(),
            ok = test_accepting_process_killed();
        "BEAM" ->
            ok
    end,
    ok.

test_echo_server() ->
    test_echo_server(false).

test_echo_server(SpawnControllingProcess) ->
    {ok, ListenSocket} = gen_tcp:listen(0, []),
    {ok, {_Address, Port}} = inet:sockname(ListenSocket),

    Self = self(),
    spawn(
        fun() ->
            Self ! ready,
            accept(Self, ListenSocket, SpawnControllingProcess)
        end
    ),
    receive
        ready ->
            ok
    after 5000 -> throw({timeout, test_echo_server, ?LINE})
    end,

    test_send_receive(Port, 10, SpawnControllingProcess),

    %% TODO bug closing listening socket
    % gen_tcp:close(ListenSocket),

    ok.

accept(Pid, ListenSocket, SpawnControllingProcess) ->
    case gen_tcp:accept(ListenSocket) of
        {ok, Socket} ->
            spawn(fun() -> accept(Pid, ListenSocket, SpawnControllingProcess) end),
            case SpawnControllingProcess of
                false ->
                    echo(Pid, Socket);
                true ->
                    NewPid = spawn_link(fun() ->
                        echo(Pid, Socket)
                    end),
                    ok = gen_tcp:controlling_process(Socket, NewPid),
                    Pid ! echo_ready
            end;
        {error, closed} ->
            ok
    end.

echo(Pid, Socket) ->
    receive
        {tcp_closed, _Socket} ->
            Pid ! server_closed,
            ok;
        {tcp, Socket, Packet} ->
            ok = gen_tcp:send(Socket, Packet),
            echo(Pid, Socket);
        SomethingElse ->
            erlang:display({echo, unexpected_message, SomethingElse}),
            Pid ! server_closed
    after 5000 -> throw({timeout, echo, ?LINE})
    end.

test_send_receive(Port, N, SpawnControllingProcess) ->
    {ok, Socket} = gen_tcp:connect({127, 0, 0, 1}, Port, [{active, true}]),
    case SpawnControllingProcess of
        false ->
            loop(Socket, N);
        true ->
            receive
                echo_ready -> ok
            after 5000 -> throw({timeout, test_send_receive_echo_ready, ?LINE})
            end,
            Pid = spawn_link(fun() ->
                receive
                    {Parent, go} ->
                        loop(Socket, N),
                        Parent ! done
                after 5000 -> throw({timeout, test_send_receive, ?LINE})
                end
            end),
            gen_tcp:controlling_process(Socket, Pid),
            Pid ! {self(), go},
            receive
                done -> ok
            after 5000 -> throw({timeout, test_send_receive, ?LINE})
            end
    end,

    gen_tcp:close(Socket),
    receive
        server_closed -> ok
    after 5000 -> throw({timeout, waiting, recv, server_closed})
    end.

loop(_Socket, 0) ->
    ok;
loop(Socket, I) ->
    Packet = list_to_binary(pid_to_list(self()) ++ ":" ++ integer_to_list(I)),
    ok = gen_tcp:send(Socket, Packet),
    receive
        {tcp_closed, _OtherSocket} ->
            ok;
        {tcp, _OtherSocket, _OtherPacket} ->
            loop(Socket, I - 1)
    after 5000 -> throw({timeout, loop, ?LINE})
    end.

test_listen_connect_parameters() ->
    ok = test_listen_connect_parameters(socket, socket),
    ok = test_listen_connect_parameters(inet, inet),
    ok.

test_listen_connect_parameters(InetClientBackend, InetServerBackend) ->
    Results = [
        test_listen_connect_parameters(
            InetClientBackend,
            InetServerBackend,
            ListenMode,
            ConnectMode,
            ListenActive,
            ConnectActive
        )
     || ListenMode <- [binary, list],
        ConnectMode <- [binary, list],
        ListenActive <- [false, true],
        ConnectActive <- [false, true]
    ],
    [] = [Error || Error <- Results, Error =/= ok],
    ok.

test_listen_connect_parameters(
    InetClientBackend, InetServerBackend, ListenMode, ConnectMode, ListenActive, ConnectActive
) ->
    etest:flush_msg_queue(),
    ServerBackendOption = [{inet_backend, InetServerBackend}],
    ClientBackendOption = [{inet_backend, InetClientBackend}],

    io:format(
        "GEN_TCP-TEST> ServerBackendOption=~p ClientBackendOption=~p ListenMode=~p ConnectMode=~p ListenActive=~p ConnectActive=~p~n",
        [
            ServerBackendOption,
            ClientBackendOption,
            ListenMode,
            ConnectMode,
            ListenActive,
            ConnectActive
        ]
    ),

    NumMessages = 10,

    {ok, ListenSocket} = gen_tcp:listen(
        0,
        ServerBackendOption ++ [ListenMode, {active, ListenActive}, {buffer, 32}]
    ),
    {ok, {_Address, Port}} = inet:sockname(ListenSocket),

    Self = self(),
    ServerPid = spawn(fun() ->
        Self ! {self(), ready},
        Result = test_listen_connect_parameters_accept(
            ListenMode, ListenActive, ListenSocket, NumMessages, Self
        ),
        Self ! {self(), Result}
    end),
    receive
        {ServerPid, ready} ->
            ok
    after 10000 ->
        error({timeout, ?MODULE, ?LINE})
    end,

    {ok, Socket} = gen_tcp:connect(
        {127, 0, 0, 1},
        Port,
        ClientBackendOption ++ [ConnectMode, {active, ConnectActive}]
    ),
    ok = test_listen_connect_parameters_client_loop(
        Socket, ConnectMode, ConnectActive, NumMessages
    ),

    %% race condition in active receive; client might
    %% close connection before service has consumed (and delivered)
    %% all messages to active recipient process.  So we need
    %% to wait until the server has actually processed all the
    %% messages it is expected to.
    receive
        server_done ->
            ok
    after 30000 -> throw({timeout, test_listen_connect_parameters, ?LINE})
    end,

    ok = gen_tcp:close(Socket),

    receive
        {ServerPid, Result} ->
            ok = gen_tcp:close(ListenSocket),
            Result
    after 30000 ->
        throw({timeout, waiting, recv, server_closed})
    end.

test_listen_connect_parameters_client_loop(_Socket, _Mode, _Active, 0) ->
    ok;
test_listen_connect_parameters_client_loop(Socket, Mode, Active, I) ->
    Packet = list_to_binary(pid_to_list(self()) ++ ":" ++ integer_to_list(I)),
    ok = gen_tcp:send(Socket, Packet),
    test_listen_connect_parameters_client_loop0(Socket, Mode, Active, I).

test_listen_connect_parameters_client_loop0(Socket, Mode, true = Active, I) ->
    receive
        {tcp_closed, _Socket} ->
            ok;
        {tcp, _Socket, Packet} ->
            if
                Mode =:= binary andalso is_binary(Packet) ->
                    test_listen_connect_parameters_client_loop(Socket, Mode, Active, I - 1);
                Mode =:= list andalso is_list(Packet) ->
                    test_listen_connect_parameters_client_loop(Socket, Mode, Active, I - 1);
                true ->
                    {error,
                        {unexpected_packet_format, client, active_receive, Packet, Mode, Active}}
            end;
        {error, _Reason} = Error ->
            {error, {unexpected_message, client, active_receive, Error}}
    after 10000 ->
        {error, {timeout, client, active_receive, Mode, I}}
    end;
test_listen_connect_parameters_client_loop0(Socket, Mode, false = Active, I) ->
    case gen_tcp:recv(Socket, 0, 10000) of
        {error, closed} ->
            ok;
        {ok, Packet} ->
            if
                Mode =:= binary andalso is_binary(Packet) ->
                    test_listen_connect_parameters_client_loop(Socket, Mode, Active, I - 1);
                Mode =:= list andalso is_list(Packet) ->
                    test_listen_connect_parameters_client_loop(Socket, Mode, Active, I - 1);
                true ->
                    {error, {unexpected_packet_format, client, passive_receive, Packet, Mode}}
            end;
        Other ->
            {error, {unexpected_result, client, passive_receive, Other}}
    end.

test_listen_connect_parameters_accept(
    ListenMode, ListenActive, ListenSocket, NumMessages, WaitingPid
) ->
    {ok, Socket} = gen_tcp:accept(ListenSocket),
    try
        test_listen_connect_parameters_server_loop(
            ListenMode, ListenActive, Socket, NumMessages, WaitingPid
        )
    after
        ok = gen_tcp:close(Socket)
    end.

test_listen_connect_parameters_server_loop(
    _ListenMode, true = _ListenActive, Socket, 0, WaitingPid
) ->
    WaitingPid ! server_done,
    receive
        {tcp_closed, Socket} ->
            ok
    after 10000 ->
        {error, {timeout, server, active_receive, waiting_for_close}}
    end;
test_listen_connect_parameters_server_loop(ListenMode, true = ListenActive, Socket, I, WaitingPid) ->
    receive
        {tcp_closed, _Socket} ->
            {error, {unexpected_close, server, active_receive}};
        {tcp, Socket, Packet} ->
            ok = gen_tcp:send(Socket, Packet),
            if
                ListenMode =:= binary andalso is_binary(Packet) ->
                    test_listen_connect_parameters_server_loop(
                        ListenMode, ListenActive, Socket, I - 1, WaitingPid
                    );
                ListenMode =:= list andalso is_list(Packet) ->
                    test_listen_connect_parameters_server_loop(
                        ListenMode, ListenActive, Socket, I - 1, WaitingPid
                    );
                true ->
                    {error, {unexpected_packet_format, server, active_receive, Packet, ListenMode}}
            end;
        Other ->
            {error, {unexpected_message, server, active_receive, Other}}
    after 10000 ->
        {error, {timeout, server, active_receive, ListenMode}}
    end;
test_listen_connect_parameters_server_loop(
    _ListenMode, false = _ListenActive, Socket, 0, WaitingPid
) ->
    WaitingPid ! server_done,
    case gen_tcp:recv(Socket, 0, 10000) of
        {error, closed} ->
            ok;
        {error, timeout} ->
            {error, {timeout, server, passive_receive, waiting_for_close}}
    end;
test_listen_connect_parameters_server_loop(ListenMode, false = ListenActive, Socket, I, WaitingPid) ->
    case gen_tcp:recv(Socket, 0, 10000) of
        {error, closed} ->
            {error, {unexpected_close, server, passive_receive}};
        {ok, Packet} ->
            ok = gen_tcp:send(Socket, Packet),
            if
                ListenMode =:= binary andalso is_binary(Packet) ->
                    test_listen_connect_parameters_server_loop(
                        ListenMode, ListenActive, Socket, I - 1, WaitingPid
                    );
                ListenMode =:= list andalso is_list(Packet) ->
                    test_listen_connect_parameters_server_loop(
                        ListenMode, ListenActive, Socket, I - 1, WaitingPid
                    );
                true ->
                    {error, {unexpected_packet_format, server, passive_receive, Packet, ListenMode}}
            end;
        Other ->
            {error, {unexpected_result, server, passive_receive, Other}}
    end.

test_connect_parameters() ->
    IP =
        case inet:getaddr("www.github.com", inet) of
            {ok, IPAddress} ->
                IPAddress;
            Error ->
                io:format(
                    "Unable to resolve www.github.com, ~p; unable to complete connection tests.~n",
                    [Error]
                ),
                throw(Error)
        end,
    Hostname = "www.atomvm.org",
    Port = 80,
    OptTests = [
        [{active, true}],
        [{active, false}],
        [{inet_backend, socket}, {active, true}],
        [{inet_backend, socket}, {active, false}]
    ],
    test_connect_parameters(OptTests, IP, Hostname, Port, []).

test_connect_parameters([], _IP, _Host, _Port, Results) ->
    case lists:flatten(Results) of
        [] ->
            ok;
        ErrorList ->
            ErrorList
    end;
test_connect_parameters([Test | TestOpts], IP, Host, Port, Results) ->
    io:format("GEN_TCP_CONNECT-TEST> IP Address=~p (www.github.com) ClientConnectOptions=~p~n", [
        IP, Test
    ]),
    IpResult =
        case gen_tcp:connect(IP, Port, Test) of
            {ok, Soc0} ->
                ok = gen_tcp:close(Soc0),
                [];
            IpErr ->
                {error, IpErr, {ip_connect, Test}}
        end,
    io:format("GEN_TCP_CONNECT-TEST> Hostname=~p ClientConnectOptions=~p~n", [Host, Test]),
    HostResult =
        case gen_tcp:connect(Host, Port, Test) of
            {ok, Soc1} ->
                ok = gen_tcp:close(Soc1),
                [];
            HostErr ->
                {error, HostErr, {hostname_connect, Test}}
        end,
    test_connect_parameters(TestOpts, IP, Host, Port, [Results, IpResult, HostResult]).

test_connect_bad_address() ->
    InetTest = test_connect_bad_address(inet_backend, []),
    SocketTest = test_connect_bad_address(socket_backend, [{inet_backend, socket}]),
    Result = [InetTest, SocketTest],
    case Result of
        [ok, ok] ->
            ok;
        _ ->
            Result
    end.

test_connect_bad_address(Tag, Opts) ->
    T0 =
        try gen_tcp:connect({532, 0, 0, 1}, 80, Opts) of
            {ok, Port0} ->
                gen_tcp:close(Port0),
                {addr_bad_range_test, Tag, failed, invalid_ipaddr_accepted};
            {error, einval} ->
                case Tag of
                    socket_backend ->
                        ok;
                    _ ->
                        {addr_bad_range_test, Tag, unexpected, {error, einval}}
                end;
            Error0 ->
                {addr_bad_range_test, Tag, unexpected, Error0}
        catch
            _:badarg ->
                case Tag of
                    inet_backend ->
                        ok;
                    _ ->
                        {addr_bad_range_test, Tag, caught, badarg}
                end
        end,
    T1 =
        try gen_tcp:connect({10, 1}, 80, Opts) of
            {ok, Port1} ->
                gen_tcp:close(Port1),
                {addr_bad_tuple_test, Tag, error, invalid_ipaddr_accepted};
            {error, einval} ->
                case Tag of
                    socket_backend ->
                        ok;
                    _ ->
                        {addr_bad_tuple_test, Tag, unexpected, {error, einval}}
                end;
            Error1 ->
                {addr_bad_tuple_test, Tag, unexpected, Error1}
        catch
            _:badarg ->
                case Tag of
                    inet_backend ->
                        ok;
                    _ ->
                        {addr_bad_tuple_test, Tag, caught, badarg}
                end
        end,
    T2 =
        try gen_tcp:connect({127.0, 0, 0, 1.0}, 80, Opts) of
            {ok, Port2} ->
                gen_tcp:close(Port2),
                {addr_float_test, Tag, error, invalid_ipaddr_accepted};
            {error, einval} ->
                case Tag of
                    socket_backend ->
                        ok;
                    _ ->
                        {addr_float_test, Tag, unexpected, {error, einval}}
                end;
            Error2 ->
                {addr_float_test, Tag, unexpected, Error2}
        catch
            _:badarg ->
                case Tag of
                    inet_backend ->
                        ok;
                    _ ->
                        {addr_float_test, Tag, caught, badarg}
                end
        end,
    T3 =
        case gen_tcp:connect("foo.bar.flurtleblurb", 80, Opts) of
            {error, nxdomain} ->
                ok;
            Error3 ->
                {inet_unresolvable_test, Tag, unexpected, Error3}
        end,

    Results = [T0, T1, T2, T3],
    if
        [ok, ok, ok, ok] =:= Results -> ok;
        true -> Results
    end.

test_tcp_double_close() ->
    {ok, Socket} = gen_tcp:listen(10543, [{active, false}]),
    ok = gen_tcp:close(Socket),
    ok = gen_tcp:close(Socket),
    {error, closed} = gen_tcp:recv(Socket, 512, 5000),
    ok.

%% A listener closes when the process owning it exits.
test_close_listen_socket_on_owner_exit() ->
    ok = test_close_listen_socket_on_owner_exit(inet),
    ok = test_close_listen_socket_on_owner_exit(socket).

test_close_listen_socket_on_owner_exit(Backend) ->
    etest:flush_msg_queue(),
    Parent = self(),
    {Owner, OwnerMonitor} = spawn_opt(
        fun() ->
            {ok, ListenSocket} = gen_tcp:listen(0, [{inet_backend, Backend}, {active, false}]),
            {ok, {_, Port}} = inet:sockname(ListenSocket),
            Parent ! {listening, Port},
            receive
                stop -> ok
            end
        end,
        [monitor]
    ),
    Port =
        receive
            {listening, P} -> P
        after 5000 -> throw({timeout, test_close_listen_socket_on_owner_exit, ?LINE})
        end,
    Owner ! stop,
    receive
        {'DOWN', OwnerMonitor, process, Owner, _} -> ok
    after 5000 -> throw({timeout, test_close_listen_socket_on_owner_exit, ?LINE})
    end,
    ok = wait_connect_fails(Port, 100),
    ok.

%% Moving the controlling process moves the owner: the old owner exiting
%% keeps the listener, the new owner exiting closes it.
test_controlling_process_owner_exit() ->
    etest:flush_msg_queue(),
    Parent = self(),
    {Owner, OwnerMonitor} = spawn_opt(
        fun() ->
            {ok, ListenSocket} = gen_tcp:listen(0, [{inet_backend, inet}, {active, false}]),
            {ok, {_, Port}} = inet:sockname(ListenSocket),
            NewOwner = spawn(fun() ->
                receive
                    stop -> ok
                end
            end),
            ok = gen_tcp:controlling_process(ListenSocket, NewOwner),
            Parent ! {listening, ListenSocket, Port, NewOwner},
            receive
                stop -> ok
            end
        end,
        [monitor]
    ),
    {ListenSocket, Port, NewOwner} =
        receive
            {listening, L, P, N} -> {L, P, N}
        after 5000 -> throw({timeout, test_controlling_process_owner_exit, ?LINE})
        end,
    Owner ! stop,
    receive
        {'DOWN', OwnerMonitor, process, Owner, _} -> ok
    after 5000 -> throw({timeout, test_controlling_process_owner_exit, ?LINE})
    end,
    {ok, Client} = gen_tcp:connect({127, 0, 0, 1}, Port, [{inet_backend, inet}, {active, false}]),
    ok = gen_tcp:close(Client),
    NewOwnerMonitor = erlang:monitor(process, NewOwner),
    NewOwner ! stop,
    receive
        {'DOWN', NewOwnerMonitor, process, NewOwner, _} -> ok
    after 5000 -> throw({timeout, test_controlling_process_owner_exit, ?LINE})
    end,
    ok = wait_connect_fails(Port, 100),
    _ = ListenSocket,
    ok.

%% On the socket backend the gen_server serving each socket owns the
%% underlying socket: closing the listener must not close accepted sockets.
test_socket_backend_accepted_survives_listen_close() ->
    etest:flush_msg_queue(),
    {ok, ListenSocket} = gen_tcp:listen(0, [{inet_backend, socket}, {active, false}, binary]),
    {ok, {_, Port}} = inet:sockname(ListenSocket),
    Self = self(),
    Acceptor = spawn(fun() ->
        {ok, Server} = gen_tcp:accept(ListenSocket),
        Self ! {accepted, Server},
        receive
            stop -> ok
        end
    end),
    {ok, Client} = gen_tcp:connect({127, 0, 0, 1}, Port, [
        {inet_backend, socket}, {active, true}, binary
    ]),
    Server =
        receive
            {accepted, S} -> S
        after 5000 ->
            throw({timeout, test_socket_backend_accepted_survives_listen_close, ?LINE})
        end,
    ok = gen_tcp:close(ListenSocket),
    timer:sleep(50),
    ok = gen_tcp:send(Server, <<"hi">>),
    receive
        {tcp, Client, <<"hi">>} -> ok
    after 5000 -> throw({timeout, waiting_for_data, ?LINE})
    end,
    ok = gen_tcp:close(Server),
    Acceptor ! stop,
    ok = gen_tcp:close(Client),
    ok.

%% Moving the controlling process on the socket backend: the old owner
%% exiting must keep the socket open.
test_socket_backend_controlling_process_owner_exit() ->
    etest:flush_msg_queue(),
    {ok, ListenSocket} = gen_tcp:listen(0, [{inet_backend, inet}, {active, false}, binary]),
    {ok, {_, Port}} = inet:sockname(ListenSocket),
    Self = self(),
    Acceptor = spawn(fun() ->
        {ok, Server} = gen_tcp:accept(ListenSocket),
        Self ! {accepted, Server},
        receive
            {recv, ReplyTo} ->
                ReplyTo ! {server_recv, gen_tcp:recv(Server, 0, 5000)},
                receive
                    stop -> ok
                end
        end
    end),
    {Owner, OwnerMonitor} = spawn_opt(
        fun() ->
            {ok, Socket} = gen_tcp:connect({127, 0, 0, 1}, Port, [
                {inet_backend, socket}, {active, true}, binary
            ]),
            NewOwner = spawn(fun() ->
                receive
                    stop -> ok
                end
            end),
            ok = gen_tcp:controlling_process(Socket, NewOwner),
            Self ! {connected, Socket, NewOwner},
            receive
                stop -> ok
            end
        end,
        [monitor]
    ),
    {Socket, NewOwner} =
        receive
            {connected, S, N} -> {S, N}
        after 5000 -> throw({timeout, test_socket_backend_controlling_process_owner_exit, ?LINE})
        end,
    receive
        {accepted, _Server} -> ok
    after 5000 -> throw({timeout, test_socket_backend_controlling_process_owner_exit, ?LINE})
    end,
    Owner ! stop,
    receive
        {'DOWN', OwnerMonitor, process, Owner, _} -> ok
    after 5000 -> throw({timeout, test_socket_backend_controlling_process_owner_exit, ?LINE})
    end,
    ok = gen_tcp:send(Socket, <<"still open">>),
    Acceptor ! {recv, self()},
    receive
        {server_recv, {ok, <<"still open">>}} -> ok
    after 5000 -> throw({timeout, waiting_for_recv, ?LINE})
    end,
    NewOwnerMonitor = erlang:monitor(process, NewOwner),
    NewOwner ! stop,
    receive
        {'DOWN', NewOwnerMonitor, process, NewOwner, _} -> ok
    after 5000 -> throw({timeout, test_socket_backend_controlling_process_owner_exit, ?LINE})
    end,
    ok = wait_gen_tcp_send_closed(Socket, 100),
    Acceptor ! stop,
    ok = gen_tcp:close(ListenSocket),
    ok.

%% An accepted socket closes when the process that accepted it exits.
test_socket_backend_accepted_owner_exit() ->
    etest:flush_msg_queue(),
    {ok, ListenSocket} = gen_tcp:listen(0, [{inet_backend, socket}, {active, false}]),
    {ok, {_, Port}} = inet:sockname(ListenSocket),
    Self = self(),
    {Acceptor, AcceptorMonitor} = spawn_opt(
        fun() ->
            {ok, Server} = gen_tcp:accept(ListenSocket),
            Self ! {accepted, Server}
        end,
        [monitor]
    ),
    {ok, Client} = gen_tcp:connect({127, 0, 0, 1}, Port, [{inet_backend, inet}, {active, false}]),
    Server =
        receive
            {accepted, S} -> S
        after 5000 -> throw({timeout, waiting_for_accepted_socket, ?LINE})
        end,
    receive
        {'DOWN', AcceptorMonitor, process, Acceptor, _} -> ok
    after 5000 -> throw({timeout, waiting_for_acceptor_down, ?LINE})
    end,
    ok = wait_gen_tcp_send_closed(Server, 100),
    ok = gen_tcp:close(Client),
    ok = gen_tcp:close(ListenSocket),
    ok.

%% An accepted inet socket closes when the accepting process exits, while the
%% listener stays usable.
test_inet_backend_accepted_owner_exit() ->
    etest:flush_msg_queue(),
    {ok, ListenSocket} = gen_tcp:listen(0, [{inet_backend, inet}, {active, false}]),
    {ok, {_, Port}} = inet:sockname(ListenSocket),
    Self = self(),
    {Acceptor, AcceptorMonitor} = spawn_opt(
        fun() ->
            {ok, Server} = gen_tcp:accept(ListenSocket),
            Self ! {accepted, Server}
        end,
        [monitor]
    ),
    {ok, Client1} = gen_tcp:connect({127, 0, 0, 1}, Port, [{inet_backend, inet}, {active, false}]),
    Server1 =
        receive
            {accepted, S} -> S
        after 5000 -> throw({timeout, waiting_for_accepted_socket, ?LINE})
        end,
    receive
        {'DOWN', AcceptorMonitor, process, Acceptor, _} -> ok
    after 5000 -> throw({timeout, waiting_for_acceptor_down, ?LINE})
    end,
    ok = wait_gen_tcp_send_closed(Server1, 100),
    {ok, Client2} = gen_tcp:connect({127, 0, 0, 1}, Port, [{inet_backend, inet}, {active, false}]),
    {ok, Server2} = gen_tcp:accept(ListenSocket),
    ok = gen_tcp:close(Server2),
    ok = gen_tcp:close(Client2),
    ok = gen_tcp:close(Client1),
    ok = gen_tcp:close(ListenSocket),
    ok.

wait_connect_fails(_Port, 0) ->
    error(listener_still_open);
wait_connect_fails(Port, Retries) ->
    case gen_tcp:connect({127, 0, 0, 1}, Port, [{inet_backend, inet}, {active, false}]) of
        {error, _} ->
            ok;
        {ok, Socket} ->
            ok = gen_tcp:close(Socket),
            timer:sleep(10),
            wait_connect_fails(Port, Retries - 1)
    end.

wait_gen_tcp_send_closed(_Socket, 0) ->
    error(socket_still_open);
wait_gen_tcp_send_closed(Socket, Retries) ->
    case gen_tcp:send(Socket, <<"closed">>) of
        {error, _} ->
            ok;
        ok ->
            timer:sleep(10),
            wait_gen_tcp_send_closed(Socket, Retries - 1)
    end.

test_recv_negative_length() ->
    Options = [{inet_backend, inet}, binary, {active, false}],
    {ok, ListenSocket} = gen_tcp:listen(0, Options),
    {ok, {_Address, Port}} = inet:sockname(ListenSocket),
    {ok, Client} = gen_tcp:connect({127, 0, 0, 1}, Port, Options),
    {ok, Server} = gen_tcp:accept(ListenSocket),
    ok = gen_tcp:send(Server, <<"hello">>),
    {error, badarg} = gen_tcp:recv(Client, -1, 5000),
    {ok, <<"hello">>} = gen_tcp:recv(Client, 5, 5000),
    ok = gen_tcp:close(Client),
    ok = gen_tcp:close(Server),
    ok = gen_tcp:close(ListenSocket).

%% @private
%% A connection accepted after the waiting acceptor was killed must not take
%% the listening socket down with it.
test_accepting_process_killed() ->
    etest:flush_msg_queue(),
    {ok, ListenSocket} = gen_tcp:listen(0, [{inet_backend, socket}, {active, false}]),
    {ok, {_, Port}} = inet:sockname(ListenSocket),
    Self = self(),
    {DeadAcceptor, DeadMonitor} = spawn_opt(
        fun() ->
            Self ! accepting,
            gen_tcp:accept(ListenSocket)
        end,
        [monitor]
    ),
    receive
        accepting -> ok
    after 5000 -> throw({timeout, waiting_for_dead_acceptor, ?LINE})
    end,
    timer:sleep(50),
    true = exit(DeadAcceptor, kill),
    receive
        {'DOWN', DeadMonitor, process, DeadAcceptor, _} -> ok
    after 5000 -> throw({timeout, waiting_for_dead_acceptor_down, ?LINE})
    end,
    LiveAcceptor = spawn(fun() ->
        Self ! {accept_result, self(), gen_tcp:accept(ListenSocket)},
        receive
            stop -> ok
        end
    end),
    timer:sleep(50),
    {ok, Client1} = gen_tcp:connect({127, 0, 0, 1}, Port, [{inet_backend, inet}, {active, false}]),
    {ok, Client2} = gen_tcp:connect({127, 0, 0, 1}, Port, [{inet_backend, inet}, {active, false}]),
    Server =
        receive
            {accept_result, LiveAcceptor, {ok, ServerSocket}} -> ServerSocket
        after 5000 -> throw({timeout, waiting_for_live_accept, ?LINE})
        end,
    ok = gen_tcp:close(Server),
    LiveAcceptor ! stop,
    ok = gen_tcp:close(Client1),
    ok = gen_tcp:close(Client2),
    ok = gen_tcp:close(ListenSocket),
    ok.

%% gen_tcp:send/2 on a socket whose peer does not read blocks the sender, but
%% not the process serving the socket: another process can still use the
%% socket, and closing it unblocks the sender with {error, closed}.
test_send_backpressure() ->
    etest:flush_msg_queue(),
    Options = [{inet_backend, socket}, {active, false}],
    {ok, ListenSocket} = gen_tcp:listen(0, Options),
    {ok, {_Address, Port}} = inet:sockname(ListenSocket),
    Self = self(),
    Acceptor = spawn_link(fun() ->
        {ok, ServerSocket} = gen_tcp:accept(ListenSocket),
        Self ! {accepted, self()},
        receive
            close_server -> ok = gen_tcp:close(ServerSocket)
        end
    end),
    {ok, Socket} = gen_tcp:connect({127, 0, 0, 1}, Port, Options),
    receive
        {accepted, Acceptor} -> ok
    after 5000 -> throw({timeout, test_send_backpressure, ?LINE})
    end,
    %% Much more than the socket buffers can hold: the sender blocks.
    Data = binary:copy(<<0>>, 64 * 1024 * 1024),
    Sender = spawn(fun() ->
        Self ! {send_result, self(), gen_tcp:send(Socket, Data)}
    end),
    {error, timeout} = gen_tcp:recv(Socket, 0, 500),
    {error, timeout} = gen_tcp:recv(Socket, 0, 500),
    ok = gen_tcp:close(Socket),
    ok =
        receive
            {send_result, Sender, {error, closed}} -> ok;
            {send_result, Sender, Other} -> {unexpected_send_result, Other}
        after 5000 -> throw({timeout, test_send_backpressure, ?LINE})
        end,
    Acceptor ! close_server,
    ok = gen_tcp:close(ListenSocket),
    ok.
