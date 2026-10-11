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
    case erlang:system_info(machine) of
        "ATOM" ->
            ok = test_send_backpressure();
        "BEAM" ->
            ok
    end,
    ok = test_nodelay(),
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
    lists:foreach(
        fun(Backend) ->
            {ok, Socket} = gen_tcp:listen(0, Backend ++ [{active, false}]),
            ok = gen_tcp:close(Socket),
            %% OTP returns ok for close/1 even on an already closed socket
            ok = gen_tcp:close(Socket),
            case {erlang:system_info(machine), Backend} of
                {"BEAM", [{inet_backend, socket}]} ->
                    {error, einval} = gen_tcp:recv(Socket, 512, 5000);
                _ ->
                    {error, closed} = gen_tcp:recv(Socket, 512, 5000)
            end
        end,
        [[], [{inet_backend, socket}]]
    ),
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

test_nodelay() ->
    lists:foreach(
        fun(Backend) ->
            lists:foreach(fun(Value) -> test_nodelay(Backend, Value) end, [false, true]),
            ok = invalid_option_rejected(fun() ->
                gen_tcp:listen(0, Backend ++ [{nodelay, invalid}])
            end),
            {ok, UDP} = gen_udp:open(0, Backend),
            case erlang:system_info(machine) of
                "ATOM" ->
                    % AtomVM rejects TCP-only options on UDP sockets.
                    {error, einval} = inet:setopts(UDP, [{nodelay, true}]),
                    {error, einval} = inet:getopts(UDP, [nodelay]),
                    {error, einval} = inet:setopts(UDP, []),
                    {error, einval} = inet:getopts(UDP, []),
                    {error, einval} = inet:setopts(garbage, []),
                    {error, einval} = inet:getopts(garbage, []);
                _ ->
                    % BEAM's native inet accepts nodelay on UDP sockets.
                    ok
            end,
            ok = gen_udp:close(UDP),
            ok = invalid_option_rejected(fun() -> inet:setopts(garbage, []) end),
            ok = invalid_option_rejected(fun() -> inet:getopts(garbage, []) end),
            ok = invalid_option_rejected(fun() -> inet:setopts(garbage, [{nodelay, true}]) end)
        end,
        [[], [{inet_backend, socket}]]
    ),
    ok.

% Invalid options must be rejected: AtomVM drivers return error tuples, while
% BEAM's native inet/gen_tcp implementations raise badarg variants.
invalid_option_rejected(F) ->
    try F() of
        {ok, _} -> fail;
        ok -> fail;
        _ -> ok
    catch
        _:_ -> ok
    end.

test_nodelay(Backend, Value) ->
    % {inet_backend, ...} must come first: BEAM's gen_tcp rejects option lists
    % where it does not precede other options.
    Options = Backend ++ [{active, false}],
    {ok, Listener} = gen_tcp:listen(0, Options ++ [{nodelay, Value}]),
    {ok, {_, Port}} = inet:sockname(Listener),
    {ok, [{nodelay, Value}]} = inet:getopts(Listener, [nodelay]),
    {ok, Client} = gen_tcp:connect({127, 0, 0, 1}, Port, Options ++ [{nodelay, not Value}]),
    {ok, Accepted} = gen_tcp:accept(Listener),
    {ok, [{nodelay, Value}]} = inet:getopts(Accepted, [nodelay]),
    {ok, [{nodelay, ClientValue}]} = inet:getopts(Client, [nodelay]),
    true = ClientValue =:= not Value,
    ok = invalid_option_rejected(
        fun() -> gen_tcp:connect({127, 0, 0, 1}, Port, Options ++ [{nodelay, invalid}]) end
    ),
    ok = invalid_option_rejected(fun() -> inet:setopts(Accepted, [{nodelay, 1}]) end),
    ok = invalid_option_rejected(fun() -> inet:setopts(Accepted, [{unsupported, true}]) end),
    ok = invalid_option_rejected(fun() -> inet:setopts(Accepted, invalid) end),
    ok = invalid_option_rejected(fun() -> inet:getopts(Accepted, [unsupported]) end),
    ok = invalid_option_rejected(fun() ->
        inet:setopts(Accepted, [{nodelay, not Value}, {unsupported, true}])
    end),
    {ok, [{nodelay, Value}]} = inet:getopts(Accepted, [nodelay]),
    ok = inet:setopts(Accepted, [{nodelay, not Value}]),
    {ok, [{nodelay, ClientValue}]} = inet:getopts(Accepted, [nodelay]),
    ok = inet:setopts(Accepted, [{nodelay, Value}]),
    %% Changing a listener affects future accepts, not existing connections.
    ok = inet:setopts(Listener, [{nodelay, not Value}]),
    {ok, [{nodelay, ClientValue}]} = inet:getopts(Listener, [nodelay]),
    {ok, [{nodelay, Value}]} = inet:getopts(Accepted, [nodelay]),
    {ok, NextClient} = gen_tcp:connect({127, 0, 0, 1}, Port, Options),
    {ok, [{nodelay, false}]} = inet:getopts(NextClient, [nodelay]),
    {ok, NextAccepted} = gen_tcp:accept(Listener),
    {ok, [{nodelay, ClientValue}]} = inet:getopts(NextAccepted, [nodelay]),
    ok = gen_tcp:close(NextAccepted),
    ok = gen_tcp:close(NextClient),
    ok = gen_tcp:close(Accepted),
    % Closed sockets reject option calls: {error, closed} on AtomVM, einval on BEAM.
    ok = invalid_option_rejected(fun() -> inet:setopts(Accepted, [{nodelay, true}]) end),
    ok = invalid_option_rejected(fun() -> inet:getopts(Accepted, [nodelay]) end),
    ok = gen_tcp:close(Client),
    ok = gen_tcp:close(Listener),
    ok.
