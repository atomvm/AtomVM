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

-module(test_gen_udp).

-export([test/0, start_sender/3]).

-include("etest.hrl").

test() ->
    [
        ok = test_send_receive(SpawnControllingProcess, IsActive, Mode, BackendOption)
     || SpawnControllingProcess <- [false, true],
        IsActive <- [false, true],
        Mode <- [binary, list],
        BackendOption <- [[{inet_backend, inet}], [{inet_backend, socket}]]
    ],
    ok = test_close_on_owner_exit(),
    ok.

test_send_receive(SpawnControllingProcess, IsActive, Mode, BackendOption) ->
    io:format("GEN_UDP-TEST> SpawnControllingProcess=~p IsActive=~p Mode=~p Backendoption=~p~n", [
        SpawnControllingProcess, IsActive, Mode, BackendOption
    ]),

    {ok, Socket} = gen_udp:open(0, BackendOption ++ [{active, IsActive}, Mode]),
    {ok, Port} = inet:port(Socket),

    Self = self(),
    F = fun() ->
        case SpawnControllingProcess of
            true -> Self ! ready;
            _ -> ok
        end,
        NumReceived = count_received(Socket, IsActive, Mode),
        case SpawnControllingProcess of
            true ->
                case SpawnControllingProcess of
                    true -> Self ! {done, NumReceived};
                    _ -> ok
                end;
            false ->
                ok
        end,
        NumReceived
    end,

    case SpawnControllingProcess of
        true ->
            Pid = spawn(F),
            gen_udp:controlling_process(Socket, Pid),
            receive
                ready -> ok
            after 10000 ->
                error({timeout, ?MODULE, ?LINE})
            end;
        false ->
            ok
    end,

    NumToSend = 10,
    {Sender, SenderMonitor} = erlang:spawn_opt(
        ?MODULE, start_sender, [Socket, Port, make_messages(NumToSend)], [monitor]
    ),

    NumReceived =
        case SpawnControllingProcess of
            true ->
                receive
                    {done, Received} ->
                        Received
                after 10000 ->
                    error({timeout, ?MODULE, ?LINE})
                end;
            false ->
                F()
        end,
    Sender ! stop,
    receive
        {'DOWN', SenderMonitor, process, Sender, normal} -> ok
    after 10000 ->
        error({timeout, ?MODULE, ?LINE})
    end,

    ?ASSERT_TRUE((0 < NumReceived) and (NumReceived =< NumToSend)),
    %% NB. Might be closed if controlling process terminates
    case SpawnControllingProcess of
        true ->
            catch gen_udp:close(Socket);
        _ ->
            ok = gen_udp:close(Socket)
    end,
    ok.

test_close_on_owner_exit() ->
    ok = test_close_on_owner_exit(inet),
    ok = test_close_on_owner_exit(socket).

test_close_on_owner_exit(Backend) ->
    etest:flush_msg_queue(),
    Parent = self(),
    {Owner, OwnerMonitor} = spawn_opt(
        fun() ->
            {ok, Socket} = gen_udp:open(0, [{inet_backend, Backend}, {active, false}]),
            {ok, {_, Port}} = inet:sockname(Socket),
            Parent ! {socket, Socket, Port},
            receive
                stop -> ok
            end
        end,
        [monitor]
    ),
    {Socket, Port} =
        receive
            {socket, S, P} -> {S, P}
        after 5000 -> error({timeout, waiting_for_socket})
        end,
    Owner ! stop,
    receive
        {'DOWN', OwnerMonitor, process, Owner, _} -> ok
    after 5000 -> error({timeout, waiting_for_owner_down})
    end,
    ok = wait_udp_closed(Socket, Port, 100),
    ok.

wait_udp_closed(_Socket, _Port, 0) ->
    error(socket_still_open);
wait_udp_closed(Socket, Port, Retries) ->
    case gen_udp:send(Socket, {127, 0, 0, 1}, Port, <<"closed">>) of
        {error, closed} ->
            ok;
        ok ->
            timer:sleep(10),
            wait_udp_closed(Socket, Port, Retries - 1);
        Other ->
            error({unexpected_send_result, Other})
    end.

make_messages(0) ->
    [];
make_messages(N) ->
    [<<"foo">> | make_messages(N - 1)].

start_sender(Socket, Port, Msgs) ->
    send(Socket, Port, Msgs),
    receive
        stop ->
            ok
    end.

send(_Socket, _Port, []) ->
    ok;
send(Socket, Port, [Msg | Rest]) ->
    gen_udp:send(Socket, {127, 0, 0, 1}, Port, Msg),
    send(Socket, Port, Rest).

count_received(_Socket, true = _IsActive, Mode) ->
    count_active_received(Mode, 0);
count_received(Socket, false = _IsActive, Mode) ->
    count_passive_received(Socket, Mode, 0).

count_active_received(Mode, I) ->
    receive
        {udp, _Pid, _Address, _Port, <<"foo">>} when Mode =:= binary ->
            count_active_received(Mode, I + 1);
        {udp, _Pid, _Address, _Port, "foo"} when Mode =:= list ->
            count_active_received(Mode, I + 1);
        Other ->
            erlang:display({count_active_received, unexpected, Other}),
            count_active_received(Mode, I)
    after 2000 ->
        I
    end.

count_passive_received(Socket, Mode, I) ->
    case gen_udp:recv(Socket, 0, 2000) of
        {ok, {_Address, _Port, <<"foo">>}} when Mode =:= binary ->
            count_passive_received(Socket, Mode, I + 1);
        {ok, {_Address, _Port, "foo"}} when Mode =:= list ->
            count_passive_received(Socket, Mode, I + 1);
        {error, timeout} ->
            I;
        Other ->
            erlang:display({count_passive_received, unexpected, Other}),
            count_passive_received(Socket, Mode, I)
    end.
