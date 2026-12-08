%
% This file is part of AtomVM.
%
% Copyright 2026 Winford (UncleGrumpy)
%
% Licensed under the Apache License, Version 2.0 (the "License");
% you may not use this file except in compliance with the License.
% You may obtain a copy of the License at
%
%     http://www.apache.org/licenses/LICENSE-2.0
%
% Unless required by applicable law or agreed to in writing, software
% distributed under the License is distributed on an "AS IS" BASIS,
% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
% See the License for the specific language governing permissions and
% limitations under the License.
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_tcp_reuseaddr_net).
-export([start/0]).

% Connected-socket tests for the {reuseaddr, true} gen_tcp:listen/2 option:
% close a connection from the server side first, so the listening port is
% left in TIME_WAIT, then rebind the same port.
%
% Unlike the listen-only test_tcp_reuseaddr, this test needs a network
% interface with an address, as a TCP connection is made over the loopback
% address; test_main.c brings the network up before running it.

start() ->
    try
        ok = time_wait_rebind(socket),
        % test_main.c expects this to differ by ESP-IDF version: >= 5.4 expects
        % 0 = {reuseaddr, true} worked, < 5.4 expects 1 = rejected with badarg.
        time_wait_rebind(inet)
    catch
        Class:Reason:Stack ->
            % avm_test_case does not print crash reports on esp32; return the
            % failure so it is visible in the test output.
            io:format("test_tcp_reuseaddr_net failed: ~w:~w~n~w~n", [Class, Reason, Stack]),
            2
    end.

% A connection closed by the server side leaves the listen port in TIME_WAIT;
% with {reuseaddr, true} the same port must be rebindable right away, as on
% OTP.
%
% On the inet backend, {reuseaddr, true} requires the synchronous tcp/ip
% callback of the lwIP shipped with ESP-IDF >= 5.4; older ESP-IDF rejects
% it with badarg (see socket_driver.c).  Return which outcome was seen (0 =
% option worked, 1 = option rejected), for test_main.c to check against the
% ESP-IDF version it was built with.  The socket backend supports the option
% on all ESP-IDF versions.
time_wait_rebind(socket) ->
    {ok, ListenSocket} = test_tcp_reuseaddr:listen_with_reuseaddr(0, socket),
    time_wait_rebind_port(socket, ListenSocket);
time_wait_rebind(inet) ->
    case test_tcp_reuseaddr:listen_with_reuseaddr(0, inet) of
        {error, badarg} ->
            1;
        {ok, ListenSocket} ->
            ok = time_wait_rebind_port(inet, ListenSocket),
            0
    end.

time_wait_rebind_port(Backend, ListenSocket) ->
    {ok, {_Address, Port}} = inet:sockname(ListenSocket),
    {ok, ClientSocket} = gen_tcp:connect(
        {127, 0, 0, 1}, Port, [binary, {active, false}, {inet_backend, Backend}]
    ),
    {ok, ServerSocket} = gen_tcp:accept(ListenSocket),
    ok = gen_tcp:close(ServerSocket),
    % Wait for the client to see the close, so the server side is already in
    % TIME_WAIT before the port is rebound.
    {error, closed} = gen_tcp:recv(ClientSocket, 0, 5000),
    ok = gen_tcp:close(ClientSocket),
    ok = gen_tcp:close(ListenSocket),
    timer:sleep(50),
    {ok, ListenSocket2} = test_tcp_reuseaddr:listen_with_reuseaddr(Port, Backend),
    ok = gen_tcp:close(ListenSocket2),
    ok.
