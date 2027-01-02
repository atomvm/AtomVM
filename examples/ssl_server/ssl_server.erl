%%
%% This file is part of AtomVM.
%%
%% Copyright 2026 Winford <winford@object.stream>
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%    http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.
%%
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%%

%% A TLS server on port 8443: it sends a greeting to each client, then closes
%% the connection.
-module(ssl_server).

-export([start/0]).

start() ->
    ok = ssl:start(),
    % The certificate and the key are packed in the AVM file, under
    % ssl_server/priv/certs/, by the CMakeLists.txt of this directory, and read
    % with atomvm:read_priv/2.
    {ok, Cert} = ssl:x509_crt_parse(atomvm:read_priv(ssl_server, "certs/server.pem")),
    {ok, Key} = ssl:pk_parse_key(atomvm:read_priv(ssl_server, "certs/server_key.pem"), <<>>),
    {ok, ListenSocket} = ssl:listen(8443, [
        {cert, Cert},
        {key, Key},
        {verify, verify_none},
        {active, false}
    ]),
    io:format("TLS server listening on port 8443~n"),
    accept_loop(ListenSocket).

accept_loop(ListenSocket) ->
    case ssl:transport_accept(ListenSocket) of
        {ok, HsSocket} ->
            case ssl:handshake(HsSocket) of
                {ok, SSLSocket} ->
                    spawn(fun() -> handle_client(SSLSocket) end),
                    accept_loop(ListenSocket);
                {error, Reason} ->
                    io:format("Handshake error: ~p~n", [Reason]),
                    accept_loop(ListenSocket)
            end;
        {error, closed} ->
            io:format("Listen socket closed~n");
        {error, Reason} ->
            io:format("Accept error: ~p~n", [Reason]),
            accept_loop(ListenSocket)
    end.

handle_client(SSLSocket) ->
    case ssl:recv(SSLSocket, 0) of
        {ok, Data} ->
            io:format("Received: ~p~n", [Data]),
            ok = ssl:send(SSLSocket, <<"Hello from TLS server!\n">>),
            ok = ssl:close(SSLSocket);
        {error, closed} ->
            io:format("Connection closed~n");
        {error, Reason} ->
            io:format("Error: ~p~n", [Reason])
    end.
