%
% This file is part of AtomVM.
%
% Copyright 2023 Paul Guyot <pguyot@kallisys.net>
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

-module(test_ssl).

-export([test/0]).

-include("etest.hrl").

%% The TLS server tests use the self-signed certificate and key of
%% tests/certs/, which the tests that parse them read here: from the AVM with
%% atomvm:read_priv/2 on AtomVM, and with file:read_file/1 from the copy that
%% CMake places under test_ssl/priv/certs/ in the build directory on the BEAM.
%% Tests of the AtomVM extensions of the ssl module, which OTP does not have,
%% and of behaviours where AtomVM reports its own error terms only run on
%% AtomVM.
read_cert_bin() ->
    read_test_file("certs/server.pem").

read_key_bin() ->
    read_test_file("certs/server_key.pem").

read_test_file(Path) ->
    case erlang:system_info(machine) of
        "BEAM" ->
            file:read_file("test_ssl/priv/" ++ Path);
        _ ->
            case atomvm:read_priv(test_ssl, Path) of
                undefined -> {error, not_found};
                Bin -> {ok, Bin}
            end
    end.

test() ->
    case is_ssl_available() of
        true ->
            test_ssl();
        false ->
            io:format("Warning: skipping test_ssl as ssl is not available~n"),
            ok
    end.

is_ssl_available() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            true;
        _ ->
            try
                ssl:nif_init(),
                true
            catch
                error:undef ->
                    false
            end
    end.

test_ssl() ->
    ok = ssl:start(),
    ok = test_start_twice(),
    ok = test_negotiated_tls_version(),
    ok = test_connect_close(),
    ok = test_connect_error(),
    ok = test_peer_close_during_handshake(),
    ok = test_send_recv(),
    ok = test_send_recv_zero(),
    ok = test_server_tls(),
    ok = ssl:stop(),
    ok.

test_negotiated_tls_version() ->
    % Bound DNS, handshake and response reads: AtomVM's SSL API has no timeout.
    {Pid, Ref} = spawn_monitor(fun check_negotiated_tls_version/0),
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok;
        {'DOWN', Ref, process, Pid, Reason} -> erlang:error({tls_test_failed, Reason})
    after 30000 ->
        exit(Pid, kill),
        erlang:error(tls_test_timeout)
    end.

check_negotiated_tls_version() ->
    Expected = expected_tls_version(),
    {ok, SSLSocket} = ssl:connect("check-tls.akamai.io", 443, [
        {verify, verify_none}, {active, false}, {binary, true}
    ]),
    try
        % HTTP/1.0 avoids chunked transfer encoding and closes after the response.
        ok = ssl:send(SSLSocket, [
            <<"GET /v1/tlsinfo.json HTTP/1.0\r\nHost: check-tls.akamai.io\r\n">>,
            <<"Connection: close\r\n\r\n">>
        ]),
        Response = recv_response(SSLSocket, []),
        [Headers, Body] = binary:split(Response, <<"\r\n\r\n">>),
        [Status | HeaderLines] = binary:split(Headers, <<"\r\n">>, [global]),
        [_, <<"200">>, _] = binary:split(Status, <<" ">>, [global]),
        [Length] = [Value || <<"Content-Length: ", Value/binary>> <- HeaderLines],
        BodySize = binary_to_integer(Length),
        BodySize = byte_size(Body),
        Negotiated = tls_version_field(Body),
        io:format("TLS negotiated ~s; expected ~s~n", [Negotiated, Expected]),
        Expected = Negotiated,
        ok
    after
        ok = ssl:close(SSLSocket)
    end.

tls_version_field(Body) ->
    {Pos, Len} = binary:match(Body, <<"\"tls_version\"">>),
    Rest = binary:part(Body, Pos + Len, byte_size(Body) - Pos - Len),
    [_, Version | _] = binary:split(Rest, <<"\"">>, [global]),
    Version.

recv_response(SSLSocket, Acc) ->
    case ssl:recv(SSLSocket, 0) of
        {ok, Data} -> recv_response(SSLSocket, [Data | Acc]);
        {error, closed} -> iolist_to_binary(lists:reverse(Acc));
        % AtomVM exposes MBEDTLS_ERR_SSL_PEER_CLOSE_NOTIFY as an integer.
        {error, -16#7880} -> iolist_to_binary(lists:reverse(Acc));
        {error, Reason} -> erlang:error({tls_recv_failed, Reason})
    end.

expected_tls_version() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            case lists:member('tlsv1.3', proplists:get_value(supported, ssl:versions())) of
                true -> <<"tls1.3">>;
                false -> <<"tls1.2">>
            end;
        _ ->
            expected_atomvm_tls_version()
    end.

% The flag reflects the build configuration, not the observed negotiation.
-ifdef(TEST_SSL_TLS13).
expected_atomvm_tls_version() ->
    {<<"mbedtls">>, Version, _} = lists:keyfind(<<"mbedtls">>, 1, crypto:info_lib()),
    if
        Version >= 16#03060100 -> <<"tls1.3">>;
        true -> <<"tls1.2">>
    end.
-else.
expected_atomvm_tls_version() ->
    <<"tls1.2">>.
-endif.

test_start_twice() ->
    ok = ssl:start().

test_connect_close() ->
    {ok, SSLSocket} = ssl:connect("test.atomvm.org", 443, [{verify, verify_none}, {active, false}]),
    ok = ssl:close(SSLSocket).

test_connect_error() ->
    {error, _Error} = ssl:connect("test.atomvm.org", 80, [{verify, verify_none}, {active, false}]),
    ok.

%% A peer that closes the TCP connection during the handshake is reported as
%% {error, closed}, matching OTP, instead of a raw mbedTLS error.
test_peer_close_during_handshake() ->
    {ok, ListenSocket} = gen_tcp:listen(18459, [{active, false}, {reuseaddr, true}]),
    spawn(fun() ->
        {ok, Sock} = gen_tcp:accept(ListenSocket),
        ok = gen_tcp:close(Sock)
    end),
    {error, closed} = ssl:connect({127, 0, 0, 1}, 18459, [{verify, verify_none}, {active, false}]),
    ok = gen_tcp:close(ListenSocket),
    ok.

test_send_recv() ->
    {ok, SSLSocket} = ssl:connect("test.atomvm.org", 443, [
        {verify, verify_none}, {active, false}, {binary, true}
    ]),
    UserAgent = erlang:system_info(machine),
    ok = ssl:send(SSLSocket, [
        <<"GET / HTTP/1.1\r\nHost: test.atomvm.org\r\nUser-Agent: ">>, UserAgent, <<"\r\n\r\n">>
    ]),
    {ok, <<"HTTP/1.1 200 OK">>} = ssl:recv(SSLSocket, 15),
    ok = ssl:close(SSLSocket),
    ok.

test_send_recv_zero() ->
    {ok, SSLSocket} = ssl:connect("test.atomvm.org", 443, [
        {verify, verify_none}, {active, false}, {binary, true}
    ]),
    UserAgent = erlang:system_info(machine),
    ok = ssl:send(SSLSocket, [
        <<"GET / HTTP/1.1\r\nHost: test.atomvm.org\r\nUser-Agent: ">>, UserAgent, <<"\r\n\r\n">>
    ]),
    {ok, <<"HTTP/1.1 200 OK", _/binary>>} = ssl:recv(SSLSocket, 0),
    ok = ssl:close(SSLSocket),
    ok.
%%-----------------------------------------------------------------------------
%% TLS server tests
%%-----------------------------------------------------------------------------

%% CMake packs the files of tests/certs/ into the test AVM as
%% test_ssl/priv/certs/ on AtomVM, and copies them to test_ssl/priv/certs/ in
%% the build directory, where the BEAM run finds them: both machines resolve
%% these paths to the same files.
-define(CERT_FILE, "test_ssl/priv/certs/server.pem").
-define(KEY_FILE, "test_ssl/priv/certs/server_key.pem").
-define(ENCRYPTED_KEY_FILE, "test_ssl/priv/certs/server_key_encrypted.pem").
-define(KEY_PASSWORD, <<"secret">>).

test_server_tls() ->
    case is_server_tls_available() of
        true ->
            ok = test_server_listen_close(),
            ok = test_server_certfile_listen(),
            ok = test_server_cacerts_listen(),
            ok = test_server_handshake_options(),
            ok = test_server_verify_peer(),
            ok = test_server_encrypted_key(),
            ok = test_server_wrong_password(),
            ok = test_server_missing_file(),
            ok = test_server_cert_without_key(),
            ok = test_server_no_stale_certificate(),
            ok = test_server_handshake_timeout(),
            ok = test_server_peer_close_during_handshake(),
            ok = test_server_transport_accept_timeout(),
            ok = test_server_nodelay(),
            ok = test_mode_list(),
            ok = test_active(),
            ok = test_client_active_default(),
            ok = test_active_once(),
            ok = test_active_setopts_false(),
            ok = test_active_controlling_process(),
            ok = test_active_owner_death(),
            ok = test_server_reuseaddr_time_wait(),
            ok = test_server_bad_option(),
            ok = test_server_bad_socket_options(),
            ok = test_x509_crt_parse_binary(),
            ok = test_pk_parse_key_binary(),
            ok;
        false ->
            io:format(
                "Warning: skipping the TLS server tests as server-side TLS is not available~n"
            ),
            ok
    end.

% Server-side TLS is disabled by default on the embedded platforms.
is_server_tls_available() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            true;
        _ ->
            try
                ssl:nif_x509_crt_init(),
                true
            catch
                error:undef ->
                    false
            end
    end.

%% Certificate and key for the server, as OTP options.  On the BEAM, the
%% standard OTP options are used with the copied certificate files; on
%% AtomVM, the certificates are parsed with the ssl module extensions and
%% passed as opaque resources through the cert/key options.
server_options() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            [
                {certfile, ?CERT_FILE},
                {keyfile, ?KEY_FILE},
                {active, false},
                {binary, true},
                {reuseaddr, true},
                {nodelay, true}
            ];
        _ ->
            {ok, CertBin} = read_cert_bin(),
            {ok, KeyBin} = read_key_bin(),
            {ok, Cert} = ssl:x509_crt_parse(CertBin),
            {ok, Key} = ssl:pk_parse_key(KeyBin, <<>>),
            [
                {cert, Cert},
                {key, Key},
                {active, false},
                {binary, true},
                {reuseaddr, true},
                {nodelay, true}
            ]
    end.

test_server_listen_close() ->
    {ok, ListenSocket} = ssl:listen(18443, server_options()),
    ok = ssl:close(ListenSocket),
    ok.

%% Exercise the certfile and keyfile options, which read the files on
%% AtomVM with atomvm:read_priv/2 for priv/ paths and atomvm:posix_open/2 +
%% atomvm:posix_read/2 for any other path.  File names may be strings or
%% binaries.
test_server_certfile_listen() ->
    CertAndKey = fun
        (string) -> [{certfile, ?CERT_FILE}, {keyfile, ?KEY_FILE}];
        (binary) -> [{certfile, list_to_binary(?CERT_FILE)}, {keyfile, list_to_binary(?KEY_FILE)}]
    end,
    lists:foreach(
        fun(Type) ->
            {ok, ListenSocket} = ssl:listen(18444, [{verify, verify_none} | CertAndKey(Type)]),
            ok = ssl:close(ListenSocket)
        end,
        [string, binary]
    ),
    ok.

%% Exercise the cacerts option, which configures the CA chain used to verify
%% client certificates.  The self-signed server certificate is used as the
%% trust anchor.  The cacerts value is a resource of the AtomVM extension
%% ssl:x509_crt_parse/1, so this test only runs on AtomVM.
test_server_cacerts_listen() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        _ ->
            {ok, CertBin} = read_cert_bin(),
            {ok, CA} = ssl:x509_crt_parse(CertBin),
            {ok, ListenSocket} = ssl:listen(
                18445,
                server_options() ++
                    [
                        {cacerts, CA},
                        {verify, verify_peer}
                    ]
            ),
            ok = ssl:close(ListenSocket),
            ok
    end.

%% The options of handshake/3 are merged with those of listen/2 for the
%% connection they are given for only: the listening socket keeps its own
%% configuration, so the options do not carry over to the next connection.
test_server_handshake_options() ->
    Port = 18446,
    {ok, ListenSocket} = ssl:listen(Port, server_options()),
    % With these options the client has to present a certificate, and the
    % client of these tests never does: the handshake fails.
    {error, _} = server_handshake(ListenSocket, Port, [
        {verify, verify_peer},
        {cacertfile, ?CERT_FILE},
        {fail_if_no_peer_cert, true}
    ]),
    discard_client_result(),
    {ok, ServerSocket} = server_handshake(ListenSocket, Port, []),
    ok = ssl:send(ServerSocket, <<"ping">>),
    {ok, <<"pong">>} = ssl:recv(ServerSocket, 4),
    ok = assert_client_result(),
    ok = ssl:close(ServerSocket),
    ok = ssl:close(ListenSocket),
    ok.

%% With {verify, verify_peer}, a client that presents no certificate is
%% rejected unless {fail_if_no_peer_cert, false} is given: fail_if_no_peer_cert
%% defaults to true, as it does since OTP 26.  Like OTP, {verify, verify_peer}
%% also needs the certificates to trust.
test_server_verify_peer() ->
    VerifyPeer = [{cacertfile, ?CERT_FILE}, {verify, verify_peer}],
    {error, {options, incompatible, [{verify, verify_peer}, {cacerts, undefined}]}} = ssl:listen(
        18447,
        server_options() ++
            [
                {verify, verify_peer}
            ]
    ),
    {ok, ListenSocket1} = ssl:listen(18451, server_options() ++ VerifyPeer),
    {error, _} = server_handshake(ListenSocket1, 18451, []),
    discard_client_result(),
    ok = ssl:close(ListenSocket1),
    {ok, ListenSocket2} = ssl:listen(
        18452,
        server_options() ++ VerifyPeer ++
            [
                {fail_if_no_peer_cert, false}
            ]
    ),
    {ok, ServerSocket} = server_handshake(ListenSocket2, 18452, []),
    ok = ssl:send(ServerSocket, <<"ping">>),
    {ok, <<"pong">>} = ssl:recv(ServerSocket, 4),
    ok = assert_client_result(),
    ok = ssl:close(ServerSocket),
    ok = ssl:close(ListenSocket2),
    ok.

%% The password of an encrypted key may be given before or after the keyfile
%% option: the order of the options of listen/2 does not matter.
test_server_encrypted_key() ->
    CertAndEncryptedKey = [{certfile, ?CERT_FILE}, {keyfile, ?ENCRYPTED_KEY_FILE}],
    {ok, ListenSocket1} = ssl:listen(18453, [{password, ?KEY_PASSWORD} | CertAndEncryptedKey]),
    ok = ssl:close(ListenSocket1),
    {ok, ListenSocket2} = ssl:listen(18454, CertAndEncryptedKey ++ [{password, ?KEY_PASSWORD}]),
    ok = ssl:close(ListenSocket2),
    ok.

%% A wrong password is reported for the keyfile option.  This test only runs
%% on AtomVM, as OTP 26 and 27 only read the key at the first handshake.
test_server_wrong_password() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        _ ->
            {error, {options, {keyfile, {?ENCRYPTED_KEY_FILE, _}}}} = ssl:listen(18455, [
                {password, <<"wrong">>},
                {certfile, ?CERT_FILE},
                {keyfile, ?ENCRYPTED_KEY_FILE}
            ]),
            ok
    end.

%% A file that cannot be read is reported for the option that names it, with
%% the term of OTP.  This test only runs on AtomVM, as OTP 26 and 27 only read
%% the files at the first handshake.
test_server_missing_file() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        _ ->
            Missing = "test_ssl/priv/certs/noSuchFile.pem",
            {error, {options, {certfile, {Missing, enoent}}}} = ssl:listen(18456, [
                {certfile, Missing},
                {keyfile, ?KEY_FILE}
            ]),
            ok
    end.

%% A certificate given without its key is rejected, instead of being ignored
%% and making every handshake fail.  This test only runs on AtomVM, as OTP
%% reports the error with a different term.
test_server_cert_without_key() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        _ ->
            {error, {options, {keyfile, undefined}}} = ssl:listen(18457, [{certfile, ?CERT_FILE}]),
            ok
    end.

%% A listen/2 that fails leaves nothing behind: a later listen/2 in the same
%% process does not reuse the certificate of the one that failed.  Like OTP,
%% a key without a certificate is accepted, but no handshake can succeed on
%% such a listener.  This test only runs on AtomVM.  The listener is given
%% {reuseaddr, true}, so that the port of its connection, which the failed
%% handshake leaves in teardown state, can be bound again when the suite is
%% run again.
test_server_no_stale_certificate() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        _ ->
            {error, _} = ssl:listen(18458, [
                {certfile, ?CERT_FILE},
                {keyfile, "test_ssl/priv/certs/noSuchFile.pem"}
            ]),
            {ok, ListenSocket} = ssl:listen(18458, [{keyfile, ?KEY_FILE}, {reuseaddr, true}]),
            {error, _} = server_handshake(ListenSocket, 18458, []),
            discard_client_result(),
            ok = ssl:close(ListenSocket),
            ok
    end.

%% A client that connects with plain TCP but never speaks TLS makes the
%% server-side handshake run into its timeout.
test_server_handshake_timeout() ->
    Port = 18448,
    {ok, ListenSocket} = ssl:listen(Port, server_options()),
    spawn(fun() -> plain_tcp_client(Port) end),
    {ok, HsSocket} = ssl:transport_accept(ListenSocket, 5000),
    {error, timeout} = ssl:handshake(HsSocket, 200),
    ok = ssl:close(ListenSocket),
    ok.

%% A client closing the TCP connection during the server-side handshake ends
%% it with {error, closed}, matching OTP, instead of a raw mbedTLS error.
test_server_peer_close_during_handshake() ->
    Port = 18459,
    {ok, ListenSocket} = ssl:listen(Port, server_options()),
    spawn(fun() ->
        {ok, Sock} = gen_tcp:connect({127, 0, 0, 1}, Port, [{active, false}]),
        ok = gen_tcp:close(Sock)
    end),
    {ok, HsSocket} = ssl:transport_accept(ListenSocket, 5000),
    {error, closed} = ssl:handshake(HsSocket, 5000),
    ok = ssl:close(ListenSocket),
    ok.

test_server_transport_accept_timeout() ->
    {ok, ListenSocket} = ssl:listen(18449, server_options()),
    {error, timeout} = ssl:transport_accept(ListenSocket, 100),
    ok = ssl:close(ListenSocket),
    ok.

%% Both {nodelay, false} and {nodelay, true} are accepted, and connections
%% accepted from the listening socket exchange data as usual.
test_server_nodelay() ->
    {ok, ListenSocket1} = ssl:listen(18461, server_options() ++ [{nodelay, false}]),
    {ok, ServerSocket1} = server_handshake(ListenSocket1, 18461, []),
    ok = ssl:send(ServerSocket1, <<"ping">>),
    {ok, <<"pong">>} = ssl:recv(ServerSocket1, 4),
    ok = assert_client_result(),
    ok = ssl:close(ServerSocket1),
    ok = ssl:close(ListenSocket1),
    {ok, ListenSocket2} = ssl:listen(18462, server_options() ++ [{nodelay, true}]),
    {ok, ServerSocket2} = server_handshake(ListenSocket2, 18462, []),
    ok = ssl:send(ServerSocket2, <<"ping">>),
    {ok, <<"pong">>} = ssl:recv(ServerSocket2, 4),
    ok = assert_client_result(),
    ok = ssl:close(ServerSocket2),
    ok = ssl:close(ListenSocket2),
    ok.

%% With the {mode, list}, list and {binary, false} options, recv/2 returns
%% the application data as a list of bytes, as in OTP, while send/2 keeps
%% accepting iodata.  The server of this test is created with {mode, list},
%% and its two clients with {binary, false} and the bare list option.  OTP
%% raises badarg for {binary, false}, so on the BEAM the first client uses
%% {mode, list} instead.
test_mode_list() ->
    Port = 18464,
    {ok, ListenSocket} = ssl:listen(Port, server_options() ++ [{mode, list}]),
    Parent = self(),
    FirstClientMode =
        case erlang:system_info(machine) of
            "BEAM" -> {mode, list};
            _ -> {binary, false}
        end,
    spawn(fun() ->
        Result =
            try
                {ok, ClientSocket} = ssl:connect(
                    {127, 0, 0, 1},
                    Port,
                    [{verify, verify_none}, {active, false}, FirstClientMode]
                ),
                {ok, "ping"} = ssl:recv(ClientSocket, 4),
                {ok, "pong"} = ssl:recv(ClientSocket, 0),
                ok = ssl:send(ClientSocket, [<<"po">>, <<"ng">>]),
                ok = ssl:close(ClientSocket),
                ok
            catch
                Class:Reason:Stacktrace ->
                    {error, {Class, Reason, Stacktrace}}
            end,
        Parent ! {client_result, Result}
    end),
    {ok, ServerSocket} = ssl:transport_accept(ListenSocket, 5000),
    {ok, HandshakenSocket} = ssl:handshake(ServerSocket, 5000),
    ok = ssl:send(HandshakenSocket, <<"pingpong">>),
    {ok, "pong"} = ssl:recv(HandshakenSocket, 4),
    ok = assert_client_result(),
    ok = ssl:close(HandshakenSocket),
    spawn(fun() ->
        Result =
            try
                {ok, ClientSocket} = ssl:connect(
                    {127, 0, 0, 1},
                    Port,
                    [{verify, verify_none}, {active, false}, list]
                ),
                {ok, "ping"} = ssl:recv(ClientSocket, 4),
                ok = ssl:send(ClientSocket, <<"pong">>),
                ok = ssl:close(ClientSocket),
                ok
            catch
                Class:Reason:Stacktrace ->
                    {error, {Class, Reason, Stacktrace}}
            end,
        Parent ! {client_result, Result}
    end),
    {ok, ServerSocket2} = ssl:transport_accept(ListenSocket, 5000),
    {ok, HandshakenSocket2} = ssl:handshake(ServerSocket2, 5000),
    ok = ssl:send(HandshakenSocket2, <<"ping">>),
    {ok, "pong"} = ssl:recv(HandshakenSocket2, 4),
    ok = assert_client_result(),
    ok = ssl:close(HandshakenSocket2),
    ok = ssl:close(ListenSocket),
    ok.

%% Accepted sockets are active by default, as in OTP: application data is
%% delivered to the process of the handshake as {ssl, Socket, Data} messages,
%% and the end of the connection as {ssl_closed, Socket}.  The messages carry
%% the data in the representation of the mode of the socket, here byte
%% lists, and recv/2 on an active socket returns {error, einval}.
test_active() ->
    Port = 18465,
    {ok, ListenSocket} = ssl:listen(
        Port, lists:keydelete(active, 1, server_options()) ++ [{mode, list}]
    ),
    Parent = self(),
    spawn(fun() ->
        Result =
            try
                {ok, ClientSocket} = ssl:connect(
                    {127, 0, 0, 1},
                    Port,
                    [{verify, verify_none}, {active, false}, {binary, true}]
                ),
                ok = ssl:send(ClientSocket, <<"ping">>),
                {ok, <<"pong">>} = ssl:recv(ClientSocket, 4),
                ok = ssl:close(ClientSocket),
                ok
            catch
                Class:Reason:Stacktrace ->
                    {error, {Class, Reason, Stacktrace}}
            end,
        Parent ! {client_result, Result}
    end),
    {ok, ServerSocket0} = ssl:transport_accept(ListenSocket, 5000),
    {ok, ServerSocket} = ssl:handshake(ServerSocket0, 5000),
    receive
        {ssl, ServerSocket, "ping"} -> ok
    after 5000 ->
        error(active_ping_timeout)
    end,
    {error, einval} = ssl:recv(ServerSocket, 0),
    ok = ssl:send(ServerSocket, <<"pong">>),
    ok = assert_client_result(),
    receive
        {ssl_closed, ServerSocket} -> ok
    after 5000 ->
        error(active_closed_timeout)
    end,
    ok = ssl:close(ServerSocket),
    %% Operations on a closed socket return closed results instead of
    %% crashing, and close/1 is idempotent.
    {error, closed} = ssl:send(ServerSocket, <<"ping">>),
    {error, closed} = ssl:recv(ServerSocket, 0),
    ok = ssl:close(ServerSocket),
    ok = ssl:close(ListenSocket),
    ok.

%% Client sockets are active by default, as in OTP: ssl:connect/3 with no
%% {active, ...} option delivers application data as {ssl, Socket, Data}
%% messages, and recv/2 returns {error, einval} on the active socket.
test_client_active_default() ->
    Port = 18470,
    {ok, ListenSocket} = ssl:listen(Port, server_options() ++ [{mode, list}]),
    Parent = self(),
    spawn(fun() ->
        Result =
            try
                {ok, ClientSocket} = ssl:connect(
                    {127, 0, 0, 1}, Port, [{verify, verify_none}, {mode, list}]
                ),
                receive
                    {ssl, ClientSocket, "ping"} -> ok
                after 5000 ->
                    error(client_default_active_timeout)
                end,
                {error, einval} = ssl:recv(ClientSocket, 0),
                ok = ssl:send(ClientSocket, <<"pong">>),
                ok = ssl:close(ClientSocket),
                ok
            catch
                Class:Reason:Stacktrace ->
                    {error, {Class, Reason, Stacktrace}}
            end,
        Parent ! {client_result, Result}
    end),
    {ok, ServerSocket0} = ssl:transport_accept(ListenSocket, 5000),
    {ok, ServerSocket} = ssl:handshake(ServerSocket0, 5000),
    ok = ssl:send(ServerSocket, <<"ping">>),
    {ok, "pong"} = ssl:recv(ServerSocket, 4),
    ok = assert_client_result(),
    ok = ssl:close(ServerSocket),
    ok = ssl:close(ListenSocket),
    ok.

%% With {active, once}, exactly one message is delivered per {active, once},
%% as in OTP: ssl:setopts/2 arms the delivery of the next message again.
test_active_once() ->
    Port = 18466,
    {ok, ListenSocket} = ssl:listen(Port, server_options() ++ [{active, once}]),
    Parent = self(),
    spawn(fun() ->
        Result =
            try
                {ok, ClientSocket} = ssl:connect(
                    {127, 0, 0, 1},
                    Port,
                    [{verify, verify_none}, {active, false}]
                ),
                timer:sleep(100),
                ok = ssl:send(ClientSocket, <<"one">>),
                timer:sleep(100),
                ok = ssl:send(ClientSocket, <<"two">>),
                ok = ssl:close(ClientSocket),
                ok
            catch
                Class:Reason:Stacktrace ->
                    {error, {Class, Reason, Stacktrace}}
            end,
        Parent ! {client_result, Result}
    end),
    {ok, ServerSocket0} = ssl:transport_accept(ListenSocket, 5000),
    {ok, ServerSocket} = ssl:handshake(ServerSocket0, 5000),
    receive
        {ssl, ServerSocket, <<"one">>} -> ok
    after 5000 ->
        error(active_once_timeout)
    end,
    receive
        {ssl, ServerSocket, _Unexpected} -> error(active_once_extra_message)
    after 300 -> ok
    end,
    ok = ssl:setopts(ServerSocket, [{active, once}]),
    receive
        {ssl, ServerSocket, <<"two">>} -> ok
    after 5000 ->
        error(active_once_second_timeout)
    end,
    ok = assert_client_result(),
    ok = ssl:close(ServerSocket),
    ok = ssl:close(ListenSocket),
    ok.

%% Switching to {active, false} stops the delivery of messages, and the
%% application data of the connection is returned by recv/2 again.  The end
%% of the connection is not delivered as a message in passive mode.
test_active_setopts_false() ->
    Port = 18467,
    {ok, ListenSocket} = ssl:listen(Port, server_options() ++ [{active, true}]),
    Parent = self(),
    spawn(fun() ->
        Result =
            try
                {ok, ClientSocket} = ssl:connect(
                    {127, 0, 0, 1},
                    Port,
                    [{verify, verify_none}, {active, false}]
                ),
                timer:sleep(100),
                ok = ssl:send(ClientSocket, <<"one">>),
                timer:sleep(100),
                ok = ssl:send(ClientSocket, <<"two">>),
                timer:sleep(100),
                ok = ssl:close(ClientSocket),
                ok
            catch
                Class:Reason:Stacktrace ->
                    {error, {Class, Reason, Stacktrace}}
            end,
        Parent ! {client_result, Result}
    end),
    {ok, ServerSocket0} = ssl:transport_accept(ListenSocket, 5000),
    {ok, ServerSocket} = ssl:handshake(ServerSocket0, 5000),
    receive
        {ssl, ServerSocket, <<"one">>} -> ok
    after 5000 ->
        error(active_timeout)
    end,
    ok = ssl:setopts(ServerSocket, [{active, false}]),
    {ok, <<"two">>} = ssl:recv(ServerSocket, 3),
    receive
        {ssl_closed, ServerSocket} -> error(active_setopts_false_message)
    after 300 -> ok
    end,
    {error, closed} = ssl:recv(ServerSocket, 0),
    ok = assert_client_result(),
    ok = ssl:close(ServerSocket),
    ok = ssl:close(ListenSocket),
    ok.

%% With ssl:controlling_process/2, the delivery of active mode messages
%% moves to the new owner: messages sent after the call are delivered to it
%% and to nobody else, and when the new owner dies the connection is closed.
test_active_controlling_process() ->
    Port = 18468,
    {ok, ListenSocket} = ssl:listen(Port, server_options() ++ [{active, true}]),
    Parent = self(),
    spawn(fun() ->
        Result =
            try
                {ok, ClientSocket} = ssl:connect(
                    {127, 0, 0, 1},
                    Port,
                    [{verify, verify_none}, {active, false}, {binary, true}]
                ),
                timer:sleep(100),
                ok = ssl:send(ClientSocket, <<"one">>),
                timer:sleep(100),
                ok = ssl:send(ClientSocket, <<"two">>),
                timer:sleep(100),
                ok = ssl:send(ClientSocket, <<"three">>),
                timer:sleep(100),
                ok = ssl:close(ClientSocket),
                ok
            catch
                Class:Reason:Stacktrace ->
                    {error, {Class, Reason, Stacktrace}}
            end,
        Parent ! {client_result, Result}
    end),
    {ok, ServerSocket0} = ssl:transport_accept(ListenSocket, 5000),
    {ok, ServerSocket} = ssl:handshake(ServerSocket0, 5000),
    receive
        {ssl, ServerSocket, <<"one">>} -> ok
    after 5000 ->
        error(controlling_process_timeout)
    end,
    %% The messages of the socket move to the new owner.
    NewOwner = spawn(fun() -> owner_forwarder(Parent, ServerSocket) end),
    ok = ssl:controlling_process(ServerSocket, NewOwner),
    receive
        {controlling_process_data, ServerSocket, <<"two">>} -> ok
    after 5000 ->
        error(controlling_process_new_owner_timeout)
    end,
    receive
        {ssl, ServerSocket, _} -> error(controlling_process_old_owner)
    after 300 -> ok
    end,
    receive
        {controlling_process_data, ServerSocket, <<"three">>} -> ok
    after 5000 ->
        error(controlling_process_new_owner_timeout)
    end,
    receive
        {ssl, ServerSocket, _} -> error(controlling_process_old_owner)
    after 300 -> ok
    end,
    %% Closing the connection delivers {ssl_closed, Socket} to the new owner,
    %% and the closed socket answers closed results to whoever uses it.
    receive
        {controlling_process_closed, ServerSocket} -> ok
    after 5000 ->
        error(controlling_process_closed_timeout)
    end,
    {error, closed} = ssl:recv(ServerSocket, 0),
    {error, closed} = ssl:controlling_process(ServerSocket, self()),
    ok = assert_client_result(),
    ok = ssl:close(ServerSocket),
    ok = ssl:close(ListenSocket),
    ok.

%% @private Forward the active mode messages of Socket to Parent, used as
%% the new owner of a transferred connection.
owner_forwarder(Parent, Socket) ->
    receive
        {ssl, Socket, Data} ->
            Parent ! {controlling_process_data, Socket, Data},
            owner_forwarder(Parent, Socket);
        {ssl_closed, Socket} ->
            Parent ! {controlling_process_closed, Socket};
        _ ->
            owner_forwarder(Parent, Socket)
    end.

%% When the owner of an active socket dies, the connection is closed.
test_active_owner_death() ->
    Port = 18469,
    {ok, ListenSocket} = ssl:listen(Port, server_options() ++ [{active, true}]),
    Parent = self(),
    spawn(fun() ->
        Result =
            try
                {ok, ClientSocket} = ssl:connect(
                    {127, 0, 0, 1},
                    Port,
                    [{verify, verify_none}, {active, false}, {binary, true}]
                ),
                timer:sleep(100),
                ok = ssl:send(ClientSocket, <<"ping">>),
                timer:sleep(100),
                {error, closed} = ssl:recv(ClientSocket, 0),
                ok
            catch
                Class:Reason:Stacktrace ->
                    {error, {Class, Reason, Stacktrace}}
            end,
        Parent ! {client_result, Result}
    end),
    {ok, ServerSocket0} = ssl:transport_accept(ListenSocket, 5000),
    {ok, ServerSocket} = ssl:handshake(ServerSocket0, 5000),
    receive
        {ssl, ServerSocket, <<"ping">>} -> ok
    after 5000 ->
        error(owner_death_timeout)
    end,
    Ephemeral = spawn(fun() -> timer:sleep(60000) end),
    ok = ssl:controlling_process(ServerSocket, Ephemeral),
    exit(Ephemeral, kill),
    %% The connection is closed when the owner dies: the client's recv ends
    %% with {error, closed}.
    ok = assert_client_result(),
    ok = ssl:close(ServerSocket),
    ok = ssl:close(ListenSocket),
    ok.

%% {reuseaddr, Boolean} lets a listening socket rebind its port while a prior
%% connection of that port is still being torn down (FIN_WAIT, TIME_WAIT),
%% and defaults to false, as in OTP: a listening socket without it cannot be
%% bound again on the port of the connection below, while one with it can.
%% As when a server restarts with the same options, the connection is given
%% SO_REUSEADDR as well, since the OS only allows rebinding when both the
%% connection and the new listening socket carry the option.  BSD sockets
%% report bind failures with the POSIX errno, lwIP with a raw error code.
test_server_reuseaddr_time_wait() ->
    Port = 18463,
    time_wait_connection(Port),
    {error, Reason} = ssl:listen(Port, lists:keydelete(reuseaddr, 1, server_options())),
    true = Reason =:= eaddrinuse orelse is_integer(Reason),
    {ok, ListenSocket} = ssl:listen(Port, server_options()),
    ok = ssl:close(ListenSocket),
    ok.

%% @private Open a TCP connection on Port with the socket module, and close
%% it from the server side first: the server sends the first FIN and the
%% client, which closes after receiving it, completes the teardown.  The
%% connection and the listening socket are given SO_REUSEADDR, which the
%% test then relies on to rebind the port while the connection lingers.
time_wait_connection(Port) ->
    Parent = self(),
    {ok, ListenSocket} = socket:open(inet, stream, tcp),
    ok = socket:setopt(ListenSocket, {socket, reuseaddr}, true),
    ok = socket:bind(ListenSocket, #{family => inet, addr => loopback, port => Port}),
    ok = socket:listen(ListenSocket),
    %% The listener is up before the client connects to it.
    Client =
        spawn(fun() ->
            {ok, Socket} = socket:open(inet, stream, tcp),
            ok = socket:connect(Socket, #{family => inet, addr => loopback, port => Port}),
            {error, closed} = socket:recv(Socket, 0, 5000),
            ok = socket:close(Socket),
            Parent ! time_wait_client_closed
        end),
    {ok, AcceptSocket} = socket:accept(ListenSocket, 5000),
    ok = socket:setopt(AcceptSocket, {socket, reuseaddr}, true),
    ok = socket:close(AcceptSocket),
    ok = socket:close(ListenSocket),
    receive
        time_wait_client_closed -> ok
    after 5000 ->
        exit(Client, kill),
        error({timeout, waiting_for, time_wait_client_closed})
    end,
    ok.

%% Options that AtomVM does not support are rejected with
%% {error, {options, Option}}, as the OTP ssl module does.  The BEAM build of
%% the suite is skipped because OTP supports more options.
test_server_bad_option() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        _ ->
            {error, {options, {unsupported_option, value}}} = ssl:listen(18450, [
                {unsupported_option, value}
            ]),
            ok
    end.

%% Socket options with values that are not booleans are rejected with
%% {error, {options, Option}}, and reported without binding the port.  The
%% BEAM build of the suite is skipped because OTP ssl:listen/2 raises badarg
%% for invalid option values instead of returning an error.
test_server_bad_socket_options() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        _ ->
            {error, {options, {reuseaddr, not_a_boolean}}} = ssl:listen(18460, [
                {reuseaddr, not_a_boolean}
            ]),
            {error, {options, {nodelay, not_a_boolean}}} = ssl:listen(18460, [
                {nodelay, not_a_boolean}
            ]),
            ok
    end.

test_x509_crt_parse_binary() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        _ ->
            {ok, CertBin} = read_cert_bin(),
            {ok, _Cert} = ssl:x509_crt_parse(CertBin),
            ok
    end.

test_pk_parse_key_binary() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        _ ->
            {ok, KeyBin} = read_key_bin(),
            {ok, _Key} = ssl:pk_parse_key(KeyBin, <<>>),
            ok
    end.

%% @private Accept the connection of a TLS client that presents no
%% certificate, and shake hands with it with Options.
server_handshake(ListenSocket, Port, Options) ->
    Parent = self(),
    spawn(fun() -> loopback_client(Parent, Port, verify_none) end),
    {ok, HsSocket} = ssl:transport_accept(ListenSocket, 5000),
    ssl:handshake(HsSocket, Options, 5000).

%% @private Forget the result of the client of a handshake that failed.
discard_client_result() ->
    receive
        {client_result, _Result} -> ok
    after 5000 ->
        ok
    end.

%% @private Simple TLS client used by the loopback server tests.  It
%% connects to localhost, exchanges a ping/pong with the server and reports
%% its result to the parent process.
loopback_client(Parent, Port, Verify) ->
    Result =
        try
            {ok, ClientSocket} = ssl:connect(
                {127, 0, 0, 1},
                Port,
                [{verify, Verify}, {active, false}, {binary, true}]
            ),
            {ok, <<"ping">>} = ssl:recv(ClientSocket, 4),
            ok = ssl:send(ClientSocket, <<"pong">>),
            ok = ssl:close(ClientSocket),
            ok
        catch
            Class:Reason:Stacktrace ->
                {error, {Class, Reason, Stacktrace}}
        end,
    Parent ! {client_result, Result}.

%% @private Connect a plain TCP client that stays silent, used to make the
%% server-side handshake time out.
plain_tcp_client(Port) ->
    {ok, Sock} = socket:open(inet, stream, tcp),
    ok = socket:connect(Sock, #{family => inet, addr => {127, 0, 0, 1}, port => Port}),
    timer:sleep(1000),
    ok = socket:close(Sock).

assert_client_result() ->
    receive
        {client_result, ok} ->
            ok;
        {client_result, Other} ->
            erlang:error({client_failed, Other})
    after 5000 ->
        erlang:error(client_timeout)
    end.
