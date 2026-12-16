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

%%-----------------------------------------------------------------------------
%% @doc A partial implementation of the Erlang/OTP ssl module, using mbedTLS.
%%
%% This module provides a subset of the Erlang/OTP ssl API: TLS clients
%% (connect/3), TLS servers (listen/2, transport_accept/1,2 and
%% handshake/1,2,3), and the x509_crt_parse/1 and pk_parse_key/2 extensions
%% (which exist because AtomVM has no public_key module).
%%
%% <em><b>Socket modes.</b></em> Accepted server sockets are active by
%% default, as in OTP: application data is delivered to the process that
%% performed the handshake as {ssl, Socket, Data} messages, one per TLS
%% record, while {ssl_closed, Socket} and {ssl_error, Socket, Reason}
%% messages report the end of the connection.  Client sockets created with
%% ssl:connect/3 are passive unless {active, true} or {active, once} is
%% given: data is read synchronously with ssl:recv/2, which returns
%% {ok, Data} or {error, Reason}.  Data is a byte list by default, as in
%% OTP, and a binary with the binary, {mode, binary} or {binary, true}
%% options (the mode of the socket is fixed when it is created, as
%% ssl:setopts/2 only switches the active mode).
%%
%% Active mode is requested with the {active, true} and {active, once}
%% options of ssl:connect/3 and ssl:listen/2 (or with ssl:setopts/2 on
%% active sockets), and passive mode with {active, false}.  As in OTP,
%% recv/2 requires passive mode (it returns {error, einval} otherwise) and
%% exactly one message is delivered per {active, once}.  Unlike OTP,
%% {active, N} counts are not supported.  The owner of a socket is the
%% process that created it; ownership can be transferred with
%% ssl:controlling_process/2, and when the owner dies the connection is
%% closed.
%%
%% <em><b>How active mode is implemented.</b></em> The mbedTLS context is
%% bound directly to the underlying socket with synchronous send/recv
%% callbacks, so raw encrypted bytes would reach the process mailbox as
%% {tcp, ...} messages if the underlying socket were active, instead of
%% reaching the mbedTLS read path.  Active TLS sockets are therefore backed
%% by a per-connection process (see ssl_connection), which owns all access
%% to the context: passive sockets have no such process and keep the direct,
%% single-process access of the ssl module.
%% @end
%%-----------------------------------------------------------------------------
-module(ssl).

-export([
    start/0,
    stop/0,
    connect/3,
    close/1,
    send/2,
    recv/2,
    listen/2,
    setopts/2,
    controlling_process/2,
    transport_accept/1,
    transport_accept/2,
    handshake/1,
    handshake/2,
    handshake/3,
    x509_crt_parse/1,
    pk_parse_key/2
]).

-behaviour(gen_server).
-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2
]).

-export([
    nif_close_notify/1,
    nif_conf_authmode/2,
    nif_conf_rng/2,
    nif_conf_ca_chain/2,
    nif_conf_own_cert/3,
    nif_config_defaults/3,
    nif_config_init/0,
    nif_ctr_drbg_init/0,
    nif_ctr_drbg_seed/3,
    nif_entropy_init/0,
    nif_handshake_step/1,
    nif_init/0,
    nif_pk_init/0,
    nif_pk_parse_key/3,
    nif_read/2,
    nif_set_bio/2,
    nif_set_hostname/2,
    nif_setup/2,
    nif_write/2,
    nif_x509_crt_init/0,
    nif_x509_crt_parse/2
]).

% Resources
-type entropy() :: binary().
-type ctrdrbg() :: binary().
-type sslcontext() :: binary().
-type sslconfig() :: binary().
-type x509cert() :: binary().
-type pkcontext() :: binary().
-type password() :: iodata().

%% File names, as the file:filename() and file:filename_all() types of OTP
%% (AtomVM's file module does not define those types).
-type filename() :: string() | binary().
-type filename_all() :: filename() | unicode:chardata().

%% An opaque socket.  A connected TLS socket is a {sslcontext(), socket(),
%% mode(), manager_pid()} tuple, where the mode selects the representation
%% recv/2 returns and the manager pid is the process of the connection of an
%% active TLS socket (see the module documentation), or undefined for
%% passive sockets.  The two other shapes are internal to the server API:
%%   - {listen, sslconfig(), [tls_server_option()], socket()} is a listening
%%     socket from listen/2,
%%   - {handshake, sslconfig(), [tls_server_option()], socket()} is an
%%     accepted socket that has not yet completed the TLS handshake (as
%%     returned by transport_accept/1,2).
%% The options given to listen/2 travel with both, as handshake/3 merges its
%% own options with them.
-opaque sslsocket() ::
    {sslcontext(), socket:socket(), mode(), manager_pid()}
    | {listen, sslconfig(), [tls_server_option()], socket:socket()}
    | {handshake, sslconfig(), [tls_server_option()], socket:socket()}.

-export_type([
    sslsocket/0,
    host/0,
    hostname/0,
    mode/0,
    socket_option/0,
    tls_client_option/0,
    tls_server_option/0,
    verify_type/0
]).

-type host() :: hostname() | ip_address().
-type hostname() :: string().
-type ip_address() :: inet:ip_address().

%% The representation of the data returned by recv/2: a list of bytes by
%% default, as in OTP, or a binary with the binary, {mode, binary} or
%% {binary, true} options.
-type mode() :: binary | list.

%% The active mode of a TLS socket: with true, application data is delivered
%% to the owner as {ssl, Socket, Data} messages; with once, exactly one
%% message is delivered per {active, once}; with false, data is read with
%% recv/2.  {active, N} counts are not supported.
-type active_mode() :: true | false | once.

%% The process of the connection of an active TLS socket, or undefined for
%% passive sockets (see the module documentation).
-type manager_pid() :: pid() | undefined.

-type socket_option() ::
    gen_tcp:connect_option()
    | gen_tcp:listen_option()
    | {mode, mode()}
    | {active, active_mode()}.
-type tls_client_option() :: client_option() | socket_option().
-type client_option() ::
    {server_name_indication, sni()} | {verify, verify_none}.

%% TLS server options, as documented in the OTP ssl module.  Only a subset
%% of the OTP options is supported by AtomVM:
%%   - the certificate options (certfile, keyfile, password, cert, key),
%%   - the client certificate options (cacerts, cacertfile, verify,
%%     fail_if_no_peer_cert),
%%   - the socket options {active, Active}, binary, list, {binary, Boolean},
%%     {mode, Mode}, {reuseaddr, Boolean} and {nodelay, Boolean}.
%% Unsupported options make listen/2 and handshake/3 return
%% {error, {options, Option}}.
-type tls_server_option() :: server_option() | common_option() | server_socket_option().

%% The socket options of listen/2.  The {active, Active} option selects
%% whether application data of accepted sockets is delivered as messages;
%% accepted sockets are active by default, as in OTP (see the module
%% documentation).  The binary, list, {binary, Boolean} and
%% {mode, Mode} options select whether recv/2 and the delivered data are
%% binaries or byte lists (default list, matching OTP).  {reuseaddr,
%% Boolean} controls SO_REUSEADDR before bind (default false, matching OTP)
%% and {nodelay, Boolean} disables Nagle's algorithm (TCP_NODELAY) on each
%% accepted socket (default false, matching OTP).
-type server_socket_option() ::
    {active, active_mode()}
    | binary
    | list
    | {binary, boolean()}
    | {mode, mode()}
    | {reuseaddr, boolean()}
    | {nodelay, boolean()}.

%% Options that can only be specified for a TLS/DTLS server.
-type server_option() ::
    {cacerts, CACerts :: x509cert()}
    | {cacertfile, CACertFile :: filename()}
    | {verify, Verify :: verify_none | verify_peer}
    | {fail_if_no_peer_cert, FailNoPeerCert :: boolean()}.

%% Options common to both a TLS client and server, restricted to the
%% certificate related ones supported by AtomVM.  The certificate and key
%% values are the opaque resources returned by x509_crt_parse/1 and
%% pk_parse_key/2 (a deviation from OTP, which uses DER-encoded values,
%% mandated by the lack of a public_key module on AtomVM).
-type common_option() ::
    {certfile, CertPem :: filename()}
    | {keyfile, KeyPem :: filename()}
    | {password, KeyPemPasswd :: password()}
    | {cert, Cert :: x509cert()}
    | {key, Key :: pkcontext()}.

-type verify_type() :: verify_none | verify_peer.

-type sni() :: hostname() | disabled.
-type reason() :: any().

-spec start() -> ok.
start() ->
    try
        {ok, _Pid} = gen_server:start({local, ?MODULE}, ?MODULE, [], [])
    catch
        error:{badmatch, {error, {already_started, _}}} ->
            ok
    end,
    ok.

-spec stop() -> ok.
stop() ->
    ok = gen_server:call(?MODULE, stop).

-record(state, {
    ctr_drbg :: ctrdrbg(),
    entropy :: entropy()
}).

init([]) ->
    Entropy = ?MODULE:nif_entropy_init(),
    CtrDrbg = ?MODULE:nif_ctr_drbg_init(),
    ok = ?MODULE:nif_ctr_drbg_seed(CtrDrbg, Entropy, <<"AtomVM">>),
    {ok, #state{entropy = Entropy, ctr_drbg = CtrDrbg}}.

handle_call(stop, _From, State) ->
    {stop, normal, ok, State};
handle_call(get_ctr_drbg, _From, #state{ctr_drbg = CtrDrbg} = State) ->
    {reply, CtrDrbg, State};
handle_call(get_entropy, _From, #state{entropy = Entropy} = State) ->
    {reply, Entropy, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Msg, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

%% @doc Connects to a TLS server and performs the TLS handshake.
%%
%% The socket is passive unless the {active, true} or {active, once} option
%% is given (see the module documentation for the socket modes). Passive
%% sockets receive data with recv/2, which returns byte lists by default, and
%% binaries with the binary, {mode, binary} or {binary, true} options;
%% active sockets receive it as {ssl, Socket, Data} messages.
-spec connect(Host :: host(), Port :: inet:port_number(), TLSOptions :: [tls_client_option()]) ->
    {ok, sslsocket()} | {error, reason()}.
connect(Hostname, Port, TLSOptions) when
    is_list(Hostname) andalso is_integer(Port) andalso is_list(TLSOptions)
->
    % Erlang OTP actually first checks some options
    case net:getaddrinfo(Hostname) of
        {ok, Results} ->
            case
                [
                    Addr
                 || #{addr := #{addr := Addr}, type := stream, protocol := tcp, family := inet} <-
                        Results
                ]
            of
                [TCPAddr | _] ->
                    NewTLSOptions =
                        case lists:keyfind(server_name_indication, 1, TLSOptions) of
                            false -> [{server_name_indication, Hostname} | TLSOptions];
                            _ -> TLSOptions
                        end,
                    connect(TCPAddr, Port, NewTLSOptions);
                [] ->
                    {error, nxdomain}
            end;
        {error, _} ->
            {error, nxdomain}
    end;
connect(Addr, Port, TLSOptions) when
    is_tuple(Addr) andalso is_integer(Port) andalso is_list(TLSOptions)
->
    {ok, Socket} = socket:open(inet, stream, tcp),
    case socket:connect(Socket, #{family => inet, addr => Addr, port => Port}) of
        ok ->
            connect(Socket, TLSOptions);
        {error, _Reason} = Error ->
            ok = socket:close(Socket),
            Error
    end.

-spec connect(Socket :: socket:socket(), TLSOptions :: [tls_client_option()]) ->
    {ok, sslsocket()} | {error, reason()}.
connect(Socket, TLSOptions) ->
    case active_option(TLSOptions, none) of
        {ok, Active} ->
            connect1(Socket, TLSOptions, Active);
        {error, _Reason} = Error ->
            ok = socket:close(Socket),
            Error
    end.

%% @private Complete the connection of a client socket.  Active is the
%% {active, ...} option of the options, none when there is none.
connect1(Socket, TLSOptions, Active) ->
    SSLContext = ?MODULE:nif_init(),
    ok = ?MODULE:nif_set_bio(SSLContext, Socket),
    SSLConfig = ?MODULE:nif_config_init(),
    ok = ?MODULE:nif_config_defaults(SSLConfig, client, stream),
    process_options(SSLContext, SSLConfig, TLSOptions),
    CtrDrbg = gen_server:call(?MODULE, get_ctr_drbg),
    ok = ?MODULE:nif_conf_rng(SSLConfig, CtrDrbg),
    ok = ?MODULE:nif_setup(SSLContext, SSLConfig),
    Mode = mode_option(TLSOptions),
    case handshake_loop(SSLContext, Socket) of
        {ok, SSLContext, Socket} ->
            case start_connection(self(), Active, SSLContext, Socket, Mode) of
                {ok, SslSocket} ->
                    {ok, SslSocket};
                {error, Reason} ->
                    ok = socket:close(Socket),
                    {error, Reason}
            end;
        {error, _Reason} = Error ->
            Error
    end.

%% @private Start the connection process of an active TLS socket, or return
%% the socket tuple of a passive one.  Active TLS sockets are read by a
%% connection process (see ssl_connection), which delivers application data
%% to Owner as {ssl, Socket, Data} messages.
-spec start_connection(
    Owner :: pid(),
    Active :: none | true | once,
    SSLContext :: sslcontext(),
    Socket :: socket:socket(),
    Mode :: mode()
) -> {ok, sslsocket()} | {error, reason()}.
start_connection(_Owner, none, SSLContext, Socket, Mode) ->
    {ok, {SSLContext, Socket, Mode, undefined}};
start_connection(Owner, Active, SSLContext, Socket, Mode) ->
    case ssl_connection:start(Owner, SSLContext, Socket, Mode, Active) of
        {ok, Pid} ->
            {ok, {SSLContext, Socket, Mode, Pid}};
        {error, _Reason} = Error ->
            Error
    end.

handshake_loop(SSLContext, Socket) ->
    handshake_loop(SSLContext, Socket, infinity).

%% @private Perform the TLS handshake until it completes or fails.
%% Timeout is a non-negative integer (milliseconds) or infinity.  When a
%% timeout expires the socket is closed and {error, timeout} is returned.
handshake_loop(SSLContext, Socket, Timeout) ->
    case ?MODULE:nif_handshake_step(SSLContext) of
        ok ->
            handshake_loop(SSLContext, Socket, Timeout);
        done ->
            {ok, SSLContext, Socket};
        want_read ->
            Ref = erlang:make_ref(),
            case socket:nif_select_read(Socket, Ref) of
                ok ->
                    receive
                        {'$socket', Socket, select, Ref} ->
                            handshake_loop(SSLContext, Socket, Timeout);
                        {'$socket', Socket, abort, {Ref, closed}} ->
                            ok = socket:close(Socket),
                            {error, closed}
                    after Timeout ->
                        ok = socket:close(Socket),
                        {error, timeout}
                    end;
                {error, _Reason} = Error ->
                    socket:close(Socket),
                    Error
            end;
        want_write ->
            case wait_write(Socket, Timeout) of
                ok ->
                    handshake_loop(SSLContext, Socket, Timeout);
                {error, _Reason} = Error ->
                    socket:close(Socket),
                    Error
            end;
        closed ->
            socket:close(Socket),
            {error, closed};
        {error, _Reason} = Error ->
            socket:close(Socket),
            Error
    end.

-spec process_options(
    SSLContext :: sslcontext(), SSLConfig :: sslconfig(), TLSOptions :: [tls_client_option()]
) -> ok.
process_options(_SSLContext, _SSLConfig, []) ->
    ok;
process_options(SSLContext, SSLConfig, [{server_name_indication, disabled} | Tail]) ->
    process_options(SSLContext, SSLConfig, Tail);
process_options(SSLContext, SSLConfig, [{server_name_indication, Hostname} | Tail]) ->
    ok = ?MODULE:nif_set_hostname(SSLContext, Hostname),
    process_options(SSLContext, SSLConfig, Tail);
process_options(SSLContext, SSLConfig, [{verify, verify_none} | Tail]) ->
    ok = ?MODULE:nif_conf_authmode(SSLConfig, none),
    process_options(SSLContext, SSLConfig, Tail);
%% The mode options (binary, list, {binary, Boolean} and {mode, Mode}) only
%% select the representation recv/2 returns; the mode is read from the
%% options by mode_option/1.
process_options(SSLContext, SSLConfig, [{binary, Boolean} | Tail]) when
    is_boolean(Boolean)
->
    process_options(SSLContext, SSLConfig, Tail);
process_options(SSLContext, SSLConfig, [binary | Tail]) ->
    process_options(SSLContext, SSLConfig, Tail);
process_options(SSLContext, SSLConfig, [list | Tail]) ->
    process_options(SSLContext, SSLConfig, Tail);
process_options(SSLContext, SSLConfig, [{mode, Mode} | Tail]) when
    Mode =:= binary; Mode =:= list
->
    process_options(SSLContext, SSLConfig, Tail);
process_options(SSLContext, SSLConfig, [{active, _Active} | Tail]) ->
    process_options(SSLContext, SSLConfig, Tail).

-spec close(sslsocket()) -> ok.
close({listen, _SSLConfig, _ListenOptions, ListenSocket}) ->
    ok = socket:close(ListenSocket),
    ok;
close({handshake, _SSLConfig, _ListenOptions, AcceptSocket}) ->
    ok = socket:close(AcceptSocket),
    ok;
close({_SSLContext, _Socket, _Mode, ManagerPid}) when is_pid(ManagerPid) ->
    ssl_connection:close(ManagerPid);
close({SSLContext, Socket, _Mode, undefined}) ->
    _ = close_notify_loop(SSLContext, Socket),
    ok = socket:close(Socket),
    ok.

close_notify_loop(SSLContext, Socket) ->
    case ?MODULE:nif_close_notify(SSLContext) of
        ok ->
            ok;
        want_read ->
            Ref = erlang:make_ref(),
            case socket:nif_select_read(Socket, Ref) of
                ok ->
                    receive
                        {'$socket', Socket, select, Ref} ->
                            close_notify_loop(SSLContext, Socket);
                        {'$socket', Socket, abort, {Ref, closed}} ->
                            ok = socket:close(Socket),
                            {error, closed}
                    end;
                {error, _Reason} = Error ->
                    socket:close(Socket),
                    Error
            end;
        want_write ->
            case wait_write(Socket) of
                ok ->
                    close_notify_loop(SSLContext, Socket);
                {error, _Reason} = Error ->
                    socket:close(Socket),
                    Error
            end;
        closed ->
            socket:close(Socket),
            {error, closed};
        {error, _Reason} = Error ->
            socket:close(Socket),
            Error
    end.

-spec send(Socket :: sslsocket(), Data :: iodata()) -> ok | {error, reason()}.
send(SSLSocket, IOList) when is_list(IOList) ->
    send(SSLSocket, iolist_to_binary(IOList));
send({_SSLContext, _Socket, _Mode, ManagerPid}, Binary) when is_pid(ManagerPid) ->
    %% Active TLS sockets funnel every access to the context through their
    %% connection process (see ssl_connection).
    ssl_connection:send(ManagerPid, Binary);
send({SSLContext, Socket, _Mode, undefined} = SSLSocket, Binary) ->
    case ?MODULE:nif_write(SSLContext, Binary) of
        ok ->
            ok;
        {ok, Rest} ->
            send(SSLSocket, Rest);
        want_read ->
            Ref = erlang:make_ref(),
            case socket:nif_select_read(Socket, Ref) of
                ok ->
                    receive
                        {'$socket', Socket, select, Ref} ->
                            send(SSLSocket, Binary);
                        {'$socket', Socket, abort, {Ref, closed}} ->
                            {error, closed}
                    end;
                {error, _Reason} = Error ->
                    Error
            end;
        want_write ->
            case wait_write(Socket) of
                ok ->
                    send(SSLSocket, Binary);
                {error, _Reason} = Error ->
                    Error
            end;
        closed ->
            {error, closed};
        {error, _Reason} = Error ->
            Error
    end.

%% @doc Receives TLS application data (see the OTP ssl:recv/2 documentation).
%%
%% On a passive socket ({active, false}), data is received synchronously
%% with this function, as a list of bytes by default, or as a binary when
%% the socket was created with the binary, {mode, binary} or {binary, true}
%% options.  recv/2 requires passive mode: on an active socket it returns
%% {error, einval}.
-spec recv(Socket :: sslsocket(), Length :: non_neg_integer()) ->
    {ok, binary() | list()} | {error, reason()}.
recv({_SSLContext, _Socket, _Mode, ManagerPid}, Length) when is_pid(ManagerPid) ->
    ssl_connection:recv(ManagerPid, Length);
recv({SSLContext, Socket, Mode, undefined}, Length) ->
    recv0(SSLContext, Socket, Mode, Length, Length, []).

recv0(_SSLContext, _Socket, Mode, Length, 0, Acc) when Length > 0 ->
    % We were called with Length > 0 and all bytes have been returned
    {ok, recv_data(Mode, Acc)};
recv0(_SSLContext, _Socket, Mode, 0, Remaining, Acc) when Remaining < 0 ->
    % We were called with Length =:= 0 and some bytes have been returned
    {ok, recv_data(Mode, Acc)};
recv0(SSLContext, Socket, Mode, Length, Remaining, Acc) ->
    case ?MODULE:nif_read(SSLContext, Remaining) of
        {ok, Data} ->
            Len = byte_size(Data),
            recv0(SSLContext, Socket, Mode, Length, Remaining - Len, [Data | Acc]);
        want_read ->
            Ref = erlang:make_ref(),
            case socket:nif_select_read(Socket, Ref) of
                ok ->
                    receive
                        {'$socket', Socket, select, Ref} ->
                            recv0(SSLContext, Socket, Mode, Length, Remaining, Acc);
                        {'$socket', Socket, abort, {Ref, closed}} ->
                            {error, closed}
                    end;
                {error, _Reason} = Error ->
                    Error
            end;
        want_write ->
            case wait_write(Socket) of
                ok ->
                    recv0(SSLContext, Socket, Mode, Length, Remaining, Acc);
                {error, _Reason} = Error ->
                    Error
            end;
        closed ->
            % The peer sent a close_notify or closed the connection
            {error, closed};
        {error, _Reason} = Error ->
            Error
    end.

%% @private Return the accumulated binary chunks in the representation of
%% Mode: one binary, or the list of the bytes of that binary.
recv_data(binary, Acc) ->
    list_to_binary(lists:reverse(Acc));
recv_data(list, Acc) ->
    binary_to_list(list_to_binary(lists:reverse(Acc))).

%% @doc Sets options of a connected TLS socket (see the OTP ssl:setopts/2
%% documentation).
%%
%% Only the {active, true}, {active, once} and {active, false} options are
%% supported, switching the active mode of active sockets (see the module
%% documentation for the message semantics).  Sockets created passive with
%% {active, false} have no connection process and cannot be switched to
%% active mode: they return {error, not_supported}.  As in OTP, an option
%% overrides an earlier one of the same list.
-spec setopts(Socket :: sslsocket(), Options :: [{active, active_mode()}]) ->
    ok | {error, reason()}.
setopts({_SSLContext, _Socket, _Mode, ManagerPid}, Options) when is_pid(ManagerPid) ->
    case setopts_active(Options, none) of
        {ok, Active} ->
            ssl_connection:setopts(ManagerPid, Active);
        {error, _Reason} = Error ->
            Error
    end;
setopts({_SSLContext, _Socket, _Mode, undefined}, _Options) ->
    {error, not_supported};
setopts({listen, _SSLConfig, _ListenOptions, _ListenSocket}, _Options) ->
    {error, not_supported};
setopts({handshake, _SSLConfig, _ListenOptions, _AcceptSocket}, _Options) ->
    {error, not_supported}.

%% @private Collect the {active, ...} option of a setopts/2 list, applied in
%% order so that the last occurrence wins.
setopts_active([], Active) ->
    {ok, Active};
setopts_active([{active, Active} | Tail], _Active) when
    Active =:= true; Active =:= false; Active =:= once
->
    setopts_active(
        Tail,
        case Active of
            false -> none;
            Other -> Other
        end
    );
setopts_active([Option | _Tail], _Active) ->
    {error, {options, Option}}.

%% @doc Transfers the ownership of a connected TLS socket to NewOwner (see
%% the OTP ssl:controlling_process/2 documentation).
%%
%% After this call, the {ssl, Socket, Data}, {ssl_closed, Socket} and
%% {ssl_error, Socket, Reason} messages of an active socket are delivered to
%% NewOwner, and when NewOwner dies the connection is closed.  As in OTP,
%% messages that were already delivered to the old owner stay there.
%%
%% Only active sockets can transfer their ownership (passive sockets
%% created with {active, false} have no owner process on AtomVM, and any
%% process holding such a socket may use it): the call returns
%% {error, not_supported} on passive sockets, listening sockets and sockets
%% with a pending handshake, and {error, badarg} when NewOwner is not a pid.
-spec controlling_process(Socket :: sslsocket(), NewOwner :: pid()) ->
    ok | {error, reason()}.
controlling_process({_SSLContext, _Socket, _Mode, ManagerPid}, NewOwner) when
    is_pid(ManagerPid), is_pid(NewOwner)
->
    ssl_connection:controlling_process(ManagerPid, NewOwner);
controlling_process({_SSLContext, _Socket, _Mode, undefined}, _NewOwner) ->
    {error, not_supported};
controlling_process({listen, _SSLConfig, _ListenOptions, _ListenSocket}, _NewOwner) ->
    {error, not_supported};
controlling_process({handshake, _SSLConfig, _ListenOptions, _AcceptSocket}, _NewOwner) ->
    {error, not_supported};
controlling_process(_Socket, _NewOwner) ->
    {error, badarg}.

%% @private Wait until the socket is writable, however long it takes.
-spec wait_write(Socket :: socket:socket()) -> ok | {error, reason()}.
wait_write(Socket) ->
    wait_write(Socket, infinity).

%% @private Wait until the socket is writable.  Timeout bounds the wait, as
%% in the receive after a select on readability.
-spec wait_write(Socket :: socket:socket(), Timeout :: timeout()) -> ok | {error, reason()}.
wait_write(Socket, Timeout) ->
    Ref = erlang:make_ref(),
    case socket:nif_select_write(Socket, Ref) of
        ok ->
            receive
                {'$socket', Socket, select, Ref} ->
                    ok;
                {'$socket', Socket, abort, {Ref, Reason}} ->
                    {error, Reason}
            after Timeout ->
                {error, timeout}
            end;
        {error, _Reason} = Error ->
            Error
    end.

%%-----------------------------------------------------------------------------
%% Server-Side TLS Functions
%%
%% The server API matches the OTP ssl module (a subset of it): listen/2
%% creates a listening socket, transport_accept/1,2 accepts a TCP connection
%% and handshake/1,2,3 performs the TLS handshake on it.  All three functions
%% accept and return the opaque sslsocket() type.
%%-----------------------------------------------------------------------------

%% Server options once collected, as built by server_options/1: the
%% certificate, the key and the CA chain are either the parsed resources, or
%% the file that still has to be read.
-record(server_options, {
    cert = undefined :: x509cert() | {certfile, filename()} | undefined,
    key = undefined :: pkcontext() | {keyfile, filename()} | undefined,
    cacerts = undefined :: x509cert() | {cacertfile, filename()} | undefined,
    password = <<>> :: binary(),
    verify = undefined :: verify_type() | undefined,
    fail_if_no_peer_cert = true :: boolean(),
    reuseaddr = false :: boolean()
}).

%% @equiv listen(Port, Options)
%% @doc Creates an SSL listen socket (see the OTP ssl:listen/2 documentation).
%%
%% Accepted sockets are active by default, as in OTP: application data of
%% each accepted socket is delivered as {ssl, Socket, Data} messages to the
%% caller of handshake/1,2,3 after the handshake (see the module
%% documentation for the socket modes).  With the {active, false} option,
%% accepted sockets are passive and are read with recv/2, which returns byte
%% lists by default, and binaries with the binary, {mode, binary} or
%% {binary, true} options.
%%
%% The supported options are a subset of the OTP ones: certfile, keyfile and
%% password to load the certificate and the key of the server, cert and key
%% to pass them already parsed (see x509_crt_parse/1 and pk_parse_key/2), and
%% cacertfile, cacerts, verify and fail_if_no_peer_cert for the certificates
%% of the clients.  The certificate of a client is not requested unless
%% {verify, verify_peer} is given.  The {reuseaddr, Boolean} and
%% {nodelay, Boolean} socket options are supported as well (both default to
%% false): reuseaddr lets the listening socket rebind its port while prior
%% connections are in TIME_WAIT and nodelay disables Nagle's algorithm on
%% each accepted socket.
%%
%% Like OTP, an empty option list is rejected with {error, nooptions}, and an
%% unsupported option with {error, {options, Option}}.
-spec listen(Port, Options) -> {ok, ListenSocket} | {error, Reason} when
    Port :: inet:port_number(),
    Options :: [tls_server_option()],
    ListenSocket :: sslsocket(),
    Reason :: {options, any()} | reason().
listen(_Port, []) ->
    {error, nooptions};
listen(Port, Options) when is_integer(Port), is_list(Options) ->
    %% Parse the options before opening the socket, so that a bad option is
    %% reported without binding the port.
    case server_options(Options) of
        {ok, ServerOptions} ->
            case socket:open(inet, stream, tcp) of
                {ok, ListenSocket} ->
                    listen0(Port, Options, ServerOptions, ListenSocket);
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, _Reason} = Error ->
            Error
    end.

%% @private
listen0(Port, Options, #server_options{reuseaddr = ReuseAddr} = ServerOptions, ListenSocket) ->
    case socket:setopt(ListenSocket, {socket, reuseaddr}, ReuseAddr) of
        ok ->
            listen_bind(Port, Options, ServerOptions, ListenSocket);
        {error, _Reason} = Error ->
            close_socket(ListenSocket),
            Error
    end.

%% @private
listen_bind(Port, Options, ServerOptions, ListenSocket) ->
    case socket:bind(ListenSocket, #{family => inet, addr => {0, 0, 0, 0}, port => Port}) of
        ok ->
            case socket:listen(ListenSocket) of
                ok ->
                    case server_config(ServerOptions) of
                        {ok, SSLConfig} ->
                            {ok, {listen, SSLConfig, Options, ListenSocket}};
                        {error, _Reason} = Error ->
                            close_socket(ListenSocket),
                            Error
                    end;
                {error, Reason} ->
                    close_socket(ListenSocket),
                    {error, Reason}
            end;
        {error, Reason} ->
            close_socket(ListenSocket),
            {error, Reason}
    end.

%% @equiv transport_accept(ListenSocket, infinity)
%% @doc Accepts an incoming connection on a listening SSL socket.  The
%% returned socket must be passed to handshake/1,2,3 to complete the TLS
%% handshake (see the OTP ssl:transport_accept/1,2 documentation).
-spec transport_accept(ListenSocket) -> {ok, SslSocket} | {error, Reason} when
    ListenSocket :: sslsocket(),
    SslSocket :: sslsocket(),
    Reason :: reason().
transport_accept({listen, SSLConfig, ListenOptions, ListenSocket}) ->
    transport_accept({listen, SSLConfig, ListenOptions, ListenSocket}, infinity).

%% @doc Accepts an incoming connection on a listening SSL socket, waiting at
%% most Timeout milliseconds (see the OTP ssl:transport_accept/2
%% documentation).
-spec transport_accept(ListenSocket, Timeout) -> {ok, SslSocket} | {error, Reason} when
    ListenSocket :: sslsocket(),
    Timeout :: timeout(),
    SslSocket :: sslsocket(),
    Reason :: reason().
transport_accept({listen, SSLConfig, ListenOptions, ListenSocket}, Timeout) ->
    case socket:accept(ListenSocket, Timeout) of
        {ok, AcceptSocket} ->
            %% {nodelay, Boolean} applies to each accepted socket, as the
            %% listening socket never sends data and lwIP refuses
            %% TCP_NODELAY on it: BSD sockets would merely inherit it on
            %% accept.
            case socket:setopt(AcceptSocket, {tcp, nodelay}, nodelay_option(ListenOptions)) of
                ok ->
                    {ok, {handshake, SSLConfig, ListenOptions, AcceptSocket}};
                {error, _Reason} = Error ->
                    close_socket(AcceptSocket),
                    Error
            end;
        {error, _Reason} = Error ->
            Error
    end.

%% @private The {nodelay, Boolean} value of the options given to listen/2,
%% false by default.  As in server_options/1, the last occurrence wins.
nodelay_option(ListenOptions) ->
    lists:foldl(
        fun
            ({nodelay, NoDelay}, _NoDelay) -> NoDelay;
            (_Option, NoDelay) -> NoDelay
        end,
        false,
        ListenOptions
    ).

%% @private The socket mode (binary or list) of the given options, binary by
%% default.  As in server_options/1, the last occurrence wins.
mode_option(Options) ->
    mode_option(Options, list).

mode_option([], Mode) ->
    Mode;
mode_option([binary | Tail], _Mode) ->
    mode_option(Tail, binary);
mode_option([list | Tail], _Mode) ->
    mode_option(Tail, list);
mode_option([{binary, Boolean} | Tail], _Mode) when is_boolean(Boolean) ->
    mode_option(
        Tail,
        case Boolean of
            true -> binary;
            false -> list
        end
    );
mode_option([{mode, Mode} | Tail], _Mode) when Mode =:= binary; Mode =:= list ->
    mode_option(Tail, Mode);
mode_option([_Option | Tail], Mode) ->
    mode_option(Tail, Mode).

%% @private The {active, ...} value of the given options, Default when no
%% active option is given.  As in server_options/1, the last occurrence
%% wins, and an unsupported value is an error.
-spec active_option(Options :: [tls_client_option() | tls_server_option()], Default :: none | true) ->
    {ok, none | true | once} | {error, {options, any()}}.
active_option(Options, Default) ->
    active_option(Options, Default, Default).

active_option([], _Default, Active) ->
    {ok, Active};
active_option([{active, Active} | Tail], Default, _Active) when
    Active =:= true; Active =:= false; Active =:= once
->
    active_option(
        Tail,
        Default,
        case Active of
            false -> none;
            Other -> Other
        end
    );
active_option([{active, BadActive} | _Tail], _Default, _Active) ->
    {error, {options, {active, BadActive}}};
active_option([_Option | Tail], Default, Active) ->
    active_option(Tail, Default, Active).

%% @equiv handshake(HsSocket, infinity)
%% @doc Performs the TLS server-side handshake (see the OTP
%% ssl:handshake/1,2,3 documentation).
-spec handshake(HsSocket) -> {ok, SslSocket} | {error, Reason} when
    HsSocket :: sslsocket(),
    SslSocket :: sslsocket(),
    Reason :: reason().
handshake(HsSocket) ->
    handshake(HsSocket, infinity).

%% @doc Performs the TLS server-side handshake.  If the second argument is a
%% timeout value, the call is equivalent to handshake(HsSocket, [], Timeout);
%% otherwise it is a list of options, merged with the options given to
%% listen/2 for this connection only, and the call is equivalent to
%% handshake(HsSocket, Options, infinity).
-spec handshake(HsSocket, OptionsOrTimeout) -> {ok, SslSocket} | {error, Reason} when
    HsSocket :: sslsocket(),
    OptionsOrTimeout :: timeout() | [tls_server_option()],
    SslSocket :: sslsocket(),
    Reason :: reason().
handshake(HsSocket, Timeout) when is_integer(Timeout); Timeout =:= infinity ->
    handshake(HsSocket, [], Timeout);
handshake(HsSocket, Options) when is_list(Options) ->
    handshake(HsSocket, Options, infinity).

%% @doc Performs the TLS server-side handshake, waiting at most Timeout
%% milliseconds whenever the handshake has to wait for the network (see the
%% OTP ssl:handshake/3 documentation).  Options are merged with the options
%% given to listen/2 and override them, for this connection only: the
%% listening socket keeps its own configuration, so other connections
%% accepted from it are not affected.  The configuration of the connection is
%% built again from the merged options, which reads and parses the
%% certificate and key files again when Options is not empty; prefer
%% handshake/1,2 when every connection shares the configuration of the
%% listening socket.
-spec handshake(HsSocket, Options, Timeout) -> {ok, SslSocket} | {error, Reason} when
    HsSocket :: sslsocket(),
    Options :: [tls_server_option()],
    Timeout :: timeout(),
    SslSocket :: sslsocket(),
    Reason :: reason().
handshake({handshake, SSLConfig, ListenOptions, AcceptSocket}, [], Timeout) ->
    handshake0(SSLConfig, AcceptSocket, ListenOptions, Timeout);
handshake({handshake, _SSLConfig, ListenOptions, AcceptSocket}, Options, Timeout) when
    is_list(Options)
->
    case server_options(ListenOptions ++ Options) of
        {ok, ServerOptions} ->
            case server_config(ServerOptions) of
                {ok, SSLConfig} ->
                    handshake0(SSLConfig, AcceptSocket, ListenOptions ++ Options, Timeout);
                {error, _Reason} = Error ->
                    close_socket(AcceptSocket),
                    Error
            end;
        {error, _Reason} = Error ->
            close_socket(AcceptSocket),
            Error
    end.

%% @private Perform the handshake with the configuration SSLConfig.  The
%% mode of the returned socket selects the representation recv/2 returns.
%% As in OTP, accepted sockets are active by default: a connection process
%% delivers application data to the caller after the handshake, unless
%% {active, false} is given.
handshake0(SSLConfig, AcceptSocket, Options, Timeout) ->
    SSLContext = ?MODULE:nif_init(),
    ok = ?MODULE:nif_set_bio(SSLContext, AcceptSocket),
    ok = ?MODULE:nif_setup(SSLContext, SSLConfig),
    case handshake_loop(SSLContext, AcceptSocket, Timeout) of
        {ok, SSLContext, AcceptSocket} ->
            Mode = mode_option(Options),
            case active_option(Options, true) of
                {ok, none} ->
                    {ok, {SSLContext, AcceptSocket, Mode, undefined}};
                {ok, Active} ->
                    case ssl_connection:start(self(), SSLContext, AcceptSocket, Mode, Active) of
                        {ok, Pid} ->
                            {ok, {SSLContext, AcceptSocket, Mode, Pid}};
                        {error, Reason} ->
                            close_socket(AcceptSocket),
                            {error, Reason}
                    end;
                {error, _Reason} = Error ->
                    close_socket(AcceptSocket),
                    Error
            end;
        {error, _Reason} = Error ->
            Error
    end.

%% @doc Parse an X.509 certificate, or a chain of certificates, from a PEM or
%% DER binary.  Returns an opaque certificate that can be passed to listen/2
%% with the {cert, Cert} and {cacerts, CACerts} options.
%%
%% This function is an AtomVM extension of the ssl module: OTP parses
%% certificates with its public_key module, which AtomVM does not provide.
%% When the certificate is stored in a file, the certfile and cacertfile
%% options of listen/2 read and parse it directly.
-spec x509_crt_parse(Data :: binary()) -> {ok, x509cert()} | {error, reason()}.
x509_crt_parse(Data) when is_binary(Data) ->
    Cert = ?MODULE:nif_x509_crt_init(),
    case ?MODULE:nif_x509_crt_parse(Cert, Data) of
        ok ->
            {ok, Cert};
        {error, _Reason} = Error ->
            Error
    end.

%% @doc Parse a private key from a PEM or DER binary.  Password is the
%% password of an encrypted key, and an empty iodata() when the key is not
%% encrypted.  Returns an opaque key that can be passed to listen/2 with the
%% {key, Key} option.
%%
%% This function is an AtomVM extension of the ssl module, like
%% x509_crt_parse/1.
-spec pk_parse_key(Data :: binary(), Password :: iodata()) -> {ok, pkcontext()} | {error, reason()}.
pk_parse_key(Data, Password) when is_binary(Data) ->
    Key = ?MODULE:nif_pk_init(),
    case ?MODULE:nif_pk_parse_key(Key, Data, iolist_to_binary(Password)) of
        ok ->
            {ok, Key};
        {error, _Reason} = Error ->
            Error
    end.

%% @private Collect the server options, then read the files they name and
%% check them together.  Nothing is applied to an mbedTLS configuration
%% before all of them are known to be usable, so an invalid option list
%% leaves no configuration half-changed.  An option overrides an earlier one
%% with the same key, and the order of the options does not otherwise
%% matter.
-spec server_options(Options :: [tls_server_option()]) ->
    {ok, #server_options{}} | {error, reason()}.
server_options(Options) ->
    server_options(Options, #server_options{}).

server_options([], ServerOptions) ->
    load_server_options(ServerOptions);
%% The files are read once every option has been seen, so that the password
%% of the key is known wherever it is given in the list.
server_options([{certfile, CertFile} | Tail], ServerOptions) ->
    server_options(Tail, ServerOptions#server_options{cert = {certfile, CertFile}});
server_options([{keyfile, KeyFile} | Tail], ServerOptions) ->
    server_options(Tail, ServerOptions#server_options{key = {keyfile, KeyFile}});
server_options([{cacertfile, CAFile} | Tail], ServerOptions) ->
    server_options(Tail, ServerOptions#server_options{cacerts = {cacertfile, CAFile}});
%% The cert, key and cacerts values are the resources of x509_crt_parse/1 and
%% pk_parse_key/2; the NIFs that apply them check that they are.
server_options([{cert, Cert} | Tail], ServerOptions) ->
    server_options(Tail, ServerOptions#server_options{cert = Cert});
server_options([{key, Key} | Tail], ServerOptions) ->
    server_options(Tail, ServerOptions#server_options{key = Key});
server_options([{password, Password} | Tail], ServerOptions) when
    is_list(Password); is_binary(Password)
->
    server_options(Tail, ServerOptions#server_options{password = iolist_to_binary(Password)});
server_options([{cacerts, CACerts} | Tail], ServerOptions) ->
    server_options(Tail, ServerOptions#server_options{cacerts = CACerts});
server_options([{verify, Verify} | Tail], ServerOptions) when
    Verify =:= verify_none; Verify =:= verify_peer
->
    server_options(Tail, ServerOptions#server_options{verify = Verify});
server_options([{fail_if_no_peer_cert, FailIfNoPeerCert} | Tail], ServerOptions) when
    is_boolean(FailIfNoPeerCert)
->
    server_options(Tail, ServerOptions#server_options{fail_if_no_peer_cert = FailIfNoPeerCert});
server_options([{reuseaddr, ReuseAddr} | Tail], ServerOptions) when is_boolean(ReuseAddr) ->
    server_options(Tail, ServerOptions#server_options{reuseaddr = ReuseAddr});
%% {nodelay, Boolean} is only validated here: it is applied to each accepted
%% socket by transport_accept/2, which reads it from the options given to
%% listen/2, as the configuration they travel with is unavailable there.
server_options([{nodelay, NoDelay} | Tail], ServerOptions) when is_boolean(NoDelay) ->
    server_options(Tail, ServerOptions);
%% The {active, Active} option selects whether application data is
%% delivered as messages.  It is only validated here: it is applied to the
%% socket by handshake/1,2,3, which reads it from the options given to
%% listen/2, as the parsed options do not travel with the accepted socket.
server_options([{active, Active} | Tail], ServerOptions) when
    Active =:= true; Active =:= false; Active =:= once
->
    server_options(Tail, ServerOptions);
%% {mode, Mode}, binary, list and {binary, Boolean} only select the
%% representation recv/2 returns.  They are only validated here: the mode is
%% applied to the socket by handshake/1,2,3, which reads it from the options
%% given to listen/2, as the parsed options do not travel with the accepted
%% socket.
server_options([binary | Tail], ServerOptions) ->
    server_options(Tail, ServerOptions);
server_options([list | Tail], ServerOptions) ->
    server_options(Tail, ServerOptions);
server_options([{binary, Boolean} | Tail], ServerOptions) when is_boolean(Boolean) ->
    server_options(Tail, ServerOptions);
server_options([{mode, Mode} | Tail], ServerOptions) when
    Mode =:= binary; Mode =:= list
->
    server_options(Tail, ServerOptions);
server_options([Option | _Tail], _ServerOptions) ->
    %% Like the OTP ssl module, stop at the first unsupported option.
    {error, {options, Option}}.

%% @private
load_server_options(
    #server_options{cert = Cert, key = Key, cacerts = CACerts, password = Password} = ServerOptions
) ->
    case load_cert(Cert) of
        {ok, LoadedCert} ->
            case load_key(Key, Password) of
                {ok, LoadedKey} ->
                    case load_cert(CACerts) of
                        {ok, LoadedCACerts} ->
                            validate_server_options(ServerOptions#server_options{
                                cert = LoadedCert, key = LoadedKey, cacerts = LoadedCACerts
                            });
                        {error, _Reason} = Error ->
                            Error
                    end;
                {error, _Reason} = Error ->
                    Error
            end;
        {error, _Reason} = Error ->
            Error
    end.

%% @private
load_cert(undefined) ->
    {ok, undefined};
load_cert({Option, File}) when Option =:= certfile; Option =:= cacertfile ->
    file_result(Option, File, read_cert(File));
load_cert(Cert) ->
    {ok, Cert}.

%% @private
load_key(undefined, _Password) ->
    {ok, undefined};
load_key({keyfile, File}, Password) ->
    file_result(keyfile, File, read_key(File, Password));
load_key(Key, _Password) ->
    {ok, Key}.

%% @private Report an error of the file named by Option for that option.
file_result(Option, File, {ok, Value}) ->
    {ok, Value};
file_result(Option, File, {error, Reason}) ->
    {error, {options, {Option, {File, Reason}}}}.

%% @private Like OTP, verify_peer needs the certificates that verify those of
%% the clients, and a certificate needs its private key.
validate_server_options(
    #server_options{cert = Cert, key = Key, verify = Verify, cacerts = CACerts} = ServerOptions
) ->
    if
        Verify =:= verify_peer andalso CACerts =:= undefined ->
            {error, {options, incompatible, [{verify, verify_peer}, {cacerts, undefined}]}};
        Cert =/= undefined andalso Key =:= undefined ->
            {error, {options, {keyfile, undefined}}};
        true ->
            {ok, ServerOptions}
    end.

%% @private
read_cert(File) ->
    case read_file(File) of
        {ok, CertBin} ->
            x509_crt_parse(CertBin);
        {error, Reason} ->
            {error, Reason}
    end.

%% @private
read_key(File, Password) ->
    case read_file(File) of
        {ok, KeyBin} ->
            pk_parse_key(KeyBin, Password);
        {error, Reason} ->
            {error, Reason}
    end.

%% @private Create the mbedTLS configuration described by parsed server
%% options.  As the options are already validated, the configuration is only
%% created when they can be applied.
-spec server_config(ServerOptions :: #server_options{}) -> {ok, sslconfig()} | {error, reason()}.
server_config(#server_options{
    verify = Verify,
    fail_if_no_peer_cert = FailIfNoPeerCert,
    cacerts = CACerts,
    cert = Cert,
    key = Key
}) ->
    SSLConfig = ?MODULE:nif_config_init(),
    ok = ?MODULE:nif_config_defaults(SSLConfig, server, stream),
    Steps = [
        fun
            () when Verify =:= undefined ->
                %% mbedTLS asks no certificate by default.
                ok;
            () ->
                ?MODULE:nif_conf_authmode(SSLConfig, verification_mode(Verify, FailIfNoPeerCert))
        end,
        fun
            () when CACerts =:= undefined ->
                ok;
            () ->
                ?MODULE:nif_conf_ca_chain(SSLConfig, CACerts)
        end,
        fun
            () when Cert =:= undefined; Key =:= undefined ->
                ok;
            () ->
                ?MODULE:nif_conf_own_cert(SSLConfig, Cert, Key)
        end
    ],
    case apply_config_steps(Steps) of
        ok ->
            CtrDrbg = gen_server:call(?MODULE, get_ctr_drbg),
            ok = ?MODULE:nif_conf_rng(SSLConfig, CtrDrbg),
            {ok, SSLConfig};
        {error, _Reason} = Error ->
            Error
    end.

%% @private
apply_config_steps([]) ->
    ok;
apply_config_steps([Step | Rest]) ->
    case Step() of
        ok ->
            apply_config_steps(Rest);
        {error, _Reason} = Error ->
            Error
    end.

%% @private Map the OTP verification options to an mbedTLS authmode.  With
%% verify_peer, the certificate of a client is verified whenever the client
%% presents one; it is required unless {fail_if_no_peer_cert, false} is
%% given.  fail_if_no_peer_cert defaults to true, as in OTP.
-spec verification_mode(Verify :: verify_type(), FailIfNoPeerCert :: boolean()) ->
    none | optional | required.
verification_mode(verify_none, _FailIfNoPeerCert) ->
    none;
verification_mode(verify_peer, true) ->
    required;
verification_mode(verify_peer, false) ->
    optional.

%% @private Close a socket on an error path, where the error to report is the
%% one that caused the failure.
close_socket(Socket) ->
    _ = socket:close(Socket),
    ok.

%% @doc Read the contents of a file, on any platform.
%%
%% Relative paths of the form `"<app>/priv/<rest>"' name a file of a packed
%% AVM file (as stored by packbeam) and are read with atomvm:read_priv/2.
%% Any other path names a file of the file system, read with
%% atomvm:posix_open/2 and atomvm:posix_read/2
-spec read_file(Path :: filename_all()) -> {ok, binary()} | {error, reason()}.
read_file(Path) when is_binary(Path) ->
    read_file(binary_to_list(Path));
read_file(Path) when is_list(Path) ->
    case priv_path(Path) of
        {App, Rest} ->
            try atomvm:read_priv(App, Rest) of
                undefined -> read_posix_file(Path);
                Bin -> {ok, Bin}
            catch
                error:badarg -> read_posix_file(Path)
            end;
        error ->
            read_posix_file(Path)
    end.

%% @private Split a relative path of the form "<app>/priv/<rest>" into
%% {App, Rest}, or return error for any other path, which then names a file
%% of the file system.  packbeam stores the files of an application as
%% "<app>/priv/<rest>" and never puts a path separator in the application
%% name, so a path that has one before "/priv/", like an absolute path,
%% is not a packed resource.
priv_path(Path) ->
    Sep = "/priv/",
    case string:find(Path, Sep) of
        nomatch ->
            error;
        FromSep ->
            App = lists:sublist(Path, length(Path) - length(FromSep)),
            case App =:= "" orelse lists:member($/, App) of
                true ->
                    error;
                false ->
                    {list_to_atom(App), lists:nthtail(length(Sep), FromSep)}
            end
    end.

%% @private Read a file from the file system with atomvm:posix_open/2 and
%% atomvm:posix_read/2.
-spec read_posix_file(Path :: filename()) -> {ok, binary()} | {error, reason()}.
read_posix_file(Path) ->
    case posix_open(Path) of
        {ok, Fd} ->
            try
                read_posix_file_loop(Fd, [])
            after
                atomvm:posix_close(Fd)
            end;
        {error, _Reason} = Error ->
            Error
    end.

%% @private Open a file for reading.  The posix NIFs are not available on
%% every platform.
posix_open(Path) ->
    try atomvm:posix_open(Path, [o_rdonly]) of
        Result ->
            Result
    catch
        error:undef ->
            {error, enotsup}
    end.

%% @private
read_posix_file_loop(Fd, Acc) ->
    case atomvm:posix_read(Fd, 4096) of
        {ok, Data} ->
            read_posix_file_loop(Fd, [Data | Acc]);
        eof ->
            {ok, iolist_to_binary(lists:reverse(Acc))};
        {error, _Reason} = Error ->
            Error
    end.

%%-----------------------------------------------------------------------------
%% NIF Functions
%%-----------------------------------------------------------------------------

%% @private
-spec nif_entropy_init() -> entropy().
nif_entropy_init() ->
    erlang:nif_error(undefined).

%% @private
-spec nif_ctr_drbg_init() -> ctrdrbg().
nif_ctr_drbg_init() ->
    erlang:nif_error(undefined).

%% @private
-spec nif_ctr_drbg_seed(CtrDrbg :: ctrdrbg(), Entropy :: entropy(), Custom :: binary()) -> ok.
nif_ctr_drbg_seed(_CtrDrbg, _Entropy, _Custom) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_init() -> sslcontext().
nif_init() ->
    erlang:nif_error(undefined).

%% @private
-spec nif_config_init() -> sslconfig().
nif_config_init() ->
    erlang:nif_error(undefined).

%% @private
-spec nif_config_defaults(
    Config :: sslconfig(), Endpoint :: client | server, Transport :: stream | dgram
) -> ok.
nif_config_defaults(_Config, _Endpoint, _Transport) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_conf_authmode(Config :: sslconfig(), none | optional | required) -> ok.
nif_conf_authmode(_Config, _AuthMode) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_conf_rng(Config :: sslconfig(), CtrDrbg :: ctrdrbg()) -> ok.
nif_conf_rng(_Config, _CtrDrbg) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_setup(Context :: sslcontext(), Config :: sslconfig()) -> ok.
nif_setup(_Context, _Config) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_set_bio(Context :: sslcontext(), Socket :: socket:socket()) -> ok.
nif_set_bio(_Context, _Socket) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_set_hostname(Context :: sslcontext(), Hostname :: hostname()) -> ok.
nif_set_hostname(_Context, _Hostname) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_handshake_step(Context :: sslcontext()) ->
    ok | done | want_read | want_write | closed | {error, reason()}.
nif_handshake_step(_Context) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_close_notify(Context :: sslcontext()) ->
    ok | want_read | want_write | closed | {error, reason()}.
nif_close_notify(_Context) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_read(Context :: sslcontext(), Length :: non_neg_integer()) ->
    {ok, binary()} | want_read | want_write | closed | {error, reason()}.
nif_read(_Context, _Length) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_write(Context :: sslcontext(), Len :: non_neg_integer()) ->
    {ok, binary()} | want_read | want_write | closed | {error, reason()}.
nif_write(_Context, _Binary) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_x509_crt_init() -> x509cert().
nif_x509_crt_init() ->
    erlang:nif_error(undefined).

%% @private
-spec nif_x509_crt_parse(Cert :: x509cert(), Data :: binary()) -> ok | {error, reason()}.
nif_x509_crt_parse(_Cert, _Data) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_pk_init() -> pkcontext().
nif_pk_init() ->
    erlang:nif_error(undefined).

%% @private
-spec nif_pk_parse_key(Key :: pkcontext(), Data :: binary(), Password :: binary()) ->
    ok | {error, reason()}.
nif_pk_parse_key(_Key, _Data, _Password) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_conf_own_cert(Config :: sslconfig(), Cert :: x509cert(), Key :: pkcontext()) ->
    ok | {error, reason()}.
nif_conf_own_cert(_Config, _Cert, _Key) ->
    erlang:nif_error(undefined).

%% @private
-spec nif_conf_ca_chain(Config :: sslconfig(), CACerts :: x509cert()) -> ok | {error, reason()}.
nif_conf_ca_chain(_Config, _CACerts) ->
    erlang:nif_error(undefined).
