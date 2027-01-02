%
% This file is part of AtomVM.
%
% Copyright 2026 Winford <winford@object.stream>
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
%% @doc Connection process of an active mode TLS socket (see ssl.erl).
%%
%% One ssl_connection process per active TLS socket serializes every access
%% to the mbedTLS context behind its mailbox: reads are driven here by
%% socket select events and delivered to the owner as {ssl, Socket, Data},
%% {ssl_closed, Socket} and {ssl_error, Socket, Reason} messages, while
%% send/2, recv/2, setopts/2 and close/1 of the ssl module are calls to this
%% process. Passive sockets, created with {active, false}, have no connection
%% process at all: ssl.erl reads and writes the mbedTLS context directly
%% from the calling process, as it does without this module.
%%
%% Only one process may receive the messages of a connection: its owner,
%% which is the process the connection was started for and can be changed
%% with controlling_process/2 at any time.  When the owner dies the
%% connection is closed.  Unlike OTP, {active, N} counts are not supported
%% (only true, false and once).
%%
%% The mode (binary or list) selects the representation of the delivered
%% data and of the data returned by recv/2, as in the ssl module.
%%
%% After a fatal error the connection process closes the socket: operations
%% on a closed or dead connection return {error, closed} (ok for close/1).
%% @end
%%-----------------------------------------------------------------------------
-module(ssl_connection).

-behaviour(gen_server).

-export([
    close/1,
    controlling_process/2,
    recv/2,
    send/2,
    setopts/2,
    start/5
]).

-export([
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    init/1,
    terminate/2
]).

-record(state, {
    owner :: pid(),
    owner_ref :: reference(),
    ssl_socket :: ssl:sslsocket(),
    ssl_context :: sslcontext(),
    socket :: socket:socket(),
    mode :: binary | list,
    active = none :: none | true | once,
    select_ref :: reference() | undefined,
    closed = false :: boolean()
}).

%% The opaque mbedTLS context resource of the ssl module (its sslcontext/0
%% type is internal to that module).
-type sslcontext() :: binary().
-type reason() :: term().

%% @private Start the connection process of an active TLS socket.  Owner is
%% the process messages are delivered to and that is monitored; when it
%% dies, the connection is closed.  The connection tags its messages with
%% the public socket tuple, whose last element is its own process id.
-spec start(
    Owner :: pid(),
    SSLContext :: sslcontext(),
    Socket :: socket:socket(),
    Mode :: binary | list,
    Active :: true | once
) -> {ok, pid()} | {error, reason()}.
start(Owner, SSLContext, Socket, Mode, Active) ->
    gen_server:start(?MODULE, [Owner, SSLContext, Socket, Mode, Active], []).

%% @private Send data on an active TLS socket.
-spec send(Connection :: pid(), Data :: binary()) -> ok | {error, reason()}.
send(Connection, Binary) when is_binary(Binary) ->
    try gen_server:call(Connection, {send, Binary}, infinity) of
        Reply -> Reply
    catch
        exit:_Reason ->
            %% The connection process is gone: the connection is closed.
            {error, closed}
    end.

%% @private Receive data from an active-capable TLS socket in passive mode.
%% Only one recv/2 may run at a time, and recv/2 requires the {active, ...}
%% option to be off, as in OTP.
-spec recv(Connection :: pid(), Length :: non_neg_integer()) ->
    {ok, binary() | list()} | {error, reason()}.
recv(Connection, Length) ->
    try gen_server:call(Connection, {recv, Length}, infinity) of
        Reply -> Reply
    catch
        exit:_Reason ->
            {error, closed}
    end.

%% @private Transfer the ownership of an active TLS socket to NewOwner:
%% messages are delivered to NewOwner afterwards, and when it dies the
%% connection is closed.
-spec controlling_process(Connection :: pid(), NewOwner :: pid()) ->
    ok | {error, reason()}.
controlling_process(Connection, NewOwner) ->
    try gen_server:call(Connection, {controlling_process, NewOwner}, infinity) of
        Reply -> Reply
    catch
        exit:_Reason ->
            {error, closed}
    end.

%% @private Switch between {active, true}, {active, once} and
%% {active, false} on an active TLS socket.
-spec setopts(Connection :: pid(), Active :: true | once | false) -> ok | {error, reason()}.
setopts(Connection, Active) ->
    try gen_server:call(Connection, {setopts, Active}, infinity) of
        Reply -> Reply
    catch
        exit:_Reason ->
            {error, closed}
    end.

%% @private Close an active TLS socket with a close_notify exchange.
-spec close(Connection :: pid()) -> ok.
close(Connection) ->
    try gen_server:call(Connection, close, infinity) of
        Reply -> Reply
    catch
        exit:_Reason ->
            ok
    end.

%%-----------------------------------------------------------------------------
%% gen_server callbacks
%%-----------------------------------------------------------------------------

-spec init(list()) -> {ok, #state{}}.
init([Owner, SSLContext, Socket, Mode, Active]) ->
    OwnerRef = erlang:monitor(process, Owner),
    State = #state{
        owner = Owner,
        owner_ref = OwnerRef,
        ssl_socket = {SSLContext, Socket, Mode, self()},
        ssl_context = SSLContext,
        socket = Socket,
        mode = Mode,
        active = Active
    },
    {ok, arm_read(State)}.

-spec handle_call(term(), {pid(), term()}, #state{}) ->
    {reply, term(), #state{}} | {stop, normal, term(), #state{}}.
handle_call({send, Binary}, _From, #state{closed = false} = State) ->
    case send_loop(Binary, State) of
        {ok, NewState} ->
            {reply, ok, NewState};
        {error, Reason, NewState} ->
            {reply, {error, Reason}, NewState}
    end;
handle_call({send, _Binary}, _From, #state{closed = true} = State) ->
    {reply, {error, closed}, State};
handle_call({controlling_process, NewOwner}, _From, #state{closed = false} = State) ->
    erlang:demonitor(State#state.owner_ref, [flush]),
    NewRef = erlang:monitor(process, NewOwner),
    {reply, ok, State#state{owner = NewOwner, owner_ref = NewRef}};
handle_call({controlling_process, _NewOwner}, _From, #state{closed = true} = State) ->
    {reply, {error, closed}, State};
handle_call({recv, _Length}, _From, #state{closed = true} = State) ->
    {reply, {error, closed}, State};
handle_call({recv, _Length}, _From, #state{active = Active} = State) when Active =/= none ->
    %% recv/2 requires passive mode, as in OTP.
    {reply, {error, einval}, State};
handle_call({recv, Length}, _From, State) ->
    recv_loop(Length, Length, [], State);
handle_call({setopts, Active}, _From, State) ->
    {reply, ok, switch_active(Active, State)};
handle_call(close, _From, State) ->
    close_notify(State),
    {stop, normal, ok, close_socket(State)}.

-spec handle_cast(term(), #state{}) -> {noreply, #state{}}.
handle_cast(_Msg, State) ->
    {noreply, State}.

-spec handle_info(term(), #state{}) -> {noreply, #state{}} | {stop, normal, #state{}}.
handle_info({'$socket', Socket, select, Ref}, #state{socket = Socket, select_ref = Ref} = State) ->
    handle_read(State#state{select_ref = undefined});
handle_info({'DOWN', OwnerRef, process, _Owner, _Reason}, #state{owner_ref = OwnerRef} = State) ->
    {stop, normal, close_socket(State)};
handle_info(_Msg, State) ->
    {noreply, State}.

-spec terminate(term(), #state{}) -> ok.
terminate(_Reason, State) ->
    close_socket(State).

%%-----------------------------------------------------------------------------
%% Internal functions
%%-----------------------------------------------------------------------------

%% Read application data whenever the socket is readable and active mode is
%% on, delivering it to the owner.
handle_read(#state{active = none} = State) ->
    {noreply, State};
handle_read(#state{closed = true} = State) ->
    {noreply, State};
handle_read(#state{ssl_context = SSLContext} = State) ->
    case ssl:nif_read(SSLContext, 0) of
        {ok, Data} ->
            deliver_data(Data, State);
        want_read ->
            {noreply, arm_read(State)};
        want_write ->
            case wait_write(State) of
                ok ->
                    handle_read(State);
                {error, Reason, NewState} ->
                    error_path(Reason, NewState)
            end;
        closed ->
            closed_path(State);
        {error, Reason} ->
            error_path(Reason, State)
    end.

%% Deliver one chunk of application data.  With {active, once}, exactly one
%% message is delivered per {active, once}, as in OTP.
deliver_data(Data, #state{owner = Owner, ssl_socket = SslSocket, mode = Mode} = State) ->
    Owner ! {ssl, SslSocket, to_mode_chunk(Mode, Data)},
    case State#state.active of
        true ->
            {noreply, arm_read(State)};
        once ->
            {noreply, State#state{active = none, select_ref = undefined}};
        none ->
            {noreply, State}
    end.

%% Arm a select on the readability of the socket, so that the next record
%% arrives as a select message.  Arming replaces any previous select of this
%% direction (the NIF keeps a single read slot), so the select reference of
%% the state is updated whenever a new one is armed.
arm_read(#state{active = none} = State) ->
    State#state{select_ref = undefined};
arm_read(#state{closed = true} = State) ->
    State#state{select_ref = undefined};
arm_read(#state{socket = Socket} = State) ->
    Ref = erlang:make_ref(),
    case socket:nif_select_read(Socket, Ref) of
        ok ->
            State#state{select_ref = Ref};
        {error, _Reason} ->
            closed_notify(State),
            closed_state(State)
    end.

%% The peer sent a close_notify or closed the transport: as in OTP, both
%% surface as {ssl_closed, Socket} in active mode.
closed_path(State) ->
    closed_notify(State),
    {noreply, closed_state(State)}.

error_path(Reason, #state{owner = Owner, ssl_socket = SslSocket, active = Active} = State) ->
    case Active of
        none ->
            ok;
        _ ->
            Owner ! {ssl_error, SslSocket, Reason}
    end,
    {noreply, closed_state(State)}.

%% Notify the owner of the end of the connection, when active mode is on.
closed_notify(#state{owner = Owner, ssl_socket = SslSocket, active = Active}) ->
    case Active of
        none ->
            ok;
        _ ->
            Owner ! {ssl_closed, SslSocket}
    end.

%% Mark the connection closed and close the raw socket.
closed_state(#state{socket = Socket} = State) ->
    _ = socket:close(Socket),
    State#state{closed = true, select_ref = undefined}.

%% Switch active mode.  Arming is unconditional here: a select left armed
%% while active mode was off is replaced by a fresh one, so the reference of
%% the state cannot go stale.
switch_active(Active, State) when Active =/= none ->
    arm_read(State#state{active = Active});
switch_active(none, State) ->
    %% A select that is still armed keeps firing, but its events are ignored
    %% while active mode is off.
    State#state{active = none}.

%% Send the whole binary, waiting for the socket to become readable or
%% writable whenever mbedTLS asks for it.  This blocks the connection
%% process: sends of this connection are serialized behind it.  When active
%% mode is on, a fresh read select is armed afterwards, so that delivery
%% resumes with a reference the state knows.
send_loop(Binary, #state{ssl_context = SSLContext} = State) ->
    case ssl:nif_write(SSLContext, Binary) of
        ok ->
            send_done(State);
        {ok, Rest} ->
            send_loop(Rest, State);
        want_read ->
            case select_read(State) of
                {ok, Ref, NewState} ->
                    receive
                        {'$socket', _, select, Ref} ->
                            send_loop(Binary, NewState);
                        {'$socket', _, abort, {_Ref, Reason}} ->
                            {error, Reason, closed_state(NewState)}
                    end;
                {error, Reason, NewState} ->
                    {error, Reason, closed_state(NewState)}
            end;
        want_write ->
            case wait_write(State) of
                ok ->
                    send_loop(Binary, State);
                {error, Reason, NewState} ->
                    {error, Reason, closed_state(NewState)}
            end;
        closed ->
            {error, closed, closed_state(State)};
        {error, Reason} ->
            {error, Reason, closed_state(State)}
    end.

send_done(#state{active = none} = State) ->
    {ok, State};
send_done(State) ->
    {ok, arm_read(State)}.

%% Accumulate Length bytes of application data (or the remainder of the
%% current record for Length =:= 0), waiting for the socket to become
%% readable whenever mbedTLS asks for it.  This blocks the connection
%% process: reads are serialized with sends and with active delivery.
recv_loop(Length, Remaining, Acc, #state{ssl_context = SSLContext} = State) ->
    case ssl:nif_read(SSLContext, Remaining) of
        {ok, Data} ->
            NewAcc = [Data | Acc],
            NewRemaining = Remaining - byte_size(Data),
            case recv_done(Length, NewRemaining) of
                true ->
                    {reply, {ok, to_mode(State#state.mode, NewAcc)}, State};
                false ->
                    recv_loop(Length, NewRemaining, NewAcc, State)
            end;
        want_read ->
            case select_read(State) of
                {ok, Ref, NewState} ->
                    receive
                        {'$socket', _, select, Ref} ->
                            recv_loop(Length, Remaining, Acc, NewState);
                        {'$socket', _, abort, {_Ref, closed}} ->
                            {reply, {error, closed}, closed_state(NewState)};
                        {'$socket', _, abort, {_Ref, Reason}} ->
                            {reply, {error, Reason}, closed_state(NewState)}
                    end;
                {error, Reason, NewState} ->
                    {reply, {error, Reason}, closed_state(NewState)}
            end;
        want_write ->
            case wait_write(State) of
                ok ->
                    recv_loop(Length, Remaining, Acc, State);
                {error, Reason, NewState} ->
                    {reply, {error, Reason}, closed_state(NewState)}
            end;
        closed ->
            {reply, {error, closed}, closed_state(State)};
        {error, Reason} ->
            {reply, {error, Reason}, closed_state(State)}
    end.

%% recv/2 with Length > 0 returns exactly Length bytes; with Length =:= 0 it
%% returns the remainder of the current record.  As in recv/2 of ssl.erl,
%% reads never read more than Remaining bytes, so NewRemaining never goes
%% below zero for Length > 0.
recv_done(Length, Remaining) when Length > 0 ->
    Remaining =:= 0;
recv_done(0, Remaining) ->
    Remaining < 0.

%% Exchange close_notify with the peer, waiting for the socket to become
%% readable or writable whenever mbedTLS asks for it.
close_notify(#state{closed = true}) ->
    ok;
close_notify(#state{ssl_context = SSLContext} = State) ->
    case ssl:nif_close_notify(SSLContext) of
        ok ->
            ok;
        closed ->
            ok;
        want_read ->
            case select_read(State) of
                {ok, Ref, NewState} ->
                    receive
                        {'$socket', _, select, Ref} ->
                            close_notify(NewState);
                        {'$socket', _, abort, {_Ref, _Reason}} ->
                            ok
                    end;
                {error, _Reason, _NewState} ->
                    ok
            end;
        want_write ->
            case wait_write(State) of
                ok ->
                    close_notify(State);
                {error, _Reason, _NewState} ->
                    ok
            end;
        {error, _Reason} ->
            ok
    end.

%% @private Close the raw socket, ignoring whether it is already closed.
close_socket(#state{socket = Socket} = State) ->
    _ = socket:close(Socket),
    State#state{select_ref = undefined}.

%% @private Wait until the socket is readable, however long it takes.  The
%% armed select reference is returned so the state cannot hold a stale one.
-spec select_read(#state{}) -> {ok, reference(), #state{}} | {error, reason(), #state{}}.
select_read(#state{socket = Socket} = State) ->
    Ref = erlang:make_ref(),
    case socket:nif_select_read(Socket, Ref) of
        ok ->
            {ok, Ref, State#state{select_ref = Ref}};
        {error, Reason} ->
            {error, Reason, State#state{select_ref = undefined}}
    end.

%% @private Wait until the socket is writable, however long it takes.  Write
%% selects are transient and are not tracked in the state.
-spec wait_write(#state{}) -> ok | {error, reason(), #state{}}.
wait_write(#state{socket = Socket} = State) ->
    Ref = erlang:make_ref(),
    case socket:nif_select_write(Socket, Ref) of
        ok ->
            receive
                {'$socket', Socket, select, Ref} ->
                    ok;
                {'$socket', Socket, abort, {_Ref, Reason}} ->
                    {error, Reason, State}
            end;
        {error, Reason} ->
            {error, Reason, State}
    end.

%% @private Return the accumulated binary chunks in the representation of
%% Mode: one binary, or the list of the bytes of that binary.
to_mode(binary, Acc) ->
    list_to_binary(lists:reverse(Acc));
to_mode(list, Acc) ->
    binary_to_list(list_to_binary(lists:reverse(Acc))).

%% @private Return one chunk of application data in the representation of
%% Mode: the binary itself, or the list of its bytes.
to_mode_chunk(binary, Data) ->
    Data;
to_mode_chunk(list, Data) ->
    binary_to_list(Data).
