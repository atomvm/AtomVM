% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(sys_ops_cb).

-export([
    loop/3,
    system_continue/3,
    system_terminate/4,
    system_code_change/4,
    system_get_state/1,
    system_replace_state/2
]).

loop(Parent, Debug, State) ->
    receive
        {system, From, Msg} ->
            sys:handle_system_msg(Msg, From, Parent, ?MODULE, Debug, State);
        {'EXIT', Parent, Reason} ->
            system_terminate(Reason, Parent, Debug, State)
    end.

system_continue(Parent, Debug, State) ->
    loop(Parent, Debug, State).

system_terminate(Reason, _Parent, _Debug, _State) ->
    exit(Reason).

system_code_change(_State, _Mod, _Vsn, return_err) ->
    {error, bad_code_vsn};
system_code_change({wrapped, V}, Mod, Vsn, Extra) ->
    {ok, {wrapped, {V, Mod, Vsn, Extra}}}.

system_get_state({wrapped, V}) ->
    {ok, V}.

system_replace_state(StateFun, {wrapped, V}) ->
    case StateFun(V) of
        force_bad_return ->
            not_a_tuple;
        NV ->
            {ok, NV, {wrapped, NV}}
    end.
