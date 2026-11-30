% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(gen_event_aux).

-export([init/1, handle_event/2, terminate/2]).

init({ok, Parent}) ->
    {ok, {Parent, []}};
init({error, Reason}) ->
    {error, Reason};
init({throw, Reason}) ->
    throw(Reason).

handle_event({record, Tag}, {Parent, Events}) ->
    Parent ! {aux_event, Tag},
    {ok, {Parent, [Tag | Events]}};
handle_event(_Ev, State) ->
    {ok, State}.

terminate(Arg, {Parent, Events}) ->
    Parent ! {aux_terminated, Arg, lists:reverse(Events)},
    {aux_term, Arg, length(Events)}.
