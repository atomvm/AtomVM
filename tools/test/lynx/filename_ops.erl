% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(filename_ops).

-export([observe/2]).

observe(Op, Args0) ->
    Args = binary_to_term(term_to_binary(Args0)),
    Captured = {captured, Args, <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            Res =
                case {Op, Args} of
                    {basename1, [Name]} -> filename:basename(Name);
                    {basename2, [Name, Ext]} -> filename:basename(Name, Ext);
                    {dirname, [Name]} -> filename:dirname(Name);
                    {extension, [Name]} -> filename:extension(Name);
                    {join1, [Components]} -> filename:join(Components);
                    {join2, [Name1, Name2]} -> filename:join(Name1, Name2);
                    {rootname1, [Name]} -> filename:rootname(Name);
                    {rootname2, [Name, Ext]} -> filename:rootname(Name, Ext);
                    {split, [Name]} -> filename:split(Name)
                end,
            {ok, Res}
        catch
            Class:Reason -> {exception, Class, Reason}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Args, Captured}.
