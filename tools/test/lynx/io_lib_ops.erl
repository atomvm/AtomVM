% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(io_lib_ops).

-export([observe/2]).

expand({atom_from_list, Codes}) ->
    list_to_atom(Codes);
expand([H | T]) ->
    [expand(H) | expand(T)];
expand(T) when is_tuple(T) ->
    list_to_tuple(expand(tuple_to_list(T)));
expand(M) when is_map(M) ->
    maps:from_list([{expand(K), expand(V)} || {K, V} <- maps:to_list(M)]);
expand(Other) ->
    Other.

observe(Op, Args0) ->
    Args = expand(binary_to_term(term_to_binary(Args0))),
    Captured = {captured, Args, <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            Res =
                case {Op, Args} of
                    {format, [Fmt, FmtArgs]} ->
                        lists:flatten(io_lib:format(Fmt, FmtArgs));
                    {fwrite, [Fmt, FmtArgs]} ->
                        lists:flatten(io_lib:fwrite(Fmt, FmtArgs));
                    {write, [Term]} ->
                        lists:flatten(io_lib:write(Term));
                    {write_atom, [Atom]} ->
                        lists:flatten(io_lib:write_atom(Atom));
                    {write_binary, [Bin, Depth, CharLimit]} ->
                        {Str, Rest} = io_lib:write_binary(Bin, Depth, CharLimit),
                        {lists:flatten(Str), Rest};
                    {write_string1, [Str]} ->
                        lists:flatten(io_lib:write_string(Str));
                    {write_string2, [Str, Quote]} ->
                        lists:flatten(io_lib:write_string(Str, Quote));
                    {chars_length, [Chars]} ->
                        io_lib:chars_length(Chars);
                    {latin1_char_list, [Term]} ->
                        io_lib:latin1_char_list(Term);
                    {printable_list, [Term]} ->
                        io_lib:printable_list(Term)
                end,
            {ok, Res}
        catch
            Class:Reason -> {exception, Class, Reason}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Args, Captured}.
