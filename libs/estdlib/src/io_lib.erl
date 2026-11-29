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

%%-----------------------------------------------------------------------------
%% @doc An implementation of the Erlang/OTP io_lib interface.
%%
%% This module implements a strict subset of the Erlang/OTP io_lib
%% interface.
%% @end
%%-----------------------------------------------------------------------------
-module(io_lib).

-export([
    write/1,
    format/2,
    fwrite/2,
    latin1_char_list/1,
    write_atom/1,
    write_binary/3,
    printable_list/1,
    write_string/1,
    write_string/2,
    chars_length/1
]).

-export_type([
    chars/0
]).

-type chars() :: [char() | chars()].

%%-----------------------------------------------------------------------------
%% @equiv format(Format, Args)
%% @param   Format format string
%% @param   Args format argument
%% @returns string
%% @doc     Format string and data to a string.
%%          Features most of OTP `io_lib:format/2'.
%%          Raises `badarg' error if the number of format specifiers
%%          does not match the length of the Args.
%% @end
%%-----------------------------------------------------------------------------
fwrite(Format, Args) ->
    format(Format, Args).

%%-----------------------------------------------------------------------------
%% @param   Format format string
%% @param   Args format argument
%% @returns string
%% @doc     Format string and data to a string.
%%          Features most of OTP `io_lib:format/2'.
%%          Raises `badarg' error if the number of format specifiers
%%          does not match the length of the Args.
%% @end
%%-----------------------------------------------------------------------------
-spec format(Format :: io:format(), Args :: list()) -> string().
format(Format, Args) when is_binary(Format) ->
    format(binary_to_list(Format), Args);
format(Format, Args) when is_atom(Format) ->
    format(atom_to_list(Format), Args);
format(Format, Args) when is_list(Format), is_list(Args) ->
    {FormatTokens, Instr} = split(Format),
    case length(FormatTokens) == length(Args) + 1 of
        true ->
            interleave(FormatTokens, Instr, Args, []);
        false ->
            error(badarg)
    end;
format(_Format, _Args) ->
    error(badarg).

%%-----------------------------------------------------------------------------
%% @param   Term term to test
%% @returns true if Term is a list of latin1 characters, false otherwise.
%% @doc     Determine if passed term is a list of ISO-8859-1 characters (0-255).
%% @end
%%-----------------------------------------------------------------------------
-spec latin1_char_list(Term :: any()) -> boolean().
latin1_char_list([H | T]) when is_integer(H) andalso H >= 0 andalso H =< 255 ->
    latin1_char_list(T);
latin1_char_list([]) ->
    true;
latin1_char_list(_) ->
    false.

%%
%% internal operations
%%

-record(format, {
    field_width = undefined :: number() | undefined,
    precision = undefined :: number() | undefined,
    pad = undefined :: char() | undefined,
    unicode = false :: boolean(),
    lists_as_strings = true :: boolean(),
    ordered = false :: boolean(),
    control :: atom() | undefined
}).

%% @private
split(Format) ->
    split(Format, [], [], []).

%% @private
split([], Cur, Accum, Instr) ->
    {lists:reverse([lists:reverse(Cur) | Accum]), lists:reverse(Instr)};
split([$~ | Tail], Cur, Accum, Instr) ->
    {FormatSpec, Rest} = parse_format(Tail),
    case FormatSpec of
        {literal, Lit} ->
            split(Rest, [Lit | Cur], Accum, Instr);
        Format = #format{} ->
            split(Rest, [], [lists:reverse(Cur) | Accum], [
                fun(T) -> format_term(Format, T) end | Instr
            ]);
        ignore ->
            split(Rest, [], [lists:reverse(Cur) | Accum], [fun(_T) -> [] end | Instr])
    end;
split([Char | Rest], Cur, Accum, Instr) ->
    split(Rest, [Char | Cur], Accum, Instr).

%% @private
parse_format([$i | Rest]) ->
    {ignore, Rest};
parse_format([$~ | Rest]) ->
    {{literal, $~}, Rest};
parse_format([$n | Rest]) ->
    {{literal, $\n}, Rest};
parse_format(String) ->
    Format = #format{},
    parse_format_field_width(String, Format).

%% @private
parse_format_field_width([$. | Rest], Format) ->
    parse_format_precision(Rest, Format);
parse_format_field_width([C | _] = String, Format0) when
    C =:= $- orelse (C >= $0 andalso C =< $9)
->
    {Value, Rest0} = parse_integer(String),
    Format1 = Format0#format{field_width = Value},
    case Rest0 of
        [$. | Rest1] ->
            parse_format_precision(Rest1, Format1);
        _ ->
            parse_format_mod(Rest0, Format1)
    end;
parse_format_field_width(String, Format) ->
    parse_format_mod(String, Format).

%% @private
parse_format_precision([$. | Rest], Format) ->
    parse_format_pad(Rest, Format);
parse_format_precision([C | _] = String, Format) when C =:= $- orelse (C >= $0 andalso C =< $9) ->
    {Value, Rest} = parse_integer(String),
    parse_format_precision(Rest, Format#format{precision = Value});
parse_format_precision(String, Format) ->
    parse_format_mod(String, Format).

%% @private
parse_format_pad([Pad | Rest], Format) ->
    parse_format_mod(Rest, Format#format{pad = Pad});
parse_format_pad(_String, _Format) ->
    error(badarg).

%% @private
parse_format_mod([$t | Rest], Format) ->
    parse_format_mod(Rest, Format#format{unicode = true});
parse_format_mod([$l | Rest], Format) ->
    parse_format_mod(Rest, Format#format{lists_as_strings = false});
parse_format_mod([$k | Rest], Format) ->
    parse_format_mod(Rest, Format#format{ordered = true});
parse_format_mod(String, Format) ->
    parse_format_control(String, Format).

%% @private
parse_format_control(
    [$n | Rest],
    #format{
        precision = undefined,
        pad = undefined,
        unicode = false,
        lists_as_strings = true,
        ordered = false,
        field_width = Width
    }
) when Width =:= undefined orelse (is_integer(Width) andalso Width >= 0) ->
    N =
        case Width of
            undefined -> 1;
            _ -> Width
        end,
    {{literal, lists:duplicate(N, $\n)}, Rest};
parse_format_control(
    [$~ | Rest],
    #format{
        precision = undefined,
        pad = undefined,
        unicode = false,
        lists_as_strings = true,
        ordered = false,
        field_width = Width
    }
) when Width =:= undefined orelse (is_integer(Width) andalso Width >= 0) ->
    N =
        case Width of
            undefined -> 1;
            _ -> Width
        end,
    {{literal, lists:duplicate(N, $~)}, Rest};
parse_format_control([$s | Rest], Format) ->
    {Format#format{control = s}, Rest};
parse_format_control([$p | Rest], Format) ->
    {Format#format{control = p}, Rest};
parse_format_control([$w | Rest], Format) ->
    {Format#format{control = w}, Rest};
parse_format_control([$c | Rest], Format) ->
    {Format#format{control = c}, Rest};
parse_format_control([$B | Rest], Format) ->
    {Format#format{control = 'B'}, Rest};
parse_format_control([$b | Rest], Format) ->
    {Format#format{control = b}, Rest};
parse_format_control([$# | Rest], Format) ->
    {Format#format{control = '#'}, Rest};
parse_format_control([$+ | Rest], Format) ->
    {Format#format{control = '+'}, Rest};
parse_format_control([$e | Rest], Format) ->
    {Format#format{control = e}, Rest};
parse_format_control([$f | Rest], Format) ->
    {Format#format{control = f}, Rest};
parse_format_control([$g | Rest], Format) ->
    {Format#format{control = g}, Rest};
parse_format_control(_String, _Format) ->
    error(badarg).

%% @private
parse_integer([$- | Tail]) ->
    {Val, Rest} = parse_integer0(Tail, 0),
    {-Val, Rest};
parse_integer(Str) ->
    parse_integer0(Str, 0).

%% @private
parse_integer0([C | Tail], Acc) when C >= $0 andalso C =< $9 ->
    parse_integer0(Tail, Acc * 10 + C - $0);
parse_integer0(Str, Acc) ->
    {Acc, Str}.

%% @private
interleave([LastToken], _Instr, [], Accum) ->
    lists:reverse([LastToken | Accum]);
interleave([Token | Tokens], [Formatter | Instr], [Arg | Args], Accum) ->
    interleave(Tokens, Instr, Args, [Formatter(Arg), Token | Accum]).

%% @private
format_term(#format{control = C} = Format, T) when C =:= s orelse C =:= p orelse C =:= w ->
    trunc_or_pad(Format, format_string(Format, T));
format_term(#format{control = C} = Format, T) when
    C =:= 'B' orelse C =:= b orelse C =:= '#' orelse C =:= '+'
->
    trunc_or_pad(Format, format_integer(Format, T));
format_term(#format{control = C} = Format, T) when C =:= e orelse C =:= f orelse C =:= g ->
    trunc_or_pad(Format, format_float(Format, T));
format_term(#format{control = 'c'} = Format, T) ->
    trunc_or_pad(Format, format_char(Format, T)).

%% @private
trunc_or_pad(#format{control = p, field_width = Width}, _Str) when
    Width =/= undefined andalso Width < 0
->
    error(badarg);
trunc_or_pad(#format{control = p}, Str) ->
    Str;
trunc_or_pad(#format{field_width = undefined, pad = undefined}, Str) ->
    Str;
trunc_or_pad(#format{field_width = Width, pad = Pad0}, Str0) when Width =/= undefined ->
    Str = lists:flatten(Str0),
    AbsWidth = abs(Width),
    Pad =
        case Pad0 of
            undefined -> 32;
            _ -> Pad0
        end,
    Len = length(Str),
    if
        Len > AbsWidth ->
            lists:duplicate(AbsWidth, $*);
        Len =:= AbsWidth ->
            Str;
        Width < 0 ->
            [Str, lists:duplicate(AbsWidth - Len, Pad)];
        true ->
            [lists:duplicate(AbsWidth - Len, Pad), Str]
    end.

%% @private
format_string(
    #format{control = s, precision = Precision, field_width = FieldWidth} = Format, T
) when Precision =/= undefined orelse FieldWidth =/= undefined ->
    Str0 = format_spw(Format, T),
    Str = lists:flatten(Str0),
    TruncSize =
        if
            Precision =:= undefined -> abs(FieldWidth);
            true -> Precision
        end,
    lists:sublist(Str, TruncSize);
format_string(Format, T) ->
    format_spw(Format, T).

%% @private
format_spw(#format{control = s}, T) when is_atom(T) ->
    erlang:atom_to_list(T);
format_spw(_Format, T) when is_atom(T) ->
    write_atom(T);
format_spw(#format{control = s, unicode = Unicode}, T) when is_binary(T) ->
    flatten_s(T, Unicode);
format_spw(
    #format{control = Control, unicode = Unicode, lists_as_strings = ListsAsStrings} = Format, T
) when is_binary(T) ->
    case Unicode of
        true ->
            case unicode:characters_to_list(T, utf8) of
                L when is_list(L) ->
                    FormattedStr =
                        case {Control, ListsAsStrings, test_string_class(L)} of
                            {p, true, latin1_printable} -> write_string(L, $");
                            {p, true, unicode} -> [write_string(L, $"), "/utf8"];
                            _ -> lists:join($,, [integer_to_list(B) || B <- L])
                        end,
                    [$<, $<, FormattedStr, $>, $>];
                E when is_tuple(E) ->
                    format_spw(Format#format{unicode = false}, T)
            end;
        false ->
            L = erlang:binary_to_list(T),
            FormattedStr =
                case {Control, ListsAsStrings, test_string_class(L)} of
                    {p, true, latin1_printable} -> write_string(L, $");
                    _ -> lists:join($,, [integer_to_list(B) || B <- L])
                end,
            [$<, $<, FormattedStr, $>, $>]
    end;
format_spw(#format{control = s, unicode = Unicode}, L) when is_list(L) ->
    flatten_s(L, Unicode);
format_spw(#format{control = p, lists_as_strings = true} = Format, L) when is_list(L) ->
    case test_string_class(L) of
        latin1_printable -> write_string(L, $");
        _ -> [$[, format_list_elems(Format, L), $]]
    end;
format_spw(#format{control = p} = Format, L) when is_list(L) ->
    [$[, format_list_elems(Format, L), $]];
format_spw(#format{control = w} = Format, L) when is_list(L) ->
    [$[, format_list_elems(Format, L), $]];
format_spw(#format{control = s}, _) ->
    error(badarg);
format_spw(_Format, T) when is_bitstring(T) ->
    TrailingBits = bit_size(T) rem 8,
    WholeBits = bit_size(T) - TrailingBits,
    <<Whole:WholeBits/bitstring, Trailing:TrailingBits>> = T,
    Numbers =
        [erlang:integer_to_list(B) || <<B:8>> <= Whole] ++
            [[erlang:integer_to_list(Trailing), $:, erlang:integer_to_list(TrailingBits)]],
    [$<, $<, lists:join($,, Numbers), $>, $>];
format_spw(_Format, T) when is_integer(T) ->
    erlang:integer_to_list(T);
format_spw(_Format, T) when is_float(T) ->
    erlang:float_to_list(T, [short]);
format_spw(_Format, T) when is_pid(T) ->
    erlang:pid_to_list(T);
format_spw(_Format, T) when is_port(T) ->
    erlang:port_to_list(T);
format_spw(_Format, T) when is_reference(T) ->
    erlang:ref_to_list(T);
format_spw(_Format, T) when is_function(T) ->
    erlang:fun_to_list(T);
format_spw(Format, T) when is_tuple(T) ->
    [${, lists:join($,, [format_spw(Format, E) || E <- tuple_to_list(T)]), $}];
format_spw(#format{ordered = Ordered} = Format, T) when is_map(T) ->
    Order =
        case Ordered of
            false -> undefined;
            true -> ordered
        end,
    [
        $#,
        ${,
        lists:join($,, [
            [format_spw(Format, K), " => ", format_spw(Format, V)]
         || {K, V} <- maps:to_list(maps:iterator(T, Order))
        ]),
        $}
    ].

%% @private
format_list_elems(_Format, []) ->
    [];
format_list_elems(Format, [H]) ->
    [format_spw(Format, H)];
format_list_elems(Format, [H | T]) when is_list(T) ->
    [format_spw(Format, H), $, | format_list_elems(Format, T)];
format_list_elems(Format, [H | T]) ->
    [format_spw(Format, H), $|, format_spw(Format, T)].

%% @private
flatten_s(B, false) when is_binary(B) ->
    erlang:binary_to_list(B);
flatten_s(B, true) when is_binary(B) ->
    case unicode:characters_to_list(B, utf8) of
        L when is_list(L) -> L;
        E when is_tuple(E) -> erlang:binary_to_list(B)
    end;
flatten_s(L, Unicode) when is_list(L) ->
    flatten_s_list(L, Unicode);
flatten_s(_, _) ->
    error(badarg).

%% @private
flatten_s_list([], _Unicode) ->
    [];
flatten_s_list([H | T], Unicode) when is_integer(H) ->
    case H >= 0 andalso (Unicode orelse H =< 255) of
        true -> [H | flatten_s_tail(T, Unicode)];
        false -> error(badarg)
    end;
flatten_s_list([H | T], Unicode) when is_list(H) orelse is_binary(H) ->
    [flatten_s(H, Unicode) | flatten_s_tail(T, Unicode)];
flatten_s_list(_, _) ->
    error(badarg).

%% @private
flatten_s_tail([], _Unicode) ->
    [];
flatten_s_tail(L, Unicode) when is_list(L) ->
    flatten_s_list(L, Unicode);
flatten_s_tail(B, Unicode) when is_binary(B) ->
    flatten_s(B, Unicode);
flatten_s_tail(_, _) ->
    error(badarg).

-define(RESERVED_KEYWORDS, [
    'after',
    'and',
    'andalso',
    'band',
    'begin',
    'bnot',
    'bor',
    'bsl',
    'bsr',
    'bxor',
    'case',
    'catch',
    'cond',
    'div',
    'else',
    'end',
    'fun',
    'if',
    'let',
    'maybe',
    'not',
    'of',
    'or',
    'orelse',
    'receive',
    'rem',
    'try',
    'when',
    'xor'
]).

-spec write_atom(Atom :: atom()) -> chars().
write_atom(Atom) when is_atom(Atom) ->
    AtomStr = erlang:atom_to_list(Atom),
    case lists:member(Atom, ?RESERVED_KEYWORDS) of
        true -> [$', AtomStr, $'];
        false -> write_atom_str(AtomStr)
    end;
write_atom(_) ->
    error(badarg).

%% @private
write_atom_str([]) ->
    "''";
write_atom_str([First | Rest] = AtomStr) ->
    case is_atom_start_char(First) andalso lists:all(fun is_atom_char/1, Rest) of
        true -> AtomStr;
        false -> write_string(AtomStr, $')
    end.

%% @private
is_atom_start_char(C) ->
    (C >= $a andalso C =< $z) orelse
        (C >= 223 andalso C =< 246) orelse
        (C >= 248 andalso C =< 255).

%% @private
is_atom_char(C) ->
    is_atom_start_char(C) orelse
        (C >= $A andalso C =< $Z) orelse
        (C >= $0 andalso C =< $9) orelse
        C =:= $_ orelse
        C =:= $@ orelse
        (C >= 192 andalso C =< 214) orelse
        (C >= 216 andalso C =< 222).

-spec write_binary(Binary :: bitstring(), Depth :: integer(), CharLimit :: integer()) ->
    {iodata(), bitstring()}.
write_binary(<<>>, _Depth, _CharLimit) ->
    {[$<, $<, [], $>, $>], <<>>};
write_binary(Bin, Depth, CharLimit) when
    is_bitstring(Bin), is_integer(Depth), is_integer(CharLimit)
->
    Rem0 =
        if
            CharLimit < 0 -> -1;
            true -> CharLimit - 4
        end,
    {Parts, Rest} = write_binary_body(Bin, Depth, Rem0, true),
    {[$<, $<, Parts, $>, $>], Rest};
write_binary(_, _, _) ->
    error(badarg).

%% @private
write_binary_body(Bin, D, Rem, First) when
    D =:= 1 orelse (Rem =/= -1 andalso Rem =< 0)
->
    Ellipsis =
        case First of
            true -> ["..."];
            false -> [$,, "..."]
        end,
    {Ellipsis, Bin};
write_binary_body(<<Byte:8, Rest/bitstring>>, D, Rem, First) ->
    Str = integer_to_list(Byte),
    Prefix =
        case First of
            true -> Str;
            false -> [$,, Str]
        end,
    case Rest of
        <<>> ->
            {[Prefix], <<>>};
        _ ->
            D1 =
                if
                    D > 0 -> D - 1;
                    true -> D
                end,
            Rem1 =
                if
                    Rem =:= -1 -> -1;
                    true -> Rem - length(Str) - 1
                end,
            {MoreParts, Leftover} = write_binary_body(Rest, D1, Rem1, false),
            {[Prefix | MoreParts], Leftover}
    end;
write_binary_body(Bin, _D, _Rem, First) ->
    Bits = bit_size(Bin),
    <<Val:Bits>> = Bin,
    Str = [integer_to_list(Val), $:, integer_to_list(Bits)],
    case First of
        true -> {[Str], <<>>};
        false -> {[$,, Str], <<>>}
    end.

%% @private
format_integer(#format{control = C, precision = Precision0}, T0) when
    is_integer(T0) andalso (C =:= '#' orelse C =:= '+')
->
    Base =
        case Precision0 of
            undefined -> 10;
            _ -> Precision0
        end,
    {Sign, T} =
        if
            T0 < 0 ->
                {"-", -T0};
            true ->
                {[], T0}
        end,
    Str0 = integer_to_list(T, Base),
    Str =
        case C of
            '#' -> Str0;
            '+' -> string:to_lower(Str0)
        end,
    [Sign, integer_to_list(Base), "#", Str];
format_integer(#format{precision = undefined}, T) when is_integer(T) ->
    integer_to_list(T);
format_integer(#format{control = 'B', precision = Base}, T) when is_integer(T) ->
    integer_to_list(T, Base);
format_integer(#format{control = b, precision = Base}, T) when is_integer(T) ->
    string:to_lower(integer_to_list(T, Base));
format_integer(_Format, _) ->
    error(badarg).

%% @private
format_float(#format{control = f, precision = undefined}, T) when is_float(T) ->
    float_to_list(T, [{decimals, 6}]);
format_float(#format{control = f, precision = Precision}, T) when
    is_float(T), is_integer(Precision), Precision >= 1
->
    float_to_list(T, [{decimals, Precision}]);
format_float(#format{control = g, precision = undefined}, T) when is_float(T) ->
    format_g(T, 6);
format_float(#format{control = g, precision = Precision}, T) when
    is_float(T), is_integer(Precision), Precision >= 1
->
    format_g(T, Precision);
format_float(#format{control = e, precision = undefined}, T) when is_float(T) ->
    format_scientific(T, 6, 0);
format_float(#format{control = e, precision = Precision}, T) when
    is_float(T), is_integer(Precision), Precision >= 2
->
    format_scientific(T, Precision, 0);
format_float(_Format, _) ->
    error(badarg).

%% @private
format_g(T, Precision) ->
    AbsT = abs(T),
    if
        AbsT >= 0.1 andalso AbsT < 10000.0 ->
            Dec =
                if
                    AbsT < 1.0 -> Precision;
                    AbsT < 10.0 -> Precision - 1;
                    AbsT < 100.0 -> Precision - 2;
                    AbsT < 1000.0 -> Precision - 3;
                    true -> Precision - 4
                end,
            if
                Dec >= 1 -> float_to_list(T, [{decimals, Dec}]);
                true -> format_scientific(T, max(Precision, 2), 0)
            end;
        true ->
            format_scientific(T, max(Precision, 2), 0)
    end.

%% @private
format_scientific(T, Precision, E) when (T < 1 andalso T > 0) orelse (T > -1 andalso T < 0) ->
    format_scientific(T * 10, Precision, E - 1);
format_scientific(T, Precision, E) when T >= 10 orelse T =< -10 ->
    format_scientific(T / 10, Precision, E + 1);
format_scientific(T, Precision, E) when E >= 0 ->
    [float_to_list(T, [{decimals, Precision - 1}]), "e+", integer_to_list(E)];
format_scientific(T, Precision, E) ->
    [float_to_list(T, [{decimals, Precision - 1}]), "e", integer_to_list(E)].

%% @private
format_char(#format{field_width = FieldWidth, precision = undefined} = Format, T) when
    FieldWidth =/= undefined
->
    format_char(Format#format{field_width = undefined, precision = FieldWidth}, T);
format_char(#format{unicode = false, precision = undefined}, T) when is_integer(T) ->
    [T band 16#FF];
% TODO: check T is valid unicode char
format_char(#format{unicode = true, precision = undefined}, T) when is_integer(T) ->
    [T];
format_char(#format{precision = Precision} = Format, T) when Precision =/= undefined ->
    [Ch] = format_char(Format#format{field_width = undefined, precision = undefined}, T),
    lists:duplicate(Precision, Ch);
format_char(_, _) ->
    error(badarg).

%% @private
%% String classes:
%% empty
%% latin1_printable
%% unicode
%% unprintable
%% io_lib doesn't distinguish between valid unicode and invalid unicode
%% characters. This is done with io, though, when actually writing the string.
%% Compare:
%% ```
%% io_lib:format("~tc", [16#D800]).
%% io:format("~tc", [16#D800]).
%% ```
test_string_class([]) ->
    empty;
test_string_class(Str) ->
    test_string_class(Str, latin1_printable).

test_string_class([H | T], Class) when is_integer(H) andalso H >= 0 ->
    NewClass =
        case {Class, char_class(H)} of
            {_, latin1_printable} -> Class;
            {latin1_printable, CharClass} -> CharClass;
            {_, unicode} -> Class;
            {unicode, CharClass} -> CharClass;
            _ -> unprintable
        end,
    test_string_class(T, NewClass);
test_string_class([], Class) ->
    Class;
test_string_class(_String, _Class) ->
    not_a_string.

char_class(H) when H >= 0 andalso H < 8 ->
    unprintable;
char_class(27) ->
    latin1_printable;
char_class(H) when H >= 14 andalso H < 32 ->
    unprintable;
char_class(H) when H >= 127 andalso H < 160 ->
    unprintable;
char_class(H) when H < 256 ->
    latin1_printable;
char_class(H) when
    (H >= 16#D800 andalso H =< 16#DFFF) orelse
        H =:= 16#FFFE orelse
        H =:= 16#FFFF orelse
        H > 16#10FFFF
->
    unprintable;
char_class(_H) ->
    unicode.

%%-----------------------------------------------------------------------------
%% @equiv write_string(String, $")
%% @param String string to print
%% @doc Returns the list of characters needed to print String as a string.
%% @end
%%-----------------------------------------------------------------------------
-spec write_string(string()) -> chars().
write_string(String) ->
    write_string(String, $").

%% @private
-spec write_string(string(), char()) -> chars().
write_string(String, Quote) when is_list(String), is_integer(Quote) ->
    format_p_string(String, Quote, []).

%% @private
format_p_string([], Q, Acc) ->
    [Q, lists:reverse(Acc), Q];
format_p_string([8 | T], Q, Acc) ->
    format_p_string(T, Q, ["\\b" | Acc]);
format_p_string([9 | T], Q, Acc) ->
    format_p_string(T, Q, ["\\t" | Acc]);
format_p_string([10 | T], Q, Acc) ->
    format_p_string(T, Q, ["\\n" | Acc]);
format_p_string([11 | T], Q, Acc) ->
    format_p_string(T, Q, ["\\v" | Acc]);
format_p_string([12 | T], Q, Acc) ->
    format_p_string(T, Q, ["\\f" | Acc]);
format_p_string([13 | T], Q, Acc) ->
    format_p_string(T, Q, ["\\r" | Acc]);
format_p_string([27 | T], Q, Acc) ->
    format_p_string(T, Q, ["\\e" | Acc]);
format_p_string([127 | T], Q, Acc) ->
    format_p_string(T, Q, ["\\d" | Acc]);
format_p_string([$\\ | T], Q, Acc) ->
    format_p_string(T, Q, ["\\\\" | Acc]);
format_p_string([Q | T], Q, Acc) ->
    format_p_string(T, Q, [Q, $\\ | Acc]);
format_p_string([C | T], Q, Acc) when
    (C >= 0 andalso C < 32) orelse (C >= 128 andalso C < 160)
->
    Octal = [$\\, $0 + (C bsr 6), $0 + ((C bsr 3) band 7), $0 + (C band 7)],
    format_p_string(T, Q, [Octal | Acc]);
format_p_string([H | T], Q, Acc) ->
    format_p_string(T, Q, [H | Acc]).

%%-----------------------------------------------------------------------------
%% @param List term to test
%% @doc Determine if `List' is a flat list of printable characters
%% @end
%%-----------------------------------------------------------------------------
-spec printable_list(List :: any()) -> boolean().
printable_list(List) ->
    StringClass = test_string_class(List),
    case {StringClass, io:printable_range()} of
        {not_a_string, _} -> false;
        {unprintable, _} -> false;
        {empty, _} -> true;
        {latin1_printable, _} -> true;
        {unicode, unicode} -> true;
        {unicode, latin1} -> false
    end.

%% @private
-spec chars_length(chars()) -> non_neg_integer().
chars_length(S) when is_list(S) orelse is_binary(S) ->
    try
        iolist_size(S)
    catch
        _:_ ->
            string:length(S)
    end.

%%-----------------------------------------------------------------------------
%% @equiv forma("~w", [Term])
%% @param Term term to represent
%% @doc Returns a character list that represents Term
%% @end
%%-----------------------------------------------------------------------------
-spec write(any()) -> chars().
write(Term) ->
    format("~w", [Term]).
