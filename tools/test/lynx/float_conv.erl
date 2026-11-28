% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(float_conv).

-export([observe/5]).

slice_leaves(B, Offset) when is_bitstring(B) ->
    Size = bit_size(B),
    Padding = (8 - (Offset + Size) rem 8) rem 8,
    Parent = <<201:640, 5:Offset, B/bitstring, 0:Padding, 77>>,
    Start = 640 + Offset,
    <<_:Start, Slice:Size/bitstring, _/bitstring>> = Parent,
    Slice;
slice_leaves([H | T], Offset) ->
    [slice_leaves(H, Offset) | slice_leaves(T, Offset)];
slice_leaves(Other, _Offset) ->
    Other.

duplicate_list(0, _Elem, Acc) ->
    Acc;
duplicate_list(N, Elem, Acc) ->
    duplicate_list(N - 1, Elem, [Elem | Acc]).

duplicate_bin(0, _Chunk, Acc) ->
    Acc;
duplicate_bin(N, Chunk, Acc) ->
    duplicate_bin(N - 1, Chunk, <<Chunk/binary, Acc/binary>>).

observe(Op, Mode, Offset, Input0, Extra0) ->
    {CopiedIn, Extra} = binary_to_term(term_to_binary({Input0, Extra0})),
    Input =
        case Mode of
            copy ->
                CopiedIn;
            bit_slice ->
                slice_leaves(CopiedIn, Offset);
            rep_list ->
                {Prefix, Count, Elem, Suffix} = CopiedIn,
                Prefix ++ duplicate_list(Count, Elem, Suffix);
            rep_bin ->
                {Prefix, Count, Chunk, Suffix} = CopiedIn,
                Body = duplicate_bin(Count, Chunk, <<>>),
                <<Prefix/binary, Body/binary, Suffix/binary>>
        end,
    Captured = {captured, Input, Offset, Extra, <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            case Op of
                float_to_list_1 ->
                    {ok, erlang:float_to_list(Input)};
                float_to_list_2 ->
                    {ok, erlang:float_to_list(Input, Extra)};
                float_to_binary_1 ->
                    {ok, erlang:float_to_binary(Input)};
                float_to_binary_2 ->
                    {ok, erlang:float_to_binary(Input, Extra)};
                list_to_float_1 ->
                    F = erlang:list_to_float(Input),
                    {ok, F, <<F/float>>};
                binary_to_float_1 ->
                    F = erlang:binary_to_float(Input),
                    {ok, F, <<F/float>>}
            end
        catch
            Class:Reason -> {exception, Class, Reason}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Input, Offset, Extra, Captured}.
