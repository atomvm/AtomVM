% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(binary_match).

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
slice_leaves(T, Offset) when is_tuple(T) ->
    list_to_tuple(slice_leaves(tuple_to_list(T), Offset));
slice_leaves(Other, _Offset) ->
    Other.

part_leaves(B) when is_binary(B) ->
    Parent = <<77:512, B/binary, 88:512>>,
    binary:part(Parent, 64, byte_size(B));
part_leaves([H | T]) ->
    [part_leaves(H) | part_leaves(T)];
part_leaves(T) when is_tuple(T) ->
    list_to_tuple(part_leaves(tuple_to_list(T)));
part_leaves(Other) ->
    Other.

seq_list(Start, End) when Start > End ->
    [];
seq_list(Start, End) ->
    [Start | seq_list(Start + 1, End)].

seq_bin(Start, End) ->
    << <<(X band 255)>> || X <- seq_list(Start, End) >>.

observe(Op, Mode, Offset, Input0, Extra0) ->
    {CopiedIn, Extra} = binary_to_term(term_to_binary({Input0, Extra0})),
    {Subject, Pattern} =
        case Mode of
            copy ->
                CopiedIn;
            bit_slice ->
                slice_leaves(CopiedIn, Offset);
            part_slice ->
                part_leaves(CopiedIn);
            seq_bin ->
                {{Start, End}, Pat} = CopiedIn,
                {seq_bin(Start, End), Pat}
        end,
    Captured = {captured, Subject, Pattern, Offset, Extra, <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            case Op of
                match_2 ->
                    {ok, binary:match(Subject, Pattern)};
                match_3 ->
                    {ok, binary:match(Subject, Pattern, Extra)}
            end
        catch
            Class:Reason -> {exception, Class, Reason}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Subject, Pattern, Offset, Extra, Captured}.
