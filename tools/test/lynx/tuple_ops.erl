% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(tuple_ops).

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

observe(Op, Mode, Offset, Input0, Extra0) ->
    {CopiedIn, Extra1} = binary_to_term(term_to_binary({Input0, Extra0})),
    {Input, Extra} =
        case Mode of
            copy ->
                {CopiedIn, Extra1};
            bit_slice ->
                slice_leaves({CopiedIn, Extra1}, Offset);
            part_slice ->
                part_leaves({CopiedIn, Extra1});
            seq_list ->
                {Start, End} = CopiedIn,
                {seq_list(Start, End), Extra1};
            seq_tuple ->
                {Start, End} = CopiedIn,
                {list_to_tuple(seq_list(Start, End)), Extra1}
        end,
    Captured = {captured, Input, Offset, Extra, <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            case Op of
                make_tuple_2 ->
                    {ok, erlang:make_tuple(Input, Extra)};
                insert_element_3 ->
                    {Idx, Val} = Extra,
                    {ok, erlang:insert_element(Idx, Input, Val)};
                delete_element_2 ->
                    {ok, erlang:delete_element(Extra, Input)};
                setelement_3 ->
                    {Idx, Val} = Extra,
                    {ok, erlang:setelement(Idx, Input, Val)};
                tuple_to_list_1 ->
                    {ok, erlang:tuple_to_list(Input)};
                list_to_tuple_1 ->
                    {ok, erlang:list_to_tuple(Input)}
            end
        catch
            Class:Reason -> {exception, Class, Reason}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Input, Offset, Extra, Captured}.
