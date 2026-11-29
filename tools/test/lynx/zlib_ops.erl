% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(zlib_ops).

-export([observe/3]).

expand(all_bytes) ->
    <<<<I:8>> || I <- lists:seq(0, 255)>>;
expand({repeat, Bin, N}) ->
    binary:copy(Bin, N);
expand({repeat_text, N}) ->
    binary:copy(<<"The quick brown fox jumps over the lazy dog. 0123456789\n">>, N);
expand({bigint, N}) ->
    [1 bsl N];
expand([H | T]) ->
    [expand(H) | expand(T)];
expand(T) when is_tuple(T) ->
    list_to_tuple(expand(tuple_to_list(T)));
expand(Other) ->
    Other.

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

part_leaves(B) when is_binary(B) ->
    Parent = <<77:512, B/binary, 88:512>>,
    binary:part(Parent, 64, byte_size(B));
part_leaves([H | T]) ->
    [part_leaves(H) | part_leaves(T)];
part_leaves(Other) ->
    Other.

observe(Mode, Offset, Input0) ->
    Copied = expand(binary_to_term(term_to_binary(Input0))),
    Input =
        case Mode of
            copy -> Copied;
            bit_slice -> slice_leaves(Copied, Offset);
            part_slice -> part_leaves(Copied)
        end,
    Captured = {captured, Input, Offset, <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            Res = zlib:compress(Input),
            {ok, Res}
        catch
            Class:Reason -> {exception, Class, Reason}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Input, Offset, Captured}.
