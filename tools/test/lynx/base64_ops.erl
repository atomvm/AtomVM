% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(base64_ops).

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

seq_list(Start, End) when Start > End ->
    [];
seq_list(Start, End) ->
    [Start | seq_list(Start + 1, End)].

seq_bin(Start, End) ->
    << <<(X band 255)>> || X <- seq_list(Start, End) >>.

call_op(encode_1, Input, _Extra) ->
    base64:encode(Input);
call_op(encode_2, Input, Extra) ->
    base64:encode(Input, Extra);
call_op(encode_to_string_1, Input, _Extra) ->
    base64:encode_to_string(Input);
call_op(encode_to_string_2, Input, Extra) ->
    base64:encode_to_string(Input, Extra);
call_op(decode_1, Input, _Extra) ->
    base64:decode(Input);
call_op(decode_2, Input, Extra) ->
    base64:decode(Input, Extra);
call_op(decode_to_string_1, Input, _Extra) ->
    base64:decode_to_string(Input);
call_op(decode_to_string_2, Input, Extra) ->
    base64:decode_to_string(Input, Extra).

observe(Op, Mode, Offset, Input0, Extra0) ->
    {CopiedIn, Extra} = binary_to_term(term_to_binary({Input0, Extra0})),
    Input =
        case Mode of
            copy ->
                CopiedIn;
            bit_slice ->
                slice_leaves(CopiedIn, Offset);
            seq_bin ->
                {Start, End} = CopiedIn,
                seq_bin(Start, End);
            err_class ->
                CopiedIn
        end,
    Captured = {captured, Input, Offset, Extra, <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        case Mode of
            err_class ->
                try
                    {ok, call_op(Op, Input, Extra)}
                catch
                    Class:_Reason -> {raised, Class}
                end;
            _ ->
                try
                    {ok, call_op(Op, Input, Extra)}
                catch
                    Class:Reason -> {exception, Class, Reason}
                end
        end,
    true = erlang:garbage_collect(),
    {Outcome, Input, Offset, Extra, Captured}.
