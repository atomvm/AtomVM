% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(json_ops).

-export([observe/2]).

expand(neg_zero) ->
    <<F:64/float>> = <<128, 0, 0, 0, 0, 0, 0, 0>>,
    F;
expand({pow2, N}) ->
    1 bsl N;
expand([H | T]) ->
    [expand(H) | expand(T)];
expand(T) when is_tuple(T) ->
    list_to_tuple(expand(tuple_to_list(T)));
expand(M) when is_map(M) ->
    maps:from_list([{expand(K), expand(V)} || {K, V} <- maps:to_list(M)]);
expand(Other) ->
    Other.

make_enc(default) ->
    fun json:encode_value/2;
make_enc(custom_pair) ->
    fun
        ({pair, A, B}, E) -> json:encode_list([A, B], E);
        (V, E) -> json:encode_value(V, E)
    end;
make_enc(escape_all_strings) ->
    fun
        (B, _E) when is_binary(B) -> json:encode_binary_escape_all(B);
        (V, E) -> json:encode_value(V, E)
    end.

make_dec(default) ->
    #{};
make_dec(custom_all) ->
    #{
        null => nil,
        integer => fun(B) -> binary_to_integer(B) * 2 end,
        float => fun(B) -> {flt_raw, B} end,
        string => fun(B) -> {str, B} end,
        array_start => fun(_) -> {[], 0} end,
        array_push => fun(V, {Acc, Idx}) -> {[{Idx, V} | Acc], Idx + 1} end,
        array_finish => fun({Acc, _}, OldAcc) -> {lists:reverse(Acc), OldAcc} end,
        object_start => fun(_) -> [] end,
        object_push => fun(K, V, Acc) -> [{K, V} | Acc] end,
        object_finish => fun(Acc, OldAcc) -> {{obj_kv, lists:reverse(Acc)}, OldAcc} end
    };
make_dec(float_raw) ->
    #{float => fun(B) -> {flt_raw, B} end};
make_dec(Other) ->
    Other.

tag_val(F) when is_float(F) ->
    {flt, <<F:64/float>>};
tag_val([H | T]) ->
    [tag_val(H) | tag_val(T)];
tag_val(T) when is_tuple(T) ->
    list_to_tuple(tag_val(tuple_to_list(T)));
tag_val(M) when is_map(M) ->
    {map, lists:sort([{tag_val(K), tag_val(V)} || {K, V} <- maps:to_list(M)])};
tag_val(Other) ->
    Other.

stream_run(First, RestChunks, Acc0, Decoders) ->
    case json:decode_start(First, Acc0, Decoders) of
        {continue, S0} ->
            step_chunks(RestChunks, S0, [continue]);
        {Val, Acc1, Rem} ->
            case RestChunks of
                [] -> {[done], {tag_val(Val), Acc1, Rem}};
                _ -> error({unexpected_early_done, RestChunks})
            end
    end.

step_chunks([], _S, _Steps) ->
    error(expected_more_chunks);
step_chunks([Chunk | Rest], S, Steps) ->
    case json:decode_continue(Chunk, S) of
        {continue, S1} ->
            step_chunks(Rest, S1, [continue | Steps]);
        {Val, Acc1, Rem} ->
            case Rest of
                [] -> {lists:reverse([done | Steps]), {tag_val(Val), Acc1, Rem}};
                _ -> error({unexpected_early_done, Rest})
            end
    end.

observe(Op, Args0) ->
    Args = expand(binary_to_term(term_to_binary(Args0))),
    Captured = {captured, tag_val(Args), <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            Res =
                case {Op, Args} of
                    {encode1, [Val]} ->
                        iolist_to_binary(json:encode(Val));
                    {encode2, [Val, EncSpec]} ->
                        iolist_to_binary(json:encode(Val, make_enc(EncSpec)));
                    {encode_value, [Val, EncSpec]} ->
                        iolist_to_binary(json:encode_value(Val, make_enc(EncSpec)));
                    {encode_atom, [Atom, EncSpec]} ->
                        iolist_to_binary(json:encode_atom(Atom, make_enc(EncSpec)));
                    {encode_integer, [Int]} ->
                        iolist_to_binary(json:encode_integer(Int));
                    {encode_float, [Flt]} ->
                        iolist_to_binary(json:encode_float(Flt));
                    {encode_list, [List, EncSpec]} ->
                        iolist_to_binary(json:encode_list(List, make_enc(EncSpec)));
                    {encode_map, [Map, EncSpec]} ->
                        iolist_to_binary(json:encode_map(Map, make_enc(EncSpec)));
                    {encode_map_checked, [Map, EncSpec]} ->
                        try
                            iolist_to_binary(json:encode_map_checked(Map, make_enc(EncSpec)))
                        catch
                            error:{duplicate_key, _} -> error(duplicate_key)
                        end;
                    {encode_key_value_list, [KvList, EncSpec]} ->
                        iolist_to_binary(json:encode_key_value_list(KvList, make_enc(EncSpec)));
                    {encode_key_value_list_checked, [KvList, EncSpec]} ->
                        iolist_to_binary(
                            json:encode_key_value_list_checked(KvList, make_enc(EncSpec))
                        );
                    {encode_binary, [Bin]} ->
                        iolist_to_binary(json:encode_binary(Bin));
                    {encode_binary_escape_all, [Bin]} ->
                        iolist_to_binary(json:encode_binary_escape_all(Bin));
                    {decode1, [Bin]} ->
                        tag_val(json:decode(Bin));
                    {decode3, [Bin, Acc0, DecSpec]} ->
                        {Val, Acc1, Rem} = json:decode(Bin, Acc0, make_dec(DecSpec)),
                        {tag_val(Val), Acc1, Rem};
                    {decode_stream, [[First | Rest], Acc0, DecSpec]} ->
                        stream_run(First, Rest, Acc0, make_dec(DecSpec));
                    {decode_continue_bad, [Chunk, State]} ->
                        json:decode_continue(Chunk, State)
                end,
            {ok, Res}
        catch
            Class:Reason -> {exception, Class, Reason}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Captured}.
