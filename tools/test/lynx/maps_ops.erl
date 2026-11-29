% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(maps_ops).

-export([observe/2]).

expand(neg_zero) ->
    <<F:64/float>> = <<128, 0, 0, 0, 0, 0, 0, 0>>,
    F;
expand({pow2, N}) ->
    1 bsl N;
expand({seq_map, Start, End}) ->
    maps:from_list([{K, K * 10} || K <- lists:seq(Start, End)]);
expand({seq_keys, Start, End}) ->
    lists:seq(Start, End);
expand([H | T]) ->
    [expand(H) | expand(T)];
expand(T) when is_tuple(T) ->
    list_to_tuple(expand(tuple_to_list(T)));
expand(M) when is_map(M) ->
    maps:from_list([{expand(K), expand(V)} || {K, V} <- maps:to_list(M)]);
expand(Other) ->
    Other.

make_cb(add1) -> fun(V) -> V + 1 end;
make_cb(mul2) -> fun(V) -> V * 2 end;
make_cb(tag) -> fun(V) -> {updated, V} end;
make_cb(throw_boom) -> fun(_) -> throw(boom) end;
make_cb(arity2) -> fun(A, B) -> A + B end;
make_cb(Other) -> Other.

tag_val(F) when is_float(F) ->
    {flt, <<F:64/float>>};
tag_val(I) when is_integer(I) ->
    {int, I};
tag_val([H | T]) ->
    [tag_val(H) | tag_val(T)];
tag_val(T) when is_tuple(T) ->
    list_to_tuple(tag_val(tuple_to_list(T)));
tag_val(M) when is_map(M) ->
    {map, lists:sort([{tag_val(K), tag_val(V)} || {K, V} <- maps:to_list(M)])};
tag_val(Other) ->
    Other.

norm_reason({badmap, M}) -> {badmap, tag_val(M)};
norm_reason({badkey, K}) -> {badkey, tag_val(K)};
norm_reason(R) -> R.

observe(Op, Args0) ->
    Args = expand(binary_to_term(term_to_binary(Args0))),
    Captured = {captured, tag_val(Args), <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            case {Op, Args} of
                {new, []} ->
                    M = maps:new(),
                    {ok, tag_val(M)};
                {values, [Map]} ->
                    Vs = maps:values(Map),
                    {ok, {values_sorted, lists:sort([tag_val(V) || V <- Vs])}};
                {update_with3, [Key, CbSpec, Map]} ->
                    Res = maps:update_with(Key, make_cb(CbSpec), Map),
                    {ok, tag_val(Res)};
                {update_with4, [Key, CbSpec, Init, Map]} ->
                    Res = maps:update_with(Key, make_cb(CbSpec), Init, Map),
                    {ok, tag_val(Res)};
                {with, [Keys, Map]} ->
                    Res = maps:with(Keys, Map),
                    {ok, tag_val(Res)};
                {without, [Keys, Map]} ->
                    Res = maps:without(Keys, Map),
                    {ok, tag_val(Res)}
            end
        catch
            Class:Reason -> {exception, Class, norm_reason(Reason)}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Captured}.
