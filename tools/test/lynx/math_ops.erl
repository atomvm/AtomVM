% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(math_ops).

-export([observe/2]).

expand({pow2, N}) ->
    1 bsl N;
expand(neg_zero) ->
    <<F:64/float>> = <<128, 0, 0, 0, 0, 0, 0, 0>>,
    F;
expand(pi) ->
    math:pi();
expand([H | T]) ->
    [expand(H) | expand(T)];
expand(Other) ->
    Other.

encode_float(F) when is_float(F) ->
    <<F:64/float>>;
encode_float(Other) ->
    Other.

observe(Op, Args0) ->
    Args = expand(binary_to_term(term_to_binary(Args0))),
    Captured = {captured, Args, <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            Res =
                case {Op, Args} of
                    {pi, []} -> math:pi();
                    {cos, [X]} -> math:cos(X);
                    {acos, [X]} -> math:acos(X);
                    {acosh, [X]} -> math:acosh(X);
                    {asin, [X]} -> math:asin(X);
                    {asinh, [X]} -> math:asinh(X);
                    {atan, [X]} -> math:atan(X);
                    {atan2, [Y, X]} -> math:atan2(Y, X);
                    {atanh, [X]} -> math:atanh(X);
                    {ceil, [X]} -> math:ceil(X);
                    {cosh, [X]} -> math:cosh(X);
                    {exp, [X]} -> math:exp(X);
                    {floor, [X]} -> math:floor(X);
                    {fmod, [X, Y]} -> math:fmod(X, Y);
                    {log, [X]} -> math:log(X);
                    {log10, [X]} -> math:log10(X);
                    {log2, [X]} -> math:log2(X);
                    {pow, [X, Y]} -> math:pow(X, Y);
                    {sin, [X]} -> math:sin(X);
                    {sinh, [X]} -> math:sinh(X);
                    {sqrt, [X]} -> math:sqrt(X);
                    {tan, [X]} -> math:tan(X);
                    {tanh, [X]} -> math:tanh(X)
                end,
            {ok, encode_float(Res)}
        catch
            Class:Reason -> {exception, Class, Reason}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Captured}.
