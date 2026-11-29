% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(estdlib_laws).

-export([
    date_valid_requires/3,
    date_to_gregorian_days_tuple_ensures/3,
    day_of_the_week_tuple_ensures/3,
    day_of_the_week_range_ensures/3,
    datetime_step_requires/6,
    datetime_seconds_step_ensures/6,
    queue_new_is_empty_ensures/0,
    queue_in_out_singleton_ensures/1,
    queue_in_r_out_r_singleton_ensures/1,
    queue_peek_after_in_ensures/1,
    queue_reverse_involutive_ensures/2
]).

date_valid_requires(Y, M, D) ->
    is_integer(Y) andalso Y >= 0 andalso
        is_integer(M) andalso M >= 1 andalso M =< 12 andalso
        is_integer(D) andalso D >= 1 andalso D =< 31.

date_to_gregorian_days_tuple_ensures(Y, M, D) ->
    calendar:date_to_gregorian_days({Y, M, D}) =:= calendar:date_to_gregorian_days(Y, M, D).

day_of_the_week_tuple_ensures(Y, M, D) ->
    calendar:day_of_the_week({Y, M, D}) =:= calendar:day_of_the_week(Y, M, D).

day_of_the_week_range_ensures(Y, M, D) ->
    Dow = calendar:day_of_the_week(Y, M, D),
    is_integer(Dow) andalso Dow >= 1 andalso Dow =< 7.

datetime_step_requires(Y, M, D, H, Mi, S) ->
    date_valid_requires(Y, M, D) andalso
        is_integer(H) andalso H >= 0 andalso H =< 23 andalso
        is_integer(Mi) andalso Mi >= 0 andalso Mi =< 59 andalso
        is_integer(S) andalso S >= 0 andalso S =< 58.

datetime_seconds_step_ensures(Y, M, D, H, Mi, S) ->
    T1 = calendar:datetime_to_gregorian_seconds({{Y, M, D}, {H, Mi, S}}),
    T2 = calendar:datetime_to_gregorian_seconds({{Y, M, D}, {H, Mi, S + 1}}),
    T2 =:= T1 + 1.

queue_new_is_empty_ensures() ->
    Q = queue:new(),
    queue:is_queue(Q) andalso queue:is_empty(Q).

queue_in_out_singleton_ensures(X) ->
    queue:out(queue:in(X, queue:new())) =:= {{value, X}, queue:new()}.

queue_in_r_out_r_singleton_ensures(X) ->
    queue:out_r(queue:in_r(X, queue:new())) =:= {{value, X}, queue:new()}.

queue_peek_after_in_ensures(X) ->
    Q = queue:in(X, queue:new()),
    queue:peek(Q) =:= {value, X} andalso queue:is_empty(Q) =:= false.

queue_reverse_involutive_ensures(A, B) ->
    Q = queue:in(B, queue:in(A, queue:new())),
    queue:reverse(queue:reverse(Q)) =:= Q.
