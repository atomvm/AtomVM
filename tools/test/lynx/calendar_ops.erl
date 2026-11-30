% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(calendar_ops).

-export([observe/2]).

observe(Op, Args0) ->
    Args = binary_to_term(term_to_binary(Args0)),
    Captured = {captured, Args, <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            Res =
                case {Op, Args} of
                    {date_to_gregorian_days1, [Date]} ->
                        calendar:date_to_gregorian_days(Date);
                    {date_to_gregorian_days3, [Y, M, D]} ->
                        calendar:date_to_gregorian_days(Y, M, D);
                    {datetime_to_gregorian_seconds, [DT]} ->
                        calendar:datetime_to_gregorian_seconds(DT);
                    {day_of_the_week1, [Date]} ->
                        calendar:day_of_the_week(Date);
                    {day_of_the_week3, [Y, M, D]} ->
                        calendar:day_of_the_week(Y, M, D);
                    {system_time_to_universal_time, [T, Unit]} ->
                        calendar:system_time_to_universal_time(T, Unit)
                end,
            {ok, Res}
        catch
            Class:Reason -> {exception, Class, Reason}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Args, Captured}.
