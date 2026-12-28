%
% This file is part of AtomVM.
%
% Copyright 2024 Tomasz Sobkiewicz <tomasz.sobkiewt>
%
% Licensed under the Apache License, Version 2.0 (the "License");
% you may not use this file except in compliance with the License.
% You may obtain a copy of the License at
%
%    http://www.apache.org/licenses/LICENSE-2.0
%
% Unless required by applicable law or agreed to in writing, software
% distributed under the License is distributed on an "AS IS" BASIS,
% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
% See the License for the specific language governing permissions and
% limitations under the License.
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(is_record).

-record(person, {id, name, age}).

-export([start/0, id/1, is_person/1, fail_with_badarg/1]).
-export([type_of_last/23, update_last/19, last/19]).

-define(ID(Arg), ?MODULE:id(Arg)).

start() ->
    Mike = #person{
        id = 1,
        name = "Mike",
        age = 32
    },
    IsRecord = ?ID(fun erlang:is_record/2),
    true = IsRecord(?ID({person, 1, 2, 3}), ?ID(person)),
    true = erlang:is_record(?ID({person, 1, 2, 3}), ?ID(person)),
    true = erlang:is_record(?ID({person}), ?ID(person)),
    true = erlang:is_record(?ID(Mike), ?ID(person)),
    true = ?MODULE:is_person(?ID(Mike)),

    false = ?MODULE:is_person(?ID({tuple, 1, 2})),
    false = erlang:is_record(?ID(Mike), ?ID(foo)),
    false = erlang:is_record(?ID({person, 1, 2, 3}), ?ID(foo)),
    false = erlang:is_record(?ID({}), ?ID(person)),
    false = erlang:is_record(?ID([]), ?ID(person)),
    ok = fail_with_badarg(fun() -> erlang:is_record(?ID(Mike), ?ID(1)) end),
    ok = fail_with_badarg(fun() -> erlang:is_record(?ID({}), ?ID(1)) end),
    ok = test_last_arguments(Mike),
    0.

id(T) ->
    T.

is_person(T) when is_record(T, person) -> true;
is_person(_X) -> false.

fail_with_badarg(Fun) ->
    try Fun() of
        Ret -> {unexpected, Ret}
    catch
        error:badarg -> ok;
        C:E -> {unexpected, C, E}
    end.

%% The last arguments are in x16 and the next registers
test_last_arguments(Mike) ->
    Types = fun(A, B, C, D, E, F, G) ->
        ?MODULE:type_of_last(
            1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, A, B, C, D, E, F, G
        )
    end,
    first_a = Types(a, 0, 0, 0, 0, 0, 0),
    first_b = Types(b, 0, 0, 0, 0, 0, 0),
    map_2 = Types(0, #{}, 0, 0, 0, 0, 0),
    tuple_3 = Types(0, 0, {}, 0, 0, 0, 0),
    map_4 = Types(0, 0, 0, #{}, 0, 0, 0),
    tuple_5 = Types(0, 0, 0, 0, {}, 0, 0),
    map_6 = Types(0, 0, 0, 0, 0, #{}, 0),
    tuple_7 = Types(0, 0, 0, 0, 0, 0, {}),
    none = Types(0, {}, #{}, {}, #{}, {}, #{}),
    {Updated, Other} = ?MODULE:update_last(
        1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, Mike, Mike, Mike
    ),
    #person{id = {x, 1}, name = "Mike", age = [33]} = Updated,
    #person{id = 1, name = "Joe", age = 32} = Other,
    ok.

type_of_last(_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, A, B, C, D, E, F, G) ->
    case A of
        a -> first_a;
        b -> first_b;
        _ when is_map(B) -> map_2;
        _ when is_tuple(C) -> tuple_3;
        _ when is_map(D) -> map_4;
        _ when is_tuple(E) -> tuple_5;
        _ when is_map(F) -> map_6;
        _ when is_tuple(G) -> tuple_7;
        _ -> none
    end.

update_last(
    A1,
    A2,
    A3,
    A4,
    A5,
    A6,
    A7,
    A8,
    A9,
    A10,
    A11,
    A12,
    A13,
    A14,
    A15,
    A16,
    _,
    #person{} = X,
    #person{} = Y
) ->
    ?MODULE:last(
        A1,
        A2,
        A3,
        A4,
        A5,
        A6,
        A7,
        A8,
        A9,
        A10,
        A11,
        A12,
        A13,
        A14,
        A15,
        A16,
        a,
        X#person{id = {x, A1}, age = [33]},
        Y#person{name = "Joe"}
    ).

last(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, a, X, Y) ->
    {X, Y}.
