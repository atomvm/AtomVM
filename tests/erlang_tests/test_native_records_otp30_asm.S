%
% This file is part of AtomVM.
%
% Copyright 2026 Paul Guyot <pguyot@kallisys.net>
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

%% update_record_id with a test_heap that also covers the next terms. The
%% compiler only does this for put_record.

{module, test_native_records_otp30_asm}.

{exports, [
    {new, 2},
    {update_then_put, 4}
]}.

{attributes, []}.

{records, [{pair, true, [a, b]}]}.

{labels, 5}.

%% new(A, B) -> #pair{a = A, b = B}.
{function, new, 2, 2}.
{label, 1}.
{func_info, {atom, test_native_records_otp30_asm}, {atom, new}, 2}.
{label, 2}.
{test_heap, {alloc, [{words, 2}, {records, 1}]}, 2}.
{put_record, {f, 0}, {atom, pair}, nil, {x, 0}, 2, {list, [{atom, a}, {x, 0}, {atom, b}, {x, 1}]}}.
return.

%% update_then_put(R, N, B, C) -> {R#pair{b = B}, {N, N, ...}, [N, C]}.
{function, update_then_put, 4, 4}.
{label, 3}.
{func_info, {atom, test_native_records_otp30_asm}, {atom, update_then_put}, 4}.
{label, 4}.
{test_heap, {alloc, [{words, 75}, {records, 1}]}, 4}.
{update_record_id, {f, 0}, {atom, copy}, {atom, pair}, {x, 0}, {x, 0}, 4, {list, [{atom, b}, {x, 2}]}}.
{put_tuple2, {x, 2}, {list, [
    {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1},
    {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1},
    {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1},
    {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1},
    {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1},
    {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1},
    {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1},
    {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}, {x, 1}
]}}.
{put_list, {x, 3}, nil, {x, 3}}.
{put_list, {x, 1}, {x, 3}, {x, 1}}.
{put_tuple2, {x, 0}, {list, [{x, 0}, {x, 2}, {x, 1}]}}.
return.
