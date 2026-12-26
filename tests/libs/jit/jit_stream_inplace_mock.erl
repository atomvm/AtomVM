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

-module(jit_stream_inplace_mock).

% Host-side model of jit_stream_mmap for the compiler test suite: a stream that
% changes in place. The offset of a stream is not the one it had before append/2,
% even if the backend gets it from the value it had before. With
% jit_stream_binary, it would be.

-export([
    new/1,
    offset/1,
    append/2,
    replace/3,
    map/4,
    flush/1,
    to_binary/1
]).

new(_MaxSize) ->
    Stream = {?MODULE, make_ref()},
    put(Stream, <<>>),
    Stream.

offset(Stream) ->
    jit_stream_binary:offset(get(Stream)).

append(Stream, Binary) ->
    update(Stream, jit_stream_binary:append(get(Stream), Binary)).

replace(Stream, Offset, Binary) ->
    update(Stream, jit_stream_binary:replace(get(Stream), Offset, Binary)).

map(Stream, Offset, Length, MapFunction) ->
    update(Stream, jit_stream_binary:map(get(Stream), Offset, Length, MapFunction)).

flush(Stream) ->
    Stream.

%% The content of a stream that is not used any more
to_binary(Stream) ->
    erase(Stream).

update(Stream, Binary) ->
    put(Stream, Binary),
    Stream.
