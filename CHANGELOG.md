# Changelog
All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [0.7.0-beta.1] - Unreleased

### Added
- Added OTP 29 `erlang:exit_signal/2` for asynchronous exit signals, including process aliases
- Added `gen:start/5,6`, used by Elixir's `GenServer`
- Added ML-KEM-768 (FIPS 203) key encapsulation to `crypto`, requiring libsodium >= 1.0.22
- Added `AVM_STATIC_LIBSODIUM` CMake option to statically link libsodium
- Added `ATOMVM_VERSION_SUFFIX` CMake option, appended to the version, to tell apart builds of the
  same commit with a different configuration
- Added support for non-byte-aligned bitstrings
- Added `ap_authmode` to the network AP configuration: on the ESP32, WPA2 only, WPA2/WPA3 or WPA3
  instead of the fixed WPA/WPA2; on the Pico W, only `wpa_wpa2_psk`, as its driver cannot enforce
  WPA2 only
- Added `{mode, rs485_half_duplex}` to the ESP32 `uart` module, driving `rts` as the RS485
  transceiver's DE
- Added Ethernet to the `network` module on ESP32 and ESP32-P4 (ESP-IDF 5.4 or newer, opt-in
  with `CONFIG_AVM_ENABLE_ETHERNET=y`): `{eth, [...]}` in `network:start/1` brings up the EMAC
  with an RMII PHY, alone or next to STA/AP, plus `network:wait_for_eth/0,1,2` and
  `network:eth_status/0`
- Added `{ipv4, {Address, Netmask, Gateway}}` to the Ethernet configuration on ESP32: a fixed
  address instead of DHCP, for a cable to a field network while STA or PPP carry the default route
- Added PPP over a UART to the `network` module on ESP32 (opt-in with `CONFIG_AVM_ENABLE_PPP=y`,
  which needs `CONFIG_LWIP_PPP_SUPPORT=y`): `{ppp, [...]}` in `network:start/1` runs the link on a
  UART whose other end is ready for it, such as a cellular modem the application has dialed
- Added `enif_select_write` and `ERL_NIF_SELECT_CANCEL` (both previously declared but not
  implemented), and reworked `enif_select`/`enif_select_read`/`enif_select_write` so a resource
  can hold independent pending read and write selects (each with its own ref/message/pid) on the
  same event at the same time
- Added `socket:nif_select_write/2`; sockets now keep one selecting process per direction, so a
  process blocked in `socket:send/2` no longer disturbs another process blocked in `socket:recv/2,3`
- Added `socket:send/3` and `socket:sendto/4`, taking a timeout, `nowait` or a select handle, so
  that a send on a socket whose peer does not read can be bounded in time (`{error, timeout}` or
  `{error, {timeout, RestData}}`) or made asynchronous (`{select, SelectInfo}` or
  `{select, {SelectInfo, RestData}}`, followed by a `{'$socket', Socket, select, SelectHandle}`
  message when the socket is writable again)
- Added the `espnow` module on ESP32 (opt-in with `CONFIG_AVM_ENABLE_ESPNOW=y`): ESP-NOW frames to
  a peer or broadcast, on the WiFi radio owned by the `network` driver, so ESP-NOW keeps working
  across `network:start/1` and `network:stop/0`
- Added `erlang:binary_part/2`, including use in guards
- Added `erlang:get_keys/0,1` to query process dictionary keys
- Added the `{scope, {Start, Length}}` option to `binary:split/3`
- Added `lists:sum/1`
- Added more OTP-compatible functions to the estdlib `maps` module, including
  `maps:take/2`, `maps:update_with/3,4`, `maps:with/2`, `maps:without/2`,
  `maps:filtermap/2`, `maps:intersect/2`, `maps:intersect_with/3`,
  `maps:groups_from_list/2,3`, and `maps:is_iterator_valid/1`
- Added `erlang:send_after/4` with relative and absolute monotonic deadlines,
  `{abs, boolean()}` option validation, and last-option-wins precedence;
  future delays remain limited to 4294967295 milliseconds
- Added `lists:unzip/1` to split a list of pairs into two order-preserving lists

### Changed
- With BSD sockets (generic_unix, ESP32), `socket:connect/2` returns the reason a connect failed,
  as OTP does (`{error, econnrefused}`, `{error, etimedout}`, `{error, ehostunreach}`...), instead
  of `{error, closed}`. On ESP32, Wi-Fi down gives `{error, ehostunreach}`, and a refused port gives
  `{error, econnreset}` because lwIP reports a RST during the handshake as a reset. It may also
  return `{error, econnreset}` when the peer accepts and immediately resets, where it previously
  returned `ok` and the error surfaced on the first `recv` or `send`; this is the OTP behaviour
- Functions that report a POSIX error (such as `socket` and `atomvm:posix_*`) return
  `econnrefused`, `econnreset`, `econnaborted`, `etimedout`, `ehostunreach`, `enetunreach`,
  `enetdown`, `eaddrnotavail`, `ealready` and `eisconn` as atoms instead of the errno number
- Stopped CI testing on FreeBSD 13, which has reached end of life.
- `.avm` files, binaries and the pack embedded in an escript must now end exactly with the pack
  terminator: data after the end of the pack (for example a padded partition dump passed to
  `atomvm:add_avm_pack_binary/2`) is rejected when loaded
- ESP32, STM32 and RP2 builds now enable `AVM_MINIMAL_OPCODES` by default: modules compiled with
  the `no_bs_create_bin`, `no_bs_match` or `no_ssa_opt_bs_ensure` compiler options can abort with
  `Undecoded opcode` unless the VM is built with `-DAVM_MINIMAL_OPCODES=OFF`
- OTP 27 is now the minimum supported version. OTP 26 is deprecated: BEAM files compiled by OTP 26
  with default compiler options still load and are still tested, but this will be removed in a
  future release
- Stopped CI testing on macOS 14, whose GitHub Actions runner image is being retired;
  existing macOS 15 coverage is unchanged
- `erlang:term_to_binary/1,2` and `erlang:binary_to_term/1,2` now process nested lists, tuples
  and maps iteratively
- The `network` process keeps the `psk` of its `sta` and `ap` options in closures, so printing its
  stored configuration (for example in a crash report of that process) no longer exposes those
  passwords. Driver messages still carry them in plaintext, and this does not redact credentials in
  pending `sta_connect/1` requests, caller error reports or other diagnostic data

### Removed
- Removed support for BEAM files compiled by OTP 26 with the `no_init_yregs`, `no_make_fun3`,
  `r22` or `r23` compiler options

### Fixed
- Fixed OTP compatibility bugs in `supervisor`: handled `init -> ignore`, unwrapped `#child{}`
  records from `{failed_to_start_child, Id, Reason}` in `start_children/2`, skipped restarting
  `transient` children on `shutdown` / `{shutdown, _}`, retained cleanly stopped `transient`
  children with `pid = undefined`, and omitted `temporary` children returning `ignore`
- Fixed OTP compatibility bugs in `gen_event`: removed handlers and notified `terminate/2` on
  `remove_handler`, invalid returns, or crashes during event handling, removed handlers when
  `terminate/2` throws inside `delete_handler/3`, and made `terminate/2` optional
- Fixed OTP compatibility bugs in `gen_statem`: retained initial `state_timeout` timer refs and
  validated/cancelled stale timers on state changes and same-state replacements, matched OTP
  `call/2` `infinity` default and `call/3` exit MFA, handled `init -> ignore` and
  `{bad_return_from_init, _}`, made `terminate/3` optional, and accepted single-action tuples
- Fixed OTP compatibility bugs in `gen_server`: exported/implemented `system_replace_state/2`,
  fixed `stop/3` exiting `noproc` on unregistered names instead of `badarg`, fixed `call/2` exit
  MFA arity (`[ServerRef, Request]`), and unified invalid callback termination reasons to
  `{bad_return_value, Reply}`
- Fixed OTP compatibility bugs in `sys`: `sys:do_replace_state/3` checking `system_replace_state/1`
  instead of `/2`, and client APIs exiting with `{Reason, {sys, Func, Args}}` MFAs on dead or
  unregistered targets
- Fixed `calendar:system_time_to_universal_time/2` validating integer timestamps and `gmtime_r` results instead of misreading tags or crashing, floor-dividing negative sub-second timestamps to match OTP, and supporting positive integer time units; fixed `json:encode_map/2` raising `{badmap, _}` instead of `function_clause` for non-map inputs
- Fixed `filename` (`basename/1,2`, `dirname/1`, `extension/1`, `join/1,2`, `rootname/1,2`, `split/1`) raising `badarg` instead of `function_clause` for non-list inputs, and fixed `io_lib` OTP compatibility bugs across `format/2` / `fwrite/2` (short floats, improper lists, improper binary tails, negative `~g` and significant-digit boundaries, precision validation, stacked `t`/`l`/`k` modifiers, `~n`/`~~` field widths, `~p` field widths, `badarg` errors), `write_atom/1` (empty atom, `'else'`, backslash/control/octal escapes, Latin-1 identifiers), `write_binary/3` (`Depth`, `CharLimit`, partial bitstrings), `write_string/1,2` (quotes, backslashes, `\d`/octal escapes, custom quote char), `printable_list/1` (DEL/C1/surrogate exclusions), and `chars_length/1` input guards
- Fixed `erlang:md5/1` rejecting non-binary iodata inputs with `function_clause` instead of hashing iodata and raising `badarg` for invalid arguments, fixed `crypto:crypto_init/3` self-calling the nif stub instead of dispatching externally, and fixed `crypto` one-time/AEAD/MAC/PBKDF2 compatibility bugs (multi-block ECB, `{padding, none}` and invalid padding error tags, `aes_*_ofb`, strict option validation, empty HMAC keys, `mac_finalN/2` bounds, 6-arity CCM default tag length and invalid tag-length handling, and zero-iteration `pbkdf2_hmac/5` validation)
- Fixed `erlang:delete_element/2` accepting out-of-range index `tuple_size(Tuple) + 1` (and crashing on `delete_element(1, {})`), and `erlang:make_tuple/2` accepting arities `>= 2^24` instead of raising `badarg`
- Fixed `base64:decode/2` and `base64:decode_to_string/2` with `#{padding => false}` accepting invalid trailing `=` sequences (e.g. `<<"==">>`, `<<"A=">>`, `<<"AAAA==">>`) and emitting an extra trailing byte on partial single-`=` padding (e.g. `<<"AA=">>`, `<<"/x=">>`)
- Fixed `erlang:float_to_list/2` and `erlang:float_to_binary/2` with `[short]` choosing longer decimal output over shorter scientific notation for multi-digit 64-bit floats such as `1200.0` and `0.00012`
- Fixed `string:to_upper/1` and `string:to_lower/1` ISO-8859-1 letter mapping and non-integer element pass-through, `string:split/2,3` and `string:find/2,3` `trailing` and empty-pattern handling, `string:trim/1,2` full Unicode whitespace and binary handling, and `string:length/1` nested and improper chardata handling
- Fixed `erlang:binary_to_integer/1,2` and `erlang:list_to_integer/1,2` returning `0` (and reading past sign-only buffers in base 10) for `"+"`/`"-"` inputs, `erlang:list_to_atom/1` and `erlang:list_to_existing_atom/1` 255-character limit and element/improper-tail precedence, `erlang:atom_to_binary/2` Latin-1 heap sizing and validation, and `intn_parse` `INT64_MIN` negation/overflow handling
- Fixed `unicode:characters_to_list/1,2` and `unicode:characters_to_binary/1,2,3` accepting `latin1` code points `> 255` and UTF-16 surrogates, bigint elements causing `badarg`/memory corruption instead of `{error, ...}`, and trailing empty chardata flipping `{incomplete, ...}` to `{error, ...}`
- Fixed `ets:update_counter/3,4` crashing on non-tuple elements inside operation lists, `ets:update_element/4` and `ets:update_counter/4` skipping default-tuple arity checks when the key exists, and `ets:new/2` option-list validation and precedence
- Fixed `erlang:binary_to_term/1,2` accepting non-finite `NEW_FLOAT_EXT` payloads and `erlang:binary_to_term/2` accepting invalid or improper option lists instead of raising `badarg`
- Fixed `erlang:crc32/2` resetting the checksum to `0` on empty iolists when built with zlib,
  and `erlang:crc32_combine/3` accepting lengths `>= 2^32` instead of raising `badarg`
- Fixed `binary:part/3` and `erlang:binary_part/2,3` under-allocating process heap space for negative-length slices
- Fixed `binary:decode_hex/1` accepting signed pairs instead of raising `badarg`
- Fixed `binary:copy/2` count validation, zero-length copies looping for large counts,
  and missing `system_limit` errors for oversized results
- Fixed `binary:replace/3,4` rejecting empty subjects with nonempty patterns and
  `binary:replace/4` accepting improper option lists
- Fixed `proplists:get_value/2,3` to return the default for a matching tuple with
  arity other than two, rather than searching later entries, as OTP does
- Fixed `lists:flatten/1` to raise `function_clause` for invalid input as OTP does,
  and free its dynamically allocated traversal stack on success and error paths
- Fixed positional list compatibility with OTP: `lists:nth/2` rejects non-integer
  indices with `function_clause`, `lists:nthtail/2` can return an improper suffix,
  and `lists:sublist/2` rejects non-list input even for a zero-length result
- Fixed numeric-equivalent key matching in `lists:keydelete/3`, `lists:keyreplace/4`
  and `lists:keystore/4`, first-representative retention in `lists:ukeysort/2`,
  and keyed-list position validation and key-sort input exceptions to match OTP
- Fixed stable equal-key ordering in `lists:sort/2` and `lists:merge/3`,
  first-representative retention in `lists:usort/1,2`, and comparator validation
  in `lists:sort/2` and `lists:merge/3` to match OTP
- Fixed callback validation in `lists:map/2`, `foreach/2`, `flatmap/2` and `search/2`,
  non-list entry exceptions in `map/2`, and non-boolean predicate results in `search/2`
  to match OTP
- Fixed callback validation and malformed-list exceptions in `lists:foldl/3`,
  `foldr/3`, `mapfoldl/3` and `mapfoldr/3` to match OTP
- Fixed `sets:filter/2` raising `{case_clause, Result}` instead of `{bad_filter, Result}`
  for non-boolean predicate results
- Fixed `code_server:is_loaded/1` returning `false` for loaded bytecode modules in
  mixed interpreter/precompiled execution
- Fixed native exceptions hanging or aborting when caught by interpreted code in
  mixed interpreter/precompiled execution
- Fixed frameless tail calls from interpreted code to native functions aborting in
  mixed interpreter/precompiled execution
- Fixed AArch64 JIT and precompilation failing when an optimized return was more than
  1 MiB from the native module base
- Fixed `lists:all/2` and `lists:any/2` (and their `queue` counterparts) raising
  incorrect exceptions or returning `false` for non-boolean predicate results instead
  of OTP's `{case_clause, Result}` error
- Fixed `maps:iterator/2` raising `function_clause` for invalid ordering arguments and
  `{badmap, Map}` for non-maps instead of OTP's `badarg`; `maps:iterator/1` retains `badmap`
- Fixed exact map updates raising `badarg` instead of `{badkey, Key}` for missing keys
  in interpreter, JIT and precompiled execution
- Fixed receive hangs in JIT and precompiled native execution when a new process reused a
  terminated process's context address; interpreter execution was unaffected
- Fixed `process_info/2` returning live information after handling an earlier fatal exit signal
- Fixed `socket:connect/2` (and so `ssl:connect` and `gen_tcp:connect` with
  `{inet_backend, socket}`) blocking the scheduler
  with BSD sockets (ESP32, generic_unix) while the peer did not answer: the connect is now
  non-blocking, and only the calling process waits
- Fixed maps decoded by `binary_to_term/1,2` and received over distribution keeping the
  encoder's key order, which broke `==` and made `=>` updates on an existing key produce
  duplicate keys
- Fixed `binary_to_term/1,2` accepting maps with duplicate keys instead of raising `badarg`
- Fixed `binary_to_term/1,2` decoding a zero-length `LIST_EXT` as `[]` and skipping its tail:
  it now decodes to the tail, like OTP
- Fixed `erlang:send_after/3` and `timer:send_after/2,3` returning a timer that could not
  be canceled with `erlang:cancel_timer/1`
- Fixed a VM abort (`context_monitors_handle_terminate: Assertion 'target != NULL'`) when a
  crashed process was monitored by a process terminating at the same time: printing the crash
  report could drop or reorder signals still pending in the mailbox
- Fixed local linked exits being delivered after monitor `DOWN` signals when the monitor
  was created before the link
- Fixed messages that drivers send from a task (for example ESP32 network events) arriving in
  reverse order when they went through the global queue, which is always the case without SMP
- Fixed a heap overflow in the generic_unix poll loop when a select event was armed while
  another scheduler rebuilt the poll set, which aborted with `realloc(): invalid next size`
- Fixed the ESP32 UART driver blocking the scheduler, until the task watchdog reset the chip,
  when a read had already taken the bytes of a pending data event, or when `uart:read/2` counted
  bytes that the other scheduler then took
- Fixed ESP32 SPI pin typespecs to allow `-1` for unused pins.
- Fixed ESP32 double free crash when closing SPI ports
- Fixed the VM crashing (`LoadProhibited` on ESP32) when `atomvm:read_priv/2` or a module load
  looked up a name that is not in a truncated or corrupt AVM pack, such as an image larger than
  its flash partition
- Fixed `code:get_object_code/1` returning extra bytes after the module (the start of the next
  pack entry) for modules loaded from an AVM pack
- Fixed truncated AVM packs, such as an image larger than its flash partition, being accepted at
  load and failing later in unpredictable ways; they are now rejected when loaded, with an error
  at boot or from `atomvm:add_avm_pack_file/2` and `atomvm:add_avm_pack_binary/2`
- Fixed `atomvm:read_priv/2` returning a binary that extends past its pack entry, reading other
  entries or memory after the pack, when the entry's recorded size is corrupt; it now raises
  `invalid_avm`. A resource that is genuinely absent still returns `undefined`
- Fixed `gen_server` returning an error instead of `ignore` when `init/1` returns `ignore`
- Fixed `gen_server` start when `init/1` stops, crashes or returns a bad value: like OTP, the
  server now exits with that reason, which a linked caller receives, and the start returns
  `{error, Reason}` with the exit reason instead of `{unexpected_reply_from_init, _}` or
  `{bad_return_value, _}`
- Fixed a failed named `gen_server` start leaving a stray `EXIT` or `DOWN` in the caller's mailbox
- Fixed `proc_lib:start/5` killing a linked caller when a start passing `{spawn_opt, [link]}`
  timed out, and `proc_lib:start_link/5,start_monitor/5` hanging when the child died before
  acknowledging
- Fixed `proc_lib:start*/5` accepting the `{monitor, _}` spawn option, which is not allowed
- Fixed a failed `proc_lib:start_monitor/3,4,5` consuming the `DOWN` message of the monitor it
  returns, which callers waiting on that monitor never received
- Fixed stacktraces with no line information coming back raw on ESP32, where `malloc(0)`
  returns `NULL`
- Fixed `network:sta_rssi/0` waiting forever when the driver does not answer, and consuming any
  other message in the caller's mailbox as `{error, Message}`: it now takes only its own reply,
  and returns `{error, timeout}` after 5 s
- Fixed `esp:nvs_get_binary/1,2` leaking an NVS handle on every read of a missing key, which
  slowly ran the ESP32 out of memory
- Fixed `rem` returning wrong results on 32-bit builds when an operand is a big integer with
  a 64-bit magnitude, such as `(1 bsl 63) rem 7`
- Fixed `rem` crashing the VM when the most negative boxed integer is divided by `-1`, such as
  `-(1 bsl 63) rem -1` on x86_64
- Fixed the xtensa JIT losing a value held across a call when few registers were free, for
  example corrupting a binary built with a `little` utf16 segment followed by other segments
- Fixed `erlang:list_to_binary/1`, `erlang:iolist_to_binary/1`, `erlang:iolist_size/1` and the
  `unicode:characters_to_*` functions accepting an integer improper tail, such as `[1 | 2]`
- Fixed float segments at a bit offset that is not a multiple of 8, which raised `badarg` on
  construction and did not match
- Fixed the x86_64 JIT failing to compile a float segment of variable size
- Fixed integer segments wider than 64 bits being written at the end of the binary under
  construction instead of in their own field when other segments followed them, and raising
  `badarg` instead of being truncated when the field was narrower than the value
- Fixed the `bs_add` instruction (binaries built with the `no_bs_create_bin` compiler option)
  scaling the number of bits it is given, which allocated binaries of the wrong size
- Fixed modules compiled with the `no_bs_create_bin` compiler option failing to load when
  `bs_init_bits` or `bs_append` were followed by the creation of funs, and `bs_append` not
  reserving the extra heap words it is given
- Fixed `avm_pubsub` keeping subscribers after they exit, and `avm_pubsub:unsub/2,3` on a
  topic with no subscribers subscribing the caller instead
- Fixed `AVM_MINIMAL_OPCODES` builds aborting with `Undecoded opcode` on modules compiled with
  the `no_ssa_opt` or `beam_debug_info` compiler options, which use `bs_test_tail2`
- Fixed Release builds with `AVM_WARNINGS_ARE_ERRORS=ON` failing on an unused variable in
  `module.h`
- Fixed the empty binary being printed as `<<"">>` instead of `<<>>` by `erlang:display/1`,
  crash reports and `io_lib:format/2` with `~p`
- Fixed `binary_to_term/1,2` corrupting the heap when decoding a zero-length `STRING_EXT`
  (OTP never emits one, but it is valid and decodes to `[]`)
- Fixed `unicode:characters_to_list/1,2` and `unicode:characters_to_binary/1,2,3` returning an
  error tuple with an uninitialized value in place of the rest for a top-level argument that is
  not chardata, such as `unicode:characters_to_list(foo)`; they now raise `badarg`
- `socket:send/2,3` now correctly distinguishes transient send backpressure (lwIP `ERR_MEM` / BSD
  `EAGAIN`|`EWOULDBLOCK`) from a closed connection at the NIF level, returning `{error, closed}`
  (rather than `{ok, Data}`) when the peer has closed the connection, and waits for the socket to
  become writable again and retries internally, so callers get `ok | {error, Reason}` (or
  `{error, {Reason, RestData}}` when an error follows a partial send, as in OTP) and no longer
  need to implement their own retry/backoff for partial sends or backpressure; `ssl:send/2`,
  `ssl:recv/2` and the TLS handshake/close-notify loops likewise wait for write-readiness instead
  of busy-looping on `want_write`
- Fixed Erlang distribution over sockets (`socket_dist_controller`) silently ignoring
  `socket:send/2` errors on `tick` and outgoing distribution data; the connection is now
  terminated instead of continuing to run against a broken socket
- `gen_tcp:send/2` no longer blocks the process serving the socket when the peer does not read:
  sends are queued and completed as the socket becomes writable, so `gen_tcp:recv/2,3`,
  `gen_tcp:close/1` and `gen_tcp:controlling_process/2` keep working meanwhile, and a pending send
  fails with `{error, closed}` when the socket is closed
- `gen_udp:send/4` no longer blocks the process serving the socket while the send buffer is full
  on BSD sockets: datagrams are queued and sent as the socket becomes writable, so
  `gen_udp:recv/2,3` and `gen_udp:close/1` keep working meanwhile, and a pending send fails with
  `{error, closed}` when the socket is closed
- Fixed `socket:send/2` reporting any error other than backpressure as `closed` on BSD sockets:
  the actual error (e.g. `epipe`, `enobufs`) is now returned
- `socket:send/2,3` and `socket:sendto/3,4` on a socket that was closed now return
  `{error, closed}`, as in OTP, instead of `{error, ebadf}`
- Fixed a use-after-free in `socket:shutdown/2` with `read_write` on lwIP (Raspberry Pi Pico W):
  lwIP can free the pcb right away, e.g. when there is unread data, and its callbacks were
  detached afterwards
- Fixed lwIP sockets after a connection error (e.g. a reset from the peer): the freed pcb was
  still used by `socket:send/2`, `socket:close/1` and others, and processes blocked in
  `socket:recv/2,3` or `socket:send/2` were never woken up; they now get `{error, closed}`.
  Accepted sockets did not even register the error callback
- Fixed `socket:send/2` busy looping on lwIP when `tcp_write` fails for lack of memory while the
  send buffer has room (Raspberry Pi Pico W)
- Fixed a race on the write select flag between the `tcp_sent` callback and
  `socket:nif_select_write/2` on SMP builds (Raspberry Pi Pico W)
- Fixed selecting for read or write on a socket closed by another process raising `badarg` on
  lwIP, instead of delivering the closed notification as on BSD sockets, and a write select on a
  connecting socket silently dropping the process trapped in `socket:connect/2`
- Fixed selecting on a socket that is already closed leaving the caller as the select owner with
  a monitor that no event would ever release
- Fixed a lost wake up in the ESP32 select thread: a select event registered while the thread was
  rebuilding its poll set was not polled until another one was registered or unregistered
- Fixed TLS connections with `verify_none` being limited to TLS 1.2 when built
  with MbedTLS 3.6.1 or later and TLS 1.3 support enabled
- Fixed `0.0` and `-0.0` comparing as exactly equal, selecting the wrong pattern clause
  and collapsing into a single map key
- Fixed non-exact comparisons of large integers and floats losing integer precision,
  making unequal numbers compare as equal or in the wrong order
- Fixed large integers rounding incorrectly when converted to floats, affecting
  `float/1` and floating-point arithmetic such as division
- Fixed float bitstring construction ignoring segment units in the interpreter and JIT
- Fixed non-integer bitstring pattern sizes raising `badarg` instead of failing the match
- Fixed float bitstring matching ignoring segment units and rejecting zero-width fields
- Fixed `:16/float` segments rounding halfway values away from zero and truncating subnormals
  instead of rounding to nearest, ties to even, so constructed bytes now match BEAM
- Fixed map ordering comparing values before all keys had been compared
- Fixed list ordering treating `[]` as smaller than every improper tail
- Fixed queued messages being skipped by the next receive after an invalid timeout error
- Fixed `min/2` and `max/2` returning the second argument instead of the first on numeric ties
- Fixed `maps:fold/3` rejecting exhausted iterators and reporting `badmap` instead of
  `badarg` for invalid callbacks on non-map inputs
- Fixed receive timeouts outside `0..4294967295` being accepted or truncated instead
  of raising `timeout_value`
- Fixed `demonitor/2` accepting invalid options and returning incorrect `info` results
  with `flush`; flushing now preserves active-monitor messages and removes only the
  first matching five-tuple for an inactive monitor, like OTP
- Fixed exception handling and crash reports reading beyond stacks in older heap
  fragments, causing memory corruption with stacktrace creation disabled
- Fixed spawning external funs aborting the VM and nonzero-arity local funs
  executing without arguments instead of failing in the child
- Fixed fun calls checking arity after dispatch, including native funs, and raising
  bare `badarity` instead of `{badarity, {Fun, Args}}`
- Fixed `erlang:make_fun/3` accepting arities outside `0..255`
- Fixed AArch64 native compilation of `is_function/2` with a dynamic arity
- Fixed `lists:keyfind/3` and `lists:keymember/3` using exact instead of numeric equality
- Fixed `is_process_alive/1` accepting non-PID arguments
- Fixed linking to a dead local process raising `noproc` instead of delivering an
  exit message when the caller traps exits
- Fixed `erlang:raise/3` accepting malformed stack traces instead of returning `badarg`,
  while preserving re-raising with `undefined` stack traces when stacktrace creation is disabled
- Fixed `erlang:raise/3` preserving legacy stack frames without adding empty locations
- Fixed exception stack traces ignoring the depth limit; added support for
  `erlang:system_flag(backtrace_depth, Depth)` with OTP-compatible defaults and bounds
- Fixed `erlang:monitor/2,3` checking target types only for live non-self targets
  and rejecting registered names of the other type instead of reporting `noproc`
- Fixed `erlang:link/1` creating a link to self instead of succeeding without changing links
- Fixed crossed local unlink/relink operations leaving a link active at only one endpoint
- Fixed `erlang:link/1` failing to reactivate a local link while an unlink is pending
- Fixed queued local linked exits being delivered after `erlang:unlink/1` returns
- Fixed `erlang:demonitor/2` ignoring `flush` when called by the monitored process
- Fixed `lists:keyfind/3` and `lists:keymember/3` not matching OTP's rounded
  comparison of immediate integer keys against float fields
- Fixed `binary:match/3` accepting an invalid scope when a later scope replaces it
- Fixed `list_to_integer/1,2` accepting a numeric prefix before an embedded NUL
- Fixed missing modules aborting Emscripten builds on Node with an unavailable
  `XMLHttpRequest` instead of raising `undef`
- Fixed `maps:merge_with/3` accepting invalid combiners without overlapping keys
  and reporting callback or map errors instead of `badarg` for invalid combiners
- Fixed `sets:new/1` and `sets:from_list/2` option parsing to match OTP while
  retaining version-2-only support
- Fixed `sets:subtract/2` and `sets:is_subset/2` rejecting an invalid right
  operand when the left set is empty, unlike OTP
- Fixed shutdown freeing platform polling state before socket monitor callbacks
  unregister pending select events
- Fixed `erlang:send_after/3` and `timer:send_after/2,3` accepting invalid arguments
  and failing in timer workers instead of raising `badarg` (`erlang:send_after/3`) or
  returning `{error, badarg}` (`timer:send_after/2,3`) in the caller;
  supported delays are `0..4294967295` milliseconds
- Fixed `erlang:cancel_timer/1` returning `false` for nonreference arguments
  instead of raising `badarg`
- Fixed timers created by `erlang:send_after/3` and `erlang:start_timer/3,4`
  remaining active after their PID destination exits; registered-name timers
  remain active until expiry or explicit cancellation
- Fixed `lists:seq/3` returning `[From]` instead of `[]` for empty ranges with
  `abs(Incr) > 1`
- Fixed `erlang:register/2` allowing a process or port that is already
  registered to be registered under additional names
- Fixed JIT register exhaustion on 6-register targets (`x86_64` and `armv6m`) when
  compiling `bs_create_bin` UTF segments
- Fixed `float32` bitstring construction double-rounding unboxed integers through
  `binary64` before narrowing
- Fixed dynamic calls (such as `erlang:apply/3`) to 3-arity BIFs (`erlang:is_integer/3`) raising `undef`
- Fixed `erlang:spawn_link/1` and `erlang:spawn_monitor/1` spawning processes for
  wrong-arity funs instead of raising `badarg`
- Fixed `erlang:binary_to_atom/1,2` raising `badarg` instead of `system_limit`
  after 255 valid UTF-8 characters when followed by invalid trailing bytes, and
  fixed a temporary buffer leak for `latin1` inputs
- Fixed `json:decode/1` error reasons to match OTP on trailing whitespace before
  unexpected bytes (`{invalid_byte, 32}`), overflowing float exponents
  (`{unexpected_sequence, ...}`), and lone high surrogates (`unexpected_end`)
- `binary_to_term/1,2` now raises `badarg` for references with zero ID words, matching patched OTP
  releases

## [0.7.0-beta.0] - 2026-09-28

### Added
- Added `filename:dirname/1`, `filename:basename/1,2`, `filename:extension/1`, `filename:rootname/1,2` and `filename:join/2`
- Added `init:get_arguments/0`
- Added `atomvm:posix_kill/2` to send a signal to a process, typically one started with `atomvm:subprocess/4`
- Added Erlang distribution over serial (uart)
- Added WASM32 JIT backend for Emscripten platform
- Added `network:wifi_scan/0,1` to ESP32 network driver to scan available APs when in sta or sta+ap mode.
- Added support for `nif_start`, `executable_line` and `debug_line` opcodes
- Added named variable debugging support in DWARF when modules are compiled with `beam_debug_info`
- Added more reset reasons and ensured `esp:reset_reason/0` doesn't return `undefined`
- Added I2C, SPI and UART APIs to stm32 platform
- Added `Transfer-Encoding: chunked` response support to `ahttp_client`, including HTTP trailers
- Added `proc_lib:init_fail/2,3`
- Added UART API to rp2 platform
- Added `"USB_SERIAL_JTAG"` peripheral to the ESP32 `uart` module on chips with a built-in
  USB-Serial-JTAG controller (C3/C5/C6/C61/H2/H21/H4/P4/S3)
- Added support for the `safe` option in `erlang:binary_to_term/2`
- Added support for process aliases: `erlang:alias/0,1`, `erlang:unalias/1`,
  `erlang:monitor/3` with the `{alias, Mode}` option, `spawn_opt` `{monitor, MonitorOpts}` and
  sending to an alias reference
- Added xtensa JIT backend for esp32 platform
- Added support for configuring pins and width for sdmmc on ESP32
- Added support for map comprehensions
- Added USB CDC port drivers for ESP32, RP2, and STM32 platforms
- Added a Linux `gpio` driver for the generic_unix port (in `avm_unix`) using sysfs
- Added `console:print_err/1` to write to standard error
- Added support for `process_info/1` and `process_info/2` with list argument
- Added `erlang:term_to_binary/2`, `erlang:is_builtin/3` and `erlang:bitstring_to_list/1`
- Added `lists:mapfoldr/3`
- Added `emscripten:run_script_tracked/1` and `emscripten:get_tracked/2` to hold handles to
  JavaScript values from Erlang, tying the JavaScript value lifetime to the Erlang term lifetime.
  The emscripten module object gained `trackedObjectsMap`, `nextTrackedObjectKey()` and the
  `onRunTrackedJs`, `onGetTrackedObjects` and `onTrackedObjectDelete` hooks, which embedders may
  override to customize what tracking means
- Added `string:to_integer/1`
- Added `Esp.ADC` Elixir module with the low level ADC NIFs (`init/0`, `deinit/1`,
  `acquire/4`, `release_channel/1` and `sample/3`), which were registered natively but had
  no Elixir source
- Added `LEDC.fade_stop/2`, `LEDC.set_duty_and_update/4`, `LEDC.set_fade_step_and_start/6`,
  `LEDC.set_fade_time_and_start/5` and `GPIO.set_function/2`, which were registered natively
  but missing from the Elixir modules
- Added a `supported_api` build target that generates `funcs.txt` and `instructions.txt`,
  describing the functions and the BEAM instructions supported by the configured build
- Added a `check-native-stubs` build target, run in CI, that verifies every function
  registered in `bifs.gperf` or `nifs.gperf` has a matching Erlang export
- Added a `hex_package` build target that builds the `atomvm` Hex package, published on
  hex.pm by CI when a release is tagged, so that build tools can check a project against
  the AtomVM release it targets

### Changed
- `erlang:process_info/2` now accepts only pids of local processes, as Erlang/OTP does:
  calling it with a port now raises `badarg` (previous versions accepted any id-carrying
  term, so it could be used to read port information; there is no `erlang:port_info/2`
  in AtomVM yet to migrate such code to)
- Updated network type db() to dbm() to reflect the actual representation of the type
- Use ES6 modules for emscripten port, using .mjs suffix
- `ahttp_client` now returns `{error, {parser, incomplete_response}}` when a socket closes mid-response
  (previously silently reported `closed`); `ssl_closed` messages are also handled
- `ahttp_client` now returns `{error, {parser, {conflicting_content_length, V}}}` when a response
  carries differing `Content-Length` values (previously silently accepted the last one),
  per RFC 9112 §6.3
- `ahttp_client` now emits a `done` event for responses with `Content-Length: 0` (previously
  the parser stayed in `body` state forever, hanging passive callers and misflagging legitimate
  close as `incomplete_response`)
- `ahttp_client` now discards bytes past `Content-Length` and transitions to `done` (previously
  emitted the excess as body data and stalled the parser when the socket delivered more than
  the promised byte count)
- `ahttp_client` now caps parsed status, header and chunk-size lines at 16 KiB (`?MAX_LINE_SIZE`);
  longer lines return `{error, {parser, {line_too_long, Prefix}}}` with the first 128 bytes of
  the offending line. Callers whose upstream servers emit unusually large headers must account
  for this limit
- Replaced the `exavmlib` `Protocol` module with a small runtime shim (only `Protocol.__concat__/2`),
  saving ~31 KB of flash. ExAtomVM uses precompiled, unconsolidated protocols and continue to function normally at runtime.
- Deprecated the C macro `REF_SIZE`: use `TERM_BOXED_REFERENCE_SHORT_SIZE` for references built
  from ref ticks, `TERM_BOXED_REFERENCE_PROCESS_SIZE` for process references (aliases), or
  `TERM_BOXED_REFERENCE_MAX_SIZE` to fit any reference. `REF_SIZE` still expands to the short
  reference size, but now emits a compiler warning
- On ESP32 platform, when starting wifi as a station (client), disable wifi power save so TCP servers are reachable

### Removed
- Removed `ahttp_client` support for obsolete line folding (RFC 9112 §5.2); folded header and
  trailer lines now return `{error, {parser, deprecated_obs_fold}}`, and the
  `header_continuation` / `trailer_header_continuation` response events are no longer emitted

### Fixed
- Fixed generic_unix and emscripten builds with `AVM_DISABLE_SMP=ON` and task drivers enabled
- Fixed `supervisor` starting a child from a specification carried in a message, letting any
  process make a supervisor call an arbitrary function
- Fixed `supervisor` leaving children unrestarted when a message reached it during a
  `one_for_all` restart or before a failed restart was retried
- Route `io:put_chars(standard_error, ...)` and `io:format(standard_error, ...)` to stderr instead
  of aliasing them to standard_io (diagnostics no longer pollute an escript's stdout)
- Stop using deprecated `term_from_int32` on STM32 platform
- Stop using deprecated `term_from_int32` on RP2 platform
- Stop using deprecated `term_from_int32` on ESP32 platform
- Fixed improper cast of ESP32 `event_data` for `WIFI_EVENT_AP_STA(DIS)CONNECTED` events
- Fixed ESP32 SNTP synchronization events posting only a pointer-sized payload instead of the
  full `timeval`, so `{sntp_sync, {Sec, USec}}` now includes both timestamp fields
- `erlang:system_info(system_architecture)` now reports normalized `arch-vendor-os` strings
- Fixed `ahttp_client` crash on non-numeric or negative `Content-Length` values
- Fixed `ahttp_client` crash on headers with empty or all-whitespace values
- Fixed a bug in `supervisor` handling of failing child
- Fixed two bugs related to closing fds in `atomvm:subprocess/4`
- Fixed `message_queue_len` (as reported by `erlang:process_info/2`): unprocessed signals,
  such as monitor or unlink requests, were counted as queued messages
- Fixed a process hanging forever after catching an exception raised asynchronously by a
  trapping BIF: the trap flag was left set, so the process parked at the next scheduling
  point and never ran again
- Fixed `erlang:localtime/1` memory leak, use-after-free, and TZ restore bugs on newlib/picolibc
- Fixed ESP32 I2C driver resource leaks, half-closed state, and close-during-transmission errors
- Fixed several underallocation issues that could trigger data corruption on `binary:replace`, `zlib:compress` and bsd socket recv code.
- Fixed a bug where `catch` would raise on regular atom results
- Fixed ESP32 socket driver holding the global socket-list lock across blocking TCP connects, leaking the port on connect failure, losing concurrent `accept` waiters, leaking `netbuf` on receive error paths, and a recycled-`netconn` race between socket close and the event handler
- Fixed generic_unix TCP server sockets performing an abortive close that could truncate replies awaiting ack
- Fixed a JIT crash (`EXC_BAD_ACCESS`/SIGBUS) on Apple Silicon
- Fixed the ESP32 event poller re-blocking after running a listener, which could delay a process
  readied by a driver (e.g. an active-mode socket message) until the next event or timer tick
- Fixed `term_from_resource` failing to compile from C++
- Fixed a bug where negative or oversized segment sizes were not rejected in binary matching
- Fixed the `network` mdns configuration to read the documented `host` key; the previously
  required, undocumented `hostname` key is still accepted
- Fixed `term_is_uint32` accepting big integers whose low 64 bits are within range on 32-bit
  builds, which made `erlang:crc32/2`, `erlang:crc32_combine/3` and `crypto:pbkdf2_hmac/5`
  silently truncate huge integer arguments instead of raising `badarg`
- Fixed a bug where bigints were not normalized, yielding equality errors
- Fixed `esp_adc:sample/2,3` answering a bare atom such as `timeout` on a read failure, where
  every other ADC function and its own documentation answer `{error, Reason}`
- Fixed Elixir `map.field` raising `undef` instead of `KeyError` or `BadMapError` when the key is
  missing or the term is not a map, and the deprecated `map.field()` form raising `undef` always,
  by adding the `elixir_erl_pass` runtime helpers that compiled Elixir code calls
- Fixed `maps:from_keys/2` (and `sets:from_list/1`, which is built on top of it) not
  deduplicating structurally equal but separately-allocated boxed terms, such as tuples

## [0.7.0-alpha.1] - 2026-04-06

### Added
- Added `json` module to estdlib, compatible with Erlang/OTP `json` API
- Added `Keyword.put_new/3` to exavmlib
- Added `JSON` module to exavmlib (Elixir wrapper for estdlib `json`)
- Added `erlang:node/1` BIF
- Added `erts_internal:cmp_term/2`
- Added `short` option to `erlang:float_to_binary/2` and `erlang:float_to_list/2`
- Added generic unix support for uart using POSIX nifs
- Added RISC-V 64-bit (RV64IMAC) JIT backend
- Added arm32 JIT backend
- Added DWARF debug information support for JIT-compiled code
- Added I2C and SPI APIs to rp2 platform
- Added `code:get_object_code/1`
- Added `erlang:display_string/1` and `erlang:display_string/2`
- Added Thumb-2 support to armv6m JIT backend, optimizing code for ARMv7-M and later cores
- Added support for `binary:split/2,3` list patterns and `trim` / `trim_all` options
- Added `timer:send_after/2`, `timer:send_after/3` and `timer:apply_after/4`

### Changed
- ~10% binary size reduction by rewriting module loading logic
- `erlang:float_to_binary/2` and `erlang:float_to_list/2` now accept `{decimals, 0..253}` and `{scientific, 0..249}`
- `erlang:binary_to_float/1` and `erlang:list_to_float/1` now use locale-independent parsing and
strict format validation
- ESP32: the `boot.avm` partition for Erlang-only images has been increased from 256KB to 512KB,
matching the Elixir partition layout. The `main.avm` offset is now `0x250000` for all images
(previously `0x210000` for Erlang-only).

### Fixed
- Fixed `erlang:cancel_timer/1` return type spec and documentation to match OTP
- Fixed map type ordering in term comparison to match OTP specification (maps should order between tuples and nil)
- Fixed a bug in `bs_match` `get_tail` logic that occurred with OTP26-compiled beams
- Fixed locale-dependent decimal separator in `erlang:float_to_binary` and `erlang:float_to_list`
- Fixed `erlang:binary_to_float/1` and `erlang:list_to_float/1` returning `inf` for overflow instead
of raising `badarg`
- Fixed `erlang:raise/3` with a built stacktrace causing an assertion failure when the re-raised
exception passes through a non-matching catch clause

### Removed
- Removed support for OTP versions < 26
- Removed old `json_encoder` module (now standard Erlang/OTP `json` module is available)

## [0.7.0-alpha.0] - 2026-03-20

### Added
- Added a limited implementation of the OTP `ets` interface
- Added `code:all_loaded/0` and `code:all_available/0`
- Added `erlang:loaded/0`
- Added `erlang:split_binary/2`
- Added `inet:getaddr/2`
- Added support for external pids and encoded pids in external terms
- Added support for external refs and encoded refs in external terms
- Introduce ports to represent native processes and added support for external ports and encoded ports in external terms
- Added `atomvm:get_creation/0`, equivalent to `erts_internal:get_creation/0`
- Added menuconfig option for enabling USE_USB_SERIAL, eg. serial over USB for certain ESP32-S2 boards etc.
- Partial support for `erlang:fun_info/2` and `erlang:fun_info/1`
- Added support for `registered_name` in `erlang:process_info/2` and `Process.info/2`
- Added `net:gethostname/0` on platforms with gethostname(3).
- Added `socket:getopt/2`
- Added `supervisor:terminate_child/2`, `supervisor:restart_child/2` and `supervisor:delete_child/2`
- Added support for 'erlang:--/2'.
- Added `esp:partition_read/3`, and documentation for `esp:partition_erase_range/2/3` and `esp:partition_write/3`
- Added support for list insertion in 'ets:insert/2'.
- Support to OTP-28
- Added `atomvm:subprocess/4` to perform pipe/fork/execve on POSIX platforms
- Added `erl_epmd` client implementation to epmd using `socket` module
- Added support for socket asynchronous API for `recv`, `recvfrom` and `accept`.
- Added support for UDP multicast with socket API.
- Added support for `ets:update_counter/3` and `ets:update_counter/4`.
- Added `erlang:+/1`
- Added `lists:append/1` and `lists:append/2`
- Added `erlang:spawn_monitor/1`, `erlang:spawn_monitor/3`
- Added `lists:dropwhile/2`.
- Support for `float/1` BIF.
- Added `erlang:get/0` and `erlang:erase/0`.
- Added `erlang:unique_integer/0` and `erlang:unique_integer/1`
- Added support for 'ets:delete/1'.
- Added `lists:flatmap/2`
- Added `io:fwrite/1,2,3` and `io:format/3` as well as few io functions required by remote shell
- Added `code:is_loaded/1` and `code:which/1`
- Added several `io_lib` functions including `io_lib:fwrite/2` and `io_lib:write_atom/1`
- Added `init:get_argument/1`, `init:get_plain_arguments/0` and `init:notify_when_started/1`
- Added `application:get_env/2`
- Added CodeQL analysis to esp32, stm32, pico, and wasm workflows
- Added Function.ex and Protocol.ex improving Elixir 1.18 support
- Added WiFi support for ESP32P4 via esp-wifi-external for build with ESP-IDF v5.4 and later
- Added Process.link/1 and unlink/1 to Elixir Process.ex
- Added `erlang:module_loaded/1`
- Added `binary:longest_common_prefix/1`
- Added `binary:replace/3`, `binary:replace/4`
- Added `binary:match/2` and `binary:match/3`
- Added `supervisor:which_children/1` and `supervisor:count_children/1`
- Added `monitored_by` in `process_info/2`
- Added mock implementation for `current_stacktrace` in `process_info`
- Added `erlang:list_to_bitstring`
- Reimplemented `lists:keyfind`, `lists:keymember` and `lists:member` as NIFs
- Added `AVM_PRINT_PROCESS_CRASH_DUMPS` option
- Added `lists:ukeysort/2`
- Added support for big integers up to 256-bit (sign + 256-bit magnitude)
- Added support for big integers in `binary_to_term/1` and `term_to_binary/1,2`
- Added `proc_lib`
- Added gen_server support for timeout tuples in callback return actions introduced in OTP-28.
- Added `sys`
- Added `esp:timer_get_time/0`
- Added `esp_dac` module, exposing DAC oneshot mode on ESPs that support it
- Added support for resource managed binaries (`enif_make_resource_binary`)
- Added initial support for ESP32C5 and ESP32C61
- Added `Range:size/1`
- Added missing `ledc` functions for esp32 platform
- Added support for Elixir GenServer and Supervisor.
- Added support for 10 new STM32 families by switching to STM32 official SDK
- Added `network:sta_connect/0,1` and `network:sta_disconnect/0` to ESP32 network driver.
- Added option to set a custom callback for esp32 network driver
`disconnected` events
- Added `network:sta_status/0` to get the current connection state of the sta interface.
- Added ESP32 `-DATOMVM_ELIXIR_SUPPORT=on` configuration option
- Added support for ESP32 development builds to include NVS partition data at build time
- Added missing `inet` functions: `ntoa/1`, `parse_address/1`, `parse_ipv4_address/1`,
`parse_ipv4strict_address/1`
- Added support for new `is_integer/3` BIF, introduced with OTP-29
- Support for OTP-29
- Added `base64:encode/2` and `base64:decode/2` functions, that take in addition also a map with
encoding/decoding options, also Elixir `(url_)encode64`/`(url_)decode64` have been added to `Base`.
- Added `nanosecond` and `native` time unit support to `erlang:system_time/1`, `erlang:monotonic_time/1`, and `calendar:system_time_to_universal_time/2`
- Added `erlang:system_time/0`, `erlang:monotonic_time/0`, and `os:system_time/0,1` NIFs
- Added `filename:join/1` and `filename:split/1`
- Added `crypto:generate_key/2`, `crypto:compute_key/4`, `crypto:sign/4` and `crypto:verify/5`
- Added `crypto:hash_init/1`, `crypto:hash_update/2` and `crypto:hash_final/1`
- Added `crypto:crypto_init/3`, `crypto:crypto_init/4`, `crypto:crypto_update/2` and
`crypto:crypto_final/1`
- Added `crypto:crypto_one_time_aead/6` and `crypto:crypto_one_time_aead/7`
- Added `crypto:pbkdf2_hmac/5` and `crypto:hash_equals/2`
- Added `crypto:mac/4`, `crypto:mac_init/3`, `crypto:mac_update/2`, `crypto:mac_final/1` and
`crypto:mac_finalN/2`
- Added `crypto:info_lib/0`
- Added `erlang:crc32/1`, `erlang:crc32/2` and `erlang:crc32_combine/3`
- Added support for Ed25519 curve when libsodium support is enabled at build time
(`AVM_USE_LIBSODIUM=ON`)
- Added support for `bag` and `duplicate_bag` table types in `ets`
- Added `ets:insert_new/2`, `ets:member/2`, `ets:lookup_element/4`, `ets:delete_object/2`, `ets:take/2`, `ets:update_element/3` and `ets:update_element/4`
- Added POSIX file functions: `atomvm:posix_seek/3`, `atomvm:posix_pread/3`,
`atomvm:posix_pwrite/3`, `atomvm:posix_fsync/1`, `atomvm:posix_ftruncate/2`,
`atomvm:posix_rename/2`, `atomvm:posix_stat/1`, `atomvm:posix_fstat/1`
- Added POSIX directory functions: `atomvm:posix_mkdir/1`, `atomvm:posix_rmdir/1`,

### Changed

- Release images for ESP32 chips are built with ESP-IDF v5.5
- Only support ESP32P4 on ESP-IDF v5.5.2, v5.4.4 and later.
- ESP32: SPI peripheral defaults to `"spi2"` instead of deprecated `hspi`
- Added `zlib:compress/1`
- Entry point now is `init:boot/1` if it exists. It starts the kernel application and calls `start/0` from the
  identified startup module. Users who started kernel application (typically for distribution) must no longer
  do it. Startint `net_kernel` is still required.
- All arithmetic operations (`+`, `-`, `*`, `div`, `rem`, `abs`, etc.) now support integers up to 256-bit
- All bitwise operations (`band`, `bor`, `bxor`, `bnot`, `bsl`, `bsr`) now support integers up to 256-bit
- Float conversion functions now support converting to/from big integers
- `bsl` now properly checks for overflow
- `binary_to_integer/1` no longer accepts binaries such as `<<"0xFF">>` or `<<"  123">>`
- `binary_to_integer` and `list_to_integer` do not raise anymore `overflow` error, they raise
instead `badarg`.
- Resources are now references instead of empty binaries.
- Badarg error return from calling crypto:crypto_one_time with invalid arguments now matches OTP24+.
- When function head doesn't match, function arguments are now in stacktrace
- Function arguments are added to stacktrace also for some NIFs, when one of the arguments is badarg
- Using a custom callback for STA disconnected events in esp32 network driver will stop automatic re-connect,
allowing applications to use scan results or other means to decide when and where to connect.
- ESP32 cmake build options are now also exposed in `idf.py menuconfig`.
- ESP32 Elixir support is determined automatically from the offset of `boot.avm` in the partition
table.
- ESP32 ports now flash a complete working image using the `idf.py flash` task.
- ESP32 platform now uses reproducible builds.
- C API: `externalterm` module was renamed to `external_term` and it has a completely new API

### Fixed

- ESP32: improved sntp sync speed from a cold boot.
- Fixed `gen_server` internal messages to match OTP so it works across erlang distribution
- Utilize reserved `phy_init` partition on ESP32 to store wifi calibration for faster connections.
- Support for zero count in `lists:duplicate/2`.
- packbeam: fix memory leak preventing building with address sanitizer
- Fixed a bug where empty atom could not be created on some platforms, thus breaking receiving a message for a registered process from an OTP node.
- Fix a memory leak in distribution when a BEAM node would monitor a process by name.
- Fix `list_to_integer`, it was likely buggy with integers close to INT64_MAX
- Added missing support for supervisor `one_for_all` strategy.
- Supervisor now honors period and intensity options.
- Fix supervisor crash if a `one_for_one` child fails to restart.
- Fix collision in references created with `make_ref/0` on 32 bits platforms.
- Fixed a bug in `OP_BS_CREATE_BIN`
- Fix re-raise behavior by implementing `erlang:raise/3` 3rd argument support

### Removed
- Removed deprecated `network_fsm`

## [0.6.7] - Unreleased

### Added

- Added `lists:keysort/2`
- Added `lists:merge/2,3`
- [ESP32] Added support to light sleep (`esp:light_sleep/0`) and to GPIO and timer wakeup from
light sleep.

### Fixed

- Fixed a bug where binary matching could fail due to a missing preservation of the matched binary.
- Fixed a bug where `lists:seq/2` wouldn't return the empty list in valid cases.
- bnot operator wasn't supporting boxed integers (integers bigger than 28-bit on 32-bit CPUs, and
bigger than 60-bit on 64-bit CPUs).

### Changed

- lists sort function now use a stable merge sort implementation instead of quick sort

## [0.6.6] - 2025-06-23

### Added

- Added the ability to run beams from the CLI for Generic Unix platform (it was already possible
with nodejs and emscripten)
- Added preliminary support for ESP32P4 (no networking support yet).
- Added memory info in `out_of_memory` crash logs to help developers fix memory issues.
- Added documentation and function specs for uart driver
- Added `uart:read/2` with a timeout parameter.
- Missing `erlang:is_function/2` BIF
- Added `erlang:is_record/2`
- Added ability to set per-interface `dhcp_hostname` on Pico W if present in config.

### Fixed

- Fixed specifications of nifs from `esp_adc` module
- ESP32: fix `gpio:init/1` on GPIO >= 32
- Adding missing check, passing a non numeric argument to a function expecting a floating point
might lead to a crash in certain situations.
- Fixed several bugs in `http_server` (#1366)
- Fixed generic\_unix `socket_driver` to return `{gen_tcp, closed}` when socket is closed on Linux
instead of `{gen_tcp, {recv, 104}}`
- Fixed a memory leak where modules were not properly destroyed when the global context is destroyd
- alisp: fix support to variables that are not binaries or integers.
- Fixed destruction of ssl-related resources
- Fixed corruption when dealing with specific situations that involve more than 16 x registers when
certain VM instructions are used.
- Fixed ESP32 GPIO interrupt trigger `none`
- Fixed an issue where a timeout would occur immediately in a race condition
- Fixed SPI close command
- Added missing lock on socket structure
- Fixed a race condition affecting multi-core MCUs where a timeout would not be properly cleared
- Fixed a double free when esp32 uart driver was closed, yielding an assert abort
- Fixed compilation with latest debian gcc-arm-none-eabi
- Fixed `network:stop/0` on ESP32 so the network can be started again
- Fixed a memory corruption caused by `binary:split/2,3`
- Fixed deadlock in socket code
- Fixed bug in opcode implementation (`select_val`): when selecting a value among many others a
shallow comparison was performed, so it was working just for plain values such as atoms and small
integers
- Fixed support for setting esp32 boot_path in NVS.
- Fixed race conditions in network:start/stop.
- Fixed crash calling network:sta_rssi(), when network not up.
- Fixed error handling when calling `min` and `max` with code compiled before OTP-26: there was a
bug when handling errors from BIFs used as NIFs (when called with `CALL_EXT` and similar opcodes)
- Fixed matching of binaries on unaligned boundaries for code compiled with older versions of OTP
- Added missing out of memory handling in binary_to_atom
- Fixed call to funs such as fun erlang:'not'/1, that make use of BIFs
- Fixed potential crashes or memory leaks caused by a mistake in calculation of reference counts
and a race condition in otp_socket code
- Fixed an out of memory issue by forcing GC to copy data from message fragments
- Fixed a bug where calling repeatedly `process_info` on a stopped process could cause an out of
memory error
- Fixed possible concurrency problems in ESP32 UART driver
- Fixed concurrency and memory leak related to links and monitors
- Fixed issues with parsing of line references for stack traces
- Fixed memory corruption issue with `erlang:make_tuple/2`
- Fix potential use after free with code generated from OTP <= 24
- Fix `is_function/2` guard
- Fixed segfault when calling `lists:reverse/1` (#1600)
- Fixed nif_atomvm_posix_read GC bug
- Fixed `erlang:is_number/1` function, now returns true also for floats
- Fixed unlink protocol and add support for `link/1` on ports
- Do not abort when an out of memory happens while loading a literal value
- Fixed potential memory corruption when handling integer immediates that are stored as boxed
integer (this never happens with integers < 28 bits)
- Correctly set Pico-W unique dhcp hostname when using the default, previously all rp2040 devices
used the same "PicoW" dhcp hostname, causing collisions when multiple rp2040 are on the same
network. (See issue #1094)
- Fixed possible memory corruption when doing binary matching.
- Fixed an issue related to binary matching and more precisely endianness of bit skipping with OTP 25 and lower
- Fixed an issue with `bs_private_append` that shouldn't gc, affecting code compiled with OTP<25
- Fixed a bug where `erlang:setnode/2` would not work with large creation passed by OTP28 epmd on 32bits platforms

### Changed

- ESP32 UART driver no longer aborts because of badargs in configuration, instead raising an error
- ESP32: `v0.6.6` uses esp-idf v5.4.1 for pre-built images and `v5.4.x` is the suggested release
also for custom builds

## [0.6.5] - 2024-10-15

### Added

- ESP32: add a new Elixir release "flavor" with a bigger boot.avm partition that has room for
Elixir standard library modules
- ESP32: `--boot` option to mkimage.sh tool
- Add `erlang:atom_to_binary/1` that is equivalent to `erlang:atom_to_binary(Atom, utf8)`
- Support for Elixir `String.Chars` protocol, now functions such as `Enum.join` are able to take
also non string parameters (e.g. `Enum.join([1, 2], ",")`
- Support for Elixir `Enum.at/3`
- Add support for `is_bitstring/1` construct which is used in Elixir protocols runtime.
- Add support to Elixir `Enumerable` protocol also for `Enum.all?`, `Enum.any?`, `Enum.each`,
`Enum.filter`, `Enum.flat_map`, `Enum.reject`, `Enum.chunk_by` and `Enum.chunk_while`
- Support for `maps:merge_with/3`
- Support for `lists:last/1` and `lists:mapfoldl/3`
- Add support to Elixir for `Process.send/2` `Process.send_after/3/4` and `Process.cancel_timer/1`
- Add support for `handle_continue` callback in `gen_server`
- Support for Elixir `List.Chars` protocol
- Support for `gen_server:start_monitor/3,4`
- Support for `code:ensure_loaded/1`
- Support for `io_lib:latin1_char_list/1`
- Add support to Elixir for `Keyword.split/2`
- Support for `binary:split/3` and `string:find/2,3`
- Support for large tuples (more than 255 elements) in external terms.
- Support for `io:put_chars/2`
- Support for `lists:nthtail/2`
- Support for Elixir `IO.chardata_to_string/1`
- Support for Elixir `List.duplicate/2`
- Support for `binary:copy/1,2`
- Support for directory listing using POSIX APIs: (`atomvm:posix_opendir/1`,
`atomvm:posix_readdir/1`, `atomvm:posix_closedir/1`).
- ESP32: add support for `esp_adc` ADC driver, with Erlang and Elixir examples
- Add handler for ESP32 network driver STA mode `beacon_timeout` (event: 21), see issue
[#1100](https://github.com/atomvm/AtomVM/issues/1100)
- Support for mounting/unmounting storage on ESP32 (such as SD or internal flash) using
`esp:mount/4` and `esp:umount/1`
- Support for `binary_to_integer/2`
- Support for `binary:decode_hex/1` and `binary:encode_hex/1,2`
- Support for Elixir `Base.decode16/2` and `Base.encode16/2`
- Make external term serialize functions available without using `externalterm_to_binary` so terms
can be written directly to a buffer.
- Support for `erlang:list_to_integer/2`
- Add `externalterm_to_term_copy` that can be safely used from NIFs taking temporary buffers

### Changed

- ESP32: Elixir library is not shipped anymore with `esp32boot.avm`. Use `elixir_esp32boot.avm`
instead
- `Enum.find_index` and `Enum.find_value` support Enumerable and not just lists
- Install AtomVM libraries source code and binaries for better dialyzer integration
- Made the `device_config` properties list in `spi:open/1` optional (defaults to `[]`), so you can use the function with only a `bus_config`

### Fixed

- ESP32: content of `boot.avm` partition is not truncated anymore
- ESP32: `Fixed gpio:set_int` to accept any pin, not only pin 2
- Fix memory corruption in `unicode:characters_to_binary`
- Fix handling of large literal indexes and large extended literal indexes
- `unicode:characters_to_list`: fixed bogus out_of_memory error on some platforms such as ESP32
- Fix crash in Elixir library when doing `inspect(:atom)`
- General inspect() compliance with Elixir behavior (but there are still some minor differences)
- Fix several uses of free on prevously released memory on ESP32, under certain error condition using
`network:start/1`, that would lead to a hard crash of the VM.
- Fix a bug in ESP32 network driver where the low level driver was not being stopped and resoureces were not freed
when `network:stop/0` was used, see issue [#643](https://github.com/atomvm/AtomVM/issues/643)
- `uart:open/1,2` now works with uppercase peripheral names

## [0.6.4] - 2024-08-18

### Added

- Implement `gpio:init/1` on esp32 to initialize pins for GPIO usage, which some pins
require depending on default function and bootloader code
- Implement missing opcode 161 (raw_raise), that looks more likely to be generated with Elixir code
- Support for Elixir `Map.replace/3` and `Map.replace!/3`
- Support for Elixir `Kernel.struct` and `Kernel.struct!`
- Support for Elixir `IO.iodata_to_binary/1`
- Support for Elixir exceptions: `Exception` module and the other error related modules such as
`ArgumentError`, `UndefinedFunctionError`, etc...
- Support for Elixir `Enumerable` and `Collectable` protocol
- Support for Elixir `Enum` functions: `split_with`, `join`, `map_join`, `into`, `reverse`,
`slice` and `to_list`
- Support for Elixir `MapSet` module
- Support for Elixir `Range` module
- Support for Elixir `Kernel.min` and `Kernel.max`
- Support (as stub) for `erlang:error/3` (that is required from Elixir code)

## [0.6.3] - 2024-07-20

### Added

- Simple http client, that can be used for different use case such as downloading OTA updates
- Elixir support for `Keyword.merge` `Keyword.take` `Keyword.pop(!)` `Keyword.keyword?` `Keyword.has_key?` functions.
- Support for ESP32-H2
- lists:keytake/3 implemented.
- Support for setting channel used by network driver wifi access point.
- Support for `maps:iterator/2` and `~kp` with `io_lib:format/2` that were introduced with OTP26.
- Support for `erlang:apply/2`
- Support for `lists:keystore/4`
- Support for `erlang:size/1` bif
- Support for USB serial output on ESP32 (needs to be manually enabled)
- Support for `lists:filtermap/2`
- Support for standard library `queue` module
- Support for `maps:from_keys/2` NIF
- Support for standard library `sets` module

### Changed

- ESP32 network driver messages for event 40 (home channel change events) are now suppressed, but the
details for the channel changes can be observed in the console log if "debug" level logging is enabled
in ESP-IDF Kconfig options.
- Default size of ESP32 RTC slow memory from 4086 to 4096, except on ESP32-H2 where it's 3072
- Update `byte_size/1` and `bit_size/1` to implement OTP27 match context reuse optimization OTP-18987.

### Fixed

- Fix bug (with code compiled with OTP-21) with binary pattern matching: the fix introduced with
`02411048` was not completely right, and it was converting match context to bogus binaries.
- Fix creation of multiple links for the same process and not removing link at trapped exits.
See issue [#1193](https://github.com/atomvm/AtomVM/issues/1193).
- Fix error that is raised when a function is undefined
- Fix a bug that could yield crashes when functions are sent in messages
- Fix bug where failing guards would corrupt x0 and x1
- Fix a memory leak when raising out of memory error while executing PUT_MAP_ASSOC instruction

## [0.6.2] - 25-05-2024

### Added

- Support for DragonFly BSD (generic\_unix platform).
- Added guards `is_even` and `is_odd` to the `Integer` module
- Add a number of functions to proplists module, such as `delete/2`, `from/to_map/1`, etc...
- Add `esp:deep_sleep_enable_gpio_wakeup/2` to allow wakeup from deep sleep for ESP32C3 and ESP32C6.
- Obtain RSSI of the current connection with `network:sta_rssi/0` on ESP32.
- Pico-W support for `network:sta_rssi/0`.
- Add support to ESP32C2

### Fixed

- Fix invalid read after free in ssl code, see also issue
[#1115](https://github.com/atomvm/AtomVM/issues/1115).
- Fix semantic of `ssl:recv(Socket, 0)` to return all available bytes, matching what OTP does.
- Fix `binary` option handling in `ssl:connect/3` so `binary` can be used instead of
`{binary, true}`.
- Fix scheduling of trapped process that were wrongly immediately rescheduled before being signaled.
- Fix `gen_tcp` and `ssl` types.
- Fix documentation and specification of `esp:sleep_enable_ext0_wakeup/2` and `esp:sleep_enable_ext1_wakeup/2`.

### Changed
- Stacktraces are included by default on Pico devices.
- Changed ssl default from `{active, false}` to `{active, true}` in order to have same behavior as
OTP. Since active mode is not supported right now, `active` must be explicitly set to false:
`ssl:connect(..., ..., [{active, false}, ...])`, otherwise it will crash.

## [0.6.1] - 2024-04-17

### Added

- Added experimental optimized GC mode that makes use of C realloc instead of copying data around,
it can be enabled with `-DENABLE_REALLOC_GC=On`.

### Fixed

- Fix bug in `erlang:ref_to_list/1` and `erlang:display/1`: the unique integer was truncated on some
32-bit architectures
- Stop hardcoding `erl_eval` as module name in both display and fun_to_list
- Correctly display and convert to list funs such as `fun m:f/a`
- Fixed bug in STM32 cmake that could cause builds with multiple jobs to fail due to incorrect artifact dependency
- Fix crash on macOS due to missing call to `psa_crypto_init` for TLS 1.3
- Fix crypto test on rp2040

## [0.6.0] - 2024-03-05

### Fixed

- Fix a bug that broke sockets on ESP32-C3 and other single core ESP32 devices, that may also
cause other issues. The bug has been introduced with messages from tasks change between beta.1
and rc.0
- Fixed several issues related to Esp32 socket_driver that made it unreliable, especially with
single core MCUs

## [0.6.0-rc.0] - 2024-03-03

### Added

- `BOOTLOADER_OFFSET` for all current Esp32 models.
- Added API to send messages from FreeRTOS tasks or pthreads, typically to
easily support integration with Esp32 callbacks

### Fixed

- `BOOTLOADER_OFFSET` was incorrect for Esp32-C6 and Esp32-S2.
- Fixed a bug that would fail to set DHCP hostname in STA+AP mode on all ESP32 platforms.
- ESP32-S3: crash in network driver caused by a smaller stack size for scheduler threads, when
calling `esp_wifi_init()`. See also issue [#1059](https://github.com/atomvm/AtomVM/issues/1059).
- Fixed Esp32 network driver on non-SMP builds
- ESP32: fixed bug in `gpio:stop/0` and `gpio:close/1` that would cause the VM to crash.

## [0.6.0-beta.1] - 2024-02-28

### Added

- Support for utf8 encoding to `*_to_atom` and `atom_to_*` functions
- `binary_to_atom/1` and `atom_to_binary/1` that default to utf8 (they were introduced with OTP23)
- Added Pico cmake option `AVM_WAIT_BOOTSEL_ON_EXIT` (default `ON`) to allow tools to use automated `BOOTSEL` mode after main application exits
- Use UTF-8 encoding for atoms when using `erlang:term_to_binary/1`, in conformance with OTP-26
- Pico: Wait for USB serial connection `cmake` configuration option `AVM_USB_WAIT_SECONDS` added with 20 second default.
- Support for code that makes use of more than 16 live registers, such as functions with > 16
parameters and complex pattern matchings.

### Fixed

- ESP32: fix i2c_driver_acquire and i2c_driver_release functions, that were working only once.
- Sending messages to registered processes using the `!` operator now works.
- Fixed bug in `OP_SEND` that would accept sending a message to any integer or term without raising an error.
- `binary_to_term` checks atom encoding validity, and fix latin1 support (when non-ASCII chars are
used)
- ESP32: fixed bug in `gpio:set_pin_mode/2` and `gpio:set_direction/3` that would accept any atom for the mode parameter without an error.
- ESP32: GPIO driver fix bug that would accept invalid `pull` direction, and silently set `pull` direction to `floating` without issuing an error.
- ESP32: fixed bug in gpio driver that would accept invalid pin numbers (either negative, or too large)
- RP2040: fixed bug in `gpio:set_pin_pull/2` that would accept any parameter as a valid `pull` mode.
- Support to function with 10 or more parameters
- Very unlikely but possible corruption caused by generated code that uses 16 live registers

### Changed

- `binary_to_atom/2` validates utf8 strings
- `*_to_atom` and `atom_to_*` properly convert latin1 (not just ASCII) to utf8 and viceversa
- ESP32: use esp-idf v5.1.3 for building release binaries

## [0.6.0-beta.0] - 2024-02-08

### Added
- Added `esp:get_default_mac/0` for retrieving the default MAC address on ESP32.
- Added support for `pico` and `poci` as an alternative to `mosi` and `miso` for SPI
- ESP32: Added support to SPI peripherals other than hspi and vspi
- Added `gpio:set_int/4`, with the 4th parameter being the pid() or registered name of the process to receive interrupt messages
- Added support for `lists:split/2`
- Added ESP32 API for allowing coexistence of native and Erlang I2C drivers

### Changed

- Shorten SPI config options, such as `sclk_io_num` -> `sclk`
- Shorten I2C config options, such as `scl_io_num` -> `scl`
- Shorten UART config options, such as `tx_pin` -> `tx`
- Introduced support to non-integer peripheral names, `"i2c0"`, `"uart1"` (instead of just `0` and
- `1`, which now they are deprecated)
- New atom table, which uses less memory, has improved performances and better code.
- SPI: when gpio number is not provided for `miso` or `mosi` default to disabled
- Change port call tuple format to the same format as gen_server, so casts can be supported too

### Fixed

- Fix several missing memory allocation checks in libAtomVM.
- Fixed a possible memory leak in libAtomVM/module.c `module_destroy`.
- Fix possibile bug in random number generator on ESP32 and RPi2040
- Fixed interpretation of live for opcodes, thus altering GC semantics for nifs. See also [UPDATING](UPDATING.md).

## [0.6.0-alpha.2] - 2023-12-10

### Fixed

- Fixed a bug where guards would raise exceptions instead of just being false
- Fixed support for big endian CPUs (such as some MIPS CPUs).
- Fixed STM32 not aborting when `AVM_ABORT()` is used
- Fixed a bug that would leave the STM32 trapped in a loop on hard faults, rather than aborting
- Fixed a bug that would make the VM to loop and failing to process selected fds on Linux
- Fixed classes of exceptions in estdlib.
- Fixed STM32 code that was hard coded to the default target device, now configured based on the `cmake -DDEVICE=` parameter
- Fixed hard fault on STM32 durung malloc on boards with more than one bank of sram
- Fixed invalid src_clk error on ESP-IDF >= 5.0
- Fixed changed default to `AVM_USE_32BIT_FLOAT=on` for STM32 platform to enable use of single precision hardware FPU on F4/F7 devices.
- Fixed a bug where emscripten `register_*_callback/1` functions would use x[1] as second argument
- Fixed precision of integers used with timers which could yield to halts and wait times smaller than expected
- Add support for ESP32-C6

### Changed

- Crypto functions on generic_unix platform now rely on MbedTLS instead of OpenSSL
- Platform function providing time used by timers was changed from `sys_monotonic_millis` to `sys_monotonic_time_u64`, `sys_monotonic_time_u64_to_ms` and `sys_monotonic_time_ms_to_u64`.
- Implement `atomvm:random/0` and `atomvm:rand_bytes/1` on top of `crypto:strong_rand_bytes/1` on
  generic_unix, ESP32 and RP2040 platforms.
- Performance improvements

### Added

- Added support for the OTP `socket` interface.
- Enhancd performance of STM32 by enabling flash cache and i-cache with branch prediction.
- Added cmake configuration option `AVM_CONFIG_REBOOT_ON_NOT_OK` for STM32
- New gpio driver for STM32 with nif and port support for read and write functions.
- Added support for interrupts to STM32 GPIO port driver.
- Added suppoprt for PicoW extra gpio pins (led) to the gpio driver.
- Added support for `net:getaddrinfo/1,2`
- Added minimal support for the OTP `ssl` interface.
- Added support for `crypto:one_time/4,5` on Unix and Pico as well as for `crypto:hash/2` on Pico
- Added ability to configure STM32 Nucleo boards onboard UART->USB-COM using the `-DBOARD=nucleo` cmake option
- Added STM32 cmake option `-DAVM_CFG_CONSOLE=` to select a different uart peripheral for the system console
- Added `crypto:strong_rand_bytes/1` using Mbed-TLS (only on generic_unix, ESP32 and RP2040
  platforms)
- Added support for setting the default receive buffer size for sockets via `socket:setopt/3`
- Added support for pattern matching binaries containing 32 and 64 bit floating point values, but
  only when aligned to byte boundaries (e.g. `<<0:4, F:32/float>> = Bin` is not supported).
- Added experimental backend to `get_tcp` and `get_udp` based on the new `socket` interface
- Added API for managing ESP32 watchdog (only on `esp-idf` >= v5.x)

### Removed

- OpenSSL support, Mbed-TLS is required instead.

## [0.6.0-alpha.1] - 2023-10-09

### Added

- Added erlang:spawn_link/1,3
- Added erlang:exit/2
- Added links to process_info/2
- Added lists:usort/1,2
- Added missing documentation and specifications for available nifs
- Added configurable logging macros to stm32 platform
- Added support for ULP wakeup on ESP32
- Added heap growth strategies as a fine-tuning option to `spawn_opt/2,4`
- Added `crypto:crypto_one_time/4,5` on ESP32
- Improved nif and port support on STM32
- Added support for `atomvm:posix_clock_settime/2`
- Added support for creations of binaries with unaligned strings
- Added `-h` and `-v` flags to generic_unix AtomVM command
- Removed support to ESP32 NVS from network module in order to make it generic. See also [UPDATING](UPDATING.md).
- Added initial support for Pico-W: on-board LED, Wifi (STA and AP modes).

### Changed

- Changed offset of atomvmlib and of program on Pico. See also [UPDATING](UPDATING.md).

### Fixed

- Fixed incorrect exit reason for exceptions of class exit
- Fixed several incorrect type specifications
- Fixed `esp:nvs_set_binary` functions.
- Fixed `monotonic_time/1` and `system_time/1` functions for Raspberry Pi Pico
- Fixed race conditions in atoms table.
- Fixed a bug in the STM32 port that caused the final result to never be returned.
- Fix bug when building a binary using a 64-bit integer on a 32-bit CPU.
- Fix (using 'auto' option)  SPI on ESP32 models other than ESP32, such as ESP32S2, ESP32C3, ...

## [0.6.0-alpha.0] - 2023-08-13

### Added

- Added the ability to specify the HSPI or VSPI ESP32 hardware interfaces when initializing the
  SPI Bus.
- Added support for the `spi:close/1` function.
- Added `AVM_VERBOSE_ABORT` CMake define, which when set to on, will print the C module and line
  number when a VM abort occurs.  This define is off by default.
- Added `spi:write/3` and `spi:write_read/3` functions to support generalized SPI transactions
  and arbitrary-length reads and writes from SPI devices.
- Added support for building ESP32 port with all currently supported versions of Espressif ESP-IDF,
  version 4.1.x through 4.4.x.
- Added support for `controlling_process/2` in `gen_udp` and `gen_tcp` modules.
- Added ability to get the atomvm version via `erlang:system_info`.
- Added `erlang:is_boolean/1` Bif.
- Added support for `esp:partition_erase_range/2`
- Added support for `i2c:close/1`
- Added support for `erlang:unregister/1`
- Added Elixir ESP32 LEDC driver and example
- Added support for `uart:close/1`
- Added Bitwise support for Elixir
- Added support for esp32-s2, esp32-s3, and esp32-c3 chips.
- Added Elixir I2C driver and example
- Added the ability to specify the I2C port
- Added support for the OTP `math` module
- Added support for `erlang:integer_to_list/2` and `erlang:integer_to_binary/2`
- Added functions `esp:sleep_enable_ext0_wakeup/2` and `esp:sleep_enable_ext1_wakeup/2.`
- Added support for FP opcodes 94-102 thus removing the need for `AVM_DISABLE_FP=On` with OTP-22+
- Added support for stacktraces
- Added support for `utf-8`, `utf-16`, and `utf-32` bit syntax modifiers (put and match)
- Added support for Erlang `gpio:close/1` and Elixir `GPIO.close/1` for ESP32
- Added support for the Erlang `gen_event` module
- Added `start_link` support for the `network` module
- Added support for `erlang:monotonic_time/1`
- Added `start_link` support for the `gen_statem` module
- Added support for serializing floats in erlang external term encoding
- Added support for the `SMALL_BIG_EXT` erlang external term encoding
- Added support for `erlang:memory(binary)`
- Added support for callbacks on SNTP updates
- Multithreading support (SMP)
- Added support for code:load_abs/1, code:load_binary/3
- Added support for loading / closing AVMPacks at runtime
- Added support for ESP-IDF v5.x
- Added support for `calendar:system_time_to_universal_time/2`
- Added support for `calendar:datetime_to_gregorian_seconds/1`
- Added support for Raspberry Pi Pico
- Added support for nodejs with Wasm
- Added support for a subset of the OTP logger interface
- Added `esp:partition_list/0` function
- Added `esp:nvs_fetch_binary/2` and `nvs_put_binary/3` functions (`esp:nvs_set_binary` and
functions that default to `?ATOMVM_NVS_NS` are deprecated now).
- Added most format possibilities to `io:format/2` and `io_lib:format/2`
- Added `unicode` module with `characters_to_list/1,2` and `characters_to_binary/1,2,3` functions
- Added support for `crypto:hash/2` (ESP32 and generic_unix with openssl)

### Fixed
- Fixed issue with formatting integers with io:format() on STM32 platform
- Fixed a bug in the order of child initialization in the `supervisor` module
- Fixed a bug in the evaluation of `receive ... after infinity -> ...` expressions
- Fixed a bug in when putting integers in bit syntax with integer field sizes
- Fixed numerous bugs in memory allocations that could crash the VM
- Fixed SNTP support that had been broken in IDF 4.x builds
- Fixed `erlang:send/2` not sending to registered name
- Fixed sign of `binary:at/2`, `binary:first/1` and `binary:last/1` results

### Breaking Changes

> IMPORTANT: These changes are incompatible with previous releases of AtomVM.

- Changed the configuration model of the SPI driver, in order to allow for multiple "follower"
  devices to be attached to the same SPI Bus.
- Changed the return value from `erlang:system_info(esp32_chip_info)` from a tuple to a map, with
additional information.
- Changed the return type of the `network:start` function to return the tuple `{ok, Pid}` on a
successful call, instead of the bare atom `ok`.  Applications that use `network:start` and
check the return value will need to be modified.
- The return type of `i2c:read_bytes` has changed from returning just a binary to
returning the tuple `{ok, Binary}` when successful.
- The return type of many `i2c` operations under error conditions has changed from
`error` to `{error, Reason}`, for improved diagnostics.
- The eavmlib logger interface has been removed

### Removed
- ESP-IDF v3.x support.

## [0.5.1] - Unreleased
### Added
- New function for atom comparison, useful when writing 3rd party components.
- New function for translating an atom term to an int value, according to a given translation table.
  This function can be used for translating an atom term to an enum const before doing a switch.
- New no-op `ATOM_STR(...)` macro for avoiding issues with clang-format.
- [ESP32] `REGISTER_PORT_DRIVER` for registering additional port drivers without editing any
  source file. This allows adding new components by just copying them to the components directory.
- [ESP32] `REGISTER_NIF_COLLECTION` for registering additional NIFs sets without editing any
  source file. This allows adding new NIFs by just copying them to the components directory.
- New function for getting a map or proplist value using an atom string without poluting the atom
  table.

### Fixed
- Fix `gen_statem`: Cancel outstanding timers during state transitions in
  order to prevent spurious timeout messages from being sent to `gen_statem`
  process.
- Fix missing Elixir libraries: examvlib was not packed into atomvmlib.avm
- Fix `bs_context_to_binary`: match offset wasn't used, leading in certain situations to infinite loops
  while matching binaries.
- Fix how `start` option was handled from `bs_restore2` instruction: last saved match offset was
  used instead of match starting offset, causing some bytes being skipped.
- Fix another potential bug when doing pattern matching using code compiled with OTP 21.
- [ESP32] [UART]: Allow using different pins for rx, tx, cts and rts.
- [ESP32] [UART]: Replace custom UART handling with esp-idf UART event queues, hence other UARTs
  than UART0 are supported, with better performances and stability.
- Fix binaries concat (`bs_append` instruction) that was adding some extra zeroes at the end of
  built binaries.
- Fixed a bug in `gen_tcp` that prevents an accepting socket from inheriting settings on the listening socket.
- Fixed a bug in packing and unpacking integers into and from binaries when the
  bit length is not a multiple of 8.
- Fixed `esp:deep_sleep/1` that did not accept values above 31 minutes.
- Fixed a bug that could cause processes to hang indefinitely when calling ports that have terminated.
- Fixed potential VM crash when parsing external terms.
- Fixed the enforcement of `min_free_space` process option.

## [0.5.0] - 2022-03-22
