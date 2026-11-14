<!---
  Copyright 2023 Davide Bettio <davide@uninstall.it>

  SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
-->

# AtomVM Update Instructions

## v0.6.6 -> Unreleased
- Ports now represent the native processes. Port drivers should return a port (instead of a pid),
by using `term_port_from_local_process_id` instead of `term_from_local_process_id`. Sockets, from
port socket driver, are also represented by a port and some matching code may need to be updated from
`is_pid/1` to `is_port/1`.
- Ports and pids can be registered. Function `globalcontext_get_registered_process` result now is
a term that can be a `port()` or a `pid()`.
- `bsl` (Bitshift left) now checks for overflows, this shouldn't be a practical issue for existing
code, since integers were limited to 64 bits, however make sure to bitmask values before left
bitshifts: e.g. `(16#FFFF band 0xF) bsl 252`.
- `binary_to_integer` and `list_to_integer` do not raise `overflow` error anymore, they instead
raise `badarg` when trying to parse an integer that exceeds 256 bits. Update any relevant error
handling code.
- `erlang:process_info/2` now accepts only pids of local processes, as Erlang/OTP does: calling
it with a port raises `badarg`. Previous versions accepted any id-carrying term, so it could be
used to read port information; there is no `erlang:port_info/2` in AtomVM yet, so such calls
must be removed or guarded when updating.
- ESP32 builds with Elixir support may be configured without making changes to git-tracked files
using `idf.py -DATOMVM_ELIXIR_SUPPORT=on set-target ${CHIP}` instead of copying
partitions-elixir.csv to partitions.csv. This configures the build to use partitions-elixir.csv for
the partition table. The `ATOMVM_ELIXIR_SUPPORT` option will determine which flavor of esp32boot
libraries to include for the `idf.py flash` task and the image assembled by `build/mkimage.sh`.
- ESP32 release builds may be configured with `idf.py -DATOMVM_RELEASE=on set-target ${CHIP}`
rather than copy sdkconfig.release-defaults.in to sdkconfig.defaults.in (which still requires a
`reconfigure` or `set-target` to be run to pick up the changes), this may also be combined with the
`ATOMVM_ELIXIR_SUPPORT` option. For example, an Elixir-supported release build is configured using:
`idf.py -DATOMVM_ELIXIR_SUPPORT=on -DATOMVM_RELEASE=on set-target ${CHIP}`
- `json_encoder` module has been removed, use new (and standard) `json` module. New module uses
standard Erlang/OTP API, that takes maps instead of proplists.
- ESP32: the `boot.avm` partition has been increased from 256KB to 512KB for Erlang-only images.
The `main.avm` offset is now `0x250000` for all images (previously `0x210000` for Erlang-only).
Update flashing offsets in your tooling, build scripts, and `mix.exs` or `rebar.config` if you
were using the `0x210000` offset.
- The emscripten port now uses ES6 modules (`.mjs` suffix). This is a breaking change for
  existing web integrations:
  * Replace `<script async src="AtomVM.js"></script>` with a module script
  * Use `<script type="module">` and `import AtomVM from "AtomVM.mjs"`
  * Instantiate with `const module = await AtomVM({ arguments: [...] })`
  * The old implicit global-script pattern is no longer supported
  * `AtomVM.worker.js` is no longer emitted; only `AtomVM.mjs` and `AtomVM.wasm` are needed
- `io:put_chars(standard_error, ...)` (and `io:format/3`, `io:fwrite/3` targeting
  `standard_error`) now write directly to the OS standard error stream via `console:print_err/1`,
  instead of being routed through the process group leader as an alias for `standard_io`. Code or
  tests that captured `standard_error` output by swapping the group leader must instead redirect
  or intercept the underlying stderr stream, or pass an explicit pid/device.
- With BSD sockets (generic_unix, ESP32), `socket:connect/2` (and so `gen_tcp:connect` with
  `{inet_backend, socket}` and `ssl:connect`) no longer returns `{error, closed}` when the connect
  fails: it returns the reason as OTP does, such as `{error, econnrefused}`, `{error, etimedout}`,
  `{error, ehostunreach}` or `{error, enetunreach}`. On ESP32, a connect with Wi-Fi down returns
  `{error, ehostunreach}`, and a refused port returns `{error, econnreset}` (lwIP reports the RST
  received during the handshake as a reset). Code matching `{error, closed}` after a connect must
  be updated. `{error, closed}` is still returned when the socket is closed by another process
  while the connect is in progress.
- Native records (OTP 29+) require packbeam to preserve the new `Recs` BEAM chunk. Use
  `atomvm_packbeam` 0.8.3 or newer
- Native-record binaries (`RECORD_EXT`) currently decode only if the receiving AtomVM
  instance already has the defining module loaded with a matching `Recs` definition.
  Unlike OTP 29, AtomVM does not yet reconstruct a record definition from the binary
  alone, so cross-node and offline interchange of native records is limited. The on-wire
  format itself is byte-compatible with OTP 29.

## v0.6.4 -> v0.6.5

- ESP32: `esp32boot.avm` doesn't contain anymore Elixir standard library, use instead
`elixir_esp32boot.avm`, or the Elixir release flavor when using an image.
- ESP32: partitioning schema for Elixir flavor is different, so app offset has been changed for
Elixir images. Make sure to use `0x250000` as offset in your mix.exs or when performing manual
flashing.
- ESP32 a bug was discovered in `i2c:write_bytes/2` that has not been fixed yet. Writing bytes
sequentally using `i2c:write_byte/2` still works as a temporary workaround.
- STM32 devices with 512k of flash are not supported in this release, due to lack of
flash space. Support may return in a future release.

## v0.6.0-beta.1 -> v0.6.0-rc.0

- Drivers that send messages from Esp32 callbacks should use new functions
`port_send_message_from_task`, `globalcontext_send_message_from_task` or
`memory_destroy_heap_from_task` instead of `port_send_message`,
`globalcontext_send_message` and `memory_destroy_heap`.

## v0.6.0-alpha.2 -> v0.6.0-beta.0

- Registers are no longer preserved by GC by default when invoking nifs, as part of the fix
of interpretation of the emulator of the live parameter of many opcodes. NIFs may need
to call `memory_ensure_free_with_roots` and pass their arguments are roots, instead of
`memory_ensure_free` or `memory_ensure_free_opt`.
- Port call message tuple format has been changed, hence previous version of the standard library
  cannot be used. **Libraries (or boot .avm file) from latest version must be used**.

## v0.6.0-alpha.0 -> v0.6.0-alpha.1

- **Libraries (or boot .avm file) from latest version must be used**. Standard library from
`v0.6.0-alpha.0` cannot work on top of latest version.
- Address (offset) of programs for Pico was changed from 0x100A0000 to 0x10100000. UF2
binaries need to be rebuilt with the proper offset using `uf2tool`.
- On ESP32, SSID and PSK stored in NVS are no longer read by network module. Applications
must fetch the values and pass them to `network:start/1` or `network:start_link/1`.
- The `lib.avm` partition is no longer supported on ESP32.  If you have been using a
spacialized partitioning of your ESP32 flash (uncommon), AtomVM will no longer try to load
code off this partition name.
