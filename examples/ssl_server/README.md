<!---
  Copyright 2026 Winford <winford@object.stream>

  SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
-->

# TLS Server Example

A minimal TLS server for AtomVM, built on the `ssl` module server API
(`ssl:listen/2`, `ssl:transport_accept/1,2`, `ssl:handshake/1,2,3`).

The server reads its certificate and key from the AVM priv data with
`atomvm:read_priv/2`. Its `CMakeLists.txt` packs `tests/certs/server.pem` and
`tests/certs/server_key.pem` under `ssl_server/priv/certs/` in `ssl_server.avm`.

## Build

This example is built by the generic_unix host build when `SERVER_TLS_ENABLE` is
`ON` (the default on generic_unix):

```bash
# from the AtomVM repository root
cmake -B build && cmake --build build --target ssl_server
```

## Run

```bash
# from the AtomVM repository root
./build/src/AtomVM ./build/examples/ssl_server/ssl_server.avm
```

## Test with openssl

In another terminal, connect to port `8443` and send a line of text. The
included certificate is the self-signed test certificate from `tests/certs/`
(`CN=localhost`); pass `-CAfile tests/certs/server.pem` to verify it:

```bash
openssl s_client -connect localhost:8443 -CAfile tests/certs/server.pem -quiet
```

After you send a line, the server replies with `Hello from TLS server!` and
closes the connection.
