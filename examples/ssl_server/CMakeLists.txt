#
# This file is part of AtomVM.
#
# Copyright 2026 Winford <winford@object.stream>
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#    http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.
#
# SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
#

project(ssl_server)

include(BuildErlang)

# This example needs server-side TLS
if (NOT SERVER_TLS_ENABLE)
    message(STATUS "SERVER_TLS_ENABLE is OFF: the ssl_server example is not built")
    return()
endif()

# Compile the main module
add_custom_command(
    OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/ssl_server.beam
    COMMAND erlc +debug_info -I ${CMAKE_SOURCE_DIR}/libs/include ${CMAKE_CURRENT_SOURCE_DIR}/ssl_server.erl
    DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/ssl_server.erl
    COMMENT "Compiling ssl_server.erl"
    VERBATIM
)

# The certificate and the key are the ones of the TLS tests.  They are copied
# under ssl_server/priv/certs/, the name their entries must have in the AVM
# file to be read with atomvm:read_priv/2.
set(SSL_SERVER_PRIV_DIR ${CMAKE_CURRENT_BINARY_DIR}/ssl_server/priv/certs)
file(MAKE_DIRECTORY ${SSL_SERVER_PRIV_DIR})
configure_file(${CMAKE_SOURCE_DIR}/tests/certs/server.pem ${SSL_SERVER_PRIV_DIR}/server.pem COPYONLY)
configure_file(${CMAKE_SOURCE_DIR}/tests/certs/server_key.pem ${SSL_SERVER_PRIV_DIR}/server_key.pem COPYONLY)

set(SSL_SERVER_LIBRARIES
    ${CMAKE_BINARY_DIR}/libs/estdlib/src/estdlib.avm
    ${CMAKE_BINARY_DIR}/libs/eavmlib/src/eavmlib.avm
)

# Pack the runnable AVM from the build directory, so that the relative paths of
# the certificate and the key keep the names of their entries.
add_custom_command(
    OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/ssl_server.avm
    COMMAND ${CMAKE_BINARY_DIR}/tools/packbeam/packbeam create
        -s ssl_server
        ${CMAKE_CURRENT_BINARY_DIR}/ssl_server.avm
        ${CMAKE_CURRENT_BINARY_DIR}/ssl_server.beam
        ${SSL_SERVER_LIBRARIES}
        ssl_server/priv/certs/server.pem
        ssl_server/priv/certs/server_key.pem
    WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
    DEPENDS
        ${CMAKE_CURRENT_BINARY_DIR}/ssl_server.beam
        ${SSL_SERVER_LIBRARIES}
        estdlib
        eavmlib
        ${SSL_SERVER_PRIV_DIR}/server.pem
        ${SSL_SERVER_PRIV_DIR}/server_key.pem
        PackBEAM
    COMMENT "Packing runnable ssl_server.avm"
    VERBATIM
)

add_custom_target(
    ssl_server ALL
    DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/ssl_server.avm
)
