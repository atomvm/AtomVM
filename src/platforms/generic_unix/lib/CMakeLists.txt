#
# This file is part of AtomVM.
#
# Copyright 2018-2020 Fred Dushin <fred@dushin.net>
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

cmake_minimum_required (VERSION 3.13)
project (libAtomVMPlatformGenericUnix)

set(HEADER_FILES
    otp_socket_platform.h
    generic_unix_sys.h
    mapped_file.h
    platform_defaultatoms.def
    platform_defaultatoms.h
    ../../../libAtomVM/otp_net.h
    ../../../libAtomVM/otp_socket.h
)

set(SOURCE_FILES
    otp_socket_platform.c
    mapped_file.c
    platform_defaultatoms.c
    platform_nifs.c
    smp.c
    socket_driver.c
    sys.c
    ../../../libAtomVM/inet.c
    ../../../libAtomVM/otp_net.c
    ../../../libAtomVM/otp_socket.c
)

if(NOT AVM_DISABLE_JIT OR AVM_ENABLE_PRECOMPILED)
    set(HEADER_FILES ${HEADER_FILES}
        jit_stream_mmap.h
    )
    set(SOURCE_FILES ${SOURCE_FILES}
        jit_stream_mmap.c
    )
endif()

set(
    PLATFORM_LIB_SUFFIX
    ${CMAKE_SYSTEM_NAME}-${CMAKE_SYSTEM_PROCESSOR}
)

add_library(libAtomVM${PLATFORM_LIB_SUFFIX} ${SOURCE_FILES} ${HEADER_FILES})
target_compile_features(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC c_std_11)

# Server-side TLS uses the certificate and key parsing of mbedTLS.  It is
# enabled by default on generic_unix, and disabled by default on the embedded
# platforms, where it costs flash and memory.
option(SERVER_TLS_ENABLE "Enable server-side TLS (certificate/key management)" ON)

if (SERVER_TLS_ENABLE)
    target_compile_definitions(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ATOMVM_SERVER_TLS)
endif()

if(CMAKE_COMPILER_IS_GNUCC)
    target_compile_options(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC -Wall -pedantic -Wextra -ggdb)
endif()

include(DefineIfExists)
define_if_function_exists(libAtomVM${PLATFORM_LIB_SUFFIX} signal "signal.h" PRIVATE HAVE_SIGNAL)
define_if_function_exists(libAtomVM${PLATFORM_LIB_SUFFIX} getservbyname "netdb.h" PRIVATE HAVE_SERVBYNAME)
define_if_function_exists(libAtomVM${PLATFORM_LIB_SUFFIX} gethostname "unistd.h" PRIVATE HAVE_GETHOSTNAME)

target_link_libraries(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC libAtomVM)
include_directories(${CMAKE_SOURCE_DIR}/src/platforms/generic_unix/lib)

include(MbedTLS)
if (MbedTLS_FOUND)
    target_link_libraries(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC MbedTLS::mbedtls)
    target_compile_definitions(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ATOMVM_HAS_MBEDTLS)
    target_sources(libAtomVM${PLATFORM_LIB_SUFFIX}
        PRIVATE
        ../../../libAtomVM/otp_crypto.c
        ../../../libAtomVM/otp_crypto.h
        ../../../libAtomVM/otp_ssl.c
        ../../../libAtomVM/otp_ssl.h
    )
    if (MBEDTLS_ROOT_DIR)
        set(CMAKE_REQUIRED_INCLUDES "${MBEDTLS_ROOT_DIR}/include")
    endif()
    include(CheckCSourceCompiles)
    set(CMAKE_REQUIRED_LIBRARIES MbedTLS::mbedcrypto)
    check_c_source_compiles("
        #include <mbedtls/version.h>
        #ifndef MBEDTLS_PSA_CRYPTO_C
        #error PSA Crypto not available
        #endif
        #include <psa/crypto.h>
        int main(void) { psa_crypto_init(); return 0; }
    " HAVE_PSA_CRYPTO)
    unset(CMAKE_REQUIRED_LIBRARIES)
    if (MBEDTLS_ROOT_DIR)
        unset(CMAKE_REQUIRED_INCLUDES)
    endif()
    if (HAVE_PSA_CRYPTO)
        target_compile_definitions(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC HAVE_PSA_CRYPTO)
    endif()
else()
    message("WARNING:  Could NOT find MbedTLS, ssl and crypto modules will not be supported. Install MbedTLS 3.x or try to set MBEDTLS_ROOT_DIR to installation prefix of MbedTLS 2.x")
endif()

if (AVM_USE_LIBSODIUM)
    if (NOT HAVE_PSA_CRYPTO)
        message(FATAL_ERROR "AVM_USE_LIBSODIUM=ON requires MbedTLS with PSA Crypto support (MBEDTLS_PSA_CRYPTO_C). "
            "Either install a MbedTLS build with PSA Crypto enabled or disable AVM_USE_LIBSODIUM.")
    endif()
    find_package(PkgConfig REQUIRED)
    pkg_check_modules(LIBSODIUM REQUIRED libsodium)

    target_include_directories(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ${LIBSODIUM_INCLUDE_DIRS})
    if (AVM_STATIC_LIBSODIUM)
        find_library(LIBSODIUM_STATIC_LIB NAMES libsodium.a
            PATHS ${LIBSODIUM_LIBRARY_DIRS} ${LIBSODIUM_LIBDIR}
            NO_DEFAULT_PATH)
        if (LIBSODIUM_STATIC_LIB STREQUAL "LIBSODIUM_STATIC_LIB-NOTFOUND")
            message(FATAL_ERROR "AVM_STATIC_LIBSODIUM=ON but libsodium.a was not found in ${LIBSODIUM_LIBRARY_DIRS};${LIBSODIUM_LIBDIR}")
        endif()
        message(STATUS "Found static libsodium ${LIBSODIUM_STATIC_LIB}")
        # Link the archive by absolute path so the shared library is not picked
        # instead, but keep the private dependencies pkg-config reports for a
        # static link (pthread, and whatever else a given package needs).
        set(LIBSODIUM_STATIC_DEPS ${LIBSODIUM_STATIC_LIBRARIES})
        list(REMOVE_ITEM LIBSODIUM_STATIC_DEPS sodium libsodium)
        target_link_directories(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ${LIBSODIUM_STATIC_LIBRARY_DIRS})
        target_link_libraries(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ${LIBSODIUM_STATIC_LIB} ${LIBSODIUM_STATIC_DEPS})
        target_link_options(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ${LIBSODIUM_STATIC_LDFLAGS_OTHER})
    else()
        target_link_directories(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ${LIBSODIUM_LIBRARY_DIRS})
        target_link_libraries(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ${LIBSODIUM_LIBRARIES})
    endif()
    target_compile_definitions(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC HAVE_LIBSODIUM)
endif()

# enable by default dynamic loading on unix
target_compile_definitions(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC DYNLOAD_PORT_DRIVERS)
target_link_libraries(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ${CMAKE_DL_LIBS})

if (NOT AVM_DISABLE_SMP)
    set(CMAKE_THREAD_PREFER_PTHREAD TRUE)
    find_package(Threads REQUIRED)
    target_link_libraries(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ${CMAKE_THREAD_LIBS_INIT})
endif()

include(CheckSymbolExists)
check_symbol_exists(eventfd "sys/eventfd.h" HAVE_EVENTFD)
if (HAVE_EVENTFD)
    add_definitions(-DHAVE_EVENTFD)
endif()
check_symbol_exists(kqueue "sys/event.h" HAVE_KQUEUE)
check_symbol_exists(EVFILT_USER "sys/event.h" HAVE_EVFILT_USER)
check_symbol_exists(NOTE_TRIGGER "sys/event.h" HAVE_NOTE_TRIGGER)
if (HAVE_KQUEUE AND HAVE_EVFILT_USER AND HAVE_NOTE_TRIGGER)
    target_compile_definitions(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC HAVE_KQUEUE)
endif()
# pick one as an example
check_symbol_exists(EAI_BADHINTS "netdb.h" HAVE_EXTENDED_EAI_ERRNO)
if (HAVE_EXTENDED_EAI_ERRNO)
    target_compile_definitions(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC HAVE_EXTENDED_EAI_ERRNO)
endif()
check_symbol_exists(EAI_OVERFLOW "netdb.h" HAVE_EAI_OVERFLOW)
if (HAVE_EAI_OVERFLOW)
    target_compile_definitions(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC HAVE_EAI_OVERFLOW)
endif()

if (COVERAGE)
    include(CodeCoverage)
    append_coverage_compiler_flags_to_target(libAtomVM${PLATFORM_LIB_SUFFIX})
endif()
