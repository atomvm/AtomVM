#
# This file is part of AtomVM.
#
# Copyright 2022 Davide Bettio <davide@uninstall.it>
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

if (AVM_USE_LIBSODIUM)
    set(LIBSODIUM_REQUIRE "espressif__libsodium")
endif()

idf_component_register(INCLUDE_DIRS "${CMAKE_CURRENT_SOURCE_DIR}/../../../../libAtomVM"
    REQUIRES ${LIBSODIUM_REQUIRE})

# CONFIG_* is available after idf_component_register but not before project().
# AVM_DISABLE_JIT must be set here, before add_subdirectory(libAtomVM), so that
# libAtomVM/CMakeLists.txt sees the correct value.
if(CONFIG_JIT_ENABLED)
    if (${IDF_TARGET} MATCHES "esp32c2|esp32c3|esp32c5|esp32c6|esp32c61|esp32h2|esp32p4")
        set(AVM_DISABLE_JIT OFF)
        set(AVM_JIT_TARGET_ARCH riscv32)
    elseif(${IDF_TARGET} MATCHES "esp32|esp32s2|esp32s3")
        set(AVM_DISABLE_JIT OFF)
        set(AVM_JIT_TARGET_ARCH xtensa)
    else()
        set(AVM_DISABLE_JIT ON)
    endif()
else()
    set(AVM_DISABLE_JIT ON)
endif()

# GCC complains about "warning: #include_next is a GCC extension" when using pedantic flag
# "pedantic" flag should be disabled rather poluting diagnostics with warnings caused from 3rd party
option(AVM_PEDANTIC_WARNINGS "Pedantic compiler warnings" OFF)

include(SystemArchitecture)
avm_get_system_architecture_string(AVM_SYSTEM_ARCHITECTURE_STRING PLATFORM_OS esp_idf)

foreach(_option AVM_COMPACT_ATOM_INDICES AVM_COMPACT_LABELS AVM_USE_LABEL_TABLES)
    if(NOT DEFINED ${_option} AND "CONFIG_${_option}" IN_LIST CONFIGS_LIST)
        if(CONFIG_${_option})
            set(${_option} ON)
        else()
            set(${_option} OFF)
        endif()
    endif()
endforeach()

# An explicit CMake option overrides menuconfig. Projects without this Kconfig
# symbol (such as the test firmware) retain the core's RAM default.
if(NOT DEFINED AVM_DEFAULT_ATOMS_IN_RAM AND "CONFIG_AVM_DEFAULT_ATOMS_IN_RAM" IN_LIST CONFIGS_LIST)
    if(CONFIG_AVM_DEFAULT_ATOMS_IN_RAM)
        set(AVM_DEFAULT_ATOMS_IN_RAM ON)
    else()
        set(AVM_DEFAULT_ATOMS_IN_RAM OFF)
    endif()
endif()

if(NOT DEFINED AVM_ATOM_TABLE_INITIAL_ENTRIES AND DEFINED CONFIG_AVM_ATOM_TABLE_INITIAL_ENTRIES)
    # Kconfig preserves decimal spellings like 041, which C treats as octal.
    string(REGEX REPLACE "^[+]?0*([0-9]+)$" "\\1" AVM_ATOM_TABLE_INITIAL_ENTRIES "${CONFIG_AVM_ATOM_TABLE_INITIAL_ENTRIES}")
endif()

add_subdirectory("${CMAKE_CURRENT_SOURCE_DIR}/../../../../libAtomVM" "libAtomVM")

# Add directory with platform_atomic.h if we mean to use it
if (HAVE_PLATFORM_ATOMIC_H)
    target_include_directories(libAtomVM PUBLIC ../avm_sys/)
endif()

if (AVM_DISABLE_JIT)
    target_link_libraries(${COMPONENT_LIB}
        INTERFACE libAtomVM "-u platform_nifs_get_nif" "-u platform_defaultatoms_init")
else()
    target_link_libraries(${COMPONENT_LIB}
        INTERFACE libAtomVM "-u platform_nifs_get_nif" "-u platform_defaultatoms_init" "-u jit_stream_entry_point" "-u sys_map_native_code")
endif()

target_compile_features(${COMPONENT_LIB} INTERFACE c_std_11)

if (AVM_USE_LIBSODIUM)
    # ESP-IDF always ships mbedTLS with PSA Crypto support, so no compile check
    # is needed here (unlike generic_unix where the system mbedTLS may vary).
    target_link_libraries(libAtomVM PUBLIC idf::espressif__libsodium)
    target_compile_definitions(libAtomVM PUBLIC HAVE_LIBSODIUM)
endif()

include(../../GetBootAVM.cmake)
partition_table_get_partition_info(boot_offset "--partition-name boot.avm" "offset")
