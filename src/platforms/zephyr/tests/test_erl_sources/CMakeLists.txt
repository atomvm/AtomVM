#
# This file is part of AtomVM.
#
# Copyright 2026 Peter M <petermm@gmail.com>
#
# SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
#

include(ExternalProject)

get_filename_component(ATOMVM_ROOT "${CMAKE_CURRENT_SOURCE_DIR}/../../../../.." ABSOLUTE)

set(host_atomvm_build_command cmake --build . --target=atomvmlib-zephyr --target=PackBEAM)
set(include_esp32devmode FALSE)
if(CONFIG_WIFI AND NOT CONFIG_SOC_SERIES_ESP32)
    set(include_esp32devmode TRUE)
    list(APPEND host_atomvm_build_command --target=esp32devmode)
endif()
set(AVM_ZEPHYR_PRECOMPILED_TARGET "")
if(AVM_ZEPHYR_PRECOMPILED)
    list(APPEND host_atomvm_build_command --target=jit)
    if(CONFIG_X86_64)
        set(_jit_precompile_arch "x86_64")
    elseif(CONFIG_XTENSA)
        set(_jit_precompile_arch "xtensa")
    elseif(CONFIG_RISCV)
        if(CONFIG_64BIT)
            set(_jit_precompile_arch "riscv64")
        else()
            set(_jit_precompile_arch "riscv32")
        endif()
    elseif(CONFIG_ARM)
        if(CONFIG_ARMV7_M_ARMV8_M_MAINLINE)
            set(_jit_precompile_arch "armv6m+thumb2")
        else()
            set(_jit_precompile_arch "armv6m")
        endif()
    endif()
    if(DEFINED _jit_precompile_arch)
        set(AVM_ZEPHYR_PRECOMPILED_TARGET "${_jit_precompile_arch}")
        if(AVM_USE_32BIT_FLOAT)
            string(APPEND AVM_ZEPHYR_PRECOMPILED_TARGET "+float32")
        endif()
    endif()
    unset(_jit_precompile_arch)
endif()

ExternalProject_Add(HostAtomVM
    SOURCE_DIR "${ATOMVM_ROOT}"
    CMAKE_ARGS -DAVM_DISABLE_JIT=ON
    INSTALL_COMMAND cmake -E echo "Skipping install step."
    BUILD_COMMAND ${host_atomvm_build_command}
)

macro(jit_precompile module_name)
    if(AVM_ZEPHYR_PRECOMPILED_TARGET)
        set(_precompiled_module "${CMAKE_CURRENT_BINARY_DIR}/${AVM_ZEPHYR_PRECOMPILED_TARGET}/${module_name}.beam")
        add_custom_command(
            OUTPUT "${_precompiled_module}"
            COMMAND ${CMAKE_COMMAND} -E make_directory "${CMAKE_CURRENT_BINARY_DIR}/${AVM_ZEPHYR_PRECOMPILED_TARGET}"
            COMMAND erl -pa HostAtomVM-prefix/src/HostAtomVM-build/libs/jit/src/beams/ -noshell -s jit_precompile -s init stop -- ${AVM_ZEPHYR_PRECOMPILED_TARGET} ${AVM_ZEPHYR_PRECOMPILED_TARGET} ${CMAKE_CURRENT_BINARY_DIR}/${module_name}.beam
            DEPENDS HostAtomVM "${CMAKE_CURRENT_BINARY_DIR}/${module_name}.beam"
            WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
            VERBATIM
        )
        set_property(DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}" APPEND PROPERTY ADDITIONAL_MAKE_CLEAN_FILES "${_precompiled_module}")
    endif()
endmacro()

set(avm_network_modules
    ahttp_client
    epmd
    http_server
    mdns
    network
)

# Native modules can't call BEAM-only modules without a code server, so
# precompile every module in the library archives packed alongside tests.
# Non-Wi-Fi builds drop avm_network below since no enabled test uses it.
macro(precompile_avm_archive input_avm output_avm work_dir)
    set(_remove_avm_network_commands)
    if(NOT CONFIG_WIFI)
        foreach(module IN LISTS avm_network_modules)
            list(APPEND _remove_avm_network_commands
                COMMAND ${CMAKE_COMMAND} -E rm -f "${work_dir}/beams/${module}.beam"
            )
        endforeach()
    endif()
    add_custom_command(
        OUTPUT "${output_avm}"
        COMMAND ${CMAKE_COMMAND} -E rm -rf "${work_dir}"
        COMMAND ${CMAKE_COMMAND} -E make_directory "${work_dir}/beams" "${work_dir}/precompiled"
        COMMAND HostAtomVM-prefix/src/HostAtomVM-build/tools/packbeam/packbeam extract -o "${work_dir}/beams" "${input_avm}"
        ${_remove_avm_network_commands}
        COMMAND sh -c "erl -pa HostAtomVM-prefix/src/HostAtomVM-build/libs/jit/src/beams/ -noshell -s jit_precompile -s init stop -- ${AVM_ZEPHYR_PRECOMPILED_TARGET} '${work_dir}/precompiled/' '${work_dir}/beams/'*.beam"
        COMMAND sh -c "HostAtomVM-prefix/src/HostAtomVM-build/tools/packbeam/packbeam create --lib '${output_avm}' '${work_dir}/precompiled/'*.beam"
        DEPENDS HostAtomVM
        WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
        VERBATIM
    )
    set_property(DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}" APPEND PROPERTY ADDITIONAL_MAKE_CLEAN_FILES "${output_avm}" "${work_dir}")
endmacro()

set(atomvmlib_zephyr_avm "${CMAKE_CURRENT_BINARY_DIR}/HostAtomVM-prefix/src/HostAtomVM-build/libs/atomvmlib-zephyr.avm")
set(esp32devmode_avm "${CMAKE_CURRENT_BINARY_DIR}/HostAtomVM-prefix/src/HostAtomVM-build/libs/esp32devmode/src/esp32devmode.avm")

if(AVM_ZEPHYR_PRECOMPILED_TARGET)
    target_compile_definitions(app PRIVATE AVM_ZEPHYR_TEST_PRECOMPILED)
    set(precompiled_atomvmlib_avm "${CMAKE_CURRENT_BINARY_DIR}/atomvmlib-zephyr-${AVM_ZEPHYR_PRECOMPILED_TARGET}.avm")
    precompile_avm_archive("${atomvmlib_zephyr_avm}" "${precompiled_atomvmlib_avm}" "${CMAKE_CURRENT_BINARY_DIR}/precompiled-library")
    set(precompiled_avm_deps "${precompiled_atomvmlib_avm}")
    if(include_esp32devmode)
        set(precompiled_esp32devmode_avm "${CMAKE_CURRENT_BINARY_DIR}/esp32devmode-${AVM_ZEPHYR_PRECOMPILED_TARGET}.avm")
        precompile_avm_archive("${esp32devmode_avm}" "${precompiled_esp32devmode_avm}" "${CMAKE_CURRENT_BINARY_DIR}/precompiled-esp32devmode")
        list(APPEND precompiled_avm_deps "${precompiled_esp32devmode_avm}")
    endif()
else()
    set(precompiled_atomvmlib_avm "${atomvmlib_zephyr_avm}")
    set(precompiled_avm_deps "")
    if(include_esp32devmode)
        set(precompiled_esp32devmode_avm "${esp32devmode_avm}")
    endif()
endif()

function(compile_erlang module_name)
    add_custom_command(
        OUTPUT "${CMAKE_CURRENT_BINARY_DIR}/${module_name}.beam"
        COMMAND erlc "${CMAKE_CURRENT_SOURCE_DIR}/${module_name}.erl"
        DEPENDS "${CMAKE_CURRENT_SOURCE_DIR}/${module_name}.erl"
        COMMENT "Compiling ${module_name}.erl"
        WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
        VERBATIM
    )
    jit_precompile(${module_name})
    set_property(DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}" APPEND PROPERTY ADDITIONAL_MAKE_CLEAN_FILES "${CMAKE_CURRENT_BINARY_DIR}/${module_name}.beam")
endfunction()

# Include only modules whose ZTEST entries are enabled in test_main.c, so
# constrained targets do not carry unused native code in the AVM pack.
set(erlang_test_modules
    test_list_to_atom
    test_system_architecture
    test_list_to_binary
    test_tz
    test_md5
    test_crypto
    test_platform
)
if(NOT CONFIG_BOARD_NATIVE_SIM)
    list(APPEND erlang_test_modules
        test_monotonic_time
        test_time_and_processes
    )
endif()
if(CONFIG_ADC)
    list(APPEND erlang_test_modules test_adc)
endif()
if(CONFIG_GPIO)
    list(APPEND erlang_test_modules test_gpio)
endif()
if(CONFIG_RETENTION)
    list(APPEND erlang_test_modules test_retention)
endif()
if(CONFIG_SPI)
    list(APPEND erlang_test_modules test_spi)
endif()
if(CONFIG_PWM)
    list(APPEND erlang_test_modules test_pwm)
endif()
if(CONFIG_DAC)
    list(APPEND erlang_test_modules test_dac)
endif()
if(CONFIG_SERIAL)
    list(APPEND erlang_test_modules test_uart)
endif()
if(CONFIG_PM)
    list(APPEND erlang_test_modules test_deep_sleep_hold)
endif()
if(CONFIG_TASK_WDT)
    list(APPEND erlang_test_modules test_twdt)
endif()
if(CONFIG_SETTINGS)
    list(APPEND erlang_test_modules test_settings)
endif()
if(CONFIG_FLASH_MAP)
    list(APPEND erlang_test_modules test_flash_map)
endif()
if(CONFIG_SOC_FAMILY_ESPRESSIF_ESP32 AND CONFIG_POWEROFF)
    list(APPEND erlang_test_modules test_deep_sleep)
endif()
if(CONFIG_NET_SOCKETPAIR AND NOT CONFIG_BOARD_NATIVE_SIM)
    list(APPEND erlang_test_modules test_select)
endif()
if(NOT CONFIG_BOARD_NATIVE_SIM AND CONFIG_FAT_FILESYSTEM_ELM)
    list(APPEND erlang_test_modules test_mount test_file)
endif()
if(AVM_ZEPHYR_NATIVE_SIM_I2C_TEST)
    list(APPEND erlang_test_modules test_i2c_native_sim)
endif()
if(CONFIG_WIFI)
    list(APPEND erlang_test_modules
        test_wifi_ap
        test_wifi_scan
        test_wifi_managed
        test_wifi_example
        test_net
    )
    if(CONFIG_AVM_ENABLE_CRYPTO AND CONFIG_NET_SOCKETS
       AND NOT CONFIG_SOC_SERIES_ESP32C3 AND NOT CONFIG_SOC_SERIES_ESP32S3)
        list(APPEND erlang_test_modules test_ssl)
    endif()
    if(NOT CONFIG_SOC_SERIES_ESP32)
        list(APPEND erlang_test_modules test_devmode)
    endif()
endif()

foreach(module_name IN LISTS erlang_test_modules)
    compile_erlang(${module_name})
endforeach()

set(erlang_test_beams "")
foreach(module_name IN LISTS erlang_test_modules)
    list(APPEND erlang_test_beams "${module_name}.beam")
endforeach()

if(AVM_ZEPHYR_PRECOMPILED_TARGET)
    list(TRANSFORM erlang_test_beams PREPEND "${CMAKE_CURRENT_BINARY_DIR}/${AVM_ZEPHYR_PRECOMPILED_TARGET}/")
endif()

add_custom_command(
    OUTPUT "${CMAKE_CURRENT_BINARY_DIR}/zephyr_test_modules.avm"
    COMMAND HostAtomVM-prefix/src/HostAtomVM-build/tools/packbeam/packbeam create zephyr_test_modules.avm
        ${erlang_test_beams}
        ${precompiled_atomvmlib_avm}
        ${precompiled_esp32devmode_avm}
    DEPENDS
        HostAtomVM
        ${precompiled_avm_deps}
        ${erlang_test_beams}
    WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
    VERBATIM
)

set_property(DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}" APPEND PROPERTY ADDITIONAL_MAKE_CLEAN_FILES "${CMAKE_CURRENT_BINARY_DIR}/zephyr_test_modules.avm")

add_custom_command(
    OUTPUT "${CMAKE_CURRENT_BINARY_DIR}/zephyr_test_modules.avm.c"
    COMMAND "${CMAKE_COMMAND}"
        -D "DATA_FILE=${CMAKE_CURRENT_BINARY_DIR}/zephyr_test_modules.avm"
        -D "SOURCE_FILE=${CMAKE_CURRENT_BINARY_DIR}/zephyr_test_modules.avm.c"
        -D "SYMBOL=zephyr_test_modules_avm"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/../cmake/EmbedBinaryAsC.cmake"
    MAIN_DEPENDENCY "${CMAKE_CURRENT_BINARY_DIR}/zephyr_test_modules.avm"
    DEPENDS "${CMAKE_CURRENT_SOURCE_DIR}/../cmake/EmbedBinaryAsC.cmake"
    WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
    VERBATIM
)

set_property(DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}" APPEND PROPERTY ADDITIONAL_MAKE_CLEAN_FILES "${CMAKE_CURRENT_BINARY_DIR}/zephyr_test_modules.avm.c")

set_source_files_properties("${CMAKE_CURRENT_BINARY_DIR}/zephyr_test_modules.avm.c" PROPERTIES GENERATED TRUE)
add_custom_target(zephyr_test_modules_avm_c DEPENDS "${CMAKE_CURRENT_BINARY_DIR}/zephyr_test_modules.avm.c")
add_dependencies(app zephyr_test_modules_avm_c)
target_sources(app PRIVATE "${CMAKE_CURRENT_BINARY_DIR}/zephyr_test_modules.avm.c")
