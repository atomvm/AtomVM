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

macro(pack_archive avm_name)

    set(multiValueArgs ERLC_FLAGS MODULES PRECOMPILED_MODULES DEPENDS_ON)
    cmake_parse_arguments(PACK_ARCHIVE "" "" "${multiValueArgs}" ${ARGN})

    # Build -pa flags and file dependencies from DEPENDS_ON
    set(_pack_archive_pa_flags "")
    set(_pack_archive_extra_deps "")
    foreach(_dep_name IN LISTS PACK_ARCHIVE_DEPENDS_ON)
        list(APPEND _pack_archive_pa_flags -pa ${CMAKE_BINARY_DIR}/libs/${_dep_name}/src/beams)
        list(APPEND _pack_archive_extra_deps ${CMAKE_BINARY_DIR}/libs/${_dep_name}/src/${_dep_name}.avm)
    endforeach()

    foreach(module_name IN LISTS ${PACK_ARCHIVE_MODULES} PACK_ARCHIVE_MODULES PACK_ARCHIVE_UNPARSED_ARGUMENTS)
        add_custom_command(
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/beams/${module_name}.beam
            COMMAND mkdir -p ${CMAKE_CURRENT_BINARY_DIR}/beams
                && erlc +debug_info ${PACK_ARCHIVE_ERLC_FLAGS}
                    -o ${CMAKE_CURRENT_BINARY_DIR}/beams
                    -I ${CMAKE_SOURCE_DIR}/libs/include
                    -I ${CMAKE_SOURCE_DIR}/libs
                    -I ${CMAKE_CURRENT_SOURCE_DIR}/../include
                    ${_pack_archive_pa_flags}
                    ${CMAKE_CURRENT_SOURCE_DIR}/${module_name}.erl
            DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/${module_name}.erl ${_pack_archive_extra_deps}
            COMMENT "Compiling ${module_name}.erl"
            VERBATIM
        )
        set(pack_archive_${avm_name}_beams ${pack_archive_${avm_name}_beams} ${CMAKE_CURRENT_BINARY_DIR}/beams/${module_name}.beam)
    endforeach()

    if(AVM_RELEASE)
        set(INCLUDE_LINES "--remove_lines")
    else()
        set(INCLUDE_LINES "")
    endif()

    add_custom_command(
        OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/${avm_name}.avm
        DEPENDS ${pack_archive_${avm_name}_beams} PackBEAM
        COMMAND ${CMAKE_BINARY_DIR}/tools/packbeam/packbeam create --lib ${INCLUDE_LINES} ${avm_name}.avm ${pack_archive_${avm_name}_beams}
        COMMENT "Packing archive ${avm_name}.avm"
        VERBATIM
    )
    # Create emu target for source beams only
    add_custom_target(
        ${avm_name}_emu
        DEPENDS ${avm_name}.avm
    )
    # Create main target (will be updated by pack_precompiled_archive if needed)
    add_custom_target(
        ${avm_name} ALL
        DEPENDS ${avm_name}_emu
    )
    # Add target-level dependencies from DEPENDS_ON
    foreach(_dep_name IN LISTS PACK_ARCHIVE_DEPENDS_ON)
        add_dependencies(${avm_name} ${_dep_name})
        add_dependencies(${avm_name}_emu ${_dep_name})
    endforeach()
endmacro()

macro(pack_precompiled_archive avm_name)
    pack_archive(${avm_name} ${ARGN})

    set(multiValueArgs ERLC_FLAGS MODULES PRECOMPILED_MODULES DEPENDS_ON)
    cmake_parse_arguments(PACK_ARCHIVE "" "" "${multiValueArgs}" ${ARGN})

    if(NOT AVM_DISABLE_JIT OR AVM_ENABLE_PRECOMPILED)
        if(${avm_name} STREQUAL jit)
            set(jit_deps "")
        else()
            set(jit_deps "jit")
        endif()
        foreach(jit_target_arch_variant ${AVM_PRECOMPILED_TARGETS})
            set(pack_precompile_archive_${avm_name}_beams "")
            # Extract base architecture for module dependencies
            string(REGEX REPLACE "\\+.*$" "" jit_target_arch "${jit_target_arch_variant}")
            set(jit_compiler_modules
                ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit.beam
                ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_precompile.beam
                ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_stream_binary.beam
                ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_${jit_target_arch}.beam
                ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_${jit_target_arch}_asm.beam
            )
            if (NOT AVM_DISABLE_JIT_DWARF)
                list(APPEND jit_compiler_modules
                    ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_dwarf.beam
                )
            endif()
            if("${jit_target_arch_variant}" MATCHES "thumb2")
                list(APPEND jit_compiler_modules
                    ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_armv7m_asm.beam
                )
            endif()
            if("${jit_target_arch}" STREQUAL "riscv64")
                # jit_riscv64_asm delegates many encodings to jit_riscv32_asm;
                # jit_riscv64:dwarf_register_number/1 calls jit_riscv32 when DWARF is on.
                list(APPEND jit_compiler_modules
                    ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_riscv32.beam
                    ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_riscv32_asm.beam
                )
            endif()

            if (NOT AVM_DISABLE_JIT_DWARF)
                set(jit_precompile_dwarf_flag "dwarf")
            else()
                set(jit_precompile_dwarf_flag "")
            endif()
            if(PACK_ARCHIVE_PRECOMPILED_MODULES)
                set(_precompile_module_list "")
                foreach(_mod IN LISTS PACK_ARCHIVE_PRECOMPILED_MODULES)
                    string(REPLACE "@ARCH@" "${jit_target_arch}" _mod_resolved "${_mod}")
                    list(APPEND _precompile_module_list "${_mod_resolved}")
                endforeach()
                if("${jit_target_arch_variant}" MATCHES "thumb2")
                    list(APPEND _precompile_module_list jit_armv7m_asm)
                endif()
                if("${jit_target_arch}" STREQUAL "riscv64")
                    list(APPEND _precompile_module_list jit_riscv32 jit_riscv32_asm)
                endif()
            else()
                set(_precompile_module_list ${PACK_ARCHIVE_MODULES} ${PACK_ARCHIVE_UNPARSED_ARGUMENTS})
            endif()
            foreach(module_name IN LISTS _precompile_module_list)
                add_custom_command(
                    OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/beams/${jit_target_arch_variant}/${module_name}.beam
                    COMMAND mkdir -p ${CMAKE_CURRENT_BINARY_DIR}/beams/${jit_target_arch_variant}/
                        && erl -pa ${CMAKE_BINARY_DIR}/libs/jit/src/beams/ -noshell -s jit_precompile -s init stop -- ${jit_target_arch_variant} ${CMAKE_CURRENT_BINARY_DIR}/beams/${jit_target_arch_variant}/ ${jit_precompile_dwarf_flag} ${CMAKE_CURRENT_BINARY_DIR}/beams/${module_name}.beam
                    DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/beams/${module_name}.beam ${jit_compiler_modules} ${jit_deps}
                    COMMENT "Compiling ${module_name}.beam to ${jit_target_arch_variant}"
                    VERBATIM
                )
                set(pack_precompile_archive_${avm_name}_beams ${pack_precompile_archive_${avm_name}_beams} ${CMAKE_CURRENT_BINARY_DIR}/beams/${jit_target_arch_variant}/${module_name}.beam)
            endforeach()

            if(AVM_RELEASE)
                set(INCLUDE_LINES "--remove_lines")
            else()
                set(INCLUDE_LINES "")
            endif()

            add_custom_command(
                OUTPUT ${avm_name}-${jit_target_arch_variant}.avm
                DEPENDS ${pack_precompile_archive_${avm_name}_beams} PackBEAM
                COMMAND ${CMAKE_BINARY_DIR}/tools/packbeam/packbeam create --lib ${INCLUDE_LINES} ${avm_name}-${jit_target_arch_variant}.avm ${pack_precompile_archive_${avm_name}_beams}
                COMMENT "Packing archive ${avm_name}-${jit_target_arch_variant}.avm"
                VERBATIM
            )
            add_custom_target(
                ${avm_name}_${jit_target_arch_variant} ALL
                DEPENDS ${avm_name}-${jit_target_arch_variant}.avm
            )
            # Ensure source beams are built before precompilation
            add_dependencies(${avm_name}_${jit_target_arch_variant} ${avm_name}_emu)
            # Make main target depend on precompiled targets
            add_dependencies(${avm_name} ${avm_name}_${jit_target_arch_variant})
        endforeach()
    endif()
endmacro()

macro(pack_lib avm_name)
    set(options UF2)
    set(multiValueArgs TARGETS)
    cmake_parse_arguments(PACK_LIB "${options}" "" "${multiValueArgs}" ${ARGN})

    if(PACK_LIB_TARGETS)
        set(_pack_lib_targets ${PACK_LIB_TARGETS})
    else()
        set(_pack_lib_targets ${AVM_PRECOMPILED_TARGETS})
    endif()

    # Drop any requested targets that aren't actually being precompiled
    # (e.g. wasm32 is removed from AVM_PRECOMPILED_TARGETS when DWARF is on),
    # otherwise the build would reference a non-existent jit-<arch>.avm rule.
    set(_pack_lib_targets_filtered "")
    foreach(_t IN LISTS _pack_lib_targets)
        if("${_t}" IN_LIST AVM_PRECOMPILED_TARGETS)
            list(APPEND _pack_lib_targets_filtered "${_t}")
        endif()
    endforeach()
    set(_pack_lib_targets ${_pack_lib_targets_filtered})

    set(pack_lib_${avm_name}_archive_targets "")
    set(pack_lib_${avm_name}_archives "")
    set(pack_lib_${avm_name}_emu_archives "")
    if(NOT AVM_DISABLE_JIT)
        set(pack_lib_${avm_name}_archive_targets jit)
    endif()

    foreach(archive_name ${PACK_LIB_UNPARSED_ARGUMENTS})
        if(${archive_name} STREQUAL "exavmlib")
            set(pack_lib_${avm_name}_archives ${pack_lib_${avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/lib/${archive_name}.avm)
        elseif(${archive_name} STREQUAL "estdlib")
            set(pack_lib_${avm_name}_emu_archives ${pack_lib_${avm_name}_emu_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/src/${archive_name}.avm)
        elseif(${archive_name} STREQUAL "gleam_avm")
            set(pack_lib_${avm_name}_archives ${pack_lib_${avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/${archive_name}.avm)
        else()
            set(pack_lib_${avm_name}_archives ${pack_lib_${avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/src/${archive_name}.avm)
        endif()
        set(pack_lib_${avm_name}_archive_targets ${pack_lib_${avm_name}_archive_targets} ${archive_name})
    endforeach()

    if(AVM_RELEASE)
        set(INCLUDE_LINES "--remove_lines")
    else()
        set(INCLUDE_LINES "")
    endif()

    add_custom_command(
        OUTPUT ${avm_name}.avm
        DEPENDS ${pack_lib_${avm_name}_archive_targets} ${pack_lib_${avm_name}_emu_archives} ${pack_lib_${avm_name}_archives} PackBEAM
        COMMAND ${CMAKE_BINARY_DIR}/tools/packbeam/packbeam create --lib ${INCLUDE_LINES} ${avm_name}.avm ${pack_lib_${avm_name}_emu_archives} ${pack_lib_${avm_name}_archives}
        COMMENT "Packing lib ${avm_name}.avm"
        VERBATIM
    )
    set(target_deps ${avm_name}.avm)

    if(NOT AVM_DISABLE_JIT OR AVM_ENABLE_PRECOMPILED)
        foreach(jit_target_arch_variant ${_pack_lib_targets})
            # Build JIT archives list for this specific target architecture
            set(pack_lib_${avm_name}_jit_archives_${jit_target_arch_variant} ${CMAKE_BINARY_DIR}/libs/jit/src/jit-${jit_target_arch_variant}.avm)
            foreach(archive_name ${PACK_LIB_UNPARSED_ARGUMENTS})
                if(${archive_name} STREQUAL "estdlib")
                    set(pack_lib_${avm_name}_jit_archives_${jit_target_arch_variant} ${pack_lib_${avm_name}_jit_archives_${jit_target_arch_variant}} ${CMAKE_BINARY_DIR}/libs/${archive_name}/src/${archive_name}-${jit_target_arch_variant}.avm)
                endif()
            endforeach()

            add_custom_command(
                OUTPUT ${avm_name}-${jit_target_arch_variant}.avm
                DEPENDS ${pack_lib_${avm_name}_archive_targets} ${pack_lib_${avm_name}_jit_archives_${jit_target_arch_variant}} ${pack_lib_${avm_name}_archives} PackBEAM
                COMMAND ${CMAKE_BINARY_DIR}/tools/packbeam/packbeam create --lib ${INCLUDE_LINES} ${avm_name}-${jit_target_arch_variant}.avm ${pack_lib_${avm_name}_jit_archives_${jit_target_arch_variant}} ${pack_lib_${avm_name}_archives}
                COMMENT "Packing lib ${avm_name}-${jit_target_arch_variant}.avm"
                VERBATIM
            )
            set(target_deps ${target_deps} ${avm_name}-${jit_target_arch_variant}.avm)
        endforeach()
    endif()

    if(PACK_LIB_UF2)
        add_custom_command(
            OUTPUT ${avm_name}-pico.uf2
            DEPENDS ${avm_name}.avm UF2Tool
            COMMAND ${CMAKE_BINARY_DIR}/tools/uf2tool/uf2tool create -o ${avm_name}-pico.uf2 -s 0x10100000 ${avm_name}.avm
            COMMENT "Creating UF2 file ${avm_name}-pico.uf2"
            VERBATIM
        )
        add_custom_command(
            OUTPUT ${avm_name}-pico2.uf2
            DEPENDS ${avm_name}.avm UF2Tool
            COMMAND ${CMAKE_BINARY_DIR}/tools/uf2tool/uf2tool create -o ${avm_name}-pico2.uf2 -f data -s 0x10100000 ${avm_name}.avm
            COMMENT "Creating UF2 file ${avm_name}-pico2.uf2"
            VERBATIM
        )
        set(target_deps ${target_deps} ${avm_name}-pico.uf2 ${avm_name}-pico2.uf2)

        if((NOT AVM_DISABLE_JIT OR AVM_ENABLE_PRECOMPILED) AND ("armv6m" IN_LIST _pack_lib_targets))
            add_custom_command(
                OUTPUT ${avm_name}-armv6m-pico.uf2
                DEPENDS ${avm_name}-armv6m.avm UF2Tool
                COMMAND ${CMAKE_BINARY_DIR}/tools/uf2tool/uf2tool create -o ${avm_name}-armv6m-pico.uf2 -s 0x10100000 ${avm_name}-armv6m.avm
                COMMENT "Creating UF2 file ${avm_name}-armv6m-pico.uf2"
                VERBATIM
            )
            add_custom_command(
                OUTPUT ${avm_name}-armv6m-pico2.uf2
                DEPENDS ${avm_name}-armv6m.avm UF2Tool
                COMMAND ${CMAKE_BINARY_DIR}/tools/uf2tool/uf2tool create -o ${avm_name}-armv6m-pico2.uf2 -f data -s 0x10100000 ${avm_name}-armv6m.avm
                COMMENT "Creating UF2 file ${avm_name}-armv6m-pico2.uf2"
                VERBATIM
            )
            set(target_deps ${target_deps} ${avm_name}-armv6m-pico.uf2 ${avm_name}-armv6m-pico2.uf2)
        endif()

        if((NOT AVM_DISABLE_JIT OR AVM_ENABLE_PRECOMPILED) AND ("armv6m+thumb2" IN_LIST _pack_lib_targets))
            add_custom_command(
                OUTPUT ${avm_name}-armv6m+thumb2-pico2.uf2
                DEPENDS ${avm_name}-armv6m+thumb2.avm UF2Tool
                COMMAND ${CMAKE_BINARY_DIR}/tools/uf2tool/uf2tool create -o ${avm_name}-armv6m+thumb2-pico2.uf2 -f data -s 0x10100000 ${avm_name}-armv6m+thumb2.avm
                COMMENT "Creating UF2 file ${avm_name}-armv6m+thumb2-pico2.uf2"
                VERBATIM
            )
            set(target_deps ${target_deps} ${avm_name}-armv6m+thumb2-pico2.uf2)
        endif()

        if((NOT AVM_DISABLE_JIT OR AVM_ENABLE_PRECOMPILED) AND ("armv6m+thumb2+float32" IN_LIST _pack_lib_targets))
            add_custom_command(
                OUTPUT ${avm_name}-armv6m+thumb2+float32-pico2.uf2
                DEPENDS ${avm_name}-armv6m+thumb2+float32.avm UF2Tool
                COMMAND ${CMAKE_BINARY_DIR}/tools/uf2tool/uf2tool create -o ${avm_name}-armv6m+thumb2+float32-pico2.uf2 -f data -s 0x10100000 ${avm_name}-armv6m+thumb2+float32.avm
                COMMENT "Creating UF2 file ${avm_name}-armv6m+thumb2+float32-pico2.uf2"
                VERBATIM
            )
            set(target_deps ${target_deps} ${avm_name}-armv6m+thumb2+float32-pico2.uf2)
        endif()
    endif()

    add_custom_target(
        ${avm_name} ALL
        DEPENDS ${target_deps}
    )
    if(TARGET ${avm_name}_main)
        add_dependencies(${avm_name} ${avm_name}_main)
    endif()

endmacro()


macro(pack_runnable avm_name main)

    set(multiValueArgs DIALYZE_AGAINST TARGETS JIT_ARCHIVES)
    cmake_parse_arguments(PACK_RUNNABLE "" "" "${multiValueArgs}" ${ARGN})

    add_custom_command(
        OUTPUT ${main}.beam
        COMMAND erlc +debug_info -I ${CMAKE_SOURCE_DIR}/libs/include ${CMAKE_CURRENT_SOURCE_DIR}/${main}.erl
        DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/${main}.erl
        COMMENT "Compiling ${main}.erl"
        VERBATIM
    )

    add_custom_target(
        ${avm_name}_main
        DEPENDS ${main}.beam
    )

    # Select the right PLT based on platform-specific dependencies
    set(pack_runnable_${avm_name}_plt_name "atomvmlib")

    foreach(archive_name ${PACK_RUNNABLE_UNPARSED_ARGUMENTS})
        if(NOT ${archive_name} STREQUAL "exavmlib")
            set(pack_runnable_${avm_name}_archives ${pack_runnable_${avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/src/${archive_name}.avm)
            if(NOT ${archive_name} MATCHES "^(eavmlib|estdlib|alisp|avm_network|avm_esp32|avm_rp2|avm_stm32|avm_emscripten)$")
                set(${avm_name}_dialyzer_beams_opt ${${avm_name}_dialyzer_beams_opt} "-r" ${CMAKE_BINARY_DIR}/libs/${archive_name}/src/beams/)
            endif()
        else()
            set(pack_runnable_${avm_name}_archives ${pack_runnable_${avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/lib/${archive_name}.avm)
        endif()
        set(pack_runnable_${avm_name}_archive_targets ${pack_runnable_${avm_name}_archive_targets} ${archive_name})
        # Pick the platform-specific PLT if a platform library is in the dependencies
        if(${archive_name} STREQUAL "avm_esp32")
            set(pack_runnable_${avm_name}_plt_name "atomvmlib-esp32")
        elseif(${archive_name} STREQUAL "avm_rp2")
            set(pack_runnable_${avm_name}_plt_name "atomvmlib-rp2")
        elseif(${archive_name} STREQUAL "avm_stm32")
            set(pack_runnable_${avm_name}_plt_name "atomvmlib-stm32")
        elseif(${archive_name} STREQUAL "avm_emscripten")
            set(pack_runnable_${avm_name}_plt_name "atomvmlib-emscripten")
        endif()
    endforeach()

    # DIALYZE_AGAINST overrides auto-detected PLT
    if(PACK_RUNNABLE_DIALYZE_AGAINST)
        set(pack_runnable_${avm_name}_plt_names "")
        foreach(plt_lib IN LISTS PACK_RUNNABLE_DIALYZE_AGAINST)
            if(${plt_lib} STREQUAL "avm_esp32")
                list(APPEND pack_runnable_${avm_name}_plt_names "atomvmlib-esp32")
            elseif(${plt_lib} STREQUAL "avm_rp2")
                list(APPEND pack_runnable_${avm_name}_plt_names "atomvmlib-rp2")
            elseif(${plt_lib} STREQUAL "avm_stm32")
                list(APPEND pack_runnable_${avm_name}_plt_names "atomvmlib-stm32")
            elseif(${plt_lib} STREQUAL "avm_emscripten")
                list(APPEND pack_runnable_${avm_name}_plt_names "atomvmlib-emscripten")
            endif()
        endforeach()
    else()
        set(pack_runnable_${avm_name}_plt_names ${pack_runnable_${avm_name}_plt_name})
    endif()

    if (Dialyzer_FOUND)
        foreach(plt_name IN LISTS pack_runnable_${avm_name}_plt_names)
            add_custom_target(
                ${avm_name}_${plt_name}_dialyzer
                DEPENDS ${avm_name}_main
                COMMAND dialyzer --plt ${CMAKE_BINARY_DIR}/libs/${plt_name}.plt -c ${main}.beam ${${avm_name}_dialyzer_beams_opt}
            )
            add_dependencies(${avm_name}_${plt_name}_dialyzer ${plt_name}_plt ${pack_runnable_${avm_name}_archive_targets})
            add_dependencies(dialyzer ${avm_name}_${plt_name}_dialyzer)
        endforeach()
    endif()

    if(AVM_RELEASE)
        set(INCLUDE_LINES "--remove_lines")
    else()
        set(INCLUDE_LINES "")
    endif()
    set(PACKBEAM_PRUNE_ARGS "")
    if(AVM_PRUNE_RUNNABLES)
        set(PACKBEAM_PRUNE_ARGS "-p")
    endif()

    add_custom_command(
        OUTPUT ${avm_name}.avm
        DEPENDS ${avm_name}_main ${main}.beam ${pack_runnable_${avm_name}_archives} ${pack_runnable_${avm_name}_archive_targets} PackBEAM
        COMMAND ${CMAKE_BINARY_DIR}/tools/packbeam/packbeam create ${PACKBEAM_PRUNE_ARGS} -s ${main} ${INCLUDE_LINES} ${avm_name}.avm ${main}.beam ${pack_runnable_${avm_name}_archives}
        COMMENT "Packing runnable ${avm_name}.avm"
        VERBATIM
    )

    add_custom_target(
        ${avm_name} ALL
        DEPENDS ${avm_name}.avm
    )

    if(PACK_RUNNABLE_TARGETS AND (NOT AVM_DISABLE_JIT OR AVM_ENABLE_PRECOMPILED))
        foreach(jit_target_arch_variant IN LISTS PACK_RUNNABLE_TARGETS)
            string(REGEX REPLACE "\\+.*$" "" jit_target_arch "${jit_target_arch_variant}")
            set(jit_compiler_modules
                ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit.beam
                ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_precompile.beam
                ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_stream_binary.beam
                ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_${jit_target_arch}.beam
                ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_${jit_target_arch}_asm.beam
            )
            if(NOT AVM_DISABLE_JIT_DWARF)
                list(APPEND jit_compiler_modules ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_dwarf.beam)
                set(jit_precompile_dwarf_flag "dwarf")
            else()
                set(jit_precompile_dwarf_flag "")
            endif()
            if("${jit_target_arch_variant}" MATCHES "thumb2")
                list(APPEND jit_compiler_modules ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_armv7m_asm.beam)
            endif()
            if("${jit_target_arch}" STREQUAL "riscv64")
                list(APPEND jit_compiler_modules
                    ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_riscv32.beam
                    ${CMAKE_BINARY_DIR}/libs/jit/src/beams/jit_riscv32_asm.beam
                )
            endif()

            add_custom_command(
                OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/${jit_target_arch_variant}/${main}.beam
                COMMAND mkdir -p ${CMAKE_CURRENT_BINARY_DIR}/${jit_target_arch_variant}/
                    && erl -pa ${CMAKE_BINARY_DIR}/libs/jit/src/beams/ -noshell -s jit_precompile -s init stop
                        -- ${jit_target_arch_variant} ${CMAKE_CURRENT_BINARY_DIR}/${jit_target_arch_variant}/ ${jit_precompile_dwarf_flag}
                        ${CMAKE_CURRENT_BINARY_DIR}/${main}.beam
                DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/${main}.beam ${jit_compiler_modules} jit
                COMMENT "Compiling ${main}.beam to ${jit_target_arch_variant}"
                VERBATIM
            )

            # Build esp32boot with fully AOT archives (native code, no bytecode, no JIT compiler).
            # JIT_ARCHIVES limits which libraries are included in the JIT boot AVM;
            # defaults to the same set as the non-JIT AVM.
            if(PACK_RUNNABLE_JIT_ARCHIVES)
                set(_jit_archive_list "${PACK_RUNNABLE_JIT_ARCHIVES}")
            else()
                set(_jit_archive_list "${PACK_RUNNABLE_UNPARSED_ARGUMENTS}")
            endif()
            set(pack_runnable_${avm_name}_jit_archives_${jit_target_arch_variant} "")
            set(pack_runnable_${avm_name}_jit_archive_targets_${jit_target_arch_variant} "")
            foreach(archive_name ${_jit_archive_list})
                if(${archive_name} STREQUAL "exavmlib")
                    list(APPEND pack_runnable_${avm_name}_jit_archives_${jit_target_arch_variant}
                        ${CMAKE_BINARY_DIR}/libs/${archive_name}/lib/${archive_name}.avm)
                else()
                    list(APPEND pack_runnable_${avm_name}_jit_archives_${jit_target_arch_variant}
                        ${CMAKE_BINARY_DIR}/libs/${archive_name}/src/${archive_name}-${jit_target_arch_variant}.avm)
                endif()
                list(APPEND pack_runnable_${avm_name}_jit_archive_targets_${jit_target_arch_variant} ${archive_name})
            endforeach()

            add_custom_command(
                OUTPUT ${avm_name}-${jit_target_arch_variant}.avm
                DEPENDS
                    ${CMAKE_CURRENT_BINARY_DIR}/${jit_target_arch_variant}/${main}.beam
                    ${pack_runnable_${avm_name}_jit_archives_${jit_target_arch_variant}}
                    ${pack_runnable_${avm_name}_jit_archive_targets_${jit_target_arch_variant}}
                    PackBEAM
                COMMAND ${CMAKE_BINARY_DIR}/tools/packbeam/packbeam create ${PACKBEAM_PRUNE_ARGS} -s ${main} ${INCLUDE_LINES}
                    ${avm_name}-${jit_target_arch_variant}.avm
                    ${CMAKE_CURRENT_BINARY_DIR}/${jit_target_arch_variant}/${main}.beam
                    ${pack_runnable_${avm_name}_jit_archives_${jit_target_arch_variant}}
                COMMENT "Packing JIT runnable ${avm_name}-${jit_target_arch_variant}.avm"
                VERBATIM
            )
            add_custom_target(
                ${avm_name}_${jit_target_arch_variant} ALL
                DEPENDS ${avm_name}-${jit_target_arch_variant}.avm
            )
            add_dependencies(${avm_name} ${avm_name}_${jit_target_arch_variant})
        endforeach()
    endif()
endmacro()


macro(pack_test test_avm_name)
    set(pack_test_${test_avm_name}_archives ${CMAKE_CURRENT_BINARY_DIR}/${test_avm_name}_lib.avm)
    set(pack_test_${test_avm_name}_archive_targets ${test_avm_name}_lib)

    if(AVM_DISABLE_JIT)
        set(precompiled_suffix "")
    else()
        set(precompiled_suffix "-${AVM_JIT_TARGET_ARCH}")
        set(pack_test_${test_avm_name}_archives ${pack_test_${test_avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/jit/src/jit${precompiled_suffix}.avm)
        set(pack_test_${test_avm_name}_archive_targets ${pack_test_${test_avm_name}_archive_targets} jit)
    endif()
    foreach(archive_name ${ARGN})
        if(${archive_name} MATCHES "^estdlib$")
            set(pack_test_${test_avm_name}_archives ${pack_test_${test_avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/src/${archive_name}${precompiled_suffix}.avm)
        else()
            set(pack_test_${test_avm_name}_archives ${pack_test_${test_avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/src/${archive_name}.avm)
        endif()
        set(pack_test_${test_avm_name}_archive_targets ${pack_test_${test_avm_name}_archive_targets} ${archive_name})
    endforeach()

    if(AVM_RELEASE)
        set(INCLUDE_LINES "--remove_lines")
    else()
        set(INCLUDE_LINES "")
    endif()

    add_custom_command(
        OUTPUT tests.beam
        DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/tests.erl
        COMMAND erlc +debug_info -I ${CMAKE_SOURCE_DIR}/libs/include ${CMAKE_CURRENT_SOURCE_DIR}/tests.erl
        VERBATIM
    )

    # Optional extra normal files to include in the AVM.  The paths are
    # passed to packbeam as-is, so relative paths (resolved against the
    # build directory of this CMakeLists) determine the names of the entries
    # in the AVM file, as expected by atomvm:read_priv/2.  Absolute paths are
    # used for the build dependencies.
    set(pack_test_${test_avm_name}_extra_files_deps "")
    foreach(_pack_test_extra_file IN LISTS pack_test_${test_avm_name}_extra_files)
        if(NOT IS_ABSOLUTE "${_pack_test_extra_file}")
            list(APPEND pack_test_${test_avm_name}_extra_files_deps
                "${CMAKE_CURRENT_BINARY_DIR}/${_pack_test_extra_file}")
        else()
            list(APPEND pack_test_${test_avm_name}_extra_files_deps "${_pack_test_extra_file}")
        endif()
    endforeach()

    add_custom_command(
        OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/${test_avm_name}.avm
        DEPENDS ${pack_test_${test_avm_name}_archive_targets} ${pack_test_${test_avm_name}_archives} PackBEAM tests.beam ${pack_test_${test_avm_name}_extra_files_deps}
        COMMAND ${CMAKE_BINARY_DIR}/tools/packbeam/packbeam create ${INCLUDE_LINES} ${CMAKE_CURRENT_BINARY_DIR}/${test_avm_name}.avm ${CMAKE_CURRENT_BINARY_DIR}/tests.beam ${pack_test_${test_avm_name}_archives} ${pack_test_${test_avm_name}_extra_files}
        COMMENT "Packing runnable ${test_avm_name}.avm"
        VERBATIM
    )

    add_custom_target(
        ${test_avm_name} ALL
        DEPENDS ${test_avm_name}.avm
    )
endmacro()

macro(pack_eunit test_avm_name)
    set(pack_eunit_${test_avm_name}_archives ${CMAKE_CURRENT_BINARY_DIR}/${test_avm_name}_lib.avm)
    set(pack_eunit_${test_avm_name}_archive_targets ${test_avm_name}_lib)

    if(AVM_DISABLE_JIT)
        set(precompiled_suffix "")
    else()
        set(precompiled_suffix "-${AVM_JIT_TARGET_ARCH}")
        set(pack_eunit_${test_avm_name}_archives ${pack_eunit_${test_avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/jit/src/jit${precompiled_suffix}.avm)
        set(pack_eunit_${test_avm_name}_archive_targets ${pack_eunit_${test_avm_name}_archive_targets} jit)
    endif()
    foreach(archive_name ${ARGN})
        if(${archive_name} MATCHES "^estdlib$")
            set(pack_eunit_${test_avm_name}_archives ${pack_eunit_${test_avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/src/${archive_name}${precompiled_suffix}.avm)
        else()
            set(pack_eunit_${test_avm_name}_archives ${pack_eunit_${test_avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/src/${archive_name}.avm)
        endif()
        set(pack_eunit_${test_avm_name}_archive_targets ${pack_eunit_${test_avm_name}_archive_targets} ${archive_name})
    endforeach()

    if(AVM_RELEASE)
        set(INCLUDE_LINES "--remove_lines")
    else()
        set(INCLUDE_LINES "")
    endif()

    add_custom_command(
        OUTPUT ${test_avm_name}.avm
        DEPENDS ${pack_eunit_${test_avm_name}_archive_targets} ${pack_eunit_${test_avm_name}_archives} PackBEAM ${CMAKE_BINARY_DIR}/libs/etest/src/beams/eunit.beam
        COMMAND ${CMAKE_BINARY_DIR}/tools/packbeam/packbeam create ${INCLUDE_LINES} ${CMAKE_CURRENT_BINARY_DIR}/${test_avm_name}.avm ${CMAKE_BINARY_DIR}/libs/etest/src/beams/eunit.beam ${pack_eunit_${test_avm_name}_archives}
        COMMENT "Packing runnable ${test_avm_name}.avm"
        VERBATIM
    )

    add_custom_target(
        ${test_avm_name} ALL
        DEPENDS ${test_avm_name}.avm etest
    )
endmacro()

macro(pack_uf2 avm_name main)

    add_custom_command(
        OUTPUT ${main}.beam
        COMMAND erlc +debug_info -I ${CMAKE_SOURCE_DIR}/libs/include ${CMAKE_CURRENT_SOURCE_DIR}/${main}.erl
        DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/${main}.erl
        COMMENT "Compiling ${main}.erl"
        VERBATIM
    )

    add_custom_target(
        ${avm_name}_main
        DEPENDS ${main}.beam
    )

    foreach(archive_name ${ARGN})
        if(NOT ${archive_name} STREQUAL "exavmlib")
            set(pack_uf2_${avm_name}_archives ${pack_uf2_${avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/src/${archive_name}.avm)
        else()
            set(pack_uf2_${avm_name}_archives ${pack_uf2_${avm_name}_archives} ${CMAKE_BINARY_DIR}/libs/${archive_name}/lib/${archive_name}.avm)
        endif()
        set(pack_uf2_${avm_name}_archive_targets ${pack_uf2_${avm_name}_archive_targets} ${archive_name})
    endforeach()

    if(AVM_RELEASE)
        set(INCLUDE_LINES "--remove_lines")
    else()
        set(INCLUDE_LINES "")
    endif()
    set(PACKBEAM_PRUNE_ARGS "")
    if(AVM_PRUNE_RUNNABLES)
        set(PACKBEAM_PRUNE_ARGS "-p")
    endif()

    add_custom_command(
        OUTPUT ${avm_name}.avm
        DEPENDS ${avm_name}_main ${main}.beam ${pack_uf2_${avm_name}_archives} ${pack_uf2_${avm_name}_archive_targets} PackBEAM
        COMMAND ${CMAKE_BINARY_DIR}/tools/packbeam/packbeam create ${INCLUDE_LINES} ${PACKBEAM_PRUNE_ARGS} -s ${main} ${avm_name}.avm ${main}.beam ${pack_uf2_${avm_name}_archives}
        COMMENT "Packing runnable ${avm_name}.avm"
        VERBATIM
    )

    add_custom_command(
        OUTPUT ${avm_name}.uf2
        DEPENDS ${avm_name}.avm UF2Tool
        COMMAND ${CMAKE_BINARY_DIR}/tools/uf2tool/uf2tool create -o ${avm_name}.uf2 -f universal -s 0x10180000 ${avm_name}.avm
        COMMENT "Creating UF2 file ${avm_name}.uf2"
        VERBATIM
    )

    add_custom_target(
        ${avm_name} ALL
        DEPENDS ${avm_name}.uf2
    )
endmacro()
