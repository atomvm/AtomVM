#
# This file is part of AtomVM.
#
# Copyright 2022 Paul Guyot <pguyot@kallisys.net>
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

set(HEADER_FILES
    gpiodriver.h
    platform_defaultatoms.h
    platform_smp.h
    rp2_sys.h
    ../../../../libAtomVM/otp_crypto.h
    ../../../../libAtomVM/portnifloader.h
)

set(SOURCE_FILES
    gpiodriver.c
    i2cdriver.c
    spidriver.c
    uartdriver.c
    networkdriver.c
    otp_crypto_platform.c
    platform_defaultatoms.c
    platform_nifs.c
    smp.c
    sys.c
    ../../../../libAtomVM/otp_crypto.c
    ../../../../libAtomVM/portnifloader.c
)

if (AVM_USB_CDC_PORT_DRIVER_ENABLED)
    list(APPEND SOURCE_FILES usb_cdc_driver.c usb_descriptors.c)
endif()

set(
    PLATFORM_LIB_SUFFIX
    ${CMAKE_SYSTEM_NAME}-${CMAKE_SYSTEM_PROCESSOR}
)

add_library(libAtomVM${PLATFORM_LIB_SUFFIX} STATIC ${SOURCE_FILES} ${HEADER_FILES})
target_compile_features(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC c_std_11)
if(CMAKE_COMPILER_IS_GNUCC)
    target_compile_options(libAtomVM${PLATFORM_LIB_SUFFIX} PRIVATE -Wall -pedantic -Wextra)
endif()

# Server-side TLS uses the certificate and key parsing of mbedTLS.  It is
# disabled by default to save flash and memory.
option(SERVER_TLS_ENABLE "Enable server-side TLS (certificate/key management)" OFF)

if (SERVER_TLS_ENABLE)
    target_compile_definitions(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ATOMVM_SERVER_TLS)
    if (TARGET pico_mbedtls_headers)
        # The ssl module reads PEM-encoded certificates and keys: enable their
        # parsing, which the mbedTLS configuration of this platform leaves out.
        target_compile_definitions(pico_mbedtls_headers INTERFACE MBEDTLS_BASE64_C MBEDTLS_PEM_PARSE_C)
    endif()
endif()

target_link_libraries(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC libAtomVM)
target_compile_definitions(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC ATOMVM_HAS_MBEDTLS)
target_link_libraries(
    libAtomVM${PLATFORM_LIB_SUFFIX}
    PUBLIC
        hardware_gpio
        hardware_i2c
        hardware_spi
        hardware_uart
        hardware_sync
        pico_float
        pico_mbedtls
        pico_multicore
        pico_platform
        pico_runtime
        pico_sync
        pico_time)

if (PICO_RP2040)
    target_link_libraries(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC hardware_rtc)
endif()

if (NOT AVM_USE_32BIT_FLOAT)
    target_link_libraries(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC pico_double)
endif()

if (PICO_CYW43_SUPPORTED)
    set(BTSTACK_ROOT ${PICO_SDK_PATH}/lib/btstack)
    set(BTSTACK_3RD_PARTY_PATH ${BTSTACK_ROOT}/3rd-party)

    add_library(pan_lwip_dhserver INTERFACE)
    target_sources(pan_lwip_dhserver INTERFACE
        ${BTSTACK_3RD_PARTY_PATH}/lwip/dhcp-server/dhserver.c
    )
    target_include_directories(pan_lwip_dhserver INTERFACE
        ${BTSTACK_3RD_PARTY_PATH}/lwip/dhcp-server
    )
    target_compile_options(libAtomVM${PLATFORM_LIB_SUFFIX} PRIVATE -DHAVE_LWIP_RAW=1)
    target_sources(
        libAtomVM${PLATFORM_LIB_SUFFIX}
        PRIVATE
            ../../../../libAtomVM/inet.c
            otp_socket_platform.c
            ../../../../libAtomVM/otp_socket.c
            otp_ssl_platform.c
            ../../../../libAtomVM/otp_ssl.c
            ../../../../libAtomVM/inet.h
            otp_socket_platform.h
            ../../../../libAtomVM/otp_socket.h
            ../../../../libAtomVM/otp_ssl.h
            otp_net_lwip_raw.c
            otp_net_lwip_raw.h)
    target_link_libraries(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC pico_cyw43_arch_lwip_threadsafe_background pico_lwip_sntp INTERFACE pan_lwip_dhserver)
    target_link_options(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC "SHELL:-Wl,-u -Wl,networkregister_port_driver -Wl,-u -Wl,otp_socket_nif -Wl,-u -Wl,otp_net_nif -Wl,-u -Wl,otp_ssl_nif")

    include(CheckSymbolExists)

    define_if_function_exists(libAtomVM${PLATFORM_LIB_SUFFIX} getservbyname "netdb.h" PRIVATE HAVE_SERVBYNAME)
    define_if_function_exists(libAtomVM${PLATFORM_LIB_SUFFIX} gethostname "unistd.h" PRIVATE HAVE_GETHOSTNAME)
endif()

if (NOT AVM_DISABLE_JIT)
    target_sources(
        libAtomVM${PLATFORM_LIB_SUFFIX}
        PRIVATE
            jit_stream_flash_platform.c
            ../../../../libAtomVM/jit_stream_flash.c
            jit_stream_flash_platform.h
            ../../../../libAtomVM/jit_stream_flash.h
    )
    target_link_options(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC "SHELL:-Wl,-u -Wl,jit_stream_flash_get_nif")
endif()

target_link_options(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC "SHELL:-Wl,-u -Wl,gpio_nif -Wl,-u -Wl,i2c_nif -Wl,-u -Wl,spi_nif -Wl,-u -Wl,uart_nif -Wl,-u -Wl,otp_crypto_nif")

if (AVM_USB_CDC_PORT_DRIVER_ENABLED)
    target_compile_definitions(libAtomVM${PLATFORM_LIB_SUFFIX} PRIVATE
        AVM_USB_CDC_PORT_DRIVER_ENABLED
        USBD_VID=${AVM_USB_CDC_VID}
        USBD_PID=${AVM_USB_CDC_PID}
        "USBD_MANUFACTURER=\"${AVM_USB_CDC_MANUFACTURER}\""
        "USBD_PRODUCT=\"${AVM_USB_CDC_PRODUCT}\""
        "USBD_INTERFACE_NAME=\"${AVM_USB_CDC_INTERFACE_NAME}\""
    )
    target_link_libraries(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC tinyusb_device)
    target_link_options(libAtomVM${PLATFORM_LIB_SUFFIX} PUBLIC "SHELL:-Wl,-u -Wl,usb_cdcregister_port_driver")
endif()
