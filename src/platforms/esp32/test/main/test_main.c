/*
 * This file is part of AtomVM.
 *
 * Copyright 2022 Davide Bettio <davide@uninstall.it>
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *    http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

#include "unity.h"
#include <errno.h>
#include <stdio.h>
#include <string.h>

#include <avmpack.h>
#include <context.h>
#include <globalcontext.h>
#include <module.h>
#include <nifs.h>
#include <platform_defaultatoms.h>

#include "esp32_sys.h"
#include "sys.h"

#include <driver/sdmmc_host.h>

// Since IDF v6 it's a separate component
#if ESP_IDF_VERSION_MAJOR >= 6 && CONFIG_ETH_USE_OPENETH
#include "esp_eth_phy_dp83848.h"
#endif

#include <esp_eth.h>
#include <esp_event.h>
#include <esp_idf_version.h>
#include <esp_log.h>
#include <esp_netif.h>
#include <esp_vfs.h>
#include <esp_vfs_fat.h>
#include <lwip/dns.h>
#include <sdmmc_cmd.h>

extern const uint8_t main_avm[] asm("_binary_esp32_test_modules_avm_start");
extern const size_t size asm("esp32_test_modules_avm_length");

#ifndef AVM_NO_SMP
#include "smp.h"
#endif

#define TAG "AtomVM"

const struct Nif *platform_nifs_get_nif(const char *nifname);

TEST_CASE("atomvm_platform_0", "[platform_nifs]")
{
    const struct Nif *nif = platform_nifs_get_nif("atomvm:platform/0");
    TEST_ASSERT(nif->nif_ptr(NULL, 0, NULL) == ESP32_ATOM);
}

TEST_CASE("atomvm_missing_0", "[platform_nifs]")
{
    const struct Nif *nif = platform_nifs_get_nif("atomvm:missing/0");
    TEST_ASSERT(nif == NULL);
}

// Configure OPEN_ETH usage for QEMU targets.
#if CONFIG_ETH_USE_OPENETH
// Derived from:
// https://github.com/espressif/esp-idf/blob/release/v4.4/examples/common_components/protocol_examples_common/connect.c

#define CONFIG_EXAMPLE_ETH_PHY_ADDR 1
#define CONFIG_EXAMPLE_ETH_PHY_RST_GPIO 5

static esp_eth_handle_t s_eth_handle = NULL;
static esp_eth_mac_t *s_mac = NULL;
static esp_eth_phy_t *s_phy = NULL;
static esp_eth_netif_glue_handle_t s_eth_glue = NULL;

static esp_netif_t *eth_start(void)
{
    char *desc;
    esp_netif_inherent_config_t esp_netif_config = ESP_NETIF_INHERENT_DEFAULT_ETH();
    // Prefix the interface description with the module TAG
    // Warning: the interface desc is used in tests to capture actual connection details (IP, gw, mask)
    asprintf(&desc, "%s: %s", TAG, esp_netif_config.if_desc);
    esp_netif_config.if_desc = desc;
    esp_netif_config.route_prio = 64;
    esp_netif_config_t netif_config = {
        .base = &esp_netif_config,
        .stack = ESP_NETIF_NETSTACK_DEFAULT_ETH
    };
    esp_netif_t *netif = esp_netif_new(&netif_config);
    TEST_ASSERT(netif != NULL);
    free(desc);

    eth_mac_config_t mac_config = ETH_MAC_DEFAULT_CONFIG();
    eth_phy_config_t phy_config = ETH_PHY_DEFAULT_CONFIG();
    phy_config.phy_addr = CONFIG_EXAMPLE_ETH_PHY_ADDR;
    phy_config.reset_gpio_num = CONFIG_EXAMPLE_ETH_PHY_RST_GPIO;
    phy_config.autonego_timeout_ms = 100;
    s_mac = esp_eth_mac_new_openeth(&mac_config);
    s_phy = esp_eth_phy_new_dp83848(&phy_config);

    // Install Ethernet driver
    esp_eth_config_t config = ETH_DEFAULT_CONFIG(s_mac, s_phy);
    ESP_ERROR_CHECK(esp_eth_driver_install(&config, &s_eth_handle));
    // combine driver with netif
    s_eth_glue = esp_eth_new_netif_glue(s_eth_handle);
    esp_netif_attach(netif, s_eth_glue);

    esp_eth_start(s_eth_handle);
    return netif;
}

static void eth_stop(esp_netif_t *eth_netif)
{
    ESP_ERROR_CHECK(esp_eth_stop(s_eth_handle));
    ESP_ERROR_CHECK(esp_eth_del_netif_glue(s_eth_glue));
    ESP_ERROR_CHECK(esp_eth_driver_uninstall(s_eth_handle));
    ESP_ERROR_CHECK(s_phy->del(s_phy));
    ESP_ERROR_CHECK(s_mac->del(s_mac));

    esp_netif_destroy(eth_netif);
}
#endif

static void prepare_event_queue(void)
{
    esp32_sys_queue_init();

    QueueSetMemberHandle_t source;
    while ((source = xQueueSelectFromSet(event_set, 0)) != NULL) {
        if (UNLIKELY(source != event_queue)) {
            fprintf(stderr, "Stale member in ESP32 event queue set.\n");
            AVM_ABORT();
        }

        void *ignored;
        if (UNLIKELY(xQueueReceive(event_queue, &ignored, 0) != pdTRUE)) {
            AVM_ABORT();
        }
    }
}

term avm_test_case(const char *test_module)
{
    prepare_event_queue();

    GlobalContext *glb = globalcontext_new();
    TEST_ASSERT(glb != NULL);

    port_driver_init_all(glb);
    nif_collection_init_all(glb);

    uint32_t main_avm_size;
    TEST_ASSERT(avmpack_compute_size(main_avm, size, &main_avm_size));

    struct ConstAVMPack *avmpack_data = malloc(sizeof(struct ConstAVMPack));
    TEST_ASSERT(avmpack_data != NULL);

    avmpack_data_init(&avmpack_data->base, &const_avm_pack_info, main_avm_size);
    avmpack_data->base.in_use = true;
    avmpack_data->base.data = main_avm;
    synclist_append(&glb->avmpack_data, &avmpack_data->base.avmpack_head);

    Module *mod = globalcontext_load_module_from_avm(glb, test_module);
    TEST_ASSERT(mod != NULL);

    globalcontext_insert_module(glb, mod);

    Context *ctx = context_new(glb);
    TEST_ASSERT(ctx != NULL);
    ctx->leader = 1;

    ESP_LOGI(TAG, "Running start/0 from %s...\n", test_module);

    context_execute_loop(ctx, mod, "start", 0);
    term ret_value = ctx->x[0];

    fprintf(stdout, "AtomVM finished with return value: ");
    term_display(stdout, ret_value, ctx);
    fprintf(stdout, "\n");

    context_destroy(ctx);

    nif_collection_destroy_all(glb);
    port_driver_destroy_all(glb);

    globalcontext_destroy(glb);

    return ret_value;
}

#ifndef AVM_NO_JIT
TEST_CASE("test_jit_compile", "[test_run]")
{
    prepare_event_queue();

    GlobalContext *glb = globalcontext_new();
    TEST_ASSERT(glb != NULL);

    port_driver_init_all(glb);
    nif_collection_init_all(glb);

    uint32_t main_avm_size;
    TEST_ASSERT(avmpack_compute_size(main_avm, size, &main_avm_size));

    struct ConstAVMPack *avmpack_data = malloc(sizeof(struct ConstAVMPack));
    TEST_ASSERT(avmpack_data != NULL);
    avmpack_data_init(&avmpack_data->base, &const_avm_pack_info, main_avm_size);
    avmpack_data->base.in_use = true;
    avmpack_data->base.data = main_avm;
    synclist_append(&glb->avmpack_data, &avmpack_data->base.avmpack_head);

    // Pre-load test_jit_simple (JIT precompiled) before running test_jit_compile.
    // test_jit_compile:start/0 calls test_jit_simple:run/0 to verify that one
    // JIT-precompiled module can call another.
    Module *jit_simple_mod = globalcontext_load_module_from_avm(glb, "test_jit_simple.beam");
    TEST_ASSERT(jit_simple_mod != NULL);
    globalcontext_insert_module(glb, jit_simple_mod);

    Module *mod = globalcontext_load_module_from_avm(glb, "test_jit_compile.beam");
    TEST_ASSERT(mod != NULL);
    globalcontext_insert_module(glb, mod);

    Context *ctx = context_new(glb);
    TEST_ASSERT(ctx != NULL);
    ctx->leader = 1;

    ESP_LOGI(TAG, "Running start/0 from test_jit_compile.beam...\n");
    context_execute_loop(ctx, mod, "start", 0);
    term ret_value = ctx->x[0];

    context_destroy(ctx);
    nif_collection_destroy_all(glb);
    port_driver_destroy_all(glb);
    globalcontext_destroy(glb);

    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

TEST_CASE("test_esp_partition", "[test_run]")
{
    term ret_value = avm_test_case("test_esp_partition.beam");
    TEST_ASSERT(term_to_int(ret_value) == 0);
}

TEST_CASE("test_esp_timer_get_time", "[test_run]")
{
    term ret_value = avm_test_case("test_esp_timer_get_time.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_nvs", "[test_run]")
{
    term ret_value = avm_test_case("test_nvs.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

// User SPI peripherals are not emulated on all QEMU targets. Run on Wokwi.
#if CONFIG_AVM_ENABLE_SPI_PORT_DRIVER && !CONFIG_ETH_USE_OPENETH
TEST_CASE("test_spi", "[test_run]")
{
    term ret_value = avm_test_case("test_spi.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

// SDMMC is currently only exercised on the ESP32 QEMU target.
#if CONFIG_IDF_TARGET_ESP32 && CONFIG_ETH_USE_OPENETH
TEST_CASE("test_file", "[test_run]")
{
    esp_vfs_fat_sdmmc_mount_config_t mount_config = {
        .format_if_mount_failed = true,
        .max_files = 5,
        .allocation_unit_size = 16 * 1024
    };
    sdmmc_card_t *card;
    const char mount_point[] = "/sdcard";
    ESP_LOGI(TAG, "Initializing SD card");

    ESP_LOGI(TAG, "Using SDMMC peripheral");
    // By default, SD card frequency is initialized to SDMMC_FREQ_DEFAULT (20MHz)
    // For setting a specific frequency, use host.max_freq_khz (range 400kHz - 40MHz for SDMMC)
    // Example: for fixed frequency of 10MHz, use host.max_freq_khz = 10000;
    sdmmc_host_t host = SDMMC_HOST_DEFAULT();

    // This initializes the slot without card detect (CD) and write protect (WP) signals.
    // Modify slot_config.gpio_cd and slot_config.gpio_wp if your board has these signals.
    sdmmc_slot_config_t slot_config = SDMMC_SLOT_CONFIG_DEFAULT();

    ESP_LOGI(TAG, "Mounting filesystem");
    // With qemu, this logs "sdmmc_req: sdmmc_host_wait_for_event returned 0x107" twice with v4.4.4, but it eventually succeeds.
    // See: https://github.com/espressif/qemu/issues/38
    esp_err_t ret = esp_vfs_fat_sdmmc_mount(mount_point, &host, &slot_config, &mount_config, &card);

    TEST_ASSERT(ret == ESP_OK);

    sdmmc_card_print_info(stdout, card);

    term ret_value = avm_test_case("test_file.beam");

    esp_vfs_fat_sdcard_unmount(mount_point, card);
    ESP_LOGI(TAG, "Card unmounted");

    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

#if CONFIG_AVM_ENABLE_UART_PORT_DRIVER && CONFIG_ESP_CONSOLE_UART_NUM != 1
TEST_CASE("test_uart_mode", "[test_run]")
{
    term ret_value = avm_test_case("test_uart_mode.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

// SPI SD CARD, is configured for esp32 simulator in diagram.esp32.json
#if (!CONFIG_ETH_USE_OPENETH && CONFIG_IDF_TARGET_ESP32)

TEST_CASE("test_i2c", "[test_run]")
{
    term ret_value = avm_test_case("test_i2c.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_file", "[test_run]")
{
    esp_vfs_fat_sdmmc_mount_config_t mount_config = {
        .format_if_mount_failed = true,
        .max_files = 5,
        .allocation_unit_size = 16 * 1024
    };
    sdmmc_card_t *card;
    const char mount_point[] = "/sdcard";
    ESP_LOGI(TAG, "Initializing SD card");

    ESP_LOGI(TAG, "Using SDSPI peripheral");
    // By default, SD card frequency is initialized to SDMMC_FREQ_DEFAULT (20MHz)
    // For setting a specific frequency, use host.max_freq_khz (range 400kHz - 40MHz for SDMMC)
    // Example: for fixed frequency of 10MHz, use host.max_freq_khz = 10000;
    sdmmc_host_t host = SDSPI_HOST_DEFAULT();

    // This initializes the slot without card detect (CD) and write protect (WP) signals.
    // Modify slot_config.gpio_cd and slot_config.gpio_wp if your board has these signals.
    sdspi_device_config_t slot_config = SDSPI_DEVICE_CONFIG_DEFAULT();

    ESP_LOGI(TAG, "Mounting filesystem");

#if SOC_SPI_PERIPH_NUM > 2
    host.slot = SPI3_HOST;
#elif SOC_SPI_PERIPH_NUM <= 2
    host.slot = SPI2_HOST;
#else
    host.slot = SPI2_HOST;
#endif

    spi_bus_config_t bus_cfg = {
        .mosi_io_num = 23,
        .miso_io_num = 19,
        .sclk_io_num = 18,
        .quadwp_io_num = -1,
        .quadhd_io_num = -1,
        .max_transfer_sz = 4000
    };
    esp_err_t ret2 = spi_bus_initialize(host.slot, &bus_cfg, SDSPI_DEFAULT_DMA);
    if (ret2 != ESP_OK) {
        ESP_LOGE(TAG, "Failed to initialize bus.");
        return;
    }

    // This initializes the slot without card detect (CD) and write protect (WP) signals.
    // Modify slot_config.gpio_cd and slot_config.gpio_wp if your board has these signals.
    slot_config.gpio_cs = 5;
    slot_config.host_id = host.slot;

    ESP_LOGI(TAG, "Mounting filesystem");
    esp_err_t ret = esp_vfs_fat_sdspi_mount(mount_point, &host, &slot_config, &mount_config, &card);

    TEST_ASSERT(ret == ESP_OK);

    sdmmc_card_print_info(stdout, card);

    term ret_value = avm_test_case("test_file.beam");
    TEST_ASSERT(ret_value == OK_ATOM);

    esp_vfs_fat_sdcard_unmount(mount_point, card);
    ESP_LOGI(TAG, "Card unmounted");
}
#endif

TEST_CASE("test_list_to_atom", "[test_run]")
{
    term ret_value = avm_test_case("test_list_to_atom.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

#ifdef AVM_CREATE_STACKTRACES
TEST_CASE("test_no_line_info_stacktrace", "[test_run]")
{
    term ret_value = avm_test_case("test_no_line_info_stacktrace.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

TEST_CASE("test_list_to_binary", "[test_run]")
{
    term ret_value = avm_test_case("test_list_to_binary.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_md5", "[test_run]")
{
    term ret_value = avm_test_case("test_md5.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_crypto", "[test_run]")
{
    term ret_value = avm_test_case("test_crypto.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_monotonic_time", "[test_run]")
{
    term ret_value = avm_test_case("test_monotonic_time.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

#if CONFIG_IDF_TARGET_ESP32 && CONFIG_ETH_USE_OPENETH
TEST_CASE("test_mount", "[test_run]")
{
    term ret_value = avm_test_case("test_mount.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

struct pipefs_global_ctx
{
    int max_fd;
    uint8_t byte;
    bool has_byte;
    bool is_select;
    int select_nfds;
    esp_vfs_select_sem_t select_sem;
    fd_set *readfds;
    fd_set *writefds;
    fd_set readfds_orig;
    fd_set writefds_orig;
};

static struct pipefs_global_ctx pipefs_global_ctx;

static ssize_t pipefs_write(int fd, const void *data, size_t size)
{
    UNUSED(fd);

    if (size == 0) {
        return 0;
    }
    if (pipefs_global_ctx.has_byte) {
        errno = EAGAIN;
        return -1;
    }
    pipefs_global_ctx.has_byte = true;
    pipefs_global_ctx.byte = *((uint8_t *) data);
    if (pipefs_global_ctx.is_select) {
        // Notify any reader.
        bool notify = false;
        for (int i = 0; i < pipefs_global_ctx.select_nfds; i++) {
            if (FD_ISSET(i, &pipefs_global_ctx.readfds_orig)) {
                FD_SET(i, pipefs_global_ctx.readfds);
                notify = true;
            }
        }
        if (notify) {
            esp_vfs_select_triggered(pipefs_global_ctx.select_sem);
        }
    }
    return 1;
}

static ssize_t pipefs_read(int fd, void *data, size_t size)
{
    UNUSED(fd);

    if (size == 0) {
        return 0;
    }
    if (!pipefs_global_ctx.has_byte) {
        errno = EAGAIN;
        return -1;
    }
    pipefs_global_ctx.has_byte = false;
    *((uint8_t *) data) = pipefs_global_ctx.byte;
    if (pipefs_global_ctx.is_select) {
        // Notify any writer.
        bool notify = false;
        for (int i = 0; i < pipefs_global_ctx.select_nfds; i++) {
            if (FD_ISSET(i, &pipefs_global_ctx.writefds_orig)) {
                FD_SET(i, pipefs_global_ctx.writefds);
                notify = true;
            }
        }
        if (notify) {
            esp_vfs_select_triggered(pipefs_global_ctx.select_sem);
        }
    }
    return 1;
}

static int pipefs_open(const char *path, int flags, int mode)
{
    return ++pipefs_global_ctx.max_fd;
}

static int pipefs_close(int fd)
{
    UNUSED(fd);
    return 0;
}

static esp_err_t pipefs_start_select(int nfds, fd_set *readfds, fd_set *writefds, fd_set *exceptfds, esp_vfs_select_sem_t sem, void **end_select_args)
{
    // Cannot select twice in parallel
    if (pipefs_global_ctx.is_select) {
        return ESP_ERR_INVALID_STATE;
    }

    pipefs_global_ctx.select_nfds = nfds;
    pipefs_global_ctx.readfds = readfds;
    pipefs_global_ctx.readfds_orig = *readfds;
    pipefs_global_ctx.writefds = writefds;
    pipefs_global_ctx.writefds_orig = *writefds;
    pipefs_global_ctx.select_sem = sem;
    pipefs_global_ctx.is_select = true;
    FD_ZERO(readfds);
    FD_ZERO(writefds);
    FD_ZERO(exceptfds);

    // Notify based on current state.
    bool notify = false;
    for (int i = 0; i < pipefs_global_ctx.select_nfds; i++) {
        if (pipefs_global_ctx.has_byte) {
            if (FD_ISSET(i, &pipefs_global_ctx.readfds_orig)) {
                FD_SET(i, pipefs_global_ctx.readfds);
                notify = true;
            }
        } else {
            if (FD_ISSET(i, &pipefs_global_ctx.writefds_orig)) {
                FD_SET(i, pipefs_global_ctx.writefds);
                notify = true;
            }
        }
    }
    if (notify) {
        esp_vfs_select_triggered(pipefs_global_ctx.select_sem);
    }

    return ESP_OK;
}

static esp_err_t pipefs_end_select(void *end_select_args)
{
    if (!pipefs_global_ctx.is_select) {
        return ESP_ERR_INVALID_STATE;
    }
    pipefs_global_ctx.is_select = false;
    return ESP_OK;
}

TEST_CASE("test_select", "[test_run]")
{
    esp_vfs_t pipefs = {
        .flags = ESP_VFS_FLAG_DEFAULT,
        .write = &pipefs_write,
        .open = &pipefs_open,
        .read = &pipefs_read,
        .close = &pipefs_close,
        .start_select = &pipefs_start_select,
        .end_select = &pipefs_end_select,
    };
    pipefs_global_ctx.has_byte = false;
    pipefs_global_ctx.is_select = false;
    pipefs_global_ctx.max_fd = 0;

    ESP_ERROR_CHECK(esp_vfs_register("/pipe", &pipefs, NULL));

    term ret_value = avm_test_case("test_select.beam");

    esp_vfs_unregister("/pipe");

    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_select_dead_process", "[test_run]")
{
    esp_vfs_t pipefs = {
        .flags = ESP_VFS_FLAG_DEFAULT,
        .write = &pipefs_write,
        .open = &pipefs_open,
        .read = &pipefs_read,
        .close = &pipefs_close,
        .start_select = &pipefs_start_select,
        .end_select = &pipefs_end_select,
    };
    pipefs_global_ctx.has_byte = false;
    pipefs_global_ctx.is_select = false;
    pipefs_global_ctx.max_fd = 0;

    ESP_ERROR_CHECK(esp_vfs_register("/pipe", &pipefs, NULL));

    term ret_value = avm_test_case("test_select_dead_process.beam");

    esp_vfs_unregister("/pipe");

    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_time_and_processes", "[test_run]")
{
    term ret_value = avm_test_case("test_time_and_processes.beam");
    TEST_ASSERT(term_to_int(ret_value) == 6);
}

TEST_CASE("test_system_architecture", "[test_run]")
{
    term ret_value = avm_test_case("test_system_architecture.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_tz", "[test_run]")
{
    term ret_value = avm_test_case("test_tz.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_deep_sleep_hold", "[test_run]")
{
    term ret_value = avm_test_case("test_deep_sleep_hold.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

#ifndef AVM_NO_SMP
TEST_CASE("atomvm_smp_0", "[smp]")
{
    int cores = smp_get_online_processors();
    ESP_LOGI(TAG, "Got %i cores\n", cores);
    TEST_ASSERT(cores == 2);
}
#endif

#if !defined(AVM_NO_SMP) && defined(AVM_TASK_DRIVER_ENABLED)
TEST_CASE("globalcontext_send_message_from_task_dead_process", "[globalcontext]")
{
    GlobalContext *glb = globalcontext_new();
    TEST_ASSERT(glb != NULL);

    Context *dead = context_new(glb);
    TEST_ASSERT(dead != NULL);
    int32_t dead_process_id = dead->process_id;
    Context *live = context_new(glb);
    TEST_ASSERT(live != NULL);
    context_destroy(dead);

    Message *message = mailbox_message_create_normal_message_from_term(OK_ATOM);
    TEST_ASSERT(message != NULL);
    enum SendMessageResult result = globalcontext_post_message_from_task(glb, dead_process_id, message);
    if (result != SEND_MESSAGE_OK) {
        mailbox_message_dispose_unsent(message, glb, false);
    }
    TEST_ASSERT_EQUAL(SEND_MESSAGE_PROCESS_NOT_FOUND, result);

    Context *next = context_new(glb);
    TEST_ASSERT(next != NULL);
    context_destroy(next);
    context_destroy(live);
    globalcontext_destroy(glb);
}
#endif

#if CONFIG_ETH_USE_OPENETH
static volatile bool network_got_ip = false;

static void got_ip_event_handler(void *arg, esp_event_base_t event_base, int32_t event_id, void *event_data)
{
    ESP_LOGI("NETWORK", "ETH GOT IP");
    network_got_ip = true;
}

TEST_CASE("test_net", "[test_run]")
{
    // esp_netif_init() was called by network_driver_init
    ESP_LOGI(TAG, "Registering handler\n");
    network_got_ip = false;
    ESP_ERROR_CHECK(esp_event_handler_register(IP_EVENT, IP_EVENT_ETH_GOT_IP, &got_ip_event_handler, NULL));
    ESP_LOGI(TAG, "Starting network\n");
    esp_netif_t *eth_netif = eth_start();

    while (!network_got_ip) {
        vTaskDelay(1);
    }

    term ret_value = avm_test_case("test_net.beam");

    ESP_LOGI(TAG, "Stopping network\n");
    eth_stop(eth_netif);

    TEST_ASSERT(ret_value == OK_ATOM);
}

// Runs in the lwIP thread: the DNS servers belong to it. Swaps the servers in
// ctx with the ones lwIP has.
static esp_err_t swap_dns(void *ctx)
{
    ip_addr_t *servers = ctx;
    for (int i = 0; i < 2; i++) {
        ip_addr_t previous = *dns_getserver(i);
        dns_setserver(i, &servers[i]);
        servers[i] = previous;
    }
    return ESP_OK;
}

TEST_CASE("test_net_slow_dns", "[test_run]")
{
    // esp_netif_init() was called by network_driver_init
    network_got_ip = false;
    ESP_ERROR_CHECK(esp_event_handler_register(IP_EVENT, IP_EVENT_ETH_GOT_IP, &got_ip_event_handler, NULL));
    esp_netif_t *eth_netif = eth_start();

    while (!network_got_ip) {
        vTaskDelay(1);
    }

    // Documentation addresses (RFC 5737): nothing answers there
    ip_addr_t servers[2] = { IPADDR4_INIT_BYTES(192, 0, 2, 53), IPADDR4_INIT_BYTES(198, 51, 100, 53) };
    TEST_ASSERT(esp_netif_tcpip_exec(swap_dns, servers) == ESP_OK);
    term ret_value = avm_test_case("test_net_slow_dns.beam");
    TEST_ASSERT(esp_netif_tcpip_exec(swap_dns, servers) == ESP_OK);

    eth_stop(eth_netif);

    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_socket", "[test_run]")
{
    // esp_netif_init() was called by network_driver_init
    ESP_LOGI(TAG, "Registering handler\n");
    network_got_ip = false;
    ESP_ERROR_CHECK(esp_event_handler_register(IP_EVENT, IP_EVENT_ETH_GOT_IP, &got_ip_event_handler, NULL));
    ESP_LOGI(TAG, "Starting network\n");
    esp_netif_t *eth_netif = eth_start();

    while (!network_got_ip) {
        vTaskDelay(1);
    }

    term ret_value = avm_test_case("test_socket.beam");

    ESP_LOGI(TAG, "Stopping network\n");
    eth_stop(eth_netif);

    TEST_ASSERT(term_to_int(ret_value) == 0);
}

TEST_CASE("test_ssl", "[test_run]")
{
    // esp_netif_init() was called by network_driver_init
    ESP_LOGI(TAG, "Registering handler\n");
    network_got_ip = false;
    ESP_ERROR_CHECK(esp_event_handler_register(IP_EVENT, IP_EVENT_ETH_GOT_IP, &got_ip_event_handler, NULL));
    ESP_LOGI(TAG, "Starting network\n");
    esp_netif_t *eth_netif = eth_start();

    while (!network_got_ip) {
        vTaskDelay(1);
    }

    term ret_value = avm_test_case("test_ssl.beam");

    ESP_LOGI(TAG, "Stopping network\n");
    eth_stop(eth_netif);

    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

// Not in JIT-only builds (AVM_NO_EMU): the esp32boot archive there carries
// avm_network as bytecode only, so the network module cannot be loaded.
#if CONFIG_AVM_ENABLE_ETHERNET && CONFIG_ETH_USE_OPENETH \
    && ESP_IDF_VERSION >= ESP_IDF_VERSION_VAL(5, 4, 0) && !defined(AVM_NO_EMU)
TEST_CASE("test_eth", "[test_run]")
{
    // Unlike the cases above, network:start/1 brings Ethernet up itself.
    term ret_value = avm_test_case("test_eth.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

// Runs in the lwIP thread: the DNS servers belong to it.
static esp_err_t seed_dns(void *ctx)
{
    UNUSED(ctx);
    ip_addr_t main_dns = IPADDR4_INIT_BYTES(192, 0, 2, 53);
    ip_addr_t backup_dns = IPADDR4_INIT_BYTES(198, 51, 100, 53);
    dns_setserver(0, &main_dns);
    dns_setserver(1, &backup_dns);
    return ESP_OK;
}

static esp_err_t read_dns(void *ctx)
{
    ip_addr_t *servers = ctx;
    servers[0] = *dns_getserver(0);
    servers[1] = *dns_getserver(1);
    return ESP_OK;
}

TEST_CASE("test_eth_static_dns", "[test_run]")
{
    // lwIP keeps one set of DNS servers for every interface: a fixed Ethernet
    // address must leave the ones another interface (Wi-Fi, PPP) got alone.
    TEST_ASSERT(esp_netif_init() == ESP_OK);
    TEST_ASSERT(esp_netif_tcpip_exec(seed_dns, NULL) == ESP_OK);
    term ret_value = avm_test_case("test_eth_static_dns.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
    ip_addr_t servers[2];
    TEST_ASSERT(esp_netif_tcpip_exec(read_dns, servers) == ESP_OK);
    ip_addr_t main_dns = IPADDR4_INIT_BYTES(192, 0, 2, 53);
    ip_addr_t backup_dns = IPADDR4_INIT_BYTES(198, 51, 100, 53);
    TEST_ASSERT(ip_addr_cmp(&servers[0], &main_dns));
    TEST_ASSERT(ip_addr_cmp(&servers[1], &backup_dns));
}

TEST_CASE("test_eth_teardown", "[test_run]")
{
    // test_eth_teardown.beam starts Ethernet and intentionally returns without
    // calling network:stop(): the network driver destroy callback must release
    // the driver, netif and handlers when the GlobalContext is destroyed. Run
    // it twice, as the second run only succeeds if the first teardown was
    // complete.
    term ret_value = avm_test_case("test_eth_teardown.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
    ret_value = avm_test_case("test_eth_teardown.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

TEST_CASE("test_rtc_slow", "[test_run]")
{
    term ret_value = avm_test_case("test_rtc_slow.beam");
    TEST_ASSERT(term_to_int(ret_value) == 0);
}

// Only test wifi on simulator, not on QEMU
#if !CONFIG_ETH_USE_OPENETH && !CONFIG_IDF_TARGET_ESP32H2 && !CONFIG_IDF_TARGET_ESP32P4
// We avoid test_wifi_example on low sram boards
#if !CONFIG_IDF_TARGET_ESP32S2 && !CONFIG_IDF_TARGET_ESP32C61
TEST_CASE("test_wifi_example", "[test_run]")
{
    term ret_value = avm_test_case("test_wifi_example.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

#if !CONFIG_IDF_TARGET_ESP32C61
TEST_CASE("test_wifi_managed", "[test_run]")
{
    term ret_value = avm_test_case("test_wifi_managed.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_wifi_teardown", "[test_run]")
{
    // test_wifi_teardown.beam starts WiFi and intentionally returns without
    // calling network:stop(): the network driver destroy callback must release
    // all WiFi resources when the GlobalContext is destroyed. Run it twice, as
    // the second run only succeeds if the first teardown was complete.
    term ret_value = avm_test_case("test_wifi_teardown.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
    ret_value = avm_test_case("test_wifi_teardown.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

TEST_CASE("test_wifi_scan", "[test_run]")
{
    term ret_value = avm_test_case("test_wifi_scan.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}

TEST_CASE("test_wifi_scan_dead_process", "[test_run]")
{
    term ret_value = avm_test_case("test_wifi_scan_dead_process.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

// Works C3 on local runs, but fails GH actions
#if (ESP_IDF_VERSION_MAJOR >= 5 && !CONFIG_IDF_TARGET_ESP32C3 && !CONFIG_IDF_TARGET_ESP32P4) || (ESP_IDF_VERSION_MAJOR >= 5 && !CONFIG_IDF_TARGET_ESP32P4 && !CONFIG_ETH_USE_OPENETH)
TEST_CASE("test_twdt", "[test_run]")
{
    term ret_value = avm_test_case("test_twdt.beam");
    TEST_ASSERT(ret_value == OK_ATOM);
}
#endif

void app_main(void)
{
    UNITY_BEGIN();
    unity_run_all_tests();
    UNITY_END();
}
