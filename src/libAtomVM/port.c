/*
 * This file is part of AtomVM.
 *
 * Copyright 2018 Fred Dushin <fred@dushin.net>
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

#include "port.h"
#include "context.h"
#include "defaultatoms.h"
#include "globalcontext.h"
#include "mailbox.h"

void port_send_message(GlobalContext *glb, term pid, term msg)
{
    int local_process_id = term_to_local_process_id(pid);
    globalcontext_send_message(glb, local_process_id, msg);
}

void port_send_message_nolock(GlobalContext *glb, term pid, term msg)
{
    int local_process_id = term_to_local_process_id(pid);
    globalcontext_send_message_nolock(glb, local_process_id, msg);
}

#ifdef AVM_TASK_DRIVER_ENABLED
void port_send_message_from_task(GlobalContext *glb, term pid, term msg)
{
    int local_process_id = term_to_local_process_id(pid);
    globalcontext_send_message_from_task(glb, local_process_id, NormalMessage, msg);
}
#endif

void port_ensure_available(Context *ctx, size_t size)
{
    if (context_avail_free_memory(ctx) < size) {
        switch (memory_ensure_free_opt(ctx, size, MEMORY_NO_GC)) {
            case MEMORY_GC_OK:
                break;
            case MEMORY_GC_ERROR_FAILED_ALLOCATION:
                // TODO Improve error handling
                fprintf(stderr, "Failed to allocate additional heap storage: [%s:%i]\n", __FILE__, __LINE__);
                AVM_ABORT();
            case MEMORY_GC_DENIED_ALLOCATION:
                // TODO Improve error handling
                fprintf(stderr, "Not permitted to allocate additional heap storage: [%s:%i]\n", __FILE__, __LINE__);
                AVM_ABORT();
        }
    }
}

term port_heap_create_tuple2(Heap *heap, term a, term b)
{
    term terms[2];
    terms[0] = a;
    terms[1] = b;

    return port_heap_create_tuple_n(heap, 2, terms);
}

term port_heap_create_tuple3(Heap *heap, term a, term b, term c)
{
    term terms[3];
    terms[0] = a;
    terms[1] = b;
    terms[2] = c;

    return port_heap_create_tuple_n(heap, 3, terms);
}

term port_heap_create_tuple_n(Heap *heap, size_t num_terms, term *terms)
{
    term ret = term_alloc_tuple(num_terms, heap);

    for (size_t i = 0; i < num_terms; ++i) {
        term_put_tuple_element(ret, i, terms[i]);
    }

    return ret;
}

term port_heap_create_error_tuple(Heap *heap, term reason)
{
    return port_heap_create_tuple2(heap, ERROR_ATOM, reason);
}

term port_heap_create_sys_error_tuple(Heap *heap, term syscall, int errno)
{
    term reason = port_heap_create_tuple2(heap, syscall, term_from_int(errno));
    return port_heap_create_error_tuple(heap, reason);
}

term port_heap_create_ok_tuple(Heap *heap, term t)
{
    return port_heap_create_tuple2(heap, OK_ATOM, t);
}

term port_heap_create_reply(Heap *heap, term ref, term payload)
{
    return port_heap_create_tuple2(heap, ref, payload);
}

enum GenMessageParseResult port_parse_gen_message(term msg, GenMessage *gen_message)
{
    if (UNLIKELY(!term_is_tuple(msg) || term_get_tuple_arity(msg) != 3)) {
        return GenMessageParseError;
    }

    // right now we support just $call
    term message_type = term_get_tuple_element(msg, 0);
    if (UNLIKELY(message_type != CALL_ATOM)) {
        return GenMessageParseError;
    }

    term from = term_get_tuple_element(msg, 1);
    if (UNLIKELY(!term_is_tuple(from) || term_get_tuple_arity(from) != 2)) {
        return GenMessageParseError;
    }

    gen_message->req = term_get_tuple_element(msg, 2);

    gen_message->pid = term_get_tuple_element(from, 0);
    if (UNLIKELY(!term_is_pid(gen_message->pid))) {
        return GenMessageParseError;
    }
    gen_message->ref = term_get_tuple_element(from, 1);
    if (UNLIKELY(!term_is_reference(gen_message->ref))) {
        return GenMessageParseError;
    }

    return GenCallMessage;
}

int driver_monitor_process(Context *ctx, int32_t target_process_id, driver_process_exit_f process_exit, ErlDrvMonitor *monitor)
{
    if (UNLIKELY(ctx->native_handler == NULL)) {
        return -1;
    }

    GlobalContext *glb = ctx->global;
    uint64_t ref_ticks = globalcontext_get_ref_ticks(glb);

    struct Monitor *self_monitor = monitor_new(term_from_local_process_id(target_process_id), ref_ticks, CONTEXT_MONITOR_MONITORING_LOCAL);
    if (IS_NULL_PTR(self_monitor)) {
        return -1;
    }
    struct Monitor *other_monitor = monitor_new(term_port_from_local_process_id(ctx->process_id), ref_ticks, CONTEXT_MONITOR_MONITORED_LOCAL);
    if (IS_NULL_PTR(other_monitor)) {
        monitor_destroy(self_monitor);
        return -1;
    }

    Context *target = globalcontext_get_process_lock(glb, target_process_id);
    if (IS_NULL_PTR(target)) {
        monitor_destroy(self_monitor);
        monitor_destroy(other_monitor);
        return 1;
    }

    // Set up the callback and the face seen by the port driver before the
    // target can die and make the driver process a monitor down signal.
    ctx->driver_process_exit = process_exit;
    context_add_monitor(ctx, self_monitor);
    monitor->ref_ticks = ref_ticks;
    monitor->process_id = target_process_id;
    mailbox_send_monitor_signal(target, MonitorSignal, other_monitor);
    globalcontext_get_process_unlock(glb, target);

    return 0;
}

int driver_demonitor_process(Context *ctx, const ErlDrvMonitor *monitor)
{
    bool is_monitoring = false;
    term monitored = context_get_monitor_pid(ctx, monitor->ref_ticks, &is_monitoring);
    if (UNLIKELY(term_is_invalid_term(monitored) || !is_monitoring)) {
        return -1;
    }

    context_demonitor(ctx, monitor->ref_ticks);

    int32_t target_process_id = term_to_local_process_id(monitored);
    Context *target = globalcontext_get_process_lock(ctx->global, target_process_id);
    if (IS_NULL_PTR(target)) {
        return 1;
    }
    mailbox_send_ref_signal(target, DemonitorSignal, monitor->ref_ticks);
    globalcontext_get_process_unlock(ctx->global, target);

    return 0;
}
