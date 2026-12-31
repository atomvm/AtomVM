/*
 * This file is part of AtomVM.
 *
 * Copyright 2022 Paul Guyot <pguyot@kallisys.net>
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

#include <assert.h>
#include <stdlib.h>

#include "context.h"
#include "globalcontext.h"
#include "mailbox.h"
#include "smp.h"

void test_mailbox_send(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    term t;

    assert(!mailbox_has_next(&ctx->mailbox));

    mailbox_send(ctx, term_from_int(1));

    assert(mailbox_process_outer_list_native(&ctx->mailbox) == NULL);
    assert(mailbox_has_next(&ctx->mailbox));
    assert(mailbox_peek(ctx, &t));
    assert(1 == term_to_int(t));

    mailbox_remove_message(&ctx->mailbox, &ctx->heap);

    assert(!mailbox_has_next(&ctx->mailbox));

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

void test_mailbox_next(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    term t;

    // Various combination of two sends:
    // 1. send send peek next peek remove peek remove
    mailbox_send(ctx, term_from_int(1));
    mailbox_send(ctx, term_from_int(2));
    assert(mailbox_process_outer_list_native(&ctx->mailbox) == NULL);
    assert(mailbox_peek(ctx, &t));
    assert(1 == term_to_int(t));

    assert(mailbox_has_next(&ctx->mailbox));
    mailbox_next(&ctx->mailbox);

    assert(mailbox_peek(ctx, &t));
    assert(2 == term_to_int(t));

    mailbox_remove_message(&ctx->mailbox, &ctx->heap);

    assert(mailbox_peek(ctx, &t));
    assert(1 == term_to_int(t));

    mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    assert(!mailbox_has_next(&ctx->mailbox));
    assert(mailbox_len(&ctx->mailbox) == 0);

    // 2. send peek send next peek remove peek remove
    mailbox_send(ctx, term_from_int(1));
    assert(mailbox_process_outer_list_native(&ctx->mailbox) == NULL);
    assert(mailbox_peek(ctx, &t));
    assert(1 == term_to_int(t));

    mailbox_send(ctx, term_from_int(2));
    assert(mailbox_process_outer_list_native(&ctx->mailbox) == NULL);
    assert(mailbox_has_next(&ctx->mailbox));
    mailbox_next(&ctx->mailbox);

    assert(mailbox_peek(ctx, &t));
    assert(2 == term_to_int(t));

    mailbox_remove_message(&ctx->mailbox, &ctx->heap);

    assert(mailbox_peek(ctx, &t));
    assert(1 == term_to_int(t));

    mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    assert(!mailbox_has_next(&ctx->mailbox));
    assert(mailbox_len(&ctx->mailbox) == 0);

    // 3. send peek next send peek remove peek remove
    mailbox_send(ctx, term_from_int(1));
    assert(mailbox_process_outer_list_native(&ctx->mailbox) == NULL);
    assert(mailbox_peek(ctx, &t));
    assert(1 == term_to_int(t));

    assert(mailbox_has_next(&ctx->mailbox));
    mailbox_next(&ctx->mailbox);

    mailbox_send(ctx, term_from_int(2));
    assert(mailbox_process_outer_list_native(&ctx->mailbox) == NULL);

    assert(mailbox_peek(ctx, &t));
    assert(2 == term_to_int(t));

    mailbox_remove_message(&ctx->mailbox, &ctx->heap);

    assert(mailbox_peek(ctx, &t));
    assert(1 == term_to_int(t));

    mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    assert(!mailbox_has_next(&ctx->mailbox));
    assert(mailbox_len(&ctx->mailbox) == 0);

    // 4. mailbox_len counts signals, mailbox_normal_message_len does not
    mailbox_send(ctx, term_from_int(1));
    mailbox_send_empty_body_signal(ctx, GCSignal);
    mailbox_send(ctx, term_from_int(2));
    assert(mailbox_len(&ctx->mailbox) == 3);
    assert(mailbox_normal_message_len(&ctx->mailbox) == 2);

    MailboxMessage *signal = mailbox_process_outer_list_native(&ctx->mailbox);
    assert(signal != NULL);
    assert(signal->type == GCSignal);
    assert(signal->next == NULL);
    mailbox_message_dispose(signal, &ctx->heap);

    assert(mailbox_len(&ctx->mailbox) == 2);
    assert(mailbox_normal_message_len(&ctx->mailbox) == 2);

    assert(mailbox_peek(ctx, &t));
    assert(1 == term_to_int(t));
    mailbox_remove_message(&ctx->mailbox, &ctx->heap);

    assert(mailbox_peek(ctx, &t));
    assert(2 == term_to_int(t));
    mailbox_remove_message(&ctx->mailbox, &ctx->heap);

    assert(mailbox_len(&ctx->mailbox) == 0);
    assert(mailbox_normal_message_len(&ctx->mailbox) == 0);

    // 5. mailbox_normal_message_len counts unconverted alias messages
    mailbox_send(ctx, term_from_int(3));
    mailbox_send_term_signal(ctx, AliasMessageSignal, term_from_int(4));
    assert(mailbox_len(&ctx->mailbox) == 2);
    assert(mailbox_normal_message_len(&ctx->mailbox) == 2);

    signal = mailbox_process_outer_list_native(&ctx->mailbox);
    assert(signal != NULL);
    assert(signal->type == AliasMessageSignal);
    assert(signal->next == NULL);
    mailbox_message_dispose(signal, &ctx->heap);

    assert(mailbox_len(&ctx->mailbox) == 1);
    assert(mailbox_normal_message_len(&ctx->mailbox) == 1);

    assert(mailbox_peek(ctx, &t));
    assert(3 == term_to_int(t));
    mailbox_remove_message(&ctx->mailbox, &ctx->heap);

    assert(mailbox_len(&ctx->mailbox) == 0);
    assert(mailbox_normal_message_len(&ctx->mailbox) == 0);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void assert_ref_signal(MailboxMessage *signal, uint64_t ref_ticks)
{
    assert(signal != NULL);
    assert(signal->type == DemonitorSignal);
    assert(CONTAINER_OF(signal, struct RefSignal, base)->ref_ticks == ref_ticks);
}

void test_mailbox_crashdump_keeps_signals(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    term t;

    // Signals still pending when a crash report is printed are processed by context_destroy
    // afterwards, so the dump must leave them in the outer list, in received order.
    mailbox_send_ref_signal(ctx, DemonitorSignal, 1);
    mailbox_send_ref_signal(ctx, DemonitorSignal, 2);
    mailbox_send(ctx, term_from_int(42));
    mailbox_send_ref_signal(ctx, DemonitorSignal, 3);

    mailbox_crashdump(ctx);

    // A signal sent after the dump comes after the ones sent before it.
    mailbox_send_ref_signal(ctx, DemonitorSignal, 4);

    MailboxMessage *signal = mailbox_process_outer_list_native(&ctx->mailbox);
    for (uint64_t ref_ticks = 1; ref_ticks <= 4; ref_ticks++) {
        assert_ref_signal(signal, ref_ticks);
        MailboxMessage *next = signal->next;
        mailbox_message_dispose(signal, &ctx->heap);
        signal = next;
    }
    assert(signal == NULL);

    assert(mailbox_peek(ctx, &t));
    assert(42 == term_to_int(t));
    mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    assert(mailbox_len(&ctx->mailbox) == 0);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

void test_mailbox_requeue_outer_signals_after_send(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    // A signal enqueued between the detach and the requeue makes the first compare and exchange
    // fail: it has to be kept, after the signals that were detached before it.
    mailbox_send_ref_signal(ctx, DemonitorSignal, 1);
    mailbox_send_ref_signal(ctx, DemonitorSignal, 2);
    MailboxMessage *signals = mailbox_process_outer_list_native(&ctx->mailbox);
    mailbox_send_ref_signal(ctx, DemonitorSignal, 3);
    mailbox_requeue_outer_signals(&ctx->mailbox, signals);

    MailboxMessage *signal = mailbox_process_outer_list_native(&ctx->mailbox);
    for (uint64_t ref_ticks = 1; ref_ticks <= 3; ref_ticks++) {
        assert_ref_signal(signal, ref_ticks);
        MailboxMessage *next = signal->next;
        mailbox_message_dispose(signal, &ctx->heap);
        signal = next;
    }
    assert(signal == NULL);
    assert(mailbox_len(&ctx->mailbox) == 0);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

#ifdef AVM_TASK_DRIVER_ENABLED
static void send_from_task(GlobalContext *glb, Context *ctx, int first, int last)
{
    // Held, the lock keeps tasks from enqueuing directly: the messages go
    // through the global queue, as they always do without SMP.
    SMP_SPINLOCK_LOCK(&glb->processes_spinlock);
    for (int i = first; i <= last; i++) {
        globalcontext_send_message_from_task(glb, ctx->process_id, NormalMessage, term_from_int(i));
    }
    SMP_SPINLOCK_UNLOCK(&glb->processes_spinlock);
    // Queued, not delivered: otherwise the test would check nothing.
    assert(glb->message_queue != NULL);
    globalcontext_process_task_driver_queues(glb);
}

void test_send_message_from_task_order(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    term t;

    // Two batches, so that a later drain cannot overtake an earlier one.
    send_from_task(glb, ctx, 1, 3);
    send_from_task(glb, ctx, 4, 6);

    assert(mailbox_process_outer_list_native(&ctx->mailbox) == NULL);
    for (int i = 1; i <= 6; i++) {
        assert(mailbox_peek(ctx, &t));
        assert(i == term_to_int(t));
        mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    }
    assert(mailbox_len(&ctx->mailbox) == 0);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

void test_send_message_from_task_after_queued(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    term t;

    // The first message finds the lock busy and it is queued. The other ones find it free: they
    // must not be enqueued directly, or they would overtake it.
    SMP_SPINLOCK_LOCK(&glb->processes_spinlock);
    globalcontext_send_message_from_task(glb, ctx->process_id, NormalMessage, term_from_int(1));
    SMP_SPINLOCK_UNLOCK(&glb->processes_spinlock);
    globalcontext_send_message_from_task(glb, ctx->process_id, NormalMessage, term_from_int(2));
    globalcontext_send_message_from_task(glb, ctx->process_id, NormalMessage, term_from_int(3));
    globalcontext_process_task_driver_queues(glb);

    globalcontext_send_message_from_task(glb, ctx->process_id, NormalMessage, term_from_int(4));
#ifndef AVM_NO_SMP
    // The queue has been processed: messages are enqueued directly again.
    assert(glb->message_queue == NULL);
#endif
    globalcontext_process_task_driver_queues(glb);

    assert(mailbox_process_outer_list_native(&ctx->mailbox) == NULL);
    for (int i = 1; i <= 4; i++) {
        assert(mailbox_peek(ctx, &t));
        assert(i == term_to_int(t));
        mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    }
    assert(mailbox_len(&ctx->mailbox) == 0);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

#ifndef AVM_NO_SMP
void test_send_message_from_task_unknown_process(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    int32_t process_id = ctx->process_id;
    context_destroy(ctx);

    globalcontext_send_message_from_task(glb, process_id, NormalMessage, term_from_int(1));
    assert(glb->message_queue == NULL);

    // This needs the write lock: it hangs if the process table has been left locked.
    ctx = context_new(glb);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}
#endif
#endif

int main(int argc, char **argv)
{
    UNUSED(argc);
    UNUSED(argv);

    test_mailbox_send();
    test_mailbox_next();
    test_mailbox_crashdump_keeps_signals();
    test_mailbox_requeue_outer_signals_after_send();
#ifdef AVM_TASK_DRIVER_ENABLED
    test_send_message_from_task_order();
    test_send_message_from_task_after_queued();
#ifndef AVM_NO_SMP
    test_send_message_from_task_unknown_process();
#endif
#endif

    return EXIT_SUCCESS;
}
