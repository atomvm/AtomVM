/*
 * This file is part of AtomVM.
 *
 * Copyright 2017 Davide Bettio <davide@uninstall.it>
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

#include "scheduler.h"

#include <stdio.h>

#include "debug.h"
#include "list.h"
#include "mailbox.h"
#include "smp.h"
#include "sys.h"
#include "utils.h"

#ifndef AVM_NO_SMP
// How long the polling scheduler sleeps at most while other schedulers are
// busy. They run the processes they make ready themselves, without waking it,
// but they cannot while they are in a native function that blocks.
#define BUSY_POLL_TIMEOUT_MS 10

// How many time slices in a row must end with other processes left in the ready
// queue before another scheduler is woken up to run them. A process that is
// scheduled out just after it sent a message leaves the receiver in the queue,
// but not for long: moving either to another scheduler would only slow them down.
#define BACKLOG_SLICES_BEFORE_WAKE 8

// How many time slices can end without polling events nor firing timers when all
// the schedulers are busy.
#define MAX_UNPOLLED_SLICES 16
#endif

static void scheduler_timeout_callback(struct TimerListItem *it);
static void scheduler_make_ready(Context *ctx);
#ifdef AVM_TASK_DRIVER_ENABLED
static void scheduler_make_ready_from_task(Context *ctx);
#endif

// Called with timer_spinlock held. Fires the timers that expired.
static void update_timer_list(GlobalContext *global)
{
    struct TimerList *tw = &global->timer_list;
    // Do not fetch the current date if there is no timer
    if (!timer_list_is_empty(tw)) {
        timer_list_next(tw, sys_monotonic_time_u64(), scheduler_timeout_callback);
    }
}

// Called with timer_spinlock held, by the scheduler that is going to poll
// events. Returns how long it can sleep, in milliseconds, or -1 if it can sleep
// until it is signaled. max_sleep_ms is -1 if there is no maximum.
static int get_poller_timeout(GlobalContext *global, int max_sleep_ms)
{
    struct TimerList *tw = &global->timer_list;
    if (timer_list_is_empty(tw) || tw->next_timer == 0) {
        return max_sleep_ms;
    }
    uint64_t native_now = sys_monotonic_time_u64();
    if (native_now >= tw->next_timer) {
        return 0;
    }
    uint64_t wait_timeout_ms = sys_monotonic_time_u64_to_ms(tw->next_timer - native_now);
    if (max_sleep_ms >= 0 && wait_timeout_ms > (uint64_t) max_sleep_ms) {
        return max_sleep_ms;
    }
    if (wait_timeout_ms > INT_MAX) {
        wait_timeout_ms = INT_MAX;
    }
    return (int) wait_timeout_ms;
}

Context *scheduler_wait(Context *ctx)
{
#ifdef DEBUG_PRINT_READY_PROCESSES
    debug_print_processes_list(global->ready_processes);
#endif
    GlobalContext *global = ctx->global;
    SMP_SPINLOCK_LOCK(&global->processes_spinlock);
    context_update_flags(ctx, ~Running, NoFlags);
    // Remove from running list, but do not remove from ready list.
    if (!context_get_flags(ctx, Ready)) {
        list_remove(&ctx->processes_list_head);
        list_append(&global->waiting_processes, &ctx->processes_list_head);
    }
    SMP_SPINLOCK_UNLOCK(&global->processes_spinlock);

    return scheduler_run(global);
}

static void scheduler_process_native_signal_messages(Context *ctx)
{
    // This mirrors PROCESS_SIGNAL_MESSAGES macro of emulated processes, but
    // for native processes.
    MailboxMessage *signal_message = mailbox_process_outer_list_native(&ctx->mailbox);
    bool reprocess_outer = false;
    while (signal_message) {
        switch (signal_message->type) {
            case KillSignal: {
                struct TermSignal *kill_signal = CONTAINER_OF(signal_message, struct TermSignal, base);
                context_process_kill_signal(ctx, kill_signal);
                break;
            }
            case ProcessInfoRequestSignal: {
                struct ProcessInfoRequestSignal *request_signal
                    = CONTAINER_OF(signal_message, struct ProcessInfoRequestSignal, base);
                context_process_process_info_request_signal(ctx, request_signal, false);
                break;
            }
            case MonitorSignal: {
                struct MonitorPointerSignal *monitor_signal
                    = CONTAINER_OF(signal_message, struct MonitorPointerSignal, base);
                context_add_monitor(ctx, monitor_signal->monitor);
                break;
            }
            case DemonitorSignal: {
                struct RefSignal *ref_signal
                    = CONTAINER_OF(signal_message, struct RefSignal, base);
                context_demonitor(ctx, ref_signal->ref_ticks);
                break;
            }
            case UnlinkIDSignal: {
                struct ImmediateRefSignal *immediate_ref_signal
                    = CONTAINER_OF(signal_message, struct ImmediateRefSignal, base);
                context_ack_unlink(ctx, immediate_ref_signal->immediate, immediate_ref_signal->ref_ticks, false);
                break;
            }
            case UnlinkIDAckSignal: {
                struct ImmediateRefSignal *immediate_ref_signal
                    = CONTAINER_OF(signal_message, struct ImmediateRefSignal, base);
                context_unlink_ack(ctx, immediate_ref_signal->immediate, immediate_ref_signal->ref_ticks);
                break;
            }
            case LinkExitSignal: {
                struct TermSignal *link_exit_signal
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                if (context_process_link_exit_signal(ctx, link_exit_signal)) {
                    reprocess_outer = true;
                }
                break;
            }
            case GCSignal: // ports don't GC
            case TrapAnswerSignal: // ports cannot be trapped
            case TrapExceptionSignal: // id.
            case FlushMonitorSignal: // ports cannot monitor
            case FlushInfoMonitorSignal: // id.
            case MonitorDownSignal: // id
            case SetGroupLeaderSignal: // ports can't be group leaders
            case UnlinkRemoteIDSignal: // ports can't be part of distributed links
            case UnlinkRemoteIDAckSignal: // id.
            case CodeServerResumeSignal: // ports do not wait for code server
            case AliasMessageSignal: // ports cannot own aliases
                break;
            case NormalMessage: {
                UNREACHABLE();
            }
        }
        MailboxMessage *next = signal_message->next;
        mailbox_message_dispose(signal_message, &ctx->heap);
        signal_message = next;
        if (UNLIKELY(reprocess_outer && signal_message == NULL)) {
            reprocess_outer = false;
            signal_message = mailbox_process_outer_list_native(&ctx->mailbox);
        }
    }
}

// Caller must hold processes_spinlock. Returns the first process of the ready
// queue that a scheduler can run right now, or NULL. An entry that is also
// flagged Running is a signaled context that is still executing on another
// scheduler.
static Context *scheduler_find_runnable_ready(GlobalContext *global)
{
    struct ListHead *item;
    LIST_FOR_EACH (item, &global->ready_processes) {
        Context *ctx = GET_LIST_ENTRY(item, Context, processes_list_head);
        if (!context_get_flags(ctx, Running)) {
            return ctx;
        }
    }
    return NULL;
}

// Caller must hold processes_spinlock.
static void scheduler_mark_running(GlobalContext *global, Context *ctx)
{
    list_remove(&ctx->processes_list_head);
    context_update_flags(ctx, ~Ready, Running);
    if (ctx->native_handler) {
        // Native handlers are marked as waiting
        list_append(&global->waiting_processes, &ctx->processes_list_head);
    } else {
        list_append(&global->running_processes, &ctx->processes_list_head);
    }
#ifndef AVM_NO_SMP
    if (list_is_empty(&global->ready_processes)) {
        global->backlog_slices = 0;
    }
#endif
}

static Context *scheduler_first_runnable_ready(GlobalContext *global)
{
    SMP_SPINLOCK_LOCK(&global->processes_spinlock);
    Context *result = scheduler_find_runnable_ready(global);
    if (result) {
        scheduler_mark_running(global, result);
    }
    SMP_SPINLOCK_UNLOCK(&global->processes_spinlock);
    return result;
}

#ifndef AVM_NO_SMP
// Caller must hold schedulers_mutex. Starts a scheduler if none is polling
// events nor is about to: there should always be one, to fire the timers and to
// run the ready processes that the other schedulers are too busy to run.
static void scheduler_ensure_poller(GlobalContext *global)
{
    if (!global->waiting_scheduler
        && global->parked_schedulers == 0
        && global->running_schedulers > 0
        && global->running_schedulers < global->online_schedulers
        && !global->scheduler_stop_all) {
        global->running_schedulers++;
        smp_scheduler_start(global);
    }
}

// Get another scheduler to look at the ready queue, if one is idle or can be
// started. The caller must not hold processes_spinlock and must have released it
// after changing the queue: a scheduler sets waiting_scheduler before it looks
// at the queue, so either it saw the change or it is seen here.
static void scheduler_wake_another(GlobalContext *global)
{
    if (global->waiting_scheduler) {
        sys_signal(global);
    } else if (global->running_schedulers < global->online_schedulers
        && SMP_MUTEX_TRYLOCK(global->schedulers_mutex)) {
        scheduler_ensure_poller(global);
        SMP_MUTEX_UNLOCK(global->schedulers_mutex);
    }
}
#endif

static Context *scheduler_run0(GlobalContext *global)
{
    // This function should return a new process to run.
    // If running_schedulers is greater than online_schedulers, take the
    // opportunity to end the scheduler, in which case the function returns
    // NULL
    Context *result = NULL;

#ifndef AVM_NO_SMP
    SMP_MUTEX_LOCK(global->schedulers_mutex);
    bool is_waiting = !global->waiting_scheduler;
    if (is_waiting) {
        global->waiting_scheduler = true;
    }
    bool main_thread = smp_is_main_thread(global);
#endif
    do {
#ifndef AVM_NO_SMP
        // We keep every scheduler threads but one in condition variable.
        // `is_waiting` holds for the one that leaves this loop and it
        // processes the timer, the scheduling and the system events in this
        // order. If a process is to be scheduled (native or not), it signals
        // the condition variable so another thread can take over.
        // When there is nothing to do, the scheduler thread that runs the
        // timer (for which is_waiting is true) waits into `sys_poll_events`
        // until the timer expires or it is signaled with `sys_signal`.
        do {
            if (main_thread && global->scheduler_stop_all) {
                while (global->running_schedulers > 1) {
                    // Wake a thread and join it.
                    if (is_waiting) {
                        global->waiting_scheduler = false;
                    } else {
                        sys_signal(global);
                    }
                    smp_condvar_signal(global->schedulers_cv);
                    smp_condvar_wait(global->schedulers_cv, global->schedulers_mutex);
                }
                global->running_schedulers = 0;
                global->waiting_scheduler = false;
                SMP_MUTEX_UNLOCK(global->schedulers_mutex);
                return NULL;
            }
            if (!main_thread
                && (global->scheduler_stop_all
                    || global->running_schedulers > global->online_schedulers)) {
                global->running_schedulers--;
                if (is_waiting) {
                    global->waiting_scheduler = false;
                } else {
                    sys_signal(global);
                }
                smp_condvar_signal(global->schedulers_cv);
                SMP_MUTEX_UNLOCK(global->schedulers_mutex);
                return NULL;
            }
            if (!is_waiting) {
                // If a process is ready, process it instead of waking up
                // the poller scheduler
                result = scheduler_first_runnable_ready(global);
                if (result != NULL) {
                    break;
                }

                // Do not signal the poller: the ready queue was just checked,
                // and a scheduler that adds to it from now on also checks it.
                // Waking the poller here would let it take a process that was
                // about to be run by the scheduler that made it ready, which
                // would then have nothing to run, and so on.
                global->parked_schedulers++;
                smp_condvar_wait(global->schedulers_cv, global->schedulers_mutex);
                global->parked_schedulers--;
                is_waiting = !global->waiting_scheduler;
                if (is_waiting) {
                    global->waiting_scheduler = true;
                }
            }
        } while (!is_waiting);
        // While this scheduler polls, the others can only become idle.
        bool others_busy = global->running_schedulers - global->parked_schedulers > 1;
        int max_sleep_ms = others_busy ? BUSY_POLL_TIMEOUT_MS : -1;
        SMP_MUTEX_UNLOCK(global->schedulers_mutex);
#else
        const bool is_waiting = true;
        const int max_sleep_ms = -1;
        if (global->scheduler_stop_all) {
            return NULL;
        }
#endif
        // Any scheduler can fire the timers, but only the poller sleeps until
        // the next one.
        int wait_timeout = 0;
        SMP_SPINLOCK_LOCK(&global->timer_spinlock);
        update_timer_list(global);
        if (is_waiting) {
            wait_timeout = get_poller_timeout(global, max_sleep_ms);
        }
        SMP_SPINLOCK_UNLOCK(&global->timer_spinlock);

        if (result == NULL) {
            result = scheduler_first_runnable_ready(global);
        }

        // Only the poller scheduler drives the event loop.
        if (is_waiting) {
            if (result == NULL && !global->scheduler_stop_all) {
                // The poller may block waiting for events.
                sys_poll_events(global, wait_timeout);
            } else {
                sys_poll_events(global, SYS_POLL_EVENTS_DO_NOT_WAIT);
            }
#ifdef AVM_TASK_DRIVER_ENABLED
            // Two schedulers doing this at the same time could each take some of
            // the messages of a task and deliver them in the wrong order.
            globalcontext_process_task_driver_queues(global);
#endif
        }
        SMP_MUTEX_LOCK(global->schedulers_mutex);
    } while (result == NULL);

#ifndef AVM_NO_SMP
    // Only the polling scheduler relinquishes the poller role.
    if (is_waiting) {
        global->waiting_scheduler = false;
        // A single scheduler is enough until a second process is made ready.
        if (global->running_schedulers > 1) {
            scheduler_ensure_poller(global);
        }
        smp_condvar_signal(global->schedulers_cv);
    }
    SMP_MUTEX_UNLOCK(global->schedulers_mutex);
#endif

    return result;
}

Context *scheduler_run(GlobalContext *global)
{
    // Outer loop to process native contexts.
    Context *result = NULL;
    do {
        result = scheduler_run0(global);
        if (result == NULL) {
            break;
        }

        if (result->native_handler) {
            // process signal messages and also empty outer list to inner list.
            scheduler_process_native_signal_messages(result);
            if (UNLIKELY(result->flags & Killed)) {
                SMP_SPINLOCK_LOCK(&global->processes_spinlock);
                list_remove(&result->processes_list_head);
                // Reset the queue item so the dequeue in context_destroy is a no-op.
                list_init(&result->processes_list_head);
                SMP_SPINLOCK_UNLOCK(&global->processes_spinlock);
                context_destroy(result);
            } else {
                if (mailbox_has_next(&result->mailbox)) {
                    if (result->native_handler(result) == NativeContinue) {
                        // If native handler has memory fragments, garbage collect
                        // them
                        if (result->heap.root->next) {
                            if (UNLIKELY(memory_ensure_free_opt(result, 0, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK)) {
                                fprintf(stderr, "Out of memory error in native handler\n");
                                AVM_ABORT();
                            }
                        }
                        context_update_flags(result, ~Running, NoFlags);
                        // The context was marked ready for the first message
                        // However, another message may have arrived before it
                        // was marked running in scheduler_run0, so there can
                        // be several messages in the mailbox. Yet, the handler
                        // may have processed only one message. So we rechedule
                        // to make sure the handler process all messages.
                        if (mailbox_has_next(&result->mailbox)) {
                            scheduler_make_ready(result);
                        }
                    } else {
                        scheduler_terminate(result);
                    }
                } else {
                    // Don't call the native handler if the mailbox is empty
                    // so native handlers can safely expect the first call to
                    // `mailbox_first` will return a message.
                    //
                    // Indeed, a native process can be signaled and be made
                    // ready, and in this case the mailbox may only contain
                    // signal messages that are processed and removed by
                    // `scheduler_process_native_signal_messages`.
                    context_update_flags(result, ~Running, NoFlags);
                }
            }
            result = NULL; // Schedule next process (native or not)
        }
    } while (result == NULL);
    return result;
}

#ifndef AVM_NO_SMP
// Caller must hold processes_spinlock. A scheduler can switch to another process
// without going through scheduler_run if it does not have to exit and if the
// timers and the events are taken care of: by the poller or, when all the
// schedulers are busy, by going through scheduler_run from time to time.
static bool scheduler_can_switch_directly(GlobalContext *global)
{
    if (global->scheduler_stop_all || global->running_schedulers > global->online_schedulers) {
        return false;
    }
    if (global->waiting_scheduler) {
        return true;
    }
    if (++global->unpolled_slices < MAX_UNPOLLED_SLICES) {
        return true;
    }
    global->unpolled_slices = 0;
    return false;
}
#endif

Context *scheduler_next(GlobalContext *global, Context *c)
{
    SMP_SPINLOCK_LOCK(&global->processes_spinlock);
#ifndef AVM_NO_SMP
    // c is still flagged Running, so this is another process
    Context *next = scheduler_find_runnable_ready(global);
    bool switch_directly = (next == NULL || !next->native_handler) && scheduler_can_switch_directly(global);
    if (next == NULL && switch_directly) {
        // Keep running c. It could be in ready queue, if it received a message.
        scheduler_mark_running(global, c);
        SMP_SPINLOCK_UNLOCK(&global->processes_spinlock);
        return c;
    }
    bool wake_another = next != NULL && ++global->backlog_slices >= BACKLOG_SLICES_BEFORE_WAKE;
    if (wake_another) {
        global->backlog_slices = 0;
    }
#endif
    // Remove c from running and append it at the end of ready list
    // c could already be in ready queue, if it received a message.
    list_remove(&c->processes_list_head);
    list_append(&global->ready_processes, &c->processes_list_head);
    context_update_flags(c, ~Running, NoFlags);
#ifndef AVM_NO_SMP
    if (switch_directly) {
        scheduler_mark_running(global, next);
    }
#endif
    SMP_SPINLOCK_UNLOCK(&global->processes_spinlock);
#ifndef AVM_NO_SMP
    if (wake_another) {
        scheduler_wake_another(global);
    }
    if (switch_directly) {
        return next;
    }
#endif

    // Schedule.
    return scheduler_run(global);
}

static void scheduler_make_ready(Context *ctx)
{
    GlobalContext *global = ctx->global;
    SMP_SPINLOCK_LOCK(&global->processes_spinlock);
    if (context_get_flags(ctx, Killed | Spawning)) {
        SMP_SPINLOCK_UNLOCK(&global->processes_spinlock);
        return;
    }
    list_remove(&ctx->processes_list_head);
#ifndef AVM_NO_SMP
    // The readying scheduler will pick up this process itself (directly before
    // parking, or on its next reschedule), so only wake another scheduler when
    // there is already a *runnable* backlog to parallelize. If it is kept busy
    // instead, scheduler_next or BUSY_POLL_TIMEOUT_MS get the process to run.
    // ctx is not in ready_processes yet (it was just removed), and entries
    // flagged Running are signaled contexts no scheduler can dispatch, so
    // neither inflates the count.
    bool ready_backlog = scheduler_find_runnable_ready(global) != NULL;
    // If ctx is running, there is nothing new to run: it stays on its scheduler.
    // Once in the queue and unlocked, ctx can be run and freed by another
    // scheduler, so its flags cannot be read later.
    bool is_running = context_get_flags(ctx, Running);
#endif
    // Move to ready queue (from waiting or running)
    // The process may be running (it would be signaled), so mark it
    // as ready
    context_update_flags(ctx, ~NoFlags, Ready);
    list_append(&global->ready_processes, &ctx->processes_list_head);
    SMP_SPINLOCK_UNLOCK(&global->processes_spinlock);
#ifndef AVM_NO_SMP
    if (!is_running && (ready_backlog || !global->waiting_scheduler)) {
        scheduler_wake_another(global);
    }
#elif defined(AVM_TASK_DRIVER_ENABLED)
    sys_signal(global);
#endif
}

#ifdef AVM_TASK_DRIVER_ENABLED
static void scheduler_make_ready_from_task(Context *ctx)
{
    GlobalContext *global = ctx->global;
    if (context_get_flags(ctx, Killed)) {
        return;
    }
    list_remove(&ctx->processes_list_head);
    // Move to ready queue (from waiting or running)
    // The process may be running (it would be signaled), so mark it
    // as ready
    context_update_flags(ctx, ~NoFlags, Ready);
    list_append(&global->ready_processes, &ctx->processes_list_head);
    sys_signal(global);
}
#endif

void scheduler_init_ready(Context *ctx)
{
    context_update_flags(ctx, ~Spawning, NoFlags);
    scheduler_make_ready(ctx);
}

void scheduler_signal_message(Context *c)
{
    scheduler_make_ready(c);
}

#ifdef AVM_TASK_DRIVER_ENABLED
void scheduler_signal_message_from_task(Context *c)
{
    scheduler_make_ready_from_task(c);
}
#endif

void scheduler_terminate(Context *ctx)
{
    SMP_SPINLOCK_LOCK(&ctx->global->processes_spinlock);
    context_update_flags(ctx, ~NoFlags, Killed);
    list_remove(&ctx->processes_list_head);
    // Reset the queue item so the dequeue in context_destroy is a no-op. For a leader process,
    // context_destroy is called after the scheduler loop returns.
    list_init(&ctx->processes_list_head);
    SMP_SPINLOCK_UNLOCK(&ctx->global->processes_spinlock);
    if (!ctx->leader) {
        context_destroy(ctx);
    }
}

void scheduler_stop_all(GlobalContext *global)
{
    global->scheduler_stop_all = true;
#if !defined(AVM_NO_SMP) || defined(AVM_TASK_DRIVER_ENABLED)
    sys_signal(global);
#endif
}

static void scheduler_timeout_callback(struct TimerListItem *it)
{
    Context *ctx = GET_LIST_ENTRY(it, Context, timer_list_head);
    context_update_flags(ctx, ~WaitingTimeout, WaitingTimeoutExpired);
    scheduler_make_ready(ctx);
}

void scheduler_set_timeout(Context *ctx, avm_int64_t timeout)
{
    GlobalContext *glb = ctx->global;
    uint64_t native_now = sys_monotonic_time_u64();
    uint64_t expiry = native_now + sys_monotonic_time_ms_to_u64(timeout);

    context_update_flags(ctx, ~NoFlags, WaitingTimeout);
    struct TimerList *tw = &glb->timer_list;
    struct TimerListItem *twi = &ctx->timer_list_head;
    timer_list_item_init(twi, expiry);

    SMP_SPINLOCK_LOCK(&glb->timer_spinlock);
    timer_list_insert(tw, twi);
    SMP_SPINLOCK_UNLOCK(&glb->timer_spinlock);

#ifndef AVM_NO_SMP
    if (SMP_MUTEX_TRYLOCK(glb->schedulers_mutex)) {
        if (glb->waiting_scheduler) {
            sys_signal(glb);
        }
        SMP_MUTEX_UNLOCK(glb->schedulers_mutex);
    } else {
        sys_signal(glb);
    }
#elif defined(AVM_TASK_DRIVER_ENABLED)
    sys_signal(glb);
#endif
}

void scheduler_cancel_timeout(Context *ctx)
{
    GlobalContext *glb = ctx->global;

    struct TimerList *tw = &glb->timer_list;

    SMP_SPINLOCK_LOCK(&glb->timer_spinlock);
    timer_list_remove(tw, &ctx->timer_list_head);
    SMP_SPINLOCK_UNLOCK(&glb->timer_spinlock);

    context_update_flags(ctx, ~(WaitingTimeout | WaitingTimeoutExpired), NoFlags);
}
