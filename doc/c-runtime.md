<!--
 Copyright 2026 AtomVM contributors

 SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
-->

# C Runtime

AtomVM runs BEAM bytecode in a virtual machine written in C. Start with
[AtomVM Internals](atomvm-internals.html) for a tour of the execution loop,
processes and message passing.

## Explore libAtomVM

* [C API reference](c-api-reference.html) lists the runtime modules. Expand a
  header or source file diagram to trace its dependencies.
* [Processes](libatomvm-context.html#Context), [mailboxes](libatomvm-mailbox.html#Mailbox)
  and the [scheduler](libatomvm-scheduler.html) work together to run Erlang code.
* [Memory management](memory-management.html) explains how the VM allocates terms
  and collects garbage. See [memory](libatomvm-memory.html) for the implementation.
* [JIT compilation](jit.html) describes the path from bytecode to native code.

## Work on the runtime

Follow the [build instructions](build-instructions.html) to compile AtomVM.
Before submitting a patch, read the [contributing guidelines](contributing.html)
and [C coding style guide](c_coding_style.html).
