#!/usr/bin/env python3
# Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
# SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

"""Host-driven OTP/AtomVM differential testing, with optional Lynx proofs."""

import argparse
import base64
import concurrent.futures
import hashlib
import json
import math
import os
import platform
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
from pathlib import Path

# Keep local runs from leaving imported bytecode in the source checkout.
sys.dont_write_bytecode = True
from fixtures import cases, estdlib_proof_cases
from generated import candidates, expression, generate
import lean_runtime


class CommandTimeoutError(RuntimeError):
    def __init__(self, executable, timeout, output):
        super().__init__(f"Timed out after {timeout}s: {executable}\n{output}")
        self.output = output
        self.timeout = timeout


def command(argv, cwd, log, timeout=600, env=None):
    # Kill the whole group on timeout, including children started by Mix/Lake.
    with subprocess.Popen(argv, cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                          text=True, start_new_session=True, env=env) as process:
        try:
            output, _ = process.communicate(timeout=timeout)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            output, _ = process.communicate()
            output = output or ""
            log.write_text(output)
            raise CommandTimeoutError(argv[0], timeout, output) from None
    log.write_text(output)
    if process.returncode:
        raise RuntimeError(f"{argv[0]} failed ({process.returncode}):\n{output}")
    return output


def parse_cmake_cache(cache_path):
    config = {}
    for line in cache_path.read_text().splitlines():
        if "=" in line and ":" in line.split("=", 1)[0]:
            key, value = line.split("=", 1)
            config[key.split(":", 1)[0]] = value
    return config


def resolve_target(build, host_build_arg):
    cache_path = build / "CMakeCache.txt"
    if not cache_path.is_file():
        raise RuntimeError(f"Build AtomVM first; missing {cache_path}")
    config = parse_cmake_cache(cache_path)
    is_emscripten = (
        (build / "src/AtomVM.mjs").is_file()
        or config.get("CMAKE_SYSTEM_NAME") == "Emscripten"
    )
    if is_emscripten:
        platform_name = "emscripten"
        runtime_path = build / "src/AtomVM.mjs"
        wasm_path = build / "src/AtomVM.wasm"
        runtime_argv = ["node", str(runtime_path)]
        host_build = (host_build_arg or (Path(__file__).resolve().parents[3] / "build")).resolve()
        packbeam = host_build / "tools/packbeam/packbeam"
        word_size = 4
        for required in [runtime_path, wasm_path, packbeam]:
            if not required.is_file():
                raise RuntimeError(f"Build AtomVM first; missing {required}")
    else:
        platform_name = "generic_unix"
        runtime_path = build / "src/AtomVM"
        wasm_path = None
        runtime_argv = [str(runtime_path)]
        host_build = (host_build_arg or build).resolve()
        packbeam = (
            build / "tools/packbeam/packbeam"
            if (build / "tools/packbeam/packbeam").is_file()
            else host_build / "tools/packbeam/packbeam"
        )
        word_size = int(config.get("CMAKE_SIZEOF_VOID_P") or 8)
        for required in [runtime_path, packbeam]:
            if not required.is_file():
                raise RuntimeError(f"Build AtomVM first; missing {required}")

    jit = config.get("AVM_DISABLE_JIT", "ON") == "OFF"
    precompiled = config.get("AVM_ENABLE_PRECOMPILED", "OFF") == "ON"
    float32_mode = config.get("AVM_USE_32BIT_FLOAT", "OFF") == "ON"
    stacktraces = config.get("AVM_CREATE_STACKTRACES", "ON") == "ON"
    psa_crypto = config.get("HAVE_PSA_CRYPTO", "") in ("1", "ON", "TRUE")
    with_zlib = (
        bool(config.get("FIND_PACKAGE_MESSAGE_DETAILS_ZLIB"))
        or config.get("ZLIB_LIBRARY_RELEASE", "") not in ("", "ZLIB_LIBRARY_RELEASE-NOTFOUND")
    )
    float_bits = 32 if float32_mode else 64
    if jit and precompiled:
        execution_mode = "jit+precompiled"
    elif jit:
        execution_mode = "on_demand_jit"
    elif precompiled:
        execution_mode = "precompiled"
    else:
        execution_mode = "interpreter"

    native = jit or precompiled
    host_arch = {"arm64": "aarch64"}.get(platform.machine(), platform.machine())
    arch = (
        "wasm32" if platform_name == "emscripten"
        else (config.get("AVM_JIT_TARGET_ARCH", host_arch) if native else "")
    )
    if platform_name == "emscripten":
        candidates = [
            build / "libs/atomvmlib-emscripten.avm",
            host_build / "libs/atomvmlib-emscripten.avm",
            host_build / "libs/atomvmlib.avm",
        ]
        library = next((path for path in candidates if path.is_file()), None)
        if library is None:
            raise RuntimeError(f"Build the matching Emscripten runtime library first: {candidates[1]}")
    else:
        library = build / "libs" / (f"atomvmlib-{arch}.avm" if native else "atomvmlib.avm")
        if not library.is_file():
            raise RuntimeError(f"Build the matching runtime library first: {library}")

    return {
        "platform": platform_name,
        "runtime_path": runtime_path,
        "wasm_path": wasm_path,
        "runtime_argv": runtime_argv,
        "host_build": host_build,
        "packbeam": packbeam,
        "word_size": word_size,
        "float_bits": float_bits,
        "jit": jit,
        "precompiled": precompiled,
        "float32_mode": float32_mode,
        "stacktraces": stacktraces,
        "psa_crypto": psa_crypto,
        "with_zlib": with_zlib,
        "execution_mode": execution_mode,
        "native": native,
        "arch": arch,
        "target_arch": arch or config.get("CMAKE_SYSTEM_PROCESSOR", host_arch),
        "library": library,
    }


def load_expected_failures(path):
    """Load and validate an expected-failure area manifest."""
    data = json.loads(path.read_text())
    areas = data.get("areas") if isinstance(data, dict) else None
    if not isinstance(areas, list) or not areas:
        raise ValueError(f"Expected non-empty 'areas' list in {path}")
    parsed = []
    for area in areas:
        if not isinstance(area, dict):
            raise ValueError(f"Invalid area entry in {path}: {area!r}")
        name = area.get("name")
        reason = area.get("reason")
        prefix = area.get("expression_prefix")
        expressions = area.get("expressions", [])
        if not isinstance(name, str) or not name:
            raise ValueError(f"Expected non-empty area 'name' in {path}")
        if not isinstance(reason, str) or not reason:
            raise ValueError(f"Expected non-empty area 'reason' for {name!r} in {path}")
        if prefix is not None and (not isinstance(prefix, str) or not prefix):
            raise ValueError(f"Invalid 'expression_prefix' for {name!r} in {path}")
        if not isinstance(expressions, list) or any(not isinstance(e, str) or not e for e in expressions):
            raise ValueError(f"Invalid 'expressions' list for {name!r} in {path}")
        if prefix is None and not expressions:
            raise ValueError(f"Area {name!r} in {path} must define 'expression_prefix' or 'expressions'")
        parsed.append({
            "name": name,
            "reason": reason,
            "expression_prefix": prefix,
            "expressions": set(expressions),
        })
    return parsed


def classify_expected_failures(entries, failures, areas):
    """Partition failures into expected-area failures, unexpected failures, and unexpected passes."""
    expected_by_module = {}
    area_counts = {area["name"]: 0 for area in areas}
    for entry in entries:
        expr = entry["expression"]
        matched = [
            area["name"] for area in areas
            if (area["expression_prefix"] is not None and expr.startswith(area["expression_prefix"]))
            or expr in area["expressions"]
        ]
        if matched:
            expected_by_module[entry["module"]] = matched
            for name in matched:
                area_counts[name] += 1

    failed_modules = {failure["case"]["module"] for failure in failures}
    unexpected_failures = [
        failure for failure in failures
        if failure["case"].get("module") not in expected_by_module
    ]
    unexpected_passes = [
        entry for entry in entries
        if entry["module"] in expected_by_module and entry["module"] not in failed_modules
    ]
    return unexpected_failures, unexpected_passes, area_counts, len(expected_by_module)


def query_otp_word_size():
    """Return the word size (in bytes) reported by the OTP oracle on PATH."""
    output = subprocess.check_output(
        ["elixir", "-e", "IO.write(:erlang.system_info(:wordsize))"],
        text=True,
    )
    return int(output.strip())


def filter_portable_cases(selected, target, oracle_word_size=None):
    """Drop recipes whose oracle assumptions disagree with the target configuration."""
    kept = []
    omitted_word = 0
    omitted_stack = 0
    for entry in selected:
        if (
            entry.get("word_size_dependent")
            and oracle_word_size is not None
            and target["word_size"] != oracle_word_size
        ):
            omitted_word += 1
            continue
        if entry.get("stacktrace_dependent") and not target["stacktraces"]:
            omitted_stack += 1
            continue
        kept.append(entry)
    return kept, omitted_word, omitted_stack


def validate(args, work):
    build = args.build.resolve()
    lynx = args.lynx.resolve() if args.lynx else None
    if lynx and not (lynx / "mix.exs").is_file():
        raise RuntimeError(f"Not a Lynx checkout: {lynx}")
    expected_areas = (
        load_expected_failures(args.expected_failures.resolve())
        if args.expected_failures else None
    )
    target = resolve_target(build, args.host_build)
    required_tools = ["erl", "erlc", "elixir"] + (["mix", "lake"] if lynx else [])
    if target["platform"] == "emscripten":
        required_tools.append("node")
    for executable in required_tools:
        if not shutil.which(executable):
            raise RuntimeError(f"Required executable not on PATH: {executable}")

    library = target["library"]
    run_info = {
        "seed": args.seed,
        "execution_mode": target["execution_mode"],
        "target": {
            "execution_mode": target["execution_mode"],
            "platform": target["platform"],
            "arch": target["target_arch"],
            "word_size": target["word_size"],
            "float_bits": target["float_bits"],
            "avm_disable_jit": not target["jit"],
            "avm_enable_precompiled": target["precompiled"],
            "avm_use_32bit_float": target["float32_mode"],
            "avm_create_stacktraces": target["stacktraces"],
            "have_psa_crypto": target["psa_crypto"],
            "with_zlib": target["with_zlib"],
        },
        "runtime": str(target["runtime_path"]),
        "runtime_sha256": hashlib.sha256(target["runtime_path"].read_bytes()).hexdigest(),
        "library": str(library),
        "library_sha256": hashlib.sha256(library.read_bytes()).hexdigest(),
    }
    if target["wasm_path"] is not None:
        run_info["wasm"] = str(target["wasm_path"])
        run_info["wasm_sha256"] = hashlib.sha256(target["wasm_path"].read_bytes()).hexdigest()
    (work / "run.json").write_text(json.dumps(run_info))
    if args.replay:
        selected = json.loads(args.replay.read_text())
        # Accept either cases.json/minimized.json or the richer failures.json.
        selected = [entry.get("case", entry) for entry in selected]
        for entry in selected:
            if "operation" in entry:
                entry["expression"] = expression(entry)
    else:
        if args.verify_estdlib:
            selected = estdlib_proof_cases()
        else:
            selected = cases() if lynx else []
        if args.lean_runtime:
            selected += lean_runtime.cases()
        if args.float32:
            selected += lean_runtime.float32_cases()
        selected += generate(args.seed, args.generated, args.float_encoding)
    if not selected:
        raise RuntimeError("No cases selected; use --generated, --replay, --lynx, --lean-runtime, or --float32")
    if not target["psa_crypto"]:
        before = len(selected)
        selected = [entry for entry in selected if not entry.get("requires_psa_crypto")]
        omitted_psa = before - len(selected)
        if omitted_psa:
            print(
                f"Omitted {omitted_psa} PSA-crypto cases (target built without HAVE_PSA_CRYPTO).",
                flush=True,
            )
    if not target["with_zlib"]:
        before = len(selected)
        selected = [entry for entry in selected if not entry.get("requires_zlib")]
        omitted_zlib = before - len(selected)
        if omitted_zlib:
            print(
                f"Omitted {omitted_zlib} zlib cases (target built without WITH_ZLIB).",
                flush=True,
            )
    if args.portable_only:
        oracle_word_size = (
            query_otp_word_size()
            if any(entry.get("word_size_dependent") for entry in selected)
            else None
        )
        selected, omitted_word, omitted_stack = filter_portable_cases(
            selected, target, oracle_word_size
        )
        omitted = omitted_word + omitted_stack
        if omitted:
            print(
                f"Omitted {omitted} target-inapplicable cases "
                f"(word_size={omitted_word}, stacktraces={omitted_stack}).",
                flush=True,
            )
    print(f"Seed {args.seed}; {len(selected)} cases; build {build}", flush=True)
    entries = []
    core_sources = []
    for index, entry in enumerate(selected):
        module = f"lynx_probe_{index}"
        entries.append({**entry, "module": module})
        core_macro = ""
        if "core_body" in entry:
            core_module = f"lynx_core_{index}"
            core_source = work / f"{core_module}.core"
            core_source.write_text(
                f"module '{core_module}' ['entry'/0] attributes []\n"
                f"'entry'/0 = fun () -> {entry['core_body']}\nend\n"
            )
            core_sources.append(core_source)
            core_macro = f"-define(CORE_MODULE,{core_module}).\n"
        (work / f"{module}.erl").write_text(
            f"-module({module}).\n-export([actual/0,start/0]).\n{core_macro}"
            f"actual() -> try {{ok,begin {entry['expression']} end}} "
            "catch Class:Reason -> {exception,Class,Reason} end.\n"
            "start() -> Result = actual(), "
            "erlang:display_string(stdout, <<\"LYNX_SEMANTIC_DONE\\n\">>), "
            "differential:print_result(Result), ok.\n"
        )
    if args.lean_runtime:
        report = lean_runtime.inventory(args.lean_runtime.resolve(), entries)
        (work / "lean-coverage.json").write_text(json.dumps(report, indent=2))
        print("Lean-inspired public-API samples; no Lean proofs or schedule coverage implied.", flush=True)
    (work / "cases.json").write_text(json.dumps(entries))
    helpers = [work / name for name in ["differential.erl", "queue_callbacks.erl", "set_callbacks.erl", "list_folds.erl", "list_callbacks.erl", "list_zipwith.erl", "list_ordering.erl", "list_keys.erl", "ets_tables.erl", "unicode_conv.erl", "int_atom_conv.erl", "string_ops.erl", "float_conv.erl", "base64_ops.erl", "binary_match.erl", "tuple_ops.erl", "crypto_ops.erl", "filename_ops.erl", "io_lib_ops.erl", "math_ops.erl", "zlib_ops.erl", "maps_ops.erl", "json_ops.erl", "calendar_ops.erl", "proc_lib_ops.erl", "gen_server_ops.erl", "gen_statem_ops.erl", "gen_event_aux.erl", "gen_event_ops.erl", "supervisor_ops.erl", "sys_ops_cb.erl", "sys_ops.erl", "estdlib_laws.erl"]]
    for helper_source in helpers:
        shutil.copyfile(Path(__file__).with_name(helper_source.name), helper_source)
    command(
        ["erlc", "-o", str(work)] + [str(p) for p in helpers]
        + [str(work / f"{e['module']}.erl") for e in entries],
        work, work / "compile.log",
    )
    if core_sources:
        command(["erlc", "+from_core", "-o", str(work)] + [str(p) for p in core_sources],
                work, work / "compile-core.log")
    helper = str(Path(__file__).with_suffix(".exs").resolve())
    host = ["mix", "run"] if lynx else ["elixir"]
    mix_env = None
    if lynx:
        mix_env = {**os.environ, "MIX_ENV": "test"}
        if args.jobs > 1 and "LEAN_NUM_THREADS" not in os.environ:
            mix_env["LEAN_NUM_THREADS"] = str(args.jobs)
    export_proofs = args.export_proofs or args.check_proofs or args.check_proofs_paranoid
    export_dir = str(work / "proof-exports") if (lynx and export_proofs) else ""
    atomvm_root = str(Path(__file__).resolve().parents[3]) if args.verify_estdlib else ""
    mode = "prepare_estdlib" if args.verify_estdlib else ("prepare" if lynx else "prepare_generated")
    print("Computing isolated OTP references" + (" and checking Lynx laws..." if lynx else "..."), flush=True)
    prepare_args = [helper, mode, str(work), str(int(args.timeout * 1000))]
    if lynx:
        prepare_args.extend([export_dir, atomvm_root])
    command(host + prepare_args, lynx or work, work / "proofs.log", env=mix_env)
    manifest = json.loads((work / "manifest.json").read_text())
    if lynx and (args.check_proofs or args.check_proofs_paranoid):
        exports = manifest.get("proof_exports", [])
        if not exports:
            raise RuntimeError("Proof checking requested, but no proof exports were produced")
        check_dir = work / "proof-checks"
        check_dir.mkdir(exist_ok=True)
        no_sandbox = shutil.which("bwrap") is None
        check_records = []
        for export_path_str in exports:
            export_path = Path(export_path_str)
            check_cmd = ["lake", "--dir", str(lynx / "Lean"), "check"]
            if args.check_proofs_paranoid:
                check_cmd.append("--paranoid")
            if no_sandbox:
                check_cmd.append("--inadvisably-no-sandbox")
            check_cmd.extend(["--from-export", str(export_path)])
            command(check_cmd, lynx, check_dir / f"{export_path.stem}.log")
            check_records.append({
                "export": str(export_path),
                "paranoid": args.check_proofs_paranoid,
                "sandboxed": not no_sandbox,
                "status": "ok",
            })
        (work / "proof-checks.json").write_text(json.dumps(check_records, indent=2))
        mode_desc = "paranoid kernel checkers" if args.check_proofs_paranoid else "kernel checker"
        print(f"Verified {len(check_records)} proof export(s) via lake check ({mode_desc}).", flush=True)
    arch = target["arch"]
    mode_label = f"{target['execution_mode']}/{arch}" if arch else target["execution_mode"]
    print(f"Checked {manifest['laws']} laws; running {len(entries)} cases ({mode_label}).", flush=True)
    support = manifest.get("support", [])
    fixture_beams = [p.with_suffix(".beam") for p in helpers + core_sources] + [
        work / f"{name}.beam" for name in manifest["fixtures"] + support]
    libraries = [library]
    precompile_only = target["precompiled"] and not target["jit"]
    if precompile_only:
        # The aggregate native archive still embeds bytecode eavmlib modules.
        # Prefer its matching native archive before the aggregate is searched.
        eavmlib = build / "libs/eavmlib/src" / f"eavmlib-{arch}.avm"
        if not eavmlib.is_file():
            raise RuntimeError(f"Build the matching eavmlib library first: {eavmlib}")
        libraries.insert(0, eavmlib)
        run_info.update(eavmlib=str(eavmlib),
                        eavmlib_sha256=hashlib.sha256(eavmlib.read_bytes()).hexdigest())
        (work / "run.json").write_text(json.dumps(run_info))
    if support:
        # Protocol implementations are fixture code; Elixir runtime dependencies
        # must still come from AtomVM's library rather than the host Elixir.
        elixir_library = build / "libs/exavmlib/lib/exavmlib.avm"
        if not elixir_library.is_file():
            elixir_library = target["host_build"] / "libs/exavmlib/lib/exavmlib.avm"
        if not elixir_library.is_file():
            raise RuntimeError(f"Build the bundled Elixir library first: {elixir_library}")
        libraries.append(elixir_library)
        run_info.update(elixir_library=str(elixir_library),
                        elixir_library_sha256=hashlib.sha256(elixir_library.read_bytes()).hexdigest())
        (work / "run.json").write_text(json.dumps(run_info))
    drivers = [work / f"{entry['module']}.beam" for entry in entries]
    if precompile_only:
        native_dir = work / "native"
        native_dir.mkdir()
        elixir_beams = []
        if support:
            elixir_dir = work / "elixir"
            elixir_dir.mkdir()
            command([str(target["packbeam"]), "extract", "--out",
                     str(elixir_dir), str(elixir_library)], work, work / "extract-elixir.log")
            elixir_beams = sorted(elixir_dir.glob("*.beam"))
        command(
            ["erl", "-pa", str(build / "libs/jit/src/beams"), "-noshell",
             "-s", "jit_precompile", "-s", "init", "stop", "--", arch, str(native_dir) + "/"]
            + [str(p) for p in fixture_beams + drivers + elixir_beams],
            work, work / "precompile.log",
        )
        fixture_beams = [native_dir / p.name for p in fixture_beams]
        drivers = [native_dir / p.name for p in drivers]
        if support:
            native_elixir = work / f"exavmlib-{arch}.avm"
            command([str(target["packbeam"]), "create", "--lib", str(native_elixir)]
                    + [str(native_dir / p.name) for p in elixir_beams],
                    work, work / "pack-elixir.log")
            libraries.pop()  # Replace the bytecode-only exavmlib added above.
            libraries.insert(0, native_elixir)
            run_info.update(native_elixir_library=str(native_elixir),
                            native_elixir_library_sha256=hashlib.sha256(native_elixir.read_bytes()).hexdigest())
            (work / "run.json").write_text(json.dumps(run_info))
    actuals = [None] * len(entries)
    progress_lock = threading.Lock()
    completed = 0

    def run_single_case(index, entry, driver):
        nonlocal completed
        pack = work / f"{entry['module']}.avm"
        log_path = work / f"{entry['module']}.log"
        pack_log = work / f"{entry['module']}.pack.log" if args.jobs > 1 else work / "pack.log"
        try:
            command(
                [str(target["packbeam"]), "create", str(pack), str(driver)]
                + [str(p) for p in fixture_beams],
                work, pack_log,
            )
            if args.jobs > 1:
                pack_log.unlink(missing_ok=True)
            try:
                output = command(
                    target["runtime_argv"] + [str(pack)] + [str(p) for p in libraries],
                    work, log_path, timeout=args.timeout,
                )
                lines = [line[len("LYNX_RESULT "):] for line in output.splitlines() if line.startswith("LYNX_RESULT ")]
                if len(lines) != 1:
                    raise RuntimeError(f"Expected one result, got {len(lines)}: {output}")
                encoded = bytes(json.loads(lines[0]))
                actual = {
                    "status": "ok",
                    "stage": "complete",
                    "timeout": False,
                    "value": base64.b64encode(encoded).decode(),
                }
            except CommandTimeoutError as error:
                stage = "transport" if "LYNX_SEMANTIC_DONE" in error.output.splitlines() else "semantic"
                actual = {"status": "error", "stage": stage, "timeout": True, "message": str(error)}
            except (RuntimeError, ValueError, TypeError) as error:
                log_text = log_path.read_text() if log_path.is_file() else ""
                stage = "transport" if "LYNX_SEMANTIC_DONE" in log_text.splitlines() else "semantic"
                actual = {"status": "error", "stage": stage, "timeout": False, "message": str(error)}
        finally:
            pack.unlink(missing_ok=True)
        actuals[index] = actual
        with progress_lock:
            completed += 1
            if completed % 20 == 0:
                print(f"Executed {completed}/{len(entries)} cases", flush=True)

    if args.jobs == 1:
        for index, (entry, driver) in enumerate(zip(entries, drivers)):
            run_single_case(index, entry, driver)
    else:
        with concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs) as executor:
            futures = [
                executor.submit(run_single_case, index, entry, driver)
                for index, (entry, driver) in enumerate(zip(entries, drivers))
            ]
            for future in futures:
                future.result()
    (work / "actuals.json").write_text(json.dumps(actuals))
    # Compare deserialized terms on OTP, not using AtomVM's comparator.
    compare_host = ["mix", "run", "--no-compile"] if lynx else ["elixir"]
    print(command(compare_host + [helper, "compare", str(work)], lynx or work, work / "comparison.log", env=mix_env), end="")
    summary = json.loads((work / "summary.json").read_text())
    if args.lean_runtime:
        report = lean_runtime.inventory(
            args.lean_runtime.resolve(), entries,
            json.loads((work / "failures.json").read_text()),
            json.loads((work / "unverified.json").read_text()),
        )
        (work / "lean-coverage.json").write_text(json.dumps(report, indent=2))
    failures = json.loads((work / "failures.json").read_text()) if summary["failed"] else []
    uncovered = summary["uncovered"] and not args.replay
    if expected_areas is not None:
        unexpected_failures, unexpected_passes, area_counts, total_expected = classify_expected_failures(
            entries, failures, expected_areas
        )
        matched_expected = total_expected - len(unexpected_passes)
        area_summary = ", ".join(f"{name}: {count}" for name, count in area_counts.items())
        print(
            f"Expected failures: {matched_expected}/{total_expected} ({area_summary}); "
            f"{len(unexpected_failures)} unexpected failures; {len(unexpected_passes)} unexpected passes",
            flush=True,
        )
        for entry in unexpected_passes:
            print(f"UNEXPECTED PASS {entry['expression']}", flush=True)
        if args.shrink and unexpected_failures:
            shrink(args, work, unexpected_failures[0])
        if unexpected_failures or unexpected_passes or summary["unverified"] or uncovered:
            raise RuntimeError(
                f"{len(unexpected_failures)} unexpected differential failures, "
                f"{len(unexpected_passes)} unexpected passes, "
                f"{summary['unverified']} unverified cases, "
                f"{summary['uncovered']} uncovered exports; see {work / 'summary.json'}"
            )
    else:
        if args.shrink and failures:
            shrink(args, work, failures[0])
        if summary["failed"] or summary["unverified"] or uncovered:
            raise RuntimeError(
                f"{summary['failed']} differential failures, {summary['unverified']} unverified cases, "
                f"{summary['uncovered']} uncovered exports; see {work / 'summary.json'}"
            )


def etf_result_contract(encoded):
    if not encoded:
        return ("none",)
    try:
        data = base64.b64decode(encoded)
    except Exception:
        return ("invalid",)
    if len(data) < 3 or data[0] != 131:
        return ("invalid",)
    if data[1] != 104:
        return ("term",)
    arity = data[2]
    pos = 3
    atoms = []
    for _ in range(min(arity, 2)):
        if pos >= len(data):
            break
        tag = data[pos]
        if tag == 119 and pos + 2 <= len(data):
            length = data[pos + 1]
            pos += 2
        elif tag in (100, 118) and pos + 3 <= len(data):
            length = (data[pos + 1] << 8) | data[pos + 2]
            pos += 3
        else:
            break
        atoms.append(data[pos:pos + length].decode("utf-8", errors="replace"))
        pos += length
    if atoms and atoms[0] == "ok" and arity == 2:
        return ("ok",)
    if len(atoms) >= 2 and atoms[0] == "exception" and arity == 3:
        return ("exception", atoms[1])
    return ("tuple", arity)


def same_failure_contract(original, reduced):
    if original["case"].get("operation") != reduced["case"].get("operation"):
        return False
    if etf_result_contract(original.get("expected")) != etf_result_contract(reduced.get("expected")):
        return False
    orig_actual = original.get("actual", {})
    red_actual = reduced.get("actual", {})
    if orig_actual.get("status") != red_actual.get("status"):
        return False
    if orig_actual.get("stage") != red_actual.get("stage"):
        return False
    if orig_actual.get("timeout") != red_actual.get("timeout"):
        return False
    if orig_actual.get("status") == "ok":
        if etf_result_contract(orig_actual.get("value")) != etf_result_contract(red_actual.get("value")):
            return False
    return True


def shrink(args, work, failure):
    current = failure["case"]
    if "operation" not in current:
        print("Shrinking is available for generated cases only.")
        return
    print("Reducing the first failure (at most 30 trials)...", flush=True)
    trial = work / "shrink-trial"
    source = work / "minimized.json"
    attempts = 0
    while attempts < 30:
        improved = False
        for candidate in candidates(current):
            if attempts >= 30:
                break
            attempts += 1
            source.write_text(json.dumps([candidate]))
            command_line = [sys.executable, str(Path(__file__).resolve()), "--build", str(args.build.resolve()),
                            "--replay", str(source), "--timeout", str(args.timeout), "--output", str(trial)]
            if args.host_build:
                command_line.extend(["--host-build", str(args.host_build.resolve())])
            if args.float32:
                command_line.append("--float32")
            try:
                command(command_line, work, work / "shrink.log")
            except RuntimeError:
                # Compilation/reference/unverified failures are not evidence of the reduced VM mismatch.
                unverified = json.loads((trial / "unverified.json").read_text()) if (trial / "unverified.json").exists() else []
                if not unverified and (trial / "failures.json").exists():
                    reduced = json.loads((trial / "failures.json").read_text())
                    if reduced and same_failure_contract(failure, reduced[0]):
                        current = candidate
                        improved = True
            finally:
                shutil.rmtree(trial, ignore_errors=True)
            if improved:
                break
        if not improved:
            break
    source.write_text(json.dumps([current]))
    print(f"Reproducer after {attempts} reduction trials: {current['expression']}", flush=True)
    print(f"Replay with --replay {source}", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--lynx", type=Path, help="Also check fixture laws/calls from this Lynx checkout")
    parser.add_argument("--verify-estdlib", action="store_true",
                        help="Formally verify AtomVM's estdlib calendar/queue laws with --lynx and check them differentially")
    parser.add_argument("--export-proofs", action="store_true",
                        help="Export verified Lynx declarations to proof-exports/*.ndjson (requires --lynx)")
    parser.add_argument("--check-proofs", action="store_true",
                        help="Export and independently verify Lynx proof exports via lake check --from-export (requires --lynx)")
    parser.add_argument("--check-proofs-paranoid", action="store_true",
                        help="Export and run paranoid external checkers via lake check --paranoid --from-export (requires --lynx)")
    parser.add_argument("--lean-runtime", type=Path,
                        help="Also sample public behaviors from this checkout's Lean/LynxTest inventory")
    parser.add_argument("--seed", type=int, default=1, help="Reproducible generator seed (default: 1)")
    parser.add_argument("--generated", type=int, default=1000, help="Generated cases (default: 1000; 0 disables generation)")
    parser.add_argument("--float-encoding", action="store_true", help="Focus generated cases on float16/32 encoding boundaries")
    parser.add_argument("--float32", action="store_true", help="Include IEEE-754 binary32 cases with float32 expectations")
    parser.add_argument("--replay", type=Path, help="Replay cases.json, failures.json, or minimized.json instead of generating")
    parser.add_argument(
        "--expected-failures", type=Path,
        help="JSON manifest of known failing areas expected to fail (fails on unexpected failures or passes)",
    )
    parser.add_argument(
        "--portable-only", action="store_true",
        help="Omit word-size- or stacktrace-dependent recipes when the target configuration differs from the oracle",
    )
    parser.add_argument(
        "--jobs", type=int, default=1,
        help="Parallel worker threads for case execution (default: 1)",
    )
    parser.add_argument("--shrink", action="store_true", help="Try up to 30 reductions of the first generated failure")
    parser.add_argument(
        "--build", type=Path, default=Path(__file__).resolve().parents[3] / "build",
        help="Existing AtomVM CMake build (generic_unix or emscripten)",
    )
    parser.add_argument(
        "--host-build", type=Path, default=None,
        help="Host AtomVM build providing PackBEAM and pre-built target libraries for cross targets",
    )
    parser.add_argument("--output", type=Path, help="Keep logs/binaries in a new or empty directory")
    parser.add_argument("--timeout", type=float, default=5, help="Seconds per OTP/AtomVM case (default: 5)")
    args = parser.parse_args()
    if (args.export_proofs or args.check_proofs or args.check_proofs_paranoid or args.verify_estdlib) and not args.lynx:
        parser.error("--verify-estdlib, --export-proofs, --check-proofs, and --check-proofs-paranoid require --lynx")
    if not math.isfinite(args.timeout) or args.timeout <= 0:
        parser.error("--timeout must be positive and finite")
    if args.generated < 0:
        parser.error("--generated must not be negative")
    if args.jobs < 1:
        parser.error("--jobs must be at least 1")
    work = None
    try:
        if args.output:
            work = args.output.resolve()
            work.mkdir(parents=True, exist_ok=True)
            if any(work.iterdir()):
                parser.error("--output must be a new or empty directory")
            print(f"Keeping results in {work}", flush=True)
            validate(args, work)
        else:
            work = Path(tempfile.mkdtemp(prefix="atomvm-differential-"))
            validate(args, work)
            shutil.rmtree(work)
    except (OSError, RuntimeError, ValueError, KeyError) as error:
        print(f"ERROR: {error}", file=sys.stderr)
        if work:
            print(f"Retained results in {work}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
