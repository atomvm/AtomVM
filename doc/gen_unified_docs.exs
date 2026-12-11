#!/usr/bin/env elixir
#
# This file is part of AtomVM.
#
# Copyright 2026 AtomVM contributors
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

# Prototype unified ExDoc generator combining:
# - Markdown Guides (doc/src/*.md + repo Markdown docs)
# - estdlib (Erlang standard library)
# - eavmlib (Erlang AtomVM library)
# - exavmlib (Elixir AtomVM library + elixir_erl_pass.erl)
# - libAtomVM (C runtime via Doxygen XML + doxygen_ex)
#
# Usage:
#   elixir doc/gen_unified_docs.exs [VERSION] [OUTPUT_DIR] [OPTIONS]
#
# Options:
#   --strict               Enable all --fail-on-* checks
#   --fail-on-empty        Fail if any library, C runtime, or guides section is empty
#   --fail-on-no-dot       Fail if Graphviz `dot` is missing when rendering .dot diagrams
#   --fail-on-missing-guide  Fail if any expected Markdown guide file is missing
#
# Env:
#   DOXYGEN_EX_PATH   Local path to doxygen_ex checkout (default: ../doxygen_ex if present)
#   DOXYGEN_EX_REPO   GitHub repo for doxygen_ex (default: petermm/doxygen_ex)
#   DOXYGEN_EX_REF    Git ref/commit for GitHub fetch (default: pinned SHA)
#   DOXYGEN_XML_DIR   Pre-generated Doxygen XML dir (default: runs doxygen)
#   SOURCE_REF        Git ref for source links (default: "v" <> VERSION)
#   KEEP_STAGE        Set to "1" to keep temporary staging dir

repo_dir = Path.expand("..", __DIR__)
local_doxygen_ex = Path.expand("../doxygen_ex", repo_dir)
default_doxygen_ex_repo = "petermm/doxygen_ex"
default_doxygen_ex_ref = "a0f6eb07df79c4f6819ef1cff73be7e674fd06cf"

env_path = System.get_env("DOXYGEN_EX_PATH")
env_repo = System.get_env("DOXYGEN_EX_REPO")
env_ref = System.get_env("DOXYGEN_EX_REF")

doxygen_ex_dep =
  cond do
    is_binary(env_path) and env_path != "" ->
      expanded = Path.expand(env_path)

      unless File.dir?(expanded) do
        Mix.raise("DOXYGEN_EX_PATH not found: #{expanded}")
      end

      {:doxygen_ex, path: expanded}

    (is_binary(env_repo) and env_repo != "") or (is_binary(env_ref) and env_ref != "") ->
      repo = if is_binary(env_repo) and env_repo != "", do: env_repo, else: default_doxygen_ex_repo
      ref = if is_binary(env_ref) and env_ref != "", do: env_ref, else: default_doxygen_ex_ref
      {:doxygen_ex, github: repo, ref: ref}

    File.dir?(local_doxygen_ex) ->
      {:doxygen_ex, path: local_doxygen_ex}

    true ->
      {:doxygen_ex, github: default_doxygen_ex_repo, ref: default_doxygen_ex_ref}
  end

Mix.install([
  doxygen_ex_dep
])

defmodule AtomVM.UnifiedDocs.LanguageC do
  @moduledoc false

  def info do
    %{
      id: "c",
      name: "C",
      url: "",
      lexer: {Makeup.Lexers.CLexer, []},
      light_theme: %{},
      dark_theme: %{}
    }
  end

  def highlight_info, do: DoxygenEx.LanguageC.highlight_info()
  def autolink_doc(doc_content, opts), do: DoxygenEx.LanguageC.autolink_doc(doc_content, opts)
  def autolink_spec(spec_content, opts), do: DoxygenEx.LanguageC.autolink_spec(spec_content, opts)
  def format_spec_attribute(doc_node), do: DoxygenEx.LanguageC.format_spec_attribute(doc_node)
  def format_spec(spec), do: to_string(spec)
end

defmodule AtomVM.UnifiedDocs do
  @moduledoc false

  @erl_prefixes %{
    "estdlib" => "avm_estdlib__",
    "eavmlib" => "avm_eavmlib__",
    "avm_network" => "avm_network__",
    "avm_esp32" => "avm_esp32__",
    "avm_rp2" => "avm_rp2__",
    "avm_emscripten" => "avm_emscripten__",
    "alisp" => "avm_alisp__",
    "etest" => "avm_etest__",
    "exavmlib" => "avm_exavmlib__"
  }
  @ex_prefix "AvmEx__"

  @group_estdlib "estdlib (Erlang)"
  @group_eavmlib "eavmlib (Erlang)"
  @group_avm_network "avm_network (Erlang)"
  @group_avm_esp32 "avm_esp32 (Erlang)"
  @group_avm_rp2 "avm_rp2 (Erlang)"
  @group_avm_emscripten "avm_emscripten (Erlang)"
  @group_alisp "alisp (Erlang)"
  @group_etest "etest (Erlang)"
  @group_exavmlib "exavmlib (Elixir)"
  @group_exavmlib_exceptions "exavmlib Exceptions"
  @group_c "libAtomVM (C)"

  @erlang_libs [
    {"eavmlib", @group_eavmlib, :all},
    {"avm_network", @group_avm_network, :all},
    {"avm_esp32", @group_avm_esp32, :all},
    {"avm_rp2", @group_avm_rp2, ["pico.erl"]},
    {"avm_emscripten", @group_avm_emscripten, :all},
    {"alisp", @group_alisp, :all},
    {"etest", @group_etest, :all},
    {"estdlib", @group_estdlib, :all}
  ]

  @group_order [
    @group_eavmlib,
    @group_avm_network,
    @group_avm_esp32,
    @group_avm_rp2,
    @group_avm_emscripten,
    @group_alisp,
    @group_etest,
    @group_estdlib,
    @group_exavmlib,
    @group_exavmlib_exceptions,
    @group_c
  ]

  @sub_group_order [
    "Hardware & AtomVM",
    "Core & Data Types",
    "Concurrency & OTP",
    "Protocols",
    "Core Runtime",
    "Terms & Memory",
    "Data Structures",
    "NIFs, Ports & Platform",
    "JIT, Pack & Diagnostics",
    "Other"
  ]

  @c_subsystem_map %{
    "atomvm_version" => "Core Runtime",
    "context" => "Core Runtime",
    "exportedfunction" => "Core Runtime",
    "globalcontext" => "Core Runtime",
    "mailbox" => "Core Runtime",
    "module" => "Core Runtime",
    "scheduler" => "Core Runtime",
    "smp" => "Core Runtime",
    "stacktrace" => "Core Runtime",
    "timer_list" => "Core Runtime",
    "atom" => "Terms & Memory",
    "atom_table" => "Terms & Memory",
    "bitstring" => "Terms & Memory",
    "defaultatoms" => "Terms & Memory",
    "external_term" => "Terms & Memory",
    "float_utils" => "Terms & Memory",
    "intn" => "Terms & Memory",
    "memory" => "Terms & Memory",
    "overflow_helpers" => "Terms & Memory",
    "refc_binary" => "Terms & Memory",
    "resources" => "Terms & Memory",
    "term" => "Terms & Memory",
    "term_typedef" => "Terms & Memory",
    "dictionary" => "Data Structures",
    "ets" => "Data Structures",
    "ets_multimap" => "Data Structures",
    "list" => "Data Structures",
    "synclist" => "Data Structures",
    "unicode" => "Data Structures",
    "valueshashtable" => "Data Structures",
    "bif" => "NIFs, Ports & Platform",
    "dist_nifs" => "NIFs, Ports & Platform",
    "erl_nif" => "NIFs, Ports & Platform",
    "erl_nif_priv" => "NIFs, Ports & Platform",
    "inet" => "NIFs, Ports & Platform",
    "interop" => "NIFs, Ports & Platform",
    "listeners" => "NIFs, Ports & Platform",
    "nifs" => "NIFs, Ports & Platform",
    "otp_crypto" => "NIFs, Ports & Platform",
    "otp_net" => "NIFs, Ports & Platform",
    "otp_socket" => "NIFs, Ports & Platform",
    "otp_ssl" => "NIFs, Ports & Platform",
    "platform_nifs" => "NIFs, Ports & Platform",
    "port" => "NIFs, Ports & Platform",
    "portnifloader" => "NIFs, Ports & Platform",
    "posix_nifs" => "NIFs, Ports & Platform",
    "sys" => "NIFs, Ports & Platform",
    "sys_mbedtls" => "NIFs, Ports & Platform",
    "avmpack" => "JIT, Pack & Diagnostics",
    "debug" => "JIT, Pack & Diagnostics",
    "iff" => "JIT, Pack & Diagnostics",
    "jit" => "JIT, Pack & Diagnostics",
    "jit_stream_flash" => "JIT, Pack & Diagnostics",
    "trace" => "JIT, Pack & Diagnostics",
    "unlocalized" => "JIT, Pack & Diagnostics",
    "utils" => "JIT, Pack & Diagnostics"
  }

  @exavmlib_subsystem_map %{
    "GenServer" => "Concurrency & OTP",
    "Process" => "Concurrency & OTP",
    "Supervisor" => "Concurrency & OTP",
    "Supervisor.Spec" => "Concurrency & OTP",
    "Collectable" => "Protocols",
    "Enumerable" => "Protocols",
    "List.Chars" => "Protocols",
    "String.Chars" => "Protocols",
    "AVMPort" => "Hardware & AtomVM",
    "Console" => "Hardware & AtomVM",
    "Esp.ADC" => "Hardware & AtomVM",
    "GPIO" => "Hardware & AtomVM",
    "I2C" => "Hardware & AtomVM",
    "LEDC" => "Hardware & AtomVM"
  }

  def main(args, repo_dir) do
    {version, out_dir_arg, flags} = parse_args(args, repo_dir)
    out_dir = Path.expand(out_dir_arg, repo_dir)

    source_ref =
      case System.get_env("SOURCE_REF") do
        nil -> "v" <> version
        "" -> "v" <> version
        ref -> ref
      end

    stage_dir = make_stage_dir()
    keep_stage? = System.get_env("KEEP_STAGE") == "1"

    try do
      run(repo_dir, stage_dir, version, source_ref, out_dir, flags)
    after
      if keep_stage? do
        IO.puts("Keeping staging directory: #{stage_dir}")
      else
        File.rm_rf!(stage_dir)
      end
    end
  end

  @doc false
  def parse_args(args, repo_dir) do
    {opts, positional, invalid} =
      OptionParser.parse(args,
        strict: [
          fail_on_empty: :boolean,
          fail_on_no_dot: :boolean,
          fail_on_missing_guide: :boolean,
          strict: :boolean
        ]
      )

    if invalid != [] or length(positional) > 2 do
      Mix.raise(
        "Usage: elixir doc/gen_unified_docs.exs [VERSION] [OUTPUT_DIR] [--strict] [--fail-on-empty] [--fail-on-no-dot] [--fail-on-missing-guide]"
      )
    end

    strict? = Keyword.get(opts, :strict, false)

    flags = %{
      fail_on_empty: strict? or Keyword.get(opts, :fail_on_empty, false),
      fail_on_no_dot: strict? or Keyword.get(opts, :fail_on_no_dot, false),
      fail_on_missing_guide: strict? or Keyword.get(opts, :fail_on_missing_guide, false)
    }

    case positional do
      [] -> {read_default_version(repo_dir), "doc/unified", flags}
      [version] -> {version, "doc/unified", flags}
      [version, out_dir] -> {version, out_dir, flags}
    end
  end

  defp read_default_version(repo_dir) do
    version_cmake = Path.join(repo_dir, "version.cmake")

    with {:ok, bin} <- File.read(version_cmake),
         [_, vsn] <- Regex.run(~r/set\(ATOMVM_BASE_VERSION\s+"([^"]+)"\)/, bin) do
      vsn
    else
      _ -> "0.1.0"
    end
  end

  defp make_stage_dir do
    base_tmp = System.tmp_dir!()
    unique = System.unique_integer([:positive])
    dir = Path.join(base_tmp, "atomvm_unified_docs_#{System.pid()}_#{unique}")
    File.mkdir_p!(dir)
    dir
  end

  defp run(repo_dir, stage_dir, version, source_ref, out_dir, flags) do
    IO.puts("Preparing unified AtomVM documentation (#{version}, ref #{source_ref})...")

    {compiled_erlang, _known_behaviours} =
      Enum.map_reduce(@erlang_libs, %{}, fn {lib_name, group_title, only_files}, known_behaviours ->
        {ebin, prefix, mod_map} =
          stage_and_compile_erlang(repo_dir, stage_dir, lib_name, version, only_files, known_behaviours)

        Code.prepend_path(ebin)
        {{lib_name, group_title, ebin, prefix}, Map.merge(mod_map, known_behaviours)}
      end)

    {exavmlib_ebin, exavmlib_prefixes} = stage_and_compile_elixir(repo_dir, stage_dir, "exavmlib", version)

    ebin_paths = Enum.map(compiled_erlang, fn {_, _, ebin, _} -> ebin end) ++ [exavmlib_ebin]
    Code.prepend_paths(ebin_paths, cache: true)

    xml_dir = ensure_doxygen_xml(repo_dir, stage_dir)
    {c_nodes, c_symbol_to_target, c_type_to_target} = build_c_nodes(repo_dir, stage_dir, xml_dir, source_ref)

    if flags.fail_on_empty and c_nodes == [] do
      Mix.raise("No documentable C (libAtomVM) modules produced")
    end

    staged_static = prepare_static_assets(repo_dir, stage_dir, flags)
    source_url_pattern_fn = build_source_url_pattern(repo_dir, stage_dir, source_ref)

    base_opts = [
      source_url: "https://github.com/atomvm/AtomVM",
      source_ref: source_ref,
      source_url_pattern: source_url_pattern_fn,
      homepage_url: "https://atomvm.org",
      logo: Path.join(staged_static, "AVM-alt.png"),
      assets: %{
        staged_static => "_static",
        Path.join(repo_dir, "doc/assets") => "doc/assets",
        Path.join(repo_dir, "LICENSES") => "LICENSES"
      },
      main: "welcome-to-atomvm",
      extra_section: "GUIDES",
      groups_for_modules: Enum.map(@group_order, &{&1, ~r/(?!)/}),
      apps: Enum.map(@erlang_libs, fn {lib, _, _} -> String.to_atom(lib) end) ++ [:exavmlib],
      api_reference: true,
      before_closing_head_tag: %{html: sidebar_css()},
      before_closing_body_tag: %{html: sidebar_js()},
      output: out_dir,
      formatters: ["html", "markdown", "epub"]
    ]

    {erlang_nodes, erlang_filtered} =
      Enum.reduce(compiled_erlang, {[], []}, fn {lib_name, group_title, ebin, _prefix}, {acc_n, acc_f} ->
        {nodes, filtered} =
          retrieve_lib_nodes(ebin, base_opts, :erlang, fn node ->
            %{node | group: group_title}
          end)

        if flags.fail_on_empty and nodes == [] do
          Mix.raise("No documentable Erlang modules found for library '#{lib_name}'")
        end

        {acc_n ++ nodes, acc_f ++ filtered}
      end)

    {exavmlib_nodes, exavmlib_filtered} =
      retrieve_lib_nodes(exavmlib_ebin, base_opts, :elixir, fn node ->
        cond do
          String.starts_with?(node.id, @ex_prefix) ->
            clean_name = strip_prefixes(node.id, exavmlib_prefixes)

            if node.type == :exception do
              %{node | id: "elixir-" <> clean_name, group: @group_exavmlib_exceptions, nested_context: nil}
            else
              %{
                node
                | id: "elixir-" <> clean_name,
                  group: @group_exavmlib,
                  nested_context: exavmlib_nested_context(clean_name)
              }
            end

          node.type == :exception ->
            %{node | group: @group_exavmlib_exceptions, nested_context: nil}

          true ->
            clean_name = strip_prefixes(node.title, exavmlib_prefixes)
            %{node | group: @group_exavmlib, nested_context: exavmlib_nested_context(clean_name)}
        end
      end)

    if flags.fail_on_empty and exavmlib_nodes == [] do
      Mix.raise("No documentable Elixir modules found for library 'exavmlib'")
    end

    erl_prefixes = Enum.map(compiled_erlang, fn {_, _, _, p} -> p end)
    all_prefixes = erl_prefixes ++ exavmlib_prefixes
    erl_anchor_map = build_erl_anchor_map(erlang_nodes, erl_prefixes)

    {staged_extras, staged_groups_for_extras} =
      stage_guides(repo_dir, stage_dir, c_symbol_to_target, erl_anchor_map, version, flags)

    if flags.fail_on_empty and staged_extras == [] do
      Mix.raise("No guide files staged for documentation")
    end

    common_opts =
      Keyword.merge(base_opts,
        extras: staged_extras,
        groups_for_extras: staged_groups_for_extras
      )

    all_modules =
      sort_unified_modules(erlang_nodes ++ exavmlib_nodes ++ c_nodes, all_prefixes)

    filtered_modules = erlang_filtered ++ exavmlib_filtered

    # Run extras relative to repo_dir so relative asset links match cleanly
    File.cd!(repo_dir, fn ->
      retriever_config = ExDoc.Config.build(common_opts)
      formatter_config = ExDoc.Formatter.Config.build("AtomVM", version, common_opts)
      built_extras = ExDoc.Extras.build(staged_extras, retriever_config)

      File.rm_rf!(out_dir)
      File.mkdir_p!(out_dir)

      for formatter <- [ExDoc.Formatter.HTML, ExDoc.Formatter.MARKDOWN, ExDoc.Formatter.EPUB] do
        IO.puts("Rendering #{inspect(formatter)}...")
        entrypoint = ExDoc.Formatter.run(formatter, formatter_config, all_modules, filtered_modules, built_extras)
        IO.puts("  -> #{entrypoint}")
      end

      apply_c_signature_highlighting(out_dir, c_type_to_target)

      IO.puts("Stripping temporary prefixes from #{out_dir}...")
      strip_prefixes_in_dir(out_dir, all_prefixes)
    end)

    IO.puts("Unified documentation generated in #{out_dir}")
  end

  defp retrieve_lib_nodes(ebin_dir, common_opts, proglang, transform_fn) do
    opts = Keyword.merge(common_opts, proglang: proglang, source_beam: [ebin_dir])
    config = ExDoc.Config.build(opts)
    {nodes, filtered} = ExDoc.Retriever.docs_from_dir([ebin_dir], config)
    grouped = Enum.map(nodes, transform_fn)
    {grouped, filtered}
  end

  defp sort_unified_modules(nodes, prefixes) do
    order_map = @group_order |> Enum.with_index() |> Map.new()
    sub_order_map = @sub_group_order |> Enum.with_index() |> Map.new()

    Enum.sort_by(nodes, fn node ->
      display_name = strip_prefixes(node.nested_title || node.title, prefixes)
      clean_id = strip_prefixes(node.id, prefixes)

      sub_idx =
        if is_nil(node.nested_context) do
          -1
        else
          Map.get(sub_order_map, node.nested_context, 999)
        end

      {
        Map.get(order_map, node.group, 999),
        sub_idx,
        node.nested_context || "",
        String.downcase(display_name),
        String.downcase(clean_id)
      }
    end)
  end

  defp exavmlib_nested_context(name), do: Map.get(@exavmlib_subsystem_map, name, "Core & Data Types")
  defp c_nested_context(name), do: Map.get(@c_subsystem_map, name, "Other")

  defp build_source_url_pattern(repo_dir, stage_dir, source_ref) do
    stage_marker = "/" <> Path.basename(stage_dir) <> "/"

    fn path, line ->
      path_str = to_string(path)

      rel_path =
        cond do
          String.contains?(path_str, stage_marker) ->
            [_, rel_in_stage] = String.split(path_str, stage_marker, parts: 2)
            map_stage_rel_to_repo(rel_in_stage)

          String.starts_with?(path_str, repo_dir <> "/") ->
            Path.relative_to(path_str, repo_dir)

          true ->
            map_stage_rel_to_repo(path_str)
        end

      "https://github.com/atomvm/AtomVM/blob/#{source_ref}/#{rel_path}#L#{line}"
    end
  end

  defp map_stage_rel_to_repo(rel) do
    case Path.split(rel) do
      ["guides", "doc", "release-notes.md"] ->
        "doc/release-notes.md.in"

      ["guides" | rest] ->
        Path.join(rest)

      [lib_name | rest] ->
        if Map.has_key?(@erl_prefixes, lib_name) do
          Path.join(["libs", lib_name | rest])
        else
          rel
        end

      _ ->
        rel
    end
  end

  ## Erlang staging & compilation

  defp stage_and_compile_erlang(repo_dir, stage_dir, lib_name, version, only_files, known_behaviours) do
    prefix = Map.fetch!(@erl_prefixes, lib_name)
    lib_dir = Path.join([repo_dir, "libs", lib_name])
    orig_src = Path.join(lib_dir, "src")

    lib_stage = Path.join(stage_dir, lib_name)
    stage_src = Path.join(lib_stage, "src")
    stage_ebin = Path.join(lib_stage, "ebin")
    stage_doc = Path.join(lib_stage, "doc")
    File.mkdir_p!(stage_src)
    File.mkdir_p!(stage_ebin)
    File.mkdir_p!(stage_doc)

    for hrl <- Path.wildcard(Path.join(orig_src, "*.hrl")) do
      File.cp!(hrl, Path.join(stage_src, Path.basename(hrl)))
    end

    erl_files =
      orig_src
      |> Path.join("*.erl")
      |> Path.wildcard()
      |> Enum.sort()
      |> then(fn files ->
        if is_list(only_files) do
          Enum.filter(files, &(Path.basename(&1) in only_files))
        else
          files
        end
      end)

    IO.puts("Staging & compiling #{lib_name} (#{length(erl_files)} modules)...")

    local_behaviours = collect_custom_behaviours(erl_files, prefix)
    behaviours_map = Map.merge(local_behaviours, known_behaviours)

    staged =
      Enum.map(erl_files, fn erl_path ->
        mod_name = Path.basename(erl_path, ".erl")
        staged_name = prefix <> mod_name
        dst_path = Path.join(stage_src, staged_name <> ".erl")
        {defines_beh?, uses_beh?} = rewrite_erl_module(erl_path, dst_path, mod_name, staged_name, behaviours_map)
        {mod_name, staged_name, defines_beh?, uses_beh?}
      end)

    compile_order =
      Enum.sort_by(staged, fn {mod_name, _s, defines_beh?, uses_beh?} ->
        tier =
          cond do
            defines_beh? and not uses_beh? -> 0
            defines_beh? -> 1
            true -> 2
          end

        {tier, mod_name}
      end)

    module_atoms = Enum.map(staged, fn {_, s, _, _} -> String.to_atom(s) end)
    app_atom = String.to_atom(lib_name)

    libs_dir = Path.join(repo_dir, "libs")
    libs_include = Path.join(libs_dir, "include")
    lib_include = Path.join(lib_dir, "include")

    include_dirs =
      ["src"] ++
        if(File.dir?(lib_include), do: [lib_include], else: []) ++
        [libs_include, libs_dir]

    write_app_file(Path.join(stage_src, "#{lib_name}.app.src"), app_atom, version, module_atoms)

    Code.prepend_path(stage_ebin)

    File.cd!(lib_stage, fn ->
      Enum.each(compile_order, fn {mod_name, staged_name, _, _} ->
        rel_src = Path.join("src", staged_name <> ".erl")
        compile_erl_file(mod_name, rel_src, stage_ebin, include_dirs)
      end)

      write_app_file(Path.join(stage_ebin, "#{lib_name}.app"), app_atom, version, module_atoms)

      edoc_opts = [
        {:source_path, [~c"src"]},
        {:preprocess, true},
        {:doclet, :edoc_doclet_chunks},
        {:layout, :edoc_layout_chunks},
        {:dir, String.to_charlist(stage_doc)},
        {:includes, Enum.map(include_dirs, &String.to_charlist/1)}
      ]

      :ok = :edoc.application(app_atom, String.to_charlist(lib_stage), edoc_opts)
      convert_chunks_to_markdown(Path.join(stage_doc, "chunks"), stage_ebin, app_atom)
    end)

    {stage_ebin, prefix, local_behaviours}
  end

  @doc false
  def collect_custom_behaviours(erl_files, prefix) do
    Enum.reduce(erl_files, %{}, fn erl_path, acc ->
      mod_name = Path.basename(erl_path, ".erl")
      src = File.read!(erl_path)
      defines_beh? = Regex.match?(~r/^-callback\b|\bbehaviour_info\b/m, src)
      otp_module? = :code.which(String.to_atom(mod_name)) != :non_existing

      if defines_beh? and not otp_module? do
        Map.put(acc, mod_name, prefix <> mod_name)
      else
        acc
      end
    end)
  end

  ## Elixir staging & compilation

  defp stage_and_compile_elixir(repo_dir, stage_dir, lib_name, version) do
    elixirc = System.find_executable("elixirc") || Mix.raise("Could not find 'elixirc' in PATH")
    erl_prefix = Map.fetch!(@erl_prefixes, lib_name)

    lib_dir = Path.join([repo_dir, "libs", lib_name])
    orig_lib = Path.join(lib_dir, "lib")

    lib_stage = Path.join(stage_dir, lib_name)
    stage_lib = Path.join(lib_stage, "lib")
    stage_ebin = Path.join(lib_stage, "ebin")
    stage_doc = Path.join(lib_stage, "doc")
    File.mkdir_p!(stage_lib)
    File.mkdir_p!(stage_ebin)
    File.mkdir_p!(stage_doc)

    for hrl <- Path.wildcard(Path.join(orig_lib, "*.hrl")) do
      File.cp!(hrl, Path.join(stage_lib, Path.basename(hrl)))
    end

    ex_files = orig_lib |> Path.join("*.ex") |> Path.wildcard() |> Enum.sort()
    erl_files = orig_lib |> Path.join("*.erl") |> Path.wildcard() |> Enum.sort()

    IO.puts("Staging & compiling #{lib_name} (#{length(ex_files)} .ex, #{length(erl_files)} .erl)...")

    Enum.each(ex_files, fn ex_path ->
      dst_path = Path.join(stage_lib, Path.basename(ex_path))
      rewrite_ex_file(ex_path, dst_path)
    end)

    staged_erls =
      Enum.map(erl_files, fn erl_path ->
        mod_name = Path.basename(erl_path, ".erl")
        staged_name = erl_prefix <> mod_name
        dst_path = Path.join(stage_lib, staged_name <> ".erl")
        rewrite_erl_module(erl_path, dst_path, mod_name, staged_name)
        {mod_name, staged_name}
      end)

    libs_dir = Path.join(repo_dir, "libs")
    libs_include = Path.join(libs_dir, "include")
    lib_include = Path.join(lib_dir, "include")

    include_dirs =
      ["lib"] ++
        if(File.dir?(lib_include), do: [lib_include], else: []) ++
        [libs_include, libs_dir]

    app_atom = String.to_atom(lib_name)

    File.cd!(lib_stage, fn ->
      rel_ex = Enum.map(ex_files, &Path.join("lib", Path.basename(&1)))

      {_out, status} =
        System.cmd(elixirc, ["--ignore-module-conflict", "-o", stage_ebin | rel_ex],
          stderr_to_stdout: true,
          into: IO.stream(:stdio, :line)
        )

      if status != 0, do: Mix.raise("elixirc failed for #{lib_name}")

      Enum.each(staged_erls, fn {mod_name, staged_name} ->
        rel_src = Path.join("lib", staged_name <> ".erl")
        compile_erl_file(mod_name, rel_src, stage_ebin, include_dirs)
      end)

      beam_modules =
        stage_ebin
        |> Path.join("*.beam")
        |> Path.wildcard()
        |> Enum.sort()
        |> Enum.map(&(&1 |> Path.basename(".beam") |> String.to_atom()))

      write_app_file(Path.join(stage_ebin, "#{lib_name}.app"), app_atom, version, beam_modules)

      if staged_erls != [] do
        edoc_opts = [
          {:source_path, [~c"lib"]},
          {:preprocess, true},
          {:doclet, :edoc_doclet_chunks},
          {:layout, :edoc_layout_chunks},
          {:dir, String.to_charlist(stage_doc)},
          {:includes, Enum.map(include_dirs, &String.to_charlist/1)}
        ]

        :ok = :edoc.application(app_atom, String.to_charlist(lib_stage), edoc_opts)
        convert_chunks_to_markdown(Path.join(stage_doc, "chunks"), stage_ebin, app_atom)
      end
    end)

    {stage_ebin, [@ex_prefix, erl_prefix]}
  end

  defp rewrite_ex_file(src_path, dst_path) do
    bin0 = File.read!(src_path)

    bin1 =
      Regex.replace(
        ~r/^defmodule Kernel do\r?$/m,
        bin0,
        "defmodule #{@ex_prefix}Kernel do; import Kernel, except: [abs: 1, div: 2, rem: 2, inspect: 1, inspect: 2, max: 2, min: 2, struct: 1, struct: 2, struct!: 1, struct!: 2]"
      )

    bin2 =
      Regex.replace(
        ~r/^(defmodule|defprotocol|defimpl)(\s+)((?!#{@ex_prefix})[A-Z][A-Za-z0-9_.]*)/m,
        bin1,
        "\\1\\2#{@ex_prefix}\\3"
      )

    File.write!(dst_path, bin2)
  end

  @doc false
  def rewrite_erl_module(src_path, dst_path, mod_name, staged_name, known_behaviours \\ %{}) do
    bin = File.read!(src_path)
    pattern = ~r/^(-module\()#{Regex.escape(mod_name)}(\)\.)/m
    updated = Regex.replace(pattern, bin, "\\1#{staged_name}\\2")

    if updated == bin do
      Mix.raise("Could not rewrite -module(#{mod_name}). in #{src_path}")
    end

    updated_with_behaviours =
      Regex.replace(~r/^(-behaviou?r\()([a-z][a-zA-Z0-9_]*)(\)\.)/m, updated, fn full, pre, beh, post ->
        case Map.fetch(known_behaviours, beh) do
          {:ok, staged_beh} -> "#{pre}#{staged_beh}#{post}"
          :error -> full
        end
      end)

    File.write!(dst_path, updated_with_behaviours)
    defines_beh? = Regex.match?(~r/^-callback\b|\bbehaviour_info\b/m, updated_with_behaviours)
    uses_beh? = Regex.match?(~r/^-behaviou?r\(/m, updated_with_behaviours)
    {defines_beh?, uses_beh?}
  end

  defp compile_erl_file(mod_name, rel_src, stage_ebin, include_dirs) do
    extra_opts =
      if mod_name == "erlang" do
        fas = extract_exported_fas(rel_src, include_dirs)
        [{:no_auto_import, fas}]
      else
        []
      end

    opts =
      [
        :debug_info,
        {:outdir, String.to_charlist(stage_ebin)},
        :report_errors,
        :report_warnings,
        :return_errors
      ] ++
        Enum.map(include_dirs, &{:i, String.to_charlist(&1)}) ++
        extra_opts

    case :compile.file(String.to_charlist(rel_src), opts) do
      {:ok, _} -> :ok
      {:ok, _, _} -> :ok
      {:error, errors, _} -> Mix.raise("Compilation failed for #{rel_src}: #{inspect(errors)}")
      :error -> Mix.raise("Compilation failed for #{rel_src}")
    end
  end

  defp extract_exported_fas(rel_src, include_dirs) do
    case :epp.parse_file(String.to_charlist(rel_src), [
           {:includes, Enum.map(include_dirs, &String.to_charlist/1)}
         ]) do
      {:ok, forms} ->
        forms
        |> Enum.flat_map(fn
          {:attribute, _, :export, exports} when is_list(exports) -> exports
          _ -> []
        end)
        |> Enum.uniq()

      {:error, reason} ->
        Mix.raise("Failed to parse #{rel_src} for exports: #{inspect(reason)}")
    end
  end

  defp write_app_file(path, app_atom, version, modules) do
    term =
      {:application, app_atom,
       [
         {:description, ~c"AtomVM library"},
         {:vsn, String.to_charlist(version)},
         {:registered, []},
         {:applications, [:kernel, :stdlib]},
         {:env, []},
         {:modules, modules},
         {:maintainers, []},
         {:licenses, [~c"Apache-2.0", ~c"LGPL-2.1-or-later"]},
         {:links, [{~c"GitHub", ~c"https://github.com/atomvm/AtomVM/"}]}
       ]}

    File.write!(path, :io_lib.format(~c"~p.~n", [term]))
  end

  defp convert_chunks_to_markdown(chunks_dir, stage_ebin, app_atom) do
    for chunk_path <- Path.wildcard(Path.join(chunks_dir, "*.chunk")) do
      mod_atom = chunk_path |> Path.basename(".chunk") |> String.to_atom()
      bin = File.read!(chunk_path)

      case :erlang.binary_to_term(bin) do
        {:docs_v1, anno, lang, "application/erlang+html", mod_doc, meta, docs} ->
          callback_only = collect_callback_only_set(stage_ebin, mod_atom, docs)
          new_mod_doc = convert_chunk_doc(app_atom, mod_atom, mod_doc, callback_only)

          new_docs =
            Enum.map(docs, fn {kma, d_anno, sig, entry_doc, d_meta} ->
              {kma, d_anno, sig, convert_chunk_doc(app_atom, mod_atom, entry_doc, callback_only), d_meta}
            end)

          new_chunk = {:docs_v1, anno, lang, "text/markdown", new_mod_doc, meta, new_docs}
          File.write!(chunk_path, :erlang.term_to_binary(new_chunk, [:compressed]))

        _ ->
          :ok
      end
    end
  end

  defp collect_callback_only_set(stage_ebin, mod_atom, docs) do
    {doc_fns, doc_cbs} =
      Enum.reduce(docs, {MapSet.new(), MapSet.new()}, fn
        {{:function, name, arity}, _, _, _, _}, {fns, cbs} ->
          {MapSet.put(fns, "#{name}/#{arity}"), cbs}

        {{:callback, name, arity}, _, _, _, _}, {fns, cbs} ->
          {fns, MapSet.put(cbs, "#{name}/#{arity}")}

        _, acc ->
          acc
      end)

    beam_path = Path.join(stage_ebin, "#{mod_atom}.beam") |> String.to_charlist()

    {beam_fns, beam_cbs} =
      case :beam_lib.chunks(beam_path, [:abstract_code]) do
        {:ok, {_, [{:abstract_code, {:raw_abstract_v1, forms}}]}} ->
          Enum.reduce(forms, {MapSet.new(), MapSet.new()}, fn
            {:attribute, _, :export, exports}, {fns, cbs} when is_list(exports) ->
              updated =
                Enum.reduce(exports, fns, fn {n, a}, s -> MapSet.put(s, "#{n}/#{a}") end)

              {updated, cbs}

            {:attribute, _, :callback, {{n, a}, _}}, {fns, cbs} ->
              {fns, MapSet.put(cbs, "#{n}/#{a}")}

            _, acc ->
              acc
          end)

        _ ->
          {MapSet.new(), MapSet.new()}
      end

    MapSet.difference(MapSet.union(doc_cbs, beam_cbs), MapSet.union(doc_fns, beam_fns))
  end

  defp convert_chunk_doc(app_atom, mod_atom, doc_map, callback_only) when is_map(doc_map) do
    Map.new(doc_map, fn
      {lang_key, html} when is_list(html) ->
        md =
          :edoc_html_to_markdown.convert_html(
            app_atom,
            mod_atom,
            :shell_docs.normalize(html)
          )
          |> :unicode.characters_to_binary()
          |> String.trim()
          |> postprocess_erlang_markdown(callback_only)

        {lang_key, md}

      {lang_key, other} ->
        {lang_key, other}
    end)
  end

  defp convert_chunk_doc(_app_atom, _mod_atom, other, _callback_only), do: other

  defp postprocess_erlang_markdown(md, callback_only) do
    with_erlang_blocks =
      Regex.replace(~r/^```text\r?\n(.*?)^```/ms, md, fn _full, body ->
        "```erlang\n#{dedent_code_block(body)}\n```"
      end)

    if MapSet.size(callback_only) == 0 do
      with_erlang_blocks
    else
      with_erlang_blocks
      |> String.split("```")
      |> Enum.with_index()
      |> Enum.map(fn
        {segment, idx} when rem(idx, 2) == 0 ->
          Regex.replace(~r/(?<!`)`([a-z][a-zA-Z0-9_@]*\/\d+)`(?!`)/, segment, fn full, fa ->
            if MapSet.member?(callback_only, fa), do: "`c:#{fa}`", else: full
          end)

        {code_segment, _idx} ->
          code_segment
      end)
      |> Enum.join("```")
    end
  end

  defp dedent_code_block(body) do
    lines =
      body
      |> String.trim_trailing("\n")
      |> String.trim_trailing("\r")
      |> String.split(~r/\r?\n/)

    indents =
      for line <- lines, String.trim(line) != "" do
        case Regex.run(~r/^( +)/, line) do
          [_, spaces] -> String.length(spaces)
          _ -> 0
        end
      end

    min_indent = if indents == [], do: 0, else: Enum.min(indents)

    lines
    |> Enum.map(fn line ->
      if min_indent > 0 and String.length(line) >= min_indent do
        String.slice(line, min_indent..-1//1)
      else
        String.trim_leading(line)
      end
    end)
    |> Enum.join("\n")
  end

  ## Doxygen + DoxygenEx (C libAtomVM)

  defp ensure_doxygen_xml(repo_dir, stage_dir) do
    case System.get_env("DOXYGEN_XML_DIR") do
      dir when is_binary(dir) and dir != "" ->
        unless File.dir?(dir), do: Mix.raise("DOXYGEN_XML_DIR not found: #{dir}")
        IO.puts("Using existing Doxygen XML directory: #{dir}")
        dir

      _ ->
        doxygen = System.find_executable("doxygen") || Mix.raise("Could not find 'doxygen' in PATH")
        doxygen_out = Path.join(stage_dir, "doxygen")
        xml_dir = Path.join(doxygen_out, "xml")
        File.mkdir_p!(doxygen_out)

        doxyfile_in = Path.join(repo_dir, "doc/Doxyfile.in") |> File.read!()

        doxyfile_content =
          doxyfile_in
          |> String.replace("@CMAKE_SOURCE_DIR@", repo_dir)
          |> String.replace("@CMAKE_CURRENT_SOURCE_DIR@", Path.join(repo_dir, "doc"))
          |> Kernel.<>(
            """

            OUTPUT_DIRECTORY = #{doxygen_out}
            FILE_PATTERNS = *.c *.h
            JAVADOC_AUTOBRIEF = YES
            NUM_PROC_THREADS = 1
            HAVE_DOT = NO
            DOT_NUM_THREADS = 1
            GENERATE_XML = YES
            XML_OUTPUT = xml
            XML_PROGRAMLISTING = NO
            GENERATE_HTML = NO
            GENERATE_LATEX = NO
            QUIET = YES
            WARNINGS = NO
            """
          )

        doxyfile_path = Path.join(stage_dir, "Doxyfile")
        File.write!(doxyfile_path, doxyfile_content)

        IO.puts("Running doxygen on src/libAtomVM...")
        {out, status} = System.cmd(doxygen, [doxyfile_path], stderr_to_stdout: true)
        if status != 0, do: Mix.raise("doxygen failed (#{status}):\n#{out}")
        xml_dir
    end
  end

  defp build_c_nodes(repo_dir, stage_dir, xml_dir, source_ref) do
    Application.put_env(:doxygen_ex, :exdoc,
      source_url: "https://github.com/atomvm/AtomVM",
      source_ref: source_ref,
      source_root: repo_dir
    )

    xml_h = Path.join(stage_dir, "xml_h")
    xml_c = Path.join(stage_dir, "xml_c")
    prepare_split_xml_dirs(xml_dir, xml_h, xml_c)

    IO.puts("Parsing libAtomVM Doxygen XML (.h + .c) via DoxygenEx...")
    h_modules = DoxygenEx.Parser.parse_xml_directory(xml_h) |> Map.new()
    c_modules = DoxygenEx.Parser.parse_xml_directory(xml_c) |> Map.new()

    {parsed_modules, internal_sets} = merge_h_and_c_modules(h_modules, c_modules)
    c_mod_set = MapSet.new(parsed_modules, fn {mod_name, _} -> mod_name end)
    c_symbol_to_target = build_c_symbol_to_target(parsed_modules, h_modules)
    c_type_to_target = build_c_symbol_to_target(parsed_modules, h_modules, &(&1 in [:type, :enum]))

    c_valid_targets =
      for {mod_name, items} <- parsed_modules, item <- items, into: MapSet.new() do
        "#{mod_name}##{item_doc_id(item)}"
      end

    cleaned_parsed_modules =
      Enum.map(parsed_modules, fn {mod_name, items} ->
        cleaned_items =
          Enum.map(items, fn item ->
            cond do
              item.type == :type and String.starts_with?(to_string(item.signature), "%") ->
                %{item | signature: "struct #{item.name}"}

              item.type == :enum ->
                %{item | signature: "enum #{item.name}"}

              true ->
                item
            end
          end)

        {mod_name, cleaned_items}
      end)

    raw_doc_map =
      for {mod_name, items} <- cleaned_parsed_modules, item <- items, into: %{} do
        {{mod_name, item_doc_id(item)}, to_string(item.doc || "")}
      end

    c_config =
      ExDoc.Config.build(
        source_url: "https://github.com/atomvm/AtomVM",
        source_ref: source_ref
      )

    markdown_opts = [markdown_processor: {ExDoc.Markdown.Earmark, []}]
    c_nodes = DoxygenEx.ParseStructs.build_module_node(cleaned_parsed_modules, c_config)

    nodes =
      c_nodes
      |> Enum.map(fn node ->
        orig_id = node.id
        orig_title = node.title
        mod_md = "C runtime module `#{orig_title}` from `src/libAtomVM`."

        cleaned_groups =
          Enum.map(node.docs_groups, fn group ->
            updated_docs =
              Enum.map(group.docs, fn doc_node ->
                raw_md = Map.get(raw_doc_map, {orig_id, doc_node.id}, "")
                cleaned_md = clean_c_doc_md(raw_md, c_symbol_to_target, c_mod_set, c_valid_targets)

                if cleaned_md == "" do
                  %{doc_node | doc: nil, source_doc: nil}
                else
                  doc_ast = ExDoc.Markdown.to_ast(cleaned_md, markdown_opts)
                  %{doc_node | doc: doc_ast, source_doc: %{"en" => cleaned_md}}
                end
              end)

            %{group | docs: updated_docs}
          end)

        updated_groups = split_internal_c_items(cleaned_groups, orig_id, internal_sets)

        module_source_url =
          updated_groups
          |> Enum.flat_map(& &1.docs)
          |> Enum.find_value(& &1.source_url)
          |> case do
            nil -> nil
            url -> url |> String.replace(~r/#L\d+$/, "")
          end

        %{
          node
          | id: "libatomvm-" <> orig_id,
            title: orig_title <> " (C)",
            nested_context: c_nested_context(orig_id),
            nested_title: orig_title,
            module: "libatomvm-" <> orig_id,
            group: @group_c,
            language: AtomVM.UnifiedDocs.LanguageC,
            source_format: "text/markdown",
            source_doc: %{"en" => mod_md},
            source_url: module_source_url,
            docs_groups: updated_groups
        }
      end)
      |> Enum.reject(fn node -> Enum.all?(node.docs_groups, &(&1.docs == [])) end)

    {nodes, c_symbol_to_target, c_type_to_target}
  end

  defp prepare_split_xml_dirs(xml_dir, xml_h, xml_c) do
    File.mkdir_p!(xml_h)
    File.mkdir_p!(xml_c)

    for entry <- File.ls!(xml_dir), String.ends_with?(entry, ".xml") do
      src = Path.join(xml_dir, entry)

      cond do
        String.ends_with?(entry, "_8h.xml") ->
          File.ln_s!(src, Path.join(xml_h, entry))

        String.ends_with?(entry, "_8c.xml") ->
          File.ln_s!(src, Path.join(xml_c, entry))

        true ->
          File.ln_s!(src, Path.join(xml_h, entry))
          File.ln_s!(src, Path.join(xml_c, entry))
      end
    end
  end

  defp merge_h_and_c_modules(h_modules, c_modules) do
    all_mod_names =
      (Map.keys(h_modules) ++ Map.keys(c_modules))
      |> Enum.uniq()
      |> Enum.sort()

    empty_sets = %{
      function: MapSet.new(),
      type: MapSet.new(),
      enum: MapSet.new(),
      macro: MapSet.new()
    }

    Enum.reduce(all_mod_names, {[], empty_sets}, fn mod_name, {acc_mods, acc_sets} ->
      h_items = Map.get(h_modules, mod_name, [])
      c_items = Map.get(c_modules, mod_name, [])

      h_by_key = Map.new(h_items, &{item_merge_key(&1), &1})
      c_by_key = Map.new(c_items, &{item_merge_key(&1), &1})

      merged_h =
        Enum.map(h_items, fn h_item ->
          key = item_merge_key(h_item)

          case Map.get(c_by_key, key) do
            nil -> h_item
            c_item -> prefer_header_doc(h_item, c_item)
          end
        end)

      c_only =
        Enum.reject(c_items, fn c_item ->
          Map.has_key?(h_by_key, item_merge_key(c_item))
        end)

      new_sets =
        Enum.reduce(c_only, acc_sets, fn item, sets ->
          case Map.fetch(sets, item.type) do
            {:ok, set} -> Map.put(sets, item.type, MapSet.put(set, {mod_name, item_doc_id(item)}))
            :error -> sets
          end
        end)

      merged_items = merged_h ++ c_only
      {[{mod_name, merged_items} | acc_mods], new_sets}
    end)
    |> then(fn {mods, internal_sets} -> {Enum.reverse(mods), internal_sets} end)
  end

  defp prefer_header_doc(h_item, c_item) do
    h_cleaned = h_item.doc |> to_string() |> strip_no_description_md()
    c_cleaned = c_item.doc |> to_string() |> strip_no_description_md()

    if h_cleaned == "" and c_cleaned != "" do
      c_item
    else
      h_item
    end
  end

  defp item_merge_key(item) do
    arity =
      case item.type do
        t when t in [:function, :macro] -> DoxygenEx.ParseStructs.count_params(item.signature)
        _ -> 0
      end

    {item.type, item.name, arity}
  end

  defp item_doc_id(item) do
    case item.type do
      t when t in [:function, :macro] ->
        arity = DoxygenEx.ParseStructs.count_params(item.signature)
        "#{item.name}/#{arity}"

      _ ->
        to_string(item.name)
    end
  end

  @internal_group_mappings %{
    "Functions" => {:function, "Internal Functions"},
    "Types" => {:type, "Internal Types"},
    "Enums" => {:enum, "Internal Enums"},
    "Macros" => {:macro, "Internal Macros"}
  }

  defp split_internal_c_items(groups, mod_name, internal_sets) do
    {public_groups, internal_buckets} =
      Enum.reduce(groups, {[], %{}}, fn group, {acc_groups, acc_buckets} ->
        case Map.fetch(@internal_group_mappings, to_string(group.title)) do
          {:ok, {type_key, internal_title}} ->
            internal_set = Map.fetch!(internal_sets, type_key)

            {internal, public} =
              Enum.split_with(group.docs, &MapSet.member?(internal_set, {mod_name, &1.id}))

            new_groups =
              if public == [], do: acc_groups, else: [%{group | docs: public} | acc_groups]

            new_buckets =
              if internal == [] do
                acc_buckets
              else
                Map.update(acc_buckets, internal_title, internal, &(&1 ++ internal))
              end

            {new_groups, new_buckets}

          :error ->
            {[group | acc_groups], acc_buckets}
        end
      end)

    internal_groups =
      for {_pub, {_type_key, internal_title}} <- @internal_group_mappings,
          docs = Map.get(internal_buckets, internal_title, []),
          docs != [] do
        %ExDoc.DocGroupNode{title: internal_title, docs: docs}
      end

    (Enum.reverse(public_groups) ++ internal_groups)
    |> Enum.sort_by(fn g ->
      case to_string(g.title) do
        "Functions" -> 0
        "Types" -> 1
        "Enums" -> 2
        "Macros" -> 3
        "Internal Functions" -> 4
        "Internal Types" -> 5
        "Internal Enums" -> 6
        "Internal Macros" -> 7
        _ -> 8
      end
    end)
  end

  defp build_c_symbol_to_target(parsed_modules, h_modules, type_filter \\ fn _ -> true end) do
    h_keys =
      for {mod_name, items} <- h_modules, item <- items, into: MapSet.new() do
        {mod_name, to_string(item.name)}
      end

    parsed_modules
    |> Enum.flat_map(fn {mod_name, items} ->
      items
      |> Enum.filter(&type_filter.(&1.type))
      |> Enum.map(fn item ->
        name_str = to_string(item.name)
        is_struct_def? = String.starts_with?(to_string(item.signature), "%")
        in_h? = MapSet.member?(h_keys, {mod_name, name_str})

        priority =
          cond do
            is_struct_def? and in_h? -> 0
            in_h? -> 1
            is_struct_def? -> 2
            true -> 3
          end

        target = "libatomvm-#{mod_name}.html##{item_doc_id(item)}"
        {name_str, priority, target}
      end)
    end)
    |> Enum.sort_by(fn {name_str, priority, target} -> {name_str, priority, target} end)
    |> Enum.reduce(%{}, fn {name_str, _priority, target}, acc ->
      Map.put_new(acc, name_str, target)
    end)
  end

  defp clean_c_doc_md(raw_md, c_symbol_to_target, c_mod_set, c_valid_targets) do
    raw_md
    |> strip_no_description_md()
    |> rewrite_c_doc_links(c_symbol_to_target, c_mod_set, c_valid_targets)
    |> String.replace(~r/(?:\A|\n)\*\*Parameters:\*\*\n/, "\n\n#### Parameters\n\n")
    |> String.replace(~r/(?:\A|\n)\*\*Returns:\*\*[ \t]*/, "\n\n#### Returns\n\n")
    |> String.replace(~r/(?:\A|\n)\*\*Pre:\*\*\n/, "\n\n#### Preconditions\n\n")
    |> String.replace(~r/(?:\A|\n)\*\*Post:\*\*\n/, "\n\n#### Postconditions\n\n")
    |> String.trim()
  end

  defp rewrite_c_doc_links(md, c_symbol_to_target, c_mod_set, c_valid_targets) do
    Regex.replace(~r/\[([^\]]+)\]\(([a-zA-Z0-9_]+)\.html#([^)]+)\)/, md, fn full,
                                                                           label,
                                                                           target_mod,
                                                                           anchor ->
      cond do
        target = Map.get(c_symbol_to_target, anchor) ->
          "[#{label}](#{target})"

        MapSet.member?(c_valid_targets, "#{target_mod}##{anchor}") ->
          "[#{label}](libatomvm-#{target_mod}.html##{anchor})"

        MapSet.member?(c_mod_set, target_mod) ->
          "`#{label}`"

        true ->
          full
      end
    end)
  end

  defp strip_no_description_md(md) when is_binary(md) do
    md
    |> String.replace(~r/\ANo description available(?:\r?\n){0,2}/, "")
    |> String.trim()
  end

  defp apply_c_signature_highlighting(output_dir, c_type_to_target) do
    output_dir
    |> Path.join("libatomvm-*.html")
    |> Path.wildcard()
    |> Enum.each(fn html_file ->
      content = File.read!(html_file)

      highlighted =
        Regex.replace(
          ~r/<h1 class="signature" translate="no">([^<]+)<\/h1>/,
          content,
          fn full, sig ->
            unescaped = html_unescape(sig) |> String.trim()

            highlightable? =
              not String.contains?(unescaped, ["{", "}", "::", "\n"]) and
                ((String.contains?(unescaped, "(") and String.contains?(unescaped, ")")) or
                   String.starts_with?(unescaped, ["struct ", "enum ", "#define "]))

            if highlightable? do
              hl = Makeup.highlight_inner_html(unescaped, lexer: Makeup.Lexers.CLexer)

              linked_hl =
                if String.contains?(unescaped, "(") and String.contains?(unescaped, ")") and
                     not String.starts_with?(unescaped, "#define ") do
                  Regex.replace(
                    ~r/<span class="(n|no|nc)">([A-Za-z_][A-Za-z0-9_]*)<\/span>(?=<span class="w">)/,
                    hl,
                    fn span, cls, name ->
                      case Map.get(c_type_to_target, name) do
                        nil ->
                          span

                        target ->
                          ~s(<a class="avm-type-link" href="#{target}"><span class="#{cls}">#{name}</span></a>)
                      end
                    end
                  )
                else
                  hl
                end

              ~s(<h1 class="signature" translate="no"><code class="makeup c" translate="no">#{linked_hl}</code></h1>)
            else
              full
            end
          end
        )

      if highlighted != content, do: File.write!(html_file, highlighted)
    end)
  end

  defp html_unescape(value) do
    value
    |> String.replace("&amp;", "&")
    |> String.replace("&lt;", "<")
    |> String.replace("&gt;", ">")
    |> String.replace("&quot;", "\"")
    |> String.replace("&#39;", "'")
  end

  ## Guides (Extras) & Static Assets

  defp prepare_static_assets(repo_dir, stage_dir, flags) do
    staged_static = Path.join(stage_dir, "_static")
    File.cp_r!(Path.join(repo_dir, "doc/src/_static"), staged_static)

    dot_files = Path.wildcard(Path.join(repo_dir, "doc/graphviz/*.dot"))

    if dot_files != [] do
      case System.find_executable("dot") do
        nil ->
          msg = "Could not find 'dot' (Graphviz) in PATH to render doc/graphviz/*.dot diagrams"
          if flags.fail_on_no_dot, do: Mix.raise(msg), else: IO.puts(:stderr, "Warning: #{msg}")

        dot ->
          for dot_file <- dot_files do
            svg_name = Path.basename(dot_file, ".dot") <> ".svg"
            svg_path = Path.join(staged_static, svg_name)
            {out, status} = System.cmd(dot, ["-Tsvg", dot_file, "-o", svg_path], stderr_to_stdout: true)
            if status != 0, do: Mix.raise("dot failed on #{dot_file}: #{out}")
          end
      end
    end

    staged_static
  end

  defp build_erl_anchor_map(erlang_nodes, erl_prefixes) do
    Enum.reduce(erlang_nodes, %{}, fn node, acc ->
      mod_name = strip_prefixes(node.id, erl_prefixes)

      anchors =
        Enum.flat_map(node.docs_groups, & &1.docs)
        |> Enum.map(& &1.id)

      type_ids =
        ((node.typespecs || []) |> Enum.map(& &1.id)) ++
          Enum.filter(anchors, &String.starts_with?(&1, "t:"))

      acc1 =
        Enum.reduce(anchors, acc, fn doc_id, m ->
          no_slash = String.replace(doc_id, "/", "")
          slash_to_hyphen = String.replace(doc_id, "/", "-")
          hyphen = String.replace(no_slash, "_", "-")

          m
          |> Map.put_new({mod_name, no_slash}, doc_id)
          |> Map.put_new({mod_name, slash_to_hyphen}, doc_id)
          |> Map.put_new({mod_name, hyphen}, doc_id)
        end)

      Enum.reduce(Enum.uniq(type_ids), acc1, fn type_id, m ->
        no_t = String.replace(type_id, ~r/^t:/, "")
        bare = String.replace(no_t, ~r/\/\d+$/, "")
        bare_hyphen = String.replace(bare, "_", "-")

        m
        |> Map.put_new({mod_name, no_t}, type_id)
        |> Map.put_new({mod_name, bare}, type_id)
        |> Map.put_new({mod_name, bare_hyphen}, type_id)
      end)
    end)
  end

  defp staged_guide_rel(rel_path) do
    String.replace_suffix(rel_path, ".md.in", ".md")
  end

  defp stage_guides(repo_dir, stage_dir, c_symbol_to_target, erl_anchor_map, version, flags) do
    guides_root = Path.join(stage_dir, "guides")

    staged_extras =
      Enum.map(extras(repo_dir, flags), fn
        {rel_path, opts} ->
          staged_path = Path.join(guides_root, staged_guide_rel(rel_path))
          stage_single_guide(repo_dir, rel_path, staged_path, c_symbol_to_target, erl_anchor_map, version)
          {staged_path, opts}

        rel_path ->
          staged_path = Path.join(guides_root, staged_guide_rel(rel_path))
          stage_single_guide(repo_dir, rel_path, staged_path, c_symbol_to_target, erl_anchor_map, version)
          staged_path
      end)

    staged_groups =
      Enum.map(groups_for_extras(repo_dir), fn {group_title, paths} ->
        {group_title, Enum.map(paths, &Path.join(guides_root, staged_guide_rel(&1)))}
      end)

    {staged_extras, staged_groups}
  end

  defp stage_single_guide(repo_dir, rel_path, staged_path, c_symbol_to_target, erl_anchor_map, version) do
    File.mkdir_p!(Path.dirname(staged_path))

    repo_dir
    |> Path.join(rel_path)
    |> File.read!()
    |> transform_guide_markdown(rel_path, c_symbol_to_target, erl_anchor_map, version)
    |> then(&File.write!(staged_path, &1))
  end

  defp transform_guide_markdown(content, rel_path, c_symbol_to_target, erl_anchor_map, version) do
    content
    |> substitute_guide_vars(rel_path, version)
    |> maybe_add_welcome_banner(rel_path)
    |> rewrite_breathe_directives(c_symbol_to_target)
    |> convert_myst_fences()
    |> rewrite_guide_links(rel_path, erl_anchor_map)
  end

  @doc false
  def substitute_guide_vars(content, rel_path, version) do
    if String.ends_with?(rel_path, ".in") do
      String.replace(content, "@ATOMVM_VERSION@", version)
    else
      content
    end
  end

  defp maybe_add_welcome_banner(content, "doc/src/welcome-to-atomvm.md") do
    banner = """
    ![AtomVM](_static/AtomVM-logo.png)

    > #### v0.x Notice {: .warning}
    >
    > AtomVM is currently in [v0.x stage](https://semver.org/#spec-item-4). Software may contain bugs and should not be used for mission-critical applications. Application Programming Interfaces may change without warning.
    """

    Regex.replace(~r/^# Welcome to AtomVM!\r?\n/m, content, "# Welcome to AtomVM!\n\n#{banner}\n", global: false)
  end

  defp maybe_add_welcome_banner(content, _rel_path), do: content

  @myst_admonitions %{
    "note" => {"Note", "info"},
    "notice" => {"Note", "info"},
    "tip" => {"Tip", "tip"},
    "hint" => {"Hint", "tip"},
    "seealso" => {"See also", "neutral"},
    "important" => {"Important", "warning"},
    "attention" => {"Attention", "warning"},
    "caution" => {"Caution", "warning"},
    "warning" => {"Warning", "warning"},
    "danger" => {"Danger", "error"}
  }

  @doc false
  def convert_myst_fences(content) do
    lines = String.split(content, ~r/\r?\n/, trim: false)
    do_convert_myst_fences(lines, []) |> Enum.join("\n")
  end

  defp do_convert_myst_fences([], acc), do: Enum.reverse(acc)

  defp do_convert_myst_fences([line | rest], acc) do
    case Regex.run(~r/^([ \t>]*)(`{3,})\{([a-zA-Z0-9_-]+)\}[ \t]*(.*)$/, line) do
      [_, indent, ticks, directive, trailing] ->
        {inner_lines, remaining} = collect_until_closing_fence(rest, indent, ticks, [])
        {rendered, after_lines} = render_myst_directive(directive, trailing, indent, inner_lines)
        new_acc = Enum.reverse(rendered) ++ acc
        do_convert_myst_fences(after_lines ++ remaining, new_acc)

      nil ->
        do_convert_myst_fences(rest, [line | acc])
    end
  end

  defp collect_until_closing_fence([], _indent, _ticks, acc), do: {Enum.reverse(acc), []}

  defp collect_until_closing_fence([line | rest], indent, ticks, acc) do
    trimmed_indent = String.trim_trailing(indent)

    if String.match?(line, ~r/^#{Regex.escape(trimmed_indent)}[ \t]*#{ticks}[ \t]*$/) do
      {Enum.reverse(acc), rest}
    else
      collect_until_closing_fence(rest, indent, ticks, [line | acc])
    end
  end

  defp render_myst_directive(directive, trailing, indent, inner_lines) do
    unindented =
      if indent == "" do
        inner_lines
      else
        Enum.map(inner_lines, &strip_exact_indent(&1, indent))
      end

    transformed_inner =
      unindented
      |> Enum.join("\n")
      |> convert_myst_fences()
      |> String.trim_trailing()

    inner_out_lines = String.split(transformed_inner, "\n", trim: false)
    arg = String.trim(trailing)

    case String.downcase(directive) do
      "only" ->
        if String.contains?(arg, "latex") and not String.contains?(arg, "html") do
          {[], []}
        else
          {Enum.map(inner_out_lines, &reindent(&1, indent)), []}
        end

      "csv" ->
        block =
          ["#{indent}```csv"] ++
            Enum.map(inner_out_lines, &reindent(&1, indent)) ++
            ["#{indent}```"]

        {block, []}

      name ->
        case Map.fetch(@myst_admonitions, name) do
          {:ok, {default_title, css_class}} ->
            title = if arg != "", do: arg, else: default_title

            quoted_lines =
              Enum.map(inner_out_lines, fn
                "" -> "#{indent}>"
                l -> "#{indent}> #{l}"
              end)

            block = ["", "#{indent}> #### #{title} {: .#{css_class}}", "#{indent}>"] ++ quoted_lines ++ [""]
            {block, []}

          :error ->
            block =
              ["#{indent}```#{name}"] ++
                Enum.map(inner_out_lines, &reindent(&1, indent)) ++
                ["#{indent}```"]

            {block, []}
        end
    end
  end

  defp strip_exact_indent(line, indent) do
    trimmed = String.trim_trailing(indent)

    cond do
      String.starts_with?(line, indent) ->
        binary_part(line, byte_size(indent), byte_size(line) - byte_size(indent))

      trimmed != "" and String.starts_with?(line, trimmed) ->
        binary_part(line, byte_size(trimmed), byte_size(line) - byte_size(trimmed))
        |> String.trim_leading(" ")

      true ->
        line
    end
  end

  defp reindent("", _indent), do: ""
  defp reindent(line, indent), do: indent <> line

  defp rewrite_breathe_directives(content, c_symbol_to_target) do
    Regex.replace(
      ~r/^>?\s*:{3,}\{doxygen(?:struct|function|enum|typedef|define)\}[ \t]+([A-Za-z0-9_]+)[ \t]*(?:\r?\n(?:>?\s*:[a-z-]+:.*\r?\n?|>?\s*\r?\n?)*>?\s*:{3,})?/m,
      content,
      fn _full, name ->
        case Map.get(c_symbol_to_target, name) do
          nil -> "See `#{name}` in the C API reference.\n"
          target -> "See [`#{name}`](#{target}) in the C API reference.\n"
        end
      end
    )
  end

  defp rewrite_guide_links(content, rel_path, erl_anchor_map) do
    content
    |> String.replace(~r/\]\((?:\.\/)?apidocs\/erlang\/estdlib\/README\.md\)/, "](api-reference.html)")
    |> String.replace(~r/\]\((?:\.\/)?api-reference-documentation\.rst\)/, "](api-reference.html)")
    |> String.replace(
      ~r/\]\((?:\.\/)?network-programming-guide\.md#staap-mode\)/,
      "](network-programming-guide.html#sta-ap-mode)"
    )
    |> String.replace("](#building-for-rp2)", "](#building-for-raspberry-pi-rp2)")
    |> String.replace(
      ~r/\]\((?:\.\/)?getting-started-guide\.md#flashing-a-binary-image-to-esp32\)/,
      "](getting-started-guide.html#deploying-the-esp32-atomvm-virtual-machine)"
    )
    |> String.replace("](#rtc-memory)", "](#restart-and-sleep)")
    |> String.replace(
      ~r/\]\((?:\.\/)?atomvm-tooling\.md#(?:esp32|raspberry-pico)\)/,
      "](atomvm-tooling.html#flashing-your-application-with-rebar3)"
    )
    |> String.replace(
      ~r/\]\((?:\.\/)?build-instructions\.md#enabling-tls-13-on-generic-unix\)/,
      "](build-instructions.html#building-for-generic-unix)"
    )
    |> String.replace(
      ~r/\]\((?:\.\/)?build-instructions\.md#enabling-tls-13-on-esp32\)/,
      "](build-instructions.html#building-for-esp32)"
    )
    |> then(fn s ->
      Regex.replace(
        ~r/\]\((?:\.\/)?apidocs\/erlang\/[a-zA-Z0-9_]+\/([a-zA-Z0-9_]+)(?:\.md)?(?:#([^)\s]+))?\)/,
        s,
        fn _full, mod_name, anchor ->
          if anchor == "" do
            "](#{mod_name}.html)"
          else
            resolved =
              cond do
                anchor == "function-index" -> "summary"
                exact = Map.get(erl_anchor_map, {mod_name, anchor}) -> exact
                mod_name == "network" and anchor == "scan-options" -> "start/1"
                mod_name == "erlang" and anchor == "spawn_option" -> "spawn_opt/2"
                true -> anchor
              end

            "](#{mod_name}.html##{resolved})"
          end
        end
      )
    end)
    |> String.replace(~r/\]\((?:\.\/)?apidocs\/libatomvm\/data_structures\.rst(#[^)\s]+)?\)/, "](api-reference.html\\1)")
    |> String.replace(~r/\]\((?:\.\/)?release-notes\.md(#[^)\s]+)?\)/, "](release-notes.html\\1)")
    |> then(fn s ->
      if rel_path == "README.Md" do
        String.replace(s, "](doc/README.md)", "](welcome-to-atomvm.html)")
      else
        s
      end
    end)
  end

  defp extras(repo_dir, flags) do
    candidates = [
      "doc/src/welcome-to-atomvm.md",
      {"doc/release-notes.md.in", [filename: "release-notes", title: "Release Notes"]},
      "doc/src/getting-started-guide.md",
      "doc/src/build-instructions.md",
      "doc/src/programmers-guide.md",
      "doc/src/network-programming-guide.md",
      "doc/src/atomvm-tooling.md",
      "doc/src/differences-with-beam.md",
      "doc/src/stubbed-functions.md",
      "doc/src/distributed-erlang.md",
      "doc/src/jit.md",
      "doc/src/memory-management.md",
      "doc/src/atomvm-internals.md",
      "doc/src/packbeam-format.md",
      {"README.Md", [filename: "readme", title: "README"]},
      "CHANGELOG.md",
      "UPDATING.md",
      "CONTRIBUTING.md",
      "C_CODING_STYLE.md",
      "CODE_OF_CONDUCT.md",
      "SECURITY.md"
    ]

    {existing, missing} =
      Enum.split_with(candidates, fn
        {path, _opts} -> File.regular?(Path.join(repo_dir, path))
        path -> File.regular?(Path.join(repo_dir, path))
      end)

    if missing != [] do
      missing_paths =
        Enum.map(missing, fn
          {path, _opts} -> path
          path -> path
        end)

      msg = "Missing expected guide file(s): #{Enum.join(missing_paths, ", ")}"
      if flags.fail_on_missing_guide, do: Mix.raise(msg), else: IO.puts(:stderr, "Warning: #{msg}")
    end

    existing
  end

  defp groups_for_extras(_repo_dir) do
    [
      "Getting Started": [
        "doc/src/welcome-to-atomvm.md",
        "doc/release-notes.md.in",
        "doc/src/getting-started-guide.md",
        "doc/src/build-instructions.md",
        "README.Md"
      ],
      "Programming Guides": [
        "doc/src/programmers-guide.md",
        "doc/src/network-programming-guide.md",
        "doc/src/atomvm-tooling.md",
        "doc/src/differences-with-beam.md",
        "doc/src/stubbed-functions.md"
      ],
      "Internals & Advanced": [
        "doc/src/distributed-erlang.md",
        "doc/src/jit.md",
        "doc/src/memory-management.md",
        "doc/src/atomvm-internals.md",
        "doc/src/packbeam-format.md"
      ],
      "Project Information": [
        "CHANGELOG.md",
        "UPDATING.md",
        "CONTRIBUTING.md",
        "C_CODING_STYLE.md",
        "CODE_OF_CONDUCT.md",
        "SECURITY.md"
      ]
    ]
  end

  ## Prefix stripping (files + EPUB zip)

  defp strip_prefixes_in_dir(dir, prefixes) do
    for entry <- File.ls!(dir) do
      full = Path.join(dir, entry)

      if File.dir?(full) do
        strip_prefixes_in_dir(full, prefixes)
      else
        maybe_strip_file_contents(full, prefixes)
        maybe_rename_file(dir, entry, prefixes)
      end
    end
  end

  defp is_text_file?(path) do
    ext = path |> Path.extname() |> String.downcase()
    base = Path.basename(path)
    is_build_file?(base) or ext in [".html", ".md", ".js", ".json", ".xml", ".css", ".txt", ".xhtml", ".opf", ".ncx"]
  end

  defp is_build_file?(base), do: base == ".build" or String.starts_with?(base, ".build.")

  defp maybe_strip_file_contents(path, prefixes) do
    ext = path |> Path.extname() |> String.downcase()
    base = Path.basename(path)

    cond do
      not is_build_file?(base) and ext == ".epub" ->
        strip_prefixes_in_epub(path, prefixes)

      is_text_file?(path) ->
        bin = File.read!(path)
        updated = strip_prefixes(bin, prefixes)
        if updated != bin, do: File.write!(path, updated)

      true ->
        :ok
    end
  end

  defp strip_prefixes_in_epub(path, prefixes) do
    raw_bin = File.read!(path)
    {:ok, entries} = :zip.unzip(raw_bin, [:memory])

    stripped_entries =
      Enum.map(entries, fn {name, bin} ->
        name_str = List.to_string(name)
        new_name_str = strip_prefixes(name_str, prefixes)

        new_bin =
          if is_text_file?(new_name_str) do
            strip_prefixes(bin, prefixes)
          else
            bin
          end

        {new_name_str, new_bin}
      end)

    oebps_files =
      stripped_entries
      |> Enum.map(fn {name_str, _} -> name_str end)
      |> Enum.filter(fn name_str ->
        String.starts_with?(name_str, "OEBPS/") and name_str != "OEBPS/content.opf"
      end)
      |> Enum.map(&String.replace_prefix(&1, "OEBPS/", ""))
      |> Enum.sort()

    xhtml_set =
      oebps_files
      |> Enum.filter(&String.ends_with?(&1, ".xhtml"))
      |> MapSet.new()

    updated =
      Enum.map(stripped_entries, fn {name_str, bin} ->
        final_bin =
          cond do
            name_str == "OEBPS/content.opf" ->
              ensure_epub_manifest_entries(bin, oebps_files)

            String.starts_with?(name_str, "OEBPS/") and String.ends_with?(name_str, ".xhtml") ->
              rewrite_epub_html_links(bin, xhtml_set)

            true ->
              bin
          end

        {String.to_charlist(name_str), final_bin}
      end)

    {mime, rest} = Enum.split_with(updated, fn {n, _} -> n == ~c"mimetype" end)
    {:ok, _} = :zip.create(String.to_charlist(path), mime ++ rest, [{:uncompress, [~c""]}])
    :ok
  end

  @doc false
  def ensure_epub_manifest_entries(opf, oebps_files) do
    existing_hrefs =
      ~r/<item\b[^>]*\bhref="([^"]+)"/
      |> Regex.scan(opf)
      |> MapSet.new(fn [_, href] -> href end)

    existing_ids =
      ~r/<item\b[^>]*\bid="([^"]+)"/
      |> Regex.scan(opf)
      |> MapSet.new(fn [_, id] -> id end)

    missing_files = Enum.reject(oebps_files, &MapSet.member?(existing_hrefs, &1))

    {items_reversed, _used_ids} =
      Enum.reduce(missing_files, {[], existing_ids}, fn rel, {acc, used_ids} ->
        {id, next_ids} = unique_manifest_id(rel, used_ids)
        media_type = epub_media_type(rel)
        escaped_href = escape_xml_attr(rel)
        item = ~s(    <item id="#{id}" href="#{escaped_href}" media-type="#{media_type}"/>)
        {[item | acc], next_ids}
      end)

    case Enum.reverse(items_reversed) do
      [] ->
        opf

      items ->
        insertion = Enum.join(items, "\n") <> "\n"
        String.replace(opf, "</manifest>", insertion <> "  </manifest>", global: false)
    end
  end

  defp unique_manifest_id(rel, used_ids) do
    base =
      "asset-" <>
        (rel
         |> String.replace(~r/[^A-Za-z0-9_-]+/, "-")
         |> String.trim("-"))

    find_unused_manifest_id(base, nil, used_ids)
  end

  defp find_unused_manifest_id(base, suffix, used_ids) do
    candidate = if suffix, do: "#{base}-#{suffix}", else: base

    if MapSet.member?(used_ids, candidate) do
      find_unused_manifest_id(base, (suffix || 1) + 1, used_ids)
    else
      {candidate, MapSet.put(used_ids, candidate)}
    end
  end

  defp epub_media_type(rel) do
    case rel |> Path.extname() |> String.downcase() do
      ".png" -> "image/png"
      ".jpg" -> "image/jpeg"
      ".jpeg" -> "image/jpeg"
      ".gif" -> "image/gif"
      ".svg" -> "image/svg+xml"
      ".webp" -> "image/webp"
      ".ico" -> "image/vnd.microsoft.icon"
      ".css" -> "text/css"
      ".js" -> "text/javascript"
      ".xhtml" -> "application/xhtml+xml"
      ".html" -> "application/xhtml+xml"
      ".txt" -> "text/plain"
      ".license" -> "text/plain"
      ".notice" -> "text/plain"
      ".woff" -> "font/woff"
      ".woff2" -> "font/woff2"
      ".ttf" -> "font/ttf"
      ".otf" -> "font/otf"
      _ -> "application/octet-stream"
    end
  end

  defp escape_xml_attr(str) do
    str
    |> String.replace("&", "&amp;")
    |> String.replace("\"", "&quot;")
    |> String.replace("<", "&lt;")
    |> String.replace(">", "&gt;")
  end

  @doc false
  def rewrite_epub_html_links(xhtml, xhtml_set) do
    Regex.replace(~r/href="([^":#]+)\.html(#[^"]*)?"/, xhtml, fn full, base, frag ->
      cond do
        String.starts_with?(base, "//") ->
          full

        MapSet.member?(xhtml_set, base <> ".xhtml") ->
          ~s(href="#{base}.xhtml#{frag}")

        base == "api-reference" and MapSet.member?(xhtml_set, "nav.xhtml") ->
          ~s(href="nav.xhtml#{frag}")

        true ->
          full
      end
    end)
  end

  defp maybe_rename_file(dir, entry, prefixes) do
    new_entry = strip_prefixes(entry, prefixes)

    if new_entry != entry do
      File.rename!(Path.join(dir, entry), Path.join(dir, new_entry))
    end
  end

  @doc false
  def strip_prefixes(str, prefixes) do
    str
    |> String.replace(~r/#{@ex_prefix}([A-Z][A-Za-z0-9_.]*)\.(html|md|xhtml)/, "elixir-\\1.\\2")
    |> then(fn s -> Enum.reduce(prefixes, s, &String.replace(&2, &1, "")) end)
  end

  ## Custom HTML sidebar navigation (GUIDES | ERLANG | ELIXIR | C + foldable groups)

  @doc false
  def sidebar_css do
    ~S"""
    <style>
      #sidebar .sidebar-list-nav button {
        padding: 4px 10px;
      }

      #sidebar .full-list li,
      #sidebar .full-list a {
        white-space: normal;
        overflow: visible;
        text-overflow: clip;
        overflow-wrap: anywhere;
      }

      #sidebar .full-list li {
        position: relative;
        height: auto;
        line-height: 1.35;
      }

      #sidebar .full-list > li > a {
        height: auto;
        line-height: 1.35;
        padding: 5px 0 5px 12px;
      }

      #sidebar .full-list > li > button {
        top: 1px;
        right: 10px;
        transform: none;
      }

      #sidebar .full-list ul li {
        height: auto;
        line-height: 1.35;
      }

      #sidebar .full-list ul a {
        height: auto;
        line-height: 1.35;
        padding-top: 3px;
        padding-bottom: 3px;
      }

      #sidebar .full-list ul li > button {
        top: 0;
        right: 10px;
        transform: none;
      }

      #sidebar .full-list ul ul li,
      #sidebar .full-list ul ul a {
        height: auto;
        line-height: 1.35;
      }

      #sidebar .full-list ul ul a {
        padding-top: 2px;
        padding-bottom: 2px;
      }

      #sidebar .full-list li.group,
      #sidebar .full-list li.nesting-context {
        line-height: 1.4;
        padding-top: 4px;
        padding-bottom: 4px;
      }

      #sidebar .full-list li.group.avm-foldable {
        cursor: pointer;
        user-select: none;
        display: flex;
        align-items: center;
        gap: 6px;
        padding-right: 12px;
      }

      #sidebar .full-list li.group.avm-foldable:hover {
        color: var(--sidebar-accent-main);
      }

      #sidebar .full-list li.group.avm-foldable:focus-visible {
        outline: 1px solid var(--sidebar-accent-main);
        outline-offset: -2px;
      }

      #sidebar .full-list li.group.avm-foldable::before {
        content: "\25BE";
        display: inline-block;
        font-size: 0.9em;
        line-height: 1;
        transition: transform 0.15s ease;
      }

      #sidebar .full-list li.group.avm-foldable[data-avm-collapsed="true"]::before {
        transform: rotate(-90deg);
      }

      #sidebar .full-list li.group.avm-foldable .avm-group-count {
        margin-left: auto;
        font-weight: normal;
        font-size: 0.9em;
        opacity: 0.65;
      }

      #sidebar .full-list li.avm-hidden {
        display: none !important;
      }

      h1.signature code.makeup a.avm-type-link {
        color: inherit;
        text-decoration: underline;
        text-decoration-style: dotted;
        text-underline-offset: 2px;
      }

      h1.signature code.makeup a.avm-type-link:hover {
        text-decoration-style: solid;
      }
    </style>
    """
  end

  defp sidebar_js do
    ~S"""
    <script>
      (() => {
        if (window.__avmSidebarInit) return;
        window.__avmSidebarInit = true;

        const STORAGE_KEY = "atomvm_docs_collapsed_groups";

        function loadCollapsed() {
          try {
            const raw = localStorage.getItem(STORAGE_KEY);
            return raw ? new Set(JSON.parse(raw)) : new Set();
          } catch (_err) {
            return new Set();
          }
        }

        function saveCollapsed(set) {
          try {
            localStorage.setItem(STORAGE_KEY, JSON.stringify(Array.from(set)));
          } catch (_err) {
            // ignore storage quota/privacy restrictions
          }
        }

        function activateTab(sidebar, next) {
          if (!next) return;
          const nav = sidebar.querySelector("#sidebar-list-nav");
          if (!nav) return;
          const prev = nav.querySelector("[aria-selected]");
          if (prev === next) return;

          if (prev) {
            prev.removeAttribute("aria-selected");
            prev.setAttribute("tabindex", "-1");
            const prevPanel = document.getElementById(prev.getAttribute("aria-controls"));
            if (prevPanel) prevPanel.setAttribute("hidden", "hidden");
          }

          next.setAttribute("aria-selected", "true");
          next.setAttribute("tabindex", "0");
          const nextPanel = document.getElementById(next.getAttribute("aria-controls"));
          if (nextPanel) nextPanel.removeAttribute("hidden");
        }

        function createTabButton(id, label, panelId) {
          const btn = document.createElement("button");
          btn.id = id;
          btn.setAttribute("role", "tab");
          btn.setAttribute("tabindex", "-1");
          btn.setAttribute("aria-controls", panelId);
          btn.textContent = label;
          return btn;
        }

        function createTabPanel(panelId, tabId) {
          const list = document.createElement("ul");
          list.className = "full-list";
          list.addEventListener("click", (event) => {
            const target = event.target;
            if (target && target.tagName === "BUTTON") {
              target.setAttribute("aria-expanded", String(target.getAttribute("aria-expanded") === "false"));
            }
          });

          const panel = document.createElement("div");
          panel.id = panelId;
          panel.className = "sidebar-tabpanel";
          panel.setAttribute("role", "tabpanel");
          panel.setAttribute("aria-labelledby", tabId);
          panel.setAttribute("hidden", "");
          panel.appendChild(list);
          return { panel, list };
        }

        function setGroupCollapsed(groupEl, collapsed) {
          groupEl.dataset.avmCollapsed = collapsed ? "true" : "false";
          groupEl.setAttribute("aria-expanded", collapsed ? "false" : "true");
          let sibling = groupEl.nextElementSibling;
          while (sibling && !sibling.classList.contains("group")) {
            sibling.classList.toggle("avm-hidden", collapsed);
            sibling = sibling.nextElementSibling;
          }
        }

        function makeGroupsFoldable(panel, tabId, collapsedSet) {
          const list = panel.querySelector("ul.full-list");
          if (!list) return;
          const items = Array.from(list.children);

          items.forEach((li) => {
            if (!li.classList.contains("group")) return;

            const label = li.textContent.trim();
            const key = `${tabId}:${label}`;
            let count = 0;
            let sib = li.nextElementSibling;
            while (sib && !sib.classList.contains("group")) {
              if (!sib.classList.contains("nesting-context")) count += 1;
              sib = sib.nextElementSibling;
            }

            li.classList.add("avm-foldable");
            li.setAttribute("role", "button");
            li.setAttribute("tabindex", "0");
            li.dataset.avmGroupKey = key;

            const badge = document.createElement("span");
            badge.className = "avm-group-count";
            badge.textContent = String(count);
            li.appendChild(badge);

            setGroupCollapsed(li, collapsedSet.has(key));

            const toggle = () => {
              const nextCollapsed = li.dataset.avmCollapsed !== "true";
              setGroupCollapsed(li, nextCollapsed);
              const latest = loadCollapsed();
              if (nextCollapsed) {
                latest.add(key);
              } else {
                latest.delete(key);
              }
              saveCollapsed(latest);
            };

            li.addEventListener("click", toggle);
            li.addEventListener("keydown", (event) => {
              if (event.key === "Enter" || event.key === " ") {
                event.preventDefault();
                toggle();
              }
            });
          });
        }

        function routeGroupHeader(groupName) {
          switch (groupName) {
            case "exavmlib (Elixir)":
              return { tab: "elixir", header: null, dropHeader: true, promoteNested: true };
            case "exavmlib Exceptions":
              return { tab: "elixir", header: "Exceptions", dropHeader: false, promoteNested: false };
            case "libAtomVM (C)":
              return { tab: "c", header: null, dropHeader: true, promoteNested: true };
            default:
              if (groupName.endsWith(" (Erlang)")) {
                return {
                  tab: "erlang",
                  header: groupName.slice(0, -" (Erlang)".length),
                  dropHeader: false,
                  promoteNested: false
                };
              }
              return { tab: "erlang", header: groupName, dropHeader: false, promoteNested: false };
          }
        }

        function splitModulesIntoLanguageTabs(sidebar) {
          const modulesBtn = sidebar.querySelector("#modules-list-tab-button");
          const modulesPanel = sidebar.querySelector("#modules-tab-panel");
          const nav = sidebar.querySelector("#sidebar-list-nav");
          if (!modulesBtn || !modulesPanel || !nav) return false;

          const modulesList = modulesPanel.querySelector("ul.full-list");
          if (!modulesList) return false;

          const tabs = {
            erlang: {
              btn: createTabButton("erlang-list-tab-button", "Erlang", "erlang-tab-panel"),
              ...createTabPanel("erlang-tab-panel", "erlang-list-tab-button")
            },
            elixir: {
              btn: createTabButton("elixir-list-tab-button", "Elixir", "elixir-tab-panel"),
              ...createTabPanel("elixir-tab-panel", "elixir-list-tab-button")
            },
            c: {
              btn: createTabButton("c-list-tab-button", "C", "c-tab-panel"),
              ...createTabPanel("c-tab-panel", "c-list-tab-button")
            }
          };

          const wasModulesSelected = modulesBtn.hasAttribute("aria-selected");
          const modulesNavLi = modulesBtn.closest("li");
          const insertRef = modulesNavLi ? modulesNavLi.nextSibling : null;

          ["erlang", "elixir", "c"].forEach((key) => {
            const tabLi = document.createElement("li");
            tabLi.appendChild(tabs[key].btn);
            nav.insertBefore(tabLi, insertRef);
            sidebar.appendChild(tabs[key].panel);
          });

          if (modulesNavLi) modulesNavLi.remove();

          let route = null;
          Array.from(modulesList.children).forEach((li) => {
            if (li.classList.contains("group")) {
              route = routeGroupHeader(li.textContent.trim());
              if (!route.dropHeader) {
                li.textContent = route.header;
                tabs[route.tab].list.appendChild(li);
              }
              return;
            }

            if (!route) route = { tab: "erlang", promoteNested: false };

            if (route.promoteNested && li.classList.contains("nesting-context")) {
              li.className = "group";
              li.setAttribute("translate", "no");
              li.removeAttribute("aria-hidden");
            }

            tabs[route.tab].list.appendChild(li);
          });

          modulesPanel.remove();

          if (wasModulesSelected) {
            activateTab(sidebar, tabs.erlang.btn);
          }

          const bindTabEvents = (btn) => {
            btn.addEventListener("click", () => {
              activateTab(sidebar, btn);
              const targetPanel = document.getElementById(btn.getAttribute("aria-controls"));
              targetPanel?.querySelector("a[aria-selected]")?.scrollIntoView({ block: "nearest" });
            });
            btn.addEventListener("keydown", (event) => {
              if (event.key !== "ArrowRight" && event.key !== "ArrowLeft") return;
              const allTabs = Array.from(nav.querySelectorAll('[role="tab"]'));
              const idx = allTabs.indexOf(event.currentTarget);
              if (idx < 0 || allTabs.length === 0) return;
              const nextIdx = (idx + (event.key === "ArrowRight" ? 1 : -1) + allTabs.length) % allTabs.length;
              const nextTab = allTabs[nextIdx];
              activateTab(sidebar, nextTab);
              nextTab.focus();
            });
          };

          ["erlang", "elixir", "c"].forEach((key) => bindTabEvents(tabs[key].btn));
          return true;
        }

        function syncActiveTabAndGroup(sidebar) {
          const { pathname, hash } = window.location;
          const filePart = pathname.split("/").pop() || "index.html";
          const page = filePart.replace(/\.html$/, "") + ".html";

          const current =
            sidebar.querySelector(`li a[href="${page + hash}"]`) ||
            sidebar.querySelector(`li a[href="${page}"]`);

          if (!current) {
            const nav = sidebar.querySelector("#sidebar-list-nav");
            if (nav && !nav.querySelector("[aria-selected]")) {
              activateTab(sidebar, nav.querySelector('[role="tab"]'));
            }
            return;
          }

          sidebar.querySelectorAll(".full-list a[aria-selected]").forEach((el) => {
            el.removeAttribute("aria-selected");
          });
          sidebar.querySelectorAll(".full-list button[aria-expanded=true]").forEach((el) => {
            el.setAttribute("aria-expanded", "false");
          });

          let el = current.parentElement;
          while (el && el !== sidebar) {
            if (el.tagName === "LI") {
              const link = el.firstElementChild;
              if (link && link.tagName === "A") {
                link.setAttribute("aria-selected", link.getAttribute("href") === page ? "page" : "true");
              }
              const btn = link?.nextElementSibling;
              if (btn && btn.tagName === "BUTTON") {
                btn.setAttribute("aria-expanded", "true");
              }
            } else if (el.getAttribute("role") === "tabpanel") {
              const tabId = el.getAttribute("aria-labelledby");
              activateTab(sidebar, document.getElementById(tabId));
              break;
            }
            el = el.parentElement;
          }

          let groupEl = current.closest("li");
          while (groupEl && !groupEl.classList.contains("group")) {
            groupEl = groupEl.previousElementSibling;
          }
          if (groupEl && groupEl.dataset.avmCollapsed === "true") {
            setGroupCollapsed(groupEl, false);
          }

          requestAnimationFrame(() => {
            current.scrollIntoView({ block: "nearest" });
          });
        }

        function enhanceSidebar() {
          const sidebar = document.getElementById("sidebar");
          if (!sidebar) return;

          if (sidebar.dataset.avmEnhanced !== "1") {
            const hasPanels = sidebar.querySelector("#modules-tab-panel") || sidebar.querySelector("#extras-tab-panel");
            if (!hasPanels) return;

            splitModulesIntoLanguageTabs(sidebar);

            const collapsedSet = loadCollapsed();
            sidebar.querySelectorAll(".sidebar-tabpanel").forEach((panel) => {
              const tabId = panel.id.replace(/-tab-panel$/, "");
              makeGroupsFoldable(panel, tabId, collapsedSet);
            });

            sidebar.dataset.avmEnhanced = "1";
          }

          syncActiveTabAndGroup(sidebar);
        }

        const sidebar = document.getElementById("sidebar");
        if (sidebar) {
          const observer = new MutationObserver(() => enhanceSidebar());
          observer.observe(sidebar, { childList: true });
        }

        window.addEventListener("exdoc:loaded", () => {
          enhanceSidebar();
          setTimeout(enhanceSidebar, 0);
        });
        window.addEventListener("hashchange", () => {
          const sb = document.getElementById("sidebar");
          if (sb && sb.dataset.avmEnhanced === "1") syncActiveTabAndGroup(sb);
        });
        if (document.readyState === "loading") {
          document.addEventListener("DOMContentLoaded", enhanceSidebar);
        }
        enhanceSidebar();
      })();
    </script>
    """
  end
end

unless System.get_env("ATOMVM_UNIFIED_DOCS_NO_RUN") == "1" do
  AtomVM.UnifiedDocs.main(System.argv(), repo_dir)
end
