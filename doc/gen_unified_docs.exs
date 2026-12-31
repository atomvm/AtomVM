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
#   Use an empty directory for the first build. Rebuilds replace .atomvm-exdoc marked directories.
#
# Options:
#   --with-c               Include the C runtime, contributor guides and diagrams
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
default_doxygen_ex_ref = "7ee3efa86b8a8dbc2d535dea9ede150806bf0347"

env_path = System.get_env("DOXYGEN_EX_PATH")
env_repo = System.get_env("DOXYGEN_EX_REPO")
env_ref = System.get_env("DOXYGEN_EX_REF")

defmodule AtomVM.UnifiedDocs.Options do
  def parse_args(args, repo_dir) do
    {opts, positional, invalid} =
      OptionParser.parse(args,
        strict: [
          with_c: :boolean,
          fail_on_empty: :boolean,
          fail_on_no_dot: :boolean,
          fail_on_missing_guide: :boolean,
          strict: :boolean
        ]
      )

    if invalid != [] or length(positional) > 2 do
      Mix.raise(
        "Usage: elixir doc/gen_unified_docs.exs [VERSION] [OUTPUT_DIR] [--with-c] [--strict] [--fail-on-empty] [--fail-on-no-dot] [--fail-on-missing-guide]"
      )
    end

    strict? = Keyword.get(opts, :strict, false)

    flags = %{
      with_c: Keyword.get(opts, :with_c, false),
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
end

{version, output, flags} = AtomVM.UnifiedDocs.Options.parse_args(System.argv(), repo_dir)

dependency =
  cond do
    not flags.with_c ->
      {:ex_doc, "~> 0.40.5"}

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

Mix.install([dependency])

defmodule AtomVM.UnifiedDocs.LanguageC do
  @moduledoc false
  unless Code.ensure_loaded?(DoxygenEx.LanguageC), do: @compile({:no_warn_undefined, DoxygenEx.LanguageC})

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

defmodule AtomVM.UnifiedDocs.EdocLayout do
  @moduledoc false
  require Record

  Record.defrecordp(:xml_element, :xmlElement, Record.extract(:xmlElement, from_lib: "xmerl/include/xmerl.hrl"))
  Record.defrecordp(:xml_text, :xmlText, Record.extract(:xmlText, from_lib: "xmerl/include/xmerl.hrl"))

  def module(doc, opts), do: :edoc_layout_chunks.module(add_sections(preserve_tables(doc)), opts)
  def overview(doc, opts), do: :edoc_layout_chunks.overview(doc, opts)

  # EEP-48 has no table tags. Keep just the delimiters as text for
  # convert_html_tables/1, leaving inline code and links for EDoc to format.
  defp preserve_tables(xml_element(content: children) = el) do
    content =
      Enum.flat_map(children, fn
        xml_element(name: tag) = child when tag in [:table, :tr, :th, :td] ->
          xml_element(content: body) = preserve_tables(child)
          [xml_text(value: ~c"<#{tag}>") | body] ++ [xml_text(value: ~c"</#{tag}>")]

        xml_element() = child -> [preserve_tables(child)]
        child -> [child]
      end)

    xml_element(el, content: content)
  end

  # EDoc parses these tags, but its EEP-48 layout only emits the function description.
  defp add_sections(xml_element(name: :function, content: content) = fun) do
    params =
      for arg <- :xmerl_xpath.string(~c"./args/arg", fun),
          xml_element(content: name) <- :xmerl_xpath.string(~c"./argName", arg),
          desc = description(arg),
          desc != [] do
        prefix = [{:code, name}, ~c" - "]

        case desc do
          [xml_element(name: :p, content: first) | rest] -> {:li, [{:p, prefix ++ first} | rest]}
          _ -> {:li, prefix ++ desc}
        end
      end

    returns =
      for ret <- :xmerl_xpath.string(~c"./returns", fun), desc = description(ret), desc != [], do: desc

    throws =
      for type <- :xmerl_xpath.string(~c"./throws/type", fun) do
        # EDoc's type formatter returns HTML (including any type links).
        {code, []} =
          :xmerl_scan.string(~c"<code>" ++ List.flatten(:edoc_layout.type(type)) ++ ~c"</code>", quiet: true)

        {:p, [code]}
      end

    # Overloaded specs may repeat descriptions at different XML positions.
    param_list = if params == [], do: [], else: [{:ul, Enum.uniq_by(params, &:xmerl_lib.simplify_element/1)}]

    sections =
      section(~c"Parameters", param_list) ++
        section(~c"Returns", returns |> Enum.uniq_by(&simplify_xml/1) |> Enum.concat()) ++
        section(~c"Throws", throws)

    if sections == [] do
      fun
    else
      full = :xmerl_lib.normalize_element({:fullDescription, description(fun) ++ sections})

      desc =
        case List.keyfind(content, :description, 1) do
          nil ->
            :xmerl_lib.normalize_element({:description, [full]})

          xml_element(content: body) = desc ->
            xml_element(desc, content: List.keystore(body, :fullDescription, 1, full))
        end

      xml_element(fun, content: List.keystore(content, :description, 1, desc))
    end
  end

  defp add_sections(xml_element(content: content) = el) do
    xml_element(el, content: Enum.map(content, &add_sections/1))
  end

  defp add_sections(other), do: other

  defp description(el) do
    for xml_element(content: body) <- :xmerl_xpath.string(~c"./description/fullDescription", el),
        node <- body,
        do: node
  end

  defp simplify_xml(nodes), do: Enum.map(nodes, &:xmerl_lib.simplify_element/1)

  defp section(_title, []), do: []
  defp section(title, body), do: [{:h4, [title]} | body]
end

defmodule AtomVM.UnifiedDocs do
  @moduledoc false
  require Record
  unless Code.ensure_loaded?(DoxygenEx.Parser) do
    @compile {:no_warn_undefined, [DoxygenEx.Parser, DoxygenEx.ParseStructs]}
  end

  Record.defrecordp(:xml_element, :xmlElement, Record.extract(:xmlElement, from_lib: "xmerl/include/xmerl.hrl"))

  @erl_prefixes %{
    "estdlib" => "avm_estdlib__",
    "eavmlib" => "avm_eavmlib__",
    "avm_network" => "avm_network__",
    "avm_esp32" => "avm_esp32__",
    "avm_rp2" => "avm_rp2__",
    "avm_stm32" => "avm_stm32__",
    "avm_unix" => "avm_unix__",
    "avm_emscripten" => "avm_emscripten__",
    "alisp" => "avm_alisp__",
    "etest" => "avm_etest__",
    "exavmlib" => "avm_exavmlib__"
  }
  @ex_prefix "AvmEx__"

  @platform_shared_modules ~w(gpio i2c spi uart usb_cdc)
  @platform_id_prefixes %{
    "avm_esp32" => "esp32-",
    "avm_rp2" => "rp2-",
    "avm_stm32" => "stm32-",
    "avm_unix" => "unix-"
  }

  @group_estdlib "estdlib (Erlang)"
  @group_eavmlib "eavmlib (Erlang)"
  @group_avm_network "avm_network (Erlang)"
  @group_avm_esp32 "avm_esp32 (Erlang)"
  @group_avm_rp2 "avm_rp2 (Erlang)"
  @group_avm_stm32 "avm_stm32 (Erlang)"
  @group_avm_unix "avm_unix (Erlang)"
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
    {"avm_rp2", @group_avm_rp2, :all},
    {"avm_stm32", @group_avm_stm32, :all},
    {"avm_unix", @group_avm_unix, :all},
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
    @group_avm_stm32,
    @group_avm_unix,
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

  def main(version, out_dir_arg, flags, repo_dir) do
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

  defp make_stage_dir do
    base_tmp = System.tmp_dir!()
    unique = System.unique_integer([:positive])
    dir = Path.join(base_tmp, "atomvm_unified_docs_#{System.pid()}_#{unique}")
    File.mkdir_p!(dir)
    dir
  end

  @doc false
  def prepare_output(dir) do
    marker = Path.join(dir, ".atomvm-exdoc")

    case File.lstat(dir) do
      {:error, :enoent} -> :ok

      {:ok, %{type: :directory}} ->
        case {File.ls!(dir), File.lstat(marker)} do
          {[], _} -> :ok
          {_, {:ok, %{type: :regular}}} -> File.rm_rf!(dir)
          _ -> Mix.raise("Refusing to replace unmarked output directory: #{dir}")
        end

      _ -> Mix.raise("Expected an output directory, not a file or symlink: #{dir}")
    end

    File.mkdir_p!(dir)
    File.touch!(marker)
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

    xml_dir = flags.with_c && ensure_doxygen_xml(repo_dir, stage_dir)
    {c_nodes, c_symbol_to_target, c_type_to_target, diagrams} =
      if flags.with_c do
        build_c_nodes(repo_dir, stage_dir, xml_dir, source_ref)
      else
        {[], %{}, %{}, %{}}
      end

    if flags.with_c and flags.fail_on_empty and c_nodes == [] do
      Mix.raise("No documentable C (libAtomVM) modules produced")
    end

    staged_static = prepare_static_assets(repo_dir, stage_dir, flags)
    source_url_pattern_fn = build_source_url_pattern(repo_dir, stage_dir, source_ref)
    custom_assets = custom_html_assets(flags.with_c)

    base_opts = [
      source_url: "https://github.com/atomvm/AtomVM",
      source_ref: source_ref,
      source_url_pattern: source_url_pattern_fn,
      homepage_url: "https://atomvm.org",
      # These callback helpers are private. The JIT compiler is outside the
      # documented libraries and Protocol.__concat__/2 is an internal shim.
      skip_code_autolink_to: ~w(t:init_result/1 t:init_result/2 t:handle_continue_result/1
                               t:handle_call_result/1 t:handle_cast_result/1 t:handle_info/1
                               t:jit:stream/0 Protocol.__concat__/2),
      logo: Path.join(staged_static, "logo-mark.svg"),
      favicon: Path.join(staged_static, "logo-mark.svg"),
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
      before_closing_head_tag: %{html: custom_assets.head_html},
      before_closing_body_tag: %{html: custom_assets.body_html},
      output: out_dir,
      formatters: ["html", "markdown", "epub"]
    ]

    {erlang_nodes, erlang_filtered} =
      Enum.reduce(compiled_erlang, {[], []}, fn {lib_name, group_title, ebin, prefix}, {acc_n, acc_f} ->
        {nodes, filtered} =
          retrieve_lib_nodes(ebin, base_opts, :erlang, fn node ->
            clean_name = strip_prefixes(node.id, [prefix])
            node_id = platform_module_id(lib_name, clean_name) || node.id
            %{node | id: node_id, group: group_title}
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

    runtime_links = if flags.with_c, do: {c_symbol_to_target, diagrams}, else: {:source, source_ref}
    {staged_extras, staged_groups_for_extras} =
      stage_guides(repo_dir, stage_dir, runtime_links, erl_anchor_map, version, flags)

    if flags.fail_on_empty and staged_extras == [] do
      Mix.raise("No guide files staged for documentation")
    end

    common_opts =
      Keyword.merge(base_opts,
        extras: staged_extras,
        groups_for_extras: staged_groups_for_extras
      )

    modules = sort_unified_modules(erlang_nodes ++ exavmlib_nodes ++ c_nodes, all_prefixes)
    filtered_modules = erlang_filtered ++ exavmlib_filtered

    # Run extras relative to repo_dir so relative asset links match cleanly
    File.cd!(repo_dir, fn ->
      retriever_config = ExDoc.Config.build(common_opts)
      formatter_config = ExDoc.Formatter.Config.build("AtomVM", version, common_opts)
      extras = ExDoc.Extras.build(staged_extras, retriever_config)

      runtime_dir = flags.with_c && Path.join(stage_dir, "runtime")

      prepare_output(out_dir)

      for formatter <- [ExDoc.Formatter.HTML, ExDoc.Formatter.MARKDOWN, ExDoc.Formatter.EPUB] do
        IO.puts("Rendering #{inspect(formatter)}...")

        # Resolve cross-guide links against the whole site before splitting the indexes.
        {nodes, guides} =
          if formatter == ExDoc.Formatter.MARKDOWN do
            {modules, extras}
          else
            ExDoc.Formatter.autolink(formatter_config, modules, filtered_modules, extras, formatter.autolink_options())
          end

        {runtime_modules, app_modules} = Enum.split_with(nodes, &(&1.group == @group_c))
        {runtime_guides, app_guides} = Enum.split_with(guides, &(to_string(&1.group) == "C Runtime"))
        formatter.run(formatter_config, app_modules, app_guides)

        if flags.with_c do
          if formatter == ExDoc.Formatter.EPUB, do: render_epub_diagrams(diagrams, stage_dir, staged_static)
          project = if formatter == ExDoc.Formatter.HTML, do: "AtomVM", else: "AtomVM C Runtime"
          config = %{formatter_config | output: runtime_dir, main: "c-runtime", project: project}
          formatter.run(config, runtime_modules, runtime_guides)
        end
      end

      if flags.with_c do
        merge_runtime_docs(out_dir, runtime_dir)
        apply_c_signature_highlighting(out_dir, c_type_to_target)
        publish_diagrams(out_dir, diagrams, xml_dir)
      end

      IO.puts("Stripping temporary prefixes from #{out_dir}...")
      strip_prefixes_in_dir(out_dir, all_prefixes)

      write_custom_html_assets(out_dir, custom_assets)

      IO.puts("Enriching search index in #{out_dir}...")
      enrich_search_assets(out_dir, runtime_dir)
    end)

    IO.puts("Unified documentation generated in #{out_dir}")
  end

  # Keep existing URLs while letting ExDoc build independent indexes and books.
  defp merge_runtime_docs(out_dir, runtime_dir) do
    File.cp!(Path.join(runtime_dir, "AtomVM C Runtime.epub"), Path.join(out_dir, "AtomVM-C-Runtime.epub"))
    File.cp!(Path.join(runtime_dir, "llms.txt"), Path.join(out_dir, "c-runtime-llms.txt"))

    for path <- Path.wildcard(Path.join(runtime_dir, "*.{md,html}")),
        ext = Path.extname(path),
        id = Path.basename(path, ext),
        id not in ["index", "404", "search"] do
      target = if id == "api-reference", do: "c-api-reference", else: id
      content = File.read!(path)

      content =
        case {id, ext} do
          {"api-reference", _} ->
            content
            |> String.replace("api-reference.md", "c-api-reference.md")
            |> String.replace("API Reference", "C API Reference")

          {"c-runtime", ".html"} ->
            downloads = """
            <p><a href="AtomVM-C-Runtime.epub" download>Download EPUB</a> · <a href="c-runtime-llms.txt">llms.txt</a></p>
            """

            String.replace(content, "<p>", downloads <> "<p>", global: false)

          _ -> content
        end

      File.write!(Path.join(out_dir, target <> ext), content)
    end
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
    local_modules =
      Map.new(erl_files, fn file ->
        name = Path.basename(file, ".erl")
        {name, prefix <> name}
      end)

    staged =
      Enum.map(erl_files, fn erl_path ->
        mod_name = Path.basename(erl_path, ".erl")
        staged_name = prefix <> mod_name
        dst_path = Path.join(stage_src, staged_name <> ".erl")
        {defines_beh?, uses_beh?} =
          rewrite_erl_module(erl_path, dst_path, mod_name, staged_name, behaviours_map, local_modules)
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
        {:layout, AtomVM.UnifiedDocs.EdocLayout},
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
          {:layout, AtomVM.UnifiedDocs.EdocLayout},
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

    # AtomVM's List implementation has slice/4, unlike the host Elixir one.
    staged = String.replace(bin2, "&Enumerable.List.slice(", "&#{@ex_prefix}Enumerable.List.slice(")
    File.write!(dst_path, staged)
  end

  @doc false
  def rewrite_erl_module(src_path, dst_path, mod_name, staged_name, known_behaviours \\ %{}, local_modules \\ %{}) do
    bin = File.read!(src_path)
    pattern = ~r/^(-module\()#{Regex.escape(mod_name)}(\)\.)/m
    updated = Regex.replace(pattern, bin, "\\1#{staged_name}\\2")

    if updated == bin do
      Mix.raise("Could not rewrite -module(#{mod_name}). in #{src_path}")
    end

    # Resolve AtomVM-specific types and module links against staged BEAMs,
    # not similarly named modules from the host OTP installation.
    updated =
      String.replace(updated, ~r/\berlang:(?=atomvm_\w+\(\))/, "#{@erl_prefixes["estdlib"]}erlang:")

    updated =
      Regex.replace(~r/\{@link ([a-z][a-zA-Z0-9_]*)\}/, updated, fn full, name ->
        if target = local_modules[name] || known_behaviours[name], do: "{@link #{target}}", else: full
      end)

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
      md
      |> convert_html_tables()
      |> then(
        &Regex.replace(~r/^```text\r?\n(.*?)^```/ms, &1, fn _full, body ->
          "```erlang\n#{dedent_code_block(body)}\n```"
        end)
      )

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

  @doc false
  # Convert the delimiters preserved by EdocLayout outside fenced code blocks.
  def convert_html_tables(md) do
    md
    |> String.split("```")
    |> Enum.with_index()
    |> Enum.map(fn
      {segment, idx} when rem(idx, 2) == 0 ->
        # Keep a table in the list item when EDoc emits it on an indented line of prose.
        Regex.replace(~r/(^([ \t]+)[^\r\n]*?)?[ \t]*<table>(.*?)<\/table>[ \t]*/ms, segment, fn full, prefix, indent, body ->
          case html_table_to_gfm(body) do
            nil -> full
            table ->
              indented_table = indent <> String.replace(table, "\n", "\n" <> indent)
              "#{String.trim_trailing(prefix)}\n\n#{indented_table}\n\n"
          end
        end)

      {code_segment, _idx} ->
        code_segment
    end)
    |> Enum.join("```")
  end

  defp html_table_to_gfm(body) do
    rows =
      ~r/<tr>(.*?)<\/tr>/s
      |> Regex.scan(body, capture: :all_but_first)
      |> Enum.map(fn [row] ->
        ~r/<(th|td)>(.*?)<\/\1>/s
        |> Regex.scan(row, capture: :all_but_first)
        |> Enum.map(fn [_tag, cell] -> clean_table_cell(cell) end)
      end)
      |> Enum.reject(&(&1 == []))

    case rows do
      [] ->
        nil

      [first | rest] ->
        width = rows |> Enum.map(&length/1) |> Enum.max()
        {header, body_rows} = if Regex.match?(~r/^\s*<tr>\s*<th>/, body), do: {first, rest}, else: {[], rows}
        pad = fn row -> row ++ List.duplicate("", width - length(row)) end
        render = fn row -> "| " <> Enum.join(pad.(row), " | ") <> " |" end
        separator = "|" <> String.duplicate(" --- |", width)

        Enum.join([render.(header), separator | Enum.map(body_rows, render)], "\n")
    end
  end

  defp clean_table_cell(cell) do
    cell
    |> String.replace(~r/\s+/, " ")
    |> String.trim()
    |> String.replace("|", "\\|")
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

  @doc false
  def ensure_doxygen_xml(repo_dir, stage_dir) do
    case System.get_env("DOXYGEN_XML_DIR") do
      dir when is_binary(dir) and dir != "" ->
        unless File.dir?(dir), do: Mix.raise("DOXYGEN_XML_DIR not found: #{dir}")
        IO.puts("Using existing Doxygen XML directory: #{dir}")
        Path.expand(dir)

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

    diagrams =
      for {mod, items} <- parsed_modules, %{mermaid: graph} = item <- items, is_binary(graph), into: %{} do
        {"#{mod}.#{item_doc_id(item)}", graph}
      end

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
                cleaned_md = cleaned_md <> diagram_image(diagrams, orig_id, doc_node.id)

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

    {nodes, c_symbol_to_target, c_type_to_target, diagrams}
  end

  defp diagram_image(diagrams, mod, name) do
    key = "#{mod}.#{name}"

    if Map.has_key?(diagrams, key) do
      "\n\n![#{name} collaboration diagram](_static/diagrams/#{key}.svg)"
    else
      ""
    end
  end

  # EPUB readers cannot run Mermaid. Only translate the flowchart subset emitted by DoxygenEx.
  defp render_epub_diagrams(diagrams, stage_dir, staged_static) do
    if dot = System.find_executable("dot") do
      output = Path.join(staged_static, "diagrams")
      File.mkdir_p!(output)

      for {key, graph} <- diagrams do
        source = Path.join(stage_dir, key <> ".dot")
        svg = Path.join(output, key <> ".svg")
        File.write!(source, diagram_dot(graph))
        {out, status} = System.cmd(dot, ["-Tsvg", source, "-o", svg], stderr_to_stdout: true)
        if status != 0, do: Mix.raise("dot failed on #{key}: #{out}")
      end
    end
  end

  @doc false
  def diagram_dot(graph) do
    graph
    |> String.replace("flowchart LR\n", "digraph {\nrankdir=LR; node [shape=box];\n", global: false)
    |> String.replace(~r/^    (n\d+)\["/m, "    \\1[label=\"")
    |> String.replace(~r/^    (n\d+) -->\|"(.*)"\| (n\d+)$/m, "    \\1 -> \\3 [label=\"\\2\"]")
    |> String.replace(" --> ", " -> ")
    |> String.replace(~r/^    style (n\d+) .*$/m, "    \\1 [color=\"#3182ce\", penwidth=3]")
    |> Kernel.<>("}\n")
  end

  if Code.ensure_loaded?(SweetXml) do
    @doc false
    def dependency_diagrams(xml) do
      import SweetXml, only: [sigil_x: 2, xpath: 2]
      compound = xpath(xml, ~x"/doxygen/compounddef")
      name = xpath(compound, ~x"./compoundname/text()"s) |> Path.basename()

      graphs = [
        {"#{name} includes", xpath(compound, ~x"./incdepgraph")},
        {"Files including #{name}", xpath(compound, ~x"./invincdepgraph")}
      ]

      for {title, graph} <- graphs, graph, xpath(graph, ~x"./node/childnode") do
        # All three Doxygen graph types use the same node, link and childnode schema.
        content = [xpath(compound, ~x"./compoundname"), xml_element(graph, name: :collaborationgraph)]
        mermaid = DoxygenEx.Mermaid.collaboration_graph(xml_element(compound, content: content))
        {Path.rootname(name), title, String.replace(mermaid, "[\"src/libAtomVM/", "[\"")}
      end
    end
  else
    def dependency_diagrams(_xml), do: Mix.raise("Dependency diagrams require --with-c")
  end

  defp publish_diagrams(out_dir, diagrams, xml_dir) do
    dependencies =
      Path.wildcard(Path.join(xml_dir, "*_8{h,c}.xml"))
      |> Enum.sort_by(&String.ends_with?(&1, "_8c.xml"))
      |> Enum.flat_map(fn path -> dependency_diagrams(File.read!(path)) end)
      |> Enum.group_by(&elem(&1, 0), fn {_, title, graph} -> {title, graph} end)

    for file <- Path.wildcard(Path.join(out_dir, "{libatomvm-*,atomvm-internals}.{html,md}")) do
      content = File.read!(file)
      mod = file |> Path.basename() |> Path.rootname() |> String.replace_prefix("libatomvm-", "")
      ext = Path.extname(file)

      updated =
        content
        |> format_diagrams(ext, diagrams)
        |> add_dependencies(ext, Map.get(dependencies, mod, []))

      if updated != content, do: File.write!(file, updated)
    end
  end

  defp add_dependencies(content, _, []), do: content

  defp add_dependencies(content, ".html", graphs) do
    blocks = Enum.map_join(graphs, fn {title, graph} -> diagram_html(title, graph) end)
    marker = ~s(<section id="moduledoc">)
    String.replace(content, marker, marker <> blocks, global: false)
  end

  defp add_dependencies(content, ".md", graphs) do
    blocks = Enum.map_join(graphs, fn {title, graph} -> "\n\n**#{title}**\n\n```mermaid\n#{graph}```" end)
    marker = "from `src/libAtomVM`."
    String.replace(content, marker, marker <> blocks, global: false)
  end

  defp diagram_html(title, graph) do
    source = graph |> String.replace("&", "&amp;") |> String.replace("<", "&lt;")

    """
    <details class="avm-diagram">
      <summary>#{escape_xml_attr(title)}</summary>
      <pre><code class="mermaid">#{source}</code></pre>
    </details>
    """
  end

  @doc false
  def format_diagrams(content, ".html", diagrams) do
    Regex.replace(~r|<p><img src="_static/diagrams/([\w-]+\.(\w+))\.svg"[^>]*></p>|, content, fn _, key, name ->
      diagram_html("#{name} collaboration diagram", Map.fetch!(diagrams, key))
    end)
  end

  def format_diagrams(content, ".md", diagrams) do
    Regex.replace(~r/^([> ]*)!\[[^\]]+\]\(_static\/diagrams\/([\w-]+\.\w+)\.svg\)/m, content, fn _, indent, key ->
      graph = Map.fetch!(diagrams, key)
      String.replace("```mermaid\n#{graph}```", ~r/^/m, indent)
    end)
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

    dot_files = if flags.with_c, do: Path.wildcard(Path.join(repo_dir, "doc/graphviz/*.dot")), else: []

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
      mod_name = strip_prefixes(node.title, erl_prefixes)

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

  defp stage_guides(repo_dir, stage_dir, runtime_links, erl_anchor_map, version, flags) do
    guides_root = Path.join(stage_dir, "guides")

    staged_extras =
      Enum.map(extras(repo_dir, flags), fn
        {rel_path, opts} ->
          staged_path = Path.join(guides_root, staged_guide_rel(rel_path))
          stage_single_guide(repo_dir, rel_path, staged_path, runtime_links, erl_anchor_map, version)
          {staged_path, opts}

        rel_path ->
          staged_path = Path.join(guides_root, staged_guide_rel(rel_path))
          stage_single_guide(repo_dir, rel_path, staged_path, runtime_links, erl_anchor_map, version)
          staged_path
      end)

    staged_groups =
      Enum.map(groups_for_extras(), fn {group_title, paths} ->
        {group_title, Enum.map(paths, &Path.join(guides_root, staged_guide_rel(&1)))}
      end)

    {staged_extras, staged_groups}
  end

  defp stage_single_guide(repo_dir, rel_path, staged_path, runtime_links, erl_anchor_map, version) do
    File.mkdir_p!(Path.dirname(staged_path))

    repo_dir
    |> Path.join(rel_path)
    |> File.read!()
    |> transform_guide_markdown(rel_path, runtime_links, erl_anchor_map, version)
    |> then(&File.write!(staged_path, &1))
  end

  defp transform_guide_markdown(content, rel_path, runtime_links, erl_anchor_map, version) do
    content
    |> substitute_guide_vars(rel_path, version)
    |> maybe_add_welcome_banner(rel_path)
    |> rewrite_runtime_links(runtime_links)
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

  defp rewrite_runtime_links(content, {:source, ref}) do
    Enum.reduce(groups_for_extras()[:"C Runtime"], content, fn path, markdown ->
      file = Regex.escape(Path.basename(path))
      String.replace(markdown, ~r/\]\((?:\.\/)?#{file}(?=[#)])/, "](https://github.com/atomvm/AtomVM/blob/#{ref}/#{path}")
    end)
  end

  defp rewrite_runtime_links(content, {c_symbol_to_target, diagrams}) do
    Regex.replace(
      ~r/^>?\s*:{3,}\{doxygen(?:struct|function|enum|typedef|define)\}[ \t]+([A-Za-z0-9_]+)[ \t]*(?:\r?\n(?:>?\s*:[a-z-]+:.*\r?\n?|>?\s*\r?\n?)*>?\s*:{3,})?/m,
      content,
      fn full, name ->
        case Map.get(c_symbol_to_target, name) do
          nil -> "See `#{name}` in the C API reference.\n"
          "libatomvm-" <> path = target ->
            image =
              if String.contains?(full, ":allow-dot-graphs:") do
                [mod, id] = String.split(path, ".html#")
                diagram_image(diagrams, mod, id)
              else
                ""
              end

            "See [`#{name}`](#{target}) in the C API reference.#{image}\n"
        end
      end
    )
  end

  @doc false
  def rewrite_guide_links(content, rel_path, erl_anchor_map) do
    content
    |> String.replace(~r/`Process\.(send|send_after|cancel_timer)\/(\d+)`/, "[`Process.\\1/\\2`](elixir-Process.html#\\1/\\2)")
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
        ~r/\]\((?:\.\/)?apidocs\/erlang\/([a-zA-Z0-9_]+)\/([a-zA-Z0-9_]+)(?:\.md)?(?:#([^)\s]+))?\)/,
        s,
        fn _full, library, mod_name, anchor ->
          # The RP2 initialization example predates platform-specific driver pages.
          platform =
            case {rel_path, library, mod_name, anchor} do
              {"doc/src/programmers-guide.md", "eavmlib", "gpio", "init1"} -> "avm_rp2"
              {_, "eavmlib", _, _} -> "avm_esp32"
              _ -> library
            end

          target_page = platform_module_id(platform, mod_name) || mod_name

          if anchor == "" do
            "](#{target_page}.html)"
          else
            resolved =
              cond do
                anchor == "function-index" -> "summary"
                exact = Map.get(erl_anchor_map, {mod_name, anchor}) -> exact
                mod_name == "network" and anchor == "scan-options" -> "start/1"
                mod_name == "erlang" and anchor == "spawn_option" -> "spawn_opt/2"
                true -> anchor
              end

            "](#{target_page}.html##{resolved})"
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
      "doc/src/packbeam-format.md",
      {"README.Md", [filename: "readme", title: "README"]},
      "CHANGELOG.md",
      "UPDATING.md",
      "CODE_OF_CONDUCT.md",
      "SECURITY.md"
    ]

    candidates = if flags.with_c, do: candidates ++ groups_for_extras()[:"C Runtime"], else: candidates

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

  defp groups_for_extras do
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
      "Advanced": [
        "doc/src/distributed-erlang.md",
        "doc/src/packbeam-format.md"
      ],
      "Project Information": [
        "CHANGELOG.md",
        "UPDATING.md",
        "CODE_OF_CONDUCT.md",
        "SECURITY.md"
      ],
      "C Runtime": [
        "doc/c-runtime.md",
        "doc/src/atomvm-internals.md",
        "doc/src/memory-management.md",
        "doc/src/jit.md",
        "CONTRIBUTING.md",
        "C_CODING_STYLE.md"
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

    site_pages =
      Path.wildcard(Path.join(Path.dirname(path), "*.html"))
      |> MapSet.new(&strip_prefixes(Path.basename(&1, ".html"), prefixes))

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
              html = rewrite_epub_html_links(bin, xhtml_set, site_pages)
              # Non-strict builds without Graphviz have no static diagrams.
              Regex.replace(~r|<p><img src="(_static/diagrams/[^"]+)"[^>]*></p>|, html, fn image, path ->
                if path in oebps_files, do: image, else: ""
              end)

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
  def rewrite_epub_html_links(xhtml, xhtml_set, site_pages) do
    # Keep the text of references to the companion book without a dead local link.
    local_link = ~r/<a\b[^>]*href="([^"\/:#]+)\.x?html(?:#[^"]*)?"[^>]*>(.*?)<\/a>/s

    xhtml =
      Regex.replace(local_link, xhtml, fn link, base, text ->
        if base in site_pages and base not in ["api-reference", "c-api-reference"] and
             not MapSet.member?(xhtml_set, base <> ".xhtml") do
          text
        else
          link
        end
      end)

    Regex.replace(~r/href="([^":#]+)\.html(#[^"]*)?"/, xhtml, fn full, base, frag ->
      cond do
        String.starts_with?(base, "//") ->
          full

        MapSet.member?(xhtml_set, base <> ".xhtml") ->
          ~s(href="#{base}.xhtml#{frag}")

        base in ["api-reference", "c-api-reference"] and MapSet.member?(xhtml_set, "nav.xhtml") ->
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
  def platform_module_id(lib_name, clean_name) do
    if clean_name in @platform_shared_modules do
      case Map.fetch(@platform_id_prefixes, lib_name) do
        {:ok, id_prefix} -> id_prefix <> clean_name
        :error -> nil
      end
    else
      nil
    end
  end

  @doc false
  def strip_prefixes(str, prefixes) do
    shared_pattern = Enum.join(@platform_shared_modules, "|")

    str
    |> String.replace(~r/#{@ex_prefix}([A-Z][A-Za-z0-9_.]*)\.(html|md|xhtml)/, "elixir-\\1.\\2")
    |> then(fn s ->
      Enum.reduce(@platform_id_prefixes, s, fn {lib_name, id_prefix}, acc ->
        erl_prefix = Map.fetch!(@erl_prefixes, lib_name)
        String.replace(acc, ~r/#{erl_prefix}(#{shared_pattern})\.(html|md|xhtml)/, "#{id_prefix}\\1.\\2")
      end)
    end)
    |> then(fn s -> Enum.reduce(prefixes, s, &String.replace(&2, &1, "")) end)
  end

  ## Search enrichment (sidebar_items extra sections/keywords + search.html host)

  @search_stopwords MapSet.new(~w(
    all also and any are arg args atom back boolean but can com data default doc docs
    each error example examples false file files for from function functions get http
    https html into line list map mode module modules name nil not note notes ok one
    option options org param params pid port ref result results return returns see set
    state string term terms that the this true tuple two type types use used using
    value values warning when where which while will with www
  ))

  defp read_search_assets(out_dir) do
    sidebar_path =
      case Path.wildcard(Path.join(out_dir, "dist/sidebar_items-*.js")) do
        [path] -> path
        other -> Mix.raise("Expected single dist/sidebar_items-*.js in #{out_dir}, found: #{inspect(other)}")
      end

    search_data_path =
      case Path.wildcard(Path.join(out_dir, "dist/search_data-*.js")) do
        [path] -> path
        other -> Mix.raise("Expected single dist/search_data-*.js in #{out_dir}, found: #{inspect(other)}")
      end

    sidebar_nodes =
      sidebar_path
      |> File.read!()
      |> decode_js_assignment!("sidebarNodes=")

    search_data =
      search_data_path
      |> File.read!()
      |> decode_js_assignment!("searchData=")

    {sidebar_path, enrich_sidebar_nodes(sidebar_nodes, search_data), search_data}
  end

  defp enrich_search_assets(out_dir, runtime_dir) do
    {sidebar_path, sidebar, _} = read_search_assets(out_dir)
    {runtime_src, search_src} =
      if runtime_dir do
        add_runtime_indexes(out_dir, runtime_dir, sidebar_path, sidebar)
      else
        File.write!(sidebar_path, ["sidebarNodes=", :json.encode(sidebar)])
        {nil, nil}
      end

    path = Path.join(out_dir, "search.html")
    File.write!(path, patch_search_html(File.read!(path), runtime_src, search_src))
  end

  defp add_runtime_indexes(out_dir, runtime_dir, sidebar_path, sidebar) do
    {runtime_path, runtime, search} = read_search_assets(runtime_dir)
    [%{"id" => "api-reference"} = api | guides] = runtime["extras"]
    api = %{api | "id" => "c-api-reference", "title" => "C API Reference"}
    runtime = %{runtime | "extras" => Enum.map(List.insert_at(guides, 1, api), &Map.put(&1, "group", "C Runtime"))}
    pages = Enum.map(runtime["extras"] ++ runtime["modules"], &(&1["id"] <> ".html"))

    runtime_js = """
    window.runtimeSidebarNodes = #{:json.encode(runtime)};
    if (document.currentScript.hasAttribute("data-runtime")) {
      window.applicationSidebarNodes = sidebarNodes;
      window.sidebarNodes = {
        ...sidebarNodes,
        modules: sidebarNodes.modules.concat(runtimeSidebarNodes.modules),
        extras: sidebarNodes.extras.concat(runtimeSidebarNodes.extras)
      };
    }
    """

    search_js = "window.runtimeSearchData=" <> IO.iodata_to_binary(:json.encode(search))
    runtime_src = "dist/c-sidebar-#{content_digest8(runtime_js)}.js"
    search_src = "dist/c-search-#{content_digest8(search_js)}.js"
    File.write!(Path.join(out_dir, runtime_src), runtime_js)
    File.write!(Path.join(out_dir, search_src), search_js)
    File.write!(sidebar_path, ["sidebarNodes=", :json.encode(Map.put(sidebar, "runtimePages", pages))])

    scripts = """
    <script defer src="dist/#{Path.basename(sidebar_path)}"></script>
    <script defer data-runtime src="#{runtime_src}"></script>
    """

    for page <- pages do
      path = Path.join(out_dir, page)
      html = File.read!(path)
      File.write!(path, String.replace(html, ~s(<script defer src="dist/#{Path.basename(runtime_path)}"></script>), scripts))
    end

    {runtime_src, search_src}
  end

  defp decode_js_assignment!(content, prefix) do
    unless String.starts_with?(content, prefix) do
      Mix.raise("Expected JS assignment starting with #{inspect(prefix)}")
    end

    content
    |> String.replace_prefix(prefix, "")
    |> String.trim_trailing()
    |> String.trim_trailing(";")
    |> :json.decode()
  end

  @doc false
  def enrich_sidebar_nodes(sidebar_nodes, search_data) when is_map(sidebar_nodes) and is_map(search_data) do
    items_by_page =
      search_data
      |> Map.get("items", [])
      |> Enum.filter(&(Map.get(&1, "type") == "extras"))
      |> Enum.group_by(fn item ->
        item
        |> Map.get("ref", "")
        |> String.split("#", parts: 2)
        |> hd()
      end)

    extras = Map.get(sidebar_nodes, "extras", [])

    enriched_extras =
      Enum.map(extras, fn extra ->
        id = Map.fetch!(extra, "id")
        title = Map.get(extra, "title", id)
        page = URI.encode(id) <> ".html"
        page_items = Map.get(items_by_page, page, [])
        suffix = " - " <> title

        from_search =
          Enum.map(page_items, fn item ->
            ref = Map.get(item, "ref", "")

            anchor =
              case String.split(ref, "#", parts: 2) do
                [_, frag] -> frag
                _ -> ""
              end

            sec_title =
              if anchor == "" do
                ""
              else
                raw_title = Map.get(item, "title", "")

                if String.ends_with?(raw_title, suffix) do
                  String.replace_suffix(raw_title, suffix, "")
                else
                  raw_title
                end
              end

            kw = extract_section_keywords(Map.get(item, "doc", ""), sec_title <> " " <> title)
            %{"id" => sec_title, "anchor" => anchor, "kw" => kw}
          end)

        seen_anchors = MapSet.new(from_search, & &1["anchor"])

        extra_headers =
          extra
          |> Map.get("headers", [])
          |> Enum.reject(fn hdr -> MapSet.member?(seen_anchors, Map.get(hdr, "anchor", "")) end)
          |> Enum.map(fn hdr ->
            %{"id" => Map.get(hdr, "id", ""), "anchor" => Map.get(hdr, "anchor", ""), "kw" => ""}
          end)

        Map.put(extra, "avmSections", from_search ++ extra_headers)
      end)

    Map.put(sidebar_nodes, "extras", enriched_extras)
  end

  @doc false
  def patch_search_html(html, runtime_src, search_src) when is_binary(html) do
    pattern =
      ~r/<div id="search">\s*<h1>\s*<span><\/span>\s*<\/h1>\s*<div class="loading">(?:<div><\/div>)*<\/div>\s*<\/div>\s*<script src="(dist\/search_data-[^"]+\.js)"><\/script>/s

    unless Regex.match?(pattern, html) do
      Mix.raise("Unexpected search.html markup: missing #search container or search_data script")
    end

    runtime_attrs = if runtime_src, do: ~s( data-runtime-sidebar="#{runtime_src}" data-runtime-search="#{search_src}")

    Regex.replace(pattern, html, fn _full, src ->
      """
      <div id="avm-search" class="avm-search" data-search-data-src="#{src}"#{runtime_attrs}>
        <h1><span></span></h1>
        <div class="loading"><div></div><div></div><div></div><div></div></div>
      </div>
      <div id="search" hidden aria-hidden="true"></div>
      <script>window.searchData = { items: [] };</script>\
      """
    end, global: false)
  end

  @doc false
  def extract_section_keywords(doc, exclude_text \\ "") when is_binary(doc) do
    without_fenced = Regex.replace(~r/```[\s\S]*?```|~~~[\s\S]*?~~~/, doc, " ")
    without_links = Regex.replace(~r/\[([^\]]+)\]\([^)]*\)/, without_fenced, "\\1")

    inline_codes =
      ~r/`([^`\n]+)`/
      |> Regex.scan(without_links, capture: :all_but_first)
      |> List.flatten()

    code_tokens =
      Enum.flat_map(inline_codes, fn span ->
        coarse = String.split(span, ~r/[\s()\[\]{},;"'<>|&+!=]+/, trim: true)

        fine =
          Enum.flat_map(coarse, fn tok ->
            [tok | String.split(tok, ~r/[:.\/]/, trim: true)]
          end)

        Enum.map(fine, &Regex.replace(~r/\/\d+$/, &1, ""))
      end)

    prose = Regex.replace(~r/`[^`\n]+`/, without_links, " ")

    hyphen_tokens =
      ~r/\b[A-Za-z0-9]+(?:-[A-Za-z0-9]+)+\b/
      |> Regex.scan(prose)
      |> List.flatten()

    snake_tokens =
      ~r/\b[A-Za-z][A-Za-z0-9]*(?:_[A-Za-z0-9]+)+\b/
      |> Regex.scan(prose)
      |> List.flatten()

    tech_tokens =
      ~r/\b(?:[A-Z0-9]{2,}|[A-Z]+[a-z]+[A-Z][A-Za-z0-9]*|[a-z]+\d+[A-Za-z0-9]*)\b/
      |> Regex.scan(prose)
      |> List.flatten()

    excluded_compact = compact_keyword(exclude_text)

    {_seen, selected_rev} =
      (code_tokens ++ hyphen_tokens ++ snake_tokens ++ tech_tokens)
      |> Enum.reduce({MapSet.new(), []}, fn raw_tok, {seen, acc} ->
        tok =
          raw_tok
          |> String.trim()
          |> String.replace(~r/^[^A-Za-z0-9_]+|[^A-Za-z0-9_]+$/, "")

        compact = compact_keyword(tok)

        cond do
          byte_size(compact) < 2 ->
            {seen, acc}

          byte_size(tok) > 48 ->
            {seen, acc}

          Regex.match?(~r/^\d+$/, compact) ->
            {seen, acc}

          MapSet.member?(@search_stopwords, String.downcase(tok)) ->
            {seen, acc}

          MapSet.member?(@search_stopwords, compact) ->
            {seen, acc}

          excluded_compact != "" and String.contains?(excluded_compact, compact) ->
            {seen, acc}

          MapSet.member?(seen, compact) ->
            {seen, acc}

          length(acc) >= 28 ->
            {seen, acc}

          true ->
            {MapSet.put(seen, compact), [tok | acc]}
        end
      end)

    selected_rev
    |> Enum.reverse()
    |> Enum.join(" ")
  end

  defp compact_keyword(str) do
    str
    |> String.downcase()
    |> String.replace(~r/[-_.\/:\s]+/, "")
  end

  ## Custom HTML sidebar navigation (GUIDES | ERLANG | ELIXIR | C + foldable groups)

  @mermaid_bundle "mermaid-12.4.1.tiny.js"

  @doc false
  def custom_html_assets(with_c) do
    css_content = sidebar_css()
    js_content = sidebar_js() <> "\n" <> search_js() <> if(with_c, do: mermaid_js(), else: "")
    css_hash = content_digest8(css_content)
    js_hash = content_digest8(js_content)
    css_rel = "dist/avm-docs-#{css_hash}.css"
    js_rel = "dist/avm-docs-#{js_hash}.js"

    %{
      vendor: if(with_c, do: [@mermaid_bundle, "mermaid-LICENSE.txt"], else: []),
      css_rel: css_rel,
      js_rel: js_rel,
      css_content: css_content,
      js_content: js_content,
      head_html:
        ~s(<meta name="exdoc:autocomplete" content="off">\n) <>
          ~s(<link rel="stylesheet" href="#{css_rel}" />\n),
      body_html: ~s(<script src="#{js_rel}"></script>\n)
    }
  end

  defp content_digest8(content) do
    :crypto.hash(:sha256, content)
    |> Base.encode16(case: :upper)
    |> binary_part(0, 8)
  end

  defp write_custom_html_assets(out_dir, custom_assets) do
    css_path = Path.join(out_dir, custom_assets.css_rel)
    js_path = Path.join(out_dir, custom_assets.js_rel)
    File.mkdir_p!(Path.dirname(css_path))
    File.write!(css_path, custom_assets.css_content)
    File.write!(js_path, custom_assets.js_content)

    for file <- custom_assets.vendor do
      File.cp!(Path.join([__DIR__, "vendor", file]), Path.join([out_dir, "dist", file]))
    end

    :ok
  end

  defp mermaid_js do
    """
      (() => {
        let loaded, id = 0;
        function loadMermaid() {
          return loaded ??= new Promise((resolve, reject) => {
            const script = document.createElement("script");
            script.src = "dist/#{@mermaid_bundle}";
            script.onload = () => {
              mermaid.initialize({
                startOnLoad: false,
                theme: document.body.classList.contains("dark") ? "dark" : "default",
                flowchart: {useMaxWidth: false}
              });
              resolve();
            };
            script.onerror = reject;
            document.head.appendChild(script);
          });
        }

        function addControls(graph) {
          const svg = graph.querySelector("svg");
          const {width, height} = svg.viewBox.baseVal;
          const viewer = document.createElement("div");
          viewer.className = "avm-viewer";
          const bar = document.createElement("div");
          bar.className = "avm-controls";
          graph.replaceWith(viewer);
          viewer.append(bar, graph);
          graph.tabIndex = 0;

          function button(text, label, action) {
            const el = document.createElement("button");
            el.type = "button";
            el.textContent = text;
            el.title = label;
            el.onclick = action;
            bar.append(el);
            return el;
          }

          let scale = 1;
          const minus = button("−", "Zoom out", () => zoom(scale / 1.4));
          const reset = button("100%", "Reset zoom", () => zoom(1));
          const plus = button("+", "Zoom in", () => zoom(scale * 1.4));
          function fitScale() {
            const limit = viewer.matches(":fullscreen") ? viewer.clientHeight - bar.offsetHeight : innerHeight * 0.7;
            return Math.min(1, viewer.clientWidth / width, limit / height);
          }
          button("Fit", "Fit diagram", () => zoom(fitScale()));
          if (document.fullscreenEnabled) {
            const full = button("Fullscreen", "Toggle fullscreen", () =>
              document.fullscreenElement ? document.exitFullscreen() : viewer.requestFullscreen());
            viewer.onfullscreenchange = () => {
              full.textContent = document.fullscreenElement ? "Exit fullscreen" : "Fullscreen";
              zoom(scale);
            };
          }

          function zoom(next) {
            const x = (graph.scrollLeft + Math.min(width * scale, graph.clientWidth) / 2) / scale;
            const y = (graph.scrollTop + Math.min(height * scale, graph.clientHeight) / 2) / scale;
            scale = Math.max(fitScale(), Math.min(4, next));
            svg.style.width = width * scale + "px";
            svg.style.height = height * scale + "px";
            graph.scrollLeft = x * scale - graph.clientWidth / 2;
            graph.scrollTop = y * scale - graph.clientHeight / 2;
            reset.textContent = Math.round(scale * 100) + "%";
            minus.disabled = scale <= fitScale();
            plus.disabled = scale >= 4;
          }

          // Touch devices use native scrolling. Drag with a mouse or pen to pan.
          graph.onpointerdown = event => {
            if (event.pointerType === "touch" || event.button !== 0) return;
            graph.setPointerCapture(event.pointerId);
            const x = graph.scrollLeft + event.clientX, y = graph.scrollTop + event.clientY;
            graph.onpointermove = e => {
              graph.scrollLeft = x - e.clientX;
              graph.scrollTop = y - e.clientY;
            };
          };
          graph.onlostpointercapture = () => graph.onpointermove = null;
          zoom(1);
          const root = svg.querySelector(".node rect[style*='3182ce']");
          if (root) {
            const box = root.getBoundingClientRect(), frame = graph.getBoundingClientRect();
            graph.scrollLeft += box.left - frame.left + (box.width - graph.clientWidth) / 2;
            graph.scrollTop += box.top - frame.top + (box.height - graph.clientHeight) / 2;
          }
        }

        window.addEventListener("exdoc:loaded", () => {
          for (const code of document.querySelectorAll("pre code.mermaid")) {
            const details = code.closest("details");
            if (code.dataset.bound) continue;
            code.dataset.bound = "1";
            async function render() {
              if (details && !details.open) return;
              details?.removeEventListener("toggle", render);
              try {
                await loadMermaid();
                const {svg, bindFunctions} = await mermaid.render("mermaid-graph-" + id++, code.textContent);
                const graph = document.createElement("div");
                graph.className = "avm-graph";
                graph.innerHTML = svg;
                bindFunctions?.(graph);
                code.parentElement.replaceWith(graph);
                addControls(graph);
              } catch (error) {
                console.warn("Showing Mermaid source instead of diagram", error);
              }
            }
            details?.addEventListener("toggle", render);
            render();
          }
        });
      })();
    """
  end

  @doc false
  def sidebar_css do
    ~S"""
      #sidebar .sidebar-list-nav button {
        padding: 4px 6px;
        white-space: nowrap;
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

      body.dark .content-inner img[src$="AtomVM-logo.png"] {
        background-color: #a1e39a;
        padding: 16px 24px;
        border-radius: 10px;
        box-sizing: border-box;
        display: block;
      }

      .avm-diagram {
        margin: 1em 0;
        border: 1px solid color-mix(in srgb, currentColor 18%, transparent);
        border-radius: 8px;
        overflow: hidden;
      }

      .avm-diagram summary { cursor: pointer; font-weight: 700; padding: .65em 1em; }
      .avm-diagram summary:hover { background: color-mix(in srgb, currentColor 5%, transparent); }
      .avm-viewer { background: white; }
      body.dark .avm-viewer { background: #080e18; }
      .avm-viewer:fullscreen { display: flex; flex-direction: column; }
      .avm-viewer:fullscreen .avm-graph { max-height: none; flex: 1; }
      .avm-controls { display: flex; gap: .25em; padding: .4em .6em; flex-wrap: wrap; background: color-mix(in srgb, currentColor 5%, transparent); }
      .avm-controls button {
        border: 1px solid color-mix(in srgb, currentColor 20%, transparent);
        border-radius: 5px; padding: .35em .7em; background: transparent;
        font: inherit; font-size: .85em; color: inherit; cursor: pointer;
      }
      .avm-controls button:last-child { margin-left: auto; }
      .avm-controls button:disabled { opacity: .45; cursor: default; }
      .avm-controls button:enabled:hover { background: color-mix(in srgb, currentColor 10%, transparent); }
      .avm-graph { position: relative; overflow: auto; max-height: 70vh; cursor: grab; user-select: none; }
      .avm-graph:active { cursor: grabbing; }
      .avm-graph svg { display: block; max-width: none; margin: auto; }

      .autocomplete-results a.press-return {
        color: inherit;
        text-decoration: none;
        cursor: pointer;
      }

      .autocomplete-results a.press-return:hover {
        text-decoration: underline;
      }

      .autocomplete-suggestion .label.avm-label-guide {
        border: 1px solid var(--main);
        opacity: 0.85;
      }

      .autocomplete-suggestion .label.avm-label-lang {
        opacity: 0.75;
      }

      .autocomplete-suggestion .label.avm-label-internal {
        opacity: 0.45;
      }

      .page-search #avm-search {
        min-height: 200px;
        position: relative;
      }

      .page-search #avm-search .loading {
        height: 64px;
        width: 64px;
        position: absolute;
        top: 50%;
        left: calc(50% - 32px);
      }

      .page-search #avm-search .loading div {
        box-sizing: border-box;
        display: block;
        position: absolute;
        width: 51px;
        height: 51px;
        margin: 6px;
        border: 6px solid var(--cold-gray);
        border-radius: 50%;
        animation: loading 1.2s cubic-bezier(0.5, 0, 0.5, 1) infinite;
        border-color: var(--cold-gray) transparent transparent transparent;
      }

      .page-search #avm-search .loading div:nth-child(1) { animation-delay: -0.45s; }
      .page-search #avm-search .loading div:nth-child(2) { animation-delay: -0.3s; }
      .page-search #avm-search .loading div:nth-child(3) { animation-delay: -0.15s; }

      .page-search #avm-search .avm-search-meta {
        margin: 0.25em 0 1em;
        opacity: 0.75;
        font-size: 0.95em;
      }

      .page-search #avm-search .avm-search-filters {
        display: flex;
        flex-wrap: wrap;
        gap: 8px;
        margin: 1em 0 1.5em;
      }

      .page-search #avm-search .avm-filter-pill {
        appearance: none;
        border: 1px solid var(--search-bar-border);
        background: transparent;
        color: var(--text-body);
        border-radius: 999px;
        padding: 4px 12px;
        font-size: 0.85em;
        cursor: pointer;
        transition: var(--transition-colors);
      }

      .page-search #avm-search .avm-filter-pill:hover:not(:disabled) {
        border-color: var(--main);
        color: var(--main);
      }

      .page-search #avm-search .avm-filter-pill[aria-pressed="true"] {
        background-color: var(--main);
        border-color: var(--main);
        color: #fff;
      }

      .page-search #avm-search .avm-filter-pill.avm-filter-empty {
        opacity: 0.45;
      }

      .page-search #avm-search .result {
        margin: 1.75em 0;
      }

      .page-search #avm-search .result p {
        margin: 0.35em 0 0;
      }

      .page-search #avm-search .result-id {
        font-size: 1.3em;
        margin: 0;
        display: flex;
        flex-wrap: wrap;
        align-items: baseline;
        gap: 8px;
      }

      .page-search #avm-search .result-id a {
        text-decoration: none;
        color: var(--text-headers);
        transition: var(--transition-colors);
      }

      .page-search #avm-search .result-id a:is(:visited, :active) {
        color: var(--text-headers);
      }

      .page-search #avm-search .result-id a:is(:hover, :focus) {
        color: var(--main);
      }

      .page-search #avm-search .result-id small {
        font-weight: normal;
        opacity: 0.75;
      }

      .page-search #avm-search .avm-result-badges {
        display: inline-flex;
        flex-wrap: wrap;
        gap: 5px;
        vertical-align: middle;
      }

      .page-search #avm-search .avm-result-badge {
        background-color: var(--autocomplete-label-back);
        color: var(--autocomplete-label-font);
        padding: 2px 7px;
        border-radius: 4px;
        font-size: 0.65rem;
        font-weight: 600;
        text-transform: uppercase;
        letter-spacing: 0.02em;
      }

      .page-search #avm-search .avm-result-badge.avm-badge-guide {
        border: 1px solid var(--main);
      }

      .page-search #avm-search :is(.result-id, .result-elem) em {
        font-style: normal;
        color: var(--main);
        font-weight: 600;
      }

      .page-search #avm-search .avm-show-more {
        margin-top: 1.5em;
        padding: 8px 16px;
        border: 1px solid var(--search-bar-border);
        border-radius: var(--border-radius-base);
        background: transparent;
        color: var(--text-headers);
        cursor: pointer;
        font-size: 0.9em;
      }

      .page-search #avm-search .avm-show-more:hover {
        border-color: var(--main);
        color: var(--main);
      }
    """
  end

  defp sidebar_js do
    ~S"""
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
            }
          };
          if (window.sidebarNodes.runtimePages) {
            tabs.c = {
              btn: createTabButton("c-list-tab-button", "C Runtime", "c-tab-panel"),
              ...createTabPanel("c-tab-panel", "c-list-tab-button")
            };
          }

          const wasModulesSelected = modulesBtn.hasAttribute("aria-selected");
          const modulesNavLi = modulesBtn.closest("li");
          const insertRef = modulesNavLi ? modulesNavLi.nextSibling : null;

          Object.keys(tabs).forEach((key) => {
            const tabLi = document.createElement("li");
            tabLi.appendChild(tabs[key].btn);
            nav.insertBefore(tabLi, insertRef);
            sidebar.appendChild(tabs[key].panel);
          });

          if (modulesNavLi) modulesNavLi.remove();

          // ExDoc renders every extra in Guides. Move the runtime group with its section links.
          const extras = sidebar.querySelector("#extras-tab-panel ul.full-list");
          let runtimeGroup = false;
          for (const row of Array.from(extras.children)) {
            if (row.classList.contains("group")) {
              runtimeGroup = row.textContent.trim() === "C Runtime";
              if (runtimeGroup) row.textContent = "Runtime guides";
            }
            if (runtimeGroup) tabs.c.list.appendChild(row);
          }
          if (tabs.c && !tabs.c.list.childElementCount) {
            tabs.c.list.innerHTML = '<li><a href="./c-runtime.html">C Runtime</a></li>';
            tabs.c.btn.addEventListener("click", () => window.location.assign("c-runtime.html"));
          }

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

          Object.values(tabs).forEach((tab) => bindTabEvents(tab.btn));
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

        // ExDoc swaps only #main for bare filenames and loses fragments when
        // .html redirects to a clean URL. Let the browser handle those links
        // and section changes that need a new sidebar.
        window.addEventListener("click", event => {
          const link = event.target.closest("a[href]");
          if (!link) return;
          const href = link.getAttribute("href");
          const page = href.split("#")[0];
          if (!/^[^/:]+\.html$/.test(page)) return;
          const cleanAnchor = href.includes("#") && !window.location.pathname.endsWith(".html");
          const runtimePages = window.sidebarNodes.runtimePages;
          if (cleanAnchor || (runtimePages && runtimePages.includes(page) !== Boolean(window.applicationSidebarNodes))) {
            link.setAttribute("href", "./" + href);
          }
        }, true);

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
    """
  end

  @doc false
  def search_js do
    ~S"""
      (() => {
        if (window.__avmSearchInit) return;
        window.__avmSearchInit = true;

        const DEFAULT_LIMIT = 14;
        const PAGE_RESULT_LIMIT = 50;

        function escapeHtml(str) {
          return String(str == null ? "" : str).replace(/[&<>"']/g, (ch) => {
            switch (ch) {
              case "&": return "&amp;";
              case "<": return "&lt;";
              case ">": return "&gt;";
              case '"': return "&quot;";
              case "'": return "&#39;";
              default: return ch;
            }
          });
        }

        function escapeRegex(str) {
          return String(str).replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
        }

        function normCompact(str) {
          return String(str || "").toLowerCase().replace(/[-_./:\s]+/g, "");
        }

        function splitQueryTerms(q) {
          return String(q || "").trim().split(/\s+/).filter(Boolean);
        }

        function buildFlexRegex(term) {
          const compact = normCompact(term);
          if (compact.length >= 2 && compact.length <= 32) {
            const pattern = Array.from(compact).map(escapeRegex).join("[-_./:\\s]*");
            return new RegExp(pattern, "gi");
          }
          const raw = String(term || "").trim();
          if (!raw) return null;
          return new RegExp(escapeRegex(raw), "gi");
        }

        function highlightText(text, terms) {
          const str = String(text == null ? "" : text);
          const cleanTerms = (terms || [])
            .map((t) => String(t || "").trim())
            .filter(Boolean)
            .sort((a, b) => b.length - a.length);

          if (cleanTerms.length === 0 || !str) return escapeHtml(str);

          const ranges = [];
          for (const term of cleanTerms) {
            const rx = buildFlexRegex(term);
            if (!rx) continue;
            rx.lastIndex = 0;
            let match;
            while ((match = rx.exec(str)) !== null) {
              if (match[0].length === 0) {
                rx.lastIndex += 1;
                continue;
              }
              ranges.push([match.index, match.index + match[0].length]);
            }
          }

          if (ranges.length === 0) return escapeHtml(str);

          ranges.sort((a, b) => a[0] - b[0] || b[1] - a[1]);
          const merged = [ranges[0]];
          for (let i = 1; i < ranges.length; i++) {
            const prev = merged[merged.length - 1];
            const cur = ranges[i];
            if (cur[0] <= prev[1]) {
              if (cur[1] > prev[1]) prev[1] = cur[1];
            } else {
              merged.push(cur);
            }
          }

          let out = "";
          let pos = 0;
          for (const [start, end] of merged) {
            if (start > pos) out += escapeHtml(str.slice(pos, start));
            out += "<em>" + escapeHtml(str.slice(start, end)) + "</em>";
            pos = end;
          }
          if (pos < str.length) out += escapeHtml(str.slice(pos));
          return out;
        }

        function classifyModuleGroup(group) {
          const g = String(group || "");
          if (g === "exavmlib (Elixir)" || g === "exavmlib Exceptions") {
            return { tab: "elixir", langLabel: "Elixir", libLabel: "exavmlib" };
          }
          if (g === "libAtomVM (C)") {
            return { tab: "c", langLabel: "C", libLabel: "libAtomVM" };
          }
          if (g.endsWith(" (Erlang)")) {
            return {
              tab: "erlang",
              langLabel: "Erlang",
              libLabel: g.slice(0, -" (Erlang)".length)
            };
          }
          return { tab: "erlang", langLabel: "Erlang", libLabel: g };
        }

        function childKeyInfo(key) {
          switch (key) {
            case "functions": return { label: "function", isInternal: false };
            case "types": return { label: "type", isInternal: false };
            case "callbacks": return { label: "callback", isInternal: false };
            case "macros": return { label: "macro", isInternal: false };
            case "enums": return { label: "enum", isInternal: false };
            case "internal-functions": return { label: "internal function", isInternal: true };
            case "internal-macros": return { label: "internal macro", isInternal: true };
            case "internal-enums": return { label: "internal enum", isInternal: true };
            default: {
              const k = String(key || "function");
              const isInternal = k.startsWith("internal-");
              return { label: k.replace(/s$/, "").replace(/-/g, " "), isInternal };
            }
          }
        }

        function isProjectMetaExtra(extra) {
          const g = String((extra && extra.group) || "");
          return extra.id === "api-reference" || g === "Project Information" || g === "Project";
        }

        function buildSidebarMeta(sidebarNodes) {
          const pages = new Map();
          const refs = new Map();
          const nodes = sidebarNodes || {};

          for (const extra of nodes.extras || []) {
            const page = `${encodeURI(extra.id)}.html`;
            const isProjectMeta = isProjectMetaExtra(extra);
            const badge = extra.id === "changelog" ? "Changelog" : (isProjectMeta ? "Project" : "Guide");
            pages.set(page, {
              tab: extra.group === "C Runtime" ? "c" : "guides",
              group: extra.group || "",
              isProjectMeta,
              isInternal: false,
              badges: [extra.group === "C Runtime" ? "C Runtime" : badge]
            });
          }

          for (const mod of nodes.modules || []) {
            const page = `${encodeURI(mod.id)}.html`;
            const info = classifyModuleGroup(mod.group);
            const badges = info.libLabel && info.libLabel !== info.langLabel
              ? [info.langLabel, info.libLabel]
              : [info.langLabel];
            pages.set(page, {
              tab: info.tab,
              group: mod.group || "",
              langLabel: info.langLabel,
              libLabel: info.libLabel,
              isProjectMeta: false,
              isInternal: false,
              badges
            });

            for (const ng of mod.nodeGroups || []) {
              const childInfo = childKeyInfo(ng.key);
              for (const child of ng.nodes || []) {
                const ref = `${page}#${encodeURI(child.anchor)}`;
                refs.set(ref, {
                  typeLabel: childInfo.label,
                  isInternal: childInfo.isInternal,
                  deprecated: Boolean(child.deprecated)
                });
              }
            }
          }

          return { pages, refs };
        }

        function wordStarts(text) {
          return String(text || "").toLowerCase().split(/[^a-z0-9]+/).filter(Boolean);
        }

        function makeKeywordData(kw) {
          const rawTokens = String(kw || "").toLowerCase().split(/\s+/).filter(Boolean);
          const compactTokens = rawTokens.map(normCompact).filter(Boolean);
          return { rawTokens, compactTokens };
        }

        let cachedAutocompleteNodes = null;
        let cachedAutocompleteIndex = null;

        function buildAutocompleteIndex(sidebarNodes) {
          const nodes = sidebarNodes || { modules: [], extras: [], tasks: [] };
          const candidates = [];

          for (const extra of nodes.extras || []) {
            const isProjectMeta = isProjectMetaExtra(extra);
            const guideLabel = extra.id === "changelog" ? "changelog" : (isProjectMeta ? "project" : "guide");
            const sections = Array.isArray(extra.avmSections)
              ? extra.avmSections
              : (extra.headers || []).map((h) => ({ id: h.id, anchor: h.anchor, kw: "" }));

            const introSec = sections.find((s) => !s.anchor);
            const introKw = makeKeywordData(introSec ? introSec.kw : "");
            const pageTitle = extra.title || extra.id;
            const pageLink = `${extra.id}.html`;

            candidates.push({
              kind: "guide",
              link: pageLink,
              title: pageTitle,
              titleLower: pageTitle.toLowerCase(),
              titleCompact: normCompact(pageTitle),
              titleBareCompact: normCompact(pageTitle),
              titleWords: wordStarts(pageTitle),
              description: null,
              descLower: "",
              descCompact: "",
              kwRaw: introKw.rawTokens,
              kwCompact: introKw.compactTokens,
              labels: [{ text: guideLabel, cls: isProjectMeta ? "" : "avm-label-guide" }],
              isGuide: !isProjectMeta,
              isProjectMeta,
              isInternal: false,
              deprecated: false
            });

            for (const sec of sections) {
              if (!sec.anchor || !sec.id) continue;
              const secKw = makeKeywordData(sec.kw);
              const descLower = pageTitle.toLowerCase();
              candidates.push({
                kind: "guide-section",
                link: `${extra.id}.html#${sec.anchor}`,
                title: sec.id,
                titleLower: sec.id.toLowerCase(),
                titleCompact: normCompact(sec.id),
                titleBareCompact: normCompact(sec.id),
                titleWords: wordStarts(sec.id),
                description: pageTitle,
                descLower,
                descCompact: normCompact(pageTitle),
                kwRaw: secKw.rawTokens,
                kwCompact: secKw.compactTokens,
                labels: [{ text: guideLabel, cls: isProjectMeta ? "" : "avm-label-guide" }],
                isGuide: !isProjectMeta,
                isProjectMeta,
                isInternal: false,
                deprecated: false
              });
            }
          }

          for (const mod of nodes.modules || []) {
            const info = classifyModuleGroup(mod.group);
            const displayTitle = mod.title || mod.id;
            const nestedTitle = mod.nested_title || "";
            const modLink = `${mod.id}.html`;
            const modLabels = [{ text: info.langLabel, cls: "avm-label-lang" }];
            if (info.libLabel && info.libLabel !== info.langLabel) {
              modLabels.push({ text: info.libLabel, cls: "" });
            } else {
              modLabels.push({ text: "module", cls: "" });
            }

            const modKw = makeKeywordData(
              [info.libLabel, mod.id].join(" ").replace(/[-_]/g, " ") + " " + info.libLabel + " " + mod.id
            );

            candidates.push({
              kind: "module",
              link: modLink,
              title: displayTitle,
              titleLower: displayTitle.toLowerCase(),
              titleCompact: normCompact(displayTitle),
              titleBareCompact: nestedTitle ? normCompact(nestedTitle) : normCompact(displayTitle),
              titleWords: wordStarts(displayTitle + " " + nestedTitle),
              description: null,
              descLower: "",
              descCompact: "",
              kwRaw: modKw.rawTokens,
              kwCompact: modKw.compactTokens,
              labels: modLabels,
              isGuide: false,
              isProjectMeta: false,
              isInternal: false,
              deprecated: Boolean(mod.deprecated)
            });

            for (const sec of mod.sections || []) {
              if (!sec.id) continue;
              candidates.push({
                kind: "module-section",
                link: `${modLink}#${sec.anchor}`,
                title: sec.id,
                titleLower: sec.id.toLowerCase(),
                titleCompact: normCompact(sec.id),
                titleBareCompact: normCompact(sec.id),
                titleWords: wordStarts(sec.id),
                description: displayTitle,
                descLower: displayTitle.toLowerCase(),
                descCompact: normCompact(displayTitle),
                kwRaw: [],
                kwCompact: [],
                labels: [{ text: info.langLabel, cls: "avm-label-lang" }, { text: "section", cls: "" }],
                isGuide: false,
                isProjectMeta: false,
                isInternal: false,
                deprecated: false
              });
            }

            for (const ng of mod.nodeGroups || []) {
              const ci = childKeyInfo(ng.key);
              const parentCompact = normCompact(mod.id) + " " + normCompact(displayTitle);
              for (const child of ng.nodes || []) {
                const cid = child.id || "";
                const bare = cid.replace(/\/\d+$/, "");
                candidates.push({
                  kind: "child",
                  link: `${modLink}#${child.anchor}`,
                  title: cid,
                  titleLower: cid.toLowerCase(),
                  titleCompact: normCompact(cid),
                  titleBareCompact: normCompact(bare),
                  titleWords: wordStarts(bare),
                  description: displayTitle,
                  descLower: displayTitle.toLowerCase(),
                  descCompact: parentCompact,
                  parentCompactOnly: normCompact(displayTitle),
                  parentIdCompact: normCompact(mod.id),
                  kwRaw: [],
                  kwCompact: [],
                  labels: [
                    ...modLabels,
                    { text: ci.label, cls: ci.isInternal ? "avm-label-internal" : "" }
                  ],
                  isGuide: false,
                  isProjectMeta: false,
                  isInternal: ci.isInternal,
                  deprecated: Boolean(child.deprecated)
                });
              }
            }
          }

          return candidates;
        }

        function getAutocompleteIndex(sidebarNodes) {
          if (cachedAutocompleteNodes === sidebarNodes && cachedAutocompleteIndex) {
            return cachedAutocompleteIndex;
          }
          cachedAutocompleteNodes = sidebarNodes;
          cachedAutocompleteIndex = buildAutocompleteIndex(sidebarNodes);
          return cachedAutocompleteIndex;
        }

        function scoreTitleMatch(cand, termLower, termCompact) {
          if (!termCompact) return 0;
          if (cand.titleCompact === termCompact || cand.titleBareCompact === termCompact) {
            return 140;
          }
          const ratio = Math.min(1, termCompact.length / Math.max(1, cand.titleCompact.length));
          if (cand.titleLower.startsWith(termLower) || cand.titleCompact.startsWith(termCompact)) {
            return 110 + 25 * ratio;
          }
          if (cand.titleWords.some((w) => w.startsWith(termLower) || w.startsWith(termCompact))) {
            return 90 + 20 * ratio;
          }
          if (cand.titleLower.includes(termLower) || cand.titleCompact.includes(termCompact)) {
            return 65 + 15 * ratio;
          }
          return 0;
        }

        function keywordMatchesTerm(cand, termLower, termCompact) {
          if (!cand.kwCompact.length) return 0;
          let exact = false;
          let hits = 0;
          for (let i = 0; i < cand.kwCompact.length; i++) {
            const kc = cand.kwCompact[i];
            const kr = cand.kwRaw[i];
            if (kc === termCompact || kr === termLower) {
              exact = true;
              hits += 1;
            } else if (kc.startsWith(termCompact) || kr.startsWith(termLower)) {
              hits += 1;
            }
          }
          if (hits === 0) return 0;
          return 52 + (exact ? 12 : 0) + Math.min(4, hits - 1) * 4;
        }

        function categoryAdjustment(cand, viaTitle) {
          let adj = 0;
          if (cand.kind === "module") adj += 18;
          else if ((cand.kind === "guide" || cand.kind === "guide-section") && !cand.isProjectMeta) {
            adj += viaTitle ? 16 : 0;
          } else if (cand.kind === "child" && !cand.isInternal) adj += 4;
          else if (cand.kind === "module-section") adj += 4;

          if (cand.isProjectMeta) adj -= 22;
          if (cand.isInternal) adj -= 28;
          if (cand.deprecated) adj -= 10;
          return adj;
        }

        function getAutocompleteSuggestions(query, sidebarNodes, explicitLimit) {
          const rawLimit = explicitLimit || window.autocompleteLimit || DEFAULT_LIMIT;
          const limit = Math.max(14, rawLimit);
          const trimmed = String(query || "").trim();
          if (!trimmed) return [];

          const index = getAutocompleteIndex(sidebarNodes || window.sidebarNodes);
          const terms = splitQueryTerms(trimmed);
          const termsLower = terms.map((t) => t.toLowerCase());
          const termsCompact = terms.map(normCompact);
          const qLower = trimmed.toLowerCase();
          const qCompact = normCompact(trimmed);

          const qualMatch = terms.length === 1 ? trimmed.match(/^([^\s:.]+)([:.])([^\s]*)$/) : null;
          const qualModCompact = qualMatch ? normCompact(qualMatch[1]) : "";
          const qualFunLower = qualMatch ? qualMatch[3].toLowerCase() : "";
          const qualFunCompact = qualMatch ? normCompact(qualMatch[3]) : "";

          const scored = [];

          for (const cand of index) {
            let best = -1;
            let viaTitle = false;
            let highlightTerms = terms;

            if (qualMatch && cand.kind === "child") {
              const parentHit =
                cand.parentCompactOnly === qualModCompact ||
                cand.parentIdCompact === qualModCompact ||
                cand.parentCompactOnly.startsWith(qualModCompact) ||
                cand.parentIdCompact.startsWith(qualModCompact) ||
                cand.descCompact.includes(qualModCompact);

              if (parentHit) {
                const exactParentBonus =
                  cand.parentCompactOnly === qualModCompact || cand.parentIdCompact === qualModCompact ? 15 : 0;
                if (!qualFunCompact) {
                  best = 88 + exactParentBonus + categoryAdjustment(cand, true);
                  viaTitle = true;
                  highlightTerms = [];
                } else {
                  const childScore = scoreTitleMatch(cand, qualFunLower, qualFunCompact);
                  if (childScore > 0) {
                    best = childScore + exactParentBonus + categoryAdjustment(cand, true);
                    viaTitle = true;
                    highlightTerms = [qualMatch[3]];
                  }
                }
              }
            }

            if (best < 0) {
              if (terms.length === 1) {
                const ts = scoreTitleMatch(cand, termsLower[0], termsCompact[0]);
                if (ts > 0) {
                  best = ts + categoryAdjustment(cand, true);
                  viaTitle = true;
                } else if (cand.kind === "guide" || cand.kind === "guide-section") {
                  const km = keywordMatchesTerm(cand, termsLower[0], termsCompact[0]);
                  if (km > 0) {
                    best = km + categoryAdjustment(cand, false);
                  } else if (cand.descLower && (cand.descLower.includes(termsLower[0]) || cand.descCompact.includes(termsCompact[0]))) {
                    best = 46 + categoryAdjustment(cand, false);
                  }
                }
              } else {
                const wholeTitleScore = scoreTitleMatch(cand, qLower, qCompact);
                if (wholeTitleScore > 0) {
                  best = wholeTitleScore + categoryAdjustment(cand, true);
                  viaTitle = true;
                } else if (cand.kind === "child") {
                  let allMatch = true;
                  let hasTitleTerm = false;
                  let sum = 0;
                  for (let i = 0; i < terms.length; i++) {
                    const ts = scoreTitleMatch(cand, termsLower[i], termsCompact[i]);
                    if (ts > 0) {
                      hasTitleTerm = true;
                      sum += ts;
                    } else if (cand.descLower.includes(termsLower[i]) || cand.descCompact.includes(termsCompact[i])) {
                      sum += 65;
                    } else {
                      allMatch = false;
                      break;
                    }
                  }
                  if (allMatch && hasTitleTerm) {
                    best = (sum / terms.length) + 12 + categoryAdjustment(cand, true);
                    viaTitle = true;
                  }
                } else {
                  let allMatch = true;
                  let titleHits = 0;
                  let exactKwHits = 0;
                  let sum = 0;
                  for (let i = 0; i < terms.length; i++) {
                    const ts = scoreTitleMatch(cand, termsLower[i], termsCompact[i]);
                    if (ts > 0) {
                      titleHits += 1;
                      sum += ts;
                    } else if (cand.descLower && (cand.descLower.includes(termsLower[i]) || cand.descCompact.includes(termsCompact[i]))) {
                      sum += 55;
                    } else {
                      const km = keywordMatchesTerm(cand, termsLower[i], termsCompact[i]);
                      if (km > 0) {
                        if (km >= 64) exactKwHits += 1;
                        sum += km;
                      } else {
                        allMatch = false;
                        break;
                      }
                    }
                  }
                  if (allMatch) {
                    best = (sum / terms.length) + (titleHits > 0 ? 10 : 0) + exactKwHits * 4 + categoryAdjustment(cand, titleHits > 0);
                    viaTitle = titleHits > 0;
                  }
                }
              }
            }

            if (best > 0) {
              scored.push({ cand, score: best, highlightTerms });
            }
          }

          scored.sort((a, b) => {
            if (b.score !== a.score) return b.score - a.score;
            if (a.cand.title.length !== b.cand.title.length) return a.cand.title.length - b.cand.title.length;
            return a.cand.link.localeCompare(b.cand.link);
          });

          const deduped = [];
          const seenLinks = new Set();
          for (const entry of scored) {
            if (seenLinks.has(entry.cand.link)) continue;
            seenLinks.add(entry.cand.link);
            deduped.push(entry);
          }

          const top = deduped.slice(0, limit);
          const promotedGuides = deduped
            .filter((e) => e.cand.isGuide && e.score >= 40)
            .slice(0, 3);

          if (promotedGuides.length > 0) {
            const headLimit = Math.min(6, limit);
            const headLinks = new Set(top.slice(0, headLimit).map((e) => e.cand.link));
            const toInsert = promotedGuides.filter((e) => !headLinks.has(e.cand.link));

            if (toInsert.length > 0) {
              const moveLinks = new Set(toInsert.map((e) => e.cand.link));
              const kept = top.filter((e) => !moveLinks.has(e.cand.link));
              while (kept.length + toInsert.length > limit) {
                let dropIdx = -1;
                for (let i = kept.length - 1; i >= 0; i--) {
                  if (!kept[i].cand.isGuide) {
                    dropIdx = i;
                    break;
                  }
                }
                if (dropIdx >= 0) kept.splice(dropIdx, 1);
                else kept.pop();
              }
              let anchorPos = 0;
              while (anchorPos < kept.length && anchorPos < 4 && (kept[anchorPos].score >= 135 || kept[anchorPos].cand.isGuide)) {
                anchorPos += 1;
              }
              kept.splice(anchorPos, 0, ...toInsert);
              top.splice(0, top.length, ...kept);
            }
          }

          return top.map(({ cand, score, highlightTerms }) => ({
            link: cand.link,
            rawTitle: cand.title,
            titleHtml: highlightText(cand.title, highlightTerms),
            descriptionHtml: cand.description ? highlightText(cand.description, highlightTerms) : null,
            description: cand.description,
            labels: cand.labels,
            deprecated: cand.deprecated,
            isGuide: cand.isGuide,
            kind: cand.kind,
            score
          }));
        }

        function stripMarkdownForSearch(md) {
          return String(md || "")
            .replace(/<[^>]+>/g, " ")
            .replace(/\[([^\]]+)\]\([^)]*\)/g, "$1")
            .replace(/`+/g, "")
            .replace(/^\s{0,3}#{1,6}\s+/gm, "")
            .replace(/^\s*>\s?/gm, "")
            .replace(/[*_~]{1,3}/g, "")
            .replace(/\s+/g, " ")
            .trim();
        }

        let cachedSearchDataRef = null;
        let cachedSearchSidebarRef = null;
        let cachedPreparedItems = null;

        function prepareSearchItems(searchItems, sidebarNodes) {
          if (
            cachedSearchDataRef === searchItems &&
            cachedSearchSidebarRef === sidebarNodes &&
            cachedPreparedItems
          ) {
            return cachedPreparedItems;
          }

          const meta = buildSidebarMeta(sidebarNodes);
          const prepared = (searchItems || []).map((item) => {
            const ref = String(item.ref || "");
            const page = ref.split("#")[0];
            const pageMeta = meta.pages.get(page);
            const refMeta = meta.refs.get(ref);
            const title = String(item.title || "");
            const bareName = title.includes(".") && title.includes("/")
              ? title.slice(title.indexOf(".") + 1).replace(/\/\d+$/, "")
              : title;
            const rawDoc = String(item.doc || "");
            const docLower = rawDoc.toLowerCase();
            const docCompact = docLower.replace(/[-_./:\s`]+/g, "");

            let tab = pageMeta ? pageMeta.tab : "erlang";
            if (!pageMeta && item.type === "extras") tab = "guides";

            const isProjectMeta = pageMeta ? pageMeta.isProjectMeta : false;
            const isInternal = refMeta ? refMeta.isInternal : false;
            const typeLabel = refMeta ? refMeta.typeLabel : (item.type === "extras" ? "guide" : String(item.type || "item"));
            const badges = pageMeta
              ? pageMeta.badges
              : [item.type === "extras" ? "Guide" : String(item.type || "Doc")];

            return {
              item,
              ref,
              title,
              titleLower: title.toLowerCase(),
              titleCompact: normCompact(title),
              bareNameCompact: normCompact(bareName),
              titleWords: wordStarts(title),
              rawDoc,
              docLower,
              docCompact,
              type: String(item.type || ""),
              typeLabel,
              tab,
              isProjectMeta,
              isInternal,
              badges
            };
          });

          cachedSearchDataRef = searchItems;
          cachedSearchSidebarRef = sidebarNodes;
          cachedPreparedItems = prepared;
          return prepared;
        }

        function parseFullTextQuery(rawQuery) {
          const clauses = [];
          const regex = /"([^"]+)"|(\S+)/g;
          let m;
          while ((m = regex.exec(String(rawQuery || ""))) !== null) {
            const isQuoted = typeof m[1] === "string";
            let token = isQuoted ? m[1].trim() : m[2];
            if (!token) continue;

            let mode = "normal";
            if (!isQuoted && token.startsWith("-")) {
              mode = "exclude";
              token = token.slice(1);
            } else if (!isQuoted && token.startsWith("+")) {
              mode = "require";
              token = token.slice(1);
            }
            if (!token) continue;

            let field = null;
            if (!isQuoted) {
              const fm = token.match(/^(title|doc|type|lang):(.+)$/i);
              if (fm) {
                field = fm[1].toLowerCase();
                token = fm[2];
                if (mode === "normal" && (field === "lang" || field === "type")) mode = "require";
              }
            }

            if (!isQuoted) {
              token = token.replace(/^\*+|\*+$/g, "");
            }
            if (!token) continue;

            clauses.push({
              mode,
              field,
              isQuoted,
              raw: token,
              lower: token.toLowerCase(),
              compact: isQuoted ? null : normCompact(token)
            });
          }
          return clauses;
        }

        function normalizeLangFilter(val) {
          const v = String(val || "").toLowerCase();
          if (v === "guide" || v === "guides" || v === "extra" || v === "extras") return "guides";
          if (v === "erl" || v === "erlang") return "erlang";
          if (v === "ex" || v === "elixir") return "elixir";
          if (v === "c" || v === "libatomvm") return "c";
          return v;
        }

        function countOccurrences(haystack, needle, cap) {
          let count = 0;
          let idx = 0;
          while (count < cap) {
            const found = haystack.indexOf(needle, idx);
            if (found < 0) break;
            count += 1;
            idx = found + needle.length;
          }
          return count;
        }

        function scoreClauseOnEntry(entry, clause) {
          if (clause.field === "lang") {
            const want = normalizeLangFilter(clause.lower);
            return entry.tab === want ? { matched: true, score: 15, titleHit: false } : { matched: false, score: 0, titleHit: false };
          }
          if (clause.field === "type") {
            const matched =
              entry.type.toLowerCase().includes(clause.lower) ||
              entry.typeLabel.toLowerCase().includes(clause.lower);
            return matched ? { matched: true, score: 15, titleHit: false } : { matched: false, score: 0, titleHit: false };
          }

          let titleScore = 0;
          if (clause.field !== "doc") {
            if (clause.compact && (entry.titleCompact === clause.compact || entry.bareNameCompact === clause.compact)) {
              titleScore = 220;
            } else if (entry.titleLower.startsWith(clause.lower) || (clause.compact && entry.titleCompact.startsWith(clause.compact))) {
              titleScore = 140;
            } else if (entry.titleWords.some((w) => w.startsWith(clause.lower) || (clause.compact && w.startsWith(clause.compact)))) {
              titleScore = 110;
            } else if (entry.titleLower.includes(clause.lower) || (clause.compact && entry.titleCompact.includes(clause.compact))) {
              titleScore = 80;
            }
          }

          let docScore = 0;
          if (clause.field !== "title") {
            const rawIdx = entry.docLower.indexOf(clause.lower);
            if (rawIdx >= 0) {
              const beforeChar = rawIdx === 0 ? " " : entry.docLower[rawIdx - 1];
              const isWordStart = !/[a-z0-9]/.test(beforeChar);
              const occ = countOccurrences(entry.docLower, clause.lower, 5);
              docScore = (isWordStart ? 32 : 18) + Math.max(0, occ - 1) * 4;
            } else if (clause.compact && clause.compact.length >= 2 && entry.docCompact.includes(clause.compact)) {
              docScore = 22;
            }
          }

          if (titleScore === 0 && docScore === 0) {
            return { matched: false, score: 0, titleHit: false };
          }

          return { matched: true, score: titleScore + docScore, titleHit: titleScore > 0 };
        }

        function generateSnippet(docClean, positiveTerms) {
          if (!docClean) return "";
          const radius = 120;
          let firstPos = -1;

          for (const term of positiveTerms) {
            const rx = buildFlexRegex(term);
            if (!rx) continue;
            rx.lastIndex = 0;
            const m = rx.exec(docClean);
            if (m && (firstPos < 0 || m.index < firstPos)) {
              firstPos = m.index;
            }
          }

          let start = firstPos > radius ? firstPos - radius : 0;
          if (start > 0) {
            const space = docClean.indexOf(" ", start);
            if (space >= 0 && space < start + 25) start = space + 1;
          }
          let end = Math.min(docClean.length, start + 280);
          if (end < docClean.length) {
            const space = docClean.lastIndexOf(" ", end);
            if (space > start + 140) end = space;
          }

          let slice = docClean.slice(start, end);
          let html = highlightText(slice, positiveTerms);
          if (start > 0) html = "&hellip; " + html;
          if (end < docClean.length) html = html + " &hellip;";
          return html;
        }

        function runFullTextSearch(query, searchItems, sidebarNodes) {
          const clauses = parseFullTextQuery(query);
          if (clauses.length === 0) {
            return { results: [], counts: { all: 0, guides: 0, erlang: 0, elixir: 0, c: 0 }, usedOrFallback: false };
          }

          const prepared = prepareSearchItems(searchItems, sidebarNodes);
          const excludes = clauses.filter((c) => c.mode === "exclude");
          const requires = clauses.filter((c) => c.mode === "require");
          const normals = clauses.filter((c) => c.mode === "normal");
          const highlightTerms = clauses
            .filter((c) => c.mode !== "exclude" && c.field !== "lang" && c.field !== "type")
            .map((c) => c.raw);

          function evaluate(requireAllNormals) {
            const matches = [];
            for (const entry of prepared) {
              let excluded = false;
              for (const ex of excludes) {
                if (scoreClauseOnEntry(entry, ex).matched) {
                  excluded = true;
                  break;
                }
              }
              if (excluded) continue;

              let totalScore = 0;
              let anyTitleHit = false;
              let failedRequired = false;

              for (const req of requires) {
                const res = scoreClauseOnEntry(entry, req);
                if (!res.matched) {
                  failedRequired = true;
                  break;
                }
                totalScore += res.score;
                if (res.titleHit) anyTitleHit = true;
              }
              if (failedRequired) continue;

              let normalMatchedCount = 0;
              for (const norm of normals) {
                const res = scoreClauseOnEntry(entry, norm);
                if (res.matched) {
                  normalMatchedCount += 1;
                  totalScore += res.score;
                  if (res.titleHit) anyTitleHit = true;
                } else if (requireAllNormals) {
                  normalMatchedCount = -1;
                  break;
                }
              }

              if (normals.length > 0) {
                if (requireAllNormals && normalMatchedCount !== normals.length) continue;
                if (!requireAllNormals && normalMatchedCount === 0) continue;
                if (!requireAllNormals && normals.length > 1) {
                  totalScore += normalMatchedCount * 15;
                }
              }

              if (totalScore <= 0 && requires.length === 0) continue;

              const isTopLevelGuide = entry.tab === "guides" && !entry.isProjectMeta;
              const isTopLevelMod = ["module", "behaviour", "protocol", "exception"].includes(entry.type);

              if (isTopLevelGuide || isTopLevelMod) {
                totalScore += anyTitleHit ? 65 : 28;
              } else if (!entry.isInternal && !entry.isProjectMeta) {
                totalScore += 5;
              }

              if (entry.isProjectMeta) totalScore -= 25;
              if (entry.isInternal) totalScore -= 32;

              matches.push({ entry, score: totalScore });
            }
            return matches;
          }

          let usedOrFallback = false;
          let matched = evaluate(true);
          if (matched.length === 0 && normals.length > 1) {
            matched = evaluate(false);
            usedOrFallback = true;
          }

          matched.sort((a, b) => {
            if (b.score !== a.score) return b.score - a.score;
            return a.entry.title.length - b.entry.title.length;
          });

          const counts = { all: matched.length, guides: 0, erlang: 0, elixir: 0, c: 0 };
          const results = matched.map(({ entry, score }) => {
            if (counts[entry.tab] !== undefined) counts[entry.tab] += 1;
            return {
              ref: entry.ref,
              title: entry.title,
              titleHtml: highlightText(entry.title, highlightTerms),
              type: entry.typeLabel,
              tab: entry.tab,
              badges: entry.badges,
              excerptHtml: generateSnippet(stripMarkdownForSearch(entry.rawDoc), highlightTerms),
              score
            };
          });

          return { results, counts, usedOrFallback };
        }

        // === Sidebar autocomplete UI ===

        const acState = {
          suggestions: [],
          selectedIdx: -1
        };

        function getSearchEls() {
          return {
            input: document.querySelector("form.search-bar input"),
            container: document.querySelector(".autocomplete"),
            closeBtn: document.querySelector("form.search-bar .search-close-button")
          };
        }

        function showAutocomplete() {
          const { container } = getSearchEls();
          if (container) container.classList.add("shown");
        }

        function hideAutocomplete() {
          document.body.classList.remove("search-focused");
          const { container } = getSearchEls();
          if (container) container.classList.remove("shown");
        }

        function clearSearchInput() {
          const { input } = getSearchEls();
          if (input) input.value = "";
        }

        function setSelection(idx) {
          acState.selectedIdx = idx;
          const prev = document.querySelector(".autocomplete-suggestion.selected");
          if (prev) prev.classList.remove("selected");
          const next = document.querySelector(`.autocomplete-suggestion[data-index="${idx}"]`);
          if (next) {
            next.classList.add("selected");
            next.scrollIntoView({ block: "nearest" });
          } else {
            const list = document.querySelector(".autocomplete-suggestions");
            if (list) list.scrollTop = 0;
          }
        }

        function moveSelection(offset) {
          const len = acState.suggestions.length + 1;
          const next = ((acState.selectedIdx + offset + 1 + len) % len) - 1;
          setSelection(next);
        }

        function renderAutocomplete(term, suggestions) {
          const { container } = getSearchEls();
          if (!container) return;

          const countText = suggestions.length > 0
            ? "Autocompletion results within this project"
            : "No autocompletion results within this project";
          const searchHref = searchUrl(term);

          const itemsHtml = suggestions.map((s, idx) => {
            const descHtml = s.descriptionHtml
              ? `<span class="separator" aria-hidden="true"> · </span><span class="description">${s.descriptionHtml}</span>`
              : "";
            const depHtml = s.deprecated ? `<span class="label deprecated">deprecated</span>` : "";
            const labelsHtml = s.labels
              .map((l) => `<span class="label ${escapeHtml(l.cls || "")}">${escapeHtml(l.text)}</span>`)
              .join("");
            const headerAttr = s.isGuide ? "" : ' translate="no"';
            return `<a href="${escapeHtml(s.link)}" class="autocomplete-suggestion" data-index="${idx}" tabindex="-1"><span class="header"${headerAttr}>${s.titleHtml}</span>${descHtml}${depHtml}${labelsHtml}</a>`;
          }).join("");

          container.innerHTML =
            `<div class="triangle"></div>` +
            `<div class="autocomplete-container">` +
            `<div class="autocomplete-suggestions">` +
            `<div class="autocomplete-results">` +
            `<span class="query">${countText}</span>` +
            `<a href="${escapeHtml(searchHref)}" class="press-return">Press <span class="bold">RETURN</span> for full-text search</a>` +
            `</div>` +
            `<div>${itemsHtml}</div>` +
            `</div></div>`;
        }

        function updateAutocomplete(term) {
          const val = String(term || "");
          if (!val.trim()) {
            acState.suggestions = [];
            acState.selectedIdx = -1;
            const { container } = getSearchEls();
            if (container) container.classList.remove("shown");
            return;
          }

          const nodes = document.getElementById("avm-search")?.searchNodes ||
            (inRuntime() ? window.runtimeSidebarNodes : window.applicationSidebarNodes) || window.sidebarNodes;
          acState.suggestions = getAutocompleteSuggestions(val, nodes);
          acState.selectedIdx = -1;
          renderAutocomplete(val, acState.suggestions);
          showAutocomplete();
        }

        function navigateTo(url, newTab) {
          const anchor = document.createElement("a");
          anchor.setAttribute("href", url);
          anchor.setAttribute("target", newTab ? "_blank" : "_self");
          document.body.appendChild(anchor);
          anchor.click();
          anchor.remove();
        }

        function inRuntime() {
          // On mobile ExDoc builds the tabs only when the menu opens.
          return document.getElementById("c-list-tab-button")?.hasAttribute("aria-selected") ?? Boolean(window.applicationSidebarNodes);
        }

        function searchUrl(query) {
          const scope = document.getElementById("avm-search")?.dataset.filter;
          const filter = scope || (inRuntime() ? "c" : "app");
          const suffix = filter === "app" ? "" : "&filter=" + filter;
          return `search.html?q=${encodeURIComponent(query)}${suffix}`;
        }

        function handleSubmit(event, input) {
          event.preventDefault();
          event.stopImmediatePropagation();
          const newTab = Boolean(event.shiftKey || event.ctrlKey || event.metaKey);
          const selected = acState.selectedIdx >= 0 ? acState.suggestions[acState.selectedIdx] : null;
          const targetUrl = selected
            ? selected.link
            : searchUrl(input.value);

          navigateTo(targetUrl, newTab);
          if (!newTab) {
            clearSearchInput();
            hideAutocomplete();
          }
        }

        function bindAutocomplete() {
          const { input, container, closeBtn } = getSearchEls();
          if (!input || input.dataset.avmSearchBound === "1") return;
          input.dataset.avmSearchBound = "1";

          const appleOS = /(Macintosh|iPhone|iPad|iPod)/.test(window.navigator.userAgent);

          input.addEventListener("keydown", (event) => {
            if (event.key === "Escape") {
              event.preventDefault();
              event.stopImmediatePropagation();
              clearSearchInput();
              hideAutocomplete();
              input.blur();
            } else if (event.key === "Enter") {
              handleSubmit(event, input);
            } else if (event.key === "ArrowUp" || (appleOS && event.ctrlKey && event.key === "p")) {
              event.preventDefault();
              moveSelection(-1);
            } else if (event.key === "ArrowDown" || (appleOS && event.ctrlKey && event.key === "n")) {
              event.preventDefault();
              moveSelection(1);
            }
          });

          input.addEventListener("input", (event) => {
            updateAutocomplete(event.target.value);
          });

          input.addEventListener("focus", (event) => {
            if (!document.body.classList.contains("search-focused")) {
              document.body.classList.add("search-focused");
            }
            if (event.target.value && event.target.value.trim()) {
              updateAutocomplete(event.target.value);
            }
          });

          input.addEventListener("blur", (event) => {
            const list = document.querySelector(".autocomplete-suggestions");
            if (event.relatedTarget && list && list.contains(event.relatedTarget)) {
              setTimeout(() => {
                if (container && container.classList.contains("shown")) {
                  input.focus();
                }
              }, 300);
              return;
            }
            hideAutocomplete();
          });

          if (container) {
            container.addEventListener("click", (event) => {
              const newTab = Boolean(event.shiftKey || event.ctrlKey || event.metaKey);
              if (newTab) {
                input.focus();
              } else {
                clearSearchInput();
                hideAutocomplete();
              }
            });
          }

          if (closeBtn) {
            closeBtn.addEventListener("click", () => {
              clearSearchInput();
              hideAutocomplete();
              input.blur();
            });
          }
        }

        // === Full-text search page UI (#avm-search) ===

        const indexes = new Map();
        function loadIndex(src, name) {
          if (indexes.has(src)) return indexes.get(src);
          const loading = new Promise((resolve, reject) => {
            const script = document.createElement("script");
            script.src = src;
            script.onload = () => {
              resolve(window[name]);
              if (name === "searchData") window.searchData = { items: [] };
            };
            script.onerror = () => {
              indexes.delete(src);
              reject(new Error("Could not load " + src));
            };
            document.head.appendChild(script);
          });
          indexes.set(src, loading);
          return loading;
        }

        async function searchScope(host, query, filter) {
          const data = host.dataset;
          data.filter = filter;
          try {
            const runtime = filter === "c" || filter === "all";
            const [app, c, nodes] = await Promise.all([
              filter !== "c" && loadIndex(data.searchDataSrc, "searchData"),
              runtime && loadIndex(data.runtimeSearch, "runtimeSearchData"),
              runtime && loadIndex(data.runtimeSidebar, "runtimeSidebarNodes")
            ]);
            if (data.filter !== filter) return;
            let items = app ? app.items : c.items;
            let sidebar = app ? window.sidebarNodes : nodes;
            if (filter === "all") {
              items = items.concat(c.items);
              sidebar = { modules: sidebar.modules.concat(nodes.modules), extras: sidebar.extras.concat(nodes.extras) };
            }
            host.searchNodes = sidebar;
            const outcome = runFullTextSearch(query, items, sidebar);
            renderSearchPage(host, query, outcome, filter, PAGE_RESULT_LIMIT);
          } catch (err) {
            if (data.filter === filter) host.innerHTML = `<h1>Search error</h1><p>${escapeHtml(err.message)}</p>`;
          }
        }

        function renderSearchPage(hostEl, query, outcome, filter, shownLimit) {
          const limit = shownLimit || PAGE_RESULT_LIMIT;
          const withC = Boolean(hostEl.dataset.runtimeSearch);

          if (!String(query || "").trim()) {
            hostEl.innerHTML =
              `<h1>Search documentation</h1>` +
              `<p>Search application guides, Erlang and Elixir.${withC ? " Choose C Runtime or All to include runtime documentation." : ""}</p>` +
              `<p>Search tips:</p>` +
              `<ul>` +
              `<li>Separators like <code>-</code>, <code>_</code>, and <code>:</code> are handled automatically (e.g. <code>espnow</code> finds both <code>espnow</code> and <code>ESP-NOW</code>)</li>` +
              `<li>Use <code>"..."</code> for exact phrases, <code>-word</code> to exclude, <code>+word</code> to require</li>` +
              `<li>Filter by field with <code>title:word</code>, <code>doc:word</code>, or <code>lang:guides|erlang|elixir${withC ? "|c" : ""}</code></li>` +
              `</ul>`;
            return;
          }

          const { results, counts, usedOrFallback } = outcome;
          const filtered = filter === "all" || filter === "app" ? results : results.filter((r) => r.tab === filter);
          const visible = filtered.slice(0, limit);

          const tabs = [
            { key: "app", label: withC ? "Applications" : "All", count: filter === "c" ? null : counts.all - counts.c },
            { key: "guides", label: "Guides", count: filter === "c" ? null : counts.guides },
            { key: "erlang", label: "Erlang", count: filter === "c" ? null : counts.erlang },
            { key: "elixir", label: "Elixir", count: filter === "c" ? null : counts.elixir },
          ];
          if (withC) tabs.push(
            { key: "c", label: "C Runtime", count: filter === "c" || filter === "all" ? counts.c : null },
            { key: "all", label: "All", count: filter === "all" ? counts.all : null }
          );

          const pillsHtml = tabs.map((t) => {
            const pressed = t.key === filter ? "true" : "false";
            const emptyCls = t.count === 0 ? " avm-filter-empty" : "";
            const count = t.count === null ? "" : ` (${t.count})`;
            return `<button type="button" class="avm-filter-pill${emptyCls}" data-avm-filter="${t.key}" aria-pressed="${pressed}">${escapeHtml(t.label)}${count}</button>`;
          }).join("");

          const metaText = usedOrFallback
            ? `No pages matched all words; showing ${filtered.length} result${filtered.length === 1 ? "" : "s"} matching any word.`
            : `${filtered.length} result${filtered.length === 1 ? "" : "s"}`;

          const listHtml = visible.length > 0
            ? visible.map((r) => {
                const badgesHtml = r.badges.map((b, idx) => {
                  const cls = r.tab === "guides" && idx === 0 && b === "Guide" ? " avm-badge-guide" : "";
                  return `<span class="avm-result-badge${cls}">${escapeHtml(b)}</span>`;
                }).join("");
                const excerpt = r.excerptHtml ? `<p class="result-elem">${r.excerptHtml}</p>` : "";
                return (
                  `<div class="result">` +
                  `<h2 class="result-id">` +
                  `<a href="${escapeHtml(r.ref)}"><span>${r.titleHtml}</span> <small>(${escapeHtml(r.type)})</small></a>` +
                  `<span class="avm-result-badges">${badgesHtml}</span>` +
                  `</h2>` +
                  `${excerpt}` +
                  `</div>`
                );
              }).join("")
            : `<p>No results in this category for <em>${escapeHtml(query)}</em>.</p>`;

          const moreBtn = filtered.length > limit
            ? `<button type="button" class="avm-show-more">Show all ${filtered.length} results</button>`
            : "";

          hostEl.innerHTML =
            `<h1>Search results for <em>${escapeHtml(query)}</em></h1>` +
            `<p class="avm-search-meta">${metaText}</p>` +
            `<div class="avm-search-filters">${pillsHtml}</div>` +
            `${listHtml}` +
            `${moreBtn}`;

          hostEl.querySelectorAll(".avm-filter-pill").forEach((btn) => {
            btn.addEventListener("click", () => {
              const nextFilter = btn.dataset.avmFilter;
              try {
                const url = new URL(window.location.href);
                url.searchParams.set("filter", nextFilter);
                window.history.replaceState({}, "", url.toString());
              } catch (_err) {
                // ignore history errors on restricted origins
              }
              searchScope(hostEl, query, nextFilter);
            });
          });

          const showMoreEl = hostEl.querySelector(".avm-show-more");
          if (showMoreEl) {
            showMoreEl.addEventListener("click", () => {
              renderSearchPage(hostEl, query, outcome, filter, filtered.length);
            });
          }
        }

        function initSearchPage() {
          const hostEl = document.getElementById("avm-search");
          if (!hostEl) return;

          const params = new URLSearchParams(window.location.search);
          const query = params.get("q") || "";
          const explicitC = parseFullTextQuery(query).some(c => c.field === "lang" && c.mode !== "exclude" && normalizeLangFilter(c.lower) === "c");
          const selected = params.get("filter");
          const filters = ["app", "guides", "erlang", "elixir"];
          if (hostEl.dataset.runtimeSearch) filters.push("c", "all");
          const activeFilter = filters.includes(selected) ? selected : (explicitC && hostEl.dataset.runtimeSearch ? "c" : "app");
          const { input } = getSearchEls();
          if (input && query) input.value = query;

          if (!query.trim()) {
            renderSearchPage(hostEl, "", { results: [], counts: { all: 0, guides: 0, erlang: 0, elixir: 0, c: 0 }, usedOrFallback: false }, activeFilter);
            return;
          }

          searchScope(hostEl, query, activeFilter);
        }

        function onLoaded() {
          bindAutocomplete();
          initSearchPage();
        }

        window.__avmSearchEngine = {
          normCompact,
          buildFlexRegex,
          highlightText,
          getAutocompleteSuggestions,
          runFullTextSearch
        };

        window.addEventListener("exdoc:loaded", onLoaded);
        if (document.readyState !== "loading") {
          onLoaded();
        }
      })();
    """
  end
end

unless System.get_env("ATOMVM_UNIFIED_DOCS_NO_RUN") == "1" do
  AtomVM.UnifiedDocs.main(version, output, flags, repo_dir)
end
