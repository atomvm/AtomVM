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

System.put_env("ATOMVM_UNIFIED_DOCS_NO_RUN", "1")
System.argv(["--with-c"])
Code.require_file("gen_unified_docs.exs", __DIR__)

ExUnit.start()

defmodule AtomVM.UnifiedDocsTest do
  use ExUnit.Case, async: false

  alias AtomVM.UnifiedDocs
  alias AtomVM.UnifiedDocs.Options

  setup do
    tmp = Path.join(System.tmp_dir!(), "atomvm_unified_docs_test_#{System.unique_integer([:positive])}")
    File.mkdir_p!(tmp)
    on_exit(fn -> File.rm_rf!(tmp) end)
    {:ok, tmp: tmp}
  end

  test "only replaces owned output and never follows symlinks", %{tmp: tmp} do
    sources = Path.join(tmp, "sources")
    File.mkdir!(sources)
    keep = Path.join(sources, "keep")
    File.write!(keep, "original")
    assert_raise Mix.Error, ~r/unmarked/, fn -> UnifiedDocs.prepare_output(sources) end

    out = Path.join(tmp, "output")
    UnifiedDocs.prepare_output(out)
    link = Path.join(tmp, "link")
    File.ln_s!(out, link)
    assert_raise Mix.Error, ~r/symlink/, fn -> UnifiedDocs.prepare_output(link) end

    File.ln_s!(sources, Path.join(out, "nested"))
    UnifiedDocs.prepare_output(out)
    refute File.exists?(Path.join(out, "nested"))
    assert File.read!(keep) == "original"
  end

  test "standalone generator protects existing files and resolves EX_DOC before staging", %{tmp: tmp} do
    script = Path.join(__DIR__, "gen_ex_doc.escript")
    File.ln_s!(System.find_executable("true"), Path.join(tmp, "ex_doc"))
    run = fn dir ->
      System.cmd("escript", [script, "avm_unix", "0.7.0", dir],
        cd: tmp, env: [{"EX_DOC", "./ex_doc"}, {"TMPDIR", tmp}], stderr_to_stdout: true)
    end

    File.mkdir!(Path.join(tmp, "sources"))
    keep = Path.join(tmp, "sources/keep")
    File.write!(keep, "original")
    assert {message, 1} = run.("sources")
    assert message =~ "unmarked"
    assert {_, 0} = run.("output")
    File.ln_s!(Path.join(tmp, "sources"), Path.join(tmp, "output/nested"))
    assert {_, 0} = run.("output")
    refute File.exists?(Path.join(tmp, "output/nested"))
    assert File.read!(keep) == "original"
  end

  test "Doxygen overrides resolve from the invocation directory", %{tmp: tmp} do
    original = System.get_env("DOXYGEN_XML_DIR")
    on_exit(fn ->
      if original, do: System.put_env("DOXYGEN_XML_DIR", original), else: System.delete_env("DOXYGEN_XML_DIR")
    end)

    File.cd!(tmp, fn ->
      File.mkdir!("xml")
      for path <- ["xml", Path.expand("xml")] do
        System.put_env("DOXYGEN_XML_DIR", path)
        assert UnifiedDocs.ensure_doxygen_xml(tmp, tmp) == Path.expand("xml")
      end
    end)
  end

  describe "collect_custom_behaviours/2" do
    test "includes non-OTP callback modules and excludes OTP modules and plain modules", %{tmp: tmp} do
      custom_hal = Path.join(tmp, "custom_test_hal.erl")
      gen_server = Path.join(tmp, "gen_server.erl")
      supervisor = Path.join(tmp, "supervisor.erl")
      application = Path.join(tmp, "application.erl")
      plain_mod = Path.join(tmp, "my_helper.erl")

      File.write!(custom_hal, "-module(custom_test_hal).\n-callback ping(term()) -> ok.\n")
      File.write!(gen_server, "-module(gen_server).\n-callback handle_continue(term(), term()) -> {noreply, term()}.\n")
      File.write!(supervisor, "-module(supervisor).\n-export([start_link/2]).\n")
      File.write!(application, "-module(application).\n-export([start/1]).\n")
      File.write!(plain_mod, "-module(my_helper).\n-export([id/1]).\nid(X) -> X.\n")

      files = [custom_hal, gen_server, supervisor, application, plain_mod]

      assert UnifiedDocs.collect_custom_behaviours(files, "avm_eavmlib__") == %{
               "custom_test_hal" => "avm_eavmlib__custom_test_hal"
             }
    end
  end

  describe "rewrite_erl_module/6 and compilation" do
    test "rewrites custom behaviours while keeping OTP behaviours intact", %{tmp: tmp} do
      src = Path.join(tmp, "driver.erl")
      dst = Path.join(tmp, "avm_esp32__driver.erl")

      File.write!(src, """
      %% @doc Uses {@link custom_test_hal} and {@link gen_server}.
      -module(driver).
      -behaviour(custom_test_hal).
      -behavior(other_custom_hal).
      -behaviour(gen_server).
      -behaviour(supervisor).
      -behaviour(application).
      -export([ping/1]).
      ping(X) -> X.
      """)

      known = %{
        "custom_test_hal" => "avm_eavmlib__custom_test_hal",
        "other_custom_hal" => "avm_eavmlib__other_custom_hal"
      }

      local = %{"gen_server" => "avm_estdlib__gen_server"}
      assert {false, true} ==
               UnifiedDocs.rewrite_erl_module(src, dst, "driver", "avm_esp32__driver", known, local)

      rewritten = File.read!(dst)
      assert rewritten =~ "Uses {@link avm_eavmlib__custom_test_hal} and {@link avm_estdlib__gen_server}."
      assert rewritten =~ "-module(avm_esp32__driver)."
      assert rewritten =~ "-behaviour(avm_eavmlib__custom_test_hal)."
      assert rewritten =~ "-behavior(avm_eavmlib__other_custom_hal)."
      assert rewritten =~ "-behaviour(gen_server)."
      assert rewritten =~ "-behaviour(supervisor)."
      assert rewritten =~ "-behaviour(application)."
    end

    test "staged custom HAL and OTP gen_server compile with zero warnings", %{tmp: tmp} do
      ebin = Path.join(tmp, "ebin")
      File.mkdir_p!(ebin)
      Code.prepend_path(ebin)
      on_exit(fn -> :code.del_path(String.to_charlist(ebin)) end)

      hal_src = Path.join(tmp, "custom_test_hal.erl")
      hal_staged = Path.join(tmp, "avm_eavmlib__custom_test_hal.erl")
      drv_src = Path.join(tmp, "driver.erl")
      drv_staged = Path.join(tmp, "avm_esp32__driver.erl")
      srv_src = Path.join(tmp, "worker.erl")
      srv_staged = Path.join(tmp, "avm_estdlib__worker.erl")

      File.write!(hal_src, """
      -module(custom_test_hal).
      -callback ping(term()) -> ok.
      """)

      File.write!(drv_src, """
      -module(driver).
      -behaviour(custom_test_hal).
      -export([ping/1]).
      ping(_Arg) -> ok.
      """)

      # Implements standard OTP gen_server callbacks without handle_continue/2
      File.write!(srv_src, """
      -module(worker).
      -behaviour(gen_server).
      -export([init/1, handle_call/3, handle_cast/2]).
      init(State) -> {ok, State}.
      handle_call(_Req, _From, State) -> {reply, ok, State}.
      handle_cast(_Msg, State) -> {noreply, State}.
      """)

      estdlib_gen_server = Path.join(tmp, "gen_server.erl")
      File.write!(estdlib_gen_server, "-module(gen_server).\n-callback handle_continue(term(), term()) -> {noreply, term()}.\n")

      eavm_beh = UnifiedDocs.collect_custom_behaviours([hal_src], "avm_eavmlib__")
      estd_beh = UnifiedDocs.collect_custom_behaviours([estdlib_gen_server, srv_src], "avm_estdlib__")
      assert estd_beh == %{}

      assert {true, false} ==
               UnifiedDocs.rewrite_erl_module(hal_src, hal_staged, "custom_test_hal", "avm_eavmlib__custom_test_hal", eavm_beh)

      assert {false, true} ==
               UnifiedDocs.rewrite_erl_module(drv_src, drv_staged, "driver", "avm_esp32__driver", eavm_beh)

      assert {false, true} ==
               UnifiedDocs.rewrite_erl_module(srv_src, srv_staged, "worker", "avm_estdlib__worker", Map.merge(eavm_beh, estd_beh))

      opts = [{:outdir, String.to_charlist(ebin)}, :return_errors, :return_warnings]

      assert {:ok, :avm_eavmlib__custom_test_hal, []} = :compile.file(String.to_charlist(hal_staged), opts)
      assert {:ok, :avm_esp32__driver, []} = :compile.file(String.to_charlist(drv_staged), opts)
      assert {:ok, :avm_estdlib__worker, []} = :compile.file(String.to_charlist(srv_staged), opts)
    end
  end

  describe "parse_args/2" do
    test "strict builds only include C when requested", %{tmp: tmp} do
      assert {_, _, %{with_c: false}} = Options.parse_args(["--strict"], tmp)
      assert {_, _, %{with_c: true, fail_on_empty: true}} = Options.parse_args(["--strict", "--with-c"], tmp)
    end

    test "parses defaults, positional args, and strict flags", %{tmp: tmp} do
      version_cmake = Path.join(tmp, "version.cmake")
      File.write!(version_cmake, ~s(set(ATOMVM_BASE_VERSION "0.7.1-rc.1"\)\n))

      assert {"0.7.1-rc.1", "doc/unified", %{fail_on_empty: false, fail_on_no_dot: false, fail_on_missing_guide: false}} =
               Options.parse_args([], tmp)

      assert {"1.2.3", "out/docs", %{fail_on_empty: true, fail_on_no_dot: true, fail_on_missing_guide: true}} =
               Options.parse_args(["1.2.3", "out/docs", "--strict"], tmp)

      assert {"0.7.1-rc.1", "doc/unified", %{fail_on_empty: false, fail_on_no_dot: true, fail_on_missing_guide: false}} =
               Options.parse_args(["--fail-on-no-dot"], tmp)

      assert_raise Mix.Error, ~r/Usage:/, fn ->
        Options.parse_args(["--unknown-flag"], tmp)
      end

      assert_raise Mix.Error, ~r/Usage:/, fn ->
        Options.parse_args(["a", "b", "c"], tmp)
      end
    end
  end

  describe "strip_prefixes/2" do
    test "strips Erlang prefixes and namespaces Elixir and platform collision modules" do
      prefixes = [
        "avm_eavmlib__",
        "avm_estdlib__",
        "avm_esp32__",
        "avm_rp2__",
        "avm_stm32__",
        "avm_unix__",
        "AvmEx__"
      ]

      assert UnifiedDocs.strip_prefixes("avm_eavmlib__gpio_hal.html", prefixes) == "gpio_hal.html"
      assert UnifiedDocs.strip_prefixes("AvmEx__IO.html", prefixes) == "elixir-IO.html"
      assert UnifiedDocs.strip_prefixes("AvmEx__GPIO.xhtml", prefixes) == "elixir-GPIO.xhtml"
      assert UnifiedDocs.strip_prefixes("avm_esp32__gpio.html", prefixes) == "esp32-gpio.html"
      assert UnifiedDocs.strip_prefixes("avm_rp2__i2c.html", prefixes) == "rp2-i2c.html"
      assert UnifiedDocs.strip_prefixes("avm_stm32__spi.xhtml", prefixes) == "stm32-spi.xhtml"
      assert UnifiedDocs.strip_prefixes("avm_unix__uart.md", prefixes) == "unix-uart.md"
      assert UnifiedDocs.strip_prefixes("avm_rp2__pico.html", prefixes) == "pico.html"
      assert UnifiedDocs.strip_prefixes("libs/avm_rp2/src/avm_rp2__gpio.erl", prefixes) == "libs/avm_rp2/src/gpio.erl"
    end
  end

  test "guide links preserve explicit platforms and resolve the legacy RP2 initialization link" do
    for {lib, platform} <- [{"avm_rp2", "rp2"}, {"avm_esp32", "esp32"}, {"avm_unix", "unix"}, {"eavmlib", "rp2"}] do
      link = "[init](./apidocs/erlang/#{lib}/gpio.md#init1)"
      anchors = %{{"gpio", "init1"} => "init/1"}
      assert UnifiedDocs.rewrite_guide_links(link, "doc/src/programmers-guide.md", anchors) ==
               "[init](#{platform}-gpio.html#init/1)"
    end
  end

  describe "platform_module_id/2" do
    test "assigns platform prefixes only to shared peripheral modules" do
      assert UnifiedDocs.platform_module_id("avm_esp32", "gpio") == "esp32-gpio"
      assert UnifiedDocs.platform_module_id("avm_rp2", "i2c") == "rp2-i2c"
      assert UnifiedDocs.platform_module_id("avm_stm32", "spi") == "stm32-spi"
      assert UnifiedDocs.platform_module_id("avm_unix", "uart") == "unix-uart"
      assert UnifiedDocs.platform_module_id("avm_rp2", "pico") == nil
      assert UnifiedDocs.platform_module_id("avm_esp32", "espnow") == nil
    end
  end

  describe "EPUB manifest and XHTML link helpers" do
    test "adds missing static assets with unique valid IDs and rewrites .html links" do
      opf = """
      <package>
        <manifest>
          <item id="nav" href="nav.xhtml" media-type="application/xhtml+xml"/>
          <item id="logo" href="assets/logo.png" media-type="image/png"/>
        </manifest>
      </package>
      """

      oebps_files = ["_static/AtomVM-logo.png", "_static/globalcontext-processes.svg", "assets/logo.png", "nav.xhtml"]
      updated_opf = UnifiedDocs.ensure_epub_manifest_entries(opf, oebps_files)

      assert updated_opf =~ ~s(id="asset-_static-AtomVM-logo-png" href="_static/AtomVM-logo.png" media-type="image/png")
      assert updated_opf =~ ~s(id="asset-_static-globalcontext-processes-svg" href="_static/globalcontext-processes.svg" media-type="image/svg+xml")
      assert Enum.count(Regex.scan(~r/href="assets\/logo\.png"/, updated_opf)) == 1

      xhtml_set = MapSet.new(["gpio.xhtml", "nav.xhtml"])
      input_xhtml = ~s(<a href="gpio.html#init/1">gpio</a> <a href="api-reference.html">API</a> <a href="https://example.com/foo.html">ext</a>)
      output_xhtml = UnifiedDocs.rewrite_epub_html_links(input_xhtml, xhtml_set, MapSet.new(["gpio"]))

      assert output_xhtml =~ ~s(href="gpio.xhtml#init/1")
      assert output_xhtml =~ ~s(href="nav.xhtml")
      assert output_xhtml =~ ~s(href="https://example.com/foo.html")
    end

    test "preserves the text of cross-book links and uses the runtime table of contents" do
      input = ~s(<a href="erlang.xhtml#send/2"><code>send/2</code></a> <a href="c-api-reference.html">API</a>)
      assert UnifiedDocs.rewrite_epub_html_links(input, MapSet.new(["nav.xhtml"]), MapSet.new(["erlang"])) ==
               ~s(<code>send/2</code> <a href="nav.xhtml">API</a>)
    end
  end

  describe "convert_myst_fences/1" do
    test "converts MyST admonitions and unwraps {only} html" do
      md = """
      ```{note}
      Remember to flash first.
      ```

      ````{only} html
      ```erlang
      io:format("hi~n").
      ```
      ````
      """

      converted = UnifiedDocs.convert_myst_fences(md)
      assert converted =~ "> #### Note {: .info}"
      assert converted =~ "> Remember to flash first."
      assert converted =~ "```erlang"
      refute converted =~ "{only}"
    end
  end

  test "EDoc tags become function sections without losing parameter tables", %{tmp: tmp} do
    source = Path.join(tmp, "tagged.erl")

    File.write!(source, """
    -module(tagged).
    -export([configure/2, default/0, untagged/0]).

    %% @doc Configure a pin.
    %% @param Pin which pin to configure
    %% @param Mode selects the trigger.
    %%
    %% Available modes:
    %% <table><tr><th>Mode</th><th>Trigger</th></tr><tr><td>`1'</td><td>high</td></tr></table>
    %% @returns `ok' or `error'
    %% @throws {badarg, integer()}
    -spec configure(Pin :: integer(), Mode :: integer()) -> ok;
                   (Pin :: atom(), Mode :: integer()) -> error.
    configure(Pin, _Mode) when is_integer(Pin) -> ok;
    configure(_Pin, _Mode) -> error.

    %% @returns the default mode
    -spec default() -> integer().
    default() -> 1.

    %% @doc Untagged description.
    untagged() -> ok.
    """)

    file = String.to_charlist(source)
    {:tagged, xml, entries} = :edoc.get_doc(file, [:return_entries])

    {chunk, output} =
      ExUnit.CaptureIO.with_io(fn ->
        AtomVM.UnifiedDocs.EdocLayout.module(xml, source: file, entries: entries)
      end)

    refute output =~ "skipping tag"
    {:docs_v1, _, _, _, _, _, docs} = :erlang.binary_to_term(chunk)

    rendered =
      Map.new(docs, fn {{:function, name, _}, _, _, %{"en" => html}, _} ->
        md =
          :edoc_html_to_markdown.convert_html(:atomvm, :tagged, :shell_docs.normalize(html))
          |> :unicode.characters_to_binary()
          |> UnifiedDocs.convert_html_tables()
          |> String.trim()

        {name, md}
      end)

    assert rendered.configure =~ "Configure a pin.\n\n#### Parameters\n\n"
    assert length(Regex.scan(~r/`Pin`/, rendered.configure)) == 1
    assert rendered.configure =~ "`Mode` \\- selects the trigger."
    assert rendered.configure =~ "  Available modes:\n\n  | Mode | Trigger |\n  | --- | --- |\n  | `1` | high |"
    assert rendered.configure =~ "#### Returns\n\n`ok` or `error`\n\n#### Throws\n\n`{badarg, integer()}`"
    assert rendered.default == "#### Returns\n\nthe default mode"
    assert rendered.untagged == "Untagged description."
  end

  describe "convert_html_tables/1" do
    test "converts edoc's leftover <table> text into a GFM pipe table" do
      md =
        "Ranges are shown below: <table><tr><th> Attenuation </th><th> Min </th></tr>" <>
          "<tr><td>`db_0`</td><td>0-100</td></tr>" <>
          "<tr><td>`bd_11` | `db_12`</td><td>0-150</td></tr></table> Consult the datasheet."

      assert UnifiedDocs.convert_html_tables(md) ==
               """
               Ranges are shown below:

               | Attenuation | Min |
               | --- | --- |
               | `db_0` | 0-100 |
               | `bd_11` \\| `db_12` | 0-150 |

               Consult the datasheet.\
               """
    end

    test "collapses whitespace in cells and pads short rows" do
      md = "<table><tr><th>A</th><th>B</th></tr><tr><td>multi\n   line</td></tr></table>"

      assert UnifiedDocs.convert_html_tables(md) =~ "| A | B |\n| --- | --- |\n| multi line |  |"
    end

    test "keeps the first data row of a headerless table in the body" do
      md = "<table><tr><td>type</td><td>stream</td></tr></table>"
      assert String.trim(UnifiedDocs.convert_html_tables(md)) == "|  |  |\n| --- | --- |\n| type | stream |"
    end

    test "converts every table in the text" do
      md = "<table><tr><th>A</th></tr></table> and <table><tr><th>B</th></tr></table>"
      result = UnifiedDocs.convert_html_tables(md)
      assert result =~ "| A |"
      assert result =~ "| B |"
      refute result =~ "<table>"
    end

    test "leaves fenced code blocks and text without tables untouched" do
      md = "Plain text.\n\n```erlang\nX = \"<table><tr><td>1</td></tr></table>\".\n```\n"
      assert UnifiedDocs.convert_html_tables(md) == md
      assert UnifiedDocs.convert_html_tables("No tables here.") == "No tables here."
    end

    test "keeps a table without rows as-is instead of dropping content" do
      md = "<table>just text</table>"
      assert UnifiedDocs.convert_html_tables(md) == md
    end
  end

  describe "sidebar_css/0" do
    test "wraps long sidebar items instead of truncating with ellipsis" do
      css = UnifiedDocs.sidebar_css()
      assert css =~ "#sidebar .full-list li"
      assert css =~ "white-space: normal;"
      assert css =~ "overflow-wrap: anywhere;"
      assert css =~ "height: auto;"
      assert css =~ ".avm-search-filters"
      refute css =~ "<style>"
      refute css =~ "<meta "
    end

    test "gives AtomVM-logo.png a PCB green background in dark mode" do
      css = UnifiedDocs.sidebar_css()
      assert css =~ ~s(body.dark .content-inner img[src$="AtomVM-logo.png"])
      assert css =~ "background-color: #a1e39a;"
    end
  end

  describe "extract_section_keywords/2" do
    test "extracts inline code identifiers and technical terms while excluding title words and stopwords" do
      doc = """
      The `espnow` module sends ESP-NOW frames on Wi-Fi with `CONFIG_AVM_ENABLE_ESPNOW=y`.
      Call `espnow:open/1` or `esp:nvs_get_binary/2` to use NVS on ESP32 and STM32.
      See the example options and returns true or false.
      """

      kw = UnifiedDocs.extract_section_keywords(doc, "ESP-NOW (ESP32) Network Programming Guide")
      tokens = String.split(kw, " ")

      assert "CONFIG_AVM_ENABLE_ESPNOW" in tokens
      assert "open" in tokens
      assert "nvs_get_binary" in tokens
      assert "Wi-Fi" in tokens
      assert "NVS" in tokens
      assert "STM32" in tokens

      # Already present in exclude_text (or compact form) or stopwords
      refute "espnow" in tokens
      refute "ESP-NOW" in tokens
      refute "ESP32" in tokens
      refute "example" in tokens
      refute "returns" in tokens
    end
  end

  describe "enrich_sidebar_nodes/2" do
    test "adds avmSections with h2, h3, intro, and headers fallback without altering headers" do
      headers = [%{"id" => "ESP-NOW (ESP32)", "anchor" => "esp-now-esp32"}]

      sidebar_nodes = %{
        "modules" => [],
        "tasks" => [],
        "extras" => [
          %{
            "id" => "network-programming-guide",
            "title" => "Network Programming Guide",
            "group" => "Guides",
            "headers" => headers
          },
          %{
            "id" => "readme",
            "title" => "README",
            "group" => "Guides",
            "headers" => [%{"id" => "Supported Platforms", "anchor" => "supported-platforms"}]
          }
        ]
      }

      search_data = %{
        "items" => [
          %{
            "type" => "extras",
            "title" => "Network Programming Guide",
            "ref" => "network-programming-guide.html",
            "doc" => "Overview mentioning `network` and `espnow`."
          },
          %{
            "type" => "extras",
            "title" => "ESP-NOW (ESP32) - Network Programming Guide",
            "ref" => "network-programming-guide.html#esp-now-esp32",
            "doc" => "Use `espnow:open/1` on Wi-Fi with `CONFIG_AVM_ENABLE_ESPNOW=y`."
          },
          %{
            "type" => "extras",
            "title" => "Peer Encryption - Network Programming Guide",
            "ref" => "network-programming-guide.html#peer-encryption",
            "doc" => "Configure `pmk` and `lmk` keys for peers."
          },
          %{
            "type" => "extras",
            "title" => "README",
            "ref" => "readme.html",
            "doc" => "AtomVM on `ESP32`, `STM32`, and `RP2`."
          }
        ]
      }

      enriched = UnifiedDocs.enrich_sidebar_nodes(sidebar_nodes, search_data)
      [net, readme] = enriched["extras"]

      assert net["headers"] == headers
      assert [intro, h2, h3] = net["avmSections"]
      assert intro["anchor"] == ""
      assert intro["id"] == ""
      assert intro["kw"] =~ "espnow"

      assert h2["id"] == "ESP-NOW (ESP32)"
      assert h2["anchor"] == "esp-now-esp32"
      assert h2["kw"] =~ "CONFIG_AVM_ENABLE_ESPNOW"

      assert h3["id"] == "Peer Encryption"
      assert h3["anchor"] == "peer-encryption"
      assert h3["kw"] =~ "pmk"

      assert [readme_intro, readme_h2] = readme["avmSections"]
      assert readme_intro["anchor"] == ""
      assert readme_intro["kw"] =~ "ESP32"
      assert readme_h2 == %{"id" => "Supported Platforms", "anchor" => "supported-platforms", "kw" => ""}
    end
  end

  describe "patch_search_html/3" do
    test "exposes both search indexes without loading either one eagerly" do
      html = """
      <main>
      <div id="search">
        <h1>
          <span></span>
        </h1>

        <div class="loading"><div></div><div></div><div></div><div></div></div>
      </div>
      <script src="dist/search_data-ABC123.js"></script>
      </main>
      """

      patched = UnifiedDocs.patch_search_html(html, "dist/c-sidebar.js", "dist/c-search.js")
      refute UnifiedDocs.patch_search_html(html, nil, nil) =~ "data-runtime-"
      assert patched =~ ~s(data-search-data-src="dist/search_data-ABC123.js")
      assert patched =~ ~s(data-runtime-sidebar="dist/c-sidebar.js")
      assert patched =~ ~s(data-runtime-search="dist/c-search.js")
      assert patched =~ ~s(<div id="search" hidden aria-hidden="true"></div>)
      refute patched =~ ~s(<script src="dist/search_data-ABC123.js"></script>)
      assert patched =~ "window.searchData = { items: [] };"
    end

    test "raises when search container is missing" do
      assert_raise Mix.Error, ~r/Unexpected search\.html markup/, fn ->
        UnifiedDocs.patch_search_html("<html><body>no search</body></html>", "sidebar.js", "search.js")
      end
    end
  end

  describe "search_js/0" do
    test "exposes __avmSearchEngine and contains no script tags" do
      js = UnifiedDocs.search_js()
      assert js =~ "window.__avmSearchEngine"
      refute js =~ "<script"
      refute js =~ "</script>"
    end
  end

  test "include graphs keep Doxygen's direction, root and module name" do
    xml = """
    <doxygen><compounddef id="a__b_8h"><compoundname>a_b.h</compoundname>
      <incdepgraph>
        <node id="9"><label>stdint.h</label></node>
        <node id="7"><label>src/libAtomVM/a_b.h</label><link refid="a__b_8h"/><childnode refid="9"/></node>
      </incdepgraph>
      <invincdepgraph>
        <node id="4"><label>a_b.h</label><childnode refid="5"/></node>
        <node id="5"><label>caller.c</label></node>
      </invincdepgraph>
    </compounddef></doxygen>
    """

    assert [{"a_b", "a_b.h includes", forward}, {"a_b", "Files including a_b.h", reverse}] =
             UnifiedDocs.dependency_diagrams(xml)

    assert forward =~ ~s(n2["a_b.h"])
    assert forward =~ "n2 --> n1"
    assert forward =~ "style n2 "
    assert reverse =~ ~s(n2["caller.c"])
    assert reverse =~ "n1 --> n2"
    assert [] == UnifiedDocs.dependency_diagrams(String.replace(xml, ~r/<childnode [^>]+\/>/, ""))
  end

  test "collaboration diagrams preserve module identity and quoted Markdown fences" do
    graph = "flowchart LR\n    n1[\"Node\"]\n    n1 -->|\"next\"| n1\n"
    diagrams = %{"list.Node" => graph, "tree.Node" => "other graph"}
    html = ~s(<p><img src="_static/diagrams/list.Node.svg" alt="Node"/></p>)
    rendered = UnifiedDocs.format_diagrams(html, ".html", diagrams)
    assert rendered =~ ~s(<summary>Node collaboration diagram</summary>)
    assert rendered =~ ~s(<pre><code class="mermaid">#{graph}</code></pre>)

    md = "> ![Node](_static/diagrams/list.Node.svg)"
    assert UnifiedDocs.format_diagrams(md, ".md", diagrams) ==
             "> ```mermaid\n> flowchart LR\n>     n1[\"Node\"]\n>     n1 -->|\"next\"| n1\n> ```"
  end

  test "EPUB diagrams preserve directed fields, unlabelled edges and root styling" do
    dot = UnifiedDocs.diagram_dot("""
    flowchart LR
        n1["Heap"]
        n2["Context"]
        n2 -->|"heap"| n1
        n1 --> n1
        style n2 stroke:#3182ce,stroke-width:3px
    """)

    assert dot =~ ~s(n1[label="Heap"])
    assert dot =~ ~s(n2 -> n1 [label="heap"])
    assert dot =~ "n1 -> n1"
    assert dot =~ ~s(n2 [color="#3182ce", penwidth=3])
  end

  describe "custom_html_assets/1" do
    test "only includes the diagram viewer for C documentation" do
      assets = UnifiedDocs.custom_html_assets(false)
      assert assets.vendor == []
      refute assets.js_content =~ "mermaid.render"
      assert UnifiedDocs.custom_html_assets(true).js_content =~ "mermaid.render"
    end

    test "builds hashed dist CSS and JS tags with autocomplete meta" do
      assets = UnifiedDocs.custom_html_assets(false)
      assert assets.css_rel =~ ~r/^dist\/avm-docs-[0-9A-F]{8}\.css$/
      assert assets.js_rel =~ ~r/^dist\/avm-docs-[0-9A-F]{8}\.js$/
      assert assets.head_html =~ ~s(<meta name="exdoc:autocomplete" content="off">)
      assert assets.head_html =~ ~s(<link rel="stylesheet" href="#{assets.css_rel}" />)
      assert assets.body_html == ~s(<script src="#{assets.js_rel}"></script>\n)
    end
  end

  describe "substitute_guide_vars/3" do
    test "replaces @ATOMVM_VERSION@ on .md.in templates and leaves plain .md files untouched" do
      tpl = "Welcome to AtomVM `@ATOMVM_VERSION@`"

      assert UnifiedDocs.substitute_guide_vars(tpl, "doc/release-notes.md.in", "0.7.0-beta.1") ==
               "Welcome to AtomVM `0.7.0-beta.1`"

      assert UnifiedDocs.substitute_guide_vars(tpl, "doc/src/welcome-to-atomvm.md", "0.7.0-beta.1") ==
               tpl
    end
  end
end
