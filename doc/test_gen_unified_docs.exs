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
Code.require_file("gen_unified_docs.exs", __DIR__)

ExUnit.start()

defmodule AtomVM.UnifiedDocsTest do
  use ExUnit.Case, async: false

  alias AtomVM.UnifiedDocs

  setup do
    tmp = Path.join(System.tmp_dir!(), "atomvm_unified_docs_test_#{System.unique_integer([:positive])}")
    File.mkdir_p!(tmp)
    on_exit(fn -> File.rm_rf!(tmp) end)
    {:ok, tmp: tmp}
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

  describe "rewrite_erl_module/5 and compilation" do
    test "rewrites custom behaviours while keeping OTP behaviours intact", %{tmp: tmp} do
      src = Path.join(tmp, "driver.erl")
      dst = Path.join(tmp, "avm_esp32__driver.erl")

      File.write!(src, """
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

      assert {false, true} ==
               UnifiedDocs.rewrite_erl_module(src, dst, "driver", "avm_esp32__driver", known)

      rewritten = File.read!(dst)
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
    test "parses defaults, positional args, and strict flags", %{tmp: tmp} do
      version_cmake = Path.join(tmp, "version.cmake")
      File.write!(version_cmake, ~s(set(ATOMVM_BASE_VERSION "0.7.1-rc.1"\)\n))

      assert {"0.7.1-rc.1", "doc/unified", %{fail_on_empty: false, fail_on_no_dot: false, fail_on_missing_guide: false}} =
               UnifiedDocs.parse_args([], tmp)

      assert {"1.2.3", "out/docs", %{fail_on_empty: true, fail_on_no_dot: true, fail_on_missing_guide: true}} =
               UnifiedDocs.parse_args(["1.2.3", "out/docs", "--strict"], tmp)

      assert {"0.7.1-rc.1", "doc/unified", %{fail_on_empty: false, fail_on_no_dot: true, fail_on_missing_guide: false}} =
               UnifiedDocs.parse_args(["--fail-on-no-dot"], tmp)

      assert_raise Mix.Error, ~r/Usage:/, fn ->
        UnifiedDocs.parse_args(["--unknown-flag"], tmp)
      end

      assert_raise Mix.Error, ~r/Usage:/, fn ->
        UnifiedDocs.parse_args(["a", "b", "c"], tmp)
      end
    end
  end

  describe "strip_prefixes/2" do
    test "strips Erlang prefixes and namespaces Elixir collision modules" do
      prefixes = ["avm_eavmlib__", "avm_estdlib__", "AvmEx__"]
      assert UnifiedDocs.strip_prefixes("avm_eavmlib__gpio_hal.html", prefixes) == "gpio_hal.html"
      assert UnifiedDocs.strip_prefixes("AvmEx__IO.html", prefixes) == "elixir-IO.html"
      assert UnifiedDocs.strip_prefixes("AvmEx__GPIO.xhtml", prefixes) == "elixir-GPIO.xhtml"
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
      output_xhtml = UnifiedDocs.rewrite_epub_html_links(input_xhtml, xhtml_set)

      assert output_xhtml =~ ~s(href="gpio.xhtml#init/1")
      assert output_xhtml =~ ~s(href="nav.xhtml")
      assert output_xhtml =~ ~s(href="https://example.com/foo.html")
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

  describe "sidebar_css/0" do
    test "wraps long sidebar items instead of truncating with ellipsis" do
      css = UnifiedDocs.sidebar_css()
      assert css =~ "#sidebar .full-list li"
      assert css =~ "white-space: normal;"
      assert css =~ "overflow-wrap: anywhere;"
      assert css =~ "height: auto;"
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
