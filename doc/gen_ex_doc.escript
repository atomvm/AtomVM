#!/usr/bin/env escript
%%! -noshell
%
% This file is part of AtomVM.
%
% Copyright 2026 AtomVM contributors
%
% Licensed under the Apache License, Version 2.0 (the "License");
% you may not use this file except in compliance with the License.
% You may obtain a copy of the License at
%
%    http://www.apache.org/licenses/LICENSE-2.0
%
% Unless required by applicable law or agreed to in writing, software
% distributed under the License is distributed on an "AS IS" BASIS,
% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
% See the License for the specific language governing permissions and
% limitations under the License.
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

%% Generate ExDoc HTML, Markdown, and EPUB documentation for an AtomVM Erlang
%% or Elixir library under libs/<LIB_NAME>, automatically isolating module
%% names if they collide with OTP or Elixir stdlib modules.
%%
%% Usage: ./doc/gen_ex_doc.escript <LIB_NAME> [VERSION] [OUTPUT_DIR]
%% Use an empty directory for the first build. Rebuilds replace .atomvm-exdoc marked directories.
%% Env:
%%   EX_DOC      Path to ex_doc executable (defaults to PATH or rebar3_ex_doc priv)
%%   SOURCE_REF  Git ref for source links (defaults to "v" ++ VERSION)
%%   KEEP_STAGE  Set to "1" to keep the temporary staging directory

-mode(compile).

-include_lib("kernel/include/file.hrl").

-define(ERL_PREFIX, "avm_doc__").
-define(EX_PREFIX, "AvmDoc__").

main(Args) ->
    try generate(Args)
    catch
        throw:{output_error, Reason, Dir} -> fail("~s: ~s", [Reason, Dir])
    end.

generate(Args) ->
    ScriptDir = filename:dirname(filename:absname(escript:script_name())),
    RepoDir = filename:dirname(ScriptDir),
    {LibName, Version, OutDirArg} = parse_args(Args, RepoDir),
    LibDir = filename:join([RepoDir, "libs", LibName]),
    {Lang, OrigSrcDir} = detect_layout(LibDir),
    OutDir = case OutDirArg of
        default -> filename:join(LibDir, "doc");
        Custom -> filename:absname(Custom)
    end,
    ExDoc = find_ex_doc(RepoDir),
    SourceRef = case os:getenv("SOURCE_REF") of
        false -> "v" ++ Version;
        "" -> "v" ++ Version;
        Ref -> Ref
    end,
    StageDir = make_stage_dir(LibName),
    KeepStage = os:getenv("KEEP_STAGE") =:= "1",
    try
        case Lang of
            erlang ->
                run_erlang(RepoDir, LibName, LibDir, OrigSrcDir, StageDir, Version, SourceRef, OutDir, ExDoc);
            elixir ->
                run_elixir(RepoDir, LibName, LibDir, OrigSrcDir, StageDir, Version, SourceRef, OutDir, ExDoc)
        end
    after
        case KeepStage of
            true ->
                io:format("Keeping staging directory: ~s~n", [StageDir]);
            false ->
                ok = file:del_dir_r(StageDir)
        end
    end.

detect_layout(LibDir) ->
    ErlDir = filename:join(LibDir, "src"),
    ExDir = filename:join(LibDir, "lib"),
    HasErl = filelib:is_dir(ErlDir) andalso filelib:wildcard("*.erl", ErlDir) =/= [],
    HasEx = filelib:is_dir(ExDir) andalso filelib:wildcard("*.ex", ExDir) =/= [],
    case {HasErl, HasEx} of
        {true, _} -> {erlang, ErlDir};
        {false, true} -> {elixir, ExDir};
        {false, false} -> fail("No Erlang (src/*.erl) or Elixir (lib/*.ex) sources found under ~s", [LibDir])
    end.

parse_args([LibName], RepoDir) ->
    {LibName, read_default_version(RepoDir), default};
parse_args([LibName, Version], _RepoDir) ->
    {LibName, Version, default};
parse_args([LibName, Version, OutDir], _RepoDir) ->
    {LibName, Version, OutDir};
parse_args(_, _RepoDir) ->
    io:format(standard_error, "Usage: gen_ex_doc.escript <LIB_NAME> [VERSION] [OUTPUT_DIR]~n", []),
    halt(1).

read_default_version(RepoDir) ->
    VersionCmake = filename:join(RepoDir, "version.cmake"),
    case file:read_file(VersionCmake) of
        {ok, Bin} ->
            case re:run(Bin, "set\\(ATOMVM_BASE_VERSION\\s+\"([^\"]+)\"\\)", [{capture, all_but_first, list}]) of
                {match, [Vsn]} -> Vsn;
                nomatch -> "0.1.0"
            end;
        {error, _} ->
            "0.1.0"
    end.

find_ex_doc(RepoDir) ->
    case os:getenv("EX_DOC") of
        EnvPath when is_list(EnvPath), EnvPath =/= "" ->
            case filelib:is_regular(EnvPath) of
                true -> filename:absname(EnvPath);
                false -> fail("EX_DOC path does not exist: ~s", [EnvPath])
            end;
        _ ->
            case os:find_executable("ex_doc") of
                false ->
                    find_plugin_ex_doc(RepoDir);
                Exe ->
                    Exe
            end
    end.

find_plugin_ex_doc(RepoDir) ->
    PrivDir = filename:join([
        RepoDir, "libs", "eavmlib", "_build", "default", "plugins", "rebar3_ex_doc", "priv"
    ]),
    OTP = list_to_integer(erlang:system_info(otp_release)),
    Candidates = [
        filename:join(PrivDir, "ex_doc_otp_" ++ integer_to_list(OTP - Off))
        || Off <- [0, 1, 2, 3]
    ],
    case lists:filter(fun filelib:is_regular/1, Candidates) of
        [Found | _] -> Found;
        [] -> fail("Could not find ex_doc in PATH or ~s. Set EX_DOC=/path/to/ex_doc.", [PrivDir])
    end.

make_stage_dir(LibName) ->
    BaseTmp = case os:getenv("TMPDIR") of
        false -> "/tmp";
        "" -> "/tmp";
        Dir -> Dir
    end,
    Unique = integer_to_list(erlang:unique_integer([positive])),
    StageDir = filename:join(BaseTmp, "atomvm_" ++ LibName ++ "_ex_doc_" ++ os:getpid() ++ "_" ++ Unique),
    ok = filelib:ensure_dir(filename:join(StageDir, "dummy")),
    StageDir.

detect_prefix(ErlFiles) ->
    HasCollision = lists:any(fun(Erl) ->
        ModName = filename:basename(Erl, ".erl"),
        code:which(list_to_atom(ModName)) =/= non_existing
    end, ErlFiles),
    case HasCollision of
        true -> ?ERL_PREFIX;
        false -> ""
    end.

run_erlang(RepoDir, LibName, LibDir, OrigSrcDir, StageDir, Version, SourceRef, OutDir, ExDoc) ->
    AppAtom = list_to_atom(LibName),
    LibsDir = filename:join(RepoDir, "libs"),
    LibsIncludeDir = filename:join(LibsDir, "include"),
    LibIncludeDir = filename:join(LibDir, "include"),

    StageSrc = filename:join(StageDir, "src"),
    StageEbin = filename:join(StageDir, "ebin"),
    StageDoc = filename:join(StageDir, "doc"),
    ok = filelib:ensure_dir(filename:join(StageSrc, "dummy")),
    ok = filelib:ensure_dir(filename:join(StageEbin, "dummy")),
    ok = filelib:ensure_dir(filename:join(StageDoc, "dummy")),

    ErlFiles = lists:sort(filelib:wildcard("*.erl", OrigSrcDir)),
    Prefix = detect_prefix(ErlFiles),
    case Prefix of
        "" ->
            io:format("Staging ~s sources in ~s (no OTP collisions)...~n", [LibName, StageDir]);
        _ ->
            io:format("Staging ~s sources in ~s (OTP collisions detected; using prefix ~s)...~n", [
                LibName, StageDir, Prefix
            ])
    end,

    HrlFiles = filelib:wildcard("*.hrl", OrigSrcDir),
    lists:foreach(fun(Hrl) ->
        {ok, _} = file:copy(filename:join(OrigSrcDir, Hrl), filename:join(StageSrc, Hrl))
    end, HrlFiles),

    StagedModules = lists:map(fun(Erl) ->
        ModName = filename:basename(Erl, ".erl"),
        StagedName = Prefix ++ ModName,
        stage_erl(
            filename:join(OrigSrcDir, Erl),
            filename:join(StageSrc, StagedName ++ ".erl"),
            ModName,
            StagedName,
            Prefix
        ),
        {ModName, StagedName}
    end, ErlFiles),

    ModuleAtoms = [list_to_atom(S) || {_, S} <- StagedModules],
    AppSrcPath = filename:join(StageSrc, LibName ++ ".app.src"),
    write_app_file(AppSrcPath, AppAtom, Version, ModuleAtoms),

    IncludeDirs = ["src"] ++
        [LibIncludeDir || filelib:is_dir(LibIncludeDir)] ++
        [LibsIncludeDir, LibsDir],

    ok = file:set_cwd(StageDir),

    io:format("Compiling ~p modules...~n", [length(StagedModules)]),
    lists:foreach(fun({ModName, StagedName}) ->
        RelSrc = filename:join("src", StagedName ++ ".erl"),
        compile_staged(ModName, RelSrc, StageEbin, IncludeDirs)
    end, StagedModules),

    AppPath = filename:join(StageEbin, LibName ++ ".app"),
    write_app_file(AppPath, AppAtom, Version, ModuleAtoms),

    io:format("Generating EEP-48 doc chunks with edoc...~n", []),
    EdocOpts = [
        {source_path, ["src"]},
        {preprocess, true},
        {doclet, edoc_doclet_chunks},
        {layout, edoc_layout_chunks},
        {dir, StageDoc},
        {includes, IncludeDirs}
    ],
    ok = edoc:application(AppAtom, StageDir, EdocOpts),
    convert_chunks_to_markdown(filename:join(StageDoc, "chunks"), StageEbin, AppAtom),

    Prefixes = [Prefix || Prefix =/= ""],
    run_ex_doc(StageDir, StageEbin, LibName, Version, SourceRef, OutDir, ExDoc, erlang, Prefixes).

run_elixir(RepoDir, LibName, LibDir, OrigLibDir, StageDir, Version, SourceRef, OutDir, ExDoc) ->
    Elixirc = case os:find_executable("elixirc") of
        false -> fail("Could not find 'elixirc' in PATH.", []);
        Exe -> Exe
    end,
    AppAtom = list_to_atom(LibName),
    LibsDir = filename:join(RepoDir, "libs"),
    LibsIncludeDir = filename:join(LibsDir, "include"),
    LibIncludeDir = filename:join(LibDir, "include"),

    StageLib = filename:join(StageDir, "lib"),
    StageEbin = filename:join(StageDir, "ebin"),
    StageDoc = filename:join(StageDir, "doc"),
    ok = filelib:ensure_dir(filename:join(StageLib, "dummy")),
    ok = filelib:ensure_dir(filename:join(StageEbin, "dummy")),
    ok = filelib:ensure_dir(filename:join(StageDoc, "dummy")),

    ExFiles = lists:sort(filelib:wildcard("*.ex", OrigLibDir)),
    ErlFiles = lists:sort(filelib:wildcard("*.erl", OrigLibDir)),
    HrlFiles = filelib:wildcard("*.hrl", OrigLibDir),

    io:format("Staging ~s Elixir sources (~p .ex, ~p .erl) in ~s...~n", [
        LibName, length(ExFiles), length(ErlFiles), StageDir
    ]),

    lists:foreach(fun(Hrl) ->
        {ok, _} = file:copy(filename:join(OrigLibDir, Hrl), filename:join(StageLib, Hrl))
    end, HrlFiles),

    lists:foreach(fun(Ex) ->
        stage_ex(filename:join(OrigLibDir, Ex), filename:join(StageLib, Ex))
    end, ExFiles),

    ErlPrefix = case ErlFiles of
        [] -> "";
        _ -> ?ERL_PREFIX
    end,
    StagedErlModules = lists:map(fun(Erl) ->
        ModName = filename:basename(Erl, ".erl"),
        StagedName = ErlPrefix ++ ModName,
        stage_erl(
            filename:join(OrigLibDir, Erl),
            filename:join(StageLib, StagedName ++ ".erl"),
            ModName,
            StagedName,
            ErlPrefix
        ),
        {ModName, StagedName}
    end, ErlFiles),

    ok = file:set_cwd(StageDir),

    io:format("Compiling ~p Elixir files with elixirc...~n", [length(ExFiles)]),
    RelExFiles = [shell_quote(filename:join("lib", Ex)) || Ex <- ExFiles],
    ElixircCmd = string:join([
        shell_quote(Elixirc),
        "--ignore-module-conflict",
        "-o", shell_quote(StageEbin)
        | RelExFiles
    ], " "),
    run_cmd(ElixircCmd),

    IncludeDirs = ["lib"] ++
        [LibIncludeDir || filelib:is_dir(LibIncludeDir)] ++
        [LibsIncludeDir, LibsDir],

    case StagedErlModules of
        [] ->
            ok;
        _ ->
            io:format("Compiling ~p Erlang helper modules...~n", [length(StagedErlModules)]),
            lists:foreach(fun({ModName, StagedName}) ->
                RelSrc = filename:join("lib", StagedName ++ ".erl"),
                compile_staged(ModName, RelSrc, StageEbin, IncludeDirs)
            end, StagedErlModules)
    end,

    BeamFiles = lists:sort(filelib:wildcard("*.beam", StageEbin)),
    ModuleAtoms = [list_to_atom(filename:basename(B, ".beam")) || B <- BeamFiles],
    AppPath = filename:join(StageEbin, LibName ++ ".app"),
    write_app_file(AppPath, AppAtom, Version, ModuleAtoms),

    case StagedErlModules of
        [] ->
            ok;
        _ ->
            io:format("Generating EEP-48 doc chunks for Erlang modules with edoc...~n", []),
            EdocOpts = [
                {source_path, ["lib"]},
                {preprocess, true},
                {doclet, edoc_doclet_chunks},
                {layout, edoc_layout_chunks},
                {dir, StageDoc},
                {includes, IncludeDirs}
            ],
            ok = edoc:application(AppAtom, StageDir, EdocOpts),
            convert_chunks_to_markdown(filename:join(StageDoc, "chunks"), StageEbin, AppAtom)
    end,

    Prefixes = [?EX_PREFIX] ++ [ErlPrefix || ErlPrefix =/= ""],
    run_ex_doc(StageDir, StageEbin, LibName, Version, SourceRef, OutDir, ExDoc, elixir, Prefixes).

run_ex_doc(StageDir, StageEbin, LibName, Version, SourceRef, OutDir, ExDoc, Proglang, Prefixes) ->
    DocsConfig = filename:join(StageDir, "docs.config"),
    write_docs_config(DocsConfig, LibName, SourceRef, Proglang),

    prepare_output(OutDir),

    ExDocVsn = ex_doc_version(ExDoc),
    io:format("Running ex_doc (~s at ~s)...~n", [ExDocVsn, ExDoc]),
    Cmd = string:join([
        shell_quote(ExDoc),
        shell_quote(LibName),
        shell_quote(Version),
        shell_quote(StageEbin),
        "--source-ref", shell_quote(SourceRef),
        "--config", shell_quote(DocsConfig),
        "--output", shell_quote(OutDir),
        "-f", "html",
        "-f", "markdown",
        "-f", "epub"
    ], " "),
    run_cmd(Cmd),

    case Prefixes of
        [] ->
            ok;
        _ ->
            io:format("Stripping temporary module prefixes from ~s...~n", [OutDir]),
            strip_prefixes_in_dir(OutDir, Prefixes)
    end,
    io:format("Documentation generated in ~s~n", [OutDir]).

stage_ex(SrcPath, DstPath) ->
    {ok, Bin0} = file:read_file(SrcPath),
    Bin1 = re:replace(
        Bin0,
        "^(defmodule Kernel do)$",
        "defmodule " ++ ?EX_PREFIX ++ "Kernel do; import Kernel, except: [abs: 1, div: 2, rem: 2, inspect: 1, inspect: 2, max: 2, min: 2, struct: 1, struct: 2, struct!: 1, struct!: 2]",
        [multiline, {newline, anycrlf}, {return, binary}]
    ),
    Bin2 = re:replace(
        Bin1,
        "^(defmodule|defprotocol|defimpl)(\\s+)((?!" ++ ?EX_PREFIX ++ ")[A-Z][A-Za-z0-9_.]*)",
        "\\1\\2" ++ ?EX_PREFIX ++ "\\3",
        [global, multiline, {newline, anycrlf}, {return, binary}]
    ),
    ok = file:write_file(DstPath, Bin2).

stage_erl(SrcPath, DstPath, _ModName, _StagedName, "") ->
    {ok, _} = file:copy(SrcPath, DstPath),
    ok;
stage_erl(SrcPath, DstPath, ModName, StagedName, _Prefix) ->
    {ok, Bin} = file:read_file(SrcPath),
    Pattern = "^(-module\\()" ++ ModName ++ "(\\)\\.)",
    case re:replace(Bin, Pattern, "\\1" ++ StagedName ++ "\\2", [multiline, {return, binary}]) of
        Bin ->
            fail("Could not rewrite -module(~s). in ~s", [ModName, SrcPath]);
        NewBin ->
            ok = file:write_file(DstPath, NewBin)
    end.

compile_staged(ModName, RelSrc, StageEbin, IncludeDirs) ->
    ExtraOpts = case ModName of
        "erlang" ->
            ExportedFAs = extract_exported_fas(RelSrc, IncludeDirs),
            [{no_auto_import, ExportedFAs}];
        _ ->
            []
    end,
    IncludeOpts = [{i, Dir} || Dir <- IncludeDirs],
    Opts = [
        debug_info,
        {outdir, StageEbin},
        report_errors,
        report_warnings,
        return_errors
    ] ++ IncludeOpts ++ ExtraOpts,
    case compile:file(RelSrc, Opts) of
        {ok, _Mod} ->
            ok;
        {ok, _Mod, _Warnings} ->
            ok;
        {error, Errors, _Warnings} ->
            fail("Compilation failed for ~s: ~p", [RelSrc, Errors]);
        error ->
            fail("Compilation failed for ~s", [RelSrc])
    end.

extract_exported_fas(File, Includes) ->
    case epp:parse_file(File, [{includes, Includes}]) of
        {ok, Forms} ->
            lists:usort(lists:flatmap(fun
                ({attribute, _, export, Exports}) when is_list(Exports) -> Exports;
                (_) -> []
            end, Forms));
        {error, Reason} ->
            fail("Failed to parse ~s for exports: ~p", [File, Reason])
    end.

write_app_file(Path, AppAtom, Version, Modules) ->
    AppTerm = {application, AppAtom, [
        {description, "Erlang AtomVM library"},
        {vsn, Version},
        {registered, []},
        {applications, [kernel, stdlib]},
        {env, []},
        {modules, Modules},
        {maintainers, []},
        {licenses, ["Apache-2.0", "LGPL-2.1-or-later"]},
        {links, [{"GitHub", "https://github.com/atomvm/AtomVM/"}]}
    ]},
    ok = file:write_file(Path, io_lib:format("~p.~n", [AppTerm])).

convert_chunks_to_markdown(ChunksDir, StageEbin, AppAtom) ->
    io:format("Converting doc chunks to Markdown...~n", []),
    ChunkFiles = filelib:wildcard("*.chunk", ChunksDir),
    lists:foreach(fun(ChunkFile) ->
        FullPath = filename:join(ChunksDir, ChunkFile),
        ModAtom = list_to_atom(filename:basename(ChunkFile, ".chunk")),
        {ok, Bin} = file:read_file(FullPath),
        case binary_to_term(Bin) of
            {docs_v1, Anno, Lang, <<"application/erlang+html">>, ModDoc, Meta, Docs} ->
                CallbackOnly = collect_callback_only_map(StageEbin, ModAtom, Docs),
                NewModDoc = convert_chunk_doc(AppAtom, ModAtom, ModDoc, CallbackOnly),
                NewDocs = [
                    {KMA, DAnno, Sig, convert_chunk_doc(AppAtom, ModAtom, EntryDoc, CallbackOnly), DMeta}
                    || {KMA, DAnno, Sig, EntryDoc, DMeta} <- Docs
                ],
                NewChunk = {docs_v1, Anno, Lang, <<"text/markdown">>, NewModDoc, Meta, NewDocs},
                ok = file:write_file(FullPath, term_to_binary(NewChunk, [compressed]));
            _ ->
                ok
        end
    end, ChunkFiles).

collect_callback_only_map(StageEbin, ModAtom, Docs) ->
    {DocFns, DocCbs} = lists:foldl(fun
        ({{function, Name, Arity}, _, _, _, _}, {Fns, Cbs}) ->
            Key = format_fa(Name, Arity),
            {Fns#{Key => true}, Cbs};
        ({{callback, Name, Arity}, _, _, _, _}, {Fns, Cbs}) ->
            Key = format_fa(Name, Arity),
            {Fns, Cbs#{Key => true}};
        (_, Acc) ->
            Acc
    end, {#{}, #{}}, Docs),
    BeamPath = filename:join(StageEbin, atom_to_list(ModAtom) ++ ".beam"),
    {BeamFns, BeamCbs} = case beam_lib:chunks(BeamPath, [abstract_code]) of
        {ok, {_, [{abstract_code, {raw_abstract_v1, Forms}}]}} ->
            lists:foldl(fun
                ({attribute, _, export, Exports}, {Fns, Cbs}) when is_list(Exports) ->
                    Updated = lists:foldl(fun({N, A}, S) ->
                        S#{format_fa(N, A) => true}
                    end, Fns, Exports),
                    {Updated, Cbs};
                ({attribute, _, callback, {{N, A}, _}}, {Fns, Cbs}) ->
                    {Fns, Cbs#{format_fa(N, A) => true}};
                (_, Acc) ->
                    Acc
            end, {#{}, #{}}, Forms);
        _ ->
            {#{}, #{}}
    end,
    AllFns = maps:merge(DocFns, BeamFns),
    AllCbs = maps:merge(DocCbs, BeamCbs),
    maps:filter(fun(K, _) -> not maps:is_key(K, AllFns) end, AllCbs).

format_fa(Name, Arity) ->
    iolist_to_binary([atom_to_list(Name), "/", integer_to_list(Arity)]).

convert_chunk_doc(AppAtom, ModAtom, DocMap, CallbackOnly) when is_map(DocMap) ->
    maps:map(fun
        (_LangKey, Html) when is_list(Html) ->
            Md = edoc_html_to_markdown:convert_html(AppAtom, ModAtom, shell_docs:normalize(Html)),
            Trimmed = string:trim(unicode:characters_to_binary(Md)),
            postprocess_erlang_markdown(Trimmed, CallbackOnly);
        (_LangKey, Other) ->
            Other
    end, DocMap);
convert_chunk_doc(_AppAtom, _ModAtom, Other, _CallbackOnly) ->
    Other.

postprocess_erlang_markdown(Md, CallbackOnly) ->
    WithErlang = replace_text_fences(Md),
    case map_size(CallbackOnly) of
        0 ->
            WithErlang;
        _ ->
            Parts = binary:split(WithErlang, <<"```">>, [global]),
            {RevParts, _} = lists:foldl(fun(Part, {Acc, Idx}) ->
                NewPart = case Idx rem 2 of
                    0 -> rewrite_callback_refs(Part, CallbackOnly);
                    1 -> Part
                end,
                {[NewPart | Acc], Idx + 1}
            end, {[], 0}, Parts),
            iolist_to_binary(lists:join(<<"```">>, lists:reverse(RevParts)))
    end.

replace_text_fences(Md) ->
    case re:run(Md, "^```text\\r?\\n(.*?)^```", [global, multiline, dotall, {capture, all, index}]) of
        {match, Matches} ->
            do_replace_fences(Md, Matches, 0, []);
        nomatch ->
            Md
    end.

do_replace_fences(Md, [], Pos, Acc) ->
    Tail = binary:part(Md, Pos, byte_size(Md) - Pos),
    iolist_to_binary(lists:reverse([Tail | Acc]));
do_replace_fences(Md, [[{Start, Len}, {BodyStart, BodyLen}] | Rest], Pos, Acc) ->
    Prefix = binary:part(Md, Pos, Start - Pos),
    Body = binary:part(Md, BodyStart, BodyLen),
    Dedented = dedent_code_block(Body),
    Replacement = [<<"```erlang\n">>, Dedented, <<"\n```">>],
    do_replace_fences(Md, Rest, Start + Len, [Replacement, Prefix | Acc]).

dedent_code_block(Body) ->
    Trimmed = strip_trailing_newlines(Body),
    Lines = binary:split(Trimmed, [<<"\r\n">>, <<"\n">>], [global]),
    Indents = [leading_spaces(L) || L <- Lines, string:trim(L) =/= <<>>],
    MinIndent = case Indents of
        [] -> 0;
        _ -> lists:min(Indents)
    end,
    DedentedLines = [drop_leading_spaces(L, MinIndent) || L <- Lines],
    iolist_to_binary(lists:join(<<"\n">>, DedentedLines)).

strip_trailing_newlines(Bin) ->
    S = byte_size(Bin),
    if
        S > 0 ->
            case binary:at(Bin, S - 1) of
                $\n -> strip_trailing_newlines(binary:part(Bin, 0, S - 1));
                $\r -> strip_trailing_newlines(binary:part(Bin, 0, S - 1));
                _ -> Bin
            end;
        true ->
            Bin
    end.

leading_spaces(Bin) ->
    leading_spaces(Bin, 0).

leading_spaces(<<$\s, Rest/binary>>, N) -> leading_spaces(Rest, N + 1);
leading_spaces(_, N) -> N.

drop_leading_spaces(Bin, 0) -> Bin;
drop_leading_spaces(<<$\s, Rest/binary>>, N) -> drop_leading_spaces(Rest, N - 1);
drop_leading_spaces(Bin, _N) ->
    case string:trim(Bin, leading) of
        <<>> -> <<>>;
        Other -> Other
    end.

rewrite_callback_refs(Bin, CallbackOnly) ->
    Pattern = "(?<!`)`([a-z][a-zA-Z0-9_@]*/[0-9]+)`(?!`)",
    case re:run(Bin, Pattern, [global, {capture, all, index}]) of
        {match, Matches} ->
            do_rewrite_callbacks(Bin, Matches, CallbackOnly, 0, []);
        nomatch ->
            Bin
    end.

do_rewrite_callbacks(Bin, [], _CallbackOnly, Pos, Acc) ->
    Tail = binary:part(Bin, Pos, byte_size(Bin) - Pos),
    iolist_to_binary(lists:reverse([Tail | Acc]));
do_rewrite_callbacks(Bin, [[{Start, Len}, {FAStart, FALen}] | Rest], CallbackOnly, Pos, Acc) ->
    Prefix = binary:part(Bin, Pos, Start - Pos),
    FA = binary:part(Bin, FAStart, FALen),
    Repl = case maps:is_key(FA, CallbackOnly) of
        true -> [<<"`c:">>, FA, <<"`">>];
        false -> binary:part(Bin, Start, Len)
    end,
    do_rewrite_callbacks(Bin, Rest, CallbackOnly, Start + Len, [Repl, Prefix | Acc]).

write_docs_config(Path, LibName, SourceRef, Proglang) ->
    Pattern = iolist_to_binary([
        "https://github.com/atomvm/AtomVM/blob/",
        SourceRef,
        "/libs/",
        LibName,
        "/%{path}#L%{line}"
    ]),
    Terms = [
        {proglang, Proglang},
        {source_url, <<"https://github.com/atomvm/AtomVM">>},
        {source_url_pattern, Pattern},
        {extras, []},
        {main, <<"api-reference">>},
        {api_reference, true}
    ],
    Content = [[io_lib:print(T), ".", io_lib:nl()] || T <- Terms],
    ok = file:write_file(Path, iolist_to_binary(["%% coding: utf-8\n", Content])).

strip_prefixes_in_dir(Dir, Prefixes) ->
    {ok, Entries} = file:list_dir(Dir),
    lists:foreach(fun(Entry) ->
        FullPath = filename:join(Dir, Entry),
        case filelib:is_dir(FullPath) of
            true ->
                strip_prefixes_in_dir(FullPath, Prefixes);
            false ->
                maybe_strip_file_contents(FullPath, Prefixes),
                maybe_rename_file(Dir, Entry, Prefixes)
        end
    end, Entries).

is_text_file(Path) ->
    Ext = string:lowercase(filename:extension(Path)),
    Base = filename:basename(Path),
    TextExts = [".html", ".md", ".js", ".json", ".xml", ".css", ".txt", ".xhtml", ".opf", ".ncx"],
    is_build_file(Base) orelse lists:member(Ext, TextExts).

is_build_file(Base) ->
    Base =:= ".build" orelse lists:prefix(".build.", Base).

strip_prefixes_in_bin(Bin, Prefixes) ->
    lists:foldl(fun(Prefix, Acc) ->
        binary:replace(Acc, list_to_binary(Prefix), <<>>, [global])
    end, Bin, Prefixes).

strip_prefixes_in_str(Str, Prefixes) ->
    lists:foldl(fun(Prefix, Acc) ->
        lists:flatten(string:replace(Acc, Prefix, "", all))
    end, Str, Prefixes).

maybe_strip_file_contents(Path, Prefixes) ->
    Ext = string:lowercase(filename:extension(Path)),
    Base = filename:basename(Path),
    case (not is_build_file(Base)) andalso Ext =:= ".epub" of
        true ->
            strip_prefix_in_epub(Path, Prefixes);
        false ->
            case is_text_file(Path) of
                true ->
                    {ok, Bin} = file:read_file(Path),
                    Updated = strip_prefixes_in_bin(Bin, Prefixes),
                    case Updated =:= Bin of
                        true -> ok;
                        false -> ok = file:write_file(Path, Updated)
                    end;
                false ->
                    ok
            end
    end.

strip_prefix_in_epub(Path, Prefixes) ->
    {ok, RawBin} = file:read_file(Path),
    {ok, Entries} = case zip:unzip(RawBin, [memory]) of
        {ok, E} -> {ok, E};
        {error, Reason} ->
            fail("Failed to unzip ~s (~p bytes): ~p", [Path, byte_size(RawBin), Reason])
    end,
    UpdatedEntries = lists:map(fun({Name, Bin}) ->
        NewName = strip_prefixes_in_str(Name, Prefixes),
        NewBin = case is_text_file(NewName) of
            true -> strip_prefixes_in_bin(Bin, Prefixes);
            false -> Bin
        end,
        {NewName, NewBin}
    end, Entries),
    {MimeEntries, OtherEntries} = lists:partition(fun({N, _}) -> N =:= "mimetype" end, UpdatedEntries),
    OrderedEntries = MimeEntries ++ OtherEntries,
    {ok, _} = zip:create(Path, OrderedEntries, [{uncompress, [""]}]),
    ok.

maybe_rename_file(Dir, Entry, Prefixes) ->
    NewEntry = strip_prefixes_in_str(Entry, Prefixes),
    case NewEntry =:= Entry of
        true ->
            ok;
        false ->
            OldPath = filename:join(Dir, Entry),
            NewPath = filename:join(Dir, NewEntry),
            ok = file:rename(OldPath, NewPath)
    end.

ex_doc_version(ExDoc) ->
    Port = open_port({spawn, shell_quote(ExDoc) ++ " --version"}, [exit_status, stderr_to_stdout, binary]),
    collect_version(Port, <<>>).

collect_version(Port, Acc) ->
    receive
        {Port, {data, Data}} ->
            collect_version(Port, <<Acc/binary, Data/binary>>);
        {Port, {exit_status, 0}} ->
            string:trim(binary_to_list(Acc));
        {Port, {exit_status, _}} ->
            "unknown version"
    end.

run_cmd(Cmd) ->
    Port = open_port({spawn, Cmd}, [exit_status, stderr_to_stdout, binary]),
    collect_port(Port).

collect_port(Port) ->
    receive
        {Port, {data, Data}} ->
            io:put_chars(Data),
            collect_port(Port);
        {Port, {exit_status, 0}} ->
            ok;
        {Port, {exit_status, Status}} ->
            fail("Command exited with status ~p", [Status])
    end.

shell_quote(Str) ->
    "'" ++ string:replace(Str, "'", "'\\''", all) ++ "'".

prepare_output(Dir) ->
    Marker = filename:join(Dir, ".atomvm-exdoc"),
    case file:read_link_info(Dir) of
        {error, enoent} -> ok;
        {ok, #file_info{type = directory}} ->
            case {file:list_dir(Dir), file:read_link_info(Marker)} of
                {{ok, []}, _} -> ok;
                {{ok, _}, {ok, #file_info{type = regular}}} -> ok = file:del_dir_r(Dir);
                _ -> throw({output_error, "Refusing to replace unmarked output directory", Dir})
            end;
        _ -> throw({output_error, "Expected an output directory, not a file or symlink", Dir})
    end,
    ok = filelib:ensure_dir(Marker),
    ok = file:write_file(Marker, <<>>).

fail(Fmt, Args) ->
    io:format(standard_error, "Error: " ++ Fmt ++ "~n", Args),
    halt(1).
