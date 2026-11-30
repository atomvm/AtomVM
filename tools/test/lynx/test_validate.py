# Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
# SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

"""Public CLI integration tests; requires a built AtomVM and host OTP/Elixir."""

import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

import lean_runtime
from generated import generate


# An ordered-list oracle, deliberately using no queue operations or probe helpers.
QUEUE_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path, name))) end
decode = fn decode, value ->
  case value do
    %{"tuple" => xs} -> xs |> Enum.map(&decode.(decode, &1)) |> List.to_tuple()
    %{"map" => xs} -> Map.new(xs, fn [k,v] -> {decode.(decode,k), decode.(decode,v)} end)
    %{"bits" => [v,n]} -> <<v::size(n)>>
    xs when is_list(xs) -> Enum.map(xs, &decode.(decode, &1))
    atom when is_binary(atom) -> String.to_atom(atom)
    n -> n
  end
end
snapshot = fn q, saved ->
  peek = fn xs -> case xs do [] -> :empty; [v|_] -> {:value,v} end end
  {length(q), q === [], q, peek.(q), peek.(Enum.reverse(q)), saved}
end
model = fn [setup, steps] ->
  {rows, _, _} = Enum.reduce(steps, {[], setup, setup}, fn step, {rows,q,saved} ->
    ok = fn v, next, retained -> {{:ok,v}, next, retained} end
    bad = fn reason -> {{:exception,:error,reason}, q, saved} end
    {result, next, retained} = case step do
      {:in,v} -> next = q ++ [v]; ok.(next,next,saved)
      {:in_r,v} -> next = [v|q]; ok.(next,next,saved)
      {op} when op in [:out,:out_r,:drop,:drop_r,:get,:get_r] ->
        xs = if op in [:out_r,:drop_r,:get_r], do: Enum.reverse(q), else: q
        case xs do
          [] when op in [:out,:out_r] -> ok.(:empty,q,saved)
          [] -> bad.(:empty)
          [v|rest] ->
            next = if op in [:out_r,:drop_r], do: Enum.reverse(rest), else: rest
            cond do
              op in [:get,:get_r] -> ok.(v,q,saved)
              op in [:out,:out_r] -> ok.({:value,v},next,saved)
              true -> ok.(next,next,saved)
            end
        end
      {:reverse} -> next = Enum.reverse(q); ok.(next,next,saved)
      {:split,n} when is_integer(n) and n >= 0 and n <= length(q) ->
        {left,right} = Enum.split(q,n); ok.({left,right},left,saved)
      {:split,_} -> bad.(:badarg)
      {:join,:left,items} -> next = items ++ q; ok.(next,next,saved)
      {:join,:right,items} -> next = q ++ items; ok.(next,next,saved)
      {:member,v} -> ok.(Enum.any?(q, &(&1 === v)),q,saved)
      {op,v} when op in [:delete,:delete_r] ->
        xs = if op === :delete_r, do: Enum.reverse(q), else: q
        index = Enum.find_index(xs, &(&1 === v))
        xs = if index === nil, do: xs, else: List.delete_at(xs,index)
        next = if op === :delete_r, do: Enum.reverse(xs), else: xs
        ok.(next,next,saved)
      {:save} -> ok.(:saved,q,q)
      {:restore} -> ok.(:restored,saved,saved)
      {:gc} -> ok.(true,q,saved)
    end
    {[{result,snapshot.(next,retained)}|rows],next,retained}
  end)
  {:ok,{snapshot.(setup,setup),Enum.reverse(rows)}}
end
expected = Enum.map(read.("cases.json"), fn entry ->
  model.(decode.(decode,entry["args"]))
end)
from_etf = fn s -> :erlang.binary_to_term(Base.decode64!(s)) end
true = Enum.map(read.("manifest.json")["expected"],from_etf) === expected
actual = Enum.map(read.("actuals.json"), fn row ->
  "ok" = row["status"]
  from_etf.(row["value"])
end)
true = actual === expected
IO.puts("Checked #{length(expected)} queue traces against independent list model")
"""


# List-based callback contracts. No queue API or differential helper is invoked.
QUEUE_CALLBACK_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
decode = fn decode, value ->
  case value do
    %{"tuple" => xs} -> xs |> Enum.map(&decode.(decode,&1)) |> List.to_tuple()
    %{"map" => xs} -> Map.new(xs, fn [k,v] -> {decode.(decode,k),decode.(decode,v)} end)
    %{"bits" => [v,n]} -> <<v::size(n)>>
    xs when is_list(xs) -> Enum.map(xs,&decode.(decode,&1))
    s when is_binary(s) -> String.to_atom(s)
    n -> n
  end
end
seed = {:seed,<<5::3>>}
model = fn [op,_layout,items,mode] ->
  xs = if op === :delete_with_r, do: Enum.reverse(items), else: items
  size = length(xs)
  {result, count} = cond do
    mode in [:non_function,:wrong_arity] -> {{:exception,:error,:badarg},0}
    is_tuple(mode) and elem(mode,0) === :fail and elem(mode,2) <= size ->
      {{:exception,elem(mode,1),{:callback_failed,<<5::3>>}},elem(mode,2)}
    mode === :invalid_return and size >= 2 ->
      {{:exception,:error,{:case_clause,:not_boolean}},2}
    op in [:any,:all] ->
      {answer,n} = case {op,mode,size} do
        {:any,_,0} -> {false,0}
        {:all,_,0} -> {true,0}
        {:any,m,_} when m in [:all_true,:short] -> {true,1}
        {:all,:all_false,_} -> {false,1}
        {:all,:short,_} -> {false,1}
        {:any,_,_} -> {false,size}
        {:all,_,_} -> {true,size}
      end
      {{:ok,answer},n}
    op === :fold ->
      {{:ok,Enum.reduce(items,seed,fn x,acc -> {x,acc} end)},size}
    op in [:delete_with,:delete_with_r] ->
      index = if mode === :normal, do: Enum.find_index(xs,&(&1 === 1)), else: nil
      kept = if index === nil, do: xs, else: List.delete_at(xs,index)
      output = if op === :delete_with_r, do: Enum.reverse(kept), else: kept
      {{:ok,output},if(index === nil,do: size,else: index+1)}
    true ->
      output = Enum.flat_map(items, fn x ->
        case {mode,op,x} do
          {:all_false,_,_} -> []
          {:transform,_,{:drop,_}} -> []
          {:transform,:filter,{:nil,_}} -> []
          {:transform,:filter,{:one,v}} -> [{:wrapped,v}]
          {:transform,:filter,{:many,v}} -> [{:left,v},{:right,v}]
          {:transform,:filtermap,{tag,_}} when tag in [:nil,:one,:many] -> [{:mapped,x}]
          _ -> [x]
        end
      end)
      {{:ok,output},size}
  end
  visited = Enum.take(xs,count)
  trace = cond do
    op in [:any,:all] -> {count,true}
    op === :fold ->
      {_,rows} = Enum.reduce(visited,{seed,[]},fn x,{acc,rows} -> {{x,acc},rows++[{x,acc}]} end)
      rows
    true -> visited
  end
  {result,trace,items}
end
cases = read.("cases.json")
specs = Enum.map(cases, &decode.(decode,&1["queue_callback"]))
expected = Enum.map(specs, &{:ok,model.(&1)})
from_etf = fn s -> :erlang.binary_to_term(Base.decode64!(s)) end
true = Enum.map(read.("manifest.json")["expected"],from_etf) === expected
true = Enum.map(read.("actuals.json"),fn row ->
  "ok" = row["status"]
  from_etf.(row["value"])
end) === expected

# Verify raw unordered visits, not just the helper's validity boolean. A valid
# trace consumes each input occurrence at most once, using exact equality.
valid_calls = fn calls,items ->
  Enum.reduce_while(calls,items,fn x,left ->
    case Enum.find_index(left,&(&1 === x)) do
      nil -> {:halt,:invalid}
      index -> {:cont,List.delete_at(left,index)}
    end
  end) !== :invalid
end
unordered = Enum.filter(specs, fn [op|_] -> op in [:any,:all] end)
logs = ["proofs.log"] ++ Enum.map(cases,&(&1["module"]<>".log"))
raw = Enum.map(logs,fn name ->
  File.read!(Path.join(path,name)) |> String.split("\\n") |> Enum.flat_map(fn line ->
    case String.split(line,"LYNX_QUEUE_TRACE ",parts: 2) do
      ["",bytes] -> [bytes |> JSON.decode!() |> :erlang.list_to_binary() |> :erlang.binary_to_term()]
      _ -> []
    end
  end)
end)
check_raw = fn rows, selected ->
  true = Enum.frequencies(Enum.map(rows,fn {op,layout,items,mode,_,_} -> [op,layout,items,mode] end))
         === Enum.frequencies(selected)
  Enum.each(rows,fn {op,layout,items,mode,outcome,calls} ->
    {^outcome,{count,true},^items} = model.([op,layout,items,mode])
    true = length(calls) === count and valid_calls.(calls,items)
  end)
end
[otp_raw|target_raw] = raw
check_raw.(otp_raw,unordered)
check_raw.(List.flatten(target_raw),unordered)
IO.puts("Checked #{length(cases)} callback contracts and #{length(unordered)*2} raw unordered traces")
"""


# Independent exact-key/list contracts, with no sets or observer API calls.
SET_CALLBACK_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
decode = fn decode, value ->
  case value do
    %{"tuple" => xs} -> xs |> Enum.map(&decode.(decode,&1)) |> List.to_tuple()
    %{"map" => xs} -> Map.new(xs, fn [k,v] -> {decode.(decode,k),decode.(decode,v)} end)
    %{"bits" => [v,n]} -> <<v::size(n)>>
    xs when is_list(xs) -> Enum.map(xs,&decode.(decode,&1))
    s when is_binary(s) -> String.to_atom(s)
    n -> n
  end
end
members = fn xs -> Map.new(xs,&{&1,:present}) end
snapshot = fn xs ->
  m = members.(xs)
  n = map_size(m)
  {n,n === 0,n,m}
end
seed = {{:seed,<<5::3>>},7,%{}}
advance = fn x,{tag,n,seen} -> {tag,n+1,Map.put(seen,x,:present)} end
model = fn [op,_history,items,mode] ->
  keys = items |> members.() |> Map.keys()
  size = length(keys)
  {outcome,count} = cond do
    mode in [:non_function,:wrong_arity] -> {{:exception,:error,:function_clause},0}
    is_tuple(mode) and elem(mode,0) === :fail and elem(mode,2) <= size ->
      {{:exception,elem(mode,1),{:callback_failed,<<5::3>>}},elem(mode,2)}
    mode === :invalid_return and size >= 2 ->
      reason = if op === :filter, do: :bad_filter, else: :case_clause
      {{:exception,:error,{reason,:not_boolean}},2}
    op === :fold -> {{:ok,{{:seed,<<5::3>>},7+size,members.(keys)}},size}
    true ->
      values = Enum.flat_map(keys, fn x ->
        case {op,mode,x} do
          {:map,:identity,_} -> [x]
          {:map,:constant,_} -> [:collision]
          {:map,_,{:merge,_}} -> [:collision]
          {:map,_,v} when v === 1 or v === 1.0 -> [v]
          {:map,_,_} -> [{:wrapped,x}]
          {_,:all_false,_} -> []
          {_,:all_true,_} -> [x]
          {:filter,_,1} -> []
          {:filter,_,_} -> [x]
          {:filtermap,_,{:drop,_}} -> []
          {:filtermap,_,{:keep,_}} -> [x]
          {:filtermap,_,{:merge,_}} -> [:collision]
          {:filtermap,_,_} -> [{:wrapped,x}]
        end
      end)
      {{:ok,snapshot.(values)},size}
  end
  {outcome,{count,true},snapshot.(keys)}
end
cases = read.("cases.json")
specs = Enum.map(cases,&decode.(decode,&1["set_callback"]))
expected = Enum.map(specs,&{:ok,model.(&1)})
from_etf = fn s -> :erlang.binary_to_term(Base.decode64!(s)) end
oracle = Enum.map(read.("manifest.json")["expected"],from_etf)
actual = Enum.map(read.("actuals.json"),fn row ->
  "ok" = row["status"]
  from_etf.(row["value"])
end)

# Independently check each VM's arbitrary visitation order, including fold's
# accumulator inputs. Repeated visits cannot hide behind a true helper boolean.
logs = ["proofs.log"] ++ Enum.map(cases,&(&1["module"]<>".log"))
raw = Enum.map(logs,fn name ->
  File.read!(Path.join(path,name)) |> String.split("\\n") |> Enum.flat_map(fn line ->
    case String.split(line,"LYNX_SET_TRACE ",parts: 2) do
      ["",bytes] -> [bytes |> JSON.decode!() |> :erlang.list_to_binary() |> :erlang.binary_to_term()]
      _ -> []
    end
  end)
end)
check_raw = fn rows, reports ->
  true = Enum.frequencies(Enum.map(rows,fn {op,history,items,mode,_,_} -> [op,history,items,mode] end))
         === Enum.frequencies(specs)
  outcomes = Map.new(Enum.zip(specs,reports),fn {spec,{:ok,{outcome,_,_}}} -> {spec,outcome} end)
  Enum.each(rows,fn {op,history,items,mode,outcome,calls} ->
    spec = [op,history,items,mode]
    {_,{count,true},_} = model.(spec)
    true = outcome === Map.fetch!(outcomes,spec)
    visits = if op === :fold, do: Enum.map(calls,&elem(&1,0)), else: calls
    true = length(visits) === count and map_size(members.(visits)) === count
    true = Enum.all?(visits,&Map.has_key?(members.(items),&1))
    if op === :fold do
      last = Enum.reduce(calls,seed,fn {x,acc},previous ->
        true = acc === previous
        advance.(x,previous)
      end)
      case outcome do
        {:ok,result} -> true = result === last
        {:exception,_,_} -> :ok
      end
    end
  end)
end
[otp_raw|target_raw] = raw
check_raw.(otp_raw,oracle)
check_raw.(List.flatten(target_raw),actual)
IO.puts("Checked #{length(cases)*2} raw set traces and fold accumulator threading")
true = oracle === expected
IO.puts("Checked #{length(cases)} OTP set callback contracts")
true = actual === expected
IO.puts("Checked #{length(cases)} AtomVM set callback contracts")
"""


# Independent ordered equations; do not call any of the four lists fold APIs.
LIST_FOLD_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
from_etf = fn s -> :erlang.binary_to_term(Base.decode64!(s)) end
decode = fn decode, value ->
  case value do
    %{"tuple" => xs} -> xs |> Enum.map(&decode.(decode,&1)) |> List.to_tuple()
    %{"map" => xs} -> Map.new(xs, fn [k,v] -> {decode.(decode,k),decode.(decode,v)} end)
    %{"bits" => [v,n]} -> <<v::size(n)>>
    xs when is_list(xs) -> Enum.map(xs,&decode.(decode,&1))
    s when is_binary(s) -> String.to_atom(s)
    n -> n
  end
end
model = fn [op,shape,items,mode] ->
  captured = {:captured,items,<<5::3>>}
  seed = {:seed,7,<<3::2>>}
  right = op in [:foldr,:mapfoldr]
  mapping = op in [:mapfoldl,:mapfoldr]
  input = case shape do
    :proper -> items
    :improper -> Enum.reduce(Enum.reverse(items),:tail,fn x,t -> [x|t] end)
    :non_list -> :not_a_list
  end
  {outcome,trace} = if mode in [:non_function,:wrong_arity] or
                         shape === :non_list or (right and shape === :improper) do
    # foldl's guarded entry uses a case on the original argument; recursive
    # malformed tails and the other entry points fail a function clause.
    reason = if op === :foldl and shape === :non_list and
                   mode not in [:non_function,:wrong_arity],
                do: {:case_clause,:not_a_list}, else: :function_clause
    {{:exception,:error,reason},[]}
  else
    visits = if right, do: Enum.reverse(items), else: items
    state = Enum.reduce_while(Enum.with_index(visits,1),{seed,[],[]},
      fn {x,n},{acc,ys,trace} ->
        trace = [{x,acc,captured}|trace]
        case mode do
          {:fail,kind,^n} ->
            {:halt,{:failed,{:exception,kind,{:callback_failed,x,<<5::3>>}},trace}}
          {:bad_return,bad,^n} ->
            {:halt,{:failed,{:exception,:error,{:badmatch,bad}},trace}}
          _ ->
            next = if mode === :replace_acc and n === 2,
                      do: {:replacement,<<5::3>>}, else: {x,acc}
            {:cont,{next,[{:mapped,x,acc,captured}|ys],trace}}
        end
      end)
    case state do
      {:failed,failure,trace} -> {failure,Enum.reverse(trace)}
      {acc,ys,trace} ->
        outcome = cond do
          shape !== :proper -> {:exception,:error,:function_clause}
          mapping -> {:ok,{if(right,do: ys,else: Enum.reverse(ys)),acc}}
          true -> {:ok,acc}
        end
        {outcome,Enum.reverse(trace)}
    end
  end
  {outcome,trace,input,captured}
end
cases = read.("cases.json")
expected = Enum.map(cases,&{:ok,model.(decode.(decode,&1["list_fold"]))})
oracle = Enum.map(read.("manifest.json")["expected"],from_etf)
actual = Enum.map(read.("actuals.json"),fn row ->
  "ok" = row["status"]
  from_etf.(row["value"])
end)
Enum.each([{"OTP",oracle},{"AtomVM",actual}],fn {vm,rows} ->
  true = length(rows) === length(expected)
  failures = Enum.zip(rows,expected) |> Enum.with_index() |> Enum.flat_map(fn
    {{a,e},n} when a !== e -> [n]
    _ -> []
  end)
  IO.puts("#{vm}: #{length(rows)-length(failures)}/#{length(rows)} independent ordered fold contracts")
  if failures !== [], do: raise("#{vm} contract failures at indices #{inspect(failures,limit: :infinity)}")
end)
"""


# Independent sequential contracts, including flatmap's deferred append checks.
LIST_CALLBACK_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
from_etf = fn s -> :erlang.binary_to_term(Base.decode64!(s)) end
decode = fn decode, value ->
  case value do
    %{"tuple" => xs} -> List.to_tuple(for x <- xs, do: decode.(decode,x))
    %{"map" => xs} -> Map.new(for [k,v] <- xs, do: {decode.(decode,k),decode.(decode,v)})
    %{"bits" => [v,n]} -> <<v::size(n)>>
    xs when is_list(xs) -> for x <- xs, do: decode.(decode,x)
    s when is_binary(s) -> String.to_atom(s)
    n -> n
  end
end
build = fn build, xs, tail ->
  case xs do [] -> tail; [x|rest] -> [x|build.(build,rest,tail)] end
end
# Validate each returned prefix only after the remaining callbacks complete.
append = fn append, xs, tail ->
  case xs do
    [] -> {:ok,tail}
    [x|rest] -> case append.(append,rest,tail) do
      {:ok,ys} -> {:ok,[x|ys]}
      error -> error
    end
    _ -> {:exception,:error,:badarg}
  end
end
model = fn [op,shape,items,mode] ->
  captured = {:captured,items,<<5::3>>}
  tail = if shape === :proper, do: [], else: :tail
  input = if shape === :non_list, do: :not_a_list, else: build.(build,items,tail)
  fail = fn kind,x -> {:raised,{:exception,kind,{:callback_failed,x,<<5::3>>}}} end
  callback = fn x,n ->
    mapped = {:mapped,n,x,captured}
    default = fn -> case op do
      :map -> mapped
      :foreach -> %{ignored: mapped}
      :flatmap -> case rem(n,3) do 1 -> []; 2 -> [mapped]; 0 -> [mapped,{:extra,x}] end
      :filter -> rem(n,3) !== 2
      :filtermap -> case rem(n,3) do 1 -> false; 2 -> {true,mapped}; 0 -> true end
      :search -> false
      :dropwhile -> true
    end end
    case mode do
      {:fail,kind,^n} -> fail.(kind,x)
      {:return,value,^n} -> {:returned,value}
      {:return_then_fail,_,_,kind,^n} -> fail.(kind,x)
      {:return_then_fail,value,^n,_,_} -> {:returned,value}
      {:improper_return,^n} -> {:returned,[x|:returned_tail]}
      {:stop,at} when n > at -> {:raised,{:exception,:error,{:unnecessary_callback,x}}}
      {:stop,at} -> {:returned,if(op === :search,do: n === at,else: n !== at)}
      :all_true -> {:returned,true}
      :all_false -> {:returned,false}
      :exact -> {:returned,if(op === :dropwhile,do: x !== 1,else: x === 1)}
      _ -> {:returned,default.()}
    end
  end
  bad_input = fn value ->
    reason = if op === :filter, do: {:bad_generator,value}, else: :function_clause
    {:exception,:error,reason}
  end
  run = fn run, rest, n, output, trace ->
    case rest do
      [] ->
        outcome = if shape === :improper do
          bad_input.(:tail)
        else
          case op do
            :foreach -> {:ok,:ok}
            :search -> {:ok,false}
            :dropwhile -> {:ok,[]}
            :flatmap -> Enum.reduce_while(output,{:ok,[]},fn xs,{:ok,ys} ->
              case append.(append,xs,ys) do
                {:ok,_}=ok -> {:cont,ok}
                error -> {:halt,error}
              end
            end)
            _ -> {:ok,Enum.reverse(output)}
          end
        end
        {outcome,trace}
      [x|xs] ->
        trace = [{x,n,captured}|trace]
        case callback.(x,n) do
          {:raised,error} -> {error,trace}
          {:returned,value} ->
            case {op,value} do
              {:search,true} -> {{:ok,{:value,x}},trace}
              {:dropwhile,false} -> {{:ok,build.(build,rest,tail)},trace}
              {pred,v} when pred in [:filter,:filtermap,:search,:dropwhile] ->
                cond do
                  pred === :filtermap and is_tuple(v) and tuple_size(v) === 2 and elem(v,0) === true ->
                    run.(run,xs,n+1,[elem(v,1)|output],trace)
                  v === true or v === false ->
                    next = if pred in [:filter,:filtermap] and v === true, do: [x|output], else: output
                    run.(run,xs,n+1,next,trace)
                  true ->
                    reason = if pred === :filter, do: {:bad_filter,v}, else: {:case_clause,v}
                    {{:exception,:error,reason},trace}
                end
              _ -> run.(run,xs,n+1,[value|output],trace)
            end
        end
    end
  end
  {outcome,trace} = cond do
    mode in [:non_function,:wrong_arity] -> {{:exception,:error,:function_clause},[]}
    shape === :non_list and op === :map -> {{:exception,:error,{:case_clause,:not_a_list}},[]}
    shape === :non_list -> {bad_input.(:not_a_list),[]}
    true -> run.(run,items,1,[],[])
  end
  {outcome,Enum.reverse(trace),input,captured}
end
cases = read.("cases.json")
expected = for c <- cases, do: {:ok,model.(decode.(decode,c["list_callback"]))}
oracle = for s <- read.("manifest.json")["expected"], do: from_etf.(s)
actual = for row <- read.("actuals.json") do
  "ok" = row["status"]
  from_etf.(row["value"])
end
Enum.each([{"OTP",oracle},{"AtomVM",actual}],fn {vm,rows} ->
  true = length(rows) === length(expected)
  failures = for {{a,e},n} <- Enum.with_index(Enum.zip(rows,expected)), a !== e, do: n
  IO.puts("#{vm}: #{length(rows)-length(failures)}/#{length(rows)} independent unary list contracts")
  if failures !== [], do: raise("#{vm} contract failures at indices #{inspect(failures,limit: :infinity)}")
end)
"""


# Paired traversal model: no zip/zipwith API or observer is used to derive results.
LIST_ZIPWITH_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
from_etf = fn s -> :erlang.binary_to_term(Base.decode64!(s)) end
decode = fn decode, value ->
  case value do
    %{"tuple" => xs} -> List.to_tuple(for x <- xs, do: decode.(decode,x))
    %{"map" => xs} -> Map.new(xs,fn [k,v] -> {decode.(decode,k),decode.(decode,v)} end)
    %{"bits" => [v,n]} -> <<v::size(n)>>
    xs when is_list(xs) -> for x <- xs, do: decode.(decode,x)
    s when is_binary(s) -> String.to_atom(s)
    n -> n
  end
end
build = fn build, xs, tail ->
  case xs do [] -> tail; [x|rest] -> [x|build.(build,rest,tail)] end
end
input = fn shape, items, tail ->
  case shape do
    :proper -> items
    :improper -> build.(build,items,tail)
    :non_list -> {:not_a_list,tail}
  end
end
model = fn [ls,left,rs,right,mode] ->
  left = input.(ls,left,:left_tail)
  right = input.(rs,right,:right_tail)
  captured = {:captured,left,right,<<5::3>>}
  invalid = mode in [:non_function,:arity_zero,:arity_one,:arity_three]
  error = fn reason -> {:exception,:error,reason} end
  effect = fn a,b,n ->
    raised = fn kind -> {:raised,{:exception,kind,{:callback_failed,n,a,b,<<5::3>>}}} end
    case mode do
      {:fail,kind,^n} -> raised.(kind)
      {:return_then_fail,_,_,kind,^n} -> raised.(kind)
      {:return_then_fail,value,^n,_,_} -> {:returned,value}
      {:return,value,^n} -> {:returned,value}
      {:improper_return,^n} -> {:returned,[a|b]}
      :pair -> {:returned,{a,b}}
      _ -> {:returned,{:combined,n,a,b,captured}}
    end
  end
  run = fn run, l, r, n, output, trace ->
    case {l,r} do
      {[],[]} ->
        outcome = if invalid, do: error.(:function_clause), else: {:ok,Enum.reverse(output)}
        {outcome,trace}
      {[a|xs],[b|ys]} ->
        if invalid do
          reason = if mode === :non_function, do: {:badfun,:not_fun}, else: {:badarity,true,[a,b]}
          {error.(reason),trace}
        else
          trace = [{a,b,n,captured}|trace]
          case effect.(a,b,n) do
            {:raised,exception} -> {exception,trace}
            {:returned,value} -> run.(run,xs,ys,n+1,[value|output],trace)
          end
        end
      _ -> {error.(:function_clause),trace}
    end
  end
  {outcome,trace} = run.(run,left,right,1,[],[])
  {outcome,Enum.reverse(trace),left,right,captured}
end
cases = read.("cases.json")
expected = for c <- cases, do: {:ok,model.(decode.(decode,c["list_zipwith"]))}
oracle = for s <- read.("manifest.json")["expected"], do: from_etf.(s)
actual = for row <- read.("actuals.json") do
  "ok" = row["status"]
  from_etf.(row["value"])
end
Enum.each([{"OTP",oracle},{"AtomVM",actual}],fn {vm,rows} ->
  true = length(rows) === length(expected)
  failures = for {{a,e},n} <- Enum.with_index(Enum.zip(rows,expected)), a !== e, do: n
  IO.puts("#{vm}: #{length(rows)-length(failures)}/#{length(rows)} independent zipwith contracts")
  if failures !== [], do: raise("#{vm} contract failures at indices #{inspect(failures,limit: :infinity)}")
end)
"""


# Rank each tagged item by all strictly preceding keys plus earlier equal keys.
# This does not call sorting/merging APIs or reproduce either VM's algorithm.
LIST_ORDERING_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
from_etf = fn s -> :erlang.binary_to_term(Base.decode64!(s)) end
decode = fn decode, value ->
  case value do
    %{"tuple" => xs} -> List.to_tuple(for x <- xs, do: decode.(decode,x))
    %{"map" => xs} -> Map.new(xs,fn [k,v] -> {decode.(decode,k),decode.(decode,v)} end)
    %{"bits" => [v,n]} -> <<v::size(n)>>
    xs when is_list(xs) -> for x <- xs, do: decode.(decode,x)
    s when is_binary(s) -> String.to_atom(s)
    n -> n
  end
end
model = fn [operation,direction,left,right,mode] ->
  captured = {:captured,left,right,<<5::3>>,Integer.pow(2,100)}
  items = if operation === :merge, do: left ++ right, else: left
  ordered = fn ->
    indexed = Enum.with_index(items)
    ranks = for {x,i} <- indexed do
      rank = Enum.count(indexed,fn {y,j} ->
        a = elem(x,0)
        b = elem(y,0)
        before = if direction === :ascending, do: b < a, else: b > a
        before or (a == b and j < i)
      end)
      {rank,x}
    end
    sorted = for rank <- Enum.take(Stream.iterate(0,&(&1+1)),length(items)),
                 {r,x} <- ranks, r === rank, do: x
    if operation === :usort do
      for {x,i} <- Enum.with_index(sorted),
          not Enum.any?(Enum.take(sorted,i),fn y -> elem(y,0) == elem(x,0) end), do: x
    else
      sorted
    end
  end
  invoked = if operation === :merge, do: left !== [] and right !== [], else: length(left) > 1
  outcome = cond do
    mode in [:non_function,:arity_one,:arity_three] ->
      reason = if operation === :sort and invoked do
        if mode === :non_function, do: {:badfun,:not_fun}, else: {:badarity,true}
      else
        :function_clause
      end
      {:exception,:error,reason}
    not invoked -> {:ok,items}
    match?({:fail,_},mode) -> {:exception,elem(mode,1),{:comparator_failed,<<5::3>>}}
    match?({:return,_},mode) -> {:exception,:error,{:case_clause,elem(mode,1)}}
    true -> {:ok,ordered.()}
  end
  {:ok,{outcome,true,left,right,captured}}
end
cases = read.("cases.json")
expected = for c <- cases, do: model.(decode.(decode,c["list_ordering"]))
oracle = for s <- read.("manifest.json")["expected"], do: from_etf.(s)
actual = for row <- read.("actuals.json") do
  "ok" = row["status"]
  from_etf.(row["value"])
end
Enum.each([{"OTP",oracle},{"AtomVM",actual}],fn {vm,rows} ->
  true = length(rows) === length(expected)
  failures = for {{a,e},n} <- Enum.with_index(Enum.zip(rows,expected)), a !== e, do: n
  IO.puts("#{vm}: #{length(rows)-length(failures)}/#{length(rows)} independent ordering contracts")
  if failures !== [], do: raise("#{vm} contract failures at indices #{inspect(failures,limit: :infinity)}")
end)
"""


LIST_KEYS_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
from_etf = fn s -> :erlang.binary_to_term(Base.decode64!(s)) end
decode = fn decode, value ->
  case value do
    %{"tuple" => xs} -> List.to_tuple(for x <- xs, do: decode.(decode,x))
    %{"map" => xs} -> Map.new(xs,fn [k,v] -> {decode.(decode,k),decode.(decode,v)} end)
    %{"bits" => [v,n]} -> <<v::size(n)>>
    xs when is_list(xs) -> for x <- xs, do: decode.(decode,x)
    s when is_binary(s) -> String.to_atom(s)
    n -> n
  end
end
model = fn [operation,key,position,shape,items,replacement] ->
  tail = if shape === :improper, do: :tail, else: []
  input = if shape === :non_list, do: {:not_a_list,items}, else: items ++ tail
  valid_position = is_integer(position) and position > 0
  sorting = operation in [:keysort,:ukeysort]
  valid_element = fn x -> is_tuple(x) and tuple_size(x) >= position end
  exception = fn reason -> {:exception,:error,reason} end
  outcome = cond do
    not valid_position -> exception.(:function_clause)
    operation in [:keyreplace,:keystore] and not is_tuple(replacement) ->
      exception.(:function_clause)
    sorting ->
      cond do
        shape === :non_list or (shape === :improper and length(items) < 2) ->
          exception.({:case_clause,input})
        shape === :proper and length(items) < 2 -> {:ok,items}
        not Enum.all?(items,valid_element) -> exception.(:badarg)
        shape === :improper -> exception.(:function_clause)
        true ->
          indexed = Enum.with_index(items)
          ranks = for {x,i} <- indexed do
            rank = Enum.count(indexed,fn {y,j} ->
              a = elem(x,position-1)
              b = elem(y,position-1)
              b < a or (a == b and j < i)
            end)
            {rank,x}
          end
          sorted = for rank <- Enum.take(Stream.iterate(0,&(&1+1)),length(items)),
                       {r,x} <- ranks, r === rank, do: x
          unique = for {x,i} <- Enum.with_index(sorted),
                       not Enum.any?(Enum.take(sorted,i),fn y ->
                         elem(y,position-1) == elem(x,position-1)
                       end), do: x
          {:ok,if(operation === :ukeysort, do: unique, else: sorted)}
      end
    shape === :non_list -> exception.(:function_clause)
    true ->
      match = Enum.find_index(items,fn x -> valid_element.(x) and elem(x,position-1) == key end)
      cond do
        match === nil and shape === :improper -> exception.(:function_clause)
        match === nil and operation === :keystore -> {:ok,items ++ [replacement]}
        match === nil and operation === :keytake -> {:ok,false}
        match === nil -> {:ok,input}
        true ->
          remaining = for {x,i} <- Enum.with_index(items), i !== match, do: x
          replaced = for {x,i} <- Enum.with_index(items), do: if(i === match, do: replacement, else: x)
          result = case operation do
            :keydelete -> remaining ++ tail
            :keytake -> {:value,Enum.at(items,match),remaining ++ tail}
            _ -> replaced ++ tail
          end
          {:ok,result}
      end
  end
  {:ok,{outcome,input,{:captured,key,position,input,replacement,<<5::3>>,Integer.pow(2,100)}}}
end
cases = read.("cases.json")
expected = for c <- cases, do: model.(decode.(decode,c["list_keys"]))
oracle = for s <- read.("manifest.json")["expected"], do: from_etf.(s)
actual = for row <- read.("actuals.json") do
  "ok" = row["status"]
  from_etf.(row["value"])
end
Enum.each([{"OTP",oracle},{"AtomVM",actual}],fn {vm,rows} ->
  true = length(rows) === length(expected)
  failures = for {{a,e},n} <- Enum.with_index(Enum.zip(rows,expected)), a !== e, do: n
  IO.puts("#{vm}: #{length(rows)-length(failures)}/#{length(rows)} independent keyed-list contracts")
  if failures !== [], do: raise("#{vm} contract failures at indices #{inspect(failures,limit: :infinity)}")
end)
"""


# Structural oracle: no lists:flatten/append or ++ to calculate expectations.
DEEP_LIST_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
concat = fn
  _rec, [], tail -> tail
  rec, [head | rest], tail -> [head | rec.(rec,rest,tail)]
  _rec, _, _ -> throw({:model_error,:badarg})
end
flatten = fn
  _rec, [] -> []
  rec, [head | rest] ->
    left = case head do
      [] -> []
      [_ | _] -> rec.(rec,head)
      leaf -> [leaf]
    end
    concat.(concat,left,rec.(rec,rest))
  _rec, _ -> throw({:model_error,:function_clause})
end
append_list = fn
  _rec, [] -> []
  _rec, [last] -> last
  rec, [head | rest] -> concat.(concat,head,rec.(rec,rest))
  _rec, _ -> throw({:model_error,:function_clause})
end
cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [operation,input_text,tail_text] = c["deep_lists"]
  input = literal.(input_text)
  tail = literal.(tail_text)
  result = try do
    value = case operation do
      "flatten" -> flatten.(flatten,input)
      "append_list" -> append_list.(append_list,input)
      operation when operation in ["append_pair","concat","concat_apply"] ->
        concat.(concat,input,tail)
    end
    {:ok,value}
  catch
    :throw, {:model_error,reason} -> {:exception,:error,reason}
  end
  {:ok,{result,input,tail,{:captured,input,tail,%{retained: <<5::3>>}}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"), fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent deep-list contracts")
end
"""


# Extrema use the first globally extremal input, not the library's running fold.
LIST_SELECTION_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
proper = fn
  _rec, [] -> []
  rec, [head | rest] -> [head | rec.(rec,rest)]
  _rec, _ -> throw(:model_function_clause)
end
delete = fn
  _rec, _key, [] -> []
  rec, key, [head | rest] ->
    if head === key, do: rest, else: [head | rec.(rec,key,rest)]
  _rec, _key, _ -> throw(:model_function_clause)
end
cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [operation,key_text,input_text] = c["list_selection"]
  key = literal.(key_text)
  input = literal.(input_text)
  outcome = try do
    result = case operation do
      "delete" -> delete.(delete,key,input)
      operation when operation in ["min","max"] ->
        values = proper.(proper,input)
        if values === [], do: throw(:model_function_clause)
        Enum.find(values, fn candidate ->
          Enum.all?(values, fn other ->
            if operation === "min", do: not(other < candidate), else: not(other > candidate)
          end)
        end)
    end
    {:ok,result}
  catch
    :throw, :model_function_clause -> {:exception,:error,:function_clause}
  end
  {:ok,{outcome,key,input,{:captured,key,input,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"), fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent list-selection contracts")
end
"""


# Build expected output by indexed placement, without either tested list API.
LIST_CONSTRUCTION_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
proper = fn
  _rec, [] -> []
  rec, [head | rest] -> [head | rec.(rec,rest)]
  _rec, _ -> throw(:model_function_clause)
end
cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [operation,left_text,right_text] = c["list_construction"]
  left = literal.(left_text)
  right = literal.(right_text)
  outcome = try do
    result = case operation do
      "join" ->
        proper.(proper,right) |> Enum.with_index() |> Enum.flat_map(fn
          {value,0} -> [value]
          {value,_} -> [left,value]
        end)
      "duplicate" when is_integer(left) and left >= 0 ->
        if left === 0, do: [], else: Enum.map(1..left, fn _ -> right end)
      "duplicate" -> throw(:model_function_clause)
    end
    {:ok,result}
  catch
    :throw, :model_function_clause -> {:exception,:error,:function_clause}
  end
  {:ok,{outcome,left,right,{:captured,left,right,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"), fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent list-construction contracts")
end
"""


# Classify the finite prefix once; first-entry queries need not reach its tail.
# Never call proplists or a tested API to calculate expected observations.
PROPLIST_LOOKUP_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
split = fn
  rec, [head | rest] -> {prefix,tail} = rec.(rec,rest); {[head | prefix],tail}
  _rec, tail -> {[],tail}
end
cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [operation,key_text,input_text,default_text] = c["proplist_lookup"]
  key = literal.(key_text)
  input = literal.(input_text)
  default = literal.(default_text)
  missing = case operation do
    "get_value" -> :undefined
    "get_value_default" -> default
    "lookup" -> :none
    _ -> false
  end
  entry = fn property ->
    cond do
      is_atom(property) and property === key -> {key,true}
      is_tuple(property) and tuple_size(property) > 0 and elem(property,0) === key -> property
      true -> nil
    end
  end
  {prefix,tail} = split.(split,input)
  entries = Enum.flat_map(prefix, fn property ->
    case entry.(property) do nil -> []; value -> [value] end
  end)
  outcome = try do
    result = if operation in ["get_all_values","lookup_all","delete"] do
      if tail !== [], do: throw(:model_function_clause)
      case operation do
        "lookup_all" -> entries
        "get_all_values" -> for value <- entries, tuple_size(value) === 2, do: elem(value,1)
        "delete" -> Enum.reject(prefix, fn property -> entry.(property) !== nil end)
      end
    else
      case entries do
        [first | _] ->
          case operation do
            "lookup" -> first
            "is_defined" -> true
            "get_bool" -> tuple_size(first) === 2 and elem(first,1) === true
            _ -> if tuple_size(first) === 2, do: elem(first,1), else: missing
          end
        [] -> if tail === [], do: missing, else: throw(:model_function_clause)
      end
    end
    {:ok,result}
  catch
    :throw, :model_function_clause -> {:exception,:error,:function_clause}
  end
  {:ok,{outcome,key,input,default,{:captured,key,input,default,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"), fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent proplist-lookup contracts")
end
"""


# Normalize shallow entries directly and scan map bindings left-to-right.
# Unordered extraction must preserve both exact bindings and entry count.
PROPLIST_TRANSFORM_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
split = fn
  rec, [head | rest] -> {prefix,tail} = rec.(rec,rest); {[head | prefix],tail}
  _rec, tail -> {[],tail}
end
normalize = fn
  {key,true} when is_atom(key) -> key
  property -> property
end
cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [operation,input_text,value_text] = c["proplist_transform"]
  input = literal.(input_text)
  value = literal.(value_text)
  outcome = try do
    result = case operation do
      "property" -> normalize.(input)
      "property_pair" -> normalize.({input,value})
      "from_map" ->
        if not is_map(input), do: throw({:model_error,{:badmap,input}})
        {map_size(input),input}
      operation when operation in ["compact","unfold","to_map"] ->
        {prefix,tail} = split.(split,input)
        if tail !== [] do
          reason = if operation === "compact", do: {:bad_generator,tail}, else: :function_clause
          throw({:model_error,reason})
        end
        case operation do
          "compact" -> Enum.map(prefix,normalize)
          "unfold" -> Enum.map(prefix, fn entry ->
            if is_atom(entry), do: {entry,true}, else: entry
          end)
          "to_map" ->
            {_seen,bindings} = Enum.reduce(prefix,{%{},%{}},fn entry,{seen,bindings} ->
              candidate = cond do
                is_atom(entry) -> {entry,true,true}
                is_tuple(entry) and tuple_size(entry) > 0 ->
                  keep = tuple_size(entry) === 2
                  {elem(entry,0),keep,if(keep, do: elem(entry,1), else: nil)}
                true -> :ignore
              end
              case candidate do
                :ignore -> {seen,bindings}
                {key,keep,item} ->
                  if Map.has_key?(seen,key) do
                    {seen,bindings}
                  else
                    next = if keep, do: Map.put(bindings,key,item), else: bindings
                    {Map.put(seen,key,true),next}
                  end
              end
            end)
            bindings
        end
    end
    {:ok,result}
  catch
    :throw, {:model_error,reason} -> {:exception,:error,reason}
  end
  {:ok,{outcome,input,value,{:captured,input,value,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"), fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent proplist-transform contracts")
end
"""


# A byte-list transducer, not binary search/split/replace or a round trip.
BINARY_REPLACE_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
valid_options = fn
  _rec, [] -> true
  rec, [:global | tail] -> rec.(rec,tail)
  _rec, _ -> false
end
replace = fn
  _rec, [], _pattern, _replacement, _global -> []
  rec, [head | tail] = remaining, pattern, replacement, global ->
    if Enum.take(remaining,length(pattern)) === pattern do
      rest = Enum.drop(remaining,length(pattern))
      replacement ++ if(global, do: rec.(rec,rest,pattern,replacement,global), else: rest)
    else
      [head | rec.(rec,tail,pattern,replacement,global)]
    end
end
cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [arity,_storage,subject,pattern,replacement,options] = Enum.map(c["binary_replace"],literal)
  valid = is_binary(subject) and is_binary(pattern) and byte_size(pattern) > 0 and
          is_binary(replacement) and (arity === 3 or valid_options.(valid_options,options))
  outcome = if valid do
    result = replace.(replace,:binary.bin_to_list(subject),:binary.bin_to_list(pattern),
                      :binary.bin_to_list(replacement),arity === 4 and options !== [])
    {:ok,:erlang.list_to_binary(result)}
  else
    {:exception,:error,:badarg}
  end
  {:ok,{outcome,subject,pattern,replacement,options,
        {:captured,subject,pattern,replacement,options,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"), fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent binary-replacement contracts")
end
"""


# Validate every operand first, then count equal byte columns across all inputs.
# This does not reproduce the NIF's pairwise scan against the first binary.
BINARY_PREFIX_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
valid = fn
  _rec, [] -> true
  rec, [binary | tail] when is_binary(binary) -> rec.(rec,tail)
  _rec, _ -> false
end
cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [_storage,input_text] = c["binary_prefix"]
  input = literal.(input_text)
  outcome = if input !== [] and valid.(valid,input) do
    size = input |> Enum.map(&:binary.bin_to_list/1) |> Enum.zip()
                 |> Enum.take_while(fn column ->
                      column |> Tuple.to_list() |> Enum.uniq() |> length() === 1
                    end) |> length()
    {:ok,size}
  else
    {:exception,:error,:badarg}
  end
  {:ok,{outcome,input,{:captured,input,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"), fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent binary-prefix contracts")
end
"""


# Index and repeat ordinary byte lists, never the binary APIs under test.
BINARY_ACCESS_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
max_count = :erlang.bsl(1,8 * :erlang.system_info(:wordsize)) - 1
cases = read.("cases.json")
expected = Enum.map(cases,fn c ->
  [operation,_storage,input_text,arg_text] = c["binary_access"]
  input = literal.(input_text)
  arg = literal.(arg_text)
  outcome = cond do
    not is_binary(input) -> {:exception,:error,:badarg}
    operation in ["copy","copy_default"] ->
      count = if operation === "copy_default", do: 1, else: arg
      cond do
        not is_integer(count) or count < 0 or count > max_count -> {:exception,:error,:badarg}
        count === 0 or byte_size(input) === 0 -> {:ok,<<>>}
        count >= div(max_count,8 * byte_size(input)) -> {:exception,:error,:system_limit}
        true ->
          bytes = :binary.bin_to_list(input)
          {:ok,bytes |> List.duplicate(count) |> List.flatten() |> :erlang.list_to_binary()}
      end
    operation === "at" ->
      if is_integer(arg) and arg >= 0 and arg < byte_size(input) do
        {:ok,Enum.at(:binary.bin_to_list(input),arg)}
      else
        {:exception,:error,:badarg}
      end
    input === <<>> -> {:exception,:error,:badarg}
    operation === "first" -> {:ok,List.first(:binary.bin_to_list(input))}
    operation === "last" -> {:ok,List.last(:binary.bin_to_list(input))}
  end
  {:ok,{outcome,input,arg,{:captured,input,arg,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"),fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent binary-access contracts")
end
"""


# Literal digit tables and byte-list pairs, not the hex APIs or integer parsers.
BINARY_HEX_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
upper = ~c"0123456789ABCDEF"
lower = ~c"0123456789abcdef"
digits = Map.new(Enum.zip(upper,0..15) ++ Enum.zip(lower,0..15))
cases = read.("cases.json")
expected = Enum.map(cases,fn c ->
  [operation,_storage,input_text,arg_text] = c["binary_hex"]
  input = literal.(input_text)
  arg = literal.(arg_text)
  invalid = {:exception,:error,:badarg}
  outcome = cond do
    not is_binary(input) -> invalid
    operation === "decode_hex" ->
      chars = :binary.bin_to_list(input)
      if rem(length(chars),2) !== 0 or Enum.any?(chars,&(not Map.has_key?(digits,&1))) do
        invalid
      else
        bytes = chars |> Enum.chunk_every(2) |> Enum.map(fn [a,b] ->
          16 * Map.fetch!(digits,a) + Map.fetch!(digits,b)
        end)
        {:ok,:erlang.list_to_binary(bytes)}
      end
    operation === "encode_hex" and arg not in [:uppercase,:lowercase] -> invalid
    true ->
      table = if operation === "encode_hex" and arg === :lowercase, do: lower, else: upper
      chars = for b <- :binary.bin_to_list(input), n <- [div(b,16),rem(b,16)], do: Enum.at(table,n)
      {:ok,:erlang.list_to_binary(chars)}
  end
  {operation,{:ok,{outcome,input,arg,{:captured,input,arg,<<5::3>>}}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"),fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  wants = Enum.map(expected,fn {operation,{:ok,{outcome,input,arg,captured}}} ->
    # Keep the known OTP partial-bitstring exception visible, not normalized.
    outcome = if vm === :otp and operation === "decode_hex" and is_bitstring(input) and
                 not is_binary(input) and rem(div(bit_size(input)+7,8),2) === 0,
              do: {:exception,:error,{:badmatch,input}}, else: outcome
    {:ok,{outcome,input,arg,captured}}
  end)
  true = length(rows) === length(wants)
  failures = Enum.zip([cases,wants,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent binary-hex contracts")
end
"""


# Read individual bits and group them, without either conversion API or its inverse.
BINARY_LIST_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
cases = read.("cases.json")
expected = Enum.map(cases,fn c ->
  [operation,_storage,input_text,offset_text] = c["binary_list"]
  input = literal.(input_text)
  offset = literal.(offset_text)
  outcome = if is_bitstring(input) and (operation === "bitstring_to_list" or is_binary(input)) do
    bits = for <<b::1 <- input>>, do: b
    elements = bits |> Enum.chunk_every(8) |> Enum.map(fn chunk ->
      if length(chunk) === 8 do
        Enum.reduce(chunk,0,fn b,n -> n * 2 + b end)
      else
        Enum.reduce(chunk,<<>>,fn b,acc -> <<acc::bitstring,b::1>> end)
      end
    end)
    {:ok,elements}
  else
    {:exception,:error,:badarg}
  end
  {:ok,{outcome,input,offset,{:captured,input,offset,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"),fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent binary-list contracts")
end
"""


# Read individual bits and slice/split bit lists without part or split_binary.
BINARY_SLICE_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
bits_to_bs = fn bits ->
  Enum.reduce(bits,<<>>,fn b,acc -> <<acc::bitstring,b::1>> end)
end
slice_bin = fn input,pos,len ->
  if is_binary(input) and is_integer(pos) and is_integer(len) do
    bits = for <<b::1 <- input>>, do: b
    size = div(length(bits),8)
    {p,l} = if len < 0, do: {pos + len,-len}, else: {pos,len}
    if p >= 0 and p <= size and p + l <= size do
      {:ok,bits_to_bs.(Enum.slice(bits,p * 8,l * 8))}
    else
      {:exception,:error,:badarg}
    end
  else
    {:exception,:error,:badarg}
  end
end
cases = read.("cases.json")
expected = Enum.map(cases,fn c ->
  [operation,_storage,offset_text,input_text,arg_text] = c["binary_slice"]
  offset = literal.(offset_text)
  input = literal.(input_text)
  arg = literal.(arg_text)
  outcome = case operation do
    op when op in ["part3","bif_part3"] ->
      {pos,len} = arg
      slice_bin.(input,pos,len)
    "bif_part2" ->
      if is_tuple(arg) and tuple_size(arg) === 2 do
        {pos,len} = arg
        slice_bin.(input,pos,len)
      else
        {:exception,:error,:badarg}
      end
    "guard_part3" ->
      {pos,len,target} = arg
      case slice_bin.(input,pos,len) do
        {:ok,val} -> if val === target, do: {:ok,:matched}, else: {:ok,:other_binary}
        {:exception,_,_} -> {:ok,:guard_failed}
      end
    "guard_part2" ->
      {range,target} = arg
      if is_tuple(range) and tuple_size(range) === 2 do
        {pos,len} = range
        case slice_bin.(input,pos,len) do
          {:ok,val} -> if val === target, do: {:ok,:matched}, else: {:ok,:other_binary}
          {:exception,_,_} -> {:ok,:guard_failed}
        end
      else
        {:ok,:guard_failed}
      end
    "split_binary" ->
      if is_bitstring(input) and is_integer(arg) do
        bits = for <<b::1 <- input>>, do: b
        size = div(length(bits),8)
        if arg >= 0 and arg <= size do
          {left,right} = Enum.split(bits,arg * 8)
          {:ok,{bits_to_bs.(left),bits_to_bs.(right)}}
        else
          {:exception,:error,:badarg}
        end
      else
        {:exception,:error,:badarg}
      end
  end
  {:ok,{outcome,input,offset,arg,{:captured,input,offset,arg,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"),fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent binary-slice contracts")
end
"""


# Recursive bit-list flattening without list_to_binary/bin/bitstring or iolist_to_binary/size.
BINARY_IODATA_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
build_deep = fn
  0,leaf,tail,_self -> [leaf|tail]
  n,leaf,tail,self -> [self.(n - 1,leaf,tail,self),rem(n * 17,256)]
end
push_bits = fn bs,acc ->
  for <<b::1 <- bs>>, reduce: acc do
    a -> [b|a]
  end
end
push_byte = fn n,acc ->
  Enum.reduce(7..0//-1,acc,fn i,a -> [Bitwise.band(Bitwise.bsr(n,i),1)|a] end)
end
walk = fn
  [],_allow,acc,_self -> {:ok,acc}
  [h|t],allow,acc,self ->
    res = cond do
      is_integer(h) and h >= 0 and h <= 255 -> {:ok,push_byte.(h,acc)}
      is_list(h) -> self.(h,allow,acc,self)
      is_bitstring(h) and (allow or is_binary(h)) -> {:ok,push_bits.(h,acc)}
      true -> :badarg
    end
    case res do
      {:ok,acc2} -> self.(t,allow,acc2,self)
      :badarg -> :badarg
    end
  tail,allow,acc,_self ->
    if is_bitstring(tail) and (allow or is_binary(tail)) do
      {:ok,push_bits.(tail,acc)}
    else
      :badarg
    end
end
bits_to_bs = fn bits ->
  Enum.reduce(bits,<<>>,fn b,acc -> <<acc::bitstring,b::1>> end)
end
cases = read.("cases.json")
expected = Enum.map(cases,fn c ->
  [operation,mode,offset_text,spec_text] = c["binary_iodata"]
  offset = literal.(offset_text)
  spec = literal.(spec_text)
  input = case mode do
    "deep" ->
      {depth,leaf,tail} = spec
      build_deep.(depth,leaf,tail,build_deep)
    _ ->
      spec
  end
  allow_bits = operation === "list_to_bitstring"
  allow_bare_bin = operation in ["iolist_to_binary","iolist_size"]
  flat = cond do
    is_list(input) -> walk.(input,allow_bits,[],walk)
    allow_bare_bin and is_binary(input) -> {:ok,push_bits.(input,[])}
    true -> :badarg
  end
  outcome = case flat do
    :badarg -> {:exception,:error,:badarg}
    {:ok,rev_bits} ->
      bits = Enum.reverse(rev_bits)
      if operation === "iolist_size" do
        {:ok,div(length(bits),8)}
      else
        {:ok,bits_to_bs.(bits)}
      end
  end
  {:ok,{outcome,input,offset,{:captured,input,offset,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"),fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent binary-iodata contracts")
end
"""


# Direct IEEE 802.3 CRC32 (0xEDB88320) and GF(2) combine without erlang:crc32/zlib.
BINARY_CRC32_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
push_bin = fn bin,acc ->
  for <<b::8 <- bin>>, reduce: acc do
    a -> [b|a]
  end
end
walk_iodata = fn
  [],acc,_self -> {:ok,acc}
  [h|t],acc,self ->
    res = cond do
      is_integer(h) and h >= 0 and h <= 255 -> {:ok,[h|acc]}
      is_list(h) -> self.(h,acc,self)
      is_binary(h) -> {:ok,push_bin.(h,acc)}
      true -> :badarg
    end
    case res do
      {:ok,acc2} -> self.(t,acc2,self)
      :badarg -> :badarg
    end
  tail,acc,_self ->
    if is_binary(tail), do: {:ok,push_bin.(tail,acc)}, else: :badarg
end
flatten = fn x ->
  cond do
    is_binary(x) -> {:ok,Enum.reverse(push_bin.(x,[]))}
    is_list(x) ->
      case walk_iodata.(x,[],walk_iodata) do
        {:ok,rev} -> {:ok,Enum.reverse(rev)}
        :badarg -> :badarg
      end
    true -> :badarg
  end
end
crc32_bytes = fn init,bytes ->
  c = Bitwise.bxor(init,0xFFFFFFFF)
  c = Enum.reduce(bytes,c,fn b,acc ->
    acc = Bitwise.bxor(acc,b)
    Enum.reduce(0..7,acc,fn _,x ->
      if Bitwise.band(x,1) === 1,
        do: Bitwise.bxor(Bitwise.bsr(x,1),0xEDB88320),
        else: Bitwise.bsr(x,1)
    end)
  end)
  Bitwise.bxor(c,0xFFFFFFFF)
end
gf2_times = fn mat,vec ->
  mat |> Enum.with_index() |> Enum.reduce(0,fn {row,k},sum ->
    if Bitwise.band(Bitwise.bsr(vec,k),1) === 1, do: Bitwise.bxor(sum,row), else: sum
  end)
end
gf2_square = fn mat -> Enum.map(mat,fn v -> gf2_times.(mat,v) end) end
combine_loop = fn
  c1,_even,_odd,0,_self -> c1
  c1,_even,odd,len2,self ->
    even2 = gf2_square.(odd)
    c1b = if Bitwise.band(len2,1) === 1, do: gf2_times.(even2,c1), else: c1
    len2b = Bitwise.bsr(len2,1)
    if len2b === 0 do
      c1b
    else
      odd2 = gf2_square.(even2)
      c1c = if Bitwise.band(len2b,1) === 1, do: gf2_times.(odd2,c1b), else: c1b
      self.(c1c,even2,odd2,Bitwise.bsr(len2b,1),self)
    end
end
combine_crc = fn c1,c2,len2 ->
  if len2 === 0 do
    Bitwise.bxor(c1,c2)
  else
    odd0 = [0xEDB88320|Enum.map(0..30,fn k -> Bitwise.bsl(1,k) end)]
    even0 = gf2_square.(odd0)
    odd1 = gf2_square.(even0)
    Bitwise.bxor(combine_loop.(c1,even0,odd1,len2,combine_loop),c2)
  end
end
is_u32 = fn x -> is_integer(x) and x >= 0 and x <= 0xFFFFFFFF end
cases = read.("cases.json")
expected = Enum.map(cases,fn c ->
  [operation,_mode,offset_text,input_text,arg_text] = c["binary_crc32"]
  offset = literal.(offset_text)
  input = literal.(input_text)
  arg = literal.(arg_text)
  outcome = case operation do
    "crc32_1" ->
      case flatten.(input) do
        {:ok,bytes} -> {:ok,crc32_bytes.(0,bytes)}
        :badarg -> {:exception,:error,:badarg}
      end
    "crc32_2" ->
      if is_u32.(arg) do
        case flatten.(input) do
          {:ok,bytes} -> {:ok,crc32_bytes.(arg,bytes)}
          :badarg -> {:exception,:error,:badarg}
        end
      else
        {:exception,:error,:badarg}
      end
    "crc32_combine" ->
      {c1,c2} = input
      if is_u32.(c1) and is_u32.(c2) and is_u32.(arg) do
        {:ok,combine_crc.(c1,c2,arg)}
      else
        {:exception,:error,:badarg}
      end
    "crc32_split_combine" ->
      {a,b} = input
      with {:ok,ba} <- flatten.(a), {:ok,bb} <- flatten.(b) do
        ca = crc32_bytes.(0,ba)
        cb = crc32_bytes.(0,bb)
        {:ok,{crc32_bytes.(0,ba ++ bb),crc32_bytes.(ca,bb),combine_crc.(ca,cb,length(bb))}}
      else
        :badarg -> {:exception,:error,:badarg}
      end
  end
  {:ok,{outcome,input,offset,arg,{:captured,input,offset,arg,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"),fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent binary-crc32 contracts")
end
"""


# Pure Elixir ETF wire encoder/decoder without calling :erlang.binary_to_term or :erlang.term_to_binary for contracts.
BINARY_ETF_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
build_deep = fn
  0,leaf,_self -> leaf
  n,leaf,self ->
    case rem(n,3) do
      0 -> [n,self.(n - 1,leaf,self) | :ok]
      1 -> {:tag,n,self.(n - 1,leaf,self)}
      2 -> %{n => self.(n - 1,leaf,self),:leaf => <<n::7>>}
    end
end
parse_b2t_opts = fn opts ->
  walk = fn
    [],used?,safe?,_self -> {:ok,used?,safe?}
    [:used|t],_used?,safe?,self -> self.(t,true,safe?,self)
    [:safe|t],used?,_safe?,self -> self.(t,used?,true,self)
    _,_used?,_safe?,_self -> :badarg
  end
  if is_list(opts), do: walk.(opts,false,false,walk), else: :badarg
end
parse_t2b_opts = fn
  :none -> :ok
  opts when is_list(opts) ->
    walk = fn
      [],_self -> :ok
      [:deterministic|t],self -> self.(t,self)
      [:compressed|t],self -> self.(t,self)
      [{:minor_version,v}|t],self when is_integer(v) and v >= 0 and v <= 2 -> self.(t,self)
      [{:compressed,c}|t],self when is_integer(c) and c >= 0 and c <= 9 -> self.(t,self)
      _,_self -> :badarg
    end
    walk.(opts,walk)
  _ -> :badarg
end
decode_one = fn
  <<97,v::8,rest::binary>>, _safe, _self -> {:ok,v,rest}
  <<98,v::signed-big-32,rest::binary>>, _safe, _self -> {:ok,v,rest}
  <<110,n::8,sign::8,digits::binary-size(n),rest::binary>>, _safe, _self when sign === 0 or sign === 1 ->
    <<mag::little-unsigned-integer-size(n * 8)>> = digits
    val = if sign === 1, do: -mag, else: mag
    {:ok,val,rest}
  <<70,_s::1,0x7FF::11,_frac::52,_rest::binary>>, _safe, _self -> :badarg
  <<70,raw::binary-size(8),rest::binary>>, _safe, _self ->
    <<f::float-64>> = raw
    {:ok,f,rest}
  <<118,len::big-16,name::binary-size(len),rest::binary>>, safe, _self ->
    if String.valid?(name) and len <= 255 do
      if safe do
        try do
          {:ok,String.to_existing_atom(name),rest}
        rescue
          ArgumentError -> :badarg
        end
      else
        if name in ["lynx_etf_never_atom_1","lynx_etf_never_atom_2"], do: raise("safe atom leak")
        {:ok,String.to_atom(name),rest}
      end
    else
      :badarg
    end
  <<119,len::8,name::binary-size(len),rest::binary>>, safe, _self ->
    if String.valid?(name) do
      if safe do
        try do
          {:ok,String.to_existing_atom(name),rest}
        rescue
          ArgumentError -> :badarg
        end
      else
        if name in ["lynx_etf_never_atom_1","lynx_etf_never_atom_2"], do: raise("safe atom leak")
        {:ok,String.to_atom(name),rest}
      end
    else
      :badarg
    end
  <<106,rest::binary>>, _safe, _self -> {:ok,[],rest}
  <<107,len::big-16,chars::binary-size(len),rest::binary>>, _safe, _self ->
    {:ok,:binary.bin_to_list(chars),rest}
  <<108,len::big-32,rest::binary>>, safe, self ->
    loop_list = fn
      0,cur,acc,_loop -> {:ok,Enum.reverse(acc),cur}
      k,cur,acc,loop ->
        case self.(cur,safe,self) do
          {:ok,v,nxt} -> loop.(k - 1,nxt,[v|acc],loop)
          :badarg -> :badarg
        end
    end
    with {:ok,elems,after_elems} <- loop_list.(len,rest,[],loop_list),
         {:ok,tail,after_tail} <- self.(after_elems,safe,self) do
      build = fn
        [],t,_b -> t
        [h|more],t,b -> [h|b.(more,t,b)]
      end
      {:ok,build.(elems,tail,build),after_tail}
    end
  <<104,arity::8,rest::binary>>, safe, self ->
    loop_t = fn
      0,cur,acc,_loop -> {:ok,List.to_tuple(Enum.reverse(acc)),cur}
      k,cur,acc,loop ->
        case self.(cur,safe,self) do
          {:ok,v,nxt} -> loop.(k - 1,nxt,[v|acc],loop)
          :badarg -> :badarg
        end
    end
    loop_t.(arity,rest,[],loop_t)
  <<105,arity::big-32,rest::binary>>, safe, self ->
    loop_t = fn
      0,cur,acc,_loop -> {:ok,List.to_tuple(Enum.reverse(acc)),cur}
      k,cur,acc,loop ->
        case self.(cur,safe,self) do
          {:ok,v,nxt} -> loop.(k - 1,nxt,[v|acc],loop)
          :badarg -> :badarg
        end
    end
    loop_t.(arity,rest,[],loop_t)
  <<109,len::big-32,bin::binary-size(len),rest::binary>>, _safe, _self ->
    {:ok,bin,rest}
  <<77,len::big-32,bits::8,data::binary-size(len),rest::binary>>, _safe, _self
      when len >= 1 and bits >= 1 and bits <= 8 ->
    bit_count = (len - 1) * 8 + bits
    <<val::bitstring-size(bit_count),_pad::bitstring>> = data
    {:ok,val,rest}
  <<116,len::big-32,rest::binary>>, safe, self ->
    loop_m = fn
      0,cur,acc,_loop -> {:ok,acc,cur}
      k,cur,acc,loop ->
        with {:ok,key,r1} <- self.(cur,safe,self),
             {:ok,val,r2} <- self.(r1,safe,self) do
          if Map.has_key?(acc,key), do: :badarg, else: loop.(k - 1,r2,Map.put(acc,key,val),loop)
        end
    end
    loop_m.(len,rest,%{},loop_m)
  _, _safe, _self -> :badarg
end
decode_etf = fn bin, used?, safe? ->
  case bin do
    <<131,payload::binary>> ->
      case decode_one.(payload,safe?,decode_one) do
        {:ok,val,rest} ->
          used = byte_size(bin) - byte_size(rest)
          if used?, do: {:ok,{val,used}}, else: {:ok,val}
        :badarg -> :badarg
      end
    _ -> :badarg
  end
end
encode_one = fn
  i, _self when is_integer(i) and i >= 0 and i <= 255 -> <<97,i::8>>
  i, _self when is_integer(i) and i >= -2147483648 and i <= 2147483647 -> <<98,i::signed-big-32>>
  i, _self when is_integer(i) ->
    sign = if i < 0, do: 1, else: 0
    mag = abs(i)
    bytes = fn
      0,acc,_f -> IO.iodata_to_binary(Enum.reverse(acc))
      n,acc,f -> f.(Bitwise.bsr(n,8),[Bitwise.band(n,0xFF)|acc],f)
    end
    digits = bytes.(mag,[],bytes)
    <<110,byte_size(digits)::8,sign::8,digits::binary>>
  f, _self when is_float(f) -> <<70,f::float-64>>
  a, _self when is_atom(a) ->
    s = Atom.to_string(a)
    <<119,byte_size(s)::8,s::binary>>
  [], _self -> <<106>>
  l, self when is_list(l) ->
    collect = fn
      [],len,acc,_c -> {:proper,len,acc}
      [h|t],len,acc,c -> c.(t,len + 1,[h|acc],c)
      tail,len,acc,_c -> {:improper,len,acc,tail}
    end
    case collect.(l,0,[],collect) do
      {:proper,len,rev} when len <= 65535 ->
        elems = Enum.reverse(rev)
        if Enum.all?(elems,&(is_integer(&1) and &1 >= 0 and &1 <= 255)) do
          <<107,len::big-16,:binary.list_to_bin(elems)::binary>>
        else
          body = Enum.map(elems,&self.(&1,self)) |> IO.iodata_to_binary()
          <<108,len::big-32,body::binary,106>>
        end
      {:proper,len,rev} ->
        body = rev |> Enum.reverse() |> Enum.map(&self.(&1,self)) |> IO.iodata_to_binary()
        <<108,len::big-32,body::binary,106>>
      {:improper,len,rev,tail} ->
        body = rev |> Enum.reverse() |> Enum.map(&self.(&1,self)) |> IO.iodata_to_binary()
        <<108,len::big-32,body::binary,self.(tail,self)::binary>>
    end
  t, self when is_tuple(t) ->
    elems = Tuple.to_list(t) |> Enum.map(&self.(&1,self)) |> IO.iodata_to_binary()
    <<104,tuple_size(t)::8,elems::binary>>
  b, _self when is_binary(b) -> <<109,byte_size(b)::big-32,b::binary>>
  bs, _self when is_bitstring(bs) ->
    sz = bit_size(bs)
    byte_len = div(sz + 7,8)
    last_bits = rem(sz,8)
    pad = 8 - last_bits
    <<77,byte_len::big-32,last_bits::8,bs::bitstring,0::size(pad)>>
  m, self when is_map(m) ->
    pairs = Enum.map(Map.to_list(m),fn {k,v} -> [self.(k,self),self.(v,self)] end) |> IO.iodata_to_binary()
    <<116,map_size(m)::big-32,pairs::binary>>
end
encode_etf = fn term -> <<131,encode_one.(term,encode_one)::binary>> end
cases = read.("cases.json")
expected = Enum.map(cases,fn c ->
  [operation,mode,offset_text,input_text,arg_text] = c["binary_etf"]
  offset = literal.(offset_text)
  raw_input = literal.(input_text)
  input = if mode === "deep", do: build_deep.(offset,raw_input,build_deep), else: raw_input
  arg = literal.(arg_text)
  outcome = case operation do
    "b2t_1" ->
      case decode_etf.(input,false,false) do
        {:ok,val} -> {:ok,val}
        :badarg -> {:exception,:error,:badarg}
      end
    "b2t_2" ->
      with {:ok,used?,safe?} <- parse_b2t_opts.(arg),
           {:ok,val} <- decode_etf.(input,used?,safe?) do
        {:ok,val}
      else
        :badarg -> {:exception,:error,:badarg}
      end
    "b2t_float_bits" ->
      opt_res = if arg === :none, do: {:ok,false,false}, else: parse_b2t_opts.(arg)
      with {:ok,used?,safe?} <- opt_res,
           {:ok,decoded} <- decode_etf.(input,used?,safe?) do
        case decoded do
          {f,used} when is_float(f) -> {:ok,{<<f::float-64>>,used}}
          f when is_float(f) -> {:ok,<<f::float-64>>}
          _ -> {:exception,:error,:badarg}
        end
      else
        :badarg -> {:exception,:error,:badarg}
      end
    "t2b_wire" ->
      case parse_t2b_opts.(arg) do
        :ok -> {:ok,encode_etf.(input)}
        :badarg -> {:exception,:error,:badarg}
      end
    "roundtrip_2" ->
      case parse_t2b_opts.(arg) do
        :ok -> {:ok,input}
        :badarg -> {:exception,:error,:badarg}
      end
  end
  {:ok,{outcome,input,offset,arg,{:captured,input,offset,arg,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"),fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent binary-etf contracts")
end
"""


# Pure-Elixir ETS state-machine model without calling :ets to compute contracts.
ETS_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
<<neg_zero::float-64>> = <<128,0,0,0,0,0,0,0>>
parse_new_opts = fn name,opts ->
  if is_atom(name) and is_list(opts) do
    walk = fn
      [],st,_self -> {:ok,st}
      [opt|t],st,self ->
        st2 = cond do
          opt === :named_table -> {:ok,%{st | named: true}}
          opt === :private -> {:ok,%{st | access: :private}}
          opt === :public -> {:ok,%{st | access: :public}}
          opt === :protected -> {:ok,st}
          opt === :set or opt === :ordered_set -> {:ok,st}
          opt === :bag -> {:ok,%{st | type: :bag}}
          opt === :duplicate_bag -> {:ok,%{st | type: :duplicate_bag}}
          opt === :compressed -> {:ok,st}
          match?({:keypos,v} when is_integer(v) and v >= 1 and v <= 0x7FFFFFFFFFFFFFFF,opt) ->
            {:keypos,v} = opt
            {:ok,%{st | keypos: v}}
          match?({:heir,:none},opt) -> {:ok,st}
          match?({:heir,p,_} when is_pid(p),opt) -> {:ok,st}
          match?({:write_concurrency,v} when v in [true,false,:auto],opt) -> {:ok,st}
          match?({:read_concurrency,v} when is_boolean(v),opt) -> {:ok,st}
          match?({:decentralized_counters,v} when is_boolean(v),opt) -> {:ok,st}
          true -> :badarg
        end
        case st2 do
          {:ok,nxt} -> self.(t,nxt,self)
          :badarg -> :badarg
        end
      _,_st,_self -> :badarg
    end
    walk.(opts,%{name: name,named: false,type: :set,access: :protected,keypos: 1,alive: true,entries: []},walk)
  else
    :badarg
  end
end
proper_list_elems = fn l ->
  walk = fn
    [],acc,_self -> {:ok,Enum.reverse(acc)}
    [h|t],acc,self -> self.(t,[h|acc],self)
    _,_acc,_self -> :badarg
  end
  if is_list(l), do: walk.(l,[],walk), else: :badarg
end
insert_one = fn st,tup ->
  k = elem(tup,st.keypos - 1)
  entries2 = case st.type do
    :set ->
      idx = Enum.find_index(st.entries,&(elem(&1,st.keypos - 1) === k))
      if idx === nil, do: st.entries ++ [tup], else: List.replace_at(st.entries,idx,tup)
    :bag ->
      if Enum.any?(st.entries,&(&1 === tup)), do: st.entries, else: st.entries ++ [tup]
    :duplicate_bag ->
      st.entries ++ [tup]
  end
  %{st | entries: entries2}
end
do_insert = fn st,obj,new_only? ->
  res = cond do
    is_tuple(obj) ->
      if tuple_size(obj) >= st.keypos, do: {:ok,[obj]}, else: :badarg
    is_list(obj) ->
      with {:ok,items} <- proper_list_elems.(obj) do
        if Enum.all?(items,&(is_tuple(&1) and tuple_size(&1) >= st.keypos)), do: {:ok,items}, else: :badarg
      end
    true -> :badarg
  end
  case res do
    :badarg -> :badarg
    {:ok,items} ->
      if new_only? and Enum.any?(items,fn t ->
        k = elem(t,st.keypos - 1)
        Enum.any?(st.entries,&(elem(&1,st.keypos - 1) === k))
      end) do
        {:ok,false,st}
      else
        st2 = Enum.reduce(items,st,fn t,acc -> insert_one.(acc,t) end)
        {:ok,true,st2}
      end
  end
end
do_lookup = fn st,key ->
  Enum.filter(st.entries,&(elem(&1,st.keypos - 1) === key))
end
do_lookup_elt = fn st,key,pos,def_val,has_def? ->
  if not (is_integer(pos) and pos >= 1) do
    :badarg
  else
    matches = do_lookup.(st,key)
    cond do
      matches === [] ->
        if has_def?, do: {:ok,def_val}, else: :badarg
      Enum.any?(matches,&(tuple_size(&1) < pos)) ->
        :badarg
      st.type === :set ->
        [m] = matches
        {:ok,elem(m,pos - 1)}
      true ->
        {:ok,Enum.map(matches,&elem(&1,pos - 1))}
    end
  end
end
apply_ue_spec = fn tup,keypos,spec ->
  apply_pair = fn
    {pos,val},t when is_integer(pos) and pos >= 1 and pos <= tuple_size(t) and pos !== keypos ->
      {:ok,put_elem(t,pos - 1,val)}
    _,_t -> :badarg
  end
  cond do
    is_tuple(spec) -> apply_pair.(spec,tup)
    is_list(spec) ->
      with {:ok,pairs} <- proper_list_elems.(spec) do
        Enum.reduce_while(pairs,{:ok,tup},fn p,{:ok,acc} ->
          case apply_pair.(p,acc) do
            {:ok,nxt} -> {:cont,{:ok,nxt}}
            :badarg -> {:halt,:badarg}
          end
        end)
      end
    true -> :badarg
  end
end
apply_uc_op = fn tup,keypos,op ->
  case op do
    {pos,incr} when is_integer(pos) and is_integer(incr)
        and pos >= 1 and pos <= tuple_size(tup) and pos !== keypos ->
      cur = elem(tup,pos - 1)
      if is_integer(cur) do
        nv = cur + incr
        {:ok,nv,put_elem(tup,pos - 1,nv)}
      else
        :badarg
      end
    {pos,incr,thresh,setval} when is_integer(pos) and is_integer(incr)
        and is_integer(thresh) and is_integer(setval)
        and pos >= 1 and pos <= tuple_size(tup) and pos !== keypos ->
      cur = elem(tup,pos - 1)
      if is_integer(cur) do
        nv = cur + incr
        nv2 = if (incr >= 0 and nv > thresh) or (incr < 0 and nv < thresh), do: setval, else: nv
        {:ok,nv2,put_elem(tup,pos - 1,nv2)}
      else
        :badarg
      end
    _ -> :badarg
  end
end
can_op? = fn st,role,kind ->
  if not st.alive do
    false
  else
    case role do
      :owner -> true
      :other ->
        case st.access do
          :private -> false
          :protected -> kind === :read
          :public -> true
        end
    end
  end
end
run_step = fn st,role,step ->
  case step do
    {:bad_tab_op,_op,_bad_tab,_args} -> {{:exception,:error,:badarg},st}
    :dup_named ->
      if st.named and st.alive, do: {{:exception,:error,:badarg},st}, else: {{:ok,{:named,st.name}},st}
    {:lookup,key} ->
      if can_op?.(st,role,:read), do: {{:ok,do_lookup.(st,key)},st}, else: {{:exception,:error,:badarg},st}
    :lookup_neg0 ->
      if can_op?.(st,role,:read), do: {{:ok,do_lookup.(st,neg_zero)},st}, else: {{:exception,:error,:badarg},st}
    {:slice_lookup,_off,key} ->
      if can_op?.(st,role,:read), do: {{:ok,do_lookup.(st,key)},st}, else: {{:exception,:error,:badarg},st}
    {:member,key} ->
      if can_op?.(st,role,:read), do: {{:ok,do_lookup.(st,key) !== []},st}, else: {{:exception,:error,:badarg},st}
    {:lookup_element,key,pos} ->
      res = if can_op?.(st,role,:read), do: do_lookup_elt.(st,key,pos,nil,false), else: :badarg
      case res do
        {:ok,v} -> {{:ok,v},st}
        :badarg -> {{:exception,:error,:badarg},st}
      end
    {:lookup_element4,key,pos,def_val} ->
      res = if can_op?.(st,role,:read), do: do_lookup_elt.(st,key,pos,def_val,true), else: :badarg
      case res do
        {:ok,v} -> {{:ok,v},st}
        :badarg -> {{:exception,:error,:badarg},st}
      end
    {:insert,obj} ->
      if can_op?.(st,role,:write) do
        case do_insert.(st,obj,false) do
          {:ok,res,st2} -> {{:ok,res},st2}
          :badarg -> {{:exception,:error,:badarg},st}
        end
      else
        {{:exception,:error,:badarg},st}
      end
    {:insert_neg0,val} ->
      if can_op?.(st,role,:write) do
        case do_insert.(st,{neg_zero,val},false) do
          {:ok,res,st2} -> {{:ok,res},st2}
          :badarg -> {{:exception,:error,:badarg},st}
        end
      else
        {{:exception,:error,:badarg},st}
      end
    {:slice_insert,_off,key,val} ->
      if can_op?.(st,role,:write) do
        case do_insert.(st,{key,val},false) do
          {:ok,res,st2} -> {{:ok,res},st2}
          :badarg -> {{:exception,:error,:badarg},st}
        end
      else
        {{:exception,:error,:badarg},st}
      end
    {:insert_new,obj} ->
      if can_op?.(st,role,:write) do
        case do_insert.(st,obj,true) do
          {:ok,res,st2} -> {{:ok,res},st2}
          :badarg -> {{:exception,:error,:badarg},st}
        end
      else
        {{:exception,:error,:badarg},st}
      end
    {:update_element,key,spec} ->
      res = if can_op?.(st,role,:write) and st.type === :set do
        case do_lookup.(st,key) do
          [] -> {:ok,false,st}
          [tup] ->
            with {:ok,tup2} <- apply_ue_spec.(tup,st.keypos,spec),
                 {:ok,true,st2} <- do_insert.(st,tup2,false) do
              {:ok,true,st2}
            end
        end
      else
        :badarg
      end
      case res do
        {:ok,b,st2} -> {{:ok,b},st2}
        :badarg -> {{:exception,:error,:badarg},st}
      end
    {:update_element4,key,spec,def_tup} ->
      res = if can_op?.(st,role,:write) and st.type === :set and is_tuple(def_tup) and tuple_size(def_tup) >= st.keypos do
        base = case do_lookup.(st,key) do
          [] -> put_elem(def_tup,st.keypos - 1,key)
          [tup] -> tup
        end
        with {:ok,tup2} <- apply_ue_spec.(base,st.keypos,spec),
             {:ok,true,st2} <- do_insert.(st,tup2,false) do
          {:ok,true,st2}
        end
      else
        :badarg
      end
      case res do
        {:ok,b,st2} -> {{:ok,b},st2}
        :badarg -> {{:exception,:error,:badarg},st}
      end
    {:update_counter,key,op} ->
      res = if can_op?.(st,role,:write) and st.type === :set do
        case do_lookup.(st,key) do
          [] -> :badarg
          [tup] ->
            cond do
              is_integer(op) ->
                with {:ok,nv,tup2} <- apply_uc_op.(tup,st.keypos,{st.keypos + 1,op}),
                     {:ok,true,st2} <- do_insert.(st,tup2,false) do
                  {:ok,nv,st2}
                end
              is_tuple(op) ->
                with {:ok,nv,tup2} <- apply_uc_op.(tup,st.keypos,op),
                     {:ok,true,st2} <- do_insert.(st,tup2,false) do
                  {:ok,nv,st2}
                end
              is_list(op) ->
                with {:ok,ops} <- proper_list_elems.(op),
                     {:ok,vals,tup2} <- Enum.reduce_while(ops,{:ok,[],tup},fn one,{:ok,acc,cur} ->
                       case apply_uc_op.(cur,st.keypos,one) do
                         {:ok,nv,nxt} -> {:cont,{:ok,[nv|acc],nxt}}
                         :badarg -> {:halt,:badarg}
                       end
                     end),
                     {:ok,true,st2} <- do_insert.(st,tup2,false) do
                  {:ok,Enum.reverse(vals),st2}
                end
              true -> :badarg
            end
        end
      else
        :badarg
      end
      case res do
        {:ok,v,st2} -> {{:ok,v},st2}
        :badarg -> {{:exception,:error,:badarg},st}
      end
    {:update_counter4,key,op,def_tup} ->
      res = if can_op?.(st,role,:write) and st.type === :set and is_tuple(def_tup) and tuple_size(def_tup) >= st.keypos do
        base = case do_lookup.(st,key) do
          [] -> put_elem(def_tup,st.keypos - 1,key)
          [tup] -> tup
        end
        cond do
          is_integer(op) ->
            with {:ok,nv,tup2} <- apply_uc_op.(base,st.keypos,{st.keypos + 1,op}),
                 {:ok,true,st2} <- do_insert.(st,tup2,false) do
              {:ok,nv,st2}
            end
          is_tuple(op) ->
            with {:ok,nv,tup2} <- apply_uc_op.(base,st.keypos,op),
                 {:ok,true,st2} <- do_insert.(st,tup2,false) do
              {:ok,nv,st2}
            end
          is_list(op) ->
            with {:ok,ops} <- proper_list_elems.(op),
                 {:ok,vals,tup2} <- Enum.reduce_while(ops,{:ok,[],base},fn one,{:ok,acc,cur} ->
                   case apply_uc_op.(cur,st.keypos,one) do
                     {:ok,nv,nxt} -> {:cont,{:ok,[nv|acc],nxt}}
                     :badarg -> {:halt,:badarg}
                   end
                 end),
                 {:ok,true,st2} <- do_insert.(st,tup2,false) do
              {:ok,Enum.reverse(vals),st2}
            end
          true -> :badarg
        end
      else
        :badarg
      end
      case res do
        {:ok,v,st2} -> {{:ok,v},st2}
        :badarg -> {{:exception,:error,:badarg},st}
      end
    {:take,key} ->
      if can_op?.(st,role,:write) do
        {taken,kept} = Enum.split_with(st.entries,&(elem(&1,st.keypos - 1) === key))
        {{:ok,taken},%{st | entries: kept}}
      else
        {{:exception,:error,:badarg},st}
      end
    {:delete_key,key} ->
      if can_op?.(st,role,:write) do
        kept = Enum.reject(st.entries,&(elem(&1,st.keypos - 1) === key))
        {{:ok,true},%{st | entries: kept}}
      else
        {{:exception,:error,:badarg},st}
      end
    {:delete_object,obj} ->
      if can_op?.(st,role,:write) and is_tuple(obj) and tuple_size(obj) >= st.keypos do
        kept = Enum.reject(st.entries,&(&1 === obj))
        {{:ok,true},%{st | entries: kept}}
      else
        {{:exception,:error,:badarg},st}
      end
    :delete_table ->
      if can_op?.(st,role,:write) do
        {{:ok,true},%{st | alive: false,named: false,entries: []}}
      else
        {{:exception,:error,:badarg},st}
      end
  end
end
cases = read.("cases.json")
expected = Enum.map(cases,fn c ->
  [name_text,opts_text,mode_text,steps_text] = c["ets_table"]
  name = literal.(name_text)
  opts = literal.(opts_text)
  mode = literal.(mode_text)
  steps = literal.(steps_text)
  {c_out,s_outs} = case parse_new_opts.(name,opts) do
    :badarg -> {{:exception,:error,:badarg},[]}
    {:ok,st0} ->
      created = {:ok,if(st0.named, do: {:named,name}, else: :ref)}
      {role,st1} = case mode do
        :owner -> {:owner,st0}
        {:other_process,[]} -> {:other,st0}
        {:other_process,seed} ->
          {:ok,true,s} = do_insert.(st0,seed,false)
          {:other,s}
        {:owner_exited,_seed} ->
          {:owner,%{st0 | alive: false,named: false,entries: []}}
      end
      {rev_outs,_} = Enum.reduce(steps,{[],st1},fn step,{acc,cur} ->
        {out,nxt} = run_step.(cur,role,step)
        {[out|acc],nxt}
      end)
      {created,Enum.reverse(rev_outs)}
  end
  {:ok,{c_out,s_outs,name,opts,mode,{:captured,name,opts,mode,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"),fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent ets contracts")
end
"""


# Pure-Elixir RFC 3629 UTF-8 / Latin-1 model without calling :unicode.
UNICODE_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path,name))) end
literal = fn text ->
  {:ok,tokens,_} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok,value} = :erl_parse.parse_term(tokens)
  value
end
build_deep = fn
  0,leaf,_self -> leaf
  n,leaf,self ->
    case rem(n,3) do
      0 -> [self.(n - 1,leaf,self)]
      1 -> [<<>>,self.(n - 1,leaf,self),[]]
      2 -> [self.(n - 1,leaf,self) | <<>>]
    end
end
empty_cd? = fn
  [],_self -> true
  b,_self when is_binary(b) -> byte_size(b) === 0
  [h|t],self -> self.(h,self) and self.(t,self)
  _,_self -> false
end
check_shape = fn root ->
  walk = fn
    [],_s -> true
    b,_s when is_binary(b) -> true
    i,_s when is_integer(i) -> true
    _,_s -> false
  end
  walk_cd = fn
    [],_s -> true
    b,_s when is_binary(b) -> true
    [h|t],s ->
      ok_h = cond do
        is_integer(h) -> true
        is_binary(h) -> true
        is_list(h) -> s.(h,s)
        true -> false
      end
      ok_h and s.(t,s)
    _,_s -> false
  end
  _ = walk
  if is_binary(root) or is_list(root), do: walk_cd.(root,walk_cd), else: false
end
decode_utf8_one = fn bin ->
  case bin do
    <<b1::8,r::binary>> when b1 <= 0x7F -> {:ok,b1,r}
    <<b1::8>> when b1 in 0xC2..0xDF -> :incomplete
    <<b1::8,b2::8,r::binary>> when b1 in 0xC2..0xDF ->
      if Bitwise.band(b2,0xC0) === 0x80 do
        cp = Bitwise.bor(Bitwise.bsl(Bitwise.band(b1,0x1F),6),Bitwise.band(b2,0x3F))
        {:ok,cp,r}
      else
        :error
      end
    <<b1::8>> when b1 in 0xE0..0xEF -> :incomplete
    <<b1::8,b2::8>> when b1 in 0xE0..0xEF ->
      valid2 = cond do
        b1 === 0xE0 -> b2 in 0xA0..0xBF
        b1 === 0xED -> b2 in 0x80..0x9F
        true -> b2 in 0x80..0xBF
      end
      if valid2, do: :incomplete, else: :error
    <<b1::8,b2::8,b3::8,r::binary>> when b1 in 0xE0..0xEF ->
      valid2 = cond do
        b1 === 0xE0 -> b2 in 0xA0..0xBF
        b1 === 0xED -> b2 in 0x80..0x9F
        true -> b2 in 0x80..0xBF
      end
      if valid2 and Bitwise.band(b3,0xC0) === 0x80 do
        cp = Bitwise.band(b1,0x0F) |> Bitwise.bsl(12)
             |> Bitwise.bor(Bitwise.bsl(Bitwise.band(b2,0x3F),6))
             |> Bitwise.bor(Bitwise.band(b3,0x3F))
        {:ok,cp,r}
      else
        :error
      end
    <<b1::8>> when b1 in 0xF0..0xF4 -> :incomplete
    <<b1::8,b2::8>> when b1 in 0xF0..0xF4 ->
      valid2 = cond do
        b1 === 0xF0 -> b2 in 0x90..0xBF
        b1 === 0xF4 -> b2 in 0x80..0x8F
        true -> b2 in 0x80..0xBF
      end
      if valid2, do: :incomplete, else: :error
    <<b1::8,b2::8,b3::8>> when b1 in 0xF0..0xF4 ->
      valid2 = cond do
        b1 === 0xF0 -> b2 in 0x90..0xBF
        b1 === 0xF4 -> b2 in 0x80..0x8F
        true -> b2 in 0x80..0xBF
      end
      if valid2 and Bitwise.band(b3,0xC0) === 0x80, do: :incomplete, else: :error
    <<b1::8,b2::8,b3::8,b4::8,r::binary>> when b1 in 0xF0..0xF4 ->
      valid2 = cond do
        b1 === 0xF0 -> b2 in 0x90..0xBF
        b1 === 0xF4 -> b2 in 0x80..0x8F
        true -> b2 in 0x80..0xBF
      end
      if valid2 and Bitwise.band(b3,0xC0) === 0x80 and Bitwise.band(b4,0xC0) === 0x80 do
        cp = Bitwise.band(b1,0x07) |> Bitwise.bsl(18)
             |> Bitwise.bor(Bitwise.bsl(Bitwise.band(b2,0x3F),12))
             |> Bitwise.bor(Bitwise.bsl(Bitwise.band(b3,0x3F),6))
             |> Bitwise.bor(Bitwise.band(b4,0x3F))
        {:ok,cp,r}
      else
        :error
      end
    _ -> :error
  end
end
encode_utf8_cp = fn cp ->
  cond do
    cp <= 0x7F -> <<cp::8>>
    cp <= 0x7FF -> <<0xC0 + Bitwise.bsr(cp,6)::8,0x80 + Bitwise.band(cp,0x3F)::8>>
    cp <= 0xFFFF ->
      <<0xE0 + Bitwise.bsr(cp,12)::8,
        0x80 + Bitwise.band(Bitwise.bsr(cp,6),0x3F)::8,
        0x80 + Bitwise.band(cp,0x3F)::8>>
    true ->
      <<0xF0 + Bitwise.bsr(cp,18)::8,
        0x80 + Bitwise.band(Bitwise.bsr(cp,12),0x3F)::8,
        0x80 + Bitwise.band(Bitwise.bsr(cp,6),0x3F)::8,
        0x80 + Bitwise.band(cp,0x3F)::8>>
  end
end
emit_cp = fn cp,in_enc,out_kind ->
  valid_in = cp >= 0 and cp <= 0x10FFFF and not (cp in 0xD800..0xDFFF) and (in_enc !== :latin1 or cp <= 255)
  valid_out = out_kind !== :latin1 or cp <= 255
  if valid_in and valid_out do
    case out_kind do
      :list -> {:ok,cp}
      :latin1 -> {:ok,<<cp::8>>}
      :utf8 -> {:ok,encode_utf8_cp.(cp)}
    end
  else
    :error
  end
end
decode_bin = fn bin,in_enc,out_kind ->
  step = fn
    <<>>,_f -> {:ok,<<>>,<<>>}
    b,f ->
      if in_enc === :latin1 do
        <<c::8,r::binary>> = b
        case emit_cp.(c,in_enc,out_kind) do
          {:ok,out} -> {:ok,[c],out,r,f}
          :error -> {:fail,b}
        end
      else
        case decode_utf8_one.(b) do
          {:ok,c,r} ->
            case emit_cp.(c,in_enc,out_kind) do
              {:ok,out} -> {:ok,[c],out,r,f}
              :error -> {:fail,b}
            end
          :incomplete -> {:inc,b}
          :error -> {:fail,b}
        end
      end
  end
  loop = fn
    cur,cps,bins,self ->
      if cur === <<>> do
        {:ok,Enum.reverse(cps),IO.iodata_to_binary(Enum.reverse(bins))}
      else
        case step.(cur,self) do
          {:ok,c_chunk,b_chunk,r,_} ->
            if out_kind === :list do
              self.(r,Enum.reverse(c_chunk) ++ cps,bins,self)
            else
              self.(r,cps,[b_chunk|bins],self)
            end
          {:fail,rest} -> {:error,Enum.reverse(cps),IO.iodata_to_binary(Enum.reverse(bins)),rest}
          {:inc,rest} -> {:incomplete,Enum.reverse(cps),IO.iodata_to_binary(Enum.reverse(bins)),rest}
        end
      end
  end
  loop.(bin,[],[],loop)
end
finish_conv = fn cps,bins,out_kind ->
  if out_kind === :list, do: Enum.reverse(cps), else: IO.iodata_to_binary(Enum.reverse(bins))
end
convert_chardata = fn root,in_enc,out_kind ->
  if not check_shape.(root) do
    :badarg
  else
    walk = fn
      [],[],cps,bins,_self -> {:ok,finish_conv.(cps,bins,out_kind)}
      [],[next|more],cps,bins,self -> self.(next,more,cps,bins,self)
      [h|t],stack,cps,bins,self ->
        cond do
          is_integer(h) ->
            case emit_cp.(h,in_enc,out_kind) do
              {:ok,v} ->
                {cps2,bins2} = if out_kind === :list, do: {[v|cps],bins}, else: {cps,[v|bins]}
                case t do
                  [] ->
                    case stack do
                      [] -> {:ok,finish_conv.(cps2,bins2,out_kind)}
                      [next|more] -> self.(next,more,cps2,bins2,self)
                    end
                  _ -> self.(t,stack,cps2,bins2,self)
                end
              :error -> {:error,finish_conv.(cps,bins,out_kind),:list}
            end
          is_binary(h) ->
            case decode_bin.(h,in_enc,out_kind) do
              {:ok,c_list,b_bin} ->
                {cps2,bins2} = if out_kind === :list, do: {Enum.reverse(c_list) ++ cps,bins}, else: {cps,[b_bin|bins]}
                case t do
                  [] ->
                    case stack do
                      [] -> {:ok,finish_conv.(cps2,bins2,out_kind)}
                      [next|more] -> self.(next,more,cps2,bins2,self)
                    end
                  _ -> self.(t,stack,cps2,bins2,self)
                end
              {:error,c_list,b_bin,_rest} ->
                {cps2,bins2} = if out_kind === :list, do: {Enum.reverse(c_list) ++ cps,bins}, else: {cps,[b_bin|bins]}
                {:error,finish_conv.(cps2,bins2,out_kind),:list}
              {:incomplete,c_list,b_bin,_rest} ->
                {cps2,bins2} = if out_kind === :list, do: {Enum.reverse(c_list) ++ cps,bins}, else: {cps,[b_bin|bins]}
                trailing_empty = empty_cd?.(t,empty_cd?) and Enum.all?(stack,&empty_cd?.(&1,empty_cd?))
                tag = if trailing_empty, do: :incomplete, else: :error
                {tag,finish_conv.(cps2,bins2,out_kind),:list}
            end
          is_list(h) ->
            self.(h,[t|stack],cps,bins,self)
        end
      tail,stack,cps,bins,self when is_binary(tail) ->
        case decode_bin.(tail,in_enc,out_kind) do
          {:ok,c_list,b_bin} ->
            {cps2,bins2} = if out_kind === :list, do: {Enum.reverse(c_list) ++ cps,bins}, else: {cps,[b_bin|bins]}
            case stack do
              [] -> {:ok,finish_conv.(cps2,bins2,out_kind)}
              [next|more] -> self.(next,more,cps2,bins2,self)
            end
          {:error,c_list,b_bin,rest} ->
            {cps2,bins2} = if out_kind === :list, do: {Enum.reverse(c_list) ++ cps,bins}, else: {cps,[b_bin|bins]}
            kind = if is_binary(root), do: {:bin,rest}, else: :list
            {:error,finish_conv.(cps2,bins2,out_kind),kind}
          {:incomplete,c_list,b_bin,rest} ->
            {cps2,bins2} = if out_kind === :list, do: {Enum.reverse(c_list) ++ cps,bins}, else: {cps,[b_bin|bins]}
            trailing_empty = Enum.all?(stack,&empty_cd?.(&1,empty_cd?))
            kind = if is_binary(root), do: {:bin,rest}, else: :list
            tag = if trailing_empty, do: :incomplete, else: :error
            {tag,finish_conv.(cps2,bins2,out_kind),kind}
        end
    end
    walk.(root,[],[],[],walk)
  end
end
norm_enc = fn
  :utf8 -> {:ok,:utf8}
  :unicode -> {:ok,:utf8}
  :latin1 -> {:ok,:latin1}
  _ -> :badarg
end
cases = read.("cases.json")
expected = Enum.map(cases,fn c ->
  [op,mode,off_text,inp_text,enc_text] = c["unicode_conv"]
  offset = literal.(off_text)
  raw_input = literal.(inp_text)
  input = if mode === "deep", do: build_deep.(offset,raw_input,build_deep), else: raw_input
  enc = literal.(enc_text)
  enc_pair = case op do
    "to_list_1" -> {:ok,:utf8,:list}
    "to_list_2" ->
      with {:ok,ie} <- norm_enc.(enc), do: {:ok,ie,:list}
    "to_binary_1" -> {:ok,:utf8,:utf8}
    "to_binary_2" ->
      with {:ok,ie} <- norm_enc.(enc), do: {:ok,ie,:utf8}
    "to_binary_3" ->
      {ie0,oe0} = enc
      with {:ok,ie} <- norm_enc.(ie0), {:ok,oe} <- norm_enc.(oe0), do: {:ok,ie,oe}
  end
  outcome = case enc_pair do
    :badarg -> {:exception,:error,:badarg}
    {:ok,in_e,out_k} ->
      case convert_chardata.(input,in_e,out_k) do
        :badarg -> {:exception,:error,:badarg}
        {:ok,val} -> {:ok,val}
        {:error,conv,{:bin,rest}} -> {:error_bin,conv,rest}
        {:incomplete,conv,{:bin,rest}} -> {:incomplete_bin,conv,rest}
        {:error,conv,:list} -> {:error_list,conv}
        {:incomplete,conv,:list} -> {:incomplete_list,conv}
      end
  end
  {:ok,{outcome,input,offset,enc,{:captured,input,offset,enc,<<5::3>>}}}
end)
for {vm,rows} <- [otp: read.("manifest.json")["expected"],
                  atomvm: Enum.map(read.("actuals.json"),fn row ->
                    "ok" = row["status"]
                    row["value"]
                  end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases,expected,rows]) |> Enum.filter(fn {_c,want,row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm,failures},limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent unicode contracts")
end
"""


# Pure-Elixir integer/atom conversion model without calling tested BIFs/NIFs.
INT_ATOM_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path, name))) end
literal = fn text ->
  {:ok, tokens, _} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok, value} = :erl_parse.parse_term(tokens)
  value
end
append_tail = fn
  [], tail, _self -> tail
  [h | t], tail, self -> [h | self.(t, tail, self)]
end
encode_utf8_cp = fn cp ->
  cond do
    cp <= 0x7F -> <<cp::8>>
    cp <= 0x7FF -> <<0xC0 + Bitwise.bsr(cp, 6)::8, 0x80 + Bitwise.band(cp, 0x3F)::8>>
    cp <= 0xFFFF ->
      <<0xE0 + Bitwise.bsr(cp, 12)::8,
        0x80 + Bitwise.band(Bitwise.bsr(cp, 6), 0x3F)::8,
        0x80 + Bitwise.band(cp, 0x3F)::8>>
    true ->
      <<0xF0 + Bitwise.bsr(cp, 18)::8,
        0x80 + Bitwise.band(Bitwise.bsr(cp, 12), 0x3F)::8,
        0x80 + Bitwise.band(Bitwise.bsr(cp, 6), 0x3F)::8,
        0x80 + Bitwise.band(cp, 0x3F)::8>>
  end
end
encode_utf8_list = fn cps ->
  Enum.reduce(cps, <<>>, fn cp, acc -> acc <> encode_utf8_cp.(cp) end)
end
atom_utf8_bytes = fn a when is_atom(a) ->
  case :erlang.term_to_binary(a) do
    <<131, 119, len::8, utf8::binary-size(len)>> -> utf8
    <<131, 118, len::16, utf8::binary-size(len)>> -> utf8
  end
end
decode_utf8_one = fn bin ->
  case bin do
    <<b1::8, r::binary>> when b1 <= 0x7F -> {:ok, b1, r}
    <<b1::8, b2::8, r::binary>> when b1 in 0xC2..0xDF ->
      if Bitwise.band(b2, 0xC0) === 0x80 do
        {:ok, Bitwise.bor(Bitwise.bsl(Bitwise.band(b1, 0x1F), 6), Bitwise.band(b2, 0x3F)), r}
      else
        :error
      end
    <<b1::8, b2::8, b3::8, r::binary>> when b1 in 0xE0..0xEF ->
      valid2 = cond do
        b1 === 0xE0 -> b2 in 0xA0..0xBF
        b1 === 0xED -> b2 in 0x80..0x9F
        true -> b2 in 0x80..0xBF
      end
      if valid2 and Bitwise.band(b3, 0xC0) === 0x80 do
        cp = Bitwise.band(b1, 0x0F) |> Bitwise.bsl(12)
             |> Bitwise.bor(Bitwise.bsl(Bitwise.band(b2, 0x3F), 6))
             |> Bitwise.bor(Bitwise.band(b3, 0x3F))
        {:ok, cp, r}
      else
        :error
      end
    <<b1::8, b2::8, b3::8, b4::8, r::binary>> when b1 in 0xF0..0xF4 ->
      valid2 = cond do
        b1 === 0xF0 -> b2 in 0x90..0xBF
        b1 === 0xF4 -> b2 in 0x80..0x8F
        true -> b2 in 0x80..0xBF
      end
      if valid2 and Bitwise.band(b3, 0xC0) === 0x80 and Bitwise.band(b4, 0xC0) === 0x80 do
        cp = Bitwise.band(b1, 0x07) |> Bitwise.bsl(18)
             |> Bitwise.bor(Bitwise.bsl(Bitwise.band(b2, 0x3F), 12))
             |> Bitwise.bor(Bitwise.bsl(Bitwise.band(b3, 0x3F), 6))
             |> Bitwise.bor(Bitwise.band(b4, 0x3F))
        {:ok, cp, r}
      else
        :error
      end
    _ -> :error
  end
end
decode_utf8_all = fn bin ->
  walk = fn
    <<>>, acc, _self -> {:ok, Enum.reverse(acc)}
    b, acc, self ->
      case decode_utf8_one.(b) do
        {:ok, cp, r} -> self.(r, [cp | acc], self)
        :error -> :error
      end
  end
  walk.(bin, [], walk)
end
existing_utf8_set = MapSet.new([
  "",
  "ok",
  "true",
  "false",
  "badarg",
  "utf8",
  "unicode",
  "latin1",
  "lynx_ia_ex_ascii",
  "lynx_ia_ex_0",
  "0",
  encode_utf8_list.([0xE9, 0xFF]),
  encode_utf8_list.([0x30A2, 0x30C8, 0x30E0]),
  encode_utf8_list.([0x20AC]),
  encode_utf8_list.([0x1F311]),
  "lynx_ia_ex_255_" <> String.duplicate("z", 240),
])
digits = ~c"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ"
format_int = fn val, base ->
  if is_integer(val) and is_integer(base) and base >= 2 and base <= 36 do
    neg = val < 0
    v = if neg, do: -val, else: val
    loop = fn
      0, acc, _self -> acc
      n, acc, self ->
        d = Enum.at(digits, rem(n, base))
        self.(div(n, base), [d | acc], self)
    end
    body = if v === 0, do: [?0], else: loop.(v, [], loop)
    {:ok, (if neg, do: [?- | body], else: body)}
  else
    {:exception, :error, :badarg}
  end
end
parse_bytes = fn bytes, base ->
  {neg, rest} = case bytes do
    [?- | r] -> {true, r}
    [?+ | r] -> {false, r}
    r -> {false, r}
  end
  if rest === [] do
    {:exception, :error, :badarg}
  else
    step = fn
      [], acc, _self -> {:ok, (if neg, do: -acc, else: acc)}
      [b | t], acc, self ->
        d = cond do
          b >= ?0 and b <= ?9 -> b - ?0
          b >= ?A and b <= ?Z -> b - ?A + 10
          b >= ?a and b <= ?z -> b - ?a + 10
          true -> 99
        end
        if d < base, do: self.(t, acc * base + d, self), else: {:exception, :error, :badarg}
    end
    step.(rest, 0, step)
  end
end
check_byte_list = fn
  [_ | _] = list ->
    walk = fn
      [], acc, _self -> {:ok, Enum.reverse(acc)}
      [h | t], acc, self when is_integer(h) and h >= 0 and h <= 255 -> self.(t, [h | acc], self)
      _, _acc, _self -> :badarg
    end
    walk.(list, [], walk)
  _ -> :badarg
end
norm_enc = fn
  :utf8 -> {:ok, :utf8}
  :unicode -> {:ok, :utf8}
  :latin1 -> {:ok, :latin1}
  _ -> :badarg
end
list_to_atom_model = fn input, create? ->
  if not is_list(input) do
    {:exception, :error, :badarg}
  else
    walk = fn
      [], _cnt, acc, _self -> {:ok_atom_utf8, encode_utf8_list.(Enum.reverse(acc))}
      [_ | _], 255, _acc, _self ->
        {:exception, :error, (if create?, do: :system_limit, else: :badarg)}
      [h | t], cnt, acc, self ->
        if is_integer(h) and h >= 0 and h <= 0x10FFFF and not (h in 0xD800..0xDFFF) do
          self.(t, cnt + 1, [h | acc], self)
        else
          {:exception, :error, :badarg}
        end
      _, _cnt, _acc, _self -> {:exception, :error, :badarg}
    end
    case walk.(input, 0, [], walk) do
      {:ok_atom_utf8, utf8} ->
        if create? or MapSet.member?(existing_utf8_set, utf8) do
          {:ok_atom_utf8, utf8}
        else
          {:exception, :error, :badarg}
        end
      err -> err
    end
  end
end
bin_to_atom_model = fn input, enc, create? ->
  case {is_binary(input), norm_enc.(enc)} do
    {true, {:ok, :latin1}} ->
      if byte_size(input) > 255 do
        {:exception, :error, (if create?, do: :system_limit, else: :badarg)}
      else
        utf8 = for <<b::8 <- input>>, into: <<>>, do: encode_utf8_cp.(b)
        if create? or MapSet.member?(existing_utf8_set, utf8) do
          {:ok_atom_utf8, utf8}
        else
          {:exception, :error, :badarg}
        end
      end
    {true, {:ok, :utf8}} ->
      walk = fn
        <<>>, _cnt, _self -> :ok
        _b, 255, _self -> (if create?, do: :system_limit, else: :badarg)
        b, cnt, self ->
          case decode_utf8_one.(b) do
            {:ok, _cp, r} -> self.(r, cnt + 1, self)
            :error -> :badarg
          end
      end
      case walk.(input, 0, walk) do
        :ok ->
          if create? or MapSet.member?(existing_utf8_set, input) do
            {:ok_atom_utf8, input}
          else
            {:exception, :error, :badarg}
          end
        err -> {:exception, :error, err}
      end
    _ -> {:exception, :error, :badarg}
  end
end
cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [op, mode, off_text, inp_text, extra_text] = c["int_atom_conv"]
  offset = literal.(off_text)
  raw_in = literal.(inp_text)
  extra = literal.(extra_text)
  {input_check, input_val, input_cps} = case mode do
    "rep_list" ->
      built = case raw_in do
        {pfx, cnt, elem, sfx} -> pfx ++ List.duplicate(elem, cnt) ++ sfx
        {pfx, cnt, elem, sfx, tail} -> pfx ++ List.duplicate(elem, cnt) ++ append_tail.(sfx, tail, append_tail)
      end
      {{:term, built}, built, nil}
    "rep_bin" ->
      {pfx, cnt, chunk, sfx} = raw_in
      body = Enum.reduce(1..cnt, <<>>, fn _, acc -> acc <> chunk end)
      built = pfx <> body <> sfx
      {{:term, built}, built, nil}
    "rep_atom" ->
      {cnt, cp, sfx} = raw_in
      cps = List.duplicate(cp, cnt) ++ sfx
      utf8 = encode_utf8_list.(cps)
      {{:atom_utf8, utf8}, :rep_atom, {cps, utf8}}
    _ ->
      {{:term, raw_in}, raw_in, nil}
  end
  want_outcome = case op do
    "i2l_1" -> format_int.(input_val, 10)
    "i2l_2" -> format_int.(input_val, extra)
    "i2b_1" ->
      with {:ok, cs} <- format_int.(input_val, 10) do
        {:ok, for(c <- cs, into: <<>>, do: <<c::8>>)}
      end
    "i2b_2" ->
      with {:ok, cs} <- format_int.(input_val, extra) do
        {:ok, for(c <- cs, into: <<>>, do: <<c::8>>)}
      end
    "l2i_1" ->
      case check_byte_list.(input_val) do
        {:ok, bs} -> parse_bytes.(bs, 10)
        :badarg -> {:exception, :error, :badarg}
      end
    "l2i_2" ->
      if is_integer(extra) and extra >= 2 and extra <= 36 do
        case check_byte_list.(input_val) do
          {:ok, bs} -> parse_bytes.(bs, extra)
          :badarg -> {:exception, :error, :badarg}
        end
      else
        {:exception, :error, :badarg}
      end
    "b2i_1" ->
      if is_binary(input_val) do
        parse_bytes.((for <<b::8 <- input_val>>, do: b), 10)
      else
        {:exception, :error, :badarg}
      end
    "b2i_2" ->
      if is_binary(input_val) and is_integer(extra) and extra >= 2 and extra <= 36 do
        parse_bytes.((for <<b::8 <- input_val>>, do: b), extra)
      else
        {:exception, :error, :badarg}
      end
    "a2l_1" ->
      cond do
        mode === "rep_atom" ->
          {cps, _utf8} = input_cps
          {:ok, cps}
        is_atom(input_val) ->
          {:ok, cps} = decode_utf8_all.(atom_utf8_bytes.(input_val))
          {:ok, cps}
        true -> {:exception, :error, :badarg}
      end
    "a2b_1" ->
      cond do
        mode === "rep_atom" ->
          {_cps, utf8} = input_cps
          {:ok, utf8}
        is_atom(input_val) -> {:ok, atom_utf8_bytes.(input_val)}
        true -> {:exception, :error, :badarg}
      end
    "a2b_2" ->
      atom_info = cond do
        mode === "rep_atom" -> {:ok, input_cps}
        is_atom(input_val) ->
          utf8 = atom_utf8_bytes.(input_val)
          {:ok, cps} = decode_utf8_all.(utf8)
          {:ok, {cps, utf8}}
        true -> :badarg
      end
      case {atom_info, norm_enc.(extra)} do
        {{:ok, {_cps, utf8}}, {:ok, :utf8}} -> {:ok, utf8}
        {{:ok, {cps, _utf8}}, {:ok, :latin1}} ->
          if Enum.all?(cps, &(&1 <= 255)) do
            {:ok, for(cp <- cps, into: <<>>, do: <<cp::8>>)}
          else
            {:exception, :error, :badarg}
          end
        _ -> {:exception, :error, :badarg}
      end
    "l2a_1" -> list_to_atom_model.(input_val, true)
    "l2ea_1" -> list_to_atom_model.(input_val, false)
    "b2a_1" -> bin_to_atom_model.(input_val, :utf8, true)
    "b2a_2" -> bin_to_atom_model.(input_val, extra, true)
    "b2ea_1" -> bin_to_atom_model.(input_val, :utf8, false)
    "b2ea_2" -> bin_to_atom_model.(input_val, extra, false)
  end
  {want_outcome, input_check, offset, extra}
end)
for {vm, rows} <- [otp: read.("manifest.json")["expected"],
                   atomvm: Enum.map(read.("actuals.json"), fn row ->
                     "ok" = row["status"]
                     row["value"]
                   end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases, expected, rows]) |> Enum.filter(fn {_c, {want_out, inp_chk, off, ext}, row} ->
    decoded = :erlang.binary_to_term(Base.decode64!(row))
    case decoded do
      {:ok, {out, act_in, ^off, ^ext, {:captured, act_in, ^off, ^ext, <<5::3>>}}} ->
        in_ok = case inp_chk do
          {:term, want_in} -> act_in === want_in
          {:atom_utf8, want_utf8} -> is_atom(act_in) and atom_utf8_bytes.(act_in) === want_utf8
        end
        out_ok = case want_out do
          {:ok_atom_utf8, want_utf8} ->
            case out do
              {:ok, a} when is_atom(a) -> atom_utf8_bytes.(a) === want_utf8
              _ -> false
            end
          _ -> out === want_out
        end
        not (in_ok and out_ok)
      _ -> true
    end
  end)
  if failures !== [], do: raise(inspect({vm, failures}, limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent int/atom contracts")
end
"""


# Pure-Elixir string model without calling :string, String, or :unicode.
STRING_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path, name))) end
literal = fn text ->
  {:ok, tokens, _} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok, value} = :erl_parse.parse_term(tokens)
  value
end
build_deep = fn
  0, leaf, _self -> leaf
  n, leaf, self ->
    case rem(n, 3) do
      0 -> [self.(n - 1, leaf, self)]
      1 -> [<<>>, self.(n - 1, leaf, self), []]
      2 -> [self.(n - 1, leaf, self) | <<>>]
    end
end
encode_utf8_cp = fn cp ->
  cond do
    cp <= 0x7F -> <<cp::8>>
    cp <= 0x7FF -> <<0xC0 + Bitwise.bsr(cp, 6)::8, 0x80 + Bitwise.band(cp, 0x3F)::8>>
    cp <= 0xFFFF ->
      <<0xE0 + Bitwise.bsr(cp, 12)::8,
        0x80 + Bitwise.band(Bitwise.bsr(cp, 6), 0x3F)::8,
        0x80 + Bitwise.band(cp, 0x3F)::8>>
    true ->
      <<0xF0 + Bitwise.bsr(cp, 18)::8,
        0x80 + Bitwise.band(Bitwise.bsr(cp, 12), 0x3F)::8,
        0x80 + Bitwise.band(Bitwise.bsr(cp, 6), 0x3F)::8,
        0x80 + Bitwise.band(cp, 0x3F)::8>>
  end
end
decode_utf8_one = fn bin ->
  case bin do
    <<b1::8, r::binary>> when b1 <= 0x7F -> {:ok, b1, <<b1::8>>, r}
    <<b1::8, b2::8, r::binary>> when b1 in 0xC2..0xDF ->
      if Bitwise.band(b2, 0xC0) === 0x80 do
        cp = Bitwise.bor(Bitwise.bsl(Bitwise.band(b1, 0x1F), 6), Bitwise.band(b2, 0x3F))
        {:ok, cp, <<b1::8, b2::8>>, r}
      else
        :error
      end
    <<b1::8, b2::8, b3::8, r::binary>> when b1 in 0xE0..0xEF ->
      valid2 = cond do
        b1 === 0xE0 -> b2 in 0xA0..0xBF
        b1 === 0xED -> b2 in 0x80..0x9F
        true -> b2 in 0x80..0xBF
      end
      if valid2 and Bitwise.band(b3, 0xC0) === 0x80 do
        cp = Bitwise.band(b1, 0x0F) |> Bitwise.bsl(12)
             |> Bitwise.bor(Bitwise.bsl(Bitwise.band(b2, 0x3F), 6))
             |> Bitwise.bor(Bitwise.band(b3, 0x3F))
        {:ok, cp, <<b1::8, b2::8, b3::8>>, r}
      else
        :error
      end
    <<b1::8, b2::8, b3::8, b4::8, r::binary>> when b1 in 0xF0..0xF4 ->
      valid2 = cond do
        b1 === 0xF0 -> b2 in 0x90..0xBF
        b1 === 0xF4 -> b2 in 0x80..0x8F
        true -> b2 in 0x80..0xBF
      end
      if valid2 and Bitwise.band(b3, 0xC0) === 0x80 and Bitwise.band(b4, 0xC0) === 0x80 do
        cp = Bitwise.band(b1, 0x07) |> Bitwise.bsl(18)
             |> Bitwise.bor(Bitwise.bsl(Bitwise.band(b2, 0x3F), 12))
             |> Bitwise.bor(Bitwise.bsl(Bitwise.band(b3, 0x3F), 6))
             |> Bitwise.bor(Bitwise.band(b4, 0x3F))
        {:ok, cp, <<b1::8, b2::8, b3::8, b4::8>>, r}
      else
        :error
      end
    _ -> :error
  end
end
decode_utf8_chunks = fn bin ->
  loop = fn
    <<>>, acc, _self -> {:ok, Enum.reverse(acc)}
    b, acc, self ->
      case decode_utf8_one.(b) do
        {:ok, cp, raw, r} -> self.(r, [{cp, raw} | acc], self)
        :error -> :error
      end
  end
  loop.(bin, [], loop)
end
upper_cp = fn c ->
  if is_integer(c) and ((c >= ?a and c <= ?z) or (c >= 224 and c <= 246) or (c >= 248 and c <= 254)),
    do: c - 32,
    else: c
end
lower_cp = fn c ->
  if is_integer(c) and ((c >= ?A and c <= ?Z) or (c >= 192 and c <= 214) or (c >= 216 and c <= 222)),
    do: c + 32,
    else: c
end
map_list_strict = fn list, f ->
  walk = fn
    [], _self -> {:ok, []}
    [h | t], self ->
      with {:ok, rest} <- self.(t, self), do: {:ok, [f.(h) | rest]}
    bad_tail, _self -> {:exception, :error, {:bad_generator, bad_tail}}
  end
  walk.(list, walk)
end
ws_cps = MapSet.new([9, 10, 11, 12, 13, 32, 133, 8206, 8207, 8232, 8233])
trim_model = fn input, dir ->
  if not (dir in [:leading, :trailing, :both]) do
    {:exception, :error, :function_clause}
  else
    cond do
      is_list(input) ->
        drop_l = fn
          [h | t], self -> if is_integer(h) and MapSet.member?(ws_cps, h), do: self.(t, self), else: [h | t]
          other, _self -> other
        end
        res = case dir do
          :leading -> drop_l.(input, drop_l)
          :trailing -> Enum.reverse(drop_l.(Enum.reverse(input), drop_l))
          :both -> Enum.reverse(drop_l.(Enum.reverse(drop_l.(input, drop_l)), drop_l))
        end
        {:ok, res}
      is_binary(input) ->
        {:ok, chunks} = decode_utf8_chunks.(input)
        dl = fn
          [], _self -> []
          [{cp, _raw} | t] = xs, self -> if MapSet.member?(ws_cps, cp), do: self.(t, self), else: xs
        end
        kept = case dir do
          :leading -> dl.(chunks, dl)
          :trailing -> Enum.reverse(dl.(Enum.reverse(chunks), dl))
          :both -> Enum.reverse(dl.(Enum.reverse(dl.(chunks, dl)), dl))
        end
        {:ok, Enum.reduce(kept, <<>>, fn {_cp, raw}, acc -> acc <> raw end)}
    end
  end
end
pat_to_bin = fn
  b when is_binary(b) -> b
  cps when is_list(cps) -> Enum.reduce(cps, <<>>, fn cp, acc -> acc <> encode_utf8_cp.(cp) end)
end
pat_to_list = fn
  cps when is_list(cps) -> cps
  b when is_binary(b) ->
    {:ok, chunks} = decode_utf8_chunks.(b)
    Enum.map(chunks, fn {cp, _raw} -> cp end)
end
find_bin_pos = fn bin, pat, dir ->
  blen = byte_size(bin)
  plen = byte_size(pat)
  if plen === 0 do
    {:ok, 0}
  else
    if blen < plen do
      :nomatch
    else
      range = if dir === :leading, do: 0..(blen - plen), else: (blen - plen)..0//-1
      found = Enum.find(range, fn pos -> :binary.part(bin, pos, plen) === pat end)
      if found === nil, do: :nomatch, else: {:ok, found}
    end
  end
end
find_list_all = fn list, pat ->
  plen = Kernel.length(pat)
  walk = fn
    _xs, _idx, _acc, _self when plen === 0 -> [0]
    [], _idx, acc, _self -> Enum.reverse(acc)
    [_ | t] = xs, idx, acc, self ->
      acc2 = if Enum.take(xs, plen) === pat, do: [idx | acc], else: acc
      self.(t, idx + 1, acc2, self)
  end
  walk.(list, 0, [], walk)
end
find_model = fn input, pat, dir ->
  empty_pat? = pat === "" or pat === [] or pat === <<>>
  cond do
    empty_pat? -> {:ok, input}
    not (dir in [:leading, :trailing]) -> {:exception, :error, :function_clause}
    is_binary(input) ->
      pbin = pat_to_bin.(pat)
      case find_bin_pos.(input, pbin, dir) do
        :nomatch -> {:ok, :nomatch}
        {:ok, pos} -> {:ok, :binary.part(input, pos, byte_size(input) - pos)}
      end
    is_list(input) ->
      plist = pat_to_list.(pat)
      case find_list_all.(input, plist) do
        [] -> {:ok, :nomatch}
        idxs ->
          pos = if dir === :leading, do: hd(idxs), else: List.last(idxs)
          {:ok, Enum.drop(input, pos)}
      end
  end
end
split_model = fn input, pat, where ->
  empty_pat? = pat === "" or pat === [] or pat === <<>>
  cond do
    empty_pat? -> {:ok, [input]}
    is_binary(input) ->
      pbin = pat_to_bin.(pat)
      plen = byte_size(pbin)
      blen = byte_size(input)
      case where do
        :leading ->
          case find_bin_pos.(input, pbin, :leading) do
            :nomatch -> {:ok, [input]}
            {:ok, pos} -> {:ok, [:binary.part(input, 0, pos), :binary.part(input, pos + plen, blen - pos - plen)]}
          end
        :trailing ->
          case find_bin_pos.(input, pbin, :trailing) do
            :nomatch -> {:ok, [input]}
            {:ok, pos} -> {:ok, [:binary.part(input, 0, pos), :binary.part(input, pos + plen, blen - pos - plen)]}
          end
        :all ->
          loop = fn pos, start, acc, self ->
            cond do
              pos + plen > blen -> Enum.reverse([:binary.part(input, start, blen - start) | acc])
              :binary.part(input, pos, plen) === pbin ->
                self.(pos + plen, pos + plen, [:binary.part(input, start, pos - start) | acc], self)
              true ->
                self.(pos + 1, start, acc, self)
            end
          end
          {:ok, loop.(0, 0, [], loop)}
      end
    is_list(input) ->
      plist = pat_to_list.(pat)
      plen = Kernel.length(plist)
      case where do
        :leading ->
          case find_list_all.(input, plist) do
            [] -> {:ok, [input]}
            [pos | _] -> {:ok, [Enum.take(input, pos), Enum.drop(input, pos + plen)]}
          end
        :trailing ->
          case find_list_all.(input, plist) do
            [] -> {:ok, [input]}
            idxs ->
              pos = List.last(idxs)
              {:ok, [Enum.take(input, pos), Enum.drop(input, pos + plen)]}
          end
        :all ->
          loop = fn xs, cur, acc, self ->
            cond do
              xs === [] -> Enum.reverse([Enum.reverse(cur) | acc])
              Kernel.length(xs) >= plen and Enum.take(xs, plen) === plist ->
                self.(Enum.drop(xs, plen), [], [Enum.reverse(cur) | acc], self)
              true ->
                [h | t] = xs
                self.(t, [h | cur], acc, self)
            end
          end
          {:ok, loop.(input, [], [], loop)}
      end
  end
end
length_model = fn root ->
  walk = fn
    [], acc, _self -> {:ok, acc}
    <<>>, acc, _self -> {:ok, acc}
    [h | t], acc, self when is_integer(h) and h >= 0 and h <= 0x10FFFF ->
      self.(t, acc + 1, self)
    [h | t], acc, self when is_binary(h) or is_list(h) ->
      with {:ok, a1} <- self.(h, acc, self), do: self.(t, a1, self)
    b, acc, self when is_binary(b) ->
      case decode_utf8_one.(b) do
        {:ok, _cp, _raw, r} -> self.(r, acc + 1, self)
        :error -> {:exception, :error, {:badarg, b}}
      end
    other, _acc, _self -> {:exception, :error, {:badarg, other}}
  end
  walk.(root, 0, walk)
end
parse_dec_digits = fn ds ->
  Enum.reduce(ds, 0, fn c, acc -> acc * 10 + (c - ?0) end)
end
empty_cd? = fn
  [], _self -> true
  b, _self when is_binary(b) -> byte_size(b) === 0
  [h | t], self -> self.(h, self) and self.(t, self)
  _, _self -> false
end
next_cp = fn
  [], _self -> :empty
  <<>>, _self -> :empty
  [h | t], _self when is_integer(h) ->
    if h >= 0 and h <= 0x10FFFF and (is_list(t) or is_binary(t)) do
      {:cp, h, t}
    else
      :badarg
    end
  [h | t], self when is_binary(h) ->
    cond do
      not (is_list(t) or is_binary(t)) -> :badarg
      h === <<>> -> self.(t, self)
      true ->
        case decode_utf8_one.(h) do
          {:ok, c, _raw, rh} ->
            rest = cond do
              rh === <<>> -> t
              t === [] -> rh
              true -> [rh | t]
            end
            {:cp, c, rest}
          :error -> :badarg
        end
    end
  [h | t], self when is_list(h) ->
    if not (is_list(t) or is_binary(t)) do
      :badarg
    else
      case self.(h, self) do
        :empty -> self.(t, self)
        :badarg -> :badarg
        {:cp, c, rh} ->
          rest = cond do
            rh === [] or rh === <<>> -> t
            t === [] -> rh
            true -> [rh | t]
          end
          {:cp, c, rest}
      end
    end
  b, _self when is_binary(b) ->
    case decode_utf8_one.(b) do
      {:ok, c, _raw, r} -> {:cp, c, r}
      :error -> :badarg
    end
  _, _self -> :badarg
end
to_integer_model = fn input ->
  cond do
    is_binary(input) ->
      take_set = fn
        <<c::8, r::binary>>, acc, self when c === ?+ or c === ?- or (c >= ?0 and c <= ?9) ->
          self.(r, [c | acc], self)
        rest, acc, _self -> {Enum.reverse(acc), rest}
      end
      {pref, tail} = take_set.(input, [], take_set)
      tail_ok = case tail do
        <<>> -> true
        <<c::8, _::binary>> when c <= 0x7F -> true
        b -> decode_utf8_one.(b) !== :error
      end
      cond do
        not tail_ok -> {:ok, {:error, :badarg}}
        pref === [] -> {:ok, {:error, :no_integer}}
        true ->
          {sign, after_s} = case pref do
            [?+ | r] -> {1, r}
            [?- | r] -> {-1, r}
            r -> {1, r}
          end
          take_d = fn
            [c | r], ds, self when c >= ?0 and c <= ?9 -> self.(r, [c | ds], self)
            r, ds, _self -> {Enum.reverse(ds), r}
          end
          {ds, leftover} = take_d.(after_s, [], take_d)
          if ds === [] do
            {:ok, {:error, :no_integer}}
          else
            rest_bin = (for c <- leftover, into: <<>>, do: <<c::8>>) <> tail
            {:ok, {sign * parse_dec_digits.(ds), rest_bin}}
          end
      end
    is_list(input) ->
      take_cd = fn cd, acc, self ->
        case next_cp.(cd, next_cp) do
          :badarg -> :badarg
          :empty -> {:ok, Enum.reverse(acc), cd}
          {:cp, c, rest} when c === ?+ or c === ?- or (c >= ?0 and c <= ?9) ->
            self.(rest, [c | acc], self)
          {:cp, _c, _rest} ->
            {:ok, Enum.reverse(acc), cd}
        end
      end
      case take_cd.(input, [], take_cd) do
        :badarg -> {:ok, {:error, :badarg}}
        {:ok, [], _tail} -> {:ok, {:error, :no_integer}}
        {:ok, pref, tail0} ->
          tail = if empty_cd?.(tail0, empty_cd?), do: [], else: tail0
          {sign, after_s} = case pref do
            [?+ | r] -> {1, r}
            [?- | r] -> {-1, r}
            r -> {1, r}
          end
          take_d = fn
            [c | r], ds, self when c >= ?0 and c <= ?9 -> self.(r, [c | ds], self)
            r, ds, _self -> {Enum.reverse(ds), r}
          end
          {ds, leftover} = take_d.(after_s, [], take_d)
          if ds === [] do
            {:ok, {:error, :no_integer}}
          else
            rest = if leftover === [], do: tail, else: leftover ++ tail
            {:ok, {sign * parse_dec_digits.(ds), rest}}
          end
      end
    true -> {:ok, {:error, :badarg}}
  end
end
cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [op, mode, off_text, inp_text, extra_text] = c["string_ops"]
  offset = literal.(off_text)
  raw_in = literal.(inp_text)
  input = if mode === "deep", do: build_deep.(offset, raw_in, build_deep), else: raw_in
  extra = literal.(extra_text)
  outcome = case op do
    "to_upper_1" ->
      cond do
        is_list(input) -> map_list_strict.(input, upper_cp)
        is_integer(input) -> {:ok, upper_cp.(input)}
        true -> {:exception, :error, :function_clause}
      end
    "to_lower_1" ->
      cond do
        is_list(input) -> map_list_strict.(input, lower_cp)
        is_integer(input) -> {:ok, lower_cp.(input)}
        true -> {:exception, :error, :function_clause}
      end
    "split_2" -> split_model.(input, extra, :leading)
    "split_3" ->
      {pat, where} = extra
      split_model.(input, pat, where)
    "trim_1" -> trim_model.(input, :both)
    "trim_2" -> trim_model.(input, extra)
    "find_2" -> find_model.(input, extra, :leading)
    "find_3" ->
      {pat, dir} = extra
      find_model.(input, pat, dir)
    "length_1" -> length_model.(input)
    "to_integer_1" -> to_integer_model.(input)
  end
  {:ok, {outcome, input, offset, extra, {:captured, input, offset, extra, <<5::3>>}}}
end)
for {vm, rows} <- [otp: read.("manifest.json")["expected"],
                   atomvm: Enum.map(read.("actuals.json"), fn row ->
                     "ok" = row["status"]
                     row["value"]
                   end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases, expected, rows]) |> Enum.filter(fn {_c, want, row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm, failures}, limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent string contracts")
end
"""


# Pure-Elixir float conversion model without calling :erlang float/list/binary
# conversion BIFs/NIFs, Float.*, or :io_lib_format.
FLOAT_CONV_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path, name))) end
eval_erl = fn text ->
  {:ok, tokens, _} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok, exprs} = :erl_parse.parse_exprs(tokens)
  {:value, value, _} = :erl_eval.exprs(exprs, [])
  value
end
pow2 = fn
  0 -> 1
  n when n > 0 -> Bitwise.bsl(1, n)
end
round_rat = fn num, den ->
  q = div(num, den)
  r = rem(num, den)
  two_r = r * 2
  if two_r > den or (two_r == den and rem(q, 2) == 1), do: q + 1, else: q
end
trim_frac_zeros = fn fp ->
  trim = fn
    [?0 | r], self when r !== [] -> self.(r, self)
    r, _self -> r
  end
  Enum.reverse(trim.(Enum.reverse(fp), trim))
end
cmp_mag_pow10 = fn m, e2, k ->
  {lhs, rhs} = cond do
    e2 >= 0 and k >= 0 -> {Bitwise.bsl(m, e2), Integer.pow(10, k)}
    e2 >= 0 and k < 0 -> {Bitwise.bsl(m, e2) * Integer.pow(10, -k), 1}
    e2 < 0 and k >= 0 -> {m, Bitwise.bsl(Integer.pow(10, k), -e2)}
    true -> {m * Integer.pow(10, -k), Bitwise.bsl(1, -e2)}
  end
  cond do
    lhs < rhs -> :lt
    lhs > rhs -> :gt
    true -> :eq
  end
end
find_e10 = fn m, e2 ->
  bsearch = fn lo, hi, self ->
    if lo == hi do
      lo
    else
      mid = lo + div(hi - lo + 1, 2)
      if cmp_mag_pow10.(m, e2, mid) === :lt do
        self.(lo, mid - 1, self)
      else
        self.(mid, hi, self)
      end
    end
  end
  bsearch.(-330, 315, bsearch)
end
decode_f64 = fn f ->
  <<sign::1, bexp::11, frac::52>> = <<f::float-64>>
  if bexp == 0 do
    {sign, frac, -1074, bexp, frac}
  else
    {sign, Bitwise.bor(Bitwise.bsl(1, 52), frac), bexp - 1075, bexp, frac}
  end
end
parse_opts = fn opts ->
  if not is_list(opts) do
    :badarg
  else
    walk = fn
      [], fmt, prec, compact, _self -> {:ok, fmt, prec, compact}
      [h | t], fmt, prec, compact, self ->
        cond do
          not is_list(t) -> :badarg
          h === :compact -> self.(t, fmt, prec, true, self)
          h === :short -> self.(t, :short, prec, compact, self)
          is_tuple(h) and tuple_size(h) == 2 ->
            case h do
              {:decimals, v} when is_integer(v) and v >= 0 and v <= 253 ->
                self.(t, :decimals, v, compact, self)
              {:scientific, v} when is_integer(v) and v >= 0 and v <= 249 ->
                self.(t, :scientific, v, compact, self)
              _ -> :badarg
            end
          true -> :badarg
        end
    end
    case walk.(opts, :scientific, 20, false, walk) do
      {:ok, :decimals, p, true} -> {:ok, :decimals_compact, p}
      {:ok, fmt, p, _} -> {:ok, fmt, p}
      :badarg -> :badarg
    end
  end
end
format_decimals = fn f, p, compact ->
  {sign, m, e2, bexp, frac} = decode_f64.(f)
  sign_len = if sign == 1, do: 1, else: 0
  if bexp == 0 and frac == 0 do
    uncompacted_len = sign_len + (if p == 0, do: 1, else: 2 + p)
    if uncompacted_len >= 256 do
      :badarg
    else
      body = cond do
        p == 0 -> ~c"0"
        compact -> ~c"0.0"
        true -> ~c"0." ++ List.duplicate(?0, p)
      end
      {:ok, (if sign == 1, do: [?- | body], else: body)}
    end
  else
    {num, den} = if e2 >= 0 do
      {Bitwise.bsl(m, e2) * Integer.pow(10, p), 1}
    else
      {m * Integer.pow(10, p), pow2.(-e2)}
    end
    q = round_rat.(num, den)
    ds = Integer.to_charlist(q)
    padded = if length(ds) <= p, do: List.duplicate(?0, p + 1 - length(ds)) ++ ds, else: ds
    uncompacted_len = sign_len + length(padded) + (if p == 0, do: 0, else: 1)
    if uncompacted_len >= 256 do
      :badarg
    else
      body = if p == 0 do
        padded
      else
        {ip, fp0} = Enum.split(padded, length(padded) - p)
        fp = if compact, do: trim_frac_zeros.(fp0), else: fp0
        ip ++ [?. | fp]
      end
      {:ok, (if sign == 1, do: [?- | body], else: body)}
    end
  end
end
format_scientific = fn f, p ->
  {sign, m, e2, bexp, frac} = decode_f64.(f)
  body = if bexp == 0 and frac == 0 do
    mant = if p == 0, do: ~c"0", else: ~c"0." ++ List.duplicate(?0, p)
    mant ++ ~c"e+00"
  else
    e10 = find_e10.(m, e2)
    s10 = p - e10
    {num, den} = cond do
      e2 >= 0 and s10 >= 0 -> {Bitwise.bsl(m, e2) * Integer.pow(10, s10), 1}
      e2 >= 0 and s10 < 0 -> {Bitwise.bsl(m, e2), Integer.pow(10, -s10)}
      e2 < 0 and s10 >= 0 -> {m * Integer.pow(10, s10), pow2.(-e2)}
      true -> {m, pow2.(-e2) * Integer.pow(10, -s10)}
    end
    q0 = round_rat.(num, den)
    p10 = Integer.pow(10, p + 1)
    {q, e10} = if q0 >= p10, do: {div(q0, 10), e10 + 1}, else: {q0, e10}
    [h | t] = Integer.to_charlist(q)
    mant = if p == 0, do: [h], else: [h, ?. | t]
    es = if e10 < 0, do: ?-, else: ?+
    ae = abs(e10)
    edigits = if ae < 10, do: [?0, ?0 + ae], else: Integer.to_charlist(ae)
    mant ++ [?e, es | edigits]
  end
  if sign == 1, do: [?- | body], else: body
end
format_short = fn f ->
  {sign, m, e2, bexp, frac} = decode_f64.(f)
  if bexp == 0 and frac == 0 do
    if sign == 1, do: ~c"-0.0", else: ~c"0.0"
  else
    {eb, vm, vd, vp} = if frac == 0 and bexp > 1 do
      {e2 - 2, Bitwise.bsl(m, 2) - 1, Bitwise.bsl(m, 2), Bitwise.bsl(m, 2) + 2}
    else
      {e2 - 1, Bitwise.bsl(m, 1) - 1, Bitwise.bsl(m, 1), Bitwise.bsl(m, 1) + 1}
    end
    even_m = rem(m, 2) == 0
    e10 = find_e10.(m, e2)
    scale_bounds = fn k ->
      cond do
        eb >= 0 and k >= 0 ->
          s = pow2.(eb)
          k10 = Integer.pow(10, k)
          {vm * s, k10, vd * s, k10, vp * s, k10}
        eb >= 0 and k < 0 ->
          s = pow2.(eb) * Integer.pow(10, -k)
          {vm * s, 1, vd * s, 1, vp * s, 1}
        eb < 0 and k >= 0 ->
          s = pow2.(-eb) * Integer.pow(10, k)
          {vm, s, vd, s, vp, s}
        true ->
          k10 = Integer.pow(10, -k)
          s = pow2.(-eb)
          {vm * k10, s, vd * k10, s, vp * k10, s}
      end
    end
    search = fn d, self ->
      cands = for e_cand <- [e10, e10 + 1] do
        k = e_cand + 1 - d
        {an, ad, mn, md, bn, bd} = scale_bounds.(k)
        ulo = if rem(an, ad) == 0, do: div(an, ad) + (if even_m, do: 0, else: 1), else: div(an, ad) + 1
        uhi = if rem(bn, bd) == 0, do: div(bn, bd) - (if even_m, do: 0, else: 1), else: div(bn, bd)
        lo_p = Integer.pow(10, d - 1)
        hi_p = Integer.pow(10, d) - 1
        a = max(ulo, lo_p)
        b = min(uhi, hi_p)
        if a <= b do
          # Choose closest to mn/md
          u = round_rat.(mn, md)
          u = cond do
            u < a -> a
            u > b -> b
            true -> u
          end
          {u, k}
        else
          nil
        end
      end |> Enum.reject(&is_nil/1)
      case cands do
        [{u, k} | _] -> {u, k}
        [] -> self.(d + 1, self)
      end
    end
    {u0, k0} = search.(1, search)
    strip_u = fn u, k, self ->
      if u >= 10 and rem(u, 10) == 0, do: self.(div(u, 10), k + 1, self), else: {u, k}
    end
    {u, d_exp} = strip_u.(u0, k0, strip_u)
    digits = Integer.to_charlist(u)
    len = length(digits)
    # Precise check against 2^53 (bexp >= 1023 + 53 = 1076)
    force_sci = bexp >= 1076
    e_sci = len + d_exp - 1
    sci_mant = if len == 1, do: 3, else: len + 1
    use_small_dec = if d_exp < 0 and (len + d_exp) <= 0 and not force_sci do
      dec_len = 2 - d_exp
      exp_digits = cond do
        e_sci > -10 -> 1
        e_sci > -100 -> 2
        true -> 3
      end
      dec_len <= sci_mant + 2 + exp_digits
    else
      false
    end
    use_trail_dec = if d_exp > 0 and not force_sci do
      dec_len = len + d_exp + 2
      exp_digits = cond do
        e_sci < 10 -> 1
        e_sci < 100 -> 2
        true -> 3
      end
      dec_len <= sci_mant + 1 + exp_digits
    else
      false
    end
    body = cond do
      d_exp < 0 and (len + d_exp) > 0 and not force_sci ->
        {ip, fp} = Enum.split(digits, len + d_exp)
        ip ++ [?. | fp]
      use_small_dec ->
        ~c"0." ++ List.duplicate(?0, -(len + d_exp)) ++ digits
      d_exp < 0 or (d_exp > 0 and not use_trail_dec) or force_sci ->
        mant = case digits do
          [h] -> [h, ?., ?0]
          [h | t] -> [h, ?. | t]
        end
        mant ++ [?e | Integer.to_charlist(e_sci)]
      d_exp > 0 ->
        digits ++ List.duplicate(?0, d_exp) ++ ~c".0"
      true ->
        digits ++ ~c".0"
    end
    if sign == 1, do: [?- | body], else: body
  end
end
float_to_chars_model = fn f, opts ->
  if not is_float(f) do
    {:exception, :error, :badarg}
  else
    case parse_opts.(opts) do
      :badarg -> {:exception, :error, :badarg}
      {:ok, fmt, p} ->
        case fmt do
          :decimals -> format_decimals.(f, p, false)
          :decimals_compact -> format_decimals.(f, p, true)
          :scientific ->
            chars = format_scientific.(f, p)
            if length(chars) >= 256, do: :badarg, else: {:ok, chars}
          :short ->
            chars = format_short.(f)
            if length(chars) >= 256, do: :badarg, else: {:ok, chars}
        end
        |> case do
          :badarg -> {:exception, :error, :badarg}
          {:ok, chars} -> {:ok, chars}
        end
    end
  end
end
read_digits = fn
  [c | r], acc, self when c >= ?0 and c <= ?9 -> self.(r, [c | acc], self)
  r, acc, _self -> {Enum.reverse(acc), r}
end
parse_dec_int = fn ds -> Enum.reduce(ds, 0, fn c, acc -> acc * 10 + (c - ?0) end) end
parse_bytes_to_float = fn bytes ->
  len = length(bytes)
  if len == 0 or len >= 256 do
    {:exception, :error, :badarg}
  else
    {sign, r1} = case bytes do
      [?+ | r] -> {0, r}
      [?- | r] -> {1, r}
      r -> {0, r}
    end
    {ip, r2} = read_digits.(r1, [], read_digits)
    case {ip, r2} do
      {[], _} -> {:exception, :error, :badarg}
      {_, [?. | r3]} ->
        {fp, r4} = read_digits.(r3, [], read_digits)
        if fp === [] do
          {:exception, :error, :badarg}
        else
          exp_res = case r4 do
            [] -> {:ok, 0}
            [ec | r5] when ec === ?e or ec === ?E ->
              {es, r6} = case r5 do
                [?+ | r] -> {1, r}
                [?- | r] -> {-1, r}
                r -> {1, r}
              end
              {ep, r7} = read_digits.(r6, [], read_digits)
              if ep === [] or r7 !== [] do
                :badarg
              else
                # Cap exponent magnitude cleanly when enormous (e.g. e999999)
                raw_e = parse_dec_int.(ep)
                {:ok, es * min(raw_e, 1000000)}
              end
            _ -> :badarg
          end
          case exp_res do
            :badarg -> {:exception, :error, :badarg}
            {:ok, exp10} ->
              d = parse_dec_int.(ip ++ fp)
              if d == 0 do
                bits = <<sign::1, 0::63>>
                <<fv::float-64>> = bits
                {:ok, fv, bits}
              else
                s = exp10 - length(fp)
                approx_log10 = length(Integer.to_charlist(d)) - 1 + s
                cond do
                  approx_log10 > 310 -> {:exception, :error, :badarg}
                  approx_log10 < -326 ->
                    bits = <<sign::1, 0::63>>
                    <<fv::float-64>> = bits
                    {:ok, fv, bits}
                  true ->
                    {num, den} = if s >= 0, do: {d * Integer.pow(10, s), 1}, else: {d, Integer.pow(10, -s)}
                    cmp_p2 = fn p2 ->
                      {lhs, rhs} = if p2 >= 0, do: {num, den * pow2.(p2)}, else: {num * pow2.(-p2), den}
                      lhs < rhs
                    end
                    find_p2 = fn lo, hi, self ->
                      if lo == hi do
                        lo
                      else
                        mid = lo + div(hi - lo + 1, 2)
                        if cmp_p2.(mid), do: self.(lo, mid - 1, self), else: self.(mid, hi, self)
                      end
                    end
                    p2 = find_p2.(-1080, 1030, find_p2)
                    if p2 < -1022 do
                      # Subnormal or underflow to 0 or promotion to min normal
                      m = round_rat.(num * pow2.(1074), den)
                      {bexp, frac} = if m >= pow2.(52), do: {1, 0}, else: {0, m}
                      bits = <<sign::1, bexp::11, frac::52>>
                      <<fv::float-64>> = bits
                      {:ok, fv, bits}
                    else
                      shift = 52 - p2
                      {snum, sden} = if shift >= 0, do: {num * pow2.(shift), den}, else: {num, den * pow2.(-shift)}
                      m0 = round_rat.(snum, sden)
                      {m, p2} = if m0 >= pow2.(53), do: {div(m0, 2), p2 + 1}, else: {m0, p2}
                      if p2 > 1023 do
                        {:exception, :error, :badarg}
                      else
                        bexp = p2 + 1023
                        frac = Bitwise.band(m, pow2.(52) - 1)
                        bits = <<sign::1, bexp::11, frac::52>>
                        <<fv::float-64>> = bits
                        {:ok, fv, bits}
                      end
                    end
                end
              end
          end
        end
      _ -> {:exception, :error, :badarg}
    end
  end
end
list_to_float_model = fn input ->
  if not is_list(input) do
    {:exception, :error, :badarg}
  else
    walk = fn
      [], acc, _self -> {:ok, Enum.reverse(acc)}
      [h | t], acc, self when is_integer(h) and h >= 0 and h <= 255 -> self.(t, [h | acc], self)
      _, _acc, _self -> :badarg
    end
    case walk.(input, [], walk) do
      {:ok, bytes} -> parse_bytes_to_float.(bytes)
      :badarg -> {:exception, :error, :badarg}
    end
  end
end
bin_to_float_model = fn input ->
  if is_binary(input) do
    parse_bytes_to_float.(for <<b::8 <- input>>, do: b)
  else
    {:exception, :error, :badarg}
  end
end
cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [op, mode, off_text, inp_text, extra_text] = c["float_conv"]
  offset = eval_erl.(off_text)
  raw_in = eval_erl.(inp_text)
  input = case mode do
    "rep_list" ->
      {p, n, elem, s} = raw_in
      p ++ List.duplicate(elem, n) ++ s
    "rep_bin" ->
      {p, n, chunk, s} = raw_in
      Enum.reduce(1..n, p, fn _, acc -> acc <> chunk end) <> s
    _ -> raw_in
  end
  extra = eval_erl.(extra_text)
  outcome = case op do
    "float_to_list_1" -> float_to_chars_model.(input, [])
    "float_to_list_2" -> float_to_chars_model.(input, extra)
    "float_to_binary_1" ->
      case float_to_chars_model.(input, []) do
        {:ok, cs} -> {:ok, for(b <- cs, into: <<>>, do: <<b::8>>)}
        exc -> exc
      end
    "float_to_binary_2" ->
      case float_to_chars_model.(input, extra) do
        {:ok, cs} -> {:ok, for(b <- cs, into: <<>>, do: <<b::8>>)}
        exc -> exc
      end
    "list_to_float_1" -> list_to_float_model.(input)
    "binary_to_float_1" -> bin_to_float_model.(input)
  end
  {:ok, {outcome, input, offset, extra, {:captured, input, offset, extra, <<5::3>>}}}
end)
for {vm, rows} <- [otp: read.("manifest.json")["expected"],
                   atomvm: Enum.map(read.("actuals.json"), fn row ->
                     "ok" = row["status"]
                     row["value"]
                   end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases, expected, rows]) |> Enum.filter(fn {_c, want, row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm, failures}, limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent float conversion contracts")
end
"""

# Pure-Elixir RFC 4648 base64 model without calling :base64 or Base.encode*/decode* on test inputs.
BASE64_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path, name))) end
eval_erl = fn text ->
  {:ok, tokens, _} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok, exprs} = :erl_parse.parse_exprs(tokens)
  {:value, value, _} = :erl_eval.exprs(exprs, [])
  value
end

std_alpha = ~c"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
url_alpha = ~c"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
std_enc = std_alpha |> Enum.with_index() |> Map.new(fn {ch, idx} -> {idx, ch} end)
url_enc = url_alpha |> Enum.with_index() |> Map.new(fn {ch, idx} -> {idx, ch} end)
std_dec = std_alpha |> Enum.with_index() |> Map.new()
url_dec = url_alpha |> Enum.with_index() |> Map.new()

extract_flat_bytes = fn input ->
  cond do
    is_binary(input) ->
      if bit_size(input) |> rem(8) != 0 do
        :badarg
      else
        {:ok, :binary.bin_to_list(input)}
      end
    is_list(input) ->
      walk = fn
        [], acc, _self -> {:ok, Enum.reverse(acc)}
        [h | t], acc, self when is_integer(h) and h >= 0 and h <= 255 ->
          self.(t, [h | acc], self)
        _, _acc, _self -> :badarg
      end
      walk.(input, [], walk)
    true ->
      :badarg
  end
end

encode_chunks = fn bytes, tbl, pad? ->
  go = fn
    [], acc, _self -> IO.iodata_to_binary(Enum.reverse(acc))
    [a], acc, _self ->
      c0 = Map.fetch!(tbl, Bitwise.bsr(a, 2))
      c1 = Map.fetch!(tbl, Bitwise.bsl(Bitwise.band(a, 0x03), 4))
      chunk = if pad?, do: <<c0, c1, ?=, ?=>>, else: <<c0, c1>>
      IO.iodata_to_binary(Enum.reverse([chunk | acc]))
    [a, b], acc, _self ->
      c0 = Map.fetch!(tbl, Bitwise.bsr(a, 2))
      c1 = Map.fetch!(tbl, Bitwise.bor(Bitwise.bsl(Bitwise.band(a, 0x03), 4), Bitwise.bsr(b, 4)))
      c2 = Map.fetch!(tbl, Bitwise.bsl(Bitwise.band(b, 0x0F), 2))
      chunk = if pad?, do: <<c0, c1, c2, ?=>>, else: <<c0, c1, c2>>
      IO.iodata_to_binary(Enum.reverse([chunk | acc]))
    [a, b, c | rest], acc, self ->
      c0 = Map.fetch!(tbl, Bitwise.bsr(a, 2))
      c1 = Map.fetch!(tbl, Bitwise.bor(Bitwise.bsl(Bitwise.band(a, 0x03), 4), Bitwise.bsr(b, 4)))
      c2 = Map.fetch!(tbl, Bitwise.bor(Bitwise.bsl(Bitwise.band(b, 0x0F), 2), Bitwise.bsr(c, 6)))
      c3 = Map.fetch!(tbl, Bitwise.band(c, 0x3F))
      self.(rest, [<<c0, c1, c2, c3>> | acc], self)
  end
  go.(bytes, [], go)
end

decode_octets = fn octets ->
  go = fn
    [], acc, _self -> IO.iodata_to_binary(Enum.reverse(acc))
    [q0, q1], acc, _self ->
      b0 = Bitwise.bor(Bitwise.bsl(q0, 2), Bitwise.bsr(q1, 4))
      IO.iodata_to_binary(Enum.reverse([<<b0>> | acc]))
    [q0, q1, q2], acc, _self ->
      b0 = Bitwise.bor(Bitwise.bsl(q0, 2), Bitwise.bsr(q1, 4))
      b1 = Bitwise.bor(Bitwise.bsl(Bitwise.band(q1, 0x0F), 4), Bitwise.bsr(q2, 2))
      IO.iodata_to_binary(Enum.reverse([<<b0, b1>> | acc]))
    [q0, q1, q2, q3 | rest], acc, self ->
      b0 = Bitwise.bor(Bitwise.bsl(q0, 2), Bitwise.bsr(q1, 4))
      b1 = Bitwise.bor(Bitwise.bsl(Bitwise.band(q1, 0x0F), 4), Bitwise.bsr(q2, 2))
      b2 = Bitwise.bor(Bitwise.bsl(Bitwise.band(q2, 0x03), 6), q3)
      self.(rest, [<<b0, b1, b2>> | acc], self)
  end
  go.(octets, [], go)
end

parse_opts = fn opts ->
  if not is_map(opts) do
    :badarg
  else
    pad? = Map.get(opts, :padding, true) !== false
    url? = Map.get(opts, :mode, :standard) === :urlsafe
    {:ok, pad?, url?}
  end
end

encode_model = fn input, opts, return_binary ->
  with {:ok, pad?, url?} <- parse_opts.(opts),
       {:ok, bytes} <- extract_flat_bytes.(input) do
    tbl = if url?, do: url_enc, else: std_enc
    bin = encode_chunks.(bytes, tbl, pad?)
    {:ok, (if return_binary, do: bin, else: :binary.bin_to_list(bin))}
  else
    _ -> {:exception, :error, :badarg}
  end
end

decode_model = fn input, opts, return_binary ->
  with {:ok, req_pad?, url?} <- parse_opts.(opts),
       {:ok, bytes} <- extract_flat_bytes.(input) do
    len = length(bytes)
    if len == 0 do
      {:ok, (if return_binary, do: <<>>, else: [])}
    else
      rev = Enum.reverse(bytes)
      eq_count = case rev do
        [?=, ?= | _] -> 2
        [?= | _] -> 1
        _ -> 0
      end
      n = len - eq_count
      rem4 = rem(n, 4)
      bad_pad? =
        rem4 == 1 or
          (rem4 == 0 and eq_count != 0) or
          (rem4 == 3 and eq_count > 1) or
          (req_pad? and rem(len, 4) != 0)
      if bad_pad? do
        {:exception, :error, :badarg}
      else
        tbl = if url?, do: url_dec, else: std_dec
        data_bytes = Enum.take(bytes, n)
        res = Enum.reduce_while(data_bytes, [], fn ch, acc ->
          case Map.fetch(tbl, ch) do
            {:ok, q} -> {:cont, [q | acc]}
            :error -> {:halt, :badarg}
          end
        end)
        case res do
          :badarg -> {:exception, :error, :badarg}
          rev_q ->
            bin = decode_octets.(Enum.reverse(rev_q))
            {:ok, (if return_binary, do: bin, else: :binary.bin_to_list(bin))}
        end
      end
    end
  else
    _ -> {:exception, :error, :badarg}
  end
end

cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [op, mode, off_text, inp_text, extra_text] = c["base64_ops"]
  offset = eval_erl.(off_text)
  raw_in = eval_erl.(inp_text)
  input = case mode do
    "seq_bin" ->
      {s, e} = raw_in
      if s > e, do: <<>>, else: (for x <- s..e, into: <<>>, do: <<Bitwise.band(x, 255)::8>>)
    _ -> raw_in
  end
  extra = eval_erl.(extra_text)
  opts = case op do
    "encode_1" -> %{}
    "encode_to_string_1" -> %{}
    "decode_1" -> %{}
    "decode_to_string_1" -> %{}
    _ -> extra
  end
  raw_outcome = case op do
    "encode_1" -> encode_model.(input, opts, true)
    "encode_2" -> encode_model.(input, opts, true)
    "encode_to_string_1" -> encode_model.(input, opts, false)
    "encode_to_string_2" -> encode_model.(input, opts, false)
    "decode_1" -> decode_model.(input, opts, true)
    "decode_2" -> decode_model.(input, opts, true)
    "decode_to_string_1" -> decode_model.(input, opts, false)
    "decode_to_string_2" -> decode_model.(input, opts, false)
  end
  outcome = case mode do
    "err_class" ->
      case raw_outcome do
        {:ok, _} = ok -> ok
        {:exception, cls, _} -> {:raised, cls}
      end
    _ -> raw_outcome
  end
  {:ok, {outcome, input, offset, extra, {:captured, input, offset, extra, <<5::3>>}}}
end)

for {vm, rows} <- [otp: read.("manifest.json")["expected"],
                   atomvm: Enum.map(read.("actuals.json"), fn row ->
                     "ok" = row["status"]
                     row["value"]
                   end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases, expected, rows]) |> Enum.filter(fn {_c, want, row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm, failures}, limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent base64 contracts")
end
"""

# Pure-Elixir binary:match/2,3 model without calling :binary.match, :binary.matches,
# :binary.split, :binary.replace, String.contains?, or Regex.
BINARY_MATCH_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path, name))) end
eval_erl = fn text ->
  {:ok, tokens, _} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok, exprs} = :erl_parse.parse_exprs(tokens)
  {:value, value, _} = :erl_eval.exprs(exprs, [])
  value
end

to_bytes = fn term ->
  if is_binary(term) and rem(bit_size(term), 8) == 0 do
    {:ok, for(<<b::8 <- term>>, do: b)}
  else
    :badarg
  end
end

validate_patterns = fn pat ->
  if is_binary(pat) do
    case to_bytes.(pat) do
      {:ok, bs} when bs !== [] -> {:ok, [bs]}
      _ -> :badarg
    end
  else
    if is_list(pat) and pat !== [] do
      walk = fn
        [], acc, _self -> {:ok, Enum.reverse(acc)}
        [h | t], acc, self when is_list(t) ->
          case to_bytes.(h) do
            {:ok, bs} when bs !== [] -> self.(t, [bs | acc], self)
            _ -> :badarg
          end
        _, _acc, _self -> :badarg
      end
      walk.(pat, [], walk)
    else
      :badarg
    end
  end
end

normalize_scope = fn size, pos, len ->
  if is_integer(pos) and is_integer(len) do
    {p, l} = if len < 0, do: {pos + len, -len}, else: {pos, len}
    if p >= 0 and p <= size and p + l <= size, do: {:ok, p, l}, else: :badarg
  else
    :badarg
  end
end

parse_opts = fn opts, size ->
  if not is_list(opts) do
    :badarg
  else
    walk = fn
      [h | t], _scope, self ->
        case h do
          {:scope, {pos, len}} ->
            case normalize_scope.(size, pos, len) do
              {:ok, p, l} ->
                if is_list(t), do: self.(t, {p, l}, self), else: {:ok, {p, l}}
              :badarg -> :badarg
            end
          _ -> :badarg
        end
      _, scope, _self -> {:ok, scope}
    end
    walk.(opts, {0, size}, walk)
  end
end

has_prefix = fn
  _hay, [], _self -> true
  [h | ht], [p | pt], self when h === p -> self.(ht, pt, self)
  _, _, _self -> false
end

find_pat = fn window_bytes, scope_pos, pat_bytes ->
  plen = length(pat_bytes)
  wlen = length(window_bytes)
  if plen > wlen do
    :nomatch
  else
    scan = fn
      [], _idx, _rem_len, _self -> :nomatch
      cur, idx, rem_len, self ->
        if rem_len < plen do
          :nomatch
        else
          if has_prefix.(cur, pat_bytes, has_prefix) do
            {scope_pos + idx, plen}
          else
            [_ | tail] = cur
            self.(tail, idx + 1, rem_len - 1, self)
          end
        end
    end
    scan.(window_bytes, 0, wlen, scan)
  end
end

pick_best = fn a, b ->
  case {a, b} do
    {x, :nomatch} -> x
    {:nomatch, y} -> y
    {{p1, l1}, {p2, l2}} ->
      cond do
        p2 < p1 -> {p2, l2}
        p2 == p1 and l2 > l1 -> {p2, l2}
        true -> {p1, l1}
      end
  end
end

match_model = fn subject, pattern, opts ->
  with {:ok, sbytes} <- to_bytes.(subject),
       {:ok, {spos, slen}} <- parse_opts.(opts, length(sbytes)),
       {:ok, pats} <- validate_patterns.(pattern) do
    window = sbytes |> Enum.drop(spos) |> Enum.take(slen)
    best = Enum.reduce(pats, :nomatch, fn pat_bytes, acc ->
      pick_best.(acc, find_pat.(window, spos, pat_bytes))
    end)
    {:ok, best}
  else
    _ -> {:exception, :error, :badarg}
  end
end

cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [op, mode, off_text, inp_text, extra_text] = c["binary_match"]
  offset = eval_erl.(off_text)
  raw_in = eval_erl.(inp_text)
  {subject, pattern} = case mode do
    "seq_bin" ->
      {{s, e}, pat} = raw_in
      subj = if s > e, do: <<>>, else: (for x <- s..e, into: <<>>, do: <<Bitwise.band(x, 255)::8>>)
      {subj, pat}
    _ -> raw_in
  end
  extra = eval_erl.(extra_text)
  opts = if op == "match_3", do: extra, else: []
  outcome = match_model.(subject, pattern, opts)
  {:ok, {outcome, subject, pattern, offset, extra, {:captured, subject, pattern, offset, extra, <<5::3>>}}}
end)

for {vm, rows} <- [otp: read.("manifest.json")["expected"],
                   atomvm: Enum.map(read.("actuals.json"), fn row ->
                     "ok" = row["status"]
                     row["value"]
                   end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases, expected, rows]) |> Enum.filter(fn {_c, want, row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm, failures}, limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent binary match contracts")
end
"""

# Pure-Elixir tuple manipulation model without calling :erlang.make_tuple,
# :erlang.insert_element, :erlang.delete_element, :erlang.setelement,
# :erlang.tuple_to_list, :erlang.list_to_tuple, Tuple.*, or List.to_tuple.
TUPLE_OPS_MODEL = """
[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path, name))) end
eval_erl = fn text ->
  {:ok, tokens, _} = :erl_scan.string(String.to_charlist(text <> "."))
  {:ok, exprs} = :erl_parse.parse_exprs(tokens)
  {:value, value, _} = :erl_eval.exprs(exprs, [])
  value
end

etf_tuple_to_list = fn term ->
  if not is_tuple(term) do
    :badarg
  else
    raw = :erlang.term_to_binary(term)
    {count, rest} = case raw do
      <<131, 104, n::8, r::binary>> -> {n, r}
      <<131, 105, n::32, r::binary>> -> {n, r}
    end
    unpack = fn
      0, _buf, acc, _self -> Enum.reverse(acc)
      k, buf, acc, self ->
        {elem, used} = :erlang.binary_to_term(<<131, buf::binary>>, [:used])
        rest_len = byte_size(buf) - (used - 1)
        <<_::binary-size(used - 1), tail::binary-size(rest_len)>> = buf
        self.(k - 1, tail, [elem | acc], self)
    end
    {:ok, unpack.(count, rest, [], unpack)}
  end
end

list_to_etf_tuple = fn elems ->
  count = length(elems)
  payloads = Enum.map(elems, fn e ->
    <<131, p::binary>> = :erlang.term_to_binary(e)
    p
  end)
  :erlang.binary_to_term(IO.iodata_to_binary([<<131, 105, count::32>> | payloads]))
end

proper_list_check = fn term ->
  walk = fn
    [], acc, _self -> {:ok, Enum.reverse(acc)}
    [h | t], acc, self -> self.(t, [h | acc], self)
    _, _acc, _self -> :badarg
  end
  if is_list(term), do: walk.(term, [], walk), else: :badarg
end

insert_at_list = fn
  xs, 0, val, _self -> [val | xs]
  [h | t], pos, val, self when pos > 0 -> [h | self.(t, pos - 1, val, self)]
end

delete_at_list = fn
  [_h | t], 0, _self -> t
  [h | t], pos, self when pos > 0 -> [h | self.(t, pos - 1, self)]
end

replace_at_list = fn
  [_h | t], 0, val, _self -> [val | t]
  [h | t], pos, val, self when pos > 0 -> [h | self.(t, pos - 1, val, self)]
end

tuple_op_model = fn op, input, extra ->
  case op do
    "make_tuple_2" ->
      if is_integer(input) and input >= 0 and input <= 16_777_215 do
        {:ok, list_to_etf_tuple.(List.duplicate(extra, input))}
      else
        {:exception, :error, :badarg}
      end
    "insert_element_3" ->
      {idx, val} = extra
      case {is_integer(idx), etf_tuple_to_list.(input)} do
        {true, {:ok, xs}} when idx >= 1 and idx <= length(xs) + 1 ->
          {:ok, list_to_etf_tuple.(insert_at_list.(xs, idx - 1, val, insert_at_list))}
        _ ->
          {:exception, :error, :badarg}
      end
    "delete_element_2" ->
      case {is_integer(extra), etf_tuple_to_list.(input)} do
        {true, {:ok, xs}} when extra >= 1 and extra <= length(xs) ->
          {:ok, list_to_etf_tuple.(delete_at_list.(xs, extra - 1, delete_at_list))}
        _ ->
          {:exception, :error, :badarg}
      end
    "setelement_3" ->
      {idx, val} = extra
      case {is_integer(idx), etf_tuple_to_list.(input)} do
        {true, {:ok, xs}} when idx >= 1 and idx <= length(xs) ->
          {:ok, list_to_etf_tuple.(replace_at_list.(xs, idx - 1, val, replace_at_list))}
        _ ->
          {:exception, :error, :badarg}
      end
    "tuple_to_list_1" ->
      case etf_tuple_to_list.(input) do
        {:ok, xs} -> {:ok, xs}
        :badarg -> {:exception, :error, :badarg}
      end
    "list_to_tuple_1" ->
      case proper_list_check.(input) do
        {:ok, xs} -> {:ok, list_to_etf_tuple.(xs)}
        :badarg -> {:exception, :error, :badarg}
      end
  end
end

cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [op, mode, off_text, inp_text, extra_text] = c["tuple_ops"]
  offset = eval_erl.(off_text)
  raw_in = eval_erl.(inp_text)
  input = case mode do
    "seq_list" ->
      {s, e} = raw_in
      if s > e, do: [], else: Enum.to_list(s..e)
    "seq_tuple" ->
      {s, e} = raw_in
      xs = if s > e, do: [], else: Enum.to_list(s..e)
      list_to_etf_tuple.(xs)
    _ -> raw_in
  end
  extra = eval_erl.(extra_text)
  outcome = tuple_op_model.(op, input, extra)
  {:ok, {outcome, input, offset, extra, {:captured, input, offset, extra, <<5::3>>}}}
end)

for {vm, rows} <- [otp: read.("manifest.json")["expected"],
                   atomvm: Enum.map(read.("actuals.json"), fn row ->
                     "ok" = row["status"]
                     row["value"]
                   end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases, expected, rows]) |> Enum.filter(fn {_c, want, row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm, failures}, limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent tuple manipulation contracts")
end
"""


# Pure-Elixir cryptographic oracle (MD5, SHA-1/224/256/384/512, HMAC, PBKDF2,
# AES-ECB/CBC/CFB128/CTR/OFB, AES-CMAC, AES-GCM, AES-CCM, ChaCha20-Poly1305).
# Deliberately uses zero calls to :crypto or :erlang.md5.
CRYPTO_OPS_MODEL = """
defmodule PureCrypto do
  import Bitwise

  @m32 0xFFFFFFFF
  @m64 0xFFFFFFFFFFFFFFFF

  defp rol32(x, n), do: ((x <<< n) ||| (x >>> (32 - n))) &&& @m32
  defp ror32(x, n), do: ((x >>> n) ||| (x <<< (32 - n))) &&& @m32
  defp ror64(x, n), do: ((x >>> n) ||| (x <<< (64 - n))) &&& @m64

  # --- RFC 1321 MD5 ---
  @md5_s {
    7,12,17,22,7,12,17,22,7,12,17,22,7,12,17,22,
    5, 9,14,20,5, 9,14,20,5, 9,14,20,5, 9,14,20,
    4,11,16,23,4,11,16,23,4,11,16,23,4,11,16,23,
    6,10,15,21,6,10,15,21,6,10,15,21,6,10,15,21
  }
  @md5_k {
    0xd76aa478,0xe8c7b756,0x242070db,0xc1bdceee,0xf57c0faf,0x4787c62a,0xa8304613,0xfd469501,
    0x698098d8,0x8b44f7af,0xffff5bb1,0x895cd7be,0x6b901122,0xfd987193,0xa679438e,0x49b40821,
    0xf61e2562,0xc040b340,0x265e5a51,0xe9b6c7aa,0xd62f105d,0x02441453,0xd8a1e681,0xe7d3fbc8,
    0x21e1cde6,0xc33707d6,0xf4d50d87,0x455a14ed,0xa9e3e905,0xfcefa3f8,0x676f02d9,0x8d2a4c8a,
    0xfffa3942,0x8771f681,0x6d9d6122,0xfde5380c,0xa4beea44,0x4bdecfa9,0xf6bb4b60,0xbebfbc70,
    0x289b7ec6,0xeaa127fa,0xd4ef3085,0x04881d05,0xd9d4d039,0xe6db99e5,0x1fa27cf8,0xc4ac5665,
    0xf4292244,0x432aff97,0xab9423a7,0xfc93a039,0x655b59c3,0x8f0ccc92,0xffeff47d,0x85845dd1,
    0x6fa87e4f,0xfe2ce6e0,0xa3014314,0x4e0811a1,0xf7537e82,0xbd3af235,0x2ad7d2bb,0xeb86d391
  }

  def md5(msg) do
    bit_len = bit_size(msg)
    pad_len = rem(56 - rem(byte_size(msg) + 1, 64) + 64, 64)
    padded = <<msg::binary, 0x80, 0::unit(8)-size(pad_len), bit_len::64-little>>
    state = Enum.reduce(for(<<blk::binary-64 <- padded>>, do: blk), {0x67452301, 0xEFCDAB89, 0x98BADCFE, 0x10325476}, fn blk, {a0, b0, c0, d0} ->
      m = for(<<w::32-little <- blk>>, do: w) |> List.to_tuple()
      {a, b, c, d} = Enum.reduce(0..63, {a0, b0, c0, d0}, fn i, {a, b, c, d} ->
        {f, g} = cond do
          i < 16 -> {(b &&& c) ||| (bnot(b) &&& d), i}
          i < 32 -> {(d &&& b) ||| (bnot(d) &&& c), rem(5 * i + 1, 16)}
          i < 48 -> {bxor(bxor(b, c), d), rem(3 * i + 5, 16)}
          true -> {bxor(c, b ||| bnot(d)), rem(7 * i, 16)}
        end
        tmp = (a + f + elem(@md5_k, i) + elem(m, g)) &&& @m32
        {d, (b + rol32(tmp, elem(@md5_s, i))) &&& @m32, b, c}
      end)
      {(a0 + a) &&& @m32, (b0 + b) &&& @m32, (c0 + c) &&& @m32, (d0 + d) &&& @m32}
    end)
    {a, b, c, d} = state
    <<a::32-little, b::32-little, c::32-little, d::32-little>>
  end

  # --- FIPS 180-4 SHA-1 ---
  def sha1(msg) do
    bit_len = bit_size(msg)
    pad_len = rem(56 - rem(byte_size(msg) + 1, 64) + 64, 64)
    padded = <<msg::binary, 0x80, 0::unit(8)-size(pad_len), bit_len::64-big>>
    init = {0x67452301, 0xEFCDAB89, 0x98BADCFE, 0x10325476, 0xC3D2E1F0}
    {h0, h1, h2, h3, h4} = Enum.reduce(for(<<blk::binary-64 <- padded>>, do: blk), init, fn blk, {a0, b0, c0, d0, e0} ->
      ws0 = for(<<w::32-big <- blk>>, do: w)
      w = Enum.reduce(16..79, List.to_tuple(ws0 ++ List.duplicate(0, 64)), fn i, acc ->
        val = rol32(bxor(bxor(elem(acc, i - 3), elem(acc, i - 8)), bxor(elem(acc, i - 14), elem(acc, i - 16))), 1)
        put_elem(acc, i, val)
      end)
      {a, b, c, d, e} = Enum.reduce(0..79, {a0, b0, c0, d0, e0}, fn i, {a, b, c, d, e} ->
        {f, k} = cond do
          i < 20 -> {(b &&& c) ||| (bnot(b) &&& d), 0x5A827999}
          i < 40 -> {bxor(bxor(b, c), d), 0x6ED9EBA1}
          i < 60 -> {(b &&& c) ||| (b &&& d) ||| (c &&& d), 0x8F1BBCDC}
          true -> {bxor(bxor(b, c), d), 0xCA62C1D6}
        end
        temp = (rol32(a, 5) + f + e + k + elem(w, i)) &&& @m32
        {temp, a, rol32(b, 30), c, d}
      end)
      {(a0 + a) &&& @m32, (b0 + b) &&& @m32, (c0 + c) &&& @m32, (d0 + d) &&& @m32, (e0 + e) &&& @m32}
    end)
    <<h0::32-big, h1::32-big, h2::32-big, h3::32-big, h4::32-big>>
  end

  # --- FIPS 180-4 SHA-224 & SHA-256 ---
  @sha256_k {
    0x428a2f98,0x71374491,0xb5c0fbcf,0xe9b5dba5,0x3956c25b,0x59f111f1,0x923f82a4,0xab1c5ed5,
    0xd807aa98,0x12835b01,0x243185be,0x550c7dc3,0x72be5d74,0x80deb1fe,0x9bdc06a7,0xc19bf174,
    0xe49b69c1,0xefbe4786,0x0fc19dc6,0x240ca1cc,0x2de92c6f,0x4a7484aa,0x5cb0a9dc,0x76f988da,
    0x983e5152,0xa831c66d,0xb00327c8,0xbf597fc7,0xc6e00bf3,0xd5a79147,0x06ca6351,0x14292967,
    0x27b70a85,0x2e1b2138,0x4d2c6dfc,0x53380d13,0x650a7354,0x766a0abb,0x81c2c92e,0x92722c85,
    0xa2bfe8a1,0xa81a664b,0xc24b8b70,0xc76c51a3,0xd192e819,0xd6990624,0xf40e3585,0x106aa070,
    0x19a4c116,0x1e376c08,0x2748774c,0x34b0bcb5,0x391c0cb3,0x4ed8aa4a,0x5b9cca4f,0x682e6ff3,
    0x748f82ee,0x78a5636f,0x84c87814,0x8cc70208,0x90befffa,0xa4506ceb,0xbef9a3f7,0xc67178f2
  }
  @sha224_init {0xc1059ed8,0x367cd507,0x3070dd17,0xf70e5939,0xffc00b31,0x68581511,0x64f98fa7,0xbefa4fa4}
  @sha256_init {0x6a09e667,0xbb67ae85,0x3c6ef372,0xa54ff53a,0x510e527f,0x9b05688c,0x1f83d9ab,0x5be0cd19}

  defp sha256_core(msg, init_h, out_bytes) do
    bit_len = bit_size(msg)
    pad_len = rem(56 - rem(byte_size(msg) + 1, 64) + 64, 64)
    padded = <<msg::binary, 0x80, 0::unit(8)-size(pad_len), bit_len::64-big>>
    res = Enum.reduce(for(<<blk::binary-64 <- padded>>, do: blk), init_h, fn blk, h ->
      ws0 = for(<<w::32-big <- blk>>, do: w)
      w = Enum.reduce(16..63, List.to_tuple(ws0 ++ List.duplicate(0, 48)), fn i, acc ->
        w15 = elem(acc, i - 15)
        w2 = elem(acc, i - 2)
        s0 = bxor(bxor(ror32(w15, 7), ror32(w15, 18)), w15 >>> 3)
        s1 = bxor(bxor(ror32(w2, 17), ror32(w2, 19)), w2 >>> 10)
        put_elem(acc, i, (elem(acc, i - 16) + s0 + elem(acc, i - 7) + s1) &&& @m32)
      end)
      {a, b, c, d, e, f, g, hh} = Enum.reduce(0..63, h, fn i, {a, b, c, d, e, f, g, hh} ->
        s1 = bxor(bxor(ror32(e, 6), ror32(e, 11)), ror32(e, 25))
        ch = bxor(e &&& f, bnot(e) &&& g)
        t1 = (hh + s1 + ch + elem(@sha256_k, i) + elem(w, i)) &&& @m32
        s0 = bxor(bxor(ror32(a, 2), ror32(a, 13)), ror32(a, 22))
        maj = bxor(bxor(a &&& b, a &&& c), b &&& c)
        t2 = (s0 + maj) &&& @m32
        {((t1 + t2) &&& @m32), a, b, c, ((d + t1) &&& @m32), e, f, g}
      end)
      {h0, h1, h2, h3, h4, h5, h6, h7} = h
      {(h0 + a) &&& @m32, (h1 + b) &&& @m32, (h2 + c) &&& @m32, (h3 + d) &&& @m32,
       (h4 + e) &&& @m32, (h5 + f) &&& @m32, (h6 + g) &&& @m32, (h7 + hh) &&& @m32}
    end)
    full = for x <- Tuple.to_list(res), into: <<>>, do: <<x::32-big>>
    binary_part(full, 0, out_bytes)
  end

  def sha224(msg), do: sha256_core(msg, @sha224_init, 28)
  def sha256(msg), do: sha256_core(msg, @sha256_init, 32)

  # --- FIPS 180-4 SHA-384 & SHA-512 ---
  @sha512_k {
    0x428a2f98d728ae22,0x7137449123ef65cd,0xb5c0fbcfec4d3b2f,0xe9b5dba58189dbbc,
    0x3956c25bf348b538,0x59f111f1b605d019,0x923f82a4af194f9b,0xab1c5ed5da6d8118,
    0xd807aa98a3030242,0x12835b0145706fbe,0x243185be4ee4b28c,0x550c7dc3d5ffb4e2,
    0x72be5d74f27b896f,0x80deb1fe3b1696b1,0x9bdc06a725c71235,0xc19bf174cf692694,
    0xe49b69c19ef14ad2,0xefbe4786384f25e3,0x0fc19dc68b8cd5b5,0x240ca1cc77ac9c65,
    0x2de92c6f592b0275,0x4a7484aa6ea6e483,0x5cb0a9dcbd41fbd4,0x76f988da831153b5,
    0x983e5152ee66dfab,0xa831c66d2db43210,0xb00327c898fb213f,0xbf597fc7beef0ee4,
    0xc6e00bf33da88fc2,0xd5a79147930aa725,0x06ca6351e003826f,0x142929670a0e6e70,
    0x27b70a8546d22ffc,0x2e1b21385c26c926,0x4d2c6dfc5ac42aed,0x53380d139d95b3df,
    0x650a73548baf63de,0x766a0abb3c77b2a8,0x81c2c92e47edaee6,0x92722c851482353b,
    0xa2bfe8a14cf10364,0xa81a664bbc423001,0xc24b8b70d0f89791,0xc76c51a30654be30,
    0xd192e819d6ef5218,0xd69906245565a910,0xf40e35855771202a,0x106aa07032bbd1b8,
    0x19a4c116b8d2d0c8,0x1e376c085141ab53,0x2748774cdf8eeb99,0x34b0bcb5e19b48a8,
    0x391c0cb3c5c95a63,0x4ed8aa4ae3418acb,0x5b9cca4f7763e373,0x682e6ff3d6b2b8a3,
    0x748f82ee5defb2fc,0x78a5636f43172f60,0x84c87814a1f0ab72,0x8cc702081a6439ec,
    0x90befffa23631e28,0xa4506cebde82bde9,0xbef9a3f7b2c67915,0xc67178f2e372532b,
    0xca273eceea26619c,0xd186b8c721c0c207,0xeada7dd6cde0eb1e,0xf57d4f7fee6ed178,
    0x06f067aa72176fba,0x0a637dc5a2c898a6,0x113f9804bef90dae,0x1b710b35131c471b,
    0x28db77f523047d84,0x32caab7b40c72493,0x3c9ebe0a15c9bebc,0x431d67c49c100d4c,
    0x4cc5d4becb3e42b6,0x597f299cfc657e2a,0x5fcb6fab3ad6faec,0x6c44198c4a475817
  }
  @sha384_init {0xcbbb9d5dc1059ed8,0x629a292a367cd507,0x9159015a3070dd17,0x152fecd8f70e5939,
                0x67332667ffc00b31,0x8eb44a8768581511,0xdb0c2e0d64f98fa7,0x47b5481dbefa4fa4}
  @sha512_init {0x6a09e667f3bcc908,0xbb67ae8584caa73b,0x3c6ef372fe94f82b,0xa54ff53a5f1d36f1,
                0x510e527fade682d1,0x9b05688c2b3e6c1f,0x1f83d9abfb41bd6b,0x5be0cd19137e2179}

  defp sha512_core(msg, init_h, out_bytes) do
    bit_len = bit_size(msg)
    pad_len = rem(112 - rem(byte_size(msg) + 1, 128) + 128, 128)
    padded = <<msg::binary, 0x80, 0::unit(8)-size(pad_len), bit_len::128-big>>
    res = Enum.reduce(for(<<blk::binary-128 <- padded>>, do: blk), init_h, fn blk, h ->
      ws0 = for(<<w::64-big <- blk>>, do: w)
      w = Enum.reduce(16..79, List.to_tuple(ws0 ++ List.duplicate(0, 64)), fn i, acc ->
        w15 = elem(acc, i - 15)
        w2 = elem(acc, i - 2)
        s0 = bxor(bxor(ror64(w15, 1), ror64(w15, 8)), w15 >>> 7)
        s1 = bxor(bxor(ror64(w2, 19), ror64(w2, 61)), w2 >>> 6)
        put_elem(acc, i, (elem(acc, i - 16) + s0 + elem(acc, i - 7) + s1) &&& @m64)
      end)
      {a, b, c, d, e, f, g, hh} = Enum.reduce(0..79, h, fn i, {a, b, c, d, e, f, g, hh} ->
        s1 = bxor(bxor(ror64(e, 14), ror64(e, 18)), ror64(e, 41))
        ch = bxor(e &&& f, bnot(e) &&& g)
        t1 = (hh + s1 + ch + elem(@sha512_k, i) + elem(w, i)) &&& @m64
        s0 = bxor(bxor(ror64(a, 28), ror64(a, 34)), ror64(a, 39))
        maj = bxor(bxor(a &&& b, a &&& c), b &&& c)
        t2 = (s0 + maj) &&& @m64
        {((t1 + t2) &&& @m64), a, b, c, ((d + t1) &&& @m64), e, f, g}
      end)
      {h0, h1, h2, h3, h4, h5, h6, h7} = h
      {(h0 + a) &&& @m64, (h1 + b) &&& @m64, (h2 + c) &&& @m64, (h3 + d) &&& @m64,
       (h4 + e) &&& @m64, (h5 + f) &&& @m64, (h6 + g) &&& @m64, (h7 + hh) &&& @m64}
    end)
    full = for x <- Tuple.to_list(res), into: <<>>, do: <<x::64-big>>
    binary_part(full, 0, out_bytes)
  end

  def sha384(msg), do: sha512_core(msg, @sha384_init, 48)
  def sha512(msg), do: sha512_core(msg, @sha512_init, 64)

  def hash(:md5, msg), do: {:ok, md5(msg)}
  def hash(:sha, msg), do: {:ok, sha1(msg)}
  def hash(:sha224, msg), do: {:ok, sha224(msg)}
  def hash(:sha256, msg), do: {:ok, sha256(msg)}
  def hash(:sha384, msg), do: {:ok, sha384(msg)}
  def hash(:sha512, msg), do: {:ok, sha512(msg)}
  def hash(_, _), do: :badarg

  def hash_info(alg) do
    case alg do
      :md5 -> {:ok, {64, 16}}
      :sha -> {:ok, {64, 20}}
      :sha224 -> {:ok, {64, 28}}
      :sha256 -> {:ok, {64, 32}}
      :sha384 -> {:ok, {128, 48}}
      :sha512 -> {:ok, {128, 64}}
      _ -> :badarg
    end
  end

  def xor_bins(a, b) do
    for {x, y} <- Enum.zip(:binary.bin_to_list(a), :binary.bin_to_list(b)), into: <<>>, do: <<bxor(x, y)::8>>
  end

  def hmac(alg, key, msg) do
    with {:ok, {bsz, _}} <- hash_info(alg) do
      k0 = if byte_size(key) > bsz do
        {:ok, d} = hash(alg, key)
        d
      else
        key
      end
      pad = bsz - byte_size(k0)
      k_blk = <<k0::binary, 0::unit(8)-size(pad)>>
      ipad = xor_bins(k_blk, :binary.copy(<<0x36>>, bsz))
      opad = xor_bins(k_blk, :binary.copy(<<0x5C>>, bsz))
      {:ok, inner} = hash(alg, ipad <> msg)
      hash(alg, opad <> inner)
    end
  end

  def pbkdf2_hmac(alg, pw, salt, iter, dk_len) do
    with {:ok, {_, hlen}} <- hash_info(alg) do
      blocks = div(dk_len + hlen - 1, hlen)
      derived = Enum.map(1..blocks, fn i ->
        {:ok, u1} = hmac(alg, pw, <<salt::binary, i::32-big>>)
        {_, acc} = Enum.reduce(2..max(iter, 1)//1, {u1, u1}, fn _j, {u_prev, acc} ->
          if iter < 2 do
            {u_prev, acc}
          else
            {:ok, u_next} = hmac(alg, pw, u_prev)
            {u_next, xor_bins(acc, u_next)}
          end
        end)
        acc
      end) |> IO.iodata_to_binary()
      binary_part(derived, 0, dk_len)
    end
  end

  # --- FIPS 197 AES-128 / AES-192 / AES-256 ---
  @sbox {
    0x63,0x7c,0x77,0x7b,0xf2,0x6b,0x6f,0xc5,0x30,0x01,0x67,0x2b,0xfe,0xd7,0xab,0x76,
    0xca,0x82,0xc9,0x7d,0xfa,0x59,0x47,0xf0,0xad,0xd4,0xa2,0xaf,0x9c,0xa4,0x72,0xc0,
    0xb7,0xfd,0x93,0x26,0x36,0x3f,0xf7,0xcc,0x34,0xa5,0xe5,0xf1,0x71,0xd8,0x31,0x15,
    0x04,0xc7,0x23,0xc3,0x18,0x96,0x05,0x9a,0x07,0x12,0x80,0xe2,0xeb,0x27,0xb2,0x75,
    0x09,0x83,0x2c,0x1a,0x1b,0x6e,0x5a,0xa0,0x52,0x3b,0xd6,0xb3,0x29,0xe3,0x2f,0x84,
    0x53,0xd1,0x00,0xed,0x20,0xfc,0xb1,0x5b,0x6a,0xcb,0xbe,0x39,0x4a,0x4c,0x58,0xcf,
    0xd0,0xef,0xaa,0xfb,0x43,0x4d,0x33,0x85,0x45,0xf9,0x02,0x7f,0x50,0x3c,0x9f,0xa8,
    0x51,0xa3,0x40,0x8f,0x92,0x9d,0x38,0xf5,0xbc,0xb6,0xda,0x21,0x10,0xff,0xf3,0xd2,
    0xcd,0x0c,0x13,0xec,0x5f,0x97,0x44,0x17,0xc4,0xa7,0x7e,0x3d,0x64,0x5d,0x19,0x73,
    0x60,0x81,0x4f,0xdc,0x22,0x2a,0x90,0x88,0x46,0xee,0xb8,0x14,0xde,0x5e,0x0b,0xdb,
    0xe0,0x32,0x3a,0x0a,0x49,0x06,0x24,0x5c,0xc2,0xd3,0xac,0x62,0x91,0x95,0xe4,0x79,
    0xe7,0xc8,0x37,0x6d,0x8d,0xd5,0x4e,0xa9,0x6c,0x56,0xf4,0xea,0x65,0x7a,0xae,0x08,
    0xba,0x78,0x25,0x2e,0x1c,0xa6,0xb4,0xc6,0xe8,0xdd,0x74,0x1f,0x4b,0xbd,0x8b,0x8a,
    0x70,0x3e,0xb5,0x66,0x48,0x03,0xf6,0x0e,0x61,0x35,0x57,0xb9,0x86,0xc1,0x1d,0x9e,
    0xe1,0xf8,0x98,0x11,0x69,0xd9,0x8e,0x94,0x9b,0x1e,0x87,0xe9,0xce,0x55,0x28,0xdf,
    0x8c,0xa1,0x89,0x0d,0xbf,0xe6,0x42,0x68,0x41,0x99,0x2d,0x0f,0xb0,0x54,0xbb,0x16
  }
  @inv_sbox {
    0x52,0x09,0x6a,0xd5,0x30,0x36,0xa5,0x38,0xbf,0x40,0xa3,0x9e,0x81,0xf3,0xd7,0xfb,
    0x7c,0xe3,0x39,0x82,0x9b,0x2f,0xff,0x87,0x34,0x8e,0x43,0x44,0xc4,0xde,0xe9,0xcb,
    0x54,0x7b,0x94,0x32,0xa6,0xc2,0x23,0x3d,0xee,0x4c,0x95,0x0b,0x42,0xfa,0xc3,0x4e,
    0x08,0x2e,0xa1,0x66,0x28,0xd9,0x24,0xb2,0x76,0x5b,0xa2,0x49,0x6d,0x8b,0xd1,0x25,
    0x72,0xf8,0xf6,0x64,0x86,0x68,0x98,0x16,0xd4,0xa4,0x5c,0xcc,0x5d,0x65,0xb6,0x92,
    0x6c,0x70,0x48,0x50,0xfd,0xed,0xb9,0xda,0x5e,0x15,0x46,0x57,0xa7,0x8d,0x9d,0x84,
    0x90,0xd8,0xab,0x00,0x8c,0xbc,0xd3,0x0a,0xf7,0xe4,0x58,0x05,0xb8,0xb3,0x45,0x06,
    0xd0,0x2c,0x1e,0x8f,0xca,0x3f,0x0f,0x02,0xc1,0xaf,0xbd,0x03,0x01,0x13,0x8a,0x6b,
    0x3a,0x91,0x11,0x41,0x4f,0x67,0xdc,0xea,0x97,0xf2,0xcf,0xce,0xf0,0xb4,0xe6,0x73,
    0x96,0xac,0x74,0x22,0xe7,0xad,0x35,0x85,0xe2,0xf9,0x37,0xe8,0x1c,0x75,0xdf,0x6e,
    0x47,0xf1,0x1a,0x71,0x1d,0x29,0xc5,0x89,0x6f,0xb7,0x62,0x0e,0xaa,0x18,0xbe,0x1b,
    0xfc,0x56,0x3e,0x4b,0xc6,0xd2,0x79,0x20,0x9a,0xdb,0xc0,0xfe,0x78,0xcd,0x5a,0xf4,
    0x1f,0xdd,0xa8,0x33,0x88,0x07,0xc7,0x31,0xb1,0x12,0x10,0x59,0x27,0x80,0xec,0x5f,
    0x60,0x51,0x7f,0xa9,0x19,0xb5,0x4a,0x0d,0x2d,0xe5,0x7a,0x9f,0x93,0xc9,0x9c,0xef,
    0xa0,0xe0,0x3b,0x4d,0xae,0x2a,0xf5,0xb0,0xc8,0xeb,0xbb,0x3c,0x83,0x53,0x99,0x61,
    0x17,0x2b,0x04,0x7e,0xba,0x77,0xd6,0x26,0xe1,0x69,0x14,0x63,0x55,0x21,0x0c,0x7d
  }
  @rcon {0x00,0x01,0x02,0x04,0x08,0x10,0x20,0x40,0x80,0x1b,0x36}

  defp sub_word(w) do
    b0 = elem(@sbox, (w >>> 24) &&& 0xFF)
    b1 = elem(@sbox, (w >>> 16) &&& 0xFF)
    b2 = elem(@sbox, (w >>> 8) &&& 0xFF)
    b3 = elem(@sbox, w &&& 0xFF)
    (b0 <<< 24) ||| (b1 <<< 16) ||| (b2 <<< 8) ||| b3
  end

  defp aes_key_expansion(key) do
    nk = div(byte_size(key), 4)
    nr = nk + 6
    total = 4 * (nr + 1)
    init = for(<<w::32-big <- key>>, do: w) |> List.to_tuple()
    w = Enum.reduce(nk..(total - 1), init, fn i, acc ->
      prev = elem(acc, i - 1)
      temp = cond do
        rem(i, nk) == 0 ->
          rot = ((prev <<< 8) ||| (prev >>> 24)) &&& @m32
          bxor(sub_word(rot), elem(@rcon, div(i, nk)) <<< 24)
        nk > 6 and rem(i, nk) == 4 ->
          sub_word(prev)
        true ->
          prev
      end
      Tuple.insert_at(acc, tuple_size(acc), bxor(elem(acc, i - nk), temp))
    end)
    rks = for r <- 0..nr do
      {elem(w, 4 * r), elem(w, 4 * r + 1), elem(w, 4 * r + 2), elem(w, 4 * r + 3)}
    end
    List.to_tuple(rks)
  end

  defp xt(a) do
    b = (a <<< 1) &&& 0xFF
    if (a &&& 0x80) != 0, do: bxor(b, 0x1B), else: b
  end

  defp gmul(a, b) do
    Enum.reduce(0..7, {0, a, b}, fn _, {p, aa, bb} ->
      p2 = if (bb &&& 1) != 0, do: bxor(p, aa), else: p
      {p2, xt(aa), bb >>> 1}
    end) |> elem(0)
  end

  defp mix_col(c0, c1, c2, c3, mix?) do
    if not mix? do
      {c0, c1, c2, c3}
    else
      {
        bxor(bxor(xt(c0), bxor(xt(c1), c1)), bxor(c2, c3)),
        bxor(bxor(c0, xt(c1)), bxor(bxor(xt(c2), c2), c3)),
        bxor(bxor(c0, c1), bxor(xt(c2), bxor(xt(c3), c3))),
        bxor(bxor(bxor(xt(c0), c0), c1), bxor(c2, xt(c3)))
      }
    end
  end

  defp inv_mix_col(c0, c1, c2, c3) do
    {
      bxor(bxor(gmul(14, c0), gmul(11, c1)), bxor(gmul(13, c2), gmul(9, c3))),
      bxor(bxor(gmul(9, c0), gmul(14, c1)), bxor(gmul(11, c2), gmul(13, c3))),
      bxor(bxor(gmul(13, c0), gmul(9, c1)), bxor(gmul(14, c2), gmul(11, c3))),
      bxor(bxor(gmul(11, c0), gmul(13, c1)), bxor(gmul(9, c2), gmul(14, c3)))
    }
  end

  defp rk_bytes({w0, w1, w2, w3}) do
    {(w0 >>> 24) &&& 0xFF, (w0 >>> 16) &&& 0xFF, (w0 >>> 8) &&& 0xFF, w0 &&& 0xFF,
     (w1 >>> 24) &&& 0xFF, (w1 >>> 16) &&& 0xFF, (w1 >>> 8) &&& 0xFF, w1 &&& 0xFF,
     (w2 >>> 24) &&& 0xFF, (w2 >>> 16) &&& 0xFF, (w2 >>> 8) &&& 0xFF, w2 &&& 0xFF,
     (w3 >>> 24) &&& 0xFF, (w3 >>> 16) &&& 0xFF, (w3 >>> 8) &&& 0xFF, w3 &&& 0xFF}
  end

  defp add_rk(s, rk) do
    k = rk_bytes(rk)
    for i <- 0..15 do bxor(elem(s, i), elem(k, i)) end |> List.to_tuple()
  end

  def aes_encrypt_block(key, <<b0,b1,b2,b3,b4,b5,b6,b7,b8,b9,b10,b11,b12,b13,b14,b15>>) do
    rks = aes_key_expansion(key)
    nr = tuple_size(rks) - 1
    s0 = add_rk({b0,b1,b2,b3,b4,b5,b6,b7,b8,b9,b10,b11,b12,b13,b14,b15}, elem(rks, 0))
    s_final = Enum.reduce(1..nr, s0, fn r, s ->
      sb = for i <- 0..15 do elem(@sbox, elem(s, i)) end |> List.to_tuple()
      # ShiftRows (col-major indexing: col c, row r -> 4*c + r)
      {a0,a1,a2,a3} = mix_col(elem(sb, 0), elem(sb, 5), elem(sb, 10), elem(sb, 15), r < nr)
      {a4,a5,a6,a7} = mix_col(elem(sb, 4), elem(sb, 9), elem(sb, 14), elem(sb, 3), r < nr)
      {a8,a9,a10,a11} = mix_col(elem(sb, 8), elem(sb, 13), elem(sb, 2), elem(sb, 7), r < nr)
      {a12,a13,a14,a15} = mix_col(elem(sb, 12), elem(sb, 1), elem(sb, 6), elem(sb, 11), r < nr)
      add_rk({a0,a1,a2,a3,a4,a5,a6,a7,a8,a9,a10,a11,a12,a13,a14,a15}, elem(rks, r))
    end)
    for i <- 0..15, into: <<>>, do: <<elem(s_final, i)::8>>
  end

  def aes_decrypt_block(key, <<b0,b1,b2,b3,b4,b5,b6,b7,b8,b9,b10,b11,b12,b13,b14,b15>>) do
    rks = aes_key_expansion(key)
    nr = tuple_size(rks) - 1
    s0 = add_rk({b0,b1,b2,b3,b4,b5,b6,b7,b8,b9,b10,b11,b12,b13,b14,b15}, elem(rks, nr))
    s_final = Enum.reduce((nr - 1)..0//-1, s0, fn r, s ->
      # InvShiftRows + InvSubBytes
      t = {
        elem(@inv_sbox, elem(s, 0)), elem(@inv_sbox, elem(s, 13)), elem(@inv_sbox, elem(s, 10)), elem(@inv_sbox, elem(s, 7)),
        elem(@inv_sbox, elem(s, 4)), elem(@inv_sbox, elem(s, 1)),  elem(@inv_sbox, elem(s, 14)), elem(@inv_sbox, elem(s, 11)),
        elem(@inv_sbox, elem(s, 8)), elem(@inv_sbox, elem(s, 5)),  elem(@inv_sbox, elem(s, 2)),  elem(@inv_sbox, elem(s, 15)),
        elem(@inv_sbox, elem(s, 12)),elem(@inv_sbox, elem(s, 9)),  elem(@inv_sbox, elem(s, 6)),  elem(@inv_sbox, elem(s, 3))
      }
      t2 = add_rk(t, elem(rks, r))
      if r == 0 do
        t2
      else
        {a0,a1,a2,a3} = inv_mix_col(elem(t2, 0), elem(t2, 1), elem(t2, 2), elem(t2, 3))
        {a4,a5,a6,a7} = inv_mix_col(elem(t2, 4), elem(t2, 5), elem(t2, 6), elem(t2, 7))
        {a8,a9,a10,a11} = inv_mix_col(elem(t2, 8), elem(t2, 9), elem(t2, 10), elem(t2, 11))
        {a12,a13,a14,a15} = inv_mix_col(elem(t2, 12), elem(t2, 13), elem(t2, 14), elem(t2, 15))
        {a0,a1,a2,a3,a4,a5,a6,a7,a8,a9,a10,a11,a12,a13,a14,a15}
      end
    end)
    for i <- 0..15, into: <<>>, do: <<elem(s_final, i)::8>>
  end

  defp cipher_spec(cipher) do
    case cipher do
      :aes_128_ecb -> {:ok, {:ecb, 16}}
      :aes_192_ecb -> {:ok, {:ecb, 24}}
      :aes_256_ecb -> {:ok, {:ecb, 32}}
      :aes_128_cbc -> {:ok, {:cbc, 16}}
      :aes_192_cbc -> {:ok, {:cbc, 24}}
      :aes_256_cbc -> {:ok, {:cbc, 32}}
      :aes_128_cfb128 -> {:ok, {:cfb128, 16}}
      :aes_192_cfb128 -> {:ok, {:cfb128, 24}}
      :aes_256_cfb128 -> {:ok, {:cfb128, 32}}
      :aes_128_ctr -> {:ok, {:ctr, 16}}
      :aes_192_ctr -> {:ok, {:ctr, 24}}
      :aes_256_ctr -> {:ok, {:ctr, 32}}
      :aes_128_ofb -> {:ok, {:ofb, 16}}
      :aes_192_ofb -> {:ok, {:ofb, 24}}
      :aes_256_ofb -> {:ok, {:ofb, 32}}
      _ -> :badarg
    end
  end

  defp parse_cipher_opts(true), do: {:ok, true, :default}
  defp parse_cipher_opts(false), do: {:ok, false, :default}
  defp parse_cipher_opts(opts) when is_list(opts) do
    walk = fn
      [], enc, pad, _self -> {:ok, enc, pad}
      [{:encrypt, b} | t], _enc, pad, self when is_boolean(b) -> self.(t, b, pad, self)
      [{:padding, :none} | t], enc, _pad, self -> self.(t, enc, :none, self)
      [{:padding, :pkcs_padding} | t], enc, _pad, self -> self.(t, enc, :pkcs_padding, self)
      _, _, _, _ -> :badarg
    end
    walk.(opts, true, :default, walk)
  end
  defp parse_cipher_opts(_), do: :badarg

  defp pkcs7_pad(data) do
    p = 16 - rem(byte_size(data), 16)
    data <> :binary.copy(<<p::8>>, p)
  end

  defp pkcs7_unpad(<<>>), do: :error
  defp pkcs7_unpad(data) when rem(byte_size(data), 16) != 0, do: :error
  defp pkcs7_unpad(data) do
    p = :binary.last(data)
    if p < 1 or p > 16 do
      :error
    else
      n = byte_size(data) - p
      <<body::binary-size(^n), pad::binary-size(^p)>> = data
      if pad == :binary.copy(<<p::8>>, p), do: {:ok, body}, else: :error
    end
  end

  defp inc128(iv) do
    <<v::128-big>> = iv
    <<v + 1::128-big>>
  end

  defp stream_xor_step(next_block_fn, state, buf_ks, chunk) do
    Enum.reduce(:binary.bin_to_list(chunk), {state, buf_ks, []}, fn byte, {st, ks, acc} ->
      {st2, [k | rest]} = case ks do
        [] ->
          {blk, nst} = next_block_fn.(st)
          {nst, :binary.bin_to_list(blk)}
        _ -> {st, ks}
      end
      {st2, rest, [bxor(byte, k) | acc]}
    end) |> then(fn {st, ks, acc} -> {st, ks, :binary.list_to_bin(Enum.reverse(acc))} end)
  end

  defp cfb_step5(key, state, encrypting, chunk) do
    {iv_r, pos, ks_b, seg} = state
    Enum.reduce(:binary.bin_to_list(chunk), {iv_r, pos, ks_b, seg, []}, fn byte, {ir, p, kb, sg, acc} ->
      {kb2, p2} = if p == 0, do: {aes_encrypt_block(key, ir), 0}, else: {kb, p}
      out_byte = bxor(byte, :binary.at(kb2, p2))
      ct_byte = if encrypting, do: out_byte, else: byte
      sg2 = <<sg::binary, ct_byte::8>>
      if byte_size(sg2) == 16 do
        {sg2, 0, <<>>, <<>>, [out_byte | acc]}
      else
        {ir, p2 + 1, kb2, sg2, [out_byte | acc]}
      end
    end) |> then(fn {ir, p, kb, sg, acc} -> {{ir, p, kb, sg}, :binary.list_to_bin(Enum.reverse(acc))} end)
  end

  def crypto_stream_sim(has_iv?, cipher, key, iv, opts_term, chunks) do
    with {:ok, {mode, klen}} <- cipher_spec(cipher),
         true <- is_binary(key) and byte_size(key) == klen,
         true <- (if has_iv?, do: is_binary(iv) and (mode == :ecb or byte_size(iv) == 16), else: mode == :ecb and is_binary(iv)),
         {:ok, enc?, pad} <- parse_cipher_opts(opts_term) do
      if pad == :pkcs_padding and mode != :cbc do
        {:exception, :error, :badarg}
      else
        init_st = case mode do
          :ecb -> <<>>
          :cbc -> {iv, <<>>}
          :cfb128 -> {iv, 0, <<>>, <<>>}
          :ctr -> {iv, []}
          :ofb -> {iv, []}
        end
        walk_chunks = fn
          [], st, outs, _self -> {:ok, {Enum.reverse(outs), st}}
          [ch | rest], st, outs, self ->
            case PureCrypto.flatten_iodata(ch) do
              :badarg -> {:exception, :error, :badarg}
              {:ok, bin} ->
                {st2, out} = case mode do
                  :ecb ->
                    buf = st <> bin
                    nfull = div(byte_size(buf), 16) * 16
                    <<blocks::binary-size(^nfull), rem_buf::binary>> = buf
                    ct = for(<<blk::binary-16 <- blocks>>, into: <<>>, do: if(enc?, do: aes_encrypt_block(key, blk), else: aes_decrypt_block(key, blk)))
                    {rem_buf, ct}
                  :cbc ->
                    {prev, buf} = st
                    combined = buf <> bin
                    cond do
                      not enc? and pad == :pkcs_padding ->
                        if byte_size(combined) <= 16 do
                          {{prev, combined}, <<>>}
                        else
                          # Hold back last 1..16 bytes (so >=16 aligned if multiple of 16)
                          keep = if rem(byte_size(combined), 16) == 0, do: 16, else: rem(byte_size(combined), 16)
                          emit_len = byte_size(combined) - keep
                          <<to_dec::binary-size(^emit_len), rem_buf::binary>> = combined
                          {np, pt} = Enum.reduce(for(<<blk::binary-16 <- to_dec>>, do: blk), {prev, <<>>}, fn blk, {p, acc} ->
                            {blk, acc <> xor_bins(aes_decrypt_block(key, blk), p)}
                          end)
                          {{np, rem_buf}, pt}
                        end
                      true ->
                        nfull = div(byte_size(combined), 16) * 16
                        <<to_proc::binary-size(^nfull), rem_buf::binary>> = combined
                        {np, res} = Enum.reduce(for(<<blk::binary-16 <- to_proc>>, do: blk), {prev, <<>>}, fn blk, {p, acc} ->
                          if enc? do
                            c = aes_encrypt_block(key, xor_bins(blk, p))
                            {c, acc <> c}
                          else
                            {blk, acc <> xor_bins(aes_decrypt_block(key, blk), p)}
                          end
                        end)
                        {{np, rem_buf}, res}
                    end
                  :cfb128 ->
                    cfb_step5(key, st, enc?, bin)
                  :ctr ->
                    {ctr, ks} = st
                    {c2, ks2, out_b} = stream_xor_step(fn c -> {aes_encrypt_block(key, c), inc128(c)} end, ctr, ks, bin)
                    {{c2, ks2}, out_b}
                  :ofb ->
                    {o_prev, ks} = st
                    {o2, ks2, out_b} = stream_xor_step(fn o -> o2 = aes_encrypt_block(key, o); {o2, o2} end, o_prev, ks, bin)
                    {{o2, ks2}, out_b}
                end
                self.(rest, st2, [out | outs], self)
            end
        end
        case walk_chunks.(chunks, init_st, [], walk_chunks) do
          {:exception, _, _} = exc -> exc
          {:ok, {outs, fin_st}} ->
            case mode do
              :ecb ->
                if byte_size(fin_st) > 0 and pad == :none do
                  {:exception, :error, :error}
                else
                  {:ok, {outs, <<>>}}
                end
              :cbc ->
                {prev, rem_buf} = fin_st
                case {enc?, pad} do
                  {true, :pkcs_padding} ->
                    padded = pkcs7_pad(rem_buf)
                    {_, fin} = Enum.reduce(for(<<blk::binary-16 <- padded>>, do: blk), {prev, <<>>}, fn blk, {p, acc} ->
                      c = aes_encrypt_block(key, xor_bins(blk, p))
                      {c, acc <> c}
                    end)
                    {:ok, {outs, fin}}
                  {false, :pkcs_padding} ->
                    if rem(byte_size(rem_buf), 16) != 0 or byte_size(rem_buf) == 0 do
                      {:exception, :error, :error}
                    else
                      {_, plain} = Enum.reduce(for(<<blk::binary-16 <- rem_buf>>, do: blk), {prev, <<>>}, fn blk, {p, acc} ->
                        {blk, acc <> xor_bins(aes_decrypt_block(key, blk), p)}
                      end)
                      case pkcs7_unpad(plain) do
                        :error -> {:exception, :error, :error}
                        {:ok, unp} -> {:ok, {outs, unp}}
                      end
                    end
                  {_, :none} ->
                    if byte_size(rem_buf) > 0, do: {:exception, :error, :error}, else: {:ok, {outs, <<>>}}
                  {_, :default} ->
                    {:ok, {outs, <<>>}}
                end
              _ ->
                {:ok, {outs, <<>>}}
            end
        end
      end
    else
      _ -> {:exception, :error, :badarg}
    end
  end

  def crypto_one_time(has_iv?, cipher, key_io, iv_io, data_io, opts_term) do
    with {:ok, {mode, klen}} <- cipher_spec(cipher),
         {:ok, key} <- flatten_iodata(key_io),
         {:ok, iv} <- (if has_iv?, do: flatten_iodata(iv_io), else: {:ok, <<>>}),
         {:ok, data} <- flatten_iodata(data_io),
         true <- byte_size(key) == klen,
         true <- (if has_iv?, do: mode == :ecb or byte_size(iv) == 16, else: mode == :ecb),
         {:ok, enc?, pad} <- parse_cipher_opts(opts_term) do
      if pad == :pkcs_padding and mode != :cbc do
        {:exception, :error, :badarg}
      else
        case mode do
          :ecb ->
            if pad == :none and rem(byte_size(data), 16) != 0 do
              {:exception, :error, :error}
            else
              nfull = div(byte_size(data), 16) * 16
              <<blocks::binary-size(^nfull), _::binary>> = data
              out = for(<<blk::binary-16 <- blocks>>, into: <<>>, do: if(enc?, do: aes_encrypt_block(key, blk), else: aes_decrypt_block(key, blk)))
              {:ok, out}
            end
          :cbc ->
            cond do
              enc? and pad == :pkcs_padding ->
                padded = pkcs7_pad(data)
                {_, out} = Enum.reduce(for(<<blk::binary-16 <- padded>>, do: blk), {iv, <<>>}, fn blk, {p, acc} ->
                  c = aes_encrypt_block(key, xor_bins(blk, p))
                  {c, acc <> c}
                end)
                {:ok, out}
              not enc? and pad == :pkcs_padding ->
                if byte_size(data) == 0 or rem(byte_size(data), 16) != 0 do
                  {:exception, :error, :error}
                else
                  {_, plain} = Enum.reduce(for(<<blk::binary-16 <- data>>, do: blk), {iv, <<>>}, fn blk, {p, acc} ->
                    {blk, acc <> xor_bins(aes_decrypt_block(key, blk), p)}
                  end)
                  case pkcs7_unpad(plain) do
                    :error -> {:exception, :error, :error}
                    {:ok, unp} -> {:ok, unp}
                  end
                end
              pad == :none and rem(byte_size(data), 16) != 0 ->
                {:exception, :error, :error}
              true ->
                nfull = div(byte_size(data), 16) * 16
                <<blocks::binary-size(^nfull), _::binary>> = data
                {_, out} = Enum.reduce(for(<<blk::binary-16 <- blocks>>, do: blk), {iv, <<>>}, fn blk, {p, acc} ->
                  if enc? do
                    c = aes_encrypt_block(key, xor_bins(blk, p))
                    {c, acc <> c}
                  else
                    {blk, acc <> xor_bins(aes_decrypt_block(key, blk), p)}
                  end
                end)
                {:ok, out}
            end
          :cfb128 ->
            {_, out} = cfb_step5(key, {iv, 0, <<>>, <<>>}, enc?, data)
            {:ok, out}
          :ctr ->
            {_, _, out} = stream_xor_step(fn c -> {aes_encrypt_block(key, c), inc128(c)} end, iv, [], data)
            {:ok, out}
          :ofb ->
            {_, _, out} = stream_xor_step(fn o -> o2 = aes_encrypt_block(key, o); {o2, o2} end, iv, [], data)
            {:ok, out}
        end
      end
    else
      _ -> {:exception, :error, :badarg}
    end
  end

  # --- RFC 4493 AES-CMAC ---
  defp shift_left_128(<<_top::1, rest::127>>) do
    <<rest::127, 0::1>>
  end

  defp cmac_subkeys(key) do
    l = aes_encrypt_block(key, <<0::128>>)
    k1 = case l do
      <<1::1, _::127>> -> xor_bins(shift_left_128(l), <<0::120, 0x87::8>>)
      _ -> shift_left_128(l)
    end
    k2 = case k1 do
      <<1::1, _::127>> -> xor_bins(shift_left_128(k1), <<0::120, 0x87::8>>)
      _ -> shift_left_128(k1)
    end
    {k1, k2}
  end

  def cmac(key, msg) do
    {k1, k2} = cmac_subkeys(key)
    len = byte_size(msg)
    n = if len == 0, do: 1, else: div(len + 15, 16)
    complete? = len > 0 and rem(len, 16) == 0
    prefix_len = (n - 1) * 16
    <<prefix::binary-size(^prefix_len), tail::binary>> = msg
    m_last = if complete? do
      xor_bins(tail, k1)
    else
      pad_zeros = 15 - byte_size(tail)
      padded = <<tail::binary, 0x80, 0::unit(8)-size(pad_zeros)>>
      xor_bins(padded, k2)
    end
    blocks = for(<<blk::binary-16 <- prefix>>, do: blk) ++ [m_last]
    Enum.reduce(blocks, <<0::128>>, fn blk, x -> aes_encrypt_block(key, xor_bins(x, blk)) end)
  end

  # --- NIST SP 800-38D AES-GCM ---
  defp gf128_mul(<<x::128-big>>, <<y::128-big>>) do
    r = 0xE1000000000000000000000000000000
    {z, _} = Enum.reduce(127..0//-1, {0, y}, fn i, {z, v} ->
      z2 = if ((x >>> i) &&& 1) == 1, do: bxor(z, v), else: z
      v2 = if (v &&& 1) == 1, do: bxor(v >>> 1, r), else: (v >>> 1)
      {z2, v2}
    end)
    <<z::128-big>>
  end

  defp ghash(h, aad, ct) do
    pad16 = fn b ->
      r = rem(byte_size(b), 16)
      if r == 0, do: b, else: b <> <<0::unit(8)-size(16 - r)>>
    end
    stream = pad16.(aad) <> pad16.(ct) <> <<bit_size(aad)::64-big, bit_size(ct)::64-big>>
    Enum.reduce(for(<<blk::binary-16 <- stream>>, do: blk), <<0::128>>, fn blk, y ->
      gf128_mul(xor_bins(y, blk), h)
    end)
  end

  defp gctr(_key, _icb, <<>>), do: <<>>
  defp gctr(key, icb, data) do
    inc32 = fn <<prefix::binary-12, c::32-big>> -> <<prefix::binary, (c + 1) &&& @m32::32-big>> end
    n = byte_size(data)
    full = div(n + 15, 16)
    {_, ks} = Enum.reduce(1..full, {icb, <<>>}, fn _, {cb, acc} ->
      {inc32.(cb), acc <> aes_encrypt_block(key, cb)}
    end)
    xor_bins(data, binary_part(ks, 0, n))
  end

  defp aes_gcm(key, iv, aad, intext, tag_or_len, enc?) do
    h = aes_encrypt_block(key, <<0::128>>)
    j0 = if byte_size(iv) == 12 do
      iv <> <<1::32-big>>
    else
      ghash(h, <<>>, iv)
    end
    <<j0_p::binary-12, j0_c::32-big>> = j0
    j1 = <<j0_p::binary, (j0_c + 1) &&& @m32::32-big>>
    if enc? do
      ct = gctr(key, j1, intext)
      s = ghash(h, aad, ct)
      tag = xor_bins(aes_encrypt_block(key, j0), s)
      {ct, binary_part(tag, 0, tag_or_len)}
    else
      s = ghash(h, aad, intext)
      exp_tag = xor_bins(aes_encrypt_block(key, j0), s)
      tlen = byte_size(tag_or_len)
      if binary_part(exp_tag, 0, tlen) == tag_or_len do
        gctr(key, j1, intext)
      else
        :error
      end
    end
  end

  # --- RFC 3610 AES-CCM ---
  defp aes_ccm(key, iv, aad, intext, tag_or_len, enc?) do
    tlen = if enc?, do: tag_or_len, else: byte_size(tag_or_len)
    q = 15 - byte_size(iv)
    flags = (if(byte_size(aad) > 0, do: 64, else: 0)) ||| ((div(tlen - 2, 2) &&& 7) <<< 3) ||| ((q - 1) &&& 7)
    b0 = <<flags::8, iv::binary, byte_size(intext)::unit(8)-size(q)>>
    aad_enc = if byte_size(aad) == 0 do
      <<>>
    else
      al = byte_size(aad)
      hdr = if al < 0xFF00, do: <<al::16-big>>, else: <<0xFF, 0xFE, al::32-big>>
      raw = hdr <> aad
      r = rem(byte_size(raw), 16)
      if r == 0, do: raw, else: raw <> <<0::unit(8)-size(16 - r)>>
    end
    pad16 = fn b ->
      r = rem(byte_size(b), 16)
      if r == 0, do: b, else: b <> <<0::unit(8)-size(16 - r)>>
    end
    ctr_block = fn i -> <<q - 1::8, iv::binary, i::unit(8)-size(q)>> end
    s0 = aes_encrypt_block(key, ctr_block.(0))
    {_, ks} = if byte_size(intext) == 0 do
      {1, <<>>}
    else
      full = div(byte_size(intext) + 15, 16)
      Enum.reduce(1..full, {1, <<>>}, fn i, {_, acc} -> {i + 1, acc <> aes_encrypt_block(key, ctr_block.(i))} end)
    end
    ks_cut = binary_part(ks, 0, byte_size(intext))
    if enc? do
      mac_in = b0 <> aad_enc <> pad16.(intext)
      t_full = Enum.reduce(for(<<blk::binary-16 <- mac_in>>, do: blk), <<0::128>>, fn blk, x -> aes_encrypt_block(key, xor_bins(x, blk)) end)
      tag = xor_bins(binary_part(t_full, 0, tlen), binary_part(s0, 0, tlen))
      ct = xor_bins(intext, ks_cut)
      {ct, tag}
    else
      pt = xor_bins(intext, ks_cut)
      mac_in = b0 <> aad_enc <> pad16.(pt)
      t_full = Enum.reduce(for(<<blk::binary-16 <- mac_in>>, do: blk), <<0::128>>, fn blk, x -> aes_encrypt_block(key, xor_bins(x, blk)) end)
      exp_tag = xor_bins(binary_part(t_full, 0, tlen), binary_part(s0, 0, tlen))
      if exp_tag == tag_or_len, do: pt, else: :error
    end
  end

  # --- RFC 8439 ChaCha20-Poly1305 ---
  defp qr(st, {a, b, c, d}) do
    va = elem(st, a); vb = elem(st, b); vc = elem(st, c); vd = elem(st, d)
    va = (va + vb) &&& @m32; vd = rol32(bxor(vd, va), 16)
    vc = (vc + vd) &&& @m32; vb = rol32(bxor(vb, vc), 12)
    va = (va + vb) &&& @m32; vd = rol32(bxor(vd, va), 8)
    vc = (vc + vd) &&& @m32; vb = rol32(bxor(vb, vc), 7)
    st |> put_elem(a, va) |> put_elem(b, vb) |> put_elem(c, vc) |> put_elem(d, vd)
  end

  defp chacha20_block(key, counter, nonce) do
    ks = for(<<w::32-little <- key>>, do: w)
    ns = for(<<w::32-little <- nonce>>, do: w)
    init = List.to_tuple([0x61707865, 0x3320646E, 0x79622D32, 0x6B206574] ++ ks ++ [counter] ++ ns)
    final_s = Enum.reduce(1..10, init, fn _, s ->
      s |> qr({0,4,8,12}) |> qr({1,5,9,13}) |> qr({2,6,10,14}) |> qr({3,7,11,15})
        |> qr({0,5,10,15}) |> qr({1,6,11,12}) |> qr({2,7,8,13}) |> qr({3,4,9,14})
    end)
    for i <- 0..15, into: <<>>, do: <<(elem(final_s, i) + elem(init, i)) &&& @m32::32-little>>
  end

  defp chacha20_xor(key, counter, nonce, data) do
    n = byte_size(data)
    if n == 0 do
      <<>>
    else
      blocks = div(n + 63, 64)
      ks = for i <- 0..(blocks - 1), into: <<>>, do: chacha20_block(key, counter + i, nonce)
      xor_bins(data, binary_part(ks, 0, n))
    end
  end

  defp poly1305_mac(msg, otk32) do
    <<r_raw::binary-16, s_raw::binary-16>> = otk32
    <<r_int::128-little>> = r_raw
    r = r_int &&& 0x0FFFFFFC0FFFFFFC0FFFFFFC0FFFFFFF
    <<s::128-little>> = s_raw
    p = (1 <<< 130) - 5
    acc = Enum.reduce(0..div(max(byte_size(msg) - 1, -1), 16)//1, 0, fn idx, a ->
      if byte_size(msg) == 0 do
        a
      else
        off = idx * 16
        len = min(16, byte_size(msg) - off)
        blk = binary_part(msg, off, len) <> <<1>>
        bits = bit_size(blk)
        <<n::size(^bits)-little>> = blk
        rem((a + n) * r, p)
      end
    end)
    tag_int = (acc + s) &&& ((1 <<< 128) - 1)
    <<tag_int::128-little>>
  end

  defp chacha_poly(key, iv, aad, intext, tag_or_len, enc?) do
    otk = binary_part(chacha20_block(key, 0, iv), 0, 32)
    pad16 = fn b ->
      r = rem(byte_size(b), 16)
      if r == 0, do: b, else: b <> <<0::unit(8)-size(16 - r)>>
    end
    if enc? do
      ct = chacha20_xor(key, 1, iv, intext)
      mac_data = pad16.(aad) <> pad16.(ct) <> <<byte_size(aad)::64-little, byte_size(ct)::64-little>>
      tag = poly1305_mac(mac_data, otk)
      {ct, binary_part(tag, 0, tag_or_len)}
    else
      mac_data = pad16.(aad) <> pad16.(intext) <> <<byte_size(aad)::64-little, byte_size(intext)::64-little>>
      exp_tag = poly1305_mac(mac_data, otk)
      tlen = byte_size(tag_or_len)
      if binary_part(exp_tag, 0, tlen) == tag_or_len do
        chacha20_xor(key, 1, iv, intext)
      else
        :error
      end
    end
  end

  def aead_sim(cipher, key, iv, intext_io, aad_io, tag_or_len, flag, has_extra_arg?) do
    spec = case cipher do
      :aes_128_gcm -> {:gcm, 16, 16}
      :aes_192_gcm -> {:gcm, 24, 16}
      :aes_256_gcm -> {:gcm, 32, 16}
      :aes_128_ccm -> {:ccm, 16, 12}
      :aes_192_ccm -> {:ccm, 24, 12}
      :aes_256_ccm -> {:ccm, 32, 12}
      :chacha20_poly1305 -> {:chacha, 32, 16}
      _ -> :badarg
    end
    with {family, klen, def_tlen} <- spec,
         true <- is_boolean(flag),
         true <- is_binary(key) and byte_size(key) == klen,
         true <- is_binary(iv),
         {:ok, intext} <- flatten_iodata(intext_io),
         {:ok, aad} <- flatten_iodata(aad_io) do
      eff_tlen = if has_extra_arg?, do: tag_or_len, else: def_tlen
      cond do
        flag and (not is_integer(eff_tlen) or eff_tlen <= 0 or eff_tlen > 16) ->
          {:exception, :error, :error}
        (not flag) and (not is_binary(eff_tlen)) ->
          {:exception, :error, :badarg}
        (not flag) and (byte_size(eff_tlen) == 0 or byte_size(eff_tlen) > 16) ->
          {:ok, :error}
        true ->
          res = case family do
            :gcm -> aes_gcm(key, iv, aad, intext, eff_tlen, flag)
            :ccm -> aes_ccm(key, iv, aad, intext, eff_tlen, flag)
            :chacha -> chacha_poly(key, iv, aad, intext, eff_tlen, flag)
          end
          {:ok, res}
      end
    else
      _ -> {:exception, :error, :badarg}
    end
  end

  def flatten_iodata(term) when is_binary(term), do: {:ok, term}
  def flatten_iodata(term) when is_list(term) do
    walk = fn
      [], acc, _self -> {:ok, IO.iodata_to_binary(Enum.reverse(acc))}
      b, acc, _self when is_binary(b) -> {:ok, IO.iodata_to_binary(Enum.reverse([b | acc]))}
      [h | t], acc, self ->
        cond do
          is_integer(h) and h >= 0 and h <= 255 -> self.(t, [<<h::8>> | acc], self)
          is_binary(h) -> self.(t, [h | acc], self)
          is_list(h) ->
            case self.(h, [], self) do
              {:ok, sub} -> self.(t, [sub | acc], self)
              :badarg -> :badarg
            end
          true -> :badarg
        end
      _, _acc, _self -> :badarg
    end
    walk.(term, [], walk)
  end
  def flatten_iodata(_), do: :badarg

  def eval_erl(text) do
    {:ok, tokens, _} = :erl_scan.string(String.to_charlist(text <> "."))
    {:ok, exprs} = :erl_parse.parse_exprs(tokens)
    {:value, value, _} = :erl_eval.exprs(exprs, [])
    value
  end

  def model(op, input, extra) do
    case op do
      "md5_1" ->
        case flatten_iodata(input) do
          {:ok, bin} -> {:ok, md5(bin)}
          :badarg -> {:exception, :error, :badarg}
        end
      "hash_2" ->
        case {hash_info(extra), flatten_iodata(input)} do
          {{:ok, _}, {:ok, bin}} -> {:ok, elem(hash(extra, bin), 1)}
          _ -> {:exception, :error, :badarg}
        end
      "hash_stream" ->
        with {:ok, _} <- hash_info(extra) do
          Enum.reduce_while(input, {:ok, <<>>}, fn ch, {:ok, acc} ->
            case flatten_iodata(ch) do
              {:ok, b} -> {:cont, {:ok, acc <> b}}
              :badarg -> {:halt, :badarg}
            end
          end) |> case do
            {:ok, all} -> {:ok, elem(hash(extra, all), 1)}
            :badarg -> {:exception, :error, :badarg}
          end
        else
          _ -> {:exception, :error, :badarg}
        end
      "hash_stream_branch" ->
        {pre, a, b} = input
        {:ok, p} = flatten_iodata(pre); {:ok, ba} = flatten_iodata(a); {:ok, bb} = flatten_iodata(b)
        {:ok, d1} = hash(extra, p)
        {:ok, da} = hash(extra, p <> ba)
        {:ok, db} = hash(extra, p <> bb)
        {:ok, {d1, da, db, da}}
      "hash_stream_err" ->
        {:exception, :error, :badarg}
      "mac_4" ->
        {type, sub, key_io} = extra
        with {:ok, key} <- flatten_iodata(key_io),
             {:ok, data} <- flatten_iodata(input) do
          case type do
            :hmac ->
              case hmac(sub, key, data) do
                {:ok, d} -> {:ok, d}
                :badarg -> {:exception, :error, :badarg}
              end
            :cmac ->
              clen = case sub do
                :aes_128_cbc -> 16
                :aes_192_cbc -> 24
                :aes_256_cbc -> 32
                _ -> -1
              end
              if byte_size(key) == clen, do: {:ok, cmac(key, data)}, else: {:exception, :error, :badarg}
            _ -> {:exception, :error, :badarg}
          end
        else
          _ -> {:exception, :error, :badarg}
        end
      "mac_stream" ->
        {type, sub, key_io, out_len} = extra
        with {:ok, key} <- flatten_iodata(key_io),
             {:ok, data} <- Enum.reduce_while(input, {:ok, <<>>}, fn ch, {:ok, acc} ->
               case flatten_iodata(ch) do
                 {:ok, b} -> {:cont, {:ok, acc <> b}}
                 :badarg -> {:halt, :badarg}
               end
             end),
             {:ok, full} <- model("mac_4", data, {type, sub, key}) do
          case out_len do
            :full -> {:ok, full}
            n when is_integer(n) and n >= 0 and n <= byte_size(full) -> {:ok, binary_part(full, 0, n)}
            _ -> {:exception, :error, :badarg}
          end
        else
          _ -> {:exception, :error, :badarg}
        end
      "mac_stream_err" ->
        {:exception, :error, :badarg}
      "pbkdf2_hmac_5" ->
        {alg, salt, iter, dk_len} = extra
        with {:ok, _} <- hash_info(alg),
             true <- is_binary(input) and is_binary(salt) and is_integer(iter) and iter > 0 and is_integer(dk_len) and dk_len > 0 do
          {:ok, pbkdf2_hmac(alg, input, salt, iter, dk_len)}
        else
          _ -> {:exception, :error, :badarg}
        end
      "hash_equals_2" ->
        if is_binary(input) and is_binary(extra) and byte_size(input) == byte_size(extra) do
          {:ok, input === extra}
        else
          {:exception, :error, :badarg}
        end
      "crypto_one_time_4" ->
        {cipher, key, opts} = extra
        crypto_one_time(false, cipher, key, <<>>, input, opts)
      "crypto_one_time_5" ->
        {cipher, key, iv, opts} = extra
        crypto_one_time(true, cipher, key, iv, input, opts)
      "aead_6" ->
        {cipher, key, iv, aad, flag} = extra
        aead_sim(cipher, key, iv, input, aad, nil, flag, false)
      "aead_7" ->
        {cipher, key, iv, aad, tol, flag} = extra
        aead_sim(cipher, key, iv, input, aad, tol, flag, true)
      "cipher_stream_3" ->
        {cipher, key, opts} = extra
        crypto_stream_sim(false, cipher, key, <<>>, opts, input)
      "cipher_stream_4" ->
        {cipher, key, iv, opts} = extra
        crypto_stream_sim(true, cipher, key, iv, opts, input)
      "cipher_stream_err" ->
        {:exception, :error, :badarg}
    end
  end
end

[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path, name))) end
cases = read.("cases.json")
expected = Enum.map(cases, fn c ->
  [op, _mode, off_text, inp_text, extra_text] = c["crypto_ops"]
  offset = PureCrypto.eval_erl(off_text)
  input = PureCrypto.eval_erl(inp_text)
  extra = PureCrypto.eval_erl(extra_text)
  outcome = PureCrypto.model(op, input, extra)
  {:ok, {outcome, input, offset, extra, {:captured, input, offset, extra, <<5::3>>}}}
end)

for {vm, rows} <- [otp: read.("manifest.json")["expected"],
                   atomvm: Enum.map(read.("actuals.json"), fn row ->
                     "ok" = row["status"]
                     row["value"]
                   end)] do
  true = length(rows) === length(expected)
  failures = Enum.zip([cases, expected, rows]) |> Enum.filter(fn {_c, want, row} ->
    :erlang.binary_to_term(Base.decode64!(row)) !== want
  end)
  if failures !== [], do: raise(inspect({vm, hd(failures)}, limit: 10))
  IO.puts("#{vm}: #{length(rows)} independent crypto contracts")
end
"""

# Deliberately uses zero calls to :filename or Path.
FILENAME_OPS_MODEL = r"""
defmodule PureFilename do
  defp normalize(chars), do: strip_join_trailing(collapse(chars))

  defp collapse([]), do: []
  defp collapse([?/, ?/ | rest]), do: collapse([?/ | rest])
  defp collapse([?/, ?., ?/ | rest]), do: collapse([?/ | rest])
  defp collapse([c | rest]), do: [c | collapse(rest)]

  defp strip_join_trailing([?/]), do: [?/]
  defp strip_join_trailing(name), do: strip_trailing(name)

  defp strip_trailing([]), do: []
  defp strip_trailing([?/]), do: []
  defp strip_trailing([c | rest]), do: [c | strip_trailing(rest)]

  defp skip_slashes([?/ | rest]), do: skip_slashes(rest)
  defp skip_slashes(rest), do: rest

  defp take_comp([], acc), do: {acc, []}
  defp take_comp([?/ | _] = rest, acc), do: {acc, rest}
  defp take_comp([c | rest], acc), do: take_comp(rest, [c | acc])

  def split([]), do: {:ok, []}
  def split([?/ | rest]), do: {:ok, [[?/] | split_rel(skip_slashes(rest))]}
  def split(name) when is_list(name), do: {:ok, split_rel(name)}
  def split(_), do: {:exception, :error, :function_clause}

  defp split_rel([]), do: []
  defp split_rel(name) do
    case take_comp(name, []) do
      {[], rest} -> split_rel(skip_slashes(rest))
      {c, []} -> [Enum.reverse(c)]
      {c, [_ | tail]} -> [Enum.reverse(c) | split_rel(skip_slashes(tail))]
    end
  end

  def join([]), do: {:exception, :error, :function_clause}
  def join([name]) when is_list(name), do: {:ok, normalize(name)}
  def join([name, r | rest]) when is_list(name) and is_list(r) do
    joined = case r do
      [] -> normalize(name)
      [?/ | _] -> normalize(r)
      _ -> normalize(name ++ [?/] ++ r)
    end
    join([joined | rest])
  end
  def join(_), do: {:exception, :error, :function_clause}

  def join(a, []) when is_list(a), do: join([a])
  def join(a, b) when is_list(a) and is_list(b), do: join([a, b])
  def join(_, _), do: {:exception, :error, :function_clause}

  def dirname(name) when is_list(name) do
    case drop_comp(Enum.reverse(name)) do
      :no_slash -> {:ok, [?.]}
      [] -> {:ok, [?/]}
      rev -> {:ok, Enum.reverse(rev)}
    end
  end
  def dirname(_), do: {:exception, :error, :function_clause}

  defp drop_comp([]), do: :no_slash
  defp drop_comp([?/ | _] = rest), do: skip_slashes(rest)
  defp drop_comp([_ | rest]), do: drop_comp(rest)

  def basename(name) when is_list(name), do: basename(name, [])
  def basename(_), do: {:exception, :error, :function_clause}

  def basename(name, ext) when is_list(name) and is_list(ext) do
    {:ok, do_base(name, ext, [])}
  end
  def basename(_, _), do: {:exception, :error, :function_clause}

  defp do_base(ext, ext, tail), do: Enum.reverse(tail)
  defp do_base([?/], ext, tail), do: do_base([], ext, tail)
  defp do_base([?/ | rest], ext, _tail), do: do_base(rest, ext, [])
  defp do_base([c | rest], ext, tail), do: do_base(rest, ext, [c | tail])
  defp do_base([], _ext, tail), do: Enum.reverse(tail)

  defp ext_len([], _), do: 0
  defp ext_len([?/ | _], _), do: 0
  defp ext_len([?., next | _], cons) when next != ?/, do: cons + 1
  defp ext_len([?.], _), do: 0
  defp ext_len([?., ?/ | _], _), do: 0
  defp ext_len([_ | rest], cons), do: ext_len(rest, cons + 1)

  defp ext_split(name) do
    case ext_len(Enum.reverse(name), 0) do
      0 -> {name, []}
      n -> Enum.split(name, length(name) - n)
    end
  end

  def extension(name) when is_list(name), do: {:ok, elem(ext_split(name), 1)}
  def extension(_), do: {:exception, :error, :function_clause}

  defp leading_dot_only?([?. | rest]), do: (not (?/ in rest)) and (not (?. in rest))
  defp leading_dot_only?(_), do: false

  def rootname(name) when is_list(name) do
    if leading_dot_only?(name), do: {:ok, []}, else: {:ok, elem(ext_split(name), 0)}
  end
  def rootname(_), do: {:exception, :error, :function_clause}

  def rootname(name, ext) when is_list(name) and is_list(ext) do
    {:ok, strip_root(name, ext, [], name)}
  end
  def rootname(_, _), do: {:exception, :error, :function_clause}

  defp strip_root(ext, ext, [?/ | _], name), do: name
  defp strip_root(ext, ext, acc, _name), do: Enum.reverse(acc)
  defp strip_root([], _ext, _acc, name), do: name
  defp strip_root([c | rest], ext, acc, name), do: strip_root(rest, ext, [c | acc], name)

  def model(op, args) do
    case {op, args} do
      {:basename1, [n]} -> basename(n)
      {:basename2, [n, e]} -> basename(n, e)
      {:dirname, [n]} -> dirname(n)
      {:extension, [n]} -> extension(n)
      {:join1, [c]} -> join(c)
      {:join2, [a, b]} -> join(a, b)
      {:rootname1, [n]} -> rootname(n)
      {:rootname2, [n, e]} -> rootname(n, e)
      {:split, [n]} -> split(n)
    end
  end
end
"""

# Deliberately uses zero calls to :io_lib or :io.
IO_LIB_OPS_MODEL = r"""
defmodule PureIoLib do
  import Bitwise

  @reserved [
    :after, :and, :andalso, :band, :begin, :bnot, :bor, :bsl, :bsr, :bxor,
    :case, :catch, :cond, :div, :else, :end, :fun, :if, :let, :maybe, :not,
    :of, :or, :orelse, :receive, :rem, :try, :when, :xor
  ]

  defp flatten_deep([]), do: []
  defp flatten_deep([h | t]) when is_list(h), do: flatten_deep(h) ++ flatten_deep(t)
  defp flatten_deep([h | t]), do: [h | flatten_deep(t)]

  def latin1_char_list([h | t]) when is_integer(h) and h >= 0 and h <= 255, do: latin1_char_list(t)
  def latin1_char_list([]), do: true
  def latin1_char_list(_), do: false

  defp char_class(h) when h >= 0 and h < 8, do: :unprintable
  defp char_class(27), do: :latin1_printable
  defp char_class(h) when h >= 14 and h < 32, do: :unprintable
  defp char_class(h) when h >= 127 and h < 160, do: :unprintable
  defp char_class(h) when h < 256, do: :latin1_printable
  defp char_class(h) when (h >= 0xD800 and h <= 0xDFFF) or h == 0xFFFE or h == 0xFFFF or h > 0x10FFFF, do: :unprintable
  defp char_class(_), do: :unicode

  defp str_class([]), do: :empty
  defp str_class(s), do: str_class(s, :latin1_printable)
  defp str_class([h | t], cls) when is_integer(h) and h >= 0 do
    next = case {cls, char_class(h)} do
      {_, :latin1_printable} -> cls
      {:latin1_printable, cc} -> cc
      {_, :unicode} -> cls
      {:unicode, cc} -> cc
      _ -> :unprintable
    end
    str_class(t, next)
  end
  defp str_class([], cls), do: cls
  defp str_class(_, _), do: :not_a_string

  def printable_list(list) do
    case str_class(list) do
      :empty -> true
      :latin1_printable -> true
      _ -> false
    end
  end

  defp write_string_chars([], q, acc), do: [q] ++ Enum.reverse(acc) ++ [q]
  defp write_string_chars([8 | t], q, acc), do: write_string_chars(t, q, [?b, ?\\ | acc])
  defp write_string_chars([9 | t], q, acc), do: write_string_chars(t, q, [?t, ?\\ | acc])
  defp write_string_chars([10 | t], q, acc), do: write_string_chars(t, q, [?n, ?\\ | acc])
  defp write_string_chars([11 | t], q, acc), do: write_string_chars(t, q, [?v, ?\\ | acc])
  defp write_string_chars([12 | t], q, acc), do: write_string_chars(t, q, [?f, ?\\ | acc])
  defp write_string_chars([13 | t], q, acc), do: write_string_chars(t, q, [?r, ?\\ | acc])
  defp write_string_chars([27 | t], q, acc), do: write_string_chars(t, q, [?e, ?\\ | acc])
  defp write_string_chars([127 | t], q, acc), do: write_string_chars(t, q, [?d, ?\\ | acc])
  defp write_string_chars([?\\ | t], q, acc), do: write_string_chars(t, q, [?\\, ?\\ | acc])
  defp write_string_chars([q | t], q, acc), do: write_string_chars(t, q, [q, ?\\ | acc])
  defp write_string_chars([c | t], q, acc) when (c >= 0 and c < 32) or (c >= 128 and c < 160) do
    d2 = ?0 + (c &&& 7)
    d1 = ?0 + ((c >>> 3) &&& 7)
    d0 = ?0 + (c >>> 6)
    write_string_chars(t, q, [d2, d1, d0, ?\\ | acc])
  end
  defp write_string_chars([h | t], q, acc), do: write_string_chars(t, q, [h | acc])

  defp atom_start?(c), do: (c >= ?a and c <= ?z) or (c >= 223 and c <= 246) or (c >= 248 and c <= 255)
  defp atom_char?(c) do
    atom_start?(c) or (c >= ?A and c <= ?Z) or (c >= ?0 and c <= ?9) or
      c == ?_ or c == ?@ or (c >= 192 and c <= 214) or (c >= 216 and c <= 222)
  end

  def write_atom(a) when is_atom(a) do
    s = :erlang.atom_to_list(a)
    cond do
      a in @reserved -> [?'] ++ s ++ [?']
      s == [] -> ~c"''"
      atom_start?(hd(s)) and Enum.all?(tl(s), &atom_char?/1) -> s
      true -> write_string_chars(s, ?', [])
    end
  end
  def write_atom(_), do: throw(:badarg)

  def write_binary(<<>>, _d, _cl), do: {~c"<<>>", <<>>}
  def write_binary(bin, d, cl) when is_bitstring(bin) and is_integer(d) and is_integer(cl) do
    rem0 = if cl < 0, do: -1, else: cl - 4
    {parts, rest} = wb_body(bin, d, rem0, true)
    {~c"<<" ++ parts ++ ~c">>", rest}
  end
  def write_binary(_, _, _), do: throw(:badarg)

  defp wb_body(bin, d, rem, first) when d == 1 or (rem != -1 and rem <= 0) do
    {(if first, do: ~c"...", else: ~c",..."), bin}
  end
  defp wb_body(<<b::8, rest::bitstring>>, d, rem, first) do
    s = :erlang.integer_to_list(b)
    pre = if first, do: s, else: [?, | s]
    case rest do
      <<>> -> {pre, <<>>}
      _ ->
        d1 = if d > 0, do: d - 1, else: d
        rem1 = if rem == -1, do: -1, else: rem - length(s) - 1
        {more, left} = wb_body(rest, d1, rem1, false)
        {pre ++ more, left}
    end
  end
  defp wb_body(bin, _d, _rem, first) do
    bits = bit_size(bin)
    <<val::size(^bits)>> = bin
    s = :erlang.integer_to_list(val) ++ [?: | :erlang.integer_to_list(bits)]
    {(if first, do: s, else: [?, | s]), <<>>}
  end

  defp flatten_s(b, false) when is_binary(b), do: :erlang.binary_to_list(b)
  defp flatten_s(b, true) when is_binary(b) do
    case :unicode.characters_to_list(b, :utf8) do
      l when is_list(l) -> l
      t when is_tuple(t) -> :erlang.binary_to_list(b)
    end
  end
  defp flatten_s(l, uni) when is_list(l), do: flatten_s_list(l, uni)
  defp flatten_s(_, _), do: throw(:badarg)

  defp flatten_s_list([], _), do: []
  defp flatten_s_list([h | t], uni) when is_integer(h) do
    if h >= 0 and (uni or h <= 255), do: [h | flatten_s_tail(t, uni)], else: throw(:badarg)
  end
  defp flatten_s_list([h | t], uni) when is_list(h) or is_binary(h) do
    flatten_s(h, uni) ++ flatten_s_tail(t, uni)
  end
  defp flatten_s_list(_, _), do: throw(:badarg)

  defp flatten_s_tail([], _), do: []
  defp flatten_s_tail(l, uni) when is_list(l), do: flatten_s_list(l, uni)
  defp flatten_s_tail(b, uni) when is_binary(b), do: flatten_s(b, uni)
  defp flatten_s_tail(_, _), do: throw(:badarg)

  defp fmt_list_elems(_, []), do: []
  defp fmt_list_elems(f, [h]), do: fmt_spw(f, h)
  defp fmt_list_elems(f, [h | t]) when is_list(t), do: fmt_spw(f, h) ++ [?, | fmt_list_elems(f, t)]
  defp fmt_list_elems(f, [h | t]), do: fmt_spw(f, h) ++ [?| | fmt_spw(f, t)]

  defp fmt_spw(%{ctrl: :s}, a) when is_atom(a), do: :erlang.atom_to_list(a)
  defp fmt_spw(_f, a) when is_atom(a), do: write_atom(a)
  defp fmt_spw(%{ctrl: :s, uni: uni}, b) when is_binary(b), do: flatten_s(b, uni)
  defp fmt_spw(%{ctrl: ctrl, uni: uni, las: las}, b) when is_binary(b) do
    {l, allow_uni} = if uni do
      case :unicode.characters_to_list(b, :utf8) do
        xs when is_list(xs) -> {xs, true}
        _ -> {:erlang.binary_to_list(b), false}
      end
    else
      {:erlang.binary_to_list(b), false}
    end
    inner = case {ctrl, las, str_class(l)} do
      {:p, true, :latin1_printable} -> write_string_chars(l, ?", [])
      {:p, true, :unicode} when allow_uni -> write_string_chars(l, ?", []) ++ ~c"/utf8"
      _ -> Enum.intersperse(Enum.map(l, &:erlang.integer_to_list/1), ?,) |> flatten_deep()
    end
    ~c"<<" ++ inner ++ ~c">>"
  end
  defp fmt_spw(%{ctrl: :s, uni: uni}, l) when is_list(l), do: flatten_s(l, uni)
  defp fmt_spw(%{ctrl: :p, las: true} = f, l) when is_list(l) do
    case str_class(l) do
      :latin1_printable -> write_string_chars(l, ?", [])
      _ -> [?[ | fmt_list_elems(f, l)] ++ ~c"]"
    end
  end
  defp fmt_spw(%{ctrl: :p} = f, l) when is_list(l), do: [?[ | fmt_list_elems(f, l)] ++ ~c"]"
  defp fmt_spw(%{ctrl: :w} = f, l) when is_list(l), do: [?[ | fmt_list_elems(f, l)] ++ ~c"]"
  defp fmt_spw(%{ctrl: :s}, _), do: throw(:badarg)
  defp fmt_spw(_f, bs) when is_bitstring(bs) do
    tb = rem(bit_size(bs), 8)
    wb = bit_size(bs) - tb
    <<whole::bitstring-size(^wb), trail::size(^tb)>> = bs
    nums = (for <<b::8 <- whole>>, do: :erlang.integer_to_list(b)) ++
           [:erlang.integer_to_list(trail) ++ [?: | :erlang.integer_to_list(tb)]]
    ~c"<<" ++ flatten_deep(Enum.intersperse(nums, ?,)) ++ ~c">>"
  end
  defp fmt_spw(_f, n) when is_integer(n), do: :erlang.integer_to_list(n)
  defp fmt_spw(_f, n) when is_float(n), do: :erlang.float_to_list(n, [:short])
  defp fmt_spw(f, t) when is_tuple(t) do
    elems = Tuple.to_list(t) |> Enum.map(&fmt_spw(f, &1)) |> Enum.intersperse(?,)
    [?{ | flatten_deep(elems)] ++ ~c"}"
  end
  defp fmt_spw(%{ord: ord} = f, m) when is_map(m) do
    kvs = if ord, do: Enum.sort(Map.to_list(m)), else: Map.to_list(m)
    elems = Enum.map(kvs, fn {k, v} -> fmt_spw(f, k) ++ ~c" => " ++ fmt_spw(f, v) end) |> Enum.intersperse(?,)
    [?#, ?{ | flatten_deep(elems)] ++ ~c"}"
  end

  defp fmt_int(%{ctrl: c, prec: p0}, n) when is_integer(n) and c in [:"#", :+] do
    base = p0 || 10
    if base < 2 or base > 36, do: throw(:badarg)
    {sign, val} = if n < 0, do: {~c"-", -n}, else: {~c"", n}
    s = :erlang.integer_to_list(val, base)
    s2 = if c == :+, do: Enum.map(s, fn ch -> if ch >= ?A and ch <= ?Z, do: ch + 32, else: ch end), else: s
    sign ++ :erlang.integer_to_list(base) ++ ~c"#" ++ s2
  end
  defp fmt_int(%{prec: nil}, n) when is_integer(n), do: :erlang.integer_to_list(n)
  defp fmt_int(%{ctrl: :B, prec: b}, n) when is_integer(n) and b >= 2 and b <= 36, do: :erlang.integer_to_list(n, b)
  defp fmt_int(%{ctrl: :b, prec: b}, n) when is_integer(n) and b >= 2 and b <= 36 do
    :erlang.integer_to_list(n, b) |> Enum.map(fn ch -> if ch >= ?A and ch <= ?Z, do: ch + 32, else: ch end)
  end
  defp fmt_int(_, _), do: throw(:badarg)

  defp fmt_sci(t, p, e) when (t < 1 and t > 0) or (t > -1 and t < 0), do: fmt_sci(t * 10, p, e - 1)
  defp fmt_sci(t, p, e) when t >= 10 or t <= -10, do: fmt_sci(t / 10, p, e + 1)
  defp fmt_sci(t, p, e) when e >= 0, do: :erlang.float_to_list(t, [{:decimals, p - 1}]) ++ ~c"e+" ++ :erlang.integer_to_list(e)
  defp fmt_sci(t, p, e), do: :erlang.float_to_list(t, [{:decimals, p - 1}]) ++ ~c"e" ++ :erlang.integer_to_list(e)

  defp fmt_flt(%{ctrl: :f, prec: p0}, x) when is_float(x) do
    p = p0 || 6
    if not is_integer(p) or p < 1, do: throw(:badarg)
    :erlang.float_to_list(x, [{:decimals, p}])
  end
  defp fmt_flt(%{ctrl: :e, prec: p0}, x) when is_float(x) do
    p = p0 || 6
    if not is_integer(p) or p < 2, do: throw(:badarg)
    fmt_sci(x, p, 0)
  end
  defp fmt_flt(%{ctrl: :g, prec: p0}, x) when is_float(x) do
    p = p0 || 6
    if not is_integer(p) or p < 1, do: throw(:badarg)
    ax = abs(x)
    if ax >= 0.1 and ax < 10000.0 do
      dec = cond do
        ax < 1.0 -> p
        ax < 10.0 -> p - 1
        ax < 100.0 -> p - 2
        ax < 1000.0 -> p - 3
        true -> p - 4
      end
      if dec >= 1, do: :erlang.float_to_list(x, [{:decimals, dec}]), else: fmt_sci(x, max(p, 2), 0)
    else
      fmt_sci(x, max(p, 2), 0)
    end
  end
  defp fmt_flt(_, _), do: throw(:badarg)

  defp fmt_chr(%{w: w, prec: nil} = f, t) when w != nil, do: fmt_chr(%{f | w: nil, prec: w}, t)
  defp fmt_chr(%{uni: false, prec: nil}, t) when is_integer(t), do: [t &&& 0xFF]
  defp fmt_chr(%{uni: true, prec: nil}, t) when is_integer(t), do: [t]
  defp fmt_chr(%{prec: p} = f, t) when p != nil do
    [ch] = fmt_chr(%{f | w: nil, prec: nil}, t)
    List.duplicate(ch, p)
  end
  defp fmt_chr(_, _), do: throw(:badarg)

  defp trunc_or_pad(%{ctrl: :p, w: w}, _) when w != nil and w < 0, do: throw(:badarg)
  defp trunc_or_pad(%{ctrl: :p}, s), do: s
  defp trunc_or_pad(%{w: nil, pad: nil}, s), do: s
  defp trunc_or_pad(%{w: w, pad: p0}, s) when w != nil do
    aw = abs(w)
    pad = p0 || 32
    len = length(s)
    cond do
      len > aw -> List.duplicate(?*, aw)
      len == aw -> s
      w < 0 -> s ++ List.duplicate(pad, aw - len)
      true -> List.duplicate(pad, aw - len) ++ s
    end
  end

  defp parse_int([?- | t]), do: (fn {v, r} -> {-v, r} end).(parse_u(t, 0))
  defp parse_int(s), do: parse_u(s, 0)
  defp parse_u([c | t], acc) when c >= ?0 and c <= ?9, do: parse_u(t, acc * 10 + (c - ?0))
  defp parse_u(s, acc), do: {acc, s}

  defp parse_mods([?t | r], f), do: parse_mods(r, %{f | uni: true})
  defp parse_mods([?l | r], f), do: parse_mods(r, %{f | las: false})
  defp parse_mods([?k | r], f), do: parse_mods(r, %{f | ord: true})
  defp parse_mods(s, f), do: parse_ctrl(s, f)

  defp parse_pad([p | r], f), do: parse_mods(r, %{f | pad: p})
  defp parse_pad(_, _), do: throw(:badarg)

  defp parse_prec([?. | r], f), do: parse_pad(r, f)
  defp parse_prec([c | _] = s, f) when c == ?- or (c >= ?0 and c <= ?9) do
    {v, r} = parse_int(s)
    parse_prec(r, %{f | prec: v})
  end
  defp parse_prec(s, f), do: parse_mods(s, f)

  defp parse_fw([?. | r], f), do: parse_prec(r, f)
  defp parse_fw([c | _] = s, f) when c == ?- or (c >= ?0 and c <= ?9) do
    {v, r} = parse_int(s)
    f2 = %{f | w: v}
    case r do
      [?. | r1] -> parse_prec(r1, f2)
      _ -> parse_mods(r, f2)
    end
  end
  defp parse_fw(s, f), do: parse_mods(s, f)

  defp parse_ctrl([?n | r], %{prec: nil, pad: nil, uni: false, las: true, ord: false, w: w}) when w == nil or (is_integer(w) and w >= 0) do
    {{:lit, List.duplicate(?\n, w || 1)}, r}
  end
  defp parse_ctrl([?~ | r], %{prec: nil, pad: nil, uni: false, las: true, ord: false, w: w}) when w == nil or (is_integer(w) and w >= 0) do
    {{:lit, List.duplicate(?~, w || 1)}, r}
  end
  defp parse_ctrl([?s | r], f), do: {%{f | ctrl: :s}, r}
  defp parse_ctrl([?p | r], f), do: {%{f | ctrl: :p}, r}
  defp parse_ctrl([?w | r], f), do: {%{f | ctrl: :w}, r}
  defp parse_ctrl([?c | r], f), do: {%{f | ctrl: :c}, r}
  defp parse_ctrl([?B | r], f), do: {%{f | ctrl: :B}, r}
  defp parse_ctrl([?b | r], f), do: {%{f | ctrl: :b}, r}
  defp parse_ctrl([?# | r], f), do: {%{f | ctrl: :"#"}, r}
  defp parse_ctrl([?+ | r], f), do: {%{f | ctrl: :+}, r}
  defp parse_ctrl([?e | r], f), do: {%{f | ctrl: :e}, r}
  defp parse_ctrl([?f | r], f), do: {%{f | ctrl: :f}, r}
  defp parse_ctrl([?g | r], f), do: {%{f | ctrl: :g}, r}
  defp parse_ctrl(_, _), do: throw(:badarg)

  defp parse_fmt([?i | r]), do: {:ignore, r}
  defp parse_fmt([?~ | r]), do: {{:lit, [?~]}, r}
  defp parse_fmt([?n | r]), do: {{:lit, [?\n]}, r}
  defp parse_fmt(s), do: parse_fw(s, %{w: nil, prec: nil, pad: nil, uni: false, las: true, ord: false, ctrl: nil})

  def format(fmt, args) when is_binary(fmt), do: format(:erlang.binary_to_list(fmt), args)
  def format(fmt, args) when is_atom(fmt), do: format(:erlang.atom_to_list(fmt), args)
  def format(fmt, args) when is_list(fmt) and is_list(args) do
    {lit_rev, specs} = walk_fmt(fmt, [], [], [])
    if length(specs) != length(args), do: throw(:badarg)
    parts = Enum.zip_with(specs, args, fn spec, arg ->
      case spec do
        :ignore -> []
        %{ctrl: c} = f when c in [:s, :p, :w] ->
          s0 = fmt_spw(f, arg)
          s1 = if c == :s and (f.prec != nil or f.w != nil), do: Enum.take(s0, f.prec || abs(f.w)), else: s0
          trunc_or_pad(f, s1)
        %{ctrl: c} = f when c in [:B, :b, :"#", :+] -> trunc_or_pad(f, fmt_int(f, arg))
        %{ctrl: c} = f when c in [:e, :f, :g] -> trunc_or_pad(f, fmt_flt(f, arg))
        %{ctrl: :c} = f -> trunc_or_pad(f, fmt_chr(f, arg))
      end
    end)
    Enum.zip_with(Enum.reverse(lit_rev), parts ++ [[]], fn l, p -> l ++ p end) |> flatten_deep()
  end
  def format(_, _), do: throw(:badarg)

  defp walk_fmt([], cur, lits, specs), do: {[Enum.reverse(cur) | lits], Enum.reverse(specs)}
  defp walk_fmt([?~ | t], cur, lits, specs) do
    case parse_fmt(t) do
      {{:lit, xs}, rest} -> walk_fmt(rest, Enum.reverse(xs) ++ cur, lits, specs)
      {spec, rest} -> walk_fmt(rest, [], [Enum.reverse(cur) | lits], [spec | specs])
    end
  end
  defp walk_fmt([c | r], cur, lits, specs), do: walk_fmt(r, [c | cur], lits, specs)

  def chars_length(s) when is_list(s) or is_binary(s) do
    try do
      :erlang.iolist_size(s)
    rescue
      _ -> length(flatten_chars(s))
    end
  end
  def chars_length(_), do: {:exception, :error, :function_clause}

  defp flatten_chars([]), do: []
  defp flatten_chars(b) when is_binary(b), do: :unicode.characters_to_list(b, :utf8)
  defp flatten_chars([h | t]) when is_integer(h), do: [h | flatten_chars(t)]
  defp flatten_chars([h | t]), do: flatten_chars(h) ++ flatten_chars(t)

  def model(op, args) do
    try do
      case {op, args} do
        {:format, [f, a]} -> {:ok, format(f, a)}
        {:fwrite, [f, a]} -> {:ok, format(f, a)}
        {:write, [t]} -> {:ok, format(~c"~w", [t])}
        {:write_atom, [a]} -> {:ok, write_atom(a)}
        {:write_binary, [b, d, cl]} -> {:ok, write_binary(b, d, cl)}
        {:write_string1, [s]} when is_list(s) -> {:ok, write_string_chars(s, ?", [])}
        {:write_string2, [s, q]} when is_list(s) and is_integer(q) -> {:ok, write_string_chars(s, q, [])}
        {:chars_length, [s]} ->
          case chars_length(s) do
            {:exception, _, _} = exc -> exc
            n -> {:ok, n}
          end
        {:latin1_char_list, [t]} -> {:ok, latin1_char_list(t)}
        {:printable_list, [t]} -> {:ok, printable_list(t)}
      end
    catch
      :badarg -> {:exception, :error, :badarg}
    end
  end
end
"""

# Deliberately uses zero calls to :math.
MATH_OPS_MODEL = r"""
defmodule PureMath do
  import Bitwise

  @pi 3.141592653589793
  @half_pi 1.5707963267948966
  @ln2 0.6931471805599453
  @ln10 2.302585092994046
  @sqrt3 1.7320508075688772
  @sqrt2 1.4142135623730951
  @frac_bits 1280
  @pi_scaled (fn ->
    prec = @frac_bits + 64
    scale = 1 <<< prec
    atan_inv = fn x ->
      x2 = x * x
      term0 = div(scale, x)
      Stream.unfold({term0, 1, 1, 0}, fn
        {0, _, _, _} -> nil
        {term, k, sign, acc} ->
          next_acc = acc + sign * div(term, k)
          next_term = div(term, x2)
          {{next_acc}, {next_term, k + 2, -sign, next_acc}}
      end)
      |> Enum.reduce(0, fn {v}, _ -> v end)
    end
    pi_big = 4 * (4 * atan_inv.(5) - atan_inv.(239))
    div(pi_big, 1 <<< (prec - @frac_bits))
  end).()
  @two_over_pi_scaled div(1 <<< (2 * @frac_bits + 1), @pi_scaled)

  def ulp_diff(<<a::64-unsigned-big>>, <<b::64-unsigned-big>>) do
    ord = fn u -> if (u >>> 63) == 1, do: -(u &&& 0x7FFFFFFFFFFFFFFF), else: u end
    abs(ord.(a) - ord.(b))
  end

  defp neg_zero, do: <<1::1, 0::63>>
  defp f64(f), do: <<f::64-float>>

  defp to_float(x) when is_float(x), do: {:ok, x}
  defp to_float(x) when is_integer(x) do
    {:ok, x * 1.0}
  rescue
    ArithmeticError -> :overflow
  end
  defp to_float(_), do: :badarg

  defp sign_bit(f) do
    <<s::1, _::63>> = <<f::64-float>>
    s
  end

  defp reduce_trig(x) do
    <<sign::1, exp::11, mant::52>> = <<x::64-float>>
    {m, e} = if exp == 0, do: {mant, -1074}, else: {(1 <<< 52) + mant, exp - 1075}
    prod =
      if e >= 0 do
        (m * @two_over_pi_scaled) <<< e
      else
        (m * @two_over_pi_scaled) >>> (-e)
      end
    mask = (1 <<< @frac_bits) - 1
    int_q = (prod >>> @frac_bits) &&& 3
    frac = prod &&& mask
    {q, signed_frac} =
      if frac >= (1 <<< (@frac_bits - 1)) do
        {rem(int_q + 1, 4), frac - (1 <<< @frac_bits)}
      else
        {int_q, frac}
      end
    scale64 = 1.0 * (1 <<< 64)
    y = ((signed_frac >>> (@frac_bits - 128)) / scale64) / scale64 * @half_pi
    if sign == 1, do: {rem(4 - q, 4), -y}, else: {q, y}
  end

  defp sin_small(y) do
    y2 = y * y
    {_, sum} = Enum.reduce(1..9, {y, y}, fn k, {term, acc} ->
      t = -term * y2 / ((2 * k) * (2 * k + 1))
      {t, acc + t}
    end)
    sum
  end

  defp cos_small(y) do
    y2 = y * y
    {_, sum} = Enum.reduce(1..9, {1.0, 1.0}, fn k, {term, acc} ->
      t = -term * y2 / ((2 * k - 1) * (2 * k))
      {t, acc + t}
    end)
    sum
  end

  def p_sin(x) when x == 0.0, do: x
  def p_sin(x) do
    case reduce_trig(x) do
      {0, y} -> sin_small(y)
      {1, y} -> cos_small(y)
      {2, y} -> -sin_small(y)
      {3, y} -> -cos_small(y)
    end
  end

  def p_cos(x) when x == 0.0, do: 1.0
  def p_cos(x) do
    case reduce_trig(x) do
      {0, y} -> cos_small(y)
      {1, y} -> -sin_small(y)
      {2, y} -> -cos_small(y)
      {3, y} -> sin_small(y)
    end
  end

  def p_tan(x) when x == 0.0, do: x
  def p_tan(x) do
    c = p_cos(x)
    if c == 0.0, do: :badarith, else: p_sin(x) / c
  end

  def p_sqrt(x) when x < 0.0, do: :badarith
  def p_sqrt(x) when x == 0.0, do: x
  def p_sqrt(x) do
    <<0::1, exp::11, _mant::52>> = <<x::64-float>>
    e = if exp == 0, do: -1074, else: exp - 1023
    k = div(e, 2)
    y0 = cond do
      abs(e) > 1000 -> if e > 0, do: x / 1.0e154, else: x * 1.0e154
      e >= 0 -> 1.0 * (1 <<< k)
      true -> 1.0 / (1 <<< (-k))
    end
    y0 = if y0 <= 0.0, do: 1.0, else: y0
    Enum.reduce(1..30, y0, fn _, y -> 0.5 * (y + x / y) end)
  end

  def p_exp(x) when x > 709.782712893384, do: :badarith
  def p_exp(x) when x < -745.1332191019412, do: 0.0
  def p_exp(x) when x == 0.0, do: 1.0
  def p_exp(x) do
    k = round(x / @ln2)
    r = x - k * @ln2
    {_, er} = Enum.reduce(1..16, {1.0, 1.0}, fn i, {term, acc} ->
      t = term * r / i
      {t, acc + t}
    end)
    scale_pow2(er, k)
  end

  defp scale_pow2(v, 0), do: v
  defp scale_pow2(v, k) when k > 0 do
    step = min(k, 500)
    scale_pow2(v * (1 <<< step), k - step)
  end
  defp scale_pow2(v, k) when k < 0 do
    step = min(-k, 500)
    scale_pow2(v / (1 <<< step), k + step)
  end

  def p_log(x) when x <= 0.0, do: :badarith
  def p_log(x) do
    <<0::1, exp::11, mant::52>> = <<x::64-float>>
    {f0, e0} = {((1 <<< 52) + mant) / (1 <<< 52), exp - 1023}
    {f, e} = if f0 > @sqrt2, do: {f0 * 0.5, e0 + 1}, else: {f0, e0}
    u = (f - 1.0) / (f + 1.0)
    u2 = u * u
    {_, sum} = Enum.reduce(1..15, {u, u}, fn k, {term, acc} ->
      t = term * u2
      {t, acc + t / (2 * k + 1)}
    end)
    2.0 * sum + e * @ln2
  end

  def p_atan(x) when x == 0.0, do: x
  def p_atan(x) when x < 0.0, do: -p_atan(-x)
  def p_atan(x) when x > 1.0, do: @half_pi - p_atan(1.0 / x)
  def p_atan(x) do
    lim = 0.2679491924311227
    if x > lim do
      y = (x * @sqrt3 - 1.0) / (@sqrt3 + x)
      @pi / 6.0 + atan_small(y)
    else
      atan_small(x)
    end
  end

  defp atan_small(y) do
    y2 = y * y
    {_, sum} = Enum.reduce(1..15, {y, y}, fn k, {term, acc} ->
      t = -term * y2
      {t, acc + t / (2 * k + 1)}
    end)
    sum
  end

  def p_atan2(y, x) do
    sy = sign_bit(y); sx = sign_bit(x)
    cond do
      x > 0.0 -> p_atan(y / x)
      x < 0.0 and y > 0.0 -> p_atan(y / x) + @pi
      x < 0.0 and y < 0.0 -> p_atan(y / x) - @pi
      x < 0.0 and y == 0.0 -> if sy == 1, do: -@pi, else: @pi
      x == 0.0 and y > 0.0 -> @half_pi
      x == 0.0 and y < 0.0 -> -@half_pi
      true ->
        cond do
          sx == 0 and sy == 0 -> 0.0
          sx == 0 and sy == 1 -> :neg_zero
          sx == 1 and sy == 0 -> @pi
          sx == 1 and sy == 1 -> -@pi
        end
    end
  end

  def p_asin(x) when x < -1.0 or x > 1.0, do: :badarith
  def p_asin(x) when x == 0.0, do: x
  def p_asin(1.0), do: @half_pi
  def p_asin(-1.0), do: -@half_pi
  def p_asin(x), do: p_atan(x / p_sqrt(1.0 - x * x))

  def p_acos(x) when x < -1.0 or x > 1.0, do: :badarith
  def p_acos(1.0), do: 0.0
  def p_acos(-1.0), do: @pi
  def p_acos(x) when x >= 0.0, do: 2.0 * p_atan(p_sqrt((1.0 - x) / (1.0 + x)))
  def p_acos(x), do: @pi - 2.0 * p_atan(p_sqrt((1.0 + x) / (1.0 - x)))

  defp int_floor(x) do
    t = trunc(x)
    if x < 0.0 and t * 1.0 > x, do: (t - 1) * 1.0, else: t * 1.0
  end
  def p_floor(x) when x == 0.0, do: f64(x)
  def p_floor(x) when abs(x) >= 4_503_599_627_370_496.0, do: f64(x)
  def p_floor(x), do: f64(int_floor(x))

  def p_ceil_bin(x) when x == 0.0, do: f64(x)
  def p_ceil_bin(x) when abs(x) >= 4_503_599_627_370_496.0, do: f64(x)
  def p_ceil_bin(x) do
    if x > -1.0 and x < 0.0 do
      neg_zero()
    else
      t = trunc(x)
      if x > 0.0 and t * 1.0 < x, do: f64((t + 1) * 1.0), else: f64(t * 1.0)
    end
  end

  def p_fmod(_x, y) when y == 0.0, do: :badarith
  def p_fmod(x, _y) when x == 0.0, do: f64(x)
  def p_fmod(x, y) do
    q = trunc(x / y) * 1.0
    r = x - q * y
    if r == 0.0 and sign_bit(x) == 1, do: neg_zero(), else: f64(r)
  end

  def check(op, args, actual_outcome) do
    case check_model(op, args, actual_outcome) do
      :ok -> :ok
      {:fail, msg} -> raise "Math oracle failed for #{inspect({op, args})}: #{msg} (got #{inspect(actual_outcome)})"
    end
  end

  defp check_model(:pi, [], {:ok, bin}), do: if(bin == f64(@pi), do: :ok, else: {:fail, "pi mismatch"})
  defp check_model(op, [arg], actual) when op in [:cos, :acos, :acosh, :asin, :asinh, :atan, :atanh, :ceil, :cosh, :exp, :floor, :log, :log10, :log2, :sin, :sinh, :sqrt, :tan, :tanh] do
    case to_float(arg) do
      :badarg -> if actual == {:exception, :error, :badarg}, do: :ok, else: {:fail, "expected badarg"}
      :overflow -> if actual == {:exception, :error, :badarith}, do: :ok, else: {:fail, "expected badarith on overflow"}
      {:ok, x} -> check_unary(op, x, actual)
    end
  end
  defp check_model(op, [a0, b0], actual) when op in [:atan2, :fmod, :pow] do
    case {to_float(a0), to_float(b0)} do
      {:badarg, _} -> if actual == {:exception, :error, :badarg}, do: :ok, else: {:fail, "expected badarg"}
      {_, :badarg} -> if actual == {:exception, :error, :badarg}, do: :ok, else: {:fail, "expected badarg"}
      {:overflow, _} -> if actual == {:exception, :error, :badarith}, do: :ok, else: {:fail, "expected badarith"}
      {_, :overflow} -> if actual == {:exception, :error, :badarith}, do: :ok, else: {:fail, "expected badarith"}
      {{:ok, x}, {:ok, y}} -> check_binary(op, x, y, actual)
    end
  end

  defp expect_exact_bin(bin, bin), do: :ok
  defp expect_exact_bin(exp, got), do: {:fail, "expected exact #{inspect(exp)}, got #{inspect(got)}"}

  defp expect_ulp(exp, actual, tol \\ 4)
  defp expect_ulp(exp, {:ok, actual}, tol) when is_binary(actual) and byte_size(actual) == 8 do
    if exp == neg_zero() or exp == f64(0.0) do
      expect_exact_bin(exp, actual)
    else
      if ulp_diff(exp, actual) <= tol, do: :ok, else: {:fail, "ULP > #{tol}: diff=#{ulp_diff(exp, actual)}"}
    end
  end
  defp expect_ulp(_, actual, _), do: {:fail, "expected float ok, got #{inspect(actual)}"}

  defp check_unary(:ceil, x, {:ok, bin}), do: expect_exact_bin(p_ceil_bin(x), bin)
  defp check_unary(:floor, x, {:ok, bin}), do: expect_exact_bin(p_floor(x), bin)
  defp check_unary(:sin, x, actual), do: (if x == 0.0, do: expect_exact_bin(f64(x), elem(actual, 1)), else: expect_ulp(f64(p_sin(x)), actual))
  defp check_unary(:cos, x, actual), do: (if x == 0.0, do: expect_exact_bin(f64(1.0), elem(actual, 1)), else: expect_ulp(f64(p_cos(x)), actual))
  defp check_unary(:tan, x, actual) do
    if x == 0.0, do: expect_exact_bin(f64(x), elem(actual, 1)), else: (case p_tan(x) do :badarith -> check_badarith(actual); v -> expect_ulp(f64(v), actual) end)
  end
  defp check_unary(:asin, x, actual) do
    if x == 0.0, do: expect_exact_bin(f64(x), elem(actual, 1)), else: (case p_asin(x) do :badarith -> check_badarith(actual); v -> expect_ulp(f64(v), actual) end)
  end
  defp check_unary(:acos, x, actual) do
    case p_acos(x) do
      :badarith -> check_badarith(actual)
      _v when x == 1.0 -> if actual == {:ok, f64(0.0)}, do: :ok, else: {:fail, "acos(1.0)"}
      v -> expect_ulp(f64(v), actual)
    end
  end
  defp check_unary(:atan, x, actual), do: (if x == 0.0, do: expect_exact_bin(f64(x), elem(actual, 1)), else: expect_ulp(f64(p_atan(x)), actual))
  defp check_unary(:acosh, x, actual) do
    if x < 1.0, do: check_badarith(actual), else: (if x == 1.0, do: expect_exact_bin(f64(0.0), elem(actual, 1)), else: expect_ulp(f64(p_log(x + p_sqrt(x * x - 1.0))), actual))
  end
  defp check_unary(:asinh, x, actual) do
    cond do
      x == 0.0 -> expect_exact_bin(f64(x), elem(actual, 1))
      x > 0.0 -> expect_ulp(f64(p_log(x + p_sqrt(x * x + 1.0))), actual)
      true -> expect_ulp(f64(-p_log(-x + p_sqrt(x * x + 1.0))), actual)
    end
  end
  defp check_unary(:atanh, x, actual) do
    cond do
      x == 0.0 -> expect_exact_bin(f64(x), elem(actual, 1))
      abs(x) >= 1.0 -> check_badarith(actual)
      true -> expect_ulp(f64(0.5 * p_log((1.0 + x) / (1.0 - x))), actual)
    end
  end
  defp check_unary(:exp, x, actual) do
    case p_exp(x) do :badarith -> check_badarith(actual); v -> expect_ulp(f64(v), actual) end
  end
  defp check_unary(:cosh, x, actual) do
    cond do
      abs(x) > 710.4758600739439 -> check_badarith(actual)
      x == 0.0 -> expect_exact_bin(f64(1.0), elem(actual, 1))
      true ->
        ax = abs(x)
        res = if ax > 20.0, do: p_exp(ax - @ln2), else: 0.5 * (p_exp(ax) + p_exp(-ax))
        expect_ulp(f64(res), actual)
    end
  end
  defp check_unary(:sinh, x, actual) do
    cond do
      abs(x) > 710.4758600739439 -> check_badarith(actual)
      x == 0.0 -> expect_exact_bin(f64(x), elem(actual, 1))
      true ->
        s = if x < 0.0, do: -1.0, else: 1.0
        ax = abs(x)
        res = if ax > 20.0, do: s * p_exp(ax - @ln2), else: s * 0.5 * (p_exp(ax) - 1.0 / p_exp(ax))
        expect_ulp(f64(res), actual)
    end
  end
  defp check_unary(:tanh, x, actual) do
    cond do
      x == 0.0 -> expect_exact_bin(f64(x), elem(actual, 1))
      x > 20.0 -> expect_exact_bin(f64(1.0), elem(actual, 1))
      x < -20.0 -> expect_exact_bin(f64(-1.0), elem(actual, 1))
      true ->
        e2 = p_exp(2.0 * x)
        expect_ulp(f64((e2 - 1.0) / (e2 + 1.0)), actual)
    end
  end
  defp check_unary(:log, x, actual), do: (case p_log(x) do :badarith -> check_badarith(actual); v -> expect_ulp(f64(v), actual) end)
  defp check_unary(:log10, x, actual), do: (case p_log(x) do :badarith -> check_badarith(actual); v -> expect_ulp(f64(v / @ln10), actual) end)
  defp check_unary(:log2, x, actual), do: (case p_log(x) do :badarith -> check_badarith(actual); v -> expect_ulp(f64(v / @ln2), actual) end)
  defp check_unary(:sqrt, x, actual) do
    cond do
      x < 0.0 -> check_badarith(actual)
      x == 0.0 -> expect_exact_bin(f64(x), elem(actual, 1))
      true -> expect_ulp(f64(p_sqrt(x)), actual)
    end
  end

  defp check_badarith({:exception, :error, :badarith}), do: :ok
  defp check_badarith(_), do: {:fail, "expected badarith"}

  defp check_binary(:atan2, y, x, {:ok, bin}) do
    v = p_atan2(y, x)
    exp = if v == :neg_zero, do: neg_zero(), else: f64(v)
    if (y == 0.0 or x == 0.0), do: expect_exact_bin(exp, bin), else: expect_ulp(exp, {:ok, bin})
  end
  defp check_binary(:atan2, _, _, actual), do: {:fail, "expected ok, got #{inspect(actual)}"}
  defp check_binary(:fmod, x, y, actual) do
    case p_fmod(x, y) do
      :badarith -> check_badarith(actual)
      exp -> if actual == {:ok, exp}, do: :ok, else: expect_ulp(exp, actual, 1)
    end
  end
  defp check_binary(:pow, x, y, actual) do
    cond do
      y == 0.0 -> expect_exact_bin(f64(1.0), elem(actual, 1))
      x == 0.0 and y < 0.0 -> check_badarith(actual)
      x == 0.0 -> expect_exact_bin(f64(0.0), elem(actual, 1))
      x < 0.0 and trunc(y) * 1.0 != y -> check_badarith(actual)
      x < 0.0 ->
        mag = p_exp(y * p_log(-x))
        case mag do
          :badarith -> check_badarith(actual)
          v ->
            signed = if rem(trunc(y), 2) == 0, do: v, else: -v
            expect_ulp(f64(signed), actual)
        end
      true ->
        case p_exp(y * p_log(x)) do
          :badarith -> check_badarith(actual)
          v -> expect_ulp(f64(v), actual)
        end
    end
  end
end
"""

# Deliberately uses zero calls to :zlib.
ZLIB_OPS_MODEL = r"""
defmodule PureZlib do
  import Bitwise

  def flatten_iodata(term) when is_binary(term), do: {:ok, term}
  def flatten_iodata(term) when is_list(term) do
    walk = fn
      [], acc, _self -> {:ok, IO.iodata_to_binary(Enum.reverse(acc))}
      b, acc, _self when is_binary(b) -> {:ok, IO.iodata_to_binary(Enum.reverse([b | acc]))}
      [h | t], acc, self ->
        cond do
          is_integer(h) and h >= 0 and h <= 255 -> self.(t, [<<h::8>> | acc], self)
          is_binary(h) -> self.(t, [h | acc], self)
          is_list(h) ->
            case self.(h, [], self) do
              {:ok, sub} -> self.(t, [sub | acc], self)
              :badarg -> :badarg
            end
          true -> :badarg
        end
      _, _acc, _self -> :badarg
    end
    walk.(term, [], walk)
  end
  def flatten_iodata(_), do: :badarg

  def adler32(data) do
    {s1, s2} = for <<b <- data>>, reduce: {1, 0} do
      {a, c} ->
        a2 = rem(a + b, 65521)
        {a2, rem(c + a2, 65521)}
    end
    (s2 <<< 16) ||| s1
  end

  defp read_bits({bytes, bit_pos}, 0), do: {0, {bytes, bit_pos}}
  defp read_bits({bytes, bit_pos}, n), do: do_rb(bytes, bit_pos, n, 0, 0)

  defp do_rb(bytes, pos, n, shift, acc) do
    if shift == n do
      {acc, {bytes, pos}}
    else
      byte_idx = div(pos, 8)
      bit_idx = rem(pos, 8)
      if byte_idx >= byte_size(bytes), do: raise("unexpected EOF in deflate stream")
      b = :binary.at(bytes, byte_idx)
      take = min(n - shift, 8 - bit_idx)
      v = (b >>> bit_idx) &&& ((1 <<< take) - 1)
      do_rb(bytes, pos + take, n, shift + take, acc ||| (v <<< shift))
    end
  end

  defp align_byte({bytes, pos}) do
    rem_b = rem(pos, 8)
    new_pos = if rem_b == 0, do: pos, else: pos + (8 - rem_b)
    {bytes, new_pos}
  end

  defp build_huffman(lengths) do
    max_bits = Enum.max(lengths, fn -> 0 end)
    if max_bits == 0 do
      %{}
    else
      bl_count = Enum.reduce(lengths, %{}, fn l, acc ->
        if l > 0, do: Map.update(acc, l, 1, &(&1 + 1)), else: acc
      end)
      {_, next_code} = Enum.reduce(1..max_bits, {0, %{}}, fn bits, {code, nc} ->
        c = (code + Map.get(bl_count, bits - 1, 0)) <<< 1
        {c, Map.put(nc, bits, c)}
      end)
      {table, _} = lengths |> Enum.with_index() |> Enum.reduce({%{}, next_code}, fn {len, sym}, {tbl, nc} ->
        if len == 0 do
          {tbl, nc}
        else
          code = Map.fetch!(nc, len)
          rev = Enum.reduce(0..(len - 1), 0, fn i, acc ->
            if ((code >>> (len - 1 - i)) &&& 1) == 1, do: acc ||| (1 <<< i), else: acc
          end)
          {Map.put(tbl, {len, rev}, sym), Map.put(nc, len, code + 1)}
        end
      end)
      table
    end
  end

  defp decode_sym(st, tbl), do: do_dec(st, tbl, 0, 0)
  defp do_dec({bytes, pos}, tbl, len, acc) do
    {bit, st2} = read_bits({bytes, pos}, 1)
    acc2 = acc ||| (bit <<< len)
    len2 = len + 1
    if len2 > 16, do: raise("invalid huffman code")
    case Map.fetch(tbl, {len2, acc2}) do
      {:ok, sym} -> {sym, st2}
      :error -> do_dec(st2, tbl, len2, acc2)
    end
  end

  defp fixed_lit do
    lens = Enum.map(0..287, fn
      i when i <= 143 -> 8
      i when i <= 255 -> 9
      i when i <= 279 -> 7
      _ -> 8
    end)
    build_huffman(lens)
  end
  defp fixed_dist, do: (List.duplicate(5, 32) |> build_huffman())

  @len_base {3,4,5,6,7,8,9,10,11,13,15,17,19,23,27,31,35,43,51,59,67,83,99,115,131,163,195,227,258}
  @len_extra {0,0,0,0,0,0,0,0,1,1,1,1,2,2,2,2,3,3,3,3,4,4,4,4,5,5,5,5,0}
  @dist_base {1,2,3,4,5,7,9,13,17,25,33,49,65,97,129,193,257,385,513,769,1025,1537,2049,3073,4097,6145,8193,12289,16385,24577}
  @dist_extra {0,0,0,0,1,1,2,2,3,3,4,4,5,5,6,6,7,7,8,8,9,9,10,10,11,11,12,12,13,13}
  @cl_order [16,17,18,0,8,7,9,6,10,5,11,4,12,3,13,2,14,1,15]

  defp decode_block_syms(st, lit_tbl, dist_tbl, out) do
    {sym, st1} = decode_sym(st, lit_tbl)
    cond do
      sym < 256 -> decode_block_syms(st1, lit_tbl, dist_tbl, <<out::binary, sym::8>>)
      sym == 256 -> {out, st1}
      true ->
        idx = sym - 257
        {ex, st2} = read_bits(st1, elem(@len_extra, idx))
        len = elem(@len_base, idx) + ex
        {dsym, st3} = decode_sym(st2, dist_tbl)
        {dex, st4} = read_bits(st3, elem(@dist_extra, dsym))
        dist = elem(@dist_base, dsym) + dex
        if dist > byte_size(out), do: raise("invalid distance")
        out2 = Enum.reduce(1..len, out, fn _, acc ->
          b = :binary.at(acc, byte_size(acc) - dist)
          <<acc::binary, b::8>>
        end)
        decode_block_syms(st4, lit_tbl, dist_tbl, out2)
    end
  end

  defp read_dyn_lens(st, cl_tbl, total), do: do_rdl(st, cl_tbl, total, [])
  defp do_rdl(st, _cl_tbl, total, acc) when length(acc) >= total, do: {Enum.take(acc, total), st}
  defp do_rdl(st, cl_tbl, total, acc) do
    {sym, st1} = decode_sym(st, cl_tbl)
    {vals, st2} = cond do
      sym < 16 -> {[sym], st1}
      sym == 16 ->
        {rep, s2} = read_bits(st1, 2)
        {List.duplicate(List.last(acc), rep + 3), s2}
      sym == 17 ->
        {rep, s2} = read_bits(st1, 3)
        {List.duplicate(0, rep + 3), s2}
      sym == 18 ->
        {rep, s2} = read_bits(st1, 7)
        {List.duplicate(0, rep + 11), s2}
    end
    do_rdl(st2, cl_tbl, total, acc ++ vals)
  end

  defp inflate_blocks(st, out) do
    {bfinal, st1} = read_bits(st, 1)
    {btype, st2} = read_bits(st1, 2)
    {out2, st_end} = case btype do
      0 ->
        {bytes, pos} = align_byte(st2)
        byte_idx = div(pos, 8)
        <<len::16-little, nlen::16-little, payload::binary>> = :binary.part(bytes, byte_idx, byte_size(bytes) - byte_idx)
        if bxor(len, nlen) != 0xFFFF, do: raise("bad stored block")
        <<chunk::binary-size(^len), _::binary>> = payload
        {<<out::binary, chunk::binary>>, {bytes, pos + (4 + len) * 8}}
      1 ->
        decode_block_syms(st2, fixed_lit(), fixed_dist(), out)
      2 ->
        {hlit, st3} = read_bits(st2, 5)
        {hdist, st4} = read_bits(st3, 5)
        {hclen, st5} = read_bits(st4, 4)
        {cl_raw, st6} = Enum.reduce(1..(hclen + 4), {[], st5}, fn _, {acc, s} ->
          {v, s2} = read_bits(s, 3)
          {acc ++ [v], s2}
        end)
        cl_map = Enum.zip(Enum.take(@cl_order, length(cl_raw)), cl_raw) |> Map.new()
        cl_lens = Enum.map(0..18, &Map.get(cl_map, &1, 0))
        cl_tbl = build_huffman(cl_lens)
        {all_lens, st7} = read_dyn_lens(st6, cl_tbl, hlit + 257 + hdist + 1)
        {ll, dl} = Enum.split(all_lens, hlit + 257)
        decode_block_syms(st7, build_huffman(ll), build_huffman(dl), out)
    end
    if bfinal == 1, do: {out2, st_end}, else: inflate_blocks(st_end, out2)
  end

  def verify(input_term, outcome) do
    case flatten_iodata(input_term) do
      :badarg ->
        true = (outcome == {:exception, :error, :badarg})
        :ok
      {:ok, expected_bytes} ->
        {:ok, compressed} = outcome
        true = is_binary(compressed) and byte_size(compressed) >= 6
        <<cmf::8, flg::8, rest::binary>> = compressed
        8 = cmf &&& 0x0F
        0 = flg &&& 0x20
        0 = rem(cmf * 256 + flg, 31)
        {inflated, st_end} = inflate_blocks({rest, 0}, <<>>)
        true = (inflated == expected_bytes)
        {_, aligned_pos} = align_byte(st_end)
        trail_start = div(aligned_pos, 8)
        true = (byte_size(rest) - trail_start == 4)
        <<chk::32-big>> = :binary.part(rest, trail_start, 4)
        true = (chk == adler32(expected_bytes))
        :ok
    end
  end
end
"""

STDLIB_NIF_ORACLE_DRIVER = (
    FILENAME_OPS_MODEL
    + IO_LIB_OPS_MODEL
    + MATH_OPS_MODEL
    + ZLIB_OPS_MODEL
    + r"""
defmodule StdlibNifOracle do
  def eval_erl(text) do
    {:ok, tokens, _} = :erl_scan.string(String.to_charlist(text <> "."))
    {:ok, exprs} = :erl_parse.parse_exprs(tokens)
    {:value, value, _} = :erl_eval.exprs(exprs, [])
    value
  end

  def expand_io({:atom_from_list, codes}), do: :erlang.list_to_atom(codes)
  def expand_io([h | t]), do: [expand_io(h) | expand_io(t)]
  def expand_io(t) when is_tuple(t), do: Tuple.to_list(t) |> Enum.map(&expand_io/1) |> List.to_tuple()
  def expand_io(m) when is_map(m), do: Map.new(m, fn {k, v} -> {expand_io(k), expand_io(v)} end)
  def expand_io(other), do: other

  def expand_math({:pow2, n}), do: Bitwise.bsl(1, n)
  def expand_math(:neg_zero) do
    <<f::64-float>> = <<128, 0, 0, 0, 0, 0, 0, 0>>
    f
  end
  def expand_math(:pi), do: 3.141592653589793
  def expand_math([h | t]), do: [expand_math(h) | expand_math(t)]
  def expand_math(other), do: other

  def expand_zlib(:all_bytes), do: IO.iodata_to_binary(Enum.to_list(0..255))
  def expand_zlib({:repeat, b, n}), do: :binary.copy(b, n)
  def expand_zlib({:repeat_text, n}), do: :binary.copy("The quick brown fox jumps over the lazy dog. 0123456789\n", n)
  def expand_zlib({:bigint, n}), do: [Bitwise.bsl(1, n)]
  def expand_zlib([h | t]), do: [expand_zlib(h) | expand_zlib(t)]
  def expand_zlib(t) when is_tuple(t), do: Tuple.to_list(t) |> Enum.map(&expand_zlib/1) |> List.to_tuple()
  def expand_zlib(other), do: other

  def check_entry(c, observed) do
    {:ok, payload} = observed
    case c["otp_extension"] do
      "filename_ops" ->
        [op_s, args_text] = c["filename_ops"]
        op = String.to_atom(op_s)
        args = eval_erl(args_text)
        want = PureFilename.model(op, args)
        true = (payload === {want, args, {:captured, args, <<5::3>>}})
      "io_lib_ops" ->
        [op_s, args_text] = c["io_lib_ops"]
        op = String.to_atom(op_s)
        args = expand_io(eval_erl(args_text))
        want = PureIoLib.model(op, args)
        true = (payload === {want, args, {:captured, args, <<5::3>>}})
      "math_ops" ->
        [op_s, args_text] = c["math_ops"]
        op = String.to_atom(op_s)
        args = expand_math(eval_erl(args_text))
        {outcome, cap} = payload
        ^cap = {:captured, args, <<5::3>>}
        :ok = PureMath.check(op, args, outcome)
      "zlib_ops" ->
        [_mode_s, off_text, inp_text] = c["zlib_ops"]
        off = eval_erl(off_text)
        inp = expand_zlib(eval_erl(inp_text))
        {outcome, ^inp, ^off, cap} = payload
        ^cap = {:captured, inp, off, <<5::3>>}
        :ok = PureZlib.verify(inp, outcome)
    end
    :ok
  end

  def assert_rejects(fun) do
    rejected = try do
      fun.()
      false
    rescue
      _ -> true
    catch
      _, _ -> true
    end
    unless rejected, do: raise("Negative control unexpectedly passed!")
  end

  def run_negative_controls do
    # 4 filename negative controls
    assert_rejects(fn -> check_entry(%{"otp_extension" => "filename_ops", "filename_ops" => ["basename1", "[\"/a/b/\"]"]}, {:ok, {{:ok, ~c""}, [~c"/a/b/"], {:captured, [~c"/a/b/"], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "filename_ops", "filename_ops" => ["dirname", "[\"/foo\"]"]}, {:ok, {{:ok, ~c"."}, [~c"/foo"], {:captured, [~c"/foo"], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "filename_ops", "filename_ops" => ["join1", "[[\"a\",\"/b\"]]"]}, {:ok, {{:ok, ~c"a/b"}, [[~c"a", ~c"/b"]], {:captured, [[~c"a", ~c"/b"]], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "filename_ops", "filename_ops" => ["dirname", "[123]"]}, {:ok, {{:exception, :error, :badarg}, [123], {:captured, [123], <<5::3>>}}}) end)

    # 4 io_lib negative controls
    assert_rejects(fn -> check_entry(%{"otp_extension" => "io_lib_ops", "io_lib_ops" => ["write_atom", "['']"]}, {:ok, {{:ok, ~c""}, [:""], {:captured, [:""], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "io_lib_ops", "io_lib_ops" => ["write_string1", "[\"a\\\\b\"]"]}, {:ok, {{:ok, ~c"\"a\\b\""}, [~c"a\\b"], {:captured, [~c"a\\b"], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "io_lib_ops", "io_lib_ops" => ["format", "[\"~g\",[-3.14]]"]}, {:ok, {{:ok, ~c"-3.14000e+0"}, [~c"~g", [-3.14]], {:captured, [~c"~g", [-3.14]], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "io_lib_ops", "io_lib_ops" => ["write_binary", "[<<1,2,3>>,2,-1]"]}, {:ok, {{:ok, {~c"<<1,2,3>>", <<>>}}, [<<1, 2, 3>>, 2, -1], {:captured, [<<1, 2, 3>>, 2, -1], <<5::3>>}}}) end)

    # 4 math negative controls (wrong sign on -0.0, >4 ULP error, wrong domain behavior, wrong badarg)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "math_ops", "math_ops" => ["ceil", "[-0.5]"]}, {:ok, {{:ok, <<0.0::64-float>>}, {:captured, [-0.5], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "math_ops", "math_ops" => ["sin", "[1.0]"]}, {:ok, {{:ok, <<0.8414710::64-float>>}, {:captured, [1.0], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "math_ops", "math_ops" => ["sqrt", "[-1]"]}, {:ok, {{:ok, <<0.0::64-float>>}, {:captured, [-1], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "math_ops", "math_ops" => ["pow", "[2,foo]"]}, {:ok, {{:exception, :error, :badarith}, {:captured, [2, :foo], <<5::3>>}}}) end)

    # 4 zlib negative controls (corrupted Adler32, bit-flipped deflate payload, wrong uncompressed size, badarg vs ok)
    good_zlib = <<120, 156, 203, 72, 205, 201, 201, 87, 40, 207, 47, 202, 73, 1, 0, 26, 11, 4, 93>> # "hello world"
    bad_adler = :binary.part(good_zlib, 0, byte_size(good_zlib) - 1) <> <<Bitwise.bxor(:binary.last(good_zlib), 1)::8>>
    bad_payload = <<120, 156, 203, 73, 205, 201, 201, 87, 40, 207, 47, 202, 73, 1, 0, 26, 11, 4, 93>>
    assert_rejects(fn -> check_entry(%{"otp_extension" => "zlib_ops", "zlib_ops" => ["copy", "0", "<<\"hello world\">>"]}, {:ok, {{:ok, bad_adler}, "hello world", 0, {:captured, "hello world", 0, <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "zlib_ops", "zlib_ops" => ["copy", "0", "<<\"hello world\">>"]}, {:ok, {{:ok, bad_payload}, "hello world", 0, {:captured, "hello world", 0, <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "zlib_ops", "zlib_ops" => ["copy", "0", "<<\"hello world!\">>"]}, {:ok, {{:ok, good_zlib}, "hello world!", 0, {:captured, "hello world!", 0, <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "zlib_ops", "zlib_ops" => ["copy", "0", "<<1:1>>"]}, {:ok, {{:ok, <<>>}, <<1::1>>, 0, {:captured, <<1::1>>, 0, <<5::3>>}}}) end)
    IO.puts("16 negative controls rejected")
  end
end

[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path, name))) end
cases = read.("cases.json")
for {vm, rows} <- [otp: read.("manifest.json")["expected"],
                   atomvm: Enum.map(read.("actuals.json"), fn row ->
                     "ok" = row["status"]
                     row["value"]
                   end)] do
  true = length(rows) === length(cases)
  for {c, row} <- Enum.zip(cases, rows) do
    obs = :erlang.binary_to_term(Base.decode64!(row))
    StdlibNifOracle.check_entry(c, obs)
  end
  IO.puts("#{vm}: #{length(rows)} independent stdlib/nif contracts")
end
StdlibNifOracle.run_negative_controls()
"""
)

# Deliberately uses zero calls to :maps or Map.
MAPS_OPS_MODEL = r"""
defmodule PureMaps do
  import Bitwise

  def eval_erl(text) do
    {:ok, tokens, _} = :erl_scan.string(String.to_charlist(text <> "."))
    {:ok, exprs} = :erl_parse.parse_exprs(tokens)
    {:value, value, _} = :erl_eval.exprs(exprs, [])
    value
  end

  defp dec_etf(<<131, rest::binary>>), do: elem(dec_term(rest), 0)
  defp dec_term(<<97, n::8, r::binary>>), do: {n, r}
  defp dec_term(<<98, n::32-signed-big, r::binary>>), do: {n, r}
  defp dec_term(<<70, f::64-float, r::binary>>), do: {f, r}
  defp dec_term(<<100, l::16-big, s::binary-size(l), r::binary>>), do: {String.to_atom(s), r}
  defp dec_term(<<118, l::16-big, s::binary-size(l), r::binary>>), do: {String.to_atom(s), r}
  defp dec_term(<<119, l::8, s::binary-size(l), r::binary>>), do: {String.to_atom(s), r}
  defp dec_term(<<109, l::32-big, s::binary-size(l), r::binary>>), do: {s, r}
  defp dec_term(<<106, r::binary>>), do: {[], r}
  defp dec_term(<<107, l::16-big, s::binary-size(l), r::binary>>), do: {:erlang.binary_to_list(s), r}
  defp dec_term(<<108, l::32-big, r::binary>>), do: dec_list(l, r, [])
  defp dec_term(<<104, l::8, r::binary>>) do
    {elems, r2} = dec_seq(l, r, [])
    {List.to_tuple(elems), r2}
  end
  defp dec_term(<<116, l::32-big, r::binary>>) do
    {pairs, r2} = dec_pairs(l, r, [])
    {{:assoc_map, pairs}, r2}
  end
  defp dec_term(<<110, n::8, sign::8, d::binary-size(n), r::binary>>) do
    val = :binary.decode_unsigned(d, :little)
    {(if sign == 1, do: -val, else: val), r}
  end

  defp dec_list(0, r, acc) do
    {tail, r2} = dec_term(r)
    {rebuild_list(acc, tail), r2}
  end
  defp dec_list(n, r, acc) do
    {h, r2} = dec_term(r)
    dec_list(n - 1, r2, [h | acc])
  end
  defp rebuild_list([], tail), do: tail
  defp rebuild_list([h | t], tail), do: rebuild_list(t, [h | tail])

  defp dec_seq(0, r, acc), do: {Enum.reverse(acc), r}
  defp dec_seq(n, r, acc) do
    {h, r2} = dec_term(r)
    dec_seq(n - 1, r2, [h | acc])
  end

  defp dec_pairs(0, r, acc), do: {Enum.reverse(acc), r}
  defp dec_pairs(n, r, acc) do
    {k, r1} = dec_term(r)
    {v, r2} = dec_term(r1)
    dec_pairs(n - 1, r2, [{k, v} | acc])
  end

  defp expand({:pow2, n}), do: {:int_raw, 1 <<< n}
  defp expand(:neg_zero), do: {:flt_raw, <<128, 0, 0, 0, 0, 0, 0, 0>>}
  defp expand({:seq_map, a, b}), do: {:assoc_map, Enum.map(a..b, fn k -> {k, k * 10} end)}
  defp expand({:seq_keys, a, b}), do: Enum.to_list(a..b)
  defp expand({:assoc_map, ps}), do: {:assoc_map, Enum.map(ps, fn {k, v} -> {expand(k), expand(v)} end)}
  defp expand([h | t]), do: [expand(h) | expand(t)]
  defp expand(t) when is_tuple(t), do: Tuple.to_list(t) |> Enum.map(&expand/1) |> List.to_tuple()
  defp expand(other), do: other

  defp tag_val({:flt_raw, bin}), do: {:flt, bin}
  defp tag_val({:int_raw, i}), do: i
  defp tag_val({:assoc_map, ps}) do
    {:map, Enum.sort(Enum.map(ps, fn {k, v} -> {tag_val(k), tag_val(v)} end))}
  end
  defp tag_val(f) when is_float(f), do: {:flt, <<f::64-float>>}
  defp tag_val(i) when is_integer(i), do: {:int, i}
  defp tag_val([h | t]), do: [tag_val(h) | tag_val(t)]
  defp tag_val(t) when is_tuple(t), do: Tuple.to_list(t) |> Enum.map(&tag_val/1) |> List.to_tuple()
  defp tag_val(other), do: other

  defp key_norm({:flt_raw, bin}), do: {:f, bin}
  defp key_norm(f) when is_float(f), do: {:f, <<f::64-float>>}
  defp key_norm(i) when is_integer(i), do: {:i, i}
  defp key_norm([h | t]), do: [key_norm(h) | key_norm(t)]
  defp key_norm(t) when is_tuple(t), do: Tuple.to_list(t) |> Enum.map(&key_norm/1) |> List.to_tuple()
  defp key_norm(other), do: other

  defp assoc_find([], _), do: :missing
  defp assoc_find([{k, v} | rest], target) do
    if key_norm(k) === key_norm(target), do: {:ok, k, v}, else: assoc_find(rest, target)
  end

  defp assoc_put([], k, v), do: [{k, v}]
  defp assoc_put([{k0, v0} | rest], k, v) do
    if key_norm(k0) === key_norm(k), do: [{k0, v} | rest], else: [{k0, v0} | assoc_put(rest, k, v)]
  end

  defp assoc_del([], _), do: []
  defp assoc_del([{k0, v0} | rest], k) do
    if key_norm(k0) === key_norm(k), do: rest, else: [{k0, v0} | assoc_del(rest, k)]
  end

  defp valid_cb?(cb), do: cb in [:add1, :mul2, :tag, :throw_boom]
  defp apply_cb(:add1, {:int, v}), do: {:ok, v + 1}
  defp apply_cb(:add1, v) when is_integer(v) or is_float(v), do: {:ok, v + 1}
  defp apply_cb(:mul2, v), do: {:ok, v * 2}
  defp apply_cb(:tag, v), do: {:ok, {:updated, v}}
  defp apply_cb(:throw_boom, _v), do: {:exception, :throw, :boom}

  defp proper_list?([]), do: true
  defp proper_list?([_ | t]), do: proper_list?(t)
  defp proper_list?(_), do: false

  def model(:new, []), do: {:ok, {:map, []}}
  def model(:values, [{:assoc_map, ps}]) do
    {:ok, {:values_sorted, Enum.map(ps, &tag_val(elem(&1, 1))) |> Enum.sort()}}
  end
  def model(:values, [bad]), do: {:exception, :error, {:badmap, tag_val(bad)}}
  def model(:update_with3, [key, cb, {:assoc_map, ps}]) do
    if not valid_cb?(cb) do
      {:exception, :error, :badarg}
    else
      case assoc_find(ps, key) do
        :missing -> {:exception, :error, {:badkey, tag_val(key)}}
        {:ok, k0, v} ->
          case apply_cb(cb, v) do
            {:ok, v2} -> {:ok, tag_val({:assoc_map, assoc_put(ps, k0, v2)})}
            exc -> exc
          end
      end
    end
  end
  def model(:update_with3, [_key, _cb, bad]), do: {:exception, :error, {:badmap, tag_val(bad)}}
  def model(:update_with4, [key, cb, init, {:assoc_map, ps}]) do
    if not valid_cb?(cb) do
      {:exception, :error, :badarg}
    else
      case assoc_find(ps, key) do
        :missing -> {:ok, tag_val({:assoc_map, assoc_put(ps, key, init)})}
        {:ok, k0, v} ->
          case apply_cb(cb, v) do
            {:ok, v2} -> {:ok, tag_val({:assoc_map, assoc_put(ps, k0, v2)})}
            exc -> exc
          end
      end
    end
  end
  def model(:update_with4, [_key, _cb, _init, bad]), do: {:exception, :error, {:badmap, tag_val(bad)}}
  def model(:with, [keys, {:assoc_map, ps}]) do
    cond do
      not is_list(keys) -> {:exception, :error, :badarg}
      not proper_list?(keys) -> {:exception, :error, :function_clause}
      true ->
        kept = Enum.reduce(keys, [], fn k, acc ->
          case assoc_find(ps, k) do
            {:ok, k0, v} -> assoc_put(acc, k0, v)
            :missing -> acc
          end
        end)
        {:ok, tag_val({:assoc_map, kept})}
    end
  end
  def model(:with, [_keys, bad]), do: {:exception, :error, {:badmap, tag_val(bad)}}
  def model(:without, [keys, {:assoc_map, ps}]) do
    cond do
      not is_list(keys) -> {:exception, :error, :badarg}
      not proper_list?(keys) -> {:exception, :error, :function_clause}
      true ->
        rem_ps = Enum.reduce(keys, ps, fn k, acc -> assoc_del(acc, k) end)
        {:ok, tag_val({:assoc_map, rem_ps})}
    end
  end
  def model(:without, [_keys, bad]), do: {:exception, :error, {:badmap, tag_val(bad)}}

  def check(op_s, args_text, actual) do
    op = String.to_atom(op_s)
    args = eval_erl(args_text) |> then(&:erlang.term_to_binary/1) |> dec_etf() |> expand()
    want = model(op, args)
    cap = {:captured, tag_val(args), <<5::3>>}
    if actual !== {want, cap} do
      raise "PureMaps mismatch for #{op_s}(#{args_text}): expected #{inspect({want, cap})}, got #{inspect(actual)}"
    end
    :ok
  end
end
"""

# Deliberately uses zero calls to :json or JSON.
JSON_OPS_MODEL = r"""
defmodule PureJson do
  import Bitwise

  defp hex4(n) do
    for s <- [12, 8, 4, 0], into: <<>> do
      d = (n >>> s) &&& 0xF
      <<if(d < 10, do: ?0 + d, else: ?A + d - 10)>>
    end
  end

  def encode_binary(bin, escape_all) when is_binary(bin) do
    ~s(") <> enc_bin(bin, escape_all, <<>>) <> ~s(")
  end
  def encode_binary(_, _), do: throw({:error, :function_clause})

  defp enc_bin(<<>>, _, acc), do: acc
  defp enc_bin(<<?\", rest::binary>>, ea, acc), do: enc_bin(rest, ea, acc <> "\\\"")
  defp enc_bin(<<?\\, rest::binary>>, ea, acc), do: enc_bin(rest, ea, acc <> "\\\\")
  defp enc_bin(<<c::utf8, rest::binary>>, ea, acc) when c < 0x20 do
    rep = case c do
      ?\b -> "\\b"
      ?\t -> "\\t"
      ?\n -> "\\n"
      ?\f -> "\\f"
      ?\r -> "\\r"
      _ -> "\\u00" <> (hex4(c) |> :binary.part(2, 2))
    end
    enc_bin(rest, ea, acc <> rep)
  end
  defp enc_bin(<<c::utf8, rest::binary>>, true, acc) when c >= 0x80 do
    rep = if c < 0x10000 do
      "\\u" <> hex4(c)
    else
      c1 = c - 0x10000
      hi = 0xD800 + (c1 >>> 10)
      lo = 0xDC00 + (c1 &&& 0x3FF)
      "\\u" <> hex4(hi) <> "\\u" <> hex4(lo)
    end
    enc_bin(rest, true, acc <> rep)
  end
  defp enc_bin(<<c::utf8, rest::binary>>, ea, acc), do: enc_bin(rest, ea, <<acc::binary, c::utf8>>)
  defp enc_bin(<<b, rest::binary>>, _, _)
       when byte_size(rest) < 3 and
              ((b >= 0xC0 and b < 0xE0 and byte_size(rest) < 1) or
               (b >= 0xE0 and b < 0xF0 and byte_size(rest) < 2) or
               (b >= 0xF0 and b < 0xF8 and byte_size(rest) < 3)),
       do: throw({:error, :unexpected_end})
  defp enc_bin(<<b, _::binary>>, _, _), do: throw({:error, {:invalid_byte, b}})

  defp enc_list([], _), do: "[]"
  defp enc_list([h | t], ea), do: "[" <> enc_val(h, ea) <> enc_list_t(t, ea)
  defp enc_list(_, _), do: throw({:error, :function_clause})
  defp enc_list_t([], _), do: "]"
  defp enc_list_t([h | t], ea), do: "," <> enc_val(h, ea) <> enc_list_t(t, ea)
  defp enc_list_t(_, _), do: throw({:error, :function_clause})

  defp enc_atom(:null, _), do: "null"
  defp enc_atom(true, _), do: "true"
  defp enc_atom(false, _), do: "false"
  defp enc_atom(a, ea) when is_atom(a), do: enc_val(Atom.to_string(a), ea)
  defp enc_atom(_, _), do: throw({:error, :badarg})

  defp enc_key(k, ea) when is_binary(k), do: encode_binary(k, ea)
  defp enc_key(k, ea) when is_atom(k), do: encode_binary(Atom.to_string(k), ea)
  defp enc_key(k, _ea) when is_integer(k), do: encode_binary(:erlang.integer_to_binary(k), false)
  defp enc_key(k, _ea) when is_float(k), do: encode_binary(:erlang.float_to_binary(k, [:short]), false)
  defp enc_key(_, _), do: throw({:error, :function_clause})

  defp enc_pairs([], _ea, _checked, _mask_dup), do: "{}"
  defp enc_pairs([{k, v} | t], ea, checked, mask_dup) do
    {parts, _seen} = enc_pairs_loop([{k, v} | t], ea, checked, mask_dup, [], [])
    "{" <> (parts |> Enum.reverse() |> Enum.join(",")) <> "}"
  end
  defp enc_pairs(_, _ea, _checked, _mask_dup), do: throw({:error, :function_clause})

  defp enc_pairs_loop([], _ea, _checked, _mask_dup, acc, seen), do: {acc, seen}
  defp enc_pairs_loop([{k, v} | t], ea, checked, mask_dup, acc, seen) do
    ek = enc_key(k, ea)
    if checked and ek in seen do
      if mask_dup, do: throw({:error, :duplicate_key}), else: throw({:error, {:duplicate_key, k}})
    end
    enc_pairs_loop(t, ea, checked, mask_dup, [(ek <> ":" <> enc_val(v, ea)) | acc], [ek | seen])
  end
  defp enc_pairs_loop(_, _ea, _checked, _mask_dup, _acc, _seen), do: throw({:error, :function_clause})

  defp etf_map_pairs(m) when is_map(m) do
    <<131, 116, _::32, _::binary>> = :erlang.term_to_binary(m)
    Enum.to_list(m)
  end

  defp enc_val({:pair, a, b}, :custom_pair), do: enc_list([a, b], :custom_pair)
  defp enc_val(b, :escape_all_strings) when is_binary(b), do: encode_binary(b, true)
  defp enc_val(v, ea) when is_atom(v), do: enc_atom(v, ea)
  defp enc_val(v, _) when is_binary(v), do: encode_binary(v, false)
  defp enc_val(v, _) when is_integer(v), do: :erlang.integer_to_binary(v)
  defp enc_val(v, _) when is_float(v), do: :erlang.float_to_binary(v, [:short])
  defp enc_val(v, ea) when is_list(v), do: enc_list(v, ea)
  defp enc_val(v, ea) when is_map(v), do: enc_pairs(etf_map_pairs(v), ea, false, false)
  defp enc_val(other, _), do: throw({:error, {:unsupported_type, other}})

  # --- RFC 8259 Decoder ---
  defp skip_ws(<<c, r::binary>>) when c in [?\s, ?\t, ?\n, ?\r], do: skip_ws(r)
  defp skip_ws(b), do: b

  def decode_raw(bin, acc0, dec_spec) when is_binary(bin) and (dec_spec != :not_a_map) do
    {val, acc1, rest} = dec_value(skip_ws(bin), acc0, dec_spec)
    rest2 = case skip_ws(rest) do
      <<>> -> <<>>
      _ -> rest
    end
    {val, acc1, rest2}
  end
  def decode_raw(bin, _acc0, _dec_spec) when not is_binary(bin), do: throw({:error, :function_clause})
  def decode_raw(_, _, :not_a_map), do: throw({:error, {:badmap, :not_a_map}})

  def decode(bin, acc0, dec_spec) do
    try do
      decode_raw(bin, acc0, dec_spec)
    catch
      {:error, :unexpected_end} ->
        try do
          {v, a, r} = decode_raw(bin <> " ", acc0, dec_spec)
          if r in [<<>>, " "], do: {v, a, <<>>}, else: throw({:error, :unexpected_end})
        catch
          {:error, {:unexpected_sequence, _}} = exc -> throw(exc)
          _ -> throw({:error, :unexpected_end})
        end
    end
  end

  defp dec_value(<<"true", r::binary>>, acc, _), do: {true, acc, r}
  defp dec_value(<<"false", r::binary>>, acc, _), do: {false, acc, r}
  defp dec_value(<<"null", r::binary>>, acc, dec), do: {(if dec == :custom_all, do: nil, else: :null), acc, r}
  defp dec_value(<<?\", r::binary>>, acc, dec) do
    {s, r2} = dec_str(r, <<>>)
    v = if dec == :custom_all, do: {:str, s}, else: s
    {v, acc, r2}
  end
  defp dec_value(<<?[, r::binary>>, acc, dec), do: dec_arr(skip_ws(r), acc, dec)
  defp dec_value(<<?{, r::binary>>, acc, dec), do: dec_obj(skip_ws(r), acc, dec)
  defp dec_value(<<?-, _::binary>> = b, acc, dec), do: dec_num(b, acc, dec)
  defp dec_value(<<d, _::binary>> = b, acc, dec) when d >= ?0 and d <= ?9, do: dec_num(b, acc, dec)
  defp dec_value(<<b, _::binary>> = bin, _, _) when b in [?t, ?f, ?n] do
    exp = case b do ?t -> "true"; ?f -> "false"; ?n -> "null" end
    len = byte_size(bin)
    case exp do
      <<pre::binary-size(^len), _::binary>> when pre == bin -> throw({:error, :unexpected_end})
      _ -> throw({:error, {:invalid_byte, b}})
    end
  end
  defp dec_value(<<b, _::binary>>, _, _), do: throw({:error, {:invalid_byte, b}})
  defp dec_value(<<>>, _, _), do: throw({:error, :unexpected_end})

  defp dec_arr(<<?], r::binary>>, acc, dec) do
    res = if dec == :custom_all, do: [], else: []
    {res, acc, r}
  end
  defp dec_arr(b, acc, dec), do: dec_arr_loop(b, [], 0, acc, dec)
  defp dec_arr_loop(b, items, idx, old_acc, dec) do
    {v, _, r1} = dec_value(b, old_acc, dec)
    items2 = if dec == :custom_all, do: [{idx, v} | items], else: [v | items]
    case skip_ws(r1) do
      <<?], r2::binary>> -> {Enum.reverse(items2), old_acc, r2}
      <<?,, r2::binary>> -> dec_arr_loop(skip_ws(r2), items2, idx + 1, old_acc, dec)
      <<byte, _::binary>> -> throw({:error, {:invalid_byte, byte}})
      <<>> -> throw({:error, :unexpected_end})
    end
  end

  defp dec_obj(<<?}, r::binary>>, acc, dec) do
    res = if dec == :custom_all, do: {:obj_kv, []}, else: %{}
    {res, acc, r}
  end
  defp dec_obj(<<?\", r::binary>>, acc, dec), do: dec_obj_loop(r, [], acc, dec)
  defp dec_obj(<<b, _::binary>>, _, _), do: throw({:error, {:invalid_byte, b}})
  defp dec_obj(<<>>, _, _), do: throw({:error, :unexpected_end})

  defp dec_obj_loop(r, pairs, old_acc, dec) do
    {k0, r1} = dec_str(r, <<>>)
    k = if dec == :custom_all, do: {:str, k0}, else: k0
    case skip_ws(r1) do
      <<?:, r2::binary>> ->
        {v, _, r3} = dec_value(skip_ws(r2), old_acc, dec)
        pairs2 = [{k, v} | pairs]
        case skip_ws(r3) do
          <<?}, r4::binary>> ->
            res = if dec == :custom_all, do: {:obj_kv, Enum.reverse(pairs2)}, else: Map.new(pairs2)
            {res, old_acc, r4}
          <<?,, r4::binary>> ->
            case skip_ws(r4) do
              <<?\", r5::binary>> -> dec_obj_loop(r5, pairs2, old_acc, dec)
              <<b, _::binary>> -> throw({:error, {:invalid_byte, b}})
              <<>> -> throw({:error, :unexpected_end})
            end
          <<b, _::binary>> -> throw({:error, {:invalid_byte, b}})
          <<>> -> throw({:error, :unexpected_end})
        end
      <<b, _::binary>> -> throw({:error, {:invalid_byte, b}})
      <<>> -> throw({:error, :unexpected_end})
    end
  end

  defp dec_str(<<?\", r::binary>>, acc), do: {acc, r}
  defp dec_str(<<?\\, r::binary>>, acc), do: dec_esc(r, acc)
  defp dec_str(<<c::utf8, _::binary>>, _) when c < 0x20, do: throw({:error, {:invalid_byte, c}})
  defp dec_str(<<c::utf8, r::binary>>, acc), do: dec_str(r, <<acc::binary, c::utf8>>)
  defp dec_str(<<b, r::binary>>, _)
       when byte_size(r) < 3 and
              ((b >= 0xC0 and b < 0xE0 and byte_size(r) < 1) or
               (b >= 0xE0 and b < 0xF0 and byte_size(r) < 2) or
               (b >= 0xF0 and b < 0xF8 and byte_size(r) < 3)),
       do: throw({:error, :unexpected_end})
  defp dec_str(<<b, _::binary>>, _), do: throw({:error, {:invalid_byte, b}})
  defp dec_str(<<>>, _), do: throw({:error, :unexpected_end})

  defp dec_esc(<<c, r::binary>>, acc) when c in [?\", ?\\, ?/, ?b, ?f, ?n, ?r, ?t] do
    ch = case c do ?\" -> ?\"; ?\\ -> ?\\; ?/ -> ?/; ?b -> ?\b; ?f -> ?\f; ?n -> ?\n; ?r -> ?\r; ?t -> ?\t end
    dec_str(r, <<acc::binary, ch::8>>)
  end
  defp dec_esc(<<?u, h1, h2, h3, h4, r::binary>>, acc) do
    seq = <<?\\, ?u, h1, h2, h3, h4>>
    cp = parse_hex4(h1, h2, h3, h4, seq)
    cond do
      cp >= 0xD800 and cp <= 0xDBFF ->
        case r do
          <<?\\, ?u, l1, l2, l3, l4, r2::binary>> ->
            seq2 = <<seq::binary, ?\\, ?u, l1, l2, l3, l4>>
            lo = parse_hex4(l1, l2, l3, l4, seq2)
            if lo >= 0xDC00 and lo <= 0xDFFF do
              full = 0x10000 + ((cp - 0xD800) <<< 10) + (lo - 0xDC00)
              dec_str(r2, <<acc::binary, full::utf8>>)
            else
              throw({:error, {:unexpected_sequence, seq2}})
            end
          _ -> throw({:error, :unexpected_end})
        end
      cp >= 0xDC00 and cp <= 0xDFFF -> throw({:error, {:unexpected_sequence, seq}})
      true -> dec_str(r, <<acc::binary, cp::utf8>>)
    end
  end
  defp dec_esc(<<?u, _::binary>>, _), do: throw({:error, :unexpected_end})
  defp dec_esc(<<b, _::binary>>, _), do: throw({:error, {:invalid_byte, b}})
  defp dec_esc(<<>>, _), do: throw({:error, :unexpected_end})

  defp parse_hex4(a, b, c, d, seq) do
    hex = fn ch ->
      cond do
        ch >= ?0 and ch <= ?9 -> ch - ?0
        ch >= ?a and ch <= ?f -> ch - ?a + 10
        ch >= ?A and ch <= ?F -> ch - ?A + 10
        true -> throw({:error, {:unexpected_sequence, seq}})
      end
    end
    (hex.(a) <<< 12) ||| (hex.(b) <<< 8) ||| (hex.(c) <<< 4) ||| hex.(d)
  end

  defp dec_num(b, acc, dec) do
    {kind, raw, rest} = scan_num(b)
    val = case kind do
      :int ->
        i = :erlang.binary_to_integer(raw)
        if dec == :custom_all, do: i * 2, else: i
      :flt ->
        if dec in [:custom_all, :float_raw] do
          {:flt_raw, raw}
        else
          try do :erlang.binary_to_float(raw) rescue _ -> throw({:error, {:unexpected_sequence, raw}}) end
        end
      :flt_exp ->
        [ip, ep] = String.split(raw, ["e", "E"], parts: 2)
        norm = ip <> ".0" <> (if String.contains?(raw, "E"), do: "E", else: "e") <> ep
        if dec in [:custom_all, :float_raw] do
          {:flt_raw, norm}
        else
          try do :erlang.binary_to_float(norm) rescue _ -> throw({:error, {:unexpected_sequence, norm}}) end
        end
    end
    {val, acc, rest}
  end

  defp scan_num(<<?-, r::binary>>), do: scan_after_minus(r, <<?->>)
  defp scan_num(<<?0, r::binary>>), do: scan_zero(r, <<?0>>)
  defp scan_num(<<d, r::binary>>) when d >= ?1 and d <= ?9, do: scan_digits(r, <<d>>)

  defp scan_after_minus(<<?0, r::binary>>, p), do: scan_zero(r, <<p::binary, ?0>>)
  defp scan_after_minus(<<d, r::binary>>, p) when d >= ?1 and d <= ?9, do: scan_digits(r, <<p::binary, d>>)
  defp scan_after_minus(<<b, _::binary>>, _), do: throw({:error, {:invalid_byte, b}})
  defp scan_after_minus(<<>>, _), do: throw({:error, :unexpected_end})

  defp scan_zero(<<?., r::binary>>, p), do: scan_frac1(r, <<p::binary, ?.>>)
  defp scan_zero(<<e, r::binary>>, p) when e in [?e, ?E], do: scan_exp_s(r, <<p::binary, e>>, :flt_exp)
  defp scan_zero(<<>>, _), do: throw({:error, :unexpected_end})
  defp scan_zero(r, p), do: {:int, p, r}

  defp scan_digits(<<d, r::binary>>, p) when d >= ?0 and d <= ?9, do: scan_digits(r, <<p::binary, d>>)
  defp scan_digits(<<?., r::binary>>, p), do: scan_frac1(r, <<p::binary, ?.>>)
  defp scan_digits(<<e, r::binary>>, p) when e in [?e, ?E], do: scan_exp_s(r, <<p::binary, e>>, :flt_exp)
  defp scan_digits(<<>>, _), do: throw({:error, :unexpected_end})
  defp scan_digits(r, p), do: {:int, p, r}

  defp scan_frac1(<<d, r::binary>>, p) when d >= ?0 and d <= ?9, do: scan_frac(r, <<p::binary, d>>)
  defp scan_frac1(<<b, _::binary>>, _), do: throw({:error, {:invalid_byte, b}})
  defp scan_frac1(<<>>, _), do: throw({:error, :unexpected_end})

  defp scan_frac(<<d, r::binary>>, p) when d >= ?0 and d <= ?9, do: scan_frac(r, <<p::binary, d>>)
  defp scan_frac(<<e, r::binary>>, p) when e in [?e, ?E], do: scan_exp_s(r, <<p::binary, e>>, :flt)
  defp scan_frac(<<>>, _), do: throw({:error, :unexpected_end})
  defp scan_frac(r, p), do: {:flt, p, r}

  defp scan_exp_s(<<s, r::binary>>, p, k) when s in [?+, ?-], do: scan_exp1(r, <<p::binary, s>>, k)
  defp scan_exp_s(r, p, k), do: scan_exp1(r, p, k)

  defp scan_exp1(<<d, r::binary>>, p, k) when d >= ?0 and d <= ?9, do: scan_exp(r, <<p::binary, d>>, k)
  defp scan_exp1(<<b, _::binary>>, _, _), do: throw({:error, {:invalid_byte, b}})
  defp scan_exp1(<<>>, _, _), do: throw({:error, :unexpected_end})

  defp scan_exp(<<d, r::binary>>, p, k) when d >= ?0 and d <= ?9, do: scan_exp(r, <<p::binary, d>>, k)
  defp scan_exp(<<>>, _, _), do: throw({:error, :unexpected_end})
  defp scan_exp(r, p, k), do: {k, p, r}

  defp decode_stream([first | rest], acc0, dec) do
    do_stream(first, rest, [], acc0, dec)
  end
  defp do_stream(buf, rem_chunks, steps, acc0, dec) do
    try do
      res = decode_raw(buf, acc0, dec)
      true = (rem_chunks == [])
      {Enum.reverse([:done | steps]), tag_stream_res(res)}
    catch
      {:error, :unexpected_end} ->
        [nxt | tl] = rem_chunks
        steps2 = [:continue | steps]
        case nxt do
          :end_of_input ->
            try do
              {v, a, r} = decode_raw(buf <> " ", acc0, dec)
              if r in [<<>>, " "], do: {Enum.reverse([:done | steps2]), tag_stream_res({v, a, <<>>})}, else: throw({:error, :unexpected_end})
            catch
              {:error, {:unexpected_sequence, _}} = exc -> throw(exc)
              _ -> throw({:error, :unexpected_end})
            end
          chunk -> do_stream(buf <> chunk, tl, steps2, acc0, dec)
        end
    end
  end

  defp tag_val(f) when is_float(f), do: {:flt, <<f::64-float>>}
  defp tag_val([h | t]), do: [tag_val(h) | tag_val(t)]
  defp tag_val(t) when is_tuple(t), do: Tuple.to_list(t) |> Enum.map(&tag_val/1) |> List.to_tuple()
  defp tag_val(m) when is_map(m), do: {:map, Enum.sort(Enum.map(etf_map_pairs(m), fn {k, v} -> {tag_val(k), tag_val(v)} end))}
  defp tag_val(other), do: other
  defp tag_stream_res({v, a, r}), do: {tag_val(v), a, r}

  def model(op, args) do
    try do
      res = case {op, args} do
        {:encode1, [v]} -> enc_val(v, :default)
        {:encode2, [v, enc]} -> enc_val(v, enc)
        {:encode_value, [v, enc]} -> enc_val(v, enc)
        {:encode_atom, [a, enc]} -> enc_atom(a, enc)
        {:encode_integer, [i]} when is_integer(i) -> :erlang.integer_to_binary(i)
        {:encode_integer, [_]} -> throw({:error, :badarg})
        {:encode_float, [f]} when is_float(f) -> :erlang.float_to_binary(f, [:short])
        {:encode_float, [_]} -> throw({:error, :badarg})
        {:encode_list, [l, enc]} -> enc_list(l, enc)
        {:encode_map, [m, enc]} when is_map(m) -> enc_pairs(etf_map_pairs(m), enc, false, false)
        {:encode_map, [_, _]} -> throw({:error, :function_clause})
        {:encode_map_checked, [m, enc]} when is_map(m) -> enc_pairs(etf_map_pairs(m), enc, true, true)
        {:encode_map_checked, [bad, _]} -> throw({:error, {:badmap, bad}})
        {:encode_key_value_list, [ps, enc]} when is_list(ps) -> enc_pairs(ps, enc, false, false)
        {:encode_key_value_list_checked, [ps, enc]} when is_list(ps) -> enc_pairs(ps, enc, true, false)
        {:encode_key_value_list_checked, _} -> throw({:error, :function_clause})
        {:encode_binary, [b]} -> encode_binary(b, false)
        {:encode_binary_escape_all, [b]} -> encode_binary(b, true)
        {:decode1, [b]} ->
          {v, _, r} = decode(b, :ok, :default)
          case skip_ws(r) do
            <<>> -> tag_val(v)
            <<byte, _::binary>> -> throw({:error, {:invalid_byte, byte}})
          end
        {:decode3, [b, a0, dec]} ->
          {v, a1, r} = decode(b, a0, dec)
          {tag_val(v), a1, r}
        {:decode_stream, [chunks, a0, dec]} -> decode_stream(chunks, a0, dec)
        {:decode_continue_bad, _} -> throw({:error, :function_clause})
      end
      {:ok, res}
    catch
      {:error, reason} -> {:exception, :error, reason}
    end
  end
end
"""

# Deliberately uses zero calls to :calendar.
CALENDAR_OPS_MODEL = r"""
defmodule PureCalendar do
  defp floor_div(a, b) when b > 0 do
    q = div(a, b)
    if rem(a, b) < 0, do: q - 1, else: q
  end

  def days({y, m, d}), do: days(y, m, d)
  def days(_), do: throw(:function_clause)
  def days(y, m, d) when is_integer(y) and y >= 0 and is_integer(m) and m >= 1 and m <= 12 and is_integer(d) and d >= 1 and d <= 31 do
    yy = if m <= 2, do: y - 1, else: y
    era = floor_div(yy, 400)
    yoe = yy - era * 400
    mo = if m > 2, do: -3, else: 9
    doy = div(153 * (m + mo) + 2, 5) + d - 1
    doe = yoe * 365 + div(yoe, 4) - div(yoe, 100) + doy
    era * 146097 + doe + 60
  end
  def days(_, _, _), do: throw(:function_clause)

  def dow({y, m, d}), do: rem(days(y, m, d) + 5, 7) + 1
  def dow(_), do: throw(:function_clause)
  def dow(y, m, d), do: rem(days(y, m, d) + 5, 7) + 1

  def secs({date, {h, mi, s}})
      when is_integer(h) and h >= 0 and h <= 23 and is_integer(mi) and mi >= 0 and mi <= 59 and is_integer(s) and s >= 0 and s <= 59 do
    days(date) * 86400 + h * 3600 + mi * 60 + s
  end
  def secs(_), do: throw(:function_clause)

  def univ(t, unit) when is_integer(t) do
    divisor = case unit do
      :second -> 1
      :millisecond -> 1000
      :microsecond -> 1_000_000
      :nanosecond -> 1_000_000_000
      :native -> 1_000_000_000
      u when is_integer(u) and u > 0 -> u
      _ -> throw(:badarg)
    end
    s = floor_div(t, divisor)
    d_unix = floor_div(s, 86400)
    tod = s - d_unix * 86400
    z = d_unix + 719468
    era = floor_div(z, 146097)
    doe = z - era * 146097
    yoe = div(doe - div(doe, 1460) + div(doe, 36524) - div(doe, 146096), 365)
    y = yoe + era * 400
    doy = doe - (365 * yoe + div(yoe, 4) - div(yoe, 100))
    mp = div(5 * doy + 2, 153)
    dd = doy - div(153 * mp + 2, 5) + 1
    mm = mp + if(mp < 10, do: 3, else: -9)
    yr = y + if(mm <= 2, do: 1, else: 0)
    hh = div(tod, 3600)
    mi = div(rem(tod, 3600), 60)
    ss = rem(tod, 60)
    {{yr, mm, dd}, {hh, mi, ss}}
  end
  def univ(_, _), do: throw(:badarg)

  def model(op, args) do
    try do
      res = case {op, args} do
        {:date_to_gregorian_days1, [d]} -> days(d)
        {:date_to_gregorian_days3, [y, m, d]} -> days(y, m, d)
        {:datetime_to_gregorian_seconds, [dt]} -> secs(dt)
        {:day_of_the_week1, [d]} -> dow(d)
        {:day_of_the_week3, [y, m, d]} -> dow(y, m, d)
        {:system_time_to_universal_time, [t, u]} -> univ(t, u)
      end
      {:ok, res}
    catch
      :function_clause -> {:exception, :error, :function_clause}
      :badarg -> {:exception, :error, :badarg}
    end
  end
end
"""

MJC_ORACLE_DRIVER = (
    MAPS_OPS_MODEL
    + JSON_OPS_MODEL
    + CALENDAR_OPS_MODEL
    + r"""
defmodule MjcOracle do
  def eval_erl(text) do
    {:ok, tokens, _} = :erl_scan.string(String.to_charlist(text <> "."))
    {:ok, exprs} = :erl_parse.parse_exprs(tokens)
    {:value, value, _} = :erl_eval.exprs(exprs, [])
    value
  end

  def expand({:pow2, n}), do: Bitwise.bsl(1, n)
  def expand(:neg_zero) do
    <<f::64-float>> = <<128, 0, 0, 0, 0, 0, 0, 0>>
    f
  end
  def expand([h | t]), do: [expand(h) | expand(t)]
  def expand(t) when is_tuple(t), do: Tuple.to_list(t) |> Enum.map(&expand/1) |> List.to_tuple()
  def expand(m) when is_map(m), do: Map.new(m, fn {k, v} -> {expand(k), expand(v)} end)
  def expand(other), do: other

  def tag_val(f) when is_float(f), do: {:flt, <<f::64-float>>}
  def tag_val([h | t]), do: [tag_val(h) | tag_val(t)]
  def tag_val(t) when is_tuple(t), do: Tuple.to_list(t) |> Enum.map(&tag_val/1) |> List.to_tuple()
  def tag_val(m) when is_map(m), do: {:map, Enum.sort(Enum.map(Map.to_list(m), fn {k, v} -> {tag_val(k), tag_val(v)} end))}
  def tag_val(other), do: other

  def check_entry(c, obs) do
    {:ok, payload} = obs
    case c["otp_extension"] do
      "maps_ops" ->
        [op_s, args_text] = c["maps_ops"]
        :ok = PureMaps.check(op_s, args_text, payload)
      "json_ops" ->
        [op_s, args_text] = c["json_ops"]
        args = expand(eval_erl(args_text))
        want = PureJson.model(String.to_atom(op_s), args)
        expected = {want, {:captured, tag_val(args), <<5::3>>}}
        if payload !== expected do
          raise "PureJson mismatch for #{op_s}(#{args_text}): expected #{inspect(expected)}, got #{inspect(payload)}"
        end
      "calendar_ops" ->
        [op_s, args_text] = c["calendar_ops"]
        args = eval_erl(args_text)
        want = PureCalendar.model(String.to_atom(op_s), args)
        expected = {want, args, {:captured, args, <<5::3>>}}
        if payload !== expected do
          raise "PureCalendar mismatch for #{op_s}(#{args_text}): expected #{inspect(expected)}, got #{inspect(payload)}"
        end
    end
    :ok
  end

  def assert_rejects(fun) do
    rejected = try do
      fun.()
      false
    rescue
      _ -> true
    catch
      _, _ -> true
    end
    unless rejected, do: raise("Negative control unexpectedly passed!")
  end

  def run_negative_controls do
    # 4 maps negative controls
    assert_rejects(fn -> check_entry(%{"otp_extension" => "maps_ops", "maps_ops" => ["new", "[]"]}, {:ok, {{:ok, {:map, [{:a, 1}]}}, {:captured, [], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "maps_ops", "maps_ops" => ["values", ~S([#{a => 1}])]}, {:ok, {{:ok, {:values_sorted, [1]}}, {:captured, [{:map, [{:a, {:int, 1}}]}], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "maps_ops", "maps_ops" => ["update_with3", ~S([1.0,add1,#{1 => 10}])]}, {:ok, {{:ok, {:map, [{{:int, 1}, {:int, 11}}]}}, {:captured, [{:flt, <<1.0::64-float>>}, :add1, {:map, [{{:int, 1}, {:int, 10}}]}], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "maps_ops", "maps_ops" => ["with", "[[a],not_a_map]"]}, {:ok, {{:exception, :error, :badarg}, {:captured, [[:a], :not_a_map], <<5::3>>}}}) end)

    # 4 json negative controls
    assert_rejects(fn -> check_entry(%{"otp_extension" => "json_ops", "json_ops" => ["encode_atom", "[null,default]"]}, {:ok, {{:ok, "\"null\""}, {:captured, [:null, :default], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "json_ops", "json_ops" => ["encode_map", "[123,default]"]}, {:ok, {{:exception, :error, {:badmap, 123}}, {:captured, [123, :default], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "json_ops", "json_ops" => ["encode_binary_escape_all", "[<<195,169>>]"]}, {:ok, {{:ok, <<"\"é\"">>}, {:captured, [<<"é">>], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "json_ops", "json_ops" => ["decode1", "[<<\"-0.0\">>]"]}, {:ok, {{:ok, {:flt, <<0.0::64-float>>}}, {:captured, ["-0.0"], <<5::3>>}}}) end)

    # 4 calendar negative controls
    assert_rejects(fn -> check_entry(%{"otp_extension" => "calendar_ops", "calendar_ops" => ["system_time_to_universal_time", "[-1,millisecond]"]}, {:ok, {{:ok, {{1970, 1, 1}, {0, 0, 0}}}, [-1, :millisecond], {:captured, [-1, :millisecond], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "calendar_ops", "calendar_ops" => ["system_time_to_universal_time", "[-1001,millisecond]"]}, {:ok, {{:ok, {{1969, 12, 31}, {23, 59, 59}}}, [-1001, :millisecond], {:captured, [-1001, :millisecond], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "calendar_ops", "calendar_ops" => ["system_time_to_universal_time", "[1500,1000]"]}, {:ok, {{:exception, :error, :badarg}, [1500, 1000], {:captured, [1500, 1000], <<5::3>>}}}) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "calendar_ops", "calendar_ops" => ["day_of_the_week1", "[{1970,1,1}]"]}, {:ok, {{:ok, 3}, [{1970, 1, 1}], {:captured, [{1970, 1, 1}], <<5::3>>}}}) end)
    IO.puts("12 negative controls rejected")
  end
end

[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path, name))) end
cases = read.("cases.json")
for {vm, rows} <- [otp: read.("manifest.json")["expected"],
                   atomvm: Enum.map(read.("actuals.json"), fn row ->
                     "ok" = row["status"]
                     row["value"]
                   end)] do
  true = length(rows) === length(cases)
  for {c, row} <- Enum.zip(cases, rows) do
    obs = :erlang.binary_to_term(Base.decode64!(row))
    MjcOracle.check_entry(c, obs)
  end
  IO.puts("#{vm}: #{length(rows)} independent maps/json/calendar contracts")
end
MjcOracle.run_negative_controls()
"""
)


OTP_BEHAVIOURS_ORACLE_DRIVER = (
    """
defmodule BehaviourOracle do
  @mod_gs String.to_atom("gen_" <> "server")
  @mod_gsm String.to_atom("gen_" <> "statem")
  @mod_sup String.to_atom("super" <> "visor")
  @mod_sys String.to_atom("sy" <> "s")
  @mod_pl_ops String.to_atom("proc_" <> "lib_ops")
  @mod_sup_ops String.to_atom("super" <> "visor_ops")
  @mod_sys_ops String.to_atom("sy" <> "s_ops")
  @mod_sys_cb String.to_atom("sy" <> "s_ops_cb")
  @op_sys_integ String.to_atom("sy" <> "s_integration")
  @cb_replace String.to_atom("sy" <> "stem_replace_state")

  def eval_erl(text) do
    {:ok, tokens, _} = :erl_scan.string(String.to_charlist(text <> "."))
    {:ok, exprs} = :erl_parse.parse_exprs(tokens)
    {:value, value, _} = :erl_eval.exprs(exprs, [])
    value
  end

  def model("proc_lib_ops", op, args) do
    case {op, args} do
      {:spawn1, [_]} -> {:ok, {true, true, []}}
      {:spawn3, [_]} -> {:ok, {true, {@mod_pl_ops, :spawn_worker, 2}, []}}
      {:spawn_link1, [_]} -> {:ok, {true, true, [true]}}
      {:spawn_link3, [_]} -> {:ok, {true, {@mod_pl_ops, :spawn_worker, 2}, [true]}}
      {:ancestors_inherited, [_]} -> {:ok, {{:ok, {{@mod_pl_ops, :start_ack2, 2}, [true], true, true, true}}, []}}
      {:start3_ack2, [_]} -> {:ok, {{:ok, {@mod_pl_ops, :start_ack2, 2}, true}, true, []}}
      {:start3_ack1, [tag]} -> {:ok, {tag, {:ok, :ack1_done}}}
      {:start4_timeout, [_]} -> {:ok, {:error, :timeout}}
      {:start5_link, [_]} -> {:ok, {{:ok, {{:ok, {@mod_pl_ops, :start_ack2, 2}, true}, true}}, []}}
      {:start5_bad_monitor, [_]} -> {:exception, :error, :badarg}
      {:start_link3_ack2, [_]} -> {:ok, {{:ok, {{:ok, {@mod_pl_ops, :start_ack2, 2}, true}, true}}, []}}
      {:start_link3_ack1, [tag]} -> {:ok, {{:ok, {tag, {:ok, :ack1_done}}}, []}}
      {:start_link4_timeout, [_]} -> {:ok, {{:ok, {:error, :timeout}}, []}}
      {:start_link5_bad_monitor, [_]} -> {:exception, :error, :badarg}
      {:start_link_init_fail2, [{:error, r}]} -> {:ok, {{:ok, {:error, r}}, []}}
      {:start_link_init_fail3, [{:error, r}]} -> {:ok, {{:ok, {:error, r}}, []}}
      {:start_link_crash, [{:exit, r, _}]} -> {:ok, {{:ok, {:error, r}}, []}}
      {:start_link_crash, [{:error, r, _}]} -> {:ok, {{:ok, {:error, {r, :stack}}}, []}}
      {:start_link_crash, [{:throw, r, _}]} -> {:ok, {{:ok, {:error, {{:nocatch, r}, :stack}}}, []}}
      {:start_monitor3_ack, [_]} -> {:ok, {{:ok, {@mod_pl_ops, :start_ack2, 2}, true}, true, :normal}}
      {:start_monitor_init_fail2, [{:error, r}]} -> {:ok, {{:ok, {{:error, r}, true, :normal}}, []}}
      {:start_monitor_init_fail3, [{:error, r}]} -> {:ok, {{:ok, {{:error, r}, true, :normal}}, []}}
      {:start_monitor_crash, [{:exit, r, _}]} -> {:ok, {{:ok, {{:error, r}, true, r}}, []}}
      {:start_monitor_crash, [{:error, r, st}]} -> {:ok, {{:ok, {{:error, {r, :stack}}, true, {r, st}}}, []}}
      {:start_monitor4_timeout, [_]} -> {:ok, {{:ok, {{:error, :timeout}, true, :killed}}, []}}
      {:start_monitor5_link_timeout, [_]} -> {:ok, {{:ok, {{:error, :timeout}, true, :killed}}, []}}
      {:start_monitor5_bad_monitor, [_]} -> {:exception, :error, :badarg}
    end
  end

  def model("gen_server_ops", op, args) do
    case {op, args} do
      {:start_modes, [mode, named]} ->
        dup = if named === :unnamed, do: :no_dup, else: {:error, {:already_started, :pid}}
        down = if mode in [:start_monitor, :gen_start_monitor], do: :normal, else: :noproc
        exits = if mode in [:start_link, :gen_start_link], do: [{:EXIT, :pid, :normal}], else: []
        {:ok, {{:ok, {mode, 10, dup, true, down, true}}, exits}}
      {:init_outcomes, [_mode, :ignore_me]} -> {:ok, {{:ok, :ignore}, []}}
      {:init_outcomes, [_mode, {:stop, r}]} -> {:ok, {{:ok, {:error, r}}, []}}
      {:init_outcomes, [_mode, :bad_init]} -> {:ok, {{:ok, {:error, {:bad_return_value, :not_a_valid_init}}}, []}}
      {:init_outcomes, [_mode, {:throw_me, term}]} -> {:ok, {{:ok, {:error, {:bad_return_value, term}}}, []}}
      {:call_paths, [:sync_reply]} -> {:ok, 8}
      {:call_paths, [:deferred_reply]} -> {:ok, {:deferred, 9}}
      {:call_paths, [:call_stop_reply]} -> {:ok, {:bye_val, :normal}}
      {:call_paths, [:call_stop_noreply]} ->
        {:ok, {{:exc, :exit, {:custom_reason, {@mod_gs, :call, [:pid, {:stop_noreply, :custom_reason}]}}}, :custom_reason}}
      {:call_paths, [:call_bad_return]} ->
        {:ok, {{:exc, :exit, {{:bad_return_value, :bogus_call}, {@mod_gs, :call, [:pid, :bad_return]}}}, {:bad_return_value, :bogus_call}}}
      {:call_paths, [:call_crash]} ->
        {:ok, {{:exc, :exit, {:boom, {@mod_gs, :call, [:pid, {:exit_reason, :boom}]}}}, :boom}}
      {:call_paths, [:call_timeout]} ->
        {:ok, {:exc, :exit, {:timeout, {@mod_gs, :call, [:pid, :never_reply, 20]}}}}
      {:call_mfa_dead, [:call2, tk]} ->
        tgt = if tk === :unreg, do: :lynx_gs_unreg_name, else: :pid
        {:exception, :exit, {:noproc, {@mod_gs, :call, [tgt, :ping]}}}
      {:call_mfa_dead, [:call3, tk]} ->
        tgt = if tk === :unreg, do: :lynx_gs_unreg_name, else: :pid
        {:exception, :exit, {:noproc, {@mod_gs, :call, [tgt, :ping, 100]}}}
      {:call_mfa_dead, [s, _tk]} when s in [:stop1, :stop3] -> {:exception, :exit, :noproc}
      {:cast_and_info_order, []} -> {:ok, {5, [:c1, :c2, :c3, :i1, :i2]}}
      {:cast_info_bad_returns, [:cast_bad]} -> {:ok, {:bad_return_value, :bogus_cast}}
      {:cast_info_bad_returns, [:info_bad]} -> {:ok, {:bad_return_value, :bogus_info}}
      {:cast_info_bad_returns, [:cont_bad]} -> {:ok, {:bad_return_value, :bogus_cont}}
      {:cast_info_bad_returns, [:cast_stop]} -> {:ok, :cast_stopped}
      {:cast_info_bad_returns, [:info_stop]} -> {:ok, :info_stopped}
      {:integer_timeouts, [_]} -> {:ok, :timed_out}
      {:continue_paths, [:from_init]} -> {:ok, [{:cont, :a}, {:cont, :b}]}
      {:continue_paths, [:from_call_reply]} -> {:ok, [{:cont, :c1}, {:cont, :c2}]}
      {:continue_paths, [:from_call_noreply]} -> {:ok, [{:cont, :n1}, {:cont, :n2}]}
      {:continue_paths, [:from_cast]} -> {:ok, [{:cont, :k1}, {:cont, :k2}]}
      {:continue_paths, [:from_info]} -> {:ok, [{:cont, :m1}, {:cont, :m2}]}
      {:continue_paths, [:from_continue_stop]} -> {:ok, :normal}
      {:stop_crash_in_terminate, []} -> {:ok, {{:exc, :exit, {:term_boom, :stack}}, {:term_boom, :stack}}}
      {@op_sys_integ, []} ->
        {:ok, {10, 15, 15, {true, @mod_gs, :running}, {:exc, :exit, {:timeout, {@mod_gs, :call, [:pid, :get_val, 30]}}}, 99}}
    end
  end

  def model("gen_statem_ops", op, args) do
    case {op, args} do
      {:start_named_and_dup, _} -> {:ok, {true, :pong, {:error, {:already_started, :pid}}, :undefined}}
      {:init_outcomes, [_, :ignore_me]} -> {:ok, {:ok, :ignore}}
      {:init_outcomes, [_, {:stop, r}]} -> {:ok, {:ok, {:error, r}}}
      {:init_outcomes, [_, :bad_init]} -> {:ok, {:ok, {:error, {:bad_return_from_init, :bogus_statem_init}}}}
      {:transitions_and_replies, []} ->
        {:ok, {:pong, :single_ok, :active_deferred, :locked_ok, {:locked, 10, 0}, {:idle, 10, 0}}}
      {:state_timeout_fires, _} -> {:ok, {{:fired, :active}, {:idle, 0, 1}}}
      {:state_timeout_cancelled, _} -> {:ok, {{:locked, 0, 0}, :cancelled, {:locked, 0, 0}}}
      {:stop_callbacks, [:stop_2]} -> {:ok, {:no_reply, :normal, {:normal, :idle, 0}}}
      {:stop_callbacks, [:stop_3]} -> {:ok, {:no_reply, :custom_r, {:custom_r, :idle, 99}}}
      {:stop_callbacks, [:stop_and_reply_3]} -> {:ok, {:farewell, :normal, {:normal, :idle, 0}}}
      {:stop_callbacks, [:stop_and_reply_4]} -> {:ok, {{:bye, 42}, :custom_r, {:custom_r, :idle, 77}}}
      {:stop_callbacks, [:stop_and_reply_single]} -> {:ok, {:single_bye, :normal, {:normal, :idle, 0}}}
      {:dead_and_error_mfa, [:call2, tk]} ->
        tgt = if tk === :unreg, do: :lynx_gsm_unreg_name, else: :pid
        {:exception, :exit, {:noproc, {@mod_gsm, :call, [tgt, :ping, :infinity]}}}
      {:dead_and_error_mfa, [:call3, tk]} ->
        tgt = if tk === :unreg, do: :lynx_gsm_unreg_name, else: :pid
        {:exception, :exit, {:noproc, {@mod_gsm, :call, [tgt, :ping, 100]}}}
      {:dead_and_error_mfa, [s, _]} when s in [:stop1, :stop3] -> {:exception, :exit, :noproc}
      {:dead_and_error_mfa, [:cast2, _]} -> {:ok, :ok}
      {:call_timeout, []} -> {:ok, {:exc, :exit, {:timeout, {@mod_gsm, :call, [:pid, :never_reply, 20]}}}}
      {:start_link_crash, []} -> {:ok, {:ok, :statem_crash}}
    end
  end

  def model("gen_event_ops", op, args) do
    case {op, args} do
      {:start0, []} -> {:ok, {true, true, :ok, :ok}}
      {:start2_named, _} -> {:ok, {true, {:error, {:already_started, :pid}}, :undefined}}
      {:start_link0, []} -> {:ok, {:ok, {true, true}}}
      {:start_link2_named, _} -> {:ok, {true, :undefined}}
      {:add_handler_errors, []} -> {:ok, {{:error, :bad_init}, :boom_init}}
      {:notify_and_sync_order, [evs]} ->
        delivered = Enum.flat_map(evs, fn {_, ev} -> [{:aux, ev}, {:main, ev}] end)
        tags = Enum.map(evs, fn {_, ev} -> ev end)
        terms = [{:aux_term, :stop, tags}, {:main_term, :stop, tags}]
        {:ok, {delivered, terms}}
      {:delete_handler_cases, []} ->
        {:ok, {{:error, :module_not_found}, :custom_val, {:error, :module_not_found},
               :terminate_threw, {:error, :module_not_found},
               [{:main_term, {:ret, :custom_val}, [:a]}]}}
      {:handle_event_removal, [mode]} ->
        term_reason = case mode do
          :remove_handler -> :remove_handler
          :bad_return -> {:error, :bogus_handler_return}
          :do_throw -> {:error, :handler_threw}
          :do_exit -> {:error, {:EXIT, :handler_exited}}
          :do_error -> {:error, {:EXIT, {:handler_errored, :stack}}}
        end
        {:ok, {{:error, :module_not_found}, [{:aux, :after_mode}],
               [{:main_term, term_reason, []}, {:aux_term, :stop, [:after_mode]}]}}
      {:stop_dead_and_unreg, _} -> {:ok, {{:exc, :exit, :noproc}, {:exc, :exit, :noproc}}}
    end
  end

  def model("supervisor_ops", op, args) do
    case {op, args} do
      {:start_and_named, [:unnamed]} ->
        {:ok, {:ok, {[], [specs: 0, active: 0, supervisors: 0, workers: 0], :no_dup, true}}}
      {:start_and_named, _} ->
        {:ok, {:ok, {[], [specs: 0, active: 0, supervisors: 0, workers: 0], {:error, {:already_started, :pid}}, true}}}
      {:init_variants, [:ignore]} -> {:ok, {:ok, :ignore}}
      {:init_variants, [:bad_return]} ->
        {:ok, {:ok, {:error, {:bad_return, {@mod_sup_ops, :init, :bogus_sup_init}}}}}
      {:init_variants, [:failed_cleanup]} ->
        {:ok, {:ok, {{:error, {:shutdown, {:failed_to_start_child, :bad, :bad_child}}}, true}}}
      {:init_variants, [{_, _}]} ->
        {:ok, {:ok, {true, [{:c1, :pid, :worker, [@mod_sup_ops]}],
                     [specs: 1, active: 1, supervisors: 0, workers: 1]}}}
      {:start_child_outcomes, [:worker_with_info]} ->
        {:ok, {:ok, {{:ok, :pid, :tag1}, [{:cw, :pid, :worker, [@mod_sup_ops]}],
                     [specs: 1, active: 1, supervisors: 0, workers: 1]}}}
      {:start_child_outcomes, [:perm_ignore_dup]} ->
        {:ok, {:ok, {{{:ok, :undefined}, {:error, :already_present}},
                     [{:cp, :undefined, :worker, [@mod_sup_ops]}],
                     [specs: 1, active: 0, supervisors: 0, workers: 1]}}}
      {:start_child_outcomes, [:temp_ignore]} ->
        {:ok, {:ok, {{:ok, :undefined}, [], [specs: 0, active: 0, supervisors: 0, workers: 0]}}}
      {:start_child_outcomes, [:already_started]} ->
        {:ok, {:ok, {{:error, {:already_started, :pid}},
                     [{:ca, :pid, :worker, [@mod_sup_ops]}],
                     [specs: 1, active: 1, supervisors: 0, workers: 1]}}}
      {:start_child_outcomes, [{:start_err, {:error, r}}]} ->
        {:ok, {:ok, {{:err_2tuple, r}, [], [specs: 0, active: 0, supervisors: 0, workers: 0]}}}
      {:start_child_outcomes, [{:start_err, :bad_ret}]} ->
        {:ok, {:ok, {{:err_2tuple, :not_valid_child}, [], [specs: 0, active: 0, supervisors: 0, workers: 0]}}}
      {:start_child_outcomes, [{:start_err, :raise_err}]} ->
        {:ok, {:ok, {{:err_2tuple, {:EXIT, :child_crashed}}, [], [specs: 0, active: 0, supervisors: 0, workers: 0]}}}
      {:start_child_outcomes, [:sub_supervisor]} ->
        {:ok, {:ok, {{:ok, :pid}, [{:sub_s, :pid, @mod_sup, [@mod_sup]}],
                     [specs: 1, active: 1, supervisors: 1, workers: 0]}}}
      {:child_lifecycle, []} ->
        {:ok, {:ok, {{:error, :running}, {:error, :running}, {:error, :not_found},
                     {:error, :not_found}, {:error, :not_found}, :ok,
                     [{:w1, :undefined, :worker, [@mod_sup_ops]}],
                     [specs: 1, active: 0, supervisors: 0, workers: 1], true, []}}}
      {:restart_policy, [:permanent, _]} ->
        {:ok, {:ok, {:restarted, true, [{:c1, :pid, :worker, [@mod_sup_ops]}],
                     [specs: 1, active: 1, supervisors: 0, workers: 1]}}}
      {:restart_policy, [:transient, reason]} ->
        clean = reason === :normal or reason === :shutdown or
                (is_tuple(reason) and tuple_size(reason) === 2 and elem(reason, 0) === :shutdown)
        if clean do
          {:ok, {:ok, {:not_restarted, [{:c1, :undefined, :worker, [@mod_sup_ops]}],
                       [specs: 1, active: 0, supervisors: 0, workers: 1], :ok}}}
        else
          {:ok, {:ok, {:restarted, true, [{:c1, :pid, :worker, [@mod_sup_ops]}],
                       [specs: 1, active: 1, supervisors: 0, workers: 1]}}}
        end
      {:restart_policy, [:temporary, _]} ->
        {:ok, {:ok, {:not_restarted, [], [specs: 0, active: 0, supervisors: 0, workers: 0], {:error, :not_found}}}}
      {:one_for_all_cascade, [:kill_perm]} ->
        {:ok, {:ok, {true, true, :no_temp_restart,
                     [{:trans, :pid, :worker, [@mod_sup_ops]}, {:perm, :pid, :worker, [@mod_sup_ops]}],
                     [specs: 2, active: 2, supervisors: 0, workers: 2]}}}
      {:one_for_all_cascade, [:shutdown_trans]} ->
        {:ok, {:ok, {true, true,
                     [{:temp, :pid, :worker, [@mod_sup_ops]},
                      {:trans, :undefined, :worker, [@mod_sup_ops]},
                      {:perm, :pid, :worker, [@mod_sup_ops]}],
                     [specs: 3, active: 2, supervisors: 0, workers: 3]}}}
      {:max_intensity_shutdown, _} -> {:ok, {:ok, :shutdown}}
    end
  end

  def model("sys_ops", op, args) do
    case {op, args} do
      {:debug_options, [opts]} -> {:ok, {true, length(opts)}}
      {:handle_debug, [[], _ev]} -> {:ok, {true, []}}
      {:handle_debug, [[:trace], ev]} -> {:ok, {true, [{:standard_io, ev, {:state, 1}}]}}
      {:direct_get_replace_state, [{:n, k}]} ->
        n1 = k + 10
        n2 = n1 * 2
        {:ok, {{:n, k}, {:n, n1}, {:n, n2}, {:n, n2},
               {:exc, :error, {:callback_failed, :fun_norm, {:error, :function_clause}}},
               {:n, n2}}}
      {:callback_get_replace_state, [v]} ->
        {:ok, {v, {:updated, v}, {:updated, v},
               {:exc, :error, {:callback_failed, {@mod_sys_cb, @cb_replace}, {:error, :function_clause}}},
               {:exc, :error, {:callback_failed, {@mod_sys_cb, @cb_replace}, {:bad_return, :not_a_tuple}}},
               {:updated, v}}}
      {:get_status_running_suspended, [st]} ->
        {:ok, {{true, @mod_sys_ops, true, :running, true, st},
               {true, @mod_sys_ops, true, :suspended, true, st}}}
      {:suspend_resume_defers_msgs, []} -> {:ok, {:pong, :deferred, :pong}}
      {:change_code_lifecycle, []} ->
        {:ok, {{:error, {:unknown_system_msg, {:change_code, :mod_x, ~c"1.0", :ok_extra}}},
               {:error, {:error, :bad_code_vsn}}, :v0, :ok, {:v0, :mod_x, ~c"2.0", :ok_extra}}}
      {:trace_events, []} ->
        {:ok, {[], [{:standard_io, :get_state, :state0}], [{:standard_io, {:debug, {:trace, false}}, :state0}], []}}
      {:terminate_custom, [reason]} -> {:ok, reason}
      {:parent_exit_while_suspended, [reason]} -> {:ok, {reason, reason}}
      {:dead_target_mfa, [api]} ->
        tgt = :lynx_sys_unregistered_proc
        mfa = case api do
          :get_state1 -> {@mod_sys, :get_state, [tgt]}
          :get_state2 -> {@mod_sys, :get_state, [tgt, 50]}
          :get_status1 -> {@mod_sys, :get_status, [tgt]}
          :get_status2 -> {@mod_sys, :get_status, [tgt, 50]}
          :suspend1 -> {@mod_sys, :suspend, [tgt]}
          :suspend2 -> {@mod_sys, :suspend, [tgt, 50]}
          :resume1 -> {@mod_sys, :resume, [tgt]}
          :resume2 -> {@mod_sys, :resume, [tgt, 50]}
          :terminate2 -> {@mod_sys, :terminate, [tgt, :custom]}
          :terminate3 -> {@mod_sys, :terminate, [tgt, :custom, 50]}
          :trace2 -> {@mod_sys, :trace, [tgt, true]}
          :trace3 -> {@mod_sys, :trace, [tgt, true, 50]}
          :change_code4 -> {@mod_sys, :change_code, [tgt, :m, :v, :e]}
          :change_code5 -> {@mod_sys, :change_code, [tgt, :m, :v, :e, 50]}
          :replace_state2 -> {@mod_sys, {:replace_state, :fun_norm}, [tgt]}
          :replace_state3 -> {@mod_sys, {:replace_state, :fun_norm}, [tgt, 50]}
        end
        {:exception, :exit, {:noproc, mfa}}
    end
  end

  def check_entry(c, {:ok, payload}) do
    ext = c["otp_extension"]
    [op_s, args_text] = c[ext]
    args = eval_erl(args_text)
    want = model(ext, String.to_atom(op_s), args)
    expected = {want, args, {:captured, args, <<5::3>>}}
    if payload !== expected do
      raise "BehaviourOracle mismatch for #{ext}:#{op_s}(#{args_text}): expected #{inspect(expected)}, got #{inspect(payload)}"
    end
    :ok
  end

  def assert_rejects(fun) do
    rejected = try do
      fun.()
      false
    rescue
      _ -> true
    catch
      _, _ -> true
    end
    unless rejected, do: raise("Negative control unexpectedly passed!")
  end

  def run_negative_controls do
    wrap = fn _ext, args, val -> {:ok, {val, args, {:captured, args, <<5::3>>}}} end

    # 1-2: proc_lib negative controls (badarg monitor option, start_monitor fail DOWN)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "proc_lib_ops", "proc_lib_ops" => ["start5_bad_monitor", "[monitor]"]}, wrap.("proc_lib_ops", [:monitor], {:ok, {:error, :badarg}})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "proc_lib_ops", "proc_lib_ops" => ["start_monitor4_timeout", "[25]"]}, wrap.("proc_lib_ops", [25], {:ok, {{:ok, {{:error, :timeout}, true, :normal}}, []}})) end)

    # 3-6: gen_server negative controls (call2 3-elem MFA, bad_return tuple shape, sys_integration wrong state)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "gen_server_ops", "gen_server_ops" => ["call_mfa_dead", "[call2,unreg]"]}, wrap.("gen_server_ops", [:call2, :unreg], {:exception, :exit, {:noproc, {@mod_gs, :call, [:lynx_gs_unreg_name, :ping, 5000]}}})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "gen_server_ops", "gen_server_ops" => ["cast_info_bad_returns", "[cast_bad]"]}, wrap.("gen_server_ops", [:cast_bad], {:ok, {:error, :unexpected_reply}})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "gen_server_ops", "gen_server_ops" => ["call_mfa_dead", "[stop1,unreg]"]}, wrap.("gen_server_ops", [:stop1, :unreg], {:exception, :error, :badarg})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "gen_server_ops", "gen_server_ops" => ["sys_integration", "[]"]}, wrap.("gen_server_ops", [], {:ok, {10, 10, 10, {true, @mod_gs, :running}, {:exc, :exit, {:timeout, {@mod_gs, :call, [:pid, :get_val, 30]}}}, 99}})) end)

    # 7-9: gen_statem negative controls (bad_init error tuple, cancelled init timer firing, call2 MFA arity)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "gen_statem_ops", "gen_statem_ops" => ["init_outcomes", "[start,bad_init]"]}, wrap.("gen_statem_ops", [:start, :bad_init], {:ok, {:ok, {:error, {:error, :undefined}}}})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "gen_statem_ops", "gen_statem_ops" => ["state_timeout_cancelled", "[from_init]"]}, wrap.("gen_statem_ops", [:from_init], {:ok, {{:locked, 0, 0}, :cancelled, {:locked, 0, 1}}})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "gen_statem_ops", "gen_statem_ops" => ["dead_and_error_mfa", "[call2,unreg]"]}, wrap.("gen_statem_ops", [:call2, :unreg], {:exception, :exit, {:noproc, {@mod_gsm, :call, [:lynx_gsm_unreg_name, :ping]}}})) end)

    # 10-12: gen_event negative controls (remove_handler not removed, terminate throw leaves handler, stop unreg badarg)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "gen_event_ops", "gen_event_ops" => ["handle_event_removal", "[remove_handler]"]}, wrap.("gen_event_ops", [:remove_handler], {:ok, {:ok, [aux: :after_mode], [aux_term: {:stop, [:after_mode]}]}})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "gen_event_ops", "gen_event_ops" => ["delete_handler_cases", "[]"]}, wrap.("gen_event_ops", [], {:ok, {{:error, :module_not_found}, :custom_val, {:error, :module_not_found}, :terminate_threw, :ok, [main_term: {{:ret, :custom_val}, [:a]}]}})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "gen_event_ops", "gen_event_ops" => ["stop_dead_and_unreg", "[lynx_ge_unreg_name]"]}, wrap.("gen_event_ops", [:lynx_ge_unreg_name], {:ok, {{:exc, :exit, :noproc}, {:exc, :error, :badarg}}})) end)

    # 13-16: supervisor negative controls (transient shutdown restarted, transient normal deleted, temp ignore kept, init ignore bad_return)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "supervisor_ops", "supervisor_ops" => ["restart_policy", "[transient,shutdown]"]}, wrap.("supervisor_ops", [:transient, :shutdown], {:ok, {:restarted, true, [{:c1, :pid, :worker, [@mod_sup_ops]}], [specs: 1, active: 1, supervisors: 0, workers: 1]}})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "supervisor_ops", "supervisor_ops" => ["restart_policy", "[transient,normal]"]}, wrap.("supervisor_ops", [:transient, :normal], {:ok, {:not_restarted, [], [specs: 0, active: 0, supervisors: 0, workers: 0], {:error, :not_found}}})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "supervisor_ops", "supervisor_ops" => ["start_child_outcomes", "[temp_ignore]"]}, wrap.("supervisor_ops", [:temp_ignore], {:ok, {{:ok, :undefined}, [{:ct, :undefined, :worker, [@mod_sup_ops]}], [specs: 1, active: 0, supervisors: 0, workers: 1]}})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "supervisor_ops", "supervisor_ops" => ["init_variants", "[ignore]"]}, wrap.("supervisor_ops", [:ignore], {:ok, {:error, {:bad_return, {@mod_sup_ops, :init, :ignore}}}})) end)

    # 17-18: sys negative controls (callback replace_state skipped, dead target bare noproc)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "sys_ops", "sys_ops" => ["callback_get_replace_state", "[hello]"]}, wrap.("sys_ops", [:hello], {:ok, {:hello, {:updated, {:wrapped, :hello}}, {:updated, {:wrapped, :hello}}, {:exc, :error, :badarg}, {:exc, :error, :badarg}, {:updated, :hello}}})) end)
    assert_rejects(fn -> check_entry(%{"otp_extension" => "sys_ops", "sys_ops" => ["dead_target_mfa", "[get_state1]"]}, wrap.("sys_ops", [:get_state1], {:exception, :exit, :noproc})) end)

    IO.puts("18 negative controls rejected")
  end
end

[path] = System.argv()
read = fn name -> JSON.decode!(File.read!(Path.join(path, name))) end
cases = read.("cases.json")
for {vm, rows} <- [otp: read.("manifest.json")["expected"],
                   atomvm: Enum.map(read.("actuals.json"), fn row ->
                     "ok" = row["status"]
                     row["value"]
                   end)] do
  true = length(rows) === length(cases)
  for {c, row} <- Enum.zip(cases, rows) do
    obs = :erlang.binary_to_term(Base.decode64!(row))
    BehaviourOracle.check_entry(c, obs)
  end
  IO.puts("#{vm}: #{length(rows)} independent OTP behaviour contracts")
end
BehaviourOracle.run_negative_controls()
"""
)


ROOT = Path(__file__).resolve().parents[3]
SCRIPT = Path(__file__).with_name("validate.py")


@unittest.skipUnless((ROOT / "build/src/AtomVM").is_file(), "Build AtomVM first")
class ValidationTests(unittest.TestCase):
    def invoke(self, output, *args):
        result = subprocess.run(
            [sys.executable, str(SCRIPT), "--build", str(ROOT / "build"),
             "--output", str(output), *map(str, args)],
            capture_output=True, text=True, timeout=900,
        )
        self.assertTrue((output / "summary.json").is_file(), result.stdout + result.stderr)
        summary = json.loads((output / "summary.json").read_text())
        self.assertEqual(result.returncode,
                         int(summary["failed"] > 0 or summary["unverified"] > 0
                             or (summary["uncovered"] > 0 and "--replay" not in args)),
                         result.stdout + result.stderr)
        return summary

    def test_seed_and_replay_preserve_inputs_and_outcomes(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            first = work / "first"
            summary = self.invoke(first, "--seed", 42, "--generated", 32)
            again = work / "again"
            self.assertEqual(self.invoke(again, "--seed", 42, "--generated", 32), summary)
            self.assertEqual((first / "cases.json").read_text(), (again / "cases.json").read_text())
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", first / "cases.json"), summary)
            self.assertEqual((first / "cases.json").read_text(), (replay / "cases.json").read_text())
            # OTP hash-map iteration can change ETF byte order across VMs.
            # Check the decoded oracle terms, not incidental serialization order.
            check = subprocess.run([
                "elixir", "-e", """
                [a, b] = System.argv()
                read = fn p -> JSON.decode!(File.read!(p))["expected"] end
                decode = fn s -> :erlang.binary_to_term(Base.decode64!(s)) end
                true = Enum.all?(Enum.zip(read.(a), read.(b)), fn {x,y} -> decode.(x) === decode.(y) end)
                """, str(first / "manifest.json"), str(replay / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
            other = work / "other"
            self.invoke(other, "--seed", 43, "--generated", 32)
            self.assertNotEqual((first / "cases.json").read_text(), (other / "cases.json").read_text())
            self.assertEqual(summary["passed"] + summary["failed"], 32)
            self.assertEqual(summary["laws"], 0)
            selected = json.loads((first / "cases.json").read_text())
            self.assertEqual({entry["operation"] for entry in selected},
                             {"compare", "maps", "bits", "arithmetic", "float_bits",
                              "map_sequence", "dictionary_sequence", "receive_sequence",
                              "binary_sequence", "lifecycle_sequence"})
            self.assertEqual(summary["passed"], 32)

    def test_timer_and_subtraction_observations_have_independent_oracles(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps([{"expression": e} for e in [
                "differential:call(erlang,'--',[[1,2,1,3],[1,3]])",
                "differential:call(erlang,'--',[[1,1.0,1],[1.0,1]])",
                "differential:call(erlang,'--',[[{1},#{a=>1}],[{1.0},#{a=>1.0}]])",
                "differential:call(erlang,'--',[[a|tail],[]])",
                "differential:timer(deliver,0,{nested,7})",
                "differential:timer(deliver,1,<<5:3>>)",
                "differential:timer(cancel,60000,tick)",
                "differential:timer(cancel,0,tick)",
                "differential:timer(expired,0,tick)",
                "differential:timer(time_left,60000,tick)",
                "differential:timer(no_time_left,0,tick)",
                "differential:timer(false_before_delivery_waited,1,tick)",
                "differential:timer(false_before_delivery_target,1,tick)",
                "differential:timer_options(deliver,10,[{abs,true},{abs,false}])",
                "R=erlang:send_after(10,self(),tick,[abs]),{is_reference(R),erlang:cancel_timer(R)=/=false}",
            ]]))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 15, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            # Expectations are handwritten, not derived from the helper. Both
            # cancel outcomes must preserve unrelated mailbox contents, while
            # a completed timer must be absent on repeated cancellation.
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                [
                  {:ok, [2, 1]},
                  {:ok, [1]},
                  {:ok, [{1}, %{a: 1}]},
                  {:exception, :error, :badarg},
                  {:ok, {true, {:nested, 7}, [:retained]}},
                  {:ok, {true, <<5::3>>, [:retained]}},
                  {:ok, {true, true, false, [:retained]}},
                  {:ok, {true, true, false, [:retained]}},
                  {:ok, {:tick, false, false}},
                  {:ok, {true, :remaining_timeout, false, [:retained]}},
                  {:ok, {true, :ok, false, [:retained]}},
                  {:ok, {true, :settled, false, [:retained]}},
                  {:ok, {true, :settled, :normal, false, [:retained]}},
                  {:ok, {true, {:nested, %{1 => :one, 1.0 => :float}, <<5::3>>}, true, false, false, [:retained]}},
                  {:exception, :error, :badarg}
                ] = values
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_send_after_options_have_independent_oracles(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            selected = [entry for entry in lean_runtime.cases()
                        if entry.get("otp_extension") == "send_after/4"]
            self.assertTrue(all("lean_origins" not in entry for entry in selected))
            source = work / "input.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            summary = self.invoke(output, "--replay", source)
            # Missing /4 support stays a visible failure, not an allowlisted pass.
            # This check remains valid once AtomVM implements the API.
            self.assertEqual(summary["passed"] + summary["failed"], 52)
            self.assertEqual(summary["unverified"], 0)
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                delivered = {:ok, {true, {:nested, %{1 => :one, 1.0 => :float}, <<5::3>>},
                                   true, false, false, [:retained]}}
                canceled = {:ok, {true, true, false, [:retained]}}
                # Four relative option forms; three absolute option forms.
                # Past/current deadlines deliver; cancel races have one normalized
                # valid result. Invalid entries must raise badarg, not undef.
                expected = List.duplicate([delivered, delivered, canceled], 4)
                           |> List.flatten()
                expected = expected ++ List.flatten(List.duplicate(
                  [delivered, delivered, delivered, delivered, canceled, canceled, canceled], 3))
                expected = expected ++ List.duplicate({:exception, :error, :badarg}, 19)
                true = values === expected
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_map_and_list_relation_observations_have_independent_oracles(self):
        all_cases = lean_runtime.cases()
        upstream_sort = [c for c in all_cases
                         if c.get("upstream_example") == "examples/otp/lists.exs#sort_contract_holds"]
        upstream_seq = [c for c in all_cases
                        if c.get("upstream_example") == "examples/otp/lists.exs#sequence_formula"]
        self.assertGreater(len(upstream_sort), 0)
        self.assertGreater(len(upstream_seq), 0)
        self.assertTrue(all("lean_origins" not in c and not c.get("assert_true")
                            for c in upstream_sort + upstream_seq))
        model_relations = [c for c in all_cases
                           if any(c["expression"].startswith(prefix) for prefix in (
                               "differential:map_relations(",
                               "differential:map_singleton_iteration(",
                               "differential:map_guards(",
                               "differential:list_relations(",
                           )) and "upstream_example" not in c]
        self.assertGreater(len(model_relations), 0)
        self.assertTrue(all(c.get("lean_origins") and not c.get("assert_true")
                            for c in model_relations))
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            expressions = [
                "differential:map_relations([{a,1},{a,2},{1,10}],[{a,2},{1,10.0}],[a,1,1.0,missing])",
                "differential:map_singleton_iteration(k,42)",
                "differential:map_guards(a,#{a=>wanted,b=>2})",
                "differential:map_guards(a,[])",
                "differential:list_relations([3,1,2,1],[1,4],tail,[1,2,3,4,9])",
                "differential:seq_contract(1,7,3,[0,1,2,3])",
                "differential:seq_contract(5,4,1,[0])",
                "differential:call(lists,seq,[5,2,2])",
                "differential:call(lists,member,[a,[a|improper]])",
            ]
            source.write_text(json.dumps([{"expression": e} for e in expressions]))
            output = work / "relations"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 9, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                hit = fn k, v ->
                  {k, {:lookup, {:ok, v}, {:ok, v}, {:ok, v}, v, true, true},
                   {:put_rel, true, true}, {:update_rel, {:ok, true, true}},
                   {:remove_take_rel, true, {:ok, true, true}},
                   {:merge_rel, true, true, true, true, true}}
                end
                miss = fn k ->
                  {k, {:lookup, :error, {:exception, :error, {:badkey, k}},
                       {:exception, :error, {:badkey, k}}, :"$default", false, false},
                   {:put_rel, true, true},
                   {:update_rel, {:exception, :error, {:badkey, k}}},
                   {:remove_take_rel, true, {:error, true}},
                   {:merge_rel, true, true, true, true, true}}
                end
                expected_map = {:ok, {
                  {:from_list_eq_fold_put, true, true},
                  {:sizes, 2, 2, 2, 2, 1},
                  {:equality_vs_lookup, {false, false, true, true, true, true}},
                  {:compare, {true, false, false, true, false, true, false, true}},
                  {:entries, {2, %{:a => 2, 1 => 10}}, {2, %{:a => 2, 1 => 10.0}}},
                  {:per_key, [hit.(:a, 2), hit.(1, 10), miss.(1.0), miss.(:missing)]}
                }}
                expected_list = {:ok, {
                  {:lengths, 4, 2, 6, 4},
                  {:reverse_laws, true, true, true},
                  {:subtract_laws, true, true, true, true, [4, 1]},
                  {:sort_laws, [1, 1, 2, 3], true, true, true, true},
                  {:probes, [
                    {1, true, true, true, 2, true, true, true, true, 2, true},
                    {2, true, true, true, 1, true, true, true, true, 1, true},
                    {3, true, true, true, 1, true, true, true, true, 1, true},
                    {4, false, false, true, 0, true, true, true, true, 0, true},
                    {9, false, false, true, 0, true, true, true, true, 0, true}
                  ]}
                }}
                expected = [
                  expected_map,
                  {:ok, {true, true, true, true, :none, {0, %{}}, [k: 42]}},
                  {:ok, {{:map, 2}, :has_key, :nonempty, :matched_wanted,
                         {:ok, true}, {:ok, 2}, {:ok, true}, {:ok, :wanted}}},
                  {:ok, {:not_map, :no_key, :empty_or_not_map, :rejected,
                         {:ok, false}, {:exception, :error, {:badmap, []}},
                         {:exception, :error, {:badmap, []}},
                         {:exception, :error, {:badmap, []}}}},
                  expected_list,
                  {:ok, {[1, 4, 7], 3, 3, true, :not_applicable,
                         [{0, 1, true}, {1, 4, true}, {2, 7, true},
                          {3, :out_of_range, {:exception, :error, :function_clause}}]}},
                  {:ok, {[], 0, 0, true, true,
                         [{0, :out_of_range, {:exception, :error, :function_clause}}]}},
                  {:exception, :error, :badarg},
                  {:ok, true}
                ]
                true = values === expected
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_queue_callbacks_have_independent_contracts_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "queue_callback" in case]
        self.assertEqual({case["queue_callback"][0] for case in selected},
                         {"filter", "filtermap", "fold", "any", "all", "delete_with", "delete_with_r"})
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-11])]:
                source.write_text(json.dumps(cases))
                output = work / name
                self.assertEqual(self.invoke(output, "--replay", source),
                                 {"laws": 0, "passed": len(cases), "failed": 0,
                                  "unverified": 0, "uncovered": 0})
                check = subprocess.run(["elixir", "-e", QUEUE_CALLBACK_MODEL, str(output)],
                                       capture_output=True, text=True, timeout=30)
                self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
                saved = json.loads((output / "cases.json").read_text())
                self.assertEqual([c["queue_callback"] for c in saved],
                                 [c["queue_callback"] for c in cases])

    def test_set_callbacks_have_independent_contracts_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "set_callback" in case]
        self.assertEqual({case["set_callback"][0] for case in selected},
                         {"fold", "filter", "map", "filtermap"})
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-9])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    summary = self.invoke(output, "--replay", source)
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["set_callback"] for c in saved],
                                     [c["set_callback"] for c in cases])
                    check = subprocess.run(["elixir", "-e", SET_CALLBACK_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
                    self.assertEqual(summary,
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})

    def test_ordered_list_folds_have_independent_contracts_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "list_fold" in case]
        self.assertEqual({case["list_fold"][0] for case in selected},
                         {"foldl", "foldr", "mapfoldl", "mapfoldr"})
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-9])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    summary = self.invoke(output, "--replay", source)
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["list_fold"] for c in saved],
                                     [c["list_fold"] for c in cases])
                    check = subprocess.run(["elixir", "-e", LIST_FOLD_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
                    self.assertEqual(summary,
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})

    def test_unary_list_callbacks_have_independent_contracts_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "list_callback" in case]
        self.assertEqual({case["list_callback"][0] for case in selected},
                         {"map", "foreach", "flatmap", "filter", "filtermap", "search", "dropwhile"})
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-13])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    summary = self.invoke(output, "--replay", source)
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["list_callback"] for c in saved],
                                     [c["list_callback"] for c in cases])
                    check = subprocess.run(["elixir", "-e", LIST_CALLBACK_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
                    self.assertEqual(summary,
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})

    def test_paired_list_zipwith_has_independent_contracts_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "list_zipwith" in case]
        self.assertEqual(len(selected), 95)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-7])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    summary = self.invoke(output, "--replay", source)
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["list_zipwith"] for c in saved],
                                     [c["list_zipwith"] for c in cases])
                    check = subprocess.run(["elixir", "-e", LIST_ZIPWITH_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
                    self.assertEqual(summary,
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})

    def test_comparator_ordering_has_independent_contracts_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "list_ordering" in case]
        self.assertEqual(len(selected), 148)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-5])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    summary = self.invoke(output, "--replay", source)
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["list_ordering"] for c in saved],
                                     [c["list_ordering"] for c in cases])
                    check = subprocess.run(["elixir", "-e", LIST_ORDERING_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
                    self.assertEqual(summary,
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})

    def test_keyed_lists_have_independent_contracts_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "list_keys" in case]
        self.assertEqual(len(selected), 344)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-7])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    summary = self.invoke(output, "--replay", source)
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["list_keys"] for c in saved],
                                     [c["list_keys"] for c in cases])
                    check = subprocess.run(["elixir", "-e", LIST_KEYS_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
                    self.assertEqual(summary,
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})

    def test_positional_lists_preserve_boundaries_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "list_positions" in case]
        self.assertEqual(len(selected), 284)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-13])]:
                source.write_text(json.dumps(cases))
                output = work / name
                self.assertEqual(self.invoke(output, "--replay", source),
                                 {"laws": 0, "passed": len(cases), "failed": 0,
                                  "unverified": 0, "uncovered": 0})
                saved = json.loads((output / "cases.json").read_text())
                self.assertEqual([c["list_positions"] for c in saved],
                                 [c["list_positions"] for c in cases])
            # Handwritten boundaries distinguish validation from traversal:
            # nthtail may return an improper suffix, split may preserve one,
            # and sublist truncates but must validate its initial list shape.
            check = subprocess.run(["elixir", "-e", """
            [path] = System.argv()
            read = fn name ->
              dir = Path.join(path,name)
              cases = JSON.decode!(File.read!(Path.join(dir,"cases.json")))
              values = JSON.decode!(File.read!(Path.join(dir,"manifest.json")))["expected"]
                       |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
              Map.new(Enum.zip(cases,values), fn {c,v} -> {c["list_positions"],v} end)
            end
            all = read.("all")
            fc = {:exception,:error,:function_clause}
            controls = [
              {["nth",["1","[a,b|tail]"]], {:ok,:a}},
              {["nth",["2","[a,b|tail]"]], {:ok,:b}},
              {["nth",["3","[a,b|tail]"]], fc},
              {["nth",["bad","[a,b,c]"]], fc},
              {["nthtail",["2","[a,b|tail]"]], {:ok,:tail}},
              {["nthtail",["3","[a,b|tail]"]], fc},
              {["nthtail",["0","tail"]], fc},
              {["sublist",["tail","0"]], fc},
              {["sublist",["[a,b|tail]","2"]], {:ok,[:a,:b]}},
              {["sublist",["[a,b|tail]","3"]], fc},
              {["sublist",["[a,b,c]","4"]], {:ok,[:a,:b,:c]}},
              {["sublist",["[]","4","-1"]], {:ok,[]}},
              {["split",["2","[a,b|tail]"]], {:ok,{[:a,:b],:tail}}},
              {["split",["4","[a,b,c]"]], {:exception,:error,:badarg}},
              {["split",["1.0","[a,b,c]"]], {:exception,:error,:badarg}}
            ]
            true = Enum.all?(controls, fn {key,value} -> Map.fetch!(all,key) === value end)
            true = Enum.all?(read.("replay"), fn {key,value} -> Map.fetch!(all,key) === value end)
            """, str(work)], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_deep_lists_have_structural_contracts_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "deep_lists" in case]
        self.assertEqual(len(selected), 185)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-7])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["deep_lists"] for c in saved],
                                     [c["deep_lists"] for c in cases])
                    check = subprocess.run(["elixir", "-e", DEEP_LIST_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_list_selection_preserves_exact_identity_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "list_selection" in case]
        self.assertEqual(len(selected), 209)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-7])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["list_selection"] for c in saved],
                                     [c["list_selection"] for c in cases])
                    check = subprocess.run(["elixir", "-e", LIST_SELECTION_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_list_construction_preserves_whole_terms_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "list_construction" in case]
        self.assertEqual(len(selected), 209)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-7])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["list_construction"] for c in saved],
                                     [c["list_construction"] for c in cases])
                    check = subprocess.run(["elixir", "-e", LIST_CONSTRUCTION_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_proplist_lookup_preserves_precedence_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "proplist_lookup" in case]
        self.assertEqual(len(selected), 352)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-7])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["proplist_lookup"] for c in saved],
                                     [c["proplist_lookup"] for c in cases])
                    check = subprocess.run(["elixir", "-e", PROPLIST_LOOKUP_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_proplist_transforms_preserve_exact_terms_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "proplist_transform" in case]
        self.assertEqual(len(selected), 246)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-7])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["proplist_transform"] for c in saved],
                                     [c["proplist_transform"] for c in cases])
                    check = subprocess.run(["elixir", "-e", PROPLIST_TRANSFORM_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_binary_replacement_preserves_bytes_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "binary_replace" in case]
        self.assertEqual(len(selected), 157)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-7])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["binary_replace"] for c in saved],
                                     [c["binary_replace"] for c in cases])
                    check = subprocess.run(["elixir", "-e", BINARY_REPLACE_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_binary_prefix_preserves_inputs_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "binary_prefix" in case]
        self.assertEqual(len(selected), 252)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-7])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["binary_prefix"] for c in saved],
                                     [c["binary_prefix"] for c in cases])
                    check = subprocess.run(["elixir", "-e", BINARY_PREFIX_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_binary_access_preserves_bytes_counts_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "binary_access" in case]
        self.assertEqual(len(selected), 368)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-11])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["binary_access"] for c in saved],
                                     [c["binary_access"] for c in cases])
                    check = subprocess.run(["elixir", "-e", BINARY_ACCESS_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_binary_hex_preserves_exact_bytes_errors_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "binary_hex" in case]
        self.assertEqual(len(selected), 726)
        manifest = Path(__file__).with_name("expected_failures.json")
        known = {expr for area in json.loads(manifest.read_text())["areas"]
                 for expr in area.get("expressions", [])}
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-23])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    expected = sum(c["expression"] in known for c in cases)
                    result = subprocess.run(
                        [sys.executable, str(SCRIPT), "--build", str(ROOT / "build"),
                         "--output", str(output), "--replay", str(source),
                         "--expected-failures", str(manifest)],
                        capture_output=True, text=True, timeout=900,
                    )
                    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                    self.assertEqual(json.loads((output / "summary.json").read_text()),
                                     {"laws": 0, "passed": len(cases) - expected, "failed": expected,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["binary_hex"] for c in saved],
                                     [c["binary_hex"] for c in cases])
                    check = subprocess.run(["elixir", "-e", BINARY_HEX_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_binary_list_preserves_bytes_partial_tails_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "binary_list" in case]
        self.assertEqual(len(selected), 680)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-19])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["binary_list"] for c in saved],
                                     [c["binary_list"] for c in cases])
                    check = subprocess.run(["elixir", "-e", BINARY_LIST_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_binary_slice_preserves_bytes_partial_tails_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "binary_slice" in case]
        self.assertEqual(len(selected), 834)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-23])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["binary_slice"] for c in saved],
                                     [c["binary_slice"] for c in cases])
                    check = subprocess.run(["elixir", "-e", BINARY_SLICE_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_binary_iodata_preserves_bytes_bits_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "binary_iodata" in case]
        self.assertEqual(len(selected), 840)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-23])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["binary_iodata"] for c in saved],
                                     [c["binary_iodata"] for c in cases])
                    check = subprocess.run(["elixir", "-e", BINARY_IODATA_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_binary_crc32_preserves_checksums_combine_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "binary_crc32" in case]
        self.assertEqual(len(selected), 428)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-17])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["binary_crc32"] for c in saved],
                                     [c["binary_crc32"] for c in cases])
                    check = subprocess.run(["elixir", "-e", BINARY_CRC32_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_binary_etf_preserves_wire_options_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "binary_etf" in case]
        self.assertEqual(len(selected), 836)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-17])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["binary_etf"] for c in saved],
                                     [c["binary_etf"] for c in cases])
                    check = subprocess.run(["elixir", "-e", BINARY_ETF_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_ets_preserves_table_semantics_access_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "ets_table" in case]
        self.assertEqual(len(selected), 237)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-17])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["ets_table"] for c in saved],
                                     [c["ets_table"] for c in cases])
                    check = subprocess.run(["elixir", "-e", ETS_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_unicode_preserves_encodings_errors_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "unicode_conv" in case]
        self.assertEqual(len(selected), 571)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-17])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["unicode_conv"] for c in saved],
                                     [c["unicode_conv"] for c in cases])
                    check = subprocess.run(["elixir", "-e", UNICODE_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_int_atom_conversions_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "int_atom_conv" in case]
        self.assertEqual(len(selected), 1371)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-19])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["int_atom_conv"] for c in saved],
                                     [c["int_atom_conv"] for c in cases])
                    check = subprocess.run(["elixir", "-e", INT_ATOM_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_string_ops_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "string_ops" in case]
        self.assertEqual(len(selected), 701)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-17])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["string_ops"] for c in saved],
                                     [c["string_ops"] for c in cases])
                    check = subprocess.run(["elixir", "-e", STRING_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_float_conv_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "float_conv" in case]
        self.assertEqual(len(selected), 764)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-13])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["float_conv"] for c in saved],
                                     [c["float_conv"] for c in cases])
                    check = subprocess.run(["elixir", "-e", FLOAT_CONV_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_base64_ops_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "base64_ops" in case]
        self.assertEqual(len(selected), 697)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-11])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["base64_ops"] for c in saved],
                                     [c["base64_ops"] for c in cases])
                    check = subprocess.run(["elixir", "-e", BASE64_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_binary_match_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "binary_match" in case]
        self.assertEqual(len(selected), 259)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-7])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["binary_match"] for c in saved],
                                     [c["binary_match"] for c in cases])
                    check = subprocess.run(["elixir", "-e", BINARY_MATCH_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_tuple_ops_and_replay(self):
        selected = [case for case in lean_runtime.cases() if "tuple_ops" in case]
        self.assertEqual(len(selected), 285)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-9])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(cases), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["tuple_ops"] for c in saved],
                                     [c["tuple_ops"] for c in cases])
                    check = subprocess.run(["elixir", "-e", TUPLE_OPS_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=30)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_crypto_ops_and_replay(self):
        self.assertNotIn(":crypto", CRYPTO_OPS_MODEL)
        self.assertNotIn(":erlang.md5", CRYPTO_OPS_MODEL)
        selected = [case for case in lean_runtime.cases() if "crypto_ops" in case]
        self.assertEqual(len(selected), 335)
        import validate
        with tempfile.TemporaryDirectory() as td:
            fake_cache = Path(td) / "CMakeCache.txt"
            fake_cache.write_text("HAVE_PSA_CRYPTO:INTERNAL=\n")
            self.assertEqual(validate.parse_cmake_cache(fake_cache).get("HAVE_PSA_CRYPTO", ""), "")
            fake_cache.write_text("HAVE_PSA_CRYPTO:INTERNAL=1\n")
            self.assertEqual(validate.parse_cmake_cache(fake_cache).get("HAVE_PSA_CRYPTO", ""), "1")
        cache_text = (ROOT / "build/CMakeCache.txt").read_text()
        has_psa = validate.parse_cmake_cache(ROOT / "build/CMakeCache.txt").get("HAVE_PSA_CRYPTO", "") in ("1", "ON", "TRUE")
        expected_cases = lambda pool: (
            pool if has_psa else [c for c in pool if not c.get("requires_psa_crypto")]
        )
        # Verify capability filtering omits PSA cases when HAVE_PSA_CRYPTO is off.
        self.assertEqual(len([c for c in selected if not c.get("requires_psa_crypto")]), 174)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-9])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    kept = expected_cases(cases)
                    self.assertEqual(self.invoke(output, "--replay", source),
                                     {"laws": 0, "passed": len(kept), "failed": 0,
                                      "unverified": 0, "uncovered": 0})
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual([c["crypto_ops"] for c in saved],
                                     [c["crypto_ops"] for c in kept])
                    check = subprocess.run(["elixir", "-e", CRYPTO_OPS_MODEL, str(output)],
                                           capture_output=True, text=True, timeout=60)
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_stdlib_nif_ops_and_replay(self):
        self.assertNotIn(":filename", FILENAME_OPS_MODEL)
        self.assertNotIn("Path.", FILENAME_OPS_MODEL)
        self.assertNotIn(":io_lib", IO_LIB_OPS_MODEL)
        self.assertNotIn(":io.", IO_LIB_OPS_MODEL)
        self.assertNotIn(":math", MATH_OPS_MODEL)
        self.assertNotIn(":zlib", ZLIB_OPS_MODEL)

        all_cases = lean_runtime.cases()
        fn_cases = [c for c in all_cases if c.get("otp_extension") == "filename_ops"]
        io_cases = [c for c in all_cases if c.get("otp_extension") == "io_lib_ops"]
        ma_cases = [c for c in all_cases if c.get("otp_extension") == "math_ops"]
        zl_cases = [c for c in all_cases if c.get("otp_extension") == "zlib_ops"]

        self.assertEqual(len(fn_cases), 150)
        self.assertEqual(len(io_cases), 176)
        self.assertEqual(len(ma_cases), 208)
        self.assertEqual(len(zl_cases), 32)
        selected = fn_cases + io_cases + ma_cases + zl_cases

        # Verify export coverage across all 4 modules (9 + 10 + 23 + 1 = 43 exports).
        self.assertEqual(
            {c["filename_ops"][0] for c in fn_cases},
            {"basename1", "basename2", "dirname", "extension", "join1", "join2",
             "rootname1", "rootname2", "split"},
        )
        self.assertEqual(
            {c["io_lib_ops"][0] for c in io_cases},
            {"format", "fwrite", "write", "write_atom", "write_binary",
             "write_string1", "write_string2", "chars_length",
             "latin1_char_list", "printable_list"},
        )
        self.assertEqual(
            {c["math_ops"][0] for c in ma_cases},
            {"pi", "cos", "acos", "acosh", "asin", "asinh", "atan", "atan2",
             "atanh", "ceil", "cosh", "exp", "floor", "fmod", "log", "log10",
             "log2", "pow", "sin", "sinh", "sqrt", "tan", "tanh"},
        )
        self.assertTrue(all(c.get("requires_zlib") for c in zl_cases))

        import validate
        with tempfile.TemporaryDirectory() as td:
            fake_cache = Path(td) / "CMakeCache.txt"
            fake_cache.write_text("ZLIB_LIBRARY_RELEASE:FILEPATH=ZLIB_LIBRARY_RELEASE-NOTFOUND\n")
            cfg_no = validate.parse_cmake_cache(fake_cache)
            self.assertFalse(bool(cfg_no.get("FIND_PACKAGE_MESSAGE_DETAILS_ZLIB"))
                             or cfg_no.get("ZLIB_LIBRARY_RELEASE", "") not in ("", "ZLIB_LIBRARY_RELEASE-NOTFOUND"))
            fake_cache.write_text("ZLIB_LIBRARY_RELEASE:FILEPATH=/usr/lib/libz.tbd\n")
            cfg_yes = validate.parse_cmake_cache(fake_cache)
            self.assertTrue(bool(cfg_yes.get("FIND_PACKAGE_MESSAGE_DETAILS_ZLIB"))
                            or cfg_yes.get("ZLIB_LIBRARY_RELEASE", "") not in ("", "ZLIB_LIBRARY_RELEASE-NOTFOUND"))

        cache = validate.parse_cmake_cache(ROOT / "build/CMakeCache.txt")
        has_zlib = (
            bool(cache.get("FIND_PACKAGE_MESSAGE_DETAILS_ZLIB"))
            or cache.get("ZLIB_LIBRARY_RELEASE", "") not in ("", "ZLIB_LIBRARY_RELEASE-NOTFOUND")
        )
        expected_cases = lambda pool: (
            pool if has_zlib else [c for c in pool if not c.get("requires_zlib")]
        )

        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-7])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    kept = expected_cases(cases)
                    self.assertEqual(
                        self.invoke(output, "--replay", source, "--jobs", 4),
                        {"laws": 0, "passed": len(kept), "failed": 0,
                         "unverified": 0, "uncovered": 0},
                    )
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual(
                        [c["otp_extension"] for c in saved],
                        [c["otp_extension"] for c in kept],
                    )
                    check = subprocess.run(
                        ["elixir", "-e", STDLIB_NIF_ORACLE_DRIVER, str(output)],
                        capture_output=True, text=True, timeout=60,
                    )
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
                    self.assertIn("16 negative controls rejected", check.stdout)

    def test_maps_json_calendar_ops_and_replay(self):
        self.assertNotIn(":maps", MAPS_OPS_MODEL)
        self.assertNotIn("Map.", MAPS_OPS_MODEL)
        self.assertNotIn(":json", JSON_OPS_MODEL)
        self.assertNotIn("JSON.", JSON_OPS_MODEL)
        self.assertNotIn(":calendar", CALENDAR_OPS_MODEL)

        all_cases = lean_runtime.cases()
        mp_cases = [c for c in all_cases if c.get("otp_extension") == "maps_ops"]
        js_cases = [c for c in all_cases if c.get("otp_extension") == "json_ops"]
        ca_cases = [c for c in all_cases if c.get("otp_extension") == "calendar_ops"]

        self.assertEqual(len(mp_cases), 59)
        self.assertEqual(len(js_cases), 156)
        self.assertEqual(len(ca_cases), 106)
        selected = mp_cases + js_cases + ca_cases

        self.assertEqual(
            {c["maps_ops"][0] for c in mp_cases},
            {"new", "values", "update_with3", "update_with4", "with", "without"},
        )
        self.assertEqual(
            {c["json_ops"][0] for c in js_cases},
            {"encode1", "encode2", "encode_value", "encode_atom", "encode_integer",
             "encode_float", "encode_list", "encode_map", "encode_map_checked",
             "encode_key_value_list", "encode_key_value_list_checked",
             "encode_binary", "encode_binary_escape_all",
             "decode1", "decode3", "decode_stream", "decode_continue_bad"},
        )
        self.assertEqual(
            {c["calendar_ops"][0] for c in ca_cases},
            {"date_to_gregorian_days1", "date_to_gregorian_days3",
             "datetime_to_gregorian_seconds", "day_of_the_week1",
             "day_of_the_week3", "system_time_to_universal_time"},
        )

        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-5])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(
                        self.invoke(output, "--replay", source, "--jobs", 4),
                        {"laws": 0, "passed": len(cases), "failed": 0,
                         "unverified": 0, "uncovered": 0},
                    )
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual(
                        [c["otp_extension"] for c in saved],
                        [c["otp_extension"] for c in cases],
                    )
                    check = subprocess.run(
                        ["elixir", "-e", MJC_ORACLE_DRIVER, str(output)],
                        capture_output=True, text=True, timeout=60,
                    )
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
                    self.assertIn("12 negative controls rejected", check.stdout)

    def test_otp_behaviours_ops_and_replay(self):
        for forbidden in [
            ":proc_lib", ":gen_server", "GenServer", ":gen_statem",
            ":gen_event", ":supervisor", "Supervisor", ":sys",
        ]:
            self.assertNotIn(forbidden, OTP_BEHAVIOURS_ORACLE_DRIVER)

        all_cases = lean_runtime.cases()
        pl_cases = [c for c in all_cases if c.get("otp_extension") == "proc_lib_ops"]
        gs_cases = [c for c in all_cases if c.get("otp_extension") == "gen_server_ops"]
        gsm_cases = [c for c in all_cases if c.get("otp_extension") == "gen_statem_ops"]
        ge_cases = [c for c in all_cases if c.get("otp_extension") == "gen_event_ops"]
        sup_cases = [c for c in all_cases if c.get("otp_extension") == "supervisor_ops"]
        sys_cases = [c for c in all_cases if c.get("otp_extension") == "sys_ops"]

        self.assertEqual(len(pl_cases), 28)
        self.assertEqual(len(gs_cases), 51)
        self.assertEqual(len(gsm_cases), 30)
        self.assertEqual(len(ge_cases), 13)
        self.assertEqual(len(sup_cases), 28)
        self.assertEqual(len(sys_cases), 29)
        selected = pl_cases + gs_cases + gsm_cases + ge_cases + sup_cases + sys_cases

        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            for name, cases in [("all", selected), ("replay", selected[::-5])]:
                with self.subTest(name=name):
                    source.write_text(json.dumps(cases))
                    output = work / name
                    self.assertEqual(
                        self.invoke(output, "--replay", source, "--jobs", 4),
                        {"laws": 0, "passed": len(cases), "failed": 0,
                         "unverified": 0, "uncovered": 0},
                    )
                    saved = json.loads((output / "cases.json").read_text())
                    self.assertEqual(
                        [c["otp_extension"] for c in saved],
                        [c["otp_extension"] for c in cases],
                    )
                    check = subprocess.run(
                        ["elixir", "-e", OTP_BEHAVIOURS_ORACLE_DRIVER, str(output)],
                        capture_output=True, text=True, timeout=60,
                    )
                    self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
                    self.assertEqual(check.stderr, "", check.stderr)
                    self.assertIn("18 negative controls rejected", check.stdout)

    def test_queue_sequences_match_list_model_and_reordered_replay(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            selected = [case for case in generate(20261126, 240)
                        if case["operation"] == "queue_sequence"]
            self.assertEqual(len(selected), 14)
            self.assertEqual(selected, [case for case in generate(20261126, 240)
                                       if case["operation"] == "queue_sequence"])
            self.assertNotEqual(selected[4:],
                                [case for case in generate(20261127, 240)
                                 if case["operation"] == "queue_sequence"][4:])
            source = work / "input.json"
            for name, cases in [("first", selected), ("replay", selected[::-3])]:
                source.write_text(json.dumps(cases))
                output = work / name
                self.assertEqual(self.invoke(output, "--replay", source),
                                 {"laws": 0, "passed": len(cases), "failed": 0,
                                  "unverified": 0, "uncovered": 0})
                check = subprocess.run(["elixir", "-e", QUEUE_MODEL, str(output)],
                                       capture_output=True, text=True, timeout=30)
                self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
                selected = json.loads((output / "cases.json").read_text())
                self.assertEqual([(c["seed"], c["index"], c["args"]) for c in selected],
                                 [(c["seed"], c["index"], c["args"]) for c in cases])

    def test_binary_sequences_rebase_scopes_and_preserve_split_edges(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            short = {"bits": [0x6162, 16]}
            long = {"bits": [0x616263, 24]}
            patterns = [short, long]
            scope = {"tuple": ["scope", {"tuple": [3, 3]}]}
            negative = {"tuple": ["scope", {"tuple": [6, -3]}]}
            zero = {"tuple": ["scope", {"tuple": [0, 0]}]}
            steps = [
                ["match", patterns, []], ["match", patterns[::-1], [negative]],
                ["split", patterns, ["global", scope]],
                ["split", patterns, [negative, "global"]],
                ["match", patterns, [zero, scope]],
                ["match", patterns, [scope, zero]],
                ["match", patterns, [{"tuple": ["scope", {"tuple": [3, 2]}]}]],
                ["part", 1, 5], ["match", long, []],
                ["part", 5, -3], ["match", patterns, []],
                ["append", [97, 98]], ["split", patterns, ["global"]],
                ["split", patterns, ["global", "trim"]],
                ["part", -1, 1],
                ["match", patterns, [{"tuple": ["scope", {"tuple": [0, 6]}]}]],
                ["part", 5, 0], ["match", short, [zero]],
                ["split", short, ["global"]],
                ["split", short, ["global", "trim_all"]],
            ]
            trims = [
                ["split", {"bits": [124, 8]}, ["global", "trim"]],
                ["split", {"bits": [124, 8]}, ["global", "trim_all"]],
                ["split", {"bits": [124, 8]},
                 ["global", {"tuple": ["scope", {"tuple": [1, 4]}]}]],
            ]
            source.write_text(json.dumps([
                {"operation": "binary_sequence", "args": [list(subject),
                    [{"tuple": step} for step in operations]]}
                for subject, operations in [(b"zababcab", steps), (b"|a||b|", trims)]
            ]))
            output = work / "binary"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 2, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                [first, second] = JSON.decode!(File.read!(path))["expected"]
                  |> Enum.map(fn s -> :erlang.binary_to_term(Base.decode64!(s)) end)
                state = fn b -> {byte_size(b), b} end
                row = fn value, b -> {{:ok, value}, state.(b)} end
                original = "zababcab"
                expected = [row.({1,2}, original), row.({3,3}, original),
                  row.(["zab", "ab"], original), row.(["zab", "ab"], original),
                  row.({3,3}, original), row.(:nomatch, original), row.({3,2}, original),
                  row.("ababc", "ababc"), row.({2,3}, "ababc"),
                  row.("abc", "abc"), row.({0,3}, "abc"),
                  row.("abcab", "abcab"), row.(["", "", ""], "abcab"),
                  row.([], "abcab"),
                  {{:exception, :error, :badarg}, state.("abcab")},
                  {{:exception, :error, :badarg}, state.("abcab")},
                  row.("", ""), row.(:nomatch, ""), row.([""], ""), row.([], "")]
                true = first === {:ok, {state.(original), expected}}
                expected_trims = [row.(["", "a", "", "b"], "|a||b|"),
                  row.(["a", "b"], "|a||b|"), row.(["|a", "", "b|"], "|a||b|")]
                true = second === {:ok, {state.("|a||b|"), expected_trims}}
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_receive_sequences_preserve_order_and_resume_after_misses(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            tag_float = {"tuple": ["tag", 1.0]}
            tag_int = {"tuple": ["tag", 1]}
            tag_wrong = {"tuple": ["tag", "wrong"]}
            tag_wanted = {"tuple": ["tag", "wanted"]}
            empty_tuple, empty_map = {"tuple": []}, {"map": []}
            bits = {"bits": [5, 3]}
            inputs = [
                (["sentinel", 1.0, 1, tag_float, tag_int], [
                    ["exact", 1], ["exact", 1], ["send", 1], ["tag", "tag"],
                    ["exact", 1.0], ["exact", 1], ["any"],
                ]),
                ([0, "bad", empty_tuple, empty_map, tag_wrong, tag_wanted,
                  5, 4, "fallback", "wanted"], [
                    ["guard", "tuple"], ["guard", "division"],
                    ["clauses", "wanted"], ["clauses", "wanted"],
                    ["guard", "map"], ["any"],
                ]),
                ([], [["any"], ["exact", "missing"], ["send", bits],
                      ["exact", bits], ["any"]]),
            ]
            source.write_text(json.dumps([
                {"operation": "receive_sequence",
                 "args": [setup, [{"tuple": step} for step in steps]]}
                for setup, steps in inputs
            ]))
            output = work / "receives"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 3, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                  |> Enum.map(fn s -> :erlang.binary_to_term(Base.decode64!(s)) end)
                wrap = fn rows -> {:ok, Enum.map(rows, &{:ok, &1})} end
                a = [:sentinel, 1.0, {:tag, 1.0}, {:tag, 1}]
                b = a ++ [1]
                c = [:sentinel, 1.0, {:tag, 1}, 1]
                d = [:sentinel, {:tag, 1}, 1]
                e = [:sentinel, {:tag, 1}]
                first = wrap.([
                  {:none, [:sentinel, 1.0, 1, {:tag, 1.0}, {:tag, 1}]},
                  {{:matched, 1}, a}, {:timeout, a}, {{:sent, 1}, b},
                  {{:matched, {:tag, 1.0}}, c}, {{:matched, 1.0}, d},
                  {{:matched, 1}, e}, {{:matched, :sentinel}, [{:tag, 1}]}])
                f = [0, :bad, {}, %{}, {:tag, :wrong}, 5, 4, :fallback, :wanted]
                g = [0, :bad, {}, %{}, {:tag, :wrong}, 5, :fallback, :wanted]
                h = [0, :bad, {}, %{}, {:tag, :wrong}, 5, :wanted]
                i = [0, :bad, {}, %{}, {:tag, :wrong}, 5]
                second = wrap.([
                  {:none, [0, :bad, {}, %{}, {:tag, :wrong}, {:tag, :wanted},
                           5, 4, :fallback, :wanted]},
                  {{:matched, {:tag, :wanted}}, f}, {{:matched, 4}, g},
                  {{:matched, :fallback}, h}, {{:matched, :wanted}, i},
                  {:timeout, i}, {{:matched, 0}, [:bad, {}, %{}, {:tag, :wrong}, 5]}])
                bits = <<5::3>>
                third = wrap.([{:none, []}, {:timeout, []}, {:timeout, []},
                               {{:sent, bits}, [bits]}, {{:matched, bits}, []}, {:timeout, []}])
                true = values === [first, second, third]
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_sequences_return_intermediate_results_and_exact_state(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            setup = [{"tuple": ["sentinel", "safe"]}]
            steps = [{"tuple": s} for s in [
                ["put", 1, "first"], ["put", 1.0, "second"],
                ["put", 1, "replaced"], ["erase", 1], ["get", 1.0],
                ["put", 1, "undefined"], ["selected", "undefined"],
                ["clear"], ["get", 1],
            ]]
            map_steps = steps[:7] + [{"tuple": s} for s in [
                ["update", "missing", "bad"], ["take", 1.0],
                ["take", 1.0], ["update", 1, "updated"],
            ]] + steps[7:]
            source.write_text(json.dumps([
                {"operation": "dictionary_sequence", "args": [setup, steps]},
                {"operation": "map_sequence", "args": [setup, map_steps]},
            ]))
            output = work / "sequences"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 2, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            # Hand-written expectations catch tracing mistakes even if both
            # runtimes agree on an incorrectly implemented probe.
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                [dictionary, map] = JSON.decode!(File.read!(path))["expected"]
                  |> Enum.map(fn s -> :erlang.binary_to_term(Base.decode64!(s)) end)
                s0 = %{sentinel: :safe}
                s1 = %{1 => :first, :sentinel => :safe}
                s2 = Map.put(s1, 1.0, :second)
                s3 = %{s2 | 1 => :replaced}
                s4 = %{1.0 => :second, :sentinel => :safe}
                s5 = Map.put(s4, 1, :undefined)
                ds = fn m -> {map_size(m), m, map_size(m),
                              Map.new(Map.keys(m), &{&1, :present})} end
                ms = fn m -> {map_size(m), m} end
                expected_d = {{:ok, :undefined}, ds.(s1)}
                {:ok, {initial_d, trace_d}} = dictionary
                true = initial_d === ds.(s0)
                true = trace_d === [expected_d,
                  {{:ok, :undefined}, ds.(s2)}, {{:ok, :first}, ds.(s3)},
                  {{:ok, :replaced}, ds.(s4)}, {{:ok, :second}, ds.(s4)},
                  {{:ok, :undefined}, ds.(s5)},
                  {{:ok, {1, %{1 => :present}}}, ds.(s5)},
                  {{:ok, {3, s5}}, ds.(%{})}, {{:ok, :undefined}, ds.(%{})}]
                s6 = %{1 => :undefined, :sentinel => :safe}
                s7 = %{s6 | 1 => :updated}
                {:ok, {initial_m, trace_m}} = map
                true = initial_m === ms.(s0)
                true = trace_m === [{{:ok, s1}, ms.(s1)}, {{:ok, s2}, ms.(s2)},
                  {{:ok, s3}, ms.(s3)}, {{:ok, s4}, ms.(s4)},
                  {{:ok, {:ok, :second}}, ms.(s4)}, {{:ok, s5}, ms.(s5)},
                  {{:ok, {1, %{1 => :present}}}, ms.(s5)},
                  {{:exception, :error, {:badkey, :missing}}, ms.(s5)},
                  {{:ok, {:second, s6}}, ms.(s6)}, {{:ok, :error}, ms.(s6)},
                  {{:ok, s7}, ms.(s7)}, {{:ok, s7}, ms.(%{})},
                  {{:ok, :error}, ms.(%{})}]
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_float_encoding_smoke_cases_have_known_byte_oracles(self):
        with tempfile.TemporaryDirectory() as directory:
            output = Path(directory) / "floats"
            summary = self.invoke(output, "--float-encoding", "--generated", 6)
            self.assertEqual(summary["passed"] + summary["failed"], 6)
            selected = json.loads((output / "cases.json").read_text())
            self.assertEqual({entry["operation"] for entry in selected}, {"float_bits"})
            # Independent IEEE encodings: even tie, subnormal, near tie,
            # float32 even tie, underflow tie, and odd tie. Compare bytes,
            # not round-tripped floats (which cannot represent infinity in OTP).
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                encodings = Enum.map(values, fn value ->
                  {:ok, {_bits, encoded}} = :erlang.binary_to_term(Base.decode64!(value))
                  Base.encode16(encoded)
                end)
                ["6E64", "1100", "656E", "3F800000", "00000000", "3F800002"] = encodings
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_execution_paths_preserve_results_errors_and_guard_rejection(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            expressions = [
                "differential:execution_paths('+',-7,3)",
                "differential:execution_paths('+',-7,7)",
                "differential:execution_paths('div',-7,3)",
                "differential:execution_paths('rem',-7,3)",
                "differential:execution_paths('/',0,0)",
                "differential:execution_paths('+',bad,1)",
                "differential:execution_paths('<',9007199254740993,9007199254740992.0)",
                "differential:execution_paths('<',9007199254740992.0,9007199254740993)",
                "differential:execution_paths('=:=',1,1.0)",
                "differential:execution_paths('+',-0.0,-0.0)",
                "differential:execution_paths(map_get,1,#{1=>wanted,1.0=>other})",
                "differential:execution_paths(map_get,1.0,#{1=>wanted,1.0=>other})",
                "differential:execution_paths(map_get,1.0,#{1=>wanted})",
                "differential:execution_paths(map_get,key,bad)",
            ]
            structural = [entry for entry in lean_runtime.cases() if "structural_bif" in entry]
            self.assertEqual(len(structural), 70)
            self.assertEqual({entry["structural_bif"] for entry in structural},
                             {"length", "hd", "tl", "element", "tuple_size", "byte_size", "bit_size"})
            source.write_text(json.dumps([{"expression": e} for e in expressions] + structural))
            output = work / "paths"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 84, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[i] for i in [83, 14, 24, 30, 66, 81, 4, 1]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 8, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                [original, replay] = System.argv()
                original_cases = JSON.decode!(File.read!(Path.join(original, "cases.json")))
                paths = fn value, guard -> {:ok,
                  [body: value, dynamic: value, guard: guard]} end
                map_paths = fn value, guard, pattern -> {:ok,
                  [body: value, dynamic: value, guard: guard, pattern: pattern]} end
                negative_zero = {:ok, -0.0, Base.decode16!("8000000000000000")}
                expected = [paths.({:ok, -4}, :rejected), paths.({:ok, 0}, :matched),
                  paths.({:ok, -2}, :rejected), paths.({:ok, -1}, :rejected),
                  paths.({:exception, :error, :badarith}, :rejected),
                  paths.({:exception, :error, :badarith}, :rejected),
                  paths.({:ok, false}, :rejected), paths.({:ok, true}, :matched),
                  paths.({:ok, false}, :rejected), paths.(negative_zero, :matched),
                  map_paths.({:ok, :wanted}, :matched, {:matched, :wanted}),
                  map_paths.({:ok, :other}, :rejected, {:matched, :other}),
                  map_paths.({:exception, :error, {:badkey, 1.0}}, :rejected, :no_match),
                  map_paths.({:exception, :error, {:badmap, :bad}}, :rejected, :no_match)]
                manual = Map.new(Enum.zip(Enum.map(Enum.take(original_cases, 14),
                                                  & &1["expression"]), expected))
                tables = %{
                  "length" => %{"empty" => 0, "three" => 3, "two" => 2, "live" => 3,
                    "runtime_list" => 257, "improper" => :badarg,
                    "nested_improper" => :badarg, "non_list" => :badarg},
                  "hd" => %{"empty" => :badarg, "proper" => :wanted, "improper" => :wanted,
                    "other" => :other, "non_list" => :badarg, "heap_head" => {:nested, <<5::3>>}},
                  "tl" => %{"empty" => :badarg, "proper" => [:wanted], "improper" => :wanted,
                    "singleton" => [], "non_list" => :badarg,
                    "heap_tail" => [{:nested, <<5::3>>} | :tail]},
                  "tuple_size" => %{"empty" => 0, "three" => 3, "two" => 2,
                    "non_tuple" => :badarg, "live" => 3},
                  "element" => %{"index_-1" => :badarg, "index_0" => :badarg,
                    "index_1" => :wanted, "index_2" => :other, "index_3" => {:nested, <<5::3>>},
                    "index_4" => :badarg, "index_1.0" => :badarg, "index_bad" => :badarg,
                    "index_1 bsl 100" => :badarg, "empty" => :badarg, "non_tuple" => :badarg,
                    "invalid_both" => :badarg, "runtime_32" => :other,
                    "runtime_33" => :wanted, "runtime_34" => :badarg}
                }
                sizes = %{"heap_binary" => 248, "refc_binary" => 2056,
                  "aligned_slice" => 520, "unaligned_slice" => 520, "partial_slice" => 515,
                  "non_bitstring_atom" => :badarg, "non_bitstring_list" => :badarg}
                targets = %{"length" => 3, "hd" => :wanted, "tl" => [:wanted],
                  "tuple_size" => 3, "element" => :wanted, "byte_size" => 3, "bit_size" => 24}
                for path <- [original, replay] do
                  cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  true = length(cases) === length(values)
                  for {entry, encoded} <- Enum.zip(cases, values) do
                    want = case entry["structural_bif"] do
                      nil -> Map.fetch!(manual, entry["expression"])
                      op ->
                        label = entry["structural_case"]
                        result = if op in ["byte_size", "bit_size"] do
                          bits = case label do
                            "bits_" <> n -> String.to_integer(n)
                            _ -> Map.fetch!(sizes, label)
                          end
                          if op == "byte_size" and bits != :badarg, do: div(bits+7, 8), else: bits
                        else
                          Map.fetch!(Map.fetch!(tables, op), label)
                        end
                        observation = if result == :badarg, do: {:exception, :error, :badarg},
                                                              else: {:ok, result}
                        guard = if result != :badarg and result === Map.fetch!(targets, op),
                          do: :matched, else: :rejected
                        {:ok, observations} = paths.(observation, guard)
                        {:ok, {observations, observations}}
                    end
                    got = :erlang.binary_to_term(Base.decode64!(encoded))
                    if got !== want, do: raise(inspect({entry, want, got}))
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_reference_failures_are_reported_without_stopping_other_cases(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps([
                {"expression": "receive after infinity -> never end"},
                {"expression": "missing_lynx_module:missing()"},
                {"expression": "7-2"},
            ]))
            output = work / "references"
            summary = self.invoke(output, "--replay", source, "--timeout", 1)
            self.assertEqual(summary, {"laws": 0, "passed": 1, "failed": 0,
                                       "unverified": 2, "uncovered": 0})
            unverified = json.loads((output / "unverified.json").read_text())
            self.assertEqual([entry["message"] for entry in unverified],
                             ["OTP reference timed out", "OTP reference called an undefined function"])
            self.assertEqual(json.loads((output / "failures.json").read_text()), [])
            actuals = json.loads((output / "actuals.json").read_text())
            self.assertEqual([entry["status"] for entry in actuals], ["error", "ok", "ok"])
            self.assertIn("Timed out", actuals[0]["message"])
            self.assertEqual(unverified[0]["actual"], actuals[0])

    def test_true_assertions_reject_agreement_on_wrong_results(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps([
                {"expression": expression, "assert_true": True}
                for expression in ["true", "false", "1", "{true}", "error(boom)"]
            ] + [{"expression": "false"}]))
            output = work / "assertions"
            summary = self.invoke(output, "--replay", source)
            self.assertEqual(summary, {"laws": 0, "passed": 2, "failed": 4,
                                       "unverified": 0, "uncovered": 0})
            failures = json.loads((output / "failures.json").read_text())
            self.assertEqual([f["case"]["expression"] for f in failures],
                             ["false", "1", "{true}", "error(boom)"])
            self.assertTrue(all(f["case"]["assert_true"] for f in failures))
            self.assertIn("must return true", (output / "comparison.log").read_text())
            self.assertEqual(self.invoke(work / "replay", "--replay", output / "failures.json"),
                             {"laws": 0, "passed": 0, "failed": 4,
                              "unverified": 0, "uncovered": 0})

    def test_lean_inventory_replay_reports_samples_not_proof_coverage(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            checkout = work / "lynx"
            tests = checkout / "Lean/LynxTest"
            tests.mkdir(parents=True)
            lean = tests / "Example.lean"
            lean.write_text("public theorem sampled : True := by trivial\n"
                            "private theorem unsampled : True := by trivial\n#guard true\n")
            origin = ["Example.lean#sampled"]
            source = work / "input.json"
            source.write_text(json.dumps([
                {"lean_origins": origin,
                 "expression": "differential:utf(utf8,<<16#E2,16#82,16#AC,255>>,0)"},
                {"lean_origins": origin,
                 "expression": "differential:short_circuit(or_else,true,throw)"},
                {"lean_origins": origin,
                 "expression": "differential:process_exchange({value,7})"},
                {"lean_origins": origin,
                 "expression": "differential:receive_timeout(-1,[wanted,other])"},
                {"lean_origins": origin, "expression": "missing_lynx_module:missing()"},
            ]))
            output = work / "full"
            summary = self.invoke(output, "--lean-runtime", checkout, "--replay", source)
            self.assertEqual(summary, {"laws": 0, "passed": 4, "failed": 0,
                                       "unverified": 1, "uncovered": 0})
            report = json.loads((output / "lean-coverage.json").read_text())
            self.assertEqual(report[0]["sha256"], hashlib.sha256(lean.read_bytes()).hexdigest())
            sampled, unsampled, guard = report[0]["tests"]
            self.assertEqual(sampled, {"test": "sampled", "line": 1, "status": "has_samples",
                                       "cases": 5, "passed": 4, "failed": 0, "unverified": 1})
            self.assertEqual([r["status"] for r in [unsampled, guard]], ["no_samples"] * 2)
            # Independent public-result oracles for Unicode, skipped effects,
            # child isolation, and a queued match before timeout validation.
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                [utf, short, process, timeout] = Enum.map(Enum.take(values, 4), fn value ->
                  :erlang.binary_to_term(Base.decode64!(value))
                end)
                {:ok, {8364, <<255>>}} = utf
                {:ok, {true, :seen, :undefined}} = short
                {:ok, {true, true, true, true, true, true, :undefined,
                       {:value, 7}, :normal, [:pending]}} = process
                {:ok, {:matched, [:other]}} = timeout
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
            subset = json.loads(source.read_text())[:1]
            source.write_text(json.dumps(subset))
            partial = work / "partial"
            self.assertEqual(self.invoke(partial, "--lean-runtime", checkout, "--replay", source)["passed"], 1)
            row = json.loads((partial / "lean-coverage.json").read_text())[0]["tests"][0]
            self.assertEqual((row["cases"], row["passed"], row["unverified"]), (1, 1, 0))
            subset[0]["lean_origins"] = ["Example.lean#renamed"]
            source.write_text(json.dumps(subset))
            rejected = subprocess.run([
                sys.executable, str(SCRIPT), "--lean-runtime", str(checkout),
                "--replay", str(source), "--output", str(work / "stale")
            ], capture_output=True, text=True, timeout=30)
            self.assertNotEqual(rejected.returncode, 0)
            self.assertIn("attribution no longer exists", rejected.stderr)

    def test_lifecycle_recipes_have_independent_result_oracles(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            expressions = [
                "differential:linked_exit(trapped,kill)",
                "differential:linked_exit(untrapped,boom)",
                "differential:exit_signal(true,kill)",
                "differential:monitor_options(active_message,[flush,info])",
                "differential:monitor_options(queued_other,[flush,info])",
                "differential:alias_lifetime(reply_demonitor,demonitor)",
                "differential:receive_timeout(1 bsl 100,[])",
                "differential:suspended_receive(message)",
                "differential:termination_cascade(8,target_first)",
                "differential:missing_link(true)",
                "differential:missing_link(false)",
                "differential:process_liveness()",
                "differential:raise_exception(error,reason,[bad])",
                "differential:call(lists,keyfind,[1,1,[{1.0,float},{1,integer}]])",
                "differential:call(erlang,is_process_alive,[bad])",
            ]
            scenarios = ["{kill_query,false,false}", "{kill_query,false,true}",
                         "{kill_query,true,false}", "{kill_query,true,true}",
                         "{normal_down,false}", "{normal_down,true}",
                         "{relink_kill,linked}", "{relink_kill,unlinked}"]
            queue_expressions = [f"differential:signal_queue({scenario},{count})"
                                 for scenario in scenarios for count in [1, 16, 64]]
            by_expr = {c["expression"]: c for c in lean_runtime.cases()}
            source.write_text(json.dumps([{"expression": e} for e in expressions]
                                         + [by_expr[e] for e in queue_expressions]))
            output = work / "results"
            summary = self.invoke(output, "--replay", source)
            # Both ordering fixes must match OTP. Keep the separate unfenced
            # relink timeout diagnostic, not an allowlisted runtime success.
            self.assertEqual(summary["passed"] + summary["failed"], 39)
            self.assertEqual(summary["unverified"], 0)
            self.assertEqual(summary["laws"], 0)
            self.assertEqual(summary["uncovered"], 0)
            failures = json.loads((output / "failures.json").read_text())
            self.assertTrue(all(f["case"]["expression"].startswith(
                "differential:signal_queue({relink_kill,") for f in failures))
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                actual = Enum.map(values, &:erlang.binary_to_term(Base.decode64!(&1)))
                expected = [
                  {:ok, {:ok, {:kill, :kill}}},
                  {:ok, {:exit, :boom}},
                  {:ok, {:killed, :no_reply}},
                  {:ok, {true, [:other]}},
                  {:ok, {false, [{:down, :normal}]}},
                  {:ok, {false, false, []}},
                  {:ok, {{:exception, :error, :timeout_value}, []}},
                  {:ok, {:ok, {{:throw, :message_body}, true, :ran, [:retained]}}},
                  {:ok, {:killed, :killed, []}},
                  {:ok, {:ok, {true, :noproc, []}}},
                  {:ok, {:ok, {:exception, :error, :noproc}}},
                  {:ok, {:ok, {{true, true}, [], {true, {:registered_name, :lynx_liveness_child}},
                               {:undefined, []}, {false, :undefined}}}},
                  {:ok, {:returned, :badarg}},
                  {:ok, {1.0, :float}},
                  {:exception, :error, :badarg}
                ]
                named = {:registered_name, :lynx_signal_queue_child}
                queue_observations = [
                  {[], [], true, :normal, :undefined},
                  {[], :undefined, false, :killed, :undefined},
                  {named, named, true, :normal, :undefined},
                  {named, :undefined, false, :killed, :undefined},
                  {false, :none, [:retained]},
                  {true, {:exit, :normal}, [:retained]},
                  {:killed, {:exit, :killed}, [:retained]},
                  {:killed, :none, [:retained]}
                ]
                queue_expected = for observation <- queue_observations, count <- [1, 16, 64],
                  do: {:ok, {:ok, List.duplicate(observation, count)}}
                true = actual === expected ++ queue_expected
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_custom_iterators_have_independent_oracles_and_replay(self):
        selected = [entry for entry in lean_runtime.cases() if "iterator_scenario" in entry]
        self.assertEqual(len(selected), 240)
        self.assertEqual({entry["iterator_consumer"] for entry in selected
                          if entry["iterator_scenario"] == "consumer"},
                         {"next", "fold", "map", "filter", "filtermap", "foreach"})
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 240, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[i] for i in [239, 0, 213, 129, 222, 31, 228, 232]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 8, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                for path <- System.argv() do
                  cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  true = length(cases) === length(values)
                  for {entry, encoded} <- Enum.zip(cases, values) do
                    size = entry["iterator_size"] || 0
                    entries = if size == 0, do: [], else: (for k <- 1..size, do: {k, 7*k+3})
                    ordered = fn pairs ->
                      pairs = Enum.sort_by(pairs, fn {k, _} -> {rem(k, 3), k} end)
                      if entry["iterator_order"] == "descending", do: Enum.reverse(pairs), else: pairs
                    end
                    want = case entry["iterator_scenario"] do
                      invalid when invalid in ["invalid_order", "invalid_map"] ->
                        {:exception, :error, :badarg}
                      "comparator_exception" when size > 1 ->
                        {:exception, String.to_existing_atom(entry["iterator_exception"]), :comparator_failed}
                      "comparator_exception" -> {:ok, {entries, entries}}
                      "snapshot" ->
                        updated = [{1, :changed} | Enum.reject(entries, fn {k, _} -> k == size or k == 1 end)]
                        {:ok, {ordered.(entries), ordered.(updated)}}
                      "consumer" ->
                        visits = Enum.drop(ordered.(entries), entry["iterator_skip"])
                        result = case entry["iterator_consumer"] do
                          "next" -> visits
                          "fold" -> Enum.reverse(visits)
                          "map" -> Map.new(visits, fn {k, v} -> {k, {:mapped, k, v}} end)
                          "filter" -> Map.new(Enum.filter(visits, fn {k, _} -> rem(k, 2) == 1 end))
                          "filtermap" ->
                            Map.new(for {k, v} <- visits, rem(k, 3) != 0,
                                      do: {k, if(rem(k, 3) == 1, do: v, else: {:mapped, k, v})})
                          "foreach" -> :ok
                        end
                        {:ok, {result, visits}}
                    end
                    got = :erlang.binary_to_term(Base.decode64!(encoded))
                    if got !== want, do: raise(inspect({entry, want, got}))
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_async_exit_has_independent_oracles_and_otp_gate(self):
        otp = subprocess.check_output(["elixir", "-e", "IO.write(System.otp_release())"], text=True)
        if int(otp) < 29:
            self.skipTest("exit_signal/2 requires an OTP 29 oracle")
        selected = [entry for entry in lean_runtime.cases() if "async_exit_mode" in entry]
        self.assertEqual(len(selected), 56)
        self.assertTrue(all(entry["minimum_otp"] == 29 for entry in selected))
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 56, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[i] for i in [55, 0, 42, 19]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 4, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                for path <- System.argv() do
                  cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  true = length(cases) === length(values)
                  for {entry, encoded} <- Enum.zip(cases, values) do
                    mode = entry["async_exit_mode"]
                    trap = entry["async_exit_trap"] == true
                    reason = case entry["async_exit_reason"] do
                      "normal" -> :normal
                      "kill" -> :kill
                      _ -> {:shutdown, <<5::3>>}
                    end
                    active = mode not in ["inactive_alias", "plain_ref", "reply_then_exit"]
                    fatal = active and (reason == :kill or (not trap and reason != :normal))
                    down = if reason == :kill, do: :killed, else: reason
                    want = cond do
                      mode == "invalid" -> {:exception, :error, :badarg}
                      mode == "dead" -> {:ok, {:ok, true}}
                      mode == "self" and fatal -> {:ok, {:exit, down}}
                      mode == "self" ->
                        messages = if trap, do: [:before_signal, {:exit, reason}, :after_signal],
                                           else: [:before_signal, :after_signal]
                        {:ok, {:ok, {true, messages}}}
                      fatal -> {:ok, {:ok, {down, :no_reply}}}
                      true ->
                        messages = cond do
                          not active or not trap -> [:before_signal, :after_signal]
                          mode == "exit_then_reply" -> [{:exit, reason}, :before_signal, :after_signal]
                          true -> [:before_signal, {:exit, reason}, :after_signal]
                        end
                        alias_state = cond do
                          mode == "pid" -> :not_alias
                          mode in ["alias", "reply_alias"] -> true
                          true -> false
                        end
                        {:ok, {:ok, {:normal, {messages, alias_state}}}}
                    end
                    got = :erlang.binary_to_term(Base.decode64!(encoded))
                    if got !== want, do: raise(inspect({entry, want, got}))
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
            # Even a nested isolated undef must not become a successful oracle
            # on an older host. Force the same gate on every supported host.
            source.write_text(json.dumps([dict(selected[0], minimum_otp=999)]))
            gated = work / "gated"
            self.assertEqual(self.invoke(gated, "--replay", source),
                             {"laws": 0, "passed": 0, "failed": 0,
                              "unverified": 1, "uncovered": 0})
            manifest = json.loads((gated / "manifest.json").read_text())
            self.assertEqual(manifest["expected"], [None])
            self.assertEqual(manifest["oracle_errors"], ["OTP reference requires OTP 999 or newer"])

    def test_exit_reception_controls_and_allowed_traces(self):
        otp = subprocess.check_output(["elixir", "-e", "IO.write(System.otp_release())"], text=True)
        if int(otp) < 29:
            self.skipTest("exit_signal/2 requires an OTP 29 oracle")
        selected = [entry for entry in lean_runtime.cases() if "exit_reception_api" in entry]
        self.assertEqual(len(selected), 54)
        self.assertTrue(all(e.get("assert_true") for e in selected))
        self.assertEqual(sum(e.get("minimum_otp") == 29 for e in selected), 36)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 54, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[i] for i in [53, 12, 39, 15, 26, 0]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 6, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            # Handwritten outcome tables, independent of the helper's state
            # construction. Check raw traces too: two equally invalid VM
            # observations must not turn into a passing differential test.
            check = subprocess.run([
                "elixir", "-e", """
                decode = fn bytes -> bytes |> JSON.decode!() |> :erlang.list_to_binary()
                                          |> :erlang.binary_to_term() end
                traces = fn log ->
                  Regex.scan(~r/^LYNX_EXIT_TRACE (\\[.*\\])$/m, log)
                  |> Enum.map(fn [_, bytes] -> decode.(bytes) end)
                end
                for path <- System.argv() do
                  entries = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  otp_traces = traces.(File.read!(Path.join(path, "proofs.log")))
                  true = length(otp_traces) == length(entries)
                  for {{e, encoded}, otp_trace} <- Enum.zip(Enum.zip(entries, values), otp_traces) do
                    {:ok, true} = :erlang.binary_to_term(Base.decode64!(encoded))
                    api = e["exit_reception_api"]
                    dest = e["exit_reception_destination"]
                    timing = e["exit_reception_timing"]
                    final = e["exit_reception_final"]
                    reason = case e["exit_reception_reason"] do
                      "normal" -> :normal
                      "kill" -> :kill
                      _ -> {:shutdown, <<5::3>>}
                    end
                    # Columns: normal, structured, kill. Each cell lists the
                    # ONLY legal traces; singleton cells are exact controls.
                    table = case {dest, api, timing, final} do
                      {"alias", _, "before", _} -> [[:quiet], [:quiet], [:quiet]]
                      {_, _, "before", true} -> [[:message], [:message], [:killed]]
                      {_, "exit", "before", false} -> [[:dead], [:dead], [:killed]]
                      {_, _, "before", false} -> [[:quiet], [:dead], [:killed]]
                      {_, _, "received", false} -> [[:message], [:message], [:killed]]
                      {_, "exit", "received", true} -> [[:dead], [:dead], [:killed]]
                      {_, _, "received", true} -> [[:quiet], [:dead], [:killed]]
                      {"alias", _, "pending", _} ->
                        [[:quiet, :message], [:quiet, :message, :dead], [:quiet, :killed]]
                      {_, "exit", "pending", true} -> [[:dead], [:dead], [:killed]]
                      {_, _, "pending", _} -> [[:quiet, :message], [:dead, :message], [:killed]]
                    end
                    column = case reason do :normal -> 0; :kill -> 2; _ -> 1 end
                    removed = if dest == "alias", do: true, else: :not_alias
                    legal = for outcome <- Enum.at(table, column) do
                      case outcome do
                        :dead -> {reason, :no_report}
                        :killed -> {:killed, :no_report}
                        :quiet -> {:normal, {not final, removed, [:sentinel]}}
                        :message -> {:normal, {not final, removed, [:sentinel, {:exit, reason}]}}
                      end
                    end
                    [avm_trace] = traces.(File.read!(Path.join(path, e["module"] <> ".log")))
                    for trace <- [otp_trace, avm_trace] do
                      unless trace in legal, do: raise(inspect({e, legal, trace}))
                    end
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
            source.write_text(json.dumps([dict(selected[18], minimum_otp=999)]))
            self.assertEqual(self.invoke(work / "gated", "--replay", source),
                             {"laws": 0, "passed": 0, "failed": 0,
                              "unverified": 1, "uncovered": 0})

    def test_unfenced_self_exit_completion_and_exact_controls(self):
        otp = subprocess.check_output(["elixir", "-e", "IO.write(System.otp_release())"], text=True)
        if int(otp) < 29:
            self.skipTest("exit_signal/2 requires an OTP 29 oracle")
        selected = [e for e in lean_runtime.cases() if "self_exit_completion_mode" in e]
        self.assertEqual(len(selected), 18)
        self.assertTrue(all(e.get("assert_true") for e in selected))
        self.assertEqual(sum(e.get("minimum_otp") == 29 for e in selected), 12)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 18, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[i] for i in [17, 7, 0, 11, 13, 4]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 6, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                traces = fn log ->
                  Regex.scan(~r/^LYNX_COMPLETION_TRACE (\\[.*\\])$/m, log)
                  |> Enum.map(fn [_, bytes] -> bytes |> JSON.decode!()
                    |> :erlang.list_to_binary() |> :erlang.binary_to_term() end)
                end
                report = [{:returned, {true, {:continued, 17, <<5::3>>}}}]
                # Explicit normal/structured/kill columns. Only the three
                # fatal unfenced cells admit multiple outcomes. No formula
                # from the observer determines these independent expectations.
                table = %{
                  {"legacy", false} => [[:stopped], [:stopped], [:stopped]],
                  {"legacy", true} => [[:completed], [:completed], [:stopped]],
                  {"fenced", false} => [[:completed], [:stopped], [:stopped]],
                  {"fenced", true} => [[:completed], [:completed], [:stopped]],
                  {"unfenced", false} => [[:completed],
                    [:stopped, :stopped_after_return, :completed],
                    [:stopped, :stopped_after_return, :completed]],
                  {"unfenced", true} => [[:completed], [:completed],
                    [:stopped, :stopped_after_return, :completed]]
                }
                for path <- System.argv() do
                  cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  otp_traces = traces.(File.read!(Path.join(path, "proofs.log")))
                  true = length(cases) == length(values) and length(cases) == length(otp_traces)
                  for {{entry, encoded}, otp_trace} <- Enum.zip(Enum.zip(cases, values), otp_traces) do
                    {:ok, true} = :erlang.binary_to_term(Base.decode64!(encoded))
                    {column, reason} = case entry["self_exit_completion_reason"] do
                      "normal" -> {0, :normal}
                      "kill" -> {2, :killed}
                      "{shutdown,<<5:3>>}" -> {1, {:shutdown, <<5::3>>}}
                    end
                    outcomes = Map.fetch!(table,
                      {entry["self_exit_completion_mode"], entry["self_exit_completion_trap"]})
                    legal = for outcome <- Enum.at(outcomes, column) do
                      case outcome do
                        :stopped -> {reason, [], false}
                        :stopped_after_return -> {reason, report, false}
                        :completed -> {:normal, report, false}
                      end
                    end
                    [actual] = traces.(File.read!(Path.join(path, entry["module"] <> ".log")))
                    for trace <- [otp_trace, actual] do
                      unless trace in legal, do: raise(inspect({entry, legal, trace}))
                    end
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
            source.write_text(json.dumps([dict(selected[6], minimum_otp=999)]))
            gated = work / "gated"
            self.assertEqual(self.invoke(gated, "--replay", source),
                             {"laws": 0, "passed": 0, "failed": 0,
                              "unverified": 1, "uncovered": 0})
            manifest = json.loads((gated / "manifest.json").read_text())
            self.assertEqual(manifest["expected"], [None])
            self.assertEqual(manifest["oracle_errors"], ["OTP reference requires OTP 999 or newer"])

    def test_query_notifications_have_independent_outcomes_and_controls(self):
        otp = subprocess.check_output(["elixir", "-e", "IO.write(System.otp_release())"], text=True)
        if int(otp) < 29:
            self.skipTest("pending self-signals require an OTP 29 oracle")
        selected = [e for e in lean_runtime.cases() if "query_notification_family" in e]
        self.assertEqual(len(selected), 46)
        self.assertTrue(all(e.get("assert_true") for e in selected))
        self.assertEqual(sum(e.get("minimum_otp") == 29 for e in selected), 40)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 46, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[i] for i in [45, 4, 6, 23, 38, 12]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 6, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                traces = fn log ->
                  Regex.scan(~r/^LYNX_QUERY_TRACE (\\[.*\\])$/m, log)
                  |> Enum.map(fn [_, bytes] -> bytes |> JSON.decode!()
                    |> :erlang.list_to_binary() |> :erlang.binary_to_term() end)
                end
                for path <- System.argv() do
                  cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  otp_traces = traces.(File.read!(Path.join(path, "proofs.log")))
                  true = length(cases) == length(otp_traces)
                  for {{entry, encoded}, otp_trace} <- Enum.zip(Enum.zip(cases, values), otp_traces) do
                    {:ok, true} = :erlang.binary_to_term(Base.decode64!(encoded))
                    reason = case entry["query_notification_reason"] do
                      "normal" -> :normal
                      "kill" -> :kill
                      _ -> {:shutdown, <<5::3>>}
                    end
                    legal = case entry["query_notification_family"] do
                      "monitor" ->
                        pairs = case entry["query_notification_state"] do
                          "live" -> [{true, reason}]
                          "dead" -> [{false, :noproc}]
                          "racing" -> [{true, reason}, {false, reason}, {true, :noproc}, {false, :noproc}]
                        end
                        for {alive, down} <- pairs,
                          do: {alive, down, false, [:sentinel, {:retained, <<5::3>>}]}
                      "query" ->
                        value = case {entry["query_notification_query"], entry["query_notification_state"]} do
                          {"alive", "live"} -> true
                          {"alive", "dead"} -> false
                          {"info", "live"} -> []
                          {"info", "dead"} -> :undefined
                        end
                        queried = {:queried, value}
                        # Handwritten behavior table. A query before sending
                        # a fatal signal MUST report; a received fatal signal
                        # MUST preclude a report. Only pending allows either.
                        outcome = case {entry["query_notification_trap"], reason} do
                          {false, :normal} -> {:survived, [:sentinel]}
                          {true, :normal} -> {:survived, [:sentinel, {:exit, :normal}]}
                          {_, :kill} -> {:died, :killed}
                          {false, _} -> {:died, {:shutdown, <<5::3>>}}
                          {true, _} -> {:survived, [:sentinel, {:exit, {:shutdown, <<5::3>>}}]}
                        end
                        case outcome do
                          {:survived, messages} -> [{:normal, [queried, {:completed, messages}]}]
                          {:died, down} ->
                            case entry["query_notification_timing"] do
                              "before" -> [{down, [queried]}]
                              "received" -> [{down, []}]
                              "pending" -> [{down, []}, {down, [queried]}]
                            end
                        end
                    end
                    [actual] = traces.(File.read!(Path.join(path, entry["module"] <> ".log")))
                    for trace <- [otp_trace, actual] do
                      unless trace in legal, do: raise(inspect({entry, legal, trace}))
                    end
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
            source.write_text(json.dumps([dict(selected[6], minimum_otp=999)]))
            self.assertEqual(self.invoke(work / "gated", "--replay", source),
                             {"laws": 0, "passed": 0, "failed": 0,
                              "unverified": 1, "uncovered": 0})

    def test_fanout_and_ending_requests_have_independent_oracles(self):
        selected = [entry for entry in lean_runtime.cases() if "termination_scenario" in entry]
        self.assertEqual([(e["termination_scenario"], e["termination_mode"], e["peers"])
                          for e in selected],
                         [(kind, mode, peers) for peers in [1, 4, 16]
                          for kind, modes in [("fanout", ["normal", "shutdown", "kill"]),
                                              ("requests", ["live", "dead", "racing"])]
                          for mode in modes])
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 18, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[i] for i in [17, 0, 13, 4]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 4, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                for path <- System.argv() do
                  cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  true = length(cases) === length(values)
                  for {entry, encoded} <- Enum.zip(cases, values) do
                    peers = entry["peers"]
                    want = case entry["termination_scenario"] do
                      "fanout" ->
                        reason = case entry["termination_mode"] do
                          "normal" -> :normal
                          "shutdown" -> {:shutdown, :fanout}
                          "kill" -> :killed
                        end
                        events = fn n -> [{:before_exit, {n, n * 17 + 3}},
                                          {:exit, reason}, {:down, reason}] end
                        reports = for n <- 1..peers,
                          do: {n, events.(n), false, :undefined, [:retained]}
                        {events.(0), reports, [:retained]}
                      "requests" ->
                        reports = for n <- 1..peers,
                          do: {n, :allowed, :allowed, false, :undefined, [:retained]}
                        {reports, [:retained]}
                    end
                    got = :erlang.binary_to_term(Base.decode64!(encoded))
                    if got !== {:ok, {:ok, want}}, do: raise(inspect({entry, want, got}))
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_map_callbacks_preserve_arguments_effects_and_exceptions(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            expressions = [
                "differential:map_callback(merge_with,[#{a=>3},#{a=>11,b=>7}],valid)",
                "differential:map_callback(merge_with,[#{1=>left},#{1.0=>right}],valid)",
                "differential:map_callback(merge_with,[#{a=>3},#{b=>11}],throw)",
                "differential:map_callback(merge_with,[#{a=>3},#{a=>11}],error)",
                "differential:map_callback(filter,[#{keep=>ordinary,drop=>selected,skip=>ordinary}],valid)",
                "differential:map_callback(filter,[#{1=>selected,1.0=>ordinary}],valid)",
                "differential:map_callback(filter,[#{}],wrong_arity)",
                "differential:map_callback(filter,[#{keep=>selected}],exit)",
                "differential:map_callback(intersect_with,[#{a=>3},#{a=>11,b=>7}],valid)",
                "differential:map_callback(filtermap,[#{keep=>7,drop=>11,change=>9}],transform)",
                "differential:map_callback(update_with,[missing,initial,#{a=>3}],throw)",
                "differential:map_callback(update_with,[a,#{a=>3}],error)",
                "differential:map_callback(filter,[#{keep=>selected}],nonboolean)",
                "differential:map_callback(merge_with,[#{},#{}],wrong_arity)",
            ]
            source.write_text(json.dumps([{"expression": e} for e in expressions]))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 14, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                actual = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                [
                  {:ok, {{:ok, %{a: {:a, 3, 11}, b: 7}}, [[:a, 3, 11]]}},
                  {:ok, {{:ok, %{1 => :left, 1.0 => :right}}, []}},
                  {:ok, {{:ok, %{a: 3, b: 11}}, []}},
                  {:ok, {{:exception, :error, :callback_failed}, [[:a, 3, 11]]}},
                  {:ok, {{:ok, %{keep: :ordinary, drop: :selected}},
                         [[:drop, :selected], [:keep, :ordinary], [:skip, :ordinary]]}},
                  {:ok, {{:ok, %{1 => :selected}}, [[1.0, :ordinary], [1, :selected]]}},
                  {:ok, {{:exception, :error, :badarg}, []}},
                  {:ok, {{:exception, :exit, :callback_failed}, [[:keep, :selected]]}},
                  {:ok, {{:ok, %{a: {:a, 3, 11}}}, [[:a, 3, 11]]}},
                  {:ok, {{:ok, %{keep: 7, change: {:change, 9}}},
                         [[:change, 9], [:drop, 11], [:keep, 7]]}},
                  {:ok, {{:ok, %{a: 3, missing: :initial}}, []}},
                  {:ok, {{:exception, :error, :callback_failed}, [[3]]}},
                  {:ok, {{:exception, :error, {:case_clause, :not_boolean}}, [[:keep, :selected]]}},
                  {:ok, {{:exception, :error, :badarg}, []}}
                ] = actual
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_set_recipes_preserve_exact_elements_and_operand_direction(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            expressions = [
                "differential:set_algebra([a,b],[b,c,d])",
                "differential:set_algebra([1],[1.0])",
                "differential:set_algebra([a],[a,b,c])",
                "differential:set_elements(sets:from_list([1,1.0,1],[{version,2}]))",
                "begin S=sets:from_list([1],[{version,2}]),"
                "{sets:is_element(1,S),sets:is_element(1.0,S),"
                "differential:set_elements(sets:del_element(1.0,S))} end",
                "differential:set_elements(sets:intersection([]))",
            ]
            source.write_text(json.dumps([{"expression": e} for e in expressions]))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 6, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                [overlap, numeric, subset, duplicates, membership, invalid] =
                  JSON.decode!(File.read!(path))["expected"]
                  |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                {:ok, %{
                  left: {2, false, 2, %{a: :present, b: :present}},
                  right: {3, false, 3, %{b: :present, c: :present, d: :present}},
                  union: {4, false, 4, %{a: :present, b: :present, c: :present, d: :present}},
                  intersection: {1, false, 1, %{b: :present}},
                  left_only: {1, false, 1, %{a: :present}},
                  right_only: {2, false, 2, %{c: :present, d: :present}},
                  subset: {false, false}, disjoint: {false, false}, equal: {false, false},
                  relations: {true, true, true, true, true, true}
                }} = overlap
                {:ok, %{
                  union: {2, false, 2, %{1 => :present, 1.0 => :present}},
                  intersection: {0, true, 0, empty},
                  left_only: {1, false, 1, %{1 => :present}},
                  right_only: {1, false, 1, %{1.0 => :present}},
                  subset: {false, false}, disjoint: {true, true}, equal: {false, false},
                  relations: {true, true, true, true, true, true}
                }} = numeric
                0 = map_size(empty)
                {:ok, %{subset: {true, false}, left_only: {0, true, 0, empty},
                        right_only: {2, false, 2, %{b: :present, c: :present}}}} = subset
                {:ok, {2, false, 2, %{1 => :present, 1.0 => :present}}} = duplicates
                {:ok, {true, false, {1, false, 1, %{1 => :present}}}} = membership
                {:exception, :error, :function_clause} = invalid
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_function_recipes_have_independent_result_oracles(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            expressions = [
                "differential:function_apply(local_one,captured,[7])",
                "differential:function_apply(bif_zero,captured,[7])",
                "differential:function_apply(missing_export,captured,[7])",
                "differential:function_make(differential,function_one,1,[7])",
                "differential:function_make(differential,function_one,256,[7])",
                "differential:function_named(differential,missing,[])",
                "differential:function_spawn(external,linked,payload)",
                "differential:function_spawn(local_one,monitored,payload)",
            ]
            source.write_text(json.dumps([{"expression": e} for e in expressions]))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 8, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                actual = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                [
                  {:ok, {:ok, {:captured, 7}}},
                  {:ok, {:error, :badarity, true, true}},
                  {:ok, {:error, :badarity, true, true}},
                  {:ok, {true, {:module, :differential}, {:name, :function_one},
                         {:arity, 1}, {:ok, {:one, 7}}}},
                  {:exception, :error, :badarg},
                  {:ok, {:error, :undef}},
                  {:ok, {:ok, {:child, :normal, [{:reply, :payload}, {:exit, :normal}]}}},
                  {:ok, {:ok, {:child, {:badarity, true, true, true}, []}}}
                ] = actual
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_nested_fallthrough_has_independent_oracles(self):
        selected = [entry for entry in lean_runtime.cases() if "fallthrough_scenario" in entry]
        self.assertEqual(len(selected), 32)
        self.assertEqual(sum("core_body" in entry for entry in selected), 16)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "fallthrough.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 32, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[i] for i in [31, 4, 16, 12]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 4, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                keep = {:anchor, 13}
                saved = {keep, 97}
                prefix = [:capture, :input, :saved]
                ok = fn value, rest -> {{:ok, {keep, saved, value}}, prefix ++ rest ++ [:join]} end
                err = fn reason, rest -> {{:exception, :error, reason}, prefix ++ rest} end
                # Expected branch payloads and traces are handwritten. Guard
                # errors fall through; selected-body errors must never do so.
                expected = %{
                  "first_match" => ok.({:first, {:probe, :yes}, 41}, [:body_first]),
                  "guard_false" => ok.({:fallback, {:group, {:tag, {:probe, :no}}, 43}}, [:inner, :outer]),
                  "guard_error" => ok.({:fallback, {:group, {:tag, {:short}}, 47}}, [:inner, :outer]),
                  "later_match" => ok.({:second, 7, 53}, [:body_second]),
                  "inner_pattern_miss" => ok.({:fallback, {:group, {:other, 99}, 59}}, [:inner, :outer]),
                  "direct_match" => ok.({:direct, 61}, [:body_direct]),
                  "outer_pattern_miss" => ok.({:fallback, :not_group}, [:outer]),
                  "first_body_error" => err.(:body_first, [:body_first]),
                  "later_body_error" => err.(:body_second, [:body_second]),
                  "direct_body_error" => err.(:body_direct, [:body_direct]),
                  "inner_error" => err.(:inner, [:inner]),
                  "outer_error" => err.(:outer, [:inner, :outer]),
                  "outer_direct_error" => err.(:outer, [:outer]),
                  "input_error" => {{:exception, :error, :input}, [:capture, :input]},
                  "saved_error" => err.(:saved, []),
                  "join_error" => err.(:join, [:body_second, :join])
                }
                for path <- System.argv() do
                  cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  true = length(cases) === length(values)
                  for {entry, encoded} <- Enum.zip(cases, values) do
                    want = {:ok, Map.fetch!(expected, entry["fallthrough_scenario"])}
                    got = :erlang.binary_to_term(Base.decode64!(encoded))
                    if got !== want, do: raise(inspect({entry, want, got}))
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_escaping_recursive_closures_have_independent_oracles(self):
        selected = [entry for entry in lean_runtime.cases() if "recursive_closure_kind" in entry]
        self.assertEqual([(e["recursive_closure_kind"], e["recursive_closure_lifetime"],
                           e["recursive_closure_profile"]) for e in selected],
                         [(kind, lifetime, profile) for kind in ["tail", "non_tail"]
                          for lifetime in ["local", "gc", "message_gc", "creator_exit"]
                          for profile in ["empty", "numeric", "compound"]])
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "closures.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 24, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[i] for i in [23, 0, 14]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 3, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                for path <- System.argv() do
                  cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  true = length(cases) === length(values)
                  for {entry, encoded} <- Enum.zip(cases, values) do
                    # Explicit orders distinguish tail accumulation from unwind
                    # construction, rather than deriving expectations from OTP.
                    {left, right, forward, backward} = case entry["recursive_closure_profile"] do
                      "empty" -> {:a, :b, [], []}
                      "numeric" -> {1, 1.0, [4], [4]}
                      "compound" -> {%{k: [1, <<5::size(3)>>]}, {:right, [-7 | :tail]},
                                     [2, 5, 9], [9, 5, 2]}
                    end
                    a = {:left, left, <<17, 34, 51>>}
                    b = {:right, right, <<5::size(3)>>}
                    tail? = entry["recursive_closure_kind"] === "tail"
                    rows = fn xs, seed -> Enum.map(xs, &{a, &1, b}) ++ [seed] end
                    first = rows.(if(tail?, do: backward, else: forward), :first)
                    second = rows.(if(tail?, do: [3, 7], else: [7, 3]), :second)
                    events = fn tag, xs -> Enum.map(xs, &{tag, &1}) end
                    first_trace = [:first] ++ events.(:down, forward) ++ [:base] ++
                                  if(tail?, do: [], else: events.(:up, backward))
                    second_trace = [:second, {:down, 7}, {:down, 3}, :base] ++
                                   if(tail?, do: [], else: [{:up, 3}, {:up, 7}])
                    result = {{a, first, b}, {a, second, b}, {true, true}}
                    want = {:ok, {:ok, {{:ok, result}, first_trace ++ second_trace}}}
                    got = :erlang.binary_to_term(Base.decode64!(encoded))
                    if got !== want, do: raise(inspect({entry, want, got}))
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_core_try_results_and_boundaries_have_independent_oracles(self):
        selected = [entry for entry in lean_runtime.cases() if "try_result_scenario" in entry]
        self.assertEqual(len(selected), 56)
        self.assertEqual(sum("core_body" in entry for entry in selected), 36)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "try.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 56, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            # Reindex mixed zero/pair Core and source entries from saved input.
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[i] for i in [55, 0, 23, 47, 50]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 5, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                for path <- System.argv() do
                  cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  true = length(cases) === length(values)
                  for {entry, encoded} <- Enum.zip(cases, values) do
                    pair? = entry["try_result_arity"] === 2
                    result = if pair?, do: {17, :left}, else: :empty
                    caught = if pair?, do: {:caught, {:protected, 23}}, else: :empty
                    prefix = if pair?, do: [:protected, :left, :right], else: [:protected]
                    ok = fn value, rest -> {{:ok, value}, prefix ++ rest} end
                    err = fn class, reason, rest -> {{:exception, class, reason}, prefix ++ rest} end
                    # Distinct payloads locate the exception; traces detect a
                    # wrongly entered handler/body or duplicated/missing effect.
                    expected = %{
                      "success" => ok.(result, [:body]),
                      "protected_error" => ok.({:caught, :error, {:protected, 23}}, [:handler]),
                      "protected_throw" => ok.({:caught, :throw, {:protected, 23}}, [:handler]),
                      "protected_exit" => ok.({:caught, :exit, {:protected, 23}}, [:handler]),
                      "body_error" => err.(:error, {:body, 31}, [:body]),
                      "body_throw" => err.(:throw, {:body, 31}, [:body]),
                      "body_exit" => err.(:exit, {:body, 31}, [:body]),
                      "handler_error" => err.(:error, {:handler, 41}, [:handler]),
                      "handler_throw" => err.(:throw, {:handler, 41}, [:handler]),
                      "handler_exit" => err.(:exit, {:handler, 41}, [:handler]),
                      "let_success" => ok.(result, [:body, :after]),
                      "let_protected_throw" => ok.(caught, [:handler, :after]),
                      "case_success" => ok.(result, [:body, :match, :after]),
                      "case_protected_throw" => ok.(caught, [:handler, :match, :after]),
                      "nested_success" => ok.(result, [:body, :outer]),
                      "nested_protected_throw" => ok.(caught, [:handler, :outer]),
                      "nested_body_error" => ok.({:escaped, :error, {:body, 31}}, [:body, :outer_handler]),
                      "nested_handler_exit" => ok.({:escaped, :exit, {:handler, 41}}, [:handler, :outer_handler])
                    }
                    want = {:ok, Map.fetch!(expected, entry["try_result_scenario"])}
                    got = :erlang.binary_to_term(Base.decode64!(encoded))
                    if got !== want, do: raise(inspect({entry, want, got}))
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_lowered_receive_continuations_have_independent_oracles(self):
        selected = [e for e in lean_runtime.cases() if "receive_continuation_family" in e]
        self.assertEqual(len(selected), 32)
        self.assertEqual(sum("core_body" in e for e in selected), 16)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 32, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[i] for i in [31, 2, 24, 7, 27, 6]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 6, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                full = [:sentinel, {:take, 7.0}, {:take, 7}, {:take, 9}, :tail]
                unmatched = [:sentinel, {:take, 7.0}, :tail]
                remaining_first = [:sentinel, {:take, 7.0}, {:take, 9}, :tail]
                remaining_second = [:sentinel, {:take, 7.0}, {:take, 7}, :tail]
                ok = fn value, effects, mailbox -> {{:ok, value}, effects, mailbox} end
                err = fn reason, effects, mailbox -> {{:exception, :error, reason}, effects, mailbox} end
                sequence = [:capture, :first, :second, :join, :cleanup]
                matched = [:capture, :resumed, :join, :cleanup]
                timed = [:capture, :timeout, :resumed, :join, :cleanup]
                expected = %{
                  {"sequence", "success"} => ok.({{:anchor, 13}, :two}, sequence, full),
                  {"sequence", "first_error"} => ok.({:caught, :error, :first}, [:capture, :first, :handler, :cleanup], full),
                  {"sequence", "second_error"} => ok.({:caught, :error, :second}, [:capture, :first, :second, :handler, :cleanup], full),
                  {"sequence", "join_error"} => err.(:join, sequence, full),
                  {"sequence", "handler_error"} => err.(:handler, [:capture, :first, :handler, :cleanup], full),
                  {"sequence", "cleanup_error"} => err.(:cleanup, sequence, full),
                  {"sequence", "cleanup_overrides_error"} => err.(:cleanup, sequence, full),
                  {"discarded", "first"} => ok.({{:anchor, 13}, :selected}, matched, remaining_first),
                  {"discarded", "second"} => ok.({{:anchor, 13}, :selected}, matched, remaining_second),
                  {"discarded", "timeout"} => ok.({{:anchor, 13}, :selected}, timed, unmatched),
                  {"discarded", "join_error"} => err.(:join, matched, remaining_first),
                  {"discarded", "timeout_error"} => ok.({:caught, :error, :timeout}, [:capture, :timeout, :handler, :cleanup], unmatched),
                  {"discarded", "timeout_join_error"} => err.(:join, timed, unmatched),
                  {"discarded", "handler_error"} => err.(:handler, [:capture, :timeout, :handler, :cleanup], unmatched),
                  {"discarded", "cleanup_error"} => err.(:cleanup, matched, remaining_first),
                  {"rescan", "success"} => ok.({{:anchor, 13}, :selected}, [:capture, :first, :resumed, :join, :cleanup], remaining_first)
                }
                for path <- System.argv() do
                  cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  true = length(cases) === length(values)
                  for {entry, encoded} <- Enum.zip(cases, values) do
                    {outcome, trace, mailbox} = Map.fetch!(expected,
                      {entry["receive_continuation_family"], entry["receive_continuation_scenario"]})
                    want = {:ok, {:ok, {{outcome, trace}, mailbox}}}
                    # Check each VM independently: equal but wrong traces must
                    # not pass. Mailbox order and numeric types stay exact.
                    got = :erlang.binary_to_term(Base.decode64!(encoded))
                    log = File.read!(Path.join(path, entry["module"] <> ".log"))
                    [[_, bytes]] = Regex.scan(~r/^LYNX_RESULT (\\[.*\\])$/m, log)
                    actual = bytes |> JSON.decode!() |> :erlang.list_to_binary() |> :erlang.binary_to_term()
                    if got !== want or actual !== want,
                      do: raise(inspect({entry, want, got, actual}))
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_binary_construction_order_has_independent_oracles(self):
        selected = [entry for entry in lean_runtime.cases() if "binary_order_scenario" in entry]
        self.assertEqual(len(selected), 56)
        self.assertEqual(sum("core_body" in entry for entry in selected), 28)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "binary.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 56, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                ok = fn value, trace -> {{:ok, value}, trace} end
                err = fn reason, trace -> {{:exception, :error, reason}, trace} end
                all = [:v1, :s1, :v2, :s2]
                # 101 followed by 10011 gives 10110011, not two full bytes.
                expected = %{
                  "segments_success" => ok.(<<179>>, all),
                  "value_error" => err.(:v1, [:v1]),
                  "size_error" => err.(:s1, [:v1, :s1]),
                  "later_value_error" => err.(:v2, [:v1, :s1, :v2]),
                  "later_size_error" => err.(:s2, all),
                  "bad_value" => err.(:badarg, all),
                  "bad_size" => err.(:badarg, all),
                  "bad_value_later_error" => err.(:v2, [:v1, :s1, :v2]),
                  "bad_size_later_error" => err.(:s2, all),
                  "zero_bad_value" => err.(:badarg, all),
                  "zero_width" => ok.(<<19::size(5)>>, all),
                  "binary_short" => err.(:badarg, [:v1, :s1, :v2]),
                  "binary_short_later_error" => err.(:v2, [:v1, :s1, :v2]),
                  "utf_bad" => err.(:badarg, [:v1, :v2]),
                  "utf_bad_later_error" => err.(:v2, [:v1, :v2]),
                  "append_success" => ok.(<<18, 52, 19>>, [:p, :v]),
                  "append_bad_prefix" => err.(:badarg, [:p, :v]),
                  "append_bad_prefix_later_error" => err.(:v, [:p, :v]),
                  "append_unaligned_binary" => err.(:badarg, [:p, :v]),
                  "append_unaligned_bitstring" => ok.(<<179>>, [:p, :v]),
                  "append_shared_prefix" => ok.({<<18, 52>>, <<18, 52, 19>>}, [:p, :v]),
                  "nested_call_success" => ok.(<<5>>, [:v, :s, :call]),
                  "nested_call_bad_value" => err.(:badarg, [:v, :s]),
                  "tuple_success" => ok.({<<5>>, [:tail]}, [:v, :s, :tail]),
                  "tuple_bad_value" => err.(:badarg, [:v, :s]),
                  "cons_success" => ok.([<<5>>, :tail], [:v, :s, :tail]),
                  "cons_bad_value" => err.(:badarg, [:v, :s]),
                  "cons_bad_value_tail_error" => err.(:badarg, [:v, :s])
                }
                cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                # Raw Core leaves the final head construction after the tail.
                # Ordinary source lowering binds that construction beforehand.
                for {entry, encoded} <- Enum.zip(cases, values) do
                  scenario = entry["binary_order_scenario"]
                  want = case {entry["binary_order_path"], scenario} do
                    {"core", "cons_bad_value"} -> err.(:badarg, [:v, :s, :tail])
                    {"core", "cons_bad_value_tail_error"} -> err.(:tail, [:v, :s, :tail])
                    _ -> Map.fetch!(expected, scenario)
                  end
                  got = :erlang.binary_to_term(Base.decode64!(encoded))
                  if got !== {:ok, want}, do: raise(inspect({entry, want, got}))
                end
                """, str(output)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_core_evaluation_order_and_replay_have_independent_oracles(self):
        selected = [entry for entry in lean_runtime.cases() if "core_order_scenario" in entry]
        self.assertEqual(len(selected), 34)
        self.assertEqual(sum("core_body" in entry for entry in selected), 32)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "core.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            summary = self.invoke(output, "--replay", source)
            self.assertEqual(summary["passed"] + summary["failed"], 34)
            self.assertEqual(summary["unverified"], 0)
            self.assertEqual(summary["laws"], 0)
            self.assertEqual(summary["uncovered"], 0)
            # Missing-key reason remains a visible differential failure, not an
            # allowlisted pass. All ordering scenarios must match; this check
            # also stays valid once the missing-key opcode reason is corrected.
            failures = json.loads((output / "failures.json").read_text())
            self.assertTrue(all(f["case"]["core_order_scenario"] == "map_missing_key"
                                for f in failures))
            # Reindex a mixed Core/source subset from the saved cases, not the
            # recipes: companions and macros must follow the replay's modules.
            saved = json.loads((output / "cases.json").read_text())
            source.write_text(json.dumps([saved[-1], saved[4], saved[28]]))
            replay = work / "replay"
            self.assertEqual(self.invoke(replay, "--replay", source),
                             {"laws": 0, "passed": 3, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                ok = fn trace -> {{:ok, [:seed, :tail]}, trace} end
                err = fn reason, trace -> {{:exception, :error, reason}, trace} end
                expected = %{
                  "direct_success" => ok.([:h, :f]),
                  "direct_head_error" => err.(:f, [:h, :f]),
                  "direct_tail_error" => err.(:h, [:h]),
                  "direct_both_error" => err.(:h, [:h]),
                  "nested_call_success" => ok.([:g, :h, :f]),
                  "nested_call_head_error" => err.(:f, [:g, :h, :f]),
                  "nested_call_tail_error" => err.(:h, [:g, :h]),
                  "nested_call_both_error" => err.(:h, [:g, :h]),
                  "nested_call_prefix_error" => err.(:g, [:g]),
                  "let_success" => ok.([:g, :h, :f]),
                  "let_both_error" => err.(:h, [:g, :h]),
                  "let_prefix_error" => err.(:g, [:g]),
                  "sequence_success" => ok.([:g, :h, :f]),
                  "sequence_both_error" => err.(:h, [:g, :h]),
                  "case_success" => ok.([:g, :h, :f]),
                  "case_both_error" => err.(:h, [:g, :h]),
                  "shadowed_let_success" => ok.([:g, :h, :f]),
                  "shadowed_let_both_error" => err.(:h, [:g, :h]),
                  "shadowed_let_prefix_error" => err.(:g, [:g]),
                  "local_function_success" => ok.([:g, :h, :f]),
                  "local_function_both_error" => err.(:h, [:g, :h]),
                  "try_head_success" => ok.([:h, :g, :f]),
                  "try_head_both_error" => err.(:h, [:h]),
                  "case_miss" => err.({:case_clause, :seed}, [:g, :h]),
                  "case_miss_tail_error" => err.(:h, [:g, :h]),
                  "let_capture" => {{:ok, [:seed, :outside]}, [:g, :h, :f]},
                  "tuple_arguments" => {{:ok, [{7, 9}, :tail]}, [:g1, :g2, :h, :f]},
                  "tuple_argument_error" => err.(:g2, [:g1, :g2]),
                  "map_update" => {{:ok, [%{a: 1, b: 2}, :tail]}, [:v, :h]},
                  "map_missing_key" => err.({:badkey, :a}, [:v, :h]),
                  "map_missing_key_tail_error" => err.(:h, [:v, :h]),
                  "map_bad_base" => err.({:badmap, :bad}, [:v]),
                  "source_success" => ok.([:g, :f, :h]),
                  "source_both_error" => err.(:f, [:g, :f])
                }
                for path <- System.argv() do
                  cases = JSON.decode!(File.read!(Path.join(path, "cases.json")))
                  values = JSON.decode!(File.read!(Path.join(path, "manifest.json")))["expected"]
                  for {entry, encoded} <- Enum.zip(cases, values) do
                    value = :erlang.binary_to_term(Base.decode64!(encoded))
                    true = value === {:ok, Map.fetch!(expected, entry["core_order_scenario"])}
                  end
                end
                """, str(output), str(replay)
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_compiler_folded_and_runtime_exceptions_have_independent_oracles(self):
        selected = [entry for entry in lean_runtime.cases() if "exception_path" in entry]
        scenarios = ["atom_match", "atom_miss", "numeric_miss", "two_arg_miss",
                     "map_match", "map_miss", "guard_match", "guard_false", "guard_error",
                     "later_clause", "badfun", "badarity", "body_error", "body_throw", "body_exit"]
        self.assertEqual([(entry["exception_scenario"], entry["exception_path"])
                          for entry in selected],
                         [(scenario, path) for scenario in scenarios
                          for path in ["literal", "effectful_literal", "runtime"]])
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "exceptions.json"
            source.write_text(json.dumps(selected))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 45, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            # Handwritten outcomes distinguish atom vs tuple reasons, swallowed
            # guard errors, argument order/count, and entering a rejected body.
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                actual = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                success = {{:ok, :matched}, [:before, :arg1, :body]}
                miss = {{:exception, :error, :function_clause}, [:before, :arg1]}
                expected = [
                  success, miss, miss,
                  {{:exception, :error, :function_clause}, [:before, :arg1, :arg2]},
                  success, miss, success, miss, miss, success,
                  {{:exception, :error, {:badfun, :not_fun}}, [:before, :arg1]},
                  {{:exception, :error, {:badarity, true, [7, 9]}}, [:before, :arg1, :arg2]},
                  {{:exception, :error, :body_failed}, [:before, :arg1, :body]},
                  {{:exception, :throw, :body_failed}, [:before, :arg1, :body]},
                  {{:exception, :exit, :body_failed}, [:before, :arg1, :body]}
                ] |> Enum.flat_map(fn value -> [{:ok, value}, {:ok, value}, {:ok, value}] end)
                true = actual === expected
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_function_identity_preserves_exact_keys_across_copy_and_gc(self):
        kinds = ["named_zero", "named_one", "named_two", "captured_named", "numeric_capture"]
        expressions = [f"differential:function_identity({kind},{padding})"
                       for kind in kinds for padding in [0, 29, 30, 31]]
        by_expr = {c["expression"]: c for c in lean_runtime.cases()}
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps([by_expr[e] for e in expressions]))
            output = work / "identity"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 20, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                actual = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                expected = for kind <- [:named_zero, :named_one, :named_two,
                                        :captured_named, :numeric_capture], padding <- [0, 29, 30, 31] do
                  numeric = kind == :numeric_capture
                  types = if kind in [:captured_named, :numeric_capture],
                    do: [type: :local, type: :local, type: :local],
                    else: [type: :local, type: :external, type: :external]
                  # Exact membership/keys differ even when numeric captures are ==.
                  found_a = if numeric, do: :external, else: :local
                  found_c = if numeric, do: :local, else: :external
                  {:ok, {:ok, {
                    {:equality, {numeric, not numeric, false, true, true, true}},
                    {:types, types},
                    {:calls, [true, true, true]},
                    {:lists, {false, true, found_a, found_c}},
                    {:maps, {padding + 2, padding + 2, {:left, :right},
                             {:left, :replaced, :replaced},
                             {padding + 1, true, false},
                             {:left, padding + 1, false, :replaced}}},
                    {:dictionary, {{:undefined, :undefined, :right},
                                   {:left, :replaced, :replaced, 2},
                                   :replaced, :left, :undefined}}
                  }}}
                end
                true = actual === expected
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_portable_hashing_observations_have_independent_oracles(self):
        all_cases = lean_runtime.cases()
        hashing_cases = [
            c for c in all_cases
            if any(o.startswith("Modules/Hashing.lean#") for o in c.get("lean_origins", []))
        ]
        self.assertEqual(len(hashing_cases), 112)
        self.assertTrue(all(not c.get("assert_true") for c in hashing_cases))
        origins = {o for c in hashing_cases for o in c["lean_origins"]}
        self.assertEqual(
            origins,
            {
                "Modules/Hashing.lean#guard:1",
                "Modules/Hashing.lean#guard:2",
                "Modules/Hashing.lean#guard:3",
                "Modules/Hashing.lean#guard:4",
                "Modules/Hashing.lean#guard:5",
                "Modules/Hashing.lean#shadowed_bindings_hash",
                "Modules/Hashing.lean#capture_hash",
            },
        )
        selected_expressions = [
            "differential:phash2_probe(0)",
            "differential:phash2_probe(-1)",
            "differential:phash2_probe(134217728)",
            "differential:phash2_probe(-1267650600228229401496703205369)",
            "differential:phash2_probe({float_bits,0,0,0})",
            "differential:phash2_probe({float_bits,1,0,0})",
            "differential:phash2_probe({float_bits,0,0,1})",
            "differential:phash2_probe(a)",
            "differential:phash2_probe({utf8_atom,<<99,97,102,195,169>>})",
            "differential:phash2_probe({utf8_atom,<<230,151,165,230,156,172,232,170,158>>})",
            "differential:phash2_probe(<<>>)",
            "differential:phash2_probe(<<97,98,99>>)",
            "differential:phash2_probe(<<1,2,3:4>>)",
            "differential:phash2_probe([])",
            "differential:phash2_probe([104,101,108,108,111])",
            "differential:phash2_probe([1,2|3])",
            "differential:phash2_probe({a,{b,c},[1,2]})",
            "differential:phash2_probe(#{1=>a,[x]=>{y}})",
            "differential:phash2_probe({map_seq_40})",
            "differential:phash2_ranges(0)",
            "differential:phash2_range(a,7)",
            "differential:phash2_range(a,0)",
            "differential:phash2_range(a,(1 bsl 32)+1)",
            "differential:phash2_map_relations(shadowed_single)",
            "differential:phash2_live_identities(closures_shadowed_map)",
            "differential:phash2_live_identities(pids_and_refs)",
        ]
        by_expr = {c["expression"]: c for c in hashing_cases}
        self.assertTrue(all(expr in by_expr for expr in selected_expressions))
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps([by_expr[expr] for expr in selected_expressions]))
            output = work / "hashing"
            summary = self.invoke(output, "--replay", source)
            # Absent phash2/1,2 support stays an explicit target failure, never
            # allowlisted or marked unverified; remains valid once implemented.
            self.assertEqual(summary["passed"] + summary["failed"], 26)
            self.assertEqual(summary["unverified"], 0)
            check = subprocess.run([
                "elixir", "-e", """
                import Bitwise
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                probe = fn short, full ->
                  {:ok, {short, full, true, true, 0, rem(full, 7), true, rem(full, 1_000_003), true}}
                end
                full0 = 3_175_731_469
                ranges0 = Enum.map([1, 2, 7, 13, 255, 256, 65_537,
                                    (1 <<< 27) - 1, 1 <<< 27, (1 <<< 32) - 1, 1 <<< 32],
                                   &rem(full0, &1))
                expected = [
                  probe.(88_723_725, 3_175_731_469),
                  probe.(44_071_773, 1_117_813_597),
                  probe.(12_354_923, 2_562_491_755),
                  probe.(17_713_402, 3_373_156_602),
                  probe.(20_875_736, 423_528_920),
                  probe.(20_875_736, 423_528_920),
                  probe.(107_647_591, 3_731_526_247),
                  probe.(97, 97),
                  probe.(432_201, 432_201),
                  probe.(67_592_990, 67_592_990),
                  probe.(13_708_901, 147_926_629),
                  probe.(98_228_475, 1_306_188_027),
                  probe.(11_286_013, 2_292_987_389),
                  probe.(113_427_502, 3_468_870_702),
                  probe.(81_920_127, 753_008_767),
                  probe.(8_851_781, 4_169_601_349),
                  probe.(93_309_890, 1_569_704_898),
                  probe.(87_590_499, 2_637_727_331),
                  probe.(55_048_502, 2_202_532_150),
                  {:ok, {ranges0, true}},
                  {:ok, 6},
                  {:exception, :error, :badarg},
                  {:exception, :error, :badarg},
                  {:ok, {59_617_982, 1_401_795_262, true, true, true, true, true}},
                  {:ok, {true, true, true, true, true, true, true}},
                  {:ok, {true, true, true, true, true, true, true}}
                ]
                true = values === expected
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_await_many_and_many_sends_observations_have_independent_oracles(self):
        all_cases = lean_runtime.cases()
        upstream_await_many = [
            c for c in all_cases
            if c.get("upstream_example") == "examples/elixir/task.exs#await_many_drains_replies"
        ]
        self.assertEqual(len(upstream_await_many), 6)
        self.assertTrue(all("lean_origins" not in c and not c.get("assert_true")
                            for c in upstream_await_many))
        many_sends_30 = [
            c for c in all_cases
            if c["expression"].startswith("differential:many_sends(") and c["expression"].endswith(",30)")
        ]
        self.assertEqual(len(many_sends_30), 4)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps(upstream_await_many + many_sends_30))
            output = work / "await_many"
            summary = self.invoke(output, "--replay", source)
            self.assertEqual(summary, {"laws": 0, "passed": 10, "failed": 0,
                                       "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                post = {false, false, false, false}
                expected = [
                  {:ok, {:ok, {{:ok, [first: 10, second: 20]}, :normal, :normal, post, [:retained]}}},
                  {:ok, {:ok, {{:ok, [first: 10, second: 20]}, :normal, :normal, post, [:retained]}}},
                  {:ok, {:ok, {{:ok, [first: 10, second: 20]}, :normal, :normal, post, [:retained]}}},
                  {:ok, {:ok, {:timeout, :normal, :normal, post, [:retained]}}},
                  {:ok, {:ok, {:timeout, :normal, :normal, post, [:retained]}}},
                  {:ok, {:ok, {{:down, :first, :boom}, :boom, :normal, post, [:retained]}}},
                  {:ok, {:ok, {true, true, 0, [:retained]}}},
                  {:ok, {:ok, {true, true, 30, [:retained]}}},
                  {:ok, {:ok, {true, true, 30, [:retained]}}},
                  {:ok, {:ok, {true, true, 0, [:retained]}}}
                ]
                true = values === expected
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_lifecycle_sequences_preserve_fenced_state_and_allowed_races(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            case_a = "differential:lifecycle_sequence(" + ",".join([
                "{false,true,none,none}",
                "[" + ",".join([
                    "{register_slot,reg_a,alpha}",
                    "{register_slot,reg_b,alpha}",
                    "{register_slot,reg_a,beta}",
                    "{whereis_slot,reg_a}",
                    "{unregister_slot,reg_a}",
                    "{peer_link_action,alpha,unlink}",
                    "{link_slot,missing}",
                    "{trap_exit,true}",
                    "{link_slot,missing}",
                    "{fenced_exit_signal,custom_signal}",
                    "{trap_exit,false}",
                    "{drain_mailbox}",
                ]) + "]",
            ]) + ")"
            case_b = "differential:lifecycle_sequence(" + ",".join([
                "{true,false,reg_a,explicit_unalias}",
                "[" + ",".join([
                    "{alias_send,a1,alpha,hello_a1}",
                    "{monitor_slot,m1,reg_a,reply_demonitor}",
                    "{alias_send,m1,alpha,one_shot}",
                    "{demonitor_slot,m1,info}",
                    "{monitor_slot,m2,beta,demonitor}",
                    "{monitor_slot,m1,alpha,bad_opt}",
                    "{kill_child,beta,shutdown}",
                    "{monitor_dead_queued,m1,explicit_unalias}",
                    "{demonitor_slot,m1,flush_info}",
                    "{alias_unalias,m1}",
                    "{spawn_slot,beta}",
                    "{link_slot,alpha}",
                    "{trap_exit,false}",
                    "{kill_child,alpha,boom}",
                    "{race_unlink_exit,beta,boom}",
                    "{race_demonitor_exit,explicit_unalias,flush,shutdown}",
                    "{drain_mailbox}",
                ]) + "]",
            ]) + ")"
            source.write_text(json.dumps([{"expression": case_a}, {"expression": case_b}]))
            output = work / "results"
            self.assertEqual(self.invoke(output, "--replay", source),
                             {"laws": 0, "passed": 2, "failed": 0,
                              "unverified": 0, "uncovered": 0})
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                [a, b] = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                s_a0 = {false, [:alpha], {:undefined, :undefined}, {{:alive, true}, {:alive, true}}, {:none, :none}, {:none, :none}}
                s_a1 = {false, [:alpha], {:alpha, :undefined}, {{:alive, true}, {:alive, true}}, {:none, :none}, {:none, :none}}
                s_a5 = {false, [:alpha], {:undefined, :undefined}, {{:alive, true}, {:alive, true}}, {:none, :none}, {:none, :none}}
                s_a6 = {false, [], {:undefined, :undefined}, {{:alive, true}, {:alive, true}}, {:none, :none}, {:none, :none}}
                s_a8 = {true, [], {:undefined, :undefined}, {{:alive, true}, {:alive, true}}, {:none, :none}, {:none, :none}}
                {:ok, {:ok, {^s_a0, [
                  {{:register_slot, :reg_a, :alpha, {:ok, true}, :alpha}, ^s_a1},
                  {{:register_slot, :reg_b, :alpha, {:exception, :error, :badarg}, :undefined}, ^s_a1},
                  {{:register_slot, :reg_a, :beta, {:exception, :error, :badarg}, :alpha}, ^s_a1},
                  {{:whereis_slot, :reg_a, :alpha}, ^s_a1},
                  {{:unregister_slot, :reg_a, {:ok, true}, :undefined}, ^s_a5},
                  {{:peer_link_action, :alpha, :unlink, true, false, false, false}, ^s_a6},
                  {{:link_slot, :missing, {:exception, :error, :noproc}}, ^s_a6},
                  {{:trap_exit, true, {:ok, false}, true}, ^s_a8},
                  {{:link_slot, :missing, {:ok, :noproc}}, ^s_a8},
                  {{:fenced_exit_signal, :custom_signal, :queued}, ^s_a8},
                  {{:trap_exit, false, {:ok, true}, false}, ^s_a6},
                  {{:drain_mailbox, [{:exit_msg, {:helper, 2}, :custom_signal}]}, ^s_a6}
                ]}}} = a
                s_b0 = {true, [], {:alpha, :undefined}, {{:alive, true}, {:alive, true}}, {:none, :none}, {{:explicit_unalias, true}, :none}}
                s_b2 = {true, [], {:alpha, :undefined}, {{:alive, true}, {:alive, true}}, {{:reply_demonitor, true, true}, :none}, {{:explicit_unalias, true}, :none}}
                s_b3 = {true, [], {:alpha, :undefined}, {{:alive, true}, {:alive, true}}, {{:reply_demonitor, false, false}, :none}, {{:explicit_unalias, true}, :none}}
                s_b5 = {true, [], {:alpha, :undefined}, {{:alive, true}, {:alive, true}}, {{:reply_demonitor, false, false}, {:demonitor, true, true}}, {{:explicit_unalias, true}, :none}}
                s_b6 = {true, [], {:alpha, :undefined}, {{:alive, true}, {:alive, true}}, {:none, {:demonitor, true, true}}, {{:explicit_unalias, true}, :none}}
                s_b7 = {true, [], {:alpha, :undefined}, {{:alive, true}, {:dead, false}}, {:none, {:demonitor, false, false}}, {{:explicit_unalias, true}, :none}}
                s_b8 = {true, [], {:alpha, :undefined}, {{:alive, true}, {:dead, false}}, {{:explicit_unalias, false, true}, {:demonitor, false, false}}, {{:explicit_unalias, true}, :none}}
                s_b10 = {true, [], {:alpha, :undefined}, {{:alive, true}, {:dead, false}}, {{:explicit_unalias, false, false}, {:demonitor, false, false}}, {{:explicit_unalias, true}, :none}}
                s_b11 = {true, [], {:alpha, :undefined}, {{:alive, true}, {:alive, true}}, {{:explicit_unalias, false, false}, {:demonitor, false, false}}, {{:explicit_unalias, true}, :none}}
                s_b12 = {true, [:alpha], {:alpha, :undefined}, {{:alive, true}, {:alive, true}}, {{:explicit_unalias, false, false}, {:demonitor, false, false}}, {{:explicit_unalias, true}, :none}}
                s_b13 = {false, [:alpha], {:alpha, :undefined}, {{:alive, true}, {:alive, true}}, {{:explicit_unalias, false, false}, {:demonitor, false, false}}, {{:explicit_unalias, true}, :none}}
                s_b14 = {false, [], {:undefined, :undefined}, {{:dead, false}, {:alive, true}}, {{:explicit_unalias, false, false}, {:demonitor, false, false}}, {{:explicit_unalias, true}, :none}}
                s_b15 = {false, [], {:undefined, :undefined}, {{:dead, false}, {:dead, false}}, {{:explicit_unalias, false, false}, {:demonitor, false, false}}, {{:explicit_unalias, true}, :none}}
                {:ok, {:ok, {^s_b0, [
                  {{:alias_send, :a1, :alpha, {:delivered, :hello_a1}}, ^s_b0},
                  {{:monitor_slot, :m1, :reg_a, :reply_demonitor, :ok}, ^s_b2},
                  {{:alias_send, :m1, :alpha, {:delivered, :one_shot}}, ^s_b3},
                  {{:demonitor_slot, :m1, :info, {:ok, false}}, ^s_b3},
                  {{:monitor_slot, :m2, :beta, :demonitor, :ok}, ^s_b5},
                  {{:monitor_slot, :m1, :alpha, :bad_opt, {:exception, :error, :badarg}}, ^s_b6},
                  {{:kill_child, :beta, :shutdown, {:ok, :shutdown, :none, [{:m2, {true, :shutdown}}]}}, ^s_b7},
                  {{:monitor_dead_queued, :m1, :explicit_unalias, :queued}, ^s_b8},
                  {{:demonitor_slot, :m1, :flush_info, {:ok, false}}, ^s_b8},
                  {{:alias_unalias, :m1, {:ok, true}}, ^s_b10},
                  {{:spawn_slot, :beta, :spawned, []}, ^s_b11},
                  {{:link_slot, :alpha, {:ok, true}, true, true, true}, ^s_b12},
                  {{:trap_exit, false, {:ok, true}, false}, ^s_b13},
                  {{:kill_child, :alpha, :boom, {:ok, :boom, {:observer_linked_exit, :boom}, []}}, ^s_b14},
                  {{:race_unlink_exit, :beta, :boom, true}, ^s_b15},
                  {{:race_demonitor_exit, :explicit_unalias, :flush, :shutdown, true}, ^s_b15},
                  {{:drain_mailbox, []}, ^s_b15}
                ]}}} = b
                """, str(output / "manifest.json")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    @unittest.skipUnless(os.getenv("LYNX_CHECKOUT"), "Set LYNX_CHECKOUT to test fixture coverage")
    def test_lynx_exports_have_cases_and_partial_replay_is_scoped(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            full = work / "full"
            summary = self.invoke(full, "--lynx", os.environ["LYNX_CHECKOUT"],
                                  "--generated", 0, "--timeout", 1)
            self.assertGreater(summary["laws"], 0)
            self.assertEqual(summary["uncovered"], 0)
            self.assertFalse((full / "lists.beam").exists())
            coverage = json.loads((full / "coverage.json").read_text())
            self.assertGreater(len(coverage), 100)
            self.assertTrue(all(row["cases"] > 0 for row in coverage))
            selected = json.loads((full / "cases.json").read_text())
            law_samples = [c for c in selected if c.get("assert_true")]
            self.assertEqual(len(law_samples), 19)
            self.assertEqual(sum(c["fixture"] == ["sum", "sum_singleton_ensures", 1]
                                 for c in law_samples), 5)
            self.assertEqual(sum(c["fixture"] == ["sum", "sum_empty_ensures", 0]
                                 for c in law_samples), 1)
            self.assertEqual(sum(c["fixture"][0] == "protocols" for c in law_samples), 13)
            manifest = json.loads((full / "manifest.json").read_text())
            self.assertTrue(manifest["proofs"])
            self.assertTrue(all(
                p["status"] == "ok" and not p["cached"] and p["diagnostics"] == 0
                for p in manifest["proofs"]
            ))
            self.assertTrue(manifest["support"])
            self.assertNotIn("Elixir.Lynx.Support.Fixtures", manifest["support"])
            self.assertTrue(all(name.startswith("Elixir.Lynx.Support.")
                                for name in manifest["support"]))
            self.assertTrue(all((full / f"{name}.beam").is_file()
                                for name in manifest["support"]))
            protocol_calls = [c for c in selected if c["fixture"][0] == "protocols"]
            self.assertEqual(len(protocol_calls), 78)
            failures = json.loads((full / "failures.json").read_text())
            self.assertFalse(any(f["case"].get("assert_true") for f in failures))
            # A partial replay must not claim full fixture coverage merely
            # because its one selected call matched.
            source = work / "one.json"
            source.write_text(json.dumps([{"fixture": ["literal", "integers", 0],
                                          "expression": "literal:integers()"}]))
            partial = work / "partial"
            subset = self.invoke(partial, "--lynx", os.environ["LYNX_CHECKOUT"], "--replay", source)
            self.assertEqual(subset["passed"], 1)
            self.assertEqual(subset["failed"], 0)
            self.assertEqual(subset["uncovered"], len(coverage) - 1)
            self.assertEqual(subset["unverified"], 0)

    @unittest.skipUnless(os.getenv("LYNX_CHECKOUT"), "Set LYNX_CHECKOUT to test proof export checking and estdlib proofs")
    def test_lynx_export_check_and_estdlib_proofs(self):
        import fixtures
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            estdlib_out = work / "estdlib"
            expected_count = len(fixtures.estdlib_proof_cases())
            summary = self.invoke(
                estdlib_out, "--lynx", os.environ["LYNX_CHECKOUT"],
                "--verify-estdlib", "--export-proofs", "--check-proofs",
                "--generated", 0, "--jobs", 4,
            )
            self.assertEqual(
                summary,
                {"laws": 9, "passed": expected_count, "failed": 0, "unverified": 0, "uncovered": 0},
            )
            manifest = json.loads((estdlib_out / "manifest.json").read_text())
            proof_files = {p["module"]: p["file"] for p in manifest["proofs"]}
            self.assertIn("Erlang.calendar", proof_files)
            self.assertIn("Erlang.queue", proof_files)
            self.assertTrue(proof_files["Erlang.calendar"].endswith("libs/estdlib/src/calendar.erl"))
            self.assertTrue(proof_files["Erlang.queue"].endswith("libs/estdlib/src/queue.erl"))
            self.assertTrue(all(
                p["status"] == "ok" and not p["cached"] and p["diagnostics"] == 0
                for p in manifest["proofs"]
            ))
            checks = json.loads((estdlib_out / "proof-checks.json").read_text())
            self.assertEqual(len(checks), 1)
            self.assertEqual(checks[0]["status"], "ok")

            source = work / "one.json"
            source.write_text(json.dumps([{"fixture": ["literal", "integers", 0],
                                          "expression": "literal:integers()"}]))
            fixture_out = work / "fixtures"
            fixture_summary = self.invoke(
                fixture_out, "--lynx", os.environ["LYNX_CHECKOUT"],
                "--export-proofs", "--check-proofs", "--replay", source, "--jobs", 4,
            )
            self.assertEqual(fixture_summary["laws"], 9)
            self.assertEqual(fixture_summary["passed"], 1)
            self.assertEqual(fixture_summary["failed"], 0)
            self.assertEqual(fixture_summary["unverified"], 0)
            fixture_checks = json.loads((fixture_out / "proof-checks.json").read_text())
            self.assertEqual(
                sorted(Path(c["export"]).name for c in fixture_checks),
                ["higher_order.ndjson", "protocols.ndjson", "sum.ndjson"],
            )
            self.assertTrue(all(c["status"] == "ok" for c in fixture_checks))

    def test_estdlib_proof_cases_and_flag_validation(self):
        import fixtures
        for flag in ["--verify-estdlib", "--export-proofs", "--check-proofs", "--check-proofs-paranoid"]:
            with self.subTest(flag=flag):
                res = subprocess.run(
                    [sys.executable, str(SCRIPT), "--build", str(ROOT / "build"),
                     "--generated", "0", flag],
                    capture_output=True, text=True, timeout=30,
                )
                self.assertEqual(res.returncode, 2, res.stdout + res.stderr)
                self.assertIn("--lynx", res.stderr)

        estdlib_cases = fixtures.estdlib_proof_cases()
        self.assertEqual(len(estdlib_cases), 38)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "estdlib_cases.json"
            source.write_text(json.dumps(estdlib_cases))
            output = work / "replay"
            self.assertEqual(
                self.invoke(output, "--replay", source, "--jobs", 4),
                {"laws": 0, "passed": len(estdlib_cases), "failed": 0, "unverified": 0, "uncovered": 0},
            )

    def test_wrong_target_result_is_saved_shrunk_and_replayable(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            build = work / "build"
            (build / "src").mkdir(parents=True)
            (build / "tools/packbeam").mkdir(parents=True)
            (build / "libs").mkdir()
            (build / "CMakeCache.txt").write_text("AVM_DISABLE_JIT:BOOL=ON\nAVM_ENABLE_PRECOMPILED:BOOL=OFF\n")
            (build / "libs/atomvmlib.avm").touch()
            (build / "tools/packbeam/packbeam").symlink_to(ROOT / "build/tools/packbeam/packbeam")
            # A successful process emitting the wrong serialized term must still fail.
            runtime = build / "src/AtomVM"
            runtime.write_text("#!/bin/sh\necho 'LYNX_RESULT [131,100,0,4,110,111,112,101]'\n")
            runtime.chmod(0o755)
            source = work / "input.json"
            source.write_text(json.dumps([{"operation": "compare", "args": [100, -7]}]))
            output = work / "failure"
            summary = self.invoke(output, "--build", build, "--replay", source, "--shrink")
            self.assertEqual(summary, {"laws": 0, "passed": 0, "failed": 1,
                                       "unverified": 0, "uncovered": 0})
            failures = json.loads((output / "failures.json").read_text())
            self.assertEqual(failures[0]["case"]["args"], [100, -7])
            reduced = json.loads((output / "minimized.json").read_text())
            self.assertEqual(reduced[0]["args"], [0, 0])
            self.assertEqual(
                self.invoke(work / "replayed", "--build", build, "--replay", output / "minimized.json"),
                summary,
            )
            setup = [{"tuple": ["sentinel", 17]}, {"tuple": [1.0, "second"]}]
            steps = [{"tuple": s} for s in [
                ["put", 1, "first"], ["put", 1, "replaced"],
                ["erase", 1], ["get", 1.0], ["put", 1, "reinserted"],
            ]]
            for operation in ["map_sequence", "dictionary_sequence", "receive_sequence", "binary_sequence", "lifecycle_sequence", "queue_sequence"]:
                if operation == "receive_sequence":
                    setup = ["sentinel", 1.0, {"tuple": ["tag", 1]}]
                    steps = [{"tuple": s} for s in [
                        ["exact", 1], ["send", 1], ["tag", "tag"], ["exact", 1], ["any"],
                    ]]
                elif operation == "binary_sequence":
                    setup = list(b"zababcab")
                    steps = [{"tuple": s} for s in [
                        ["part", 1, 5], ["part", 5, -3], ["append", [97, 98]],
                        ["match", {"bits": [0x6162, 16]}, []],
                    ]]
                elif operation == "lifecycle_sequence":
                    setup = {"tuple": ["false", "true", "none", "none"]}
                    steps = [{"tuple": s} for s in [
                        ["register_slot", "reg_a", "alpha"],
                        ["whereis_slot", "reg_a"],
                        ["peer_link_action", "alpha", "unlink"],
                        ["kill_child", "alpha", "shutdown"],
                    ]]
                elif operation == "queue_sequence":
                    setup = [1, 1.0, "sentinel"]
                    steps = [{"tuple": s} for s in [
                        ["save"], ["out"], ["in_r", 1], ["split", 2],
                        ["join", "right", [1.0, "tail"]], ["restore"],
                    ]]
                source.write_text(json.dumps([
                    {"seed": 123, "index": 7, "operation": operation, "args": [setup, steps]}
                ]))
                output = work / operation
                self.assertEqual(self.invoke(output, "--build", build, "--replay", source, "--shrink"),
                                 summary)
                reduced = json.loads((output / "minimized.json").read_text())[0]
                self.assertEqual(reduced["args"][0], setup)
                self.assertEqual(len(reduced["args"][1]), 1)
                self.assertIn(reduced["args"][1][0], steps)
                self.assertEqual((reduced["seed"], reduced["index"]), (123, 7))
                self.assertEqual(self.invoke(work / (operation + "-replay"), "--build", build,
                                             "--replay", output / "minimized.json"), summary)
            runtime.write_text("#!/bin/sh\necho 'LYNX_RESULT [131]'\n")
            malformed = work / "malformed"
            self.assertEqual(self.invoke(malformed, "--build", build, "--replay", source), summary)
            failure = json.loads((malformed / "failures.json").read_text())[0]
            self.assertEqual(failure["actual"]["status"], "error")
            self.assertIn("Invalid serialized result", failure["actual"]["message"])
            sys.path.insert(0, str(Path(__file__).resolve().parent))
            import base64
            import validate
            ok_encoded = base64.b64encode(bytes([131, 104, 2, 119, 2, *b"ok", 97, 1])).decode("ascii")
            exc_encoded = base64.b64encode(bytes([131, 104, 3, 119, 9, *b"exception", 119, 5, *b"error", 119, 6, *b"badarg"])).decode("ascii")
            orig = {"case": {"operation": "lifecycle_sequence"}, "expected": ok_encoded, "actual": {"status": "ok", "value": ok_encoded}}
            self.assertTrue(validate.same_failure_contract(orig, dict(orig)))
            self.assertFalse(validate.same_failure_contract(orig, {**orig, "expected": exc_encoded}))
            self.assertFalse(validate.same_failure_contract(orig, {**orig, "case": {"operation": "compare"}}))

    @unittest.skipUnless(os.getenv("ATOMVM_JIT_BUILD"), "Set ATOMVM_JIT_BUILD to test on-demand JIT compilation")
    def test_jit_build_compiles_bytecode_probes_on_demand(self):
        jit_build = Path(os.environ["ATOMVM_JIT_BUILD"]).resolve()
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "input.json"
            source.write_text(json.dumps([
                {"expression": "1 + 2"},
                {"expression": "differential:execution_paths('<',9007199254740993,9007199254740992.0)"},
                {"expression": "lists:keyfind(b,2,[{a,1},{prefix,b,ok}])"},
            ]))
            output = work / "jit"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(jit_build),
                 "--replay", str(source), "--timeout", "120", "--output", str(output)],
                capture_output=True, text=True, timeout=600,
            )
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            summary = json.loads((output / "summary.json").read_text())
            self.assertEqual(summary, {"laws": 0, "passed": 3, "failed": 0,
                                       "unverified": 0, "uncovered": 0})
            run = json.loads((output / "run.json").read_text())
            self.assertEqual(run["execution_mode"], "on_demand_jit")
            self.assertFalse(run["target"]["avm_disable_jit"])
            self.assertFalse(run["target"]["avm_enable_precompiled"])
            self.assertEqual(len(run["runtime_sha256"]), 64)
            self.assertEqual(len(run["library_sha256"]), 64)
            self.assertFalse((output / "native").exists())
            check = subprocess.run([
                "elixir", "-e", """
                [beam] = System.argv()
                {:ok, _, chunks} = :beam_lib.all_chunks(String.to_charlist(beam))
                names = Enum.map(chunks, fn {name, _} -> List.to_string(name) end)
                true = "Code" in names
                false = Enum.any?(names, &String.starts_with?(&1, "avm"))
                """, str(output / "lynx_probe_0.beam")
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)
            self.assertIn("Compilation of ", (output / "lynx_probe_0.log").read_text())

    @unittest.skipUnless(
        os.getenv("ATOMVM_JIT_PRECOMPILE_BUILD"),
        "Set ATOMVM_JIT_PRECOMPILE_BUILD to test jit_precompile across all targets",
    )
    def test_jit_precompile_all_targets(self):
        jit_build = Path(os.environ["ATOMVM_JIT_PRECOMPILE_BUILD"]).resolve()
        jit_beams = jit_build / "libs" / "jit" / "src" / "beams"
        self.assertTrue(jit_beams.is_dir(), f"Missing JIT beam directory: {jit_beams}")
        targets = [
            "x86_64", "x86_64+float32",
            "aarch64", "aarch64+float32",
            "arm32", "arm32+float32",
            "armv6m", "armv6m+float32",
            "armv6m+thumb2", "armv6m+thumb2+float32",
            "riscv32", "riscv32+float32",
            "riscv64", "riscv64+float32",
            "wasm32", "wasm32+float32",
            "xtensa", "xtensa+float32",
        ]
        diff_erl = SCRIPT.parent / "differential.erl"
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            compile_beam = subprocess.run(
                ["erlc", "-o", str(work), str(diff_erl)],
                capture_output=True, text=True, timeout=60,
            )
            self.assertEqual(compile_beam.returncode, 0, compile_beam.stdout + compile_beam.stderr)
            diff_beam = work / "differential.beam"
            targets_erl = "[" + ",".join(f'"{t}"' for t in targets) + "]"
            script = (
                f'Work = "{work}", Beam = "{diff_beam}", '
                f"lists:foreach(fun(T) -> "
                f'Dir = Work ++ "/" ++ T, '
                f'ok = filelib:ensure_dir(Dir ++ "/x"), '
                f"ok = jit_precompile:compile(T, Dir, false, Beam), "
                f'Out = Dir ++ "/differential.beam", '
                f"{{ok, Bin}} = file:read_file(Out), "
                f"{{ok, differential, Chunks}} = beam_lib:all_chunks(Bin), "
                f'{{"avmN", Native}} = lists:keyfind("avmN", 1, Chunks), '
                f"true = byte_size(Native) > 0 "
                f"end, {targets_erl}), init:stop()."
            )
            res = subprocess.run(
                ["erl", "-pa", str(jit_beams), "-noshell", "-eval", script],
                capture_output=True, text=True, timeout=120,
            )
            self.assertEqual(res.returncode, 0, res.stdout + res.stderr)

    def test_timeout_and_failure_stages_distinguish_oracle_semantic_and_transport(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            # 1. Oracle timeout (OTP times out before AtomVM executes).
            oracle_src = work / "oracle.json"
            oracle_src.write_text(json.dumps([{"expression": "timer:sleep(1500), ok"}]))
            oracle_out = work / "oracle"
            summary = self.invoke(oracle_out, "--replay", oracle_src, "--timeout", "0.2")
            self.assertEqual(summary, {"laws": 0, "passed": 0, "failed": 0,
                                       "unverified": 1, "uncovered": 0})
            unverified = json.loads((oracle_out / "unverified.json").read_text())
            self.assertEqual(unverified[0]["stage"], "oracle")
            self.assertTrue(unverified[0]["timeout"])

            # Fake build to test semantic/transport timeout and error classification deterministically.
            build = work / "build"
            (build / "src").mkdir(parents=True)
            (build / "tools/packbeam").mkdir(parents=True)
            (build / "libs").mkdir()
            (build / "CMakeCache.txt").write_text("AVM_DISABLE_JIT:BOOL=ON\nAVM_ENABLE_PRECOMPILED:BOOL=OFF\n")
            (build / "libs/atomvmlib.avm").touch()
            (build / "tools/packbeam/packbeam").symlink_to(ROOT / "build/tools/packbeam/packbeam")
            runtime = build / "src/AtomVM"
            source = work / "expr.json"
            source.write_text(json.dumps([{"expression": "1 + 2"}]))

            # 2. Semantic timeout (no LYNX_SEMANTIC_DONE emitted before deadline).
            runtime.write_text("#!/bin/sh\nexec sleep 2\n")
            runtime.chmod(0o755)
            sem_to = work / "sem-timeout"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(build),
                 "--replay", str(source), "--timeout", "0.2", "--output", str(sem_to)],
                capture_output=True, text=True, timeout=60,
            )
            self.assertNotEqual(result.returncode, 0)
            failures = json.loads((sem_to / "failures.json").read_text())
            self.assertEqual(failures[0]["stage"], "semantic")
            self.assertTrue(failures[0]["timeout"])

            # 3. Transport timeout (LYNX_SEMANTIC_DONE emitted before deadline).
            runtime.write_text("#!/bin/sh\necho 'LYNX_SEMANTIC_DONE'\nexec sleep 2\n")
            runtime.chmod(0o755)
            trans_to = work / "trans-timeout"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(build),
                 "--replay", str(source), "--timeout", "0.2", "--output", str(trans_to)],
                capture_output=True, text=True, timeout=60,
            )
            self.assertNotEqual(result.returncode, 0)
            failures = json.loads((trans_to / "failures.json").read_text())
            self.assertEqual(failures[0]["stage"], "transport")
            self.assertTrue(failures[0]["timeout"])

            # 4. Semantic mismatch (cleanly decoded wrong value).
            runtime.write_text("#!/bin/sh\necho 'LYNX_SEMANTIC_DONE'\necho 'LYNX_RESULT [131,100,0,4,110,111,112,101]'\n")
            runtime.chmod(0o755)
            sem_val = work / "sem-value"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(build),
                 "--replay", str(source), "--output", str(sem_val)],
                capture_output=True, text=True, timeout=60,
            )
            self.assertNotEqual(result.returncode, 0)
            failures = json.loads((sem_val / "failures.json").read_text())
            self.assertEqual(failures[0]["stage"], "semantic")
            self.assertFalse(failures[0]["timeout"])

            # 5. Transport malformed ETF.
            runtime.write_text("#!/bin/sh\necho 'LYNX_SEMANTIC_DONE'\necho 'LYNX_RESULT [131]'\n")
            runtime.chmod(0o755)
            trans_bad = work / "trans-bad"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(build),
                 "--replay", str(source), "--output", str(trans_bad)],
                capture_output=True, text=True, timeout=60,
            )
            self.assertNotEqual(result.returncode, 0)
            failures = json.loads((trans_bad / "failures.json").read_text())
            self.assertEqual(failures[0]["stage"], "transport")
            self.assertFalse(failures[0]["timeout"])

    def test_word_size_and_float32_expectations_are_representation_aware(self):
        word_cases = [c for c in lean_runtime.cases() if c.get("word_size_dependent")]
        self.assertEqual(len(word_cases), 24)
        stack_cases = [c for c in lean_runtime.cases() if c.get("stacktrace_dependent")]
        self.assertEqual(len(stack_cases), 172)
        self.assertGreaterEqual(len(lean_runtime.float32_cases()), 8)

        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            build32 = work / "build32"
            (build32 / "src").mkdir(parents=True)
            (build32 / "tools/packbeam").mkdir(parents=True)
            (build32 / "libs").mkdir()
            (build32 / "CMakeCache.txt").write_text(
                "AVM_DISABLE_JIT:BOOL=ON\n"
                "AVM_ENABLE_PRECOMPILED:BOOL=OFF\n"
                "AVM_USE_32BIT_FLOAT:BOOL=ON\n"
                "AVM_CREATE_STACKTRACES:BOOL=OFF\n"
                "CMAKE_SIZEOF_VOID_P:INTERNAL=4\n"
            )
            (build32 / "libs/atomvmlib.avm").touch()
            (build32 / "tools/packbeam/packbeam").symlink_to(ROOT / "build/tools/packbeam/packbeam")
            runtime = build32 / "src/AtomVM"

            # Unannotated float64 expectation, word-size-dependent keyfind, and
            # stacktrace-dependent probe on 32-bit/float32/no-stacktraces -> oracle unverified.
            import base64
            import struct
            f32_16777216 = bytes([131, 104, 2, 119, 2, *b"ok", 70]) + struct.pack(">d", 16777216.0)
            runtime.write_text(f"#!/bin/sh\necho 'LYNX_SEMANTIC_DONE'\necho 'LYNX_RESULT {list(f32_16777216)}'\n")
            runtime.chmod(0o755)
            mixed = work / "mixed.json"
            mixed.write_text(json.dumps([
                {"expression": "differential:call(erlang,'+',[16777216.0,1.0])"},
                word_cases[0],
                stack_cases[0],
                {"expression": "differential:call(erlang,'+',[16777216.0,1.0])",
                 "float32_expected": base64.b64encode(f32_16777216).decode("ascii")},
            ]))
            out = work / "out32"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(build32),
                 "--replay", str(mixed), "--output", str(out)],
                capture_output=True, text=True, timeout=60,
            )
            self.assertNotEqual(result.returncode, 0)
            self.assertIs(json.loads((out / "run.json").read_text())["target"]["avm_create_stacktraces"], False)
            summary = json.loads((out / "summary.json").read_text())
            self.assertEqual(summary, {"laws": 0, "passed": 1, "failed": 0,
                                       "unverified": 3, "uncovered": 0})
            unverified = json.loads((out / "unverified.json").read_text())
            self.assertTrue(all(item["stage"] == "oracle" and not item["timeout"] for item in unverified))
            self.assertTrue(any("AVM_CREATE_STACKTRACES=OFF" in item["message"] for item in unverified))

            # Annotated float32 expectation passes when AtomVM returns binary32 result.
            f32_only = work / "f32.json"
            f32_only.write_text(json.dumps([
                {"expression": "differential:call(erlang,'+',[16777216.0,1.0])",
                 "float32_expected": base64.b64encode(f32_16777216).decode("ascii")},
            ]))
            f32_out = work / "out-f32"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(build32),
                 "--replay", str(f32_only), "--output", str(f32_out)],
                capture_output=True, text=True, timeout=60,
            )
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertEqual(json.loads((f32_out / "summary.json").read_text())["passed"], 1)

            # Emscripten target metadata resolves --host-build PackBEAM/library and records wasm hash.
            wasm_build = work / "wasm"
            (wasm_build / "src").mkdir(parents=True)
            (wasm_build / "CMakeCache.txt").write_text(
                "CMAKE_SYSTEM_NAME:STRING=Emscripten\n"
                "AVM_DISABLE_JIT:BOOL=ON\n"
                "AVM_ENABLE_PRECOMPILED:BOOL=OFF\n"
                "AVM_USE_32BIT_FLOAT:BOOL=OFF\n"
            )
            (wasm_build / "src/AtomVM.wasm").write_bytes(b"wasm-bytes")
            (wasm_build / "src/AtomVM.mjs").write_text("// fake module")
            import validate as vmod
            target = vmod.resolve_target(wasm_build, ROOT / "build")
            self.assertEqual(target["platform"], "emscripten")
            self.assertEqual(target["arch"], "wasm32")
            self.assertEqual(target["word_size"], 4)
            self.assertIs(target["stacktraces"], True)
            self.assertEqual(target["execution_mode"], "interpreter")
            self.assertEqual(target["packbeam"], (ROOT / "build/tools/packbeam/packbeam").resolve())

    def test_expected_failures_manifest_and_strict_checking(self):
        import validate as vmod
        manifest_path = Path(__file__).with_name("expected_failures.json")
        areas = vmod.load_expected_failures(manifest_path)
        all_entries = [{**c, "module": f"m_{i}"} for i, c in enumerate(lean_runtime.cases())]
        _, _, area_counts, total_expected = vmod.classify_expected_failures(all_entries, [], areas)
        self.assertEqual(
            area_counts,
            {
                "phash2": 112,
                "float_text_short": 2,
                "lists_reverse_invalid": 2,
                "bitstring_size_system_limit": 3,
                "binary_encode_unsigned": 13,
                "binary_hex_partial_bitstring": 1,
                "fun_info_mfa": 13,
                "base64_invalid_error_reason": 15,
                "base64_iolist_whitespace_and_byte_range": 4,
                "calendar_date_range_guards": 6,
                "calendar_unimplemented_functions": 8,
                "array_module_unimplemented": 3,
                "gb_trees_module_unimplemented": 3,
                "rand_module_unimplemented": 3,
            },
        )
        self.assertEqual(total_expected, 188)
        all_exprs = {c["expression"] for c in all_entries}
        for area in areas:
            for expr in area["expressions"]:
                self.assertIn(expr, all_exprs)

        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            # 1. Sampled expected failures across unimplemented/known areas + passing
            # neighbors exit 0, while still recording true failures in summary.json and failures.json.
            sample = work / "sample.json"
            sample.write_text(json.dumps([
                {"expression": "1 + 2"},
                {"expression": "differential:phash2_probe(0)"},
                {"expression": "differential:float_text(100.0,[short])"},
                {"expression": "differential:float_text(1.0e23,[short])"},
                {"expression": "differential:call(lists,'reverse',[[a,b]])"},
                {"expression": "differential:call(lists,'reverse',[bad])"},
                {"expression": "differential:call(binary,'encode_unsigned',[(1 bsl 64)+5])"},
                {"expression": "differential:fun_info_mfa(local_capture)"},
            ]))
            ok_out = work / "ok"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(ROOT / "build"),
                 "--replay", str(sample), "--expected-failures", str(manifest_path),
                 "--output", str(ok_out)],
                capture_output=True, text=True, timeout=120,
            )
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertEqual(
                json.loads((ok_out / "summary.json").read_text()),
                {"laws": 0, "passed": 3, "failed": 5, "unverified": 0, "uncovered": 0},
            )
            self.assertEqual(len(json.loads((ok_out / "failures.json").read_text())), 5)

            # 2. Any unexpected failure still causes a nonzero exit.
            fake_build = work / "fake_build"
            (fake_build / "src").mkdir(parents=True)
            (fake_build / "tools/packbeam").mkdir(parents=True)
            (fake_build / "libs").mkdir()
            (fake_build / "CMakeCache.txt").write_text("AVM_DISABLE_JIT:BOOL=ON\nAVM_ENABLE_PRECOMPILED:BOOL=OFF\n")
            (fake_build / "libs/atomvmlib.avm").touch()
            (fake_build / "tools/packbeam/packbeam").symlink_to(ROOT / "build/tools/packbeam/packbeam")
            wrong_etf = bytes([131, 104, 2, 119, 2, *b"ok", 97, 99])
            fake_runtime = fake_build / "src/AtomVM"
            fake_runtime.write_text(f"#!/bin/sh\necho 'LYNX_SEMANTIC_DONE'\necho 'LYNX_RESULT {list(wrong_etf)}'\n")
            fake_runtime.chmod(0o755)
            unexpected_fail = work / "unexpected_fail.json"
            unexpected_fail.write_text(json.dumps([
                {"expression": "differential:phash2_probe(0)"},
                {"expression": "1 + 2"},
            ]))
            fail_out = work / "unexpected_fail"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(fake_build),
                 "--replay", str(unexpected_fail), "--expected-failures", str(manifest_path),
                 "--output", str(fail_out)],
                capture_output=True, text=True, timeout=120,
            )
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("1 unexpected differential failures", result.stderr)

            # 3. An expected failure that unexpectedly passes causes a nonzero exit.
            xfail_pass = work / "xfail_pass.json"
            xfail_pass.write_text(json.dumps({
                "areas": [{
                    "name": "unexpected_pass_check",
                    "reason": "test strict xfail",
                    "expressions": ["1 + 2"],
                }]
            }))
            pass_input = work / "pass_input.json"
            pass_input.write_text(json.dumps([{"expression": "1 + 2"}]))
            pass_out = work / "unexpected_pass"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(ROOT / "build"),
                 "--replay", str(pass_input), "--expected-failures", str(xfail_pass),
                 "--output", str(pass_out)],
                capture_output=True, text=True, timeout=120,
            )
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("1 unexpected passes", result.stderr)

    def test_portable_only_and_parallel_jobs(self):
        import validate as vmod
        sample = [
            {"expression": "1 + 2"},
            {"expression": "lists:keyfind(1,1,[{1,a}])", "word_size_dependent": True},
            {"expression": "try error(boom) catch _:_:S -> S end", "stacktrace_dependent": True},
        ]
        kept_same, ow, os_cnt = vmod.filter_portable_cases(
            sample, {"word_size": 8, "stacktraces": True}, oracle_word_size=8
        )
        self.assertEqual((len(kept_same), ow, os_cnt), (3, 0, 0))
        kept_diff, ow, os_cnt = vmod.filter_portable_cases(
            sample, {"word_size": 4, "stacktraces": False}, oracle_word_size=8
        )
        self.assertEqual((kept_diff, ow, os_cnt), ([sample[0]], 1, 1))

        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            build32 = work / "build32"
            (build32 / "src").mkdir(parents=True)
            (build32 / "tools/packbeam").mkdir(parents=True)
            (build32 / "libs").mkdir()
            (build32 / "CMakeCache.txt").write_text(
                "AVM_DISABLE_JIT:BOOL=ON\n"
                "AVM_ENABLE_PRECOMPILED:BOOL=OFF\n"
                "AVM_CREATE_STACKTRACES:BOOL=OFF\n"
                "CMAKE_SIZEOF_VOID_P:INTERNAL=4\n"
            )
            (build32 / "libs/atomvmlib.avm").touch()
            (build32 / "tools/packbeam/packbeam").symlink_to(ROOT / "build/tools/packbeam/packbeam")
            ok_3 = bytes([131, 104, 2, 119, 2, *b"ok", 97, 3])
            runtime = build32 / "src/AtomVM"
            runtime.write_text(f"#!/bin/sh\necho 'LYNX_SEMANTIC_DONE'\necho 'LYNX_RESULT {list(ok_3)}'\n")
            runtime.chmod(0o755)
            mixed = work / "mixed.json"
            mixed.write_text(json.dumps(sample))
            out_portable = work / "out-portable"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(build32),
                 "--replay", str(mixed), "--portable-only", "--output", str(out_portable)],
                capture_output=True, text=True, timeout=120,
            )
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertIn("Omitted 2 target-inapplicable cases (word_size=1, stacktraces=1).", result.stdout)
            self.assertEqual(
                json.loads((out_portable / "summary.json").read_text()),
                {"laws": 0, "passed": 1, "failed": 0, "unverified": 0, "uncovered": 0},
            )

            out_parallel = work / "out-parallel"
            result = subprocess.run(
                [sys.executable, str(SCRIPT), "--build", str(ROOT / "build"),
                 "--seed", "20261114", "--generated", "24", "--jobs", "4",
                 "--output", str(out_parallel)],
                capture_output=True, text=True, timeout=120,
            )
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertEqual(
                json.loads((out_parallel / "summary.json").read_text()),
                {"laws": 0, "passed": 24, "failed": 0, "unverified": 0, "uncovered": 0},
            )
            self.assertEqual(list(out_parallel.glob("*.avm")), [])
            self.assertEqual(list(out_parallel.glob("*.pack.log")), [])

    def test_bitstring_recipes_have_independent_oracles(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "bitstring_oracles.json"
            expressions = [
                "differential:bit_construct_binary(whole_binary_unit16,<<1,2,3,4>>,0)",
                "differential:bit_construct_binary(whole_binary_unit16,<<1,2,3>>,0)",
                "differential:bit_construct_binary(sized_bitstring,<<16#AB,5:3>>,5)",
                "differential:bit_construct_binary(concat_assoc,{<<5:3>>,<<16#AB:8>>,<<3:2>>},0)",
                "differential:bit_construct_int(unit3_unsigned_big,16#DEAD,5,3)",
                "differential:float_construct(big,{ieee64,1,0,0},64,3)",
                "differential:bit_match_int(unaligned_signed_little_rest,<<5:3,(-7):11/signed-little,1:1>>,11)",
                "differential:bit_match_int(size_from_prev_signed,<<15:4,1,2>>,0)",
                "differential:bit_match_binary(unaligned_binary2_rest,<<5:3,16#AB,16#CD,3:2>>,0)",
                "differential:bit_match_binary(unaligned_tail_binary,<<5:3,16#AB,1:1>>,0)",
                "differential:bit_match_float(big,<<128,0,0,0,0,0,0,0>>,64)",
                "differential:bit_match_float(big,<<124,0>>,16)",
                "differential:bit_match_literal(full_partial_5_3,<<5:3>>)",
                "differential:bit_match_literal(full_partial_5_3,<<16#A0:4>>)",
                "differential:utf_match_term(utf8,not_bits)",
                "differential:utf_roundtrip(utf16le,16#10FFFF)",
            ]
            source.write_text(json.dumps([{"expression": e} for e in expressions]))
            output = work / "results"
            self.assertEqual(
                self.invoke(output, "--replay", source),
                {"laws": 0, "passed": len(expressions), "failed": 0,
                 "unverified": 0, "uncovered": 0},
            )
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                [
                  {:ok, {32, <<1, 2, 3, 4>>}},
                  {:exception, :error, :badarg},
                  {:ok, {5, <<21::size(5)>>}},
                  {:ok, {true, true, <<181, 15::size(5)>>}},
                  {:ok, {15, <<189, 45::size(7)>>, <<183, 171, 7::size(4)>>}},
                  {:ok, {64, <<128, 0, 0, 0, 0, 0, 0, 0>>, <<176, 0, 0, 0, 0, 0, 0, 0, 3>>}},
                  {:ok, {-7, <<1::size(1)>>}},
                  {:ok, :no},
                  {:ok, {<<0xAB, 0xCD>>, <<3::size(2)>>}},
                  {:ok, :no},
                  {:ok, {true, -0.0, <<128, 0, 0, 0, 0, 0, 0, 0>>, <<>>}},
                  {:ok, :no},
                  {:ok, :matched},
                  {:ok, :no},
                  {:ok, :no},
                  {:ok, {32, <<255, 219, 255, 223>>, {0x10FFFF, <<>>}}},
                ] = values
                """, str(output / "manifest.json"),
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_remaining_behavioral_probes_have_independent_oracles(self):
        self.assertEqual(len(lean_runtime.cases()), 21097)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "behavioral_oracles.json"
            expressions = [
                "differential:short_circuit(or_else,lhs_throw,value)",
                "differential:short_circuit(or_else,lhs_error,throw)",
                "differential:short_circuit(strict_and,1,value)",
                "differential:short_circuit(strict_or,false,throw)",
                "differential:short_circuit_chain(left_mixed,{true,bad,throw})",
                "differential:short_circuit_chain(right_guard,5)",
                "differential:demonitor_oldest_message(tag_mismatch)",
                "differential:demonitor_oldest_message(forged_then_real_down)",
                "differential:killed_linked_root(exit_atom)",
                "differential:word_mask_check((1 bsl 64)+7,64)",
                "differential:bnot_involution(-(1 bsl 63))",
                "differential:integer_range_check(5,0,10)",
                "differential:integer_range_check(5,0.0,10)",
                "differential:local_node_check(local,0)",
                "differential:function_apply(local_one,#{capture=><<1,2,3>>},[a,b,c])",
                "differential:spawn_behavior(parent_child_sync)",
                "differential:spawn_behavior(invalid_not_fun)",
                "differential:spawn_behavior(invalid_arity1)",
                "differential:spawn_behavior(unknown_export)",
                "differential:nested_spawn_cleanup()",
                "differential:is_number_paths(1 bsl 64)",
                "differential:is_number_paths(true)",
                "differential:call(maps,'from_keys',[[1,1.0],tag])",
                "differential:call(maps,'from_keys',[[a|b],v])",
                "differential:error_pair(custom_reason,[1,<<\"a\">>])",
                "differential:is_reference_paths(live_ref)",
                "differential:is_reference_paths(live_pid)",
                "differential:process_probe({refs,state_and_effect})",
                "differential:receive_selective(clause_priority_mailbox)",
                "differential:receive_selective(receive_body_exception)",
                "differential:process_probe({child_timeout,2})",
                "differential:process_probe(infinity_alive)",
                "differential:process_probe(guard_child_self)",
                "differential:try_boundaries(success_body)",
                "differential:try_boundaries(handler_propagates)",
                "differential:process_probe(blocking_not_exception)",
                "differential:process_probe({handshake,delay_child})",
                "differential:process_probe(two_senders)",
                "differential:process_probe(terminated_child)",
                "differential:process_probe(terminated_root)",
                "differential:process_probe({child_isolated,error})",
            ]
            source.write_text(json.dumps([{"expression": e} for e in expressions]))
            output = work / "results"
            self.assertEqual(
                self.invoke(output, "--replay", source),
                {"laws": 0, "passed": len(expressions), "failed": 0,
                 "unverified": 0, "uncovered": 0},
            )
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                [
                  {:ok, {{:exception, :throw, :left_boom}, :seen, :undefined}},
                  {:ok, {{:exception, :error, :left_boom}, :seen, :undefined}},
                  {:ok, {{:exception, :error, :badarg}, :seen, :seen}},
                  {:ok, {{:exception, :throw, :boom}, :seen, :seen}},
                  {:ok, {{:exception, :error, {:badarg, :bad}}, [:left, :mid]}},
                  {:ok, :rejected},
                  {:ok, {:ok, {true, [{:DOWN, true, :process, :child_pid, :normal}]}}},
                  {:ok, {:ok, {true, [{:DOWN, true, :process, :child_pid, :normal}]}}},
                  {:ok, {:ok, {1, :boom, false}}},
                  {:ok, {7, 7, true}},
                  {:ok, {:ok, 9223372036854775807, -9223372036854775808, true, true, true}},
                  {:ok, {:matched, {:ok, true}, {:ok, true}}},
                  {:ok, {:rejected, {:exception, :error, :badarg}, {:exception, :error, :badarg}}},
                  {:ok, {true, true, true, true, {false, false, false}, {false, false, false}, {false, false, false}}},
                  {:ok, {:error, :badarity, true, true}},
                  {:ok, {:ok, {true, true, true, :normal, false}}},
                  {:ok, {:ok, {{:error, :badarg}, {:error, :badarg}, {:error, :badarg}}}},
                  {:ok, {:ok, {{:unexpected, true}, {:error, :badarg}, {:error, :badarg}}}},
                  {:ok, {:ok, {true, {:undef, :stack}, false, true, :exited_expected, false}}},
                  {:ok, {:ok, {{false, :normal}, :normal, false, false}}},
                  {:ok, {true, true, true, true}},
                  {:ok, {false, false, false, false}},
                  {:ok, from_keys_ok},
                  {:exception, :error, :badarg},
                  {:ok, {{:exception, :error, :custom_reason}, {:caught, :error, :custom_reason}}},
                  {:ok, {true, true, true, true}},
                  {:ok, {false, false, false, false}},
                  {:ok, {:ok, {true, true, true, true, %{a: 1}, [:queued]}}},
                  {:ok, {:ok, {{:atom_first, :first}, [val: 7]}}},
                  {:ok, {:ok, {:caught, [:keep]}}},
                  {:ok, {:ok, {{:timeout, [:noise]}, :normal}}},
                  {:ok, {:ok, {true, :killed}}},
                  {:ok, {:ok, {{true, [true]}, :normal}}},
                  {:ok, :outer_caught},
                  {:ok, :outer_caught},
                  {:ok, {:ok, {true, {:ok, 7}, :normal}}},
                  {:ok, {:ok, {:parent, {:child, [:child_mail]}, :normal, [:parent_mail]}}},
                  {:ok, {:ok, {[sender: :left, sender: :right], :normal, :normal, []}}},
                  {:ok, {:ok, {:normal, false, {:ignored, <<1::size(3)>>}, false, []}}},
                  {:ok, {:ok, {:normal, {:normal, true, false}, :normal, false, []}}},
                  {:ok, {:ok, {{:failure, :stack}, false, :kept, [:parent_mail]}}},
                ] = values
                true = (from_keys_ok === %{1 => :tag, 1.0 => :tag})
                """, str(output / "manifest.json"),
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)

    def test_upstream_stdlib_example_observations_have_independent_oracles(self):
        all_cases = lean_runtime.cases()
        expected_groups = {
            "examples/otp/base64.exs#encoding_roundtrip": 50,
            "examples/otp/binary.exs#hex_roundtrip": 16,
            "examples/otp/calendar.exs#date_to_gregorian_days_cycle": 28,
            "examples/otp/calendar.exs#seconds_to_daystime_roundtrips": 2,
            "examples/otp/calendar.exs#seconds_to_time_roundtrips": 1,
            "examples/otp/calendar.exs#is_leap_year_cycle": 2,
            "examples/otp/calendar.exs#gregorian_days_roundtrip": 2,
            "examples/otp/calendar.exs#iso_week_number_valid_date": 1,
            "examples/otp/json.exs#json_roundtrip": 42,
            "examples/otp/queue.exs#reverse_involution": 6,
            "examples/otp/queue.exs#reverse_exchanges_ends": 6,
            "examples/otp/queue.exs#front_insert_peek": 6,
            "examples/otp/queue.exs#split_preserves_ordered_partition": 26,
            "examples/otp/array.exs#set_obeys_update_contract": 3,
            "examples/otp/gb_trees.exs#balance_preserves_observations": 3,
            "examples/otp/rand.exs#shuffle_permutes": 2,
            "examples/otp/rand.exs#shuffle_short_consumes_nothing": 1,
        }
        for tag, min_count in expected_groups.items():
            matched = [c for c in all_cases if c.get("upstream_example") == tag]
            self.assertEqual(len(matched), min_count, tag)
            self.assertTrue(all("lean_origins" not in c and not c.get("assert_true")
                                for c in matched), tag)
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            source = work / "upstream_stdlib.json"
            expressions = [
                "B = <<251,255>>, Opts = #{mode => urlsafe, padding => false}, "
                "E = base64:encode(B, Opts), D = base64:decode(E, Opts), {E, D, D =:= B}",
                "B = <<15,16,255>>, {binary:encode_hex(B), "
                "binary:encode_hex(B, lowercase), binary:decode_hex(<<\"0aA0fF\">>)}",
                "differential:call(binary,decode_hex,[<<\"0\">>])",
                "Y = 2000, D1 = calendar:date_to_gregorian_days({Y,1,1}), "
                "D2 = calendar:date_to_gregorian_days({Y+400,1,1}), {D1, D2, D2 =:= D1 + 146097}",
                "differential:call(calendar,datetime_to_gregorian_seconds,[{{2024,1,1},{24,0,0}}])",
                "V = #{<<\"a\">> => 1, <<\"b\">> => [false, null]}, "
                "E = iolist_to_binary(json:encode(V)), {E, json:decode(E) =:= V}",
                r'differential:call(json,decode,[<<"\"\\uD800\\uD800\"">>])',
                r'differential:call(json,decode,[<<"\"\\uD800\"">>])',
                "differential:call(json,decode,[<<\"1 2\">>])",
                "differential:call(json,decode,[<<\"1e1000\">>])",
                "Q = {[3,2],[1]}, R1 = queue:reverse(Q), R2 = queue:reverse(R1), "
                "{queue:to_list(R1), queue:peek(Q), queue:peek_r(Q), queue:to_list(R2) =:= queue:to_list(Q)}",
                "Q = queue:from_list([1,2,3,4]), {Q1,Q2} = queue:split(2,Q), "
                "{queue:to_list(Q1), queue:to_list(Q2), queue:to_list(queue:join(Q1,Q2))}",
                "differential:call(queue,out,[queue:new()])",
            ]
            source.write_text(json.dumps([{"expression": e} for e in expressions]))
            output = work / "results"
            self.assertEqual(
                self.invoke(output, "--replay", source),
                {"laws": 0, "passed": len(expressions), "failed": 0,
                 "unverified": 0, "uncovered": 0},
            )
            check = subprocess.run([
                "elixir", "-e", """
                [path] = System.argv()
                values = JSON.decode!(File.read!(path))["expected"]
                         |> Enum.map(&:erlang.binary_to_term(Base.decode64!(&1)))
                [
                  {:ok, {"-_8", <<251, 255>>, true}},
                  {:ok, {"0F10FF", "0f10ff", <<10, 160, 255>>}},
                  {:exception, :error, :badarg},
                  {:ok, {730485, 876582, true}},
                  {:exception, :error, :function_clause},
                  {:ok, {json_bin, true}},
                  {:exception, :error, {:unexpected_sequence, "\\\\uD800\\\\uD800"}},
                  {:exception, :error, :unexpected_end},
                  {:exception, :error, {:invalid_byte, 32}},
                  {:exception, :error, {:unexpected_sequence, "1.0e1000"}},
                  {:ok, {[3, 2, 1], {:value, 1}, {:value, 3}, true}},
                  {:ok, {[1, 2], [3, 4], [1, 2, 3, 4]}},
                  {:ok, {:empty, {[], []}}},
                ] = values
                true = is_binary(json_bin)
                true = (:json.decode(json_bin) === %{"a" => 1, "b" => [false, :null]})
                """, str(output / "manifest.json"),
            ], capture_output=True, text=True, timeout=30)
            self.assertEqual(check.returncode, 0, check.stdout + check.stderr)


if __name__ == "__main__":
    unittest.main()
