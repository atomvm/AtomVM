# Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
# SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

import Lynx.Lean, only: [sigil_LEAN: 2]

[
  %{
    name: {:date_to_gregorian_days_tuple, [:y, :m, :d]},
    requires: :date_valid_requires,
    ensures: :date_to_gregorian_days_tuple_ensures,
    proof: ~LEAN"""
    obtain ⟨yi, mi, di, rfl, rfl, rfl, hy, hm1, hm2, hd1, hd2⟩ := CalendarFacts.date_valid_spec requires
    obtain ⟨_, _, hdays⟩ := CalendarFacts.date_to_gregorian_days_ok yi mi di hy hm1 hm2 hd1 hd2
    simp [«date_to_gregorian_days_tuple_ensures/3»,
      Erlang.calendar.«date_to_gregorian_days/1», hdays]
    """
  },
  %{
    name: {:day_of_the_week_tuple, [:y, :m, :d]},
    requires: :date_valid_requires,
    ensures: :day_of_the_week_tuple_ensures,
    proof: ~LEAN"""
    obtain ⟨yi, mi, di, rfl, rfl, rfl, hy, hm1, hm2, hd1, hd2⟩ := CalendarFacts.date_valid_spec requires
    obtain ⟨_, _, hdays⟩ := CalendarFacts.date_to_gregorian_days_ok yi mi di hy hm1 hm2 hd1 hd2
    simp [«day_of_the_week_tuple_ensures/3»,
      Erlang.calendar.«day_of_the_week/1», Erlang.calendar.«day_of_the_week/3», hdays]
    """
  },
  %{
    name: {:day_of_the_week_range, [:y, :m, :d]},
    requires: :date_valid_requires,
    ensures: :day_of_the_week_range_ensures,
    proof: ~LEAN"""
    obtain ⟨yi, mi, di, rfl, rfl, rfl, hy, hm1, hm2, hd1, hd2⟩ := CalendarFacts.date_valid_spec requires
    obtain ⟨n, hn, hdays⟩ := CalendarFacts.date_to_gregorian_days_ok yi mi di hy hm1 hm2 hd1 hd2
    have hnn : 0 ≤ n + 5 := by omega
    have hbounds := AtomVMCalendar.day_of_week_rem_bounds n hn
    rw [Int.tmod_eq_emod_of_nonneg hnn] at hbounds
    simp [«day_of_the_week_range_ensures/3», Erlang.calendar.«day_of_the_week/3»,
      hdays, Erlang.erlang.«is_integer/1», Int.tmod_eq_emod_of_nonneg hnn,
      hbounds.1, hbounds.2]
    """
  },
  %{
    name: {:datetime_seconds_step, [:y, :m, :d, :h, :mi, :s]},
    requires: :datetime_step_requires,
    ensures: :datetime_seconds_step_ensures,
    proof: ~LEAN"""
    obtain ⟨yi, mo, di, hi, mii, si, rfl, rfl, rfl, rfl, rfl, rfl,
      hy, hm1, hm2, hd1, hd2, hh1, hh2, hmi1, hmi2, hs1, hs2⟩ :=
      CalendarFacts.datetime_step_spec requires
    obtain ⟨_, _, hdays⟩ := CalendarFacts.date_to_gregorian_days_ok yi mo di hy hm1 hm2 hd1 hd2
    have hs1_ge : 0 ≤ si + 1 := by omega
    have hs1_le : si + 1 ≤ 59 := by omega
    have hs_le : si ≤ 59 := by omega
    simp [«datetime_seconds_step_ensures/6»,
      Erlang.calendar.«datetime_to_gregorian_seconds/1»,
      Erlang.calendar.«date_to_gregorian_days/1», Erlang.erlang.«is_integer/1», hdays,
      hh1, hh2, hmi1, hmi2, hs1, hs1_ge, hs1_le, hs_le]
    omega
    """
  },
  %{
    name: {:queue_new_is_empty, []},
    ensures: :queue_new_is_empty_ensures,
    proof: ~LEAN"""
    simp [«queue_new_is_empty_ensures/0», Erlang.queue.«new/0»,
      Erlang.queue.«is_queue/1», Erlang.queue.«is_empty/1»,
      Erlang.erlang.«is_list/1», Erlang.erlang.«and/2»]
    """
  },
  %{
    name: {:queue_in_out_singleton, [:x]},
    ensures: :queue_in_out_singleton_ensures,
    proof: ~LEAN"""
    simp [«queue_in_out_singleton_ensures/1», Erlang.queue.«new/0»,
      Erlang.queue.«in/2», Erlang.queue.«out/1»,
      Erlang.erlang.«is_list/1», Erlang.erlang.«and/2»]
    """
  },
  %{
    name: {:queue_in_r_out_r_singleton, [:x]},
    ensures: :queue_in_r_out_r_singleton_ensures,
    proof: ~LEAN"""
    simp [«queue_in_r_out_r_singleton_ensures/1», Erlang.queue.«new/0»,
      Erlang.queue.«in_r/2», Erlang.queue.«out_r/1»,
      Erlang.erlang.«is_list/1», Erlang.erlang.«and/2»]
    """
  },
  %{
    name: {:queue_peek_after_in, [:x]},
    ensures: :queue_peek_after_in_ensures,
    proof: ~LEAN"""
    simp [«queue_peek_after_in_ensures/1», Erlang.queue.«new/0»,
      Erlang.queue.«in/2», Erlang.queue.«peek/1», Erlang.queue.«is_empty/1»,
      Erlang.erlang.«is_list/1», Erlang.erlang.«and/2»]
    """
  },
  %{
    name: {:queue_reverse_involutive, [:a, :b]},
    ensures: :queue_reverse_involutive_ensures,
    proof: ~LEAN"""
    simp [«queue_reverse_involutive_ensures/2», Erlang.queue.«new/0»,
      Erlang.queue.«in/2», Erlang.queue.«reverse/1»,
      Erlang.erlang.«is_list/1», Erlang.erlang.«and/2»]
    """
  }
]
