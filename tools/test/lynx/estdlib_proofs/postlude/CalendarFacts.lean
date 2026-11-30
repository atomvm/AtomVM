module

public import Lynx
public import AtomVMCalendar
public import Erlang.calendar
public import Erlang.estdlib_laws
public import Lynx.Modules.Erlang.erlang

@[expose] public section

namespace CalendarFacts

theorem date_to_gregorian_days_ok (year m d : Int)
    (hy : 0 ≤ year) (hm1 : 1 ≤ m) (hm2 : m ≤ 12) (hd1 : 1 ≤ d) (hd2 : d ≤ 31) :
    ∃ n : Int, 0 ≤ n ∧
      Erlang.calendar.«date_to_gregorian_days/3» (.integer year) (.integer m) (.integer d) =
        Except.ok (.integer n) := by
  let y : Int := if m ≤ 2 then year - 1 else year
  let era : Int := if 0 ≤ y then y.tdiv 400 else y - (399 : Int).tdiv 400
  let yoe : Int := y - era * 400
  let mo : Int := if 2 < m then -3 else 9
  let doy : Int := ((153 : Int) * (m + mo) + 2).tdiv 5 + d - 1
  let doe : Int := yoe * 365 + yoe.tdiv 4 - yoe.tdiv 100 + doy
  refine ⟨era * 146097 + doe + 60,
    AtomVMCalendar.gregorian_days_nonneg year m d hy hm1 hm2 hd1 hd2, ?_⟩
  have hg1 : (0 : Int) ≤ year := hy
  have hg2 : (0 : Int) < m := by omega
  have hg3 : m ≤ (12 : Int) := hm2
  have hg4 : (0 : Int) < d := by omega
  have hg5 : d ≤ (31 : Int) := hd2
  by_cases hm : m ≤ 2
  · have hgt : ¬(2 < m) := by omega
    by_cases hy1 : 1 ≤ year
    · have hy0 : 0 ≤ year - 1 := by omega
      simp [Erlang.calendar.«date_to_gregorian_days/3», Erlang.erlang.«is_integer/1»,
        hg1, hg2, hg3, hg4, hg5, y, era, yoe, mo, doy, doe, hm, hgt, hy1,
        Int.tdiv_eq_ediv_of_nonneg hy0]
    · simp [Erlang.calendar.«date_to_gregorian_days/3», Erlang.erlang.«is_integer/1»,
        hg1, hg2, hg3, hg4, hg5, y, era, yoe, mo, doy, doe, hm, hgt, hy1]
  · have hgt : 2 < m := by omega
    simp [Erlang.calendar.«date_to_gregorian_days/3», Erlang.erlang.«is_integer/1»,
      hg1, hg2, hg3, hg4, hg5, y, era, yoe, mo, doy, doe, hm, hgt,
      Int.tdiv_eq_ediv_of_nonneg hy]

theorem date_valid_spec {y m d : Lynx.Term}
    (hr : Erlang.estdlib_laws.«date_valid_requires/3» y m d = Except.ok Lynx.Term.true) :
    ∃ yi mi di : Int,
      y = .integer yi ∧ m = .integer mi ∧ d = .integer di ∧
      0 ≤ yi ∧ 1 ≤ mi ∧ mi ≤ 12 ∧ 1 ≤ di ∧ di ≤ 31 := by
  cases y with
  | integer yi =>
    by_cases hy0 : 0 ≤ yi
    · cases m with
      | integer mi =>
        by_cases hm1 : 1 ≤ mi <;> by_cases hm2 : mi ≤ 12
        · cases d with
          | integer di =>
            by_cases hd1 : 1 ≤ di <;> by_cases hd2 : di ≤ 31
            · exact ⟨yi, mi, di, rfl, rfl, rfl, hy0, hm1, hm2, hd1, hd2⟩
            all_goals simp [Erlang.estdlib_laws.«date_valid_requires/3»,
              Erlang.erlang.«is_integer/1», hy0, hm1, hm2, hd1, hd2] at hr
          | _ => simp [Erlang.estdlib_laws.«date_valid_requires/3»,
              Erlang.erlang.«is_integer/1», hy0, hm1, hm2] at hr
        all_goals simp [Erlang.estdlib_laws.«date_valid_requires/3»,
          Erlang.erlang.«is_integer/1», hy0, hm1, hm2] at hr
      | _ => simp [Erlang.estdlib_laws.«date_valid_requires/3»,
          Erlang.erlang.«is_integer/1», hy0] at hr
    · simp [Erlang.estdlib_laws.«date_valid_requires/3»,
        Erlang.erlang.«is_integer/1», hy0] at hr
  | _ => simp [Erlang.estdlib_laws.«date_valid_requires/3»,
      Erlang.erlang.«is_integer/1»] at hr

theorem datetime_step_spec {y m d h mi s : Lynx.Term}
    (hr : Erlang.estdlib_laws.«datetime_step_requires/6» y m d h mi s = Except.ok Lynx.Term.true) :
    ∃ yi mo di hi mii si : Int,
      y = .integer yi ∧ m = .integer mo ∧ d = .integer di ∧
      h = .integer hi ∧ mi = .integer mii ∧ s = .integer si ∧
      0 ≤ yi ∧ 1 ≤ mo ∧ mo ≤ 12 ∧ 1 ≤ di ∧ di ≤ 31 ∧
      0 ≤ hi ∧ hi ≤ 23 ∧ 0 ≤ mii ∧ mii ≤ 59 ∧ 0 ≤ si ∧ si ≤ 58 := by
  have hdv : Erlang.estdlib_laws.«date_valid_requires/3» y m d = Except.ok Lynx.Term.true := by
    cases hdq : Erlang.estdlib_laws.«date_valid_requires/3» y m d with
    | error e => simp [Erlang.estdlib_laws.«datetime_step_requires/6», hdq] at hr
    | ok v =>
      cases v <;> simp [Erlang.estdlib_laws.«datetime_step_requires/6», hdq] at hr
      all_goals try contradiction
      rename_i a
      by_cases ha : a = "true"
      · subst ha; rfl
      · simp [ha] at hr
  obtain ⟨yi, mo, di, rfl, rfl, rfl, hy, hm1, hm2, hd1, hd2⟩ := date_valid_spec hdv
  simp [Erlang.estdlib_laws.«datetime_step_requires/6», hdv] at hr
  cases h with
  | integer hi =>
    by_cases hh1 : 0 ≤ hi <;> by_cases hh2 : hi ≤ 23
    · cases mi with
      | integer mii =>
        by_cases hmi1 : 0 ≤ mii <;> by_cases hmi2 : mii ≤ 59
        · cases s with
          | integer si =>
            by_cases hs1 : 0 ≤ si <;> by_cases hs2 : si ≤ 58
            · exact ⟨yi, mo, di, hi, mii, si, rfl, rfl, rfl, rfl, rfl, rfl,
                hy, hm1, hm2, hd1, hd2, hh1, hh2, hmi1, hmi2, hs1, hs2⟩
            all_goals simp [Erlang.erlang.«is_integer/1», hh1, hh2, hmi1, hmi2, hs1, hs2] at hr
          | _ => simp [Erlang.erlang.«is_integer/1», hh1, hh2, hmi1, hmi2] at hr
        all_goals simp [Erlang.erlang.«is_integer/1», hh1, hh2, hmi1, hmi2] at hr
      | _ => simp [Erlang.erlang.«is_integer/1», hh1, hh2] at hr
    all_goals simp [Erlang.erlang.«is_integer/1», hh1, hh2] at hr
  | _ => simp [Erlang.erlang.«is_integer/1»] at hr

end CalendarFacts
