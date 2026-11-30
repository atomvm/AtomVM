module

public import Lynx
public import Lynx.Modules.Erlang.erlang

public section

namespace AtomVMCalendar

theorem term_is_integer (t : Lynx.Term)
    (h : Erlang.erlang.«is_integer/1» t = Except.ok Lynx.Term.true) :
    ∃ n : Int, t = Lynx.Term.integer n := by
  cases t <;> simp [Erlang.erlang.«is_integer/1»] at h
  exact ⟨_, rfl⟩

theorem day_of_week_rem_bounds (d : Int) (_hd : 0 ≤ d) :
    1 ≤ (d + 5).tmod 7 + 1 ∧ (d + 5).tmod 7 + 1 ≤ 7 := by
  rw [Int.tmod_eq_emod_of_nonneg (by omega)]
  omega

theorem gregorian_days_nonneg (year m d : Int)
    (hy : 0 ≤ year) (hm1 : 1 ≤ m) (hm2 : m ≤ 12) (hd1 : 1 ≤ d) (hd2 : d ≤ 31) :
    let y : Int := if m ≤ 2 then year - 1 else year
    let era : Int := if 0 ≤ y then y.tdiv 400 else y - (399 : Int).tdiv 400
    let yoe : Int := y - era * 400
    let mo : Int := if 2 < m then -3 else 9
    let doy : Int := ((153 : Int) * (m + mo) + 2).tdiv 5 + d - 1
    let doe : Int := yoe * 365 + yoe.tdiv 4 - yoe.tdiv 100 + doy
    0 ≤ era * 146097 + doe + 60 := by
  dsimp only
  have htdiv399 : (399 : Int).tdiv 400 = 0 := by decide
  rw [htdiv399]
  by_cases hm : m ≤ 2
  · have hm_lt : ¬(2 < m) := by omega
    simp only [hm, hm_lt, ↓reduceIte]
    have hdoy_ediv : ((153 : Int) * (m + 9) + 2).tdiv 5 = ((153 : Int) * (m + 9) + 2) / 5 :=
      Int.tdiv_eq_ediv_of_nonneg (by omega)
    rw [hdoy_ediv]
    by_cases hy0 : 0 ≤ year - 1
    · simp only [hy0, ↓reduceIte]
      have hera : (year - 1).tdiv 400 = (year - 1) / 400 := Int.tdiv_eq_ediv_of_nonneg hy0
      rw [hera]
      have hyoe_eq : year - 1 - (year - 1) / 400 * 400 = (year - 1) % 400 := by omega
      rw [hyoe_eq]
      rw [Int.tdiv_eq_ediv_of_nonneg (by omega : 0 ≤ (year - 1) % 400)]
      rw [Int.tdiv_eq_ediv_of_nonneg (by omega : 0 ≤ (year - 1) % 400)]
      omega
    · have hy_eq : year = 0 := by omega
      subst hy_eq
      simp only [hy0, ↓reduceIte]
      have hsub1 : (0 : Int) - 1 = -1 := by decide
      have hsub2 : (-1 : Int) - 0 = -1 := by decide
      have hmod : ((-1 : Int) - (-1) * 400) = 399 := by decide
      have h4 : (399 : Int).tdiv 4 = 99 := by decide
      have h100 : (399 : Int).tdiv 100 = 3 := by decide
      rw [hsub1, hsub2, hmod, h4, h100]
      omega
  · have hm_gt : 2 < m := by omega
    have hy0 : 0 ≤ year := hy
    simp only [hm, hm_gt, hy0, ↓reduceIte]
    rw [Int.tdiv_eq_ediv_of_nonneg hy0]
    have hyoe_eq : year - year / 400 * 400 = year % 400 := by omega
    rw [hyoe_eq]
    rw [Int.tdiv_eq_ediv_of_nonneg (by omega : 0 ≤ year % 400)]
    rw [Int.tdiv_eq_ediv_of_nonneg (by omega : 0 ≤ year % 400)]
    rw [Int.tdiv_eq_ediv_of_nonneg (by omega : 0 ≤ (153 : Int) * (m + -3) + 2)]
    omega

end AtomVMCalendar
