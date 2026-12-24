/-
An executable specification of the statistics that ggfunction computes.

Each statistic is stated here by its textbook definition, one sum or count per
point, and evaluated in exact rational arithmetic. The R code computes the same
quantities differently, with sorting and cumulative sums in double precision.
The two share no code and no algorithm, so agreement between them is evidence
for both.

  lean --run lean/Oracle.lean > tests/testthat/fixtures/lean-oracle.txt

writes test cases with their exact answers. `tests/testthat/test-lean-oracle.R`
compares the package with that file, so the tests themselves do not need Lean.
Written for Lean 4.36.

The file uses core Lean only. The definitions take any type `K` with the usual
arithmetic, so a proof about them over the real numbers is a proof about the
same definitions that run here over `Rat`.
-/

namespace Oracle

section Definitions

variable {K : Type} [Add K] [Sub K] [Mul K] [Div K] [NatCast K]
  [LT K] [LE K] [DecidableLT K] [DecidableLE K] [BEq K]

/-- Sum of `f x` over a list. -/
def sumOver {α : Type} (xs : List α) (f : α → K) : K :=
  xs.foldl (fun acc x => acc + f x) ((0 : Nat) : K)

/-- Product of `f x` over a list. -/
def prodOver {α : Type} (xs : List α) (f : α → K) : K :=
  xs.foldl (fun acc x => acc * f x) ((1 : Nat) : K)

/-! ### Complete data -/

/-- Empirical CDF: the proportion of observations at or below `t`. -/
def ecdf (xs : List K) (t : K) : K :=
  ((xs.countP (fun x => decide (x ≤ t)) : Nat) : K) / ((xs.length : Nat) : K)

/-- The smallest element of a list, if there is one. -/
def smallest (xs : List K) : Option K :=
  xs.find? (fun x => xs.all (fun y => decide (x ≤ y)))

/-- The largest element of a list, if there is one. -/
def largest (xs : List K) : Option K :=
  xs.find? (fun x => xs.all (fun y => decide (y ≤ x)))

/-- Empirical quantile: the smallest observation `x` with `ecdf x ≥ p`. -/
def quantile (xs : List K) (p : K) : Option K :=
  smallest (xs.filter (fun x => decide (p ≤ ecdf xs x)))

/-- Lower limit of the EQF band: `quantile (p - ε)`, and no limit when
`p - ε ≤ 0`, because every sample then satisfies the inequality. -/
def eqfLower (xs : List K) (ε p : K) : Option K :=
  if p - ε ≤ ((0 : Nat) : K) then none else quantile xs (p - ε)

/-- Upper limit of the EQF band: `quantile (p + ε)`, and no limit when
`p + ε ≥ 1`. -/
def eqfUpper (xs : List K) (ε p : K) : Option K :=
  if ((1 : Nat) : K) ≤ p + ε then none else quantile xs (p + ε)

/-! ### Right-censored data

An observation is a time and whether it is an event (`true`) or a censoring. -/

/-- Number at risk just before `t`: everyone observed at `t` or later. A
subject censored at `t` is still at risk at `t`. -/
def atRisk (obs : List (K × Bool)) (t : K) : Nat :=
  obs.countP (fun o => decide (t ≤ o.1))

/-- Number of events at `t`. -/
def events (obs : List (K × Bool)) (t : K) : Nat :=
  obs.countP (fun o => o.2 && o.1 == t)

/-- Distinct event times at or before `t`. -/
def eventTimes (obs : List (K × Bool)) (t : K) : List K :=
  ((obs.filter (fun o => o.2 && decide (o.1 ≤ t))).map (·.1)).eraseDups

/-- Kaplan-Meier: `∏ (1 - d / n)` over the event times up to `t`. -/
def kaplanMeier (obs : List (K × Bool)) (t : K) : K :=
  prodOver (eventTimes obs t) fun s =>
    ((1 : Nat) : K) - ((events obs s : Nat) : K) / ((atRisk obs s : Nat) : K)

/-- Nelson-Aalen: `∑ d / n` over the event times up to `t`. -/
def nelsonAalen (obs : List (K × Bool)) (t : K) : K :=
  sumOver (eventTimes obs t) fun s =>
    ((events obs s : Nat) : K) / ((atRisk obs s : Nat) : K)

/-- Variance of Nelson-Aalen: `∑ d / n²`. -/
def nelsonVariance (obs : List (K × Bool)) (t : K) : K :=
  sumOver (eventTimes obs t) fun s =>
    ((events obs s : Nat) : K) /
      (((atRisk obs s : Nat) : K) * ((atRisk obs s : Nat) : K))

/-- Greenwood's sum: `∑ d / (n (n - d))`. It is undefined from the first time at
which everyone at risk fails. -/
def greenwood (obs : List (K × Bool)) (t : K) : Option K :=
  let ts := eventTimes obs t
  if ts.any (fun s => atRisk obs s == events obs s) then none
  else some <| sumOver ts fun s =>
    ((events obs s : Nat) : K) /
      (((atRisk obs s : Nat) : K) * ((atRisk obs s - events obs s : Nat) : K))

/-- Transformed time of the equal-precision band: `n G / (1 + n G)`. -/
def transformedTime (obs : List (K × Bool)) (t : K) : Option K :=
  (greenwood obs t).map fun g =>
    let u := ((obs.length : Nat) : K) * g
    u / (((1 : Nat) : K) + u)

/-! ### Discrete distributions

Atoms are numbered from 0, and `mass` lists their probabilities. -/

/-- Probability strictly below atom `i`. -/
def massBelow (mass : List K) (i : Nat) : K := sumOver (mass.take i) id

/-- Probability strictly above atom `i`. -/
def massAbove (mass : List K) (i : Nat) : K := sumOver (mass.drop (i + 1)) id

/-- Lower tail of probability `p`: the atoms up to the quantile of `p`. -/
def inLowerTail (mass : List K) (p : K) (i : Nat) : Bool :=
  decide (massBelow mass i < p)

/-- Upper tail of probability `p`: the fewest top atoms with mass at least `p`. -/
def inUpperTail (mass : List K) (p : K) (i : Nat) : Bool :=
  decide (massAbove mass i < p)

/-- Atoms from the quantile of `p` to the quantile of `q`: those up to the
quantile of `q` that are not strictly below the quantile of `p`. -/
def inInterval (mass : List K) (p q : K) (i : Nat) : Bool :=
  inLowerTail mass q i && decide (p ≤ massBelow mass (i + 1))

/-- Total mass of the atoms with mass at least `c`. -/
def massAtLeast (mass : List K) (c : K) : K :=
  sumOver (mass.filter (fun m => decide (c ≤ m))) id

/-- Highest density region: the atoms with mass at least `c`, for the largest
`c` that makes the region hold `coverage` of the total. -/
def inHDR (mass : List K) (coverage : K) (i : Nat) : Bool :=
  let enough := mass.filter fun c =>
    decide (coverage * sumOver mass id ≤ massAtLeast mass c)
  match largest enough, mass[i]? with
  | some c, some m => decide (c ≤ m)
  | _, _ => false

end Definitions

/-! ### Facts about the definitions

Small checks that the specification says what it should. -/

-- Exactly attained probabilities do not pull in one more atom.
example : inLowerTail (K := Rat) [1/10, 7/10, 1/5] (4/5) 2 = false := by native_decide
example : inUpperTail (K := Rat) [1/10, 7/10, 1/5] (1/5) 1 = false := by native_decide
example : kaplanMeier (K := Rat) [(1, true), (2, false), (3, true)] 3 = 0 := by native_decide
example : greenwood (K := Rat) [(1, true), (2, false), (3, true)] 3 = none := by native_decide
example : quantile (K := Rat) [3, 1, 2, 2] (1/4) = some 1 := by native_decide
example : quantile (K := Rat) [3, 1, 2, 2] (3/4) = some 2 := by native_decide

/-! ### Test cases -/

/-- A linear congruential generator: the cases are fixed, not random. -/
def next (seed : Nat) : Nat := (seed * 1103515245 + 12345) % 2147483648

/-- `n` numbers in `[0, m)` and the next seed. -/
def draws (seed m : Nat) : Nat → List Nat × Nat
  | 0 => ([], seed)
  | n + 1 =>
    let s := next seed
    let (rest, last) := draws s m n
    ((s / 65536) % m :: rest, last)

def showRat (q : Rat) : String := s!"{q.num}/{q.den}"
def showOption (q : Option Rat) : String := (q.map showRat).getD "NA"
def showBool (b : Bool) : String := if b then "1" else "0"
def field (xs : List String) : String := " ".intercalate xs
def line (xs : List String) : IO Unit := IO.println (";".intercalate xs)

def sortedDistinct (xs : List Rat) : List Rat :=
  (xs.mergeSort (fun a b => decide (a ≤ b))).eraseDups

/-- One censored sample with everything the package tabulates for it. -/
def survivalCase (seed n spread : Nat) : IO Unit := do
  let (times, s) := draws seed spread n
  let (status, _) := draws s 3 n
  let obs := (times.map fun t => ((t + 1 : Nat) : Rat) / 4).zip (status.map (· != 0))
  let ts := sortedDistinct ((obs.filter (·.2)).map (·.1))
  line ["survival", field (obs.map (showRat ·.1)), field (obs.map (showBool ·.2)),
    field (ts.map showRat),
    field (ts.map fun t => toString (atRisk obs t)),
    field (ts.map fun t => toString (events obs t)),
    field (ts.map (showRat <| kaplanMeier obs ·)),
    field (ts.map (showRat <| nelsonAalen obs ·)),
    field (ts.map (showRat <| nelsonVariance obs ·)),
    field (ts.map (showOption <| greenwood obs ·)),
    field (ts.map (showOption <| transformedTime obs ·))]

/-- One complete sample with its ECDF, and its quantiles and EQF band limits at
probabilities between all places where the band can jump. -/
def sampleCase (seed n spread : Nat) (ε : Rat) : IO Unit := do
  let (raw, _) := draws seed spread n
  let xs : List Rat := raw.map fun (x : Nat) => (x : Rat) / 8
  let ts := sortedDistinct xs
  let levels := (0 : Rat) :: ts.map (ecdf xs)
  let breaks := sortedDistinct <|
    ([0, 1] ++ levels ++ levels.map (· - ε) ++ levels.map (· + ε)).filter
      fun p => decide (0 ≤ p) && decide (p ≤ 1)
  let ps := breaks.zipWith (fun a b => (a + b) / 2) (breaks.drop 1)
  line ["sample", field (xs.map showRat), showRat ε,
    field (ts.map showRat), field (ts.map (showRat <| ecdf xs ·)),
    field (ps.map showRat), field (ps.map (showOption <| quantile xs ·)),
    field (ps.map (showOption <| eqfLower xs ε ·)),
    field (ps.map (showOption <| eqfUpper xs ε ·))]

/-- One discrete distribution with the sets shaded for several requests. Masses
are multiples of `1 / total`, so many requests are attained exactly. -/
def discreteCase (seed n : Nat) : IO Unit := do
  let (weights, s) := draws seed 7 n
  let weights : List Nat := weights.map (· + 1)
  let total : Nat := weights.foldl (· + ·) 0
  let mass : List Rat := weights.map fun (w : Nat) => (w : Rat) / (total : Rat)
  let (cuts, _) := draws s (total - 1) 2
  let a := cuts.getD 0 0 + 1
  let b := cuts.getD 1 0 + 1
  let p : Rat := ((min a b : Nat) : Rat) / (total : Rat)
  let q : Rat := ((max a b : Nat) : Rat) / (total : Rat)
  let atoms := List.range n
  line ["discrete", field (mass.map showRat), showRat p, showRat q,
    field (atoms.map (showBool <| inLowerTail mass p ·)),
    field (atoms.map (showBool <| inUpperTail mass p ·)),
    if p < q then field (atoms.map (showBool <| inInterval mass p q ·)) else "NA",
    field (atoms.map (showBool <| inHDR mass q ·))]

end Oracle

open Oracle in
def main : IO Unit := do
  for i in List.range 40 do
    survivalCase (1000 + 17 * i) (1 + i) (3 + i)
  for i in List.range 30 do
    sampleCase (5000 + 31 * i) (1 + i) (2 + 2 * i) (((1 + i % 7 : Nat) : Rat) / 20)
  for i in List.range 60 do
    discreteCase (9000 + 13 * i) (2 + i % 9)
