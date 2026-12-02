import Std.Data.HashMap 
import Aoc.Common


open Std 


private def update_count(count: Option Nat): Option Nat :=
  match count with 
  | some c => some (c+1)
  | none => some 1


private def count_num(n: Nat)(counts: HashMap Nat Nat) : HashMap Nat Nat :=
  HashMap.alter counts n update_count


private def count_nums(nums : List Nat): HashMap Nat Nat := 
  List.foldr count_num (∅: HashMap Nat Nat) nums 


private abbrev Count := (Nat × Nat)
private abbrev TopN (n : Nat) := Vector (Nat × Nat) n
  

private def cmp_count (cmp: Nat-> Nat -> Bool) (c1: Count) (c2: Count): Bool := cmp c1.snd c2.snd


private def update_top {n: Nat} [NeZero n] (cmp: Nat-> Nat -> Bool) (tops : TopN n) (count : Count) : TopN n :=
  have : 0 < n := Nat.zero_lt_of_ne_zero (NeZero.ne n)
  let cmp := cmp_count cmp
  if cmp tops[0] count
  then 
    let tail := tops.toArray.extract 1 n
    let i := tail.findIdx (cmp count ·) 
    ⟨tail.insertIdx i count Array.findIdx_le_size, by simp [tail] <;> omega⟩
  else tops


private def find_top (n: Nat) [NeZero n] (cmp: Nat-> Nat -> Bool) (counts: List Count) : Option (Vector Count n) :=
  match counts.splitAt n with 
  | (start, rest) =>
      let start := start.toArray 
      if h : start.size = n then
        let sorted := Array.mergeSort start (cmp_count cmp)
        have h' : sorted.size = n := by rw [Array.size_mergeSort]; exact h 
        let tops := List.foldl (update_top cmp) ⟨sorted, h'⟩ rest
        some tops 
      else none


private def mul_vals (l: Vector Count n) : Nat :=
  Vector.foldl (· * ·) 1  $ l.map Prod.fst 


private def parseNats (path : System.FilePath) : IO (List Nat) := do
  let lines ← IO.FS.lines path
  lines.toList.mapM fun line =>
    match line.trimAscii.toNat? with
    | some n => pure n
    | none => throw <| IO.userError s!"not a natural number: '{line}'"


def do_day_1(path: System.FilePath) : IO (DayResult) := do
  let nums ← parseNats path 
  let counts := HashMap.toList $ count_nums nums 
  let top_3 := fun cmp => mul_vals <$> find_top 3 cmp counts 
  let task1 := top_3 (· ≤ ·)
  let task2 := top_3 (· ≥ .)
  return {
    task1 := s!"{task1}"
    task2 := s!"{task2}"
  } 

