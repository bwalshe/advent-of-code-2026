import Std.Data.HashMap 

open Std 



def update_count(count: Option Nat): Option Nat :=
  match count with 
  | some c => some (c+1)
  | none => some 1


def count_num(n: Nat)(counts: HashMap Nat Nat) : HashMap Nat Nat :=
  HashMap.alter counts n update_count


def count_nums(nums : List Nat): HashMap Nat Nat := 
  List.foldr count_num (∅: HashMap Nat Nat) nums 


abbrev Count := (Nat × Nat)
abbrev TopN (n : Nat) := Vector (Nat × Nat) n
  
def cmp_count (cmp: Nat-> Nat -> Bool) (c1: Count) (c2: Count): Bool := cmp c1.snd c2.snd

def update_top {n: Nat} [NeZero n] (cmp: Nat-> Nat -> Bool) (tops : TopN n) (count : Count) : TopN n :=
  have h:  0 < tops.size := by 
    rw [Vector.size]
    apply Nat.zero_lt_of_ne_zero (NeZero.ne n)
  
  if (cmp_count cmp) tops[0] count
  then 
    let updated := tops.set 0 count
    let sorted := Array.mergeSort updated.toArray (cmp_count cmp)
    have h' : sorted.size = n := by simp [sorted, updated]
    ⟨sorted, h'⟩  
  else tops


def find_top_3 (cmp: Nat-> Nat -> Bool) (counts: List Count) : Option (Vector Count 3 ) :=
  match counts.splitAt 3 with 
  | ([a,b,c], rest ) =>
      let sorted : TopN 3 := ⟨Array.mergeSort #[a,b,c] (cmp_count cmp) , by simp⟩ 
      let top_3 := List.foldl (update_top cmp) sorted rest
      some top_3 
  | _ => none

def mul_vals (l: Vector Count n) : Nat :=
  let values := l.map (fun (v, _) => v)
  values.foldl (· * ·) 1



def task_1(nums: List Nat) : Option Nat :=
  let top_3 := find_top_3 (· ≤ ·) $ HashMap.toList $ count_nums nums 
  top_3.map mul_vals 

def task_2(nums: List Nat) : Option Nat := 
  let bottom_3 := find_top_3 (· ≥ ·) $ HashMap.toList $ count_nums nums 
  bottom_3.map mul_vals
  



