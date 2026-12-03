import Std.Data.HashMap 

import Aoc.Common


private def ncolors := 6
private abbrev ColorIndex := Fin 6

private def colorIndex (c: Char) : Option ColorIndex :=
  match c with 
  | 'r' =>  some (0: ColorIndex)
  | 'o' =>  some (1: ColorIndex)
  | 'y' =>  some (2: ColorIndex)
  | 'g' =>  some (3: ColorIndex)
  | 'b' =>  some (4: ColorIndex)
  | 'v' =>  some (5: ColorIndex)
  | _  => none

private def distance (current: Nat) (target: Nat): Nat := 
  let d := ((target:Int) - (current:Int)) % ncolors
  if d ≤  0 then 
    ncolors
  else
    d.toNat 


private def distancePath (path: List ColorIndex) : Nat :=
  let acc_fn := fun (current, total) c => (c, total + distance current c) 
  Prod.snd $ path.foldl acc_fn (0, 0)


private def toIndices (path: String) : Option (List ColorIndex):=
  path.toList.mapM colorIndex


private def task1 : String → Option Nat := Functor.map distancePath ∘ toIndices


private def countVals {n: Nat} (vals: List (Fin n)) : Vector Nat n :=  
  let update := fun acc v => acc.set v (acc[v] + 1)
  vals.foldl update (Vector.replicate n 0)


private def insertEverywhere (a : α) : List α → List (List α)
  | []      => [[a]]
  | x :: xs => (a :: x :: xs) :: (insertEverywhere a xs).map (x :: ·)


private def perms : List α → List (List α)
  | []      => [[]]
  | x :: xs => (perms xs).flatMap (insertEverywhere x)


private def nonZeroIdx {n : Nat} (counts : Vector Nat n) : List (Fin n) :=
  (List.finRange n).filter fun i => counts[i] > 0


private def greedyRearrange (path: List ColorIndex) : Nat := 
  let counts := countVals path 
  let keys: List ColorIndex := nonZeroIdx counts 
  let repeats := (counts.toList.map (· - 1)).sum * ncolors
  let extra :=  perms keys |>.map distancePath |>.foldl max 0
  repeats + extra


private def task2 : String → Option Nat := Functor.map greedyRearrange ∘ toIndices 


private def readColors (path : System.FilePath) : IO (String) := 
  let lines := IO.FS.lines path
  lines.map fun l => l[0]!


def doDayTwo (path: System.FilePath) : IO (DayResult) := do 
  let color_path: String ← readColors (path)
  return {
    task1 := s!"{task1 color_path}",
    task2 := s!"{task2 color_path}"
  }

  

 

