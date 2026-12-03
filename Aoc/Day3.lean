import Std.Data.HashSet 

import Aoc.Common

open Std 


private abbrev Point := Prod Nat Nat 
private abbrev Square := Vector Point 4

private structure Grid where 
  points : HashSet Point 
  width : Nat 

def containsAll {α: Type u} [BEq α] [Hashable α] (s: HashSet α) (vals: Vector α n) : Bool :=
    (vals.toList.map (fun v => s.contains v)).and 

def Grid.contains (g: Grid) (s: Square) : Bool :=
    containsAll g.points s 


def Grid.fromList (points: List Point): Option Grid :=
  if h: points ≠  [] then 
    let maxes := points.map fun (a, b) => max a b
    have h' : maxes ≠ [] := by simp [maxes, h]
    let width: Nat := maxes.max h' 
    some ⟨HashSet.ofList points, width⟩ 
  else
    none 


def squareAtPoint (p: Point) (w: Nat) (r:Nat) : Square :=
  let (i, j) := p 
  #v[(i, j + r), (i + w - r, j), (i + r, j + w), (i + w, j + w - r)]

def allSquaresAtPoint (p: Point) (w: Nat) : Array Square := 
  squareAtPoint p w <$> Array.range w 


def countSquaresAtPoint (grid: Grid) (p: Point) (rotate: Bool := false): Nat :=
  let (i, j) := p
  let k := grid.width - (max i j)
  let countFn: Array Square → Nat := fun squares => Array.size $ squares.filter fun s => grid.contains s 
  let genFn := if rotate then allSquaresAtPoint p else fun w => Array.singleton $ squareAtPoint p w 0 
  Array.sum $ (Array.range' 1 k).map (countFn ∘ genFn)


def countSquares (grid:Grid) (rotate: Bool) : Nat := 
  let coords := (List.range grid.width).flatMap (fun i => (List.range grid.width).map (fun j => (i, j)))
  coords.foldl (fun acc p => acc + countSquaresAtPoint grid p rotate) 0


def pointsOnLine (line: (String× Nat)) : Array Point :=
  let (line', i) := line
  let charPoints: Array (Char × Point) := line'.toList.toArray.zipIdx.map fun (c, j) => (c, (i,j))
  charPoints.filterMap fun (c, p) => if c=='#' then some p else none 


def readGrid (path : System.FilePath) : IO Grid := do
  let lines ← IO.FS.lines path
  let points := lines.zipIdx.flatMap pointsOnLine 
  match Grid.fromList $ points.toList with 
  | some grid => return grid 
  | none => throw <| IO.userError s!"Failed to generate a grid" 


def doDayThree (path: System.FilePath) : IO (DayResult) := do 
  let grid ← readGrid path
  return {
    task1 := s!"{countSquares grid false}"
    task2 := s!"{countSquares grid true}"
  }


