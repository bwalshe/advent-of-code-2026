import Std.Data.HashSet 

import Aoc.Common

open Std 


private abbrev Point := Prod Nat Nat
private abbrev Square := Vector Point 4


private structure Grid where
  points : HashSet Point
  width : Nat


private def Grid.contains (g: Grid) (s: Square) : Bool :=
    s.all g.points.contains


private def Grid.fromList (points: List Point) (h: points ≠ []): Grid :=
  let maxes := points.map $ Function.uncurry max
  have h' : maxes ≠ [] := by simp [maxes, h]
  let width: Nat := maxes.max h' 
  ⟨HashSet.ofList points, width⟩


private def squareAtPoint (p: Point) (w: Nat) (r: Fin w): Square :=
  let (i, j) := p
  #v[(i, j + r), (i + w - r, j), (i + r, j + w), (i + w, j + w - r)]


private def allSquaresAtPoint (p: Point) (w: Nat) [NeZero w]: Array Square :=
    squareAtPoint p w <$> Array.finRange w


private def singleSquareAtPoint (p : Point) (w : Nat) [NeZero w] : Array Square :=
  #[squareAtPoint p w 0]


private def countSquaresAtPoint (grid: Grid) (p: Point) (rotate: Bool := false): Nat :=
  let (i, j) := p
  let k := grid.width - (max i j)
  let countFn := fun squares => Array.size $ squares.filter fun s => grid.contains s
  let genFn := if rotate then allSquaresAtPoint p else singleSquareAtPoint p
  Array.sum $ (fun w => countFn $ genFn (w + 1)) <$> Array.range k


private def countSquares (grid:Grid) (rotate: Bool) : Nat :=
  let coords := (List.range grid.width).flatMap (fun i => (List.range grid.width).map (fun j => (i, j)))
  coords.foldl (fun acc p => acc + countSquaresAtPoint grid p rotate) 0


private def pointsOnLine (line: (String × Nat)) : Array Point :=
  let (line', i) := line
  let charPoints: Array (Char × Point) := line'.chars.toArray.zipIdx.map fun (c, j) => (c, (i, j))
  charPoints.filterMap fun (c, p) => if c=='#' then some p else none


private def readGrid (path : System.FilePath) : IO Grid := do
  let lines ← IO.FS.lines path
  let points := Array.toList $ lines.zipIdx.flatMap pointsOnLine
  if h: points ≠ [] then
    pure $ Grid.fromList points h
  else
    throw <| IO.userError s!"Failed to generate a grid"


def doDayThree (path: System.FilePath) : IO (DayResult) := do
  let grid ← readGrid path
  return {
    task1 := s!"{countSquares grid false}"
    task2 := s!"{countSquares grid true}"
  }
