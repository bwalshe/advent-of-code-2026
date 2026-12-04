import Aoc.Common

private inductive Color where
| red
| orange  
| yellow
| green
| blue
| violet
| any
deriving DecidableEq, Repr


private def Color.pick (a: Color) (b: Color) : Option Color := 
  match (a, b) with
  | (a, Color.any) => some a 
  | (Color.any, b) => some b 
  | (a, b) => if a == b then some a else none


private abbrev Block n := Vector Color n 

private abbrev blockOfSize (n: Nat) : Block n := Vector.replicate n Color.any


private def toChunks (barcode: Block n) (chunkSize : Nat) [NeZero chunkSize]: List (Block chunkSize) :=
  let count := max 1 ((barcode.size + chunkSize - 1) / chunkSize)
  (List.range count).map fun i =>
    Vector.ofFn fun j : Fin chunkSize =>
      barcode.getD (i * chunkSize + j.val) Color.any


private def combine (block1: Block n) (block2: Block n): Option (Block n) :=
  (block1.zip block2).mapM (Function.uncurry Color.pick)


private def canMatch (barcode: Block n) (l: Nat) [NeZero l] : Bool :=
  let chunks := toChunks barcode l 
  chunks.foldlM combine (blockOfSize l) |>.isSome


private def findShortestBlock (barcode: Block n) : Nat :=
  match (List.range (barcode.size - 1)).find? fun i => canMatch barcode (i+1) with 
  | some result => result + 1 
  | none => n 
 

private def Color.fromChar (c: Char) : Option Color :=
  match c with 
  | 'r' => some Color.red
  | 'o' => some Color.orange  
  | 'y' => some Color.yellow
  | 'g' => some Color.green
  | 'b' => some Color.blue
  | 'v' => some Color.violet
  | '?' => some Color.any
  | _ => none


private def shortestForString (s: String) : Option (Nat) :=
    let chars := s.toList.toArray
    let barcode :=  chars.toVector.mapM Color.fromChar 
    findShortestBlock <$> barcode


private def taskOne(lines: Array String) : Option Nat :=
  let counts := lines.mapM shortestForString
  Array.sum <$> counts

private def taskTwo(lines: Array String) : Option Nat :=
  let chars := lines.flatMap fun s => s.toList.toArray
  let barcode :=  chars.toVector.mapM Color.fromChar 
  findShortestBlock <$> barcode

def doDayFour(path: System.FilePath) : IO (DayResult) := do 
  let lines ← IO.FS.lines path 
  return {
    task1 := s!"{taskOne lines}",
    task2 := s!"{taskTwo lines}"
  }
