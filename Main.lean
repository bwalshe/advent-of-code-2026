import Aoc.Day1

def parseNats (path : System.FilePath) : IO (List Nat) := do
  let lines ← IO.FS.lines path
  lines.toList.mapM fun line =>
    match line.trimAscii.toNat? with
    | some n => pure n
    | none => throw <| IO.userError s!"not a natural number: '{line}'"

def main : IO Unit := do
  let nums ← parseNats "data.txt"
  let top_3 := task_1 nums
  let bottom_3 := task_2 nums 
  match top_3 with
  | some v => IO.println s!"Task 1: {v}"
  | _ => IO.println "failed to process data"

  match bottom_3 with
  | some v => IO.println s!"Task 1: {v}"
  | _ => IO.println "failed to process data"
