import Aoc.Day4


def main (args : List String): IO Unit := do
  match args with
  | [path] =>
      let result <- doDayFour path 
      IO.println s!"{result}"
  | _ => IO.println s!"Unrecognised args: {args}"
