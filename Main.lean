import Aoc.Day3


def main (args : List String): IO Unit := do
  match args with
  | [path] =>
      let result <- doDayThree path 
      IO.println s!"{result}"
  | _ => IO.println s!"Unrecognised args: {args}"
