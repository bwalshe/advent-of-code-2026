import Aoc.Day1
import Aoc.Day2


def main (args : List String): IO Unit := do
  match args with
  | [path] =>
      let result <- doDayTwo path 
      IO.println s!"{result}"
  | _ => IO.println s!"Unrecognised args: {args}"
