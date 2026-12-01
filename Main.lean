import Aoc.Day1


def main (args : List String): IO Unit := do
  match args with
  | [path] =>
      let result <- do_day_1 path 
      IO.println s!"{result}"
  | _ => IO.println s!"Unrecognised args: {args}"
