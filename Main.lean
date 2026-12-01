import Aoc.Day1


def main : IO Unit := do
  
  let result <- do_day_1 "data.txt"
  
  IO.println s!"{result}"
