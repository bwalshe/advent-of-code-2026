structure DayResult where 
  task1 : String
  task2 : String  
deriving Repr 

def toStringDayResult (result : DayResult) : String :=
  s!"Task1: {result.task1}\nTask2: {result.task2}"


instance : ToString DayResult where
  toString := toStringDayResult

