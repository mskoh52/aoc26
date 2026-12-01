import Aoc26

inductive Mode where
  | test
  | puzzle

def zeroPad (n : Nat) (width : Nat) : String :=
  String.ofList ((toString n).toList.leftpad width '0')

def main (args : List String) := do
  let (mode, day, part) := match args with
    | ["test", day, part] => (Mode.test, day.toNat!, part.toNat!)
    | ["puzzle", day, part] => (Mode.puzzle, day.toNat!, part.toNat!)
    | _ => (Mode.test, 1, 1)
  let contents ← IO.FS.readFile (match mode with
    | Mode.test => String.append "/Users/mkoh/src/advent-of-code-26/test_inputs/day" $ String.append (zeroPad day 2) ".txt"
    | Mode.puzzle => String.append "/Users/mkoh/src/advent-of-code-26/puzzles/day" $ String.append (zeroPad day 2) ".txt")
  let lines := (contents.trimAscii.toString.splitOn "\n")
  let data := lines.map String.toInt!
  IO.println $ solution day part data
