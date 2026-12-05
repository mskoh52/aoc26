import Std

namespace Day01

def parseInput (lines: List String) : List Int :=
  lines.map String.toInt!

private def count : List Int → Std.TreeMap Int Nat → Std.TreeMap Int Nat
  | x :: xs, counts => count xs (counts.alter x (
      fun x => match x with
        | Option.none => Option.some 1
        | Option.some n => Option.some $ n + 1
  ))
  | [], counts => counts

def part1 (data : List Int) : Int :=
  (count data Std.TreeMap.empty).toList.mergeSort (·.2 ≥ ·.2)
  |> List.take 3
  |> List.map (·.1)
  |> List.prod

def part2 (data : List Int) : Int :=
  (count data Std.TreeMap.empty).toList.mergeSort (·.2 ≤ ·.2)
  |> List.take 3
  |> List.map (·.1)
  |> List.prod

end Day01
