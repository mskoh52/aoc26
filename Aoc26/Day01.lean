import Std

def count : List Int → Std.TreeMap Int Nat → Std.TreeMap Int Nat
  | x :: xs, counts => count xs (counts.alter x (
      λ x => match x with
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

def solution : Nat → (List Int → Int)
  | 1 => part1
  | 2 => part2
  | _ => panic! "invalid part number"
