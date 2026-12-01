import Aoc26.Day01

abbrev Solver := List Int → Int

def solutions : Array (Prod Solver Solver) := #[
  ⟨Day01.part1, Day01.part2⟩,
  -- ⟨Day02.part1, Day02.part2⟩
]

def solution (day part : Nat) : List Int → Int :=
  if day == 0 then panic! "Invalid day"
  else
    let s := solutions[day - 1]!
    match part with
    | 1 => s.1
    | 2 => s.2
    | _ => panic! "Invalid part"
