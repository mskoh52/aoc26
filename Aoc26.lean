import Aoc26.Day01
import Aoc26.Day02
import Aoc26.Day03
import Aoc26.Day04
import Aoc26.Day05


abbrev Solver (α : Type) := α → Int
abbrev Parser (α : Type) := List String → α

structure Solution where
  Input: Type
  part1: Solver Input
  part2: Solver Input
  parseInput: Parser Input

instance : Inhabited Solution where
  default := {
    Input := Unit
    part1 := fun _ => 0
    part2 := fun _ => 0
    parseInput := fun _ => ()
  }

def solutions : Array Solution := #[
  ⟨_, Day01.part1, Day01.part2, Day01.parseInput⟩,
  ⟨_, Day02.part1, Day02.part2, Day02.parseInput⟩,
  ⟨_, Day03.part1, Day03.part2, Day03.parseInput⟩,
  ⟨_, Day04.part1, Day04.part2, Day04.parseInput⟩,
  ⟨_, Day05.part1, Day05.part2, Day05.parseInput⟩,
]

def solution (day part : Nat) : List String → Int :=
  if day == 0 then panic! "Invalid day"
  else
    let ⟨_, part1, part2, parseInput⟩ := solutions[day - 1]!
    match part with
    | 1 => (part1 ∘ parseInput)
    | 2 => (part2 ∘ parseInput)
    | _ => panic! "Invalid part"
