import Std

namespace Day02

def parseInput (lines: List String) : List $ Fin 6 :=
  lines[0]!.toList.map (match · with
    | 'r' => 0
    | 'o' => 1
    | 'y' => 2
    | 'g' => 3
    | 'b' => 4
    | 'v' => 5
    | _ => panic! "unknown waypoint type"
  )

private def move (pos : Fin 6) (waypoints : List $ Fin 6) (total : Nat) : Int :=
  match waypoints with
  | w :: ws => move w ws (total + (w - pos - 1).val + 1)
  | [] => total

def part1 (waypoints : List $ Fin 6) : Int :=
  move 0 waypoints 0

private def sort (waypoints : List $ Fin 6) : List $ Fin 6 :=
  waypoints.mergeSort (fun a b => (a - 1).val + 1 ≥ (b - 1).val + 1)

def part2 (waypoints : List $ Fin 6) : Int :=
  move 0 (sort waypoints) 0

end Day02
