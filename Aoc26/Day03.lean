import Std

namespace Day03

structure Map where
  n : Nat
  rows: Vector (Vector Bool n) n

def m := some 3

def parseInput (lines: List String) : Map :=
  let parseLine (line : String) : Vector Bool (lines.length) :=
    let row := (line.toList.map (· == '#')).toArray
    if h : row.size = lines.length then
      ⟨row, h⟩
    else
      panic! "invalid map"

  ⟨lines.length, lines.toArray.toVector.map parseLine⟩

abbrev Square := ((Nat × Nat) × (Nat × Nat) × (Nat × Nat) × (Nat × Nat))
def checkSquare (m: Map) (square: Square) : Nat :=
  let rows := m.rows
  let (a, b, c, d) := square
  if [
    rows[a.1]![a.2]!,
    rows[b.1]![b.2]!,
    rows[c.1]![c.2]!,
    rows[d.1]![d.2]!,
  ].all id
  then 1
  else 0

def makeSquare (a: Nat × Nat) (sz: Nat) : Square :=
  let (x, y) := a
  (
    (y, x),
    (y + sz - 1, x),
    (y + sz - 1, x + sz - 1),
    (y, x + sz - 1),
  )

def part1 (m : Map) : Int :=
  let n := m.n
  let args : List (Nat × Nat × Nat) :=
    (List.range (n - 1)).flatMap fun x =>
      (List.range (n - 1)).flatMap fun y =>
        (List.range' 2 (n - max x y - 1)).map fun sz =>
          (x, y, sz)

  args.map (fun (x, y, sz) => checkSquare m (makeSquare (x, y) sz))
  |> List.sum

def rotate (a: Nat × Nat) (sz n i: Nat) : Option Square :=
  -- sz is square size
  -- n is map size
  -- i is the rotation index
  let (dy, dx) : Int × Int := (sz - 1 - i, i)
  let candidate : List (Int × Int) := [
    (dy, dx),
    (-dx, dy),
    (-dy, -dx),
  ].scanl (fun x y => (x.1 + y.1, x.2 + y.2)) (a.1, a.2)

  do
    guard (candidate.all (fun (x, y) => x ≥ 0 && x ≤ n-1 && y ≥ 0 && y ≤ n-1))
    let [x, y, z, w] := candidate.map (Prod.map Int.toNat Int.toNat) | none
    pure (x, y, z, w)

def checkRotatedSquares (m: Map) (a: Nat × Nat) (sz: Nat) : Nat :=
  ([0:sz-1].toList.filterMap $ rotate a sz m.n).map (checkSquare m) |>.sum

def part2 (m: Map) : Int :=
  let n := m.n
  let args : List (Nat × Nat × Nat) :=
    (List.range (n - 1)).flatMap fun x =>
      (List.range (n - 1)).flatMap fun y =>
        (List.range' 2 (n - 1)).map fun sz =>
          (x, y, sz)

  args.map (fun (x, y, sz) => checkRotatedSquares m (x, y) sz)
  |>.sum

end Day03
