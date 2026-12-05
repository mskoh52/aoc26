import Std

namespace Day05

inductive Op where
  | Val (x : Nat)
  | Mul (x : Nat)
  | Div (x : Nat)
  | Chg (x y : String)
  | Oct
  | Del
  deriving Repr, Inhabited

open Op  -- makes the constructors available without Op namespace

def parseInput (lines: List String) : List Op :=
  let rawButtons := match lines with
    | [l] => l.splitOn " "
    | _ => panic! "unexpected input format"

  rawButtons.map $ (match · with
    | "[oct]" => Oct
    | "[bksp]" => Del
    | s =>
        if s.startsWith "[*" then Mul (s.drop 2 |>.dropEnd 1).toNat!
        else if s.startsWith "[/" then Div (s.drop 2 |>.dropEnd 1).toNat!
        else if s.contains "->" then (
          match (s.drop 1 |>.dropEnd 1).toString.splitOn "->" with
            | [x, y] => Chg x y
            | _ => panic! "error while parsing a Chg"
        )
        else if s.startsWith "[" then Val (s.drop 1 |>.dropEnd 1).toNat!
        else panic! "unknown button"
    )

def apply (screen : Nat) (op : Op) : Nat :=
  match op with
  | Val x => screen * 10 + x
  | Op.Mul x => screen * x
  | Op.Div x => screen / x
  | Chg x y => toString screen |>.replace x y |>.toNat!
  | Oct => Nat.toDigits 8 screen |> String.ofList |>.toNat!
  | Del => screen / 10

def combinations (l : List α) (n : Nat) : List $ List α :=
  let rec combos' : Nat → (List $ List α)
    | 0 => []
    | 1 => l.map ([·])
    | n + 1 => combos' n |>.flatMap (fun xs =>
        l.map (fun new => xs ++ [new])
      )

  combos' n

def part1 (buttons : List Op) : Int :=
  (combinations buttons 3).map (fun bs =>
    bs.foldl apply 0
  ) |>.map Int.ofNat |>.eraseDups |>.sum

def safeApply (screen : Nat) (op : Op) : Nat :=
  let next := apply screen op
  if next < 10000 then next else screen

def apply2 (buttons : List Op) (screen : Nat) (op : Op) : StateM (Std.HashSet Nat) Unit := do
  let newValue := safeApply screen op
  let seen ← get
  if seen.contains newValue
  then pure ()
  else
    set $ seen.insert newValue
    buttons.forM (apply2 buttons newValue)
decreasing_by sorry

def applyTree (buttons : List Op) (screen : Nat) : StateM (Std.HashSet Nat) Unit := do
  buttons.forM (apply2 buttons screen)

def part2 (buttons : List Op) : Int :=
  let (_, s) := (applyTree buttons 0).run ({0} : Std.HashSet Nat)
  s.toList.sum

end Day05
