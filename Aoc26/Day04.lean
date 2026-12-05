import Std
import Std.Data.Iterators

namespace Day04

def parseInput (lines: List String) : List String :=
  lines

def bucketByOffset (barcode: String) (s: Nat) : List (List Char) :=
  barcode.toList.zipIdx.groupByKey (fun (_, i) => i % s)
  |>.values.map (fun xs => xs.map (·.1))

def check (barcode : String) (stride : Nat) : Bool :=
  bucketByOffset barcode stride
  |>.map List.eraseDups
  |>.map (fun xs => xs.filter (· != '?'))
  |>.all (·.length ≤ 1)

def minInstructions (barcode : String) : Nat :=
  List.range' 1 barcode.length
  |>.find? (check barcode)
  -- TODO: replace sorry
  -- check with stride = barcode.length divides into one-element lists so uniqueness is guaranteed
  |>.get (by sorry)

def part1 (barcodes : List String) : Int :=
  barcodes.map minInstructions |>.sum

def part2 (barcodes : List String) : Int :=
  minInstructions $ String.join $ barcodes.map (·.trimAscii.toString)

end Day04
