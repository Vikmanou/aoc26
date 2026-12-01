import Std.Data.HashMap

def parseLine (line : String) : Option Nat :=
  line.trimAscii.copy.toNat?

def parse (input : String) : List Nat :=
  let lines := input.splitOn "\n"
  lines.filterMap parseLine

def addOne (m : Std.HashMap Nat Nat) (id : Nat) : Std.HashMap Nat Nat :=
  let current := m.getD id 0
  m.insert id (current + 1)

def count (ids : List Nat) : Std.HashMap Nat Nat :=
  ids.foldl addOne {}

def lessCommon (a b : Nat × Nat) : Bool :=
  a.2 < b.2

def getId (pair : Nat × Nat) : Nat :=
  pair.1

def last3 (counts : Std.HashMap Nat Nat) : List Nat :=
  let pairs := counts.toList
  let sorted := pairs.mergeSort lessCommon
  let best := sorted.take 3
  best.map getId

def multiply (a b : Nat) : Nat :=
  a * b

def product (ids : List Nat) : Nat :=
  ids.foldl multiply 1

def solve (input : String) : Nat :=
  product (last3 (count (parse input)))

#eval solve <$> IO.FS.readFile "Day01/input.txt"
