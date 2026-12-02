def colorIndex (c : Char) : Nat :=
  match c with
  | 'r' => 0
  | 'o' => 1
  | 'y' => 2
  | 'g' => 3
  | 'b' => 4
  | 'v' => 5
  | _   => 6

def stepCost (current target : Nat) : Nat :=
  let distance := (target + 6 - current) % 6
  if distance == 0 then 6 else distance

def solve (input : String) : Nat := Id.run do
  let mut current := 0
  let mut total := 0

  for c in input.toList do
    let target := colorIndex c
    if target < 6 then -- skip trailing newline
      total := total + stepCost current target
      current := target
  return total

#eval solve <$> IO.FS.readFile "Day02/input.txt"
