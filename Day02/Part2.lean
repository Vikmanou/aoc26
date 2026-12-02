def colorIndex (c : Char) : Nat :=
  match c with
  | 'r' => 0
  | 'o' => 1
  | 'y' => 2
  | 'g' => 3
  | 'b' => 4
  | 'v' => 5
  | _   => 6

def countColors (input : String) : Array Nat := Id.run do
  let mut counts : Array Nat := #[0, 0, 0, 0, 0, 0]
  for c in input.toList do
    let index := colorIndex c
    if index < 6 then -- skip trailing newline
      counts := counts.set! index (counts[index]! + 1)
  return counts

def pickNext (counts : Array Nat) (current : Nat) : Option (Prod Nat Nat) := Id.run do
  for distance in [6, 5, 4, 3, 2, 1] do
    let target := (current + distance) % 6
    if counts[target]! > 0 then
      return some (target, distance)
  return none

def solve (input : String) : Nat := Id.run do
  let mut counts := countColors input
  let mut current := 0
  let mut total := 0

  let mut instructionCount := 0
  for count in counts do
    instructionCount := instructionCount + count

  for _ in [0:instructionCount] do
    match pickNext counts current with
    | some (target, distance) => do
        total := total + distance
        counts := counts.set! target (counts[target]! - 1)
        current := target
    | none => break
  return total

#eval solve <$> IO.FS.readFile "Day02/input.txt"
