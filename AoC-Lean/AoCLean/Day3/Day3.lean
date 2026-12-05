-- Day 3
--Part1
def parseMatrix (m: String): Array (Array Nat) :=
 let rows := (m.splitOn "\n").filter (. ≠ "")
 rows.toArray.map fun rows => rows.toList.toArray.map fun m => if m == '#' then 1 else 0

def isSquare (matrix: Array (Array Nat)) (row: Nat) (col: Nat) (side: Nat): Bool :=
 matrix[row]![col]! == 1 && matrix[row+side]![col]! == 1 && matrix[row]![col+side]! == 1 && matrix[row+side]![col+side]! == 1

def countSquare (matrix: Array (Array Nat)): Nat :=
 let m:= matrix.size
 let squares:=
  (List.range m).flatMap fun row =>
   (List.range m).flatMap fun col =>
    (List.range' 1 (m-1)).map fun side =>
     (row, col, side)
  let inMatrix := squares.filter fun (row, col, side) => row + side < m && col + side < m
  inMatrix.countP fun (row, col, side) => isSquare matrix row col side

def main : IO Unit := do
  let input <- IO.FS.readFile "AoCLean/Day3/input.txt"
  let matrix := parseMatrix input
  let output := countSquare matrix
  IO.println output
--Part
