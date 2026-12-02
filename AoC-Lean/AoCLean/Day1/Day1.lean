def inputToString (s : String): List String :=
  (s.trimAscii.toString.splitOn "\n")

def stringToNat (n : String): Nat :=
 (n.toNat!)

def sortList (s : List Nat): List Nat :=
 s.mergeSort

def iterate (current : Nat) (i: Nat) (final : List Nat): List (Nat × Nat) :=
 match final with
  | [] => [(current, i)]
  | a :: final => if a == current then iterate current (i+1) final else (current, i) :: iterate a 1 final

def countList (c : List Nat): List (Nat × Nat) :=
 match c with
 | [] => []
 | a :: final => iterate a 1 final

 def sortPairs (s : List (Nat × Nat)): List (Nat × Nat) :=
 s.mergeSort (fun p q => p.2 > q.2)

def main : IO Unit := do
  let input <- IO.FS.readFile "AoCLean/Day1/input.txt"
  let list := inputToString input
  let listNat := list.map stringToNat
  let listSorted := sortList listNat
  let listCounted := countList listSorted
  let output := sortPairs listCounted
  IO.println output

#eval 590 * 535 * 655 -- Pure laziness

--- Part 2
#eval 409 * 424 * 145 --- Again super lazy, but I guess this is one advantage of using a sort?
