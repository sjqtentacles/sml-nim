(* test.sml — tests for sml-nim
   Reference vectors from combinatorial game theory textbooks. *)
structure Tests =
struct
  open Harness

  fun runAll () =
    let
      (* ---- Nim XOR values ---- *)
      val () = section "nimValue"
      val () = checkInt "empty game = 0"     (0, Nim.nimValue [])
      val () = checkInt "single heap [3]=3"  (3, Nim.nimValue [3])
      val () = checkInt "[1,2,3]=0 (losing)" (0, Nim.nimValue [1,2,3])
      val () = checkInt "[1,1]=0"            (0, Nim.nimValue [1,1])
      val () = checkInt "[2,2]=0"            (0, Nim.nimValue [2,2])
      val () = checkInt "[1,2]=3"            (3, Nim.nimValue [1,2])
      val () = checkInt "[4,5,6,7]=0"        (0, Nim.nimValue [4,5,6,7])

      val () = section "isLosing"
      val () = check "[1,2,3] is losing"   (Nim.isLosing [1,2,3])
      val () = check "[1,2] is winning"    (not (Nim.isLosing [1,2]))
      val () = check "[] is losing (no moves)" (Nim.isLosing [])

      val () = section "winningMove"
      val () = check "[1,2] has winning move" (isSome (Nim.winningMove [1,2]))
      val () = check "[1,2,3] no winning move" (not (isSome (Nim.winningMove [1,2,3])))
      (* [1,2] xor=3; winning move reduces a heap to make xor=0.
         Only move: reduce heap 1 (size 2) to 1. *)
      val () = check "[1,2] wm = (1,1)" (Nim.winningMove [1,2] = SOME (1,1))

      val () = section "applyMove"
      val () = checkIntList "apply" ([1,1,3], Nim.applyMove [1,2,3] 1 1)

      val () = section "mex"
      val () = checkInt "mex [] = 0"       (0, Nim.mex [])
      val () = checkInt "mex [0] = 1"      (1, Nim.mex [0])
      val () = checkInt "mex [0,1] = 2"    (2, Nim.mex [0,1])
      val () = checkInt "mex [0,2] = 1"    (1, Nim.mex [0,2])
      val () = checkInt "mex [1,2,3] = 0"  (0, Nim.mex [1,2,3])

      val () = section "grundy"
      (* Single-heap Nim: grundy(n) = n *)
      fun nimMoves n = List.tabulate (n, fn i => i)  (* can remove 1..n *)
      val () = checkInt "grundy single-heap 0=0" (0, Nim.grundy nimMoves 0)
      val () = checkInt "grundy single-heap 1=1" (1, Nim.grundy nimMoves 1)
      val () = checkInt "grundy single-heap 3=3" (3, Nim.grundy nimMoves 3)

      val () = section "subtraction game {1,2}"
      (* Grundy sequence for subtraction set {1,2}: period 3, g = 0,1,2,0,1,2,... *)
      val gs = Nim.subtractionGrundy [1,2] 8
      val () = checkIntList "g(0..8)" ([0,1,2,0,1,2,0,1,2], gs)

      val () = section "Wythoff"
      (* P-positions: (0,0),(1,2),(2,1),(3,5),(5,3),(4,7),(7,4),(6,10),(10,6) *)
      val () = check "(0,0) losing" (Nim.isWythoffLosing (0,0))
      val () = check "(1,2) losing" (Nim.isWythoffLosing (1,2))
      val () = check "(2,1) losing" (Nim.isWythoffLosing (2,1))
      val () = check "(3,5) losing" (Nim.isWythoffLosing (3,5))
      val () = check "(1,1) winning" (not (Nim.isWythoffLosing (1,1)))
      val () = check "(2,3) winning" (not (Nim.isWythoffLosing (2,3)))

      val () = section "bounded Nim k=2 (remove 1 or 2)"
      (* P-positions: 0,3,6,9,... *)
      val () = check "n=0 losing" (Nim.boundedNimLosing 2 0)
      val () = check "n=3 losing" (Nim.boundedNimLosing 2 3)
      val () = check "n=6 losing" (Nim.boundedNimLosing 2 6)
      val () = check "n=1 winning" (not (Nim.boundedNimLosing 2 1))
      val () = check "n=4 winning" (not (Nim.boundedNimLosing 2 4))

      val () = section "Wythoff against brute force"
      (* lose[a,b] for all a, b < N, straight from the rules: a position is
         losing when no move (one heap, or both equally) reaches a losing one *)
      val sz = 120
      val lose = Array2.array (sz, sz, false)
      fun upto (n, f) = let fun go i = i <= n andalso (f i orelse go (i + 1)) in go 1 end
      val () =
        Array2.appi Array2.RowMajor
          (fn (a, b, _) =>
             Array2.update (lose, a, b,
               not (upto (a, fn k => Array2.sub (lose, a - k, b))
                    orelse upto (b, fn k => Array2.sub (lose, a, b - k))
                    orelse upto (Int.min (a, b), fn k => Array2.sub (lose, a - k, b - k)))))
          { base = lose, row = 0, col = 0, nrows = NONE, ncols = NONE }
      val () = checkInt "disagreements for all a, b < 120"
        (0, Array2.foldi Array2.RowMajor
              (fn (a, b, l, n) => if Nim.isWythoffLosing (a, b) = l then n else n + 1)
              0 { base = lose, row = 0, col = 0, nrows = NONE, ncols = NONE })

      val () = section "Wythoff with large heaps"
      (* index n = 6765: floor (6765 * phi) = 10945, n = 6766: 10947 *)
      val () = check "(10945,17710) losing" (Nim.isWythoffLosing (10945, 17710))
      val () = check "(17710,10945) losing" (Nim.isWythoffLosing (17710, 10945))
      val () = check "(10946,17711) winning" (not (Nim.isWythoffLosing (10946, 17711)))
      val () = check "(10947,17713) losing" (Nim.isWythoffLosing (10947, 17713))
      val () = check "(0,2147) winning" (not (Nim.isWythoffLosing (0, 2147)))
      val () = check "(0,2^31-1) winning" (not (Nim.isWythoffLosing (0, 2147483647)))
      val () = check "negative heap is not a P-position"
                 (not (Nim.isWythoffLosing (~5, ~5)))

      val () = section "invalid input"
      fun invalid name f =
        check name ((ignore (f ()); false) handle Nim.Invalid _ => true | _ => false)
      val () = invalid "nimValue [-1]" (fn () => Nim.nimValue [~1])
      val () = invalid "nimValue [-1,-1]" (fn () => Nim.nimValue [~1, ~1])
      val () = invalid "isLosing [3,-1]" (fn () => Nim.isLosing [3, ~1])
      val () = invalid "winningMove [-1,3]" (fn () => Nim.winningMove [~1, 3])
      val () = checkInt "largest 32-bit heap" (2147483646, Nim.nimValue [2147483647, 1])
      val () = check "winning move on a large heap"
                 (Nim.winningMove [1, 2147483647] = SOME (1, 1))
      val () = invalid "subtraction amount 0" (fn () => Nim.subtractionGrundy [0, 1] 2)
      val () = invalid "subtraction amount -1" (fn () => Nim.subtractionGrundy [~1] 1)
      val () = invalid "negative coin count" (fn () => Nim.subtractionGrundy [1] ~1)
      val () = invalid "very negative coin count" (fn () => Nim.subtractionGrundy [1] ~2)
      val () = checkIntList "zero coins" ([0], Nim.subtractionGrundy [1] 0)
    in
      Harness.run ()
    end

  val run = runAll
end
