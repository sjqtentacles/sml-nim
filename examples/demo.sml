(* examples/demo.sml — sml-nim *)
val () =
  let
    val () = print "=== Nim ===\n"
    val () = print ("nimValue [1,2,3] = " ^ Int.toString (Nim.nimValue [1,2,3]) ^ " (P-position: draw)\n")
    val () = print ("nimValue [1,2]   = " ^ Int.toString (Nim.nimValue [1,2]) ^ " (winning)\n")
    val () = (case Nim.winningMove [1,2] of
                NONE => print "no winning move\n"
              | SOME (h,n) => print ("Winning move: reduce heap " ^ Int.toString h ^
                                     " to " ^ Int.toString n ^ "\n"))

    val () = print "\n=== Subtraction game {1,2}: Grundy sequence g(0..8) ===\n"
    val gs = Nim.subtractionGrundy [1,2] 8
    val () = print (String.concatWith "," (List.map Int.toString gs) ^ "\n")

    val () = print "\n=== Wythoff P-positions (first 6) ===\n"
    val pts = [(0,0),(1,2),(2,1),(3,5),(4,7),(6,10)]
    val () = List.app (fn (a,b) =>
      print ("(" ^ Int.toString a ^ "," ^ Int.toString b ^ ") losing=" ^
             (if Nim.isWythoffLosing (a,b) then "true" else "false") ^ "\n"))
      pts
  in () end
