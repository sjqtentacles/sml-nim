(* nim.sml — Nim and Sprague-Grundy combinatorial game theory *)
structure Nim :> NIM =
struct

  fun nimValue heaps =
    Word.toInt (List.foldl (fn (h, acc) => Word.xorb (acc, Word.fromInt h))
                           0w0 heaps)

  fun isLosing heaps = nimValue heaps = 0

  fun winningMove heaps =
    let
      val xorSum = nimValue heaps
    in
      if xorSum = 0 then NONE
      else
        let
          fun try [] _ = NONE
            | try (h::hs) idx =
                let val newH = Word.toInt (Word.xorb (Word.fromInt h,
                                                      Word.fromInt xorSum))
                in  if newH < h then SOME (idx, newH)
                    else try hs (idx + 1)
                end
        in try heaps 0 end
    end

  fun applyMove heaps heap newSize =
    let fun go [] _ = []
          | go (h::hs) i = (if i = heap then newSize else h) :: go hs (i+1)
    in go heaps 0 end

  fun mex xs =
    let fun go n = if List.exists (fn x => x = n) xs then go (n + 1) else n
    in go 0 end

  (* Grundy value via memoized recursion using an association list *)
  fun grundy moves pos =
    let val successors = moves pos
    in mex (List.map (grundy moves) successors) end

  fun subtractionGrundy sset n =
    let
      val g = Array.array (n + 1, 0)
      fun compute i =
        let val reachable = List.mapPartial (fn s =>
              if i - s >= 0 then SOME (Array.sub (g, i - s)) else NONE) sset
        in Array.update (g, i, mex reachable) end
      val () = List.app compute (List.tabulate (n + 1, fn i => i))
    in Array.foldr (fn (v, acc) => v :: acc) [] g end

  (* Wythoff P-positions: (floor(n*phi), floor(n*phi^2)) for n=0,1,2,...
     phi = (1+sqrt(5))/2 ≈ 1.6180339887
     We use integer arithmetic: phi ~ 1618/1000 *)
  (* Better: iterate to build the set up to max(a,b) *)
  fun isWythoffLosing (a, b) =
    let
      val mx = if a > b then a else b
      (* Build P-positions up to mx *)
      val seen = Array.array (mx + 2, false)
      val ps = ref []
      fun gen () =
        let
          (* find smallest non-P-marked natural number *)
          fun firstFree n =
            if n > mx + 1 then n
            else if Array.sub (seen, n) then firstFree (n + 1)
            else n
          fun loop an =
            if an > mx then ()
            else
              let val bn = firstFree (an + 1)  (* wait: Wythoff: a_n = mex({a_k,b_k}_{k<n}) *)
              (* Actually simpler: a_n = smallest not yet used, b_n = a_n + n *)
              in
                if an <= mx then Array.update (seen, an, true) else () ;
                if bn <= mx + 1 then Array.update (seen, bn, true) else () ;
                ps := (an, bn) :: !ps ;
                loop (an + 1)
              end
        in loop 0 end
      (* Use the closed form instead:
         a_n = floor(n * phi), b_n = floor(n * phi^2) = a_n + n *)
      (* Compute with integer approximation: phi*1000000=1618033 *)
      val phi1M = 1618034   (* slightly over to avoid rounding issues *)
      fun wythoffA n = n * phi1M div 1000000
      fun check () =
        let
          fun go n =
            let val an = wythoffA n
                val bn = an + n
            in  if an > mx andalso bn > mx then false
                else if (a = an andalso b = bn) orelse (a = bn andalso b = an)
                then true
                else go (n + 1)
            end
        in go 0 end
    in check () end

  fun boundedNimLosing k n = n mod (k + 1) = 0

end
