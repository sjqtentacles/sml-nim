(* nim.sml — Nim and Sprague-Grundy combinatorial game theory *)
structure Nim :> NIM =
struct

  exception Invalid of string

  fun xor (a, b) =
    Int.fromLarge (IntInf.xorb (Int.toLarge a, Int.toLarge b))

  fun nimValue heaps =
    if List.exists (fn h => h < 0) heaps then raise Invalid "negative heap"
    else List.foldl xor 0 heaps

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
                let val newH = xor (h, xorSum)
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
      val () = if n < 0 then raise Invalid "negative number of coins" else ()
      val () = if List.exists (fn s => s < 1) sset
               then raise Invalid "subtraction amount below 1" else ()
      val g = Array.array (n + 1, 0)
      fun compute i =
        let val reachable = List.mapPartial (fn s =>
              if i - s >= 0 then SOME (Array.sub (g, i - s)) else NONE) sset
        in Array.update (g, i, mex reachable) end
      val () = List.app compute (List.tabulate (n + 1, fn i => i))
    in Array.foldr (fn (v, acc) => v :: acc) [] g end

  (* The P-positions are (floor (n*phi), floor (n*phi) + n), n = 0, 1, 2, ...,
     phi = (1 + sqrt 5) / 2, in either order. With a <= b and n = b - a, the
     test a = floor (n*phi) is a <= n*phi < a + 1, that is
     x <= n * sqrt 5 < x + 2 for x = 2a - n; squaring keeps it in integers. *)
  fun isWythoffLosing (a, b) =
    let
      val (lo, hi) = if a <= b then (a, b) else (b, a)
    in
      lo >= 0 andalso
      let
        val a = Int.toLarge lo
        val n = Int.toLarge hi - a
        val x = 2 * a - n
        val r = 5 * n * n
      in x >= 0 andalso x * x <= r andalso r < (x + 2) * (x + 2) end
    end

  fun boundedNimLosing k n = n mod (k + 1) = 0

end
