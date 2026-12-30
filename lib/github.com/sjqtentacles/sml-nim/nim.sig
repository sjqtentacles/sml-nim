(* nim.sig — Nim and Sprague-Grundy impartial game theory *)
signature NIM =
sig
  (* Raised for arguments that are not a position or a game: a negative heap
     (nimValue, isLosing, winningMove), or a negative coin count or an amount
     below 1 (subtractionGrundy). *)
  exception Invalid of string

  (* ---- Nim ---- *)
  (* nimValue: XOR-sum of all heap sizes; 0 = previous player won (P-position) *)
  val nimValue    : int list -> int

  (* Is this position a P-position (previous player wins = losing for mover)? *)
  val isLosing    : int list -> bool

  (* Return a winning move (SOME (heap, newSize)) or NONE if already losing *)
  val winningMove : int list -> (int * int) option

  (* Apply a move: replace heaps.(heap) with newSize *)
  val applyMove   : int list -> int -> int -> int list

  (* ---- Sprague-Grundy ---- *)
  (* Compute the Grundy (mex) value of a position in any finite impartial game.
     'moves' returns the list of positions reachable in one move. *)
  val grundy      : (''a -> ''a list) -> ''a -> int

  (* Minimum excludant of a list of non-negative ints *)
  val mex         : int list -> int

  (* ---- Subtraction games ---- *)
  (* A subtraction game with subtraction set S (every s >= 1): from n coins,
     remove any s in S.
     Returns the Grundy sequence g(0), g(1), ..., g(n). *)
  val subtractionGrundy : int list -> int -> int list

  (* ---- Wythoff's game ---- *)
  (* isWythoffLosing (a, b): true if (a, b) is a P-position in Wythoff's game;
     false if either heap is negative *)
  val isWythoffLosing : int * int -> bool

  (* ---- Nim with k-bounded moves (Bounded Nim) ---- *)
  (* boundedNimLosing k n: P-position iff n mod (k+1) = 0 *)
  val boundedNimLosing : int -> int -> bool
end
