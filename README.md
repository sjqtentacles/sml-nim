# sml-nim

[![CI](https://github.com/sjqtentacles/sml-nim/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-nim/actions/workflows/ci.yml)

Pure Standard ML **Nim and Sprague-Grundy combinatorial game theory**: multi-heap Nim (XOR strategy), Sprague-Grundy values (`grundy`/`mex`), subtraction games, Wythoff's game, and bounded Nim.

No dependencies. Byte-identical under **MLton** and **Poly/ML**.

## Running `make example` prints:

```
=== Nim ===
nimValue [1,2,3] = 0 (P-position: draw)
nimValue [1,2]   = 3 (winning)
Winning move: reduce heap 1 to 1

=== Subtraction game {1,2}: Grundy sequence g(0..8) ===
0,1,2,0,1,2,0,1,2

=== Wythoff P-positions (first 6) ===
(0,0) losing=true
(1,2) losing=true
(2,1) losing=true
(3,5) losing=true
(4,7) losing=true
(6,10) losing=true
```

## API

```sml
exception Invalid of string   (* negative heap, or a subtraction amount < 1 *)

val nimValue          : int list -> int             (* XOR of all heaps *)
val isLosing          : int list -> bool
val winningMove       : int list -> (int * int) option  (* (heap, newSize) *)
val applyMove         : int list -> int -> int -> int list
val mex               : int list -> int
val grundy            : (''a -> ''a list) -> ''a -> int
val subtractionGrundy : int list -> int -> int list
val isWythoffLosing   : int * int -> bool
val boundedNimLosing  : int -> int -> bool
```

## Build & test

```sh
make test && make test-poly && make example
```

## Tests

**53 deterministic checks**: Nim XOR values including [1,2,3]=0 and [4,5,6,7]=0, winning-move extraction, mex, Grundy values for single-heap Nim, subtraction game {1,2} sequence 0,1,2,0,1,2,..., Wythoff P-positions (against brute force and with large heaps), rejected input, bounded Nim k=2.

## License

MIT. See [LICENSE](LICENSE).
