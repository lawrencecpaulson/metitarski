(* VectorSlice -- Future SML Basis Library *)

structure VectorSlice :> VectorSlice =
struct

(* interactive mode
app load ["Vector", "Useful"];
*)

structure V = Vector;

type 'a slice = 'a V.vector * int * int;

fun base s = s;

fun length (_, _, l) = l;

fun sub ((v, b, _), i) = V.sub (v, b + i);

fun full v = (v, 0, V.length v);

fun subslice ((v, b, l), b', NONE) =
  let
    val l' = l - b'
    val _ = 0 <= l' orelse raise Subscript
  in
    (v, b + b', l')
  end
  | subslice ((v, b, l), b', SOME l') =
  let
    val _ = b' + l' <= l orelse raise Subscript
  in
    (v, b + b', l')
  end;

fun slice (v, b, l) = subslice (full v, b, l);

fun len_concat [] n = raise Subscript
  | len_concat ((s as (_, _, l)) :: rest) n =
  if n < l then sub (s, n) else len_concat rest (n - l);

fun concat l =
  let
    val len = foldl (fn (h, t) => length h + t) 0 l
  in
    V.tabulate (len, len_concat l)
  end;

fun vector (s as (v, b, l)) =
  if b = 0 andalso l = V.length v then v
  else concat [s];

fun isEmpty (_, _, 0) = true
  | isEmpty _ = false;

fun getItem (_, _, 0) = NONE
  | getItem (v, b, l) = SOME (V.sub (v, b), (v, b + 1, l - 1));

fun revGetItem (_, _, 0) = NONE
  | revGetItem (v, b, l) =
  let
    val l' = l - 1
  in
    SOME ((v, b, l'), V.sub (v, b + l'))
  end;

fun app f (v, b, l) = V.appi (fn (_, x) => f x) (v, b, SOME l);

fun map f (v, b, l) = V.mapi (fn (_, x) => f x) (v, b, SOME l);

fun drop1of3 (_, b, c) = (b, c);

fun foldl f e (v, b, l) = V.foldli (f o drop1of3) e (v, b, SOME l);

fun foldr f e (v, b, l) = V.foldri (f o drop1of3) e (v, b, SOME l);

end
