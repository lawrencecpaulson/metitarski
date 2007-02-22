(* ========================================================================= *)
(* SETS OF STRINGS                                                           *)
(* Copyright (c) 2002-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

(*
app load ["Useful", "Stringmap", "Stream"];
*)

(*
*)
structure Stringset :> Stringset =
struct

infix |-> ##;

open Useful;

structure M = Stringmap;

type 'a stream = 'a Stream.stream;

datatype stringset = STRINGSET of unit M.stringmap;

val empty = STRINGSET (M.empty ());

fun size (STRINGSET m) = M.size m;

fun add s (STRINGSET m) = STRINGSET (M.insert (s,()) m);

fun member s (STRINGSET m) = Option.isSome (M.peek m s);

fun union (STRINGSET m1) (STRINGSET m2) = STRINGSET (M.union #2 m1 m2);

fun intersect (STRINGSET m1) (STRINGSET m2) = STRINGSET (M.inter #2 m1 m2);

fun filter p (STRINGSET m) = STRINGSET (M.filter (p o fst) m);

fun foldl f b (STRINGSET m) = M.foldl (fn (s,(),x) => f (s,x)) b m;

fun foldr f b (STRINGSET m) = M.foldr (fn (s,(),x) => f (s,x)) b m;

fun to_stream (STRINGSET m) = Stream.map fst (M.to_stream m);

fun from_stream s = STRINGSET (M.from_stream (Stream.map (fn x => (x,())) s));

fun pp max = pp_map (fn STRINGSET m => m) (M.pp max (pp_map fst pp_string));

fun transduce {initial = i, transition = t, accept = a} (STRINGSET m) =
    let
      fun a' ((),s) = map (fn cl => (cl,())) (a s)
      val m = M.transduce {initial = i, transition = t, accept = a'} m
      val m = M.transform (K ()) m
    in
      STRINGSET m
    end;

fun within t f b (STRINGSET m) = M.within t (fn (i,s,(),z) => f (i,s,z)) b m;

end
