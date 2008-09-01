(* ========================================================================= *)
(* THE KNUTH-BENDIX TERM ORDERING                                            *)
(* Copyright (c) 2002-2006 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

signature KnuthBendixOrder =
sig

(* ------------------------------------------------------------------------- *)
(* The weight of all constants must be at least 1, and there must be at most *)
(* one unary function with weight 0.                                         *)
(* ------------------------------------------------------------------------- *)

type kbo =
     {weight : Name.name -> int,
      subterm_coeff : Name.name -> int,  (*LCP: extension to KBO*)
      precedence : Term.function * Term.function -> order}

val default : kbo

val mk_numeric : Int.int -> Term.term
val dest_numeric : Term.term -> Int.int option
val is_numeric : Term.term -> bool

val mk_rational : Rat.rat -> Term.term
val dest_rational : Term.term -> Rat.rat option
val is_rational : Term.term -> bool

val compare : kbo -> Term.term * Term.term -> order option

end
