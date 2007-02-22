(* ========================================================================= *)
(* Load theorem proving example code into OCaml toplevel.                    *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

(* ------------------------------------------------------------------------- *)
(* Basic background.                                                         *)
(* ------------------------------------------------------------------------- *)

use "lib.sml";;              (* Utility functions                            *)
use"rat.sml";
use "intro.sml";            (* Trivial example from the introduction        *)

(* ------------------------------------------------------------------------- *)
(* General type of formulas, parser and printer (used for prop and FOL).     *)
(* ------------------------------------------------------------------------- *)

use "formulas.sml";

(* ------------------------------------------------------------------------- *)
(* Propositional logic.                                                      *)
(* ------------------------------------------------------------------------- *)

use "prop.sml";             (* Basic propositional logic stuff              *)
(*use "propexamples.sml";*)     (* Generate tautologies                         *)
(*use "defcnf.sml";*)          (* Definitional CNF                             *)
(*use "dp.sml"; *)             (* Davis-Putnam procedure                       *)
(*use "stal.ml";; *)            (* Stalmarck's algorithm                        *)
(*use "bdd.ml";; *)             (* Binary decision diagrams                     *)

(* ------------------------------------------------------------------------- *)
(* First order logic.                                                        *)
(* ------------------------------------------------------------------------- *)

use "fol.sml";              (* Basic first order logic stuff                *)
use "skolem.sml";           (* Prenex and Skolem normal forms               *)
(*use "herbrand.sml";*)         (* Herbrand theorem and mechanization           *)
(*#use "unif.ml";; *)            (* Unification algorithm                        *)
(*#use "tableaux.ml";;*)         (* Tableaux                                     *)
(*#use "resolution.ml";;*)       (* Resolution                                   *)
(*#use "prolog.ml";;*)           (* Horn clauses and Prolog                      *)
(*#use "meson.ml";;  *)          (* MESON-type model elimination                 *)
(*#use "skolems.ml";;*)          (* Skolemizing a set of formulas (theoretical)  *)

(* ------------------------------------------------------------------------- *)
(* Equality handling.                                                        *)
(* ------------------------------------------------------------------------- *)

(*use "equal.sml";*)            (* Naive equality axiomatization                *)
(*use "cong.sml";*)            (* Congruence closure                           *)
(*#use "rewrite.ml";;*)          (* Rewriting                                    *)
use "order.sml";          (* Simple term orderings including LPO          *)
(*#use "completion.ml";;*)       (* Knuth-Bendix completion                      *)
(*#use "orewrite.ml";;*)         (* Ordered rewriting                            *)
(*#use "eqelim.ml";;   *)        (* Equality elimination: Brand transform etc.   *)
(*#use "paramodulation.ml";; *)  (* Paramodulation.                              *)

(* ------------------------------------------------------------------------- *)
(* Decidable problems.                                                       *)
(* ------------------------------------------------------------------------- *)

(*#use "decidable.ml";;*)        (* Some decidable subsets of first-order logic  *)
use "qelim.sml";           (* Quantifier elimination basics                *)
use "cooper.sml";           (* Cooper's algorithm for Presburger arith.     *)
use "complex.sml";          (* Complex quantifier elimination               *)
(*use "grobner.sml";;*)          (* Grobner bases                                *)
use "real.sml";             (* Real quantifier elimination                  *)
