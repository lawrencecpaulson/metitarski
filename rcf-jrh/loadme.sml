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

(* ------------------------------------------------------------------------- *)
(* First order logic.                                                        *)
(* ------------------------------------------------------------------------- *)

use "fol.sml";              (* Basic first order logic stuff                *)
use "skolem.sml";           (* Prenex and Skolem normal forms               *)

(* ------------------------------------------------------------------------- *)
(* Equality handling.                                                        *)
(* ------------------------------------------------------------------------- *)

use "order.sml";          (* Simple term orderings including LPO          *)

(* ------------------------------------------------------------------------- *)
(* Decidable problems.                                                       *)
(* ------------------------------------------------------------------------- *)

use "qelim.sml";           (* Quantifier elimination basics                *)
use "cooper.sml";           (* Cooper's algorithm for Presburger arith.     *)
use "complex.sml";          (* Complex quantifier elimination               *)
use "real.sml";             (* Real quantifier elimination                  *)
