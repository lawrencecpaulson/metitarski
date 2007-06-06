(* ========================================================================= *)
(* THE RESOLUTION PROOF PROCEDURE                                            *)
(* Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

signature Resolution =
sig

type 'a pp    = 'a Useful.pp
type thm      = Thm.thm
type units    = Units.units
type clause   = Clause.clause
type distance = Support.distance

type parameters =
  {clause_parm : Clause.parameters,
   set_parm    : Clauseset.parameters,
   sos_parm    : Support.parameters}

type 'a parmupdate = ('a -> 'a) -> parameters -> parameters
val defaults           : parameters
val update_clause_parm : Clause.parameters parmupdate
val update_set_parm    : Clauseset.parameters parmupdate
val update_sos_parm    : Support.parameters parmupdate

(* Resolution *)
type resolution
val new       : parameters * units * thm list * thm list -> resolution
val dest      : resolution -> {set : Clauseset.clauseset, sos : Support.sos}
val size      : resolution -> {used : int, waiting : int, rewrites : int}
val units     : resolution -> units
val new_units : units -> resolution -> resolution
val select    : resolution -> ((distance * clause) * resolution) option
val deduce    : clause -> resolution -> clause list
val factor    : clause list -> resolution -> clause list * resolution
val add       : distance * clause list -> resolution -> resolution
val advance   : resolution -> resolution option  (* select deduce factor add *)
val pp_resolution : resolution pp
val is_algebraic : Term.term -> bool
val trans_term : Term.term -> Fol.term
val trans_form : Term.formula -> Fol.fol formula
val clause_fol_formula_list : clause -> Fol.fol formula list
val disj_of_literals : clause -> Fol.fol formula
val conj_of_clauses : clause list -> Fol.fol formula


(* The resolution procedure as a solver_node *)
val resolution' : string * parameters -> Solver.solver_node
val resolution  : Solver.solver_node                        (* uses defaults *)

end
