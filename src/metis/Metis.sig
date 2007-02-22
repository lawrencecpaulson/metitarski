(* ========================================================================= *)
(* THE METIS COMBINATION OF PROOF PROCEDURES FOR FIRST-ORDER LOGIC           *)
(* Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

signature Metis =
sig

(* Metis trace levels:
   0: No output
   1: Status information during proof search
   2: More status information
   3: More detailed prover information: slice by slice
   4: High-level proof search information
   5: Log of every inference during proof search
   6: Support infrastructure such as Termorder *)

type formula     = Term.formula
type thm         = Thm.thm
type limit       = Meter.limit
type solver      = Solver.solver
type solver_node = Solver.solver_node

(* Tuning parameters *)
datatype prover =
  Resolution of Resolution.parameters
| Meson of Meson.parameters
| Delta of Meson.parameters
type prover_parameters = prover * Solver.sos_filter option * Solver.cost_fn
type parameters = prover_parameters list

val default_resolution   : prover_parameters
val ordered_resolution   : prover_parameters
val default_meson        : prover_parameters
val default_delta        : prover_parameters
val defaults             : parameters
val parameters_to_string : parameters -> string

(* The metis combination of solvers *)
val metis' : parameters -> solver_node
val metis  : solver_node                (* Uses defaults *)

(* A user-friendly interface *)
val settings : parameters ref           (* Initially defaults *)
val limit    : limit ref                (* Initially unlimited *)
val prove    : formula -> thm option    (* Axiomatizes, then runs metis *)
val query    : formula -> solver        (* Axiomatizes, then runs prolog *)

end
