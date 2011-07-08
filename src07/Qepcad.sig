(* ------------------------------------------------------------------------- *)
(* Printing of RCF terms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

signature Qepcad =
sig

(* ---------------------------------------------------------------------- *)
(* Calling qepcad from ML.                                                *)
(* ---------------------------------------------------------------------- *)

val sigxcpu : Posix.Process.signal
val set_qlimit : int -> unit
val call_qepcad_conj : LiteralSet.set -> LiteralSet.set list -> bool
val close_qepcad : bool -> unit

datatype rcf_pt = QEPCAD_ONLY | ICP_THEN_QEPCAD | ICP_ONLY;

val set_rcf_proc : rcf_pt -> unit;
val icp_enabled : unit -> bool;
val qepcad_enabled : unit -> bool;

val rcf_refuted_q : int ref;
val rcf_refuted_i : int ref;
val proj_order : bool ref;
val enable_proj_order : unit -> unit;


end
