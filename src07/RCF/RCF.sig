(* -------------------------------------------------------------------------- *)
(* Analysis of RCF formulas using decision methods (QEPCAD, Mathematica, ICP) *)
(* -------------------------------------------------------------------------- *)

signature RCF =
sig

val sigxcpu : Posix.Process.signal
val call_rcf_conj : LiteralSet.set -> LiteralSet.set list -> bool
val close_with_time : bool -> unit;
val extra_cpu_time : Time.time ref;
val kill_in_progress : bool ref;

datatype rcf_st = CAD_ONLY | ICP_THEN_CAD | ICP_ONLY;
datatype cad_pt = QEPCAD | MATHEMATICA;
type opts = {exact_pi : bool}; 

val set_rcf_strategy : rcf_st -> unit;
val set_cad_proc : cad_pt -> unit;
val icp_enabled : unit -> bool;
val cad_enabled : unit -> bool;

val rcf_refuted_cad : int ref;
val rcf_refuted_icp : int ref;
val proj_order : bool ref;
val set_proj_order : bool -> unit;

end
