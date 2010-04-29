(* ------------------------------------------------------------------------- *)
(* Printing of RCF terms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

signature Qepcad =
sig

(* ---------------------------------------------------------------------- *)
(* Calling qepcad from ML.                                                *)
(* ---------------------------------------------------------------------- *)

val sigxcpu : Posix.Process.signal
val set_qlimit : int -> unit  (*LCP*)
val call_qepcad_conj : LiteralSet.set -> LiteralSet.set list -> bool
val close_qepcad : bool -> unit
exception Crash and CPU_Exceeded

end
