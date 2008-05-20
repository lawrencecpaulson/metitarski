(* ------------------------------------------------------------------------- *)
(* Printing of RCF terms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

signature Qepcad =
sig

(* ---------------------------------------------------------------------- *)
(* Calling qepcad from ML.                                                *)
(* ---------------------------------------------------------------------- *)

val sigxcpu : Posix.Process.signal
val call_qepcad : Formula.formula -> bool
val call_qepcad_conj : LiteralSet.set list -> LiteralSet.set -> bool
val close_qepcad : bool -> unit
exception Crash and CPU_Exceeded

end
