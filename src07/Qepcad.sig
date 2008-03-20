
(* ---------------------------------------------------------------------- *)
(* Generate the Textual Formula for qepcad.                               *)
(* ---------------------------------------------------------------------- *)

signature Qepcad =
sig

(* ------------------------------------------------------------------------- *)
(* Printing of RCF terms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

val do_string_list : ('a -> string) -> 'a list -> string


(* ---------------------------------------------------------------------- *)
(* Calling qepcad from ML.                                                *)
(* ---------------------------------------------------------------------- *)

val sigxcpu : Posix.Process.signal
val call_qepcad : Formula.formula -> bool
val close_qepcad : bool -> unit
exception Crash and CPU_Exceeded

end
