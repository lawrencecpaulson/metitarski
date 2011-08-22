(* Qepcad signature.
   Note: The Qepcad structure is now a subsidiary of the RCF structure. *)

signature Qepcad =
sig

val close_qepcad : bool -> unit;
val call_qepcad' : bool -> string list -> string list -> Formula.formula -> bool;

end;
