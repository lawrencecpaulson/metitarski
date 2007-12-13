
(* ---------------------------------------------------------------------- *)
(* Generate the Textual Formula for qepcad.                               *)
(* ---------------------------------------------------------------------- *)

signature Qepcad =
sig

(* ------------------------------------------------------------------------- *)
(* Printing of RCF terms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

val print_qepcad_calls : bool ref

val do_string_list : ('a -> string) -> 'a list -> string

val qepcad_print_fargs : string -> Fol.term list -> string
val qepcad_print_infix_atom : string -> Fol.term -> Fol.term -> string
val qepcad_print_infix_term : string -> Fol.term -> Fol.term -> string
val qepcad_print_term : Fol.term -> string

val qepcad_printert : Fol.term -> string 

(* ------------------------------------------------------------------------- *)
(* Printing of RCF atoms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

val qepcad_print_atom : Fol.fol -> string

(* ------------------------------------------------------------------------- *)
(* Printing of RCF fol formulas to qepcad.                                   *)
(* ------------------------------------------------------------------------- *)

val toString : Fol.fol Formulas.formula -> string

(* ------------------------------------------------------------------------- *)
(* Variable list.                                                            *)
(* ------------------------------------------------------------------------- *)

val string_tuple : string list -> string

val var_list : Fol.fol Formulas.formula -> string

(* ---------------------------------------------------------------------- *)
(* Calling qepcad from ML.                                                *)
(* ---------------------------------------------------------------------- *)

val string_in_stream : String.string -> TextIO.instream -> bool

val call_qepcad : string -> string -> bool
exception Crash

end
