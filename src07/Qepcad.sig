
(* ---------------------------------------------------------------------- *)
(* Generate the Textual Formula for qepcad.                               *)
(* ---------------------------------------------------------------------- *)

signature Qepcad =
sig

(* ------------------------------------------------------------------------- *)
(* Printing of RCF terms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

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

val qepcad_strip_fol_quant : bool -> 'a Formulas.formula -> string list * 'a Formulas.formula

val qepcad_print_fol_formula : Fol.fol Formulas.formula -> string

val qepcad_print_fol_quant : string -> string list * Fol.fol Formulas.formula -> string

val qepcad_print_infix_fol_formula : string -> Fol.fol Formulas.formula -> Fol.fol Formulas.formula -> string

val qepcad_fol_formula_printer : Fol.fol Formulas.formula -> string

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
