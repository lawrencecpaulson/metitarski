signature Poly =
sig

val mk_numeric : Int.int -> Term.term
val dest_numeric : Term.term -> Int.int option
val is_numeric : Term.term -> bool
val metis_numeral1 : (Int.int -> Int.int) -> Term.term -> Term.term
val metis_numeral2 : (Int.int -> Int.int -> Int.int) -> Term.term -> Term.term -> Term.term
val metis_poly_add : string list -> Term.term -> Term.term -> Term.term
val metis_poly_neg : Term.term -> Term.term
val metis_poly_sub : string list -> Term.term -> Term.term -> Term.term
val metis_poly_pow : string list -> Term.term -> int -> Term.term
val metis_polynate : string list -> Term.term -> Term.term
val metis_polytest : Term.term -> Term.term
val metis_polyformula : string list -> Term.formula -> Term.formula
val metis_polyformulatest : Term.formula -> Term.formula
val truthOf : bool -> Term.formula
val simp_apply : string -> Int.int list -> Term.term
val simp_apply_lit : string -> Int.int list -> Term.formula
val arith_simplify_term : Term.term -> Term.term
val arith_simplify_literal : Term.formula -> Term.formula

end
