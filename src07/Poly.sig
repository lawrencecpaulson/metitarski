signature Poly =
sig

val map_accum: ('a -> 'b * TermSet.set) -> 'a list -> 'b list * TermSet.set
val delFirstTerm : Term.term * Term.term list -> Term.term list

val mk_numeric : Int.int -> Term.term
val dest_numeric : Term.term -> Int.int option
val mk_rational : Rat.rat -> Term.term
val is_rational : Term.term -> bool
val dest_rational : Term.term -> Rat.rat option
val is_numeric : Term.term -> bool
val zero : Term.term
val one : Term.term
val mk_sum : Term.term * Term.term -> Term.term
val mk_prod : Term.term * Term.term -> Term.term
val mk_quo : Term.term * Term.term -> Term.term
val list_prod : Term.term list -> Term.term
val simp_mk_neg : Term.term -> Term.term
val metis_poly_term : Term.term -> Term.term
val metis_poly_lit : Literal.literal -> Formula.formula * TermSet.set
val metis_poly_lits : Literal.literal list -> Formula.formula list

val truthOf : bool -> Formula.formula
val arith_simplify_term : Term.term -> Term.term
val is_algebraic : Term.term -> bool
val is_special_function : string -> bool
val is_ground : Term.term -> bool
val is_ground_algebraic : Term.term -> bool
val is_ground_algebraic_literal : Literal.literal -> bool
val algebraic_ops : string list
end
