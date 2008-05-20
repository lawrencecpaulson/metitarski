signature Poly =
sig

val map_accum: ('a -> 'b * 'c list) -> 'a list -> 'b list * 'c list

val mk_numeric : Int.int -> Term.term
val dest_numeric : Term.term -> Int.int option
val mk_rational : Rat.rat -> Term.term
val dest_rational : Term.term -> Rat.rat option
val is_numeric : Term.term -> bool
val mk_sum : Term.term * Term.term -> Term.term
val mk_prod : Term.term * Term.term -> Term.term
val mk_quo : Term.term * Term.term -> Term.term
val simp_mk_neg : Term.term -> Term.term
val metis_poly_term : Term.term -> Term.term
val metis_poly_formula : Formula.formula -> Formula.formula * Formula.formula list
val metis_poly_lit : Literal.literal -> Formula.formula * Formula.formula list
val truthOf : bool -> Formula.formula
val arith_simplify_term : Term.term -> Term.term
val is_algebraic : Term.term -> bool
val is_elementary : string -> bool
val is_ground : Term.term -> bool
val is_ground_algebraic : Term.term -> bool
val is_quasi_algebraic : Term.term -> bool
val is_ground_algebraic_literal : Literal.literal -> bool
val algebraic_ops : string list
end
