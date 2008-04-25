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
val metis_polynate : Term.term -> Term.term
val metis_polyformula : Formula.formula -> Formula.formula
val truthOf : bool -> Formula.formula
val arith_simplify_term : Term.term -> Term.term
val is_algebraic : Term.term -> bool
val is_elementary : string -> bool
val is_ground : Term.term -> bool
val is_ground_algebraic : Term.term -> bool
val is_quasi_algebraic : Term.term -> bool
val flat_sum : Term.term -> Term.term
val algebraic_ops : string list
end
