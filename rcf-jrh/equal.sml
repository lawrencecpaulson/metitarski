(* ========================================================================= *)
(* First order logic with equality.                                          *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

fun mk_eq s t = Atom(R("=",[s,t]));

fun dest_eq (Atom(R("=",[s,t]))) = (s,t)
  | dest_eq _ = failwith "dest_eq: not an equation";

(* ------------------------------------------------------------------------- *)
(* The set of predicates in a formula.                                       *)
(* ------------------------------------------------------------------------- *)

fun predicates fm = atom_union (fn (R(p,a)) => [(p,length a)]) fm;

(* ------------------------------------------------------------------------- *)
(* Code to generate equality axioms for functions.                           *)
(* ------------------------------------------------------------------------- *)

fun function_congruence (f,n) =
    if n = 0 then [] else
    let 
	val argnames_x = map (fn n => "x"^(Int.toString n)) (1 upto n)
	val argnames_y = map (fn n => "y"^(Int.toString n)) (1 upto n)
	val args_x = map (fn x => Var x) argnames_x
	val args_y = map (fn x => Var x) argnames_y 
	val hyps = map2 (fn x => fn y => Atom(R("=",[x,y]))) args_x args_y
	val ant = end_itlist (fn p => fn q => And(p,q)) hyps
	val con = Atom(R("=",[Fn(f,args_x), Fn(f,args_y)])) 
    in [itlist (fn x => fn p => Forall(x,p)) (argnames_x @ argnames_y)
			    (Imp(ant,con))]
    end ;

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* And for predicates.                                                       *)
(* ------------------------------------------------------------------------- *)

fun predicate_congruence (p,n) =
    if n = 0 then [] else
    let val argnames_x = map (fn n => "x"^(Int.toString n)) (1 upto n)
	val argnames_y = map (fn n => "y"^(Int.toString n)) (1 upto n)
	val args_x = map (fn x => Var x) argnames_x
	val args_y = map (fn x => Var x) argnames_y
	val hyps = map2 (fn x => fn y => Atom(R("=",[x,y]))) args_x args_y
	val ant = end_itlist (fn p => fn q => And(p,q)) hyps
	val con = Imp(Atom(R(p,args_x)),Atom(R(p,args_y)))
    in [itlist (fn x => fn p => Forall(x,p)) (argnames_x @ argnames_y)
	       (Imp(ant,con))]
    end;

(* ------------------------------------------------------------------------- *)
(* Hence implement logic with equality just by adding equality "axioms".     *)
(* ------------------------------------------------------------------------- *)

val equivalence_axioms =
    let val x = Var "x" 
	val y = Var "y"
	val z = Var "z" 
    in setify2 [Forall("x",mk_eq x x), 
		Forall("x",Forall ("y",Forall("z",
			Imp(And(mk_eq x y,mk_eq x z),mk_eq y z))))]
    end;


fun equalitize fm =
  let val allpreds = predicates fm 
  in
      if not (mem ("=",2) allpreds) then fm 
      else
	  let val preds = allpreds \\ [("=",2)]
	      val funcs = functions fm
	      val axioms = itlist ((curry op union) o function_congruence) funcs 
				  (itlist ((curry op union) o 
					   predicate_congruence) 
					  preds  equivalence_axioms) 
	  in Imp(end_itlist (fn p => fn q => And(p,q)) axioms,fm)
	  end
  end;

(* ------------------------------------------------------------------------- *)
(* A simple example (see EWD1266a and the application to Morley's theorem).  *)
(* ------------------------------------------------------------------------- *)

