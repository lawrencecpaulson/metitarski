(* ========================================================================= *)
(* Introduction to quantifier elimination.                                   *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

local open Fol 
in

fun disjuncts fm =
  case fm of
    Or(p,q) => disjuncts p @ disjuncts q
  | _ => [fm];

fun conjuncts fm =
  case fm of
    And(p,q) => conjuncts p @ conjuncts q
  | _ => [fm];

(* ------------------------------------------------------------------------- *)
(* Lift procedure given literal modifier, formula normalizer, and a  basic   *)
(* elimination procedure for existential formulas with conjunctive body.     *)
(* ------------------------------------------------------------------------- *)

fun lift_qelim afn nfn qfn =
  let 
   fun qelift vars fm =
       case fm of
	   Atom(R(_,_)) => afn vars fm
	 | Not(p) => Not(qelift vars p)
	 | And(p,q) => And(qelift vars p,qelift vars q)
	 | Or(p,q) => Or(qelift vars p,qelift vars q)
	 | Imp(p,q) => Imp(qelift vars p,qelift vars q)
	 | Iff(p,q) => Iff(qelift vars p,qelift vars q)
	 | Forall(x,p) => Not(qelift vars (Exists(x,Not p)))
	 | Exists(x,p) =>
	   let val djs = disjuncts(nfn(qelift (x::vars) p)) in
               list_disj(map (qelim x vars) djs) end
	 | _ => fm
  and qelim x vars p =
   let val cjs = conjuncts p
       val (ycjs,ncjs) = Lib.partition (fn f => Lib.mem x (fv f)) cjs in
       if ycjs = [] then p 
       else
	   let val q = qfn vars (Exists(x,list_conj ycjs)) in
	       Lib.itlist (fn p => fn q => And(p,q)) ncjs q end
   end
  in
   fn fm => simplify(qelift (fv fm) fm) end;
  
(* ------------------------------------------------------------------------- *)
(* Cleverer (propositional) NNF with conditional and literal modification.   *)
(* ------------------------------------------------------------------------- *)

fun cnnf lfn =
    let 
    fun cnnf fm =
	case fm of
	    And(p,q) => And(cnnf p,cnnf q)
	  | Or(p,q) => Or(cnnf p,cnnf q)
	  | Imp(p,q) => Or(cnnf(Not p),cnnf q)
	  | Iff(p,q) => Or(And(cnnf p,cnnf q),And(cnnf(Not p),cnnf(Not q)))
	  | Not(Not p) => cnnf p
	  | Not(And(p,q)) => Or(cnnf(Not p),cnnf(Not q))
	  | Not(Or(And(p,q),And(p',r))) =>
	    if p' = negate p then
	    Or(cnnf (And(p,Not q)),cnnf (And(p',Not r)))
	    else And(Or(cnnf (Not p),cnnf(Not q)),
		     Or(cnnf (Not p'),cnnf (Not r)))
	  | Not(Or(p,q)) => And(cnnf(Not p),cnnf(Not q))
	  | Not(Imp(p,q)) => And(cnnf p,cnnf(Not q))
	  | Not(Iff(p,q)) => Or(And(cnnf p,cnnf(Not q)),
				And(cnnf(Not p),cnnf q))
	  | _ => lfn fm 
    in
	simplify o cnnf o simplify 
    end;

(* ------------------------------------------------------------------------- *)
(* Initial literal simplifier and intermediate literal modifier.             *)
(* ------------------------------------------------------------------------- *)

fun lfn_dlo fm =
    case fm of
	Not(Atom(R("<",[s,t]))) => Or(Atom(R("=",[s,t])),Atom(R("<",[t,s])))
      | Not(Atom(R("=",[s,t]))) => Or(Atom(R("<",[s,t])),Atom(R("<",[t,s])))
      | _ => fm;

(* ------------------------------------------------------------------------- *)
(* Simple example of dense linear orderings; this is the base function.      *)
(* ------------------------------------------------------------------------- *)

fun dlobasic fm =
  case fm of
    Exists(x,p) =>
      let val cjs = Lib.gen_rem (op =) (conjuncts p, Atom(R("=",[Var x,Var x])))
      in
      (let val eqn = Lib.find
            (fn (Atom(R("=",_))) => true | _ => false) cjs
          val (Atom(R("=",[s,t]))) = eqn
          val y = if s = Var x then t else s 
       in list_conj (map (formsubst ((Lib.|=> (x,y)) Lib.slt)) 
				   (Lib.gen_rem (op =) (cjs,eqn))) end
      handle Lib.Failure _ =>
          if Lib.mem (Atom(R("<",[Var x,Var x]))) cjs then False 
	  else
              let val (l,r) =
		      Lib.partition (fn (Atom(R("<",[s,t]))) => t = Var x) cjs 
		  val lefts = map (fn (Atom(R("<",[l,_]))) => l) l
		  val rights = map (fn (Atom(R("<",[_,r]))) => r) r 
	      in list_conj(Lib.allpairs (fn l => fn r => Atom(R("<",[l,r])))
				    lefts rights)
	      end) 
      end
  | _ => Lib.failwith "dlobasic";

(* ------------------------------------------------------------------------- *)
(* Overall quelim procedure.                                                 *)
(* ------------------------------------------------------------------------- *)

fun afn_dlo vars fm =
  case fm of
    Atom(R("<=",[s,t])) => Not(Atom(R("<",[t,s])))
  | Atom(R(">=",[s,t])) => Not(Atom(R("<",[s,t])))
  | Atom(R(">",[s,t])) => Atom(R("<",[t,s]))
  | _ => fm;

val quelim_dlo =
    lift_qelim afn_dlo (dnf o cnnf lfn_dlo) (fn v => dlobasic);

end;

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)

(*
quelim_dlo (parse"forall x y. exists z. z < x /\\ z < y");

quelim_dlo (parse"exists z. z < x /\\ z < y");

quelim_dlo (parse"exists z. x < z /\\ z < y");

quelim_dlo (parse"(forall x. x < a ==> x < b)");

quelim_dlo (parse"forall a b. (forall x. x < a <=> x < b) <=> a = b");

time quelim_dlo (parse"forall x. exists y. x < y");

time quelim_dlo (parse"forall x y z. x < y /\\ y < z ==> x < z");

time quelim_dlo (parse"forall x y. x < y \\/ (x = y) \\/ y < x");

time quelim_dlo (parse"exists x y. x < y /\\ y < x");

time quelim_dlo (parse"forall x y. exists z. z < x /\\ x < y");

time quelim_dlo (parse"exists z. z < x /\\ x < y");

time quelim_dlo (parse"forall x y. exists z. z < x /\\ z < y");

time quelim_dlo (parse"forall x y. x < y ==> exists z. x < z /\\ z < y");

time quelim_dlo
  (parse"forall x y. ~(x = y) ==> exists u. u < x /\\ (y < u \\/ x < y)");

time quelim_dlo (parse"exists x. x = x");

time quelim_dlo (parse"exists x. x = x /\\ x = y");

time quelim_dlo (parse"exists z. x < z /\\ z < y");

time quelim_dlo (parse"exists z. x <= z /\\ z <= y");

time quelim_dlo (parse"exists z. x < z /\\ z <= y");

time quelim_dlo (parse"forall x y z. exists u. u < x /\\ u < y /\\ u < z");

time quelim_dlo (parse"forall y. x < y /\\ y < z ==> w < z");

time quelim_dlo (parse"forall x y. x < y");

time quelim_dlo (parse"exists z. z < x /\\ x < y");

time quelim_dlo (parse"forall a b. (forall x. x < a ==> x < b) <=> a <= b");

time quelim_dlo (parse"forall x. x < a ==> x < b");

time quelim_dlo (parse"forall x. x < a ==> x <= b");

time quelim_dlo (parse"forall a b. exists x. ~(x = a) \\/ ~(x = b) \\/ (a = b)");

time quelim_dlo (parse"forall x y. x <= y \\/ x > y");

time quelim_dlo (parse"forall x y. x <= y \\/ x < y");
*)