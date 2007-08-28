(* ========================================================================= *)
(* Prenex and Skolem normal forms.                                           *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

(* ------------------------------------------------------------------------- *)
(* Routine simplification. Like "psimplify" but with quantifier clauses.     *)
(* ------------------------------------------------------------------------- *)

local open Fol
in

fun simplify1 fm =
  case fm of
    Forall(x,p) => if Lib.mem x (fv p) then fm else p
  | Exists(x,p) => if Lib.mem x (fv p) then fm else p
  | _ => psimplify1 fm;

fun simplify fm =
  case fm of
    Not p => simplify1 (Not(simplify p))
  | And(p,q) => simplify1 (And(simplify p,simplify q))
  | Or(p,q) => simplify1 (Or(simplify p,simplify q))
  | Imp(p,q) => simplify1 (Imp(simplify p,simplify q))
  | Iff(p,q) => simplify1 (Iff(simplify p,simplify q))
  | Forall(x,p) => simplify1(Forall(x,simplify p))
  | Exists(x,p) => simplify1(Exists(x,simplify p))
  | _ => fm;

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

(*
simplify (parse"(forall x y. P(x) \\/ (P(y) /\\ false)) ==> exists z. P(z)");
*)

(* ------------------------------------------------------------------------- *)
(* Negation normal form.                                                     *)
(* ------------------------------------------------------------------------- *)

fun nnf fm =
  case fm of
    And(p,q) => And(nnf p,nnf q)
  | Or(p,q) => Or(nnf p,nnf q)
  | Imp(p,q) => Or(nnf(Not p),nnf q)
  | Iff(p,q) => Or(And(nnf p,nnf q),And(nnf(Not p),nnf(Not q)))
  | Not(Not p) => nnf p
  | Not(And(p,q)) => Or(nnf(Not p),nnf(Not q))
  | Not(Or(p,q)) => And(nnf(Not p),nnf(Not q))
  | Not(Imp(p,q)) => And(nnf p,nnf(Not q))
  | Not(Iff(p,q)) => Or(And(nnf p,nnf(Not q)),And(nnf(Not p),nnf q))
  | Forall(x,p) => Forall(x,nnf p)
  | Exists(x,p) => Exists(x,nnf p)
  | Not(Forall(x,p)) => Exists(x,nnf(Not p))
  | Not(Exists(x,p)) => Forall(x,nnf(Not p))
  | _ => fm;

(* ------------------------------------------------------------------------- *)
(* Example of NNF function in action.                                        *)
(* ------------------------------------------------------------------------- *)

(*
parse"(forall x. P(x)) ==> ((exists y. Q(y)) <=> (exists z. P(z) /\\ Q(z)))";

val fm = (parse"(forall x. P(x)) ==> ((exists y. Q(y)) <=> exists z. P(z) /\\ Q(z))");

nnf fm;

val andrews =
 (parse"((exists x. forall y. P(x) <=> P(y)) <=> ((exists x. Q(x)) <=> (forall y. Q(y)))) <=> ((exists x. forall y. Q(x) <=> Q(y)) <=> ((exists x. P(x)) <=> (forall y. P(y))))");

nnf andrews;
*)

(* ------------------------------------------------------------------------- *)
(* Prenex normal form.                                                       *)
(* ------------------------------------------------------------------------- *)

fun mk_all x p = Forall(x,p) and mk_ex x p = Exists(x,p);
fun mk_and p q = And(p,q) and mk_or p q = Or(p,q);

fun pullquants fm =
  case fm of
    And(Forall(x,p),Forall(y,q)) => pullquant_2 fm mk_all mk_and x y p q
  | Or(Exists(x,p),Exists(y,q)) => pullquant_2 fm mk_ex mk_or x y p q
  | And(Forall(x,p),q) => pullquant_l fm mk_all mk_and x p q
  | And(p,Forall(x,q)) => pullquant_r fm mk_all mk_and x p q
  | Or(Forall(x,p),q) => pullquant_l fm mk_all mk_or x p q
  | Or(p,Forall(x,q)) => pullquant_r fm mk_all mk_or x p q
  | And(Exists(x,p),q) => pullquant_l fm mk_ex mk_and x p q
  | And(p,Exists(x,q)) => pullquant_r fm mk_ex mk_and x p q
  | Or(Exists(x,p),q) => pullquant_l fm mk_ex mk_or x p q
  | Or(p,Exists(x,q)) => pullquant_r fm mk_ex mk_or x p q
  | _ => fm
and pullquant_l fm quant opr x p q =
  let val x' = variant x (fv fm) in
  quant x' (pullquants(opr (formsubst ((Lib.|=> (x,Var x')) Lib.slt) p) q))
  end
and pullquant_r fm quant opr x p q =
  let val x' = variant x (fv fm) in
  quant x' (pullquants(opr p (formsubst ((Lib.|=> (x,Var x')) Lib.slt) q))) end
and pullquant_2 fm quant opr x y p q =
  let val x' = variant x (fv fm) in
  quant x' (pullquants(opr (formsubst ((Lib.|=> (x,Var x')) Lib.slt) p)
                          (formsubst ((Lib.|=> (y,Var x')) Lib.slt) q))) 
  end;

fun prenex fm =
  case fm of
    Forall(x,p) => Forall(x,prenex p)
  | Exists(x,p) => Exists(x,prenex p)
  | And(p,q) => pullquants(And(prenex p,prenex q))
  | Or(p,q) => pullquants(Or(prenex p,prenex q))
  | _ => fm;

fun pnf fm = prenex(nnf(simplify fm));

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

(*
pnf (parse"forall x. P(x) ==> exists y z. Q(y) \\/ ~(exists z. P(z) /\\ Q(z))");
*)

(* ------------------------------------------------------------------------- *)
(* Get the functions in a term and formula.                                  *)
(* ------------------------------------------------------------------------- *)

fun funcs tm = case tm of
    Var x => []
  | Fn(f,args) => Lib.itlist ((Lib.curry op Lib.union) o funcs) args [(f,length args)];

fun functions fm =
  atom_union (fn (R(p,a)) => Lib.itlist ((Lib.curry op Lib.union) o funcs) a []) fm;

(* ------------------------------------------------------------------------- *)
(* Core Skolemization function.                                              *)
(* ------------------------------------------------------------------------- *)

fun skolem fm corr =
    case fm of
	Exists(y,p) =>
        let val xs = fv(fm)
            val fns = map (fn (Fn(f,args),def) => f) corr 
            val f = variant (if xs = [] then "c_"^y else "f_"^y) fns 
	    val fx = Fn(f,map (fn x => Var x) xs) 
	in skolem (formsubst ((Lib.|=> (y,fx)) Lib.slt) p) ((fx,fm)::corr) end
      | Forall(x,p) => let val (p',corr') = skolem p corr 
		       in (Forall(x,p'),corr') end
      | And(p,q) => skolem2 (fn (p,q) => And(p,q)) (p,q) corr
      | Or(p,q) => skolem2 (fn (p,q) => Or(p,q)) (p,q) corr
      | _ => (fm,corr)

and skolem2 cons (p,q) corr =
  let val (p',corr') = skolem p corr 
      val (q',corr'') = skolem q corr' 
  in (cons(p',q'),corr'') end;

(* ------------------------------------------------------------------------- *)
(* Overall Skolemization function.                                           *)
(* ------------------------------------------------------------------------- *)

fun askolemize fm =
    let val fm1 = nnf(simplify fm)
	val corr = map (fn (n,a) => (Fn(n,[]),False)) (functions fm1) 
    in Lib.fst(skolem fm1 corr) end;
    
fun specialize fm =
  case fm of
    Forall(x,p) => specialize p
  | _ => fm;

fun skolemize fm = specialize(pnf(askolemize fm));

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

(*
skolemize (parse"exists y. x < y ==> forall u. exists v. x * u < y * v");

skolemize (parse"forall x. P(x) ==> (exists y z. Q(y) \\/ ~(exists z. P(z) /\\ Q(z)))");
*)

end;
