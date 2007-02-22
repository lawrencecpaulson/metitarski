(* ========================================================================= *)
(* Equality elimination including Brand transformation and relatives.        *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)
(*
START_INTERACTIVE;;
(meson ** equalitize)
 <<(forall x y z. (x * y) * z = x * (y * z)) <=>
   (forall u v w x y z.
         (x * y = u) /\ (y * z = w) ==> ((x * w = v) <=> (u * z = v)))>>;;
*)
(* ------------------------------------------------------------------------- *)
(* Example of using 3-place predicate for group theory.                      *)
(* ------------------------------------------------------------------------- *)
(*
meson
 <<(forall x. P(1,x,x)) /\
   (forall x. P(i(x),x,1)) /\
   (forall u v w x y z. P(x,y,u) /\ P(y,z,w) ==> (P(x,w,v) <=> P(u,z,v)))
   ==> forall x. P(x,1,x)>>;;

meson
 <<(forall x. P(1,x,x)) /\
   (forall x. P(i(x),x,1)) /\
   (forall u v w x y z. P(x,y,u) /\ P(y,z,w) ==> (P(x,w,v) <=> P(u,z,v)))
   ==> forall x. P(x,i(x),1)>>;;
*)
(* ------------------------------------------------------------------------- *)
(* The x^2 = 1 implies Abelian problem.                                      *)
(* ------------------------------------------------------------------------- *)
(*
meson
 <<(forall x. P(1,x,x)) /\
   (forall x. P(x,x,1)) /\
   (forall u v w x y z. P(x,y,u) /\ P(y,z,w) ==> (P(x,w,v) <=> P(u,z,v)))
   ==> forall a b c. P(a,b,c) ==> P(b,a,c)>>;;
*)
(* ------------------------------------------------------------------------- *)
(* See how efficiency drops when we assert completeness.                     *)
(* ------------------------------------------------------------------------- *)
(*
meson
 <<(forall x. P(1,x,x)) /\
   (forall x. P(x,x,1)) /\
   (forall x y. exists z. P(x,y,z)) /\
   (forall u v w x y z. P(x,y,u) /\ P(y,z,w) ==> (P(x,w,v) <=> P(u,z,v)))
   ==> forall a b c. P(a,b,c) ==> P(b,a,c)>>;;
*)
(* ------------------------------------------------------------------------- *)
(* Lemma for equivalence elimination.                                        *)
(* ------------------------------------------------------------------------- *)
(*
meson
 <<(forall x. R(x,x)) /\
   (forall x y. R(x,y) ==>  R(y,x)) /\
   (forall x y z. R(x,y) /\ R(y,z) ==> R(x,z))
   <=> (forall x y. R(x,y) <=> (forall z. R(x,z) <=> R(y,z)))>>;;
*)
(* ------------------------------------------------------------------------- *)
(* Same thing for reflexivity and transitivity without symmetry.             *)
(* ------------------------------------------------------------------------- *)
(*
meson
 <<(forall x. R(x,x)) /\
   (forall x y z. R(x,y) /\ R(y,z) ==> R(x,z))
   <=> (forall x y. R(x,y) <=> (forall z. R(y,z) ==> R(x,z)))>>;;
*)
(* ------------------------------------------------------------------------- *)
(* And for just symmetry.                                                    *)
(* ------------------------------------------------------------------------- *)
(*
meson
 <<(forall x y. R(x,y) ==>  R(y,x)) <=>
   (forall x y. R(x,y) <=> R(x,y) /\ R(y,x))>>;;
*)
(* ------------------------------------------------------------------------- *)
(* Show how Equiv' reduces to triviality.                                    *)
(* ------------------------------------------------------------------------- *)
(*
meson
 <<(forall x. (forall w. R'(x,w) <=> R'(x,w))) /\
   (forall x y. (forall w. R'(x,w) <=> R'(y,w))
                ==> (forall w. R'(y,w) <=> R'(x,w))) /\
   (forall x y z. (forall w. R'(x,w) <=> R'(y,w)) /\
                  (forall w. R'(y,w) <=> R'(z,w))
                  ==> (forall w. R'(x,w) <=> R'(z,w)))>>;;
*)
(* ------------------------------------------------------------------------- *)
(* More auxiliary proofs for Brand's S and T modification.                   *)
(* ------------------------------------------------------------------------- *)
(*
meson
 <<(forall x y. R(x,y) <=> (forall z. R'(x,z) <=> R'(y,z))) /\
   (forall x. R'(x,x))
   ==> forall x y. ~R'(x,y) ==> ~R(x,y)>>;;

meson
 <<(forall x y. R(x,y) <=> (forall z. R'(y,z) ==> R'(x,z))) /\
   (forall x. R'(x,x))
   ==> forall x y. ~R'(x,y) ==> ~R(x,y)>>;;

meson
 <<(forall x y. R(x,y) <=> R'(x,y) /\ R'(y,x))
   ==> forall x y. ~R'(x,y) ==> ~R(x,y)>>;;
END_INTERACTIVE;;
*)
(* ------------------------------------------------------------------------- *)
(* Brand's S and T modifications on clauses.                                 *)
(* ------------------------------------------------------------------------- *)

fun modify_S cl =
  (let val (s,t) = tryfind dest_eq cl
      val eq1 = Atom(R("=",[s,t])) 
      val eq2 = Atom(R("=",[t,s]))
      val sub = modify_S (cl \\ [eq1]) in
      map (fn s => eq1::s) sub @ map (fn s => eq2::s) sub end
  handle Failure _ => [cl]);

fun modify_T cl =
  case cl of
    [] => []
  | (eq as Atom(R("=",[s,t])))::ps =>
        let val ps' = modify_T ps
        val w = Var(variant "w" (itlist ((curry op union) o fv) ps' (fv eq))) in
        (Not(Atom(R("=",[t,w]))))::(Atom(R("=",[s,w])))::ps' end
  | p::ps => p::(modify_T ps);

(* ------------------------------------------------------------------------- *)
(* Finding nested non-variable subterms.                                     *)
(* ------------------------------------------------------------------------- *)

val find_nonvar = find (fn (Var x) => false | _ => true);

fun find_nestnonvar tm =
  case tm of
    Var x => failwith "findnvsubt"
  | Fn(f,args) => find_nonvar args;

fun find_nvsubterm fm =
  case fm of
    Atom(R("=",[s,t])) => tryfind find_nestnonvar [s,t]
  | Atom(R(p,args)) => find_nonvar args
  | Not p => find_nvsubterm p;

(* ------------------------------------------------------------------------- *)
(* Replacement (substitution for non-variable) in term and literal.          *)
(* ------------------------------------------------------------------------- *)

fun replacet rfn tm =
  (apply tlt rfn tm handle Failure _ =>
  case tm of
    Fn(f,args) => Fn(f,map (replacet rfn) args)
  | _ => tm);

fun replace rfn fm =
  onatoms (fn (R(p,a)) => Atom(R(p,map (replacet rfn) a))) fm;

(* ------------------------------------------------------------------------- *)
(* E-modification of a clause.                                               *)
(* ------------------------------------------------------------------------- *)

fun emodify fvs cls =
  case cls of
    [] => []
  | cl::ocls =>
        ( let val t = find_nvsubterm cl
              val w = variant "w" fvs
              val cls' = map (replace ((t |=> Var w) tlt)) cls in
              emodify (w::fvs) (Not(Atom(R("=",[t,Var w])))::cls') end
        handle Failure _ => cl::(emodify fvs ocls));

fun modify_E cls = emodify (itlist (curry op union o fv) cls []) cls;

(* ------------------------------------------------------------------------- *)
(* Overall Brand transformation.                                             *)
(* ------------------------------------------------------------------------- *)

fun brand cls =
  let val cls1 = map modify_E cls
      val cls2 = itlist (curry op union o modify_S) cls1 [] in
      [Atom(R("=",[Var"x",Var "x"]))]::(map modify_T cls2) end;

(* ------------------------------------------------------------------------- *)
(* Incorporation into MESON.                                                 *)
(* ------------------------------------------------------------------------- *)

fun bpuremeson fm =
  let val cls = brand(clausal(specialize(pnf fm)))
      val rules = itlist (curry op @ o contrapositives) cls [] in
      deepen (fn n => (expand rules [] False
			     (fn x => x) (undefined,n,0); n)) 0 end;

fun bmeson fm =
  let val fm1 = askolemize(Not(generalize fm)) in
  map (bpuremeson o list_conj) (simpdnf fm1) end;

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)
(*
START_INTERACTIVE;
let emeson fm = meson (equalitize fm);

let ewd =
 <<(forall x. f(x) ==> g(x)) /\
   (exists x. f(x)) /\
   (forall x y. g(x) /\ g(y) ==> x = y)
   ==> forall y. g(y) ==> f(y)>>;

time bmeson ewd;
time emeson ewd;

END_INTERACTIVE;
*)