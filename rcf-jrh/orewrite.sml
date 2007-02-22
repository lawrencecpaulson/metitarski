(* ========================================================================= *)
(* Ordered rewriting.                                                        *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

(* ------------------------------------------------------------------------- *)
(* Rewriting constrained by ordering.                                        *)
(* ------------------------------------------------------------------------- *)

fun orewrite1 ord eq t =
  case eq of
    (Atom(R("=",[l,r]))) =>
        let val t' = termsubst (term_match l t) r in
        if ord t t' then t' else failwith "orewrite1: not ordered" end
  | _ => failwith "orewrite1: not an equation";

(* ------------------------------------------------------------------------- *)
(* Rewriting with set of ordered and unordered equations.                    *)
(* ------------------------------------------------------------------------- *)

fun orewrite ord (oeqs,ueqs) tm =
  ((tryfind (fn eq => rewrite1 eq tm) oeqs)
  handle Failure _ => tryfind (fn eq => orewrite1 ord eq tm) ueqs);

(* ------------------------------------------------------------------------- *)
(* Split equations into orientable and non-orientable; orient the former.    *)
(* ------------------------------------------------------------------------- *)

fun tryorient ord (eq as Atom(R("=",[l,r]))) (oeqs,ueqs) =
  if ord l r then (eq::oeqs,ueqs)
  else if ord r l then (Atom(R("=",[r,l]))::oeqs,ueqs)
  else (oeqs,eq::ueqs);

(* ------------------------------------------------------------------------- *)
(* Evaluate "hypothetical" LPO based on ordering of variables.               *)
(* ------------------------------------------------------------------------- *)

fun lpoh_gt vord w s t =
  case (s,t) of
    (Var y,Var x) => vord y > vord x
  | (_,Var x) => exists (fn y => vord y >= vord x) (fvt s)
  | (Fn(f,fargs),Fn(g,gargs)) =>
        exists (fn si => lpoh_ge vord w si t) fargs orelse
        forall (lpoh_gt vord w s) gargs andalso
        (f = g andalso lexord (lpoh_gt vord w) fargs gargs orelse
         w (f,length fargs) (g,length gargs))
    | _ => false

and lpoh_ge vord w s t = (s = t) orelse lpoh_gt vord w s t;

(* ------------------------------------------------------------------------- *)
(* All ways to identify subsets of the variables in a formula.               *)
(* ------------------------------------------------------------------------- *)

fun allpartitions l =
  let fun allinsertions x l acc =
    itlist (fn p => fn acc => ((x::p)::(gen_rem (op =) (l,p))) :: acc) l
           (([x]::l)::acc) 
  in itlist (fn h => fn y => itlist (allinsertions h) y []) l [[]]
  end;

fun identify vars fnc =
  let val x = Var(hd vars) in itlist (fn v => (v |-> x) slt) vars fnc end;

fun allidentifications fm =
  let val fvs = fv fm in
  map (fn p => formsubst(itlist identify p undefined) fm)
      (allpartitions fvs) end;

(* ------------------------------------------------------------------------- *)
(* Find all orderings of variables.                                          *)
(* ------------------------------------------------------------------------- *)

fun allpermutations l =
  if l = [] then [[]] else
  itlist (fn h => fn acc => map (fn t => h::t)
                (allpermutations (gen_rem (op =) (l,h))) @ acc) l [];

fun allvarorders l =
  map (fn vlis => fn x => index x vlis) (allpermutations l);

(* ------------------------------------------------------------------------- *)
(* Test critical triple for joinability under all variable orders.           *)
(* ------------------------------------------------------------------------- *)

fun ojoinable ord oueqs (Atom(R("=",[s,t]))) =
  depth (orewrite ord oueqs) s = depth (orewrite ord oueqs) t;

fun allojoinable w oueqs eq =
  forall (fn eq' =>
            forall (fn vord => ojoinable (lpoh_gt vord w) oueqs eq')
                   (allvarorders(fv eq')))
         (allidentifications eq);

(* ------------------------------------------------------------------------- *)
(* Find the critical pairs not joinable by naive variable order splits.      *)
(* ------------------------------------------------------------------------- *)

fun unjoined w ((oueqs as (oeqs,ueqs)),unj,critts) =
  case critts of
    (eq as Atom(R("=",[s,t])))::ocritts =>
        let val s' = depth (orewrite ord oueqs) s
            val t' = depth (orewrite ord oueqs) t 
	in
            if s' = t' then unjoined w (oueqs,unj,ocritts)
            else if allojoinable w oueqs eq
            then unjoined w (oueqs,unj,ocritts)
            else unjoined w (oueqs,Atom(R("=",[s',t']))::unj,ocritts)
	end
  | [] => unj;

(* ------------------------------------------------------------------------- *)
(* Overall function to return possibly-unjoinable critical pairs.            *)
(* ------------------------------------------------------------------------- *)

fun unjoinables plis eqs =
  let val w = weight plis
      val ord = lpo_gt w
      val oueqs = itlist (tryorient ord) eqs ([],[])
      val critts = unions2 (allpairs critical_pairs eqs eqs) in
      unjoined w (oueqs,[],critts) end;

(* ------------------------------------------------------------------------- *)
(* Example: pure AC.                                                         *)
(* ------------------------------------------------------------------------- *)
(*
START_INTERACTIVE;
let eqs = [<<x * y = y * x>>; <<(x * y) * z = x * y * z>>];

unjoinables ["*"] eqs;
*)
(* ------------------------------------------------------------------------- *)
(* 4.2: associativity and commutativity.                                     *)
(* ------------------------------------------------------------------------- *)
(*
let eqs =
 [<<x * y = y * x>>;
  <<(x * y) * z = x * y * z>>;
  <<x * y * z = y * x * z>>];

unjoinables ["*"] eqs;
*)
(* ------------------------------------------------------------------------- *)
(* Example of normalizing expressions.                                       *)
(* ------------------------------------------------------------------------- *)

val ord = lpo_gt (fn (s,n) => fn (s',n') => s > s' orelse s = s' andalso n > n');
(*
val acnorm =
  depth(orewrite ord (itlist (tryorient ord) eqs ([],[])));

acnorm <<|(4 * 3) * (1 * 5 * 1 * 2)|>>;
*)
(* ------------------------------------------------------------------------- *)
(* 4.4: associativity, commutativity and idempotence.                        *)
(* ------------------------------------------------------------------------- *)
(*
let eqs =
 [<<(x * y) * z = x * y * z>>;
  <<x * y = y * x>>;
  <<x * (y * z) = y * (x * z)>>;
  <<x * x = x>>;
  <<x * (x * y) = x * y>>];

unjoinables ["*"] eqs;
*)
(* ------------------------------------------------------------------------- *)
(* 4.8: Boolean rings.                                                       *)
(* ------------------------------------------------------------------------- *)
(*
let eqs =
 [<<x + y = y + x>>;               <<x * y = y * x>>;
  <<x + y + z = y + x + z>>;       <<x * y * z = y * x * z>>;
  <<x + x = 0>>;                   <<x + 0 = x>>;
  <<0 + x = x>>;                   <<x * x = x>>;
  <<1 * x = x>>;                   <<x * 1 = x>>;
  <<x * 0 = 0>>;                   <<0 * x = 0>>;
  <<(x * y) * z = x * y * z>>;      <<(x + y) + z = x + y + z>>;
  <<x * (y + z) = x * y + x * z>>; <<(x + y) * z = x * z + y * z>>;
  <<x * (x * y) = x * y>>;         <<x + (x + y) = y>>];

unjoinables ["0"; "1"; "+"; "*"] eqs;
*)
(* ------------------------------------------------------------------------- *)
(* Translation to propositional logic.                                       *)
(* ------------------------------------------------------------------------- *)
(*
fun prop_of_boolterm tm =
  case tm of
    Fn("+",[p,q]) => Not(Iff(prop_of_boolterm p,prop_of_boolterm q))
  | Fn("*",[p,q]) => And(prop_of_boolterm p,prop_of_boolterm q)
  | Fn("0",[]) => False
  | Fn("1",[]) => True
  | Var x => Atom(R(x,[]));

let prop_of_bool (Atom(R("=",[s,t]))) =
  Iff(prop_of_boolterm s,prop_of_boolterm t);

forall tautology (map prop_of_bool eqs);
END_INTERACTIVE;
*)
(* ------------------------------------------------------------------------- *)
(* Translation back.                                                         *)
(* ------------------------------------------------------------------------- *)

fun bool_of_prop fm =
  case fm of
    False => Fn("0",[])
  | True => Fn("1",[])
  | Atom(R(p,[])) => Fn(p,[])
  | Not(p) => Fn("+",[bool_of_prop p, Fn("1",[])])
  | And(p,q) => Fn("*",[bool_of_prop p, bool_of_prop q])
  | Or(p,q) => let val p' = bool_of_prop p 
		   val q' = bool_of_prop q in
		   Fn("+",[p', Fn("+",[q', Fn("*",[p',q'])])]) end
  | Imp(p,q) => bool_of_prop(Or(Not p,q))
  | Iff(p,q) => let val  p' = bool_of_prop p 
		    val q' = bool_of_prop q in
                    Fn("+",[p', Fn("+",[q', Fn("1",[])])]) end;

(* ------------------------------------------------------------------------- *)
(* Canonical simplifier for Boolean rings.                                   *)
(* ------------------------------------------------------------------------- *)
(*
START_INTERACTIVE;
*)
val ord =
  let fun w f g =
    case (f,g) of
      (("*",2),("+",2)) => true
    | ((_,2),(_,0)) => true
    | ((s,0),(s',0)) => s > s'
    | _ => false in
  lpo_gt w end;
(*
val boolnorm =
  depth(orewrite ord (itlist (tryorient ord) eqs ([],[])));
*)
(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)
(*
boolnorm (bool_of_prop <<p /\ q \/ ~p \/ ~q>>);

boolnorm (bool_of_prop <<(p ==> q) \/ (q ==> p)>>);

boolnorm (bool_of_prop <<p \/ q ==> q \/ (p <=> q)>>);
*)
(* ------------------------------------------------------------------------- *)
(* 4.5: Groups of exponent two                                               *)
(* ------------------------------------------------------------------------- *)
(*
let eqs =
 [<<(x * y) * z = x * y * z>>;
  <<x * y = y * x>>;
  <<x * (y * z) = y * (x * z)>>;
  <<x * x = 1>>;
  <<x * (x * y) = y>>;
  <<x * 1 = x>>;
  <<1 * x = x>>];

unjoinables ["1"; "*"] eqs;
*)
(* ------------------------------------------------------------------------- *)
(* 4.7: Distributivity.                                                      *)
(* ------------------------------------------------------------------------- *)
(*
let eqs =
 [<<(x * y) * z = x * y * z>>;
  <<x * y = y * x>>;
  <<x * y * z = y * x * z>>;
  <<x * (y + z) = x * y + x * z>>;
  <<(x + y) * z = x * z + y * z>>];

unjoinables ["+"; "*"] eqs;

END_INTERACTIVE;
*)