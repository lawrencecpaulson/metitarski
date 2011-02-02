(* ========================================================================= *)
(* A LOGICAL KERNEL FOR FIRST ORDER CLAUSAL THEOREMS                         *)
(* Copyright (c) 2001 Joe Hurd, distributed under the GNU GPL version 2      *)
(* ========================================================================= *)

structure Thm :> Thm =
struct

open Useful;

(* ------------------------------------------------------------------------- *)
(* An abstract type of first order logic theorems.                           *)
(* ------------------------------------------------------------------------- *)

type clause = LiteralSet.set;

datatype inferenceType =
    Axiom
  | Assume
  | Subst
  | Factor
  | Resolve
  | Refl
  | Equality
  | Arith
  | Decision
  | Split
  | Cases

datatype thm = Thm of clause * (inferenceType * thm list);

type inference = inferenceType * thm list;

(* ------------------------------------------------------------------------- *)
(* Theorem destructors.                                                      *)
(* ------------------------------------------------------------------------- *)

fun clause (Thm (cl,_)) = cl;

fun inference (Thm (_,inf)) = inf;

(* Tautologies *)

fun some_ge0 (true, ("<=",[s,t])) = if Poly.isInt 0 s then SOME t else NONE
  | some_ge0 _ = NONE;

fun some_gt0 (false, ("<=",[t,s])) = if Poly.isInt 0 s then SOME t else NONE
  | some_gt0 _ = NONE;

fun some_le0 (true, ("<=",[t,s])) = if Poly.isInt 0 s then SOME t else NONE
  | some_le0 _ = NONE;

fun some_lt0 (false, ("<=",[s,t])) = if Poly.isInt 0 s then SOME t else NONE
  | some_lt0 _ = NONE;

(*A clause that contains literals of the form x<=0 and x>=0 is a tautology. 
  These frequently arise from the division axioms.*)
fun isOrderTaut th =
  let val lits = (LiteralSet.toList o clause) th
      val ge_ts = List.mapPartial some_ge0 lits
      val gt_ts = List.mapPartial some_gt0 lits
      val le_ts = List.mapPartial some_le0 lits
      val lt_ts = List.mapPartial some_lt0 lits
      fun pos (Term.Fn("*", [t,u])) = (pos t andalso pos u) orelse (neg t andalso neg u)
        | pos (Term.Fn("/", [t,u])) = (pos t andalso pos u) orelse (neg t andalso neg u)
        | pos (Term.Fn("cosh", [t])) = true             (*cosh(t) is always positive*)
        | pos (Term.Fn("exp", [t])) = true              (*exp(t) is always positive*)
        | pos (Term.Fn("pow", [t,u])) = true
            (*The function pow is defined by pow(X,Y) = exp(Y*ln(X)).
              It must not be confused with the function ^, which takes integer powers only.*)
        | pos t = List.exists (Term.equal t) le_ts (*assume the negation of other literals*)
      and neg (Term.Fn("*", [t,u])) = (pos t andalso neg u) orelse (neg t andalso pos u)
        | neg (Term.Fn("/", [t,u])) = (pos t andalso neg u) orelse (neg t andalso pos u)
        | neg t = List.exists (Term.equal t) ge_ts
  in  List.exists pos (ge_ts@gt_ts) orelse List.exists neg (le_ts@lt_ts) end;

fun swap_le (true, ("<=",[t,u])) = SOME (true, ("<=",[u,t]))
  | swap_le _ = NONE;

(*A clause that contains literals of the form x<=y and x>=y is a tautology.*)
fun isLinearTaut th =
  let val lset = clause th
      val swaps = List.mapPartial swap_le (LiteralSet.toList lset)
  in  List.exists (fn u => LiteralSet.member u lset) swaps end;

local
  fun chk (_,NONE) = NONE
    | chk ((pol,atm), SOME set) =
      if (pol andalso Atom.isRefl atm) orelse AtomSet.member atm set then NONE
      else SOME (AtomSet.add set atm);
  fun isPropTautology th =
      case LiteralSet.foldl chk (SOME AtomSet.empty) (clause th) of
        SOME _ => false
      | NONE => true;
in
  fun isTautology th = isPropTautology th orelse isLinearTaut th orelse isOrderTaut th
end;

(* Contradictions *)

fun isContradiction th = LiteralSet.null (clause th);

(* Unit theorems *)

fun destUnit (Thm (cl,_)) =
    if LiteralSet.size cl = 1 then LiteralSet.pick cl
    else raise Error "Thm.destUnit";

val isUnit = can destUnit;

(* Unit equality theorems *)

fun destUnitEq th = Literal.destEq (destUnit th);

val isUnitEq = can destUnitEq;

(* Literals *)

fun member lit (Thm (cl,_)) = LiteralSet.member lit cl;

fun negateMember lit (Thm (cl,_)) = LiteralSet.negateMember lit cl;

(* ------------------------------------------------------------------------- *)
(* A total order.                                                            *)
(* ------------------------------------------------------------------------- *)

fun compare (th1,th2) = LiteralSet.compare (clause th1, clause th2);

fun equal th1 th2 = LiteralSet.equal (clause th1) (clause th2);

(* ------------------------------------------------------------------------- *)
(* Free variables.                                                           *)
(* ------------------------------------------------------------------------- *)

fun freeIn v (Thm (cl,_)) = LiteralSet.freeIn v cl;

fun freeVars (Thm (cl,_)) = LiteralSet.freeVars cl;

(* ------------------------------------------------------------------------- *)
(* Pretty-printing.                                                          *)
(* ------------------------------------------------------------------------- *)

fun inferenceTypeToString Axiom = "Axiom"
  | inferenceTypeToString Arith = "Arith"
  | inferenceTypeToString Decision = "Decision"
  | inferenceTypeToString Split = "Split"
  | inferenceTypeToString Cases = "Cases"
  | inferenceTypeToString Assume = "Assume"
  | inferenceTypeToString Subst = "Subst"
  | inferenceTypeToString Factor = "Factor"
  | inferenceTypeToString Resolve = "Resolve"
  | inferenceTypeToString Refl = "Refl"
  | inferenceTypeToString Equality = "Equality";

fun ppInferenceType inf =
    Print.ppString (inferenceTypeToString inf);

local
  fun toFormula th =
      Formula.listMkDisj
        (map Literal.toFormula (LiteralSet.toList (clause th)));
in
  fun pp th =
      Print.blockProgram Print.Inconsistent 3
        [Print.addString "|- ",
         Formula.pp (toFormula th)];
end;

val toString = Print.toString pp;

(* ------------------------------------------------------------------------- *)
(* Primitive rules of inference.                                             *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(*                                                                           *)
(* ----- axiom C                                                             *)
(*   C                                                                       *)
(* ------------------------------------------------------------------------- *)

fun axiom cl = Thm (cl,(Axiom,[]));

fun split cl ths = Thm (cl,(Split,ths));

fun cases cl ths = Thm (cl,(Cases,ths));

(* ------------------------------------------------------------------------- *)
(*                                                                           *)
(* ----------- assume L                                                      *)
(*   L \/ ~L                                                                 *)
(* ------------------------------------------------------------------------- *)

fun assume lit =
    Thm (LiteralSet.fromList [lit, Literal.negate lit], (Assume,[]));

(* ------------------------------------------------------------------------- *)
(*    C                                                                      *)
(* -------- subst s                                                          *)
(*   C[s]                                                                    *)
(* ------------------------------------------------------------------------- *)

fun subst sub (th as Thm (cl,inf)) =
    let
      val cl' = LiteralSet.subst sub cl
    in
      if Portable.pointerEqual (cl,cl') then th
      else
        case inf of
          (Subst,_) => Thm (cl',inf)
        | _ => Thm (cl',(Subst,[th]))
    end;

(* ------------------------------------------------------------------------- *)
(*   L \/ C    ~L \/ D                                                       *)
(* --------------------- resolve L                                           *)
(*        C \/ D                                                             *)
(*                                                                           *)
(* The literal L must occur in the first theorem, and the literal ~L must    *)
(* occur in the second theorem.                                              *)
(* ------------------------------------------------------------------------- *)

fun resolve lit (th1 as Thm (cl1,_)) (th2 as Thm (cl2,_)) =
    let
      val cl1' = LiteralSet.delete cl1 lit
      and cl2' = LiteralSet.delete cl2 (Literal.negate lit)
    in
      Thm (LiteralSet.union cl1' cl2', (Resolve,[th1,th2]))
    end;

(*MetisDebug
val resolve = fn lit => fn pos => fn neg =>
    resolve lit pos neg
    handle Error err =>
      raise Error ("Thm.resolve:\nlit = " ^ Literal.toString lit ^
                   "\npos = " ^ toString pos ^
                   "\nneg = " ^ toString neg ^ "\n" ^ err);
*)

(* ------------------------------------------------------------------------- *)
(*                                                                           *)
(* --------- refl t                                                          *)
(*   t = t                                                                   *)
(* ------------------------------------------------------------------------- *)

fun refl tm = Thm (LiteralSet.singleton (true, Atom.mkRefl tm), (Refl,[]));

(* ------------------------------------------------------------------------- *)
(*                                                                           *)
(* ------------------------ equality L p t                                   *)
(*   ~(s = t) \/ ~L \/ L'                                                    *)
(*                                                                           *)
(* where s is the subterm of L at path p, and L' is L with the subterm at    *)
(* path p being replaced by t.                                               *)
(* ------------------------------------------------------------------------- *)

fun equality lit path t =
    let
      val s = Literal.subterm lit path

      val lit' = Literal.replace lit (path,t)

      val eqLit = Literal.mkNeq (s,t)

      val cl = LiteralSet.fromList [eqLit, Literal.negate lit, lit']
    in
      Thm (cl,(Equality,[]))
    end;

(* ------------------------------------------------------------------------- *)
(*                                                                           *)
(* Arithmetic simplification of certain literals                             *)
(*                                                                           *)
(* ------------------------------------------------------------------------- *)

fun fromFormula (Formula.Atom atm) = SOME (true,atm)
  | fromFormula (Formula.Not (Formula.Atom atm)) = SOME (false,atm)
  | fromFormula Formula.False = NONE
  | fromFormula _ = raise Error "Thm.fromFormula";

fun arith (th as Thm (cl,_)) =
  let val lits = Poly.metis_poly_lits (LiteralSet.toList cl)
      val cl' = if List.exists (Formula.equal Formula.True) lits 
                then raise Error "Thm.arith" (*Tautology, therefore reject*)
                else LiteralSet.fromList (List.mapPartial fromFormula lits)
  in
    if LiteralSet.equal cl cl' then th else Thm (cl',(Arith,[th]))
  end; 

(* ------------------------------------------------------------------------- *)
(*                                                                           *)
(* Creating a clause with the help of a decision procedure                   *)
(*                                                                           *)
(* ------------------------------------------------------------------------- *)

(*Simulated case splitting: to be deleted once the real thing is available.
  This function ensures that case labels used in the derivation are retained.*)
fun addLabels (th, lits) = 
      LiteralSet.union lits (LiteralSet.filter Literal.is_label (clause th));

fun decision cl ths = 
  if Qepcad.call_qepcad_conj cl (map clause ths) 
  then Thm (foldl addLabels cl ths, (Decision,ths))
  else raise Error "Thm.decision";

end
