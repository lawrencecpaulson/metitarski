(* ========================================================================= *)
(* THE RESOLUTION PROOF PROCEDURE                                            *)
(* Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

(*
app load
 ["Useful", "Term", "Formula"];
*)

(*
*)
structure Poly :> Poly =
struct

open Useful Term Formula;

(* ------------------------------------------------------------------------------- *)
(* Basic arithmetic operations on Metis canonical polynomials.                     *)
(* ------------------------------------------------------------------------------- *)

fun mk_numeric n = Fn (IntInf.toString n, []);

fun dest_numeric (Fn (fname,[])) = IntInf.fromString fname
  | dest_numeric _               = NONE;

val is_numeric = can dest_numeric;

fun metis_numeral1 f c = mk_numeric(f (Option.valOf (dest_numeric c)));;

fun metis_numeral2 f m n = mk_numeric(f (Option.valOf (dest_numeric m)) (Option.valOf (dest_numeric n)));

(*metis_numeral1 IntInf.~ (Term.Fn("~1",[]));
Option.valOf (dest_numeric (Term.Fn("~1",[]))) < 0;*)

fun metis_poly_add vars pol1 pol2 =
  case (pol1,pol2) of
   (Term.Fn("+",[c, Term.Fn("*",[Term.Fn(x,[]), p])]),Term.Fn("+",[d, Term.Fn("*",[Term.Fn(y,[]), q])])) =>
   if Lib.earlier vars x y then metis_poly_cadd vars pol2 pol1
   else if Lib.earlier vars y x then metis_poly_cadd vars pol1 pol2 
   else let val cd = metis_poly_add vars c d 
	    val pq = metis_poly_add vars p q 
	in if pq = Term.Fn("0",[]) then cd
           else Term.Fn("+",[cd, Term.Fn("*",[Term.Fn(x,[]), pq])])
	end
    | (_,Term.Fn("+",_)) => metis_poly_cadd vars pol1 pol2
    | (Term.Fn("+",_),pol2) => metis_poly_cadd vars pol2 pol1
    | _ => metis_numeral2 ( curry op IntInf.+ ) pol1 pol2
and metis_poly_cadd vars pol1 (Term.Fn("+",[d, Term.Fn("*",[Term.Fn(y,[]), q])])) =
    Term.Fn("+",[metis_poly_add vars pol1 d, Term.Fn("*",[Term.Fn(y,[]), q])]);

fun metis_poly_neg (Term.Fn("+",[c, Term.Fn("*",[Term.Fn(x,[]), p])])) =
    Term.Fn("+",[metis_poly_neg c, Term.Fn("*",[Term.Fn(x,[]), metis_poly_neg p])])
    | metis_poly_neg (Term.Fn(ns,[])) = (case IntInf.fromString ns of
	SOME n => metis_numeral1 IntInf.~ (Term.Fn(ns,[]))
      | _ => Term.Fn("*",[Term.Fn(ns,[]), metis_poly_neg (Term.Fn("1",[]))])); 

fun metis_poly_sub vars p q = metis_poly_add vars p (metis_poly_neg q);

fun metis_poly_mul vars pol1 pol2 =
  case (pol1,pol2) of
   (Term.Fn("+",[c, Term.Fn("*",[Term.Fn(x,[]), p])]),Term.Fn("+",[d, Term.Fn("*",[Term.Fn(y,[]), q])])) =>
        if Lib.earlier vars x y then metis_poly_cmul vars pol2 pol1
        else metis_poly_cmul vars pol1 pol2
  | (Term.Fn("0",[]),_) => Term.Fn("0",[])
  | (_,Term.Fn("0",[])) => Term.Fn("0",[])
  | (_,Term.Fn("+",_)) => metis_poly_cmul vars pol1 pol2
  | (Term.Fn("+",_),_) => metis_poly_cmul vars pol2 pol1
  | _ => metis_numeral2 ( curry op IntInf.* ) pol1 pol2
and metis_poly_cmul vars pol1 (Term.Fn("+",[d, Term.Fn("*",[Term.Fn(y,[]), q])])) =
    metis_poly_add vars (metis_poly_mul vars pol1 d)
             (Term.Fn("+",[Term.Fn("0",[]),
                      Term.Fn("*",[Term.Fn(y,[]), metis_poly_mul vars pol1 q])]));

fun metis_poly_pow vars p n = funpow n (metis_poly_mul vars p) (Term.Fn("1",[]));

(* ------------------------------------------------------------------------- *)
(* Convert Metis term into canonical polynomial representative.              *)
(* ------------------------------------------------------------------------- *)

fun metis_polynate vars tm =
  case tm of
    Term.Var x => Term.Fn("+",[Term.Fn("0",[]), Term.Fn("*",[Term.Var x, Term.Fn("1",[])])])
  | Term.Fn(ns,[]) => (* tm *)
    (case IntInf.fromString ns of
	SOME n => tm
      | _ => Term.Fn("+",[Term.Fn("0",[]), Term.Fn("*",[tm, Term.Fn("1",[])])])) 
  | Term.Fn("^",[p,Term.Fn(ns,[])]) =>
    (case IntInf.fromString ns of
	SOME n => metis_poly_pow vars (metis_polynate vars p) n
      | _ => Lib.failwith ("polynate: not a numerical exponent : " ^ ns))
  | Term.Fn("*",[s,t]) => metis_poly_mul vars (metis_polynate vars s) (metis_polynate vars t)
  | Term.Fn("+",[s,t]) => metis_poly_add vars (metis_polynate vars s) (metis_polynate vars t)
  | Term.Fn("-",[s,t]) => metis_poly_sub vars (metis_polynate vars s) (metis_polynate vars t)
  | Term.Fn("-",[t]) => metis_poly_neg (metis_polynate vars t)
  | Term.Fn(s,_) => Lib.failwith ("Unexpected function symbol: "^s); 
(*
Term.toString (metis_polynate [] (Term.fromString "-1"));
Term.toString (metis_polynate ["x"] (Term.fromString "(-1+u)^2"));
Term.toString (metis_polynate ["u", "v"] (Term.fromString "-6 * ((u + (v^2))^2)"));
Term.toString (metis_polynate ["v", "u"] (Term.fromString "-6 * ((u + (v^2))^2)"));
Term.toString (metis_polynate ["x", "y"] (Term.fromString "6 * ((x^2 + (y^2))^2)"));
Term.toString (metis_polynate ["w", "x", "y", "z"] (Term.fromString "6 * ((w^2 + (x^2) + (y^2) + (z^2))^2)"));
*)
fun metis_polytest tm = (metis_polynate (NameSet.toList (Term.consts tm))) tm;
(*
Term.toString (metis_polytest (Term.fromString "(1+x)^2"));
Term.toString (metis_polytest (Term.fromString "6 * ((x + (y^2))^2)"));
Term.toString (metis_polytest (Term.fromString "6 * ((x^2 + (y^2))^2)"));
Term.toString (metis_polytest (Term.fromString "6 * ((w^2 + (x^2) + (y^2) + (z^2))^2)"));
*)

fun positive_poly (Term.Fn(ns,[])) = (if (String.isPrefix "~" ns) then Term.Fn("0",[]) 
  else Term.Fn(ns,[]))
  | positive_poly (Term.Fn ("~", [Term.Fn (ns, [])])) = Term.Fn("0",[])
  | positive_poly (Term.Fn("*",[s,t])) = Term.Fn("*",[s,(positive_poly t)])
  | positive_poly (Term.Fn("+",[s,t])) = Term.Fn("+",[(positive_poly s),(positive_poly t)]);

(*Term.toString (sparse (positive_poly (Term.fromString "~1 + u * (4 + u * (~5 + u * 2))")));*)

fun negative_poly (Term.Fn(ns,[])) = (if (String.isPrefix "~" ns) then metis_numeral1 IntInf.~ (Term.Fn(ns,[]))
  else Term.Fn("0",[]))
  | negative_poly (Term.Fn ("~", [Term.Fn (ns, [])])) = Term.Fn (ns, [])
  | negative_poly (Term.Fn("*",[s,t])) = Term.Fn("*",[s,(negative_poly t)])
  | negative_poly (Term.Fn("+",[s,t])) = Term.Fn("+",[(negative_poly s),(negative_poly t)]);

(*Term.toString ((negative_poly (Term.fromString "~1 + u * (4 + u * (~5 + u * 2))")));
Term.toString (sparse (negative_poly (Term.fromString "~1 + u * (4 + u * (~5 + u * 2))")));*)

fun sparse tm =
  case tm of 
    Term.Fn ("+",[s,t]) => 
    (case (sparse s) of Term.Fn("0",[]) => (sparse t) 
      | _ => (case (sparse t) of Term.Fn("0",[]) => (sparse s) | _ => Term.Fn ("+",[(sparse s),(sparse t)])))
  | Term.Fn ("*",[s,t]) => 
    (case (sparse t) of Term.Fn("0",[]) => Term.Fn("0",[])
      | Term.Fn("1",[]) => (sparse s) 
      | _ => Term.Fn ("*",[(sparse s),(sparse t)]))
  | _ => tm;


(*Term.toString (sparse (Term.fromString "~1+u*(u*(6+0))"));
Term.toString (sparse (Term.fromString "(6+u*0)"));
Term.toString (sparse (Term.fromString "(6+u*~1)"));
Term.toString (sparse (Term.fromString "(0+u*~1+v)"));
Term.toString (sparse (Term.fromString "0 + v * 1 + u * (0 + u * 0)"));
Term.toString (sparse (Term.fromString "1 + v * 0 + u * (0 + u * 1)"));
Term.toString (sparse (Term.fromString "0 + u * (0 + u * 0) + v * 1"));
Term.toString (sparse (Term.fromString "u * (0 + u * 0) + v * 1"));
Term.toString (sparse (Term.fromString "u * 0 + v"));
Term.toString (sparse (Term.fromString "1 + u * (0 + u * 1) + v * 0"));
*)

(* ------------------------------------------------------------------------- *)
(* Do likewise for Metis atom so the RHS is zero.                                  *)
(* ------------------------------------------------------------------------- *)

fun truthOf true = True
  | truthOf false = False;

local open IntInf in
fun simp_apply "*" [x,y] = mk_numeric (x*y)
  | simp_apply "/" [x,y] = 
      if y <> 0 andalso x mod y = 0 then mk_numeric (x div y)
      else Fn("/", map mk_numeric [x,y])
  | simp_apply "+" [x,y] = mk_numeric (x+y)
  | simp_apply "-" [x,y] = mk_numeric (x-y)
  | simp_apply "-" [x] = mk_numeric (~x);

fun simp_apply_lit "=" [x,y] = truthOf (x=y)
  | simp_apply_lit "<" [x,y] = truthOf (x<y)
  | simp_apply_lit "<=" [x,y] = truthOf (x<=y)
end;

fun arith_simplify_term (Fn (fname,args)) =
      let val args' = map arith_simplify_term args
      in
          if mem fname ["*","/","+","-" (*,"^"*)] 
          then simp_apply fname (map (valOf o dest_numeric) args')
               handle Option => Fn (fname, args')
          else Fn (fname, args')
      end
  | arith_simplify_term t = t;

fun arith_simplify_literal (Formula.Atom (fname,args)) = 
      let val args' = map arith_simplify_term args
      in
          if mem fname ["=","<","<="] 
          then simp_apply_lit fname (map (valOf o dest_numeric) args')
               handle Option => Atom (fname, args')
          else Atom (fname, args')
      end
  | arith_simplify_literal (Not f) =
	let
	   val f' = arith_simplify_literal f;
           val f'' = if (f' = True) then False else
                     if (f' = False) then True else
                     (Not f'); 
	in
           f''
	end 
  | arith_simplify_literal l = l;

fun metis_polyformula vars fm =
  case fm of
    Formula.False => Formula.False
  | Formula.True => Formula.True
(*  | Term.Atom (Term.Fn (a,[s,t])) => Term.Atom(Term.Fn(a,[(metis_polynate vars (Term.Fn("-",[s,t]))), Term.Fn("0",[])])) (*metis_polyatom vars fm*) *)
(*  | Term.Atom (Term.Fn (a,[s,t])) => Term.Atom(Term.Fn(a,[(sparse (metis_polynate vars (Term.Fn("-",[s,t])))), Term.Fn("0",[])])) (*metis_polyatom vars fm*) *)
    | Formula.Atom (a,[s,t]) => (case a of "=" => (case sparse(positive_poly ((metis_polynate vars (Term.Fn("-",[s,t]))))) of Term.Fn(ns,[]) =>
    (case IntInf.fromString ns of
	SOME n => Formula.Atom(a,[sparse(negative_poly ((metis_polynate vars (Term.Fn("-",[s,t]))))),sparse(positive_poly ((metis_polynate vars (Term.Fn("-",[s,t])))))])
      | _ => Formula.Atom(a,[sparse(positive_poly ((metis_polynate vars (Term.Fn("-",[s,t]))))),sparse(negative_poly ((metis_polynate vars (Term.Fn("-",[s,t])))))]))
    | _ => Formula.Atom(a,[sparse(positive_poly ((metis_polynate vars (Term.Fn("-",[s,t]))))),sparse(negative_poly ((metis_polynate vars (Term.Fn("-",[s,t])))))]))
    | _ => Formula.Atom(a,[sparse(positive_poly ((metis_polynate vars (Term.Fn("-",[s,t]))))),sparse(negative_poly ((metis_polynate vars (Term.Fn("-",[s,t])))))])) 
(*  | Term.Atom (Term.Fn (a,[s,t])) => Term.Atom(Term.Fn(a,[(sparse (metis_polynate vars s)),(sparse (metis_polynate vars t))])) (*metis_polyatom vars fm*) *)
  | Formula.Not p => Formula.Not (metis_polyformula vars p) 
  | Formula.And (p,q) => Formula.And ((metis_polyformula vars p),(metis_polyformula vars q))
  | Formula.Or (p,q) => Formula.Or ((metis_polyformula vars  p),(metis_polyformula vars  q))
  | Formula.Imp (p,q) => Formula.Imp ((metis_polyformula vars  p),(metis_polyformula vars  q))
  | Formula.Iff (p,q) => Formula.Iff ((metis_polyformula vars  p),(metis_polyformula vars  q))
  | Formula.Forall (x,p) => Formula.Forall (x,(metis_polyformula vars  p))
  | Formula.Exists (x,p) => Formula.Exists (x,(metis_polyformula vars  p));


fun metis_polyformulatest fm = (metis_polyformula (NameSet.toList (Formula.consts fm))) fm;

(*Formula.toString (metis_polyformulatest (Formula.fromString "u - 1 = u^2"));
Formula.toString (metis_polyformula ["u", "v"] (Formula.fromString "v - 1 <= u^2"));
Formula.toString (metis_polyformula ["v", "u"] (Formula.fromString "v - 1 <= u^2"));
Formula.toString (metis_polyformula ["v", "u"] (Formula.fromString "u^2 <= v - 1"));
Formula.toString (metis_polyformulatest (Formula.fromString "v - 1 = u^2"));
Formula.toString (metis_polyformulatest (Formula.fromString "u - 1 = v^2"));
Formula.toString (metis_polyformulatest (Formula.fromString "u + u^2 - 1 = v^2"));
Formula.toString (metis_polyformulatest (Formula.fromString "v + v^2 - 1 = u^2"));
Formula.toString (metis_polyformulatest (Formula.fromString "x + x^2 - 1 = y^2"));
Formula.toString (metis_polyformulatest (Formula.fromString "y + y^2 - 1 = x^2"));
Formula.toString (metis_polyformulatest (Formula.fromString " ~(1) + u * (4 + u * (5 + u * 2)) = 0"));
Formula.toString (metis_polyformulatest (Formula.fromString " u^2 = ~(1) + u * (4 + u * (5 + u * 2))"));
metis_polyformulatest (Formula.fromString "~4 <= 0");
metis_polyformulatest (Formula.fromString "-4 <= 0");
*)


end