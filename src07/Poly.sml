(* ========================================================================= *)
(* POLYNOMIAL OPERATIONS *)
(* ========================================================================= *)

structure Poly (*:> Poly*) =
struct

open Useful Term Formula;

(* ------------------------------------------------------------------------------- *)
(* Basic arithmetic operations on Metis canonical polynomials.                     *)
(* ------------------------------------------------------------------------------- *)

fun mk_numeric n = Fn (IntInf.toString n, []);

fun dest_numeric (Fn (fname,[])) = IntInf.fromString fname
  | dest_numeric _               = NONE;

(*metis_numeral1 IntInf.~ (Term.Fn("~1",[]));
Option.valOf (dest_numeric (Term.Fn("~1",[]))) < 0;*)

val is_numeric = Option.isSome o dest_numeric;

fun metis_numeral1 f t = mk_numeric(f (Option.valOf (dest_numeric t)));

fun metis_numeral2 f m n = mk_numeric(f (Option.valOf (dest_numeric m)) (Option.valOf (dest_numeric n)));

(**** Function "rational" expresses rational numbers to represent coefficients. Its two
  operands MUST BE INTEGER LITERALS.  The alternative would be to include rationals in our 
  actual data structures. Integers are represented as before, by constants.*)

fun mk_rational r = 
  case Rat.quotient_of_rat r of
      (m',1) => mk_numeric m'
    | (m',n') => Term.Fn("rational",[mk_numeric m', mk_numeric n']);

fun dest_ratquo (s,t) =
      SOME (Rat.rat_of_quotient (Option.valOf (dest_numeric s), Option.valOf (dest_numeric t)))
      handle Option => NONE | Rat.DIVZERO => NONE;

fun dest_rational (Term.Fn("rational",[s,t])) = dest_ratquo (s,t)
  | dest_rational (Term.Fn("/",[s,t])) = dest_ratquo (s,t)
  | dest_rational (Fn (fname,[])) = Option.map Rat.rat_of_intinf (IntInf.fromString fname)
  | dest_rational _ = NONE;

fun metis_rational1 f t =
  mk_rational (f (Option.valOf (dest_rational t)));

fun metis_rational2 f m n =
  mk_rational (f (Option.valOf (dest_rational m), Option.valOf (dest_rational n)));

fun mk_sum (s,t) = Term.Fn("+",[s,t]);
fun mk_prod (s,t) = Term.Fn("*",[s,t]);
fun mk_quo (s,t) = Term.Fn("/",[s,t]);

val kboCmp = KnuthBendixOrder.compare KnuthBendixOrder.default;

(*A "total" K-B ordering. NB I don't know what it means for kboCmp to return NONE.*)
fun kbOrder (x,y) = Option.getOpt (kboCmp (x,y), EQUAL);

fun priority x y = 
  case kboCmp (x,y) of
      NONE => Term.compare (x,y)  (*Why first KBO? To isolate log and exp, with their big weights*)
    | SOME c => c;

fun horner_atom x = Term.Fn ("+",[Term.Fn("0",[]), Term.Fn("*",[x, Term.Fn("1",[])])]);

fun horner_add pol1 pol2 =
  case (pol1,pol2) of
      (Term.Fn("+",[c, Term.Fn("*",[x, p])]),
       Term.Fn("+",[d, Term.Fn("*",[y, q])])) =>
	  (case priority x y of
	      GREATER => horner_cadd pol2 pol1
	    | LESS    => horner_cadd pol1 pol2
	    | EQUAL   => 
		let val cd = horner_add c d 
		    val pq = horner_add p q 
		in if pq = Term.Fn("0",[]) then cd
		   else Term.Fn("+",[cd, Term.Fn("*",[x, pq])])
		end)
      | (Term.Fn("0",[]),_) => pol2
      | (_,Term.Fn("+",_)) => horner_cadd pol1 pol2
      | (Term.Fn("+",_),pol2) => horner_cadd pol2 pol1
      | _ => metis_rational2 Rat.add pol1 pol2
and horner_cadd pol1 (Term.Fn("+",[d, e])) =
      Term.Fn("+",[horner_add pol1 d, e]);

fun horner_neg (Term.Fn("+", [c, Term.Fn("*",[d, p])])) =
      Term.Fn("+", [horner_neg c, Term.Fn("*",[d, horner_neg p])])
  | horner_neg t = (metis_rational1 Rat.neg t 
                        handle Option => mk_prod (t, Term.Fn("~1",[]))); 

fun horner_sub p q = horner_add p (horner_neg q);

fun horner_mul pol1 pol2 =
  case (pol1,pol2) of
      (Term.Fn("+",[c, Term.Fn("*",[x, p])]),
       Term.Fn("+",[d, Term.Fn("*",[y, q])])) =>
	  (case priority x y of
	      GREATER => horner_cmul pol2 pol1
	    | _ => horner_cmul pol1 pol2)
    | (Term.Fn("0",[]),_) => Term.Fn("0",[])
    | (_,Term.Fn("0",[])) => Term.Fn("0",[])
    | (_,Term.Fn("+",_)) => horner_cmul pol1 pol2
    | (Term.Fn("+",_),_) => horner_cmul pol2 pol1
    | _ => metis_rational2 Rat.mult pol1 pol2
and horner_cmul pol1 (Term.Fn("+",[d, Term.Fn("*",[p, q])])) =
      horner_add (horner_mul pol1 d)
	       (Term.Fn("+",[Term.Fn("0", []),
			     Term.Fn("*", [p, horner_mul pol1 q])]));

fun horner_pow p n = funpow n (horner_mul p) (Term.Fn("1",[]));

(* ------------------------------------------------------------------------- *)
(* Convert Metis term into canonical polynomial representative.              *)
(* ------------------------------------------------------------------------- *)

fun metis_polynate tm =
  case tm of
    Term.Fn(ns,[]) => (*It is a number, or it is a variable like u, v*)
      (case IntInf.fromString ns of SOME n => tm | _ => horner_atom tm)
  | Term.Fn("rational",_) => tm
  | Term.Fn("^",[p,Term.Fn(ns,[])]) =>
      (case IntInf.fromString ns of
	  SOME n => horner_pow (metis_polynate p) n
	| _ => raise Error ("polynate: not a constant integer exponent : " ^ ns))
  | Term.Fn("/",[s,t]) => 
     (case dest_numeric t of
          SOME 0 => horner_atom tm  (*leave division by zero as-is*)
        | SOME n => horner_mul (metis_polynate s) (mk_rational (Rat.inv (Rat.rat_of_intinf n)))
        | NONE => horner_atom tm)
  | Term.Fn("*",[s,t]) => horner_mul (metis_polynate s) (metis_polynate t)
  | Term.Fn("+",[s,t]) => horner_add (metis_polynate s) (metis_polynate t)
  | Term.Fn("-",[s,t]) => horner_sub (metis_polynate s) (metis_polynate t)
  | Term.Fn("-",[t]) => horner_neg (metis_polynate t)
  | _ => horner_atom tm; 
(*
open Poly;
fun printTm t = print (Term.toString t ^ "\n");
printTm (metis_polynate (Term.fromString "-1"));
printTm (metis_polynate (Term.fromString "(-1+u)^2"));
printTm (metis_polynate (Term.fromString "(u + v)^6"));
printTm (metis_polynate (Term.fromString "-6 * ((u + (v^2))^2)"));
printTm (metis_polynate (Term.fromString "-6 * ((u + (v^2))^2)"));
printTm (metis_polynate (Term.fromString "6 * ((x^2 + (y^2))^2)"));
printTm (metis_polynate (Term.fromString "6 * ((w^2 + (x^2) + (y^2) + (z^2))^2)"));
printTm (metis_polynate (Term.fromString "(u + v)^3 + ln(u)"));
printTm (metis_polynate (Term.fromString "exp(u) + u + v + v + ln(u)"));
printTm (metis_polynate (Term.fromString "(u + ln(u))^6"));

printTm (metis_polynate (Term.fromString "(1+x)^2"));
printTm (metis_polynate (Term.fromString "6 * ((x + (y^2))^2)"));
printTm (metis_polynate (Term.fromString "6 * ((x^2 + (y^2))^2)"));
printTm (metis_polynate (Term.fromString "6 * ((w^2 + (x^2) + (y^2) + (z^2))^2)"));
*)

(*Extract the positive terms*)
fun positive_poly (Term.Fn ("-", [Term.Fn (ns, [])])) = Term.Fn("0",[])
  | positive_poly (Term.Fn("*",[s,t])) = Term.Fn("*",[s, positive_poly t])
  | positive_poly (Term.Fn("+",[s,t])) = Term.Fn("+",[positive_poly s, positive_poly t])
  | positive_poly t = 
     (case dest_rational t of
          SOME r => if Rat.ge0 r then t else Term.Fn("0",[]) 
        | NONE => t);

(*printTm (arith_simplify_term (positive_poly (Term.fromString "~1 + u * (4 + u * (~5 + u * 2))")));*)

(*Extract the negative terms, while making them positive*)
fun negative_poly (Term.Fn ("-", [Term.Fn (ns, [])])) = Term.Fn (ns, [])
  | negative_poly (Term.Fn("*",[s,t])) = Term.Fn("*",[s, negative_poly t])
  | negative_poly (Term.Fn("+",[s,t])) = Term.Fn("+",[negative_poly s, negative_poly t])
  | negative_poly t = 
     (case dest_rational t of
          SOME r => if Rat.ge0 r then Term.Fn("0",[])  else metis_rational1 Rat.neg t
        | NONE => Term.Fn("0",[]));

(*printTm ((negative_poly (Term.fromString "~1 + u * (4 + u * (~5 + u * 2))")));
printTm (arith_simplify_term (negative_poly (Term.fromString "~1 + u * (4 + u * (~5 + u * 2))")));*)

(*Reverse the Horner transformation, producing a sum of products [UNUSED]*)
fun monomials (Term.Fn ("+",[s,t])) ms = monomials s (monomials t ms)
  | monomials (Term.Fn ("*",[s,t])) ms =
      let val ns = monomials t []              (*the second factor is likely to be a sum*)
          fun times x = Term.Fn ("*",[s,x])
      in map times ns @ ms end
  | monomials (Term.Fn("0",[])) ms = ms
  | monomials t ms = t::ms;

(*Currently unused: not clear it is helpful*)
fun flat_sum t = 
  case monomials t [] of
      [] => mk_numeric 0
    | m::ms => List.foldl mk_sum m ms;

(*
printTm (flat_sum (metis_polynate (Term.fromString "u + ln(u) + v")));
printTm (flat_sum (metis_polynate (Term.fromString "exp(u) + ln(u) + v")));
printTm (flat_sum (metis_polynate (Term.fromString "exp(u)*2 - (ln(u) + v)")));
*)

(* ------------------------------------------------------------------------- *)
(* Do likewise for Metis atom so the RHS is zero.                                  *)
(* ------------------------------------------------------------------------- *)

fun truthOf true = True
  | truthOf false = False;

fun numeric_simp_apply "*" [x,y] = metis_rational2 Rat.mult x y
  | numeric_simp_apply "/" [x,y] = metis_rational2 Rat.mult x (metis_rational1 Rat.inv y)
  | numeric_simp_apply "rational" [x,y] = metis_rational2 Rat.mult x (metis_rational1 Rat.inv y)
  | numeric_simp_apply "+" [x,y] = metis_rational2 Rat.add x y
  | numeric_simp_apply "-" [x,y] = metis_rational2 Rat.add x (metis_rational1 Rat.neg y)
  | numeric_simp_apply "-" [x] = metis_rational1 Rat.neg x;

(*We remove "rational" again (because they are only used internally) *)
fun no_rational (Term.Fn ("rational",[s,t])) = Term.Fn ("/",[s,t])
  | no_rational t = t;

fun simp_Fn (fname, args) =
  no_rational (numeric_simp_apply fname args)
  handle Option      => Fn (fname, args)
       | Rat.DIVZERO => Fn (fname, args);

fun simp_Not Formula.True = Formula.False
  | simp_Not Formula.False = Formula.True
  | simp_Not p = Formula.Not p;


(*Combines all numberic factors and puts them at the front*)
fun arith_simplify_product (c,[]) = no_rational (mk_rational c)
  | arith_simplify_product (c,s::ts) = 
      let val t = List.foldl mk_prod s ts
      in
        if Rat.eq (c, Rat.zero) then Term.Fn("0",[])
        else if Rat.eq (c, Rat.one) then t
        else if Rat.eq (c, Rat.neg Rat.one) then Term.Fn ("-",[t])
        else mk_prod (no_rational (mk_rational c), t)
      end;
      
(*Simplify 0+t = t, s+0 = s, s*0 = 0, s*1 = s, etc. [Couldn't we just use demodulators?]
  Also, constant folding for terms.*)
fun arith_simplify_term (Term.Fn ("+",[s,t])) =
     (case (arith_simplify_term s, arith_simplify_term t) of
          (Term.Fn("0",[]), t') => t'
        | (s', Term.Fn("0",[])) => s'
        | (s', t') => simp_Fn ("+",[s',t']))
  | arith_simplify_term (Term.Fn ("/",[s,t])) =
     (case (arith_simplify_term s, arith_simplify_term t) of
          (s', Term.Fn("1",[])) => s'
        | (s', t') => simp_Fn ("/",[s',t']))
  | arith_simplify_term (Term.Fn ("rational",[s,t])) = Term.Fn ("/",[s,t])
  | arith_simplify_term t = arith_simplify_product (factors t (Rat.one, []))
and factors (Term.Fn ("*",[s,t])) (c,ts) =
      factors (arith_simplify_term s) (factors (arith_simplify_term t) (c,ts))
  | factors (Term.Fn ("-",[s])) (c,ts) =
      factors (arith_simplify_term s) (Rat.neg c, ts)
  | factors t (c,ts) = 
     (case dest_rational t of
	       SOME r => (Rat.mult (r,c), ts) 
	     | NONE => (c, t::ts));

fun numeric_simp_apply_lit "=" [x,y] = truthOf (Rat.eq(x,y))
  | numeric_simp_apply_lit "<" [x,y] = truthOf (Rat.lt(x,y))
  | numeric_simp_apply_lit "<=" [x,y] = truthOf (Rat.le(x,y))

fun simp_Atom (fname, args) =
  numeric_simp_apply_lit fname (map (valOf o dest_rational) args) 
  handle Option => Atom (fname, args);

fun simplify_Atom (fname, args) = simp_Atom (fname, map arith_simplify_term args);


(*printTm (arith_simplify_term (Term.fromString "~1+u*(u*(6+0))"));
printTm (arith_simplify_term (Term.fromString "(6+u*0)"));
printTm (arith_simplify_term (Term.fromString "(6+u*~1)"));
printTm (arith_simplify_term (Term.fromString "(0+u*~1+v)"));
printTm (arith_simplify_term (Term.fromString "0 + v * 1 + u * (0 + u * 0)"));
printTm (arith_simplify_term (Term.fromString "1 + v * 0 + u * (0 + u * 1)"));
printTm (arith_simplify_term (Term.fromString "0 + u * (0 + u * 0) + v * 1"));
printTm (arith_simplify_term (Term.fromString "u * (0 + u * 0) + v * 1"));
printTm (arith_simplify_term (Term.fromString "u * 0 + v"));
printTm (arith_simplify_term (Term.fromString "1 + u * (0 + u * 1) + v * 0"));
*)

val alg_ops = ["*","+","-","rational"];

fun is_algebraic (Term.Var _) = true 
  | is_algebraic (Term.Fn (_,[])) = true 
  | is_algebraic (Term.Fn ("/",args)) = List.all is_numeric args
  | is_algebraic (Term.Fn ("^",[t,u])) = is_numeric u andalso is_algebraic t
  | is_algebraic (Term.Fn (f,args)) = mem f alg_ops andalso 
                                      List.all is_algebraic args
  | is_algebraic _ = false;

fun is_ground_algebraic (Term.Fn (_,[])) = true 
  | is_ground_algebraic (Term.Fn ("/",args)) = List.all is_numeric args
  | is_ground_algebraic (Term.Fn ("^",[t,u])) = is_numeric u andalso is_algebraic t
  | is_ground_algebraic (Term.Fn (f,args)) = mem f alg_ops andalso List.all is_ground_algebraic args
  | is_ground_algebraic _ = false;

fun simp_mk_neg (Term.Fn ("+",[s,t])) = simp_Fn ("+",[simp_mk_neg s, simp_mk_neg t])
  | simp_mk_neg (Term.Fn ("*",[s,t])) = simp_Fn ("*",[s, simp_mk_neg t])  (*coeff is in t*)
  | simp_mk_neg t = simp_Fn ("-",[t])   

fun simp_mk_quo (Term.Fn ("+",[s,t]), r) = simp_Fn ("+",[simp_mk_quo (s,r), simp_mk_quo (t,r)])
  | simp_mk_quo (Term.Fn ("*",[s,t]), r) = simp_Fn ("*",[s, simp_mk_quo (t,r)])  (*coeff is in t*)
  | simp_mk_quo (Term.Fn ("-",[t]), r) = simp_Fn ("-",[simp_mk_quo (t,r)])   
  | simp_mk_quo (t,r) = 
	(case dest_rational t of
	    SOME r' => mk_rational (Rat.mult (r', Rat.inv r))
	  | _ => mk_prod (t, mk_rational (Rat.inv r)));

(*Trying to isolate the biggest term, t. Divide both sides by any constant coefficient it carries.*)
fun divide_coeff (a, t, u) = 
 case t of
     Term.Fn("*", [t',c]) =>
	(case dest_rational c of
	    SOME r => if Rat.gt0 r
	              then simplify_Atom(a, [t', simp_mk_quo (simp_mk_neg u, r)])
	              else simplify_Atom(a, [simp_mk_quo (u, Rat.neg r), t'])
	  | _ => simplify_Atom(a, [t, simp_mk_neg u]))
   | _ => simplify_Atom(a, [t, simp_mk_neg u]);

fun mk_relation (a,t) =
  if is_algebraic t then
      let val pos = positive_poly t
	  and neg = negative_poly t
      in
	  if a="=" andalso is_numeric pos then simplify_Atom(a,[neg,pos])
	  else simplify_Atom(a,[pos,neg])
      end
  else
    case t of
       Term.Fn ("+",[t1,t2]) => divide_coeff (a, t2, t1)  (*t2 is "biggest" term in hnf*)
     | _ => simplify_Atom(a,[t, Term.Fn("0",[])]);     
     
fun metis_polyformula fm =
  case fm of
    Formula.False => Formula.False
  | Formula.True => Formula.True
  | Formula.Atom (a,[s,t]) => mk_relation (a, metis_polynate (Term.Fn("-",[s,t])))
  | Formula.Not p => simp_Not (metis_polyformula p) 
  | Formula.And (p,q) => Formula.And (metis_polyformula p, metis_polyformula q)
  | Formula.Or (p,q) => Formula.Or (metis_polyformula p, metis_polyformula q)
  | Formula.Imp (p,q) => Formula.Imp (metis_polyformula p, metis_polyformula q)
  | Formula.Iff (p,q) => Formula.Iff (metis_polyformula p, metis_polyformula q)
  | Formula.Forall (x,p) => Formula.Forall (x, metis_polyformula p)
  | Formula.Exists (x,p) => Formula.Exists (x, metis_polyformula p);

(*
open Poly;
open PolyML.Debug;
fun printFm t = print (Formula.toString t ^ "\n");
printFm (metis_polyformula (Formula.fromString "($X <= $_12 / $_13 * $Z)"));
printFm (metis_polyformula (Formula.fromString "0 / 0 <= 0"));
printFm (metis_polyformula (Formula.fromString "$u - 1 = $u^2"));
printFm (metis_polyformula (Formula.fromString "$X <= $Y / $U * $Z"));
printTm (metis_polynate (Term.fromString "$X - ($Y / $U * $Z)"));
val fm = (Formula.fromString "$X <= $Y / $U * $Z");
val Formula.Atom (a,[s,t])=fm;
metis_polynate (Term.Fn("-",[s,t]));
printFm (metis_polyformula (Formula.fromString "1/2 <= 1 + u"));
printFm (metis_polyformula (Formula.fromString "u - 1 = u^2"));
printFm (metis_polyformula (Formula.fromString "v - 1 <= u^2"));
printFm (metis_polyformula (Formula.fromString "v - 1 <= u^2"));
printFm (metis_polyformula (Formula.fromString "u^2 <= v - 1"));
printFm (metis_polyformula (Formula.fromString "v - 1 = u^2"));
printFm (metis_polyformula (Formula.fromString "u - 1 = v^2"));
printFm (metis_polyformula (Formula.fromString "u + u^2 - 1 = v^2"));
printFm (metis_polyformula (Formula.fromString "v + v^2 - 1 = u^2"));
printFm (metis_polyformula (Formula.fromString "x + x^2 - 1 = y^2"));
printFm (metis_polyformula (Formula.fromString "y + y^2 - 1 = x^2"));
printFm (metis_polyformula (Formula.fromString " ~(1) + u * (4 + u * (5 + u * 2)) = 0"));
printFm (metis_polyformula (Formula.fromString " u^2 = ~(1) + u * (4 + u * (5 + u * 2))"));
printFm (metis_polyformula (Formula.fromString "u + u^2 - ln(x) = v^2"));
printFm (metis_polyformula (Formula.fromString "- ln(x) < v^2 + exp(ln(v))"));
metis_polyformula (Formula.fromString "~4 <= 0");
metis_polyformula (Formula.fromString "-4 <= 0");
*)


end