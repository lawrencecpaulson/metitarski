(* ========================================================================= *)
(* POLYNOMIAL OPERATIONS *)
(* ========================================================================= *)

structure Poly :> Poly =
struct

open Useful Term;

(* ------------------------------------------------------------------------------- *)
(* Basic arithmetic operations on Metis canonical polynomials.                     *)
(* ------------------------------------------------------------------------------- *)

fun mk_numeric n = Fn (IntInf.toString n, []);

fun dest_numeric (Fn (fname,[])) = IntInf.fromString fname
  | dest_numeric _               = NONE;

(*metis_numeral1 IntInf.~ (Fn("~1",[]));
Option.valOf (dest_numeric (Fn("~1",[]))) < 0;*)

val is_numeric = Option.isSome o dest_numeric;

fun metis_numeral1 f t = mk_numeric(f (Option.valOf (dest_numeric t)));

fun metis_numeral2 f m n = mk_numeric(f (Option.valOf (dest_numeric m)) (Option.valOf (dest_numeric n)));

(**** Function "rational" expresses rational numbers to represent coefficients. Its two
  operands MUST BE INTEGER LITERALS.  The alternative would be to include rationals in our 
  actual data structures. Integers are represented as before, by constants.*)

fun mk_rational r = 
  case Rat.quotient_of_rat r of
      (m',1) => mk_numeric m'
    | (m',n') => Fn("rational",[mk_numeric m', mk_numeric n']);

fun dest_ratquo (s,t) =
      SOME (Rat.rat_of_quotient (Option.valOf (dest_numeric s), Option.valOf (dest_numeric t)))
      handle Option => NONE

fun is_rational (Fn ("rational",[s,t])) = true
  | is_rational (Fn ("/",args)) = List.all is_numeric args
  | is_rational (Fn (fname,[])) = Option.isSome (IntInf.fromString fname)
  | is_rational _ = false;

fun dest_rational (Fn("rational",[s,t])) = dest_ratquo (s,t)
  | dest_rational (Fn("/",[s,t])) = dest_ratquo (s,t)
  | dest_rational (Fn (fname,[])) = Option.map Rat.rat_of_intinf (IntInf.fromString fname)
  | dest_rational _ = NONE;

fun metis_rational1 f t =
  mk_rational (f (Option.valOf (dest_rational t)));

fun metis_rational2 f m n =
  mk_rational (f (Option.valOf (dest_rational m), Option.valOf (dest_rational n)));

fun mk_sum (s,t) = Fn("+",[s,t]);
fun mk_prod (s,t) = Fn("*",[s,t]);
fun mk_quo (s,t) = Fn("/",[s,t]);

(*Preserves the order of the factors*)
fun list_prod [] = Fn("1",[])
  | list_prod ts = 
      let val x::xs = rev ts
      in  List.foldl mk_prod x xs  end;

val kboCmp = KnuthBendixOrder.compare KnuthBendixOrder.default;

(*This ordering serves to identify non-algebraic terms, which will be regarded as variables
  for the canonical form construction. In particular, we wish the most complex term to be dominant.
  This will cause that term to be isolated, and therefore given priority in the proof process.
  Quotients are maximal in this ordering: we wish to isolate them first in the hope that
  the denominator will be either positive or negative but never cross zero. *)

fun priority_aux x y = 
  case kboCmp (x,y) of
      NONE => Term.compare (x,y)  (*Why first KBO? To isolate log and exp, with their big weights*)
    | SOME c => c;

fun priority x y = 
  case (x,y) of
      (Fn("/",_), Fn("/",_)) => priority_aux x y
    | (Fn("/",_), _) => GREATER
    | (_, Fn("/",_)) => LESS
    | _ => priority_aux x y;

fun horner_atom x = Fn ("+",[Fn("0",[]), Fn("*",[x, Fn("1",[])])]);

fun horner_add pol1 pol2 =
  case (pol1,pol2) of
      (Fn("+",[c, Fn("*",[x, p])]),
       Fn("+",[d, Fn("*",[y, q])])) =>
	    (case priority x y of
		GREATER => horner_cadd pol2 pol1
	      | LESS    => horner_cadd pol1 pol2
	      | EQUAL   => 
		  let val cd = horner_add c d 
		      val pq = horner_add p q 
		  in if pq = Fn("0",[]) then cd
		     else Fn("+",[cd, Fn("*",[x, pq])])
		  end)
      | (Fn("0",[]), _) => pol2
      | (_, Fn("0",[])) => pol1
      | (_, Fn("+",_)) => horner_cadd pol1 pol2
      | (Fn("+",_), pol2) => horner_cadd pol2 pol1
      | _ => metis_rational2 Rat.add pol1 pol2
and horner_cadd pol1 (Fn("+",[d, e])) =
      Fn("+",[horner_add pol1 d, e]);

fun horner_neg (Fn("+", [c, Fn("*",[d, p])])) =
      Fn("+", [horner_neg c, Fn("*",[d, horner_neg p])])
  | horner_neg t = (metis_rational1 Rat.neg t 
                        handle Option => mk_prod (t, Fn("~1",[]))); 

fun horner_sub p q = horner_add p (horner_neg q);

fun horner_mul pol1 pol2 =
  case (pol1,pol2) of
      (Fn("+",[c, Fn("*",[x, p])]),
       Fn("+",[d, Fn("*",[y, q])])) =>
           if c = Fn("0",[]) andalso p = Fn("1",[]) andalso x=y
           then Fn("+", [c, Fn("*",[x, pol2])])
           else
	      (case priority x y of
		  GREATER => horner_cmul pol2 pol1
		| _ => horner_cmul pol1 pol2)
    | (Fn("0",[]),_) => Fn("0",[])
    | (_,Fn("0",[])) => Fn("0",[])
    | (_,Fn("+",_)) => horner_cmul pol1 pol2
    | (Fn("+",_),_) => horner_cmul pol2 pol1
    | _ => metis_rational2 Rat.mult pol1 pol2
and horner_cmul pol1 (Fn("+",[d, Fn("*",[y, q])])) =
      horner_add (horner_mul pol1 d)
		 (Fn("+",[Fn("0", []),
			  Fn("*", [y, horner_mul pol1 q])]));

fun horner_pow p n = funpow n (horner_mul p) (Fn("1",[]));

(* ------------------------------------------------------------------------- *)
(* Convert Metis term into canonical polynomial representative.              *)
(* ------------------------------------------------------------------------- *)

fun metis_poly_term tm =
  case tm of
    Fn(ns,[]) => (*It is a number, or it is a variable like u, v*)
      (case IntInf.fromString ns of SOME n => tm | NONE => horner_atom tm)
  | Fn("rational",_) => tm
  | Fn("^",[p,Fn(ns,[])]) =>
      (case IntInf.fromString ns of
	  SOME n => horner_pow (metis_poly_term p) n
	| NONE => raise Error ("polynate: not a constant integer exponent : " ^ ns))
  | Fn("/",[s,Fn("-",[t])]) => metis_poly_term (Fn("/",[Fn("-",[s]),t]))
  | Fn("/",[s,t]) => 
     (case dest_numeric s of
          SOME 0 => s  (*zero!*)
        | _ => 
      case dest_numeric t of
          SOME 0 => horner_atom tm  (*leave division by zero as-is*)
        | SOME n => horner_mul (metis_poly_term s) (mk_rational (Rat.inv (Rat.rat_of_intinf n)))
        | NONE => horner_atom tm)
  | Fn("*",[s,t]) => horner_mul (metis_poly_term s) (metis_poly_term t)
  | Fn("+",[s,t]) => horner_add (metis_poly_term s) (metis_poly_term t)
  | Fn("-",[s,t]) => horner_sub (metis_poly_term s) (metis_poly_term t)
  | Fn("-",[t]) => horner_neg (metis_poly_term t)
  | _ => horner_atom tm; 

(*Extract the positive terms*)
fun positive_poly (Fn ("-", [Fn (ns, [])])) = Fn("0",[])
  | positive_poly (Fn("*",[s,t])) = Fn("*",[s, positive_poly t])
  | positive_poly (Fn("+",[s,t])) = Fn("+",[positive_poly s, positive_poly t])
  | positive_poly t = 
     (case dest_rational t of
          SOME r => if Rat.ge0 r then t else Fn("0",[]) 
        | NONE => t);

(*Extract the negative terms, while making them positive*)
fun negative_poly (Fn ("-", [Fn (ns, [])])) = Fn (ns, [])
  | negative_poly (Fn("*",[s,t])) = Fn("*",[s, negative_poly t])
  | negative_poly (Fn("+",[s,t])) = Fn("+",[negative_poly s, negative_poly t])
  | negative_poly t = 
     (case dest_rational t of
          SOME r => if Rat.ge0 r then Fn("0",[])  else metis_rational1 Rat.neg t
        | NONE => Fn("0",[]));

(* ------------------------------------------------------------------------- *)
(* Do likewise for Metis atom so the RHS is zero.                                  *)
(* ------------------------------------------------------------------------- *)

fun truthOf true =  Formula.True
  | truthOf false = Formula.False;

fun numeric_simp_apply "*" [x,y] = metis_rational2 Rat.mult x y
  | numeric_simp_apply "/" [x,y] = metis_rational2 Rat.mult x (metis_rational1 Rat.inv y)
  | numeric_simp_apply "rational" [x,y] = metis_rational2 Rat.mult x (metis_rational1 Rat.inv y)
  | numeric_simp_apply "+" [x,y] = metis_rational2 Rat.add x y
  | numeric_simp_apply "-" [x,y] = metis_rational2 Rat.add x (metis_rational1 Rat.neg y)
  | numeric_simp_apply "^" [x,y] = metis_rational2 Rat.exp x y
  | numeric_simp_apply "-" [x] = metis_rational1 Rat.neg x;

(*We remove "rational" again (because they are only used internally) *)
fun no_rational (Fn ("rational",[s,t])) = Fn ("/",[s,t])
  | no_rational t = t;

fun simp_Fn (fname, args) =
  no_rational (numeric_simp_apply fname args)
  handle Option      => Fn (fname, args);

fun simp_Not Formula.True = Formula.False
  | simp_Not Formula.False = Formula.True
  | simp_Not (Formula.Not p) = p
  | simp_Not p = Formula.Not p;

fun simp_mk_neg (Fn ("+",[s,t])) = simp_Fn ("+",[simp_mk_neg s, simp_mk_neg t])
  | simp_mk_neg (Fn ("*",[s,t])) = simp_Fn ("*",[s, simp_mk_neg t])  (*coeff is in t*)
  | simp_mk_neg t = simp_Fn ("-",[t])   

fun mk_prod_right (Fn ("*",[s,t])) u = mk_prod (s, mk_prod_right t u)  (*coeff is in t*)
  | mk_prod_right t u = mk_prod (t,u);   

(*Combines all numberic factors and puts them at the right*)
fun arith_simplify_product (c,[]) = no_rational (mk_rational c)
  | arith_simplify_product (c,ts) = 
      let val t = list_prod ts
      in
        if Rat.eq (c, Rat.zero) then Fn("0",[])
        else if Rat.eq (c, Rat.one) then t
        else if Rat.eq (c, Rat.neg Rat.one) then simp_mk_neg t
        else mk_prod_right t (no_rational (mk_rational c))
      end;

fun is_elementary f = mem f ["ln","exp","sin","cos","atan","sqrt"];
      
(*Simplify 0+t = t, s+0 = s, s*0 = 0, s*1 = s, etc. [Couldn't we just use demodulators?]
  Also, constant folding for terms.*)
fun arith_simplify_term (Fn ("+",[s,t])) =
     (case (arith_simplify_term s, arith_simplify_term t) of
          (Fn("0",[]), t') => t'
        | (s', Fn("0",[])) => s'
        | (s', t') => simp_Fn ("+",[s',t']))
  | arith_simplify_term (Fn ("-",[s,t])) =
     (case (arith_simplify_term s, arith_simplify_term t) of
          (Fn("0",[]), t') => Fn ("-",[t'])
        | (s', Fn("0",[])) => s'
        | (s', t') => simp_Fn ("-",[s',t']))
  | arith_simplify_term (Fn ("/",[s,t])) =
     (case (arith_simplify_term s, arith_simplify_term t) of
          (s', Fn("1",[])) => s'
        | (s', t') => simp_Fn ("/",[s',t']))
  | arith_simplify_term (Fn ("rational",[s,t])) = Fn ("/",[s,t])
  | arith_simplify_term (Fn ("^",[s,t])) =
     (case (arith_simplify_term s, arith_simplify_term t) of
          (s', Fn("1",[])) => s'
        | (s', t') => simp_Fn ("^",[s',t']))
  | arith_simplify_term (t as Fn(f,[u])) =  (*simplify function arguments*)
      if is_elementary f
      then Fn(f, [arith_simplify_term (metis_poly_term u)])
      else arith_simplify_product (factors t (Rat.one, []))
  | arith_simplify_term t = arith_simplify_product (factors t (Rat.one, []))
and factors (Fn ("*",[s,t])) (c,ts) =
      factors (arith_simplify_term s) (factors (arith_simplify_term t) (c,ts))
  | factors (Fn ("-",[s])) (c,ts) =
      factors (arith_simplify_term s) (Rat.neg c, ts)
  | factors t (c,ts) = 
     (case dest_rational t of
	       SOME r => (Rat.mult (r,c), ts) 
	     | NONE => (c, t::ts));

(*We leave rational denominators alone: otherwise enormous numbers can be generated.*)

fun nontriv (nu,de,divs) =
  if de <> Fn("1",[]) andalso is_rational de then (Fn ("/",[nu,de]), Fn("1",[]), divs) 
  else (nu,de,divs);

fun nontriv_inv (nu,de,divs) =
  if nu = Fn("1",[]) then (nu,de,divs)
  else
  case dest_rational nu of
       SOME r => (Fn("1",[]), Fn ("/",[de,nu]), divs) 
     | NONE => (nu,de,divs);

(*Try to force any term into a rational form, i.e. with / above. Result is a 
  numerator, a denominator and a list of terms that must not be zero.
  The latter are not all denominator terms but just those involved in cross-multiplication.
  We avoid calling simp_Fn everywhere because it causes a few proofs to fail. Possibly very large
  integers are involved.*)
fun rational_fn (Fn ("+",[Fn("0",[]), t])) = rational_fn t 
      (*Catch degenerate cases to avoid getting spurious denominator terms*)
  | rational_fn (Fn ("+",[t, Fn("0",[])])) = rational_fn t
  | rational_fn (Fn ("-",[Fn("0",[]), t])) = rational_fn (Fn ("-",[t]))
  | rational_fn (Fn ("-",[t, Fn("0",[])])) = rational_fn t
  | rational_fn (Fn ("/",[t1,t2])) =
      let val (nu1,de1,divs1) = nontriv (rational_fn t1)
          and (nu2,de2,divs2) = nontriv_inv (rational_fn t2)
      in  (Fn ("*",[nu1,de2]), simp_Fn ("*",[de1,nu2]), TermSet.union divs1 divs2)  end
  | rational_fn (Fn (a,[t1,t2])) =
      let val (nu1,de1,divs1) = nontriv (rational_fn t1)
          and (nu2,de2,divs2) = nontriv (rational_fn t2)
      in  case a of
      	     "+" => (Fn ("+", [Fn ("*",[nu1,de2]), Fn ("*",[nu2,de1])]),
      	             simp_Fn ("*",[de1,de2]),
      	             TermSet.addList (TermSet.union divs1 divs2) [de1,de2])
      	   | "-" => (Fn ("-", [Fn ("*",[nu1,de2]), Fn ("*",[nu2,de1])]),
      	             simp_Fn ("*",[de1,de2]),
      	             TermSet.addList (TermSet.union divs1 divs2) [de1,de2])
      	   | "*" => (Fn ("*",[nu1,nu2]), simp_Fn ("*",[de1,de2]), TermSet.union divs1 divs2)
      	   | _ => (Fn (a,[t1,t2]), Fn("1",[]), TermSet.empty)
      end
  | rational_fn (Fn ("-",[t])) = 
      let val (nu,de,divs) = rational_fn t
      in  (Fn ("-",[nu]), de, divs)  end
  | rational_fn t = (t, Fn("1",[]), TermSet.empty);

fun map_accum f [] = ([], [])
  | map_accum f (t::ts) =
      let val (ys,zs1) = map_accum f ts
          val (y,zs2) = f t
      in  (y::ys, zs1@zs2)
      end;

fun simp_mk_quo (Fn ("+",[s,t]), r) = simp_Fn ("+",[simp_mk_quo (s,r), simp_mk_quo (t,r)])
  | simp_mk_quo (Fn ("*",[s,t]), r) = simp_Fn ("*",[s, simp_mk_quo (t,r)])  (*coeff is in t*)
  | simp_mk_quo (Fn ("-",[t]), r) = simp_Fn ("-",[simp_mk_quo (t,r)])   
  | simp_mk_quo (t,r) = 
	(case dest_rational t of
	    SOME r' => mk_rational (Rat.mult (r', Rat.inv r))
	  | NONE => mk_prod (t, mk_rational (Rat.inv r)));

fun addfacts ts (Fn ("*",[s,t])) = addfacts (addfacts ts t) s
  | addfacts ts (Fn("1",[])) = ts
  | addfacts ts t = t::ts;

fun delfirst (x,[]) =  raise Error "delfirst"
  | delfirst (x,y::ys) = if x=y then ys else y :: delfirst (x,ys);
  
fun delfact ts cans = list_prod (TermSet.foldl delfirst ts cans);

fun cancel_common (nu,de,divs) =
  let val nus = addfacts [] nu
      and des = addfacts [] de
      val cans = TermSet.intersect (TermSet.fromList nus) (TermSet.fromList des)
  in  if TermSet.null cans then (nu,de,divs) 
      else 
        let val nu' = delfact nus cans
            val de' = delfact des cans
            val _ = if nu=nu' andalso de=de' then ()
                else (TermSet.app (fn t => print ("Common " ^ Term.toString t ^ "\n")) cans;
                print ("OLD: " ^ Term.toString nu ^ "  /  " ^ Term.toString de ^ 
                            "\nNEW: " ^ Term.toString nu' ^ "  /  " ^ Term.toString de' ^ "\n"))
        in (nu', de', TermSet.union cans divs) 
        end
  end;

fun simp_rational t =
      let val (nu,de,divs) = cancel_common (rational_fn t)
          val u = (case dest_rational de of
		      SOME r => simp_mk_quo (nu,r)
		    | NONE => Fn ("/",[nu,de]))
      in  (arith_simplify_term u, TermSet.toList divs)  end;

fun numeric_simp_apply_lit "=" [x,y] = truthOf (Rat.eq(x,y))
  | numeric_simp_apply_lit "<" [x,y] = truthOf (Rat.lt(x,y))
  | numeric_simp_apply_lit "<=" [x,y] = truthOf (Rat.le(x,y))
  | numeric_simp_apply_lit _ _ = raise Option;

(*Simplify an atomic expression, which can only be = or <=.  Negate both sides to simplify.*)
fun simp_Atom (fname, [Fn("-",[s]), Fn("-",[t])]) = simp_Atom (fname, [t,s])
  | simp_Atom (fname, args) =
      numeric_simp_apply_lit fname (map (valOf o dest_rational) args) 
      handle Option => Formula.Atom (fname, args);

fun make_eqzero_literal t = simp_Atom ("=", [t, Fn("0",[])]);

(*Flatten an arithmetic expression to a single rational function*)
fun simplify_Atom (fname, args) = 
      let val (rats,divs) = map_accum simp_rational args
          val divs = List.filter (fn l => l <> Formula.False)
                                 (map (make_eqzero_literal o arith_simplify_term) divs)
      in  (simp_Atom (fname, rats), divs)  end;

val algebraic_ops = ["*","+","-","rational"];

(*The idea is to replace sufficiently small non-algebraic terms by new variables.
  Currently UNUSED as introducing new variables harms performance.*)
val limit = 2;

fun add_size (Term.Var _, k) = k + limit
  | add_size (Fn (f,args), k) = List.foldl add_size (k+1) args;

fun small t = add_size (t,0) <= limit;

fun is_quasi_algebraic (Term.Var _) = false 
  | is_quasi_algebraic t = is_quasi_algebraic1 t orelse small t
and is_quasi_algebraic1 (Fn (_,[])) = true 
  | is_quasi_algebraic1 (Fn ("/",args)) = List.all is_numeric args
  | is_quasi_algebraic1 (Fn ("^",[t,u])) = is_numeric u andalso is_quasi_algebraic t
  | is_quasi_algebraic1 (Fn (f,args)) = mem f algebraic_ops andalso List.all is_quasi_algebraic args;

fun is_algebraic (Term.Var _) = true 
  | is_algebraic (Fn (_,[])) = true 
  | is_algebraic (Fn ("/",args)) = List.all is_numeric args
  | is_algebraic (Fn ("^",[t,u])) = is_numeric u andalso is_algebraic t
  | is_algebraic (Fn (f,args)) = mem f algebraic_ops andalso 
                                      List.all is_algebraic args;

fun is_ground (Fn (f,args)) = List.all is_ground args
  | is_ground (Term.Var _) = false;

fun is_ground_algebraic (Fn (_,[])) = true 
  | is_ground_algebraic (Fn ("/",args)) = List.all is_numeric args
  | is_ground_algebraic (Fn ("^",[t,u])) = is_numeric u andalso is_ground_algebraic t
  | is_ground_algebraic (Fn (f,args)) = mem f algebraic_ops andalso List.all is_ground_algebraic args
  | is_ground_algebraic (Term.Var _) = false;

fun is_ground_algebraic_literal (pol, (a,ts)) = 
      mem a ["=","<=","<"] andalso List.all is_ground_algebraic ts; 

(*Trying to isolate the biggest term, t. Divide both sides by any constant coefficient it carries.*)
fun divide_coeff (a, t, u) = 
 case t of
     Fn("*", [t',c]) =>
	(case dest_rational c of
	    SOME r => if Rat.gt0 r
	              then simplify_Atom(a, [t', simp_mk_quo (simp_mk_neg u, r)])
	              else simplify_Atom(a, [simp_mk_quo (u, Rat.neg r), t'])
	  | NONE => simplify_Atom(a, [t, simp_mk_neg u]))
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
       Fn ("+",[t1,t2]) => divide_coeff (a, t2, t1)  (*t2 is "biggest" term in hnf*)
     | _ => simplify_Atom(a,[t, Fn("0",[])]);     

fun affix_sign true (fm,divs) = (fm, divs)
  | affix_sign false (fm,divs) = (simp_Not fm, divs);
     
fun metis_poly_lit_aux (pol, (a,[s,t])) = 
      affix_sign pol (mk_relation (a, metis_poly_term (Fn("-",[s,t]))))
  | metis_poly_lit_aux (pol, ("lgen",[Fn("0",[]),s,t])) = 
      metis_poly_lit_aux (pol, ("<=",[s,t]))
  | metis_poly_lit_aux (pol, ("lgen",[Fn("1",[]),s,t])) = 
      metis_poly_lit_aux (not pol, ("<=",[t,s]))
  | metis_poly_lit_aux (pol, (a,ts)) = 
      affix_sign pol (simplify_Atom (a, map metis_poly_term ts))  (*SOME OTHER PREDICATE?*);

(*We simplify only ground literals. This policy seems natural and on the whole 
  it appears to benefit the success rate and solution times.*)
fun metis_poly_lit (pol, (a,ts)) = 
  if List.all is_ground ts then metis_poly_lit_aux (pol, (a,ts)) 
  else affix_sign pol (Formula.Atom (a,ts), []);

val metis_poly_formula = metis_poly_lit o Literal.fromFormula;

end;

(*
PolyML.Compiler.debug := true;  
open Poly;
open PolyML.Debug;
fun printTm t = print (Term.toString t ^ "\n");
printTm (metis_poly_term (Term.fromString "-1"));
printTm (metis_poly_term (Term.fromString "(-1+u)^2"));
printTm (metis_poly_term (Term.fromString "(u + v)^6"));
printTm (metis_poly_term (Term.fromString "-6 * ((u + (v^2))^2)"));
printTm (metis_poly_term (Term.fromString "-6 * ((u + (v^2))^2)"));
printTm (metis_poly_term (Term.fromString "6 * ((x^2 + (y^2))^2)"));
printTm (metis_poly_term (Term.fromString "6 * ((w^2 + (x^2) + (y^2) + (z^2))^2)"));
printTm (metis_poly_term (Term.fromString "(u + v)^3 + ln(u)"));
printTm (metis_poly_term (Term.fromString "exp(u) + u + v + v + ln(u)"));
printTm (metis_poly_term (Term.fromString "(u + ln(u))^6"));

printTm (metis_poly_term (Term.fromString "(1+x)^2"));
printTm (metis_poly_term (Term.fromString "6 * ((x + (y^2))^2)"));
printTm (metis_poly_term (Term.fromString "6 * ((x^2 + (y^2))^2)"));
printTm (metis_poly_term (Term.fromString "6 * ((w^2 + (x^2) + (y^2) + (z^2))^2)"));

printTm (arith_simplify_term (Term.fromString "~1+u*(u*(6+0))"));
printTm (arith_simplify_term (Term.fromString "(6+u*0)"));
printTm (arith_simplify_term (Term.fromString "(6+u*~1)"));
printTm (arith_simplify_term (Term.fromString "(0+u*~1+v)"));
printTm (arith_simplify_term (Term.fromString "0 + v * 1 + u * (0 + u * 0)"));
printTm (arith_simplify_term (Term.fromString "1 + v * 0 + u * (0 + u * 1)"));
printTm (arith_simplify_term (Term.fromString "0 + u * (0 + u * 0) + v * 1"));
printTm (arith_simplify_term (Term.fromString "u * (0 + u * 0) + v * 1"));
printTm (arith_simplify_term (Term.fromString "u * 0 + v"));
printTm (arith_simplify_term (Term.fromString "1 + u * (0 + u * 1) + v * 0"));

printTm (flat_sum (metis_poly_term (Term.fromString "u + ln(u) + v")));
printTm (flat_sum (metis_poly_term (Term.fromString "exp(u) + ln(u) + v")));
printTm (flat_sum (metis_poly_term (Term.fromString "exp(u)*2 - (ln(u) + v)")));

fun printFm t = print (Formula.toString t ^ "\n");
fun printFm2 (t,xs) = (printFm t, xs);
printFm2 (metis_polyformula (Formula.fromString "~(abs u / (1 + abs u) <= abs (ln (1 + u)))"));

printFm (metis_polyformula (Formula.fromString "($X <= $_12 / $_13 * $Z)"));
printFm (metis_polyformula (Formula.fromString "0 / 0 <= 0"));
printFm (metis_polyformula (Formula.fromString "$u - 1 = $u^2"));
printFm (metis_polyformula (Formula.fromString "$X <= $Y / $U * $Z"));
printTm (metis_poly_term (Term.fromString "$X - ($Y / $U * $Z)"));
val fm = (Formula.fromString "$X <= $Y / $U * $Z");
val Formula.Atom (a,[s,t])=fm;
metis_poly_term (Fn("-",[s,t]));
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
