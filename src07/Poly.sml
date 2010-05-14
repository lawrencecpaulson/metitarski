(* ========================================================================= *)
(* POLYNOMIAL OPERATIONS *)
(* ========================================================================= *)

structure Poly :> Poly =
struct

(*Set to false for problems containing existential variables to be solved.
  Then non-ground formulas are open to simplification, even using QEPCAD.
  This greatly harms performance on purely universal problems.*)
val ground_only = ref true;

open Useful Term;

(* ------------------------------------------------------------------------- *)
(* Chatting.                                                                 *)
(* ------------------------------------------------------------------------- *)

fun chatting l = tracing {module = "Poly", level = l};

(* ------------------------------------------------------------------------------- *)
(* Basic arithmetic operations on Metis canonical polynomials.                     *)
(* ------------------------------------------------------------------------------- *)

fun mk_numeric n = Fn (IntInf.toString n, []);

fun dest_numeric (Fn (fname,[])) = IntInf.fromString fname
  | dest_numeric _               = NONE;

val is_numeric = Option.isSome o dest_numeric;

fun is_non_negative (Fn (fname,[])) = 
      (case IntInf.fromString fname of SOME n => (n >= 0) | NONE => false)
  | is_non_negative _ = false;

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

val zero = Fn("0",[])
val one = Fn("1",[]);

(*Preserves the order of the factors*)
fun list_prod [] = one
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

(*In the Horner normal form transformation, we take quotients as greater than special functions.
  Therefore, a quotient is more likely to be the outermost "variable" to be isolated.
  The reverse orientation was intended, and the existing one introduced accidentally,
  but empirical results indicate that this approach improves performance generally.*)
fun priority x y = 
  case (x,y) of
      (Fn("/",_), Fn("/",_)) => priority_aux x y
    | (Fn("/",_), Fn(_,[_])) => GREATER
    | (Fn(_,[_]), Fn("/",_)) => LESS
    | _ => priority_aux x y;

fun horner_atom x = Fn ("+",[Fn("0",[]), Fn("*",[x, one])]);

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
		  in if Term.equal zero pq then cd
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
           if Term.equal zero c andalso Term.equal one p andalso Term.equal x y
           then Fn("+", [c, Fn("*",[x, pol2])])
           else
	      (case priority x y of
		  GREATER => horner_cmul pol2 pol1
		| _ => horner_cmul pol1 pol2)
    | (Fn("0",[]),_) => zero
    | (_,Fn("0",[])) => zero
    | (_,Fn("+",_)) => horner_cmul pol1 pol2
    | (Fn("+",_),_) => horner_cmul pol2 pol1
    | _ => metis_rational2 Rat.mult pol1 pol2
and horner_cmul pol1 (Fn("+",[d, Fn("*",[y, q])])) =
      horner_add (horner_mul pol1 d)
		 (Fn("+",[Fn("0", []),
			  Fn("*", [y, horner_mul pol1 q])]))
  | horner_cmul pol1 pol2 = die ("horner_cmul: pol1 = " ^ Term.toString pol1 ^ "  pol2 = " ^ Term.toString pol2);

fun horner_pow p n = 
  if n > 0 then funpow n (horner_mul p) one
  else if n = 0 then one
  else horner_atom (Fn("/",[one, horner_pow p (~n)]));

(* ------------------------------------------------------------------------- *)
(* Numeric evaluation, also known as constant folding.                       *)
(* ------------------------------------------------------------------------- *)

fun numeric_eval_apply "*" [x,y] = metis_rational2 Rat.mult x y
  | numeric_eval_apply "/" [x,y] = metis_rational2 Rat.mult x (metis_rational1 Rat.inv y)
  | numeric_eval_apply "rational" [x,y] = metis_rational2 Rat.mult x (metis_rational1 Rat.inv y)
  | numeric_eval_apply "+" [x,y] = metis_rational2 Rat.add x y
  | numeric_eval_apply "-" [x,y] = metis_rational2 Rat.add x (metis_rational1 Rat.neg y)
  | numeric_eval_apply "^" [x,y] = metis_rational2 Rat.exp x y
  | numeric_eval_apply "-" [x] = metis_rational1 Rat.neg x
  | numeric_eval_apply _ _ = raise Option;

fun eval_Fn (fname, args) =
  numeric_eval_apply fname args
  handle Option      => Fn (fname, args);

fun eval_term (Fn (f,ts)) = eval_Fn (f, map eval_term ts)
  | eval_term t = t;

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
  | Fn("/",[s,t]) => horner_div (eval_term s) (eval_term t)
  | Fn("*",[s,t]) => horner_mul (metis_poly_term s) (metis_poly_term t)
  | Fn("+",[s,t]) => horner_add (metis_poly_term s) (metis_poly_term t)
  | Fn("-",[s,t]) => horner_sub (metis_poly_term s) (metis_poly_term t)
  | Fn("-",[t]) => horner_neg (metis_poly_term t)
  | _ => horner_atom tm
and horner_div s (Fn("-",[t])) = horner_div (Fn("-",[s])) t
  | horner_div s t = 
     (case dest_numeric s of
          SOME 0 => s  (*zero!*)
        | _ => 
      case dest_numeric t of
          SOME 0 => t  (*division by zero yields zero!*)
        | SOME n => horner_mul (metis_poly_term s) (mk_rational (Rat.inv (Rat.rat_of_intinf n))) 
                    (*the product s*(1/n)   *)
        | NONE => (metis_rational2 Rat.mult s (metis_rational1 Rat.inv t)
                   handle Option => horner_atom (Fn("/",[s,t]))));

(* ------------------------------------------------------------------------- *)
(* Do likewise for Metis atom so the RHS is zero.                            *)
(* ------------------------------------------------------------------------- *)

fun simp_Not Formula.True = Formula.False
  | simp_Not Formula.False = Formula.True
  | simp_Not (Formula.Not p) = p
  | simp_Not p = Formula.Not p;

fun simp_mk_neg (Fn ("+",[s,t])) = eval_Fn ("+",[simp_mk_neg s, simp_mk_neg t])
  | simp_mk_neg (Fn ("*",[s,t])) = eval_Fn ("*",[s, simp_mk_neg t])  (*coeff is in t*)
  | simp_mk_neg t = eval_Fn ("-",[t])   

fun simp_mk_prod (t, Fn("1",[])) = t
  | simp_mk_prod (t, u)          = mk_prod (t, u);

(*Products are nested to the right, with any rational coefficient innermost.
  In that way, the dominant factor will be the popular operand.*)
fun arith_simplify_product_rat (r, t) =
  if Rat.eq (r, Rat.one) then t
  else 
  case dest_rational t of
      SOME r' => mk_rational (Rat.mult (r,r')) 
    | NONE =>
       (case t of
           Fn ("*",[t1,t2]) => simp_mk_prod (t1, arith_simplify_product_rat (r, t2))
         | _ => simp_mk_prod (t, mk_rational r));   

(**)
fun arith_simplify_product (t,u) = 
  case dest_rational t of
     SOME r => arith_simplify_product_rat (r, u)
   | NONE   => 
      (case t of
           Fn ("*",[t1,t2]) => simp_mk_prod (t1, arith_simplify_product (t2, u))
         | _ => simp_mk_prod (t, u))             

fun is_special_function f = not (mem f ["+","-","*","/","rational","abs"]);

(*Simplify 0+t = t, s+0 = s, s*0 = 0, s*1 = s, etc. [Couldn't we just use demodulators?]
  Also, constant folding for terms.*)
fun arith_simplify_term (Var x) = Var x
  | arith_simplify_term (Fn ("+",[s,t])) =
     (case (arith_simplify_term s, arith_simplify_term t) of
          (Fn("0",[]), t') => t'
        | (s', Fn("0",[])) => s'
        | (s', t') => eval_Fn ("+",[s',t']))
  | arith_simplify_term (Fn ("-",[s,t])) =
     (case (arith_simplify_term s, arith_simplify_term t) of
          (Fn("0",[]), t') => eval_Fn ("-",[t'])
        | (s', Fn("0",[])) => s'
        | (s', t') => eval_Fn ("-",[s',t']))
  | arith_simplify_term (Fn ("-",[t])) =
     (case arith_simplify_term t of
          (Fn ("-",[t'])) => t'
        | t' => eval_Fn ("-",[t']))
  | arith_simplify_term (Fn ("*",[s,t])) =
     (case (arith_simplify_term s, arith_simplify_term t) of
          (Fn("0",[]), _) => Fn("0",[])
        | (_, Fn("0",[])) => Fn("0",[])
        | (s', t') => arith_simplify_product (s',t'))
  | arith_simplify_term (Fn ("/",[s,t])) =
     (case (arith_simplify_term s, arith_simplify_term t) of
          (s', Fn("1",[])) => s'
        | (s', t') => eval_Fn ("/",[s',t']))
  | arith_simplify_term (t as Fn ("rational",_)) = t  (*rationals are already simplified*)
  | arith_simplify_term (Fn ("^",[s,t])) =
     (case (arith_simplify_term s, arith_simplify_term t) of
          (s', Fn("1",[])) => s'
        | (s', t') => eval_Fn ("^",[s',t']))
  | arith_simplify_term (Fn(f,args)) =  (*simplify function arguments*)
      Fn(f, map (arith_simplify_term o metis_poly_term) args);

(*Reverse the Horner transformation, producing a sum of products [UNUSED]*)
fun monomials (Fn ("+",[s,t])) ms = monomials s (monomials t ms)
  | monomials (Fn ("*",[s,t])) ms =
      let val ns = monomials t []              (*the second factor is likely to be a sum*)
          fun times x = Fn ("*",[s,x])
      in map times ns @ ms end
  | monomials (Fn("0",[])) ms = ms
  | monomials t ms = t::ms;

fun flat_sum t = 
  case monomials t [] of
      [] => mk_numeric 0
    | m::ms => List.foldl mk_sum m ms;

(*We leave rational denominators alone: otherwise enormous numbers can be generated.*)

fun nontriv (nu,de,divs) =
  if not (Term.equal one de) andalso is_rational de then (Fn ("/",[nu,de]), one, divs) 
  else (nu,de,divs);

fun nontriv_inv (nu,de,divs) =
  if Term.equal one nu then (nu,de,divs)
  else
  case dest_rational nu of
       SOME r => (one, Fn ("/",[de,nu]), divs) 
     | NONE => (nu,de,divs);

(*Try to force any term into a rational form, i.e. with / above. Result is a 
  numerator, a denominator and a list of terms that must not be zero.
  The latter are not all denominator terms but just those involved in cross-multiplication.
  We avoid calling eval_Fn everywhere because it causes a few proofs to fail. Possibly very large
  integers are involved.*)
fun rational_fn (Fn ("+",[Fn("0",[]), t])) = rational_fn t 
      (*Catch degenerate cases to avoid getting spurious denominator terms*)
  | rational_fn (Fn ("+",[t, Fn("0",[])])) = rational_fn t
  | rational_fn (Fn ("-",[Fn("0",[]), t])) = rational_fn (Fn ("-",[t]))
  | rational_fn (Fn ("-",[t, Fn("0",[])])) = rational_fn t
  | rational_fn (Fn ("/",[t1,t2])) =
      let val (nu1,de1,divs1) = nontriv (rational_fn t1)
          and (nu2,de2,divs2) = nontriv_inv (rational_fn t2)
      in  (Fn ("*",[nu1,de2]), eval_Fn ("*",[de1,nu2]), divs1 @ divs2)  end
  | rational_fn (Fn (a,[t1,t2])) =
      let val (nu1,de1,divs1) = nontriv (rational_fn t1)
          and (nu2,de2,divs2) = nontriv (rational_fn t2)
      in  case a of
      	     "+" => (Fn ("+", [Fn ("*",[nu1,de2]), Fn ("*",[nu2,de1])]),
      	             eval_Fn ("*",[de1,de2]), [de1,de2] @ (divs1 @ divs2))
      	   | "-" => (Fn ("-", [Fn ("*",[nu1,de2]), Fn ("*",[nu2,de1])]),
      	             eval_Fn ("*",[de1,de2]), [de1,de2] @ (divs1 @ divs2))
      	   | "*" => (Fn ("*",[nu1,nu2]), eval_Fn ("*",[de1,de2]), divs1 @ divs2)
      	   | _ => (Fn (a,[t1,t2]), one, [])
      end
  | rational_fn (Fn ("-",[t])) = 
      let val (nu,de,divs) = rational_fn t
      in  (Fn ("-",[nu]), de, divs)  end
  | rational_fn t = (t, one, []);

fun map_accum f [] = ([], [])
  | map_accum f (t::ts) =
      let val (ys,zs1) = map_accum f ts
          val (y,zs2) = f t
      in  (y::ys, zs1 @ zs2)  end;

fun simp_mk_quo (Fn ("+",[s,t]), r) = eval_Fn ("+",[simp_mk_quo (s,r), simp_mk_quo (t,r)])
  | simp_mk_quo (Fn ("*",[s,t]), r) = eval_Fn ("*",[s, simp_mk_quo (t,r)])  (*coeff is in t*)
  | simp_mk_quo (Fn ("-",[t]), r) = eval_Fn ("-",[simp_mk_quo (t,r)])   
  | simp_mk_quo (t,r) = 
	(case dest_rational t of
	    SOME r' => mk_rational (Rat.mult (r', Rat.inv r))
	  | NONE => mk_prod (t, mk_rational (Rat.inv r)));

fun addfacts ts (Fn ("*",[s,t])) = addfacts (addfacts ts t) s
  | addfacts ts (Fn ("1",[])) = ts
  | addfacts ts t = t::ts;

fun delFirstTerm (x,[]) =  raise Error "delFirstTerm"
  | delFirstTerm (x,y::ys) = if Term.equal x y then ys else y :: delFirstTerm (x,ys);
  
fun delfact ts cans = list_prod (TermSet.foldl delFirstTerm ts cans);

(*Given a rational function, cancel common factors. They are added to the third argument,
  which accumulates terms that we are assuming to be nonzero.*)
fun cancel_common (nu,de,divs) =
  let val nus = addfacts [] nu
      and des = addfacts [] de
      val cans = TermSet.intersect (TermSet.fromList nus) (TermSet.fromList des)
  in  if TermSet.null cans then (nu,de,divs) 
      else (delfact nus cans, delfact des cans, TermSet.toList cans @ divs) 
  end;

(*Simplify a rational function when the denominator is a rational number.*)
fun simp_rational t =
  let val (nu,de,divs) = cancel_common (rational_fn t)
      val u = (case dest_rational de of
		  SOME r => simp_mk_quo (nu,r)
		| NONE => Fn ("/",[nu,de]))
  in  (arith_simplify_term u, divs)  end;

fun truthOf true =  Formula.True
  | truthOf false = Formula.False;

fun numeric_eval_apply_lit "=" [x,y] = truthOf (Rat.eq(x,y))
  | numeric_eval_apply_lit "<" [x,y] = truthOf (Rat.lt(x,y))
  | numeric_eval_apply_lit "<=" [x,y] = truthOf (Rat.le(x,y))
  | numeric_eval_apply_lit _ _ = raise Option;

(*Simplify an atomic expression, which can only be = or <=.  Negate both sides to simplify.*)
fun simp_Atom (fname, [Fn("-",[s]), Fn("-",[t])]) = simp_Atom (fname, [t,s])
  | simp_Atom (fname, args) =
      numeric_eval_apply_lit fname (map (valOf o dest_rational) args) 
      handle Option => Formula.Atom (fname, args);

fun make_eqzero_literal t = simp_Atom ("=", [t, Fn("0",[])]);

(*Invoke a predicate, flattening each arithmetic expression to a single rational function*)
fun simplify_Atom (fname, args) = 
  let val _ = chatting 3 andalso 
              chat ("\nEnter simplify_Atom: " ^ Atom.toString (fname, args) ^ "\n")
      val (rats,divs) = map_accum simp_rational args
  in  (simp_Atom (fname, rats), 
       map (make_eqzero_literal o arith_simplify_term) divs)  
  end;

val algebraic_ops = ["*","+","-","rational"];

(*if gnd = true, term must be ground as well as algebraic*)
fun is_algebraic gnd = 
  let fun isa (Term.Var _) = not gnd 
	| isa (Fn (_,[])) = true 
	| isa (Fn ("rational",args)) = true
	| isa (Fn ("/",args)) = List.all is_numeric args
	| isa (Fn ("^",[t,u])) = is_numeric u andalso is_non_negative t
	| isa (Fn (f,args)) = mem f algebraic_ops andalso List.all isa args
  in isa end;
  
fun is_ground (Fn (f,args)) = List.all is_ground args
  | is_ground (Term.Var _) = false;

fun is_algebraic_literal gnd (pol, (a,ts)) = 
      mem a ["=","<=","<"] andalso List.all (is_algebraic gnd) ts; 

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

fun mk_relation (a, Fn ("+",[t1,t2])) = (*t2 is "biggest" term in Horner nf*)
      divide_coeff (a, t2, t1)     
  | mk_relation (a,t) = simplify_Atom(a, [t, Fn("0",[])]);     

fun affix_sign true  fm = fm
  | affix_sign false fm = simp_Not fm;
     
fun simp_eq_zero (Fn("arctan",[s]), lits) = 
      (simp_Atom("=",[s, Fn("0",[])]), lits)
  | simp_eq_zero (Fn("exp",[s]), lits) = (Formula.False, lits)
  | simp_eq_zero (Fn("ln",[s]), lits) = 
      (simp_Atom("=",[s, Fn("1",[])]), 
       (simp_Atom("<=",[s, Fn("0",[])])) :: lits)
  | simp_eq_zero (Fn("sqrt",[s]), lits) = 
      (simp_Atom("<=",[s, Fn("0",[])]), lits)
  | simp_eq_zero (s, lits) =
      (simp_Atom("=",[s, Fn("0",[])]), lits);

fun simp_le_zero (Fn("arctan",[s]), lits) = 
      (simp_Atom("<=",[s, Fn("0",[])]), lits)
  | simp_le_zero (Fn("exp",[s]), lits) = (Formula.False, lits)
  | simp_le_zero (Fn("ln",[s]), lits) = 
      (simp_Atom("<=",[s, Fn("1",[])]), 
       (simp_Atom("<=",[s, Fn("0",[])])) :: lits)
  | simp_le_zero (Fn("cosh",[s]), lits) = (Formula.False, lits)
  | simp_le_zero (Fn("sinh",[s]), lits) = 
      (simp_Atom("<=",[s, Fn("0",[])]), lits)
  | simp_le_zero (Fn("tanh",[s]), lits) = 
      (simp_Atom("<=",[s, Fn("0",[])]), lits)
  | simp_le_zero (Fn("sqrt",[s]), lits) = 
      (simp_Atom("<=",[s, Fn("0",[])]), lits)
  | simp_le_zero (s, lits) =
      (simp_Atom("<=",[s, Fn("0",[])]), lits);

fun simp_ge_zero (Fn("arctan",[s]), lits) =
      (simp_Atom("<=",[Fn("0",[]), s]), lits)
  | simp_ge_zero (Fn("exp",[s]), lits) = (Formula.True, lits)
  | simp_ge_zero (Fn("ln",[s]), lits) =
      (simp_Atom("<=",[Fn("1",[]), s]), 
       (simp_Atom("<=",[s, Fn("0",[])]) :: lits))
  | simp_ge_zero (Fn("cosh",[s]), lits) = (Formula.True, lits)
  | simp_ge_zero (Fn("sinh",[s]), lits) =
      (simp_Atom("<=",[Fn("0",[]), s]), lits)
  | simp_ge_zero (Fn("tanh",[s]), lits) =
      (simp_Atom("<=",[Fn("0",[]), s]), lits)
  | simp_ge_zero (Fn("sqrt",[s]), lits) = (Formula.True, lits)
  | simp_ge_zero (s, lits) = (simp_Atom("<=",[Fn("0",[]), s]), lits);

fun simp_rel_zero (Formula.Atom("<=",[s, Fn("0",[])]), lits) = simp_le_zero (s, lits)
  | simp_rel_zero (Formula.Atom("<=",[Fn("0",[]), s]), lits) = simp_ge_zero (s, lits)
  | simp_rel_zero (lit, lits) = (lit, lits);

infix ##;

fun metis_poly_lit_aux (pol, (a,[s,t])) = 
      (affix_sign pol ## I) (simp_rel_zero (mk_relation (a, metis_poly_term (Fn("-",[s,t])))))
  | metis_poly_lit_aux (pol, (a,ts)) = 
      (affix_sign pol ## I) (simplify_Atom (a, map metis_poly_term ts))  (*SOME OTHER PREDICATE?*);

(*Ground literals are fully simplified, other literals only for existential problems.
  Otherwise just basic simplification is performed.
  This policy seems natural and on the whole 
  it appears to benefit the success rate and solution times.*)
fun metis_poly_lit (pol, ("lgen",[Fn("0",[]),s,t])) = 
      metis_poly_lit (pol, ("<=",[s,t]))
  | metis_poly_lit (pol, ("lgen",[Fn("1",[]),s,t])) = 
      metis_poly_lit (not pol, ("<=",[t,s]))
  | metis_poly_lit (pol, (a,ts)) = 
      if not (!ground_only) orelse List.all is_ground ts 
      then metis_poly_lit_aux (pol, (a,ts)) 
      else (affix_sign pol (simp_Atom (a, map (arith_simplify_term o metis_poly_term) ts)), []);

fun simp_divs divs = List.filter (not o Formula.equal Formula.False) divs

fun metis_poly_lits cl_lits =
  let val (lits,zlits) = map_accum metis_poly_lit cl_lits
  in  lits @ simp_divs zlits  end; 

end;
