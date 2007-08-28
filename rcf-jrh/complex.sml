(* ========================================================================= *)
(* Complex quantifier elimination (by simple divisibility a la Tarski).      *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

structure Complex = 
struct

local open Fol in

(* ------------------------------------------------------------------------- *)
(* Basic arithmetic operations on canonical polynomials.                     *)
(* ------------------------------------------------------------------------- *)

fun poly_add vars pol1 pol2 =
  case (pol1,pol2) of
   (Fn("+",[c, Fn("*",[Var x, p])]),Fn("+",[d, Fn("*",[Var y, q])])) =>
   if Lib.earlier vars x y then poly_cadd vars pol2 pol1
   else if Lib.earlier vars y x then poly_cadd vars pol1 pol2 
   else let val cd = poly_add vars c d 
	         val pq = poly_add vars p q 
	      in if pq = Rat Rat.zero then cd
            else Fn("+",[cd, Fn("*",[Var x, pq])])
      	end
    | (_,Fn("+",_)) => poly_cadd vars pol1 pol2
    | (Fn("+",_),pol2) => poly_cadd vars pol2 pol1
    | _ => numeral2 (Lib.curry op +/) pol1 pol2
and poly_cadd vars pol1 (Fn("+",[d, Fn("*",[Var y, q])])) =
    Fn("+",[poly_add vars pol1 d, Fn("*",[Var y, q])]);

fun poly_neg (Fn("+",[c, Fn("*",[Var x, p])])) =
    Fn("+",[poly_neg c, Fn("*",[Var x, poly_neg p])])
  | poly_neg n = numeral1 minus_num n;

fun poly_sub vars p q = poly_add vars p (poly_neg q);

fun poly_mul vars pol1 pol2 =
  case (pol1,pol2) of
   (Fn("+",[c, Fn("*",[Var x, p])]),Fn("+",[d, Fn("*",[Var y, q])])) =>
        if Lib.earlier vars x y then poly_cmul vars pol2 pol1
        else poly_cmul vars pol1 pol2
  | (Rat x, Rat y) => Rat (x */ y)
  | (Rat x,_) => if x = Rat.zero then Rat Rat.zero else poly_cmul vars pol1 pol2
  | (_,Rat x) => if x = Rat.zero then Rat Rat.zero else poly_cmul vars pol2 pol1
  | (_,Fn("+",_)) => poly_cmul vars pol1 pol2
  | (Fn("+",_),_) => poly_cmul vars pol2 pol1
  | _ => numeral2 (Lib.curry op */ ) pol1 pol2
and poly_cmul vars pol1 (Fn("+",[d, Fn("*",[Var y, q])])) =
    poly_add vars (poly_mul vars pol1 d)
             (Fn("+",[Rat Rat.zero,
                      Fn("*",[Var y, poly_mul vars pol1 q])]));

fun poly_pow vars p n = Lib.funpow n (poly_mul vars p) (Rat Rat.one);

fun poly_div vars p q = poly_mul vars p ((numeral1 ((Lib.curry op //) (Rat.one))) q);;

(* ------------------------------------------------------------------------- *)
(* Convert term into canonical polynomial representative.                    *)
(* ------------------------------------------------------------------------- *)

fun polynate vars tm =
  case tm of
    Var x => Fn("+",[Rat Rat.zero, Fn("*",[Var x, Rat Rat.one])])
  | Rat x => tm
  | Fn("^",[p,Rat x]) =>
    ((poly_pow vars (polynate vars p) (int_of_num x)) 
     handle Lib.Failure _ => Lib.failwith ("polynate: not an integer: " ^ (Rat.string_of_rat x)))
  | Fn("*",[s,t]) => poly_mul vars (polynate vars s) (polynate vars t)
  | Fn("/",[s,t]) => poly_div vars (polynate vars s) (polynate vars t)
  | Fn("+",[s,t]) => poly_add vars (polynate vars s) (polynate vars t)
  | Fn("-",[s,t]) => poly_sub vars (polynate vars s) (polynate vars t)
  | Fn("-",[t]) => poly_neg (polynate vars t)
  | Fn(s,_) => Lib.failwith ("Unexpected function symbol: "^s);

(*printert (polynate ["x"] (parset "(1+x)^2"));
printert (polynate ["w", "x", "y", "z"] (parset "6 * ((w^2 + x^2 + y^2 + z^2)^2)"));
printert (polynate ["x", "y"] (parset "6 * ((x^2 + y^2)^2)"));
printert (polynate ["x", "y"] (parset "6 * ((x + y^2)^2)"));*)

(* ------------------------------------------------------------------------- *)
(* Do likewise for atom so the RHS is zero.                                  *)
(* ------------------------------------------------------------------------- *)

fun polyatom vars fm =
  case fm of
    Atom(R(a,[s,t])) =>
        Atom(R(a,[polynate vars (Fn("-",[s,t])), Rat Rat.zero]))
  | _ => Lib.failwith "polyatom: not an atom";

(* ------------------------------------------------------------------------- *)
(* Sanity check.                                                             *)
(* ------------------------------------------------------------------------- *)

val liouville = polyatom ["w", "x", "y", "z"] (parse"6 * (w^2 + x^2 + y^2 + z^2)^2 = (((w + x)^4 + (w + y)^4 + (w + z)^4 + (x + y)^4 + (x + z)^4 + (y + z)^4) + ((w - x)^4 + (w - y)^4 + (w - z)^4 + (x - y)^4 + (x - z)^4 + (y - z)^4))");

val liouville1 = polyatom ["w", "x", "y", "z"] (parse"((w + x)^4 + (w + y)^4 + (w + z)^4 +(x + y)^4 + (x + z)^4 + (y + z)^4 +(w - x)^4 + (w - y)^4 + (w - z)^4 + (x - y)^4 + (x - z)^4 + (y - z)^4) / 6 = (w^2 + x^2 + y^2 + z^2)^2");

(* ------------------------------------------------------------------------- *)
(* Useful utility functions for polynomial terms.                            *)
(* ------------------------------------------------------------------------- *)

fun degree vars (Fn("+",[c, Fn("*",[Var x, p])])) = 
    if x = hd vars then 1 + degree vars p else 0
  | degree _ _ = 0;

fun coefficients vars (p as Fn("+",[c, Fn("*",[Var x, q])]))=
    if x = hd vars then c::(coefficients vars q) else [p]
  | coefficients _ p = [p];

fun head vars p = Lib.last(coefficients vars p);

fun is_constant vars p =
  case p of
    Fn("+",[c, Fn("*",[Var x, q])]) => if x = hd vars then false else true
  | _ => true;

fun behead vars (Fn("+",[c, Fn("*",[Var x, p])])) =
    if x = hd vars then
        let val p' = behead vars p 
	in  if p' = Rat Rat.zero then c
            else Fn("+",[c, Fn("*",[Var x, p'])])
	end
    else Rat Rat.zero
  | behead _ _ = Rat Rat.zero; 

(* ------------------------------------------------------------------------- *)
(* Get the constant multiple of the "maximal" monomial (implicit lex order)  *)
(* ------------------------------------------------------------------------- *)

fun headconst p =
  case p of
    Fn("+",[c, Fn("*",[Var x, q])]) => headconst q
  | Rat x => x;

(* ------------------------------------------------------------------------- *)
(* Make a polynomial monic and return negativity flag for head constant      *)
(* ------------------------------------------------------------------------- *)

val monicp = ref (Fn("",[]));

fun monic vars p =
  let val h = headconst p val _ = (monicp := p)in
      if h =/ Rat.zero then (p,false) else
      (poly_mul vars (mk_numeral(Rat.one // h)) p,h </ Rat.zero) end;

(* ------------------------------------------------------------------------- *)
(* Pseudo-division of s by p; head coefficient of p assumed nonzero.         *)
(* Returns (k,r) so that a^k s = p q + r for some q, deg(r) < deg(p).        *)
(* Optimized only for the trivial case of equal head coefficients; no GCDs.  *)
(* ------------------------------------------------------------------------- *)

fun pdivide vars s p =
    let fun shift1 x p = Fn("+",[Rat Rat.zero, Fn("*",[Var x, p])])
	fun pdivide_aux vars a n p k s =
	    if s = Rat Rat.zero then (k,s) 
	    else let val b = head vars s
		     val m = degree vars s 
		 in if m < n then (k,s) else
		    let val p' = Lib.funpow (m - n) (shift1 (hd vars)) p in
			if a = b then
			    pdivide_aux vars a n p k (poly_sub vars s p')
			else
			    pdivide_aux vars a n p (k+1)
					(poly_sub vars (poly_mul vars a s) 
						  (poly_mul vars b p'))
		    end 
		 end
    in pdivide_aux vars (head vars p) (degree vars p) p 0 s
    end;

(* ------------------------------------------------------------------------- *)
(* Datatype of signs.                                                        *)
(* ------------------------------------------------------------------------- *)

datatype sign = Zero | Nonzero | Positive | Negative;

fun swap swf s =
  if not swf then s else
  case s of
    Positive => Negative
  | Negative => Positive
  | _ => s;

(* ------------------------------------------------------------------------- *)
(* Lookup and asserting of polynomial sign, modulo constant multiples.       *)
(* Note that we are building in a characteristic-zero assumption here.       *)
(* ------------------------------------------------------------------------- *)
(*
val ap = ref (Fn("",[]));
val asgs = ref ([]: (term * sign) list);
val ass = ref (Nonzero);
val avars = ref ([]: string list);
*)

fun findsign vars sgns p =
 let val (p',swf) = monic vars p 
(*     val _ = ap := p
     val _ = avars := vars
     val _ = asgs := sgns *)
 in swap swf (Lib.assoc p' sgns) end handle Lib.Failure _ => Lib.failwith "findsign";
 
    
fun assertsign vars sgns (p,s) =
 if p = Rat Rat.zero then if s = Zero then sgns else Lib.failwith "assertsign"
 else
   let val (p',swf) = monic vars p
       val s' = swap swf s
       val s0 = (Lib.assoc p' sgns handle Lib.Failure _ => s')
   in if s' = s0 orelse 
	 s0 = Nonzero andalso (s' = Positive orelse s' = Negative)
      then (p',s')::(Lib.gen_rem (op =) (sgns, (p',s0))) else Lib.failwith "assertsign"
   end;

(* ------------------------------------------------------------------------- *)
(* Deduce or case-split over zero status of polynomial.                      *)
(* ------------------------------------------------------------------------- *)

fun split_zero vars sgns pol cont_z cont_n =
 ((if findsign vars sgns pol = Zero then cont_z else cont_n) sgns
 handle Lib.Failure "findsign" =>
   let val eq = Atom(R("=",[pol, Rat Rat.zero])) 
   in
       Or(And(eq,cont_z (assertsign vars sgns (pol,Zero))),
	  And(Not eq,cont_n (assertsign vars sgns (pol,Nonzero))))
   end);

(* ------------------------------------------------------------------------- *)
(* Whether a polynomial is nonzero in a context.                             *)
(* ------------------------------------------------------------------------- *)

fun poly_nonzero vars sgns pol =
  let val cs = coefficients vars pol
      val (dcs,ucs) = Lib.partition (Lib.can (findsign vars sgns)) cs 
  in if Lib.exists (fn p => not(findsign vars sgns p = Zero)) dcs then True
     else if ucs = [] then False else
     Lib.end_itlist (fn p => fn q => Or(p,q))
		(map (fn p => Not(Atom(R("=",[p, Rat Rat.zero])))) ucs)
  end;

(* ------------------------------------------------------------------------- *)
(* Divisibility and hence variety inclusion.                                 *)
(* ------------------------------------------------------------------------- *)

fun poly_not_divides vars sgns p q =
  if degree vars q < degree vars p then poly_nonzero vars sgns q else
  let val (_,q') = pdivide vars q p in
  poly_not_divides vars sgns p q' end;

fun poly_variety vars sgns p q =
  poly_not_divides vars sgns p (poly_pow vars q (degree vars p));

(* ------------------------------------------------------------------------- *)
(* Main reduction for ?x. all ceqs == 0 and all cneqs =/= 0, in context.     *)
(* ------------------------------------------------------------------------- *)

fun reduce vars (eqs,neqs) sgns =
  ((let val c = Lib.find (is_constant vars) eqs 
   in ((if findsign vars sgns c = Zero
         then reduce vars (Lib.gen_rem (op =) (eqs,c),neqs) sgns else False)
      handle Lib.Failure _ =>
          And(Atom(R("=",[c,Rat Rat.zero])),
              reduce vars (Lib.gen_rem (op =) (eqs,c),neqs)
                       (assertsign vars sgns (c,Zero))))
   end)
   handle Lib.Failure _ => 
	 case (eqs,neqs) of
	      ([],neqs) => list_conj (map (poly_nonzero vars sgns) neqs)
       | ([p],neqs) =>
         split_zero vars sgns (head vars p)
		    (reduce vars ([behead vars p],neqs))
		    (fn sgns =>
			if neqs = [] then True else
			poly_variety vars sgns p
			(Lib.snd(pdivide vars (Lib.end_itlist (poly_mul vars) neqs) p)))
       | (_,_) =>
         let val n = Lib.end_itlist Lib.min (map (degree vars) eqs)
             val p = Lib.find (fn p => degree vars p = n) eqs
	     val oeqs = Lib.gen_rem (op =) (eqs,p)
	     fun cfn q = Lib.snd(pdivide vars q p)
	 in split_zero vars sgns (head vars p)
		       (reduce vars (behead vars p::oeqs,neqs))
		       (reduce vars (p::(map cfn oeqs),neqs))
	 end);
  
(* ------------------------------------------------------------------------- *)
(* Basic complex quantifier elimination on actual existential formula.       *)
(* ------------------------------------------------------------------------- *)

fun lhz (Atom(R("=",[s, z]))) = if z = Rat Rat.zero then s else Lib.failwith "lhz: Atom not in normal form" ;

fun lhnz (Not fm) = lhz fm;

fun basic_complex_qelim vars fm =
  case fm of
    Exists(x,p) =>
        let val (eqs,neqs) = Lib.partition (Lib.non negative) (conjuncts p) in
        reduce (x::vars) (map lhz eqs,map lhnz neqs)
               [(Rat Rat.one,Positive)] end
  | _ => Lib.failwith "basic_complex_qelim: not an existential formula";

(* ------------------------------------------------------------------------- *)
(* Full quantifier elimination.                                              *)
(* ------------------------------------------------------------------------- *)

val complex_qelim =
  simplify o evalc o
  lift_qelim polyatom (dnf o cnnf (fn x => x) o evalc)
             basic_complex_qelim;

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)
(*
complex_qelim (parse"forall a x. a^2 = 2 /\\ x^2 + a*x + 1 = 0 ==> x^4 + 1 = 0");

complex_qelim
 (parse"forall a x. a^2 = 2 /\\ x^2 + a*x + 1 = 0 ==> x^4 + c = 0");

complex_qelim
 (parse"forall x y. x^2 = 2 /\\ y^2 = 3 ==> (x * y)^2 = 6");

complex_qelim
 (parse"forall a b c x y. (a * x^2 + b * x + c = 0) /\\ (a * y^2 + b * y + c = 0) /\\ ~(x = y) ==> (a * x * y = c) /\\ (a * (x + y) + b = 0)");

complex_qelim
 (parse"forall x y. (forall a b c. (a * x^2 + b * x + c = 0) /\\ (a * y^2 + b * y + c = 0) ==> (a * x * y = c) /\\ (a * (x + y) + b = 0)) <=> ~(x = y)");
*)
(* ------------------------------------------------------------------------- *)
(* More serious test for pure normalization code.                            *)
(* ------------------------------------------------------------------------- *)
fun polytest tm = Lib.time (polynate (fvt tm)) tm;
fun polyatomtest fm = (polyatom (fv fm)) fm;

(*printert (polytest (parset "(1+x)^2"));
printert (polytest (parset "6 * ((w^2 + x^2 + y^2 + z^2)^2)"));
printert (polytest (parset "6 * ((x^2 + y^2)^2)"));
printert (polytest (parset "6 * ((x + y^2)^2)"));*)

val lagrange_4 = polytest (parset"(((x1^2) + (x2^2) + (x3^2) + (x4^2)) * ((y1^2) + (y2^2) + (y3^2) + (y4^2))) - ((((((x1*y1) - (x2*y2)) - (x3*y3)) - (x4*y4))^2) + (((((x1*y2) + (x2*y1)) + (x3*y4)) - (x4*y3))^2) + (((((x1*y3) - (x2*y4)) + (x3*y1)) + (x4*y2))^2) + (((((x1*y4) + (x2*y3)) - (x3*y2)) + (x4*y1))^2))");

val lagrange_8 = polytest (parset"((p1^2 + q1^2 + r1^2 + s1^2 + t1^2 + u1^2 + v1^2 + w1^2) * (p2^2 + q2^2 + r2^2 + s2^2 + t2^2 + u2^2 + v2^2 + w2^2)) - ((p1 * p2 - q1 * q2 - r1 * r2 - s1 * s2 - t1 * t2 - u1 * u2 - v1 * v2 - w1* w2)^2 + (p1 * q2 + q1 * p2 + r1 * s2 - s1 * r2 + t1 * u2 - u1 * t2 - v1 * w2 + w1* v2)^2 + (p1 * r2 - q1 * s2 + r1 * p2 + s1 * q2 + t1 * v2 + u1 * w2 - v1 * t2 - w1* u2)^2 + (p1 * s2 + q1 * r2 - r1 * q2 + s1 * p2 + t1 * w2 - u1 * v2 + v1 * u2 - w1* t2)^2 + (p1 * t2 - q1 * u2 - r1 * v2 - s1 * w2 + t1 * p2 + u1 * q2 + v1 * r2 + w1* s2)^2 + (p1 * u2 + q1 * t2 - r1 * w2 + s1 * v2 - t1 * q2 + u1 * p2 - v1 * s2 + w1* r2)^2 + (p1 * v2 + q1 * w2 + r1 * t2 - s1 * u2 - t1 * r2 + u1 * s2 + v1 * p2 - w1* q2)^2 + (p1 * w2 - q1 * v2 + r1 * u2 + s1 * t2 - t1 * s2 - u1 * r2 + v1 * q2 + w1* p2)^2)");

val liouville = polytest (parset"6 * (x1^2 + x2^2 + x3^2 + x4^2)^2 - (((x1 + x2)^4 + (x1 + x3)^4 + (x1 + x4)^4 + (x2 + x3)^4 + (x2 + x4)^4 + (x3 + x4)^4) + ((x1 - x2)^4 + (x1 - x3)^4 + (x1 - x4)^4 + (x2 - x3)^4 + (x2 - x4)^4 + (x3 - x4)^4))");

val fleck = polytest
 (parset"60 * (x1^2 + x2^2 + x3^2 + x4^2)^3 - (((x1 + x2 + x3)^6 + (x1 + x2 - x3)^6 + (x1 - x2 + x3)^6 + (x1 - x2 - x3)^6 + (x1 + x2 + x4)^6 + (x1 + x2 - x4)^6 + (x1 - x2 + x4)^6 + (x1 - x2 - x4)^6 + (x1 + x3 + x4)^6 + (x1 + x3 - x4)^6 + (x1 - x3 + x4)^6 + (x1 - x3 - x4)^6 + (x2 + x3 + x4)^6 + (x2 + x3 - x4)^6 + (x2 - x3 + x4)^6 + (x2 - x3 - x4)^6) + 2 * ((x1 + x2)^6 + (x1 - x2)^6 +(x1 + x3)^6 + (x1 - x3)^6 + (x1 + x4)^6 + (x1 - x4)^6 + (x2 + x3)^6 + (x2 - x3)^6 + (x2 + x4)^6 + (x2 - x4)^6 + (x3 + x4)^6 + (x3 - x4)^6) + 36 * (x1^6 + x2^6 + x3^6 + x4^6))");
(*
FIXME: Raises exc exception:
 Exception- Failure "Unparsed input" raised

val  hurwitz = polytest (parset"|5040 * (x1^2 + x2^2 + x3^2 + x4^2)^4 - (6 * ((x1 + x2 + x3 + x4)^8 + (x1 + x2 + x3 - x4)^8 + (x1 + x2 - x3 + x4)^8 + (x1 + x2 - x3 - x4)^8 + (x1 - x2 + x3 + x4)^8 + (x1 - x2 + x3 - x4)^8 + (x1 - x2 - x3 + x4)^8 + (x1 - x2 - x3 - x4)^8) + ((2 * x1 + x2 + x3)^8 + (2 * x1 + x2 - x3)^8 + (2 * x1 - x2 + x3)^8 + (2 * x1 - x2 - x3)^8 + (2 * x1 + x2 + x4)^8 + (2 * x1 + x2 - x4)^8 + (2 * x1 - x2 + x4)^8 + (2 * x1 - x2 - x4)^8 + (2 * x1 + x3 + x4)^8 + (2 * x1 + x3 - x4)^8 + (2 * x1 - x3 + x4)^8 + (2 * x1 - x3 - x4)^8 + (2 * x2 + x3 + x4)^8 + (2 * x2 + x3 - x4)^8 + (2 * x2 - x3 + x4)^8 + (2 * x2 - x3 - x4)^8 + (x1 + 2 * x2 + x3)^8 + (x1 + 2 * x2 - x3)^8 + (x1 - 2 * x2 + x3)^8 + (x1 - 2 * x2 - x3)^8 + (x1 + 2 * x2 + x4)^8 + (x1 + 2 * x2 - x4)^8 + (x1 - 2 * x2 + x4)^8 + (x1 - 2 * x2 - x4)^8 + (x1 + 2 * x3 + x4)^8 +  (x1 + 2 * x3 - x4)^8 +  (x1 - 2 * x3 + x4)^8 + (x1 - 2 * x3 - x4)^8 +  (x2 + 2 * x3 + x4)^8 + (x2 + 2 * x3 - x4)^8 + (x2 - 2 * x3 + x4)^8 + (x2 - 2 * x3 - x4)^8 + (x1 + x2 + 2 * x3)^8 + (x1 + x2 - 2 * x3)^8 + (x1 - x2 + 2 * x3)^8 + (x1 - x2 - 2 * x3)^8 + (x1 + x2 + 2 * x4)^8 + (x1 + x2 - 2 * x4)^8 +(x1 - x2 + 2 * x4)^8 +(x1 - x2 - 2 * x4)^8 + (x1 + x3 + 2 * x4)^8 + (x1 + x3 - 2 * x4)^8 + (x1 - x3 + 2 * x4)^8 + (x1 - x3 - 2 * x4)^8 + (x2 + x3 + 2 * x4)^8 + (x2 + x3 - 2 * x4)^8 + (x2 - x3 + 2 * x4)^8 + (x2 - x3 - 2 * x4)^8) + 60 * ((x1 + x2)^8 + (x1 - x2)^8 +(x1 + x3)^8 + (x1 - x3)^8 +(x1 + x4)^8 + (x1 - x4)^8 +(x2 + x3)^8 + (x2 - x3)^8 +(x2 + x4)^8 + (x2 - x4)^8 +(x3 + x4)^8 + (x3 - x4)^8) + 6 * ((2 * x1)^8 + (2 * x2)^8 + (2 * x3)^8 + (2 * x4)^8))|");

val schur = polytest (parset"|22680 * (x1^2 + x2^2 + x3^2 + x4^2)^5 -  (9 * ((2 * x1)^10 + (2 * x2)^10 + (2 * x3)^10 + (2 * x4)^10) + 180 * ((x1 + x2)^10 + (x1 - x2)^10 +  (x1 + x3)^10 + (x1 - x3)^10 +  (x1 + x4)^10 + (x1 - x4)^10 +  (x2 + x3)^10 + (x2 - x3)^10 +  (x2 + x4)^10 + (x2 - x4)^10 +  (x3 + x4)^10 + (x3 - x4)^10) + ((2 * x1 + x2 + x3)^10 + (2 * x1 + x2 - x3)^10 + (2 * x1 - x2 + x3)^10 + (2 * x1 - x2 - x3)^10 + (2 * x1 + x2 + x4)^10 + (2 * x1 + x2 - x4)^10 + (2 * x1 - x2 + x4)^10 + (2 * x1 - x2 - x4)^10 + (2 * x1 + x3 + x4)^10 + (2 * x1 + x3 - x4)^10 + (2 * x1 - x3 + x4)^10 + (2 * x1 - x3 - x4)^10 + (2 * x2 + x3 + x4)^10 + (2 * x2 + x3 - x4)^10 + (2 * x2 - x3 + x4)^10 + (2 * x2 - x3 - x4)^10 + (x1 + 2 * x2 + x3)^10 + (x1 + 2 * x2 - x3)^10 + (x1 - 2 * x2 + x3)^10 + (x1 - 2 * x2 - x3)^10 + (x1 + 2 * x2 + x4)^10 + (x1 + 2 * x2 - x4)^10 + (x1 - 2 * x2 + x4)^10 + (x1 - 2 * x2 - x4)^10 + (x1 + 2 * x3 + x4)^10 + (x1 + 2 * x3 - x4)^10 + (x1 - 2 * x3 + x4)^10 + (x1 - 2 * x3 - x4)^10 + (x2 + 2 * x3 + x4)^10 + (x2 + 2 * x3 - x4)^10 + (x2 - 2 * x3 + x4)^10 + (x2 - 2 * x3 - x4)^10 + (x1 + x2 + 2 * x3)^10 + (x1 + x2 - 2 * x3)^10 + (x1 - x2 + 2 * x3)^10 + (x1 - x2 - 2 * x3)^10 + (x1 + x2 + 2 * x4)^10 + (x1 + x2 - 2 * x4)^10 + (x1 - x2 + 2 * x4)^10 + (x1 - x2 - 2 * x4)^10 + (x1 + x3 + 2 * x4)^10 + (x1 + x3 - 2 * x4)^10 + (x1 - x3 + 2 * x4)^10 + (x1 - x3 - 2 * x4)^10 + (x2 + x3 + 2 * x4)^10 + (x2 + x3 - 2 * x4)^10 + (x2 - x3 + 2 * x4)^10 + (x2 - x3 - 2 * x4)^10) + 9 * ((x1 + x2 + x3 + x4)^10 + (x1 + x2 + x3 - x4)^10 + (x1 + x2 - x3 + x4)^10 + (x1 + x2 - x3 - x4)^10 + (x1 - x2 + x3 + x4)^10 + (x1 - x2 + x3 - x4)^10 + (x1 - x2 - x3 + x4)^10 + (x1 - x2 - x3 - x4)^10))|");

*)
(* ------------------------------------------------------------------------- *)
(* More non-trivial complex quantifier elimination.                          *)
(* ------------------------------------------------------------------------- *)
(*
val complex_qelim_all = time complex_qelim o generalize;

time complex_qelim (parse"exists x. x + 2 = 3");

time complex_qelim (parse"exists x. x^2 + a = 3");

time complex_qelim (parse"exists x. x^2 + x + 1 = 0");

time complex_qelim (parse"exists x. x^2 + x + 1 = 0 /\\ x^3 + x^2 + 1 = 0");

time complex_qelim (parse"exists x. x^2 + 1 = 0 /\\ x^4 + x^3 + x^2 + x = 0");

time complex_qelim 
  (parse"forall a x. a^2 = 2 /\\ x^2 + a*x + 1 = 0 ==> x^4 + 1 = 0");

time complex_qelim 
  (parse"forall a x. a^2 = 2 /\\ x^2 + a*x + 1 = 0 ==> x^4 + 2 = 0");

time complex_qelim 
  (parse"exists a x. a^2 = 2 /\\ x^2 + a*x + 1 = 0 /\\ ~(x^4 + 2 = 0)");

time complex_qelim 
  (parse"exists x. a^2 = 2 /\\ x^2 + a*x + 1 = 0 /\\ ~(x^4 + 2 = 0)");

time complex_qelim (parse"forall x. x^2 + a*x + 1 = 0 ==> x^4 + 2 = 0");

time complex_qelim (parse"forall a. a^2 = 2 /\\ x^2 + a*x + 1 = 0 ==> x^4 + 2 = 0");

time complex_qelim (parse"exists a b c x y.
        a * x^2 + b * x + c = 0 /\\
        a * y^2 + b * y + c = 0 /\\
        ~(x = y) /\\
        ~(a * x * y = c)");

time complex_qelim
 (parse"forall y_1 y_2 y_3 y_4.
     (y_1 = 2 * y_3) /\\
     (y_2 = 2 * y_4) /\\
     (y_1 * y_3 = y_2 * y_4)
     ==> (y_1^2 = y_2^2)");

time complex_qelim
 (parse"forall x y. x^2 = 2 /\\ y^2 = 3
         ==> (x * y)^2 = 6");

time complex_qelim
 (parse"forall x a. (a^2 = 2) /\\ (x^2 + a * x + 1 = 0)
         ==> (x^4 + 1 = 0)");

time complex_qelim
 (parse"forall a x. (a^2 = 2) /\\ (x^2 + a * x + 1 = 0)
         ==> (x^4 + 1 = 0)");

time complex_qelim
 (parse"~(exists a x y. (a^2 = 2) /\\
             (x^2 + a * x + 1 = 0) /\\
             (y * (x^4 + 1) + 1 = 0))");

time complex_qelim (parse"forall x. exists y. x^2 = y^3");

time complex_qelim
 (parse"forall x y z a b. (a + b) * (x - y + z) - (a - b) * (x + y + z) =
               2 * (b * x + b * z - a * y)");

time complex_qelim
 (parse"forall a b. ~(a = b) ==> exists x y. (y * x^2 = a) /\ (y * x^2 + x = b)");

time complex_qelim
 (parse"forall a b c x y. (a * x^2 + b * x + c = 0) /\\
               (a * y^2 + b * y + c = 0) /\\
               ~(x = y)
               ==> (a * x * y = c) /\\ (a * (x + y) + b = 0)");

time complex_qelim
 (parse"~(forall a b c x y. (a * x^2 + b * x + c = 0) /\\
                 (a * y^2 + b * y + c = 0)
                 ==> (a * x * y = c) /\\ (a * (x + y) + b = 0))");

time complex_qelim
 (parse"forall y_1 y_2 y_3 y_4.
     (y_1 = 2 * y_3) /\\
     (y_2 = 2 * y_4) /\\
     (y_1 * y_3 = y_2 * y_4)
     ==> (y_1^2 = y_2^2)");

time complex_qelim
 (parse"forall a1 b1 c1 a2 b2 c2.
        ~(a1 * b2 = a2 * b1)
        ==> exists x y. (a1 * x + b1 * y = c1) /\\ (a2 * x + b2 * y = c2)");

time complex_qelim
 (parse"~(forall x1 y1 x2 y2 x3 y3.
      exists x0 y0. (x1 - x0)^2 + (y1 - y0)^2 = (x2 - x0)^2 + (y2 - y0)^2 /\\
                    (x2 - x0)^2 + (y2 - y0)^2 = (x3 - x0)^2 + (y3 - y0)^2)");

time complex_qelim
 (parse"forall a b c.
      (exists x y. (a * x^2 + b * x + c = 0) /\\
             (a * y^2 + b * y + c = 0) /\\
             ~(x = y)) <=>
      (a = 0) /\\ (b = 0) /\\ (c = 0) \\/
      ~(a = 0) /\\ ~(b^2 = 4 * a * c)");

time complex_qelim
 (parse"~(forall x1 y1 x2 y2 x3 y3 x0 y0 x0' y0'.
        (x1 - x0)^2 + (y1 - y0)^2 =
        (x2 - x0)^2 + (y2 - y0)^2 /\\
        (x2 - x0)^2 + (y2 - y0)^2 =
        (x3 - x0)^2 + (y3 - y0)^2 /\\
        (x1 - x0')^2 + (y1 - y0')^2 =
        (x2 - x0')^2 + (y2 - y0')^2 /\\
        (x2 - x0')^2 + (y2 - y0')^2 =
        (x3 - x0')^2 + (y3 - y0')^2
        ==> x0 = x0' /\\ y0 = y0')");

time complex_qelim
 (parse"forall a b c.
        a * x^2 + b * x + c = 0 /\\
        a * y^2 + b * y + c = 0 /\\
        ~(x = y)
        ==> a * (x + y) + b = 0");

time complex_qelim
 (parse"forall a b c.
        (a * x^2 + b * x + c = 0) /\\
        (2 * a * y^2 + 2 * b * y + 2 * c = 0) /\\
        ~(x = y)
        ==> (a * (x + y) + b = 0)");

complex_qelim_all
 (parse"~(y_1 = 2 * y_3 /\\
    y_2 = 2 * y_4 /\\
    y_1 * y_3 = y_2 * y_4 /\\
    (y_1^2 - y_2^2) * z = 1)");

time complex_qelim (parse"forall y_1 y_2 y_3 y_4.
       (y_1 = 2 * y_3) /\\
       (y_2 = 2 * y_4) /\\
       (y_1 * y_3 = y_2 * y_4)
       ==> (y_1^2 = y_2^2)");

complex_qelim_all
 (parse"(x1 = u3) /\\
  (x1 * (u2 - u1) = x2 * u3) /\\
  (x4 * (x2 - u1) = x1 * (x3 - u1)) /\\
  (x3 * u3 = x4 * u2) /\\
  ~(u1 = 0) /\\
  ~(u3 = 0)
  ==> (x3^2 + x4^2 = (u2 - x3)^2 + (u3 - x4)^2)");

complex_qelim_all
 (parse"(u1 * x1 - u1 * u3 = 0) /\\
  (u3 * x2 - (u2 - u1) * x1 = 0) /\\
  (x1 * x4 - (x2 - u1) * x3 - u1 * x1 = 0) /\\
  (u3 * x4 - u2 * x3 = 0) /\\
  ~(u1 = 0) /\\
  ~(u3 = 0)
  ==> (2 * u2 * x4 + 2 * u3 * x3 - u3^2 - u2^2 = 0)");

complex_qelim_all
 (parse"(y1 * y3 + x1 * x3 = 0) /\\
  (y3 * (y2 - y3) + (x2 - x3) * x3 = 0) /\\
  ~(x3 = 0) /\\
  ~(y3 = 0)
  ==> (y1 * (x2 - x3) = x1 * (y2 - y3))");

time complex_qelim 
  (parse"forall y.
         a * x^2 + b * x + c = 0 /\\
         a * y^2 + b * y + c = 0 /\\
         ~(x = y)
         ==> a * x * y = c /\\ a * (x + y) + b = 0");

complex_qelim_all
 (parse"a * x^2 + b * x + c = 0 /\\
    a * y^2 + b * y + c = 0 /\\
    ~(x = y)
    ==> a * x * y = c /\\ a * (x + y) + b = 0");
*)
(* ------------------------------------------------------------------------- *)
(* Checking resultants from Maple.                                           *)
(* ------------------------------------------------------------------------- *)
(*
time complex_qelim
(parse"forall a b c.
   (exists x. a * x^2 + b * x + c = 0 /\\ 2 * a * x + b = 0) \\/ (a = 0) <=>
   (4*a^2*c-b^2*a = 0)");

time complex_qelim
(parse"forall a b c d e.
  (exists x. a * x^2 + b * x + c = 0 /\\ d * x + e = 0) \\/
   a = 0 /\\ d = 0 <=> d^2*c-e*d*b+a*e^2 = 0");

time complex_qelim
(parse"forall a b c d e f.
   (exists x. a * x^2 + b * x + c = 0 /\\ d * x^2 + e * x + f = 0) \\/
   (a = 0) /\\ (d = 0) <=>
   d^2*c^2-2*d*c*a*f+a^2*f^2-e*d*b*c-e*b*a*f+a*e^2*c+f*d*b^2 = 0");
*)
(* ------------------------------------------------------------------------- *)
(* Some trigonometric addition formulas (checking stuff from Maple).         *)
(* ------------------------------------------------------------------------- *)
(*
time complex_qelim
  (parse"forall x y. x^2 + y^2 = 1 ==> (2 * y^2 - 1)^2 + (2 * x * y)^2 = 1");
*)
(* ------------------------------------------------------------------------- *)
(* The examples from my thesis.                                              *)
(* ------------------------------------------------------------------------- *)
(*
time complex_qelim (parse"forall s c. s^2 + c^2 = 1
      ==> 2 * s - (2 * s * c * c - s^3) = 3 * s^3");

time complex_qelim (parse"forall u v.
  -((((9 * u^8) * v) * v - (u * u^9)) * 128) -
     (((7 * u^6) * v) * v - (u * u^7)) * 144 -
     (((5 * u^4) * v) * v - (u * u^5)) * 168 -
     (((3 * u^2) * v) * v - (u * u^3)) * 210 -
     (v * v - (u * u)) * 315 + 315 - 1280 * u^10 =
   (-(1152) * u^8 - 1008 * u^6 - 840 * u^4 - 630 * u^2 - 315) *
   (u^2 + v^2 - 1)");

time complex_qelim (parse"forall u v.
        u^2 + v^2 = 1
        ==> (((9 * u^8) * v) * v - (u * u^9)) * 128 +
            (((7 * u^6) * v) * v - (u * u^7)) * 144 +
            (((5 * u^4) * v) * v - (u * u^5)) * 168 +
            (((3 * u^2) * v) * v - (u * u^3)) * 210 +
            (v * v - (u * u)) * 315 + 1280 * u^10 = 315");
*)
(* ------------------------------------------------------------------------- *)
(* Deliberately silly examples from Poizat's model theory book (6.6).        *)
(* ------------------------------------------------------------------------- *)
(*
time complex_qelim (parse"exists z. x * z^87 + y * z^44 + 1 = 0");

time complex_qelim (parse"forall u. exists v. x * (u + v^2)^2 + y * (u + v^2) + z = 0");
*)
(* ------------------------------------------------------------------------- *)
(* Actually prove simple equivalences.                                       *)
(* ------------------------------------------------------------------------- *)
(*
time complex_qelim (parse"forall x y. (exists z. x * z^87 + y * z^44 + 1 = 0)
                  <=> ~(x = 0) \\/ ~(y = 0)");

time complex_qelim (parse"forall x y z. (forall u. exists v.
                         x * (u + v^2)^2 + y * (u + v^2) + z = 0)
                    <=> ~(x = 0) \\/ ~(y = 0) \\/ z = 0");
*)
(* ------------------------------------------------------------------------- *)
(* Invertibility of 2x2 matrix in terms of nonzero determinant.              *)
(* ------------------------------------------------------------------------- *)
(*
time complex_qelim (parse"exists w x y z. (a * w + b * y = 1) /\\
                      (a * x + b * z = 0) /\\
                      (c * w + d * y = 0) /\\
                      (c * x + d * z = 1)");

time complex_qelim (parse"forall a b c d.
        (exists w x y z. (a * w + b * y = 1) /\\
                         (a * x + b * z = 0) /\\
                         (c * w + d * y = 0) /\\
                         (c * x + d * z = 1))
        <=> ~(a * d = b * c)");

END_INTERACTIVE;
*)

end;
end;
open Complex;