(* ========================================================================= *)
(* Cooper's algorithm for Presburger arithmetic.                             *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

local open Fol
in

(* ------------------------------------------------------------------------- *)
(* Lift operations up to numerals.                                           *)
(* ------------------------------------------------------------------------- *)

fun mk_numeral n = Rat n;

fun dest_numeral (Rat x) = x
  | dest_numeral t = Lib.failwith "dest_numeral";

val is_numeral = Lib.can dest_numeral;

fun numeral1 f n = mk_numeral(f(dest_numeral n));

fun numeral2 f m n = mk_numeral(f (dest_numeral m) (dest_numeral n));

(* ------------------------------------------------------------------------- *)
(* Operations on canonical linear terms c1 * x1 + ... + cn * xn + k          *)
(*                                                                           *)
(* Note that we're quite strict: the ci must be present even if 1            *)
(* (but if 0 we expect the monomial to be omitted) and k must be there       *)
(* even if it's zero. Thus, it's a constant iff not an addition term.        *)
(* ------------------------------------------------------------------------- *)

fun linear_cmul n tm =
  if n =/ Rat.zero then Rat Rat.zero else
  case tm of
    Fn("+",[Fn("*",[c1, x1]), rest]) =>
        Fn("+",[Fn("*",[numeral1 ((Lib.curry op */ ) n) c1, x1]),
                        linear_cmul n rest])
  | k => numeral1 (( Lib.curry op */ ) n) k;

fun earlierv vars (Var x) (Var y) = Lib.earlier vars x y;

fun linear_add vars tm1 tm2 =
  case (tm1,tm2) of
   (Fn("+",[Fn("*",[c1, x1]), rest1]),
    Fn("+",[Fn("*",[c2, x2]), rest2])) =>
        if x1 = x2 then
          let val c = numeral2 (Lib.curry op +/) c1 c2 
	  in
              if c = Rat Rat.zero then linear_add vars rest1 rest2
              else Fn("+",[Fn("*",[c, x1]), linear_add vars rest1 rest2])
	  end
        else if earlierv vars x1 x2 then
            Fn("+",[Fn("*",[c1, x1]), linear_add vars rest1 tm2])
        else
            Fn("+",[Fn("*",[c2, x2]), linear_add vars tm1 rest2])
 | (Fn("+",[Fn("*",[c1, x1]), rest1]),_) =>
   Fn("+",[Fn("*",[c1, x1]), linear_add vars rest1 tm2])
 | (_,Fn("+",[Fn("*",[c2, x2]), rest2])) =>
   Fn("+",[Fn("*",[c2, x2]), linear_add vars tm1 rest2])
 | _ => numeral2 (Lib.curry op +/) tm1 tm2;
    
fun linear_neg tm = linear_cmul (Rat.rat_of_int(~1)) tm;

fun linear_sub vars tm1 tm2 = linear_add vars tm1 (linear_neg tm2);

(* ------------------------------------------------------------------------- *)
(* Linearize a term.                                                         *)
(* ------------------------------------------------------------------------- *)

fun lint vars tm =
  case tm of
    Var x => Fn("+",[Fn("*",[Rat Rat.one, tm]), Rat Rat.zero])
  | Fn("-",[t]) => linear_neg (lint vars t)
  | Fn("+",[s,t]) => linear_add vars (lint vars s) (lint vars t)
  | Fn("-",[s,t]) => linear_sub vars (lint vars s) (lint vars t)
  | Fn("*",[s,t]) =>
        let val s' = lint vars s 
	    val t' = lint vars t 
	in
            if is_numeral s' then linear_cmul (dest_numeral s') t'
            else if is_numeral t' then linear_cmul (dest_numeral t') s'
            else Lib.failwith "lint: apparent nonlinearity"
	end
  | _ => if is_numeral tm then tm else Lib.failwith "lint: unknown term";

(* ------------------------------------------------------------------------- *)
(* Linearize the atoms in a formula, and eliminate non-strict inequalities.  *)
(* ------------------------------------------------------------------------- *)

fun mkatom vars p t = Atom(R(p,[Rat Rat.zero,lint vars t]));

fun linform vars fm =
  case fm of
    Atom(R("divides",[c,t])) =>
        let val c' = mk_numeral(abs_num(dest_numeral c)) in
        Atom(R("divides",[c',lint vars t])) end
  | Atom(R("=",[s,t])) => mkatom vars "=" (Fn("-",[t,s]))
  | Atom(R("<",[s,t])) => mkatom vars "<" (Fn("-",[t,s]))
  | Atom(R(">",[s,t])) => mkatom vars "<" (Fn("-",[s,t]))
  | Atom(R("<=",[s,t])) =>
        mkatom vars "<" (Fn("-",[Fn("+",[t,Rat Rat.one]),s]))
  | Atom(R(">=",[s,t])) =>
        mkatom vars "<" (Fn("-",[Fn("+",[s,Rat Rat.one]),t]))
  | _ => fm;

(* ------------------------------------------------------------------------- *)
(* Post-NNF transformation eliminating negated inequalities.                 *)
(* ------------------------------------------------------------------------- *)

fun posineq fm =
  case fm of
   Not(Atom(R("<",[z, t]))) => if z = Rat Rat.zero then
        Atom(R("<",[Rat(Rat.zero), linear_sub [] (Rat Rat.one) t]))
        else fm
  | _ => fm;

(* ------------------------------------------------------------------------- *)
(* Find the LCM of the coefficients of x.                                    *)
(* ------------------------------------------------------------------------- *)

fun formlcm x fm =
  case fm of
    Atom(R(p,[_,Fn("+",[Fn("*",[c,y]),z])])) => 
    if y = x then abs_num(dest_numeral c) else Rat.one
  | Not(p) => formlcm x p
  | And(p,q) => lcm_num (formlcm x p) (formlcm x q)
  | Or(p,q) => lcm_num (formlcm x p) (formlcm x q)
  | _ => Rat.one;

(* ------------------------------------------------------------------------- *)
(* Adjust all coefficients of x in formula; fold in reduction to +/- 1.      *)
(* ------------------------------------------------------------------------- *)

fun adjustcoeff x l fm =
  case fm of
    Atom(R(p,[d, Fn("+",[Fn("*",[c,y]),z])])) =>
    if y = x then
        let val m = l // dest_numeral c
            val n = if p = "<" then abs_num(m) else m
	    val xtm = Fn("*",[mk_numeral(m // n), x]) 
	in Atom(R(p,[linear_cmul (abs_num m) d,
                     Fn("+",[xtm, linear_cmul n z])]))
	end
    else fm
  | Not(p) => Not(adjustcoeff x l p)
  | And(p,q) => And(adjustcoeff x l p,adjustcoeff x l q)
  | Or(p,q) => Or(adjustcoeff x l p,adjustcoeff x l q)
  | _ => fm;

(* ------------------------------------------------------------------------- *)
(* Hence make coefficient of x one in existential formula.                   *)
(* ------------------------------------------------------------------------- *)

fun unitycoeff x fm =
  let val l = formlcm x fm
      val fm' = adjustcoeff x l fm 
  in if l =/ Rat.one then fm' 
     else
	 let val xp = Fn("+",[Fn("*",[Rat Rat.one,x]), Rat Rat.zero]) 
	 in And(Atom(R("divides",[mk_numeral l, xp])),adjustcoeff x l fm) end
  end;

(* ------------------------------------------------------------------------- *)
(* The "minus infinity" version.                                             *)
(* ------------------------------------------------------------------------- *)

fun minusinf x fm =
  case fm of
    Atom(R("=",[zr, Fn("+",[Fn("*",[on,y]),z])])) =>
    if y = x andalso zr = Rat Rat.zero andalso on = Rat Rat.one then False else fm
  | Atom(R("<",[zr, Fn("+",[Fn("*",[pm1,y]),z])])) =>
    if y = x andalso zr = Rat Rat.zero then 
        if pm1 = Rat Rat.one then False else True
    else fm
  | Not(p) => Not(minusinf x p)
  | And(p,q) => And(minusinf x p,minusinf x q)
  | Or(p,q) => Or(minusinf x p,minusinf x q)
  | _ => fm;

(* ------------------------------------------------------------------------- *)
(* The LCM of all the divisors that involve x.                               *)
(* ------------------------------------------------------------------------- *)

fun divlcm x fm =
  case fm of
    Atom(R("divides",[d,Fn("+",[Fn("*",[c,y]),z])])) =>
    if y = x then dest_numeral d else Rat.one
  | Not(p) => divlcm x p
  | And(p,q) => lcm_num (divlcm x p) (divlcm x q)
  | Or(p,q) => lcm_num (divlcm x p) (divlcm x q)
  | _ => Rat.one;

(* ------------------------------------------------------------------------- *)
(* Construct the B-set.                                                      *)
(* ------------------------------------------------------------------------- *)

fun bset x fm =
  case fm of
    Not(Atom(R("=",[z, Fn("+",[Fn("*",[c,y]),a])]))) =>
    if y = x andalso c=Rat Rat.one then [linear_neg a] else []
  | Atom(R("=",[z, Fn("+",[Fn("*",[c,y]),a])])) =>
    if y = x andalso c=Rat Rat.one 
    then [linear_neg(linear_add [] a (Rat Rat.one))] else []
  | Atom(R("<",[z, Fn("+",[Fn("*",[c,y]),a])])) =>
    if y = x andalso c=Rat Rat.one then [linear_neg a] else []
  | Not(p) => bset x p
  | And(p,q) => Lib.union ((bset x p),(bset x q))
  | Or(p,q) => Lib.union ((bset x p),(bset x q))
  | _ => [];

(* ------------------------------------------------------------------------- *)
(* Replace top variable with another linear form, retaining canonicality.    *)
(* ------------------------------------------------------------------------- *)

fun linrep vars x t fm =
  case fm of
    Atom(R(p,[d, Fn("+",[Fn("*",[c,y]),z])])) =>
    if y = x then
        let val ct = linear_cmul (dest_numeral c) t in
            Atom(R(p,[d, linear_add vars ct z])) end
    else fm
  | Not(p) => Not(linrep vars x t p)
  | And(p,q) => And(linrep vars x t p,linrep vars x t q)
  | Or(p,q) => Or(linrep vars x t p,linrep vars x t q)
  | _ => fm;

(* ------------------------------------------------------------------------- *)
(* Evaluation of constant expressions.                                       *)
(* ------------------------------------------------------------------------- *)

val operations =
  [("=",Lib.curry op =/), ("<",Lib.curry op </), (">", Lib.curry op >/), 
   ("<=", Lib.curry op <=/), (">=", Lib.curry op >=/),
   ("divides",fn x => fn y => mod_num y x =/ Rat.zero)];

fun evalc_atom at =
  case at of
    R(p,[s,t]) =>
        ((if Lib.assoc p operations (dest_numeral s) (dest_numeral t)
             then True else False)
         handle Lib.Failure _ => Atom at)
  | _ => Atom at;

val evalc = onatoms evalc_atom;

(* ------------------------------------------------------------------------- *)
(* Hence the core quantifier elimination procedure.                          *)
(* ------------------------------------------------------------------------- *)

fun cooper vars fm =
    case fm of
	Exists(x0,p0) =>
	let val x = Var x0
            val p = unitycoeff x p0
	    val p_inf = simplify(minusinf x p) 
	    val bs = bset x p
	    val js = Rat.one --- divlcm x p
	    fun p_element j b =
		linrep vars x (linear_add vars b (mk_numeral j)) p
	    fun stage j = list_disj
			      (linrep vars x (mk_numeral j) p_inf ::
			       map (p_element j) bs) 
	in  list_disj (map stage js)
	end 
      | _ => Lib.failwith "cooper: not an existential formula";
			    
(* ------------------------------------------------------------------------- *)
(* Overall function.                                                         *)
(* ------------------------------------------------------------------------- *)

val integer_qelim =
  simplify o evalc o
  lift_qelim linform (cnnf posineq o evalc) cooper;

end;

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)

(*

integer_qelim (parse"forall x y. x < y ==> 2 * x + 1 < 2 * y");

integer_qelim (parse"forall x y. ~(2 * x + 1 = 2 * y)");

integer_qelim (parse"exists x y. x > 0 /\\ y >= 0 /\\ 3 * x - 5 * y = 1");

integer_qelim (parse"exists x y z. 4 * x - 6 * y = 1");

integer_qelim (parse"forall x. b < x ==> a <= x");

integer_qelim (parse"forall x. a < 3 * x ==> b < 3 * x");

time integer_qelim (parse"forall x y. x <= y ==> 2 * x + 1 < 2 * y");

time integer_qelim (parse"(exists d. y = 65 * d) ==> (exists d. y = 5 * d)");

time integer_qelim
  (parse"forall y. (exists d. y = 65 * d) ==> (exists d. y = 5 * d)");

time integer_qelim (parse"forall x y. ~(2 * x + 1 = 2 * y)");

time integer_qelim
  (parse"forall x y z. (2 * x + 1 = 2 * y) ==> x + y + z > 129");

time integer_qelim (parse"forall x. a < x ==> b < x");

time integer_qelim (parse"forall x. a <= x ==> b < x");

(* ------------------------------------------------------------------------- *)
(* Formula examples from Cooper's paper.                                     *)
(* ------------------------------------------------------------------------- *)

time integer_qelim (parse"forall a b. exists x. a < 20 * x /\\ 20 * x < b");

time integer_qelim (parse"exists x. a < 20 * x /\\ 20 * x < b");

time integer_qelim (parse"forall b. exists x. a < 20 * x /\\ 20 * x < b");

time integer_qelim
  (parse"forall a. exists b. a < 4 * b + 3 * a \\/ (~(a < b) /\\ a > b + 1)");

time integer_qelim
  (parse"exists y. forall x. x + 5 * y > 1 /\\ 13 * x - y > 1 /\\ x + 2 < 0");

(* ------------------------------------------------------------------------- *)
(* Some more.                                                                *)
(* ------------------------------------------------------------------------- *)

time integer_qelim (parse"forall x y. x >= 0 /\\ y >= 0 ==> 12 * x - 8 * y < 0 \\/ 12 * x - 8 * y > 2");

time integer_qelim (parse"exists x y. 5 * x + 3 * y = 1");

time integer_qelim (parse"exists x y. 5 * x + 10 * y = 1");

time integer_qelim (parse"exists x y. x >= 0 /\\ y >= 0 /\\ 5 * x - 6 * y = 1");


time integer_qelim (parse"exists w x y z. 2 * w + 3 * x + 4 * y + 5 * z = 1");

time integer_qelim (parse"exists x y. x >= 0 /\\ y >= 0 /\\ 5 * x - 3 * y = 1");

time integer_qelim (parse"exists x y. x >= 0 /\\ y >= 0 /\\ 3 * x - 5 * y = 1");

time integer_qelim (parse"exists x y. x >= 0 /\\ y >= 0 /\\ 6 * x - 3 * y = 1");

time integer_qelim
  (parse"forall x y. ~(x = 0) ==> 5 * y < 6 * x \\/ 5 * y > 6 * x");

time integer_qelim
  (parse"forall x y. ~divides(5,x) /\\ ~divides(6,y) ==> ~(6 * x = 5 * y)");

time integer_qelim (parse"forall x y. ~divides(5,x) ==> ~(6 * x = 5 * y)");

time integer_qelim (parse"forall x y. ~(6 * x = 5 * y)");

time integer_qelim (parse"forall x y. 6 * x = 5 * y ==> exists d. y = 3 * d");

time integer_qelim (parse"6 * x = 5 * y ==> exists d. y = 3 * d");

(* ------------------------------------------------------------------------- *)
(* Positive variant of the Bezout theorem.                                   *)
(* ------------------------------------------------------------------------- *)

time integer_qelim
  (parse"forall z. z > 7 ==> exists x y. x >= 0 /\\ y >= 0 /\\ 3 * x + 5 * y = z");

time integer_qelim
  (parse"forall z. z > 2 ==> exists x y. x >= 0 /\\ y >= 0 /\\ 3 * x + 5 * y = z");

time integer_qelim
  (parse"forall z. z <= 7 ==> ((exists x y. x >= 0 /\\ y >= 0 /\\ 3 * x + 5 * y = z) <=> ~(exists x y. x >= 0 /\\ y >= 0 /\\ 3 * x + 5 * y = 7 - z))");

(* ------------------------------------------------------------------------- *)
(* Basic result about congruences.                                           *)
(* ------------------------------------------------------------------------- *)

time integer_qelim
  (parse"forall x. ~divides(2,x) /\\ divides(3,x-1) <=> divides(12,x-1) \\/ divides(12,x-7)");

time integer_qelim
  (parse"forall x. ~(exists m. x = 2 * m) /\\ (exists m. x = 3 * m + 1) <=> (exists m. x = 12 * m + 1) \\/ (exists m. x = 12 * m + 7)");

(* ------------------------------------------------------------------------- *)
(* Something else.                                                           *)
(* ------------------------------------------------------------------------- *)

time integer_qelim
 (parse"forall x. ~divides(2,x) ==> divides(4,x - 1) \\/ divides(8,x-1) \\/ divides(8,x-3) \\/ divides(6,x-1) \\/ divides(14,x-1) \\/ divides(14,x-9) \\/ divides(14,x-11) \\/ divides(24,x-5) \\/ divides(24,x-11)");

(* ------------------------------------------------------------------------- *)
(* Testing fix for an earlier version.                                       *)
(* ------------------------------------------------------------------------- *)

integer_qelim (parse"a + 2 = b /\\ v_3 = b - a + 1 /\\ v_2 = b - 2 /\\ v_1 = 3 ==> false");

(* ------------------------------------------------------------------------- *)
(* Inspired by the Collatz conjecture.                                       *)
(* ------------------------------------------------------------------------- *)

integer_qelim
  (parse"exists a b. ~(a = 1) /\\ ((2 * b = a) \\/ (2 * b = 3 * a + 1)) /\\ (a = b)");

integer_qelim
 (parse"exists a b. a > 1 /\\ b > 1 /\\ ((2 * b = a) \\/ (2 * b = 3 * a + 1)) /\\ (a = b)");
*)