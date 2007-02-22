(* ========================================================================= *)
(* Grobner basis algorithm.                                                  *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

(* ------------------------------------------------------------------------- *)
(* Monomial ordering.                                                        *)
(* ------------------------------------------------------------------------- *)

fun morder_lt m1 m2 =
  let val n1 = itlist (curry op +) m1 0 
      val n2 = itlist (curry op +) m2 0 in
      n1 < n2 orelse n1 = n2 andalso lexord (curry op >) (rev m1) (rev m2) end;

(* ------------------------------------------------------------------------- *)
(* Arithmetic on canonical polynomials.                                      *)
(* ------------------------------------------------------------------------- *)

fun grob_add l1 l2 =
  case (l1,l2) of
    ([],l2) => l2
  | (l1,[]) => l1
  | ((c1,m1)::o1,(c2,m2)::o2) =>
        if m1 = m2 then
          let val c = c1+/c2 
	      val rest = grob_add o1 o2 
	  in
              if c =/ Int 0 then rest else (c,m1)::rest
	  end
        else if morder_lt m2 m1 then (c1,m1)::(grob_add o1 l2)
        else (c2,m2)::(grob_add l1 o2);

fun grob_mmul (c1,m1) (c2,m2) = (c1*/c2,map2 (curry op +) m1 m2);

fun grob_cmul cm pol = map (grob_mmul cm) pol;

fun grob_neg p= map (fn (c,m) => (minus_num c,m)) p;

fun grob_sub l1 l2 = grob_add l1 (grob_neg l2);

fun grob_mul l1 l2 =
  case l1 of
    [] => []
  | (h1::t1) => grob_add (grob_cmul h1 l2) (grob_mul t1 l2);

(* ------------------------------------------------------------------------- *)
(* Monomial division operation.                                              *)
(* ------------------------------------------------------------------------- *)

fun mdiv (c1,m1) (c2,m2)=
  let fun index_sub n1 n2 = if n1 < n2 then failwith "mdiv" else n1-n2 
  in (c1//c2,map2 index_sub m1 m2) end;

(* ------------------------------------------------------------------------- *)
(* Reduce monomial cm by polynomial pol, returning replacement for cm.       *)
(* ------------------------------------------------------------------------- *)

fun reduce1 cm pol =
  case pol of
    [] => failwith "reduce1"
  | hm::cms => let val (c,m) = mdiv cm hm in grob_cmul (minus_num c,m) cms end;

(* ------------------------------------------------------------------------- *)
(* Try this for all polynomials in a basis.                                  *)
(* ------------------------------------------------------------------------- *)

fun reduceb cm basis = tryfind (reduce1 cm) basis;

(* ------------------------------------------------------------------------- *)
(* Reduction of a polynomial (always picking largest monomial possible).     *)
(* ------------------------------------------------------------------------- *)

fun reduce basis pol =
  case pol of
    [] => []
  | cm::ptl => reduce basis (grob_add (reduceb cm basis) ptl)
               handle Failure _ => cm::(reduce basis ptl);

(* ------------------------------------------------------------------------- *)
(* Lowest common multiple of two monomials.                                  *)
(* ------------------------------------------------------------------------- *)

fun mlcm (c1,m1) (c2,m2) = (Int 1,map2 max m1 m2);

(* ------------------------------------------------------------------------- *)
(* Compute S-polynomial of two polynomials (zero for the orthogonal case).   *)
(* ------------------------------------------------------------------------- *)

fun spoly pol1 pol2 =
  case (pol1,pol2) of
    ([],p) => []
  | (p,[]) => []
  | (m1::ptl1,m2::ptl2) =>
        let val m = mlcm m1 m2 in
            if snd(m) = snd(grob_mmul  m1 m2) then []
            else grob_sub (grob_cmul (mdiv m m1) ptl1)
			  (grob_cmul (mdiv m m2) ptl2) end;

(* ------------------------------------------------------------------------- *)
(* Grobner basis algorithm.                                                  *)
(* ------------------------------------------------------------------------- *)

fun grobner basis pairs =
  (writeln(Int.toString(length basis)^" basis elements and "^
               Int.toString(length pairs)^" pairs");
  case pairs of
    [] => basis
  | (p1,p2)::opairs =>
        let val sp = reduce basis (spoly p1 p2) 
	in if sp = [] then grobner basis opairs
           else if forall (forall ((curry op =) 0) o snd) sp then [sp] else
           let val newcps = map (fn p => (p,sp)) basis 
	   in grobner (sp::basis) (opairs @ newcps) end
	end);

(* ------------------------------------------------------------------------- *)
(* Overall function.                                                         *)
(* ------------------------------------------------------------------------- *)

fun groebner basis = grobner basis (distinctpairs2 basis);

(* ------------------------------------------------------------------------- *)
(* Convert formula into canonical form.                                      *)
(* ------------------------------------------------------------------------- *)
fun grob_var vars x =
  [(Int 1,map (fn y => if y = x then 1 else 0) vars)]

fun grob_const vars n =
  if n =/ Int 0 then [] else [(n,map (fn k => 0) vars)];

fun grobterm vars tm =
  case tm of
    Var x => grob_var vars x
  | Fn("-",[t]) => grob_neg (grobterm vars t)
  | Fn("+",[s,t]) =>
        grob_add (grobterm vars s) (grobterm vars t)
  | Fn("-",[s,t]) =>
        grob_sub (grobterm vars s) (grobterm vars t)
  | Fn("*",[s,t]) =>
        grob_mul (grobterm vars s) (grobterm vars t)
  | Fn("^",[t,n]) =>
        funpow (Int.fromLarge(int_of_num(dest_numeral n)))
               (grob_mul (grobterm vars t)) (grob_const vars (Int 1))
  | _ => grob_const vars (dest_numeral tm);

fun grobatom vars fm =
  case fm of
    Atom(R("=",[s,t])) => grobterm vars (Fn("-",[s,t]))
  | _ => failwith "grobatom: not an equation";

(* ------------------------------------------------------------------------- *)
(* Use the Rabinowitsch trick to eliminate inequations.                      *)
(* That is, replace p =/= 0 by exists w. p * w = 1.                          *)
(* ------------------------------------------------------------------------- *)

fun rabinowitsch vars v p =
    grob_sub (grob_const vars (Int 1)) (grob_mul (grob_var vars v) p);

(* ------------------------------------------------------------------------- *)
(* Universal complex number decision procedure based on Grobner bases.       *)
(* ------------------------------------------------------------------------- *)

fun grobner_trivial fms =
  let val vars0 = itlist ((curry op union) o fv) fms []
      val (eqs,neqs) = partition positive fms
      val rvs = map (fn n => variant ("_"^Int.toString n) vars0)
                    (1 upto length neqs)
      val vars = vars0 @ rvs
      val poleqs = map (grobatom vars) eqs
      val polneqs = map (grobatom vars o negate) neqs
      val pols = poleqs @ map2 (rabinowitsch vars) rvs polneqs 
  in reduce (groebner pols) (grob_const vars (Int 1)) = [] 
  end;

fun grobner_decide fm =
  let val fm1 = specialize(prenex(nnf(simplify fm))) 
  in forall grobner_trivial (simpdnf(nnf(Not fm1))) end;

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)
(*
START_INTERACTIVE;
grobner_decide
  <<a^2 = 2 /\ x^2 + a*x + 1 = 0 ==> x^4 + 1 = 0>>;

grobner_decide
  <<a^2 = 2 /\ x^2 + a*x + 1 = 0 ==> x^4 + 2 = 0>>;

grobner_decide
  <<(a * x^2 + b * x + c = 0) /\
   (a * y^2 + b * y + c = 0) /\
   ~(x = y)
   ==> (a * x * y = c) /\ (a * (x + y) + b = 0)>>;
*)
(* ------------------------------------------------------------------------- *)
(* Compare with earlier procedure.                                           *)
(* ------------------------------------------------------------------------- *)
(*
let fm =
  <<(a * x^2 + b * x + c = 0) /\
    (a * y^2 + b * y + c = 0) /\
    ~(x = y)
    ==> (a * x * y = c) /\ (a * (x + y) + b = 0)>> in
time complex_qelim (generalize fm),time grobner_decide fm;
*)
(* ------------------------------------------------------------------------- *)
(* More tests.                                                               *)
(* ------------------------------------------------------------------------- *)
(*
time grobner_decide  <<a^2 = 2 /\ x^2 + a*x + 1 = 0 ==> x^4 + 1 = 0>>;

time grobner_decide  <<a^2 = 2 /\ x^2 + a*x + 1 = 0 ==> x^4 + 2 = 0>>;

time grobner_decide <<(a * x^2 + b * x + c = 0) /\
      (a * y^2 + b * y + c = 0) /\
      ~(x = y)
      ==> (a * x * y = c) /\ (a * (x + y) + b = 0)>>;

time grobner_decide
 <<(y_1 = 2 * y_3) /\
  (y_2 = 2 * y_4) /\
  (y_1 * y_3 = y_2 * y_4)
  ==> (y_1^2 = y_2^2)>>;

time grobner_decide
 <<(x1 = u3) /\
  (x1 * (u2 - u1) = x2 * u3) /\
  (x4 * (x2 - u1) = x1 * (x3 - u1)) /\
  (x3 * u3 = x4 * u2) /\
  ~(u1 = 0) /\
  ~(u3 = 0)
  ==> (x3^2 + x4^2 = (u2 - x3)^2 + (u3 - x4)^2)>>;

time grobner_decide
 <<(u1 * x1 - u1 * u3 = 0) /\
  (u3 * x2 - (u2 - u1) * x1 = 0) /\
  (x1 * x4 - (x2 - u1) * x3 - u1 * x1 = 0) /\
  (u3 * x4 - u2 * x3 = 0) /\
  ~(u1 = 0) /\
  ~(u3 = 0)
  ==> (2 * u2 * x4 + 2 * u3 * x3 - u3^2 - u2^2 = 0)>>;
*)
(* ------------------------------------------------------------------------- *)
(* Checking resultants (in one direction).                                   *)
(* ------------------------------------------------------------------------- *)
(*
time grobner_decide
<<a * x^2 + b * x + c = 0 /\ 2 * a * x + b = 0
 ==> 4*a^2*c-b^2*a = 0>>;

time grobner_decide
<<a * x^2 + b * x + c = 0 /\ d * x + e = 0
 ==> d^2*c-e*d*b+a*e^2 = 0>>;

time grobner_decide
<<a * x^2 + b * x + c = 0 /\ d * x^2 + e * x + f = 0
 ==> d^2*c^2-2*d*c*a*f+a^2*f^2-e*d*b*c-e*b*a*f+a*e^2*c+f*d*b^2 = 0>>;

END_INTERACTIVE;
*)