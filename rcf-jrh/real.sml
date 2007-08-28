(* ========================================================================= *)
(* Real quantifier elimination (using H\"ormander's algorithm).                *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

structure REAL =
struct
local open Fol 
in

(* ------------------------------------------------------------------------- *)
(* Evaluate a quantifier-free formula given a sign matrix row for its polys. *)
(* ------------------------------------------------------------------------- *)

fun testform pmat fm = 
    case fm of
	Atom(R(a,[p,z])) => 
  if z = Rat Rat.zero then
	  let val s = Lib.assoc p pmat 
	  in
      if a = "=" then s = Zero
      else if a = "<=" then s = Zero orelse s = Negative
      else if a = ">=" then s = Zero orelse s = Positive
      else if a = "<" then s = Negative
      else if a = ">" then s = Positive
      else Lib.failwith "testform: unknown literal"
	  end
  else Lib.failwith "testform: non-propositional formula"
| False => false
| True => true
| Not(p) => not(testform pmat p)
| And(p,q) => testform pmat p andalso testform pmat q
| Or(p,q) => testform pmat p orelse testform pmat q
| Imp(p,q) => not(testform pmat p) orelse testform pmat q
| Iff(p,q) => (testform pmat p = testform pmat q)
| _ => Lib.failwith "testform: non-propositional formula";
                                                      
(* ------------------------------------------------------------------------- *)
(* Infer sign of p(x) at points from corresponding qi(x) with pi(x) = 0      *)
(* ------------------------------------------------------------------------- *)

fun inferpsign pd qd =
  ((let val i = Lib.index Zero pd in Lib.el i qd :: pd end)
       handle Lib.Failure _ => Nonzero :: pd);

(* ------------------------------------------------------------------------- *)
(* Condense subdivision by removing points with no relevant zeros.           *)
(* ------------------------------------------------------------------------- *)

fun condense ps =
  case ps of
    int::pt::other => let val rest = condense other in
			  if Lib.mem Zero pt then int::pt::rest else rest end
  | _ => ps;

(* ------------------------------------------------------------------------- *)
(* Infer sign on intervals (use with infinities at end) and split if needed  *)
(* ------------------------------------------------------------------------- *)

fun inferisign ps =
  case ps of
    pt1::int::pt2::other =>
      let val res = inferisign(pt2::other)
	  val tint = tl int 
	  val s1 = hd pt1 
	  val s2 = hd pt2 
      in
	  if s1 = Positive andalso s2 = Negative then
              pt1::(Positive::tint)::(Zero::tint)::(Negative::tint)::res
	  else if s1 = Negative andalso s2 = Positive then
              pt1::(Negative::tint)::(Zero::tint)::(Positive::tint)::res
	  else if (s1 = Positive orelse s2 = Negative) andalso s1 = s2 then
              pt1::(s1::tint)::res
	  else if s1 = Zero andalso s2 = Zero then
              Lib.failwith "inferisign: inconsistent"
	  else if s1 = Zero then
              pt1::(s2 :: tint)::res
	  else if s2 = Zero then
              pt1::(s1 :: tint)::res
	  else Lib.failwith "inferisign: can't infer sign on interval"
      end
  | _ => ps;

(* ------------------------------------------------------------------------- *)
(* Deduce matrix for p,p1,...,pn from matrix for p',p1,...,pn,q0,...,qn      *)
(* where qi = rem(p,pi) with p0 = p'                                         *)
(* ------------------------------------------------------------------------- *)

fun dedmatrix cont mat =
    let val n = length (hd mat) div 2
	val (mat1,mat2) = Lib.unzip (map (Lib.chop_list n) mat)
	val mat3 = Lib.map2 inferpsign mat1 mat2
	val mat4 = condense mat3
	val k = length(hd mat4) 
	val mats = (Lib.replicate k (swap true (Lib.el 1 (hd mat3))))::mat4@
		   [Lib.replicate k (Lib.el 1 (Lib.last mat3))]
	val mat5 = Lib.butlast(tl(inferisign mats))
	val mat6 = map (fn l => hd l :: tl(tl l)) mat5 
    in cont(condense mat6) end;

(* ------------------------------------------------------------------------- *)
(* Pseudo-division making sure the remainder has the same sign.              *)
(* ------------------------------------------------------------------------- *)

fun pdivides vars sgns q p =
  let val s = findsign vars sgns (head vars p) 
  in
      if s = Zero then Lib.failwith "pdivides: head coefficient is zero" else
      let val (k,r) = pdivide vars q p in
	  if s = Negative andalso k mod 2 = 1 then poly_neg r
	  else if s = Positive orelse k mod 2 = 0 then r
	  else poly_mul (tl vars) (head vars p) r end
  end;

(* ------------------------------------------------------------------------- *)
(* Case splitting for positive/negative (assumed nonzero).                   *)
(* ------------------------------------------------------------------------- *)
(*
val svars = ref ([]: string list);
val ssgns = ref ([]: (term * sign) list );
val spol = ref (Fn("",[]));
*)
fun split_sign vars sgns pol cont_p cont_n =
  let val s = findsign vars sgns pol 
(*      val _ = (svars := vars ; ssgns := sgns; print pol ; spol := pol) *)
  in
      if s = Positive then cont_p sgns
      else if s = Negative then cont_n sgns
      else if s = Zero then Lib.failwith "split_sign: zero polynomial" else
      let val ineq = Atom(R(">",[pol, Rat Rat.zero])) in
	  Or(And(ineq,cont_p (assertsign vars sgns (pol,Positive))),
	     And(Not ineq,cont_n (assertsign vars sgns (pol,Negative)))) end
  end;

(* ------------------------------------------------------------------------- *)
(* Formal derivative of polynomial.                                          *)
(* ------------------------------------------------------------------------- *)

fun poly_diff_aux vars n p =
  let val np = mk_numeral (Rat.rat_of_int n) in
  case p of
    Fn("+",[c, Fn("*",[Var x, q])]) => 
    if x = hd vars then
        Fn("+",[poly_mul (tl vars) np c,
                Fn("*",[Var x, poly_diff_aux vars (n+1) q])])
    else poly_mul vars np p
  | _ => poly_mul vars np p
  end;

fun poly_diff vars p =
  case p of
    Fn("+",[c, Fn("*",[Var x, q])]) => 
    if x = hd vars then poly_diff_aux vars 1 q else Rat Rat.zero
  | _ => Rat Rat.zero;

(* ------------------------------------------------------------------------- *)
(* Modifiy cont to insert constant sign into a sign matrix at position i.    *)
(* ------------------------------------------------------------------------- *)

fun matinsert i s cont mat = cont (map (Lib.insertat i s) mat);

(* ------------------------------------------------------------------------- *)
(* Continuation will just return false if assignments are inconsistent.      *)
(* ------------------------------------------------------------------------- *)

fun trapout cont m =
  ((cont m) handle Lib.Failure "inferisign: inconsistent" => False);

(* ------------------------------------------------------------------------- *)
(* Find matrix and apply continuation; split over coefficient zero and signs *)
(* ------------------------------------------------------------------------- *)

fun matrix vars pols cont sgns =
  if pols = [] then trapout cont [[]] else
  if Lib.exists (is_constant vars) pols then
      let val p = Lib.find (is_constant vars) pols
	  val i = Lib.index p pols
	  val (pols1,pols2) = Lib.chop_list i pols
	  val pols' = pols1 @ tl pols2 
      in matrix vars pols' (matinsert i (findsign vars sgns p) cont) sgns
      end
  else
      let val d = Lib.itlist (Lib.max o degree vars) pols (~1)
	  val p = Lib.find (fn p => degree vars p = d) pols
	  val p' = poly_diff vars p
	  val  i = Lib.index p pols
	  val qs = let val (p1,p2) = Lib.chop_list i pols in p'::p1 @ tl p2 end
	  val gs = map (pdivides vars sgns p) qs
	  fun cont' m = cont(map (fn l => Lib.insertat i (hd l) (tl l)) m) 
      in splitzero vars qs gs (dedmatrix cont') sgns
      end

and splitzero vars dun pols cont sgns =
  case pols of
    [] => splitsigns vars [] dun cont sgns
  | p::ops => if p = Rat Rat.zero then
                let val cont' = matinsert (length dun) Zero cont in
                splitzero vars dun ops cont' sgns end
              else split_zero (tl vars) sgns (head vars p)
                    (splitzero vars dun (behead vars p :: ops) cont)
                    (splitzero vars (dun@[p]) ops cont)

and splitsigns vars dun pols cont sgns =
  case pols of
    [] => monicize vars dun cont sgns
  | p::ops => let val cont' = splitsigns vars (dun@[p]) ops cont in
              split_sign (tl vars) sgns (head vars p) cont' cont' end

and monicize vars pols cont sgns =
    let val (mols,swaps) = Lib.unzip(map (monic vars) pols)
	val sols = Lib.setify2 mols
	val indices = map (fn p => Lib.index p sols) mols
	fun transform m =
	    Lib.map2 (fn sw => fn i => swap sw (Lib.el i m)) swaps indices 
	fun cont' mat = cont(map transform mat) 
    in matrix vars sols cont' sgns 
    end;

(* ------------------------------------------------------------------------- *)
(* Overall quelim for exists x. literal_1(x) /\ ... /\ literal_n(x)          *)
(* ------------------------------------------------------------------------- *)

fun polynomials fm =
  atom_union (fn (R(a,[p,z])) => if z = Rat Rat.zero then  [p] else [] | _ => []) fm;

fun basic_real_qelim vars fm =
    let 
      val Exists(x,bod) = fm
	val pols = polynomials bod
	fun cont mat =
	    if Lib.exists (fn m => testform (Lib.zip pols m) bod) mat
	    then True else False in
	splitzero (x::vars) [] pols cont [(Rat Rat.one,Positive)] end;

val real_qelim =
  simplify o evalc o
  lift_qelim polyatom (simplify o evalc) basic_real_qelim;

(* ------------------------------------------------------------------------- *)
(* Sometimes it may pay to use DNF but we don't have to.                     *)
(* ------------------------------------------------------------------------- *)

val real_qelim' =
  simplify o evalc o
  lift_qelim polyatom (dnf o cnnf (fn x => x) o evalc)
                      basic_real_qelim;

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)
(*
real_qelim (parse"forall x. 0 <= x /\ x < 1 ==> 0 < 1 - x + 1/2 * x^2 - 1/6 * x^3");

real_qelim (parse"exists x. x^4 + x^2 + 1 = 0");

real_qelim (parse"exists u.((0 = 0) /\\ (0=0) /\\ (~(0 < 0) \\/ (0 <= 0)) /\\ (~(0 < 0)))");

real_qelim (parse"exists u.((0 = 0) /\\ (0=0) /\\ (~(0 < 0) \\/ (0 <= 0)))");

real_qelim (parse"((~(0 < 0)))");
real_qelim (parse"(((0 < 0)))");
real_qelim (parse"forall x. (((x < x)))");

real_qelim (parse"((~(0 <= 0)))");
real_qelim (parse"(((0 <= 0)))");
real_qelim (parse"forall x. (((x <= x)))");
Fol.fol_formula_printer (real_qelim (parse"~(u < 2) \\/ (u < 1) \\/ (u <= 1) \\/ (2 <= 1)"));

real_qelim (parse"((~(0 > 0)))");
real_qelim (parse"(((0 > 0)))");
real_qelim (parse"forall x. (((x > x)))");

real_qelim (parse"exists x. x^3 - x^2 + x - 1 = 0");

real_qelim(parse"exists x y. x^3 - x^2 + x - 1 = 0 /\\ y^3 - y^2 + y - 1 = 0 /\\ ~(x = y)");

fol_formula_printer (real_qelim
 (parse"forall a f k. (forall e. k < e ==> f < a * e) ==> f <= a * k"));

(***********************************)
fol_formula_printer (real_qelim
 (parse"exists x. a * x^2 + b * x + c = 0"));
(***********************************)

real_qelim
 (parse"forall a b c. (exists x. a * x^2 + b * x + c = 0) <=> b^2 >= 4 * a * c");

real_qelim
 (parse"forall a b c. (exists x. a * x^2 + b * x + c = 0) <=> a = 0 /\\ (~(b = 0) \\/ c = 0) \\/ ~(a = 0) /\\ b^2 >= 4 * a * c");

(* ------------------------------------------------------------------------- *)
(* Termination ordering for group theory completion.                         *)
(* ------------------------------------------------------------------------- *)
real_qelim (parse"forall x. 1 <= 2 * x /\\ x <= 1 ==> 480 <= ((4 + 7 * x) * (5 * x^4 + (1) * x^5 - 20 * x^3 + 60 * x^2 - 120 * x + 120))"); 

parse "- (1)";

(*real_qelim (parse"forall x. 1 <= 2 * x /\\ x <= 1 ==> 480 <= ((4 + 7 * x) * (-(1) * x^5 + 5 * x^4 - 20 * x^3 + 60 * x^2 - 120 * x + 120))"); 
real_qelim (parse"forall x. ((1 <= 2 * x) /\\ (x <= 1)) ==> (480 <= ((4 + 7 * x) * (5 * x^4 - x^5 - 20 * x^3 + 60 * x^2 - 120 * x + 120)))"); 
*)

real_qelim
 (parse"1 < 2 /\\ (forall x. 1 < x ==> 1 < x^2) /\\ (forall x y. 1 < x /\\ 1 < y ==> 1 < x * (1 + 2 * y))");

fun trans tm =
  case tm of
    Fn("*",[s,t]) => Fn("*",[trans s, Fn("+",[Rat Rat.one ,
                                     Fn("*",[Rat (Rat.rat_of_int 2) , trans t])])])
  | Fn("i",[t]) => Fn("^",[trans t, Rat (Rat.rat_of_int 2)])
  | _ => if tm = Rat Rat.one then Rat (Rat.rat_of_int 2) else failwith "Unknown"

fun transeq (Atom(R("=",[s,t]))) = Atom(R(">",[trans s, trans t]));

fun supergen fm =
  itlist (fn x => fn p => Forall(x,Imp(Atom(R(">",[Var x, Rat Rat.one])),p)))
         (fv fm) fm;
(*
val eqs = complete_and_simplify ["1"; "*"; "i"]
  [(parse"1 * x = x") (parse"i(x) * x = 1") (parse"(x * y) * z = x * y * z>>];;

let fm = list_conj (map (supergen ** transeq) eqs);;

real_qelim fm;;
*)

(* ------------------------------------------------------------------------- *)
(* This one works better using DNF.                                          *)
(* ------------------------------------------------------------------------- *)

real_qelim' (parse"forall d. (exists c. forall a b. (a = d /\\ b = c) \\/ (a = c /\\ b = 1)==> a^2 = b) <=> d^4 = 1");

(* ------------------------------------------------------------------------- *)
(* Linear examples.                                                          *)
(* ------------------------------------------------------------------------- *)

time real_qelim (parse"exists x. x - 1 > 0");

time real_qelim (parse"exists x. 3 - x > 0 /\\ x - 1 > 0"); 

(* ------------------------------------------------------------------------- *)
(* Quadratics.                                                               *)
(* ------------------------------------------------------------------------- *)

time real_qelim (parse"exists x. x^2 = 0");

time real_qelim (parse"exists x. x^2 + 1 = 0");

time real_qelim (parse"exists x. x^2 - 1 = 0");

time real_qelim (parse"exists x. x^2 - 2 * x + 1 = 0");

time real_qelim (parse"exists x. x^2 - 3 * x + 1 = 0");

(* ------------------------------------------------------------------------- *)
(* Cubics.                                                                   *)
(* ------------------------------------------------------------------------- *)

time real_qelim (parse"exists x. x^3 - 1 > 0");

time real_qelim (parse"exists x. x^3 - 3 * x^2 + 3 * x - 1 > 0");

time real_qelim (parse"exists x. x^3 - 4 * x^2 + 5 * x - 2 > 0");

time real_qelim (parse"exists x. x^3 - 6 * x^2 + 11 * x - 6 = 0");

(* ------------------------------------------------------------------------- *)
(* Quartics.                                                                 *)
(* ------------------------------------------------------------------------- *)

time real_qelim (parse"exists x. x^4 - 1 > 0");

time real_qelim (parse"exists x. x^4 + 1 > 0");

time real_qelim (parse"exists x. x^4 = 0");

time real_qelim (parse"exists x. x^4 - x^3 = 0");

time real_qelim (parse"exists x. x^4 - x^2 = 0");

time real_qelim (parse"exists x. x^4 - 2 * x^2 + 2 = 0");

(* ------------------------------------------------------------------------- *)
(* Quintics.                                                                 *)
(* ------------------------------------------------------------------------- *)

time real_qelim
  (parse"exists x. x^5 - 15 * x^4 + 85 * x^3 - 225 * x^2 + 274 * x - 120 = 0");

(* ------------------------------------------------------------------------- *)
(* Sextics(?)                                                                *)
(* ------------------------------------------------------------------------- *)

time real_qelim (parse"exists x. x^6 - 21 * x^5 + 175 * x^4 - 735 * x^3 + 1624 * x^2 - 1764 * x + 720 = 0");

time real_qelim (parse"exists x. x^6 - 12 * x^5 + 56 * x^4 - 130 * x^3 + 159 * x^2 - 98 * x + 24 = 0");

(* ------------------------------------------------------------------------- *)
(* Multiple polynomials.                                                     *)
(* ------------------------------------------------------------------------- *)

time real_qelim (parse"exists x. x^2 + 2 > 0 /\\ x^3 - 11 = 0 /\\ x + 131 >= 0"); 

(* ------------------------------------------------------------------------- *)
(* With more variables.                                                      *)
(* ------------------------------------------------------------------------- *)
(*****************************************************)
fol_formula_printer (time real_qelim (parse"exists x. a * x^2 + b * x + c = 0"));

time real_qelim (parse"exists x. a * x^3 + b * x^2 + c * x + d = 0");
(*****************************************************)
(* ------------------------------------------------------------------------- *)
(* Constraint solving.                                                       *)
(* ------------------------------------------------------------------------- *)

(*****************************************************)

time real_qelim (parse"exists x1 x2. x1^2 + x2^2 - u1 <= 0 /\\ x1^2 - u2 > 0");

(*****************************************************)

(* ------------------------------------------------------------------------- *)
(* Huet & Oppen (interpretation of group theory).                            *)
(* ------------------------------------------------------------------------- *)

time real_qelim (parse"forall x y. x > 0 /\\ y > 0 ==> x * (1 + 2 * y) > 0"); 

(* ------------------------------------------------------------------------- *)
(* Other examples.                                                           *)
(* ------------------------------------------------------------------------- *)

time real_qelim
  (parse"forall a f k. (forall e. k < e ==> f < a * e) ==> f <= a * k");

time real_qelim (parse"exists x. x^2 - x + 1 = 0");

time real_qelim (parse"exists x. x^2 - 3 * x + 1 = 0");

time real_qelim (parse"exists x. x > 6 /\\ (x^2 - 3 * x + 1 = 0)"); 

time real_qelim (parse"exists x. 7 * x^2 - 5 * x + 3 > 0 /\\ x^2 - 3 * x + 1 = 0");

time real_qelim (parse"exists x. 11 * x^3 - 7 * x^2 - 2 * x + 1 = 0 /\\ 7 * x^2 - 5 * x + 3 > 0 /\\ x^2 - 8 * x + 1 = 0");

(********************************************************)
time real_qelim (parse"exists x. a * x^2 + b * x + c = 0");
(********************************************************)

(* ------------------------------------------------------------------------- *)
(* Quadratic inequality from Liska and Steinberg                             *)
(* ------------------------------------------------------------------------- *)

(********************************************************)

time real_qelim
 (parse"forall x. -(1) <= x /\\ x <= 1 ==> C * (x - 1) * (4 * x * a * C - x * C - 4 * a * C + C - 2) >= 0");

(********************************************************)

(* ------------------------------------------------------------------------- *)
(* Metal-milling example from Loos and Weispfenning                          *)
(* ------------------------------------------------------------------------- *)

(********************************************************)
time real_qelim (parse"exists x y. 0 < x /\\ y < 0 /\\ x * r - x * t + t = q * x - s * x + s /\\ x * b - x * d + d = a * y - c * y + c");
(********************************************************)

(* ------------------------------------------------------------------------- *)
(* Linear example from Collins and Johnson                                   *)
(* ------------------------------------------------------------------------- *)

(********************************************************)
time real_qelim
 (parse"exists r. 0 < r /\\ r < 1 /\\ 0 < (1 - 3 * r) * (a^2 + b^2) + 2 * a * r /\\ (2 - 3 * r) * (a^2 + b^2) + 4 * a * r - 2 * a - r < 0");
(********************************************************)

(* ------------------------------------------------------------------------- *)
(* Dave Griffioen #4                                                         *)
(* ------------------------------------------------------------------------- *)

(********************************************************)
time real_qelim
 (parse"forall x y. (1 - t) * x <= (1 + t) * y /\\ (1 - t) * y <= (1 + t) * x ==> 0 <= y");
(********************************************************)

(* ------------------------------------------------------------------------- *)
(* Some examples from "Real Quantifier Elimination in practice".             *)
(* ------------------------------------------------------------------------- *)

(********************************************************)
time real_qelim (parse"exists x2. x1^2 + x2^2 <= u1 /\\ x1^2 > u2");

time real_qelim (parse"exists x1 x2. x1^2 + x2^2 <= u1 /\\ x1^2 > u2");
(********************************************************)

time real_qelim
 (parse"forall x1 x2. x1 + x2 <= 2 /\\ x1 <= 1 /\\ x1 >= 0 /\\ x2 >= 0 ==> 3 * (x1 + 3 * x2^2 + 2) <= 8 * (2 * x1 + x2 + 1)");

(* ------------------------------------------------------------------------- *)
(* From Collins & Johnson's "Sign variation..." article.                     *)
(* ------------------------------------------------------------------------- *)

(********************************************************)
time real_qelim (parse"exists r. 0 < r /\\ r < 1 /\\ (1 - 3 * r) * (a^2 + b^2) + 2 * a * r > 0 /\\ (2 - 3 * r) * (a^2 + b^2) + 4 * a * r - 2 * a - r < 0");
(********************************************************)

(* ------------------------------------------------------------------------- *)
(* From "Parallel implementation of CAD" article.                            *)
(* ------------------------------------------------------------------------- *)

time real_qelim (parse"exists x. forall y. x^2 + y^2 > 1 /\\ x * y >= 1");

(* ------------------------------------------------------------------------- *)
(* Other misc examples.                                                      *)
(* ------------------------------------------------------------------------- *)

time real_qelim (parse"forall x y. x^2 + y^2 = 1 ==> 2 * x * y <= 1");

time real_qelim (parse"forall x y. x^2 + y^2 = 1 ==> 2 * x * y < 1");

time real_qelim (parse"forall x y. x * y > 0 <=> x > 0 /\\ y > 0 \\/ x < 0 /\\ y < 0");

time real_qelim (parse"exists x y. x > y /\\ x^2 < y^2");

time real_qelim (parse"forall x y. x < y ==> exists z. x < z /\\ z < y");

time real_qelim (parse"forall x. 0 < x <=> exists y. x * y^2 = 1");

time real_qelim (parse"forall x. 0 <= x <=> exists y. x * y^2 = 1");

time real_qelim (parse"forall x. 0 <= x <=> exists y. x = y^2");

time real_qelim (parse"forall x y. 0 < x /\\ x < y ==> exists z. x < z^2 /\\ z^2 < y");

time real_qelim (parse"forall x y. x < y ==> exists z. x < z^2 /\\ z^2 < y");

time real_qelim (parse"forall x y. x^2 + y^2 = 0 ==> x = 0 /\\ y = 0");

time real_qelim (parse"forall x y z. x^2 + y^2 + z^2 = 0 ==> x = 0 /\\ y = 0 /\\ z = 0");

time real_qelim (parse"forall w x y z. w^2 + x^2 + y^2 + z^2 = 0 ==> w = 0 /\\ x = 0 /\\ y = 0 /\\ z = 0");

time real_qelim (parse"forall a. a^2 = 2 ==> forall x. ~(x^2 + a*x + 1 = 0)");

time real_qelim (parse"forall a. a^2 = 2 ==> forall x. ~(x^2 - a*x + 1 = 0)");

time real_qelim (parse"forall x y. x^2 = 2 /\\ y^2 = 3 ==> (x * y)^2 = 6");

time real_qelim (parse"forall x. exists y. x^2 = y^3");

time real_qelim (parse"forall x. exists y. x^3 = y^2");

time real_qelim
 (parse"forall a b c. (a * x^2 + b * x + c = 0) /\\ (a * y^2 + b * y + c = 0) /\\ ~(x = y) ==> (a * (x + y) + b = 0)");

time real_qelim
 (parse"forall y_1 y_2 y_3 y_4. (y_1 = 2 * y_3) /\\ (y_2 = 2 * y_4) /\\ (y_1 * y_3 = y_2 * y_4) ==> (y_1^2 = y_2^2)");

time real_qelim (parse"forall x. x^2 < 1 <=> x^4 < 1");

(* ------------------------------------------------------------------------- *)
(* Counting roots.                                                           *)
(* ------------------------------------------------------------------------- *)

time real_qelim (parse"exists x. x^3 - x^2 + x - 1 = 0");

time real_qelim
  (parse"exists x y. x^3 - x^2 + x - 1 = 0 /\\ y^3 - y^2 + y - 1 = 0 /\\ ~(x = y)");

time real_qelim (parse"exists x. x^4 + x^2 - 2 = 0");

time real_qelim
  (parse"exists x y. x^4 + x^2 - 2 = 0 /\\ y^4 + y^2 - 2 = 0 /\\ ~(x = y)");

time real_qelim
  (parse"exists x y. x^3 + x^2 - x - 1 = 0 /\\ y^3 + y^2 - y - 1 = 0 /\\ ~(x = y)");

time real_qelim (parse"exists x y z. x^3 + x^2 - x - 1 = 0 /\\ y^3 + y^2 - y - 1 = 0 /\\ z^3 + z^2 - z - 1 = 0 /\\ ~(x = y) /\\ ~(x = z)");

(* ------------------------------------------------------------------------- *)
(* Existence of tangents, so to speak.                                       *)
(* ------------------------------------------------------------------------- *)

time real_qelim
  (parse"forall x y. exists s c. s^2 + c^2 = 1 /\\ s * x + c * y = 0");

(* ------------------------------------------------------------------------- *)
(* Another useful thing (componentwise ==> normwise accuracy etc.)           *)
(* ------------------------------------------------------------------------- *)

time real_qelim (parse"forall x y. (x + y)^2 <= 2 * (x^2 + y^2)");

(* ------------------------------------------------------------------------- *)
(* Some related quantifier elimination problems.                             *)
(* ------------------------------------------------------------------------- *)
(*******************************************)
time real_qelim (parse"forall x y. (x + y)^2 <= c * (x^2 + y^2)");
(*******************************************)
time real_qelim
  (parse"forall c. (forall x y. (x + y)^2 <= c * (x^2 + y^2)) <=> 2 <= c");

(*******************************************)
time real_qelim (parse"forall a b. a * b * c <= a^2 + b^2");
(*******************************************)

time real_qelim
  (parse"forall c. (forall a b. a * b * c <= a^2 + b^2) <=> c^2 <= 4");

(* ------------------------------------------------------------------------- *)
(* Tedious lemmas I once proved manually in HOL.                             *)
(* ------------------------------------------------------------------------- *)

time real_qelim
 (parse"forall a b c. 0 < a /\\ 0 < b /\\ 0 < c ==> 0 < a * b /\\ 0 < a * c /\\ 0 < b * c");

time real_qelim
  (parse"forall a b c. a * b > 0 ==> (c * a < 0 <=> c * b < 0)");

time real_qelim
  (parse"forall a b c. a * b > 0 ==> (a * c < 0 <=> b * c < 0)");

time real_qelim
  (parse"forall a b. a < 0 ==> (a * b > 0 <=> b < 0)");

time real_qelim
  (parse"forall a b c. a * b < 0 /\\ ~(c = 0) ==> (c * a < 0 <=> ~(c * b < 0))");

time real_qelim
  (parse"forall a b. a * b < 0 <=> a > 0 /\\ b < 0 \\/ a < 0 /\\ b > 0");

time real_qelim
  (parse"forall a b. a * b <= 0 <=> a >= 0 /\\ b <= 0 \\/ a <= 0 /\\ b >= 0");

(* ------------------------------------------------------------------------- *)
(* Vaguely connected with reductions for Robinson arithmetic.                *)
(* ------------------------------------------------------------------------- *)

time real_qelim
  (parse"forall a b. ~(a <= b) <=> forall d. d <= b ==> d < a");

time real_qelim
  (parse"forall a b. ~(a <= b) <=> forall d. d <= b ==> ~(d = a)");

time real_qelim
  (parse"forall a b. ~(a < b) <=> forall d. d < b ==> d < a");

(* ------------------------------------------------------------------------- *)
(* Another nice problem.                                                     *)
(* ------------------------------------------------------------------------- *)

time real_qelim
 (parse"forall x y. x^2 + y^2 = 1 ==> (x + y)^2 <= 2");

(* ------------------------------------------------------------------------- *)
(* Some variants / intermediate steps in Cauchy-Schwartz inequality.         *)
(* ------------------------------------------------------------------------- *)

time real_qelim
 (parse"forall x y. 2 * x * y <= x^2 + y^2");

time real_qelim
 (parse"forall a b c d. 2 * a * b * c * d <= a^2 * b^2 + c^2 * d^2");

time real_qelim
 (parse"forall x1 x2 y1 y2. (x1 * y1 + x2 * y2)^2 <= (x1^2 + x2^2) * (y1^2 + y2^2)");

(* ------------------------------------------------------------------------- *)
(* The determinant example works OK here too.                                *)
(* ------------------------------------------------------------------------- *)

(***************************************************)
time real_qelim
 (parse"exists w x y z. (a * w + b * y = 1) /\\ (a * x + b * z = 0) /\\ (c * w + d * y = 0) /\\ (c * x + d * z = 1)");
(****************************************************)

time real_qelim
 (parse"forall [a,b,c,d]. (exists w x y z. (a * w + b * y = 1) /\\ (a * x + b * z = 0) /\\ (c * w + d * y = 0) /\\ (c * x + d * z = 1)) <=> ~(a * d = b * c)");

*)

end;
end;
open REAL;