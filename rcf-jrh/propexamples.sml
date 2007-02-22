(* ========================================================================= *)
(* Some propositional formulas to test, and functions to generate classes.   *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

(* ------------------------------------------------------------------------- *)
(* Generate assertion equivalent to R(s,t) <= n for the Ramsey number R(s,t) *)
(* ------------------------------------------------------------------------- *)

fun var l =
  case l of
    [m,n] => Atom(P("p_"^(Int.toString m)^"_"^(Int.toString n)))
  | _ => failwith "var: expected 2-element list";

fun ramsey s t n =
  let val vertices = 1 upto n 
      val yesgrps = map (allsets 2) (allsets s vertices)
      val nogrps = map (allsets 2) (allsets t vertices) 
  in Or(list_disj (map (list_conj o map var) yesgrps),
	list_disj (map (list_conj o map (fn p => Not(var p))) nogrps)) end;

(* ------------------------------------------------------------------------- *)
(* Some currently tractable examples.                                        *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* Half adder.                                                               *)
(* ------------------------------------------------------------------------- *)

fun halfsum x y = Iff(x,Not y);

fun halfcarry x y = And(x,y);

fun ha x y s c = And(Iff(s,halfsum x y),Iff(c,halfcarry x y));

(* ------------------------------------------------------------------------- *)
(* Full adder.                                                               *)
(* ------------------------------------------------------------------------- *)

fun carry x y z = Or(And(x,y),And(Or(x,y),z));

fun sum x y z = halfsum (halfsum x y) z;

fun fa x y z s c = And(Iff(s,sum x y z),Iff(c,carry x y z));

(* ------------------------------------------------------------------------- *)
(* Useful idiom.                                                             *)
(* ------------------------------------------------------------------------- *)

fun conjoin f l = list_conj (map f l);

(* ------------------------------------------------------------------------- *)
(* n-bit ripple carry adder with carry c(0) propagated in and c(n) out.      *)
(* ------------------------------------------------------------------------- *)

fun ripplecarry x y c out n =
  conjoin (fn i => fa (x i) (y i) (c i) (out i) (c(i + 1)))
          (0 upto (n - 1));

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

fun mk_index s i = Atom(P(s^"_"^(Int.toString i)));

(* ------------------------------------------------------------------------- *)
(* Special case with 0 instead of c(0).                                      *)
(* ------------------------------------------------------------------------- *)

fun ripplecarry0 x y c out n =
  psimplify
   (ripplecarry x y (fn i => if i = 0 then False else c i) out n);

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* Carry-select adder                                                        *)
(* ------------------------------------------------------------------------- *)

fun ripplecarry1 x y c out n =
  psimplify
   (ripplecarry x y (fn i => if i = 0 then True else c i) out n);

fun mux sel in0 in1 = Or(And(Not sel,in0),And(sel,in1));

fun offset n x i = x(n + i);

fun carryselect x y c0 c1 s0 s1 c s n k =
  let val k' = min n k
      val fm =
	  And(And(ripplecarry0 x y c0 s0 k',ripplecarry1 x y c1 s1 k'),
              And(Iff(c k',mux (c 0) (c0 k') (c1 k')),
		  conjoin (fn i => Iff(s i,mux (c 0) (s0 i) (s1 i)))
			  (0 upto (k' - 1)))) 
  in if k' < k then fm else
     And(fm,carryselect
		(offset k x) (offset k y) (offset k c0) (offset k c1)
		(offset k s0) (offset k s1) (offset k c) (offset k s)
		(n - k) k) end;

(* ------------------------------------------------------------------------- *)
(* Equivalence problems for carry-select vs ripple carry adders.             *)
(* ------------------------------------------------------------------------- *)

fun mk_adder_test n k =
  let val [x, y, c, s, c0, s0, c1, s1, c2, s2] = map mk_index
      ["x", "y", "c", "s", "c0", "s0", "c1", "s1", "c2", "s2"] in
  Imp(And(And(carryselect x y c0 c1 s0 s1 c s n k,Not(c 0)),
          ripplecarry0 x y c2 s2 n),
      And(Iff(c n,c2 n),
          conjoin (fn i => Iff(s i,s2 i)) (0 upto (n - 1)))) end;

(* ------------------------------------------------------------------------- *)
(* Ripple carry stage that separates off the final result.                   *)
(*                                                                           *)
(*       UUUUUUUUUUUUUUUUUUUU  (u)                                           *)
(*    +  VVVVVVVVVVVVVVVVVVVV  (v)                                           *)
(*                                                                           *)
(*    = WWWWWWWWWWWWWWWWWWWW   (w)                                           *)
(*    +                     Z  (z)                                           *)
(* ------------------------------------------------------------------------- *)

fun rippleshift u v c z w n =
  ripplecarry0 u v (fn i => if i = n then w(n - 1) else c(i + 1))
                   (fn i => if i = 0 then z else w(i - 1)) n;

(* ------------------------------------------------------------------------- *)
(* Naive multiplier based on repeated ripple carry.                          *)
(* ------------------------------------------------------------------------- *)

fun mult_rip x u v out n =
  if n = 1 then And(Iff(out 0,x 0 0),Not(out 1)) else
  psimplify
   (And(Iff(out 0,x 0 0),
        And(rippleshift
               (fn i => if i = n - 1 then False else x 0 (i + 1))
               (x 1) (v 2) (out 1) (u 2) n,
            if n = 2 then And(Iff(out 2,u 2 0),Iff(out 3,u 2 1)) else
            conjoin (fn k => rippleshift (u k) (x k) (v(k + 1)) (out k)
                                (if k = n - 1 then fn i => out(n + i)
                                 else u(k + 1)) n) (2 upto (n - 1)))));

(* ------------------------------------------------------------------------- *)
(* One stage in a sequential multiplier based on CSAs.                       *)
(*                                                                           *)
(*        UUUUUUUUUUUUUUU         (u)                                        *)
(*        VVVVVVVVVVVVVVV         (v)                                        *)
(*       XXXXXXXXXXXXXXX          (x)                                        *)
(*     ------------------------------------------------                      *)
(*       WWWWWWWWWWWWWWW          (w)                                        *)
(*       YYYYYYYYYYYYYYY          (y)                                        *)
(*                      Z         (z)                                        *)
(* ------------------------------------------------------------------------- *)

fun csastage u v x z w y n =
  And(ha (u 0) (v 0) z (w 0),
      And(conjoin (fn i => fa (u(i + 1)) (v(i + 1)) (x i)
                               (y i) (w(i + 1))) (0 upto (n - 2)),
          Iff(y(n - 1),x(n - 1))));

(* ------------------------------------------------------------------------- *)
(* CSA-based multiplier only using ripple carry for last iteration.          *)
(* ------------------------------------------------------------------------- *)

fun csa_init x u v out n =
  And(Iff(out 0,x 0 0),
      And(ha (x 0 1) (x 1 0) (out 1) (u 3 0),
          And(conjoin (fn i => fa (x 0 (i + 2)) (x 1 (i + 1)) (x 2 i)
                                   (v 3 i) (u 3 (i + 1)))
                      (0 upto (n - 3)),
              And(ha (x 1 (n - 1)) (x 2 (n - 2))
                     (v 3 (n - 2)) (u 3 (n - 1)),
                  Iff(v 3 (n - 1),x 2 (n - 1))))));

fun mult_csa x u v out n =
  And(csa_init x u v out n,
      And(conjoin (fn i => csastage (u i) (v i) (x i)
                                 (out(i - 1)) (u(i + 1)) (v(i + 1)) n)
                  (3 upto (n - 1)),
          rippleshift (u n) (v n) (v(n + 1))
                      (out(n - 1)) (fn i => out(n + i)) n));

(* ------------------------------------------------------------------------- *)
(* Equivalence for ripple vs CSA sequential multipler.                       *)
(* ------------------------------------------------------------------------- *)

fun mk_index2 x i j =
  Atom(P(x^"_"^(Int.toString i)^"_"^(Int.toString j)));

fun mk_mult_test n =
    let val [x, y, out, out'] = map mk_index ["x", "y", "**", "p"]
	fun m i j = And(x i,y j)
	val [u, v, u', v'] = map mk_index2 ["u", "v", "w", "z"] 
    in Imp(And(mult_rip m u v out n,
               mult_csa m u' v' out' n),
	   conjoin (fn i => Iff(out i,out' i)) (0 upto (n - 1))) end;

(* ------------------------------------------------------------------------- *)
(* Primality examples (using CSAs since they are slightly shorter).          *)
(* For large examples, should use "num" instead of "int" in these functions. *)
(* ------------------------------------------------------------------------- *)

fun bitlength x = if x = 0 then 0 else 1 + bitlength (x div 2);

fun bit n x = if n = 0 then x mod 2 = 1 else bit (n - 1) (x div 2);

fun congruent_to x m n =
    conjoin (fn i => if bit i m then x i else Not(x i))
            (0 upto (n - 1));

fun prime p =
    let val [x, y, out] = map mk_index ["x", "y", "out"]
	fun m i j = And(x i,y j)
	val [u, v] = map mk_index2 ["u", "v"]
	val n = bitlength p 
    in Not(And(mult_rip m u v out (n - 1),
	       congruent_to out p (max n (2 * n - 2)))) end;
