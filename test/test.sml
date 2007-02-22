val () = app load ["Portable", "Problem", "Meson", "Metis"];

infixr |-> ::> @> oo;

val () = installPP Term.pp_term;
val () = installPP Term.pp_formula;
val () = installPP Subst.pp_subst;
val () = installPP Thm.pp_thm;
val () = installPP Clause.pp_clause;
val () = installPP Clause.pp_rewrs;
val () = installPP Clauseset.pp_clauseset;
val () = installPP Support.pp_sos;
val () = installPP Resolution.pp_resolution;
val () = quotation := true;

val () = Useful.trace_level := 0;

val old_quietdec = !quietdec;
val () = quietdec := true;

open Useful Term Canon Thm Problem Meter Solver Meson Resolution Metis;
val () = quietdec := old_quietdec;

val time = Portable.time;

(* ------------------------------------------------------------------------- *)
(* Helper functions.                                                         *)
(* ------------------------------------------------------------------------- *)

fun SAY s =
  print
  ("-------------------------------------" ^
   "-------------------------------------\n" ^ s ^ "\n\n");

fun printval p x = (print (PP.pp_to_string 79 p x ^ "\n\n"); x);

fun quick_prove slv goal =
  let
    val {thms,hyps} = Thm.clauses goal
    val solv = initialize slv
  in
    (printval (pp_map Option.isSome pp_bool) o (time o try) refute)
    (solv {limit = unlimited, thms = thms, hyps = hyps})
  end;

val meson_prove =
    quick_prove (Solver.apply_sos_filter Solver.all_negative meson);
val resolution_prove = quick_prove resolution;
val metis_prove = quick_prove metis;

fun quick_solve slv n ruls =
  printval (pp_list (pp_list pp_thm)) o
  (time o try)
  (solve
   (initialize slv {limit = unlimited, thms = axiomatize ruls, hyps = []}) n);

val meson_solve = quick_solve meson 1;
val prolog_solve = quick_solve prolog 1;
val resolution_solve = quick_solve resolution 1;
val metis_solve = quick_solve metis 1;

val pfm  = printval pp_formula;
val pfms = printval (pp_list pp_formula);

(* ------------------------------------------------------------------------- *)
val () = SAY "Problems for provers";
(* ------------------------------------------------------------------------- *)

(* Non-equality *)

val p59 = pfm (parse_formula `(!x. P x <=> ~P (f x)) ==> ?x. P x /\ ~P (f x)`);

val p39 = pfm (parse_formula `~?x. !y. P y x <=> ~P y y`);

(* Equality *)

val p48 = (pfm o parse_formula)
  `(a = b \/ c = d) /\ (a = c \/ b = d) ==> a = d \/ b = c`;

val cong = (pfm o parse_formula)
  `(!x. f (f (f (f (f x)))) = x) /\ (!x. f (f (f x)) = x) ==> !x. f x = x`;

(* Impossible problems to test failure modes *)

val square = (pfm o parse_formula)
  `sq 0 should_be_zero_here /\
   (!x. sq x x ==> sq 0 (s x)) /\ (!x y. sq x y ==> sq (s x) y) ==>
   sq 0 (s (s (s (s (s (s (s (s (s (s (s (s 0))))))))))))`;

(* ------------------------------------------------------------------------- *)
val () = SAY "Problems for solvers";
(* ------------------------------------------------------------------------- *)

val fib_rules = (pfm o parse_formula)
  `(!x. x + 0 = x) /\ (!x y z. x + y = z ==> x + suc y = suc z) /\
   fib 0 = 0 /\ fib (suc 0) = suc 0 /\
   (!x y z w.
      fib x = y /\ fib (suc x) = z /\ y + z = w ==> fib (suc (suc x)) = w)`;

val fib_query = pfms [parse_formula `fib x = suc (suc y)`];

val agatha_rules = (pfm o parse_formula)
  `lives agatha /\ lives butler /\ lives charles /\
   (killed agatha agatha \/ killed butler agatha \/ killed charles agatha) /\
   (!x y. killed x y ==> hates x y /\ ~richer x y) /\
   (!x. hates agatha x ==> ~hates charles x) /\
   hates agatha agatha /\ hates agatha charles /\
   (!x. lives x /\ ~richer x agatha ==> hates butler x) /\
   (!x. hates agatha x ==> hates butler x) /\
   (!x. ~hates x agatha \/ ~hates x butler \/ ~hates x charles)`;

val agatha_query1 = pfms [parse_formula `killed x agatha`];
val agatha_query2 = pfms [parse_formula `~killed x agatha`];
val agatha_query3 = pfms (map parse_formula [`killed x agatha`, `lives x`]);

val subset_rules = (pfm o parse_formula)
  `subset nil nil /\
   (!v x y. subset x y ==> subset (v :: x) (v :: y)) /\
   (!v x y. subset x y ==> subset x        (v :: y))`;

val subset_query1 = pfms [parse_formula `subset x (0 :: 1 :: 2 :: nil)`];
val subset_query2 = pfms [parse_formula `subset (0 :: 1 :: 2 :: nil) x`];

val matchorder_rules = (pfm o parse_formula)
  `p 0 3 /\
   (!x. p x 4) /\
   (!x. p x 3 ==> p (s (s (s x))) 3) /\
   (!x. p (s x) 3 ==> p x 3)`;

val matchorder_query = pfms [parse_formula `p (s 0) 3`];

val ackermann_rules = (pfm o parse_formula)
  `(!x. ack 0 x = s x) /\
   (!x y. ack x (s 0) = y ==> ack (s x) 0 = y) /\
   (!x y z. ack (s x) y = w /\ ack x w = z ==> ack (s x) (s y) = z)`;

val ackermann_query = pfms [parse_formula `ack (s (s (s 0))) 0 = x`];

(* ------------------------------------------------------------------------- *)
(* Debugging Central.                                                        *)
(* ------------------------------------------------------------------------- *)

(*
val () = Useful.trace_level := 4;
val () = Clause.show_constraint := true;

local
  open Resolution;
  val to_parm = Termorder.update_precision I Termorder.defaults;
  val cl_parm = {term_order = true, literal_order = true,
                 order_stickiness = 0, termorder_parm = to_parm};
in
  val tres_prove = (quick_prove o resolution')
    ("tres",
     {clause_parm = cl_parm,
      set_parm    = Clauseset.defaults,
      sos_parm    = Support.defaults});
end;

val prob = parse_formula `
  (!x. x = x) /\ (!x y z v. x + y <= z + v \/ ~(x <= z) \/ ~(y <= v)) /\
  (!x. x + 0 = x) /\ (!x. x + ~x = 0) /\
  (!x y z. x + (y + z) = x + y + z) ==>
  ~d <= 0 /\ c + d <= i /\ ~(c <= i) ==> F`;
val prob = parse_formula (get std "P21");
val prob = parse_formula (get std "ROB002-1");
val prob = parse_formula (get std "KLEIN_GROUP_COMMUTATIVE");
val prob = parse_formula (get hol "pred_set_1");

(*
(cnf o Not o generalize) prob;
stop;
*)

tres_prove prob;
stop;

val SOME th = meson_prove prob;
print (proof_to_string' 70 (proof th));

stop;
*)

(* ------------------------------------------------------------------------- *)
val () = SAY "Meson prover";
(* ------------------------------------------------------------------------- *)

val meson_prove_p59 = meson_prove p59;
val meson_prove_p39 = meson_prove p39;

val meson_prove_p48  = meson_prove p48;
val meson_prove_cong = meson_prove cong;

val meson_prove_square = meson_prove square;

(* ------------------------------------------------------------------------- *)
val () = SAY "Meson solver";
(* ------------------------------------------------------------------------- *)

val meson_solve_fib = meson_solve fib_rules fib_query;

val meson_solve_agatha1 = meson_solve agatha_rules agatha_query1;
val meson_solve_agatha2 = meson_solve agatha_rules agatha_query2;
val meson_solve_agatha3 = meson_solve agatha_rules agatha_query3;

val meson_solve_subset1 = meson_solve subset_rules subset_query1;
val meson_solve_subset2 = meson_solve subset_rules subset_query2;

val meson_solve_matchorder = meson_solve matchorder_rules matchorder_query;

val meson_solve_ackermann = meson_solve ackermann_rules ackermann_query;

(* ------------------------------------------------------------------------- *)
val () = SAY "Prolog solver";
(* ------------------------------------------------------------------------- *)

val prolog_solve_subset1 = prolog_solve subset_rules subset_query1;
val prolog_solve_subset2 = prolog_solve subset_rules subset_query2;

val prolog_solve_matchorder = prolog_solve matchorder_rules matchorder_query;

(* ------------------------------------------------------------------------- *)
val () = SAY "Resolution prover";
(* ------------------------------------------------------------------------- *)

val resolution_prove_p59 = resolution_prove p59;
val resolution_prove_p39 = resolution_prove p39;

val resolution_prove_p48  = resolution_prove p48;
val resolution_prove_cong = resolution_prove cong;

(* It would appear that resolution can't detect that this is unprovable
val resolution_prove_square = resolution_prove square; *)

(* Printing proofs
load "Problem";
val p21 = parse_formula (Problem.get Problem.std "P21");
val p21_cnf = cnf (Not (generalize p21));
val SOME th = resolution_prove p21;
print (proof_to_string' 70 (proof th));
*)

(* ------------------------------------------------------------------------- *)
val () = SAY "Metis prover";
(* ------------------------------------------------------------------------- *)

val metis_prove_p59 = metis_prove p59;
val metis_prove_p39 = metis_prove p39;

val metis_prove_p48  = metis_prove p48;
val metis_prove_cong = metis_prove cong;

(* Poor delta is terribly slow at giving up on impossible problems
   and in any case resolution can't detect that this is unprovable.
val metis_prove_square = metis_prove square; *)
