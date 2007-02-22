(* ========================================================================= *)
(* The Davis-Putnam and Davis-Putnam-Loveland-Logemann procedures.           *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

fun clausal fm = defcnfs false fm;

(* ------------------------------------------------------------------------- *)
(* Examples of clausal form.                                                 *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* The DP procedure.                                                         *)
(* ------------------------------------------------------------------------- *)

fun one_literal_rule clauses =
    let val ucl = hd (find (fn cl => length cl = 1) clauses)
	val ucl' = negate ucl
	val clauses1 = filter (fn cl => not (mem ucl cl)) clauses in
	smap2 (fn cl => cl \\ [ucl']) clauses1 end;

fun affirmative_negative_rule clauses =
    let val literals = itlist (curry op union) clauses []
	val (neglits,poslits) = partition negative literals
	val neglits' = smap2 negate neglits
	val common = poslits inter neglits'
	val pos_only_lits = poslits \\ common
	val neg_only_lits = neglits' \\ common
	val elim = pos_only_lits union (smap2 negate neg_only_lits) 
    in if null elim then failwith "affirmative_negative_rule" 
       else filter (fn cl => (null (cl inter elim))) clauses end;

fun find_blowup cls l =
    let val m = length(filter (fn c => mem l c) cls)
	val n = length(filter (fn c => mem (negate l) c) cls) 
    in  (m * n - m - n,l) end;

fun resolution_rule clauses =
    let val pvs = filter positive (itlist (curry op union) clauses [])
	val lblows = map (find_blowup clauses) pvs
	val p = assoc (end_itlist min (map fst lblows)) lblows
	val p' = negate p
	val (pos,notpos) = partition (fn c => mem p c) clauses
	val (neg,none) = partition (fn c => mem p' c) notpos
	val pos' = smap2 (filter (fn l => l <> p)) pos
	val neg' = smap2 (filter (fn l => l <> p')) neg
	val res0 = allpairs (curry op union) pos' neg' 
    in none union (filter (non contradictory) res0) end;

(* ------------------------------------------------------------------------- *)
(* Overall procedure.                                                        *)
(* ------------------------------------------------------------------------- *)

fun dp clauses =
    if null clauses then true
    else if mem [] clauses then false 
    else
	((dp(one_literal_rule clauses))
	 handle Failure _ => 
		((dp(affirmative_negative_rule clauses))
		 handle  Failure _ =>
			 dp(resolution_rule clauses)));

(* ------------------------------------------------------------------------- *)
(* Davis-Putnam satisfiability tester and tautology checker.                 *)
(* ------------------------------------------------------------------------- *)

fun dpsat fm = dp(clausal fm);

fun dptaut fm = not(dpsat(Not fm));

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* The same thing but with the DPLL procedure.                               *)
(* ------------------------------------------------------------------------- *)

fun find_count cls l =
  let val m = length(filter (fn c => mem l c) cls)
      val n = length(filter (fn c => mem (negate l) c) cls) 
  in (m + n,l) end;

fun dpll clauses =
    if null clauses then true
    else if mem [] clauses then false else
    ((dpll(one_literal_rule clauses))
     handle Failure _ => 
	   ((dpll(affirmative_negative_rule clauses))
	    handle Failure _ =>
		   let val pvs = filter positive 
					(itlist (curry op union) clauses [])
		       val lcounts = map (find_count clauses) pvs
		       val p = assoc (end_itlist max (map fst lcounts)) lcounts 
		   in dpll ([p] ins clauses) orelse
		      dpll ([negate p] ins clauses) 
		   end ));
	    
fun dpllsat fm = dpll(clausal fm);

fun dplltaut fm = not(dpllsat(Not fm));

(* ------------------------------------------------------------------------- *)
(* The same example.                                                         *)
(* ------------------------------------------------------------------------- *)

dplltaut(prime 11);
