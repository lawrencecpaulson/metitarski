(* ========================================================================= *)
(* Relation between FOL and propositonal logic; Herbrand theorem.            *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

(* ------------------------------------------------------------------------- *)
(* We want to generalize a formula before negating and refuting.             *)
(* ------------------------------------------------------------------------- *)

fun generalize fm = itlist (fn x => fn p => Forall(x,p)) (fv fm) fm;

(* ------------------------------------------------------------------------- *)
(* Propositional valuation.                                                  *)
(* ------------------------------------------------------------------------- *)

fun pholds d fm = eval fm (fn p => d(Atom p));

(* ------------------------------------------------------------------------- *)
(* Characteristic function of Herbrand interpretation for p.                 *)
(* ------------------------------------------------------------------------- *)

fun herbdom funcs tm =
  case tm of
    Var _ => false
  | Fn(f,a) => mem (f,length a) funcs andalso forall (herbdom funcs) a;

(* ------------------------------------------------------------------------- *)
(* Get the constants for Herbrand base, adding nullary one if necessary.     *)
(* ------------------------------------------------------------------------- *)

fun herbfuns fm =
    let val (cns,fns) = partition (fn (_,ar) => ar = 0) (functions fm) in
	if cns = [] then ([("c",0)],fns) else (cns,fns) end;

(* ------------------------------------------------------------------------- *)
(* Enumeration of ground terms and m-tuples, ordered by total fns.           *)
(* ------------------------------------------------------------------------- *)

fun groundterms cntms funcs n =
  if n = 0 then cntms else
  itlist (fn (f,m) => (curry op @)
                (map (fn args => Fn(f,args))
                     (groundtuples cntms funcs (n - 1) m)))
         funcs []

and groundtuples cntms funcs n m =
  if m = 0 then if n = 0 then [[]] else [] else
  itlist (fn k => (curry op @)
                (allpairs (fn h => fn t => h::t)
                          (groundterms cntms funcs k)
                          (groundtuples cntms funcs (n - k) (m - 1))))
         (0 upto n) [];

(* ------------------------------------------------------------------------- *)
(* Iterate modifier "mfn" over ground terms till "tfn" fails.                *)
(* ------------------------------------------------------------------------- *)

fun herbloop mfn tfn fl0 cntms funcs fvs n fl tried tuples =
  (writeln (Int.toString(length tried)^" ground instances tried; "^
               Int.toString(length fl)^" items in list");
  case tuples of
    [] => let val newtups = groundtuples cntms funcs n (length fvs) in
              herbloop mfn tfn fl0 cntms funcs fvs (n + 1) fl tried newtups end
  | tup::tups =>
          let val fl' = mfn fl0 (formsubst(instantiate fvs tup)) fl in
          if not(tfn fl') then tup::tried else
          herbloop mfn tfn fl0 cntms funcs fvs n fl' (tup::tried) tups end);

(* ------------------------------------------------------------------------- *)
(* Hence a simple Gilmore-type procedure.                                    *)
(* ------------------------------------------------------------------------- *)

val gilmore_loop =
  let fun mfn djs0 ifn djs =
	  filter (non contradictory) (distrib (smap2 (smap2 ifn) djs0) djs) 
  in herbloop mfn (fn djs => djs <> []) end;

fun gilmore fm =
    let val sfm = skolemize(Not(generalize fm))
	val fvs = fv sfm 
	val (consts,funcs) = herbfuns sfm
	val cntms = smap2 (fn (c,_) => Fn(c,[])) consts in
	length(gilmore_loop (simpdnf sfm) cntms funcs fvs 0 [[]] [] []) end;

(* ------------------------------------------------------------------------- *)
(* First example and a little tracing.                                       *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* The Davis-Putnam procedure for first order logic.                         *)
(* ------------------------------------------------------------------------- *)

fun clausal fm = smap2 (smap2 negate) (simpdnf(nnf(Not fm)));

fun dp_mfn cjs0 ifn cjs = (smap2 (smap2 ifn) cjs0) union cjs;

val dp_loop = herbloop dp_mfn dpll;

fun davisputnam fm =
    let val sfm = skolemize(Not(generalize fm)) 
    in if sfm = False then 0
       else if sfm = True then failwith "davisputnam" 
       else let val fvs = fv sfm
		val (consts,funcs) = herbfuns sfm
		val cntms = smap2 (fn (c,_) => Fn(c,[])) consts 
	    in length(dp_loop (clausal sfm) cntms funcs fvs 0 [] [] [])
	    end 
    end;

(* ------------------------------------------------------------------------- *)
(* Show how much better than the Gilmore procedure this can be.              *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* Show the sensitivity to order: try also with variant suggested.           *)
(* ------------------------------------------------------------------------- *)

fun herbloop' mfn tfn fl0 cntms funcs fvs n fl tried tuples =
  (writeln(Int.toString(length tried)^" ground instances tried; "^
               Int.toString(length fl)^" items in list");

  case tuples of
    [] => let val newtups = rev(groundtuples cntms funcs n (length fvs)) in
          herbloop' mfn tfn fl0 cntms funcs fvs (n + 1) fl tried newtups end
  | tup::tups =>
          let val fl' = mfn fl0 (formsubst(instantiate fvs tup)) fl in
          if not(tfn fl') then tup::tried else
          herbloop' mfn tfn fl0 cntms funcs fvs n fl' (tup::tried) tups end);

val dp_loop' =
  herbloop' (fn cjs0 => fn ifn => fn cjs => (smap2 (smap2 ifn) cjs0) union cjs) 
	    dpll;

fun davisputnam' fm =
  let val sfm = skolemize(Not(generalize fm)) 
  in if sfm = False then 0
     else if sfm = True then failwith "davisputnam" 
     else let val fvs = fv sfm 
	      val (consts,funcs) = herbfuns sfm
	      val cntms = smap2 (fn (c,_) => Fn(c,[])) consts 
	  in length(dp_loop' (clausal sfm) cntms funcs fvs 0 [] [] [])
	  end
  end;

(* ------------------------------------------------------------------------- *)
(* Try to cut out useless instantiations in final result.                    *)
(* ------------------------------------------------------------------------- *)

fun dp_refine cjs0 fvs dunno need =
  case dunno of
    [] => need
  | cl::dknow =>
      let val mfn = dp_mfn cjs0 o formsubst o instantiate fvs 
	  val need' =
	      if dpll(itlist mfn (need @ dknow) []) then cl::need else need 
      in dp_refine cjs0 fvs dknow need' end;

fun dp_refine_loop cjs0 cntms funcs fvs n cjs tried tuples =
  let val tups = dp_loop cjs0 cntms funcs fvs n cjs tried tuples in
  dp_refine cjs0 fvs tups [] end;

(* ------------------------------------------------------------------------- *)
(* Show how few of the instances we really need. Hence unification!          *)
(* ------------------------------------------------------------------------- *)

fun davisputnam'' fm =
  let val sfm = skolemize(Not(generalize fm)) 
  in if sfm = False then 0
     else if sfm = True then failwith "davisputnam" 
     else let val fvs = fv sfm 
	      val (consts,funcs) = herbfuns sfm
	      val cntms = smap2 (fn (c,_) => Fn(c,[])) consts 
	  in length(dp_refine_loop (clausal sfm) cntms funcs fvs 0 [] [] [])
	  end
  end;

