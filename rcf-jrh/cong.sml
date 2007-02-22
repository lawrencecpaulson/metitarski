(* ========================================================================= *)
(* Simple congruence closure.                                                *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

(* ------------------------------------------------------------------------- *)
(* Test whether subterms are congruent under an equivalence.                 *)
(* ------------------------------------------------------------------------- *)

fun congruent eqv (Fn(f,a1),Fn(g,a2)) =
    f = g andalso forall2 (fn s => fn t => canonize tlt eqv s = canonize tlt eqv t) a1 a2
  | congruent _ _ = false;

(* ------------------------------------------------------------------------- *)
(* Merging of terms, with congruence closure.                                *)
(* ------------------------------------------------------------------------- *)

fun emerge (s,t) (eqv,pfn) =
    let val s' = canonize tlt eqv s 
	val t' = canonize tlt eqv t 
    in if s' = t' then (eqv,pfn) else
       let val sp = tryapplyl tlt pfn s' 
	   val tp = tryapplyl tlt pfn t'
	   val eqv' = equate tlt (s,t) eqv
	   val st' = canonize tlt eqv' s'
	   val pfn' = ((st' |-> (sp union tp)) tlt) pfn in
	   itlist (fn (u,v) => fn (eqv,pfn) =>
				  if congruent eqv (u,v) 
				  then emerge (u,v) (eqv,pfn)
				  else (eqv,pfn))
		  (allpairs (fn u => fn v => (u,v)) sp tp) (eqv',pfn')
       end
    end;
    
(* ------------------------------------------------------------------------- *)
(* Useful auxiliary functions.                                               *)
(* ------------------------------------------------------------------------- *)

fun subterms tm acc =
  case tm of
    Var x => tm::acc
  | Fn(f,args) => tm::(itlist subterms args acc);

fun successors (Fn(f,args)) = setify2 args 
  | successors _ = [];

(* ------------------------------------------------------------------------- *)
(* Satisfiability of conjunction of ground equations and inequations.        *)
(* ------------------------------------------------------------------------- *)

fun ccsatisfiable fms =
    let val (pos,neg) = partition positive fms
	val eqps = map dest_eq pos 
	val eqns = map (dest_eq o negate) neg 
	val lrs = map fst eqps @ map snd eqps @ map fst eqns @ map snd eqns
	val tms = setify2 (itlist subterms lrs [])
	val pfn = itlist
		      (fn x => itlist (fn y => fn f => 
				((y |-> (x ins (tryapplyl tlt f y))) tlt) f)
				      (successors x)) tms undefined
	val (eqv,_) = itlist emerge eqps (unequal,pfn) in
	forall (fn (l,r) => canonize tlt eqv l <> canonize tlt eqv r) eqns end;

(* ------------------------------------------------------------------------- *)
(* Convert uninterpreted predicates into functions.                          *)
(* ------------------------------------------------------------------------- *)

fun atomize fm =
  let val preds = predicates fm 
      val funs = functions fm
      val n = Int 1 +/ itlist (max_varindex "P" o fst) funs (Int 0)
      val preds' = map (fn i => "P_"^string_of_num i)
                   (n --- (n+/Int(IntInf.fromInt(length preds))))
      val alist = zip preds (butlast preds') 
      val tr = Fn(last preds',[])
      fun equalize(at as R(p,args)) =
	  if p = "=" andalso length args = 2 then Atom at else
	  Atom(R("=",[Fn(assoc (p,length args) alist,args), tr])) 
  in onatoms equalize fm end;

(* ------------------------------------------------------------------------- *)
(* Validity checking a universal formula (this theory is trivially convex).  *)
(* ------------------------------------------------------------------------- *)

fun ccvalid fm =
    let val fms = simpdnf(askolemize(Not(generalize(atomize fm)))) in
	not (exists ccsatisfiable fms) end;

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

