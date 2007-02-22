(* ========================================================================= *)
(* Definitional CNF.                                                         *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

(* ------------------------------------------------------------------------- *)
(* Variant of NNF without splitting equivalences.                            *)
(* ------------------------------------------------------------------------- *)

fun nenf fm =
  case fm of
    Not(Not p) => nenf p
  | Not(And(p,q)) => Or(nenf(Not p),nenf(Not q))
  | Not(Or(p,q)) => And(nenf(Not p),nenf(Not q))
  | Not(Imp(p,q)) => And(nenf p,nenf(Not q))
  | Not(Iff(p,q)) => Iff(nenf p,nenf(Not q))
  | And(p,q) => And(nenf p,nenf q)
  | Or(p,q) => Or(nenf p,nenf q)
  | Imp(p,q) => Or(nenf(Not p),nenf q)
  | Iff(p,q) => Iff(nenf p,nenf q)
  | _ => fm;

(* ------------------------------------------------------------------------- *)
(* Make a stylized variable and update the index.                            *)
(* ------------------------------------------------------------------------- *)

fun mkprop n = (Atom(P("p_"^(string_of_num n))),n +/ Int 1);

(* ------------------------------------------------------------------------- *)
(* Make n large enough that "v_m" won't clash with s for any m >= n          *)
(* ------------------------------------------------------------------------- *)

fun max_varindex pfx s n =
    let val m = size pfx
	val l = size s in
	if l <= m orelse (substring(s,0,m)) <> pfx then n else
	let val s' = substring(s,m,l - m) in
	    if (Int.fromString s' <> NONE) 
	    then max_num n (num_of_string s')
	    else n
	end
    end;
    
(* ------------------------------------------------------------------------- *)
(* Basic definitional CNF procedure.                                         *)
(* ------------------------------------------------------------------------- *)

fun maincnf (trip as (fm,defs,n)) =
    case fm of
	And(p,q) => defstep (fn (p,q) => And(p,q)) (p,q) trip
      | Or(p,q) => defstep (fn (p,q) => Or(p,q)) (p,q) trip
      | Iff(p,q) => defstep (fn (p,q) => Iff(p,q)) (p,q) trip
      | _ => trip
and defstep opr (p,q) (fm,defs,n) =
    let val (fm1,defs1,n1) = maincnf (p,defs,n)
	val (fm2,defs2,n2) = maincnf (q,defs1,n1)
	val fm' = opr(fm1,fm2) 
    in  ((fst(apply prflt defs2 fm'),defs2,n2) 
	 handle Failure _ =>
		let val (v,n3) = mkprop n2 
		in (v,((fm'|->(v,Iff(v,fm'))) prflt) defs2,n3) end) 
    end;
    
fun defcnf fm =
  let val fm' = nenf(psimplify fm)
      val  n = Int 1 +/ overatoms (max_varindex "p_" o pname) fm' (Int 0)
      val  (fm'',defs,_) = maincnf (fm',undefined,n)
      val deflist = map (snd o snd) (funset defs)
      val subcnfs = itlist ((curry op @) o simpcnf) deflist (simpcnf fm'') 
  in list_conj (map list_disj (setify2 subcnfs)) end;

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* Version tweaked to exploit initial structure.                             *)
(* ------------------------------------------------------------------------- *)

fun subcnf sfn opr (p,q) (fm,defs,n) =
  let val (fm1,defs1,n1) = sfn(p,defs,n)
      val (fm2,defs2,n2) = sfn(q,defs1,n1) in (opr(fm1,fm2),defs2,n2) end;

fun orcnf (trip as (fm,defs,n)) =
  case fm of
    Or(p,q) => subcnf orcnf (fn (p,q) => Or(p,q)) (p,q) trip
  | _ => maincnf trip;

fun andcnf (trip as (fm,defs,n)) =
  case fm of
    And(p,q) => subcnf andcnf (fn (p,q) => And(p,q)) (p,q) trip
  | _ => orcnf trip;

fun defcnfs fm =
    let val fm' = nenf(psimplify fm)
	val n = Int 1 +/ overatoms (max_varindex "p_" o pname) fm' (Int 0)
	val (fm'',defs,_) = andcnf (fm',undefined,n)
	val deflist = map (snd o snd) (funset defs) 
    in setify2 (itlist ((curry op @) o simpcnf) deflist (simpcnf fm'')) end;
    
fun defcnf fm = list_conj (map list_disj (defcnfs fm));

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* Version using only implication where possible.                            *)
(* ------------------------------------------------------------------------- *)

fun defstep pos sfn opr (p,q) (fm,defs,n) =
    let val (fm1,defs1,n1) = sfn (p,defs,n)
	val (fm2,defs2,n2) = sfn (q,defs1,n1)
	val (ffm' as (fl,fm')) = (pos,opr(fm1,fm2)) 
	fun lt (b,p) (b',p') = lex_ord (blt b b') (prflt p p')
    in ((fst(apply lt defs2 ffm'),defs2,n2)
	handle Failure _ =>
	       let val (v,n3) = mkprop n2
		   val cons = if pos then fn (p,q) => Imp(p,q)
			      else fn (p,q) => Iff(p,q) in
		   (v,((ffm' |-> (v,cons(v,fm'))) lt) defs2,n3) 
	       end)
    end;

fun maincnf pos (trip as (fm,defs,n)) =
  case fm of
    And(p,q) =>
        defstep pos (maincnf pos) (fn (p,q) => And(p,q)) (p,q) trip
  | Or(p,q) =>
        defstep pos (maincnf pos) (fn (p,q) => Or(p,q)) (p,q) trip
  | Iff(p,q) =>
        defstep pos (maincnf false) (fn (p,q) => Iff(p,q)) (p,q) trip
  | _ => trip;

fun orcnf pos (trip as (fm,defs,n)) =
  case fm of
    Or(p,q) => subcnf (orcnf pos) (fn (p,q) => Or(p,q)) (p,q) trip
  | _ => maincnf pos trip;

fun andcnf pos (trip as (fm,defs,n)) =
  case fm of
    And(p,q) => subcnf (andcnf pos) (fn (p,q) => And(p,q)) (p,q) trip
  | _ => orcnf pos trip;

fun defcnfs imps fm =
    let val fm' = nenf(psimplify fm)
	val n = Int 1 +/ overatoms (max_varindex "p_" o pname) fm' (Int 0)
	val (fm'',defs,_) = andcnf imps (fm',undefined,n)
	val deflist = map (snd o snd) (funset defs) 
    in setify2 (itlist ((curry op @) o simpcnf) deflist (simpcnf fm'')) end;

fun defcnf imps fm = list_conj (map list_disj (defcnfs imps fm));

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* Version that guarantees 3-CNF.                                            *)
(* ------------------------------------------------------------------------- *)

fun andcnf3 pos (trip as (fm,defs,n)) =
  case fm of
    And(p,q) => subcnf (andcnf3 pos) (fn (p,q) => And(p,q)) (p,q) trip
  | _ => maincnf pos trip;

fun defcnf3s imps fm =
    let val fm' = nenf(psimplify fm)
	val n = Int 1 +/ overatoms (max_varindex "p_" o pname) fm' (Int 0)
	val (fm'',defs,_) = andcnf3 imps (fm',undefined,n)
	val deflist = map (snd o snd) (funset defs) 
    in setify2 (itlist ((curry op @) o simpcnf) deflist (simpcnf fm'')) end;
 
fun defcnf3 imps fm = list_conj (map list_disj (defcnf3s imps fm));

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

