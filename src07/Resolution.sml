(* ========================================================================= *)
(* THE RESOLUTION PROOF PROCEDURE                                            *)
(* Copyright (c) 2001-2007 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

structure Resolution :> Resolution =
struct

open Useful;

val subsumption = true;

val interesting_clauses : Clause.clause list ref = ref [];
val existential_variables : string list ref = ref [];
val maxweight = ref 0;

fun set_maxweight w = maxweight := w;
  
(* ------------------------------------------------------------------------- *)
(* Chatting.                                                                 *)
(* ------------------------------------------------------------------------- *)

fun chatting l = tracing {module = "Resolution", level = l};

fun literal_to_string cl =
  PP.pp_to_string 72 Literal.pp cl;

fun clause_to_string cl =
  PP.pp_to_string 72 Clause.pp cl;

fun clauses_to_string cls =
  PP.pp_to_string 72 (Parser.ppList Clause.pp) cls;

(* ------------------------------------------------------------------------- *)
(* Parameters.                                                               *)
(* ------------------------------------------------------------------------- *)

type parameters =
     {active : Active.parameters,
      waiting : Waiting.parameters};

datatype resolution =
    Resolution of
      {parameters : parameters,
       active : Active.active,
       waiting : Waiting.waiting};

val formulasOfClause = map Literal.toFormula o LiteralSet.toList o Clause.literals;

(* ------------------------------------------------------------------------- *)
(* Selecting algebraic clauses.                                              *)
(* ------------------------------------------------------------------------- *)

fun is_algebraic_literal (Formula.Atom t) = 
      mem (Atom.name t) ["=","<=","<"] andalso List.all Poly.is_algebraic (Atom.arguments t) 
  | is_algebraic_literal (Formula.Not f) = is_algebraic_literal f;

fun is_ground_algebraic_literal (Formula.Atom t) = 
      mem (Atom.name t) ["=","<=","<"] andalso List.all Poly.is_ground_algebraic (Atom.arguments t) 
  | is_ground_algebraic_literal (Formula.Not f) = is_ground_algebraic_literal f;

fun is_ground_algebraic_clause cl = 
  List.all is_ground_algebraic_literal (formulasOfClause cl); 

(* ------------------------------------------------------------------------- *)
(* Constants in a clause.                                                    *)
(* ------------------------------------------------------------------------- *)

local
  fun free vs [] = vs
    | free vs (Term.Var _ :: tms) = free vs tms
    | free vs (Term.Fn(c,[]) :: tms) = 
        let val vs' = case IntInf.fromString c of 
                          SOME _ => vs              (*number*)
                        | NONE => NameSet.add vs c  (*other constant*)
        in  free vs' tms  end
    | free vs (Term.Fn (_,args) :: tms) = free vs (args @ tms)
in
  fun term_consts tm = free NameSet.empty [tm];
end;

val atom_consts =
    let fun add_arg (tm,acc) = NameSet.union (term_consts tm) acc
    in
      fn atm => foldl add_arg NameSet.empty (Atom.arguments atm)
    end;

local
  open Formula
  fun fv vs [] = vs
    | fv vs ((_,True) :: fms) = fv vs fms
    | fv vs ((_,False) :: fms) = fv vs fms
    | fv vs ((bv, Atom atm) :: fms) =
      fv (NameSet.union vs (NameSet.difference (atom_consts atm) bv)) fms
    | fv vs ((bv, Not p) :: fms) = fv vs ((bv,p) :: fms)
    | fv vs ((bv, And (p,q)) :: fms) = fv vs ((bv,p) :: (bv,q) :: fms)
    | fv vs ((bv, Or (p,q)) :: fms) = fv vs ((bv,p) :: (bv,q) :: fms)
    | fv vs ((bv, Imp (p,q)) :: fms) = fv vs ((bv,p) :: (bv,q) :: fms)
    | fv vs ((bv, Iff (p,q)) :: fms) = fv vs ((bv,p) :: (bv,q) :: fms)
    | fv vs ((bv, Forall (v,p)) :: fms) = fv vs ((NameSet.add bv v, p) :: fms)
    | fv vs ((bv, Exists (v,p)) :: fms) = fv vs ((NameSet.add bv v, p) :: fms);
in
  fun formula_consts fm = fv NameSet.empty [(NameSet.empty,fm)];
end;

fun literal_consts lit = atom_consts (Literal.atom lit);

local
  fun free (lit,set) = NameSet.union (literal_consts lit) set;
in
  fun thm_consts th = LiteralSet.foldl free NameSet.empty (Thm.clause th);
end;

fun clause_consts cl = (thm_consts o Clause.thm) cl;

fun is_ground_term (Term.Var _) = false 
  | is_ground_term (Term.Fn (_,args)) = List.all is_ground_term args;
  
fun is_ground_lit (Formula.Atom (fname,args)) = List.all is_ground_term args
  | is_ground_lit (Formula.Not fm) = is_ground_lit fm
  | is_ground_lit _ = false;

fun arith_normalize_literal fm = 
  let val _ = chatting 2 andalso chat ("\nNormalizing " ^ Formula.toString fm)
      val (fm',zlits) = Poly.metis_polyformula fm
      val _ = chatting 2 andalso 
              (if fm'=fm then chat " ... Done\n" 
               else chat ("\nAfter normalization:  " ^ Formula.toString fm' ^ "\n"))
      val _ = chatting 2 andalso not (null zlits) andalso 
              chat ("Division literals:  " ^ join ", " (map Formula.toString zlits) ^ "\n")
  in  (fm',zlits)  end;

fun arith_normalize_ground_literal fm = 
  if is_ground_lit fm then arith_normalize_literal fm
  else (fm,[]);

(*For initial simplification of GROUND clauses. Needed e.g. to cope with -1/2, since (-1)/2
  is not a legal rational. This in turn allows us to avoid using the division axioms if the
  conjecture involves rational constants.*)
fun arith_normalize_clause th =
  let val lits0 = (map Literal.toFormula o LiteralSet.toList o Thm.clause) th
      val (lits,zlits) = Poly.map_accum arith_normalize_ground_literal lits0
      val literals = List.filter (fn l => l <> Formula.False) (lits@zlits)
  in
      Thm.axiom (LiteralSet.fromList (map Literal.fromFormula literals))
  end; 

(* ------------------------------------------------------------------------- *)
(* Basic operations.                                                         *)
(* ------------------------------------------------------------------------- *)

val default : parameters =
    {active = Active.default,
     waiting = Waiting.default};

fun new parameters {axioms,conjecture} =
    let
      val {active = activeParm, waiting = waitingParm} = parameters
      val conjecture = map arith_normalize_clause conjecture  (*??CORRECT??*)
      val (active, {axioms = ax_cls, conjecture = conj_cls}) =
            Active.new activeParm {axioms = axioms, conjecture = conjecture}
      val waiting = Waiting.new waitingParm {axioms = ax_cls, conjecture = conj_cls}
    in
      chatting 1 andalso chat ("\nConjecture clauses:\n" ^ clauses_to_string ax_cls ^ "\n"); 
      chatting 1 andalso chat ("\nAxiomsl clauses:\n" ^ clauses_to_string conj_cls ^ "\n"); 
      existential_variables := 
        Useful.setify (List.concat (map (NameSet.toList o clause_consts) (ax_cls @ conj_cls)));
      List.map (fn x => chatting 1 andalso chat ("existential variable " ^ x ^ "\n")) (!existential_variables); 
      interesting_clauses := List.filter is_ground_algebraic_clause (ax_cls @ conj_cls);
      chatting 2 andalso not (null (!interesting_clauses)) andalso
                  chat ("interesting clauses\n" ^ clauses_to_string (!interesting_clauses) ^ "\n");
      Resolution {parameters = parameters, active = active, waiting = waiting}
    end;

fun active (Resolution {active = a, ...}) = a;

fun waiting (Resolution {waiting = w, ...}) = w;

val pp =
    Parser.ppMap
      (fn Resolution {active,waiting,...} =>
          "Resolution(" ^ Int.toString (Active.size active) ^
          "<-" ^ Int.toString (Waiting.size waiting) ^ ")")
      Parser.ppString;

(* ---------------------------------------------------------------------- *)
(* Negation Normal Form                       .                           *)
(* ---------------------------------------------------------------------- *)

fun simp_conjunction (_, Formula.False) = Formula.False
  | simp_conjunction (Formula.False, _) = Formula.False
  | simp_conjunction (x, Formula.True) = x
  | simp_conjunction (Formula.True, x) = x
  | simp_conjunction (a,b) = Formula.And (a,b);

fun simp_disjunction (_, Formula.True) = Formula.True
  | simp_disjunction (Formula.True, _) = Formula.True
  | simp_disjunction (x, Formula.False) = x
  | simp_disjunction (Formula.False, x) = x
  | simp_disjunction (a,b) = Formula.Or (a,b);

fun simp_fm (Formula.Not p) = nnfneg p
  | simp_fm (Formula.And(p,q)) = simp_conjunction(simp_fm p, simp_fm q)
  | simp_fm (Formula.Or(p,q)) = simp_disjunction(simp_fm p, simp_fm q)
  | simp_fm p = p
and nnfneg Formula.False = Formula.True
  | nnfneg Formula.True = Formula.False
  | nnfneg (Formula.Not p) = simp_fm p
  | nnfneg (Formula.And(p,q)) = simp_disjunction(nnfneg p, nnfneg q)
  | nnfneg (Formula.Or(p,q)) = simp_conjunction(nnfneg p, nnfneg q)
  | nnfneg p = Formula.Not p;

(* ------------------------------------------------------------------------- *)
(* Simplification of clauses.                                                *)
(* ------------------------------------------------------------------------- *)

fun negated_conjunction l = Formula.listMkConj (map Formula.Not l);

fun fmlOfClause cl = Formula.listMkDisj (formulasOfClause cl);

fun conj_of_clauses cls = Formula.listMkConj (map fmlOfClause cls);

(*??is there a better way to test clause equality??*)
fun equal_cl cl1 cl2 = formulasOfClause cl1 = formulasOfClause cl2;

fun mem_cl x = List.exists (equal_cl x);

fun insert_cl (x,s) = if mem_cl x s then s else x :: s;

fun union_cl s t = foldl insert_cl t s;

fun extract x s = List.filter (fn y => not (equal_cl y x)) s;

(*Returns true if QEPCAD declares the formula to be inconsistent*)
fun qepcad_false Formula.False = true
  | qepcad_false Formula.True = false
  | qepcad_false fm = Qepcad.call_qepcad (!existential_variables) fm

(*This forms the conjunction of ~c /\ e /\ ~l with (!interesting_clauses)*)
fun qepcad_and c e l = 
  simp_fm (Formula.And (negated_conjunction c,
                           Formula.And (e,
                             Formula.And (negated_conjunction (List.filter is_ground_algebraic_literal l),
                               conj_of_clauses (!interesting_clauses)))));

fun qepcad_simp_lits l =  
  let fun qepcad_simp_lits_helper c [] = []
        | qepcad_simp_lits_helper c (e::l) = 
	    if is_ground_algebraic_literal e then                        
	       if qepcad_false (qepcad_and c e l) then 
		   (chatting 1 andalso chat ("DELETED literal " ^ Formula.toString e ^ "\n");
		    qepcad_simp_lits_helper c l)
		else e :: (qepcad_simp_lits_helper (e::c) l)
	    else e :: (qepcad_simp_lits_helper c l)
  in qepcad_simp_lits_helper [] l end;

fun qepcad_arith_simplify_clause cl =
  let val _ = chatting 2 andalso chat ("\nSimplifying clause " ^ clause_to_string cl ^ "\n");
      val (lits,zlits) = Poly.map_accum arith_normalize_literal (formulasOfClause cl)
      val literals = List.filter (fn l => l <> Formula.False) (lits@zlits)
  in
    if List.exists (fn l => l = Formula.True) literals then NONE
    else 
    SOME (Clause.mk {parameters = #parameters (Clause.dest cl), 
		     id = Clause.id cl, 
		     thm = Thm.axiom (LiteralSet.fromList 
				      (map Literal.fromFormula (qepcad_simp_lits literals)))}) 
  end; 

fun is_elementary_term (Term.Fn(f,_)) = Poly.is_elementary f
  | is_elementary_term _ = false;

(*It seems natural to include the further condition Poly.is_ground u. However, it does not help.
Perhaps this is because we only perform splitting if no other inferences are possible.*)
fun is_elem_prod (Term.Fn("*", [t,u])) = is_elementary_term t andalso not (Poly.is_numeric u)
  | is_elem_prod _ = false;

fun find_split ([], _) = NONE
  | find_split ((pol,atm)::llits, rlits) =
      case atm of
          ("<=",[t,u]) => if is_elem_prod t then SOME ((pol,atm), llits@rlits)
                          else if is_elem_prod u then (*move affected term to lhs*)
                              SOME ((pol,("<=", map Poly.simp_mk_neg [u, t])), llits@rlits)
                          else find_split (llits, (pol,atm)::rlits) 
        | _ => find_split (llits, (pol,atm)::rlits);

fun is_isolated_elem_atom (pol, ("<=",[t,u])) = is_elementary_term t orelse is_elementary_term u
  | is_isolated_elem_atom _ = false;

fun make_split (parameters, (pol,atm), lits) =
  let val _ = chatting 1 andalso chat ("\nSPLITTING " ^ literal_to_string (pol,atm) ^ "\n");
      fun leLit (t,u) = (true, ("<=",[t,u]))
      fun neqLit (t,u) = (false, ("=",[t,u]))
      val zero = Term.Fn("0",[])
      fun new lits = 
	    Clause.mk {parameters = parameters, 
		       id = Clause.newId(), 
		       thm = Thm.axiom (LiteralSet.fromList lits)};
  in  case atm of
       ("<=",[(Term.Fn("*", [t,u])), v]) =>
         if is_elementary_term t then
             [new ((pol, ("<=",[t, Poly.mk_quo(v,u)])) :: leLit(u,zero) :: lits),
              new ((pol, ("<=",[Poly.mk_quo(v,u), t])) :: leLit(zero,u) :: lits),
              new ((pol, ("<=",[zero,v])) :: neqLit(u,zero) :: lits)]
         else die "make_split: not elementary function"
     | _ => die "make_split: bad literal"
  end;
		   
fun quotient_split_clause cl =
  let val _ = chatting 2 andalso chat ("\nquotient_split_clause: " ^ clause_to_string cl ^ "\n");
      val lits = (LiteralSet.toList o Clause.literals) cl
  in
    case find_split (lits, []) of
        NONE => []
      | SOME ((pol,atm), lits') => make_split (#parameters (Clause.dest cl), (pol,atm), lits')
  end; 

fun some_ge0 (true, ("<=",[Term.Fn("0",[]), t])) = SOME t
  | some_ge0 _ = NONE;

fun some_le0 (true, ("<=",[t, Term.Fn("0",[])])) = SOME t
  | some_le0 _ = NONE;

(*A clause that contains literals of the form x<=0 and x>=0 is a tautology. 
  These frequently arise from the division axioms.*)
fun clause_is_nontriv cl =
  let val lits = (LiteralSet.toList o Clause.literals) cl
      val ge_ts = List.mapPartial some_ge0 lits
      val le_ts = List.mapPartial some_le0 lits
      fun pos (Term.Fn("*", [t,u])) = (pos t andalso pos u) orelse (neg t andalso neg u)
        | pos (Term.Fn("exp", [t])) = true
        | pos t = Useful.mem t le_ts (*we can assume the negation of other literals*)
      and neg (Term.Fn("*", [t,u])) = (pos t andalso neg u) orelse (neg t andalso pos u)
        | neg t = Useful.mem t ge_ts
  in if List.exists pos ge_ts orelse List.exists neg le_ts
     then (chatting 1 andalso chat ("\nIGNORING [tautology] clause " ^ clause_to_string cl ^ "\n");
	   false)
     else true
  end;

(*A clause whose ground algebraic part, when negated, is inconsistent with the other algebraic 
  clauses is a logical consequence of them and is therefore redundant.*)
fun clause_is_new cl =
  let val glits = List.filter is_ground_algebraic_literal (formulasOfClause cl)
  in if not (null glits) andalso qepcad_false (qepcad_and [] (negated_conjunction glits) [])
     then (chatting 1 andalso chat ("\nIGNORING [QEPCAD] clause " ^ clause_to_string cl ^ "\n");
	   false)
     else true
  end;

(***  weighting and clause retention ***)

fun weight_of_term (Term.Fn(f,ts)) = List.foldl op+ 1 (map weight_of_term ts)
  | weight_of_term (Term.Var _) = 1;

fun weight_of_lit (pol,(pred,ts)) = List.foldl op+ 0 (map weight_of_term ts);

fun weight_of_clause cl = 
  List.foldl op+ 0 (map weight_of_lit (LiteralSet.toList (Clause.literals cl)));

fun clause_is_light cl = 
  let val w = weight_of_clause cl
  in  w <= !maxweight  orelse
      (chatting 1 andalso 
       chat ("\nIGNORING [w = " ^ Int.toString w ^ "] clause " ^ clause_to_string cl ^ "\n");
	   false)
  end;

(*Print a line in the trace for each ground algebraic literal and each ground instance
  of an elementary function.*)
fun is_ground_term (Term.Fn (f,args)) = List.all is_ground_term args
  | is_ground_term _ = false;

fun has_groundfun (Term.Fn (f,args)) = 
      if Poly.is_elementary f then List.exists is_ground_term args
      else List.exists has_groundfun args
  | has_groundfun _ = false;

fun is_groundfun_literal (Formula.Atom t) = 
      mem (Atom.name t) ["=","<=","<"] andalso List.exists has_groundfun (Atom.arguments t) 
  | is_groundfun_literal (Formula.Not f) = is_groundfun_literal f;

fun is_ground_lit l = is_ground_algebraic_literal l orelse is_groundfun_literal l;

fun chat_ground cl =
  if List.exists is_ground_lit (formulasOfClause cl) 
  then (chat ("GROUND: " ^ clause_to_string cl ^ "\n"); ())
  else ();
    

(* ------------------------------------------------------------------------- *)
(* The main proof loop.                                                      *)
(* ------------------------------------------------------------------------- *)

datatype decision =
    Contradiction of Thm.thm
  | Satisfiable of Thm.thm list;

datatype state =
    Decided of decision
  | Undecided of resolution;

fun iterate resolution =
    let
      val Resolution {parameters,active,waiting} = resolution
(*TRACE2
      val () = Parser.ppTrace Active.pp "Resolution.iterate: active" active
      val () = Parser.ppTrace Waiting.pp "Resolution.iterate: waiting" waiting
*)
    in
      case Waiting.remove waiting of
        NONE =>
        Decided (Satisfiable (map Clause.thm (Active.saturated active)))
      | SOME ((d,cl),waiting) =>
        if Clause.isContradiction cl then
          Decided (Contradiction (Clause.thm cl))
        else
          let
	    val _ = chatting 1 andalso chat ("\nGIVEN CLAUSE:\n" ^ clause_to_string cl ^ "\n")
            val (active,cls) = Active.add active cl
            val cls = if null cls then quotient_split_clause cl else cls
            val _ = chatting 2 andalso not (null cls) andalso
                    chat ("\nunsimplified clauses (" ^ Int.toString (length cls) ^ ")\n" ^
                          clauses_to_string cls ^ "\n") ; 
            val _ = chatting 2 andalso (List.app chat_ground cls; true)
            val cls = List.mapPartial qepcad_arith_simplify_clause cls
            val cls = List.filter clause_is_nontriv cls
            val cls = if subsumption then List.filter clause_is_new cls else cls
            val cls = if !maxweight<= 0 then cls else List.filter clause_is_light cls 
            val algebraic_cls = List.filter is_ground_algebraic_clause cls
(*The alternative to the two lines above is to leave "cls" as-is and to restrict
  algebraic_cls to "new" clauses:
            val algebraic_cls = List.filter is_ground_algebraic_clause (List.filter clause_is_new cls)
  This option seems to yield slightly worse performance, e.g. for log-upper-21-weak, 
  sqrt-problem-3, abs-problem-8, but faster runtimes for a few other problems.
*)
            val _ = interesting_clauses := 
                     (if subsumption then algebraic_cls @ !interesting_clauses
                      else union_cl algebraic_cls (!interesting_clauses));
            val _ = chatting 1 andalso not (null cls) andalso
                    chat ("\nNEW CLAUSES\n" ^ clauses_to_string cls ^ "\n") ; 
            val _ = chatting 2 andalso not (null algebraic_cls) andalso
                  chat ("interesting clauses\n" ^ clauses_to_string (!interesting_clauses) ^ "\n");
            val _ = chatting 1 andalso not (null algebraic_cls) andalso
                  chat ("new algebraic clauses\n" ^ clauses_to_string algebraic_cls ^ "\n"); 
            val waiting = Waiting.add waiting (d,cls)
          in
            Undecided
              (Resolution
                 {parameters = parameters, active = active, waiting = waiting})
          end
    end;

fun loop resolution =
    case iterate resolution of
      Decided decision => decision
    | Undecided resolution => loop resolution;

end
