(* ========================================================================= *)
(* THE RESOLUTION PROOF PROCEDURE                                            *)
(* Copyright (c) 2001-2007 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

structure Resolution :> Resolution =
struct

open Useful;

val interesting_clauses : Clause.clause list ref = ref [];
val existential_variables : string list ref = ref [];

(* ------------------------------------------------------------------------- *)
(* Chatting.                                                                 *)
(* ------------------------------------------------------------------------- *)

fun chatting l = tracing {module = "Resolution", level = l};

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

(* ------------------------------------------------------------------------- *)
(* Selecting algebraic clauses.                                              *)
(* ------------------------------------------------------------------------- *)

fun is_algebraic_literal (Formula.Atom t) = 
      mem (Atom.name t) ["=","<=","<"] andalso List.all Poly.is_algebraic (Atom.arguments t) 
  | is_algebraic_literal (Formula.Not f) = is_algebraic_literal f;

fun is_algebraic_clause cl =
  let
    val literals = (map Literal.toFormula o LiteralSet.toList o Clause.literals) cl;
  in
    List.all is_algebraic_literal literals
  end; 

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


(* ------------------------------------------------------------------------- *)
(* Basic operations.                                                         *)
(* ------------------------------------------------------------------------- *)

val default : parameters =
    {active = Active.default,
     waiting = Waiting.default};

fun new parameters ths =
    let
      val {active = activeParm, waiting = waitingParm} = parameters
      val (active,cls) = Active.new activeParm ths  (* cls = factored ths *)
      val waiting = Waiting.new waitingParm cls
    in
      existential_variables := 
        Useful.setify (List.concat (map (NameSet.toList o clause_consts) cls));
      List.app (fn x => print ("\nexistential variables " ^ x ^ "\n")) (!existential_variables); 
      interesting_clauses := List.filter is_algebraic_clause cls;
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

(* ------------------------------------------------------------------------- *)
(* Transforming terms between Metis and RCF.                                 *)
(* ------------------------------------------------------------------------- *)

fun trans_term (Term.Var s) = Fol.Var s
  | trans_term (t as Term.Fn("rational",_)) = Fol.Rat (Option.valOf (Poly.dest_rational t))
  | trans_term (Term.Fn (s,[])) = 
       (case (IntInf.fromString s) of NONE => Fol.Var s
	  | SOME n => Fol.Rat (Rat.rat_of_intinf n))
  | trans_term (Term.Fn ("power",ts)) = Fol.Fn ("^", map trans_term ts)
  | trans_term (Term.Fn (s,ts)) = Fol.Fn (s, map trans_term ts);

fun trans_form Formula.False = Formulas.False
  | trans_form Formula.True = Formulas.True
  | trans_form (Formula.Atom (s,t)) = Formulas.Atom (Fol.R (s, map trans_term t)) 
  | trans_form (Formula.Not p) = Formulas.Not (trans_form p) 
  | trans_form (Formula.And (p,q)) = Formulas.And (trans_form p, trans_form q)
  | trans_form (Formula.Or (p,q)) = Formulas.Or (trans_form p, trans_form q)
  | trans_form (Formula.Imp (p,q)) = Formulas.Imp (trans_form p, trans_form q)
  | trans_form (Formula.Iff (p,q)) = Formulas.Iff (trans_form p, trans_form q)
  | trans_form (Formula.Forall (x,p)) = Formulas.Forall (x, trans_form p)
  | trans_form (Formula.Exists (x,p)) = Formulas.Exists (x, trans_form p);

(* ---------------------------------------------------------------------- *)
(* Conjunction and Disjunction of fol Formulas.                           *)
(* ---------------------------------------------------------------------- *)

fun disjunction [] = False
  | disjunction [x] = x
  | disjunction (x::t) = Formulas.Or (x, disjunction t);

fun conjunction [] = True
  | conjunction [x] = x
  | conjunction (x::t) = Formulas.And (x, conjunction t);

fun simp_conjunction (_, Formulas.False) = Formulas.False
  | simp_conjunction (Formulas.False, _) = Formulas.False
  | simp_conjunction (x, Formulas.True) = x
  | simp_conjunction (Formulas.True, x) = x
  | simp_conjunction (a,b) = Formulas.And (a,b);

fun simp_disjunction (_, Formulas.True) = Formulas.True
  | simp_disjunction (Formulas.True, _) = Formulas.True
  | simp_disjunction (x, Formulas.False) = x
  | simp_disjunction (Formulas.False, x) = x
  | simp_disjunction (a,b) = Formulas.Or (a,b);

fun simp_fm (Formulas.Not p) = nnfneg p
  | simp_fm (Formulas.And(p,q)) = simp_conjunction(simp_fm p, simp_fm q)
  | simp_fm (Formulas.Or(p,q)) = simp_disjunction(simp_fm p, simp_fm q)
  | simp_fm p = p
and nnfneg Formulas.False = Formulas.True
  | nnfneg Formulas.True = Formulas.False
  | nnfneg (Formulas.Not p) = simp_fm p
  | nnfneg (Formulas.And(p,q)) = simp_disjunction(nnfneg p, nnfneg q)
  | nnfneg (Formulas.Or(p,q)) = simp_conjunction(nnfneg p, nnfneg q)
  | nnfneg p = Formulas.Not p;

(* ------------------------------------------------------------------------- *)
(* Simplification of clauses.                                                *)
(* ------------------------------------------------------------------------- *)

fun is_ground_term (Term.Var _) = false 
  | is_ground_term (Term.Fn (_,args)) = List.all is_ground_term args;
  
fun is_ground_lit (Formula.Atom (fname,args)) = List.all is_ground_term args
  | is_ground_lit (Formula.Not fm) = is_ground_lit fm
  | is_ground_lit _ = false;

fun arith_normalize_literal fm = 
 if is_ground_lit fm then (*???should we only consider ground literals??*)
  let val _ = chatting 2 andalso chat ("\nBefore normalization: " ^ Formula.toString fm ^ "\n")
      val fm' = Poly.metis_polyformula fm
      val _ = chatting 2 andalso chat ("\nAfter normalization:  " ^ Formula.toString fm' ^ "\n")
  in fm' end
 else (is_algebraic_literal fm andalso chatting 2 andalso chat ("\n**Algebraic but not ground: " ^ Formula.toString fm ^ "\n"); fm);

fun clause_fol_formula_list cl =   
  let
    val literals = (map Literal.toFormula o LiteralSet.toList o Clause.literals) cl;
  in
    map (trans_form o arith_normalize_literal) literals
  end; 

fun negated_conjunction l = 
  conjunction (map Formulas.Not (map (trans_form o arith_normalize_literal) l));

fun disj_of_literals cl = disjunction (clause_fol_formula_list cl);

fun conj_of_clauses cls = conjunction (map (disj_of_literals) cls);

fun equal_cl cl1 cl2 = 
  (map Literal.toFormula o LiteralSet.toList o Clause.literals) cl1 = 
  (map Literal.toFormula o LiteralSet.toList o Clause.literals) cl2;

fun mem_cl x = List.exists (equal_cl x);

fun insert_cl (x,s) = if mem_cl x s then s else x :: s;

fun union_cl s t = foldl insert_cl t s;

fun extract x s = Lib.filter (fn y => not (equal_cl y x)) s;

fun rcf_out c e l = 
  let val body = Formulas.And (negated_conjunction c,
                           Formulas.And (trans_form e,
                             Formulas.And (negated_conjunction (Lib.filter is_algebraic_literal l),
                               conj_of_clauses (!interesting_clauses))))
      val fm = foldr Formulas.Exists (simp_fm body) (!existential_variables)
  in
    print ("\nCalling RCF\n"); Qepcad.qepcad_fol_formula_printer fm;
    REAL.real_qelim fm
  end;

fun qepcad_out c e l = 
  let val body = Formulas.And (negated_conjunction c,
                           Formulas.And (trans_form e,
                             Formulas.And (negated_conjunction (Lib.filter is_algebraic_literal l),
                               conj_of_clauses (!interesting_clauses))))
      val fm = foldr Formulas.Exists (simp_fm body) (!existential_variables)
      val qepfm = Qepcad.qepcad_fol_formula_printer fm
  in
    chatting 1 andalso 
      (print ("\nCalling QEPCAD\n"); Fol.fol_formula_printer fm; print ("\n" ^ qepfm); true);
    Qepcad.call_qepcad (Qepcad.var_list fm) qepfm
  end;

fun simp_lits l =  
  let fun simp_lits_helper c [] = []
        | simp_lits_helper c (e::l) = 
	    if is_algebraic_literal e then                        
	       if rcf_out c e l = Formulas.False then 
		   (chatting 2 andalso chat ("\ndeleted literals " ^ Formula.toString e ^ "\n");
		    simp_lits_helper c l)
		else e :: (simp_lits_helper (e::c) l)
	    else e :: (simp_lits_helper c l)
  in simp_lits_helper [] l end;

fun qepcad_simp_lits l =  
  let fun qepcad_simp_lits_helper c [] = []
        | qepcad_simp_lits_helper c (e::l) = 
	    if is_algebraic_literal e then                        
	       if (qepcad_out c e l) then 
		   (chatting 2 andalso chat ("\ndeleted literals " ^ Formula.toString e ^ "\n");
		    qepcad_simp_lits_helper c l)
		else e :: (qepcad_simp_lits_helper (e::c) l)
	    else e :: (qepcad_simp_lits_helper c l)
  in qepcad_simp_lits_helper [] l end;

fun arith_simplify_clause cl =
((*print ("\nsimplifying clause  " ^ clause_to_string cl ^ "\n");*) 
  (let  val literals = Lib.filter (fn l => l <> Formula.False) 
                     (map arith_normalize_literal ((map Literal.toFormula o LiteralSet.toList o Clause.literals) cl));
    val parm = #parameters (Clause.dest cl);
  in
    if Lib.exists (fn l => l = Formula.True) literals then NONE
     else 
     SOME (Clause.mk {parameters = parm, id = (Clause.id cl), thm = (Thm.axiom (LiteralSet.fromList (map Literal.fromFormula (simp_lits literals))))}) 
  end)); 

fun qepcad_arith_simplify_clause cl =
((*print ("\nsimplifying clause  " ^ clause_to_string cl ^ "\n");*) 
  (let  val literals = Lib.filter (fn l => l <> Formula.False) 
                     (map arith_normalize_literal ((map Literal.toFormula o LiteralSet.toList o Clause.literals) cl));
    val parm = #parameters (Clause.dest cl);
  in
    if Lib.exists (fn l => l = Formula.True) literals then NONE
     else 
     SOME (Clause.mk {parameters = parm, id = (Clause.id cl), 
           thm = Thm.axiom (LiteralSet.fromList 
                            (map Literal.fromFormula (qepcad_simp_lits literals)))}) 
  end)); 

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
	    val _ = chatting 2 andalso chat ("\ngiven clause:\n" ^ clause_to_string cl ^ "\n")
            val (active,cls) = Active.add active cl
            val _ = chatting 2 andalso not (null cls) andalso
                    chat ("\nunsimplified clauses\n" ^ clauses_to_string cls ^ "\n") ; 
(*            val cls = List.mapPartial qepcad_arith_simplify_clause cls *)
            val cls = List.mapPartial qepcad_arith_simplify_clause cls
            val algebraic_cls = List.filter is_algebraic_clause cls
            val _ = interesting_clauses := union_cl algebraic_cls (!interesting_clauses);
            val _ = chatting 2 andalso not (null cls) andalso
                    chat ("\nnew clauses\n" ^ clauses_to_string cls ^ "\n") ; 
            val _ = chatting 2 andalso not (null algebraic_cls) andalso
                  chat ("interesting clauses\n" ^ clauses_to_string (!interesting_clauses) ^ "\n");
            val _ = chatting 2 andalso not (null algebraic_cls) andalso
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
