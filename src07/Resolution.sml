(* ========================================================================= *)
(* THE RESOLUTION PROOF PROCEDURE                                            *)
(* Copyright (c) 2001-2007 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

structure Resolution :> Resolution =
struct

open Useful;

(*Setting it to false delivers terrible results, although it makes fewer QEPCAD calls.*)
val subsumption = true;

val algebraic_clauses : Clause.clause list ref = ref [];

(*This option is normally disabled because it is rather inefficient.
  The reduction it yields is often unimpressive anyway.*)
val minimize_proofs = false;

(* ------------------------------------------------------------------------- *)
(* Chatting.                                                                 *)
(* ------------------------------------------------------------------------- *)

fun chatting l = tracing {module = "Resolution", level = l};

fun literal_to_string cl = Print.toString Literal.pp cl;

fun clause_to_string cl = Print.toString Clause.pp cl;

fun clauses_to_string cls = Print.toString (Print.ppList Clause.pp) cls;

(* ------------------------------------------------------------------------- *)
(* A type of resolution proof procedures.                                    *)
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

fun all_clause_lits pred cl = LiteralSet.all pred (Clause.literals cl); 

fun is_label (_, (_,ts)) = null ts;

fun orf p q x = p x orelse q x;

fun is_algebraic_clause gnd = all_clause_lits (orf is_label (Poly.is_algebraic_literal gnd)); 

fun is_ground_lit (pol, (a,ts)) = List.all Poly.is_ground ts;

fun litsOfFormulas lits = LiteralSet.fromList (map Literal.fromFormula lits);

(*Remove redundant dependencies by trying all possibilities. It would be more efficient
  to do this only after a proof is found.*)
fun min_decision seen lits [] = Thm.decision lits seen
  | min_decision seen lits (th::ths) = 
      Thm.decision lits (seen@ths) handle Error _ => min_decision (th::seen) lits ths;

fun decision lits = 
  total (if minimize_proofs then min_decision [] lits else Thm.decision lits);

(* ------------------------------------------------------------------------- *)
(* Basic operations.                                                         *)
(* ------------------------------------------------------------------------- *)

val default : parameters =
    {active = Active.default,
     waiting = Waiting.default};

fun new parameters {axioms,conjecture} =
    let
      val {active = activeParm, waiting = waitingParm} = parameters
      val (active, {axioms = ax_cls, conjecture = conj_cls}) =
            Active.new activeParm {axioms = axioms, conjecture = conjecture}
      val waiting = Waiting.new waitingParm {axioms = ax_cls, conjecture = conj_cls}
    in
      chatting 1 andalso chat ("Axiom clauses:\n" ^ clauses_to_string ax_cls ^ "\n"); 
      chatting 1 andalso chat ("Conjecture clauses:\n" ^ clauses_to_string conj_cls ^ "\n"); 
      Poly.ground_only := List.all (all_clause_lits is_ground_lit) conj_cls;
      chatting 1 andalso chat ("Conjecture is " ^ (if !Poly.ground_only then "" else "NOT ") ^ "ground.\n"); 
      algebraic_clauses := List.filter (is_algebraic_clause (!Poly.ground_only)) (ax_cls @ conj_cls);
      chatting 2 andalso not (null (!algebraic_clauses)) andalso
                  chat ("algebraic clauses\n" ^ clauses_to_string (!algebraic_clauses) ^ "\n");
      case decision LiteralSet.empty (map Clause.thm (!algebraic_clauses)) of
      	  NONE => Resolution {parameters = parameters, active = active, waiting = waiting}
      	| SOME fth => 
      	    let val (active, {axioms = ax_cls, conjecture = conj_cls}) =
            	    Active.new activeParm {axioms = axioms, conjecture = fth::conjecture}
                val waiting = Waiting.new waitingParm {axioms = ax_cls, conjecture = conj_cls}
  	    in  chatting 1 andalso chat "\nAlgebraic Clauses are inconsistent!!\n"; 
      		Resolution {parameters = parameters, active = active, waiting = waiting} 
	    end
    end;

fun active (Resolution {active = a, ...}) = a;

fun waiting (Resolution {waiting = w, ...}) = w;

val pp =
    Print.ppMap
      (fn Resolution {active,waiting,...} =>
          "Resolution(" ^ Int.toString (Active.size active) ^
          "<-" ^ Int.toString (Waiting.size waiting) ^ ")")
      Print.ppString;

(* ------------------------------------------------------------------------- *)
(* Simplification of clauses.                                                *)
(* ------------------------------------------------------------------------- *)

(*??is there a better way to test clause equality??*)
fun equal_cl cl1 cl2 = formulasOfClause cl1 = formulasOfClause cl2;

fun mem_cl x = List.exists (equal_cl x);

fun insert_cl (x,s) = if mem_cl x s then s else x :: s;

fun union_cl s t = foldl insert_cl t s;

fun new_clause thm = Clause.mk {parameters = Clause.default, id = Clause.newId(), thm = thm}

(*The largest literals are deleted first. This heuristic yields uniform and sometimes spectacular benefits.*)
fun decreasingLitSize (t1,t2) = Int.compare (Literal.symbols t2, Literal.symbols t1)

fun labels_among labels cl = LiteralSet.subset (LiteralSet.filter is_label (Clause.literals cl)) labels;

fun qepcad_arith_simplify_clause cl =
  let val lits = LiteralSet.toList (Clause.literals cl)
      val labels = LiteralSet.filter is_label (Clause.literals cl)
      val ths = map Clause.thm (List.filter (labels_among labels)
                                (!algebraic_clauses))
      fun decide e lits =
	if Poly.is_algebraic_literal (!Poly.ground_only) e then
	  decision (LiteralSet.fromList (Literal.negate e :: lits)) ths
	else NONE 
      fun qepcad_simp_lits_helper cl c [] = cl
        | qepcad_simp_lits_helper cl c (e::l) = 
	    case decide e (List.filter (Poly.is_algebraic_literal (!Poly.ground_only)) (c@l)) of
		SOME eth =>
		  (chatting 1 andalso chat ("DELETED literal " ^ Literal.toString e ^ "\nfrom " ^ clause_to_string cl ^ "\n");
		   qepcad_simp_lits_helper (new_clause (Thm.resolve e (Clause.thm cl) eth)) c l)
	      | NONE => qepcad_simp_lits_helper cl (e::c) l
  in
     qepcad_simp_lits_helper cl [] (sort decreasingLitSize lits)
  end; 

(*A clause whose algebraic part, when negated, is inconsistent with the other algebraic 
  clauses is a logical consequence of them and is therefore redundant.*)
fun clause_is_new cl =
  let val alits = LiteralSet.filter (Poly.is_algebraic_literal (!Poly.ground_only)) (Clause.literals cl)
      val labels = LiteralSet.filter is_label (Clause.literals cl)
  in if not (LiteralSet.null alits) andalso 
        Qepcad.call_qepcad_conj alits 
           (map Clause.literals (List.filter (labels_among labels)
                                 (!algebraic_clauses))) 
     then (chatting 1 andalso chat ("IGNORING [QEPCAD] clause " ^ clause_to_string cl ^ "\n");
	   false)
     else true
  end;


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
(*MetisTrace2
      val () = Print.trace Active.pp "Resolution.iterate: active" active
      val () = Print.trace Waiting.pp "Resolution.iterate: waiting" waiting
*)
    in
      case Waiting.remove waiting of
        NONE =>
        Decided (Satisfiable (map Clause.thm (Active.saturation active)))
      | SOME ((w,(d,cl)),waiting) =>
        if Clause.isContradiction cl then
          Decided (Contradiction (Clause.thm cl))
        else 
          let
	    val _ = chatting 1 andalso 
	            chat ("GIVEN CLAUSE (" ^ Int.toString (Real.round w) ^ "):\n" ^ clause_to_string cl ^ "\n")
            val (active,cls) = Active.add active cl
            val cls = map qepcad_arith_simplify_clause cls
            val cls = if subsumption then List.filter clause_is_new cls else cls
            val algebraic_cls = List.filter (is_algebraic_clause (!Poly.ground_only)) cls
(*The alternative to the two lines above is to leave "cls" as-is and to restrict
  algebraic_cls to "new" clauses:
            val algebraic_cls = List.filter (is_algebraic_clause (!Poly.ground_only)) (List.filter clause_is_new cls)
  This option seems to yield slightly worse performance, e.g. for log-upper-21-weak, 
  sqrt-problem-3, abs-problem-8, but faster runtimes for a few other problems.
*)
            val _ = algebraic_clauses := union_cl algebraic_cls (!algebraic_clauses);
            val _ = chatting 1 andalso not (null cls) andalso
                    chat ("NEW CLAUSES\n" ^ clauses_to_string cls ^ "\n"); 
            val cls = (case algebraic_cls of [] => cls
                | _ => (chatting 2 andalso 
                        chat ("algebraic clauses\n" ^ clauses_to_string (!algebraic_clauses) ^ "\n");
                        chatting 1 andalso not (null algebraic_cls) andalso
                        chat ("new algebraic clauses\n" ^ clauses_to_string algebraic_cls ^ "\n"); 
                        if !Poly.ground_only then cls
                        else
                        case decision LiteralSet.empty (map Clause.thm (!algebraic_clauses)) of
            		   SOME cl => (chatting 1 andalso 
            		               chat "\nAlgebraic Clauses are inconsistent!!\n";
                                       new_clause cl :: cls)
            		 | NONE => cls))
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
