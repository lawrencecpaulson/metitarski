(* ========================================================================= *)
(* THE INTERFACE TO EXTERNAL ALGEBRAIC DECISION METHODS / PROOF PROCEDURES   *)
(* (c) 2012 University of Cambridge, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

structure RCF :> RCF =
struct

open Useful;
open Common;

(* Glossary -- 

   ADM:  Algebraic Decision Method,
   EADM: External ADM. *)

(* Datatype for ADM / EADM cooperation setting. *)

datatype adm_coop = EADM_ONLY | ICP_THEN_EADM | ICP_ONLY;

(* Datatype for External Algebraic Decision Method;
   Currently choices are between QepcadB and Mathematica. *)

datatype eadm = QEPCAD | MATHEMATICA | SMT_Z3;

val adm_coop_setting = ref EADM_ONLY;

val proj_order = ref true;

val eadm = ref QEPCAD;

val extra_cpu_time = ref Time.zeroTime;

val kill_in_progress = ref false;

(* Should we generate traces for machine learning? *)

val trace_machine_learning = ref false;

(* Should we use ICP to search for an RCF counter-example
   before calling any RCF refutation procedures? *)

val check_icp_sat = ref false;

(* Should we check univariate relaxations of RCF problems
   for satisfiability (trusting only SAT answers) before
   attempting to full multivariate problems? The idea is
   to only do expensive SAT checking on full multivariate
   problems if the univariate relaxion is UNSAT. *)

val check_univ_rcf_sat = ref false;

(* Set the time limit of each EADM decision call.
   Note that this currently only affects Mathematica. *)

fun set_d_time_limit t =
    (Mathematica.mk_decision_time_limit := t);

(* Set Mathematica active options record. *)

fun set_mk_active_options opts =
    (Mathematica.mk_active_options := opts);

fun set_adm_coop_method (x) = 
    (if ((x = ICP_THEN_EADM orelse x = ICP_ONLY) 
	 andalso not(IntvlsFP.check_fp_rm_works())) then	 
	 die "To use ICP, you must use Poly/ML version 5.4.1 or later."
     else
	 case x of
	     EADM_ONLY => chatting 1 andalso chat "Enabled EADM only (no ICP).\n"
	   | ICP_THEN_EADM => chatting 1 andalso chat "Enabled ICP followed by EADM.\n"
	   | ICP_ONLY => chatting 1 andalso chat "Enabled ICP only (no EADM).\n";
     adm_coop_setting := x);

fun set_eadm QEPCAD = (chatting 2 andalso chat "EADM := QepcadB.\n"; 
		       eadm := QEPCAD)
  | set_eadm MATHEMATICA = (chatting 2 andalso chat "EADM := Mathematica.\n";
			    eadm := MATHEMATICA)
  | set_eadm SMT_Z3 = (chatting 2 andalso chat "EADM := SMT (Z3-nonlinear).\n";
		       eadm := SMT_Z3);
    
fun icp_enabled () = 
    !adm_coop_setting = ICP_THEN_EADM orelse !adm_coop_setting = ICP_ONLY;

(* Is CAD enabled?  Note that the CAD procedure could be provided by
   any number of EADM tools.  Some EADM tools which provide CAD may
   have their CAD machinery disabled; this is possible with
   Mathematica, for instance.  Currently, the following logic suffices
   to determine whether or not CAD is enabled. *)

fun cad_enabled () = 
    (!adm_coop_setting = EADM_ONLY orelse !adm_coop_setting = ICP_THEN_EADM)
    andalso 
    (!eadm = QEPCAD orelse
     !eadm = SMT_Z3 orelse
     (!eadm = MATHEMATICA andalso (#CAD (!Mathematica.mk_active_options))));

fun eadm_enabled () =
    !adm_coop_setting = EADM_ONLY orelse !adm_coop_setting = ICP_THEN_EADM;

fun set_proj_order b = 
    (chatting 1 andalso chat ("CAD projection ordering := " ^ Bool.toString b);
     proj_order := b);

fun mathematica_rcf () = !eadm = MATHEMATICA;

val write_trace_file = false;

(* Total number of RCF+ formulas refuted by CAD *)

val num_refuted_by_eadm = ref 0;

(* Total number of RCF+ formulas refuted by ICP *)

val num_refuted_by_icp = ref 0;

(* Attempt ICP on a formula: We return TRUE iff ICP refutes the formula. *)

local open IntvlsFP in
fun try_icp fm = 
    (chatting 3 andalso chat("\n\nIn TRY_ICP!\n Formula for ICP: " ^ Formula.toString(fm) ^ ".\n\n");
     let val result = bap_on_fml(fm, 5, 2, 2)
	 val _ = chatting 3 andalso chat("\nFinished ICP!\n") in
	 case result of
	     BAP_EMPTY => (chatting 1 andalso 
			   chat("\n\n\n*** Branch-and-prune ICP refuted an RCF formula! ***\n\n\n");
			   num_refuted_by_icp := !num_refuted_by_icp + 1;
			   true)
	   | _ => false 
     end)
end;

(* Call the activated EADM: We return TRUE iff EADM refutes the formula. *)

(* If machine learning traces are being generated, then we have to actually
   open a new QepcadB session every time we encounter a problem.  This is so
   that we can get timing information, which requires that the QepcadB
   process be closed before its timing can be obtained.  
				
   Moreover, the cutime measurement is cummulative for all previous child
   processes.  Hence, we must do a little arithmetic on cutime to find out
   the time taken by the most recent QepcadB call.

   Tricky! *)

fun call_eadm _ _ _ Formula.True = false
  | call_eadm _ _ _ Formula.False = true
  | call_eadm opn xvars uvars fm = 
    if !trace_machine_learning then
	let val _ = (print ("\n ----------------------------------------------------");
		     print ("\n  Gathering machine learning data for an RCF problem\n");
		     print (" ----------------------------------------------------\n");
		     (* print (" F: " ^ (Formula.toString fm) ^ "\n"); *)
		     print (" - Analysing QepcadB:     "))
	    val {cutime, ...} = Posix.ProcEnv.times()
	    val prev_cutime = cutime
	    val q = Qepcad.call_qepcad'_ml opn xvars uvars fm
	    val _ = Qepcad.close_qepcad true
	    val {cutime, ...} = Posix.ProcEnv.times()
	    val qtime = cutime - prev_cutime
	    val _ = print (".")
	    val prev_time' = cutime
	    val q' = Qepcad.call_qepcad'_ml opn (CADProjO.proj_order_fm fm) uvars fm
	    val _ = Qepcad.close_qepcad true
	    val {cutime, ...} = Posix.ProcEnv.times()
	    val qtime_proj_ord = cutime - prev_time'
	    val _ = print (".\n")
	in Mathematica.mk_s_resolve_ml xvars uvars fm false q q' qtime qtime_proj_ord end
    else 	
	let val result = case !eadm of 
			     QEPCAD => Qepcad.call_qepcad' opn xvars uvars fm
			   | MATHEMATICA => if (uvars=[]) then Mathematica.mk_s_resolve xvars [] fm false else false
			   | SMT_Z3 => if (uvars=[]) then SMT.smt_unsat xvars fm else false
	    val _ = if result then num_refuted_by_eadm := !num_refuted_by_eadm + 1 else ()
	in result end;

(* Compute a univariate relaxation of a purely existential RCF
   formula.  We return a quantifier-free formula which only uses the
   Skolem constant "x".  *)

local open Formula Term in

fun univ_relax_tm (Var _) = raise (Useful.Error "Can only univ_relax purely existential RCF sentences.")
  | univ_relax_tm (Rat q) = (Rat q)
  | univ_relax_tm (Fn (_, [])) = (Fn ("x", []))
  | univ_relax_tm (Fn (func_sym, [t1, t2])) = (Fn (func_sym, [univ_relax_tm t1, univ_relax_tm t2]))
  | univ_relax_tm (Fn (func_sym, [t])) = (Fn (func_sym, [univ_relax_tm t]));

fun univ_relax_fm True = True
  | univ_relax_fm False = False
  | univ_relax_fm (Atom (p, [t])) = Atom (p, [univ_relax_tm t])
  | univ_relax_fm (Atom (p, [t1, t2])) = Atom (p, [univ_relax_tm t1, univ_relax_tm t2])
  | univ_relax_fm (Not f) = Not (univ_relax_fm f)
  | univ_relax_fm (And (f1, f2)) = And (univ_relax_fm f1, univ_relax_fm f2)
  | univ_relax_fm (Or (f1, f2)) = Or (univ_relax_fm f1, univ_relax_fm f2)
  | univ_relax_fm (Imp (f1, f2)) = Imp (univ_relax_fm f1, univ_relax_fm f2)
  | univ_relax_fm (Iff (f1, f2)) = Iff (univ_relax_fm f1, univ_relax_fm f2)
  | univ_relax_fm (Exists (_, f)) = univ_relax_fm f
  | univ_relax_fm (Forall _) = raise Useful.Error "Can only univ_relax purely existential RCF sentences.";
end;

(* Version of Call_EADM for using univariate relaxations to check SAT
   of multivariate RCF formulae.  Note that unlike call_eadm above, we
   return TRUE iff we recognize (univ. relaxation of) FM to be SAT. *)

fun call_eadm_univ_sat Formula.True = true
  | call_eadm_univ_sat Formula.False = false
  | call_eadm_univ_sat fm = 
    let val univ_relaxation = univ_relax_fm fm 
	val result = if !eadm = QEPCAD then 
			 Qepcad.call_qepcad_sat univ_relaxation
		     else Mathematica.mk_s_resolve_sat univ_relaxation
	val _ = if result then (chatting 2 andalso chat(">>> Univ_Relax filtered out SAT RCF formula!\n")) else true
    in result end;

fun non_label (_, (_,ts)) = not (null ts);

val fmlOfClause = Formula.listMkDisj o map Literal.toFormula o List.filter non_label o LiteralSet.toList;

(* Eliminate occurrences of true or false: CAD does not like them! *)

fun simpkConj fms = 
      if List.exists (fn Formula.False => true | _ => false) fms then Formula.False 
      else Formula.listMkConj (List.filter (fn Formula.True => false | _ => true) fms)

(* ---------------------------------------------------------------------- *)
(* Use Hashing to Detect Duplicates.                                      *)
(* ---------------------------------------------------------------------- *)

fun hash_literal_set_list [] = 0w0
  | hash_literal_set_list (x::xs) =
      Polyhash.hashw (LiteralSet.hash x, hash_literal_set_list xs);

val equal_literal_set_list = ListPair.all (uncurry LiteralSet.equal)

exception HASH_RCF;

(*Create a hash table for clauses, of the given size*)
fun mk_rcf_table n =
      Polyhash.mkTable (Word.toInt o hash_literal_set_list, equal_literal_set_list)
                       (n, HASH_RCF);

val rcf_full_ht = mk_rcf_table 7000
val rcf_fml_ht = mk_rcf_table 7000

fun thm_mem x = List.exists (LiteralSet.equal x);
fun thm_subset s t = List.all (fn x => thm_mem x t) s;

(*Deletes trivial equalities (constant symbol = rational number) to eliminate a
  variable prior to calling QEPCAD. Could be generalised.*)
fun is_constdef (true, ("=",[s,t])) = 
	(Term.isConst s andalso Term.isRat t) orelse (Term.isConst t andalso Term.isRat s)
  | is_constdef _ = false;

fun no_constdefs lits = LiteralSet.all (not o is_constdef) lits;

fun isOpen (false, ("<=", [_,_])) = true
  | isOpen (false, ("=", [_,_])) = true
  | isOpen _ = false

val varsInLits = 
  LiteralSet.foldl (fn (lit,s) => NameSet.union s (Literal.freeVars lit)) NameSet.empty;

fun cache_call_rcf (ncl,ths) doit =
  let val lits_ncl = LiteralSet.fromList ncl
  in
      case Polyhash.peek rcf_full_ht (lits_ncl::ths) of
      	  SOME b => (chatting 2 andalso 
      	               chat ("Cached RCF result for\n" ^ 
      	                     Formula.toString 
      	                       (simpkConj (map Literal.toFormula ncl @ map fmlOfClause ths))); 
      	             b)
      	| NONE =>
           case Polyhash.peek rcf_fml_ht [lits_ncl] of
      	      SOME ths0 =>
                if thm_subset ths0 ths then
      	            (chatting 2 andalso 
      	             chat ("Cached RCF formula (subset):\n" ^ 
      	                   Formula.toString (simpkConj (map Literal.toFormula ncl))); 
      	             true)
      	        else doit (ncl,ths)
        | NONE => doit (ncl,ths)
  end;

(*Variables in the clause being examined (cl) are taken as fixed and are therefore
  combined with constants of the clause and quantified existentially.
  Variables in the global algebraic clauses (ths) are taken as universal.
  qepcad_abs_fm could be inserted here...
*)

val last_witness = ref ([], []) : ((string list) * IntvlsFP.vr_map) ref;

fun call_rcf_conj cl ths = 
  let val ths = List.filter no_constdefs (map (LiteralSet.filter non_label) ths)
      val ncl = map Literal.negate (List.filter non_label (LiteralSet.toList cl))
                (*A CONJUNCTIVE list of negated literals*)
      val opn_ths = List.filter (LiteralSet.all isOpen) ths
      val opn_ncl = List.filter isOpen ncl
      val uvars = map varname (NameSet.toList 
                   (foldl (fn (th,s) => NameSet.union s (varsInLits th)) NameSet.empty ths))
      fun doit opn (ncl,ths) = 
	let val fm = simpkConj (map Literal.toFormula ncl @ map fmlOfClause ths)
	    val fm_skos = rev (NameSet.toList (Formula.freeSkos fm))
	    val lits_ncl = LiteralSet.fromList ncl
	    val fms_vars = map varname (NameSet.toList (varsInLits lits_ncl))
	    val xvars = (fm_skos@fms_vars)
	    (* spo: Should we compute a projection ordering? *)
	    val spo = !proj_order andalso cad_enabled() andalso 
		      null uvars andalso length xvars > 1
		      andalso not(mathematica_rcf())
	    val xvars' = if spo then CADProjO.proj_order_fm(fm) else xvars
	    val _ = spo andalso chatting 2 andalso xvars <> xvars' andalso
		    chat ("Default CAD projection order: " ^ string_tuple(xvars) ^ ", \n"
			  ^ "Revised CAD projection order: " ^ string_tuple(xvars') ^ ".\n")
	    val sat_j = if !check_icp_sat andalso (length xvars') > 1 andalso uvars = [] 
			andalso fms_vars = [] then 
			    let val (vs, b) = !last_witness in
				if (vs = xvars') andalso IntvlsFP.eval_qf_fml fm b
				then (IntvlsFP.J_Sat b) else IntvlsFP.icp_sat_on_fml fm
			    end
			else IntvlsFP.J_Unknown
	    val sat_j' = case sat_j of
			     IntvlsFP.J_Unknown => if !check_univ_rcf_sat andalso length xvars > 1
						   andalso call_eadm_univ_sat fm then 
						       IntvlsFP.J_Sat [] else IntvlsFP.J_Unknown
			   | _ => sat_j
	    val b = case sat_j' of
			IntvlsFP.J_Sat b => (if not(null b) then last_witness := (xvars', b) else (); false)
		      | IntvlsFP.J_Unsat => true
		      | IntvlsFP.J_Unknown =>
			(icp_enabled() andalso try_icp(fm)) orelse 
			(eadm_enabled() andalso call_eadm opn xvars' uvars fm)
	in  Polyhash.insert rcf_full_ht (lits_ncl::ths, b); 
	    if b then Polyhash.insert rcf_fml_ht ([lits_ncl], ths) else (); 
	    b
	end
  in
    if null uvars then
       if List.all isOpen ncl andalso length opn_ths = length ths (*open!!*)
       then cache_call_rcf (ncl,ths) (doit true)  (*F-quantifier on original formula*)
       else cache_call_rcf (opn_ncl, opn_ths) (doit true)
	    orelse cache_call_rcf (ncl,ths) (doit false)
    else cache_call_rcf (ncl,ths) (doit false)
  end;

(* Close external tools.
   If a tool generates subprocesses which won't be timed by the normal SML
   timing mechanisms, then we add this to the global ref extra_cpu_time. *)

fun close_with_time ignore_outcome =
    if cad_enabled() 
    then case !eadm of
	     QEPCAD => Qepcad.close_qepcad ignore_outcome
	   | MATHEMATICA => if not(!kill_in_progress) then
				let val mk_time = Mathematica.mk_cpu_time()
				    val _ = Mathematica.mk_close ignore_outcome
				in 
				    extra_cpu_time := Time.+(!extra_cpu_time, mk_time)
				end
			    else Mathematica.mk_close ignore_outcome
	   | SMT_Z3 => SMT.smt_close ignore_outcome
    else ();

(* Is a literal's relation symbol `<='? *)

fun is_lit_leq (_, ("<=", _)) = true
  | is_lit_leq _ = false;

(* Is a clause arithmetically tautologous?  We check this by
   attempting to refute the (conjunctive) negation of the clause.
   Note that we allow special functions in cl here! *)

fun isArithTaut cl =
    let val ncl = map Literal.negate (List.filter (is_lit_leq) (LiteralSet.toList cl))
	val lits_ncl = LiteralSet.fromList ncl
	val fm_vars = map varname (NameSet.toList (varsInLits lits_ncl))
	val fm = simpkConj (map Literal.toFormula ncl)
	val fm_skos = rev (NameSet.toList (Formula.freeSkos fm))
	val xvars = (fm_skos @ fm_vars)	
    in Mathematica.mk_s_taut_reduce xvars fm false end;
		   
end
