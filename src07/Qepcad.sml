(* ========================================================================= *)
(* THE INTERFACE TO QEPCAD                                                   *)
(* Copyright (c) 2008 University of Cambridge, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)


structure Qepcad :> Qepcad =
struct

(* Datatype for ICP / CAD cooperation setting *)

datatype rcf_pt = QEPCAD_ONLY | ICP_THEN_QEPCAD | ICP_ONLY;

val qepcad_max_vars = ref 6;

val rcf_proc = ref QEPCAD_ONLY;

val proj_order = ref true;

fun set_qlimit n = (qepcad_max_vars := n);

open Useful;

fun set_rcf_proc (x) = 
    (if ((x = ICP_THEN_QEPCAD orelse x = ICP_ONLY) 
	 andalso not(IntvlsFP.check_fp_rm_works())) then	 
	 raise Error "To use ICP, you must upgrade Poly/ML to the latest development branch."
     else
	 case x of
	     QEPCAD_ONLY => chat "Enabled QepcadB only (no ICP).\n"
	   | ICP_THEN_QEPCAD => chat "Enabled ICP followed by QepcadB.\n"
	   | ICP_ONLY => chat "Enabled ICP only (no CAD).\n";
     rcf_proc := x);

fun icp_enabled () = 
    !rcf_proc = ICP_THEN_QEPCAD orelse !rcf_proc = ICP_ONLY;

fun qepcad_enabled () = 
    !rcf_proc = QEPCAD_ONLY orelse !rcf_proc = ICP_THEN_QEPCAD;

fun set_proj_order b = 
    (chatting 1 andalso chat ("CAD projection ordering := " ^ Bool.toString b);
     proj_order := b);


val write_trace_file = false;

val no_underscores = String.translate (fn c => if c = #"_" then "" else str c);

(* ---------------------------------------------------------------------- *)
(* Abstraction of a Formula for qepcad.                                   *)
(* ---------------------------------------------------------------------- *)

(* The following code is unused, and doesn't handle rational numbers! *)

(*Creates a constant from a term, in order to perform abstraction.*)
fun qepcad_pn (Term.Var v) = [v]
  | qepcad_pn (Term.Fn("+", args)) = qepcad_pn_args "sum" args
  | qepcad_pn (Term.Fn("-", [x]))  = qepcad_pn_args "neg" [x]
  | qepcad_pn (Term.Fn("-", args)) = qepcad_pn_args "diff" args
  | qepcad_pn (Term.Fn("*", args)) = qepcad_pn_args "prod" args
  | qepcad_pn (Term.Fn("/", args)) = qepcad_pn_args "quo" args
  | qepcad_pn (Term.Fn("^", args)) = qepcad_pn_args "expt" args
  | qepcad_pn (Term.Fn(f, args)) = qepcad_pn_args f args
  | qepcad_pn _ = raise Bug "Qepcad.qepcad_pn"
and qepcad_pn_args f args = f :: List.concat (map qepcad_pn args);

fun qepcad_pn_term t = Term.Fn(no_underscores (String.concatWith "Q" (qepcad_pn t)), []);

fun qepcad_abs_term t =
  case t of
    Term.Var _ => t
  | Term.Rat _ => t
  | Term.Fn (s,[]) => t
  | Term.Fn("/", _) => t
  | Term.Fn("^",[t1,t2]) => if Poly.is_natural t2 then Term.Fn("^", [qepcad_abs_term t1, t2]) 
                            else qepcad_pn_term t
  | Term.Fn(f,args) => if mem f Poly.algebraic_ops then Term.Fn(f, map qepcad_abs_term args) 
                       else qepcad_pn_term t;

local open Formula
in
fun qepcad_abs_fm False = False
  | qepcad_abs_fm True = True
  | qepcad_abs_fm (Atom (p,args)) = Atom (p, map qepcad_abs_term args)
  | qepcad_abs_fm (Not p) = Not (qepcad_abs_fm p)
  | qepcad_abs_fm (And(p,q)) = And(qepcad_abs_fm p, qepcad_abs_fm q)
  | qepcad_abs_fm (Or(p,q)) = Or(qepcad_abs_fm p, qepcad_abs_fm q)
  | qepcad_abs_fm _ = raise Bug "Qepcad.qepcad_abs_fm"

end;

val qepcad_abs_fm =
  (fn fm => 
     let val fm' = qepcad_abs_fm fm;
         val _ = chatting 3 andalso 
                 chat ("qepcad_abs_fm (" ^ Formula.toString fm ^ ") = " ^ 
                       Formula.toString fm' ^ "\n")
     in fm' end);


(* ---------------------------------------------------------------------- *)
(* Generate the Textual Formula for qepcad.                               *)
(* ---------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* Printing of RCF terms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

fun varname x = "V" ^ no_underscores (Name.toString x);

fun cons s (ln::lns) = (s^ln) :: lns
  | cons s [] = [s];

fun qepcad_print_term (t, lns) =
  case t of
    Term.Var x => cons (varname x) lns
  | Term.Rat r => cons (Rat.toString r) lns
  | Term.Fn (s,[]) => cons (no_underscores s) lns
  | Term.Fn("-",[tm]) => cons "(-" (qepcad_print_term (tm, cons ")" lns))
  | Term.Fn("^",[tm1,tm2]) => qepcad_print_term (tm1, cons "^" (qepcad_print_term (tm2, lns)))
  | Term.Fn("*",_)         => cons "(" (qepcad_print_prod (t, cons ")" lns))
  | Term.Fn("-",[tm1,tm2]) => qepcad_infix_term "-" tm1 tm2 lns
  | Term.Fn("+",[tm1,tm2]) => qepcad_infix_term "+" tm1 tm2 lns
  | Term.Fn(a,_) => raise Error ("qepcad_print_term: no match for " ^ a)
and qepcad_infix_term sym x y lns =
       cons "(" (qepcad_print_term (x, cons sym (qepcad_print_term (y, cons ")" lns))))
and qepcad_print_prod (Term.Fn("*",[tm1,tm2]), lns) =  (*avoiding needless parentheses*)
      qepcad_print_prod (tm1, cons " " (qepcad_print_prod (tm2,lns)))
  | qepcad_print_prod (Term.Rat r, lns) = cons ("(" ^ Rat.toString r ^ ")") lns
      (*e.g. x (-1), not x -1 !!*)
  | qepcad_print_prod tlns = qepcad_print_term tlns

(* ------------------------------------------------------------------------- *)
(* Printing of RCF atoms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

fun qepcad_print_atom (rel, [x,y], lns) =
      cons "[" (qepcad_print_term (x, cons rel (qepcad_print_term (y, cons "]" lns))))
  | qepcad_print_atom (p,_, _) = raise Error ("qepcad_print_atom2: " ^ p);

(* ------------------------------------------------------------------------- *)
(* Printing of RCF fol formulas to qepcad.                                   *)
(* ------------------------------------------------------------------------- *)

local open Formula
in
  fun fml_lines (False,lns) = cons "FALSE" lns
    | fml_lines (True,lns)  = cons "TRUE" lns
    | fml_lines (Atom (p,args), lns) = qepcad_print_atom (p, args, lns)
    | fml_lines (Not (Atom ("=",args)), lns) = qepcad_print_atom (" /=", args, lns)
    | fml_lines (Not (Atom ("<=",args)), lns) = qepcad_print_atom ("<", rev args, lns)
    | fml_lines (Not p, lns)   = cons "[~" (fml_lines (p, cons "]" lns))
    | fml_lines (And(p,q), lns)    = qinfix "/\\ " p q lns
    | fml_lines (Or(p,q), lns)     = qinfix "\\/ " p q lns
    | fml_lines (Imp(p,q), lns)    = qinfix "==> " p q lns
    | fml_lines (Iff(p,q), lns)    = qinfix "<=> " p q lns
    | fml_lines (Forall(x,p), lns) = qquant "A" (x,p) lns
    | fml_lines (Exists(x,p), lns) = qquant "E" (x,p) lns 
  and qinfix sym p q (lns) = cons "[" (fml_lines (p, sym :: fml_lines (q, cons "]" lns)))
  and qquant qname (x,p) lns = cons ("(" ^ qname ^ Name.toString x ^ ") ") (fml_lines(p,lns));
end;

(* ------------------------------------------------------------------------- *)
(* Variable list.                                                            *)
(* ------------------------------------------------------------------------- *)

fun string_tuple [] = "()"
  | string_tuple ss = "(" ^ String.concatWith "," ss ^ ")";

(* ---------------------------------------------------------------------- *)
(* Calling qepcad from ML.                                                *)
(* ---------------------------------------------------------------------- *)

fun string_of_signal s =
  if s = Posix.Signal.hup then "Hangup"
  else if s = Posix.Signal.ill then "Illegal instruction"
  else if s = Posix.Signal.int then "Interrupt"
  else if s = Posix.Signal.kill then "Kill"
  else if s = Posix.Signal.segv then "Segmentation violation"
  else if s = Posix.Signal.bus then "Bus error"
  else "signalled " ^ SysWord.toString (Posix.Signal.toWord s);

local open Unix
in
fun stringOfStatus W_EXITED = "exited"
  | stringOfStatus (W_EXITSTATUS w) = "exit " ^ Word8.toString w
  | stringOfStatus (W_SIGNALED s) = string_of_signal s
  | stringOfStatus (W_STOPPED w) = "stopped";
end;

(*Signal: subprocess cpu time limit exceeded*)
val sigxcpu = Posix.Signal.fromWord (SysWord.fromInt 24);

(** Code to generate trace output in a separate file. **)
val qe_trace = ref (NONE : TextIO.outstream option);

fun open_qe_trace() = case !qe_trace of
    SOME os => os
  | NONE =>
      let val {base,...} = OS.Path.splitBaseExt
                             (List.last (CommandLine.arguments ()) handle Empty => "XXX")
          val os = TextIO.openOut(base ^ ".trace");
      in  qe_trace := SOME os; os  
      end;

(** Code to manage the separate process that runs QEPCAD **)

val qe_proc = ref (NONE : ((TextIO.instream, TextIO.outstream) Unix.proc * TextIO.instream * TextIO.outstream) option);

fun open_qepcad() = case !qe_proc of
    SOME pio => pio
  | NONE =>
      let
        val qe = case OS.Process.getEnv"qe" of
                     NONE => die "Environment variable qe not set"
                   | SOME s => s ^ "/bin/"
	val proc = Unix.execute(qe ^ "qepcad",["+N18000000","-noecho"]) : (TextIO.instream, TextIO.outstream) Unix.proc
	val (instr,outstr) = Unix.streamsOf proc
      in 
      	qe_proc := SOME (proc,instr,outstr); (proc,instr,outstr)
      end;

(*We don't want orphaned QEPCAD processes piling up...*)
fun close_qepcad ignore_outcome = case !qe_proc of
    SOME (proc,instr,outstr) =>
      let
	val _ = Unix.kill (proc, Posix.Signal.kill)
	val status = Unix.fromStatus (Unix.reap proc)
      in 
	if ignore_outcome orelse mem status [Unix.W_EXITED, Unix.W_SIGNALED 9] then () 
	else if status = Unix.W_SIGNALED sigxcpu
	then print "Processor time limit exceeded for QEPCAD\n"
	else print ("****ERROR: exit status = " ^ stringOfStatus status ^ "\n")
      end
  | NONE => ();

fun first_substring [] line = NONE
  | first_substring (s::ss) line = 
      if String.isSubstring s line then SOME s 
      else first_substring ss line;

(*Return the first matched string in QEPCAD's output*)
fun strings_in_stream ss is =
   case TextIO.inputLine is of
       NONE => raise Error "QEPCAD has unexpectedly terminated"
     | SOME line => 
        (chatting 3 andalso chat ("QEPCAD: " ^ line);
         if String.isSubstring "Error" line 
         then raise Bug ("QEPCAD ERROR MSG: " ^ line) else ();
         case first_substring ss line of
             SOME s => s
           | NONE => strings_in_stream ss is);  (*keep looking*)

fun await_string_in_stream s is = ignore (strings_in_stream [s] is);

fun exquant vars = String.concat (map (fn v => "(E " ^ v ^ ") ") vars);

(*"For infinitely many" quantifier: sound to use if the solution set is open.*)
fun fexquant vars = String.concat (map (fn v => "(F " ^ v ^ ") ") vars);

fun uquant vars = String.concat (map (fn v => "(A " ^ v ^ ") ") vars);

fun out_lines (ost,[]) = TextIO.output (ost, "\n")
  | out_lines (ost,s::ss) = 
      (chatting 3 andalso chat s; TextIO.output (ost, s); out_lines (ost,ss));

(* Total number of RCF formulas refuted by QepcadB *)

val rcf_refuted_q = ref 0;

(* Total number of RCF formulas refuted by ICP *)

val rcf_refuted_i = ref 0;

(* Attempt ICP on a formula: We return TRUE iff ICP refutes the formula. *)

local open IntvlsFP in
fun try_icp fm = 
    (chatting 3 andalso chat("\n\nIn TRY_ICP!\n Formula for ICP: " ^ Formula.toString(fm) ^ ".\n\n");
     let val result = bap_on_fml(fm, 5, 2, 2)
	 val _ = chatting 3 andalso chat("\nFinished ICP!\n") in
	 case result of
	     BAP_EMPTY => (chatting 1 andalso 
			   chat("\n\n\n*** Branch-and-prune ICP refuted an RCF formula! ***\n\n\n");
			   rcf_refuted_i := !rcf_refuted_i + 1;
			   true)
	   | _ => false 
     end)
end;

(*Returns true (for success) iff QEPCAD returns FALSE*)
fun call_qepcad' _ xvars uvars Formula.False = true
  | call_qepcad' _ xvars uvars Formula.True = false
  | call_qepcad' _ [] [] _ = false    (*no variables, so abandon*)
  | call_qepcad' opn xvars uvars fm = 
   if length xvars + length uvars > !qepcad_max_vars then false
   else
   let
     val varlist = string_tuple (xvars@uvars)
     and qnt = if opn then fexquant xvars else exquant xvars ^ uquant uvars
     val fml = qnt :: fml_lines (fm, ["."])
     val _ = chatting 2 andalso chat ("Calling QEPCAD " ^ qnt ^ "\n " ^ 
                                      Formula.toString fm)
     val (proc,from_qep,to_qep) = open_qepcad();
     fun respond_to_prompt p ss = 
	  (chatting 3 andalso chat ("Prompt: " ^ p);
	   await_string_in_stream p from_qep;
	   out_lines (to_qep,ss))
     val result = (respond_to_prompt "Enter an informal description  between" ["[]"];
                   respond_to_prompt "Enter a variable list" [varlist];
                   respond_to_prompt "Enter the number of free variables" ["0"];
                   respond_to_prompt "Enter a prenex formula" fml;
                   respond_to_prompt "Before Normalization" ["go"];
                   respond_to_prompt "rojection" ["go"];
                   	(*covers "At the end of projection phase" and "Before Projection"*)
                   respond_to_prompt "Before Choice" ["go"];
                   respond_to_prompt "Before Solution" ["solution T"];
                   strings_in_stream ["FALSE","TRUE"] from_qep)
   in
      if write_trace_file then
	  TextIO.output(open_qe_trace(), 
			Formula.toString (Formula.listMkExists(map Name.fromString xvars,fm)) ^ 
			"\nRESULT = " ^ result ^ "\n")
      else ();
      respond_to_prompt "Before Solution" ["continue"];  
      let val res = (result = "FALSE")
	  val _ = if res then rcf_refuted_q := !rcf_refuted_q + 1 else ()
      in res end
   end;

fun non_label (_, (_,ts)) = not (null ts);

val fmlOfClause = Formula.listMkDisj o map Literal.toFormula o List.filter non_label o LiteralSet.toList;

(*Eliminate occurrences of true or false: QEPCAD does not like them!*)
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

exception HASH_QEPCAD;

(*Create a hash table for clauses, of the given size*)
fun mk_qepcad_table n =
      Polyhash.mkTable (Word.toInt o hash_literal_set_list, equal_literal_set_list)
                       (n, HASH_QEPCAD);

val qepcad_full_ht = mk_qepcad_table 7000
val qepcad_fml_ht = mk_qepcad_table 7000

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

fun cache_call_qepcad (ncl,ths) doit =
  let val lits_ncl = LiteralSet.fromList ncl
  in
      case Polyhash.peek qepcad_full_ht (lits_ncl::ths) of
      	  SOME b => (chatting 2 andalso 
      	               chat ("Cached QEPCAD result for\n" ^ 
      	                     Formula.toString 
      	                       (simpkConj (map Literal.toFormula ncl @ map fmlOfClause ths))); 
      	             b)
      	| NONE =>
           case Polyhash.peek qepcad_fml_ht [lits_ncl] of
      	      SOME ths0 =>
                if thm_subset ths0 ths then
      	            (chatting 2 andalso 
      	             chat ("Cached QEPCAD formula (subset):\n" ^ 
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
fun call_qepcad_conj cl ths = 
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
	    val spo = !proj_order andalso qepcad_enabled() andalso 
		      null uvars andalso length xvars > 1
	    val xvars' = if spo then CADProjO.proj_order_fm(fm) else xvars
	    val _ = spo andalso chatting 2 andalso xvars <> xvars' andalso
		    chat ("Default CAD projection order: " ^ string_tuple(xvars) ^ ", \n"
			  ^ "Revised CAD projection order: " ^ string_tuple(xvars') ^ ".\n") 
	    val b = (icp_enabled() andalso try_icp(fm)) orelse 
		    (qepcad_enabled() andalso call_qepcad' opn xvars' uvars fm)
	in  Polyhash.insert qepcad_full_ht (lits_ncl::ths, b); 
	    if b then Polyhash.insert qepcad_fml_ht ([lits_ncl], ths) else (); 
	    b
	end
  in
    if null uvars then
       if List.all isOpen ncl andalso length opn_ths = length ths (*open!!*)
       then cache_call_qepcad (ncl,ths) (doit true)  (*F-quantifier on original formula*)
       else cache_call_qepcad (opn_ncl, opn_ths) (doit true)
	    orelse cache_call_qepcad (ncl,ths) (doit false)
    else cache_call_qepcad (ncl,ths) (doit false)
  end;

end
