(* ========================================================================= *)
(* THE INTERFACE TO QEPCAD                                                   *)
(* Copyright (c) 2008 University of Cambridge, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)


structure Qepcad :> Qepcad =
struct

val qepcad_max_vars = ref 6;

fun set_qlimit n = (qepcad_max_vars := n);

open Useful;

fun chatting l = tracing {module = "Qepcad", level = l};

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
                       else qepcad_pn_term t
  | Term.Fn _ => qepcad_pn_term t; 

local open Formula
in
fun qepcad_abs_fm False = False
  | qepcad_abs_fm True = True
  | qepcad_abs_fm (Atom (p,args)) = Atom (p, map qepcad_abs_term args)
  | qepcad_abs_fm (Not p) = Not (qepcad_abs_fm p)
  | qepcad_abs_fm (And(p,q)) = And(qepcad_abs_fm p, qepcad_abs_fm q)
  | qepcad_abs_fm (Or(p,q)) = Or(qepcad_abs_fm p, qepcad_abs_fm q)

end;

val qepcad_abs_fm =
  (fn fm => 
     let val fm' = qepcad_abs_fm fm;
         val _ = chatting 3 andalso 
                 chat ("qepcad_abs_fm (" ^ Formula.toString fm ^ ") = " ^ 
                       Formula.toString fm' ^ "\n")
     in fm' end);


(* ---------------------------------------------------------------------- *)
(* Hashing for terms and literals.                                        *)
(* ---------------------------------------------------------------------- *)

val xor_words = List.foldl Word.xorb 0w0;

fun hashw_rat (r, w) =
  let val (n,d) = Rat.quotient_of_rat r 
  in  Polyhash.hashw_int (n, Polyhash.hashw_int (d, w))  end;

fun hashw_term (Term.Var v, w) = Polyhash.hashw_string (v,w)
  | hashw_term (Term.Rat r, w) = hashw_rat (r,w)
  | hashw_term (Term.Fn (f,args), w) = Polyhash.hashw_string (f, (hashw_terms (args, w)))
and hashw_terms ([], w) = w
  | hashw_terms (t::ts, w) = hashw_term (t, (hashw_terms (ts, w)));

fun hashw_atom ((f,args), w) = Polyhash.hashw_string (f, (hashw_terms (args, w)));

fun hash_literal (true, atm) = hashw_atom (atm, 0w0) 
  | hash_literal (false, atm) = hashw_atom (atm, 0w1);

fun hash_literal_set lits = xor_words (map hash_literal (LiteralSet.toList lits));

fun hash_literal_set_list [] = 0w0
  | hash_literal_set_list (x::xs) =
      Polyhash.hashw (hash_literal_set x, hash_literal_set_list xs);

val equal_literal_set_list = ListPair.all (uncurry LiteralSet.equal)

exception HASH_QEPCAD;

(*Create a hash table for clauses, of the given size*)
fun mk_qepcad_table n =
      Polyhash.mkTable (Word.toInt o hash_literal_set_list, equal_literal_set_list)
                       (n, HASH_QEPCAD);

(* ---------------------------------------------------------------------- *)
(* Generate the Textual Formula for qepcad.                               *)
(* ---------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* Printing of RCF terms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

fun varname x = "V" ^ no_underscores (Name.toString x);

fun qepcad_print_term t =
  case t of
    Term.Var x => varname x
  | Term.Rat r => Rat.toString r
  | Term.Fn (s,[]) => no_underscores s
  | Term.Fn("-",[tm]) => "(-" ^ qepcad_print_term tm ^ ")"
  | Term.Fn("^",[tm1,tm2]) => qepcad_print_term tm1 ^ "^" ^ qepcad_print_term tm2
  | Term.Fn("*",_)         => "(" ^ qepcad_print_prod t ^ ")"
  | Term.Fn("-",[tm1,tm2]) => qepcad_infix_term "-" tm1 tm2
  | Term.Fn("+",[tm1,tm2]) => qepcad_infix_term "+" tm1 tm2
  | Term.Fn(a,_) => raise Error ("qepcad_print_term: no match for " ^ a)
and qepcad_infix_term sym p q =
  "(" ^ qepcad_print_term p ^ sym ^ qepcad_print_term q ^ ")"
and qepcad_print_prod (Term.Fn("*",[tm1,tm2])) =  (*avoiding needless parentheses*)
      qepcad_print_prod tm1 ^ " " ^ qepcad_print_prod tm2
  | qepcad_print_prod t = qepcad_print_term t

(* ------------------------------------------------------------------------- *)
(* Printing of RCF atoms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

fun qepcad_print_infix_atom sym p q =
  "[" ^ qepcad_print_term p ^ sym ^ qepcad_print_term q ^ "]";

fun qepcad_print_atom (p,[x,y]) =
      if mem p ["=", "<", "<=", ">", ">="] then qepcad_print_infix_atom p x y
      else raise Error ("qepcad_print_atom1: " ^ p)
  | qepcad_print_atom (p,_) = raise Error ("qepcad_print_atom2: " ^ p);

(* ------------------------------------------------------------------------- *)
(* Printing of RCF fol formulas to qepcad.                                   *)
(* ------------------------------------------------------------------------- *)

local open Formula
in
  fun toString False = "FALSE"
    | toString True = "TRUE"
    | toString (Atom (p,args)) = qepcad_print_atom (p,args)
    | toString (Not p) = "[" ^ "~" ^ toString p ^ "]"
    | toString (And(p,q)) = qinfix "/\\ " p q
    | toString (Or(p,q)) = qinfix "\\/ " p q
    | toString (Imp(p,q)) = qinfix "==> " p q
    | toString (Iff(p,q)) = qinfix "<=> " p q
    | toString (Forall(x,p)) = qquant "A" (x,p)
    | toString (Exists(x,p)) = qquant "E" (x,p)
  and qinfix sym p q = "[" ^ toString p ^ " "^sym ^ toString q ^ "]"
  and qquant qname (x,p) = "(" ^ qname ^ " " ^ Name.toString x ^ ") " ^ toString p;
end;

(* ------------------------------------------------------------------------- *)
(* Variable list.                                                            *)
(* ------------------------------------------------------------------------- *)

fun string_tuple [] = "()"
  | string_tuple ss = "(" ^ String.concatWith "," ss ^ ")";

fun frees_in_term (Term.Var _) = []
  | frees_in_term (Term.Rat _) = []
  | frees_in_term (Term.Fn (s,[])) = [s]
  | frees_in_term (Term.Fn (f,args)) = frees_in_terms args
and frees_in_terms [] = []
  | frees_in_terms (t::ts) = Useful.union (frees_in_term t) (frees_in_terms ts);

fun vars_in_term (Term.Var x) = [varname x]
  | vars_in_term (Term.Rat _) = []
  | vars_in_term (Term.Fn (f,args)) = vars_in_terms args
and vars_in_terms [] = []
  | vars_in_terms (t::ts) = Useful.union (vars_in_term t) (vars_in_terms ts);

local open Formula
in
fun frees_in_fm False = []
  | frees_in_fm True = []
  | frees_in_fm (Atom (p,args)) = frees_in_terms args
  | frees_in_fm (Not p) = frees_in_fm p
  | frees_in_fm (And(p,q)) = Useful.union (frees_in_fm p) (frees_in_fm q)
  | frees_in_fm (Or(p,q)) = Useful.union (frees_in_fm p) (frees_in_fm q)
  | frees_in_fm fm = raise Error ("frees_in_fm: unexpected formula " ^ toString fm)

fun vars_in_fm False = []
  | vars_in_fm True = []
  | vars_in_fm (Atom (p,args)) = vars_in_terms args
  | vars_in_fm (Not p) = vars_in_fm p
  | vars_in_fm (And(p,q)) = Useful.union (vars_in_fm p) (vars_in_fm q)
  | vars_in_fm (Or(p,q)) = Useful.union (vars_in_fm p) (vars_in_fm q)
  | vars_in_fm fm = raise Error ("vars_in_fm: unexpected formula " ^ toString fm)

fun vars_in_fms [] = []
  | vars_in_fms (p::ps) = Useful.union (vars_in_fm p) (vars_in_fms ps);
end;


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
                     NONE => raise Bug "Environment variable qe not set\n"
                   | SOME s => s ^ "/bin/"
	val proc = Unix.execute(qe ^ "qepcad",["+N12000000"]) : (TextIO.instream, TextIO.outstream) Unix.proc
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
       NONE => (print "QEPCAD has terminated\n"; 
                close_qepcad false; OS.Process.exit OS.Process.failure)
     | SOME line => 
        (chatting 3 andalso chat ("QEPCAD: " ^ line);
         if String.isSubstring "Error" line then print ("QEPCAD ERROR MSG: " ^ line) else ();
         case first_substring ss line of
             SOME s => s
           | NONE => strings_in_stream ss is);  (*keep looking*)

fun await_string_in_stream s is = ignore (strings_in_stream [s] is);

fun exquant vars = String.concat (map (fn v => "(E " ^ v ^ ") ") vars);

fun uquant vars = String.concat (map (fn v => "(A " ^ v ^ ") ") vars);

(*Returns true (for success) iff QEPCAD returns FALSE*)
fun call_qepcad' [] [] fm = false    (*no variables, so abandon*)
  | call_qepcad' xvars uvars Formula.False = true
  | call_qepcad' xvars uvars Formula.True = false
  | call_qepcad' xvars uvars fm = 
   if length xvars + length uvars > !qepcad_max_vars then false
   else
   let
     val _ = chatting 2 andalso chat "Calling QEPCAD\n"
     val _ = chatting 2 andalso chat (Formula.toString fm ^ "\n")
     val (proc,from_qep,to_qep) = open_qepcad();
     fun respond_to_prompt p s = 
	  (chatting 3 andalso chat ("Prompt: " ^ p ^ "\n  sending to QEPCAD: " ^ s ^ "\n");
	   await_string_in_stream p from_qep;
	   TextIO.output (to_qep, s ^ "\n"); TextIO.flushOut to_qep)
     val varlist = string_tuple (xvars@uvars)
     and fml = exquant xvars ^ uquant uvars ^ toString fm ^ "."
     val result = if String.size fml >= 50000 
                  (*sin-cos-problem-3 creates an 80,000 character string, making QEPCAD hang,
                    but strings in excess of 20,000 characters are common.*)
                  then raise Error ("Excessive QEPCAD input, " ^ 
                               Int.toString (String.size fml) ^ " characters \n")
                  else 
                  (respond_to_prompt "Enter an informal description  between" "[]";
                   respond_to_prompt "Enter a variable list" varlist;
                   respond_to_prompt "Enter the number of free variables" "0";
                   respond_to_prompt "Enter a prenex formula" fml;
                   respond_to_prompt "Before Normalization" "go";
                   respond_to_prompt "rojection" "go";
                   	(*covers "At the end of projection phase" and "Before Projection"*)
                   respond_to_prompt "Before Choice" "go";
                   respond_to_prompt "Before Solution" "solution T";
                   strings_in_stream ["FALSE","TRUE"] from_qep)
   in
      if write_trace_file then
	  TextIO.output(open_qe_trace(), 
			Formula.toString (Formula.listMkExists(map Name.fromString xvars,fm)) ^ 
			"\nRESULT = " ^ result ^ "\n")
      else ();
      respond_to_prompt "Before Solution" "continue";  result = "FALSE"
   end
   handle IO.Io {name,function,...} => 
	     (print "IO error in QEPCAD call\n"; close_qepcad false; OS.Process.exit OS.Process.failure)
	| Error s => 
	     (print ("Exiting: Exception Error raised within QEPCAD call\n" ^ s); 
	      close_qepcad true; OS.Process.exit OS.Process.failure)
	| exn => 
	     (print "Exception raised within QEPCAD call\n"; 
	      close_qepcad true; OS.Process.exit OS.Process.failure)

fun non_label (_, (_,ts)) = not (null ts);

val fmlOfClause = Formula.listMkDisj o map Literal.toFormula o List.filter non_label o LiteralSet.toList;

(*Eliminate occurrences of true or false: QEPCAD does not like them!*)
fun simpkConj fms = 
      if List.exists (fn Formula.False => true | _ => false) fms then Formula.False 
      else Formula.listMkConj (List.filter (fn Formula.True => false | _ => true) fms)


(*Use a hash table to detect duplicates.*)
val qepcad_full_ht = mk_qepcad_table 7000
val qepcad_fml_ht = mk_qepcad_table 7000

fun thm_mem x = List.exists (LiteralSet.equal x);
fun thm_subset s t = List.all (fn x => thm_mem x t) s;

(*Deletes trivial equalities (constant symbol = rational number) to eliminate a
  variable prior to calling QEPCAD. Could be generalised.*)
fun is_constdef (Formula.Atom("=",[s,t])) = 
	(Term.isConst s andalso Term.isRat t) orelse (Term.isConst t andalso Term.isRat s)
  | is_constdef _ = false;

(*Variables in the clause being examined are taken as fixed and are therefore
  combined with constants of the clause and quantified existentially.
  Variables in the algebraic causes are taken as universal.*)
fun call_qepcad_conj cl ths = 
  let val th_fms = List.filter (not o is_constdef) (map fmlOfClause ths)
      val cl_fms = map (Literal.toFormula o Literal.negate) 
                       (List.filter non_label (LiteralSet.toList cl))
                       (*qepcad_abs_fm could be inserted here*)
      val fm = simpkConj (cl_fms @ th_fms)
      fun doit() = 
	let val b = call_qepcad' (frees_in_fm fm @ vars_in_fms cl_fms) 
				 (vars_in_fms th_fms) fm
	in  Polyhash.insert qepcad_full_ht (cl::ths, b); 
	    if b then Polyhash.insert qepcad_fml_ht ([cl], ths) else (); 
	    b
	end
  in 
      case Polyhash.peek qepcad_full_ht (cl::ths) of
      	  SOME b => (chatting 2 andalso 
      	               chat ("Cached QEPCAD result for\n" ^ Formula.toString fm ^ "\n"); 
      	             b)
      	| NONE =>
           case Polyhash.peek qepcad_fml_ht [cl] of
      	      SOME ths0 =>
                if thm_subset ths0 ths then
      	            (chatting 2 andalso 
      	             chat ("\nCached QEPCAD formula:\n" ^ 
      	                   Formula.toString (simpkConj cl_fms) ^ "\n"); 
      	             true)
      	        else doit()
        | NONE => doit()
  end;  (* Is there a danger of variable name clashes?*)

end

