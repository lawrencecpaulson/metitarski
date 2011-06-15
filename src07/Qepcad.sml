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
  | Term.Rat r => (Rat.toString r) :: lns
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
      if mem rel ["=", "<", "<=", ">", ">="] then 
        cons "[" (qepcad_print_term (x, rel :: qepcad_print_term (y, cons "]" lns)))
      else raise Error ("Unexpected relation in qepcad_print_atom: " ^ rel)
  | qepcad_print_atom (p,_, _) = raise Error ("qepcad_print_atom2: " ^ p);

(* ------------------------------------------------------------------------- *)
(* Printing of RCF fol formulas to qepcad.                                   *)
(* ------------------------------------------------------------------------- *)

local open Formula
in
  fun fml_lines (False,lns) = cons "FALSE" lns
    | fml_lines (True,lns)  = cons "TRUE" lns
    | fml_lines (Atom (p,args), lns) = qepcad_print_atom (p, args, lns)
    | fml_lines (Not p, lns)   = cons "[~" (fml_lines (p, cons "]" lns))
    | fml_lines (And(p,q), lns)    = qinfix "/\\ " p q lns
    | fml_lines (Or(p,q), lns)     = qinfix "\\/ " p q lns
    | fml_lines (Imp(p,q), lns)    = qinfix "==> " p q lns
    | fml_lines (Iff(p,q), lns)    = qinfix "<=> " p q lns
    | fml_lines (Forall(x,p), lns) = qquant "A" (x,p) lns
    | fml_lines (Exists(x,p), lns) = qquant "E" (x,p) lns 
  and qinfix sym p q (lns) = cons "[" (fml_lines (p, cons sym (fml_lines (q, cons "]" lns))))
  and qquant qname (x,p) lns = cons ("(" ^ qname ^ Name.toString x ^ ") ") (fml_lines(p,lns));
end;

(* ------------------------------------------------------------------------- *)
(* Variable list.                                                            *)
(* ------------------------------------------------------------------------- *)

fun string_tuple [] = "()"
  | string_tuple ss = "(" ^ String.concatWith "," ss ^ ")";

fun vars_in_fms fms = map varname (NameSet.toList (Formula.freeVarsList fms));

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
       NONE => raise Error "QEPCAD has unexpectedly terminated"
     | SOME line => 
        (chatting 3 andalso chat ("QEPCAD: " ^ line);
         if String.isSubstring "Error" line 
         then raise Bug ("QEPCAD ERROR MSG: " ^ line) else ();
         case first_substring ss line of
             SOME s => s
           | NONE => strings_in_stream ss is);  (*keep looking*)

fun await_string_in_stream s is = ignore (strings_in_stream [s] is);

(*If the solution set is necessarily open, then the F-quantifier can be used:
  "There exist infinitely many..."*)
local open Formula
in
  fun isOpen False = true
    | isOpen True = true
    | isOpen (And(p,q))   = isOpen p andalso isOpen q
    | isOpen (Or(p,q))    = isOpen p andalso isOpen q
    | isOpen (Not (Atom ("<=", [_,_]))) = true
    | isOpen (Not (Atom ("=", [_,_]))) = true
    | isOpen _ = false

  fun mkConj (True, fm) = fm
    | mkConj (fm, True) = fm
    | mkConj (False, fm) = False
    | mkConj (fm, False) = False
    | mkConj (fm1,fm2) = And(fm1,fm2)

  fun mkDisj (False, fm) = fm
    | mkDisj (fm, False) = fm
    | mkDisj (True, fm) = True
    | mkDisj (fm, True) = True
    | mkDisj (fm1,fm2) = Or(fm1,fm2)

  (*Eliminate occurrences of true or false: QEPCAD does not like them!*)
  fun simpkConj fms =
      case rev fms of [] => True | fm :: fms => foldl mkConj fm fms

  fun weaken2Open False = False
    | weaken2Open True = True
    | weaken2Open (And(p,q))   = mkConj (weaken2Open p, weaken2Open q)
    | weaken2Open (Or(p,q))    = mkDisj (weaken2Open p, weaken2Open q)
    | weaken2Open (fm as Not (Atom ("<=", [_,_]))) = fm
    | weaken2Open (fm as Not (Atom ("=", [_,_]))) = fm
    | weaken2Open _ = True

end;

fun exquant vars = String.concat (map (fn v => "(E " ^ v ^ ") ") vars);

(*"For infinitely many" quantifier: sound to use if the solution set is open.*)
fun fexquant vars = String.concat (map (fn v => "(F " ^ v ^ ") ") vars);

fun uquant vars = String.concat (map (fn v => "(A " ^ v ^ ") ") vars);

fun out_lines (ost,[]) = TextIO.output (ost, "\n")
  | out_lines (ost,s::ss) = 
      (chatting 3 andalso chat s; TextIO.output (ost, s); out_lines (ost,ss));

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
      respond_to_prompt "Before Solution" ["continue"];  result = "FALSE"
   end;

fun non_label (_, (_,ts)) = not (null ts);

val fmlOfClause = Formula.listMkDisj o map Literal.toFormula o List.filter non_label o LiteralSet.toList;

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
      val uvars = vars_in_fms th_fms
      fun doing opn fm = 
	let val fm_skos = rev (NameSet.toList (Formula.freeSkos fm))
	    val fms_vars = vars_in_fms (if opn then List.filter isOpen cl_fms else cl_fms)
	    val b = call_qepcad' opn (fm_skos@fms_vars) uvars fm
	in  Polyhash.insert qepcad_full_ht (cl::ths, b); 
	    if b then Polyhash.insert qepcad_fml_ht ([cl], ths) else (); 
	    b
	end
      val fm = simpkConj (cl_fms @ th_fms)
      fun doit() = 
        if null uvars then
           if isOpen fm 
           then doing true fm (*F-quantifier on original formula*)
           else doing true (weaken2Open fm) orelse doing false fm
        else doing false fm
  in 
      case Polyhash.peek qepcad_full_ht (cl::ths) of
      	  SOME b => (chatting 2 andalso 
      	               chat ("Cached QEPCAD result for\n" ^ Formula.toString fm); 
      	             b)
      	| NONE =>
           case Polyhash.peek qepcad_fml_ht [cl] of
      	      SOME ths0 =>
                if thm_subset ths0 ths then
      	            (chatting 2 andalso 
      	             chat ("Cached QEPCAD formula:\n" ^ 
      	                   Formula.toString (simpkConj cl_fms)); 
      	             true)
      	        else doit()
        | NONE => doit()
  end;  (* Is there a danger of variable name clashes?*)

end

