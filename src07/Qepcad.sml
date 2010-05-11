(* ========================================================================= *)
(* THE INTERFACE TO QEPCAD                                                   *)
(* Copyright (c) 2008 University of Cambridge, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)


structure Qepcad :> Qepcad =
struct

val qepcad_max_vars = ref 6;

fun set_qlimit n = (qepcad_max_vars := n);

open Useful;

fun chatting l = tracing {module = "Resolution", level = l};

val write_trace_file = false;

(* ---------------------------------------------------------------------- *)
(* Generate the Textual Formula for qepcad.                               *)
(* ---------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* Printing of RCF terms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

val no_ = String.translate (fn c => if c = #"_" then "" else str c);

fun varname x = "V" ^ no_ (Name.toString x);

fun qepcad_print_term t =
  case t of
    Term.Var x => varname x
  | Term.Fn("rational",_) => Rat.string_of_rat (Option.valOf (Poly.dest_rational t))
  | Term.Fn("/", _) =>       Rat.string_of_rat (Option.valOf (Poly.dest_rational t))
  | Term.Fn (s,[]) =>   (*FIXME: why not just return s? Problem with sign?*)
       (case (IntInf.fromString s) of NONE => s
	  | SOME n => Rat.string_of_rat (Rat.rat_of_intinf n))
  | Term.Fn("-",[tm]) => "(-" ^ qepcad_print_term tm ^ ")"
  | Term.Fn("^",[tm1,tm2]) => qepcad_infix_term "^" tm1 tm2
  | Term.Fn("*",[tm1,tm2]) => qepcad_infix_term " " tm1 tm2
  | Term.Fn("-",[tm1,tm2]) => qepcad_infix_term "-" tm1 tm2
  | Term.Fn("+",[tm1,tm2]) => qepcad_infix_term "+" tm1 tm2
  | Term.Fn(a,_) => raise Error ("qepcad_print_term: no match for " ^ a)
and qepcad_infix_term sym p q =
  "(" ^ qepcad_print_term p ^ sym ^ qepcad_print_term q ^ ")";


(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)
(*
qepcad_print_term (Term.Var "1");
qepcad_print_term (Term.Fn("^",[Term.Fn("^",[Term.Var "1",Term.Var "1"]),Term.Fn("^",[Term.Var "1",Term.Var "1"])]));
qepcad_print_term (Term.Fn("^",[Term.Fn("^",[Term.Var "1",Term.Var "1"]),Term.Rat Rat.one]));
qepcad_print_term (Term.Fn("^",[Term.Fn("-",[Term.Rat Rat.one, Term.Fn("*",[Term.Fn("-",[Term.Fn("+",[Term.Var "x", Term.Var "y"]),Term.Fn("2",[])])])])]));
*)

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
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)
(*
qepcad_print_atom (Formula.Atom ("<", [Term.Var "1", Term.Var "1"]));
*)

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
  (* Example.                                                                  *)
  (* ------------------------------------------------------------------------- *)
  (*
  toString (Atom (Formula.Atom ("<", [Term.Var "1", Term.Var "1"])));
  toString (Fol.parse"~(forall x. P(x)) <=> exists y. ~P(y)");
  *)
  (* ------------------------------------------------------------------------- *)
  (* Examples in the main text.                                                *)
  (* ------------------------------------------------------------------------- *)
  
  (*toString (Fol.parse"forall x y. exists z. x < z /\\ y < z");
  toString (Fol.parse"exists x. exists y. exists z. y < z /\\ y < z");
  toString (Fol.parse"~(forall x. P(x)) <=> exists y. ~P(y)");
  *)

 (* ------------------------------------------------------------------------- *)
(* Variable list.                                                            *)
(* ------------------------------------------------------------------------- *)

fun string_tuple [] = "()"
  | string_tuple ss = "(" ^ String.concatWith "," ss ^ ")";

fun frees_in_term (Term.Var x) = []
  | frees_in_term (Term.Fn (s,[])) = 
      (case IntInf.fromString s of SOME _ => [] | NONE => [s])  (*exclude numbers!!*)
  | frees_in_term (Term.Fn (f,args)) = frees_in_terms args
and frees_in_terms [] = []
  | frees_in_terms (t::ts) = Useful.union (frees_in_term t) (frees_in_terms ts);

fun vars_in_term (Term.Var x) = [varname x]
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

exception Crash and CPU_Exceeded;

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
                     NONE => die "Environment variable qe not set\n"
                   | SOME s => s ^ "/bin/"
	val proc = Unix.execute(qe ^ "qepcadd",["+N12000000"]) : (TextIO.instream, TextIO.outstream) Unix.proc
	val (instr,outstr) = Unix.streamsOf proc
      in 
      	qe_proc := SOME (proc,instr,outstr); (proc,instr,outstr)
      end;

fun close_qepcad ignore_outcome = case !qe_proc of
    SOME (proc,instr,outstr) =>
      let
	val _ = Unix.kill (proc, Posix.Signal.kill)
	val status = Unix.fromStatus (Unix.reap proc)
      in 
        TextIO.closeOut outstr; TextIO.closeIn instr; 
	if ignore_outcome orelse mem status [Unix.W_EXITED, Unix.W_SIGNALED 9] then () 
	else if status = Unix.W_SIGNALED sigxcpu
	then (print ("Processor time limit exceeded for QEPCAD\n"); 
	      OS.Process.exit OS.Process.failure)
	else (print ("****ERROR: exit status = " ^ stringOfStatus status ^ "\n"); raise Crash)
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
     val _ = chatting 2 andalso chat ("\nCalling QEPCAD\n" ^ Formula.toString fm ^ "\n")
     val (proc,from_qep,to_qep) = open_qepcad();
     fun respond_to_prompt p s = 
	  (chatting 3 andalso chat ("Prompt: " ^ p ^ "\n  sending to QEPCAD: " ^ s ^ "\n");
	   await_string_in_stream p from_qep;
	   TextIO.output (to_qep, s ^ "\n"); TextIO.flushOut to_qep)
     val varlist = string_tuple (xvars@uvars)
     and fml = exquant xvars ^ uquant uvars ^ toString fm ^ "."
     val result = (respond_to_prompt "Enter an informal description  between" "[]";
                   respond_to_prompt "Enter a variable list" varlist;
                   respond_to_prompt "Enter the number of free variables" "0";
                   respond_to_prompt "Enter a prenex formula" fml;
                   respond_to_prompt "Before Normalization" "go";
                   respond_to_prompt "rojection" "go";
                   	(*covers "At the end of projection phase" and ""Before Projection""*)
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
	     (print ("Exception Error raised within QEPCAD call\n" ^ s); 
	      close_qepcad true; raise (Error s))
	| exn => 
	     (print "Exception raised within QEPCAD call\n"; 
	      close_qepcad true; raise exn)

val fmlOfClause = Formula.listMkDisj o map Literal.toFormula o LiteralSet.toList;

(*Eliminate occurrences of true or false: QEPCAD does not like them!*)
fun simpkConj fms = 
      if List.exists (fn Formula.False => true | _ => false) fms then Formula.False 
      else Formula.listMkConj (List.filter (fn Formula.True => false | _ => true) fms)

(*Variables in the clause being examined are taken as fixed and are therefore
  combined with constants of the clause and quantified existentially.
  Variables in the algebraic causes are taken as universal.*)
fun call_qepcad_conj cl ths = 
  let val th_fms = map fmlOfClause ths
      val cl_fms = map (Literal.toFormula o Literal.negate) (LiteralSet.toList cl)
      val fm = simpkConj (cl_fms @ th_fms)
  in call_qepcad' (frees_in_fm fm @ vars_in_fms cl_fms) (vars_in_fms th_fms) fm  
  end;  (* Is there a danger of variable name clashes?*)


(*<<(exists u. (~~(u<=1) /\(((2+(u*u))=(u*2)) /\(~(u<=0) /\(~((u*(u*(u*u)))<=0) /\((1<=u) /\(u<=4)))))))>>
<<(exists v u. (~~(u<=1) /\(((2+(u*u))<=(u*2)) /\(((v*v)=(4+(u*u))) /\((0<=u) /\((u<=4) /\(0<=v)))))))>>

call_qepcad "(u)" "(E u) [[~[~[u<=1]]] /\\ (2+(u u))<=(u 2)]";

call_qepcad "(u)" "(E u) [ [~ [~ [u<=1]]] /\\ (((2+(u u))=(u 2)) /\\ ([~[u<=0]] /\\ ([~[(u (u (u u)))<=0]] /\\ ((1<=u) /\\ (u<=4)))))]";

call_qepcad "(u,v)" "(E u)(E v)[ [~ [~ [u<=1]]] /\\ [(2+(u u))=(u 2)] /\\ [[~[u<=0]] /\\ [[~[(u (u (u u)))<=0]] /\\ [[1<=u] /\\ [u<=4]]]]]";

call_qepcad "(u)" "(E u) [~[~ [u ((2+(u 2))+(u ((4+(u 3))+(u 2))))<=0]]]";
*)
(*call_qepcad "(u)" "(E u) [~ [u ((2+(u 2))+(u ((4+(u 3))+(u 2))))<=0]]";*)

(*call_qepcad "(v,u)" "(E v)(E u) [[~ [u ((2+(v 2))+(u ((4+(v 3))+(u 2))))<=0]] /\\ [~ [(2+(u (4+(u 2))))<=0]] /\\ [~ [v<=0]] /\\ [~ [1<=u]] /\\ [~ [0<=u]] /\\ [0<=(1+(u 2))] /\\ [1+u = v v] /\\ [u<=0] /\\ [0<=v]]";*)

end

