(* ========================================================================= *)
(* THE INTERFACE TO QEPCAD                                                   *)
(* Copyright (c) 2008 University of Cambridge, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)


structure Qepcad :> Qepcad =
struct

open Useful;

fun chatting l = tracing {module = "Resolution", level = l};

(* ---------------------------------------------------------------------- *)
(* Generate the Textual Formula for qepcad.                               *)
(* ---------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* Printing of RCF terms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

fun do_string_list f l =
  case l of
    [] => ""
  | h::t => f h ^ do_string_list f t;

fun qepcad_print_term t =
  case t of
    Term.Var x => x
  | Term.Fn("rational",_) => Rat.string_of_rat (Option.valOf (Poly.dest_rational t))
  | Term.Fn("/", _) =>       Rat.string_of_rat (Option.valOf (Poly.dest_rational t))
  | Term.Fn (s,[]) =>
       (case (IntInf.fromString s) of NONE => s   (*???Constants are mapped to vars?*)
	  | SOME n => Rat.string_of_rat (Rat.rat_of_intinf n))
  | Term.Fn("-",[tm]) => "(-" ^ qepcad_print_term tm ^ ")"
  | Term.Fn("^",[tm1,tm2]) => qepcad_print_infix_term "^" tm1 tm2
  | Term.Fn("*",[tm1,tm2]) => qepcad_print_infix_term " " tm1 tm2
  | Term.Fn("-",[tm1,tm2]) => qepcad_print_infix_term "-" tm1 tm2
  | Term.Fn("+",[tm1,tm2]) => qepcad_print_infix_term "+" tm1 tm2
  | Term.Fn("::",[tm1,tm2]) => qepcad_print_infix_term "::" tm1 tm2
  | Term.Fn(f,args) => qepcad_print_fargs f args
and qepcad_print_fargs f [] = f
  | qepcad_print_fargs f (t::ts) =
      f ^ "(" ^ qepcad_print_term t 
	^ do_string_list (fn t => ", " ^ qepcad_print_term t) ts ^ ")"
and qepcad_print_infix_term sym p q =
  "(" ^ qepcad_print_term p ^ sym ^ qepcad_print_term q ^ ")";


fun qepcad_print_infix_atom sym p q =
  "[" ^ qepcad_print_term p ^ sym ^ qepcad_print_term q ^ "]";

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

fun qepcad_print_atom (p,args) =
  if mem p ["=", "<", "<=", ">", ">="] andalso length args = 2
  then qepcad_print_infix_atom p (hd args) (hd (tl args))
  else qepcad_print_fargs p args;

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
  and qquant qname (x,p) = "(" ^ qname ^ " " ^ x ^ ") " ^ toString p;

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
  (* Quantified variables in terms and formulas.                                     *)
  (* ------------------------------------------------------------------------- *)
  
  fun qvars fm =
    case fm of
      False => []
    | True => []
    | Atom(p,args) => []
    | Not(p) => qvars p
    | And(p,q) => Useful.union (qvars p) (qvars q)
    | Or(p,q) => Useful.union (qvars p) (qvars q)
    | Imp(p,q) => Useful.union (qvars p) (qvars q)
    | Iff(p,q) => Useful.union (qvars p) (qvars q)
    | Forall(x,p) => Useful.insert x (qvars p)
    | Exists(x,p) => Useful.insert x (qvars p);
end;

(*qvars (parse"exists x y z. y < z /\\ x < z");
qvars (parse"z < x /\\ y < z");
qvars (parse"forall x y z. exists z. x < z /\\ y < z");
qvars (parse"exists x y z. y < z /\\ x < z");
*)

(* ------------------------------------------------------------------------- *)
(* Variable list.                                                            *)
(* ------------------------------------------------------------------------- *)

fun string_tuple l = 
  let fun string_pair (s,"") = s |
          string_pair ("",t) = t |
          string_pair (s,t) = s ^ "," ^ t
  in
    "(" ^ foldr string_pair "" l ^ ")"
  end;

(*string_tuple ["u","v","w","z"];*)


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

val qe_proc = ref (NONE : ((TextIO.instream, TextIO.outstream) Unix.proc * TextIO.instream * TextIO.outstream) option);

fun open_qepcad() = case !qe_proc of
    SOME pio => pio
  | NONE =>
      let
	val proc = Unix.execute("qepcadd",[]) : (TextIO.instream, TextIO.outstream) Unix.proc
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

(*Returns true (for success) iff QEPCAD returns FALSE*)
fun call_qepcad fm =
   let
     val (proc,from_qep,to_qep) = open_qepcad();
     fun respond_to_prompt p s = 
	  (chatting 3 andalso chat ("Prompt: " ^ p ^ "\n  sending to QEPCAD: " ^ s ^ "\n");
	   await_string_in_stream p from_qep;
	   TextIO.output (to_qep, s ^ "\n"); TextIO.flushOut to_qep)
     val result = (respond_to_prompt "Enter an informal description  between" "[]";
                   respond_to_prompt "Enter a variable list" (string_tuple (qvars fm));
                   respond_to_prompt "Enter the number of free variables" "0";
                   respond_to_prompt "Enter a prenex formula" (toString fm ^ ".");
                   respond_to_prompt "Before Normalization" "go";
                   respond_to_prompt "rojection" "go";
                   	(*covers "At the end of projection phase" and ""Before Projection""*)
                   respond_to_prompt "Before Choice" "go";
                   respond_to_prompt "Before Solution" "solution T";
                   strings_in_stream ["FALSE","TRUE"] from_qep)
   in
      respond_to_prompt "Before Solution" "continue";  result = "FALSE"
   end
   handle IO.Io {name,function,...} => 
     (print "IO error in QEPCAD call\n"; close_qepcad false; OS.Process.exit OS.Process.failure)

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

