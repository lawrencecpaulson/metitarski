
structure Qepcad :> Qepcad =
struct

open Useful;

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

fun qepcad_print_term fm =
  case fm of
    Fol.Var x => x
  | Fol.Rat r => Rat.string_of_rat r
  | Fol.Fn("^",[tm1,tm2]) => qepcad_print_infix_term "^" tm1 tm2
  | Fol.Fn("/",[tm1,tm2]) => qepcad_print_infix_term "/" tm1 tm2
  | Fol.Fn("*",[tm1,tm2]) => qepcad_print_infix_term " " tm1 tm2
  | Fol.Fn("-",[tm1,tm2]) => qepcad_print_infix_term "-" tm1 tm2
  | Fol.Fn("+",[tm1,tm2]) => qepcad_print_infix_term "+" tm1 tm2
  | Fol.Fn("::",[tm1,tm2]) => qepcad_print_infix_term "::" tm1 tm2
  | Fol.Fn(f,args) => qepcad_print_fargs f args
and qepcad_print_fargs f [] = f
  | qepcad_print_fargs f (t::ts) =
      f ^ "(" ^ qepcad_print_term t 
	^ do_string_list (fn t => ", " ^ qepcad_print_term t) ts ^ ")"
and qepcad_print_infix_term sym p q =
  "(" ^ qepcad_print_term p ^ sym ^ qepcad_print_term q ^ ")";


fun qepcad_print_infix_atom sym p q =
  "[" ^ qepcad_print_term p ^ sym ^ qepcad_print_term q ^ "]";

fun qepcad_printert fm = qepcad_print_term fm; 

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)
(*
qepcad_print_term (Fol.Var "1");
qepcad_print_term (Fol.Fn("^",[Fol.Fn("^",[Fol.Var "1",Fol.Var "1"]),Fol.Fn("^",[Fol.Var "1",Fol.Var "1"])]));
qepcad_print_term (Fol.Fn("^",[Fol.Fn("^",[Fol.Var "1",Fol.Var "1"]),Fol.Rat Rat.one]));
qepcad_print_term (Fol.Fn("^",[Fol.Fn("-",[Fol.Rat Rat.one, Fol.Fn("*",[Fol.Fn("-",[Fol.Fn("+",[Fol.Var "x", Fol.Var "y"]),Fol.Fn("2",[])])])])]));
*)

(* ------------------------------------------------------------------------- *)
(* Printing of RCF atoms to qepcad.                                          *)
(* ------------------------------------------------------------------------- *)

fun qepcad_print_atom (Fol.R(p,args)) =
  if mem p ["=", "<", "<=", ">", ">="] andalso length args = 2
  then qepcad_print_infix_atom p (Lib.el 0 args) (Lib.el 1 args)
  else qepcad_print_fargs p args;

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)
(*
qepcad_print_atom (Fol.R ("<", [Fol.Var "1", Fol.Var "1"]));
*)

(* ------------------------------------------------------------------------- *)
(* Printing of RCF fol formulas to qepcad.                                   *)
(* ------------------------------------------------------------------------- *)

fun toString False = "FALSE"
  | toString True = "TRUE"
  | toString (Atom(Fol.R pa)) = qepcad_print_atom (Fol.R pa)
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
toString (Atom (Fol.R ("<", [Fol.Var "1", Fol.Var "1"])));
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

fun qvt tm =
  case tm of
    Fol.Var x => [x]
  | Fol.Fn(f,args) => Lib.itlist ((Lib.curry op Lib.union) o qvt) args []
  | Fol.Rat x => [];

fun filter_in f = Lib.filter (f);

fun gen eq (xs, y) = filter_in (fn x => eq (x, y)) xs;

fun qv fm =
  case fm of
    False => []
  | True => []
  | Atom(Fol.R(p,args)) => Lib.itlist ((Lib.curry op Lib.union) o qvt) args []
  | Not(p) => qv p
  | And(p,q) => Lib.union (qv p, qv q)
  | Or(p,q) => Lib.union (qv p, qv q)
  | Imp(p,q) => Lib.union (qv p, qv q)
  | Iff(p,q) => Lib.union (qv p, qv q)
  | Forall(x,p) => [x] @ Lib.remove1 (x, qv p)
  | Exists(x,p) => [x] @ Lib.remove1 (x, qv p);

(*qv (parse"exists x y z. y < z /\\ x < z");
qv (parse"z < x /\\ y < z");
qv (parse"forall x y z. exists z. x < z /\\ y < z");
qv (parse"exists x y z. y < z /\\ x < z");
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

fun var_list fm = string_tuple (qv fm);

(*var_list (Atom (Fol.R ("<", [Fol.Fn("^",[Fol.Fn("-",[Fol.Rat Rat.one, Fol.Fn("*",[Fol.Fn("-",[Fol.Fn("+",[Fol.Var "x", Fol.Var "y"]),Fol.Fn("2",[])])])])]), Fol.Var "1"])));
var_list (Fol.parse"~(forall x. P(x)) <=> exists y. ~P(y)");
var_list (Fol.parse"forall x y z. exists z. x < z /\\ y < z");
Fol.qv (Fol.parse"forall x y z. exists z. x < z /\\ y < z");
toString (Fol.parse"forall x y z. exists z. x < z /\\ y < z");
var_list (Fol.parse"exists x y z. y < z /\\ x < z");
Fol.qv (Fol.parse"exists x y z. y < z /\\ x < z");
toString (Fol.parse"exists x y z. y < z /\\ x < z");
Fol.qv (Fol.parse"z < x /\\ y < z");
var_list (Fol.parse"exists x z y. x < y /\\ x < z");
*)

(* ---------------------------------------------------------------------- *)
(* Calling qepcad from ML.                                                *)
(* ---------------------------------------------------------------------- *)

val print_qepcad_calls = ref false;

fun string_in_stream s is =
   case TextIO.inputLine is of
       NONE => false
     | SOME line => 
        (if !print_qepcad_calls then print ("QEPCAD: " ^ line) else ();
         String.isSubstring s line orelse string_in_stream s is);  (*keep looking*)

exception Crash;

(*Returns true (for success) iff QEPCAD returns FALSE*)
fun call_qepcad vars fml =
   let
     val proc = Unix.execute("qepcad",[]) : (TextIO.instream, TextIO.outstream) Unix.proc;
     val (qe_out,qe_in) = Unix.streamsOf proc;
     fun respond_to_prompt p s = 
	  (if !print_qepcad_calls 
	   then print ("Prompt: " ^ p ^ "\n  sending to QEPCAD: " ^ s ^ "\n")
	   else ();
	   if string_in_stream p qe_out 
	   then (TextIO.output (qe_in, s ^ "\n"); TextIO.flushOut qe_in)
	   else raise Error ("qepcad process: wanted " ^ p ^ " but got nothing"))
     val _ = respond_to_prompt "Enter an informal description  between" "[]";
     val _ = respond_to_prompt "Enter a variable list" vars;
     val _ = respond_to_prompt "Enter the number of free variables" "0";
     val _ = respond_to_prompt "Enter a prenex formula" (fml ^ ".");
     val _ = respond_to_prompt "Before Normalization" "finish";
     val result = string_in_stream "FALSE" qe_out
     val status = Unix.fromStatus (Unix.reap proc)
   in
     TextIO.closeOut qe_in; TextIO.closeIn qe_out; 
     if status = Unix.W_EXITED then () else raise Crash;
     result
   end;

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

