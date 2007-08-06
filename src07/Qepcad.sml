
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
  | h::t => (f(h) ^ do_string_list f t);

fun qepcad_print_term fm =
  case fm of
    Fol.Var x => x
  | Fol.Rat r => (Rat.string_of_rat r)
  | Fol.Fn("^",[tm1,tm2]) => qepcad_print_infix_term "^" tm1 tm2
  | Fol.Fn("/",[tm1,tm2]) => qepcad_print_infix_term "/" tm1 tm2
  | Fol.Fn("*",[tm1,tm2]) => qepcad_print_infix_term " " tm1 tm2
  | Fol.Fn("-",[tm1,tm2]) => qepcad_print_infix_term "-" tm1 tm2
  | Fol.Fn("+",[tm1,tm2]) => qepcad_print_infix_term "+" tm1 tm2
  | Fol.Fn("::",[tm1,tm2]) => qepcad_print_infix_term "::" tm1 tm2
  | Fol.Fn(f,args) => qepcad_print_fargs f args

and qepcad_print_fargs f args =
  (f ^
  (if args = [] then "" else
   ("(" ^
    (qepcad_print_term (hd args)) ^ 
   (do_string_list (fn t => (", " ^ (qepcad_print_term t))) (tl args)) ^
    ")")))

and qepcad_print_infix_term sym p q =
  ("(" ^ 
  (qepcad_print_term p) ^
  sym ^ 
  (qepcad_print_term q) ^
  ")")

and qepcad_print_infix_atom sym p q =
  ("[" ^
  (qepcad_print_term p) ^
  sym ^ 
  (qepcad_print_term q) ^
  "]");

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
  then qepcad_print_infix_atom p (el 0 args) (el 1 args)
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

fun qepcad_strip_fol_quant isforall fm =
  case (fm,isforall) of
    (Forall(x,p),true) => papply (fn l => x::l) (qepcad_strip_fol_quant isforall p)
  | (Exists(x,p),false) => papply (fn l => x::l) (qepcad_strip_fol_quant isforall p)
  | _ => ([],fm);

fun qepcad_print_fol_formula fm =
  case fm of
    False => ("FALSE")
  | True => ("TRUE")
  | Atom(Fol.R(p,args)) => qepcad_print_atom (Fol.R(p,args))
  | Not(p) => ("[" ^ "~" ^ qepcad_print_fol_formula p ^ "]")
  | And(p,q) => qepcad_print_infix_fol_formula "/\\ " p q
  | Or(p,q) => qepcad_print_infix_fol_formula "\\/ " p q
  | Imp(p,q) => qepcad_print_infix_fol_formula "==> " p q
  | Iff(p,q) => qepcad_print_infix_fol_formula "<=> " p q
  | Forall(x,p) => qepcad_print_fol_quant "A" (qepcad_strip_fol_quant true fm)
  | Exists(x,p) => qepcad_print_fol_quant "E" (qepcad_strip_fol_quant false fm)

 and qepcad_print_infix_fol_formula sym p q =
  ("[" ^ qepcad_print_fol_formula p ^ " "^sym ^ (qepcad_print_fol_formula q) ^ "]")

 and qepcad_print_fol_quant qname (bvs,bod) =
  ((do_string_list (fn v => ("(" ^ qname ^ " " ^ v ^ ")")) bvs) ^ " " ^ "[" ^ (qepcad_print_fol_formula bod) ^ "]");

fun qepcad_fol_formula_printer fm = (qepcad_print_fol_formula fm); 

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)
(*
qepcad_fol_formula_printer (Atom (Fol.R ("<", [Fol.Var "1", Fol.Var "1"])));
qepcad_fol_formula_printer (Fol.parse"~(forall x. P(x)) <=> exists y. ~P(y)");
*)
(* ------------------------------------------------------------------------- *)
(* Examples in the main text.                                                *)
(* ------------------------------------------------------------------------- *)

(*qepcad_fol_formula_printer (Fol.parse"forall x y. exists z. x < z /\\ y < z");

qepcad_fol_formula_printer (Fol.parse"~(forall x. P(x)) <=> exists y. ~P(y)");
*)

(* ------------------------------------------------------------------------- *)
(* Variable list.                                                            *)
(* ------------------------------------------------------------------------- *)

fun string_tuple l = 
  let fun string_pair (s,"") = s |
          string_pair ("",t) = t |
          string_pair (s,t) = s ^ "," ^ t
  in
    "(" ^ foldl string_pair "" l ^ ")"
  end;

(*string_tuple ["u","v","w","z"];*)

fun var_list fm = string_tuple (Fol.qv fm);

(*var_list (Atom (Fol.R ("<", [Fol.Fn("^",[Fol.Fn("-",[Fol.Rat Rat.one, Fol.Fn("*",[Fol.Fn("-",[Fol.Fn("+",[Fol.Var "x", Fol.Var "y"]),Fol.Fn("2",[])])])])]), Fol.Var "1"])));*)

(* ---------------------------------------------------------------------- *)
(* Calling qepcad from ML.                                                *)
(* ---------------------------------------------------------------------- *)

fun string_in_stream s is =
   case TextIO.inputLine is of
       NONE => false
     | SOME line => (print line; String.isSubstring s line orelse
string_in_stream s is);

fun call_qepcad vars fml =
   let
     val (qe_out,qe_in) = Unix.streamsOf (Unix.execute("qepcad",[]));
     fun respond_to_prompt p s =
       if string_in_stream p qe_out then (TextIO.output (qe_in, s ^ "\n"); TextIO.flushOut qe_in)
       else raise Error ("qepcad process: expected prompt " ^ p);
     val _ = respond_to_prompt "Enter an informal description  between" "[]";
     val _ = respond_to_prompt "Enter a variable list" vars;
     val _ = respond_to_prompt "Enter the number of free variables" "0";
     val _ = respond_to_prompt "Enter a prenex formula" (fml ^ ".");
     val _ = respond_to_prompt "Before Normalization" "finish";
     val result = string_in_stream "FALSE" qe_out
   in
     TextIO.closeOut qe_in; TextIO.closeIn qe_out; result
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

