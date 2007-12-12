(* ========================================================================= *)
(* Simple algebraic expression example from the introductory chapter.        *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

datatype expression =
   Var of string
 | Const of int
 | Add of expression * expression
 | Mul of expression * expression;;

(* ------------------------------------------------------------------------- *)
(* Trivial example of using the type constructors.                           *)
(* ------------------------------------------------------------------------- *)

Add(Mul(Const 2,Var "x"),Var "y");;

(* ------------------------------------------------------------------------- *)
(* Simplification example.                                                   *)
(* ------------------------------------------------------------------------- *)

fun simplify1 expr =
  case expr of
    Add(Const(m),Const(n)) => Const(m + n)
  | Mul(Const(m),Const(n)) => Const(m * n)
  | Add(Const(0),x) => x
  | Add(x,Const(0)) => x
  | Mul(Const(0),x) => Const(0)
  | Mul(x,Const(0)) => Const(0)
  | Mul(Const(1),x) => x
  | Mul(x,Const(1)) => x
  | _ => expr;

fun simplify expr =
  case expr of
    Add(e1,e2) => simplify1(Add(simplify e1,simplify e2))
  | Mul(e1,e2) => simplify1(Mul(simplify e1,simplify e2))
  | _ => expr;

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

val e = Add(Mul(Add(Mul(Const(0),Var "x"),Const(1)),Const(3)),
            Const(12));
simplify e;

(* ------------------------------------------------------------------------- *)
(* Lexical analysis.                                                         *)
(* ------------------------------------------------------------------------- *)

fun matches s = let val chars = (map String.str (explode s)) in fn c => Lib.mem c chars end;

val space = matches " \t\n"
and punctuation = matches "()[]{},"
and symbolic = matches "~`!@#$%^&*-+=|\\:;<>.?/"
and numeric = matches "0123456789"
and alphanumeric = matches "abcdefghijklmnopqrstuvwxyz_'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789";

fun lexwhile prop inp =
  case inp of
    [] => ("",[])
  | c::cs =>
        if prop c then let val (tok,rest) = (lexwhile prop cs) 
                       in (c^tok,rest) end
        else ("",inp);

fun lex inp =
  let val (_,inp1) = lexwhile space inp 
  in
     case inp1 of [] => []
     | c::cs => 
          let val prop =
                     if alphanumeric(c) then alphanumeric
                     else if symbolic(c) then symbolic
                     else if punctuation(c) then (fn c => false)
                     else Lib.failwith "Unknown character in input" 
              val (toktl,rest) = (lexwhile prop cs) 
          in ((c^toktl)::(lex rest)) end
   end;

lex(map String.str (explode "2*((var_1 + x') + 11)"));
lex(map String.str (explode "if (*p1-- == *p2++) then f() else g()"));

(* ------------------------------------------------------------------------- *)
(* Parsing.                                                                  *)
(* ------------------------------------------------------------------------- *)

fun parse_expression inp =
  let val (e1,inp1) = parse_product inp in
  if inp1 <> [] andalso hd inp1 = "+" then
     let val (e2,inp2) = parse_expression (tl inp1) in (Add(e1,e2),inp2) end
  else (e1,inp1) end

and parse_product inp =
  let val (e1,inp1) = parse_atom inp in
  if inp1 <> [] andalso hd inp1 = "*" then
     let val (e2,inp2) = parse_product (tl inp1) in (Mul(e1,e2),inp2) end
  else (e1,inp1) end

and parse_atom inp =
  case inp of
    [] => Lib.failwith "Expected an expression at end of input"
  | tok::toks =>
        if tok = "(" then
           let val (e,inp1) = parse_expression toks in
           if inp1 <> [] andalso hd inp1 = ")" then (e,tl inp1)
           else Lib.failwith "Expected closing bracket" end
        else if Lib.forall numeric (map String.str (explode tok)) then
           (Const(Option.valOf(Int.fromString tok)),toks)
        else (Var(tok),toks);

(* ------------------------------------------------------------------------- *)
(* Generic function to impose lexing and exhaustion checking on a parser.    *)
(* ------------------------------------------------------------------------- *)

fun make_parser pfn s =
  let val (expr,rest) = pfn (lex(map (String.str) (explode s))) in
  if rest = [] then expr else Lib.failwith "Unparsed input" end;

(* ------------------------------------------------------------------------- *)
(* Our parser.                                                               *)
(* ------------------------------------------------------------------------- *)

val parsee = make_parser parse_expression;

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)

parsee "x + 1";

parsee "(x1 + x2 + x3) * (1 + 2 + 3 * x + y)";

(* ------------------------------------------------------------------------- *)
(* Conservatively bracketing first attempt at printer.                       *)
(* ------------------------------------------------------------------------- *)

fun string_of_exp e =
  case e of
    Var s => s
  | Const n => Int.toString n
  | Add(e1,e2) => "("^(string_of_exp e1)^" + "^(string_of_exp e2)^")"
  | Mul(e1,e2) => "("^(string_of_exp e1)^" * "^(string_of_exp e2)^")";

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)

(*
string_of_exp(parsee "x + 3 * y");
val e = parsee "3 * (y + z) + 7 * 4";
parsee(string_of_exp e) = e;
*)

(* ------------------------------------------------------------------------- *)
(* Somewhat better attempt.                                                  *)
(* ------------------------------------------------------------------------- *)

fun string_of_exp pr e =
  case e of
    Var s => s
  | Const n => Int.toString n
  | Add(e1,e2) =>
        let val s = (string_of_exp 3 e1)^" + "^(string_of_exp 2 e2) in
        if pr > 2 then "("^s^")" else s end
  | Mul(e1,e2) =>
        let val s = (string_of_exp 5 e1)^" * "^(string_of_exp 4 e2) in
        if pr > 4 then "("^s^")" else s end;

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)

(*
string_of_exp 0 (parsee "x + 3 * y");
string_of_exp 0 (parsee "(x + 3) * y");
string_of_exp 0 (parsee "1 + 2 + 3");
string_of_exp 0 (parsee "((1 + 2) + 3) + 4");
*)

(* ------------------------------------------------------------------------- *)
(* Example shows the problem.                                                *)
(* ------------------------------------------------------------------------- *)

val e = parsee "(x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10) * (y1 + y2 + y3 + y4 + y5 + y6 + y7 + y8 + y9 + y10)";

string_of_exp 0 e;

(* ------------------------------------------------------------------------- *)
(* Real printer with proper line breaks.                                     *)
(* ------------------------------------------------------------------------- *)


fun print_exp e =
  case e of
    Var s => TextIO.print s
  | Const n => (TextIO.print (Int.toString n))
  | Add(e1,e2) => TextIO.print "e1 + e2"
  | Mul(e1,e2) => TextIO.print "e1 * e2";


fun print_expression e = TextIO.print "<< print_exp e >>"; 

(* ------------------------------------------------------------------------- *)
(* Also set up parsing of quotations.                                        *)
(* ------------------------------------------------------------------------- *)

val default_parser = parsee;

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)

(*
print_expression(Mul(Const 3,Add(Mul(e,e),Mul(e,e))));

print_exp (parsee "3 + x * y");
*)
