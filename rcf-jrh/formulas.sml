(* ========================================================================= *)
(* Polymorphic type of formulas with parser and printer.                     *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

structure Formulas =
struct

datatype 'a formula = False
                 | True
                 | Atom of 'a
                 | Not of 'a formula
                 | And of 'a formula * 'a formula
                 | Or of 'a formula * 'a formula
                 | Imp of 'a formula * 'a formula
                 | Iff of 'a formula * 'a formula
                 | Forall of string * 'a formula
                 | Exists of string * 'a formula;

(* ------------------------------------------------------------------------- *)
(* General homomorphism and iteration functions for atoms in formula.        *)
(* ------------------------------------------------------------------------- *)

fun onatoms f fm =
  case fm of
    Atom(a) => f a
  | Not(p) => Not(onatoms f p)
  | And(p,q) => And(onatoms f p,onatoms f q)
  | Or(p,q) => Or(onatoms f p,onatoms f q)
  | Imp(p,q) => Imp(onatoms f p,onatoms f q)
  | Iff(p,q) => Iff(onatoms f p,onatoms f q)
  | Forall(x,p) => Forall(x,onatoms f p)
  | Exists(x,p) => Exists(x,onatoms f p)
  | _ => fm;

fun overatoms f fm b =
  case fm of
    Atom(a) => f a b
  | Not(p) => overatoms f p b
  | And(p,q) => overatoms f p (overatoms f q b)
  | Or(p,q) =>  overatoms f p (overatoms f q b)
  | Imp(p,q) => overatoms f p (overatoms f q b)
  | Iff(p,q) => overatoms f p (overatoms f q b)
  | Forall(x,p) => overatoms f p b
  | Exists(x,p) => overatoms f p b
  | _ => b;

(* ------------------------------------------------------------------------- *)
(* Special case of a union of the results of a function over the atoms.      *)
(* ------------------------------------------------------------------------- *)

fun atom_union f fm = Lib.setify2 (overatoms (fn h => fn t => f(h)@t) fm []);

(* ------------------------------------------------------------------------- *)
(* General parsing of iterated infixes.                                      *)
(* ------------------------------------------------------------------------- *)

fun parse_ginfix opsym opupdate sof subparser inp =
  let val (e1,inp1) = subparser inp in
  if inp1 <> [] andalso hd inp1 = opsym then
     parse_ginfix opsym opupdate (opupdate sof e1) subparser (tl inp1)
  else (sof e1,inp1) end;

fun parse_left_infix opsym opcon =
  parse_ginfix opsym (fn f => fn e1 => fn e2 => (opcon ((f e1),e2))) (fn x => x);

fun parse_right_infix opsym opcon =
  parse_ginfix opsym (fn f => fn e1 => fn e2 => (f(opcon(e1,e2)))) (fn x => x);

fun parse_list opsym =
  parse_ginfix opsym (fn f => fn e1 => fn e2 => ((f e1)@[e2])) (fn x => [x]);

(* ------------------------------------------------------------------------- *)
(* Other general parsing combinators.                                        *)
(* ------------------------------------------------------------------------- *)

fun papply f (ast,rest) = (f ast,rest);

fun nextin inp tok = inp <> [] andalso hd inp = tok;

fun parse_bracketed subparser cbra inp =
  let val (ast,rest) = subparser inp in
  if nextin rest cbra then (ast,tl rest)
  else Lib.failwith "Closing bracket expected" end;

(* ------------------------------------------------------------------------- *)
(* Parsing of formulas, parametrized by atom parser "pfn".                   *)
(* ------------------------------------------------------------------------- *)

fun parse_atomic_formula pfn vs inp =
  case inp of
    [] => Lib.failwith "formula expected"
  | "false"::rest => (False,rest)
  | "true"::rest => (True,rest)
  | "("::rest => ((pfn vs inp) handle Lib.Failure _ => parse_bracketed (parse_formula pfn vs) ")" rest)
  | "~"::rest => papply (fn p => Not p)
                        (parse_atomic_formula pfn vs rest)
  | "forall"::x::rest =>
        parse_quant pfn (x::vs) (fn (x,p) => Forall(x,p)) x rest
  | "exists"::x::rest =>
        parse_quant pfn (x::vs) (fn (x,p) => Exists(x,p)) x rest
  | _ => pfn vs inp

and parse_quant pfn vs qcon x inp =
   case inp of
     [] => Lib.failwith "Body of quantified term expected"
   | y::rest =>
        papply (fn fm => qcon(x,fm))
               (if y = "." then parse_formula pfn vs rest
                else parse_quant pfn (y::vs) qcon y rest)

and parse_formula pfn vs inp =
   parse_right_infix "<=>" (fn (p,q) => Iff(p,q))
     (parse_right_infix "==>" (fn (p,q) => Imp(p,q))
         (parse_right_infix "\\/" (fn (p,q) => Or(p,q))
             (parse_right_infix "/\\" (fn (p,q) => And(p,q))
                  (parse_atomic_formula pfn vs)))) inp;

(* ------------------------------------------------------------------------- *)
(* Printing of formulas, parametrized by atom printer.                       *)
(* ------------------------------------------------------------------------- *)

fun strip_quant isforall fm =
  case (fm,isforall) of
    (Forall(x,p),true) => papply (fn l => x::l) (strip_quant isforall p)
  | (Exists(x,p),false) => papply (fn l => x::l) (strip_quant isforall p)
  | _ => ([],fm);


fun print_formula fm =
  case fm of
    False => (TextIO.print "false")
  | True => (TextIO.print "true")
  | Atom(pargs) => pargs
  | Not(p) => (TextIO.print "~"; print_formula p)
  | And(p,q) => print_infix_formula "/\\" p q
  | Or(p,q) => print_infix_formula "\\/" p q
  | Imp(p,q) => print_infix_formula "==>" p q
  | Iff(p,q) => print_infix_formula "<=>" p q
  | Forall(x,p) => print_quant "forall" (strip_quant true fm)
  | Exists(x,p) => print_quant "exists" (strip_quant false fm)

 and print_infix_formula sym p q =
  (TextIO.print "(";print_formula p; TextIO.print (" "^sym);print_formula q; TextIO.print ")")
 and print_quant qname (bvs,bod) =
  (TextIO.print "("; TextIO.print qname;(Lib.do_list (fn v => (TextIO.print " "; TextIO.print v)) bvs);TextIO.print ". "; print_formula bod; TextIO.print ")");

fun formula_printer fm = (TextIO.print "<<"; print_formula fm; TextIO.print ">>"); 

(*

(* Ordering on Formulae *)
fun flt alt fm1 fm2 = 
    if fm1 = fm2 then EQUAL else 
    case (fm1,fm2) of
	(False,_) => LESS
      | (_,False) => GREATER
      | (True,_) => LESS
      | (_,True) => GREATER 
      | (Atom a, Atom b) => alt a b
      | (Atom _, _) => LESS
      | (_, Atom _) => GREATER
      | (Not p, Not q) => flt alt p q
      | (Not _, _) => LESS
      | (_, Not _) => GREATER
      | (And(p,q),And (p',q')) => lex_ord (flt alt p p') (flt alt q q')
      | (And _ ,_) => LESS
      | (_,And _) => GREATER
      | (Or(p,q),Or (p',q')) => lex_ord (flt alt p p') (flt alt q q')
      | (Or _, _) => LESS
      | (_,Or _) => GREATER
      | (Imp(p,q),Imp (p',q')) => lex_ord (flt alt p p') (flt alt q q')
      | (Imp _, _) => LESS
      | (_,Imp _) => GREATER
      | (Iff(p,q),Iff (p',q')) => lex_ord (flt alt p p') (flt alt q q')
      | (Iff _, _) => LESS
      | (_,Iff _) => GREATER
      | (Forall(x,p),Forall(x',p')) => lex_ord (flt alt p p') (slt x x')
      | (Forall _, _) => LESS
      | (Exists(x,p),Exists(x',p')) => lex_ord (flt alt p p') (slt x x')
      | (_,_) => GREATER;
*)

end;
open Formulas;