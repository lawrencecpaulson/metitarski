(* ========================================================================= *)
(* Basic stuff for first order logic.                                        *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

structure Fol =
struct

(* ------------------------------------------------------------------------- *)
(* Terms.                                                                    *)
(* ------------------------------------------------------------------------- *)

datatype term = Var of string
          | Fn of string * term list
          | Rat of Rat.rat;

(*fun tlt t1 t2 = 
    case (t1,t2) of
	(Var x, Var y) => slt x y
      | (Var _, Fn _) => LESS
      | (Fn _, Var _) => GREATER
      | (Fn(f,fs),Fn(g,gs)) => 
	if slt f g = EQUAL then 
	    let fun value xs = 
		    case xs of
			[] => EQUAL
		      | EQUAL::xs' => value xs'
		      | c::cs => c
	    in value (map2 tlt fs gs) end
	else slt f g;
*)
(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

(*Fn("sqrt",[Fn("-",[Rat Rat.one, 
                   Fn("cos",[Fn("power",[Fn("+",[Var "x", Var "y"]),
                                        Fn("2",[])])])])]);*)

(* ------------------------------------------------------------------------- *)
(* Abbreviation for FOL formula.                                             *)
(* ------------------------------------------------------------------------- *)

datatype fol = R of string * term list;

(* fun follt to (R (r,ts)) (R(r',ts')) = 
    let fun value xs = 
	    case xs of
		[] => EQUAL
	      | EQUAL::xs' => value xs'
	      | c::cs => c
	val v = value (map2 to ts ts')
    in case v of 
	   EQUAL => slt r r'
	 | _ => v
    end;
*)
(* ------------------------------------------------------------------------- *)
(* Trivial example of "x + y < z".                                           *)
(* ------------------------------------------------------------------------- *)

(*Atom(R("<",[Fn("+",[Var "x", Var "y"]), Var "z"]));*)

(*

real_qelim (Forall ("x", Atom (R(">=",[Fn("*",[Var "x", Var "x"]),Fn("0",[])]))));
real_qelim (Forall ("x", Atom (R(">=",[Fn("^",[Var "x", Fn("2",[])]),Fn("0",[])]))));

*)

(* ------------------------------------------------------------------------- *)
(* Parsing of terms.                                                         *)
(* ------------------------------------------------------------------------- *)

fun is_const s = forall numeric (map String.str (explode s)) orelse s = "nil";

fun parse_atomic_term vs inp =
  case inp of
    [] => failwith "term expected"
  | "("::rest => parse_bracketed (parse_term vs) ")" rest
  | f::"("::")"::rest => (Fn(f,[]),rest)
  | f::"("::rest =>
      papply (fn args => Fn(f,args))
             (parse_bracketed (parse_list "," (parse_term vs)) ")" rest)
  | a::rest =>
      ((if is_const a andalso not(mem a vs) then (Rat o Rat.rat_of_int o valOf o Int.fromString) a else Var a),rest)

and parse_term vs inp =
  parse_right_infix "::" (fn (e1,e2) => Fn("::",[e1,e2]))
    (parse_right_infix "+" (fn (e1,e2) => Fn("+",[e1,e2]))
       (parse_left_infix "-" (fn (e1,e2) => Fn("-",[e1,e2]))
           (parse_right_infix "*" (fn (e1,e2) => Fn("*",[e1,e2]))
                (parse_left_infix "/" (fn (e1,e2) => Fn("/",[e1,e2]))
                   (parse_left_infix "^" (fn (e1,e2) => Fn("^",[e1,e2]))
                      (parse_atomic_term vs)))))) inp;

val parset = make_parser (parse_term []);

(* ------------------------------------------------------------------------- *)
(* Parsing of formulas.                                                      *)
(* ------------------------------------------------------------------------- *)

fun parse_atom vs inp =
  let val (tm,rest) = parse_term vs inp in
      if exists (nextin rest) ["=", "<", "<=", ">", ">="] then
            papply (fn tm' => Atom(R(hd rest,[tm,tm'])))
                   (parse_term vs (tl rest))
      else failwith ""
  handle Failure _ =>
  case inp of
   p::"("::")"::rest => (Atom(R(p,[])),rest)
  | p::"("::rest =>
      papply (fn args => Atom(R(p,args)))
             (parse_bracketed (parse_list "," (parse_term vs)) ")" rest)
  | (p::rest) (*when p <> "("*) => (Atom(R(p,[])),rest)
  | _ => failwith "parse_atom" end;

val parse = make_parser (parse_formula parse_atom []);

(* ------------------------------------------------------------------------- *)
(* Set up parsing of quotations.                                             *)
(* ------------------------------------------------------------------------- *)
(*
val default_parser = parse;

val secondary_parser = parset;
*)
(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)
(*
parse"(forall x. x < 2 ==> 2 * x <= 3) \\/ false";

<<|2 * x|>>;;
*)
(* ------------------------------------------------------------------------- *)
(* Printing of terms.                                                        *)
(* ------------------------------------------------------------------------- *)

fun print_term fm =
  case fm of
    Var x => TextIO.print x
  | Rat r => TextIO.print (Rat.string_of_rat r)
  | Fn("^",[tm1,tm2]) => print_infix_term "^" tm1 tm2
  | Fn("/",[tm1,tm2]) => print_infix_term "/" tm1 tm2
  | Fn("*",[tm1,tm2]) => print_infix_term "*" tm1 tm2
  | Fn("-",[tm1,tm2]) => print_infix_term "-" tm1 tm2
  | Fn("+",[tm1,tm2]) => print_infix_term "+" tm1 tm2
  | Fn("::",[tm1,tm2]) => print_infix_term "::" tm1 tm2
  | Fn(f,args) => print_fargs f args

and print_fargs f args =
  (TextIO.print f;
  (if args = [] then () else
   (TextIO.print "(";
    print_term (hd args); 
   (do_list (fn t => (TextIO.print ", "; (print_term t))) (tl args));
    TextIO.print ")")))

and print_infix_term sym p q =
  (TextIO.print "("; 
  print_term p;
  TextIO.print sym; 
  print_term q;
  TextIO.print ")");

fun printert fm = print_term fm; 

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)
(*
print_term (Var "1");
print_term (Fn("^",[Fn("^",[Var "1",Var "1"]),Fn("^",[Var "1",Var "1"])]));
print_term (Fn("^",[Fn("^",[Var "1",Var "1"]),Rat Rat.one]));
print_term (Fn("^",[Fn("-",[Rat Rat.one, Fn("*",[Fn("-",[Fn("+",[Var "x", Var "y"]),Fn("2",[])])])])]));
*)

(* ------------------------------------------------------------------------- *)
(* Printing of atoms.                                                        *)
(* ------------------------------------------------------------------------- *)

fun print_atom (R(p,args)) =
  if mem p ["=", "<", "<=", ">", ">="] andalso length args = 2
  then print_infix_term p (el 0 args) (el 1 args)
  else print_fargs p args;

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)
(*
print_atom (R ("<", [Var "1", Var "1"]));

(*val printer = formula_printer print_atom;*)
*)

(* ------------------------------------------------------------------------- *)
(* Printing of fol formulas.  To be modified.                                *)
(* ------------------------------------------------------------------------- *)

fun strip_fol_quant isforall fm =
  case (fm,isforall) of
    (Forall(x,p),true) => papply (fn l => x::l) (strip_fol_quant isforall p)
  | (Exists(x,p),false) => papply (fn l => x::l) (strip_fol_quant isforall p)
  | _ => ([],fm);

fun print_fol_formula fm =
  case fm of
    False => (TextIO.print "false")
  | True => (TextIO.print "true")
  | Atom(R(p,args)) => print_atom (R(p,args))
  | Not(p) => (TextIO.print "~"; print_fol_formula p)
  | And(p,q) => print_infix_fol_formula "/\\" p q
  | Or(p,q) => print_infix_fol_formula "\\/" p q
  | Imp(p,q) => print_infix_fol_formula "==>" p q
  | Iff(p,q) => print_infix_fol_formula "<=>" p q
  | Forall(x,p) => print_fol_quant "forall" (strip_fol_quant true fm)
  | Exists(x,p) => print_fol_quant "exists" (strip_fol_quant false fm)

 and print_infix_fol_formula sym p q =
  (TextIO.print "(";print_fol_formula p; TextIO.print (" "^sym);print_fol_formula q; TextIO.print ")")
 and print_fol_quant qname (bvs,bod) =
  (TextIO.print "("; TextIO.print qname;(do_list (fn v => (TextIO.print " "; TextIO.print v)) bvs);TextIO.print ". "; print_fol_formula bod; TextIO.print ")");

fun fol_formula_printer fm = (TextIO.print "<<"; print_fol_formula fm; TextIO.print ">>"); 

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)
(*
fol_formula_printer (Atom (R ("<", [Var "1", Var "1"])));
fol_formula_printer (parse"~(forall x. P(x)) <=> exists y. ~P(y)");
*)
(* ------------------------------------------------------------------------- *)
(* Examples in the main text.                                                *)
(* ------------------------------------------------------------------------- *)

(*fol_formula_printer (parse"forall x y. exists z. x < z /\\ y < z");

fol_formula_printer (parse"~(forall x. P(x)) <=> exists y. ~P(y)");
*)
(* ------------------------------------------------------------------------- *)
(* Model-theoretic notions, but here restricted to finite interpretations.   *)
(* ------------------------------------------------------------------------- *)

datatype ('a)interpretation =
	 Interp of ('a)list *
		   (string -> ('a)list -> 'a) *
		   (string -> ('a)list -> bool);

fun domain(Interp(d,funs,preds)) = d;
fun func(Interp(d,funs,preds)) = funs;
fun predicate(Interp(d,funs,preds)) = preds;

(* ------------------------------------------------------------------------- *)
(* Semantics.                                                                *)
(* ------------------------------------------------------------------------- *)

fun termval md v tm =
  case tm of
    Var(x) => apply slt  v x
  | Fn(f,args) => func(md) f (map (termval md v) args)

fun holds md v fm =
  case fm of
    False => false
  | True => true
  | Atom(R(r,args)) => predicate(md) r (map (termval md v) args)
  | Not(p) => not(holds md v p)
  | And(p,q) => (holds md v p) andalso (holds md v q)
  | Or(p,q) => (holds md v p) orelse (holds md v q)
  | Imp(p,q) => not(holds md v p) orelse (holds md v q)
  | Iff(p,q) => (holds md v p = holds md v q)
  | Forall(x,p) =>
        forall (fn a => holds md ((x |-> a) slt v) p) 
	       (domain md)
  | Exists(x,p) =>
        exists (fn a => holds md ((x |-> a) slt v) p)
	       (domain md);

(* ------------------------------------------------------------------------- *)
(* Examples of particular interpretations.                                   *)
(* ------------------------------------------------------------------------- *)

val bool_interp =
    let 
	fun fns f args =
	    case (f,args) of
		("0",[]) => false
	      | ("1",[]) => true
	      | ("+",[x,y]) => not(x = y)
	      | ("*",[x,y]) => x andalso y
	      | _ => failwith "uninterpreted function"
	fun prs p args =
	    case (p,args) of
		("=",[x,y]) => x = y
	      | _ => failwith "uninterpreted predicate" 
    in	Interp([false, true],fns,prs)
    end;

fun mod_interp n =
  let 
      fun fns f args =
	  case (f,args) of
	      ("0",[]) => 0
	    | ("1",[]) => 1 mod n
	    | ("+",[x,y]) => (x + y) mod n
	    | ("*",[x,y]) => (x * y) mod n
	    | _ => failwith "uninterpreted function"
      fun prs p args =
	  case (p,args) of
	      ("=",[x,y]) => x = y
	    | _ => failwith "uninterpreted predicate" 
  in Interp(0 upto (n - 1),fns,prs)
  end;
(* FIXME does not work anymore *)
(*
val fm1 = parse"forall x. (x = 0) \\/ (x = 1)";

holds bool_interp undefined fm1;

holds (mod_interp 2) undefined fm1;

holds (mod_interp 3) undefined fm1;

val fm2 = parse"forall x. ~(x = 0) ==> exists y. x * y = 1";

holds bool_interp undefined fm2;

holds (mod_interp 2) undefined fm2;

holds (mod_interp 3) undefined fm2;

holds (mod_interp 4) undefined fm2;

holds (mod_interp 31) undefined fm2;

holds (mod_interp 33) undefined fm2;
*)
(* ------------------------------------------------------------------------- *)
(* Free variables in terms and formulas.                                     *)
(* ------------------------------------------------------------------------- *)

fun fvt tm =
  case tm of
    Var x => [x]
  | Fn(f,args) => itlist ((curry op union) o fvt) args []
  | Rat x => [];

fun fv fm =
  case fm of
    False => []
  | True => []
  | Atom(R(p,args)) => itlist ((curry op union) o fvt) args []
  | Not(p) => fv p
  | And(p,q) => (fv p) union (fv q)
  | Or(p,q) => (fv p) union (fv q)
  | Imp(p,q) => (fv p) union (fv q)
  | Iff(p,q) => (fv p) union (fv q)
  | Forall(x,p) => gen_rem (op =) (fv p,x)
  | Exists(x,p) => gen_rem (op =) (fv p,x);

(* ------------------------------------------------------------------------- *)
(* Quantified variables in terms and formulas.                                     *)
(* ------------------------------------------------------------------------- *)

fun qvt tm =
  case tm of
    Var x => [x]
  | Fn(f,args) => itlist ((curry op union) o qvt) args []
  | Rat x => [];

fun qv fm =
  case fm of
    False => []
  | True => []
  | Atom(R(p,args)) => itlist ((curry op union) o qvt) args []
  | Not(p) => qv p
  | And(p,q) => (qv p) union (qv q)
  | Or(p,q) => (qv p) union (qv q)
  | Imp(p,q) => (qv p) union (qv q)
  | Iff(p,q) => (qv p) union (qv q)
  | Forall(x,p) => [x] union (qv p)
  | Exists(x,p) => [x] union (qv p);

(* ------------------------------------------------------------------------- *)
(* Substitution within terms.                                                *)
(* ------------------------------------------------------------------------- *)

fun instantiate vlist tlist =
  itlist2 (fn x =>fn t => (x |-> t) slt) vlist tlist undefined;

fun termsubst sfn tm =
  case tm of
    Var x => tryapplyd slt sfn x tm
  | Fn(f,args) => Fn(f,map (termsubst sfn) args)
  | Rat x => tm;

(* ------------------------------------------------------------------------- *)
(* Incorrect substitution in formulas, and example showing why it's wrong.   *)
(* ------------------------------------------------------------------------- *)

fun formsubst subfn fm =    (* WRONG! *)
  case fm of
    False => False
  | True => True
  | Atom(R(p,args)) => Atom(R(p,map (termsubst subfn) args))
  | Not(p) => Not(formsubst subfn p)
  | And(p,q) => And(formsubst subfn p,formsubst subfn q)
  | Or(p,q) => Or(formsubst subfn p,formsubst subfn q)
  | Imp(p,q) => Imp(formsubst subfn p,formsubst subfn q)
  | Iff(p,q) => Iff(formsubst subfn p,formsubst subfn q)
  | Forall(x,p) =>Forall(x,formsubst (undefine slt x subfn) p)
  | Exists(x,p) =>Exists(x,formsubst (undefine slt x subfn) p);

(*formsubst ("y" := Var "x") (parse"forall x. x = y"); *)

(* ------------------------------------------------------------------------- *)
(* Variant function and examples.                                            *)
(* ------------------------------------------------------------------------- *)

fun variant x vars =
  if mem x vars then variant (x^"'") vars else x;

(*variant "x" ["y", "z"];

variant "x" ["x", "y"];

variant "x" ["x", "x'"];*)

(* ------------------------------------------------------------------------- *)
(* The correct version.                                                      *)
(* ------------------------------------------------------------------------- *)

fun formsubst subfn fm =
  case fm of
    False => False
  | True => True
  | Atom(R(p,args)) => Atom(R(p,map (termsubst subfn) args))
  | Not(p) => Not(formsubst subfn p)
  | And(p,q) => And(formsubst subfn p,formsubst subfn q)
  | Or(p,q) => Or(formsubst subfn p,formsubst subfn q)
  | Imp(p,q) => Imp(formsubst subfn p,formsubst subfn q)
  | Iff(p,q) => Iff(formsubst subfn p,formsubst subfn q)
  | Forall(x,p) => formsubstq subfn (fn (x,p) => Forall(x,p)) (x,p)
  | Exists(x,p) => formsubstq subfn (fn (x,p) => Exists(x,p)) (x,p)
and formsubstq subfn quant (x,p) =
    let val subfn' = undefine slt x subfn
	val x' = if exists (fn y => mem x (fvt(tryapplyd slt subfn' y (Var y))))
			   (gen_rem (op =) (fv p,x))
		 then variant x (fv(formsubst subfn' p)) else x 
    in quant(x',formsubst ((x |-> Var x') slt subfn) p)
    end;

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)
(*
formsubst ("y" := Var "x") (parse"forall x. x = y");

formsubst ("y" := Var "x") <<forall x x'. x = y ==> x = x'>>;;
*)




end;
