(* ========================================================================= *)
(* Basic stuff for propositional logic: datatype, parsing and printing.      *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

datatype prop = Prop of string;

fun pname(Prop s) = s;

(* ------------------------------------------------------------------------- *)
(* Parsing of propositional formulas.                                        *)
(* ------------------------------------------------------------------------- *)

fun parse_propvar vs inp =
  case inp of
    "("::oinp => (Atom(Prop("(")),oinp)
  | _ => Lib.failwith "parse_propvar";

fun parse_propvar vs inp =
  case inp of
    p::oinp => if (p <> "(") then (Atom(Prop(p)),oinp) 
               else Lib.failwith "parse_propvar"
  | _ => Lib.failwith "parse_propvar";

val parsep = make_parser (parse_formula parse_propvar []);

(* ------------------------------------------------------------------------- *)
(* Set this up as default for quotations.                                    *)
(* ------------------------------------------------------------------------- *)

val default_parser = parsep;

(* ------------------------------------------------------------------------- *)
(* Test of the parser.                                                       *)
(* ------------------------------------------------------------------------- *)
(*
val fm = parsep "p ==> q <=> r /\ s \/ (t <=> ~ ~u /\ v)";
val fm = parsep "p ==> q <=> r /\\ s \\/ (t <=> ~  ~u /\\ v)";
val fm = parsep "p ==> q <=> r /\\ s \\/ (t <=> (~(~u)) /\\ v)";
val fm = <<p ==> q <=> r /\ s \/ (t <=> ~ ~u /\ v)>>;
*)
(* ------------------------------------------------------------------------- *)
(* Printer.                                                                  *)
(* ------------------------------------------------------------------------- *)
(*
let print_propvar prec p = print_string(pname p);

let pr = formula_printer print_propvar;
*)

(* ------------------------------------------------------------------------- *)
(* Testing the printer.                                                      *)
(* ------------------------------------------------------------------------- *)


(* ------------------------------------------------------------------------- *)
(* Interpretation of formulas.                                               *)
(* ------------------------------------------------------------------------- *)

fun eval fm v =
  case fm of
    False => false
  | True => true
  | Atom(x) => v(x)
  | Not(p) => not(eval p v)
  | And(p,q) => (eval p v) andalso (eval q v)
  | Or(p,q) => (eval p v) orelse (eval q v)
  | Imp(p,q) => not(eval p v) orelse (eval q v)
  | Iff(p,q) => (eval p v) = (eval q v);

(* ------------------------------------------------------------------------- *)
(* Example of how we could define connective interpretations ourselves.      *)
(* ------------------------------------------------------------------------- *)

infixr 5 -->;
fun p --> q = case (p,q) of (true,false) => false | _ => true;

fun eval fm v =
  case fm of
    False => false
  | True => true
  | Atom(x) => v(x)
  | Not(p) => not(eval p v)
  | And(p,q) => (eval p v) andalso (eval q v)
  | Or(p,q) => (eval p v) orelse (eval q v)
  | Imp(p,q) => eval p v --> eval q v
  | Iff(p,q) => (eval p v) = (eval q v);

(* ------------------------------------------------------------------------- *)
(* Example of use, showing the "partial" evaluation.                         *)
(* ------------------------------------------------------------------------- *)
(*
val fm = <<p /\\ q ==> q /\\ r>>;

val fm = parsep"p /\\ q ==> q /\\ r";
val fm_interp = (eval fm);

eval fm (fn Prop"p" => true | Prop"q" => false | Prop"r" => true);

eval fm (fn Prop"p" => true | Prop"q" => true | Prop"r" => false);
*)

(* ------------------------------------------------------------------------- *)
(* Return the set of propositional variables in a formula.                   *)
(* ------------------------------------------------------------------------- *)

fun atoms fm = atom_union (fn a => [a]) fm;

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

atoms (parsep "p /\\ q \\/ s ==> ~p \\/ (r <=> s)");

(* ------------------------------------------------------------------------- *)
(* Code to print out truth tables.                                           *)
(* ------------------------------------------------------------------------- *)

fun onallvaluations subfn v pvs =
  case pvs of
    [] => subfn v
  | p::ps => let fun v' t q = if q = p then t else v(q) 
	     in
		 onallvaluations subfn (v' false) ps andalso
		 onallvaluations subfn (v' true) ps
	     end;
(*
let print_truthtable fm =
  let pvs = atoms fm in
  let width = itlist (max ** String.length ** pname) pvs 5 + 1 in
  let fixw s = s^String.make(width - String.length s) ' ' in
  let truthstring p = fixw (if p then "true" else "false") in
  let mk_row v =
     let lis = map (fun x => truthstring(v x)) pvs
     and ans = truthstring(eval fm v) in
     print_string(itlist (^) lis ("| "^ans)); print_newline();
     true in
  let separator = String.make (width * length pvs + 9) '-' in
  print_string(itlist (fun s t => fixw(pname s) ^ t) pvs "| formula");
  print_newline(); print_string separator; print_newline();
  onallvaluations mk_row (fun x => false) pvs;
  print_string separator; print_newline();
*)
(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)


(* ------------------------------------------------------------------------- *)
(* Additional examples illustrating formula classes.                         *)
(* ------------------------------------------------------------------------- *)


(* ------------------------------------------------------------------------- *)
(* Recognizing tautologies.                                                  *)
(* ------------------------------------------------------------------------- *)

fun tautology fm =
  onallvaluations (eval fm) (fn s => false) (atoms fm);

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)

tautology (parsep "p \\/ ~p");
tautology (parsep "p \\/ q ==> p");
tautology (parsep "p \\/ q ==> q \\/ (p <=> q)");
tautology (parsep"(p \\/ q) /\\ ~(p /\\ q) ==> (~p <=> q)");

(* ------------------------------------------------------------------------- *)
(* Related concepts.                                                         *)
(* ------------------------------------------------------------------------- *)

fun unsatisfiable fm = tautology(Not fm);

fun satisfiable fm = not(unsatisfiable fm);

(* ------------------------------------------------------------------------- *)
(* Substitution operation.                                                   *)
(* ------------------------------------------------------------------------- *)

fun propsubst subfn lt = onatoms (fn p => Lib.tryapplyd lt subfn p (Atom p));

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

val pandq = (parsep "p /\\ q");
(*
propsubst ((Prop "p") <> pandq) pandq;
*)
(* ------------------------------------------------------------------------- *)
(* Surprising tautologies including Dijkstra's "Golden rule".                *)
(* ------------------------------------------------------------------------- *)

tautology (parsep "(p ==> q) \\/ (q ==> p)");

tautology (parsep"p \\/ (q <=> r) <=> (p \\/ q <=> p \\/ r)");

tautology (parsep"p /\\ q <=> ((p <=> q) <=> p \\/ q)");

(* ------------------------------------------------------------------------- *)
(* Some logical equivalences allowing elimination of connectives.            *)
(* ------------------------------------------------------------------------- *)
(*
tautology (parsep"false <=> p /\\ ~p");
tautology (parsep"true <=> ~(p /\\ ~p)");
tautology (parsep"p \\/ q <=> ~(~p /\\ ~q)");
tautology (parsep"p ==> q <=> ~(p /\\ ~q)");
tautology (parsep"(p <=> q) <=> ~(p /\\ ~q) /\\ ~(~p /\\ q)");

tautology (parsep"true <=> false ==> false");
tautology (parsep"~p <=> p ==> false");
tautology (parsep"p /\\ q <=> (p ==> q ==> false) ==> false");
tautology (parsep"p \\/ q <=> (p ==> false) ==> q");
tautology (parsep"(p <=> q) <=> ((p ==> q) ==> (q ==> p) ==> false) ==> false");*)
(* ------------------------------------------------------------------------- *)
(* Dualization.                                                              *)
(* ------------------------------------------------------------------------- *)

fun subdualize fm =
  case fm of
    False => True
  | True => False
  | Atom(p) => fm
  | Not(p) => Not(subdualize p)
  | And(p,q) => Or(subdualize p,subdualize q)
  | Or(p,q) => And(subdualize p,subdualize q)
  | _ => Lib.failwith "Formula involves connectives ==> and <=>";

fun dualize fm = Not(subdualize fm);

(* ---------------------------------------------------------use "sml";;              (* Utility functions                            *)
use"rat.sml";
use "intro.sml";            (* Trivial example from the introduction        *)

(* ------------------------------------------------------------------------- *)
(* General type of formulas, parser and printer (used for prop and FOL).     *)
(* ------------------------------------------------------------------------- *)

use "formulas.sml";
---------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

dualize (parsep"p \\/ ~p");

(* ------------------------------------------------------------------------- *)
(* Routine simplification.                                                   *)
(* ------------------------------------------------------------------------- *)

fun psimplify1 fm =
  case fm of
    Not False => True
  | Not True => False
  | And(False,q) => False
  | And(p,False) => False
  | And(True,q) => q
  | And(p,True) => p
  | Or(False,q) => q
  | Or(p,False) => p
  | Or(True,q) => True
  | Or(p,True) => True
  | Imp(False,q) => True
  | Imp(True,q) => q
  | Imp(p,True) => True
  | Imp(p,False) => Not p
  | Iff(True,q) => q
  | Iff(p,True) => p
  | Iff(False,q) => Not q
  | Iff(p,False) => Not p
  | _ => fm;

fun psimplify fm =
  case fm of
    Not p => psimplify1 (Not(psimplify p))
  | And(p,q) => psimplify1 (And(psimplify p,psimplify q))
  | Or(p,q) => psimplify1 (Or(psimplify p,psimplify q))
  | Imp(p,q) => psimplify1 (Imp(psimplify p,psimplify q))
  | Iff(p,q) => psimplify1 (Iff(psimplify p,psimplify q))
  | _ => fm;

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

psimplify (parsep"(true ==> (x <=> false)) ==> ~(y \\/ false /\\ z)");

psimplify (parsep"((x ==> y) ==> true) \\/ ~false");

(* ------------------------------------------------------------------------- *)
(* Negation normal form.                                                     *)
(* ------------------------------------------------------------------------- *)

fun nnf fm =
  case fm of
    And(p,q) => And(nnf p,nnf q)
  | Or(p,q) => Or(nnf p,nnf q)
  | Imp(p,q) => Or(nnf(Not p),nnf q)
  | Iff(p,q) => Or(And(nnf p,nnf q),And(nnf(Not p),nnf(Not q)))
  | Not(Not p) => nnf p
  | Not(And(p,q)) => Or(nnf(Not p),nnf(Not q))
  | Not(Or(p,q)) => And(nnf(Not p),nnf(Not q))
  | Not(Imp(p,q)) => And(nnf p,nnf(Not q))
  | Not(Iff(p,q)) => Or(And(nnf p,nnf(Not q)),And(nnf(Not p),nnf q))
  | _ => fm;

(* ------------------------------------------------------------------------- *)
(* Side remark on possible alternative tautology.                            *)
(* ------------------------------------------------------------------------- *)

tautology (parsep"(p <=> q) <=> (p \\/ ~q) /\\ (~p \\/ q)");

(* ------------------------------------------------------------------------- *)
(* Example of NNF function in action.                                        *)
(* ------------------------------------------------------------------------- *)

val fm = (parsep"(p <=> q) <=> ~(r ==> s)");

val fm' = nnf fm;

tautology(Iff(fm,fm'));

(* ------------------------------------------------------------------------- *)
(* More efficient version.                                                   *)
(* ------------------------------------------------------------------------- *)

fun nnfp fm =
  case fm of
      Not(p) =>
        let val (p',p'') = nnfp p in (p'',p') end
  | And(p,q) =>
    let val (p',p'') = nnfp p
	val (q',q'') = nnfp q in
        (And(p',q'),Or(p'',q'')) end
  | Or(p,q) =>
    let val (p',p'') = nnfp p
	val (q',q'') = nnfp q in
        (Or(p',q'),And(p'',q'')) end
  | Imp(p,q) =>
    let val (p',p'') = nnfp p 
	val (q',q'') = nnfp q in
        (Or(p'',q'),And(p',q'')) end
  | Iff(p,q) =>
        let val (p',p'') = nnfp p
	    val (q',q'') = nnfp q in
        (Or(And(p',q'),And(p'',q'')),Or(And(p',q''),And(p'',q'))) end
  | _ => (fm,Not fm);

fun nnf fm = Lib.fst(nnfp(psimplify fm));

(* ------------------------------------------------------------------------- *)
(* Some tautologies remarked on.                                             *)
(* ------------------------------------------------------------------------- *)

tautology
 (parsep"(p ==> p') /\\ (q ==> q') ==> (p \\/ q ==> p' \\/ q')");

tautology
 (parsep"(p ==> p') /\\ (q ==> q') ==> (p /\\ q ==> p' /\\ q')");

(* ------------------------------------------------------------------------- *)
(* Tracking positive and negative occurrences.                               *)
(* ------------------------------------------------------------------------- *)

fun occurrences x fm =
  case fm of
    Atom(y) =>
        (x = y,false)
  | Not(p) =>
        let val (pos,neg) = occurrences x p in (neg,pos) end
  | And(p,q) =>
        let val (pos1,neg1) = occurrences x p
            val (pos2,neg2) = occurrences x q in
            (pos1 orelse pos2,neg1 orelse neg2) end
  | Or(p,q) =>
        let val (pos1,neg1) = occurrences x p
            val (pos2,neg2) = occurrences x q in
            (pos1 orelse pos2,neg1 orelse neg2) end
  | Imp(p,q) =>
    let val (pos1,neg1) = occurrences x p
        val (pos2,neg2) = occurrences x q in
        (neg1 orelse pos2,pos1 orelse neg2) end
  | Iff(p,q) =>
        let val (pos1,neg1) = occurrences x p
            val (pos2,neg2) = occurrences x q in
        if pos1 orelse pos2 orelse neg1 orelse neg2 then (true,true)
        else (false,false) end
  | _ => (false,false);

(* ------------------------------------------------------------------------- *)
(* Disjunctive normal form (DNF) via truth tables.                           *)
(* ------------------------------------------------------------------------- *)

fun list_conj l =
  if l = [] then True else Lib.end_itlist (fn p => fn q => And(p,q)) l;

fun list_disj l =
  if l = [] then False else Lib.end_itlist (fn p => fn q => Or(p,q)) l;

fun mk_lits pvs v =
  list_conj (map (fn p => if eval p v then p else Not p) pvs);

fun allsatvaluations subfn v pvs =
  case pvs of
    [] => if subfn v then [v] else []
  | p::ps => let fun v' t q = if q = p then t else v(q) in
             allsatvaluations subfn (v' false) ps @
             allsatvaluations subfn (v' true) ps end;

fun dnf fm =
    let val pvs = atoms fm
	val  satvals = allsatvaluations (eval fm) (fn s => false) pvs in
	list_disj (map (mk_lits (map (fn p => Atom p) pvs)) satvals) end;

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)

val fm = (parsep"(p /\\ (q \\/ r /\\ s)) /\\ (~p \\/ ~q \\/ ~s)");

dnf fm;;

val fm = (parsep"p /\\ q /\\ r /\\ s /\\ t /\\ u \\/ u /\\ v");

dnf fm;

(* ------------------------------------------------------------------------- *)
(* DNF via distribution.                                                     *)
(* ------------------------------------------------------------------------- *)

fun distrib fm =
  case fm of
    And(p,(Or(q,r))) => Or(distrib(And(p,q)),distrib(And(p,r)))
  | And(Or(p,q),r) => Or(distrib(And(p,r)),distrib(And(q,r)))
  | _ => fm;

fun rawdnf fm =
  case fm of
    And(p,q) => distrib(And(rawdnf p,rawdnf q))
  | Or(p,q) => Or(rawdnf p,rawdnf q)
  | _ => fm;

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

val fm = (parsep"(p /\\ (q \\/ r /\\ s)) /\\ (~p \\/ ~q \\/ ~s)");

rawdnf fm;

(* ------------------------------------------------------------------------- *)
(* A version using a list representation.                                    *)
(* ------------------------------------------------------------------------- *)

fun distrib s1 s2 = Lib.allpairs (Lib.curry op Lib.union) s1 s2; 
    (** Value restriction hell!  *)
        (** Need it for FOL formulas *)
fun purednf fm =
  case fm of
    And(p,q) => distrib (purednf p) (purednf q)
  | Or(p,q) => (Lib.curry op Lib.union) (purednf p) (purednf q)
  | _ => [[fm]];

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

purednf fm;;

(* ------------------------------------------------------------------------- *)
(* Filtering out noncontradictory disjuncts only.                            *)
(* ------------------------------------------------------------------------- *)

fun negative (Not p) = true 
  | negative _ = false;

fun positive lit = not(negative lit);

fun negate (Not p) = p 
  | negate p = Not p;

fun contradictory lits =
  let val (pos,neg) = Lib.partition positive lits in
  (Lib.inter (pos,(map negate neg))) <> [] end;

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

Lib.filter (Lib.non contradictory) (purednf fm);;

(* ------------------------------------------------------------------------- *)
(* With subsumption checking, done very naively (quadratic).                 *)
(* ------------------------------------------------------------------------- *)

fun subsumes s1 s2 = Lib.psubset s2 s1;

fun subsume cls =
  Lib.filter (fn cl => not(Lib.exists (subsumes cl) cls)) cls;

fun simpdnf fm =
    if fm = False then []
    else if fm = True then [[]]
    else subsume (Lib.filter (Lib.non contradictory) (purednf(nnf fm)));

(* ------------------------------------------------------------------------- *)
(* Mapping back to a formula.                                                *)
(* ------------------------------------------------------------------------- *)

fun dnf fm = list_disj(map list_conj (simpdnf fm));

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

dnf fm;

tautology(Iff(fm,dnf fm));

(* ------------------------------------------------------------------------- *)
(* Conjunctive normal form (CNF) by duality.                                 *)
(* ------------------------------------------------------------------------- *)

fun purecnf fm = Lib.smap2 (Lib.smap2 negate) (purednf(nnf(Not fm)));

(*fun simpcnf fm = subsume (filter (non contradictory) (purecnf fm));*)

fun simpcnf fm = 
  if fm = False then [[]] else if fm = True then [] else
  let val cjs = Lib.filter (Lib.non contradictory) (purecnf(nnf fm)) in
  Lib.filter (fn c => not(Lib.exists (fn c' => Lib.psubset c' c) cjs)) cjs end;


fun cnf fm = list_conj(map list_disj (simpcnf fm));

(* ------------------------------------------------------------------------- *)
(* Example.                                                                  *)
(* ------------------------------------------------------------------------- *)

cnf fm;

cnf(Iff(fm,cnf fm));
