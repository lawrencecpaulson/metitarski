(* ========================================================================= *)
(* THE RESOLUTION PROOF PROCEDURE                                            *)
(* Copyright (c) 2001-2007 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

structure Resolution :> Resolution =
struct

open Useful;

val interesting_clauses : Clause.clause list ref = ref [];
val existential_variables : string list ref = ref [];

(* ------------------------------------------------------------------------- *)
(* Chatting.                                                                 *)
(* ------------------------------------------------------------------------- *)

val module = "Resolution";
fun chatting l = tracing {module = module, level = l};
fun chat s = (trace s; true)

fun clause_to_string cl =
  PP.pp_to_string 72 Clause.pp cl;

fun clauses_to_string cls =
  PP.pp_to_string 72 (Parser.ppList Clause.pp) cls;

(* ------------------------------------------------------------------------- *)
(* Parameters.                                                               *)
(* ------------------------------------------------------------------------- *)

type parameters =
     {active : Active.parameters,
      waiting : Waiting.parameters};

datatype resolution =
    Resolution of
      {parameters : parameters,
       active : Active.active,
       waiting : Waiting.waiting};

(* ------------------------------------------------------------------------- *)
(* Selecting algebraic clauses.                                              *)
(* ------------------------------------------------------------------------- *)

fun is_algebraic (Term.Fn (_,[])) = true 
  | is_algebraic (Term.Fn (f,args)) = mem f ["*","+","-","^"] andalso List.all is_algebraic args
  | is_algebraic _ = false;

fun is_algebraic_literal (Formula.Atom t) = 
      mem (Atom.name t) ["=","<=","<"] andalso List.all is_algebraic (Atom.arguments t) 
  | is_algebraic_literal (Formula.Not f) = is_algebraic_literal f;

fun is_algebraic_clause cl =
  let
    val literals = (map Literal.toFormula o LiteralSet.toList o Clause.literals) cl;
  in
    List.all is_algebraic_literal literals
  end; 

(* ------------------------------------------------------------------------- *)
(* Basic operations.                                                         *)
(* ------------------------------------------------------------------------- *)

val default : parameters =
    {active = Active.default,
     waiting = Waiting.default};

fun new parameters ths =
    let
      val {active = activeParm, waiting = waitingParm} = parameters
      val (active,cls) = Active.new activeParm ths
      val waiting = Waiting.new waitingParm cls
    in
      existential_variables := (Useful.setify o List.concat) (map (NameSet.toList o Clause.consts) cls);
      List.app (fn x => print ("\nexistential variables " ^ x ^ "\n")) (!existential_variables); 
      interesting_clauses := List.filter is_algebraic_clause cls;
      Resolution {parameters = parameters, active = active, waiting = waiting}
    end;

fun active (Resolution {active = a, ...}) = a;

fun waiting (Resolution {waiting = w, ...}) = w;

val pp =
    Parser.ppMap
      (fn Resolution {active,waiting,...} =>
          "Resolution(" ^ Int.toString (Active.size active) ^
          "<-" ^ Int.toString (Waiting.size waiting) ^ ")")
      Parser.ppString;

(* ------------------------------------------------------------------------- *)
(* Transforming terms between Metis and RCF.                                 *)
(* ------------------------------------------------------------------------- *)

fun trans_term (Term.Var s) = (Fol.Var s) 
    | trans_term (Term.Fn (s,[])) = 
         (case (IntInf.fromString s) of NONE => (Fol.Var s)
            | (SOME n) => (Fol.Rat (Rat.rat_of_intinf n)))
    | trans_term (Term.Fn ("-",[(Term.Fn (s,[]))])) = 
         (case (IntInf.fromString s) of NONE => (Fol.Var ("~"^s))
            | (SOME n) => (Fol.Rat (Rat.neg (Rat.rat_of_intinf n)))) 
    | trans_term (Term.Fn ("power",ts)) = (Fol.Fn ("^",(map trans_term ts)))
    | trans_term (Term.Fn (s,ts)) = (Fol.Fn (s,(map trans_term ts)));

fun trans_form fm = 
  case fm of
    Formula.False => Formulas.False
  | Formula.True => Formulas.True
  | Formula.Atom (s,t) => Formulas.Atom (Fol.R (s,(map trans_term t))) 
(*  | Term.Atom (Term.Fn (s,t)) => Formulas.Atom (R (s,(map trans_term t))) *)
  | Formula.Not p => Formulas.Not (trans_form p) 
  | Formula.And (p,q) => Formulas.And ((trans_form p),(trans_form q))
  | Formula.Or (p,q) => Formulas.Or ((trans_form p),(trans_form q))
  | Formula.Imp (p,q) => Formulas.Imp ((trans_form p),(trans_form q))
  | Formula.Iff (p,q) => Formulas.Iff ((trans_form p),(trans_form q))
  | Formula.Forall (x,p) => Formulas.Forall (x,(trans_form p))
  | Formula.Exists (x,p) => Formulas.Exists (x,(trans_form p));

fun to_term (Fol.Var s) = (Term.Var s)
    | to_term (Fol.Rat n) = (Term.Fn (Rat.string_of_rat n,[]))
    | to_term (Fol.Fn ("^",ts)) = (Term.Fn ("^",(map to_term ts))) 
    | to_term (Fol.Fn (s,ts)) = (Term.Fn (s,(map to_term ts)));

fun to_form fm =
  case fm of
    Formulas.False => Formula.False
  | Formulas.True => Formula.True
  | Formulas.Atom (Fol.R (s,t)) => Formula.Atom (s,(map to_term t))
  | Formulas.Not p => Formula.Not (to_form p)
  | Formulas.And (p,q) => Formula.And ((to_form p),(to_form q)) 
  | Formulas.Or (p,q) => Formula.Or ((to_form p),(to_form q)) 
  | Formulas.Imp (p,q) => Formula.Imp ((to_form p),(to_form q)) 
  | Formulas.Iff (p,q) => Formula.Iff ((to_form p),(to_form q)) 
  | Formulas.Forall (x,p) => Formula.Forall (x,(to_form p))
  | Formulas.Exists (x,p) => Formula.Exists (x,(to_form p)); 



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


(* ---------------------------------------------------------------------- *)
(* Conjunction and Disjunction of fol Formulas.                           *)
(* ---------------------------------------------------------------------- *)

fun disjunction [] = False
   | disjunction [x] = x
   | disjunction (x::t) = (Formulas.Or (x,(disjunction t)));

fun conjunction [] = True
   | conjunction [x] = x
   | conjunction (x::t) = (Formulas.And (x,(conjunction t)));

fun simp_and (_,Formulas.False) = Formulas.False |
simp_and (Formulas.False,_) = Formulas.False |
simp_and (x,Formulas.True) = x |
simp_and (Formulas.True,x) = x |
simp_and (a,b) = Formulas.And (a,b);

(* ------------------------------------------------------------------------- *)
(* Simplification of clauses.                                                *)
(* ------------------------------------------------------------------------- *)

fun arith_normalize_literal fm = 
if is_algebraic_literal fm then 
Poly.arith_simplify_literal (Poly.metis_polyformulatest fm)
 else 
fm;

fun clause_fol_formula_list cl =   
  let
    val literals = (map Literal.toFormula o LiteralSet.toList o Clause.literals) cl;
  in
    (map (trans_form o arith_normalize_literal) literals)
  end; 

fun negated_conjunction l = 
conjunction (map Formulas.Not (map (trans_form o arith_normalize_literal) l));

fun disj_of_literals cl = 
disjunction (clause_fol_formula_list cl);

fun conj_of_clauses cls = 
conjunction (map (disj_of_literals) cls);

fun equal_cl cl1 cl2 = (map Literal.toFormula o LiteralSet.toList o Clause.literals) cl1 = (map Literal.toFormula o LiteralSet.toList o Clause.literals) cl2;

fun mem_cl x = List.exists (equal_cl x);

fun insert_cl (x,s) = if mem_cl x s then s else x :: s;

fun union_cl s t = foldl insert_cl t s;

fun extract x s = filter (fn y => not (equal_cl y x)) s;

fun rcf_out c e l = 
  let val body = simp_and (negated_conjunction c,
                           simp_and (trans_form e,
                             simp_and (negated_conjunction (filter is_algebraic_literal l),
                               conj_of_clauses (!interesting_clauses))))
      val fm = foldr Formulas.Exists body (!existential_variables)
  in
    print ("\nCalling RCF\n"); qepcad_fol_formula_printer fm;
    REAL.real_qelim fm
  end;

fun qepcad_out c e l = 
  let val body = simp_and (negated_conjunction c,
                           simp_and (trans_form e,
                             simp_and (negated_conjunction (filter is_algebraic_literal l),
                               conj_of_clauses (!interesting_clauses))))
      val fm = foldl Formulas.Exists body (!existential_variables)
  in
    print ("\nCalling QEPCAD\n"); print (qepcad_fol_formula_printer fm);
    call_qepcad (var_list fm) (qepcad_fol_formula_printer fm)
  end;

fun simp_lits l =  
  let fun simp_lits_helper c [] = []
        | simp_lits_helper c (e::l) = 
	    if is_algebraic_literal e then                        
	       if rcf_out c e l = Formulas.False then 
		   (chatting 2 andalso chat ("\ndeleted literals " ^ Formula.toString e ^ "\n");
		    simp_lits_helper c l)
		else e :: (simp_lits_helper (e::c) l)
	    else e :: (simp_lits_helper c l)
  in simp_lits_helper [] l end;

fun qepcad_simp_lits l =  
  let fun qepcad_simp_lits_helper c [] = []
        | qepcad_simp_lits_helper c (e::l) = 
	    if is_algebraic_literal e then                        
	       if (qepcad_out c e l) then 
		   (chatting 2 andalso chat ("\ndeleted literals " ^ Formula.toString e ^ "\n");
		    qepcad_simp_lits_helper c l)
		else e :: (qepcad_simp_lits_helper (e::c) l)
	    else e :: (qepcad_simp_lits_helper c l)
  in qepcad_simp_lits_helper [] l end;

fun arith_simplify_clause cl =
((*print ("\nsimplifying clause  " ^ clause_to_string cl ^ "\n");*) 
  (let  val literals = filter (fn l => l <> Formula.False) 
                     (map arith_normalize_literal ((map Literal.toFormula o LiteralSet.toList o Clause.literals) cl));
    val parm = #parameters (Clause.dest cl);
  in
    if exists (fn l => l = Formula.True) literals then NONE
     else 
     SOME (Clause.mk {parameters = parm, id = (Clause.id cl), thm = (Thm.axiom (LiteralSet.fromList (map Literal.fromFormula (simp_lits literals))))}) 
  end)); 

fun qepcad_arith_simplify_clause cl =
((*print ("\nsimplifying clause  " ^ clause_to_string cl ^ "\n");*) 
  (let  val literals = filter (fn l => l <> Formula.False) 
                     (map arith_normalize_literal ((map Literal.toFormula o LiteralSet.toList o Clause.literals) cl));
    val parm = #parameters (Clause.dest cl);
  in
    if exists (fn l => l = Formula.True) literals then NONE
     else 
     SOME (Clause.mk {parameters = parm, id = (Clause.id cl), thm = (Thm.axiom (LiteralSet.fromList (map Literal.fromFormula (qepcad_simp_lits literals))))}) 
  end)); 

(* ------------------------------------------------------------------------- *)
(* The main proof loop.                                                      *)
(* ------------------------------------------------------------------------- *)

datatype decision =
    Contradiction of Thm.thm
  | Satisfiable of Thm.thm list;

datatype state =
    Decided of decision
  | Undecided of resolution;

fun iterate resolution =
    let
      val Resolution {parameters,active,waiting} = resolution
(*TRACE2
      val () = Parser.ppTrace Active.pp "Resolution.iterate: active" active
      val () = Parser.ppTrace Waiting.pp "Resolution.iterate: waiting" waiting
*)
    in
      case Waiting.remove waiting of
        NONE =>
        Decided (Satisfiable (map Clause.thm (Active.saturated active)))
      | SOME ((d,cl),waiting) =>
        if Clause.isContradiction cl then
          Decided (Contradiction (Clause.thm cl))
        else
          let
	    val _ = chatting 2 andalso chat ("\ngiven clause:\n" ^ clause_to_string cl ^ "\n")
            val (active,cls) = Active.add active cl
            val _ = chatting 2 andalso not (null cls) andalso
                    chat ("\nunsimplified clauses\n" ^ clauses_to_string cls ^ "\n") ; 
            val cls = List.mapPartial qepcad_arith_simplify_clause cls
            val algebraic_cls = List.filter is_algebraic_clause cls
            val _ = interesting_clauses := union_cl algebraic_cls (!interesting_clauses);
            val _ = chatting 2 andalso not (null cls) andalso
                    chat ("\nnew clauses\n" ^ clauses_to_string cls ^ "\n") ; 
            val _ = chatting 2 andalso not (null algebraic_cls) andalso
                  chat ("interesting clauses\n" ^ clauses_to_string (!interesting_clauses) ^ "\n");
            val _ = chatting 2 andalso not (null algebraic_cls) andalso
                  chat ("new algebraic clauses\n" ^ clauses_to_string algebraic_cls ^ "\n"); 
            val waiting = Waiting.add waiting (d,cls)
          in
            Undecided
              (Resolution
                 {parameters = parameters, active = active, waiting = waiting})
          end
    end;

fun loop resolution =
    case iterate resolution of
      Decided decision => decision
    | Undecided resolution => loop resolution;

end
