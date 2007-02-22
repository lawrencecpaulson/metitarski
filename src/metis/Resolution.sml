(* ========================================================================= *)
(* THE RESOLUTION PROOF PROCEDURE                                            *)
(* Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

(*
app load
 ["Moscow", "Useful", "Term", "Thm", "Canon", "Support",
  "Stream", "Solver", "Meter", "Units", "Clauseset"];
*)

(*
*)
structure Resolution :> Resolution =
struct

open Useful Term Meter Solver;

infix |-> ::> @> oo ## ::* ::@;

structure I = Intset;
structure S = Stream;

type clause = Clause.clause;
type distance = Support.distance;

val interesting_clauses : clause list ref = ref [];

(* ------------------------------------------------------------------------- *)
(* Chatting.                                                                 *)
(* ------------------------------------------------------------------------- *)

val module = "Resolution";
fun chatting l = tracing {module = module, level = l};
fun chat s = (trace s; true)

(* ------------------------------------------------------------------------- *)
(* Parameters.                                                               *)
(* ------------------------------------------------------------------------- *)

type parameters =
  {clause_parm : Clause.parameters,
   set_parm    : Clauseset.parameters,
   sos_parm    : Support.parameters};

val defaults : parameters =
  {clause_parm = Clause.defaults,
   set_parm    = Clauseset.defaults,
   sos_parm    = Support.defaults};

type 'a parmupdate = ('a -> 'a) -> parameters -> parameters;

fun update_clause_parm f (parm : parameters) : parameters =
  let val {clause_parm = c, sos_parm = a, set_parm = b} = parm
  in {clause_parm = f c, sos_parm = a, set_parm = b}
  end;

fun update_set_parm f (parm : parameters) : parameters =
  let val {clause_parm = c, sos_parm = a, set_parm = b} = parm
  in {clause_parm = c, sos_parm = a, set_parm = f b}
  end;

fun update_sos_parm f (parm : parameters) : parameters =
  let val {clause_parm = c, sos_parm = a, set_parm = b} = parm
  in {clause_parm = c, sos_parm = f a, set_parm = b}
  end;

(* ------------------------------------------------------------------------- *)
(* Helper functions                                                          *)
(* ------------------------------------------------------------------------- *)

fun ofilt _ NONE = NONE | ofilt p (s as SOME x) = if p x then s else NONE;

local fun ins (c,i) = Intmap.insert (i, #id (Clause.dest_clause c), c);
in fun insert cls init = foldl ins init cls;
end;

val thm_to_formula = list_mk_disj o Thm.clause;

val clause_id = #id o Clause.dest_clause;

fun clause_to_string cl =
  PP.pp_to_string (!LINE_LENGTH) Clause.pp_clause cl;

fun clauses_to_string cls =
  PP.pp_to_string (!LINE_LENGTH) (pp_list Clause.pp_clause) cls;

(* ------------------------------------------------------------------------- *)
(* Resolution                                                                *)
(* ------------------------------------------------------------------------- *)

fun is_algebraic (Var n) = false |
    is_algebraic (Fn ("f",[_])) = false | 
    is_algebraic (Fn ("g",[_])) = false | 
    is_algebraic (Fn ("ln",[_])) = false |
    is_algebraic (Fn ("exp",[_])) = false |
    is_algebraic (Fn ("/",[_,_])) = false |
    is_algebraic (Fn (n, argL)) = (List.all is_algebraic argL);

fun is_algebraic_literal (Atom t) = is_algebraic t |
    is_algebraic_literal (Not f) = is_algebraic_literal f;

fun is_algebraic_clause cl =
  let
    val literals = Clause.literals cl;
  in
    List.all is_algebraic_literal literals
  end; 

fun mk_numeric n = Fn (IntInf.toString n, []);

fun dest_numeric (Fn (fname,[])) = IntInf.fromString fname
  | dest_numeric _               = NONE;

fun truthOf true = True
  | truthOf false = False;

local open IntInf in
fun simp_apply "*" [x,y] = mk_numeric (x*y)
  | simp_apply "/" [x,y] = 
      if y <> 0 andalso x mod y = 0 then mk_numeric (x div y)
      else Fn("/", map mk_numeric [x,y])
  | simp_apply "+" [x,y] = mk_numeric (x+y)
  | simp_apply "-" [x,y] = mk_numeric (x-y)
  | simp_apply "-" [x] = mk_numeric (~x);

fun simp_apply_lit "=" [x,y] = truthOf (x=y)
  | simp_apply_lit "<" [x,y] = truthOf (x<y)
  | simp_apply_lit "<=" [x,y] = truthOf (x<=y)
end;

fun arith_simplify_term (Fn (fname,args)) =
      let val args' = map arith_simplify_term args
      in
          if mem fname ["*","/","+","-" (*,"^"*)] 
          then simp_apply fname (map (valOf o dest_numeric) args')
               handle Option => Fn (fname, args')
          else Fn (fname, args')
      end
  | arith_simplify_term t = t;

fun arith_simplify_literal (Atom (Fn (fname,args))) = 
      let val args' = map arith_simplify_term args
      in
          if mem fname ["=","<","<="] 
          then simp_apply_lit fname (map (valOf o dest_numeric) args')
               handle Option => Atom (Fn (fname, args'))
          else Atom (Fn (fname, args'))
      end
  | arith_simplify_literal (Not f) =
	let
	   val f' = arith_simplify_literal f;
           val f'' = if (f' = True) then False else
                     if (f' = False) then True else
                     (Not f'); 
	in
           f''
	end 
  | arith_simplify_literal l = l;


fun arith_simplify_clause cl =
  let
    val literals = filter (fn l => l <> False) 
                     (map arith_simplify_literal (Clause.literals cl));
    val parm = #parm (Clause.dest_clause cl);
  in
    if exists (fn l => l = True) literals then NONE
    else SOME (Clause.mk_clause parm (Thm.AXIOM literals))
  end; 


fun trans_term (Term.Var s) = (Fol.Var s) 
    | trans_term (Term.Fn (s,[])) = 
         (case (IntInf.fromString s) of NONE => (Fol.Var s)
            | (SOME n) => (Fol.Rat (Rat.rat_of_intinf n)))
    | trans_term (Term.Fn ("neg",[(Term.Fn (s,[]))])) = 
         (case (IntInf.fromString s) of NONE => (Fol.Var ("~"^s))
            | (SOME n) => (Fol.Rat (Rat.neg (Rat.rat_of_intinf n)))) 
    | trans_term (Term.Fn ("power",ts)) = (Fol.Fn ("^",(map trans_term ts)))
    | trans_term (Term.Fn (s,ts)) = (Fol.Fn (s,(map trans_term ts)));

fun trans_form fm = 
  case fm of
    Term.False => Formulas.False
  | Term.True => Formulas.True
  | Term.Atom (Term.Fn (s,t)) => Formulas.Atom (R (s,(map trans_term t)))
  | Term.Not p => Formulas.Not (trans_form p) 
  | Term.And (p,q) => Formulas.And ((trans_form p),(trans_form q))
  | Term.Or (p,q) => Formulas.Or ((trans_form p),(trans_form q))
  | Term.Imp (p,q) => Formulas.Imp ((trans_form p),(trans_form q))
  | Term.Iff (p,q) => Formulas.Iff ((trans_form p),(trans_form q))
  | Term.Forall (x,p) => Formulas.Forall (x,(trans_form p))
  | Term.Exists (x,p) => Formulas.Exists (x,(trans_form p));

fun clause_fol_formula_list cl = map trans_form (Clause.literals cl); 

fun disj_of_literals cl = 
Fol.disjunction (clause_fol_formula_list cl);

fun conj_of_clauses cls = 
Fol.conjunction (map (disj_of_literals) cls);

(*
  Printout the new clauses in a format suitable for RCF.
  Print out only ground and algebraic clauses
*)

(*
fun qelim_clause_printout cl = 
    if (is_algebraic_clause cl) then
    chat ((clause_to_string cl) ^ "\n") 
    else
    true; 
*)
(*
fun qelim_clause_printout cl = 
let 
  val () = 
    if (is_algebraic_clause cl) then interesting_clauses := (cl :: !interesting_clauses) else ()
    val _ = chat ((clauses_to_string (!interesting_clauses)) ^ "\n");
  in
    ()
  end; 
*)
(*
fun qelim_clause_printout cl = 
let 
  val () = 
    if (is_algebraic_clause cl) then interesting_clauses := (cl :: !interesting_clauses) else ()
  in
    Fol.fol_formula_printer (REAL.real_qelim (Formulas.Exists ("u", (conj_of_clauses (!interesting_clauses)))))  end;
*)

fun equal_cl cl1 cl2 = Clause.literals cl1 = Clause.literals cl2;

fun mem_cl x = List.exists (equal_cl x);

fun insert_cl (x,s) = if mem_cl x s then s else x :: s;

fun union_cl s t = foldl insert_cl t s;

(* Removes duplicates *)
fun setify_cl s = union_cl s [];

fun qelim_printout cls = 
  case setify_cl (List.filter is_algebraic_clause cls) of
      [] => cls
    | algebraic_cls =>
        let 
          val algebraic_cls = List.mapPartial arith_simplify_clause algebraic_cls
             (*NOT CLEAR why the line above is needed: isn't simplification being done
               below in "select"? Ask Joe. 2007-02-15 LCP*)
          val _ = interesting_clauses := union_cl algebraic_cls (!interesting_clauses);
          val rcf_out = (REAL.real_qelim (Formulas.Exists ("u", (conj_of_clauses (!interesting_clauses)))))
          val _ = chatting 2 andalso 
                  chat ("new clauses\n" ^ clauses_to_string cls ^ "\n") ; 
          val _ = chatting 1 andalso 
                  chat ("Calling RCF\n" ^ clauses_to_string (!interesting_clauses) ^ "\n");
          in 
            if (rcf_out = Formulas.False) then 
               (chat "CONTRADICTION FOUND BY RCF!!!\n";
                chat (clauses_to_string (!interesting_clauses) ^ "\n");
                interesting_clauses := [];
                Clause.mk_clause Clause.defaults (Thm.AXIOM []) :: cls)
            else cls
       end;
    

datatype resolution = RES of {set : Clauseset.clauseset, sos : Support.sos};

fun update_set b res =
  let val RES {set = _, sos = a} = res
  in RES {set = b, sos = a}
  end;

fun update_sos a res =
  let val RES {set = b, sos = _} = res
  in RES {set = b, sos = a}
  end;

fun dest (RES r) = r;

fun size (RES {set,sos,...}) =
  {used = Clauseset.size set, waiting = Support.size sos,
   rewrites = Clause.size (Clauseset.rewrites set)};

fun units (RES {set,...}) = Clauseset.units set;

fun new_units units (res as RES {set,...}) =
  update_set (Clauseset.new_units units set) res;

fun mk_axioms thms hyps =
  let
    val thms = map thm_to_formula thms
    and hyps = map thm_to_formula hyps
  in
    if null thms then hyps else thms @ map Not hyps
  end;

fun mk_thms_hyps (clause_parm : Clause.parameters) thms hyps =
  let
    val thms = map (Clause.mk_clause clause_parm) thms
    and hyps = map (Clause.mk_clause clause_parm) hyps
  in
    if #literal_order clause_parm then ([], hyps @ thms) else
      let val (noneqs,eqs) = List.partition (null o Clause.largest_eqs) thms
      in (noneqs, hyps @ eqs)
      end
  end;

fun new (parm : parameters, units, thms, hyps) =
  let
    val {clause_parm,sos_parm,set_parm,...} = parm
    val axioms = mk_axioms thms hyps
    val (thms,hyps) = mk_thms_hyps clause_parm thms hyps
    val set = Clauseset.empty (clause_parm,set_parm)
    val set = Clauseset.new_units units set
    val (thms,set) = Clauseset.factor thms set
    val set = foldl (fn (c,s) => Clauseset.add c s) set thms
    val (hyps,set) = Clauseset.factor hyps set
    val sos = Support.new sos_parm axioms hyps
  in
    RES {set = set, sos = sos}
  end;

local
  fun beef_up set = Option.composePartial (Clauseset.strengthen set, arith_simplify_clause) o 
                    Clauseset.simplify set;

  fun get_clause set sos n =
    case Support.remove sos of NONE => (n,NONE)
    | SOME (dcl,sos) => check set sos n dcl
  and check set sos n (d,cl) =
    case ofilt (not o Clauseset.subsumed set) (beef_up set cl) of
      NONE => get_clause set sos (n + 1)
    | SOME cl => (n, SOME ((d,cl),sos));
in
  fun select res =
    let
      val RES {set,sos,...} = res
      val (n,dcl_sos) = get_clause set sos 0
      val _ = 0 < n andalso chatting 2 andalso chat ("x" ^ int_to_string n)
    in
      case dcl_sos of NONE => NONE
      | SOME ((d,cl),sos) =>
      let
        val res = update_sos sos res
        val {order_stickiness, ...} = #parm (Clause.dest_clause cl)
        val cl = if order_stickiness <= 2 then Clause.drop_order cl else cl
        val set = Clauseset.add cl set
        val res = update_set set res
(*        val _ = qelim_clause_printout cl; *)
      in
        SOME ((d,cl),res)
      end
    end;
end;

fun deduce cl (RES {set,...}) =
  let
    val _ = chatting 4 andalso
          chat ("\ngiven clause:\n" ^ clause_to_string cl ^ "\n")
(*  val _ = qelim_clause_printout cl; *)
    val cls = Clauseset.deduce set (Clause.FRESH_VARS cl)
(*  val _ = map qelim_clause_printout cls; *)
  in
    qelim_printout cls
  end;


fun factor cls res =
  let
    val RES {set,...} = res
    val (cls,set) = Clauseset.factor cls set
    val res = update_set set res
    val _ = chatting 4 andalso
            chat ("\nnew clauses:\n" ^ clauses_to_string cls ^ "\n")
  in
    (cls,res)
  end;


fun add (dist,cls) res =
  let
    val RES {sos,...} = res
    val sos = Support.add (dist,cls) sos
    val res = update_sos sos res
  in
    res
  end;

fun advance res =
  case select res of NONE => NONE
  | SOME ((d,cl),res) =>
    let
      val cls = deduce cl res
      val (cls,res) = factor cls res
      val res = add (d,cls) res
    in
      SOME res
    end;

fun resolution_to_string res =
  let
    val {used = u, waiting = w, rewrites = r} = size res
  in
    "(" ^ int_to_string u ^ "<-" ^ int_to_string w
    ^ (if r = 0 then "" else "=" ^ int_to_string r) ^ ")"
  end;

val pp_resolution = pp_map resolution_to_string pp_string;

(* ------------------------------------------------------------------------- *)
(* The resolution procedure as a solver_node                                 *)
(* ------------------------------------------------------------------------- *)

fun resolution_stream slice_ref units_ref =
  let
    fun stat func res () =
      (chatting 3 andalso chat (resolution_to_string res); func res)

    fun sq f x =
      let
        val _ = chatting 1 andalso chat "["
        val y = f x
        val _ = chatting 1 andalso chat "]"
      in
        y
      end

    fun shove res = new_units (!units_ref) res

    fun swipe res = units_ref := units res

    fun record infs = record_infs (!slice_ref) infs

    fun f res =
      case select res of NONE => (swipe res; S.NIL)
      | SOME dcl_res => g dcl_res
    and g (dcl as (_,cl), res) =
      if not (Clause.is_empty cl) then h dcl res
      else (swipe res; S.CONS (SOME cl, stat (h dcl o shove) res))
    and h (d,cl) res =
      let
        val cls = deduce cl res
        val (cls,res) = factor cls res
        val () = record (length cls + #rewrites (size res))
        val res = add (d,cls) res
      in
        if check_meter (!slice_ref) then f res
        else (swipe res; S.CONS (NONE, stat (f o shove) res))
      end;
  in
    fn (parm,thms,hyps) => stat f (sq new (parm,!units_ref,thms,hyps)) ()
  end;

fun resolution' (name, parm : parameters) =
  mk_solver_node
  {name = name,
   solver_con =
   fn {slice = slice_ref, units = units_ref, thms, hyps} =>
   let
     val _ = chatting 3 andalso chat
       (name ^ "--initializing--#thms=" ^ int_to_string (length thms) ^
        "--#hyps=" ^ int_to_string (length hyps) ^ ".\n")
     val solution_stream =
       S.map (Option.map (sing o #thm o Clause.dest_clause)) o
       resolution_stream slice_ref units_ref
   in
     fn [False] => solution_stream (parm,thms,hyps) | _ => S.NIL
   end};

val resolution = resolution' ("resolution",defaults);

end
