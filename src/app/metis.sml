(* ========================================================================= *)
(* THE METIS PROVER AS AN SML APPLICATION                                    *)
(*                                                                           *)
(* Copyright (c) 2001-2004 Joe Hurd                                          *)
(*                                                                           *)
(* Metis is free software; you can redistribute it and/or modify             *)
(* it under the terms of the GNU General Public License as published by      *)
(* the Free Software Foundation; either version 2 of the License, or         *)
(* (at your option) any later version.                                       *)
(*                                                                           *)
(* Metis is distributed in the hope that it will be useful,                  *)
(* but WITHOUT ANY WARRANTY; without even the implied warranty of            *)
(* MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the             *)
(* GNU General Public License for more details.                              *)
(*                                                                           *)
(* You should have received a copy of the GNU General Public License         *)
(* along with Metis; if not, write to the Free Software                      *)
(* Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA *)
(* ========================================================================= *)

(* Setting the trace level *)

val () = Useful.trace_level := 3;

(* Infix operators *)

infixr ## |-> ::> @> oo;

(* An exception for prover errors *)

exception METIS_ERR of string;

(* Creating nice output *)

val show_goal = ref false;
val show_comments = ref true;
val show_size = ref true;
val show_category = ref true;
val show_proof = ref false;

val size = String.size;  (*LCP*)

fun advertize s = print ("==" ^ s ^ Useful.nchars #"=" (77 - size s) ^ "\n\n");

fun separator () = print (Useful.nchars #"-" 79 ^ "\n\n");

fun error s = print ("ERROR: " ^ s ^ "\n\n");

fun cutoff max =
  let
    fun cut feas sofa l =
      let val poss = sofa ^ " ... " ^ Useful.int_to_string (length l) ^ " more"
      in cut' (if size poss < max then poss else feas) sofa l
      end
    and cut' _ sofa [] = sofa
      | cut' feas sofa (h :: t) =
      let val sofa' = if sofa = "" then h else sofa ^ " " ^ h
      in if size sofa' < max then cut feas sofa' t else feas
      end
  in
    cut "" ""
  end;

val showings : (string * bool ref) list ref = ref
  [("goal", show_goal),
   ("comments", show_comments),
   ("size", show_size),
   ("category", show_category),
   ("proof", show_proof),
   ("id", Clause.show_id),
   ("constraint", Clause.show_constraint)];

local
  fun join [] = "none"
    | join ((h,_) :: t) = foldl (fn ((x,_),y) => y ^ ", " ^ x) h t;
in
  fun all_showings () = join (!showings);
  fun list_showings () = join (List.filter (fn (_,r) => !r) (!showings));
end;

fun flip_showing x =
  case List.find (fn (y,_) => x = y) (!showings) of NONE => false
  | SOME (_,r) => (r := not (!r); true);

local
  fun b2s true = "on" | b2s false = "off";
  fun v2s true = "visible" | v2s false = "invisible";
  val i2s = Useful.int_to_string;
  val l2s = Meter.limit_to_string;
  fun io2s NONE = "NONE" | io2s (SOME i) = "SOME " ^ i2s i;
  val r2s = Useful.real_to_string;
in
  fun print_settings () =
    print
    (Metis.parameters_to_string (!Metis.settings) ^ "\n" ^
     "limit .................. " ^ l2s (!Metis.limit) ^ "\n" ^
     "verbose ................ " ^ i2s (!Useful.trace_level) ^ "\n" ^
     "showing: " ^ list_showings () ^ ".\n" ^
     "\n");
end;

(* The core proving function *)

val test_mode = ref (NONE : string option);

local
  fun display_goal goal = print (Term.formula_to_string goal ^ "\n\n");

  fun display_comment "" = ()
    | display_comment c =
    let
      val l = String.fields (Useful.equal #"\n") c
      val s = foldl (fn (x,y) => y^"\n "^x) ("\"" ^ hd l) (tl l) ^ "\"\n\n"
    in
      print s
    end;

  fun display_size goal {thms,hyps} =
    let
      fun plural 1 s = "1 " ^ s | plural n s = Int.toString n ^ " " ^ s ^ "s"
      val lits = map Thm.clause (thms @ hyps)
      val cls = map Term.list_mk_disj lits
      val n_cls = length cls
      val n_lits = foldl op+ 0 (map length lits)
      val n_sym = foldl op+ 0 (map (Term.formula_size o Term.literal_atom)
                                   (List.concat lits))
      val n_goal = Term.formula_size goal
    in
      "Size: " ^ plural n_cls "clause"
      ^ ", " ^ plural n_lits "literal"
      ^ ", " ^ plural n_lits "symbol"
      ^ " (" ^ Int.toString n_goal ^ " in original goal).\n\n"
    end

  fun display_category {thms,hyps} =
    let
      val lits = map Thm.clause (thms @ hyps)
      val cls = map Term.list_mk_disj lits
      val cat = Canon.categorize_clauses cls
    in
      "Category: " ^ Canon.category_to_string cat ^ ".\n\n"
    end;

  fun refute {thms,hyps} =
      let
        val solv = Metis.metis' (!Metis.settings)
        val inp = {limit = !Metis.limit, thms = thms, hyps = hyps}
      in
        Solver.refute (Solver.initialize solv inp)
      end;

  fun attack goal =
    let
      val cls = Thm.clauses goal
      val () = if not (!show_size) then () else print (display_size goal cls)
      val () = if not (!show_category) then () else print (display_category cls)
      val res = Useful.try refute cls
      val stat =
        if Option.isSome res then "SUCCESSFULLY PROVED" else "FAILED TO PROVE"
    in
      (print ("\n" ^ stat ^ "\n\n"); res)
    end;

  fun display_proof NONE = ()
    | display_proof (SOME th) =
    print ("\n" ^ Thm.proof_to_string (Thm.proof th));
in
  fun process name comment goal =
    let
      val () = print ("Problem: " ^ name ^ "\n\n")
      val () = if not (!show_goal) then () else display_goal goal
      val () = if not (!show_comments) then () else display_comment comment
      val th = if !test_mode = SOME "read" then NONE
               else Portable.time attack goal
      val () = if not (!show_proof) then () else display_proof th
    in
      print "\n"
    end;
end;

local
  open Useful;

  fun dest_known p ({name = n, probs = s, ...}: 'a set) = (*LCP*)
    if p = n then s else
      let
        val norm = String.map Char.toLower
        val x = norm (String.extract (p, 1 + size n, NONE))
        fun filt ({name, ...}: 'a problem) = String.isPrefix x (norm name)   (*LCP*)
      in
        List.filter filt s
      end;

  val known_sets : Term.thing Problem.set list = map (fn x => x ())
    [Problem.std,
     Problem.quick,
     Problem.instant,
     Problem.nonequality,
     Problem.equality,
     Problem.tptp,
     Problem.hol,
     Problem.puzzle,
     Problem.benchmark,
     Problem.meson_benchmark];
  fun info_f ({name = x, blurb = d, ...}: 'a set) = (x,d);  (*LCP*)
in
  val known_sets_info = map info_f known_sets;  (*LCP*)

  fun dest_known_set p =
    let val s = hd (String.fields (equal #".") p)
    in Option.map (dest_known p) (List.find (equal s o #name) known_sets)
    end;

  val is_known_set = Option.isSome o dest_known_set;
end;

fun process_set n =
  let
    val s =
      case dest_known_set n of SOME s => s
      | NONE => raise Fail ("unknown problem set: \"" ^ n ^ "\"")
    fun f {name, comment, goal} = process name comment (Term.parse_formula goal)
  in
    case s of [] => ()
    | p :: ps => (f p; app (fn x => (separator (); f x)) ps)
  end;

(* Get options from the command line *)

local
  open Useful Options Solver Metis;

  fun toggle_proc f = begin_proc end_proc (fn s => f s not);

  fun set_proc p f = begin_proc (p end_proc) (fn s => fn i => f s (K i));

  fun update_resolution _ f ((Resolution p, s, c) :: l) =
    (Resolution (f p), s, c) :: l
    | update_resolution p _ _ =
    raise Optionexit
      {success = false, usage = false,
       message = SOME ("create resolution prover " ^
                       "before tweaking parameter " ^ p)};

  fun update_meson _ f ((Meson p, s, c) :: rest) = (Meson (f p), s, c) :: rest
    | update_meson _ f ((Delta p, s, c) :: rest) = (Delta (f p), s, c) :: rest
    | update_meson p _ _ =
    raise Optionexit
      {success = false, usage = false,
       message = SOME ("create meson or delta prover " ^
                       "before tweaking parameter " ^ p)};

  fun update_sos s ((p,_,c) :: l) =
    let
      val (f,s') =
        if not (String.isPrefix "?" s) then (I,s)
        else (Option.map only_if_everything, String.extract (s,1,NONE))
      val sos =
        case s' of
          "P" => SOME all_positive
        | "N" => SOME all_negative
        | "-" => NONE
        | "p" => SOME one_positive
        | "n" => SOME one_negative
        | "1" => SOME everything
        | _ => raise Optionexit
                 {success = false, usage = false,
                  message = SOME ("unknown set of support: \"" ^ s ^ "\"")}
    in
      (p, f sos, c) :: l
    end
    | update_sos _ [] =
    raise Optionexit
      {success = false, usage = false,
       message = SOME "create a prover before specifying set of support"};

  fun update_cost n r ((p,s,_) :: l) =
    (p, s, (if n = "time" then Time r else Infs r)) :: l
    | update_cost _ _ [] =
    raise Optionexit
      {success = false, usage = false,
       message = SOME "create a prover before specifying cost function"};

  local
    val virgin_settings = ref true;
  in
    fun change f =
      (if not (!virgin_settings) then ()
       else (virgin_settings := false; settings := []);
       settings := rev (f (rev (!settings))));
  end;
in
  val prover_options =
    [{switches = ["-t","--time"], arguments = ["SECS"],
      description = "time per problem",
      processor =
        begin_proc (option_proc ("-", real_proc (SOME 0.0, NONE)) end_proc)
          (fn s => fn x => limit := {time = x, infs = NONE})},
     {switches = ["-r","--resolution"], arguments = [],
      description = "create resolution prover",
      processor =
        begin_proc end_proc (fn _ => change (cons default_resolution))},
     {switches = ["","-rt","--term-order"], arguments = [],
      description = "toggle ordered paramodulation",
      processor =
        toggle_proc
          (fn p =>
           change
           o update_resolution p
           o Resolution.update_clause_parm
           o Clause.update_term_order)},
     {switches = ["","-rl","--literal-order"], arguments = [],
      description = "toggle ordered resolution",
      processor =
        toggle_proc
          (fn p =>
           change
           o update_resolution p
           o Resolution.update_clause_parm
           o Clause.update_literal_order)},
     {switches = ["","-ro","--order-stickiness"], arguments = ["0..3"],
      description = "stickiness of term order constraints",
      processor =
        set_proc (int_proc (SOME 0, SOME 3))
          (fn p =>
           change
           o update_resolution p
           o Resolution.update_clause_parm
           o Clause.update_order_stickiness)},
     {switches = ["","-rp","--order-precision"], arguments = ["0..3"],
      description = "precision of term order constraints",
      processor =
        set_proc (int_proc (SOME 0, SOME 3))
          (fn p =>
           change
           o update_resolution p
           o Resolution.update_clause_parm
           o Clause.update_termorder_parm
           o Termorder.update_precision)},
     {switches = ["","-rs","--subsumption"], arguments = ["{pre,post}"],
      description = "toggle forward subsumption",
      processor =
        begin_proc (enum_proc ["pre","post"] end_proc)
          (fn p => fn n =>
           (change
            o update_resolution p
            o Resolution.update_set_parm
            o (if n = "pre" then Clauseset.update_prefactoring
               else Clauseset.update_postfactoring)
            o Clauseset.update_subsumption) not)},
     {switches = ["","-rw","--simp"],
      arguments = ["{pre,post}", "0..2"],
      description = "amount of simplification by rewriting",
      processor =
        begin_proc
          (enum_proc ["pre","post"] (int_proc (SOME 0, SOME 2) end_proc))
          (fn p => fn n => fn i =>
           (change
            o update_resolution p
            o Resolution.update_set_parm
            o (if n = "pre" then Clauseset.update_prefactoring
               else Clauseset.update_postfactoring)
            o Clauseset.update_simplification) (K i))},
     {switches = ["","-rx","--splitting"], arguments = ["{pre,post}"],
      description = "toggle clause splitting",
      processor =
        begin_proc (enum_proc ["pre","post"] end_proc)
          (fn p => fn n =>
           (change
            o update_resolution p
            o Resolution.update_set_parm
            o (if n = "pre" then Clauseset.update_prefactoring
               else Clauseset.update_postfactoring)
            o Clauseset.update_splitting) not)},
     {switches = ["","-rz","--size-power"], arguments = ["N"],
      description = "effect of clause size on weight",
      processor =
        set_proc (real_proc (SOME 0.0, NONE))
          (fn p =>
           change
           o update_resolution p
           o Resolution.update_sos_parm
           o Support.update_size_power)},
     {switches = ["","-rn","--literal-power"], arguments = ["N"],
      description = "effect of #literals on clause weight",
      processor =
        set_proc (real_proc (SOME 0.0, NONE))
          (fn p =>
           change
           o update_resolution p
           o Resolution.update_sos_parm
           o Support.update_literal_power)},
     {switches = ["","-rd","--model-power"], arguments = ["N"],
      description = "effect of model checking on clause weight",
      processor =
        set_proc (real_proc (SOME 0.0, NONE))
          (fn p =>
           change
           o update_resolution p
           o Resolution.update_sos_parm
           o Support.update_model_power)},
     {switches = ["","-rm","--add-model"], arguments = ["N"],
      description = "add a finite model with domain {0..N-1}",
      processor =
        set_proc (int_proc (SOME 0, NONE))
          (fn p =>
           change
           o update_resolution p
           o Resolution.update_sos_parm
           o Support.update_model_parms
           o (fn n => fn l => l @ [Model.update_size n Model.defaults]))},
     {switches = ["-m","--meson"], arguments = [],
      description = "create model elimination prover",
      processor = begin_proc end_proc (fn _ => change (cons default_meson))},
     {switches = ["-d","--delta"], arguments = [],
      description = "create delta prover",
      processor = begin_proc end_proc (fn _ => change (cons default_delta))},
     {switches = ["","-ma","--ancestor-pruning"], arguments = [],
      description = "toggle ancestor pruning",
      processor =
        toggle_proc
          (fn p =>
           change
           o update_meson p
           o Meson.update_ancestor_pruning)},
     {switches = ["","-mb","--ancestor-cutting"], arguments = [],
      description = "toggle ancestor cutting",
      processor =
        toggle_proc
          (fn p =>
           change
           o update_meson p
           o Meson.update_ancestor_cutting)},
     {switches = ["","-ms","--state-simplify"], arguments = [],
      description = "toggle state simplification",
      processor =
        toggle_proc
          (fn p =>
           change
           o update_meson p
           o Meson.update_state_simplify)},
     {switches = ["","-mc","--cache-cutting"], arguments = [],
      description = "toggle cache cutting",
      processor =
        toggle_proc
          (fn p =>
           change
           o update_meson p
           o Meson.update_cache_cutting)},
     {switches = ["","-md","--divide-conquer"], arguments = [],
      description = "toggle divide & conquer searching",
      processor =
        toggle_proc
          (fn p =>
           change
           o update_meson p
           o Meson.update_divide_conquer)},
     {switches = ["","-mu","--unit-lemmaizing"], arguments = [],
      description = "toggle unit lemmaizing",
      processor =
        toggle_proc
          (fn p =>
           change
           o update_meson p
           o Meson.update_unit_lemmaizing)},
     {switches = ["","-ml","--sort-literals"], arguments = ["0..2"],
      description = "optimizing literals in rules",
      processor =
        set_proc (int_proc (SOME 0, SOME 2))
          (fn p =>
           change
           o update_meson p
           o Meson.update_sort_literals)},
     {switches = ["","-mr","--sort-rules"], arguments = [],
      description = "toggle optimizing the order of rules",
      processor =
        toggle_proc
          (fn p =>
           change
           o update_meson p
           o Meson.update_sort_rules)},
     {switches = ["-s","--sos"], arguments = ["?{P,N,-,p,n,1}"],
      description = "specify the set of support",
      processor =
        begin_proc (string_proc end_proc)
          (fn _ => fn x => change (update_sos x))},
     {switches = ["-c","--cost-fn"], arguments = ["{time,infs}","N"],
      description = "specify cost function",
      processor =
        begin_proc
          (enum_proc ["time","infs"] (real_proc (SOME 0.0, NONE) end_proc))
          (fn _ => fn n => fn x => change (update_cost n x))}];
end;

val display_header = ref true;
val display_footer = ref true;

val () = showings :=
  !showings @ [("header", display_header), ("footer", display_footer)];

local
  open Useful Options;
in
  val display_options =
    [{switches = ["--test-mode"], arguments = ["{-,read,skip}"],
      description = "just read each problem, or skip them all",
      processor =
        begin_proc
          (option_proc ("-", enum_proc ["read","skip"]) end_proc)
        (fn _ => fn x => test_mode := x)},
     {switches = ["--show"], arguments = ["ITEM"],
      description = "toggle showing ITEM (see below for list)",
      processor =
        begin_proc (string_proc end_proc)
        (fn _ => fn x =>
         if flip_showing x then () else
           raise Optionexit
             {success = false, usage = false,
              message = SOME ("unknown ITEM argument to --show: " ^ x)})}];
end;

val version_string = "Metis 1.5 (release 20051026)\n";

local
  val sets =
    let
      fun f (x,d) = ["  " ^ x ^ " ...", " " ^ d]
      val p = map f known_sets_info
      val l = Useful.align_table {left = true, pad = #"."} p
    in
      Useful.join "\n" l ^ "\n"
    end;
in
  val metis_options =
    {name    = "metis",
     version = version_string,
     header  = "usage: metis [option ...] [problem ...]\n",
     footer  = "ITEMs: " ^ all_showings () ^ "\n"
               ^ "Specifying no prover options results in a reasonably"
               ^ " good default prover.\n"
               ^ "A problem can either be a .tptp file or"
               ^ " one of the following problem sets:\n" ^ sets
               ^ "Problems can be read from standard input using the special -"
               ^ " filename.\n",
     options = prover_options @ display_options @ Options.basic_options};
end;

val (opts,work) =
    case CommandLine.arguments () of
      [] => (Options.version metis_options; raise Fail "")
    | args => Options.process_options metis_options args;

(* Naming the input problems *)

local
  open Useful;
  fun chop_suffix x s =
    let
      fun ext a b = String.extract (s,a,b)
      val n = size s - size x
    in
      if 0 <= n andalso ext n NONE = x then ext 0 (SOME n) else s
    end
  fun set_name s = "\"" ^ s ^ "\"";
  fun file_name "-" = "standard input"
    | file_name s =
      (chop_suffix ".tptp" o List.last o String.fields (equal #"/")) s;
in
  fun name s = if is_known_set s then set_name s else file_name s;
  fun named l = map (fn x => (name x, x)) l;
end;

(* Printing headers and footers *)

fun brief s [] = "none" ^ s | brief _ l = cutoff (80 - size "Problems: ") l;

fun print_header () =
  let
    val () = advertize "metis==entering"
    val () = print ("Host:     " ^ Useful.host ^ "\n")
    val () = print ("Compiler: " ^ Portable.ml ^ "\n")
    val () = print ("Program:  " ^ CommandLine.name () ^ "\n")
    val () = print ("Options:  " ^ brief " (using defaults)" opts ^ "\n")
    val () = print ("Problems: " ^ brief "" (map name work) ^ "\n")
    val () = print ("Time:     " ^ Useful.date () ^ "\n")
    val () = print "\n"
    val () = advertize "settings"
    val () = print_settings ()
  in
    ()
  end;
  
fun print_footer () =
  let
    val () = advertize ""
    val () = print ("Time: " ^ Useful.date () ^ "\n\n")
    val () = advertize "metis==exiting"
  in
    ()
  end;

(* Solving problems *)

local
  fun read_file p =
    let
      val fm = Tptp.read {filename = p}
      val fm = if !show_goal then Tptp.prettify fm else fm
      val c = if p = "-" then "TPTP from standard input" else "TPTP file " ^ p
    in
      (c,fm)
    end
    handle Parser.Noparse => raise METIS_ERR ("couldn't parse file \""^p^"\"")
         | e as Io _ =>
           raise METIS_ERR
             ("couldn't read file \"" ^ p ^ "\":\n  " ^ General.exnMessage e);
in
  fun attack (n,p) =
    let
      val () = advertize n
    in
      if is_known_set p then process_set p
      else let val (c,fm) = read_file p in process n c fm end
    end
    handle METIS_ERR s => error s;
end;

(* Top level *)

val () = if !display_header then print_header () else ();
val () = if !test_mode = SOME "skip" then () else app attack (named work);
val () = if !display_footer then print_footer () else ();
