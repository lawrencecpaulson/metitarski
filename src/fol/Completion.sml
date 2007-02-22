(* ========================================================================= *)
(* KNUTH-BENDIX COMPLETION                                                   *)
(* Copyright (c) 2002-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

(*
app load ["Heap", "Term", "Subst", "Match", "Thm", "Termorder"];
*)

(*
*)
structure Completion :> Completion =
struct

infix ## |-> ::>;

open Useful Term Match Thm Rewrite;

structure O = Option;
structure H = Heap;
structure T = Termorder;

type 'a heap   = 'a H.heap;
type subst     = Subst.subst;
type termorder = T.termorder;

val |<>|          = Subst.|<>|;
val op::>         = Subst.::>;
val term_subst    = Subst.term_subst;
val formula_subst = Subst.formula_subst;

(* ------------------------------------------------------------------------- *)
(* Chatting.                                                                 *)
(* ------------------------------------------------------------------------- *)

val module = "Completion";
fun chatting l = tracing {module = module, level = l};
fun chat s = (trace s; true)

(* ------------------------------------------------------------------------- *)
(* Helper functions.                                                         *)
(* ------------------------------------------------------------------------- *)

fun SUBST (rw,lr,r) (th,lit,p) =
  RESOLVE (dest_unit rw) rw (EQUALITY lit p r lr th);

fun simplify thcs (th,c) =
  let
    val th = ORD_REWRITE (T.compare c) (map fst thcs) th
    val () = assert (op<> (dest_unit_eq th)) (Error "simplify: refl")
  in
    (th,c)
  end;

fun fresh_vars (th,c) =
  let
    val fvs = FVL (T.vars c) [dest_unit th]
    val gvs = new_vars (length fvs)
    val sub = Subst.from_maplets (zipwith (curry op|->) fvs gvs)
  in
    (INST sub th, T.subst sub c)
  end;

fun subsumes' (x1,c1) (x2,c2) =
  case total (match_literals x1) x2 of NONE => false
  | SOME s => T.subsumes (T.subst s c1) c2;

fun subsumes (th1,c1) (th2,c2) =
  let
    val x1 = dest_unit th1
    val x2 = dest_unit th2
  in
    subsumes' (x1,c1) (x2,c2) orelse subsumes' (sym x1,c1) (x2,c2)
  end;

(* ------------------------------------------------------------------------- *)
(* The completion type.                                                      *)
(*                                                                           *)
(* Invariant: all the rewrites are normalized with respect to each other     *)
(* ------------------------------------------------------------------------- *)

type thmc = thm * termorder;

datatype completion = COM of
  {init    : termorder,
   used    : thmc list,
   waiting : (int * thmc) heap};

(* ------------------------------------------------------------------------- *)
(* Pretty-printing.                                                          *)
(* ------------------------------------------------------------------------- *)

local
  val pp_thmc = pp_map fst pp_thm;
  val pp_used = pp_list pp_thmc;
  val used_size = int_to_string o length;
  val waiting_size = int_to_string o H.size;
  fun status u w = used_size u ^ " used, " ^ waiting_size w ^ " waiting";
in
  fun pp_completion pp (com as COM {used = u, waiting = w, ...}) =
    pp_pair pp_string pp_used pp (status u w, u)
end;

val completion_to_string = PP.pp_to_string (!LINE_LENGTH) pp_completion;

fun chatcom n s com =
  if not (chatting n) then ()
  else (chat (s ^ ":\n" ^ completion_to_string com ^ "\n"); ())

(* ------------------------------------------------------------------------- *)
(* Basic operations                                                          *)
(* ------------------------------------------------------------------------- *)

local fun ord ((m,_:thmc),(n,_:thmc)) = Int.compare (m,n);
in fun empty to = COM {init = to, used = [], waiting = H.empty ord};
end;

fun canonical (COM {waiting = w, ...}) = H.is_empty w;

fun rewrites (COM {used, ...}) = map fst used;

(* ------------------------------------------------------------------------- *)
(* Compute critical pairs                                                    *)
(* ------------------------------------------------------------------------- *)

local
  fun crit1 l r lr (th1,c1) (th2,c2) =
    let
      fun h t p =
        let
          val s = unify |<>| l t
          val (l,r) = Df (term_subst s) (l,r)
          val () = assert (l <> r) (Error "crit: refl")
          val c1 = T.add_leqs [(r,l)] (T.subst s c1)
          val () = assert (O.isSome (T.consistent c1)) (Error "crit: ordering1")
          val c = T.add_leqs [(r,l)] (T.subst s c2)
          val c = case T.consistent c of SOME c => c
                  | NONE => raise Error "crit: ordering2"
          val (th1,th2) = Df (INST s) (th1,th2)
          val lit = dest_unit th2
          val _ =
            chatting 1 andalso
            chat
            ("crit1 (rule): (th1,lr,r) =\n" ^ PP.pp_to_string (!LINE_LENGTH)
             (pp_triple pp_thm pp_bool pp_term) (th1,lr,r) ^ "\n" ^
             "crit1 (rule): (th2,lit,p) =\n" ^ PP.pp_to_string (!LINE_LENGTH)
             (pp_triple pp_thm pp_formula (pp_list pp_int)) (th2,lit,p) ^ "\n")
          val th =
            SUBST (th1,lr,r) (th2,lit,p)
            handle Error _ => raise Bug "crit1 (rule): shouldn't fail"
        in
          (th,c)
        end

      fun g tm p acc = case total (h tm) p of NONE => acc | SOME x => x :: acc

      fun f [] acc = acc
        | f ((Var _, _) :: rest) acc = f rest acc
        | f ((tm as Fn (_,a), p) :: rest) acc =
        f (map (fn (n,t) => (t, n :: p)) (enumerate 0 a) @ rest)
        (g tm (rev p) acc)

      val (x,y) = dest_unit_eq th2
    in
      f [(x,[0]), (y,[1])]
    end;

  fun crit0 (thc1 as (th1,c1)) thc2 =
    let
      val l_r as (l,r) = dest_unit_eq th1
    in
      case T.compare c1 l_r of SOME GREATER => crit1 l r true thc1 thc2
      | SOME LESS => crit1 r l false thc1 thc2
      | _ => crit1 l r true thc1 thc2 o crit1 r l false thc1 thc2
    end;
in
  fun critical_pairs thc1 thc2 = crit0 thc1 thc2 (crit0 thc2 thc1 []);
end;

(* ------------------------------------------------------------------------- *)
(* Add an equation into the system                                           *)
(* ------------------------------------------------------------------------- *)

fun prepare (com as COM {used,...}) (thc as (th,_)) =
  let
    val () = assert (is_unit_eq th) (Bug "Completion.add: not a unit eq")
    val thc = simplify used thc
    val () = assert (not (List.exists (C subsumes thc) used)) (Error "prepare")
  in
    thc
  end;

local
  fun quality (th,_) = formula_size (dest_unit th);

  fun inc acc [] = acc
    | inc acc (thc :: thcs) =
    (case total (simplify (acc @ thcs)) thc of NONE => inc acc thcs
     | SOME thc => inc (thc :: acc) thcs);

  fun crits rw thc1 (thc2,acc) =
    let
      val thcs = critical_pairs thc1 thc2
      val thcs = List.mapPartial (total rw) thcs
    in
      foldl (fn (t,x) => H.add (quality t, t) x) acc thcs
    end;
in
  fun addc (thc as (th,c)) (COM {init,used,waiting}) =
    let
      val used = inc [thc] used
      val thc = fresh_vars thc
      val waiting = foldl (crits (simplify used) thc) waiting used
    in
      COM {init = init, used = used, waiting = waiting}
    end
    handle Error _ => raise Bug "addc: shouldn't fail";
end;

fun add th (com as COM {init, ...}) =
  case total (prepare com) (th,init) of NONE => com
  | SOME thc => addc thc com;

fun addl ths com = foldl (uncurry add) com ths;

(* ------------------------------------------------------------------------- *)
(* Derive some more equations                                                *)
(* ------------------------------------------------------------------------- *)

fun deduce (com as COM {init = i, used = u, waiting = w}) =
  let
    val ((_,thc),w) = H.remove w
    val com = COM {init = i, used = u, waiting = w}
  in
    case total (prepare com) thc of NONE => com
    | SOME (thc as (th,_)) => addc thc com
  end;

(* Quick testing
val () = quotation := true;
val () = installPP pp_thm;
val () = installPP T.pp_termorder;
val () = installPP pp_completion;
fun TH q = AXIOM [parse_formula q];
val THL = map TH;

critical_pairs defaults
(TH `f (f x) = g x`, T.empty) (TH `f (f y) = g y`, T.empty);

val c = empty defaults;
val c = add (TH `f (f x) = g x`) c;
val c = try (deduce 1000) c;

val c = empty defaults;
val c = (addl o THL) [`x * y * z = x * (y * z)`, `1 * x = x`, `i x * x = 1`] c;
val c = deduce 5 c;

val c = empty defaults;
val c = (addl o THL)
  [`x * y * z = x * (y * z)`, `1 * x = x`, `i x * x = 1`, `x * x = 1`] c;
val c = deduce 10 c;

val c = empty defaults;
val c = (addl o THL) [`x * y * z = x * (y * z)`, `x * y = y * x`] c;
val c = deduce 2 c;
val c = deduce 1 c;

*)

end
