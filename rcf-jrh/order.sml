(* ========================================================================= *)
(* Term orderings.                                                           *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

local open Fol 
in

fun termsize tm =
  case tm of
    Var x => 1
  | Rat x => 1
  | Fn(f,args) => Lib.itlist (fn t => fn n => termsize t + n) args 1;

(* ------------------------------------------------------------------------- *)
(* This fails the rewrite properties.                                        *)
(* ------------------------------------------------------------------------- *)


(* ------------------------------------------------------------------------- *)
(* However we can do better with the following.                              *)
(* ------------------------------------------------------------------------- *)

fun occurrences x tm =
  case tm of
    Var y => if x = y then 1 else 0
  | Fn(f,args) => Lib.itlist (fn t => fn n => occurrences x t + n) args 0
  | Rat x => 0;

(* ------------------------------------------------------------------------- *)
(* Lexicographic path order.                                                 *)
(* ------------------------------------------------------------------------- *)

fun lexord ord l1 l2 =
  case (l1,l2) of
    (h1::t1,h2::t2) => if ord h1 h2 then length t1 = length t2
                       else h1 = h2 andalso lexord ord t1 t2
  | _ => false;

fun lpo_gt w s t =
  case (s,t) of
    (_,Var x) => s <> t andalso Lib.mem x (fvt s)
  | (Fn(f,fargs),Fn(g,gargs)) =>
        Lib.exists (fn si => lpo_ge w si t) fargs orelse
        Lib.forall (lpo_gt w s) gargs andalso
        (f = g andalso lexord (lpo_gt w) fargs gargs orelse
         w (f,length fargs) (g,length gargs))
  | _ => false

and lpo_ge w s t = (s = t) orelse lpo_gt w s t;

(* ------------------------------------------------------------------------- *)
(* More convenient way of specifying weightings.                             *)
(* ------------------------------------------------------------------------- *)

fun weight lis (f,n) (g,m) =
  let val i = Lib.index f lis 
      val j = Lib.index g lis in
      i > j orelse i = j andalso n > m end;

end;
