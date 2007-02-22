(* ========================================================================= *)
(* MD5 replacement function for PolyML and SML/NJ                            *) 
(* Created by: Kong Woei Susanto                                             *)
(* Date: January 2006                                                        *)
(* Notes: Implementation of deterministic string hash function.              *)
(* ========================================================================= *)

signature md5sumExt = 
sig

  val md5sum : unit -> string;

end;

structure md5sumExt : md5sumExt =
struct

exception RANDOM;

fun rmod x y = x - y * Real.realFloor (x / y);

local
  val a = 16807.0;
  val m = 2147483647.0;
  val random_seed = ref 1.0;
in

  fun random () =
    let val r = rmod (a * !random_seed) m
    in (random_seed := r; r) end;
end;

fun random_range l h =
  if h < l orelse l < 0 then raise RANDOM
  else l + Real.floor (rmod (random ()) (real (h - l + 1)));

val b64 = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
fun b64i n = String.sub (b64, n);

fun genMD5 n =
  if n < 22 then
    b64i (random_range 0 63) :: genMD5 (n+1)
  else
    nil;

fun md5sum () =
  String.implode (genMD5 0);

end;



