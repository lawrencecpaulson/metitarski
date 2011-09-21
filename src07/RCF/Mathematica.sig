(* ======================================================================== *)
(*       Interface between MetiTarski and Mathematica's MathKernel          *)
(*                version 0.0a, last updated 17-August-2011                 *)
(*                                                                          *)
(* by G.O.Passmore, Cambridge Computer Laboratory and LFCS, Edinburgh, 2011 *)
(* Contact: (e) grant.passmore@cl.cam.ac.uk   (w) www.cl.cam.ac.uk/~gp351/. *)
(* ======================================================================== *)

signature Mathematica =
sig

(* Final bool argument for mk_s_cad and mk_s_resolve signifies whether or
   not "pi" should be treated as the exact mathematical pi in Mathematica. *)

val mk_s_cad : string list -> 'a list -> Formula.formula -> bool -> bool;
val mk_s_resolve : string list -> 'a list -> Formula.formula -> bool -> bool;
val mk_close : bool -> unit;
val mk_cpu_time : unit -> Time.time;
val conj_to_m_reduce : LiteralSet.set list -> string;

end;
