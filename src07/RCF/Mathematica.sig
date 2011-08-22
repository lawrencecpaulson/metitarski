(* ======================================================================== *)
(*       Interface between MetiTarski and Mathematica's MathKernel          *)
(*                version 0.0a, last updated 17-August-2011                 *)
(*                                                                          *)
(* by G.O.Passmore, Cambridge Computer Laboratory and LFCS, Edinburgh, 2011 *)
(* Contact: (e) grant.passmore@cl.cam.ac.uk   (w) www.cl.cam.ac.uk/~gp351/. *)
(* ======================================================================== *)

signature Mathematica =
sig

val mk_s_cad : string list -> 'a list -> Formula.formula -> bool;
val mk_s_resolve : string list -> 'a list -> Formula.formula -> bool;
val mk_close : bool -> unit;
val mk_cpu_time : unit -> Time.time;

end;
