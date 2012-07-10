(* ======================================================================== *)
(* EADM initialisation time calibration for machine learning experiments.   *)
(*                                                                          *)
(* by G.O.Passmore, Cambridge Computer Laboratory and LFCS, Edinburgh, 2012 *)
(* Contact: (e) grant.passmore@cl.cam.ac.uk   (w) www.cl.cam.ac.uk/~gp351/. *)
(* ======================================================================== *)

signature Calibrate = sig
 
val calibrate_eadms : int -> unit;

end;
