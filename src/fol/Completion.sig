(* ========================================================================= *)
(* KNUTH-BENDIX COMPLETION                                                   *)
(* Copyright (c) 2002-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

signature Completion =
sig

type 'a pp = 'a Useful.pp
type thm   = Thm.thm

type completion

(*  Basic operations *)
val empty     : Termorder.termorder -> completion
val canonical : completion -> bool
val rewrites  : completion -> thm list

(* Add an equation into the system *)
val add : thm -> completion -> completion

(* Derive some more equations *)
val deduce : completion -> completion

(* Pretty-printing *)
val pp_completion        : completion pp
val completion_to_string : completion -> string

end
