(* ========================================================================= *)
(* HASH CONSING TO INCREASE SHARING                                          *)
(* Copyright (c) 2005 Joe Hurd, distributed under the GNU GPL version 2      *)
(* ========================================================================= *)

signature Hashcons =
sig

(* ------------------------------------------------------------------------- *)
(* Basic operations                                                          *)
(* ------------------------------------------------------------------------- *)

type 'a hash_cons

val new : ('a * 'a -> order) -> 'a hash_cons

val hash_cons : 'a -> 'a hash_cons -> 'a * 'a hash_cons

(* ------------------------------------------------------------------------- *)
(* Changing the operating parameters                                         *)
(* ------------------------------------------------------------------------- *)

datatype mode = Read_only | Read_write

val get_mode : 'a hash_cons -> mode
val set_mode : mode -> 'a hash_cons -> 'a hash_cons

val filter : ('a * int -> bool) -> 'a hash_cons -> 'a hash_cons

(* ------------------------------------------------------------------------- *)
(* An impure version for quick and dirty tasks                               *)
(* ------------------------------------------------------------------------- *)

val mk_hash_cons : ('a * 'a -> order) -> 'a -> 'a

end
