(* ========================================================================= *)
(* A QUEUE DATATYPE FOR ML                                                   *)
(* Copyright (c) 2001-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

signature Queue =
sig

type 'a queue

val empty : 'a queue

val add : 'a -> 'a queue -> 'a queue

val is_empty : 'a queue -> bool

val hd : 'a queue -> 'a  (* raises Empty *)

val tl : 'a queue -> 'a queue  (* raises Empty *)

val length : 'a queue -> int

val from_list : 'a list -> 'a queue

val to_list : 'a queue -> 'a list

val pp_queue : 'a Useful.pp -> 'a queue Useful.pp

end
