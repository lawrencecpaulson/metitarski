(* ========================================================================= *)
(* MAPS WITH STRINGS AS KEYS                                                 *)
(* Copyright (c) 2002-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

signature Stringmap =
sig

type 'a pp = 'a Useful.pp
type 'a stream = 'a Stream.stream

(* ------------------------------------------------------------------------- *)
(* The stringmap type                                                        *)
(* ------------------------------------------------------------------------- *)

type 'a stringmap

(* ------------------------------------------------------------------------- *)
(* Basic operations                                                          *)
(* ------------------------------------------------------------------------- *)

val empty : unit -> 'a stringmap

val size : 'a stringmap -> int

val insert : string * 'a -> 'a stringmap -> 'a stringmap

val peek : 'a stringmap -> string -> 'a option

val map : (string * 'a -> 'b) -> 'a stringmap -> 'b stringmap

val partial_map : (string * 'a -> 'b option) -> 'a stringmap -> 'b stringmap

val transform : ('a -> 'b) -> 'a stringmap -> 'b stringmap

val filter : (string * 'a -> bool) -> 'a stringmap -> 'a stringmap

val foldl : (string * 'a * 's -> 's) -> 's -> 'a stringmap -> 's

val foldr : (string * 'a * 's -> 's) -> 's -> 'a stringmap -> 's

val to_stream : 'a stringmap -> (string * 'a) stream

val from_stream : (string * 'a) stream -> 'a stringmap

val pp : {max : int option} -> (string * 'a) pp -> 'a stringmap pp

(* ------------------------------------------------------------------------- *)
(* Set operations                                                            *)
(* ------------------------------------------------------------------------- *)

val union : (string*'a*'a->'a) -> 'a stringmap -> 'a stringmap -> 'a stringmap

val inter : (string*'a*'b->'c) -> 'a stringmap -> 'b stringmap -> 'c stringmap

(* ------------------------------------------------------------------------- *)
(* Transducing from one map to another                                       *)
(* ------------------------------------------------------------------------- *)

val transduce :
    {initial : 's,
     transition : char * 's -> (char list * 's) list,
     accept : 'a * 's -> (char list * 'b) list}
    -> 'a stringmap -> 'b list stringmap

(* ------------------------------------------------------------------------- *)
(* Finding string keys within a certain Hamming distance of each other       *)
(* ------------------------------------------------------------------------- *)

val within :
    {target : string, distance : int option}
    -> (int * string * 'a * 's -> 's) -> 's -> 'a stringmap -> 's

end
