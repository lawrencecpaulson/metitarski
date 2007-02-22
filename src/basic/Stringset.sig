(* ========================================================================= *)
(* SETS OF STRINGS                                                           *)
(* Copyright (c) 2002-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

signature Stringset =
sig

type 'a pp = 'a Useful.pp
type 'a stream = 'a Stream.stream

(* ------------------------------------------------------------------------- *)
(* The stringset type                                                        *)
(* ------------------------------------------------------------------------- *)

type stringset

(* ------------------------------------------------------------------------- *)
(* Basic operations                                                          *)
(* ------------------------------------------------------------------------- *)

val empty : stringset

val size : stringset -> int

val add : string -> stringset -> stringset

val member : string -> stringset -> bool

val union : stringset -> stringset -> stringset

val intersect : stringset -> stringset -> stringset

val filter : (string -> bool) -> stringset -> stringset

val foldl : (string * 'a -> 'a) -> 'a -> stringset -> 'a

val foldr : (string * 'a -> 'a) -> 'a -> stringset -> 'a

val to_stream : stringset -> string stream

val from_stream : string stream -> stringset

val pp : {max : int option} -> stringset pp

(* ------------------------------------------------------------------------- *)
(* Transducing from one set to another                                       *)
(* ------------------------------------------------------------------------- *)

val transduce :
    {initial : 's,
     transition : char * 's -> (char list * 's) list,
     accept : 's -> char list list} -> stringset -> stringset

(* ------------------------------------------------------------------------- *)
(* Finding strings within a certain Hamming distance of each other           *)
(* ------------------------------------------------------------------------- *)

val within :
    {target : string, distance : int option}
    -> (int * string * 's -> 's) -> 's -> stringset -> 's

end
