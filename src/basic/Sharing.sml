(* ========================================================================= *)
(* PRESERVING SHARING OF ML VALUES                                           *)
(* Copyright (c) 2005 Joe Hurd, distributed under the GNU GPL version 2      *)
(* ========================================================================= *)

structure Sharing :> Sharing =
struct

infixr ==

(* ------------------------------------------------------------------------- *)
(* Pointer equality                                                          *)
(* ------------------------------------------------------------------------- *)

fun op== (x,y) = Portable.pointer_eq x y;

(* ------------------------------------------------------------------------- *)
(* List operations                                                           *)
(* ------------------------------------------------------------------------- *)

val map = fn f =>
    let
      fun map _ (a,b) [] = List.revAppend (a,b)
        | map c (a,b) (x :: xs) =
          let
            val y = f x
            val c = y :: c
          in
            map c (if Portable.pointer_eq x y then (a,b) else (c,xs)) xs
          end
    in
      fn l => map [] ([],l) l
    end;

end
