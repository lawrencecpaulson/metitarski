(* ========================================================================= *)
(* HASH CONSING TO INCREASE SHARING                                          *)
(* Copyright (c) 2005 Joe Hurd, distributed under the GNU GPL version 2      *)
(* ========================================================================= *)

structure Hashcons :> Hashcons =
struct

structure M = Binarymap;

(* ------------------------------------------------------------------------- *)
(* Basic operations                                                          *)
(* ------------------------------------------------------------------------- *)

datatype mode = Read_only | Read_write;

datatype 'a hash_cons =
  HASH of {cmp : 'a * 'a -> order, mode : mode, dict : ('a, 'a * int) M.dict};

fun new cmp = HASH {cmp = cmp, mode = Read_write, dict = M.mkDict cmp};

fun hash_cons x (h as HASH {cmp,mode,dict}) =
    case M.peek (dict,x) of
      NONE =>
      let
        val dict =
            case mode of
              Read_only => dict
            | Read_write => M.insert (dict,x,(x,1))
      in
        (x, HASH {cmp = cmp, mode = mode, dict = dict})
      end
    | SOME (x,n) =>
      let
        val dict = M.insert (dict, x, (x, n + 1))
      in
        (x, HASH {cmp = cmp, mode = mode, dict = dict})
      end;

(* ------------------------------------------------------------------------- *)
(* Changing the operating parameters                                         *)
(* ------------------------------------------------------------------------- *)

fun get_mode (HASH {mode,...}) = mode;

fun set_mode mode (HASH {cmp, dict, mode = _}) =
    HASH {cmp = cmp, mode = mode, dict = dict};

fun filter pred =
    let
      fun f (k,x,z) = if pred x then M.insert (z,k,x) else z
    in
      fn HASH {cmp,mode,dict} =>
      HASH {cmp = cmp, mode = mode, dict = M.foldl f (M.mkDict cmp) dict}
    end;

(* ------------------------------------------------------------------------- *)
(* An impure version for quick and dirty tasks                               *)
(* ------------------------------------------------------------------------- *)

fun mk_hash_cons cmp =
    let
      val hr = ref (new cmp)

      fun f x =
          let
            val (x,h) = hash_cons x (!hr)
            val () = hr := h
          in
            x
          end
    in
      f
    end;

end
