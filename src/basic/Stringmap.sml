(* ========================================================================= *)
(* MAPS WITH STRINGS AS KEYS                                                 *)
(* Copyright (c) 2002-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

(*
app load ["Binarymap","Useful","Stream"];
*)

(*
*)
structure Stringmap :> Stringmap =
struct

structure V = Vector;
structure M = Binarymap;

open Useful;

infix |-> ##;

type 'a stream = 'a Stream.stream;

(* ------------------------------------------------------------------------- *)
(* Helper functions.                                                         *)
(* ------------------------------------------------------------------------- *)

(* ------------------------------------------------------------------------- *)
(* Functions on raw smaps.                                                   *)
(* ------------------------------------------------------------------------- *)

datatype 'a smap = SMAP of 'a option * (char, 'a smap) M.dict;

fun new () = SMAP (NONE, M.mkDict Char.compare);

local
  fun sz (SMAP (a,m)) =
      let
        val n = if Option.isSome a then 1 else 0
        val (n,m,b) = M.foldl szl (n,m,false) m
      in
        (n, if b then SOME (SMAP (a,m)) else NONE)
      end
  and szl (c,s,(n,m,b)) =
      case sz s of
        (0,_) => (n, fst (M.remove (m,c)), true)
      | (k,NONE) => (n + k, m, b)
      | (k, SOME s) => (n + k, M.insert (m,c,s), b);
in
  fun norm s = let val (n,s') = sz s in (n, Option.getOpt (s',s)) end;
end;

local fun ins (c,s) = SMAP (NONE, M.insert (M.mkDict Char.compare, c, s));
in fun sing cl a = List.foldr ins (SMAP (SOME a, M.mkDict Char.compare)) cl;
end;

fun single (m as (s,_)) = sing (explode s) m;

fun merge f =
    let
      fun combine NONE a2 k = (a2,k)
        | combine a1 NONE k = (a1,k)
        | combine (SOME a1) (SOME a2) k = (SOME (f (a1,a2)), k + 1)
                                                  
      fun merge_o NONE s k = (s,k)
        | merge_o (SOME (SMAP (a1,m1))) (SMAP (a2,m2)) k =
          let
            val (a,k) = combine a1 a2 k
            val (m,k) = M.foldl merge_m (m1,k) m2
          in
            (SMAP (a,m), k)
          end
      and merge_m (c2,s2,(m1,k)) =
          let
            val (s,k) = merge_o (M.peek (m1,c2)) s2 k
          in
            (M.insert (m1,c2,s),k)
          end
    in
      fn s1 => fn s2 => merge_o (SOME s1) s2 0
    end;
    
fun isect f =
    let
      fun combine NONE _ = NONE
        | combine _ NONE = NONE
        | combine (SOME a) (SOME b) = SOME (f (a,b))
                                              
      fun isect_o NONE _ = new ()
        | isect_o (SOME (SMAP (a1,m1))) (SMAP (a2,m2)) =
          let
            val a = combine a1 a2
            val m = M.foldl (isect_m m1) (M.mkDict Char.compare) m2
          in
            SMAP (a,m)
          end
      and isect_m m1 (c2,s2,m) = M.insert (m, c2, isect_o (M.peek (m1,c2)) s2)
    in
      fn s1 => fn s2 => isect_o (SOME s1) s2
    end;

(* ------------------------------------------------------------------------- *)
(* The type of stringmaps.                                                   *)
(* ------------------------------------------------------------------------- *)

datatype 'a stringmap = STRINGMAP of int * (string * 'a) smap;

fun mk_stringmap smap = STRINGMAP (norm smap);

fun empty () = STRINGMAP (0, new ());

fun size (STRINGMAP (n,_)) = n;

fun insert m (STRINGMAP (n,s)) =
  let val (s,k) = merge snd s (single m) in STRINGMAP (n + 1 - k, s) end;

local
  fun f [] (SMAP (a,_)) = Option.map snd a
    | f (c :: cs) (SMAP (_,m)) =
      case M.peek (m,c) of NONE => NONE | SOME s => f cs s;
in
  fun peek (STRINGMAP (_,s)) q = f (explode q) s;
end;

fun map f =
  let
    fun h NONE = NONE | h (SOME (s,a)) = SOME (s, f (s,a))
    fun g (SMAP (a,m)) = SMAP (h a, M.transform g m)
  in
    fn STRINGMAP (n,s) => STRINGMAP (n, g s)
  end;

fun transform f = map (fn (_,a) => f a);

fun partial_map f =
  let
    fun h NONE = NONE
      | h (SOME (s,a)) = case f (s,a) of SOME a => SOME (s,a) | NONE => NONE
    fun g (SMAP (a,m)) = SMAP (h a, M.transform g m)
  in
    fn STRINGMAP (_,s) => mk_stringmap (g s)
  end;

fun filter p = partial_map (fn (s,a) => if p (s,a) then SOME a else NONE);

fun foldl f =
  let
    fun h (SOME (s,a)) b = f (s,a,b) | h NONE b = b
    fun g (SMAP (a,m)) b = M.foldl (fn (c,s,b) => g s b) (h a b) m
  in
    fn b => fn STRINGMAP (_,s) => g s b
  end;

fun foldr f =
  let
    fun h (SOME (s,a)) b = f (s,a,b) | h NONE b = b
    fun g (SMAP (a,m)) b = h a (M.foldr (fn (c,s,b) => g s b) b m)
  in
    fn b => fn STRINGMAP (_,s) => g s b
  end;

fun from_stream s = Stream.foldl (uncurry insert) (empty ()) s;

local
  fun f stack (SMAP (a,m)) =
      let
        val chars = M.foldr (fn (c,_,l) => c :: l) [] m
        val stack = (m,chars) :: stack
      in
        case a of
          SOME s_a => Stream.CONS (s_a, fn () => g stack)
        | NONE => g stack
      end
  and g [] = Stream.NIL
    | g ((_,[]) :: rest) = g rest
    | g ((m, c :: cs) :: rest) = f ((m,cs) :: rest) (M.find (m,c));
in
  fun to_stream (STRINGMAP (_,s)) = f [] s
end;

local
  fun more x = "... " ^ int_to_string x ^ " more";
  fun pp_thk p pp_f = pp_f p;
in
  fun pp {max} pp_a pp_str s =
    let
      val n = size s
      val m = case max of NONE => n | SOME k => Int.min (k,n)
      val l = Stream.to_list (Stream.take m (to_stream s))
      val l = List.map (fn a => fn p => pp_a p a) l
      val l = if m = n then l else l @ [fn p => pp_string p (more (n - m))]
    in
      pp_bracket "S[" "]" (pp_sequence "," pp_thk) pp_str l
    end;
end;

fun union f (STRINGMAP (n1,s1)) (STRINGMAP (n2,s2)) =
    let
      fun f' ((s,a1),(_,a2)) = (s, f (s,a1,a2))
      val (s,k) = merge f' s1 s2
    in
      STRINGMAP (n1 + n2 - k, s)
    end;

fun inter f (STRINGMAP (_,s1)) (STRINGMAP (_,s2)) =
    let
      fun f' ((s,a),(_,b)) = (s, f (s,a,b))
    in
      mk_stringmap (isect f' s1 s2)
    end;

fun transduce {initial,transition,accept} =
  let
    fun mrg ((s,l1),(_,l2)) = (s,l1 @ l2)

    fun inc1 cl1 ((cl2,b),acc) =
        let val cl = cl1 @ cl2
        in fst (merge mrg acc (sing cl (implode cl, [b])))
        end

    fun inc a ((cl,s),acc) = List.foldl (inc1 cl) acc (accept (a,s))

    fun trans _ [] acc = acc
      | trans (SMAP (a,m)) sl acc =
        let
          val acc =
              case a of NONE => acc | SOME (_,a) => List.foldl (inc a) acc sl
        in
          M.foldl (transl sl) acc m
        end
    and transl sl (c,sm,acc) =
        let
          fun f (cl,s) =
              List.map (fn (cl',s) => (cl @ cl', s)) (transition (c,s))
          val sl = List.concat (List.map f sl)
        in
          trans sm sl acc
        end
  in
    fn STRINGMAP (_,s) => mk_stringmap (trans s [([],initial)] (new ()))
  end;

fun within {target = t, distance = k} f =
    let
      val n = String.size t
      val r = List.tabulate (n+1,I)
      val inside = case k of NONE => K true | SOME m => fn i => i <= m
      fun near d (SMAP (NONE,m)) z = M.foldl (nearl d) z m
        | near d (SMAP (SOME (s,a),m)) z =
          let
            val i = V.sub (d,n)
            val z = if inside i then f (i,s,a,z) else z
          in
            M.foldl (nearl d) z m
          end
      and nearl d (c,s,z) =
          let
            fun f (_,[]) = [V.sub (d,0) + 1]
              | f (i, l as h :: _) =
                if String.sub (t,i-1) = c then V.sub (d,i-1) :: l
                else 1 + Int.min (h, V.sub (d,i)) :: l
            val l = List.foldl f [] r
          in
            if List.exists inside l then near (V.fromList (rev l)) s z else z
          end
    in
      fn b => fn STRINGMAP (_,s) => near (V.fromList r) s b
    end;

end
