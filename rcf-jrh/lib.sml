(* ========================================================================= *)
(* Misc library functions to set up a nice environment.                      *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

structure Lib =
struct

exception Failure of string;

fun failwith s = raise Failure s;


fun identity x = x;

(* ------------------------------------------------------------------------- *)
(* Function composition.                                                     *)
(* ------------------------------------------------------------------------- *)

(*
let ( ** ) = fun f g x => f(g x);
*)

(* ------------------------------------------------------------------------- *)
(* A useful idiom for "non contradictory" etc.                               *)
(* ------------------------------------------------------------------------- *)

fun non p x = not(p x);

(* ------------------------------------------------------------------------- *)
(* Repetition of a function.                                                 *)
(* ------------------------------------------------------------------------- *)

fun funpow n f x =
  if n < 1 then x else funpow (n-1) f (f x);

(*FIXME: for Poly/ML, should catch exn Interrupt, but then SML/NJ rejects it.*)
fun try f x = SOME (f x)
  handle _ => NONE;

fun can f x = isSome (try f x);

(*
let can f x = try f x; true with Failure _ => false;
*)

(* ------------------------------------------------------------------------- *)
(* Handy list operations.                                                    *)
(* ------------------------------------------------------------------------- *)
(*
let rec (--) = fun m n => if m > n then [] else m::((m + 1) -- n);
*)

fun map2 f l1 l2 =
    case (l1,l2) of
	([],[]) => []
      | (h1::t1,h2::t2) => (f h1 h2)::(map2 f t1 t2)
      | _ => failwith "map2: length miscase";
(*
let rev =
  let rec rev_append acc l =
    case l of
      [] => acc
    | h::t => rev_append (h::acc) t in
  fun l => rev_append [] l;

let hd l =
  case l of
   h::t => h
  | _ => failwith "hd";

let tl l =
  case l of
   h::t => t
  | _ => failwith "tl";
*)

fun itlist f l b =
  case l of
    [] => b
  | (h::t) => f h (itlist f t b);

fun end_itlist f l =
  case l of
        []     => failwith "end_itlist"
      | [x]    => x
      | (h::t) => f h (end_itlist f t);

fun itlist2 f l1 l2 b =
  case (l1,l2) of
    ([],[]) => b
  | (h1::t1,h2::t2) => f h1 h2 (itlist2 f t1 t2 b)
  | _ => failwith "itlist2";

fun zip l1 l2 =
  case (l1,l2) of
        ([],[]) => []
      | (h1::t1,h2::t2) => (h1,h2)::(zip t1 t2)
      | _ => failwith "zip";

fun forall (pred: 'a -> bool) : 'a list -> bool =
  let fun boolf [] = true
        | boolf (x :: xs) = pred x andalso boolf xs
  in boolf end;

fun exists (pred: 'a -> bool) : 'a list -> bool =
  let fun boolf [] = false
        | boolf (x :: xs) = pred x orelse boolf xs
  in boolf end;

fun partition p l = 
    let 
	fun f a (yes,no) = if p a then (a::yes,no) else (yes,a::no)
    in itlist f l ([],[])
    end ;
    
fun fst(x,y) = x
and snd(x,y) = y;

fun filter p l = fst(partition p l);

(*
val length =
  let fun len k l =
    if l = [] then k else len (k + 1) (tl l) in
  fn l => len 0 l end;
*)

fun last l =
  case l of
    [x] => x
  | (h::t) => last t
  | [] => failwith "last";

fun butlast l =
  case l of
    [_] => []
  | (h::t) => h::(butlast t)
  | [] => failwith "butlast";

fun find p l =
  case l of
      [] => failwith "find"
    | (h::t) => if p(h) then h else find p t;


fun el n l =
  if n = 0 then hd l else el (n - 1) (tl l);

fun curry f x y = f (x, y);
fun uncurry f (x, y) = f x y;

fun allpairs f l1 l2 =
  itlist (fn x => (curry (op @)) (map (f x) l2)) l1 [];

fun distinctpairs ord l =
  filter (fn (a,b) => ord a b) (allpairs (fn a => fn b => (a,b)) l l);


fun chop_list n l =
  if n = 0 then ([],l) else
  ((let val (m,l') = chop_list (n-1) (tl l) in ((hd l)::m,l') end)
  handle Failure _ => failwith "chop_list");

infix 4 upto;
fun (from upto to) =
  if from > to then [] else from :: ((from + 1) upto to);

fun replicate n a = map (fn x => a) (1 upto n);


fun insertat i x l =
  if i = 0 then x::l else
  case l of
    [] => failwith "insertat: list too short for position to exist"
  | h::t => h::(insertat (i-1) x t);

fun forall2 p l1 l2 =
  case (l1,l2) of
    ([],[]) => true
  | (h1::t1,h2::t2) => p h1 h2 andalso forall2 p t1 t2
  | _ => false;

fun index x =
  let fun ind n l =
    case l of
      [] => failwith "index"
    | (h::t) => if x = h then n else ind (n + 1) t in
  ind 0
  end;

fun unzip l =
  case l of
    [] => ([],[])
  | (x,y)::t =>
      let val (xs,ys) = unzip t in (x::xs,y::ys)
      end;

(* ------------------------------------------------------------------------- *)
(* Whether the first of two items comes earlier in the list.                 *)
(* ------------------------------------------------------------------------- *)

fun earlier l x y =
  case l of
      (h::t) => if h = y then false
		else if h = x then true
		else earlier t x y
    | [] => false;

(* ------------------------------------------------------------------------- *)
(* Application of (presumably imperative) function over a list.              *)
(* ------------------------------------------------------------------------- *)

fun do_list f l =
  case l of
    [] => ()
  | h::t => (f(h); do_list f t);

(* ------------------------------------------------------------------------- *)
(* Association lists.                                                        *)
(* ------------------------------------------------------------------------- *)

fun assoc x l = snd(find (fn p => fst p = x) l);


val the = valOf;
fun rev_assoc x l = fst(find (fn p => snd p = x) l);

(* ------------------------------------------------------------------------- *)
(* Merging of sorted lists (maintaining repetitions).                        *)
(* ------------------------------------------------------------------------- *)

fun merge ord l1 l2 =
  case l1 of
    [] => l2
  | h1::t1 => case l2 of
                [] => l1
              | h2::t2 => if ord (h1,h2)=LESS then h1::(merge ord t1 l2)
                          else h2::(merge ord l1 t2);

(* ------------------------------------------------------------------------- *)
(* Bottom-up mergesort.                                                      *)
(* ------------------------------------------------------------------------- *)

fun sort ord l = 
    let 
	fun mergepairs l1 l2 =
	    case (l1,l2) of
		([s],[]) => s
	      | (l,[]) => mergepairs [] l
	      | (l,[s1]) => mergepairs (s1::l) []
	      | (l,(s1::s2::ss)) => mergepairs ((merge ord s1 s2)::l) ss 
    in
	if null l then [] 
	else mergepairs [] (map (fn x => [x]) l)
    end;
    
(* ------------------------------------------------------------------------- *)
(* Common measure predicates to use with "sort".                             *)
(* ------------------------------------------------------------------------- *)

fun increasing f x y = f x < f y;

fun decreasing f x y = f x > f y;

(* ------------------------------------------------------------------------- *)
(* Eliminate repetitions of adjacent elements, with and without counting.    *)
(* ------------------------------------------------------------------------- *)

fun uniq l =
    case l of
	(x::(ys as (y::_))) => if x = y then uniq ys else x::(uniq ys)
      | _ => l;

fun unique l = 
    case l of
	[] => true
      | x::xs => (forall (fn y => not (x = y)) xs) andalso unique xs;

fun repetitions zs=
  let fun repcount n l =
	  case l of
	      (x::(ys as (y::_))) => if y = x then repcount (n + 1) ys
				 else (x,n)::(repcount 1 ys)
	    |[x] => [(x,n)] 
  in
      if zs = [] then [] else repcount 1 zs
  end;

fun tryfind f l =
    case l of
	[] => failwith "tryfind"
      | (h::t) => ((f h) handle Failure _ => tryfind f t);
			       
fun mapfilter f l =
    case l of
	[] => [] 
      | (h::t) => let val rest = mapfilter f t in
		      (((f h)::rest) handle Failure _ => rest) end;

(* ------------------------------------------------------------------------- *)
(* Set operations on ordered lists.                                          *)
(* ------------------------------------------------------------------------- *)

fun setify rel l =
  let 
      fun canonical lis =
	  case lis of
	      x::(rest as (y::_)) => (rel (x ,y) = LESS) andalso (not (x = y)) 
				     andalso canonical rest
	    | _ => true 
  in
      if canonical l then l else uniq (sort rel l)
  end;

infix ins subset union inter;

(* ------------------------------------------------------------------------- *)
(* List membership. This does *not* assume the list is a set.                *)
(* ------------------------------------------------------------------------- *)

fun member eq list x =
  let
    fun memb [] = false
      | memb (y::ys) = eq (x,y) orelse memb ys;
  in memb list end;

fun mem x xs = member (op =) xs x;

fun insert eq x xs = if member eq xs x then xs else x :: xs;

fun x ins xs = insert (op =) x xs;

fun xs union [] = xs
  | [] union ys = ys
  | (x :: xs) union ys = xs union (x ins ys);

fun [] inter ys = []
  | (x :: xs) inter ys =
      if mem x ys then x :: (xs inter ys) else xs inter ys;

fun [] subset ys = true
  | (x :: xs) subset ys = mem x ys andalso xs subset ys;

(*removing an element x from a list ys, which must not contain duplicates*)
fun remove1 (x, y::ys) = if x = y then ys else y :: remove1(x,ys)
  | remove1 (x, []) = [];

infix \\;  (*set subtraction*)
fun ys \\ xs = List.foldl remove1 ys xs;

fun setify2 l = foldr (fn (x,xs) => [x] union xs) [] l;
fun distinctpairs2 l = setify2 (allpairs (fn a => fn b => (a,b)) l l);
(*
let union =
  fun union l1 l2 =
    case (l1,l2) of
        ([],l2) => l2
      | (l1,[]) => l1
      | ((h1::t1 as l1),(h2::t2 as l2)) =>
          if h1 = h2 then h1::(union t1 t2)
          else if h1 < h2 then h1::(union t1 l2)
          else h2::(union l1 t2) in
  fun s1 s2 => union (setify s1) (setify s2);

let intersect =
  fun intersect l1 l2 =
    case (l1,l2) of
        ([],l2) => []
      | (l1,[]) => []
      | ((h1::t1 as l1),(h2::t2 as l2)) =>
          if h1 = h2 then h1::(intersect t1 t2)
          else if h1 < h2 then intersect t1 l2
          else intersect l1 t2 in
  fun s1 s2 => intersect (setify s1) (setify s2);

let subtract =
  fun subtract l1 l2 =
    case (l1,l2) of
        ([],l2) => []
      | (l1,[]) => l1
      | ((h1::t1 as l1),(h2::t2 as l2)) =>
          if h1 = h2 then subtract t1 t2
          else if h1 < h2 then h1::(subtract t1 l2)
          else subtract l1 t2 in
  fun s1 s2 => subtract (setify s1) (setify s2);

let subset,psubset =
  fun subset l1 l2 =
    case (l1,l2) of
        ([],l2) => true
      | (l1,[]) => false
      | ((h1::t1 as l1),(h2::t2 as l2)) =>
          if h1 = h2 then subset t1 t2
          else if h1 < h2 then false
          else subset l1 t2
  and psubset l1 l2 =
    case (l1,l2) of
        (l1,[]) => false
      | ([],l2) => true
      | ((h1::t1 as l1),(h2::t2 as l2)) =>
          if h1 = h2 then psubset t1 t2
          else if h1 < h2 then false
          else subset l1 t2 in
  (fun s1 s2 => subset (setify s1) (setify s2)),
  (fun s1 s2 => psubset (setify s1) (setify s2));

fun set_eq s1 s2 = (setify s1 = setify s2);

let insert x s = union [x] s;
*)

fun psubset a b = 
    let val a' = setify2 a
	val b' = setify2 b
    in (a' subset b') andalso exists (fn xb => not (mem xb a')) b'
    end;
fun smap f ord s = setify ord (map f s);
fun smap2 f s = setify2 (map f s);

(* ------------------------------------------------------------------------- *)
(* Union of a family of sets.                                                *)
(* ------------------------------------------------------------------------- *)

fun unions ord s = setify ord (itlist (curry op @) s []);
fun unions2 s = setify2 (itlist (curry op @) s []);

(* ------------------------------------------------------------------------- *)
(* Finding all subsets or all subsets of a given size.                       *)
(* ------------------------------------------------------------------------- *)

fun allsets m l =
  if m = 0 then [[]] else
  case l of
    [] => []
  | h::t => map (fn g => h::g) (allsets (m - 1) t) @ allsets m t;

fun allsubsets s =
  case s of
    [] => [[]]
  | (a::t) => 
    let 
	val res = allsubsets t 
    in  map (fn b => a::b) res @ res
    end;

val filter = List.filter;
fun filter_out f = filter (not o f);

fun gen_rem eq (xs, y) = filter_out (fn x => eq (x, y)) xs;
fun gen_rems eq (xs, ys) = filter_out (member eq ys) xs;


fun allnonemptysubsets s = gen_rems (op =) (allsubsets s, [[]]);

(* ------------------------------------------------------------------------- *)
(* Explosion and implosion of strings.                                       *)
(* ------------------------------------------------------------------------- *)
(*
fun explode s =
  let fun exap n l =
     if n < 0 then l else
      exap (n - 1) ((String.sub s n 1)::l) in
  exap (String.size s - 1) [] end;

let implode l = itlist (^) l "";

let explode s =
  fun exap n l =
     if n < 0 then l else
      exap (n - 1) ((String.sub s n 1)::l) in
  exap (String.length s - 1) [];

let implode l = itlist (^) l "";
*)
(* ------------------------------------------------------------------------- *)
(* Timing; useful for documentation but not logically necessary.             *)
(* ------------------------------------------------------------------------- *)

fun writeln s = TextIO.print (s ^ "\n");

fun invalid_arg s = failwith ("Invalid argument" ^ s);

fun time f x =
  let 
      val timer = Timer.startCPUTimer()
      val result = f x 
      val time = Timer.checkCPUTimer timer 
      val _ = writeln ("CPU time (user): "^(Time.toString(#usr(time))))
      val _ = writeln ("CPU time (sys): "^(Time.toString(#sys(time))))
  in  result
  end;

(* ------------------------------------------------------------------------- *)
(* Representation of finite partial functions as balanced trees.             *)
(* Alas, there's no polymorphic one available in the standard library.       *)
(* So this is basically a copy of what's there.                              *)
(* ------------------------------------------------------------------------- *)

structure Func =
struct
exception Not_found;

datatype ('a,'b)func =
    Empty
  | Node of ('a,'b)func * 'a * 'b * ('a,'b)func * int;

fun compare lt x y = case lt x y of LESS => ~1| EQUAL => 0 | GREATER => 1;
val empty = Empty 
fun height Empty = 0 | height (Node(_,_,_,_,h)) = h 
fun create l x d r =
    let val hl = height l
	val hr = height r 
    in Node(l, x, d, r, (if hl >= hr then hl + 1 else hr + 1))
    end
fun  bal l x d r =
     let val hl = case l of Empty => 0 | Node(_,_,_,_,h) => h
	 val hr = case r of Empty => 0 | Node(_,_,_,_,h) => h
     in if hl > hr + 2 then 
	    (case l of
		 Empty => invalid_arg "Map.bal"
	       | Node(ll, lv, ld, lr, _) =>
		 if height ll >= height lr then
		     create ll lv ld (create lr x d r)
		 else 
		     (case lr of
			  Empty => invalid_arg "Map.bal"
			| Node(lrl, lrv, lrd, lrr, _)=>
			  create (create ll lv ld lrl) lrv lrd 
				 (create lrr x d r)))
	else if hr > hl + 2 then 
	    (case r of
		 Empty => invalid_arg "Map.bal"
	       | Node(rl, rv, rd, rr, _) =>
		 if height rr >= height rl then
		     create (create l x d rl) rv rd rr
		 else (case rl of
			   Empty => invalid_arg "Map.bal"
			 | Node(rll, rlv, rld, rlr, _) =>
			   create (create l x d rll) rlv rld 
				  (create rlr rv rd rr))) 
	else Node(l, x, d, r, (if hl >= hr then hl + 1 else hr + 1))
     end
fun add lt x data bt = 
    case bt of
	Empty => Node(Empty, x, data, Empty, 1)
      | t as Node(l, v, d, r, h) =>
        let val c = compare lt x v in
	    if c = 0 then  Node(l, x, data, r, h)
	    else if c < 0 then bal (add lt x data l) v d r
	    else  bal l v d (add lt x data r)
	end
fun find lt x bt = 
    case bt of
	Empty => raise Not_found
      | Node(l, v, d, r, _) =>
        let val c = compare lt x v in
	    if c = 0 then d
	    else find lt x (if c < 0 then l else r)
	end
fun mem lt x bt = 
    case bt of 
	Empty => false
      | Node(l, v, d, r, _) =>
        let val c = compare lt x v in
	    c = 0 orelse mem lt x (if c < 0 then l else r)
	end
fun merge t1 t2 =
    case (t1, t2) of
	(Empty, t) => t
      | (t, Empty) => t
      | (Node(l1, v1, d1, r1, h1), Node(l2, v2, d2, r2, h2)) =>
        bal l1 v1 d1 (bal (merge r1 l2) v2 d2 r2)
fun remove lt x bt = 
    case bt of
	Empty => Empty
      | t as Node(l, v, d, r, h) =>
        let val c = compare lt x v in
	    if c = 0 then  merge l r
	    else if c < 0 then bal (remove lt x l) v d r
	    else bal l v d (remove lt x r)
	end
fun iter f bt = 
    case bt of 
	Empty => ()
      | Node(l, v, d, r, _) =>
	(iter f l; f v d; iter f r)
fun map f bt = 
    case bt of 
	Empty               => Empty
      | Node(l, v, d, r, h) => Node(map f l, v, f d, map f r, h)
fun mapi f bt = 
    case bt of 
	Empty               => Empty
      | Node(l, v, d, r, h) => Node(mapi f l, v, f v d, mapi f r, h)
fun fold f m accu =
    case m of
	Empty => accu
      | Node(l, v, d, r, _) =>
        fold f l (f v d (fold f r accu))
fun apply lt f x = ((find lt x f) handle Not_found => failwith "apply");
val undefined = Empty;
fun valmod lt x y f = add lt x y f;
fun undefine lt a f = remove lt a f; 
fun dom (f: (''a,''b)func) = setify2(fold (fn x:''a => fn y:''b => fn a => x::a) f [])
fun funset f = setify2(fold (fn x => fn y => fn a => (x,y)::a) f [])
end;

val (apply,undefined,|->,undefine,dom,funset) =
    (Func.apply,Func.undefined,fn (x,y) => fn lt => Func.valmod lt x y,Func.undefine,Func.dom,Func.funset);

val slt = curry String.compare;
fun setlt s1 s2 =
    let val s = setify2 s1
	val s' = setify2 s2
    in if s = s' then EQUAL else if psubset s s' then LESS else GREATER end;
 
infix |->;

fun tryapplyd lt f a d = ((apply lt f a) handle Failure _ => d);
fun tryapply lt f x = tryapplyd lt f x x;

fun tryapplyl lt f x = tryapplyd lt f x [];

infix |=>;
val op |=> = fn (x,y) => fn lt => (x |-> y) lt undefined;
fun fpf assigs = itlist (fn x => x) assigs undefined;
fun defined lt f x = can (apply lt f) x;

(* ------------------------------------------------------------------------- *)
(* Install a (trivial) printer for finite partial functions.                 *)
(* ------------------------------------------------------------------------- *)
(*
let print_fpf (f:('a,'b)func) = print_string "<func>";

START_INTERACTIVE;
#install_printer print_fpf;
END_INTERACTIVE;
*)
(* ------------------------------------------------------------------------- *)
(* Related stuff for standard functions.                                     *)
(* ------------------------------------------------------------------------- *)

fun valmod a y f x = if x = a then y else f(x);

fun undef x = failwith "undefined function";

(* ------------------------------------------------------------------------- *)
(* Union-find algorithm.                                                     *)
(* ------------------------------------------------------------------------- *)

datatype 'a pnode = Nonterminal of 'a | Terminal of 'a * int;

datatype 'a partition = Partition of ('a,'a pnode) Func.func;

fun terminus lt (ptn as Partition f) a =
    case (apply lt f a) of 
	Nonterminal(b) => terminus lt ptn b
      | Terminal(p,q) => (p,q);

fun tryterminus lt ptn a = ((terminus lt ptn a) handle Failure _ => (a,0));

fun canonize lt ptn a = ((fst(terminus lt ptn a)) handle Failure _ => a);

fun equate lt (a,b) (ptn as Partition f) =
  let val (a',na) = tryterminus lt ptn a
      val (b',nb) = tryterminus lt ptn b 
  in
      Partition
	  (if a' = b' then f 
	   else if na <= nb then
	      itlist identity [(a' |-> Nonterminal b') lt, (b' |-> Terminal(b',na+nb)) lt] f
	   else
	     itlist identity [(b' |-> Nonterminal a') lt , (a' |-> Terminal(a',na+nb)) lt] f)
  end;

val unequal = Partition undefined;

fun equated (Partition f) = dom f;

(* Partial maps represented by lists of pairs.*)
type (''a,'b) pmap = (''a*'b) list;



fun pmaplookup (pm: (''a,'b) pmap) x = 
    case pm of
 	[] => NONE
      | (y,v)::xs => if x=y then SOME v else pmaplookup xs x;

fun pmapupdate (pm: (''a,'b) pmap) x xv = 
    case pm of
	[] => []
      | (y,v)::xs => if x=y then (x,xv)::xs else (y,v)::(pmapupdate xs x xv);

fun pmapfn (pm: (''a,'b) pmap) = fn x => pmaplookup pm x;

fun pmapdom pm = map fst pm;
fun pmaprange pm = map snd pm;

fun max i j = if i <= j then j else i;
fun min i j = if i<=j then i else j;

fun int (x:int) = x;
fun nat x = if x < 0 then 0 else x;

fun option_map f NONE = NONE
  | option_map f (SOME x) = (SOME (f x)); 

(* update a list a position n *)

fun update_list l n v = (List.take (l,n)) @ [v] @ (List.drop (l,n+1));

fun lex_ord EQUAL v = v
  | lex_ord v _ = v;

fun blt a b = if a = b then EQUAL else if a then GREATER else LESS;

fun gcd (x, y) =
  let fun gxd x y : IntInf.int =
    if y = 0 then x else gxd y (x mod y)
  in if x < y then gxd y x else gxd x y end;


fun lcm (x, y) = (x * y) div gcd (x, y);

end;
