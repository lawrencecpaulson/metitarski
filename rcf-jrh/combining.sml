(* ========================================================================= *)
(* Nelson-Oppen combined decision procedure.                                 *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

(* ------------------------------------------------------------------------- *)
(* Real language with decision procedure.                                    *)
(* ------------------------------------------------------------------------- *)

val real_lang =
  let val fnc = [("-",1), ("+",2), ("-",2), ("*",2), ("^",2)]
      val pr = [("<=",2), ("<",2), (">=",2), (">",2)] 
  in
  ((fn (s,n) => n = 0 andalso is_numeral(Fn(s,[])) orelse mem (s,n) fnc),
  (fn sn => mem sn pr),
  (fn fm => real_qelim(generalize fm) = True))
  end;

(* ------------------------------------------------------------------------- *)
(* Integer language with decision procedure.                                 *)
(* ------------------------------------------------------------------------- *)

val int_lang =
  let val fnc = [("-",1), ("+",2), ("-",2), ("*",2)]
      val pr = [("<=",2), ("<",2), (">=",2), (">",2)] 
  in
  ((fn (s,n) => n = 0 andalso is_numeral(Fn(s,[])) orelse mem (s,n) fnc),
  (fn sn => mem sn pr),
  (fn fm => integer_qelim(generalize fm) = True))
  end;

(* ------------------------------------------------------------------------- *)
(* Add any uninterpreted symbols to a list of languages.                     *)
(* ------------------------------------------------------------------------- *)

fun add_default langs =
  langs @ [((fn sn => not (exists (fn (f,p,d) => f sn) langs)),
           (fn sn => not (exists (fn (f,p,d) => p sn) langs)),
           ccvalid)];

(* ------------------------------------------------------------------------- *)
(* Choose a language for homogenization of an atom.                          *)
(* ------------------------------------------------------------------------- *)

fun chooselang langs fm =
  case fm of
    Atom(R("=",[Fn(f,args),_])) => 
    find (fn (fnc,pr,dp) => fnc(f,length args)) langs
  | Atom(R("=",[_,Fn(f,args)])) =>
    find (fn (fnc,pr,dp) => fnc(f,length args)) langs
  | Atom(R(p,args)) =>
    find (fn (fnc,pr,dp) => pr(p,length args)) langs;

(* ------------------------------------------------------------------------- *)
(* Make a variable.                                                          *)
(* ------------------------------------------------------------------------- *)

fun mkvar n = Var("v_"^(string_of_num n));

(* ------------------------------------------------------------------------- *)
(* General listification for CPS-style function.                             *)
(* ------------------------------------------------------------------------- *)

fun listify f l cont =
  case l of
    [] => cont []
  | h::t => f h (fn h' => listify f t (fn t' => cont(h'::t')));

(* ------------------------------------------------------------------------- *)
(* Homogenize a term.                                                        *)
(* ------------------------------------------------------------------------- *)

fun homot (fnc,pr,dp) tm cont n defs =
  case tm of
    Var x => cont tm n defs
  | Fn(f,args) =>
       if fnc(f,length args) then
       listify (homot (fnc,pr,dp)) args (fn a => cont (Fn(f,a))) n defs
       else cont (mkvar n) (n +/ Int 1)
                 (Atom(R("=",[mkvar n,tm]))::defs);

(* ------------------------------------------------------------------------- *)
(* Homogenize a literal.                                                     *)
(* ------------------------------------------------------------------------- *)

fun homol langs fm cont n defs =
  case fm of
    Not(f) => homol langs f (fn p => cont(Not(p))) n defs
  | Atom(R(p,args)) =>
        let val lang = chooselang langs fm in
        listify (homot lang) args (fn a => cont (Atom(R(p,a)))) n defs end
  | _ => failwith "homol: not a literal";

(* ------------------------------------------------------------------------- *)
(* Fully homogenize a list of literals.                                      *)
(* ------------------------------------------------------------------------- *)

fun homo langs fms cont =
  listify (homol langs) fms
          (fn dun => fn n => fn defs =>
              if defs = [] then cont dun n defs
              else homo langs defs (fn res => cont (dun@res)) n []);

(* ------------------------------------------------------------------------- *)
(* Overall homogenization.                                                   *)
(* ------------------------------------------------------------------------- *)

fun homogenize langs fms =
  let val fvs = unions2 (map fv fms)
      val n = Int 1 +/ itlist (max_varindex "v_") fvs (Int 0) 
  in homo langs fms (fn res => fn n => fn defs => res) n [] end;

(* ------------------------------------------------------------------------- *)
(* Whether a formula belongs to a language.                                  *)
(* ------------------------------------------------------------------------- *)

fun belongs (fnc,pr,dp) fm =
  forall fnc (functions fm) andalso
  forall pr ((predicates fm) \\ [("=",2)]);

(* ------------------------------------------------------------------------- *)
(* Partition formulas among a list of languages.                             *)
(* ------------------------------------------------------------------------- *)

fun langpartition langs fms =
  case langs of
    [] => if fms = [] then [] else failwith "langpartition"
  | l::ls => let val (fms1,fms2) = partition (belongs l) fms in
             fms1::langpartition ls fms2 end;

(* ------------------------------------------------------------------------- *)
(* Turn an arrangement (partition) of variables into corresponding formula.  *)
(* ------------------------------------------------------------------------- *)

fun arreq l =
  case l of
    v1::v2::rest => mk_eq (Var v1) (Var v2) :: (arreq (v2::rest))
  | _ => [];

fun arrangement part =
  itlist ((curry op union) o arreq) part
         (map (fn (v,w) => Not(mk_eq (Var v) (Var w)))
              (distinctpairs (curry String.<) (map hd part)));

(* ------------------------------------------------------------------------- *)
(* Attempt to substitute with trivial equations.                             *)
(* ------------------------------------------------------------------------- *)

fun dest_def fm =
  case fm of
    Atom(R("=",[Var x,t])) => 
    if not(mem x (fvt t)) then (x,t) else failwith "dest_def"
  | Atom(R("=",[t, Var x])) => 
    if not(mem x (fvt t)) then (x,t) else failwith "dest_def"
  | _ => failwith "dest_def";

fun redeqs eqs =
  (let val eq = find (can dest_def) eqs 
       val (x,t) = dest_def eq in
      redeqs (map (formsubst ((x |=> t) slt)) (eqs \\ [eq])) end
  handle Failure _ => eqs);

(* ------------------------------------------------------------------------- *)
(* Naive Nelson-Oppen variant trying all arrangements.                       *)
(* ------------------------------------------------------------------------- *)

fun trydps ldseps fms =
  exists (fn ((_,_,dp),fms0) => dp(Not(list_conj(redeqs(fms0 @ fms)))))
         ldseps;

fun nelop_refute vars ldseps =
  forall (trydps ldseps o arrangement) (allpartitions vars);
    
fun nelop1 langs fms0 =
  let val fms = homogenize langs fms0
      val seps = langpartition langs fms
      val fvlist = map (unions2 o map fv) seps
      val vars = 
	  filter (fn x => (length (filter (fn s => mem x s) fvlist)) >= 2)
                 (unions2 fvlist) 
  in nelop_refute vars (zip langs seps) end;

fun nelop langs fm = forall (nelop1 langs) (simpdnf(simplify(Not fm)));

(* ------------------------------------------------------------------------- *)
(* Check that our example works.                                             *)
(* ------------------------------------------------------------------------- *)
(*
START_INTERACTIVE;
nelop (add_default [int_lang])
 <<f(v - 1) - 1 = v + 1 /\ f(u) + 1 = u - 1 /\ u + 1 = v ==> false>>;
*)
(* ------------------------------------------------------------------------- *)
(* Take note of our case explosion.                                          *)
(* ------------------------------------------------------------------------- *)
(*
let bell n = length(allpartitions (1--n));
map bell (1--10);
END_INTERACTIVE;
*)
(* ------------------------------------------------------------------------- *)
(* Find the smallest subset satisfying a predicate.                          *)
(* ------------------------------------------------------------------------- *)

fun findasubset p m l =
  if m = 0 then p [] else
  case l of
    [] => failwith "findasubset"
  | h::t => (findasubset (fn s => p(h::s)) (m - 1) t
            handle Failure _ => findasubset p m t);

fun findsubset p l =
  tryfind (fn n =>
    findasubset (fn x => if p x then x else failwith "") n l)
       (0 upto length l);

(* ------------------------------------------------------------------------- *)
(* The "true" Nelson-Oppen method.                                           *)
(* ------------------------------------------------------------------------- *)

fun nelop_refute eqs ldseps =
    (let val dj = findsubset (trydps ldseps o map negate) eqs 
     in
	 forall (fn eq =>
		    nelop_refute (eqs \\ [eq])
				 (map (fn (dps,es) => (dps,eq::es)) ldseps)) dj
     end
  handle Failure _ => false);

fun nelop1 langs fms0 =
  let val fms = homogenize langs fms0
      val seps = langpartition langs fms
      val fvlist = map (unions2 o map fv) seps
      val vars = filter (fn x => length (filter (fn s => mem x s) fvlist) >= 2)
			(unions2 fvlist)
      val eqs = map (fn (a,b) => mk_eq (Var a) (Var b))
                    (distinctpairs (curry String.<) vars) 
  in nelop_refute eqs (zip langs seps) end;

fun nelop langs fm = forall (nelop1 langs) (simpdnf(simplify(Not fm)));

(* ------------------------------------------------------------------------- *)
(* Some additional examples (from ICS paper and Shostak's "A practical..."   *)
(* ------------------------------------------------------------------------- *)
(*
START_INTERACTIVE;
nelop (add_default [int_lang])
 <<y <= x /\ y >= x + z /\ z >= 0 ==> f(f(x) - f(y)) = f(z)>>;

nelop (add_default [int_lang])
 <<x = y /\ y >= z /\ z >= x ==> f(z) = f(x)>>;

nelop (add_default [int_lang])
 <<a <= b /\ b <= f(a) /\ f(a) <= 1
  ==> a + b <= 1 \/ b + f(b) <= 1 \/ f(f(b)) <= f(a)>>;
*)
(* ------------------------------------------------------------------------- *)
(* Confirmation of non-convexity.                                            *)
(* ------------------------------------------------------------------------- *)
(*
map (real_qelim ** generalize)
  [<<x * y = 0 /\ z = 0 ==> x = z \/ y = z>>;
   <<x * y = 0 /\ z = 0 ==> x = z>>;
   <<x * y = 0 /\ z = 0 ==> y = z>>];

map (integer_qelim ** generalize)
  [<<0 <= x /\ x < 2 /\ y = 0 /\ z = 1 ==> x = y \/ x = z>>;
   <<0 <= x /\ x < 2 /\ y = 0 /\ z = 1 ==> x = y>>;
   <<0 <= x /\ x < 2 /\ y = 0 /\ z = 1 ==> x = z>>];
*)
(* ------------------------------------------------------------------------- *)
(* Failures of original Shostak procedure.                                   *)
(* ------------------------------------------------------------------------- *)
(*
nelop (add_default [int_lang])
 <<f(v - 1) - 1 = v + 1 /\ f(u) + 1 = u - 1 /\ u + 1 = v ==> false>>;

nelop (add_default [int_lang])
 <<f(v) = v /\ f(u) = u - 1 /\ u = v ==> false>>;
*)
(* ------------------------------------------------------------------------- *)
(* Additional examples.                                                      *)
(* ------------------------------------------------------------------------- *)
(*
time (nelop (add_default [int_lang]))
 <<z = f(x - y) /\ x = z + y /\ ~(-(y) = -(x - f(f(z)))) ==> false>>;

time (nelop (add_default [int_lang]))
 <<(x = y /\ z = 1 ==> f(f((x+z))) = f(f((1+y))))>>;

time (nelop (add_default [int_lang]))
 <<hd(x) = hd(y) /\ tl(x) = tl(y) /\ ~(x = nil) /\ ~(y = nil)
   ==> f(x) = f(y)>>;

time (nelop (add_default [int_lang]))
 <<~(f(f(x) - f(y)) = f(z)) /\ y <= x /\ y >= x + z /\ z >= 0 ==> false>>;

time (nelop (add_default [int_lang]))
 <<x < f(y) + 1 /\ f(y) <= x ==> (P(x,y) <=> P(f(y),y))>>;

time (nelop (add_default [int_lang]))
 <<(x >= y ==> MAX(x,y) = x) /\ (y >= x ==> MAX(x,y) = y)
   ==> x = y + 2 ==> MAX(x,y) = x>>;

time (nelop (add_default [int_lang]))
 <<x <= g(x) /\ x >= g(x) ==> x = g(g(g(g(x))))>>;

time (nelop (add_default [real_lang]))
 <<x^2 =  1 ==> (f(x) = f(-(x)))  ==> (f(x) = f(1))>>;

time (nelop (add_default [int_lang]))
 <<2 * f(x + y) = 3 * y /\ 2 * x = y ==> f(f(x + y)) = 3 * x>>;

END_INTERACTIVE;
*)