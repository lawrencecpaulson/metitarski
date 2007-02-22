val fm = read_fm "EX (x::real). x^3 - x^2 + x - 1 = 0";
val (afn,nfn,qfn) = (polyatom, simplify o evalc, basic_real_qelim);
   fun qelift vars fm =
       case fm of
	   Atom(R(_,_)) => afn vars fm
	 | Not(p) => Not(qelift vars p)
	 | And(p,q) => And(qelift vars p,qelift vars q)
	 | Or(p,q) => Or(qelift vars p,qelift vars q)
	 | Imp(p,q) => Imp(qelift vars p,qelift vars q)
	 | Iff(p,q) => Iff(qelift vars p,qelift vars q)
	 | Forall(x,p) => Not(qelift vars (Exists(x,Not p)))
	 | Exists(x,p) =>
	   let val djs = disjuncts(nfn(qelift (x::vars) p)) in
               list_disj(map (qelim x vars) djs) end
	 | _ => fm
  and qelim x vars p =
   let val cjs = conjuncts p
       val (ycjs,ncjs) = partition (fn f => mem x fv f) cjs in
       if ycjs = [] then p 
       else
	   let val q = qfn vars (Exists(x,list_conj ycjs)) in
	       itlist (fn p => fn q => And(p,q)) ncjs q end
   end;

val vars = fv fm;
val Exists(x,p) = fm;
val djs = disjuncts(nfn(qelift (x::vars) p));
val p = hd djs;
val cjs = conjuncts p;
val (ycjs,ncjs) = partition (fn f => mem x fv f) cjs ;
val Exists(x,bod) = (Exists(x,list_conj ycjs));
val pols = polynomials bod;
fun cont mat =
   if exists (fn m => testform (zip pols m) bod) mat
   then True else False;
(*splitzero (x::vars) [] pols cont [(Fn("1",[]),Positive)]   *)
val vars = x::vars
val dun = [];
val sgns = [(Fn("1",[]),Positive)];
val p::ops = pols;
(* split_zero (tl vars) sgns (head vars p)
                    (splitzero vars dun (behead vars p :: ops) cont)
                    (splitzero vars (dun@[p]) ops cont)*)
(* splitzero vars (dun@[p]) ops cont sgns; *)

(*
splitsigns vars [] (dun@[p]) cont sgns
monicize vars (dun@[p]) cont sgns;
*)
val (mols,swaps) = unzip(map (monic vars) (dun@[p]))
val sols = setify2 mols
val indices = map (fn p => index p sols) mols
fun transform m = map2 (fn sw => fn i => swap sw (el i m)) swaps indices 
fun cont' mat = cont(map transform mat) ;
(* matrix vars sols cont' sgns  *)
val pols = sols;
val d = itlist (max o degree vars) pols (~1);
val p = find (fn p => degree vars p = d) pols;
val p' = poly_diff vars p;
val  i = index p pols;
val qs = let val (p1,p2) = chop_list i pols in p'::p1 @ tl p2 end;
val gs = map (pdivides vars sgns p) qs;
fun cont' m = cont(map (fn l => insertat i (hd l) (tl l)) m) ;
(* splitzero vars qs gs (dedmatrix cont') sgns *)
val dun = qs ; val pols = gs; fun cont x = dedmatrix cont' x;
val p::ops = pols;
(* (splitzero vars dun (behead vars p :: ops) cont) sgns; *)

val p::ops = behead vars p :: ops;
val p::ops = (dun@[p]);
val cont' = splitsigns vars (dun@[p]) ops cont;
(* split_sign (tl vars) sgns (head vars p) cont' cont';*)
val s = findsign (tl vars) sgns (head vars p);
(* splitsigns vars (dun@[p]) ops cont sgns;*)
val p::ops = (dun@[p]);
val cont' = splitsigns vars (dun@[p]) ops cont;
(* split_sign (tl vars) sgns (head vars p) cont' cont'; *)
(* splitsigns vars (dun@[p]) ops cont sgns;*)
val p::ops = (dun@[p]);
val cont' = splitsigns vars (dun@[p]) ops cont;
(* split_sign (tl vars) sgns (head vars p) cont' cont'; *)
findsign (tl vars) sgns (head vars  p);
(*splitsigns vars (dun@[p]) ops cont sgns;*)
val p::ops = (dun@[p]);
val cont' = splitsigns vars (dun@[p]) ops cont;
(* split_sign (tl vars) sgns (head vars p) cont' cont'; *)
findsign (tl vars) sgns (head vars  p);
(* splitsigns vars (dun@[p]) ops cont sgns; *)
val p::ops = (dun@[p]);
val cont' = splitsigns vars (dun@[p]) ops cont;
(* split_sign (tl vars) sgns (head vars p) cont' cont'; *)
findsign (tl vars) sgns (head vars  p);
(* splitsigns vars (dun@[p]) ops cont sgns; *)
val p::ops = (dun@[p]);
val cont' = splitsigns vars (dun@[p]) ops cont;
(* split_sign (tl vars) sgns (head vars p) cont' cont'; *)
findsign (tl vars) sgns (head vars  p);
(* splitsigns vars (dun@[p]) ops cont sgns; *)
