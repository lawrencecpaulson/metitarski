(* ========================================================================= *)
(* Unification for first order terms.                                        *)
(*                                                                           *)
(* Copyright (c) 2003, John Harrison. (See "LICENSE.txt" for details.)       *)
(* ========================================================================= *)

fun istriv env x t =
  case t of
    Var y => y = x orelse defined slt env y andalso istriv env x (apply slt env y)
  | Fn(f,args) => exists (istriv env x) args andalso failwith "cyclic";

(* ------------------------------------------------------------------------- *)
(* Main unification procedure                                                *)
(* ------------------------------------------------------------------------- *)

fun unify env eqs =
  case eqs of
    [] => env
  | (Fn(f,fargs),Fn(g,gargs))::oth =>
        if f = g andalso length fargs = length gargs
        then unify env (zip fargs gargs @ oth)
        else failwith "impossible unification"
  | (Var x,t)::oth =>
        if defined slt env x then unify env ((apply slt env x,t)::oth)
        else unify (if istriv env x t then env else (x|->t) slt env) oth
  | (t,Var x)::oth => unify env ((Var x,t)::oth);

(* ------------------------------------------------------------------------- *)
(* Unification reaching a final solved form (often this isn't needed).       *)
(* ------------------------------------------------------------------------- *)

val solve =
    let fun solve (env,fs) =
	    if exists (fn (x,t) => mem x (fvt t)) fs
	    then failwith "solve: cyclic" else
	    let val env' =
		    itlist (fn (x,t) => (x |-> termsubst env t) slt) 
			   fs undefined 
		val fs' = funset env' in
		if fs = fs' then env else solve (env',fs') end
    in fn env => solve(env,funset env) end;

fun fullunify eqs = solve (unify undefined eqs);

(* ------------------------------------------------------------------------- *)
(* Examples.                                                                 *)
(* ------------------------------------------------------------------------- *)

fun unify_and_apply eqs =
  let val i = fullunify eqs
      fun apply (t1,t2) = (termsubst i t1,termsubst i t2) in
      map apply eqs end;
(*
START_INTERACTIVE;
unify_and_apply [<<|f(x,g(y))|>>,<<|f(f(z),w)|>>];

unify_and_apply [<<|f(x,y)|>>,<<|f(y,x)|>>];

unify_and_apply [<<|x_0|>>,<<|f(x_1,x_1)|>>;
                 <<|x_1|>>,<<|f(x_2,x_2)|>>;
                 <<|x_2|>>,<<|f(x_3,x_3)|>>];
END_INTERACTIVE;
*)