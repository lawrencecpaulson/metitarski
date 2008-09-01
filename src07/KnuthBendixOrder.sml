(* ========================================================================= *)
(* KNUTH-BENDIX TERM ORDERING CONSTRAINTS                                    *)
(* Copyright (c) 2002-2006 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

structure KnuthBendixOrder :> KnuthBendixOrder =
struct

open Useful Term;

(* ------------------------------------------------------------------------- *)
(* The weight of all constants must be at least 1, and there must be at most *)
(* one unary function with weight 0.                                         *)
(* ------------------------------------------------------------------------- *)

(*LCP: Many extensions: the notion of subterm coefficient*)
type kbo =
     {weight        : Name.name -> int,
      subterm_coeff : Name.name -> int,
      precedence    : Term.function * Term.function -> order};





(* ------------------------------------------------------------------------------- *)
(* Basic arithmetic operations on Metis canonical polynomials.                     *)
(* ------------------------------------------------------------------------------- *)

fun mk_numeric n = Fn (IntInf.toString n, []);

fun dest_numeric (Fn (fname,[])) = IntInf.fromString fname
  | dest_numeric _               = NONE;

(*metis_numeral1 IntInf.~ (Fn("~1",[]));
Option.valOf (dest_numeric (Fn("~1",[]))) < 0;*)

val is_numeric = Option.isSome o dest_numeric;

(**** Function "rational" expresses rational numbers to represent coefficients. Its two
  operands MUST BE INTEGER LITERALS.  The alternative would be to include rationals in our 
  actual data structures. Integers are represented as before, by constants.*)

fun mk_rational r = 
  case Rat.quotient_of_rat r of
      (m',1) => mk_numeric m'
    | (m',n') => Fn("rational",[mk_numeric m', mk_numeric n']);


fun is_rational (Fn ("rational",[s,t])) = true
  | is_rational (Fn ("/",args)) = List.all is_numeric args
  | is_rational (Fn (fname,[])) = Option.isSome (IntInf.fromString fname)
  | is_rational _ = false;

fun dest_ratquo (s,t) =
      SOME (Rat.rat_of_quotient (Option.valOf (dest_numeric s), Option.valOf (dest_numeric t)))
      handle Option => NONE


fun dest_rational (Fn("rational",[s,t])) = dest_ratquo (s,t)
  | dest_rational (Fn("/",[s,t])) = dest_ratquo (s,t)
  | dest_rational (Fn (fname,[])) = Option.map Rat.rat_of_intinf (IntInf.fromString fname)
  | dest_rational _ = NONE;






(* Default weight = uniform *)
val uniformWeight : Term.function -> int = K 1;

(*LCP: Metis-RCF requires high weights for some functions.*)
fun non_uniformWeight "ln"  = 500  (*or omega^2 ?*)
  | non_uniformWeight "exp" = 500
  | non_uniformWeight "pow" = 1500
  | non_uniformWeight "sin" = 500
  | non_uniformWeight "cos" = 500
  | non_uniformWeight "tan" = 1500
  | non_uniformWeight "sinh" = 1500
  | non_uniformWeight "cosh" = 1500
  | non_uniformWeight "tanh" = 2500
  | non_uniformWeight "atan" = 500
  | non_uniformWeight "sqrt" = 500
  | non_uniformWeight "abs" = 1000  (*gives markedly better results for slowest abs problems*)
  | non_uniformWeight "lgen" = 200
  | non_uniformWeight "/" = 50     (*or omega?*)
  | non_uniformWeight _ = 1;

(*
  | non_uniformWeight c = if (Option.isSome (IntInf.fromString c)) then 1 else 100;
*)


(*LCP: Extended KBO has a subterm coefficient function.*)
fun subterm_coeff "ln"  = 100
  | subterm_coeff "exp" = 100
  | subterm_coeff "sin" = 100
  | subterm_coeff "cos" = 100
  | subterm_coeff "tan" = 2
  | subterm_coeff "atan" = 100
  | subterm_coeff "sinh" = 2
  | subterm_coeff "cosh" = 2
  | subterm_coeff "tanh" = 2
  | subterm_coeff "sqrt" = 100
  | subterm_coeff _ = 1; 

(* Default precedence = by arity *)

val arityPrecedence : Term.function * Term.function -> order =
    fn ((f1,n1),(f2,n2)) =>
       case Int.compare (n1,n2) of
         LESS => LESS
       | EQUAL => String.compare (f1,f2)
       | GREATER => GREATER;

(* The default order *)

(*LCP: Metis-RCF requires high weights for some functions.*)
val default = {weight = non_uniformWeight, subterm_coeff = subterm_coeff, precedence = arityPrecedence};

(* ------------------------------------------------------------------------- *)
(* Helper functions.                                                         *)
(* ------------------------------------------------------------------------- *)

fun firstNotEqual f l =
    case List.find op<> l of
      SOME (x,y) => f x y
    | NONE => SOME EQUAL;

fun addVars (Term.Var v, s) = NameSet.add s v
  | addVars (Term.Fn (_,ts), w) = foldl addVars w ts;
  
fun vars t = addVars (t, NameSet.empty);

(* ------------------------------------------------------------------------- *)
(* The Knuth-Bendix term order.                                              *)
(* ------------------------------------------------------------------------- *)

fun compare {weight,subterm_coeff,precedence} =
    let

      fun addWt (Term.Var _, w) = w+1
        | addWt (Term.Fn (f,ts), w) = w + weight f + (subterm_coeff f * foldl addWt 0 ts)
        
      fun wt t = addWt (t,0)
      
      fun coeffsum pv t = 
        let fun addCoeffs (Term.Var v, w) = if pv v then w+1 else w
              | addCoeffs (Term.Fn (f,ts), w) = w + (subterm_coeff f * foldl addCoeffs 0 ts)
        in  addCoeffs (t,0)  end

      fun vars_less (tm1, vars1) (tm2,vars2) =
	    NameSet.subset vars1 vars2 andalso
	    coeffsum (K true) tm1 <= coeffsum (fn v => NameSet.member v vars1) tm2

      fun weightCmp tm1 tm2 =
          let
            fun precedenceCmp (Term.Fn (f1,a1)) (Term.Fn (f2,a2)) =
		 (case precedence ((f1, length a1), (f2, length a2)) of
		    LESS => if vars_less (tm1, vars tm1) (tm2, vars tm2)
                            then SOME LESS else NONE
		  | EQUAL => firstNotEqual weightCmp (zip a1 a2)
		  | GREATER => if vars_less (tm2, vars tm2) (tm1, vars tm1)
                               then SOME GREATER else NONE)
	      | precedenceCmp _ _ = NONE
          in
            case Int.compare (wt tm1, wt tm2) of
                LESS => 
                    if vars_less (tm1, vars tm1) (tm2, vars tm2)
                    then SOME LESS else NONE
              | EQUAL => precedenceCmp tm1 tm2
              | GREATER =>
                    if vars_less (tm2, vars tm2) (tm1, vars tm1)
                    then SOME GREATER else NONE
          end;
      fun rationalCmp tm1 tm2 =
          if (is_rational tm1) andalso not (is_rational tm2) then
             SOME LESS
          else if not (is_rational tm1) andalso (is_rational tm2) then
             SOME GREATER
          else weightCmp tm1 tm2;
    in
(*      fn (tm1,tm2) => weightCmp tm1 tm2 *)
      fn (tm1,tm2) => rationalCmp tm1 tm2
    end;


(*TRACE7
val compare = fn kbo => fn (tm1,tm2) =>
    let
      val () = Parser.ppTrace Term.pp "KnuthBendixOrder.compare: tm1" tm1
      val () = Parser.ppTrace Term.pp "KnuthBendixOrder.compare: tm2" tm2
      val result = compare kbo (tm1,tm2)
      val () =
          case result of
            NONE => trace "KnuthBendixOrder.compare: result = Incomparable\n"
          | SOME x =>
            Parser.ppTrace Parser.ppOrder "KnuthBendixOrder.compare: result" x
    in
      result
    end;
*)

end
