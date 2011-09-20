use"Syntax/lib/base.sig";
use"Syntax/lib/join.sml";
use"Syntax/lib/lrtable.sml";
use"Syntax/lib/stream.sml";
use"Syntax/lib/parser2.sml";

fun goodAtom (Term.Fn (s,_)) = size s > 0 andalso Char.isLower (String.sub (s,0))
  | goodAtom _ = false;

val tptpTermtoString = Print.toString (Tptp.ppTerm Tptp.defaultMapping)

val bodyToString = Print.toString (Tptp.ppFormulaBody Tptp.defaultMapping)

fun fmOfAtom t =
  if goodAtom t then Formula.Atom (Term.destFn t)
  else (Useful.chat ("Illegal atom " ^ tptpTermtoString t ^ " in formula.");
        Formula.Atom ("Bad_Formula",[t]));

use"Syntax/mt.grm.sig";
use"Syntax/mt.grm.sml";
use"Syntax/mt.lex.sml";

structure MTLrVals : MT_LRVALS =
   MTLrValsFun(structure Token = LrParser.Token);

structure MTLex =   (*ARG_LEXER if  %arg specified in mt.lex*)
   MTLexFun(structure Tokens = MTLrVals.Tokens);

structure MTParser : PARSER =
   Join(structure ParserData = MTLrVals.ParserData
               structure Lex = MTLex
	       structure LrParser = LrParser);

structure MT_Tptp =
struct

local open Tptp Useful
in

fun report_errors fileName [] = ()
  | report_errors fileName errs =
      let val dev = TextIO.openIn fileName
          val chp = ref 1
          val errsp = ref errs
          fun errInLine(e,i,j) = (!chp >= j)
      in
        while not (TextIO.endOfStream dev orelse null (!errsp)) do
          let val line = getOpt (TextIO.inputLine dev, "")
          in
	    chp := !chp + size line;
	    while not (null (!errsp)) andalso errInLine(hd (!errsp)) do
	      let val (e,i,j) = hd (!errsp)
	      in
	        TextIO.output (TextIO.stdErr, line);
	        TextIO.output (TextIO.stdErr,
	                       nChars #" " (j + size line - !chp - 2) ^
	                       nChars #"^" (j-i+1) ^ " " ^ e ^ "\n");
	        errsp := tl (!errsp)
	      end
          end;
        TextIO.closeIn dev; raise Parse.NoParse
      end;

fun parse fileName =
  let val dev = TextIO.openIn fileName
      val errsp = ref []
      val stream = MTParser.makeLexer(fn i => TextIO.inputN(dev,i))
      fun error (e,i,j) =
	  (errsp := (e,i,j) :: !errsp;
	   print (fileName ^ "," ^ " characters " ^ Int.toString i ^ "--" ^ Int.toString j ^ ", Error: " ^ e ^ "\n"))
   in MTParser.parse(15,stream,error,fileName)  (*lookahead = 15, recommended*)
	before (TextIO.closeIn dev; report_errors fileName (rev (!errsp)))
  end;

val no_single_quotes = String.translate (fn c => if c = #"'" then "" else str c);

fun toProblem items =
  let fun insert (Comment s, (cs,incs,fmls)) = (s::cs, incs, fmls)
        | insert (Include s, (cs,incs,fmls)) = (cs, no_single_quotes s :: incs, fmls)
        | insert (Fml fm,    (cs,incs,fmls)) = (cs, incs, fm::fmls)
      val (cs, incs, fmls) = foldl insert ([],[],[]) items
  in
    Problem
      {comments = rev cs,
       includes = rev incs,
       formulas = rev fmls}
  end;

fun compare_fmls (Formula {name=FormulaName name1, role=role1, body=body1, ...},
 	 	  Formula {name=FormulaName name2, role=role2, body=body2, ...}) =
 ignore
 (name1 = name2 orelse chat ("Names differ: " ^ name1 ^ " vs " ^ name2);
  role1 = role2 orelse chat ("Roles differ:\n" ^ toStringRole role1 ^ "\n" ^ toStringRole role2);
  body1 = body2 orelse (chat ("Bodies differ:\n" ^ name1 ^ "\n" ^
    bodyToString body1 ^ "\n" ^ bodyToString body2); raise Bug "difference"));


fun compare_probs (Problem {comments=cs1, includes=incs1, formulas=fmls1},
	 	   Problem {comments=cs2, includes=incs2, formulas=fmls2}) =
 (cs1 = cs2 orelse true orelse
  chat ("Comments differ:\n" ^ String.concatWith " " cs1 ^ "\n" ^ String.concatWith " " cs2);
  incs1 = incs2 orelse
  chat ("Includes differ:\n" ^ String.concatWith " " incs1 ^ "\n" ^ String.concatWith " " incs2);
  List.app compare_fmls (ListPair.zip (fmls1,fmls2)))
end;

fun read (x as {mapping, filename}) =
  let val p1 = toProblem (#1 (parse filename))
      and p2 = Tptp.read x
  in  compare_probs (p1,p2); p1
  end;

end;
