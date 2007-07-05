(*Detect Poly versus SML/NJ*)
val poly = String.isSubstring "poly" (CommandLine.name());

val cd = OS.FileSys.chDir;
cd "rcf-jrh";
use "loadme.sml";
cd "..";

nonfix union;
nonfix ins;
nonfix subset;
nonfix inter;

cd "src07";

use "Portable.sig";
if poly then use "PortablePolyML.sml"
        else use "PortableSmlNJ.sml";
use"PP.sig"; use"PP.sml"; 
use"Random.sig"; use"Random.sml"; 
use"Useful.sig"; use"Useful.sml"; 
use"Lazy.sig"; use"Lazy.sml"; 
use"Set.sig"; use"RandomSet.sml"; use"Set.sml"; 
use"Ordered.sig"; use"Ordered.sml"; 
use"ElementSet.sig"; use"ElementSet.sml"; 
use"Map.sig"; use"RandomMap.sml"; use"Map.sml"; 
use"KeyMap.sig"; use"KeyMap.sml"; 
use"Sharing.sig"; use"Sharing.sml"; 
use"Stream.sig"; use"Stream.sml"; 
use"Heap.sig"; use"Heap.sml"; 
use"Parser.sig"; use"Parser.sml"; 
use"Options.sig"; use"Options.sml"; 
use"Name.sig"; use"Name.sml"; 
use"Term.sig"; use"Term.sml"; 
use"Subst.sig"; use"Subst.sml"; 
use"Atom.sig"; use"Atom.sml"; 
use"Formula.sig"; use"Formula.sml"; 
use"Literal.sig"; use"Literal.sml"; 
use"Thm.sig"; use"Thm.sml"; 
use"Proof.sig"; use"Proof.sml"; 
use"Rule.sig"; use"Rule.sml"; 
use"Normalize.sig"; use"Normalize.sml"; 
use"Model.sig"; use"Model.sml"; 
use"Problem.sig"; use"Problem.sml"; 
use "Poly.sig"; use "Poly.sml";
use"TermNet.sig"; use"TermNet.sml"; 
use"AtomNet.sig"; use"AtomNet.sml"; 
use"LiteralNet.sig"; use"LiteralNet.sml"; 
use"Subsume.sig"; use"Subsume.sml"; 
use"KnuthBendixOrder.sig"; use"KnuthBendixOrder.sml"; 
use"Rewrite.sig"; use"Rewrite.sml"; 
use"Units.sig"; use"Units.sml"; 
use"Clause.sig"; use"Clause.sml"; 
use"Active.sig"; use"Active.sml"; 
use"Waiting.sig"; use"Waiting.sml"; 
use"Resolution.sig"; use"Resolution.sml";
use"Tptp.sig"; use"Tptp.sml"; 
use"metis.sml"; 

fun start_timing () =
  let val CPUtimer = Timer.startCPUTimer();
      val time = Timer.checkCPUTimer(CPUtimer)
  in  (CPUtimer,time)  end;

fun end_timing (CPUtimer, {sys,usr}) =
  let open Time  (*...for Time.toString, Time.+ and Time.- *)
      val {sys=sys2,usr=usr2} = Timer.checkCPUTimer(CPUtimer)
  in  "User " ^ toString (usr2-usr) ^
      "  All "^ toString (sys2-sys + usr2-usr) ^
      " secs\n"
      handle Time => ""
  end;

fun timeap f x =
    let val start = start_timing ()
        val result = f x
    in TextIO.print (end_timing start); result end;

fun pr x = timeap Tptp.prove {filename="../prob/" ^ x ^ ".tptp"};

PolyML.exception_trace (fn () => pr "log-upper-17");

Useful.traceLevel := 2;
