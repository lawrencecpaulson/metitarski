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
use"Ordered.sig"; 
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

cd "..";

fun pr x = Portable.time Tptp.prove {filename="tptp/" ^ x ^ ".tptp"};

PolyML.exception_trace (fn () => pr "all-problems");


Useful.traceLevel := 2;
