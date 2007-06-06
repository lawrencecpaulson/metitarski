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

use "src/pre/Binaryset.sig";
use "src/pre/Binaryset.sml";

use "src/pre/Binarymap.sig";
use "src/pre/Binarymap.sml";

use "src/pre/Intset.sig";
use "src/pre/Intset.sml";

use "src/pre/Intmap.sig";
use "src/pre/Intmap.sml";

use "src/pre/Patricia.sig";
use "src/pre/Patricia.sml";

use "src/pre/PP.sig";
use "src/pre/PP.sml";

use "src/pre/Susp.sig";
use "src/pre/Susp.sml";

use "src/pre/Random.sig";
use "src/pre/Random.sml";

if poly then use "src/pre/PolyMLlibrary.sml"
        else use "src/pre/SmlNJlibrary.sml";

use "src/pre/Polyhash.sig";
use "src/pre/Polyhash.sml";

use "src/omega/Arbnum.sig";
use "src/omega/Arbnum.sml";

use "src/omega/Arbint.sig";
use "src/omega/Arbint.sml";

use "src/omega/Omegaint.sig";
use "src/omega/Omegaint.sml";

use "src/omega/Omega.sig";
use "src/omega/Omega.sml";

use "src/basic/md5sumExt.sml";

use "src/basic/Portable.sig";
if poly then use "src/basic/Portable-PolyML.sml"
        else use "src/basic/Portable-SmlNJ.sml";

use "src/basic/Useful.sig";
use "src/basic/Useful.sml";

use "src/basic/Stream.sig";
use "src/basic/Stream.sml";

use "src/basic/Heap.sig";
use "src/basic/Heap.sml";

use "src/basic/Multiset.sig";
use "src/basic/Multiset.sml";

use "src/basic/Parser.sig";
use "src/basic/Parser.sml";

use "src/basic/Options.sig";
use "src/basic/Options.sml";

use "src/fol/Term.sig";
use "src/fol/Term.sml";

use "src/fol/Subst.sig";
use "src/fol/Subst.sml";

use "src/fol/Kernel.sig";
use "src/fol/Kernel.sml";

use "src/fol/Match.sig";
use "src/fol/Match.sml";

use "src/fol/Termnet.sig";
use "src/fol/Termnet.sml";

use "src/fol/Literalnet.sig";
use "src/fol/Literalnet.sml";

use "src/fol/Subsume.sig";
use "src/fol/Subsume.sml";

use "src/fol/Canon.sig";
use "src/fol/Canon.sml";

use "src/fol/Tptp.sig";
use "src/fol/Tptp.sml";

use "src/fol/Thm.sig";
use "src/fol/Thm.sml";

use "src/fol/Rewrite.sig";
use "src/fol/Rewrite.sml";

use "src/fol/Units.sig"; 
use "src/fol/Units.sml"; 

use "src/fol/Termorder.sig";
use "src/fol/Termorder.sml";

use "src/fol/Model.sig";
use "src/fol/Model.sml";

use "src/fol/Problem.sig";
use "src/fol/Problem-PolyML.sml";  (*SML/NJ version not needed?*)

use "src/fol/Poly.sig";
use "src/fol/Poly.sml";

use "src/metis/Meter.sig";
use "src/metis/Meter.sml";

use "src/metis/Solver.sig";
use "src/metis/Solver.sml";

use "src/metis/Meson.sig";
use "src/metis/Meson.sml";

use "src/metis/Clause.sig";
use "src/metis/Clause.sml";

use "src/metis/Clauseset.sig";
use "src/metis/Clauseset.sml";

use "src/metis/Support.sig";
use "src/metis/Support.sml";

use "src/metis/Resolution.sig";
use "src/metis/Resolution.sml";

use "src/metis/Metis.sig"; 
use "src/metis/Metis.sml";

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

fun pr x = timeap Metis.prove (Tptp.read{filename="tptp/" ^ x ^ ".tptp"});

PolyML.exception_trace (fn () => pr "log-upper-old");

Useful.trace_level := 2;
