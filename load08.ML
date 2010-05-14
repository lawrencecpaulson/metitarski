use"load07.ML"; 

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

TPTP := SOME "/Users/lp15/Arith/metis-rcf/tptp";
fun pr work = timeap (prove Tptp.defaultTptpMapping) work;
(*
fun pr x = timeap prove x;
fun pr x = timeap Tptp.prove {mapping = Tptp.defaultTptpMapping, filename=x};
PolyML.profiling 2;
Useful.traceLevel := 2; 
PolyML.exception_trace (fn () => pr "/Users/lp15/Arith/metis-rcf/tptp/test1/abs-problem-1.tptp");  
PolyML.exception_trace (fn () => pr "/Users/lp15/Arith/trying/dumb.tptp");  
*)


  
