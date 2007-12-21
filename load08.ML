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

fun pr x = timeap Tptp.prove {filename="../prob/" ^ x ^ ".tptp"};

Useful.traceLevel := 2;

Qepcad.print_qepcad_calls := true;

PolyML.exception_trace (fn () => pr "log-lower-17");  (*and , log-lower-13*)

