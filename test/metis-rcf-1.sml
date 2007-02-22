Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/case-splitting.p"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/exp-example.p"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/exp-test.tptp"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/exp-test1.tptp"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/exp-test2.tptp"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/exp-test3.tptp"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/exp-test4.tptp"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/exp-test5.tptp"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/exp-test6.tptp"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/exp-test7.tptp"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/log-example.p"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/log-example1.p"});
Metis.prove(Tptp.read{filename="/home/ba265/Project/Metis/log-example2.p"});

Metis.prove (Tptp.read{filename="/home/ba265/Project/Metis/log-example2.p"});

Metis.prove (Tptp.read{filename="/home/ba265/Project/Metis/log-problem-6.tptp"});

Metis.prove (Tptp.read{filename="/home/ba265/Project/Metis/log-problem-7.tptp"});

Metis.prove (Tptp.read{filename="/home/ba265/Project/Metis/log-problem-8.tptp"});

Metis.prove (Tptp.read{filename="/home/ba265/Project/Metis/log-problem-9.tptp"});

time Metis.prove (Tptp.read{filename="/home/ba265/Project/Metis/log-problem-10.tptp"});


val num1 = Tptp.read{filename="/home/ba265/Project/Metis/log-problem-10.tptp"};

Metis.prove num1;

val () =  Tptp.write {filename="/home/ba265/Project/Metis/log-problem-11.tptp"} num1;

Metis.prove (Tptp.read{filename="/home/ba265/Project/Metis/contradiction.tptp"});

(* Quick testing of writing
val () = write num1 "../file";
*)

fun display_proof NONE = ()
    | display_proof (SOME th) =
    print ("\n" ^ Thm.proof_to_string (Thm.proof th));

fun display_proof NONE = NONE
    | display_proof (SOME th) =
    SOME (Thm.proof_to_string (Thm.proof th));

fun f (SOME t) = SOME (Thm.proof t)
  | f NONE = NONE;

fun f (SOME t) = SOME (Thm.proof t)
  | f NONE = NONE;

fun f NONE = NONE
  | f (SOME th) = SOME (Thm.proof th);

f (Metis.prove (Tptp.read{filename="/home/ba265/Project/Metis/log-example2.p"}));

val show_proof = ref true;
val show_goal = ref true;

display_proof (Metis.prove (Tptp.read{filename="/home/ba265/Project/Metis/log-example2.p"}));