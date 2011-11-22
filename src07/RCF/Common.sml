(* Some common values useful to RCF related things *)

structure Common : Common =
struct

(* Signal: subprocess cpu time limit exceeded *)
val sigxcpu = Posix.Signal.fromWord (SysWord.fromInt 24);

val no_underscores = String.translate (fn c => if c = #"_" then "" else str c);

fun varname x = "V" ^ no_underscores (Name.toString x);

(* ------------------------------------------------------------------------- *)
(* Variable list.                                                            *)
(* ------------------------------------------------------------------------- *)

fun string_tuple [] = "()"
  | string_tuple ss = "(" ^ String.concatWith "," ss ^ ")";

datatype tv = Sat | Unsat | Unknown;

end;
