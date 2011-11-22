(* Some common values useful to RCF related things *)

signature Common =
sig

(* Signal: subprocess cpu time limit exceeded *)
val sigxcpu : Posix.Signal.signal;

val no_underscores : string -> string;

val varname : string -> string;

val string_tuple : string list -> string;

datatype tv = Sat | Unsat | Unknown;

end;
