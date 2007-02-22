(* ========================================================================= *)
(* PROCESSING COMMAND LINE OPTIONS                                           *)
(* Copyright (c) 2003-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

signature Options =
sig

(* ------------------------------------------------------------------------- *)
(* One command line option: names, arguments, description and a processor    *)
(* ------------------------------------------------------------------------- *)

type proc = string * string list -> unit

type ('a,'x) proc_con = ('x -> proc) -> ('a -> 'x) -> proc

type opt = {switches : string list, arguments : string list,
            description : string, processor : proc}

(* ------------------------------------------------------------------------- *)
(* Option processors may raise an Optionexit exception                       *)
(* ------------------------------------------------------------------------- *)

type optionexit = {message : string option, usage : bool, success : bool}

exception Optionexit of optionexit

(* ------------------------------------------------------------------------- *)
(* Constructing option processors                                            *)
(* ------------------------------------------------------------------------- *)

val begin_proc : (string,'x) proc_con

val end_proc : unit -> proc

val string_proc : (string,'x) proc_con

val int_proc : int option * int option -> (int,'x) proc_con

val real_proc : real option * real option -> (real,'x) proc_con

val enum_proc : string list -> (string,'x) proc_con

val option_proc : string * ('a,'x) proc_con -> ('a option,'x) proc_con

(* ------------------------------------------------------------------------- *)
(* Basic options useful for all programs                                     *)
(* ------------------------------------------------------------------------- *)

val basic_options : opt list

(* ------------------------------------------------------------------------- *)
(* All the command line options of a program                                 *)
(* ------------------------------------------------------------------------- *)

type allopts = {name : string, version : string, header : string,
                footer : string, options : opt list}

(* ------------------------------------------------------------------------- *)
(* Usage information                                                         *)
(* ------------------------------------------------------------------------- *)

val version_information : allopts -> string

val usage_information : allopts -> string

(* ------------------------------------------------------------------------- *)
(* Exit the program gracefully                                               *)
(* ------------------------------------------------------------------------- *)

val exit : allopts -> optionexit -> 'a

val succeed : allopts -> 'a

val fail : allopts -> string -> 'a

val usage : allopts -> string -> 'a

val version : allopts -> 'a

(* ------------------------------------------------------------------------- *)
(* Process the command line options passed to the program                    *)
(* ------------------------------------------------------------------------- *)

val process_options : allopts -> string list -> string list * string list

end
