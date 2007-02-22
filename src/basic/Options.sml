(* ========================================================================= *)
(* PROCESSING COMMAND LINE OPTIONS                                           *)
(* Copyright (c) 2003-2004 Joe Hurd, distributed under the GNU GPL version 2 *)
(* ========================================================================= *)

structure Options :> Options =
struct

infix ##

open Useful;

(* ------------------------------------------------------------------------- *)
(* One command line option: names, arguments, description and a processor    *)
(* ------------------------------------------------------------------------- *)

type proc = string * string list -> unit;

type ('a,'x) proc_con = ('x -> proc) -> ('a -> 'x) -> proc;

type opt = {switches : string list, arguments : string list,
            description : string, processor : proc};

(* ------------------------------------------------------------------------- *)
(* Option processors may raise an Optionexit exception                       *)
(* ------------------------------------------------------------------------- *)

type optionexit = {message : string option, usage : bool, success : bool};

exception Optionexit of optionexit;

(* ------------------------------------------------------------------------- *)
(* Wrappers for option processors                                            *)
(* ------------------------------------------------------------------------- *)

fun begin_proc f p (s : string, l : string list) : unit = f (p s) (s,l);

fun end_proc () (_ : string, [] : string list) = ()
  | end_proc _ (_, _ :: _) = raise Bug "end_proc";

fun string_proc _ _ (_ : string, []) = raise Bug "string_proc"
  | string_proc f p (s, (h : string) :: t) : unit = f (p h) (s,t);

local
  fun range NONE NONE = "Z"
    | range (SOME i) NONE = "{n IN Z | " ^ int_to_string i ^ " <= n}"
    | range NONE (SOME j) = "{n IN Z | n <= " ^ int_to_string j ^ "}"
    | range (SOME i) (SOME j) =
    "{n IN Z | " ^ int_to_string i ^ " <= n <= " ^ int_to_string j ^ "}";
  fun o_leq (SOME x) (SOME y) = x <= y | o_leq _ _ = true;
  fun arg_to_int arg omin omax x =
    (case Int.fromString x of
       SOME i =>
       if o_leq omin (SOME i) andalso o_leq (SOME i) omax then i else
         raise Optionexit
           {success = false, usage = false, message =
            SOME (arg ^ " option needs an integer argument in the range "
                  ^ range omin omax ^ " (not " ^ x ^ ")")}
     | NONE =>
       raise Optionexit
         {success = false, usage = false, message =
          SOME (arg ^ " option needs an integer argument (not \"" ^ x ^ "\")")})
    handle Overflow =>
       raise Optionexit
         {success = false, usage = false, message =
          SOME (arg ^ " option suffered integer overflow on argument " ^ x)};
in
  fun int_proc _ _ _ (_,[]) = raise Bug "int_proc"
    | int_proc (omin,omax) f p (s:string, h :: (t : string list)) : unit =
      f (p (arg_to_int s omin omax h)) (s,t);
end;

local
  fun range NONE NONE = "R"
    | range (SOME i) NONE = "{n IN R | " ^ real_to_string i ^ " <= n}"
    | range NONE (SOME j) = "{n IN R | n <= " ^ real_to_string j ^ "}"
    | range (SOME i) (SOME j) =
    "{n IN R | " ^ real_to_string i ^ " <= n <= " ^ real_to_string j ^ "}";
  fun o_leq (SOME (x:real)) (SOME y) = x <= y | o_leq _ _ = true;
  fun arg_to_real arg omin omax x =
    (case Real.fromString x of
       SOME i =>
       if o_leq omin (SOME i) andalso o_leq (SOME i) omax then i else
         raise Optionexit
           {success = false, usage = false, message =
            SOME (arg ^ " option needs an real argument in the range "
                  ^ range omin omax ^ " (not " ^ x ^ ")")}
     | NONE =>
       raise Optionexit
         {success = false, usage = false, message =
          SOME (arg ^ " option needs an real argument (not \"" ^ x ^ "\")")})
in
  fun real_proc _ _ _ (_,[]) = raise Bug "real_proc"
    | real_proc (omin,omax) f p (s:string, h :: (t : string list)) : unit =
      f (p (arg_to_real s omin omax h)) (s,t);
end;

fun enum_proc _ _ _ (_,[]) = raise Bug "enum_proc"
  | enum_proc (choices : string list) f p (s : string, h :: t) : unit =
    if mem h choices then f (p h) (s,t) else
      raise Optionexit
        {success = false, usage = false,
         message = SOME ("follow parameter " ^ s ^ " with one of {" ^
                         join "," choices ^ "}, not \"" ^ h ^ "\"")};

fun option_proc _ _ _ (_,[]) = raise Bug "option_proc"
  | option_proc (x : string, p) f q (s : string, l as h :: t) : unit =
    if h = x then f (q NONE) (s,t) else p f (q o SOME) (s,l);

(* ------------------------------------------------------------------------- *)
(* Basic options useful for all programs                                     *)
(* ------------------------------------------------------------------------- *)

val basic_options : opt list =
  [{switches = ["--"], arguments = [],
    description = "no more options",
    processor = fn _ => raise Fail "basic_options: --"},
   {switches = ["--verbose"], arguments = ["0..10"],
    description = "the degree of verbosity",
    processor = int_proc (SOME 0, SOME 10) end_proc
                (fn i => trace_level := i)},
   {switches = ["--secret"], arguments = [],
    description = "process then hide the next option",
    processor = fn _ => raise Fail "basic_options: --secret"},
   {switches = ["-?","-h","--help"], arguments = [],
    description = "display all options and exit",
    processor = fn _ => raise Optionexit
    {message = SOME "displaying all options", usage = true, success = true}},
   {switches = ["-v", "--version"], arguments = [],
    description = "display version information",
    processor = fn _ => raise Fail "basic_options: -v, --version"}];

(* ------------------------------------------------------------------------- *)
(* All the command line options of a program                                 *)
(* ------------------------------------------------------------------------- *)

type allopts = {name : string, version : string, header : string,
                footer : string, options : opt list};

(* ------------------------------------------------------------------------- *)
(* Usage information                                                         *)
(* ------------------------------------------------------------------------- *)

fun version_information ({version, ...} : allopts) = version;

fun usage_information ({name,version,header,footer,options} : allopts) =
  let
    fun filt ["--verbose"] = false | filt ["--secret"] = false | filt _ = true
    fun list_opts {switches = n, arguments = r, description = s, processor = _} = (*LCP*)
      let
        fun indent (s, "" :: l) = indent (s ^ "  ", l) | indent x = x
        val (res,n) = indent ("  ",n)
        val res = res ^ join ", " n
        val res = foldl (fn (x,y) => y ^ " " ^ x) res r
      in
        [res ^ " ...", " " ^ s]
      end
    val options = List.filter (filt o #switches) options
    val table = align_table {left = true, pad = #"."} (map list_opts options)
  in
    header ^ join "\n" table ^ "\n" ^ footer
  end;

(* ------------------------------------------------------------------------- *)
(* Exit the program gracefully                                               *)
(* ------------------------------------------------------------------------- *)

fun exit (allopts : allopts) (optexit : optionexit) =
  let
    val {name, options, ...} = allopts
    val {message, usage, success} = optexit
    fun err s = TextIO.output (TextIO.stdErr, s)
  in
    case message of NONE => () | SOME m => err (name ^ ": " ^ m ^ "\n");
    if usage then err (usage_information allopts) else ();
    OS.Process.exit (if success then OS.Process.success else OS.Process.failure)
  end;

fun succeed allopts =
    exit allopts {message = NONE, usage = false, success = true};

fun fail allopts mesg =
    exit allopts {message = SOME mesg, usage = false, success = false};

fun usage allopts mesg =
    exit allopts {message = SOME mesg, usage = true, success = false};

fun version allopts =
    (print (version_information allopts);
     exit allopts {message = NONE, usage = false, success = true});

(* ------------------------------------------------------------------------- *)
(* Process the command line options passed to the program                    *)
(* ------------------------------------------------------------------------- *)

fun process_options (allopts : allopts) =
  let
    fun find_option x =
      case List.find (fn {switches = n, ...} => mem x n) (#options allopts) of
        NONE => raise Optionexit
                        {message = SOME ("unknown switch \"" ^ x ^ "\""),
                         usage = true, success = false}
      | SOME {arguments = r, processor = f, ...} => (r,f)

    fun get_args x r xs =
      let
        fun f 1 = "a following argument"
          | f m = int_to_string m ^ " following arguments"
        val m = length r
        val () =
          if m <= length xs then () else
            raise Optionexit
              {usage = false, success = false, message = SOME
               (x ^ " option needs " ^ f m ^ ": " ^ join " " r)}
      in
        divide xs m
      end

    fun process [] = ([], [])
      | process ("--" :: xs) = ([("--",[])], xs)
      | process ("--secret" :: xs) = (tl ## I) (process xs)
      | process ("-v" :: _) = version allopts
      | process ("--version" :: _) = version allopts
      | process (x :: xs) =
      if x = "" orelse x = "-" orelse hd (explode x) <> #"-" then ([], x :: xs)
      else
        let
          val (r,f) = find_option x
          val (ys,xs) = get_args x r xs
          val () = f (x,ys)
        in
          (cons (x,ys) ## I) (process xs)
        end
  in
    fn l =>
    let
      val (a,b) = process l
      val a = foldl (fn ((x,xs),ys) => x :: xs @ ys) [] (rev a)
    in
      (a,b)
    end
    handle Optionexit x => exit allopts x
  end;

end
