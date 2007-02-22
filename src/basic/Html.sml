(* ========================================================================= *)
(* GENERATING HTML                                                           *)
(* Copyright (c) 2005 Joe Hurd, distributed under the GNU GPL version 2      *)
(* ========================================================================= *)

structure Html :> Html =
struct

open Useful;

infix |->

(* ------------------------------------------------------------------------- *)
(* Constants                                                                 *)
(* ------------------------------------------------------------------------- *)

val DOCTYPE =
  "<!DOCTYPE HTML PUBLIC \"-//W3C//DTD HTML 4.01 Transitional//EN\"\n" ^
  "                      \"http://www.w3.org/TR/html401/loose.dtd\">\n";

(* ------------------------------------------------------------------------- *)
(* Helper functions                                                          *)
(* ------------------------------------------------------------------------- *)

fun list_size _ [] = 0
  | list_size x_size (x :: xs) = x_size x + list_size x_size xs;

(* ------------------------------------------------------------------------- *)
(* Attributes                                                                *)
(* ------------------------------------------------------------------------- *)

datatype attr = Attr of {name : string, value : string}

fun attr name value = Attr {name = name, value = value};

fun attr_to_maplet (Attr {name,value}) = name |-> value;

val pp_attr = pp_map attr_to_maplet (pp_maplet pp_string pp_string);

(* ------------------------------------------------------------------------- *)
(* Tags                                                                      *)
(* ------------------------------------------------------------------------- *)

datatype 'a tag = Tag of attr list * 'a

fun atag attrs x = Tag (attrs,x);

fun tag_size x_size (Tag (_,x)) = x_size x;

(* ------------------------------------------------------------------------- *)
(* A simple HTML grammar                                                     *)
(* ------------------------------------------------------------------------- *)

datatype html = Html of head tag * body tag
and head = Head of title tag * meta tag list
and title = Title of string
and meta = Meta
and body = Body of element list
and element =
    Raw of string
  | Elt of elt tag
and elt =
    H1 of element list
  | H2 of element list
  | H3 of element list
  | H4 of element list
  | Table of row tag list
  | Href of string * element list
  | Big of element list
  | Small of element list
  | Font of element list
  | Strong of element list
  | Em of element list
  | Img
  | Para
  | Break
  | Hr
and row = Row of entry tag list
and entry = Entry of element list;

fun html_size (Html (head,body)) =
    1 + tag_size head_size head + tag_size body_size body
and head_size (Head (title,metas)) =
    1 + tag_size title_size title + list_size (tag_size meta_size) metas
and title_size (Title _) = 1
and meta_size Meta = 1
and body_size (Body elements) = 1 + list_size element_size elements
and element_size (Raw _) = 1
  | element_size (Elt elt) = 1 + tag_size elt_size elt
and elt_size (H1 elements) = 1 + list_size element_size elements
  | elt_size (H2 elements) = 1 + list_size element_size elements
  | elt_size (H3 elements) = 1 + list_size element_size elements
  | elt_size (H4 elements) = 1 + list_size element_size elements
  | elt_size (Table rows) = 1 + list_size (tag_size row_size) rows
  | elt_size (Href (_,elements)) = 1 + list_size element_size elements
  | elt_size (Big elements) = 1 + list_size element_size elements
  | elt_size (Small elements) = 1 + list_size element_size elements
  | elt_size (Font elements) = 1 + list_size element_size elements
  | elt_size (Strong elements) = 1 + list_size element_size elements
  | elt_size (Em elements) = 1 + list_size element_size elements
  | elt_size Img = 1
  | elt_size Para = 1
  | elt_size Break = 1
  | elt_size Hr = 1
and row_size (Row entries) = 1 + list_size (tag_size entry_size) entries
and entry_size (Entry elements) = 1 + list_size element_size elements;

fun pp_size x_size =
    pp_map (fn x => "<" ^ int_to_string (x_size x) ^ ">") pp_string;

val pp_html = pp_size html_size;
val pp_head = pp_size head_size;
val pp_title = pp_size title_size;
val pp_meta = pp_size meta_size;
val pp_body = pp_size body_size;
val pp_element = pp_size element_size;
val pp_elt = pp_size elt_size;
val pp_row = pp_size row_size;
val pp_entry = pp_size entry_size;

(* ------------------------------------------------------------------------- *)
(* Generating HTML tags                                                      *)
(* ------------------------------------------------------------------------- *)

fun ahtml attrs head body = atag attrs (Html (head,body));
val html = ahtml [];

fun ahead attrs title metas = atag attrs (Head (title,metas));
val head = ahead [];

fun atitle attrs title = atag attrs (Title title);
val title = atitle [];

fun ameta attrs = atag attrs Meta;
val meta = ameta [];

fun abody attrs elements = atag attrs (Body elements);
val body = abody [];

fun ah1 attrs elements = Elt (atag attrs (H1 elements));
val h1 = ah1 [];

fun ah2 attrs elements = Elt (atag attrs (H2 elements));
val h2 = ah2 [];

fun ah3 attrs elements = Elt (atag attrs (H3 elements));
val h3 = ah3 [];

fun ah4 attrs elements = Elt (atag attrs (H4 elements));
val h4 = ah4 [];

fun atable attrs rows = Elt (atag attrs (Table rows));
val table = atable [];
val tight_table = atable [attr "cellpadding" "0", attr "cellspacing" "0"];
                          
fun ahref attrs link elements = Elt (atag attrs (Href (link,elements)));
val href = ahref [];

fun abig attrs elements = Elt (atag attrs (Big elements));
val big = abig [];

fun asmall attrs elements = Elt (atag attrs (Small elements));
val small = asmall [];

fun afont attrs elements = Elt (atag attrs (Font elements));
val font = afont [];
fun colour colour = afont [attr "color" colour];

fun astrong attrs elements = Elt (atag attrs (Strong elements));
val strong = astrong [];

fun aem attrs elements = Elt (atag attrs (Em elements));
val em = aem [];

fun aimg attrs = Elt (atag attrs Img);
val img = aimg [];

fun apara attrs = Elt (atag attrs Para);
val para = apara [];

fun abreak attrs = Elt (atag attrs Break);
val break = abreak [];

fun ahr attrs = Elt (atag attrs Hr);
val hr = ahr [];

fun arow attrs entries = atag attrs (Row entries);
val row = arow [];

fun aentry attrs elts = atag attrs (Entry elts);
val entry = aentry [];

(* ------------------------------------------------------------------------- *)
(* Printing HTML pages                                                       *)
(* ------------------------------------------------------------------------- *)

fun info_html (Html _) =
    {name = "html", nullary = false, attrs = [], spaces = true};

fun info_head (Head _) =
    {name = "head", nullary = false, attrs = [], spaces = true};

fun info_title (Title _) =
    {name = "title", nullary = false, attrs = [], spaces = false};

fun info_meta Meta =
    {name = "meta", nullary = true, attrs = [], spaces = false};

fun info_body (Body _) =
    {name = "body", nullary = false, attrs = [], spaces = false};

fun info_elt (H1 _) =
    {name = "h1", nullary = false, attrs = [], spaces = false}
  | info_elt (H2 _) =
    {name = "h2", nullary = false, attrs = [], spaces = false}
  | info_elt (H3 _) =
    {name = "h3", nullary = false, attrs = [], spaces = false}
  | info_elt (H4 _) =
    {name = "h4", nullary = false, attrs = [], spaces = false}
  | info_elt (Table _) =
    {name = "table", nullary = false, attrs = [], spaces = true}
  | info_elt (Href (link,_)) =
    {name = "a", nullary = false, attrs = [Attr {name = "href", value = link}],
     spaces = false}
  | info_elt (Big _) =
    {name = "big", nullary = false, attrs = [], spaces = false}
  | info_elt (Small _) =
    {name = "small", nullary = false, attrs = [], spaces = false}
  | info_elt (Font _) =
    {name = "font", nullary = false, attrs = [], spaces = false}
  | info_elt (Strong _) =
    {name = "strong", nullary = false, attrs = [], spaces = false}
  | info_elt (Em _) =
    {name = "em", nullary = false, attrs = [], spaces = false}
  | info_elt Img =
    {name = "img", nullary = true, attrs = [], spaces = false}
  | info_elt Para =
    {name = "p", nullary = true, attrs = [], spaces = false}
  | info_elt Break =
    {name = "br", nullary = true, attrs = [], spaces = false}
  | info_elt Hr =
    {name = "hr", nullary = true, attrs = [], spaces = false};

fun info_row (Row _) =
    {name = "tr", nullary = false, attrs = [], spaces = true};

fun info_entry (Entry _) =
    {name = "td", nullary = false, attrs = [], spaces = false};

local
  fun attr_to_string (Attr {name,value}) = name ^ "=\"" ^ value ^ "\"";

  val attrs_to_string = foldl (fn (x,y) => y ^ " " ^ attr_to_string x) "";

  fun out_raw s = Stream.sing s;

  type state = {depth : int, spaces : bool};

  val init_state = {depth = 0, spaces = true};

  fun out_id s (_ : state) = s;

  fun out_string s (_ : state) = out_raw s;

  fun out_newline ({spaces = false, ...} : state) = Stream.NIL
    | out_newline {depth, spaces = true} = out_raw ("\n" ^ nchars #" " depth);

  fun out_list _ [] (_ : state) = Stream.NIL
    | out_list out_x (x :: xs) state =
      let
        fun f x () = out_x x state
        fun g x = Stream.append (out_newline state) (f x)
        fun h () = (Stream.flatten o Stream.map g) (Stream.from_list xs)
      in
        Stream.append (f x ()) h
      end;

  fun out_tag info_x out_x (Tag (attrs,x)) (state : state) =
      let
        val {depth,...} = state
        val {name, nullary, attrs = attrs', spaces} = info_x x
        val attrs = attrs @ attrs'
        val tag_begin = out_raw ("<" ^ name ^ attrs_to_string attrs ^ ">")
      in
        if nullary then tag_begin
        else
          let
            val tag_end = out_raw ("</" ^ name ^ ">")
            val depth = if spaces then depth + 1 else depth
            val state = {depth = depth, spaces = spaces}
            val tag_body = out_x x state
          in
            out_list out_id [tag_begin, tag_body, tag_end] state
          end
      end;

  fun out_tags info_x out_x = out_list (out_tag info_x out_x);

  fun out_html (Html (head,body)) state =
      Stream.append
        (out_tag info_head out_head head state)
        (K (out_tag info_body out_body body state))
  and out_head (Head (title,metas)) state =
      Stream.append
        (out_tag info_title out_title title state)
        (K (out_tags info_meta out_meta metas state))
  and out_title (Title title) _ = out_raw title
  and out_meta _ _ = raise Bug "out_meta"
  and out_body (Body elements) state = out_elements elements state
  and out_element (Raw raw) _ = out_raw raw
    | out_element (Elt elt) state = out_tag info_elt out_elt elt state
  and out_elements elements state = out_list out_element elements state
  and out_elt (H1 elements) state = out_elements elements state
    | out_elt (H2 elements) state = out_elements elements state
    | out_elt (H3 elements) state = out_elements elements state
    | out_elt (H4 elements) state = out_elements elements state
    | out_elt (Table rows) state = out_tags info_row out_row rows state
    | out_elt (Href (_,elements)) state = out_elements elements state
    | out_elt (Big elements) state = out_elements elements state
    | out_elt (Small elements) state = out_elements elements state
    | out_elt (Font elements) state = out_elements elements state
    | out_elt (Strong elements) state = out_elements elements state
    | out_elt (Em elements) state = out_elements elements state
    | out_elt _ _ = raise Bug "out_elt"
  and out_row (Row entries) state = out_tags info_entry out_entry entries state
  and out_entry (Entry elements) state = out_elements elements state;
in
  fun html_to_stream html =
      Stream.cons DOCTYPE (K (out_tag info_html out_html html init_state));
end;

end
