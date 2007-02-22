(* ========================================================================= *)
(* GENERATING HTML                                                           *)
(* Copyright (c) 2005 Joe Hurd, distributed under the GNU GPL version 2      *)
(* ========================================================================= *)

signature Html =
sig

(* ------------------------------------------------------------------------- *)
(* Constants                                                                 *)
(* ------------------------------------------------------------------------- *)

val DOCTYPE : string

(* ------------------------------------------------------------------------- *)
(* Attributes                                                                *)
(* ------------------------------------------------------------------------- *)

datatype attr = Attr of {name : string, value : string}

val attr : string -> string -> attr

val pp_attr : attr Useful.pp

(* ------------------------------------------------------------------------- *)
(* Tags                                                                      *)
(* ------------------------------------------------------------------------- *)

datatype 'a tag = Tag of attr list * 'a

val atag : attr list -> 'a -> 'a tag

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
and entry = Entry of element list

val pp_html : html Useful.pp
val pp_head : head Useful.pp
val pp_title : title Useful.pp
val pp_meta : meta Useful.pp
val pp_body : body Useful.pp
val pp_element : element Useful.pp
val pp_elt : elt Useful.pp
val pp_row : row Useful.pp
val pp_entry : entry Useful.pp

(* ------------------------------------------------------------------------- *)
(* Generating HTML tags                                                      *)
(* ------------------------------------------------------------------------- *)

val ahtml : attr list -> head tag -> body tag -> html tag
val html : head tag -> body tag -> html tag

val ahead : attr list -> title tag -> meta tag list -> head tag
val head : title tag -> meta tag list -> head tag

val atitle : attr list -> string -> title tag
val title : string -> title tag

val ameta : attr list -> meta tag
val meta : meta tag

val abody : attr list -> element list -> body tag
val body : element list -> body tag

val ah1 : attr list -> element list -> element
val h1 : element list -> element

val ah2 : attr list -> element list -> element
val h2 : element list -> element

val ah3 : attr list -> element list -> element
val h3 : element list -> element

val ah4 : attr list -> element list -> element
val h4 : element list -> element

val atable : attr list -> row tag list -> element
val table : row tag list -> element
val tight_table : row tag list -> element

val ahref : attr list -> string -> element list -> element
val href : string -> element list -> element

val abig : attr list -> element list -> element
val big : element list -> element

val asmall : attr list -> element list -> element
val small : element list -> element

val afont : attr list -> element list -> element
val font : element list -> element
val colour : string -> element list -> element

val astrong : attr list -> element list -> element
val strong : element list -> element

val aem : attr list -> element list -> element
val em : element list -> element

val aimg : attr list -> element
val img : element

val apara : attr list -> element
val para : element

val abreak : attr list -> element
val break : element

val ahr : attr list -> element
val hr : element

val arow : attr list -> entry tag list -> row tag
val row : entry tag list -> row tag

val aentry : attr list -> element list -> entry tag
val entry : element list -> entry tag

(* ------------------------------------------------------------------------- *)
(* Printing HTML pages                                                       *)
(* ------------------------------------------------------------------------- *)

val html_to_stream : html tag -> string Stream.stream

end
