(* ========================================================================= *)
(* IMAGES                                                                    *)
(* Copyright (c) 2004 Joe Hurd, distributed under the GNU GPL version 2      *)
(* ========================================================================= *)

signature Image =
sig

datatype colour = Colour of {red : real, green : real, blue : real}

datatype pixel = Pixel of {colour : colour, opacity : real}

datatype coord = Coord of {x : int, y : int}  (* Top left is (0,0) *)

datatype image = Image of {width : int, height : int, pixels : coord -> pixel}

(* ------------------------------------------------------------------------- *)
(* Colours                                                                   *)
(* ------------------------------------------------------------------------- *)

val grey : real -> colour

val black : colour

val white : colour

val red : colour

val green : colour

val blue : colour

(* Uses sum of squares on RGB differences, normalized to be between 0 and 1 *)
val colour_diff : colour -> colour -> real

(* ------------------------------------------------------------------------- *)
(* Pixels                                                                    *)
(* ------------------------------------------------------------------------- *)

val transparent : pixel

val solid : colour -> pixel

val pixel_map : (colour -> colour) -> pixel -> pixel

val superimpose_pixels : pixel -> pixel -> pixel

(* ------------------------------------------------------------------------- *)
(* Transformations                                                           *)
(* ------------------------------------------------------------------------- *)

val calculate : image -> image

val cmap : (coord -> pixel -> pixel) -> image -> image

val map : (pixel -> pixel) -> image -> image

val crop : coord * coord -> image -> image

val superimpose : {sub : image, top_left : coord, super : image} -> image

val centre : {sub : image, super : image} -> image

val frame : pixel * int -> image -> image

val colour_screen : colour * real -> image -> image

val green_screen : image -> image

val shadow :
    {distance : real, opacity : pixel -> real, colour : colour}
    -> image -> image

(* ------------------------------------------------------------------------- *)
(* I/O                                                                       *)
(* ------------------------------------------------------------------------- *)

val from_plain_ppm : {filename : string} -> image

val to_plain_ppm :
    {filename : string, background : colour, image : image} -> unit

end
