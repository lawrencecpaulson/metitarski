(* ========================================================================= *)
(* IMAGES                                                                    *)
(* Copyright (c) 2004 Joe Hurd, distributed under the GNU GPL version 2      *)
(* ========================================================================= *)

structure Image :> Image =
struct

infix |-> ##;

open Useful;

(* ------------------------------------------------------------------------- *)
(* Helper functions                                                          *)
(* ------------------------------------------------------------------------- *)

fun normalize (p,q) =
    let
      val p = Real.abs p and q = Real.abs q
      val sum = p + q
    in
      if Real.== (sum,0.0) then (0.5,0.5)
      else let val t = p/sum in (t, 1.0 - t) end
    end;

(* ------------------------------------------------------------------------- *)
(* Image types                                                               *)
(* ------------------------------------------------------------------------- *)

datatype colour = Colour of {red : real, green : real, blue : real};

datatype pixel = Pixel of {colour : colour, opacity : real};

datatype coord = Coord of {x : int, y : int};

datatype image = Image of {width : int, height : int, pixels : coord -> pixel};

(* ------------------------------------------------------------------------- *)
(* Colours                                                                   *)
(* ------------------------------------------------------------------------- *)

fun grey z = Colour {red = z, green = z, blue = z};

val black = grey 0.0;

val white = grey 1.0;

val red = Colour {red = 1.0, green = 0.0, blue = 0.0};

val green = Colour {red = 0.0, green = 1.0, blue = 0.0};

val blue = Colour {red = 0.0, green = 0.0, blue = 1.0};

fun colour_diff colour1 colour2 =
    let
      val Colour {red = r1, green = g1, blue = b1} = colour1
      val Colour {red = r2, green = g2, blue = b2} = colour2
      val rd = r2 - r1 and gd = g2 - g1 and bd = b2 - b1
    in
      Math.sqrt ((rd * rd + gd * gd + bd * bd) / 3.0)
    end;

(* ------------------------------------------------------------------------- *)
(* Pixels                                                                    *)
(* ------------------------------------------------------------------------- *)

val transparent = Pixel {colour = black, opacity = 0.0};

fun solid c = Pixel {colour = c, opacity = 1.0};

fun pixel_map f (Pixel {colour = c, opacity = z}) =
    Pixel {colour = f c, opacity = z};

fun superimpose_pixels super_p sub_p =
    let
      val Pixel {colour = sub_c, opacity = sub_z} = sub_p
      val Colour {red = sub_r, green = sub_g, blue = sub_b} = sub_c
      val Pixel {colour = super_c, opacity = super_z} = super_p
      val Colour {red = super_r, green = super_g, blue = super_b} = super_c
      val sub_z' = (1.0 - super_z) * sub_z
      val z = super_z + sub_z'
      val (t,t') = normalize (super_z,sub_z')
      val r = t * super_r + t' * sub_r
      val g = t * super_g + t' * sub_g
      val b = t * super_b + t' * sub_b
      val c = Colour {red = r, green = g, blue = b}
    in
      Pixel {colour = c, opacity = z}
    end;

(* ------------------------------------------------------------------------- *)
(* Transformations                                                           *)
(* ------------------------------------------------------------------------- *)

fun calculate image =
    let
      val Image {width,height,pixels} = image
      fun f (y,x) = pixels (Coord {x = x, y = y})
      val a = Array2.tabulate Array2.RowMajor (height,width,f)
      fun pixels (Coord {x,y}) = Array2.sub (a,y,x)
    in
      Image {width = width, height = height, pixels = pixels}
    end;

fun cmap f (Image {width = w, height = h, pixels = p}) =
    Image {width = w, height = h, pixels = S f p};

fun map f = cmap (K f);

fun crop (top_left,bottom_right) image =
    let
      val Coord {x = x1, y = y1} = top_left
      val Coord {x = x2, y = y2} = bottom_right
      val Image {width,height,pixels} = image
      val w = x2 - x1
      val h = y2 - y1
      fun p (Coord {x,y}) = pixels (Coord {x = x + x1, y = y + y1})
    in
      Image {width = w, height = h, pixels = p}
    end;

fun superimpose {sub,top_left,super} =
    let
      val Image {width = w, height = h, pixels = super_pixels} = super
      val Coord {x = left, y = top} = top_left
      fun in_super (Coord {x,y}) =
          left <= x andalso top <= y andalso x - left < w andalso y - top < h
      val Image {width, height, pixels = sub_pixels} = sub
      fun pixels v =
          let
            val sub_p = sub_pixels v
          in
            if not (in_super v) then sub_p
            else
              let
                val Coord {x,y} = v
                val super_p = super_pixels (Coord {x = x - left, y = y - top})
              in
                superimpose_pixels super_p sub_p
              end
          end
    in
      Image {width = width, height = height, pixels = pixels}
    end;

fun centre {sub,super} =
    let
      val Image {width = super_w, height = super_h, pixels = _} = super
      val Image {width, height, pixels = _} = sub
      val left = (width - super_w) div 2
      val top = (height - super_h) div 2
      val top_left = Coord {x = left, y = top}
    in
      superimpose {sub = sub, top_left = top_left, super = super}
    end;

fun frame (border_pixel,border) image =
    let
      val Image {width = w, height = h, pixels = p} = image
      fun pixels v =
          let
            val Coord {x,y} = v
          in
            if x < border orelse w + border <= x orelse
               y < border orelse h + border <= y
            then border_pixel
            else p (Coord {x = x - border, y = y - border})
          end
      val width = w + 2 * border
      val height = h + 2 * border
    in
      Image {width = width, height = height, pixels = pixels}
    end;

fun colour_screen (colour',threshold) =
    let
      fun pred (Pixel {colour,...}) = colour_diff colour' colour < threshold
      fun screen p = if pred p then transparent else p
    in
      map screen
    end;

val green_screen = colour_screen (green,0.01);

fun shadow {distance, opacity = opacity_score, colour} image =
    let
      val d = Real.floor (distance + 0.5 * Math.sqrt 2.0)

      val Image {width,height,pixels} = image

      fun calc_opacity (x1,y1) (x,y) =
          let
            fun within (x2,y2) =
                let
                  val xd = x2 - x1 and yd = y2 - y1
                  val d = Math.sqrt (xd * xd + yd * yd)
                in
                  if d < distance then 1.0
                  else if distance + 1.0 < d then 0.0
                  else d - distance
                end

            val xa = Real.fromInt x - 0.5 and ya = Real.fromInt y - 0.5
            val xb = xa + 1.0 and yb = ya + 1.0
            val score = opacity_score (pixels (Coord {x = x, y = y}))
          in
            score * (within (xa,ya) + within (xa,yb) +
                     within (xb,ya) + within (xb,yb)) / 4.0
          end

      fun max_opacity v =
          let
            val Pixel {opacity,...} = pixels v
            val Coord {x,y} = v
            val xcoords = interval (x - d) (2 * d + 1)
            and ycoords = interval (y - d) (2 * d + 1)
            fun filt (x',y') =
                0 <= x' andalso x' < width andalso 0 <= y'
                andalso y' < height andalso (x <> x' orelse y <> y')
            val coords = List.filter filt (cart xcoords ycoords)
            val x_y = (Real.fromInt x, Real.fromInt y)
          in
            if Real.== (opacity,1.0) then 1.0
            else foldl (fn (x_y',m) => Real.max (m, calc_opacity x_y x_y'))
                       opacity coords
          end

      fun p v = Pixel {colour = colour, opacity = max_opacity v}
    in
      Image {width = width, height = height, pixels = p}
    end;

(* ------------------------------------------------------------------------- *)
(* I/O                                                                       *)
(* ------------------------------------------------------------------------- *)

local
  open Parser;

  infixr 9 >>++
  infixr 8 ++
  infixr 7 >>
  infixr 6 ||

  fun strip_comments s =
      case hd_tl (String.fields (equal #"#") s) of (_,[]) => s | (s,_) => s;

  val char_parser = any >> (explode o strip_comments);

  datatype tok = Alpha of char | Num of int;

  fun dest_num (Num x) = x | dest_num _ = raise Error "Image.dest_num";

  val is_num = can dest_num;

  val tok_parser = 
      (atleastone (some digit) >> (Num o string_to_int o implode))
      || (some alpha >> Alpha)
      || (any >> (fn c => raise Error ("bad char '" ^ str c ^ "'")));

  val token_parser = (many (some space) ++ tok_parser) >> snd;

  val tokens_parser =
      (token_parser >> sing)
      || atleastone (some space) >> (K []);

  val num_parser = some is_num >> dest_num;

  val header_parser =
      ((exact (Alpha #"P") ++ exact (Num 3))
       ++ num_parser ++ num_parser ++ num_parser)
      >> (fn (_,(w,(h,m))) => {width = w, height = h, maxval = m});

  fun pixel_parser maxval =
      let
        fun scale x =
            if x < 0 then raise Error "pixel_parser: negative value"
            else if maxval < x then raise Error "pixel_parser: value too big"
            else Real.fromInt x / Real.fromInt maxval
      in
        (num_parser ++ num_parser ++ num_parser)
        >> (fn (r,(g,b)) =>
            Colour {red = scale r, green = scale g, blue = scale b})
      end;

  fun mk_image width height pixel_stream =
      let
        val array = Array2.array (height,width,black)
        fun pixels (Coord {x,y}) = solid (Array2.sub (array,y,x))
        fun populate (c,(x,y)) =
            let
              val () = assert (y <> height) (Error "too many pixels")
              val () = Array2.update (array,y,x,c)
              val (x,y) = if x = width - 1 then (0, y + 1) else (x + 1, y)
            in
              (x,y)
            end
        val (x,y) = Stream.foldl populate (0,0) pixel_stream
        val () = assert (y = height) (Error "not enough pixels")
      in
        Image {width = width, height = height, pixels = pixels}
      end;
in
  fun from_plain_ppm filename =
      let
        val lines = Stream.from_textfile filename
        val chars = everything char_parser lines
        val toks = everything tokens_parser chars
        val ({width,height,maxval},toks) = header_parser toks
        val pixels = everything (pixel_parser maxval >> sing) toks
        val image = mk_image width height pixels
      in
        image
      end
      handle Noparse => raise Error "parse error"
      handle Error err => raise Error ("Image.from_plain_ppm: " ^ err)
end;

fun to_plain_ppm {filename,background,image} =
    let
      val MAX_VALUE = 255

      val Image {width,height,pixels} = image

      val background_pixel = solid background

      fun pixel_colour (x,y) =
          let
            val p = pixels (Coord {x = x, y = y})
            val Pixel {colour,...} = superimpose_pixels p background_pixel
          in
            colour
          end

      fun output_pixels (x,y) () =
          if y = height then Stream.NIL
          else if x = width then output_pixels (0, y + 1) ()
          else
            let
              fun f x = int_to_string (Real.round (x * Real.fromInt MAX_VALUE))
              val Colour {red = r, blue = b, green = g} = pixel_colour (x,y)
              val line = f r ^ " " ^ f g ^ " " ^ f b ^ "\n"
            in
              Stream.cons line (output_pixels (x + 1, y))
            end
    in
      Stream.to_textfile {filename = filename}
      (Stream.cons
       ("P3\n" ^
        int_to_string width ^ " " ^
        int_to_string height ^ " " ^
        int_to_string MAX_VALUE ^ "\n")
       (output_pixels (0,0)))
    end;

end
