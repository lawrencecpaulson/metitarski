use"arith_flags.sml";

type ratio = { numerator : IntInf.int ref, 
               denominator : IntInf.int ref , 
               normalized : bool ref}

fun compare_int bi1 bi2 = 
  if bi1 = bi2 then 0
  else if bi1 < bi2 then ~1
  else 1;

fun compare_intinf bi1 bi2 = 
  if bi1 = bi2 then 0
  else if IntInf.< (bi1,bi2) then ~1
  else 1;

fun power_base_int base i = 
    if i<0 then failwith "power_base_int : negative exp."
    else if i = 0 then IntInf.fromInt 1 
    else funpow i (fn x => IntInf.* (x, base)) (IntInf.fromInt 1);

(* base_power_int compute bi*base^n *)

fun base_power_int base n bi =
  case Int.sign n of
    0 => bi 
  | ~1 => if base = 0 
          then failwith "base_power_int: invalid base"
          else let val nat = power_base_int base (~n) 
               in if IntInf.> (nat, bi)
                  then failwith "base_power_int: invalid arguments"
                  else 
                      if IntInf.mod(bi, nat) = 0
                      then IntInf.div(bi, nat) 
                      else failwith "base_power_int: invalid arguments"
               end
  | _ => bi * (power_base_int base n);

(* calculates a^n for n>=0 *)
fun power_int_positive_int a n = 
    case (Int.sign n) of
        0 => 1
      |(~1) => invalid_arg "power_int_positive_int"
      |_ => if a=0 then 0 
            else 
                let val atn = power_base_int (abs a) n
                in if a > 0 then atn
                   else ~ atn
                end;

(* Starting with rational numbers *)
fun failwith_zero name = 
    let 
	val s = "infinite or undefined rational number" 
    in
	failwith (if String.size name = 0 then s else name ^ " " ^ s)
    end;
    

fun numerator_ratio ({numerator,denominator,normalized}:ratio) = !numerator;
fun denominator_ratio 
	({numerator,denominator,normalized}:ratio) = !denominator;
fun normalized_ratio 
	({numerator,denominator,normalized}:ratio) = !normalized;

fun null_denominator r = denominator_ratio r = 0;


fun verify_null_denominator r = 
  if null_denominator r
     then (if !error_when_null_denominator_flag
           then (failwith_zero "")
           else true)
     else false;

fun sign_ratio (r:ratio) = IntInf.sign (numerator_ratio r);

(* Physical normalization of rational numbers *)
(* 1/0, 0/0 and -1/0 are the normalized forms for n/0 numbers *)
fun normalize_ratio (r:ratio) = 
(*  if normalized_ratio r then ()
  else 
*)   if verify_null_denominator r 
   then 
    ((#numerator r) := IntInf.fromInt (IntInf.sign (numerator_ratio r));
     (#normalized r) := true)
    else 
     let val a = numerator_ratio r
	 val b = denominator_ratio r
	 val p = abs (gcd (a,b))
	 val sg = (IntInf.sign a) * (IntInf.sign b)
     in (case sg of
	     0 => (#normalized r) := true
	   | 1 => ((#numerator r):= (abs a) div p; 
		     (#denominator r) := (abs b) div p; 
			(#normalized r) := true)
	   | _ => ((#numerator r):= ~ ((abs a) div p); 
		     (#denominator r) := (abs b) div p; 
			(#normalized r) := true)) end;

(*
	      if p=1 
	      then ((#normalized r) := true)
	      else 
		  ((#numerator r):= (numerator_ratio r) div p; 
		     (#denominator r) := (denominator_ratio r) div p; 
			(#normalized r) := true)
	  end;
*)
fun cautious_normalize_ratio r =
 if (!normalize_ratio_flag) then (normalize_ratio r) else ();


fun cautious_normalize_ratio_when_printing r =
 if (!normalize_ratio_when_printing_flag) then (normalize_ratio r) else ();

fun create_ratio bi1 bi2 =
 case IntInf.sign bi2 of
     ~1 => 
     let 
	 val (r:ratio) = {numerator = ref 0 , 
		  denominator = ref 0, 
		  normalized = ref false}
     in ( (#numerator r) := ~bi1 ;
	  (#denominator r) := ~bi2 ;
	  cautious_normalize_ratio r;
	  r)
     end
   | 0 => if !error_when_null_denominator_flag 
          then (failwith_zero "create_ratio")
          else 
	      let 
		  val r = {numerator = ref 0 , 
			   denominator = ref 0, 
			   normalized = ref false}
     in ( (#numerator r) := bi1 ;
	  (#denominator r) := bi2 ;
	  cautious_normalize_ratio r;
	  r)
     end 
   | _ =>  let 
	 val r = {numerator = ref 0 , 
		  denominator = ref 0, 
		  normalized = ref false}
     in ( (#numerator r) := bi1 ;
	  (#denominator r) := bi2 ;
	  cautious_normalize_ratio r;
	  r)
     end;


fun create_normalized_ratio bi1 bi2 =
 case IntInf.sign bi2 of
     ~1 => 
     let 
	 val (r:ratio) = {numerator = ref 0 , 
		  denominator = ref 0, 
		  normalized = ref true}
     in ( (#numerator r) := ~bi1 ;
	  (#denominator r) := ~bi2 ;r)
     end
   | 0 => if !error_when_null_denominator_flag 
          then (failwith_zero "create_ratio")
          else 
	      let 
		  val (r:ratio) = {numerator = ref 0 , 
			   denominator = ref 0, 
			   normalized = ref true}
     in ( (#numerator r) := bi1 ;
	  (#denominator r) := bi2 ; r)
     end 
   | _ =>  let 
	 val (r:ratio) = {numerator = ref 0 , 
		  denominator = ref 0, 
		  normalized = ref true}
     in ( (#numerator r) := bi1 ;
	  (#denominator r) := bi2 ; r)
     end;


fun is_normalized_ratio (r:ratio) = !(#normalized r);

fun report_sign_ratio r bi =
    if sign_ratio r = ~1
    then IntInf.~ bi 
    else bi;
    
fun abs_ratio r = 
    let val (r':ratio) = {numerator = ref 0 , 
			  denominator = ref 0, 
			  normalized = ref true}
    in ((#numerator r') := abs(numerator_ratio r) ;
	(#denominator r') := denominator_ratio r ;
	(#normalized r') := normalized_ratio r; r')
    end;

fun is_integer_ratio r =
 ( normalize_ratio r; (denominator_ratio r) = 1);

(* Operations on rational numbers *)

fun add_ratio r1 r2 =
    if !normalize_ratio_flag then
	let 
	    val _ = normalize_ratio r1
	    val _ = normalize_ratio r2
	    val p = gcd(denominator_ratio r1 , 
			denominator_ratio r2) 
	in
	    if p=1 then 
		let val (r:ratio) = {numerator = ref 0 , 
				     denominator = ref 0, 
				     normalized = ref true}
		in (
		    (#numerator r) := 
				    ((numerator_ratio r1) * 
				     (denominator_ratio r2)) + 
				    ((numerator_ratio r2) * 
				     (denominator_ratio r1));
		    (#denominator r) := 
				      (denominator_ratio r1) * 
				      (denominator_ratio r2);
		    r)
		end
	    else
		let val (r:ratio) = {numerator = ref 0 , 
				     denominator = ref 0, 
				     normalized = ref true}
		    val d1 = (denominator_ratio r1) div  p
		    val d2 = (denominator_ratio r2) div p 
		    val n = ((numerator_ratio r1) * d2) +
					(d1 * (numerator_ratio r2)) 
		    val p' = gcd(n,p) 
		in
		    ((#numerator r) := n div p';
		     (#denominator r) := d1 * ((denominator_ratio r2) div p');
		     r)
		end
	end 
    else
	let val (r:ratio) = {numerator = ref 0 , 
				     denominator = ref 0, 
				     normalized = ref false}
	in ((#numerator r) := 
			    ((numerator_ratio r1) * (denominator_ratio r2)) +
			    ((denominator_ratio r1) * (numerator_ratio r2));
	    
	    (#denominator r) := 
			      (denominator_ratio r1) * (denominator_ratio r2);
	    r)
	end;
    
	


fun minus_ratio (r:ratio) =
    let val (r':ratio) = {numerator = ref 0 , 
		  denominator = ref 0, 
		  normalized = ref false}
    in ((#numerator r') := ~(numerator_ratio r);
	(#denominator r') := denominator_ratio r;
	(#normalized r') := normalized_ratio r ;
	r')
    end;
    

fun add_int_ratio i r = 
    let val (ri:ratio) = {numerator = ref 0 , 
		  denominator = ref 0, 
		  normalized = ref false}
    in (cautious_normalize_ratio r;
	(#numerator ri) := (i * (denominator_ratio r)) + (numerator_ratio r);
	(#denominator ri) := denominator_ratio r;
	(#normalized ri) := normalized_ratio r ;
	ri)
    end;
(*
let add_big_int_ratio bi r = 
  cautious_normalize_ratio r;
  { numerator = add_big_int (mult_big_int bi denominator_ratio r) r.numerator ;
    denominator = denominator_ratio r;
    normalized = r.normalized }
*)

fun sub_ratio r1 r2 = add_ratio r1 (minus_ratio r2);


fun mult_ratio r1 r2 =
    if !normalize_ratio_flag 
    then 
	 let val _ = normalize_ratio r1
	     val _ = normalize_ratio r2
	     val p1 = gcd(numerator_ratio r1 , denominator_ratio r2)
	     val p2 = gcd(numerator_ratio r2, denominator_ratio r1)
	     val (n1, d2) = 
		 if p1 = 1 
		 then (numerator_ratio r1, denominator_ratio r2)
		 else ((numerator_ratio r1) div p1, 
		       (denominator_ratio r2) div p1)
	     val  (n2, d1) =
		  if p2 = 1 
		  then (numerator_ratio r2, denominator_ratio r1)
		  else ((numerator_ratio r2) div p2, 
			(denominator_ratio r1) div p2) 
	     val (res:ratio) = {numerator = ref 0 , 
				denominator = ref 0, 
				normalized = ref false}
	 in
	     ((#numerator res) := n1 * n2;
	      (#denominator res) := d1 * d2;
	      (#normalized res) := true ;
	      res)
	 end 
    else 
	let val (res:ratio) = {numerator = ref 0 , 
			       denominator = ref 0, 
			       normalized = ref false}
	in
	    ((#numerator res) := (numerator_ratio r1) * (numerator_ratio r2);
	     (#denominator res) := (denominator_ratio r1) * 
				   (denominator_ratio r2);
	     (#normalized res) := false ;
	     res)
	end;

fun mult_int_ratio i r = 
 if !normalize_ratio_flag then
   let val _ = normalize_ratio r
       val p = gcd (denominator_ratio r ,i) 
       val  (res:ratio) = {numerator = ref 0 , 
			   denominator = ref 0, 
			   normalized = ref false}
   in
       if p = 1
       then ((#numerator res) := i* (numerator_ratio r);
             (#denominator res) := denominator_ratio r;
             (#normalized res) := true ;
	     res)
       else 
	   ((#numerator res) := (i div p) * (numerator_ratio r);
            (#denominator res) := (denominator_ratio r) div p;
            (#normalized res) := true; 
	    res)
   end
 else let val  (res:ratio) = {numerator = ref 0 , 
			      denominator = ref 0, 
			      normalized = ref false}
      in
	  ((#numerator res) := i * (numerator_ratio r);
	   (#denominator res) := denominator_ratio r;
	   (#normalized res) := false ;
	   res)
      end;

(*
let mult_big_int_ratio bi r = 
 if !normalize_ratio_flag then 
  begin
   let p = gcd_big_int ((normalize_ratio r).denominator) bi in
     if eq_big_int p unit_big_int
        then { numerator = mult_big_int bi numerator_ratio r;
               denominator = denominator_ratio r;
               normalized = true }
        else { numerator = mult_big_int (div_big_int bi p) numerator_ratio r;
               denominator = div_big_int (denominator_ratio r) p;
               normalized = true }
  end
 else
  { numerator = mult_big_int bi numerator_ratio r;
      denominator = denominator_ratio r;
      normalized = false }
*)


fun square_ratio r =
    let val  (res:ratio) = {numerator = ref 0 , 
			    denominator = ref 0, 
			    normalized = ref false}
    in
	(cautious_normalize_ratio r;
	 (#numerator res) := (numerator_ratio r) * (numerator_ratio r);
	   (#denominator res) := (denominator_ratio r) * (denominator_ratio r);
	   (#normalized res) :=  normalized_ratio r;
	   res)
      end;

fun inverse_ratio r =
  if !error_when_null_denominator_flag andalso 
     (IntInf.sign (numerator_ratio r)) = 0
  then failwith_zero "inverse_ratio"
  else 
      let val  (res:ratio) = {numerator = ref 0 , 
			      denominator = ref 0, 
			      normalized = ref false}
      in
	  ((#numerator res) := report_sign_ratio r (denominator_ratio r); 
            (#denominator res) := abs (numerator_ratio r); 
            (#normalized res) := normalized_ratio r;
	   res)
      end;
    
fun div_ratio r1 r2 = 
  mult_ratio r1 (inverse_ratio r2);


(* Integer part of a rational number *)
(* Odd function *)
fun integer_ratio r = 
    if null_denominator r then failwith_zero "integer_ratio"
    else if sign_ratio r = 0 then 0
    else report_sign_ratio r 
			   ((abs (numerator_ratio r)) div
			    (abs (denominator_ratio r)));


(* Floor of a rational number *)
(* Always less or equal to r *)
fun floor_ratio r = 
 if verify_null_denominator r
 then  (numerator_ratio r) div (denominator_ratio r)
 else failwith_zero "floor_ratio";

(* Round of a rational number *)
(* Odd function, 1/2 -> 1 *)
fun round_ratio r =
 if verify_null_denominator r
 then
     let val abs_num = abs (numerator_ratio r)
	 val bi = abs_num div (denominator_ratio r) 
     in
	 report_sign_ratio r 
			   (if IntInf.sign ((2*(abs_num - ((denominator_ratio r)* bi))) - denominator_ratio r) = ~1
			    then bi
			    else bi+1)
     end
 else failwith_zero "round_ratio";

fun ceiling_ratio r = 
 if (is_integer_ratio r)
 then numerator_ratio r
 else (floor_ratio r) + 1;



(* Comparison operators on rational numbers *)
fun eq_ratio r1 r2 =
    let val _ = normalize_ratio r1
	val _ = normalize_ratio r2
    in			
	(numerator_ratio r1) = numerator_ratio r2
	andalso
	(denominator_ratio r1)=  denominator_ratio r2 
    end;

fun compare_ratio r1 r2 =
    if verify_null_denominator r1 
    then
        let val sign_num_r1 = IntInf.sign (numerator_ratio r1) 
	in
            if (verify_null_denominator r2)
            then 
		let val sign_num_r2 = IntInf.sign (numerator_ratio r2)
		in
		    if sign_num_r1 = 1 andalso sign_num_r2 = ~1 
		    then  1 
		    else 
			if sign_num_r1 = ~1 andalso sign_num_r2 = 1 
			then ~1
			else 0
		end
            else sign_num_r1
	end
    else 
	if verify_null_denominator r2 
	then
        ~(IntInf.sign (numerator_ratio r2))
	else case compare_int (IntInf.sign (numerator_ratio r1)) 
                              (IntInf.sign (numerator_ratio r2)) 
	      of
               1 => 1
             | ~1 => ~1
             | _ => if (denominator_ratio r1)  = denominator_ratio r2 
                    then compare_intinf (numerator_ratio r1) (numerator_ratio r2)
                    else compare_intinf
                            (IntInf.*(numerator_ratio r1, denominator_ratio r2)) 
                            (IntInf.*(denominator_ratio r1, numerator_ratio r2));

fun lt_ratio r1 r2 = compare_ratio r1 r2 < 0;
fun le_ratio r1 r2 = compare_ratio r1 r2 <= 0;
fun gt_ratio r1 r2 = compare_ratio r1 r2 > 0;
fun ge_ratio r1 r2 = compare_ratio r1 r2 >= 0;

fun max_ratio r1 r2 = if lt_ratio r1 r2 then r2 else r1;
fun min_ratio r1 r2 = if gt_ratio r1 r2 then r2 else r1;

fun eq_int_ratio bi r =
 (is_integer_ratio r) andalso (bi = numerator_ratio r);

fun compare_int_ratio bi r =
   let val _= normalize_ratio r 
   in
    if (verify_null_denominator r)
    then ~(IntInf.sign (numerator_ratio r))
    else compare_intinf (bi * (denominator_ratio r)) (numerator_ratio r)
   end;


fun lt_int_ratio bi r = compare_int_ratio bi r < 0;
fun le_int_ratio bi r = compare_int_ratio bi r <= 0;
fun gt_int_ratio bi r = compare_int_ratio bi r > 0;
fun ge_int_ratio bi r = compare_int_ratio bi r >= 0;

(* Coercions *)

(* Coercions with type int *)
fun int_of_ratio r = 
 if (is_integer_ratio r)
 then numerator_ratio r
 else failwith "integer argument required"
      
fun ratio_of_int i = 
    let val (r:ratio) = { numerator = ref 0,
			  denominator = ref 0,
			  normalized = ref true}
    in	((#numerator r) := i; 
	 (#denominator r) := 1;
	 r)
    end;
    
(* Coercions with type nat *)
(*
let ratio_of_nat nat = 
 { numerator = big_int_of_nat nat;
   denominator = unit_big_int;
   normalized = true }

and nat_of_ratio r =
 normalize_ratio r;
 if not (is_integer_ratio r) then
          failwith "nat_of_ratio"
 else if sign_big_int numerator_ratio r > -1 then
         nat_of_big_int (numerator_ratio r)
 else failwith "nat_of_ratio"
*)
(* Coercions with type big_int *)
(*
let ratio_of_big_int bi = 
 { numerator = bi; denominator = unit_big_int; normalized = true }

and big_int_of_ratio r =
 normalize_ratio r;
 if is_integer_ratio r 
  then numerator_ratio r
 else failwith "big_int_of_ratio"

*)

fun div_int_ratio i r = 
  if verify_null_denominator r
  then failwith_zero "div_int_ratio" 
  else mult_int_ratio i (inverse_ratio r);

fun div_ratio_int r i = 
  div_ratio r (ratio_of_int i);

(*
let div_big_int_ratio bi r = 
  verify_null_denominator r;
  mult_big_int_ratio bi (inverse_ratio r)

let div_ratio_big_int r bi = 
  div_ratio r (ratio_of_big_int bi)
*)
(* Functions on type string                                 *)
(* giving floating point approximations of rational numbers *)

(* Compares strings that contains only digits, have the same length,
   from index i to index i + l *)
fun compare_num_string s1 s2 i len =
    if i >= len then 0 else
   ((let val SOME c1 = Int.fromString (str(String.sub(s1,i)))
	val SOME c2 = Int.fromString (str(String.sub(s2,i)))
    in (case compare_int c1 c2 of
	      0 => compare_num_string s1 s2 (i+1) len
	    | c => c
	   )
    end) handle _ => failwith "Strings are not integers");

(* change_string_at changes string s at position i to charachter c*)

fun change_string_at s i c = 
    if i < String.size s andalso i >= 0
    then if i = 0 then (str c)^(String.substring(s,1,String.size s -1))
	 else (String.substring(s,0,i))^(str c)^(String.substring(s,i+1,String.size s - i -1))
    else failwith "change_string_at: bad index";

fun set_string_at s i c = (s := change_string_at (!s) i c);

(*blit_string src srcoff dst dstoff len copies len characters from string src, starting at character number srcoff, to string dst, starting at character number dstoff.*)

fun blit_string src src_off dst dst_off len = 
    let val x1 = dst_off + len
	val x2 = String.size (!dst) -1
    in if x1 > x2 
       then if dst_off = 0 
	    then dst := String.substring(!src,src_off,src_off+len-1)
	    else dst := (String.substring(!dst,0,dst_off -1) ^ 
			String.substring(!src,src_off,len))
       else if dst_off = 0 
	    then dst := String.substring(!src,src_off,len)^
			String.substring(!dst,x1,x2-x1+1)
	    else dst := (String.substring(!dst,0,dst_off) ^ 
			String.substring(!src,src_off,len))^
			(String.substring(!dst,x1,x2-x1+1))
    end;

(* make_string n c returns a fresh string reference  to a string of length n filled wit c*)

fun make_string n c = 
    if n<0 then failwith "make_string: bad argument"
    else ref (foldr (fn (x,s) => (str c)^s) "" (1 upto n));


(* returns the index of charachter c in string str ,where we start at position pos*)

fun index_char str chr pos =
  if pos >= String.size str then ~1
  else if String.sub(str,pos) = chr then pos
  else index_char str chr (pos + 1);


(* Position of the leading digit of the decimal expansion          *)
(* of a strictly positive rational number                          *)
(* if the decimal expansion of a non null rational r is equal to   *)
(* sigma for k=-P to N of r_k*10^k then msd_ratio r = N            *)
(* Nota : for a big_int we have msd_ratio = nums_digits_big_int -1 *)

(* Tests if s has only zeros characters from index i to index lim *)
fun only_zeros s i lim =
 i >= lim orelse (String.sub(s,i) = #"0" andalso only_zeros s (1+i) lim);

(* Nota : for a big_int we have msd_ratio = nums_digits_big_int -1 *)
fun msd_ratio r =
    (cautious_normalize_ratio r;
     if null_denominator r 
     then failwith_zero "msd_ratio"
     else 
	 if IntInf.sign (numerator_ratio r) = 0 
	 then 0
	 else 
             let val str_num = IntInf.toString (numerator_ratio r)
		 val str_den = IntInf.toString (denominator_ratio r)
                 val size_num = String.size str_num
		 val size_den = String.size str_den
		 val size_min = 
		     if size_num < size_den 
		     then size_num else size_den
		 val m = size_num - size_den
		 val  cmp = compare_num_string str_num str_den 0 size_min 
	     in
         case cmp of
          1 => m
         | ~1 => m -1
         | _ =>
           if m >= 0 then m else
           if only_zeros str_den size_min size_den then m
           else m-1
      end);

(* Decimal approximations of rational numbers *)

(* round off of the futur last digit (of the integer represented by the string
   argument of the function) that is now the previous one.
   if s contains an integer of the form (10^n)-1 
    then s <- only 0 digits and the result_int is true
   else s <- the round number and the result_int is false *)
fun round_futur_last_digit s off_set length =
    let val l = (length + off_set) - 1 
	fun round_rec l = 
	    let val current_char = String.sub (!s, l) 
	    in 
		if current_char = #"9"
		then
		    ((s := change_string_at (!s) l (#"0"));
		     (if l = off_set 
		      then true 
		      else round_rec (l-1)))
		else 
		    ((s := change_string_at (!s) l (Char.chr (1+(Char.ord current_char)))); false)
	    end
    in 
	if (Char.ord(String.sub(!s, l))) >= (Char.ord #"5")
	then
	    round_rec (l-1)
	else false
    end;
    

(* Approximation with fix decimal point *)
(* This is an odd function and the last digit is round off *)
(* Format integer_part . decimal_part_with_n_digits *)
fun approx_ratio_fix n r =
    (* Don't need to normalize *)
    if (null_denominator r) 
    then failwith_zero "approx_ratio_fix"
    else
	let val sign_r = sign_ratio r 
	in 
	    if sign_r = 0
	    then ref ("+0") (* r = 0 *)
	    else 
(* numerator_ratio r and denominator_ratio r are not null numbers 
s contains one more digit than desired for the round off operation
and to have enough room in s when including the decimal point *)
	    if n >= 0 then 
		let val nat = (base_power_int 10 (n+1) (abs (numerator_ratio r))) 
			      div (denominator_ratio r)
		    val s = ref ((if sign_r = ~1 then "-" else "+") ^ (IntInf.toString nat))
		    val l = String.size (!s)
		in
		    if round_futur_last_digit s 1 (l - 1) 
		    then 
			(* if one more char is needed in s *)
			    let val str = make_string (l+1) #"0"
			    in (set_string_at str 0 
					      (if sign_r = ~1 then #"-" else #"+");
				set_string_at str 1 #"1";
				set_string_at str (l - n) #".";
				str)
			    end 
		    else 
			(* s can contain the final result *)
		    if l > n + 2
		    then 
			(* |r| >= 1, set decimal point *)
			    let val l2 = (l - 1) - n in
				(blit_string s l2 s (l2 + 1) n; 
				 set_string_at s l2 #"."; 
				 s)
			    end 
		    else
			(* |r| < 1, there must be 0-characters *)
			    (* before the significant development, *)
			    (* with care to the sign of the number *)
			    let val size = n + 3
				val m = size - l + 2
				val str = make_string size #"0" 
				val s_h = ref (if sign_r = 1 then "+0." else "-0.")
			    in ((blit_string s_h 0 str 0 3);
				(blit_string s 1 str m (l - 2));
				str)
			    end
		end
	    else
		let val s = ref (IntInf.toString(
			    (abs(numerator_ratio r)) div 
			    (base_power_int 10 (~n) (denominator_ratio r))))
		    val len = String.size (!s) + 1
		    val  s' = make_string len #"0" 
		in
		    (set_string_at s' 0 (if sign_r = ~1 then #"-" else #"+");
		     blit_string s 0 s' 1 (len - 1);
		     s')
		end
	end;

	    

(* Number of digits of the decimal representation of an int *)
fun num_decimal_digits_int n =   String.size (Int.toString n);

(* Approximation with floating decimal point *)
(* This is an odd function and the last digit is round off *)
(* Format (+/-)(0. n_first_digits e msd)/(1. n_zeros e (msd+1) *)
(* FIXME : Buggy!*)
fun approx_ratio_exp n r = 
    (* Don't need to normalize *)
    if (null_denominator r) then failwith_zero "approx_ratio_exp"
    else if n <= 0 then invalid_arg "approx_ratio_exp"
    else
	let val sign_r = sign_ratio r
	    val i = ref (n + 3) 
	in
	    if sign_r = 0
	    then
		let val s = make_string (n + 5) #"0"
		in
		    ((blit_string (ref("+0.")) 0 s 0 3);
		    (blit_string (ref("e0")) 0 s (!i) 2); s)
		end
	    else 
		let val msd = msd_ratio (abs_ratio r) 
		    val k = n - msd
		    val nat = 
			if k < 0
			then 
			    (abs (numerator_ratio r)) div
                            (base_power_int 10 (~k) (denominator_ratio r))
			else 
			   (base_power_int 10 k (abs (numerator_ratio r)))
			   div (denominator_ratio r)
		    val s = ref(IntInf.toString(nat))
		in
		    if (round_futur_last_digit s 0 (String.size (!s))) 
		    then
			let val m = num_decimal_digits_int (1+ msd)
			    val str = make_string (n + m + 4) #"0" 
			in
			    ((blit_string 
				  (if sign_r = ~1 then (ref("-1.")) 
				   else (ref "+1.")) 0 str 0 3);
			     set_string_at str (!i) (#"e");
			     i := (!i)+1;
			     (if m = 0
			      then set_string_at str (!i) #"0" 
			      else blit_string (ref(Int.toString (1+ msd))) 0 
					       str (!i) m); 
			     str)
			end
		    else
			let val m = num_decimal_digits_int (1+ msd)
			    val p = n + 3
			    val  str = make_string (1+ (m + p)) #"0"
			in
			    ((blit_string 
				  (if sign_r = ~1 then ref("-0.") 
				   else ref("+0.")) 0 str 0 3);
			     (blit_string s 0 str 3 n);
			     set_string_at str p #"e";
			     (if m = 0
			      then set_string_at str (1+ p) #"0"
			      else (blit_string (ref (Int.toString (1+ msd))) 
						0 str (1+ p) m));
			     str)
			end
		end
	end;

(* String approximation of a rational with a fixed number of significant *)
(* digits printed                                                        *)
fun float_of_rational_string r = 
  let val s = approx_ratio_exp (!floating_precision) r 
  in if String.sub(!s, 0) = #"+"
     then (ref (String.substring(!s,1,((String.size (!s)) -2))))
     else s
end;

(*val approx_printing_flag = ref false;*)

(* Coercions with type string *)
fun string_of_ratio r = 
 (cautious_normalize_ratio_when_printing r;
  (if !approx_printing_flag
    then ((*print"Error";*)float_of_rational_string r)
    else ((*print"Not Error";*)ref (IntInf.toString(numerator_ratio r) ^ "/" ^ 
              (IntInf.toString(denominator_ratio r))))));


(* XL: j'ai puissamment simplifie "ratio_of_string" en virant la notation
   scientifique. *)

fun ratio_of_string s =
  let val n = index_char s #"/" 0 in
  if n = ~1 then
      let val r:ratio = { numerator = ref (IntInf.fromInt 0),
		    denominator = ref (IntInf.fromInt 1),
		    normalized = ref false}
	  val SOME x = IntInf.fromString s
      in((#numerator r) := x;
	 r)
      end
  else
      let val SOME numer = IntInf.fromString(String.substring(s,0,n))
	  val SOME den = IntInf.fromString
			     (String.substring(s,n+1,String.size s - n - 1))
      in create_ratio numer den
      end
  end;

(* Coercion with type float *)

fun float_of_ratio r =
    case Real.fromString (!(float_of_rational_string r)) of
	SOME f => f
      | _ => failwith "float_of_ratio : could not extract float from string";


(* XL: suppression de ratio_of_float *)

fun power_ratio_positive_int r n = 
  create_ratio (power_int_positive_int (numerator_ratio r) n) 
               (power_int_positive_int (denominator_ratio r) n);


