use"~/work/Num/num.sml";

datatype aexp =  Add of aexp*aexp
		|Mul of int*aexp
		|Atan of num;
	 
fun tan x = 
    case x of
	(Atan y) => y
       |Mul(n,y) => 
	if n = 0 then (Int 0) 
	else if n = 1 then tan y
	else if n = ~1 then minus_num (tan y)
	else 
	    let 
		val k = floor (Real.fromInt(n)/2.0)
	    in if n = 2*k then 
		   let val tan_a = tan (Mul(k,y))
		   in (((Int 2) */ tan_a) // ((Int 1) -/ (tan_a */ tan_a)))
		   end
	       else let val tan_a = tan (Mul(k,y))
			val tan_b = tan y
			val tan_c = (tan_a +/ tan_b) // ((Int 1) -/ (tan_a */ tan_b))
		    in (tan_a +/ tan_c) // ((Int 1) -/ (tan_a */ tan_c))
		    end
	    end 
      |Add(a,b) => let val tan_a = tan a
			val tan_b = tan b
		    in ((tan_a +/ tan_b) // ((Int 1) -/ (tan_a */ tan_b)))
		   end ;

val pi_4 = Add (Mul(4,Atan(num_of_string "1/5" )),Mul(~1,Atan(num_of_string "1/239")));
val pi_4' = Add(Mul(12,Atan(num_of_string "1/18")),
		Add(Mul(8,Atan(num_of_string "1/57")),Mul(~5,Atan(num_of_string "1/239"))));

tan pi_4;
tan pi_4';