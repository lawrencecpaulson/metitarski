(* ======================================================================== *)
(*                     Partial CAD Projection Ordering                      *)
(*                        version 0.0a, 8-July-2011                         *)
(*                                                                          *)
(* by G.O.Passmore, Cambridge Computer Laboratory and LFCS, Edinburgh, 2011 *)
(* Contact: (e) grant.passmore@cl.cam.ac.uk   (w) www.cl.cam.ac.uk/~gp351/. *)
(* ======================================================================== *)

structure CADProjO :> CADProjO =
struct

(* Var ID type *)

type var_id = int;

(* Note: We use integers for our variables instead of strings as in
   Term.Fn("x",[]) (recall that our ``vars'' are Skolem constants
   within polynomials represented in the MetiTarski Term structure).
   Because of this, we will need a mapping between strings and ints,
   to translate between ``vars'' in MT polynomials and vars in our
   canonical form polynomials.  We use a hash-table for this
   translation (see type mt_var_vid_ht).

   Crucially, our variable ordering is setup so that that v_i > v_j 
   iff i < j, where v_i is the variable with var_id i.  
   So, v_0 > v_1 > v_2, ..., etc.

   For monomials, we store power-products with their var-power pairs
   in ascending order w.r.t. the variable ordering.  This means that
   the numerical var_id's in power-products will be descending, since
   these var_id's correspond to the subscripts of variables.

   This is done for efficiency reasons, to allow us to easily compute
   the graded reverse lexicographic ordering on monomials, without
   needed to perform a list reverse operation before each
   comparison. *)

type mt_var_vid_ht = (string, var_id) Polyhash.hash_table;

(* Var-power type *)

type vp = var_id * int;

(* Power-product type *)

type pp = vp list;

(* Monomial type *)

type mono = Rat.rat * pp;

(* Polynomial type *)

type poly = mono list;

(* Given two power-products in canonical form (ordered with their
   var_id's descending), return their product in canonical form. *)

fun pp_mult' (pp : pp, pp' : pp, result : pp) =
    case (pp, pp') of
	([], a) => (List.rev result) @ a
      | (a, []) => (List.rev result) @ a
      | (((vid, pow) :: s), (((vid', pow') :: s'))) =>
	if (vid = vid') then
	    pp_mult' (s, s', (vid, pow + pow') :: result)
	else if (vid > vid') then
	    pp_mult' (s, pp', (vid, pow) :: result)
	else pp_mult' (pp, s', (vid', pow') :: result);

fun pp_mult (pp : pp, pp' : pp) = pp_mult' (pp, pp', []);

(* Multiply monomials *)

fun m_mult (m : mono, m' : mono) =
    case (m, m') of
	((c, pp), (c', pp')) =>
	(Rat.mult (c, c'), pp_mult(pp, pp'));

(* Negate a monomial *)

fun m_neg (m : mono) = 
    case m of
	(c, pp) => (Rat.neg c, pp);

(* Multivariate total degree of a power-product *)

fun pp_deg' (pp : pp, result) =
    case pp of
	[] => result
      | (vid, pow) :: s => pp_deg' (s, pow + result);

fun pp_deg (pp : pp) = pp_deg' (pp, 0);

(* Multivariate total degree of a monomial *)

fun m_deg ((c, p) : mono) = pp_deg p;

(* Deg-diff: The first place in which two monomials disagree *)

fun m_deg_diff' (pp : pp, pp' : pp) =
    case (pp, pp') of
	([], []) => NONE
      | ([], (v, p) :: s') => SOME (0, p)
      | ((v, p) :: s, []) => SOME (p, 0)
      | ((v, p) :: s, (v', p') :: s') =>
	if (v > v') then SOME (p, 0) else
	if (v < v') then SOME (0, p') else
	if not(p = p') then SOME (p, p') else
	m_deg_diff' (s, s');
	    
fun m_deg_diff (m : mono, m' : mono) =
    case (m, m') of
	((_, pp), (_, pp')) =>
	if (pp = pp') then NONE else
	m_deg_diff' (pp, pp');

(* Graded reverse lexicographic ordering on monomials *)

fun m_lt (m : mono, m' : mono) =
    let val (deg_m, deg_m') = (m_deg m, m_deg m') 
    in
	(deg_m < deg_m') orelse
	((deg_m = deg_m') andalso 
	 case m_deg_diff (m, m') of
	     SOME (i, j) => i > j
	   | NONE => false)
    end;

(* Turn a monomial into a polynomial *)

fun poly_of_mono (m : mono) = [m] : poly;

(* Turn a rational into a polynomial *)

fun poly_of_rat (q : Rat.rat) = poly_of_mono (q, []);

(* Given two polynomials in canonical form (ordered in descending
   order w.r.t. m_lt), return a new polynomial which is their sum also
   expressed in canonical form. *)

fun p_sum' (p : poly, p' : poly, result : poly) =
    case (p, p') of
	([], s) => (List.rev result) @ s : poly
      | (s, []) => (List.rev result) @ s
      | (m :: s, m' :: s') =>
	case (m, m') of
	    ((c, pp), (c', pp')) =>
	    if (pp = pp') then
		let val d = Rat.add(c, c') in
		    if Rat.eq(d, Rat.zero) then
			p_sum' (s, s', result)
		    else p_sum' (s, s', (Rat.add(c, c'), pp) :: result)
		end
	    else if m_lt(m', m) then
		p_sum' (s, p', m :: result) 
	    else p_sum' (p, s', m' :: result);
	    
fun p_sum (p : poly, p' : poly) = p_sum' (p, p', [] : poly);

(* Negate a polynomial in canonical form *)

fun p_neg (p : poly) = map m_neg p : poly;

(* Subtract two polynomials in canonical form *)

fun p_sub (p : poly, p' : poly) =
    p_sum (p, p_neg p') : poly;

(* Multiply a monomial and a polynomial, both in canonical form *)

fun mp_mult' (m : mono, p : poly, result : poly) =
    case p of
	[] => result
      | (m' :: s') =>
	let val x = m_mult(m, m') in
	    mp_mult' (m, s', p_sum(poly_of_mono(x), result))
	end;

fun mp_mult (m : mono, p : poly) = mp_mult' (m, p, []) : poly;

(* Multiply two polynomials, both in canonical form *)

fun p_mult' (p : poly, p' : poly, result : poly) =
    case (p, p') of
	([], p') => result
      | (m :: s, p') =>
	p_mult'(s, p', p_sum(result, mp_mult(m, p')));

fun p_mult (p : poly, p' : poly) =
    if List.length(p) <= List.length(p') then
	p_mult' (p, p', []) else p_mult' (p', p, []) : poly;

(* Power-product to string *)

fun pp_toString (pp : pp) =
    case pp of
	[] => ""
      | ((v, p) :: s) => "x_{" ^ Int.toString(v) ^ "}" 
			 ^ (if not(p = 1) then ("^{" ^ Int.toString(p) ^ "}") else "")
			 ^ (if null(s) then "" else (" " ^ pp_toString(s)));
	
(* Monomial to string *)

fun m_toString (m : mono) =
    case m of
	(c, pp) => 
	let val pp_null = null(pp) in
	    (if Rat.eq(c, Rat.one) andalso not(pp_null) then "" 
	     else (Rat.toString(c) ^ (if pp_null then "" else " ")))
	    ^ pp_toString(pp)
	end;

(* Polynomial to string *)

fun p_toString (p : poly) =
    case p of
	[] => ""
      | (m :: s) => m_toString(m) ^ 
		    (if null(s) then "" else (" + " ^ p_toString(s)));

(* Type for var_id formula statistics -- We call arrays of these SA's *)

type vf_stats = {max_deg  : int,  (* max deg in which v appears *)
		 max_tdeg : int,  (* max total deg of mono in which v appears *)
		 num_tms  : int}; (* num monomials containing v *)

(* String of a vf_stats record  *)

fun vf_stats_toString {max_deg = m,
		       max_tdeg = m',
		       num_tms = m''} = 
    "{max_deg  = " ^ Int.toString(m) ^ ",\n" ^
    " max_tdeg = " ^ Int.toString(m') ^ ",\n" ^
    " num_tms  = " ^ Int.toString(m'') ^ "}.\n";

(* Given a power product in Q[x_0, ..., x_{n-1} and an SA update the
   given SA accordingly. *)

fun final_pp_update_sa (sa : vf_stats array, mtd : int, vs : var_id list) =
    case vs of
	[] => ()
      | (v :: s) =>
	let val {max_deg = cur_max_deg, 
		 max_tdeg = cur_max_tdeg, 
		 num_tms = cur_num_tms} = Array.sub(sa, v)
	    val _ = if mtd > cur_max_tdeg then
			Array.update(sa, v, {max_deg = cur_max_deg,
					     max_tdeg = mtd,
					     num_tms = cur_num_tms})
		    else () 
	in final_pp_update_sa(sa, mtd, s) end;

fun pp_update_sa' (pp : pp, sa : vf_stats array, mtd : int, vs : var_id list) =
    case pp of
	[] => final_pp_update_sa (sa, mtd, vs)
      | ((v, p) :: s) =>
	let val {max_deg = cur_max_deg,
		 max_tdeg = cur_max_tdeg,
		 num_tms = cur_num_tms} = Array.sub(sa, v)
	    val new_v_stats = {max_deg = Int.max(cur_max_deg, p),
			       max_tdeg = cur_max_tdeg,
			       num_tms = cur_num_tms + 1}
	    val _ = Array.update(sa, v, new_v_stats) 
	in
	    pp_update_sa' (s, sa, mtd + p, Useful.union [v] vs)
	end;

fun pp_update_sa (pp : pp, sa : vf_stats array) =
    pp_update_sa' (pp, sa, 0, []);

(* Given a monomial m in Q[x_0, ..., x_{n-1}] and an SA, 
    update SA based on m. *)    

fun m_update_sa (m : mono, sa : vf_stats array) =
    case m of (c, pp) => pp_update_sa(pp, sa);

(* Given a polynomial p in Q[x_0, ..., x_{n-1}], compute an
    SA for each variable x_i w.r.t. p *)

fun p_vf_stats (p : poly, sa : vf_stats array) =
    case p of
	[] => sa
      | (m :: s) => (m_update_sa(m, sa);
		     p_vf_stats(s, sa));

(* Given two vf_stats arrays, merge them, taking the max of the max_
   values and sum of the num_tms.  We assume sa and sa' are of the
   same length.  We update sa in place and return it. *)

fun merge_vf_stats' (sa, sa', count) =
    if (count < 0) then sa else
    let val {max_deg = md, max_tdeg = mt, num_tms = nt} 
	    = Array.sub(sa, count)
	val {max_deg = md', max_tdeg = mt', num_tms = nt'}
	    = Array.sub(sa', count)
	val new_v_stat =
	    {max_deg = Int.max(md, md'),
	     max_tdeg = Int.max(mt, mt'),
	     num_tms = nt + nt'}
	val _ = Array.update(sa, count, new_v_stat) 
    in merge_vf_stats' (sa, sa', count - 1) end;

fun merge_vf_stats (sa, sa' : vf_stats array) =
    merge_vf_stats' (sa, sa', Array.length(sa) - 1) : vf_stats array;

(* Given a vf_stats array, clear it. *)

fun clear_vf_stats (sa : vf_stats array) =
    Array.modify (fn x => {max_deg = 0, max_tdeg = 0, num_tms = 0}) sa;

(* Given a lists of polynomials P in Q[x_0, ..., x_{n-1}], compute an
    array of vf_stats for each variable x_i w.r.t. P.  

   Var width is n when our polynomial ring is Q[x_0, ..., x_{n-1}].

   Note for ps_vf_stats' : The stats array computed is the one passed
    in as sa.  The stats array passed in as sa' is an auxiliary
    `scratch' buffer. *)

fun ps_vf_stats' (ps : poly list, sa, sa' : vf_stats array) =
    case ps of
	[] => sa : vf_stats array
      | (p :: s) => let val _ = clear_vf_stats(sa')
			val p_sa = p_vf_stats(p, sa') in
			ps_vf_stats' (s, merge_vf_stats(sa, p_sa), sa')
		    end;

fun ps_vf_stats (var_width : int, ps : poly list) =
    let val sa = Array.array(var_width, 
		       {max_deg = 0, max_tdeg = 0, num_tms = 0})
	val sa' = Array.array(var_width, 
		       {max_deg = 0, max_tdeg = 0, num_tms = 0}) 
    in ps_vf_stats' (ps, sa, sa') end;

(* Given an MT var string, get its corresponding var_id *)

fun var_id_of (vh : mt_var_vid_ht, v) =
    case Polyhash.peek vh v of
	SOME vid => vid
      | NONE => let val vid = Polyhash.numItems(vh)
		    val _ = Polyhash.insert vh (v, vid)
		in vid end;

(* Given a var_id, return a polynomial consisting just of it *)

fun poly_of_var_id (v : var_id) = [(Rat.one, [(v, 1)])] : poly;

(* No underscores in our variable strings *)

val nou = String.translate (fn c => if c = #"_" then "" else str c);

(* Convert a MT polynomial term into canonical sparse 
   sum of monomials form.  Note, we handle also variables
   of form Term.Var here, due to the fact that these can
   actually be later existentially quantified by MT when
   handed to CAD. *)

fun poly_of_tm (vh : mt_var_vid_ht, tm) =
    case tm of 
	Term.Rat q => poly_of_rat(q)
      | Term.Fn(s, []) => poly_of_var_id(var_id_of(vh, nou s))
      | Term.Var(s) => poly_of_var_id(var_id_of(vh, "V" ^ nou s))
      | Term.Fn("+", [x,y]) => p_sum ((poly_of_tm(vh, x)), (poly_of_tm(vh, y)))
      | Term.Fn("-", [x,y]) => p_sub ((poly_of_tm(vh, x)), (poly_of_tm(vh, y)))
      | Term.Fn("-", [x]) => p_neg (poly_of_tm(vh, x))
      | Term.Fn("*", [x,y]) => p_mult ((poly_of_tm(vh, x)), (poly_of_tm(vh, y)))
      | _ => raise Useful.Error "Cannot convert Term to SM poly.";

(* Setup hash table for MT<->SM var string / var id conversion *)

exception VAR_ID_NOT_FOUND;

fun mk_vv_ht (n) : mt_var_vid_ht = 
    Polyhash.mkTable (Polyhash.hash_string, (op =))
		     (n, VAR_ID_NOT_FOUND);

(* Extract SM polynomial from MT atom *)

fun poly_of_atom (vh : mt_var_vid_ht, a : Atom.atom) =
    case a of
	(_, [x, y]) => p_sub(poly_of_tm(vh, x), poly_of_tm(vh, y))
      | _ => raise Useful.Error "Unsupported atom in CADProjO.";

(* Extract list of SM polynomials from MT Formula *)

fun polys_of_fm (vh : mt_var_vid_ht, fm : Formula.formula) =
    case fm of
	Formula.Atom a => [poly_of_atom(vh, a)]
      | Formula.Not f => polys_of_fm(vh, f)
      | Formula.And (f, f') => Useful.union (polys_of_fm(vh, f))
					    (polys_of_fm(vh, f'))
      | Formula.Or(f, f') => Useful.union (polys_of_fm(vh, f))
					  (polys_of_fm(vh, f'))
      | Formula.Imp(f, f') => Useful.union (polys_of_fm(vh, f))
					   (polys_of_fm(vh, f'))
      | Formula.Iff(f, f') => Useful.union (polys_of_fm(vh, f))
					   (polys_of_fm(vh, f'))
      | Formula.Forall(_, f) => polys_of_fm(vh, f)
      | Formula.Exists(_, f) => polys_of_fm(vh, f)
      | _ => [];

(* Given a ground MT formula, construct a vf_stats array for its
   variables.  We return also the vh which was used to setup the
   MT<->SM var correspondence. *)

fun vf_stats_of_fm (fm : Formula.formula) =
    let val vh = mk_vv_ht 10
	val ps = polys_of_fm (vh, fm)
	val vf_stats = ps_vf_stats (Polyhash.numItems(vh), ps) in
	(vf_stats, vh)
    end;

(* Construct an ordering on var_id's using vf_stats.
   We order v_x < v_y if v_x should be projected away before v_y. *)

fun cmp_by_vf_stats vf_stats (x, y) =
    let val {max_deg = x_md, max_tdeg = x_mt, num_tms = x_nt} 
	    = Array.sub(vf_stats, x)
	val {max_deg = y_md, max_tdeg = y_mt, num_tms = y_nt}
	    = Array.sub(vf_stats, y)
	in
	if x_md < y_md then General.LESS else
	if x_md > y_md then General.GREATER else
	(if x_mt < y_mt then General.LESS else
	 if x_mt > y_mt then General.GREATER else
	 (if x_nt < y_nt then General.LESS else
	  if x_nt > y_nt then General.GREATER else
	  (if x < y then General.LESS else 
	   if x > y then General.GREATER else
	   General.EQUAL)))
    end;

(* Make a list consisting of the elements 0 to n-1 (order does not
   matter -- this function will make the list descend) *)

fun mk_var_id_lst 0 = []
  | mk_var_id_lst n = 
    let val n' = n-1 in n' :: mk_var_id_lst n' end;

(* Convert a var_id list to a string *)

fun vl_toString vs =
    case vs of [] => ""
	     | (v :: s) => Int.toString(v) ^
			   (if not(List.null(s)) then ", " else ".")
			   ^ vl_toString(s);

(* Given an ordered list L of var_id's and a vh, map L to
   a list of MT vars, preserving the order of L, via vh. 

   Should eventually redo this using two hash VAR<->VID hashes. *)

datatype po = VID of var_id | VSTR of string;

fun po_inject (ns : int list) =
    case ns of
	[] => []
      | (n :: s) => (VID n) :: po_inject s;

fun po_deject (pl : po list) =
    case pl of [] => []
	     | ((VSTR s) :: r) =>
	       s :: po_deject r
	     | _ => raise Useful.Error "po_deject failed.";

fun mt_replace (ns : po list, i : int, b : string) =
    case ns of [] => []
	    | ((VID n) :: s) => 
	      (if (n = i) then (VSTR b) else (VID n))
	      :: mt_replace (s, i, b)
	    | (x :: s) => x :: mt_replace(s, i, b);
	      
fun mt_proj_order' (vs, vh_lst) =
    case vh_lst of 
	[] => vs
      | ((v_str, v_id) :: vv) => 
	mt_proj_order' (mt_replace(vs, v_id, v_str), vv);

fun mt_proj_order (vs, vh) =
    let val vh_lst = Polyhash.listItems(vh)
    in po_deject (mt_proj_order' (po_inject vs, vh_lst)) end;

(* Given a list of var_ids and a vf_stats array, print the stats
   of each var_id in the order given. *)

fun print_vf_stats (vf_stats, vs) =
    case vs of [] => ()
	     | v :: s => (print (vf_stats_toString(Array.sub(vf_stats, v)));
			  print_vf_stats (vf_stats, s))

(* Construct projection ordering on variables based on vf_stats *)

fun proj_order_fm (fm : Formula.formula) =
    let val (vf_stats, vh) = vf_stats_of_fm fm
	val cmp_var_ids = cmp_by_vf_stats vf_stats
	val var_id_lst = mk_var_id_lst (Polyhash.numItems(vh))
	val sorted_var_ids = Useful.sort cmp_var_ids var_id_lst
	val _ = print_vf_stats (vf_stats, List.rev sorted_var_ids)
    in
	List.rev (mt_proj_order (sorted_var_ids, vh))
	(* We reverse this at the end as QepcadB expects variables
           to be ordered [x,y] if y should be projected before x. *)
    end;

end;
