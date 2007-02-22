(* Gc --- Memory management control and statistics. *)

(* From Caml Light 0.7 by Xavier Leroy and Damien Doligez,
   Copyright INRIA *)

structure Gc :> Gc =
struct

type stat = {
  minor_words : int,			(* 11 *)
  promoted_words : int,			(* 12 *)
  major_words : int,			(*  9 *)
  minor_collections : int,		(* 10 *)
  major_collections : int,		(* 8 *)
  heap_size : int,			(* 4 *)
  heap_chunks : int,			(* 3 *)
  live_words : int,			(* 7 *)
  live_blocks : int,			(* 6 *)
  free_words : int,			(* 2 *)
  free_blocks : int,			(* 1 *)
  largest_free : int,			(* 5 *)
  fragments : int			(* 0 *)
};

  (* The memory management counters are returned in a [stat] record.
     All the numbers are computed since the start of the program.
     The fields of this record are:
-     [minor_words]  Number of words allocated in the minor heap.
-     [promoted_words] Number of words allocated in the minor heap that
             survived a minor collection and were moved to the major heap.
-     [major_words]  Number of words allocated in the major heap, including
             the promoted words.
-     [minor_collections]  Number of minor collections.
-     [major_collections]  Number of major collection cycles, not counting
             the current cycle.
-     [heap_size]  Total number of words in the major heap.
-     [heap_chunks]  Number of times the major heap size was increased.
-     [live_words]  Number of words of live data in the major heap, including
             the header words.
-     [live_blocks]  Number of live objects in the major heap.
-     [free_words]  Number of words in the free list.
-     [free_blocks]  Number of objects in the free list.
-     [largest_free]  Size (in words) of the largest object in the free list.
-     [fragments]  Number of wasted words due to fragmentation.  These are
             1-words free blocks placed between two live objects.  They
             cannot be inserted in the free list, thus they are not available
             for allocation.

-    The total amount of memory allocated by the program is (in words)
     [minor_words + major_words - promoted_words].  Multiply by
     the word size (4 on a 32-bit machine, 8 on a 64-bit machine) to get
     the number of bytes.
  *)

type control = {
 minor_heap_size : int,			(* 1 *)
 major_heap_increment : int,		(* 0 *)
 space_overhead : int,			(* 2 *)
 verbose : bool				(* 3 *)
};

  (* The GC parameters are given as a [control] record.  The fields are:
-     [minor_heap_size]  The size (in words) of the minor heap.  Changing
             this parameter will trigger a minor collection.
-     [major_heap_increment]  The minimum number of words to add to the
             major heap when increasing it.
-     [space_overhead]  The major GC speed is computed from this parameter.
             This is the percentage of heap space that will be "wasted"
             because the GC does not immediatly collect unreachable
             objects.  The GC will work more (use more CPU time and collect
             objects more eagerly) if [space_overhead] is smaller.
             The computation of the GC speed assumes that the amount
             of live data is constant.
-     [verbose]  This flag controls the GC messages on standard error output.
  *)

prim_val stat : unit -> stat = 1 "gc_stat";
  (* Return the current values of the memory management counters in a
     [stat] record. *)
prim_val get : unit -> control = 1 "gc_get";
  (* Return the current values of the GC parameters in a [control] record. *)
prim_val set : control -> unit = 1 "gc_set";
  (* [set r] changes the GC parameters according to the [control] record [r].
  *)
prim_val minor : unit -> unit = 1 "gc_minor";
  (* Trigger a minor collection. *)
prim_val major : unit -> unit = 1 "gc_major";
  (* Finish the current major collection cycle. *)
prim_val full_major : unit -> unit = 1 "gc_full_major";
  (* Finish the current major collection cycle and perform a complete
     new cycle.  This will collect all currently unreachable objects. *)

end
