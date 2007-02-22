(* Gc --- Memory management control and statistics. 

   From Caml Light 0.7 by Xavier Leroy and Damien Doligez, Copyright INRIA.
*)

signature Gc =
sig

type stat = {
  minor_words       : int,		
  promoted_words    : int,		
  major_words       : int,		
  minor_collections : int,	
  major_collections : int,	
  heap_size         : int,	
  heap_chunks       : int,		
  live_words        : int,		
  live_blocks       : int,		
  free_words        : int,		
  free_blocks       : int,		
  largest_free      : int,		
  fragments         : int		
}

val stat : unit -> stat

type control = {
  minor_heap_size      : int,		
  major_heap_increment : int,	
  space_overhead       : int,		
  verbose              : bool			
}

val get        : unit -> control
val set        : control -> unit

val minor      : unit -> unit
val major      : unit -> unit
val full_major : unit -> unit

end

(* 
   A value of type [stat] is a record of memory management counters.
   All the numbers are computed since the start of the program.
   The fields of this record are:
 
   [minor_words] Number of words allocated in the minor heap.

   [promoted_words] Number of words allocated in the minor heap that
   survived a minor collection and were moved to the major heap.

   [major_words] Number of words allocated in the major heap,
   including the promoted words.

   [minor_collections] Number of minor collections.

   [major_collections] Number of major collection cycles, not counting
   the current cycle.

   [heap_size] Total number of words in the major heap.

   [heap_chunks] Number of times the major heap size was increased.

   [live_words] Number of words of live data in the major heap,
   including the header words.

   [live_blocks] Number of live objects in the major heap.

   [free_words] Number of words in the free list.

   [free_blocks] Number of objects in the free list.

   [largest_free] Size (in words) of the largest object in the free list.

   [fragments] Number of wasted words due to fragmentation.  These are
   1-words free blocks placed between two live objects.  They cannot
   be inserted in the free list, thus they are not available for
   allocation.

   The total amount of memory allocated by the program is (in words)
   [minor_words + major_words - promoted_words].  Multiply by the word
   size (4 on a 32-bit machine, 8 on a 64-bit machine) to get the
   number of bytes. 

   A record of type [control] specifies the runtime parameters of the
   garbage collector.  The fields are:

   [minor_heap_size] The size (in words) of the minor heap.  Changing
   this parameter will trigger a minor collection.

   [major_heap_increment] The minimum number of words to add to the
   major heap when increasing it.

   [space_overhead] The major GC speed is computed from this
   parameter.  This is the percentage of heap space that will be
   "wasted" because the GC does not immediatly collect unreachable
   objects.  The GC will work more (use more CPU time and collect
   objects more eagerly) if [space_overhead] is smaller.  The
   computation of the GC speed assumes that the amount of live data is
   constant. 

   [verbose] This flag controls the GC messages on standard error
   output.

   [stat ()] returns the current values of the memory management
   counters.

   [get ()] returns the current values of the GC parameters.

   [set ctrl] changes the GC parameters as specified by ctrl.

   [minor ()] triggers a minor collection.

   [major ()] finishes the current major collection cycle.

   [full_major ()] finish the current major collection cycle and
   perform a complete new cycle.  This will collect all currently
   unreachable objects.  
*)
