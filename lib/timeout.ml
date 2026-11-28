(** Limits on type-checking a single function: wall-clock time and memory.

    Type inference can take arbitrarily long on one function, and that function
    must not cost us the rest of the package. Nor can it take all the machine's
    memory: a few definitions grow the heap by several GB within seconds, and
    the run of the whole package is then killed. The same mechanism bounds both
    checkers: tyr drives the R side definition by definition, and NativeSem
    schedules its own functions but calls back through the [guard] hook of
    [Runner.run_on_pasts], so the policy lives here either way. *)

type limit =
  | Time of float   (** seconds *)
  | Memory of float (** GB *)

exception Exceeded of limit

(* The memory limit, in GB: how much a function may grow the heap, over its
   size when the function started (what the definitions typed before keep is
   not charged to it). It depends on the machine the checker runs on, not on
   the function, so it is set once for the process (by [--memory-limit])
   rather than passed to every guard. *)
let memory_limit = ref None

let set_memory_limit gb = memory_limit := gb

(* The size of the major heap, in bytes. It shrinks when the GC frees its
   pools, unlike the process's resident memory, which only shrinks on
   compaction: after a function that grew the heap, the next one is not
   charged for memory it does not use. The minor heap (128 MB with the
   dashboard's [s=16M]) is not counted. *)
let heap_bytes () = float_of_int ((Gc.quick_stat ()).heap_words * (Sys.word_size / 8))

let gb = 1024. *. 1024. *. 1024.

(* How often the memory is checked, in seconds. The fastest growth seen on the
   dashboard packages is about 150 MB/s, so the limit is overshot by some
   40 MB at most. *)
let memory_period = 0.25

(* [call ?seconds f x] runs [f x], aborting it with [Exceeded] if it has not
   returned within [seconds], or if it grows the heap by more than the memory
   limit (if one is set).

   [Unix.setitimer] rather than [Unix.alarm], which only takes whole seconds:
   fractional timeouts are useful when scanning a package. With a memory limit,
   the timer fires every [memory_period] to check the heap, and the deadline is
   checked against the clock. The previous timer and handler are restored, so
   nesting is harmless. *)
let call ?seconds f x =
  let memory = Option.map (fun l -> (l, heap_bytes () +. l *. gb)) !memory_limit in
  let deadline = Option.map (fun s -> (s, Unix.gettimeofday () +. s)) seconds in
  let check () =
    (match memory with
     | Some (l, bytes) when heap_bytes () > bytes -> raise (Exceeded (Memory l))
     | _ -> ()) ;
    match deadline with
    (* A timer never fires early, but the clock read here may lag it by a
       hair: a millisecond of slack. *)
    | Some (s, d) when Unix.gettimeofday () >= d -. 1e-3 -> raise (Exceeded (Time s))
    | _ -> ()
  in
  let timer =
    match memory, seconds with
    | None, None -> None
    | None, Some s -> Some { Unix.it_interval = 0. ; it_value = s }
    | Some _, Some s when s < memory_period -> Some { Unix.it_interval = s ; it_value = s }
    | Some _, _ -> Some { Unix.it_interval = memory_period ; it_value = memory_period }
  in
  match timer with
  | None -> f x
  | Some timer ->
    let handler = Sys.Signal_handle (fun _ -> check ()) in
    let old_handler = Sys.signal Sys.sigalrm handler in
    let old_timer = Unix.getitimer Unix.ITIMER_REAL in
    let reset () =
      ignore (Unix.setitimer Unix.ITIMER_REAL old_timer) ;
      Sys.set_signal Sys.sigalrm old_handler
    in
    ignore (Unix.setitimer Unix.ITIMER_REAL timer) ;
    match f x with
    | result -> reset () ; result
    | exception e -> reset () ; raise e

(* [guard' seconds ~name ~unchanged f] runs [f ()] under the limit [seconds]
   ([None] means no time limit) and the memory limit, reporting [name] and
   returning [unchanged] if one of them runs out, with the limit that did. This
   is the shape NativeSem's [guard] hook expects, and what the R side uses too,
   so a function that takes too long or too much memory is reported the same
   way whichever language it is written in. *)
let guard' seconds ~name ~unchanged f =
  try (call ?seconds f (), None) with
  | Exceeded limit ->
    (* The alarm can fire while the checker is half-way through printing its
       own result. Flush first, so that what it had already produced stays
       where it belongs instead of drifting into a later entry. *)
    Format.print_flush () ;
    (match limit with
     | Time s ->
       Format.printf "%s:@.timeout: inference/checking exceeded %.6g seconds@.@." name s
     | Memory l ->
       (* What the aborted inference allocated is garbage now: give it back
          to the system, so that the process's footprint stays bounded. *)
       Gc.compact () ;
       Format.printf "%s:@.timeout: inference/checking exceeded %.6g GB of memory@.@."
         name l) ;
    (unchanged, Some limit)

(* [guard'] also says whether a limit fired: the report needs to tell a
   definition that ran out of time or memory from one that was left
   untouched. *)
let guard seconds ~name ~unchanged f = fst (guard' seconds ~name ~unchanged f)

(* How the report describes the limit that fired. *)
let describe = function
  | Time s -> Printf.sprintf "exceeded %g s" s
  | Memory l -> Printf.sprintf "exceeded %g GB of memory" l
