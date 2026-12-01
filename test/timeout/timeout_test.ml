(* The guard of [Tyr.Timeout] on functions that would exceed its limits. Each
   case prints what the report would say: the limit that fired, if any. *)

module T = Tyr.Timeout

let show name (r, limit) =
  Printf.printf "%s: %s\n" name
    (match limit with None -> r | Some l -> "stopped, " ^ T.describe l)

(* Allocates until the heap holds [gb] GB more than when it started, in live
   blocks: it is stopped first if the memory limit is lower. *)
let grow gb () =
  let goal = T.heap_bytes () +. gb *. T.gb in
  let kept = ref [] in
  while T.heap_bytes () < goal do kept := Array.make 100_000 0. :: !kept done ;
  ignore (Sys.opaque_identity !kept) ;
  "done"

let rec spin () = spin_until (Unix.gettimeofday () +. 3600.)
and spin_until t = if Unix.gettimeofday () < t then spin_until t else "done"

let guard ?seconds name f = show name (T.guard' seconds ~name ~unchanged:"unchanged" f)

let () =
  (* The guard prints its own report of a stopped function: not checked here. *)
  Format.set_formatter_out_functions
    { (Format.get_formatter_out_functions ()) with
      out_string = (fun _ _ _ -> ()) ; out_flush = ignore } ;
  guard "no limit" (grow 0.05) ;
  guard ~seconds:0.5 "time" spin ;
  Gc.compact () ;
  T.set_memory_limit (Some 0.2) ;
  guard "within the memory limit" (grow 0.02) ;
  (* The limit is on what each function adds to the heap. *)
  guard "over the memory limit" (grow 1.) ;
  guard "over the memory limit, again" (grow 1.) ;
  guard ~seconds:0.5 "time, with a memory limit" spin ;
  guard ~seconds:30. "memory, with a time limit" (grow 1.) ;
  (* A heap already larger than the limit when the function starts (the
     definitions typed before) is not charged to it. *)
  let kept = List.init 3000 (fun _ -> Array.make 10_000 0.) in
  guard "on a heap larger than the limit" (grow 0.02) ;
  ignore (Sys.opaque_identity kept)
