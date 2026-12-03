let usage =
  "tyr [--deps] [--gradual] [--debug] [--timeout SECONDS] [--memory-limit GB] [--prelude FILE] [--typeshed DIR]... [--typeshed-check]\n\
  \      [--report FILE] [--typedecl FILE] [--typedecl-dir DIR] [--fallback-c-signature] [--fallback-mode MODE]\n\
  \      [--lambda-rec SECONDS] [--log-times] [--allow-charsxp]\n\
  \      [--call-graph FILE] [--filter NAMES [--with-callers]]\n\
  \      [--fuzz-runner CMD [--fuzz-harness DIR] [--fuzz-samples N] [--fuzz-seed N]\n\
  \       [--fuzz-dir DIR] [--fuzz-call-timeout SECONDS]]\n\
  \      [--llm PROVIDER:MODEL [--llm-context PARTS] [--llm-syntax short|full]\n\
  \       [--llm-max-turns N] [--llm-candidates N] [--llm-max-tokens N] [--llm-no-bind] [--llm-cache DIR]\n\
  \       [--llm-transcript FILE] [--llm-effort LEVEL] [--llm-thinking-display MODE]]\n\
  \      [-I DIR] <package-directory>\n\
  \  tyr --recursive [--cache DIR] [--jobs N] [--mem-per-job GB] [--package-timeout SECONDS]\n\
  \      [--source PKG=REF]... [--lib DIR]... [--refresh] [tyr options] <package-directory>"

let deps_only = ref false
let gradual = ref false
let debug = ref false
let timeout = ref None
let include_dirs = ref []
let prelude = ref []
(* The [--typeshed] directories, in reverse order. Without any, those of
   TYR_TYPESHED (separated by colons). *)
let typeshed = ref []
let typeshed_check = ref false
let report = ref None
let typedecl = ref None
let typedecl_dir = ref None
let fallback = ref false
let fallback_mode = ref None
let log_times = ref false
let lambda_rec = ref None
let call_graph = ref None
let root = ref None
let filter = ref []
let with_callers = ref false
let allow_charsxp = ref false
let fuzz_runner = ref None
(* Next to the binary, as dune lays out its build directory: the image keeps
   that layout. *)
let fuzz_harness =
  ref (Filename.concat (Filename.dirname (Filename.dirname Sys.executable_name)) "fuzz")
let fuzz_samples = ref 8
let fuzz_seed = ref 1
let fuzz_dir = ref "fuzz-results"
let fuzz_call_timeout = ref 5.
let llm = ref None
let llm_context = ref None
let llm_syntax = ref "short"
let llm_max_turns = ref 4
let llm_candidates = ref 1
let llm_max_tokens = ref 32768
let llm_bind = ref true
let llm_cache = ref None
let llm_transcript = ref None
let llm_effort = ref None
let llm_thinking_display = ref None

(* --recursive: tyr hands over to scripts/recursive.R, which types the
   dependencies of the package, then the package, with tyr. Its options are
   parsed here only to be accepted; the script reads them. *)
let recursive = ref false
let recursive_script =
  match Sys.getenv_opt "TYR_RECURSIVE_SCRIPT" with
  | Some f -> f
  | None ->
    Filename.concat (Filename.dirname (Filename.dirname Sys.executable_name))
      (Filename.concat "scripts" "recursive.R")
let script_only = [ "--cache" ; "--jobs" ; "--mem-per-job" ; "--package-timeout" ;
                    "--source" ; "--lib" ; "--refresh" ]

let speclist =
  [ ("--filter", Arg.String (fun s ->
        filter := !filter @ (String.split_on_char ',' s |> List.map String.trim
                             |> List.filter (fun n -> n <> ""))),
     "NAMES  Only type the functions named and their callees, transitively, \
      across R and native code. A name can be an R function or a native \
      function (C name, or the symbol used in .Call); prefix it with r: or c: \
      to pick one when both exist. Comma-separated; can be repeated") ;
    ("--with-callers", Arg.Set with_callers,
     " With --filter, also type the callers of the functions named, \
      transitively, and their callees") ] @
  [ ("--recursive", Arg.Set recursive,
     " Type the dependencies of the package first (downloaded, in a cache of \
      signatures given to --typeshed), then the package: see scripts/recursive.R") ;
    ("--cache", Arg.String ignore, "DIR  With --recursive: the cache (default: ~/.cache/tyr/typeshed)") ;
    ("--jobs", Arg.Int ignore, "N  With --recursive: tyr runs at a time") ;
    ("--mem-per-job", Arg.Float ignore, "GB  With --recursive: the memory a run may need (default: 4)") ;
    ("--package-timeout", Arg.Float ignore,
     "SECONDS  With --recursive: kill the run of a dependency after that time") ;
    ("--source", Arg.String ignore,
     "PKG=REF  With --recursive: where to get PKG, a pak reference (repeatable)") ;
    ("--lib", Arg.String ignore,
     "DIR  With --recursive: a library of installed packages (repeatable)") ;
    ("--refresh", Arg.Unit ignore, " With --recursive: type the cached dependencies again") ;
    ("--deps", Arg.Set deps_only,
     "Only report the dependencies between R and native functions") ;
    ("--debug", Arg.Set debug, "Print intermediate information") ;
    ("--gradual", Arg.Set gradual,
     "Give the dyn type to the R names nothing binds, instead of reporting them") ;
    ("--timeout", Arg.Float (fun f -> timeout := Some f),
     "SECONDS  Give up on a function whose type-checking takes longer") ;
    ("--memory-limit", Arg.Float (fun g -> Tyr.Timeout.set_memory_limit (Some g)),
     "GB  Give up on a function whose type-checking grows the heap by more \
      (reported as a timeout)") ;
    ("-I", Arg.String (fun d -> include_dirs := !include_dirs @ [d]),
     "DIR  Additional directory to search for C headers") ;
    ("--typeshed", Arg.String (fun d -> typeshed := d :: !typeshed),
     "DIR  A directory in r-typeshed's layout: load the signatures of the imported \
      packages (repeatable: a package in several directories gets, for each function, \
      the signatures of the first one that declares it)") ;
    ("--typeshed-check", Arg.Set typeshed_check,
     " Warn when a later --typeshed directory has signatures for a function that are \
      not equivalent to those of the earlier one (costly)") ;
    ("--prelude", Arg.String (fun f -> prelude := !prelude @ [f]),
     "FILE  R file of signatures to load before the package (repeatable)") ;
    ("--report", Arg.String (fun f -> report := Some f),
     "FILE  Write a machine-readable account of the run (one JSON record per line)") ;
    ("--typedecl", Arg.String (fun f -> typedecl := Some f),
     "FILE  Write the inferred types of the package's functions as #| signatures, for contractr") ;
    ("--typedecl-dir", Arg.String (fun d -> typedecl_dir := Some d),
     "DIR  Write the same signatures as DIR/packages/<pkg>/{<pkg>.R, EXPORTS, METADATA}, \
      r-typeshed's layout, for --typeshed") ;
    ("--fallback-c-signature", Arg.Set fallback,
     "Bind a native function that fails to type at its declared C signature") ;
    ("--fallback-mode", Arg.Symbol ([ "all" ; "except-all-sexp" ; "none" ], fun m -> fallback_mode := Some m),
     " Which functions --fallback-c-signature applies to: all of them (the default), \
      all but those whose parameters and result are all SEXP, or none. Implies \
      --fallback-c-signature, but for none") ;
    ("--allow-charsxp", Arg.Set allow_charsxp,
     " Bind a native routine whose parameter or result can only be a CHARSXP \
      (p(CHR), which R code cannot pass or get), keeping the p(CHR); without it, \
      the routine is not bound. Both warn") ;
    ("--lambda-rec", Arg.Float (fun f -> lambda_rec := Some f),
     "SECONDS  Also type recursive native functions as recursive groups, within that time") ;
    ("--log-times", Arg.Set log_times,
     "Print NativeSem's per-function timing lines (the report has them regardless)") ;
    ("--call-graph", Arg.String (fun f -> call_graph := Some f),
     "FILE  Write the native call graph in Graphviz format") ;
    ("--fuzz-runner", Arg.String (fun c -> fuzz_runner := Some c),
     "CMD  Fuzz the inferred types: run the R harness with this command (e.g. Rscript, or a sandbox around it)") ;
    ("--fuzz-harness", Arg.Set_string fuzz_harness,
     "DIR  Directory of harness.R and describe.R (default: fuzz/ next to bin/)") ;
    ("--fuzz-samples", Arg.Set_int fuzz_samples,
     "N  Calls per function, inside its domain and outside each (default 8)") ;
    ("--fuzz-seed", Arg.Set_int fuzz_seed, "N  Seed of the fuzzing (default 1)") ;
    ("--fuzz-dir", Arg.Set_string fuzz_dir,
     "DIR  Where the samples and results files go (default fuzz-results)") ;
    ("--fuzz-call-timeout", Arg.Set_float fuzz_call_timeout,
     "SECONDS  Time limit of one call when fuzzing (default 5)") ;
    ("--llm", Arg.String (fun s -> llm := Some s),
     "PROVIDER:MODEL  Ask this model for the R definitions inference fails on \
      (providers: " ^ String.concat ", " Llm.Client.providers ^ ")") ;
    ("--llm-context", Arg.String (fun s -> llm_context := Some s),
     "PARTS  What the model gets, comma-separated, among source, error, callees, docs, \
      callsites, examples (default source,error,callees)") ;
    ("--llm-syntax", Arg.Symbol ([ "short" ; "full" ], fun s -> llm_syntax := s),
     " How the type language is explained: a short reference (the default) or the full documents") ;
    ("--llm-max-turns", Arg.Set_int llm_max_turns, "N  Turns per definition (default 4)") ;
    ("--llm-candidates", Arg.Set_int llm_candidates,
     "N  Ask the model to check N different signatures each turn (default: as many as it likes)") ;
    ("--llm-max-tokens", Arg.Set_int llm_max_tokens,
     "N  Output tokens per turn, reasoning included (default 32768)") ;
    ("--llm-no-bind", Arg.Clear llm_bind,
     "Do not bind the types the model finds for the definitions that follow") ;
    ("--llm-cache", Arg.String (fun d -> llm_cache := Some d),
     "DIR  Cache the model's replies there, and reuse them") ;
    ("--llm-transcript", Arg.String (fun f -> llm_transcript := Some f),
     "FILE  Write the conversations there (one JSON record per line)") ;
    ("--llm-effort", Arg.String (fun e -> llm_effort := Some e),
     "LEVEL  How much the model thinks (default: the model's own). Anthropic: \
      low|medium|high|xhigh|max; other providers: their reasoning_effort \
      (Muse Spark: minimal|low|medium|high|xhigh|max)") ;
    ("--llm-thinking-display", Arg.Symbol ([ "summarized" ; "omitted" ],
                                           fun d -> llm_thinking_display := Some d),
     " Whether the transcript gets a summary of the model's thinking (Anthropic only)") ]

let () =
  Printexc.record_backtrace true ;
  (* NativeSem configures the printers when its library is loaded; this adds
     what the R side needs on top (in particular [void_ty]). *)
  Lang.Driver.setup () ;
  Arg.parse speclist (fun a -> root := Some a) usage ;
  let argv = Array.to_list Sys.argv |> List.tl in
  if not !recursive && List.exists (fun a -> List.mem a script_only) argv then begin
    prerr_endline "tyr: --cache, --jobs, --mem-per-job, --package-timeout, --source, \
                   --lib and --refresh need --recursive" ;
    exit 2
  end ;
  (* The script wants the package last: it is taken out of the arguments, where
     it was the last one that was not an option's value. *)
  if !recursive then begin
    match !root with
    | None -> prerr_endline usage ; exit 1
    | Some r ->
      let rec drop_last = function
        | [] -> []
        | x :: rest -> if x = r && not (List.mem r rest) then rest else x :: drop_last rest in
      let args = argv |> List.filter (( <> ) "--recursive") |> drop_last in
      let cmd = [ "Rscript" ; recursive_script ; "--tyr" ; Sys.executable_name ] @ args @ [ r ] in
      (try Unix.execvp "Rscript" (Array.of_list cmd)
       with Unix.Unix_error (e, _, _) ->
         Printf.eprintf "tyr: --recursive: cannot run Rscript: %s\n" (Unix.error_message e) ;
         exit 2)
  end ;
  match !root with
  | None -> prerr_endline usage ; exit 1
  | Some root when not (Sys.file_exists root && Sys.is_directory root) ->
    Printf.eprintf "tyr: not a package directory: %s\n" root ; exit 1
  | Some _ when !with_callers && !filter = [] ->
    prerr_endline "tyr: --with-callers needs --filter" ; exit 2
  | Some _ when !gradual && !fuzz_runner <> None ->
    prerr_endline "tyr: --fuzz-runner cannot be used with --gradual (dyn has no values to draw)" ;
    exit 2
  | Some root ->
    let fuzz = !fuzz_runner |> Option.map (fun runner ->
      { Tyr.Fuzz.runner ; harness = !fuzz_harness ; samples = !fuzz_samples ;
        seed = !fuzz_seed ; dir = !fuzz_dir ; call_timeout = !fuzz_call_timeout }) in
    (* [--fallback-mode] picks the functions the fallback applies to, and
       turns it on unless it is [none]. *)
    let fallback_on, fallback_mode =
      match !fallback_mode with
      | Some "none" -> false, R_c_typing.Runner.All
      | Some "except-all-sexp" -> true, R_c_typing.Runner.Except_all_sexp
      | Some _ -> true, R_c_typing.Runner.All
      | None -> !fallback, R_c_typing.Runner.All in
    let native =
      { Tyr.Pipeline.default_native_options with
        debug = !debug ; fallback_c_signature = fallback_on ; log_times = !log_times ;
        lambda_rec = !lambda_rec ;
        call_graph = !call_graph } in
    let llm =
      try
        !llm |> Option.map (fun spec ->
          let client = Llm.Client.of_spec spec in
          if !llm_thinking_display <> None && client.format <> Llm.Client.Anthropic then
            failwith "--llm-thinking-display is only for the anthropic provider" ;
          (match !llm_effort with
           | Some e when client.format = Llm.Client.Anthropic
                      && not (List.mem e [ "low" ; "medium" ; "high" ; "xhigh" ; "max" ]) ->
             failwith (e ^ ": the anthropic effort is one of low, medium, high, xhigh, max")
           | _ -> ()) ;
          let client = { client with effort = !llm_effort ;
                                     thinking_display = !llm_thinking_display } in
          { Tyr.Llm_fallback.client ;
            context = (match !llm_context with
              | Some s -> Tyr.Llm_fallback.parts_of_string s
              | None -> Tyr.Llm_fallback.default_context) ;
            syntax = (if !llm_syntax = "full" then Full else Short) ;
            max_turns = max 1 !llm_max_turns ; candidates = !llm_candidates ; max_tokens = max 256 !llm_max_tokens ;
            bind = !llm_bind ; cache = !llm_cache ;
            transcript = Option.map open_out !llm_transcript })
      with Failure m | Sys_error m -> Printf.eprintf "tyr: --llm: %s\n" m ; exit 2 in
    Tyr.Pipeline.run
      { native ; prelude = !prelude ;
        typeshed = (match !typeshed with
          | [] -> (match Sys.getenv_opt "TYR_TYPESHED" with
              | Some s -> String.split_on_char ':' s |> List.filter (( <> ) "")
              | None -> [])
          | dirs -> List.rev dirs) ;
        typeshed_check = !typeshed_check ; include_dirs = !include_dirs ;
        timeout = !timeout ; gradual = !gradual ; deps_only = !deps_only ;
        report = !report ; typedecl = !typedecl ; typedecl_dir = !typedecl_dir ; fuzz ; fallback_mode ; llm ;
        filter = (if !filter = [] then None else Some !filter) ;
        with_callers = !with_callers ; allow_charsxp = !allow_charsxp } root
