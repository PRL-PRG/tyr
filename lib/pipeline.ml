(** The tyr pipeline.

    Parses a package once, resolves the dependencies between its R and native
    functions, and drives the two type-checkers in that order: the native side
    first (an R function can call into C, not the other way round), then the R
    side with the inferred native types injected into its environment. *)

open Lang

module StrMap = Map.Make(String)
module StrSet = R_deps.StrSet
module TyScheme = Mlsem.Types.TyScheme
module GTy = Mlsem.Types.GTy

type options = {
  native : R_c_typing.Runner.cmd_options ;
  (* R files holding the signatures of the functions the package builds upon
     (base R, and the packages it imports). Processed before the package. *)
  prelude : string list ;
  (* Directories in r-typeshed's layout: the signatures of the packages the
     package imports (or reaches qualified) are loaded after [prelude],
     merged per function, the first directory first (see {!Typeshed}). *)
  typeshed : string list ;
  (* Compare the signatures a later [typeshed] directory has for a function
     with the ones of the earlier directory that declares it, and warn if
     they are not equivalent. Costly. *)
  typeshed_check : bool ;
  (* Extra directories to search for C headers. *)
  include_dirs : string list ;
  (* Wall-clock limit on type-checking a single function. Applies to both
     sides: it overrides [native.timeout] when set. *)
  timeout : float option ;
  (* Give the [dyn] type to the R names nothing binds, instead of reporting
     them. Off by default. Only the R side has the choice: on the native side,
     a C function that fails to type leaves its callers with an unbound
     variable, unless [native.fallback_c_signature] binds it. *)
  gradual : bool ;
  (* Print the dependency information instead of type-checking. *)
  deps_only : bool ;
  (* Where to write the machine-readable account of the run, if anywhere. *)
  report : string option ;
  (* Fuzz the inferred types of the package's functions (see {!Fuzz}). *)
  fuzz : Fuzz.options option ;
  (* Where to write the types of the package's functions as [#|] signatures
     for contractr (see {!Typedecl}), if anywhere. *)
  typedecl : string option ;
  (* Where to write the same signatures as a package of r-typeshed's layout
     ([DIR/packages/<pkg>/], with EXPORTS and METADATA; see
     [Typedecl.write_dir]), for [--typeshed]. *)
  typedecl_dir : string option ;
  (* Which native functions [native.fallback_c_signature] may bind at their
     declared C signature (see [R_c_typing.Runner.fallback_mode]). *)
  fallback_mode : R_c_typing.Runner.fallback_mode ;
  (* Ask a language model for the R definitions inference fails on (see
     {!Llm_fallback}). *)
  llm : Llm_fallback.config option ;
  (* Only type these functions and their callees (see [select]). [None]:
     type everything. *)
  filter : string list option ;
  (* With [filter], also type the callers of the functions named. *)
  with_callers : bool ;
  (* Bind a native routine with a parameter or a result that can only be a
     CHARSXP, keeping its [p(CHR)] (cf. [Link.charsxp_positions]); it is not
     bound otherwise. Both warn. *)
  allow_charsxp : bool ;
}

let default_native_options : R_c_typing.Runner.cmd_options = {
  cst = false ; past = false ; ast = false ; mlsem = false ; typing = true ;
  debug = false ; filter = None ; timeout = None ;
  fallback_c_signature = false ; call_graph = None ; log_times = false ;
  lambda_rec = None ;
}

let default_options =
  { native = default_native_options ; prelude = [] ; typeshed = [] ; typeshed_check = false ; include_dirs = [] ;
    timeout = None ; gradual = false ; deps_only = false ; report = None ; fuzz = None ;
    typedecl = None ; typedecl_dir = None ;
    fallback_mode = R_c_typing.Runner.All ; llm = None ; filter = None ; with_callers = false ;
    allow_charsxp = false }

(* NativeSem has a per-function timeout of its own, for when it is used as a
   standalone CLI. Driven from here the policy comes from [Timeout.guard]
   instead, so that both languages are bounded by the same code; disable the
   internal one so the two cannot both fire. *)
let native_options opts = { opts.native with timeout = None }

(* ===== Reporting ===== *)

(* The report handle, plus the counters the [summary] record is made of,
   and, if [collect], the typed functions of the package (latest first). *)
type rep = { r : Report.t ; stats : (string, int) Hashtbl.t ;
             collect : bool ; mutable typed : Fuzz.target list }

let add_typed rep name symbol gty =
  if rep.collect then rep.typed <- Fuzz.target_of_gty name symbol gty :: rep.typed

let emit rep kind fields = Report.emit rep.r kind fields

let add_stat rep key n =
  Hashtbl.replace rep.stats key
    (n + Option.value ~default:0 (Hashtbl.find_opt rep.stats key))

let bump rep key = add_stat rep key 1

let opt_s = function None -> Report.N | Some s -> Report.S s
(* Which limit stopped a definition reported as a timeout: its time or its
   memory (cf. [Timeout]). *)
let limit_field = function
  | None -> Report.N
  | Some (Timeout.Time _) -> Report.S "time"
  | Some (Timeout.Memory _) -> Report.S "memory"

(* Line and column of a top-level item, from the position both parsers carry. *)
let pos_fields pos =
  let open Mlsem.Common in
  if pos = Position.dummy then [ ("line", Report.N) ; ("col", Report.N) ]
  else
    let p = Position.start_of_position pos in
    [ ("line", Report.I (Position.line p)) ; ("col", Report.I (Position.column p)) ]

(* NativeSem delivers a unit's outcome through [Runner.on_outcome], global
   like its normalization hook and bracketed the same way. *)
let with_outcome_hook handler f =
  let saved = !R_c_typing.Runner.on_outcome in
  R_c_typing.Runner.on_outcome := handler ;
  Fun.protect ~finally:(fun () -> R_c_typing.Runner.on_outcome := saved) f

(* Rsem does the same through [Driver.on_outcome]. *)
let with_r_outcome_hook handler f =
  let saved = !Driver.on_outcome in
  Driver.on_outcome := handler ;
  Fun.protect ~finally:(fun () -> Driver.on_outcome := saved) f

(* ===== Ordering ===== *)

(* Topological order of [nodes] w.r.t. [deps] (the nodes a node must follow).
   Cycles -- mutually recursive definitions, which R allows freely -- are
   broken by keeping the input order inside them, which is what the checkers
   would have seen anyway. *)
let topo_sort nodes deps =
  let visited = Hashtbl.create 64 and out = ref [] in
  let rec visit n =
    match Hashtbl.find_opt visited n with
    | Some _ -> ()
    | None ->
      Hashtbl.add visited n `Visiting ;
      List.iter visit (deps n) ;
      Hashtbl.replace visited n `Done ;
      out := n :: !out
  in
  List.iter visit nodes ;
  List.rev !out

(* The strongly connected components of the graph [deps] over [nodes]
   (Tarjan's algorithm), callees first: a component comes after every
   component it reaches. Nodes within a component are mutually recursive. *)
let sccs nodes deps =
  let index = Hashtbl.create 64 and low = Hashtbl.create 64
  and on_stack = Hashtbl.create 64 and stack = ref [] and next = ref 0
  and out = ref [] in
  let rec visit v =
    Hashtbl.replace index v !next ; Hashtbl.replace low v !next ; incr next ;
    stack := v :: !stack ; Hashtbl.replace on_stack v () ;
    List.iter (fun w ->
        if not (Hashtbl.mem index w) then begin
          visit w ;
          Hashtbl.replace low v (min (Hashtbl.find low v) (Hashtbl.find low w))
        end else if Hashtbl.mem on_stack w then
          Hashtbl.replace low v (min (Hashtbl.find low v) (Hashtbl.find index w)))
      (deps v) ;
    if Hashtbl.find low v = Hashtbl.find index v then begin
      let rec pop acc =
        match !stack with
        | w :: rest ->
          stack := rest ; Hashtbl.remove on_stack w ;
          if w = v then w :: acc else pop (w :: acc)
        | [] -> acc
      in
      out := pop [] :: !out
    end
  in
  List.iter (fun v -> if not (Hashtbl.mem index v) then visit v) nodes ;
  List.rev !out

(* The callees of a native function that are scheduled themselves. [calls] also
   names functions defined in included headers (see {!C_deps.fun_names}),
   which are never scheduled and have no entry in [by_name]. *)
let own_calls by_name (d : C_deps.fundef) =
  List.filter (fun c -> StrMap.mem c by_name) d.calls

(* [defs] callees first, grouped by strongly connected component: a group of
   several names is a cycle of mutually recursive functions. A function-like
   macro and a function of the same name are both scheduled, the function
   first: a macro over a same-named function ([#define f(x) (f)(x, 0)]) calls
   it. Calls name definitions, not namespaces, so dependencies are between
   names. *)
let schedule (defs : C_deps.fundef list) =
  let by_name =
    List.fold_left (fun m (d : C_deps.fundef) ->
        StrMap.update d.name (fun l -> Some (Option.value ~default:[] l @ [ d ])) m)
      StrMap.empty defs in
  let defs_of n =
    StrMap.find n by_name
    |> List.stable_sort (fun (a : C_deps.fundef) (b : C_deps.fundef) -> compare a.macro b.macro) in
  (* Names in source order, each once. *)
  let names =
    let seen = Hashtbl.create 64 in
    List.filter_map (fun (d : C_deps.fundef) ->
        if Hashtbl.mem seen d.name then None else (Hashtbl.add seen d.name () ; Some d.name)) defs in
  sccs names (fun n -> List.concat_map (own_calls by_name) (defs_of n))
  |> List.map (fun group -> (List.length group > 1, List.concat_map defs_of group))

(* ===== R side ===== *)

type r_file = {
  path : string ;
  prog : PAst.t ;
  extras : Tree_sitter_r.CST.extra list ;
  defs : R_deps.def list ;
}

(* [role] is ["package"] or ["prelude"]; either way the file gets a record. *)
let parse_r rep role path =
  let file ~parsed ?error n_defs =
    emit rep "file"
      [ ("side", Report.S "r") ; ("role", Report.S role) ; ("path", Report.S path) ;
        ("parsed", Report.B parsed) ; ("parse_error", opt_s error) ; ("n_defs", Report.I n_defs) ] in
  match Driver.parse path with
  | None ->
    Format.printf "tyr: could not parse %s@.@." path ;
    file ~parsed:false ~error:"parse error" 0 ; None
  | Some (prog, extras) ->
    let defs = R_deps.defs_of_program prog in
    file ~parsed:true (List.length defs) ;
    Some { path ; prog ; extras ; defs }
  | exception e ->
    Format.printf "tyr: could not parse %s (%s)@.@." path (Printexc.to_string e) ;
    file ~parsed:false ~error:(Printexc.to_string e) 0 ; None

(* Order the R files so that a file comes after the files defining the names it
   uses. The dependency graph is computed between *definitions*; it is then
   condensed onto files, because Rsem attaches the [##] annotations of a file to
   the definitions of that same file, which is only sound if a file is fed to
   it as a whole. *)
let order_r_files files =
  let defining =
    files |> List.fold_left (fun acc f ->
      f.defs |> List.fold_left (fun acc (d : R_deps.def) ->
        match d.name with
        | Some n -> StrMap.add n f.path acc
        | None -> acc) acc) StrMap.empty
  in
  let deps_of f =
    f.defs
    |> List.concat_map (fun (d : R_deps.def) -> StrSet.elements d.uses)
    |> List.filter_map (fun n -> StrMap.find_opt n defining)
    |> List.filter (fun p -> p <> f.path)
    |> List.sort_uniq String.compare
  in
  let by_path = files |> List.map (fun f -> (f.path, f)) |> StrMap.of_list in
  let order = topo_sort (List.map (fun f -> f.path) files)
      (fun p -> deps_of (StrMap.find p by_path)) in
  List.map (fun p -> StrMap.find p by_path) order

(* A top-level definition binding a function literal. R evaluates top-level
   statements in order but resolves the free variables of a function body only
   when it is called, so such a definition may be moved; anything else is
   evaluated eagerly and stays where it is. *)
let is_function_def (_, e) =
  match e with
  | PAst.Binop (("<-" | "="), ((_, PAst.Id _), (_, PAst.Function _)))
  | PAst.Binop ("->", ((_, PAst.Function _), (_, PAst.Id _))) -> true
  | _ -> false

(* Order the top-level items of a file so that each is checked after what it
   needs. R evaluates top-level statements in order, but resolves the free
   variables of a function body only when the function is called, so the two
   kinds of item get different rules:

   - a function definition may follow anything it uses, wherever that is
     written -- this is what lets a file define its functions in any order;
   - a statement is evaluated on the spot, so it may only rely on what precedes
     it, and statements keep their relative order.

   Rsem checks definitions one at a time in the order it is given them, so this
   is what decides whether a use resolves. Mutually recursive definitions are a
   cycle: no order satisfies them, and one of the two is still reported as
   unbound. *)
let order_defs items =
  let arr = Array.of_list items in
  let n = Array.length arr in
  let def i = (snd arr.(i) : R_deps.def) in
  let names = List.init n (fun i -> (def i).name) |> List.filter_map Fun.id in
  if List.length names <> List.length (List.sort_uniq String.compare names)
  then
    (* A name is defined twice in this file: which definition a use refers to
       depends on the order, so leave it alone. *)
    items
  else
    let defining =
      List.init n (fun i -> Option.map (fun nm -> (nm, i)) (def i).name)
      |> List.filter_map Fun.id |> StrMap.of_list
    in
    (* The statement each item has to stay after, so that statements keep their
       relative order. *)
    let prev_stmt = Array.make n (-1) in
    let last = ref (-1) in
    for i = 0 to n - 1 do
      prev_stmt.(i) <- !last ;
      if not (is_function_def (fst arr.(i))) then last := i
    done ;
    let deps i =
      let is_fun = is_function_def (fst arr.(i)) in
      let used =
        StrSet.elements (def i).uses
        |> List.filter_map (fun nm -> StrMap.find_opt nm defining)
        |> List.filter (fun j -> j <> i && (is_fun || j < i))
      in
      if is_fun || prev_stmt.(i) < 0 then used else prev_stmt.(i) :: used
    in
    topo_sort (List.init n Fun.id) deps |> List.map (fun i -> arr.(i))

(* The top-level items of all the files of a package, each with its file, in
   an order that follows [order_defs]'s rules across files rather than within
   one: a function definition comes after the definitions it uses, wherever
   they are written. Ordering the files instead cannot satisfy two files that
   use each other, and the one checked first then finds the other's functions
   unbound although no definition is recursive.

   [files] is in [order_r_files]'s order, which is the order of the items when
   nothing else decides (inside a cycle, and between statements):

   - a statement may only rely on the items before it in that order, and
     statements of a file keep their relative order;
   - the definitions of a name keep their relative order, and an item using a
     name comes after all of them but those a statement may not rely on (R
     binds the name to the last one when the package is loaded).

   Mutually recursive definitions are still a cycle, and one of them is still
   reported as unbound. *)
let order_items files =
  let arr =
    files |> List.concat_map (fun f -> List.map (fun it -> (f, it)) (List.combine f.prog f.defs))
    |> Array.of_list in
  let n = Array.length arr in
  let def i = (snd (snd arr.(i)) : R_deps.def) in
  let is_fun i = is_function_def (fst (snd arr.(i))) in
  let path i = (fst arr.(i)).path in
  (* The items defining each name, in order. *)
  let defining = Hashtbl.create 64 in
  for i = n - 1 downto 0 do
    Option.iter (fun nm ->
      Hashtbl.replace defining nm (i :: Option.value ~default:[] (Hashtbl.find_opt defining nm)))
      (def i).name
  done ;
  let prev_stmt = Array.make n (-1) and prev_same = Array.make n (-1) in
  let last_stmt = Hashtbl.create 16 and last_def = Hashtbl.create 64 in
  for i = 0 to n - 1 do
    prev_stmt.(i) <- Option.value ~default:(-1) (Hashtbl.find_opt last_stmt (path i)) ;
    if not (is_fun i) then Hashtbl.replace last_stmt (path i) i ;
    Option.iter (fun nm ->
      prev_same.(i) <- Option.value ~default:(-1) (Hashtbl.find_opt last_def nm) ;
      Hashtbl.replace last_def nm i) (def i).name
  done ;
  let deps i =
    let used =
      StrSet.elements (def i).uses
      |> List.concat_map (fun nm -> Option.value ~default:[] (Hashtbl.find_opt defining nm))
      (* Its own name is recursion, not a use of its other definitions:
         those are ordered by [prev_same]. *)
      |> List.filter (fun j -> j <> i && (def j).name <> (def i).name && (is_fun i || j < i)) in
    let keep j acc = if j >= 0 then j :: acc else acc in
    used |> keep prev_same.(i) |> keep (if is_fun i then -1 else prev_stmt.(i))
  in
  topo_sort (List.init n Fun.id) deps |> List.map (fun i -> arr.(i))

(* ===== The LLM fallback's context ===== *)

(* What the fallback needs besides the definition: its configuration, the
   package root (for [man/]) and the package's R files (for the call
   sites). *)
type llm_env = { llm : Llm_fallback.config ; root : string ; r_files : string list }

let file_texts : (string, string) Hashtbl.t = Hashtbl.create 16

let file_text path =
  match Hashtbl.find_opt file_texts path with
  | Some t -> t
  | None ->
    let t = try In_channel.with_open_bin path In_channel.input_all with Sys_error _ -> "" in
    Hashtbl.add file_texts path t ; t

let shorten n s = if String.length s <= n then s else String.sub s 0 n ^ " ..."

(* The text of a top-level item. Rsem's positions are not offsets in the
   file: [pos_lnum] is the line, and [pos_cnum - pos_bol] the column, in bytes
   (cf. Rsem's [Parser.conv_pos]). *)
let source_of path past =
  let open Mlsem.Common in
  let pos = fst past in
  if pos = Position.dummy then ""
  else
    let s = Position.start_of_position pos and e = Position.end_of_position pos in
    let lines = String.split_on_char '\n' (file_text path) |> Array.of_list in
    let l1 = s.Lexing.pos_lnum - 1 and l2 = e.Lexing.pos_lnum - 1 in
    let c1 = s.pos_cnum - s.pos_bol and c2 = e.pos_cnum - e.pos_bol in
    if l1 < 0 || l2 < l1 || l2 >= Array.length lines then ""
    else
      let clip l a b = let n = String.length l in
        let a = max 0 (min a n) and b = max 0 (min b n) in
        if a <= b then String.sub l a (b - a) else "" in
      List.init (l2 - l1 + 1) (fun i ->
        let l = lines.(l1 + i) in
        let a = if i = 0 then c1 else 0 and b = if l1 + i = l2 then c2 else String.length l in
        clip l a b)
      |> String.concat "\n"

(* The [man/*.Rd] file of the package that documents [name]. *)
let docs_of root name =
  let man = Filename.concat root "man" in
  let files = try Sys.readdir man |> Array.to_list |> List.sort compare with Sys_error _ -> [] in
  let alias = "\\alias{" ^ name ^ "}" in
  files |> List.find_map (fun f ->
    if not (Filename.check_suffix f ".Rd") then None
    else
      let t = file_text (Filename.concat man f) in
      let has = try ignore (Str.search_forward (Str.regexp_string alias) t 0) ; true
        with Not_found -> false in
      if has then Some ("man/" ^ f, shorten 3000 t) else None)

(* The lines of the package's R files that call [name], but those of its own
   definition ([own] is its file, and its first and last lines). *)
let callsites_of env name ~own =
  let re = Str.regexp ("\\(^\\|[^A-Za-z0-9._]\\)" ^ Str.quote name ^ "[ ]*(") in
  let own_file, first, last = own in
  env.r_files |> List.concat_map (fun path ->
    String.split_on_char '\n' (file_text path)
    |> List.mapi (fun i l -> (i + 1, l))
    |> List.filter_map (fun (n, l) ->
      let inside = path = own_file && first <= n && n <= last in
      if inside then None
      else
        match Str.search_forward re l 0 with
        | _ -> Some (Printf.sprintf "%s:%d: %s" (Filename.basename path) n (String.trim l))
        | exception Not_found -> None))
  |> List.filteri (fun i _ -> i < 10)

(* The types of the names a definition uses, but its own: what the context
   binds them to, each cut short (the signatures of [+] or [paste] are long
   intersections). *)
let callees_of ctx ~name (def : R_deps.def) =
  StrSet.elements def.uses
  |> List.filter (fun n -> n <> name)
  |> List.filter_map (fun n ->
    Driver.find ctx n
    |> Option.map (fun tys -> (n, shorten 500 (Report.one_line TyScheme.pp_short tys))))
  |> List.filteri (fun i _ -> i < 40)

(* The names a definition [name] needs that have no type in [ctx]: the
   functions of the package it uses (called or passed around), and the
   functions it calls, whoever defines them ([rlang::is_true] when the prelude
   lacks it), but its own name and its local ones. In gradual mode, there is
   none: an unbound name gets the dynamic type. The native calling
   conventions ([.Call], ...) are tyr's business, not the prelude's. [def.uses]
   includes local names: a local named like an unbound function of the
   package rules a definition out too. *)
let unbound_callees ctx ~name ~defined (def : R_deps.def) =
  if !Driver.gradual then []
  else
    let unbound_here f = Driver.find ctx f = None in
    let of_package =
      StrSet.elements def.uses
      |> List.filter (fun u -> u <> name && StrSet.mem u defined && unbound_here u) in
    let called =
      def.calls |> List.filter_map (fun (ns, f) ->
        match ns with
        | None when f = name || StrSet.mem f def.locals
                    || R_deps.convention_of_name f <> None -> None
        | None -> if unbound_here f then Some f else None
        | Some ns ->
          if MetaEnv.ns_find ns f ctx.Driver.tenv = None && unbound_here f
          then Some (ns ^ "::" ^ f) else None) in
    List.sort_uniq compare (of_package @ called)

(* Type-check one R file. This is [Driver.process], with the error recovery a
   package scan needs: Rsem treats every [##] comment as a type annotation and
   fails on the ones it cannot parse, but real packages use [##] for ordinary
   comments (roxygen and usethis both emit them), and one bad definition must
   not take the rest of the package down with it.

   Every definition yields one [r_def] record. Its status comes from what Rsem
   *did* -- the guard says whether it ran out of time, [Driver.on_outcome]
   whether the definition was untypeable, with the checker's error, and
   [Driver.find] whether its name ended up typed. [role] tells the prelude
   from the package; [defined] and [native_syms] classify an unbound name.

   [mode] splits the work for a package whose definitions are checked in an
   order across its files (cf. [order_items]): [`Annotations] only declares
   the file's annotations, [`Items (items, typed_here)] only checks [items],
   in that order, against the annotations declared before. [`Whole], the
   default, does both, for the file alone. *)
(* The packages R attaches by default (cf. [MetaEnv.search]): their names are
   the prelude's. *)
let default_packages = [ "stats" ; "graphics" ; "grDevices" ; "utils" ; "datasets" ; "methods" ; "base" ]

let process_r_file ?timeout ?llm ?(self="") ?(mode=`Whole) rep ~role ~defined ~native_syms ctx f =
  let module R = Report in
  let warn what name exn =
    Format.printf "tyr: skipping %s %s (%s)@.@." what name (Printexc.to_string exn) in
  let annot_name str =
    let str = String.trim str in
    if String.length str <= 40 then str else String.sub str 0 40 ^ "..." in
  let annot_error name e =
    warn "annotation" name e ;
    emit rep "annotation_error"
      [ ("file", R.S f.path) ; ("comment", R.S name) ;
        ("exn", R.S (Printexc.to_string e)) ] in
  (* The annotations declared by the previous files precede everything here. *)
  let ctx = match mode with
    | `Whole -> { ctx with Driver.lannots =
        ctx.Driver.lannots |> List.map (fun a -> { a with Driver.loffset = min_int }) }
    | `Annotations | `Items _ -> ctx in
  let ctx = match mode with
    | `Items _ -> ctx
    | `Whole | `Annotations ->
      (* An annotation can span several [#|] lines: [Driver.annotations] joins
         them, and fails on a continuation line that continues nothing. *)
      let annots =
        try Driver.annotations f.extras
        with e -> annot_error "#|" e ; [] in
      let ctx =
        List.fold_left (fun ctx annot ->
          try Driver.treat_annotation f.prog ctx annot
          with e -> annot_error (annot_name (snd annot)) e ; ctx)
          ctx annots
      in
      (* As [Driver.process]: the classes of the class-overloads declared so far. *)
      (try MetaEnv.declare_classes ctx.Driver.tenv with e -> warn "classes" f.path e) ;
      ctx
  in
  (* [f.defs] was computed at parse time: [f.prog] may since have had its
     [.Call]s rewritten (see [Link.rewrite_native_calls]), which would hide
     the native calls each definition makes. *)
  let package = role = "package" in
  (* The definitions of the file typed so far, with their types (latest
     first): the fallback's examples. *)
  let items, typed_here = match mode with
    | `Whole -> order_defs (List.combine f.prog f.defs), ref []
    | `Annotations -> [], ref []
    | `Items (items, typed_here) -> items, typed_here in
  List.fold_left (fun ctx (past, (def : R_deps.def)) ->
    let name = Driver.toplevel_name past |> Option.value ~default:"<statement>" in
    (* Rsem prints an anonymous statement as [_]. *)
    let printed = Option.value ~default:"_" def.name in
    (* Checked against a [#|] signature, rather than inferred. *)
    let annotated =
      match Option.bind def.name (fun n -> StrMap.find_opt n ctx.Driver.idenv) with
      | Some v -> Mlsem.Common.VarMap.mem v ctx.Driver.senv
      | None -> false
    in
    let started = Unix.gettimeofday () in
    (* What became of each variable the definition typed: itself, and the
       names it hoists out of its body. On timeout the definition keeps no
       type, so the ones that use it report an unbound variable; the rest of
       the package is still checked. *)
    let outcomes = ref [] in
    let outcome =
      with_r_outcome_hook (fun v o -> outcomes := (v, o) :: !outcomes) (fun () ->
        match Timeout.guard' timeout ~name ~unchanged:ctx (fun () -> Driver.treat_def ctx past) with
        | (ctx', None) -> `Done ctx'
        | (ctx', Some limit) -> `Timeout (ctx', limit)
        | exception e -> warn "definition" name e ; `Skipped e)
    in
    (* The definition's own outcome: a hoisted name is never the one it
       defines, and an anonymous statement is Rsem's [_]. *)
    let own_error =
      List.rev !outcomes |> List.find_map (fun (v, o) ->
        match o with
        | Driver.Untypeable (err, pos)
          when Mlsem.Common.Variable.get_name v = Some printed ->
          Some (R.untypeable_of_error err pos)
        | _ -> None)
    in
    let elapsed = Unix.gettimeofday () -. started in
    let typed_as n ctx' =
      match Driver.find ctx' n with
      | Some tys ->
        let gty = TyScheme.get tys |> snd in
        if role = "package" then add_typed rep n None gty ;
        let ty = GTy.ub gty in
        let printed = R.one_line TyScheme.pp_short tys in
        Some (printed, (R.degenerate ty, R.any_args printed))
      | None -> None
    in
    let ctx', status, ty, err, skipped =
      match outcome with
      | `Timeout (ctx', _) -> ctx', "timeout", None, None, None
      | `Skipped e -> ctx, "skipped", None, None, Some (Printexc.to_string e)
      | `Done ctx' ->
        (match own_error with
         | Some u -> ctx', "untypeable", None, Some u, None
         | None ->
           (match def.name with
            | None -> ctx', "typed", None, None, None
            | Some n ->
              (match typed_as n ctx' with
               | Some ty -> ctx', "typed", Some ty, None, None
               (* No error block, yet the name got no type: a hoisted-name
                  failure ([name: msg]) or something new. Not a success. *)
               | None -> ctx', "unknown", None, None, None)))
    in
    let error_name = Option.bind err R.unbound_name in
    (* An unbound [pkg::name] (a qualified call, or a name imported by name
       without a signature) is the business of r-typeshed ("import"), unless
       [pkg] is one of the packages R attaches by default, whose signatures
       are the prelude's. *)
    let qualified n = match String.index_opt n ':' with
      | Some i when i + 1 < String.length n && n.[i+1] = ':' ->
        let j = if i + 2 < String.length n && n.[i+2] = ':' then i + 3 else i + 2 in
        Some (String.sub n 0 i, String.sub n j (String.length n - j))
      | _ -> None in
    let unbound_kind, unbound_package =
      match error_name with
      | None -> None, None
      | Some n when StrSet.mem n defined -> Some "package", None
      | Some n when StrSet.mem n native_syms -> Some "native", None
      | Some n ->
        match qualified n with
        | Some (p, name) when p = self || StrSet.mem name defined -> Some "package", None
        | Some (p, _) when not (List.mem p default_packages) -> Some "import", Some p
        | _ -> Some "prelude", None
    in
    (* The LLM fallback, for a package definition inference failed on: it
       timed out, or is untypeable for any reason but an unbound name other
       than its own (a recursive definition is not bound in its own body).
       Among those, only function definitions that use no unbound name of the
       name: one that does fails whatever its signature, and inference may
       have reported another error first, or timed out (cf.
       [unbound_callees]). Not an annotated definition either: its failure is
       against its author's signature, which the model's must not replace.
       [llm_skipped] says why one of them was not tried. *)
    let llm_candidate =
      match llm, def.name with
      | Some env, Some n when package
                           && (status = "timeout"
                               || (status = "untypeable"
                                   && (error_name = None || error_name = Some n))) ->
        let unbound = unbound_callees ctx ~name:n ~defined def in
        if annotated then Error "annotated: its own signature was checked"
        else if not (is_function_def past) then Error "not a function definition"
        else if unbound <> [] then Error ("uses unbound " ^ String.concat ", " unbound)
        else Ok (env, n)
      | _ -> Error "" in
    let llm_skipped = match llm_candidate with Error "" | Ok _ -> None | Error m -> Some m in
    Option.iter (fun m -> Format.printf "%s: llm not tried: %s@.@." name m) llm_skipped ;
    let llm_result =
      match llm_candidate with
      | Ok (env, n) ->
        let line p = Mlsem.Common.Position.line p in
        let own =
          let pos = fst past in
          (f.path, line (Mlsem.Common.Position.start_of_position pos),
           line (Mlsem.Common.Position.end_of_position pos)) in
        let failure = match status, err with
          | "untypeable", Some u -> Llm_fallback.Untypeable u
          | _ -> Llm_fallback.Timed_out (Option.value timeout ~default:0.) in
        let input = {
          Llm_fallback.name = n ; file = Filename.basename f.path ; source = source_of f.path past ;
          failure ; callees = callees_of ctx ~name:n def ;
          docs = docs_of env.root n ; callsites = callsites_of env n ~own ;
          examples = List.filteri (fun i _ -> i < 3) !typed_here |> List.rev } in
        let cfg = env.llm in
        let result =
          Llm_fallback.run cfg ~complete:(Llm.Client.complete ?cache:cfg.cache cfg.client)
            ~check:(Signature_check.check ?timeout ctx past ~name:n) input in
        (match result.outcome with
         | Typed t ->
           Format.printf "%s: @[%s@]   [llm: %s:%s]@.@." n t.accepted.printed
             cfg.client.provider cfg.client.model
         | Gave_up m -> Format.printf "%s: llm gave up: %s@.@." n m
         | Failed m -> Format.printf "%s: llm error: %s@.@." n m) ;
        Some (cfg, result)
      | _ -> None
    in
    let ctx' = match llm_result with
      | Some (cfg, { outcome = Typed t ; _ }) when cfg.bind -> t.accepted.ctx
      | _ -> ctx' in
    (match ty, def.name with
     | Some (printed_ty, _), Some _ when package ->
       let src = source_of f.path past in
       if String.length src <= 800 then typed_here := (src, printed_ty) :: !typed_here
     | _ -> ()) ;
    let llm_fields =
      let tried = llm_result <> None in
      let get f = match llm_result with Some (cfg, r) -> f cfg r | None -> R.N in
      let typed f = get (fun _ r -> match r.outcome with
        | Typed { signature ; accepted } -> f signature accepted | _ -> R.N) in
      [ ("llm_model", get (fun cfg _ -> R.S (cfg.client.provider ^ ":" ^ cfg.client.model))) ;
        ("llm_context", get (fun cfg _ -> R.L (List.map Llm_fallback.string_of_part cfg.context))) ;
        ("llm_outcome", get (fun _ r -> R.S (match r.outcome with
           | Typed _ -> "typed" | Gave_up _ -> "gave_up" | Failed _ -> "error"))) ;
        ("llm_signature", typed (fun s _ -> R.S s)) ;
        ("llm_type", typed (fun _ a -> R.S a.printed)) ;
        ("llm_any_args", typed (fun _ a -> R.L a.any_args)) ;
        ("llm_degenerate", typed (fun _ a -> R.B a.degenerate)) ;
        ("llm_explanation", get (fun _ r -> match r.outcome with
           | Gave_up m | Failed m -> R.S m | Typed _ -> R.N)) ;
        ("llm_turns", get (fun _ r -> R.I r.turns)) ;
        ("llm_checks", get (fun _ r -> R.I r.checks)) ;
        ("llm_input_tokens", get (fun _ r -> R.I r.input_tokens)) ;
        ("llm_output_tokens", get (fun _ r -> R.I r.output_tokens)) ;
        ("llm_cache_read_tokens", get (fun _ r -> R.I r.cache_read)) ;
        ("llm_cache_write_tokens", get (fun _ r -> R.I r.cache_write)) ;
        ("llm_elapsed_sec", get (fun _ r -> R.F r.elapsed)) ;
        ("llm_tried", R.B tried) ; ("llm_skipped", opt_s llm_skipped) ] in
    let loc_fields =
      match Option.bind err (fun (u : R.untypeable) -> u.loc) with
      | Some (l, c1, c2) ->
        [ ("error_line", R.I l) ; ("error_col_start", R.I c1) ; ("error_col_end", R.I c2) ]
      | None -> [ ("error_line", R.N) ; ("error_col_start", R.N) ; ("error_col_end", R.N) ]
    in
    emit rep "r_def"
      ([ ("name", R.S name) ; ("anonymous", R.B (def.name = None)) ; ("file", R.S f.path) ;
         ("role", R.S role) ] @ pos_fields (fst past) @
       [ ("annotated", R.B annotated) ; ("status", R.S status) ;
         ("type", opt_s (Option.map fst ty)) ;
         ("degenerate", R.B (match ty with Some (_, (d, _)) -> d | None -> false)) ;
         ("any_args", R.L (match ty with Some (_, (_, a)) -> a | None -> [])) ;
         ("error_title", opt_s (Option.map (fun (u : R.untypeable) -> u.title) err)) ]
       @ loc_fields @
       [ ("error_name", opt_s error_name) ; ("unbound_kind", opt_s unbound_kind) ;
         ("unbound_package", opt_s unbound_package) ;
         ("error_detail", opt_s (Option.bind err (fun (u : R.untypeable) -> u.descr))) ;
         ("elapsed_sec", R.F elapsed) ; ("n_uses", R.I (StrSet.cardinal def.uses)) ;
         ("natives", R.L (List.map (fun (n : R_deps.native_call) -> n.symbol) def.natives)) ;
         ("skipped_exn", opt_s skipped) ;
         ("limit", limit_field (match outcome with `Timeout (_, l) -> Some l | _ -> None)) ]
       @ llm_fields) ;
    if package then begin
      bump rep (if def.name = None then "r_n_stmts" else "r_n_defs") ;
      if def.name <> None then begin
        bump rep ("r_n_" ^ status) ;
        Option.iter (fun k -> bump rep ("r_n_unbound_" ^ k)) unbound_kind ;
        (match ty with Some (_, (true, _)) -> bump rep "r_n_empty_ret" | _ -> ()) ;
        (match ty with Some (_, (_, _ :: _)) -> bump rep "r_n_any_args" | _ -> ()) ;
        if llm_skipped <> None then bump rep "r_n_llm_skipped" ;
        llm_result |> Option.iter (fun (_, (r : Llm_fallback.result)) ->
          bump rep "r_n_llm_tried" ;
          bump rep (match r.outcome with
            | Typed _ -> "r_n_llm_typed" | Gave_up _ -> "r_n_llm_gave_up" | Failed _ -> "r_n_llm_error") ;
          add_stat rep "r_n_llm_input_tokens" r.input_tokens ;
          add_stat rep "r_n_llm_output_tokens" r.output_tokens ;
          add_stat rep "r_n_llm_cache_read_tokens" r.cache_read ;
          add_stat rep "r_n_llm_cache_write_tokens" r.cache_write)
      end
    end ;
    ctx')
    ctx items

(* ===== Native side ===== *)

(* The two languages disagree on what "no value" is: a C function returning
   [void] yields mlsem's unit, an R expression yields NULL. [Driver.setup]
   installs the R answer globally, so the native phase has to put the default
   back for its own duration -- otherwise a void C function is typed [null]. *)
let with_void_ty ty f =
  let saved = !Mlsem.Lang.Config.void_ty in
  Mlsem.Lang.Config.void_ty := ty ;
  Fun.protect ~finally:(fun () -> Mlsem.Lang.Config.void_ty := saved) f

(* Same story for mlsem's substitution-normalization hook. Both checkers set
   it: Rsem in [Driver.setup] (which [bin/main.ml] calls first, so it wins the
   whole process), NativeSem at module initialisation. They used to agree; they
   no longer do -- NativeSem's rule is per variable, because bare primitives
   (CHARSXPs) exist only at the C level and rstt's whole-component rule erases
   their content. So the native phase must run under NativeSem's hook, and the
   R phase under Rsem's, or the native types tyr links differ from what
   NativeSem itself infers. *)
let with_native_hooks f =
  let saved = !Mlsem.System.Config.subst_normalization_fun in
  Mlsem.System.Config.subst_normalization_fun := R_c_typing.Runner.subst_normalization ;
  Fun.protect
    ~finally:(fun () -> Mlsem.System.Config.subst_normalization_fun := saved) f

(* Where the C preprocessor looks for the headers a package includes. *)
let setup_include_dirs include_dirs =
  let env_dirs =
    match Sys.getenv_opt "C_INCLUDE_PATH" with
    | None | Some "" -> []
    | Some s -> String.split_on_char ':' s |> List.filter (fun x -> x <> "")
  in
  R_c_typing.Parser.set_include_dirs
    (include_dirs @ env_dirs @ R_c_typing.Utils.detect_gcc_include_dirs ()
     @ R_c_typing.Parser.default_include_dirs)

(* Type-check the C sources, and return a lookup from a native symbol name to
   the type inferred for it, together with the printing environment to carry
   over to the R phase (it holds the aliases declared by the [.ty] files, so
   that both phases print types the same way).

   The scheduling is tyr's, not NativeSem's: the call graph is built here (see
   {!C_deps}), so a native function is ordered and bounded exactly like an R
   one. NativeSem is called one top-level unit at a time, through
   [Runner.infer_def]. *)
(* The routines the package exports with cpp11 or Rcpp, at the types their
   declared C++ types give (cf. [R_c_typing.Cpp_glue]): their C++ code is not
   analysed. *)
let cpp_glue_types (pkg : Pkg.t) =
  R_c_typing.Cpp_glue.types pkg.root
  |> List.filter_map (fun ((e : R_c_typing.Cpp_glue.export), ty) ->
    match ty with
    | Ok ty -> Some (e.c_name, (e, ty))
    | Error m -> Format.printf "%s: no type from the C++ glue (%s)@." e.c_name m ; None)
  |> StrMap.of_list

(* The glue file of [e], and the line of its wrapper there (the first line
   that names it followed by a parenthesis), if found. *)
let cpp_glue_location (pkg : Pkg.t) (e : R_c_typing.Cpp_glue.export) =
  let file, _ = List.find (fun (_, f) -> f = e.flavor) R_c_typing.Cpp_glue.glue_files in
  let path = Filename.concat (Filename.concat pkg.root "src") file in
  let re = Str.regexp ("\\b" ^ Str.quote e.c_name ^ "[ \t]*(") in
  let line =
    match In_channel.with_open_text path In_channel.input_lines with
    | exception Sys_error _ -> None
    | lines ->
      List.find_mapi (fun i l ->
        match Str.search_forward re l 0 with
        | _ -> Some (i + 1) | exception Not_found -> None) lines
  in
  (path, line)

(* One [native_def] record per glue routine, typed at its glue type. Their
   C++ code is not analysed: [header_kind] [cpp_glue] tells them apart. *)
let report_cpp_glue rep (pkg : Pkg.t) conventions glue =
  let module R = Report in
  glue |> StrMap.iter (fun name ((e : R_c_typing.Cpp_glue.export), ty) ->
    let file, line = cpp_glue_location pkg e in
    let printed = R.one_line TyScheme.pp_short (TyScheme.mk_mono (GTy.mk ty)) in
    emit rep "native_def"
      [ ("name", R.S name) ; ("kind", R.S "function") ; ("file", R.S file) ;
        ("line", match line with Some l -> R.I l | None -> R.N) ; ("col", R.N) ;
        ("convention", opt_s (Option.map R_c_typing.Package.calling_convention_to_string
                                (StrMap.find_opt name conventions))) ;
        ("is_entry_point", R.B (StrMap.mem name conventions)) ;
        ("is_declaration", R.B false) ;
        ("calls", R.L []) ; ("status", R.S "typed") ; ("header_kind", R.S "cpp_glue") ;
        ("type", R.S printed) ;
        ("degenerate", R.B (R.degenerate ty)) ;
        ("any_args", R.L (R.any_args printed)) ;
        ("error_title", R.N) ; ("error_detail", R.N) ;
        (* Not inferred: no time, so that it stays out of the timings. *)
        ("elapsed_sec", R.N) ] ;
    bump rep "native_n_typed")

(* ===== [--filter] ===== *)

(* The functions [--filter] keeps: R functions, and native functions by their
   C name. [unknown]: the names that match no function. *)
type selection = { r_defs : StrSet.t ; c_names : StrSet.t ; unknown : string list }

(* A node of the call graph of the package: an R function or a native
   function (C name). *)
type node = R of string | C of string

(* The functions [--filter names] keeps: the functions named and their
   callees, transitively, across R and native code. With [with_callers], also
   the callers of the functions named, transitively, and their callees.

   An R function calls the R functions it uses and the native functions it
   reaches with [.Call] and the like; a native function calls the native
   functions it uses ([c_defs]). A name can be prefixed with [r:] (an R
   function) or [c:] (a native function, by its C name or by the symbol used
   in [.Call]); without a prefix, it names both when both exist. *)
let select (pkg : Pkg.t) files (c_defs : C_deps.fundef list) ~with_callers names =
  let defs = List.concat_map (fun f -> f.defs) files in
  let c_name (n : R_deps.native_call) = Pkg.native_symbol pkg n.convention n.symbol in
  let r_defs = Hashtbl.create 64 in
  List.iter (fun (d : R_deps.def) -> Option.iter (fun nm -> Hashtbl.add r_defs nm d) d.name) defs ;
  let c_calls = Hashtbl.create 64 in
  List.iter (fun (d : C_deps.fundef) -> Hashtbl.add c_calls d.name d.calls) c_defs ;
  (* The C names of the native functions reached with a symbol. *)
  let symbols = Hashtbl.create 64 in
  defs |> List.iter (fun (d : R_deps.def) ->
    d.natives |> List.iter (fun (n : R_deps.native_call) -> Hashtbl.replace symbols n.symbol (c_name n))) ;
  let callees = function
    | R nm ->
      Hashtbl.find_all r_defs nm |> List.concat_map (fun (d : R_deps.def) ->
        (StrSet.elements d.uses |> List.filter (Hashtbl.mem r_defs) |> List.map (fun m -> R m))
        @ List.map (fun n -> C (c_name n)) d.natives)
    | C nm -> Hashtbl.find_all c_calls nm |> List.concat |> List.map (fun m -> C m) in
  let named nm =
    let side, nm =
      match String.index_opt nm ':' with
      | Some 1 when nm.[0] = 'r' -> (`R, String.sub nm 2 (String.length nm - 2))
      | Some 1 when nm.[0] = 'c' -> (`C, String.sub nm 2 (String.length nm - 2))
      | _ -> (`Both, nm) in
    (if side <> `C && Hashtbl.mem r_defs nm then [ R nm ] else [])
    @ (if side <> `R && Hashtbl.mem c_calls nm then [ C nm ] else [])
    @ (match Hashtbl.find_opt symbols nm with
       | Some c when side <> `R && c <> nm -> [ C c ]
       | _ -> []) in
  let closure next start =
    let seen = Hashtbl.create 64 in
    let rec visit n =
      if not (Hashtbl.mem seen n) then (Hashtbl.add seen n () ; List.iter visit (next n)) in
    List.iter visit start ;
    Hashtbl.fold (fun n () acc -> n :: acc) seen [] in
  let start = List.concat_map named names in
  let start =
    if not with_callers then start else begin
      let callers = Hashtbl.create 64 in
      let add n = List.iter (fun m -> Hashtbl.add callers m n) (callees n) in
      Hashtbl.iter (fun nm _ -> add (R nm)) r_defs ;
      Hashtbl.iter (fun nm _ -> add (C nm)) c_calls ;
      closure (Hashtbl.find_all callers) start
    end in
  let kept = closure callees start in
  { r_defs = List.filter_map (function R nm -> Some nm | C _ -> None) kept |> StrSet.of_list ;
    c_names = List.filter_map (function C nm -> Some nm | R _ -> None) kept |> StrSet.of_list ;
    unknown = List.filter (fun nm -> named nm = []) names }

let run_native ?filter opts rep (pkg : Pkg.t) ~files entry_points =
  let module R = Report in
  let module Rn = R_c_typing.Runner in
  Mlsem.System.Config.infer_overload := true ;
  setup_include_dirs opts.include_dirs ;
  let glue = cpp_glue_types pkg in
  let glue_ty name = Option.map snd (StrMap.find_opt name glue) in
  let conventions = StrMap.of_list entry_points in
  (* Printing a type reads the type aliases, through [PEnv]. *)
  ignore (Mlsem.Types.PEnv.sequential_handler (R_c_typing.Defs.parsed_types_penv ())
            (fun () -> report_cpp_glue rep pkg conventions glue) ()) ;
  (* The selection of [--filter], once the native functions are known. *)
  let select c_defs =
    Option.map (fun (names, with_callers) -> select pkg files c_defs ~with_callers names) filter in
  if pkg.c_files = [] then (glue_ty, R_c_typing.Defs.parsed_types_penv (), select [])
  else
    let module Runner = R_c_typing.Runner in
    let module PAst = R_c_typing.PAst in
    let module Idenv = Runner.Idenv in
    let opts_native = native_options opts in
    let visible _ = true in
    (* The outcomes NativeSem reports for the unit being checked: reset before
       each [infer_def], folded into one [native_def] record after it. *)
    let outcomes = ref [] in
    let on_outcome ~name:_ ~elapsed o = outcomes := (elapsed, o) :: !outcomes in
    let header = function
      | `Default -> "default" | `SimpleC -> "simple_c" | `DotC -> "dot_c" | `Define -> "define" in
    let pp_tys tys = R.one_line TyScheme.pp_short tys in
    let degenerate tys = TyScheme.get tys |> snd |> GTy.ub |> R.degenerate in
    (* A function that fails and is then bound at its C signature reports
       twice -- the failure, then [Fallback]. Folding the pair is what tells a
       substituted signature from a real inference. [timed_out] is the limit
       of tyr's own guard that fired, if any: NativeSem's internal timer is off
       under tyr, so its [Timeout] outcome never comes. *)
    let native_def ~kind ~file ~(past : PAst.top_level_unit) ~calls ~timed_out ~wall =
      let name = PAst.top_level_unit_name past in
      (* A C declaration of a glue routine (later's [src/init.c] declares
         them to register them): the routine is reported from its glue. *)
      if not (StrMap.mem name glue && C_deps.is_declaration past) then begin
      let outs = List.rev !outcomes in
      let typed = List.find_map (function
          | (e, Rn.Typed { header = h ; tys ; _ }) -> Some (e, h, tys) | _ -> None) outs in
      let fallback = List.find_map (function
          | (e, Rn.Fallback tys) -> Some (e, tys) | _ -> None) outs in
      let failure = List.find_map (function
          | (e, Rn.Untypeable { title ; descr }) -> Some (e, "untypeable", title, descr)
          | (e, Rn.Timeout s) -> Some (e, "timeout", Printf.sprintf "exceeded %g s" s, None)
          | (e, Rn.Internal m) -> Some (e, "internal", m, None)
          | _ -> None) outs in
      let status, hdr, ty, err, elapsed =
        if timed_out <> None then ("timeout", None, Option.map snd fallback, None, wall)
        else match typed, fallback, failure with
          | Some (e, h, tys), _, _ -> ("typed", Some (header h), Some tys, None, e)
          | None, Some (e, tys), f ->
            ("fallback", None, Some tys, Option.map (fun (_, _, t, d) -> (t, d)) f, e)
          | None, None, Some (e, st, t, d) -> (st, None, None, Some (t, d), e)
          | None, None, None -> ("skipped", None, None, None, wall)
      in
      let printed = Option.map pp_tys ty in
      emit rep "native_def"
        ([ ("name", R.S name) ; ("kind", R.S kind) ; ("file", R.S file) ] @ pos_fields (fst past) @
         [ ("convention", opt_s (Option.map R_c_typing.Package.calling_convention_to_string
                                   (StrMap.find_opt name conventions))) ;
           ("is_entry_point", R.B (StrMap.mem name conventions)) ;
           ("is_declaration", R.B (C_deps.is_declaration past)) ;
           ("calls", R.L calls) ; ("status", R.S status) ; ("header_kind", opt_s hdr) ;
           ("type", opt_s printed) ;
           ("degenerate", R.B (match ty with Some t -> degenerate t | None -> false)) ;
           ("any_args", R.L (match printed with Some p -> R.any_args p | None -> [])) ;
           ("error_title", opt_s (Option.map fst err)) ;
           ("error_detail", opt_s (Option.bind err snd)) ;
           ("elapsed_sec", R.F elapsed) ; ("limit", limit_field timed_out) ]) ;
      if kind = "function" then bump rep ("native_n_" ^ status)
      end
    in
    let selection = ref None in
    let run () =
      let t0 = Unix.gettimeofday () in
      let pasts = Runner.parse_files opts_native pkg.c_files in
      emit rep "phase"
        [ ("name", R.S "c_parsing") ; ("elapsed_sec", R.F (Unix.gettimeofday () -. t0)) ;
          ("count", R.I (List.length pasts)) ] ;
      (* What the package's C functions and macros may do to the attributes of
         the R values given to them: a call widens those only as far as that
         (cf. NativeSem's [Summaries]). *)
      let summaries = R_c_typing.Summaries.of_pasts pasts in
      (* [infer_def]'s [Include] arm recurses over every item of a system
         header. Those never reach the hook, so they are counted, not listed. *)
      let n_include_items = ref 0 in
      pasts |> List.iter (fun (file, past) ->
        past |> List.iter (function
          | _, PAst.Include items -> n_include_items := !n_include_items + List.length items
          | _ -> ()) ;
        emit rep "file"
          [ ("side", R.S "c") ; ("role", R.S "package") ; ("path", R.S file) ;
            ("parsed", R.B true) ; ("parse_error", R.N) ;
            ("n_defs", R.I (List.length (List.filter C_deps.is_fundef past))) ]) ;
      emit rep "phase"
        [ ("name", R.S "include_items") ; ("elapsed_sec", R.N) ; ("count", R.I !n_include_items) ] ;

      (* Every type declaration must be known before any global is typed: a
         global declared in a file that does not see the struct body would
         otherwise be registered with an empty record, and the later, complete
         declaration cannot upgrade it. *)
      let rec collect_type_decls decl item =
        match item with
        | _, PAst.TypeDecl (name, ty) ->
          R_c_typing.Ast.DeclMap.add name (PAst.resolve_ctype decl ty) decl
        | _, PAst.Include items -> List.fold_left collect_type_decls decl items
        | _ -> decl
      in
      let decl =
        List.fold_left
          (fun decl (_, past) -> List.fold_left collect_type_decls decl past)
          R_c_typing.Ast.DeclMap.empty pasts
      in

      (* A global defined in several translation units is a different variable
         in each; so is a [static] one. Both get a per-file identifier
         environment rather than the shared one. *)
      let conflicted =
        List.fold_left (fun acc (file, past) ->
          List.fold_left (fun acc item ->
            match item with
            | _, PAst.GlobalVar (PAst.Definition, name, _) ->
              StrMap.update name
                (fun fs -> Some (StrSet.add file (Option.value ~default:StrSet.empty fs)))
                acc
            | _ -> acc) acc past) StrMap.empty pasts
        |> StrMap.filter (fun _ fs -> StrSet.cardinal fs > 1)
      in

      (* Everything that is not a function definition, in source order. *)
      let idenv, env, decl, file_idenvs =
        List.fold_left (fun acc (file, past) ->
          List.fold_left (fun (idenv, env, decl, file_idenvs) item ->
            let internal =
              match item with
              (* A [static] in a header is in every file that includes it, each
                 with its own copy of the same definition. Local includes are
                 not followed, so bound in the header's own scope it would be
                 visible nowhere (utf8's [composition_*] tables, vctrs'
                 [args_start]): bind it package-wide. *)
              | _, PAst.GlobalVar (PAst.Static, _, _) -> not (Filename.check_suffix file ".h")
              | _, PAst.GlobalVar (PAst.Definition, _, _) ->
                StrMap.mem (PAst.top_level_unit_name item) conflicted
              | _ -> false
            in
            let kind =
              match item with
              | _, PAst.GlobalVar _ -> Some "global"
              | _, PAst.Define _ -> Some "define"
              | _, PAst.TypeDecl _ -> Some "typedecl"
              | _ -> None
            in
            outcomes := [] ;
            let t0 = Unix.gettimeofday () in
            let result =
              match item with
              | _, (PAst.Fundef _ | PAst.MacroDef _) -> (idenv, env, decl, file_idenvs)
              | _ when internal ->
                let own =
                  StrMap.find_opt file file_idenvs |> Option.value ~default:Idenv.empty in
                let own, env, decl =
                  Runner.infer_def ~summaries ~internal_scope:file ~force_internal_global:true
                    visible opts_native (own, env, decl) item
                in
                (idenv, env, decl, StrMap.add file own file_idenvs)
              | _ ->
                let idenv, env, decl =
                  Runner.infer_def ~summaries ~internal_scope:file visible opts_native
                    (idenv, env, decl) item
                in
                (idenv, env, decl, file_idenvs)
            in
            kind |> Option.iter (fun kind ->
              native_def ~kind ~file ~past:item ~calls:[] ~timed_out:None
                ~wall:(Unix.gettimeofday () -. t0)) ;
            result)
            acc past)
          (Idenv.empty, R_c_typing.Defs.initial_env (), decl, StrMap.empty) pasts
      in

      (* The function definitions, callees first, restricted to what the entry
         points reach. *)
      let fun_names = C_deps.fun_names pasts in
      let c_defs = C_deps.fundefs ~fun_names pasts in
      let sel = select c_defs in
      selection := sel ;
      let defs =
        match sel with
        | Some s -> List.filter (fun (d : C_deps.fundef) -> StrSet.mem d.name s.c_names) c_defs
        | None -> C_deps.reachable ~roots:(List.map fst entry_points) c_defs
      in
      let groups = schedule defs in
      let ordered = List.concat_map snd groups in
      Hashtbl.replace rep.stats "native_n_functions" (List.length ordered) ;
      let t0 = Unix.gettimeofday () in
      let type_def (idenv, env, decl) (d : C_deps.fundef) =
          let own =
            StrMap.find_opt d.file file_idenvs |> Option.value ~default:Idenv.empty in
          let unchanged =
            (Idenv.union (fun _ local _global -> Some local) own idenv, env, decl) in
          outcomes := [] ;
          let t1 = Unix.gettimeofday () in
          let (idenv', env, decl), timed_out =
            Timeout.guard' opts.timeout ~name:d.name ~unchanged (fun () ->
              Runner.infer_def ~summaries ~internal_scope:d.file
                ~convention:(StrMap.find_opt d.name conventions)
                ?arg_types:(Pkg.registered_arg_types pkg d.name)
                visible opts_native unchanged d.past)
          in
          (* A function that ran out of time is still bound, at its declared C
             signature, as NativeSem does when inference fails: left unbound,
             its callers would report an unbound variable, and the branches
             calling it would be pruned from their domains. *)
          let idenv', env, decl =
            if timed_out <> None && opts_native.fallback_c_signature then
              Runner.bind_c_signature (visible d.name) (idenv', env, decl) d.past
            else (idenv', env, decl)
          in
          native_def ~kind:"function" ~file:d.file ~past:d.past ~calls:d.calls ~timed_out
            ~wall:(Unix.gettimeofday () -. t1) ;
          let idenv =
            let key = Runner.binding_name d.past in
            match Idenv.find_opt key idenv' with
            | Some v -> Idenv.add key v idenv
            | None -> idenv
          in
          (idenv, env, decl)
      in
      let idenv, env, _ =
        List.fold_left (fun acc (cycle, defs) ->
          (* In a cycle, whichever member is typed first calls the others
             before they are typed: bind them all at their declared C
             signatures first, each typed member then replacing its own. *)
          let acc =
            if cycle && opts_native.fallback_c_signature then
              List.fold_left (fun acc (d : C_deps.fundef) ->
                  Runner.bind_c_signature false acc d.past) acc defs
            else acc
          in
          List.fold_left type_def acc defs)
          (idenv, env, decl) groups
      in
      emit rep "phase"
        [ ("name", R.S "native_functions") ; ("elapsed_sec", R.F (Unix.gettimeofday () -. t0)) ;
          ("count", R.I (List.length ordered)) ] ;
      (idenv, env)
    in
    let (idenv, env), penv =
      with_void_ty Mlsem.Types.Ty.unit (fun () -> with_native_hooks (fun () ->
        with_outcome_hook on_outcome (fun () ->
          Mlsem.Types.PEnv.sequential_handler (R_c_typing.Defs.parsed_types_penv ()) run ())))
    in
    (* A routine registered with the types of its arguments and with no C
       prototype, such as a Fortran subroutine, has the type they give. One
       defined in C++ glue has the type of its glue first: C can only declare
       it, at SEXP types that say nothing (later's [src/init.c]). *)
    let lookup name =
      match glue_ty name with
      | Some ty -> Some ty
      | None ->
      match Runner.find_existing_binding name idenv env with
      | Some (_, tys) -> Some Mlsem.Types.(TyScheme.get tys |> snd |> GTy.ub)
      | None ->
        Option.bind (Pkg.registered_arg_types pkg name) (fun arg_types ->
            try Some (R_c_typing.C_interface.dotC_of_arg_types arg_types)
            with Failure _ -> None)
    in
    (lookup, penv, !selection)

(* ===== Pipeline ===== *)

(* What tyr resolved, without running either checker. *)
let report_deps opts (pkg : Pkg.t) entry_points files =
  let defined =
    files |> List.concat_map (fun f -> f.defs)
    |> List.filter_map (fun (d : R_deps.def) -> d.name)
    |> StrSet.of_list
  in
  Format.printf "R files (dependency order):@." ;
  files |> List.iter (fun f ->
    Format.printf "  %s@." (Filename.basename f.path) ;
    f.defs |> List.iter (fun (d : R_deps.def) ->
      let name = Option.value ~default:"<statement>" d.name in
      (* Only the dependencies on the package's own definitions: everything
         else comes from base R or an imported package. *)
      let r_deps =
        StrSet.inter d.uses defined |> StrSet.remove name |> StrSet.elements in
      let natives = d.natives |> List.map (fun (n : R_deps.native_call) ->
        Printf.sprintf ".%s(%s)"
          (R_c_typing.Package.calling_convention_to_string n.convention)
          n.symbol) in
      match r_deps @ natives with
      | [] -> ()
      | deps -> Format.printf "    %s -> %s@." name (String.concat ", " deps))) ;
  Format.printf "@." ;
  (* The native side is resolved here too, by the same means: parse, collect
     what each function references, order callees first. *)
  Format.printf "Native functions (dependency order):@." ;
  let pasts = R_c_typing.Runner.parse_files opts.native pkg.c_files in
  let fun_names = C_deps.fun_names pasts in
  let defs =
    C_deps.fundefs ~fun_names pasts |> C_deps.reachable ~roots:(List.map fst entry_points) in
  schedule defs |> List.concat_map snd
  |> List.iter (fun (d : C_deps.fundef) ->
      match d.calls with
      | [] -> Format.printf "  %s (%s)@." d.name (Filename.basename d.file)
      | calls ->
        Format.printf "  %s (%s) -> %s@." d.name (Filename.basename d.file)
          (String.concat ", " calls))

let run opts root =
  Driver.gradual := opts.gradual ;
  R_c_typing.Runner.fallback_mode := opts.fallback_mode ;
  let module R = Report in
  let rep = { r = R.create opts.report ; stats = Hashtbl.create 32 ;
              collect = opts.fuzz <> None || opts.typedecl <> None || opts.typedecl_dir <> None ; typed = [] } in
  let started = Unix.gettimeofday () in
  let body () =
    let pkg = Pkg.scan root in
    let typeshed = Pkg.typeshed_files opts.typeshed pkg in
    let prelude =
      opts.prelude @ List.concat_map (fun (_, files) ->
          List.map (fun (f : Pkg.typeshed_file) -> f.ts_file) files) typeshed in
    (* Provenance comes from the image (see the Dockerfile): absent locally. *)
    let prov k = opt_s (Sys.getenv_opt k) in
    emit rep "run"
      [ ("schema", R.I 1) ; ("package", R.S (Filename.basename root)) ; ("root", R.S root) ;
        ("mode", R.S (if opts.gradual then "gradual" else "strict")) ;
        ("gradual", R.B opts.gradual) ;
        ("timeout", (match opts.timeout with Some t -> R.F t | None -> R.N)) ;
        ("memory_limit_gb", (match !Timeout.memory_limit with Some l -> R.F l | None -> R.N)) ;
        ("prelude", R.L prelude) ;
        (* One entry per file: [pkg version], followed by the directory
           when it is not the first one. *)
        ("typeshed", R.L (typeshed |> List.concat_map (fun (p, files) ->
             files |> List.map (fun (f : Pkg.typeshed_file) ->
               (match f.ts_version with Some v -> p ^ " " ^ v | None -> p)
               ^ (match opts.typeshed with
                  | d :: _ when d = f.ts_dir -> ""
                  | _ -> " (" ^ f.ts_dir ^ ")"))))) ;
        ("typeshed_dirs", R.L opts.typeshed) ;
        ("typeshed_check", R.B opts.typeshed_check) ;
        ("imports", R.L (Pkg.imported_packages pkg)) ;
        ("fallback_c_signature", R.B opts.native.fallback_c_signature) ;
        ("fallback_mode", R.S (if not opts.native.fallback_c_signature then "none"
                               else match opts.fallback_mode with
                                 | R_c_typing.Runner.All -> "all"
                                 | R_c_typing.Runner.Except_all_sexp -> "except-all-sexp")) ;
        ("log_times", R.B opts.native.log_times) ; ("prefix", R.S pkg.prefix) ;
        ("filter", (match opts.filter with Some l -> R.L l | None -> R.N)) ;
        ("with_callers", R.B opts.with_callers) ;
        ("n_r_files", R.I (List.length pkg.r_files)) ;
        ("n_c_files", R.I (List.length pkg.c_files)) ;
        ("prov_tyr", prov "TYR_SHA") ; ("prov_rsem", prov "RSEM_SHA") ;
        ("prov_nativesem", prov "NATIVESEM_SHA") ; ("prov_rstt", prov "RSTT_SHA") ;
        ("prov_pinned", prov "TYR_PINNED") ] ;
    let t0 = Unix.gettimeofday () in
    let files = List.filter_map (parse_r rep "package") pkg.r_files in
    let files = order_r_files files in
    emit rep "phase"
      [ ("name", R.S "r_parsing") ; ("elapsed_sec", R.F (Unix.gettimeofday () -. t0)) ;
        ("count", R.I (List.length files)) ] ;

    (* Native entry points, taken from the parsed R code rather than from a regex
       over the sources: every symbol reached by a [.Call]/[.C]/... anywhere in
       the package, under the name the C side gives it. *)
    let natives =
      files |> List.concat_map (fun f -> f.defs) |> R_deps.natives_of_defs in
    let entry_points =
      StrMap.bindings natives
      |> List.map (fun (r_name, conv) -> (Pkg.native_symbol pkg conv r_name, conv)) in
    natives |> StrMap.iter (fun r_name conv ->
      emit rep "entry_point"
        [ ("r_name", R.S r_name) ; ("symbol", R.S (Pkg.native_symbol pkg conv r_name)) ;
          ("convention", R.S (R_c_typing.Package.calling_convention_to_string conv)) ]) ;
    Hashtbl.replace rep.stats "n_ep" (StrMap.cardinal natives) ;
    (* For classifying an unbound R name: the package's own definitions, and
       the native symbols it reaches. Everything else is the prelude's. *)
    let defined =
      files |> List.concat_map (fun f -> f.defs)
      |> List.filter_map (fun (d : R_deps.def) -> d.name) |> StrSet.of_list in
    let native_syms = StrMap.bindings natives |> List.map fst |> StrSet.of_list in

    if opts.deps_only then report_deps opts pkg entry_points files
    else begin
      (* As Rsem's main, the class-overloads of every file are declared before
         any file is processed (cf. [Driver.declare_overloads]). A class must
         be declared before a type mentions it, and the [.ty] files and the
         native code can: so before the native phase, and before the [.ty]
         files are loaded. *)
      let prelude_files = List.filter_map (parse_r rep "prelude") prelude in
      (* A package in several [typeshed] directories: its later files lose
         the signatures of the functions an earlier one declares (cf.
         [Typeshed]). [merged]: for each later file, its package, its
         directory, its extras as they are, and the names it lost, with the
         directory that declares each of them. *)
      let merged =
        typeshed |> List.concat_map (fun (p, files) ->
          let parsed (ts : Pkg.typeshed_file) =
            List.find_opt (fun f -> f.path = ts.ts_file) prelude_files
            |> Option.map (fun f -> ts, f) in
          match List.filter_map parsed files with
          | [] | [ _ ] -> []
          | (first, f0) :: later ->
            let declared = Typeshed.Keys.elements (Typeshed.declared f0.extras)
                           |> List.map (fun k -> k, first.ts_dir) in
            let _, acc = List.fold_left (fun (declared, acc) ((ts : Pkg.typeshed_file), f) ->
                let keys = Typeshed.Keys.of_list (List.map fst declared) in
                let kept, dropped = Typeshed.without keys f.extras in
                let dropped = Typeshed.Keys.elements dropped
                              |> List.map (fun k -> k, List.assoc k declared) in
                let declared =
                  declared @ (Typeshed.Keys.elements (Typeshed.declared kept)
                              |> List.map (fun k -> k, ts.ts_dir)) in
                declared, (f.path, (p, ts.ts_dir, f.extras, kept, dropped)) :: acc)
                (declared, []) later in
            List.rev acc) in
      merged |> List.iter (fun (path, (p, dir, _, _, dropped)) ->
        emit rep "typeshed_merge"
          [ ("package", R.S p) ; ("file", R.S path) ; ("dir", R.S dir) ;
            ("n_overridden", R.I (List.length dropped)) ;
            ("overridden", R.L (List.map (fun ((_, name), _) -> name) dropped)) ]) ;
      let prelude_files = prelude_files |> List.map (fun f ->
          match List.assoc_opt f.path merged with
          | Some (_, _, _, kept, _) -> { f with extras = kept }
          | None -> f) in
      let ctx =
        List.fold_left (fun ctx f -> Driver.declare_overloads ctx (f.prog, f.extras))
          Driver.initial_ctx (prelude_files @ files) in
      (* Then the S3 methods of the package (cf. [S3]): the generics they
         implement (the package's own, or those of R's packages the prelude
         does not declare), and a class-overload per method. A declaration
         Rsem refuses (e.g. a class some type already mentions) is reported
         and skipped. *)
      let ctx =
        let progs = List.map (fun f -> f.prog) files in
        let methods, generics, skipped =
          S3.methods ~root ~prelude:(S3.prelude_generics prelude) progs in
        let declare what f ctx =
          try Ok (f ctx) with Failure msg | Invalid_argument msg -> Error (what ^ ": " ^ msg) in
        let ctx, failed =
          generics |> List.fold_left (fun (ctx, failed) (ns, g) ->
            match declare g (fun ctx -> Driver.add_method ctx ns g None) ctx with
            | Ok ctx -> ctx, failed
            | Error e -> ctx, StrMap.add g e failed) (ctx, StrMap.empty) in
        let ctx = methods |> List.fold_left (fun ctx (m : S3.t) ->
          let (ns, g) = m.generic in
          let status, ctx =
            match StrMap.find_opt g failed with
            | Some e -> e, ctx
            (* [default] is not a class: Rsem adds the default method [g.default]
               to the generic [g] once declared (cf. [MetaEnv.generic_of_default]). *)
            | None when m.cls = "default" -> "default method", ctx
            | None ->
              match declare m.fn (fun ctx -> Driver.add_class ctx ns g m.cls) ctx with
              | Ok ctx -> "declared", ctx
              | Error e -> e, ctx in
          emit rep "s3_method"
            [ ("generic", R.S g) ; ("class", R.S m.cls) ; ("function", R.S m.fn) ;
              ("registered", R.B m.registered) ; ("status", R.S status) ] ;
          if status = "declared" then bump rep "n_s3_declared" ;
          ctx) ctx in
        skipped |> List.iter (fun (((ns, g), cls, fn), reason) ->
          emit rep "s3_method"
            [ ("generic", R.S (match ns with Some ns -> ns ^ "::" ^ g | None -> g)) ;
              ("class", R.S cls) ; ("function", R.S fn) ; ("registered", R.B true) ;
              ("status", R.S ("skipped: " ^ reason)) ]) ;
        ctx in
      (try MetaEnv.declare_classes ctx.Driver.tenv
       with e -> Format.printf "tyr: declaring the classes: %s@.@." (Printexc.to_string e)) ;
      ignore (R_c_typing.Defs.parsed_types_penv ()) ;
      emit rep "phase"
        [ ("name", R.S "load_ty") ; ("elapsed_sec", R.F !R_c_typing.Defs.ty_load_time) ] ;

      Format.printf "@.@{<bold>===== Native code =====@}@.@." ;
      let filter = Option.map (fun names -> (names, opts.with_callers)) opts.filter in
      let native_ty, penv, selection = run_native ?filter opts rep pkg ~files entry_points in
      selection |> Option.iter (fun s ->
        s.unknown |> List.iter (fun nm ->
          Format.printf "tyr: --filter: no R or native function named %s@.@." nm)) ;
      (* The native functions the R code can call. With [--filter], only the
         ones it keeps. *)
      let linked = match selection with
        | None -> natives
        | Some s ->
          StrMap.filter (fun r_name conv ->
              StrSet.mem (Pkg.native_symbol pkg conv r_name) s.c_names) natives in

      Format.printf "@.@{<bold>===== R code =====@}@.@." ;
      (* Everything below prints types, which needs the printing environment the
         native phase produced (it holds the [.ty] aliases). *)
      Mlsem.Types.PEnv.sequential_handler penv (fun () ->
        (* [--typeshed-check]: for each package whose later files lost
           signatures, the context of its later files alone, with all their
           signatures, built where its first file is processed. *)
        let check_ctxs = ref [] in
        let check_before ctx path =
          if opts.typeshed_check then
            typeshed |> List.iter (fun (p, (files : Pkg.typeshed_file list)) ->
              let later = merged |> List.filter (fun (_, (p', _, _, _, dropped)) ->
                  p' = p && dropped <> []) in
              match files with
              | first :: _ when first.ts_file = path && later <> [] ->
                let ctx = List.fold_left (fun ctx (path', (_, _, extras, _, _)) ->
                    match List.find_opt (fun f -> f.path = path') prelude_files with
                    | None -> ctx
                    | Some f -> try Driver.process ctx (f.prog, extras) with _ -> ctx)
                    ctx later in
                check_ctxs := (later, ctx) :: !check_ctxs
              | _ -> ()) in
        let t_check = ref 0. in
        let ctx =
          List.fold_left (fun ctx f ->
            let t0 = Unix.gettimeofday () in
            check_before ctx f.path ;
            t_check := !t_check +. (Unix.gettimeofday () -. t0) ;
            Format.printf "@.@{<bold>===== prelude %s =====@}@." f.path ;
            process_r_file ?timeout:opts.timeout rep ~role:"prelude" ~defined ~native_syms ctx f)
            ctx prelude_files
        in
        if opts.typeshed_check then begin
          let t0 = Unix.gettimeofday () in
          let scheme ctx (ns, name) =
            match MetaEnv.ns_find ns name ctx.Driver.tenv with
            | Some v -> (try Some (MetaEnv.get v ctx.Driver.tenv) with _ -> None)
            | None -> None in
          let pp s = Report.one_line TyScheme.pp_short s in
          !check_ctxs |> List.rev |> List.iter (fun (later, cctx) ->
            later |> List.iter (fun (_, (p, dir, _, _, dropped)) ->
              dropped |> List.iter (fun (((ns, name) as k), kept_dir) ->
                let relation, kept, other =
                  match scheme ctx k, scheme cctx k with
                  | Some s1, Some s2 ->
                    (match Typeshed.compare s1 s2 with
                     | Typeshed.Equivalent -> None, pp s1, pp s2
                     | First_leq -> Some "the kept one is a subtype", pp s1, pp s2
                     | Second_leq -> Some "the overridden one is a subtype", pp s1, pp s2
                     | Unrelated -> Some "unrelated", pp s1, pp s2
                     | exception e -> Some ("not compared: " ^ Printexc.to_string e), pp s1, pp s2)
                  | None, _ -> Some "not compared: no kept signature", "", ""
                  | _, None -> Some "not compared: no overridden signature", "", "" in
                bump rep "n_typeshed_checked" ;
                relation |> Option.iter (fun relation ->
                  Format.printf "tyr: typeshed: %s::%s from %s is not equivalent to the one \
                                 from %s (%s)@.  kept: %s@.  overridden: %s@.@."
                    ns name kept_dir dir relation kept other ;
                  emit rep "typeshed_mismatch"
                    [ ("package", R.S p) ; ("name", R.S name) ;
                      ("kept_dir", R.S kept_dir) ; ("overridden_dir", R.S dir) ;
                      ("relation", R.S relation) ;
                      ("kept", R.S kept) ; ("overridden", R.S other) ])))) ;
          emit rep "phase"
            [ ("name", R.S "typeshed_check") ;
              ("elapsed_sec", R.F (!t_check +. Unix.gettimeofday () -. t0)) ]
        end ;
        (* The package's imports, once the signatures of the packages it
           imports are declared (in the preludes), and before its own code:
           [MetaEnv.ns_import] takes a snapshot of each namespace. *)
        (* [import(pkg)] imports what [pkg] exports, when r-typeshed lists it:
           its names without a signature are then unbound [pkg::name]s
           rather than looked up in base. Otherwise, only its names with a
           signature are known. *)
        let exports p = Pkg.typeshed_exports opts.typeshed p in
        let tenv = List.fold_left (fun tenv -> function
            | Pkg.Import (p, except) ->
              (match exports p with
               | Some names -> MetaEnv.ns_import ~names ~except p tenv
               | None -> MetaEnv.ns_import ~except p tenv)
            | Pkg.ImportFrom (p, names) -> MetaEnv.ns_import ~names p tenv)
            ctx.Driver.tenv pkg.imports in
        (* Its own [pkg::name] calls reach its definitions. *)
        let tenv = MetaEnv.set_self pkg.name tenv in
        let ctx = { ctx with Driver.tenv = tenv } in
        (* Bind each native symbol under its R-visible name, with its C type
           adapted to an R calling convention. A routine called through [.C]
           or [.Fortran] is bound to helpers instead, one per parameter (cf.
           [Link.dotcode_call]), chosen from the kinds of its parameters. *)
        let ctx, known, dotcode =
          StrMap.fold (fun r_name conv (ctx, known, dotcode) ->
            let c_name = Pkg.native_symbol pkg conv r_name in
            let native = native_ty c_name in
            let pp_ty ty = R.one_line Mlsem.Types.Ty.pp ty in
            let native_printed = Option.map pp_ty native in
            match conv with
            | R_c_typing.Package.C | R_c_typing.Package.Fortran ->
              let conv = if conv = R_c_typing.Package.C then ".C" else ".Fortran" in
              let d = Option.bind native Link.dotcode_kinds_of_native
                      |> Option.map (fun kinds ->
                        { Link.name = Link.dotcode_name conv r_name ; kinds }) in
              (* A name the signature syntax cannot spell is not bound. *)
              let bound = Option.bind d (fun d ->
                  try Some (Link.add_dotcode_helpers ctx d, d) with _ -> None) in
              let r_type (d : Link.dotcode) =
                Printf.sprintf "list(%s)"
                  (String.concat ", " (List.map Link.string_of_dotcode_kind d.kinds)) in
              emit rep "link"
                [ ("r_name", R.S r_name) ; ("symbol", R.S c_name) ;
                  ("native_typed", R.B (native <> None)) ;
                  ("native_type", opt_s native_printed) ;
                  ("convertible", R.B (d <> None)) ;
                  ("reject_reason",
                   (match native, d with
                    | None, _ -> R.S (Link.string_of_reject Link.No_native_type)
                    | Some _, None -> R.S (Link.string_of_reject Link.Not_a_dotcode_routine)
                    | _, Some _ -> R.N)) ;
                  ("bound", R.B (bound <> None)) ;
                  ("r_type", opt_s (Option.map r_type d)) ;
                  ("degenerate", R.B false) ;
                  (* The R side passes these arguments as they are: they are
                     typed [any] where the C routine's are. *)
                  ("any_args", R.L (match native_printed with Some p -> R.any_args p | None -> [])) ] ;
              (match bound with
               | None ->
                 Format.printf "%s: no native type available@.@." r_name ;
                 (ctx, known, dotcode)
               | Some (ctx, d) ->
                 bump rep "n_ep_linked" ;
                 Format.printf "%s: %s@.@." r_name (r_type d) ;
                 (ctx, known, StrMap.add r_name d dotcode))
            | R_c_typing.Package.Call | R_c_typing.Package.External ->
              let charsxp = match native with
                | Some ty -> Link.charsxp_positions ty | None -> [] in
              let result =
                match native with
                | None -> Error Link.No_native_type
                | Some ty -> Link.r_type_of_native' ~allow_charsxp:opts.allow_charsxp ty in
              (* A parameter or result that can only be a CHARSXP, which R code
                 cannot pass or get: the routine was perhaps written for them
                 on purpose, and its R binding would be wrong either way. *)
              if charsxp <> [] then
                Printf.eprintf "tyr: warning: %s (%s): %s can only be a CHARSXP; %s\n%!"
                  r_name c_name (String.concat ", " charsxp)
                  (if opts.allow_charsxp then "bound with p(CHR) (--allow-charsxp)"
                   else "not bound (--allow-charsxp binds it)") ;
              let r_printed = Result.to_option result |> Option.map pp_ty in
              emit rep "link"
                [ ("r_name", R.S r_name) ; ("symbol", R.S c_name) ;
                  ("native_typed", R.B (native <> None)) ;
                  ("native_type", opt_s native_printed) ;
                  ("convertible", R.B (Result.is_ok result)) ;
                  ("reject_reason",
                   (match result with Error r -> R.S (Link.string_of_reject r) | Ok _ -> R.N)) ;
                  ("charsxp", R.L charsxp) ;
                  ("bound", R.B (Result.is_ok result)) ;
                  ("r_type", (match r_printed with Some p -> R.S p | None -> R.N)) ;
                  ("degenerate", R.B (match result with Ok ty -> R.degenerate ty | Error _ -> false)) ;
                  ("any_args", R.L (match r_printed with Some p -> R.any_args p | None -> [])) ] ;
              match result with
              | Error _ ->
                Format.printf "%s: no native type available@.@." r_name ;
                (ctx, known, dotcode)
              | Ok ty ->
                bump rep "n_ep_linked" ;
                let gty = Mlsem.Types.GTy.mk ty in
                add_typed rep r_name (Some c_name) gty ;
                Format.printf "%s: @[%a@]@.@." r_name Mlsem.Types.GTy.pp gty ;
                (Driver.bind ctx r_name gty, StrSet.add r_name known, dotcode))
            linked (ctx, StrSet.empty, StrMap.empty)
        in
        let known n = StrSet.mem n known in
        let dotcode n = StrMap.find_opt n dotcode in
        (* The LLM fallback runs in either mode; in gradual mode, an unbound
           name rules nothing out (cf. [unbound_callees]). *)
        let llm =
          opts.llm |> Option.map (fun llm ->
            { llm ; root ; r_files = List.map (fun (f : r_file) -> f.path) files }) in
        let files =
          List.map (fun f -> { f with prog = Link.rewrite_native_calls ~dotcode known f.prog }) files in
        let process ~mode ctx f =
          process_r_file ?timeout:opts.timeout ?llm ~self:pkg.name ~mode rep ~role:"package"
            ~defined ~native_syms ctx f in
        (* The annotations of every file first, so that a signature is known
           wherever its name is used. The annotations of local variables are
           claimed by position in their file: each file keeps its own (cf.
           [Driver.claim_lannots]), and they are put back in the context while
           its definitions are checked. *)
        let lannots = Hashtbl.create 16 in
        let ctx =
          List.fold_left (fun ctx f ->
            let ctx = process ~mode:`Annotations { ctx with Driver.lannots = [] } f in
            Hashtbl.replace lannots f.path ctx.Driver.lannots ; ctx)
            { ctx with Driver.lannots = [] } files in
        (* Then the definitions, in an order across the files (cf.
           [order_items]). *)
        let typed_here = Hashtbl.create 16 in
        let current = ref None in
        List.fold_left (fun ctx (f, item) ->
          let ctx =
            if !current = Some f.path then ctx
            else begin
              Option.iter (fun p -> Hashtbl.replace lannots p ctx.Driver.lannots) !current ;
              current := Some f.path ;
              Format.printf "@.@{<bold>===== %s =====@}@." f.path ;
              { ctx with Driver.lannots =
                  Option.value ~default:[] (Hashtbl.find_opt lannots f.path) }
            end in
          let here = match Hashtbl.find_opt typed_here f.path with
            | Some r -> r
            | None -> let r = ref [] in Hashtbl.add typed_here f.path r ; r in
          process ~mode:(`Items ([ item ], here)) ctx f)
          { ctx with Driver.lannots = [] }
          (order_items files |> List.filter (fun (_, (_, (d : R_deps.def))) ->
             match selection, d.name with
             | None, _ -> true
             | Some s, Some nm -> StrSet.mem nm s.r_defs
             | Some _, None -> false))
        |> ignore ;
        opts.typedecl |> Option.iter (fun file ->
          let t0 = Unix.gettimeofday () in
          let written, skipped =
            Typedecl.write file ~package:(Fuzz.package_name root) (List.rev rep.typed) in
          Printf.eprintf "tyr: %d function type(s) written to %s, %d skipped\n%!"
            written file skipped ;
          emit rep "phase"
            [ ("name", R.S "typedecl") ; ("elapsed_sec", R.F (Unix.gettimeofday () -. t0)) ;
              ("count", R.I written) ]) ;
        opts.typedecl_dir |> Option.iter (fun dir ->
          let t0 = Unix.gettimeofday () in
          let package = Fuzz.package_name root in
          let exports, unreadable = Pkg.exports root ~defined:(StrSet.elements defined) in
          unreadable |> List.iter (fun p ->
            Printf.eprintf "tyr: --typedecl-dir: exportPattern(%S) cannot be read: \
                            every top-level name is listed as exported\n%!" p) ;
          let written, skipped =
            Typedecl.write_dir dir ~package ~version:(Pkg.description_field root "Version")
              ~mode:(if opts.gradual then "gradual" else "strict") ~exports
              (List.rev rep.typed) in
          Printf.eprintf "tyr: %d function type(s) written to %s, %d skipped; %d export(s)\n%!"
            written (List.fold_left Filename.concat dir [ "packages" ; package ]) skipped
            (List.length exports) ;
          emit rep "phase"
            [ ("name", R.S "typedecl_dir") ; ("elapsed_sec", R.F (Unix.gettimeofday () -. t0)) ;
              ("count", R.I written) ; ("n_exports", R.I (List.length exports)) ;
              ("unreadable_patterns", R.L unreadable) ]) ;
        opts.fuzz |> Option.iter (fun fopts ->
          Format.printf "@.@{<bold>===== Fuzzing =====@}@.@." ;
          let t0 = Unix.gettimeofday () in
          Fuzz.run fopts rep.r root (List.rev rep.typed) ;
          emit rep "phase"
            [ ("name", R.S "fuzz") ; ("elapsed_sec", R.F (Unix.gettimeofday () -. t0)) ;
              ("count", R.I (List.length rep.typed)) ])) ()
      |> ignore
    end ;
    let stats =
      Hashtbl.fold (fun k v acc -> (k, R.I v) :: acc) rep.stats [] |> List.sort compare in
    emit rep "summary"
      (stats @ [ ("elapsed_sec", R.F (Unix.gettimeofday () -. started)) ; ("complete", R.B true) ])
  in
  (* A run killed from outside has no [summary]; one that dies from inside
     gets a [crash] record before the exception propagates. *)
  (match body () with
   | () -> ()
   | exception e ->
     emit rep "crash"
       [ ("exn", R.S (Printexc.to_string e)) ; ("backtrace", R.S (Printexc.get_backtrace ())) ] ;
     R.close rep.r ; raise e) ;
  R.close rep.r
