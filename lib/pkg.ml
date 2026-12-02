(** Layout of an R package: which sources belong to the R side, which to the
    native side, and how R names native symbols. *)

(* The C side is exactly what NativeSem already collects (headers first, and
   the transitive closure of [src/], since packages vendor helper libraries in
   subdirectories). *)
let get_c_files = R_c_typing.Package.get_c_files

let r_extensions = [ ".R" ; ".r" ; ".S" ; ".s" ; ".q" ]

let get_r_files path =
  let r_dir = Filename.concat path "R" in
  if not (Sys.file_exists r_dir && Sys.is_directory r_dir) then []
  else
    Sys.readdir r_dir |> Array.to_list
    |> List.filter (fun f -> List.exists (Filename.check_suffix f) r_extensions)
    (* R itself collates alphabetically unless the DESCRIPTION says otherwise;
       the dependency ordering computed later refines this. *)
    |> List.sort String.compare
    |> List.map (Filename.concat r_dir)

(* [useDynLib(lib, .registration = TRUE, .fixes = "PREFIX_")] prefixes the R
   variables bound to the registered routines, while the native symbols keep
   their bare name. Returns "" when there is no such declaration. *)
let native_prefix path =
  let namespace = Filename.concat path "NAMESPACE" in
  if not (Sys.file_exists namespace) then ""
  else
    try
      let content =
        In_channel.with_open_text namespace In_channel.input_lines
        |> String.concat "\n"
      in
      let re = Str.regexp "useDynLib.*\\.fixes[ \t]*=[ \t]*\"\\([^\"]+\\)\"" in
      ignore (Str.search_forward re content 0) ;
      Str.matched_group 1 content
    with _ -> ""

(* ===== Imports ===== *)

(* A directive of NAMESPACE: [import(pkg, except = ...)] or
   [importFrom(pkg, names...)]. *)
type import = Import of string * string list | ImportFrom of string * string list

(* NAMESPACE is R code, but its directives are plain calls whose arguments are
   names or strings: they are read from the text. [#] starts a comment outside
   strings. *)
let strip_comments text =
  let b = Buffer.create (String.length text) in
  let quote = ref None and comment = ref false in
  String.iter (fun c ->
    if !comment then (if c = '\n' then (comment := false ; Buffer.add_char b c))
    else match !quote with
      | Some q -> Buffer.add_char b c ; if c = q then quote := None
      | None ->
        if c = '#' then comment := true
        else (if c = '"' || c = '\'' || c = '`' then quote := Some c ; Buffer.add_char b c))
    text ;
  Buffer.contents b

(* Each call of [name] in [text]: its position, and its top-level arguments,
   as written. *)
let calls name text =
  let n = String.length text and l = String.length name in
  let is_ident c = c = '.' || c = '_' || ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9') in
  let rec args i depth quote cur acc =
    if i >= n then List.rev (String.trim cur :: acc), n
    else let c = text.[i] in
      match quote with
      | Some q -> args (i+1) depth (if c = q then None else quote) (cur ^ String.make 1 c) acc
      | None when c = '"' || c = '\'' || c = '`' -> args (i+1) depth (Some c) (cur ^ String.make 1 c) acc
      | None when c = '(' -> args (i+1) (depth+1) None (cur ^ "(") acc
      | None when c = ')' && depth = 0 -> List.rev (String.trim cur :: acc), i+1
      | None when c = ')' -> args (i+1) (depth-1) None (cur ^ ")") acc
      | None when c = ',' && depth = 0 -> args (i+1) depth None "" (String.trim cur :: acc)
      | None -> args (i+1) depth None (cur ^ String.make 1 c) acc
  in
  let rec find i acc =
    match String.index_from_opt text i name.[0] with
    | None -> List.rev acc
    | Some j when j + l < n && String.sub text j l = name
                  && (j = 0 || not (is_ident text.[j-1])) ->
      let k = ref (j + l) in
      while !k < n && (text.[!k] = ' ' || text.[!k] = '\t' || text.[!k] = '\n') do incr k done ;
      if !k < n && text.[!k] = '(' then
        let a, next = args (!k + 1) 0 None "" [] in
        find next ((j, List.filter (( <> ) "") a) :: acc)
      else find (j + 1) acc
    | Some j -> find (j + 1) acc
  in
  if n = 0 then [] else find 0 []

let unquote s =
  let s = String.trim s in
  let n = String.length s in
  if n >= 2 && (s.[0] = '"' || s.[0] = '\'' || s.[0] = '`') && s.[n-1] = s.[0]
  then String.sub s 1 (n - 2) else s

(* [c(a, "b")] or a single name. *)
let names_of s =
  let s = String.trim s in
  match calls "c" s with
  | [ (0, args) ] -> List.map unquote args
  | _ -> [ unquote s ]

(* The [import] and [importFrom] directives of NAMESPACE, in its order. An
   [import] may name several packages, and exclude names with [except]. *)
let imports path =
  let namespace = Filename.concat path "NAMESPACE" in
  if not (Sys.file_exists namespace) then []
  else
    let text = In_channel.with_open_text namespace In_channel.input_all |> strip_comments in
    let named arg = match String.index_opt arg '=' with
      | Some i -> Some (String.trim (String.sub arg 0 i), String.sub arg (i+1) (String.length arg - i - 1))
      | None -> None in
    let import args =
      let except = args |> List.find_map (fun a -> match named a with
          | Some ("except", v) -> Some (names_of v) | _ -> None) |> Option.value ~default:[] in
      args |> List.filter (fun a -> named a = None)
      |> List.map (fun p -> Import (unquote p, except)) in
    let import_from args =
      match List.filter (fun a -> named a = None) args with
      | p :: names -> [ ImportFrom (unquote p, List.map unquote names) ]
      | [] -> [] in
    (* Both directives, in the order of the file. *)
    let at name f = calls name text |> List.map (fun (j, a) -> j, f a) in
    at "import" import @ at "importFrom" import_from
    |> List.sort (fun (a, _) (b, _) -> compare a b) |> List.concat_map snd

(* ===== Exports ===== *)

(* A string literal of NAMESPACE, as R reads it: quotes removed, and each
   backslash escape undone (a doubled backslash, an escaped quote). *)
let string_value s =
  let s = unquote s in
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i < n then
      if s.[i] = '\\' && i + 1 < n then (Buffer.add_char b s.[i+1] ; go (i + 2))
      else (Buffer.add_char b s.[i] ; go (i + 1)) in
  go 0 ; Buffer.contents b

(* [re], an extended regular expression as R reads it (TRE, its default), as
   a [Str] one, for the subset NAMESPACE files use in [exportPattern]:
   anchors, [.], [*], [+], [?], alternatives, groups, bracket expressions
   with POSIX classes ([[:alpha:]]). [None] for anything else (a bound
   [{n,m}], an escape such as [\d]...). In a bracket expression, a backslash
   is dropped: [^[^\\.]] is meant as "not a dot" and an identifier has no
   backslash anyway. *)
let str_of_ere re =
  let n = String.length re in
  let b = Buffer.create (2 * n) in
  let classes = [ "alpha", "a-zA-Z" ; "alnum", "a-zA-Z0-9" ; "digit", "0-9" ;
                  "upper", "A-Z" ; "lower", "a-z" ; "space", " \t\n" ;
                  "punct", "-!\"#$%&'()*+,./:;<=>?@[\\^_`{|}~" ] in
  let exception Unsupported in
  (* After [\[]: the bracket expression up to its [\]], in [Str]'s syntax
     (the same as POSIX's, but for the classes). *)
  let rec bracket i first =
    if i >= n then raise Unsupported
    else match re.[i] with
      | ']' when not first -> Buffer.add_char b ']' ; i + 1
      | '^' when first && i > 0 && re.[i-1] = '[' -> Buffer.add_char b '^' ; bracket (i + 1) true
      | '[' when i + 1 < n && re.[i+1] = ':' ->
        (match String.index_from_opt re (i + 2) ':' with
         | Some j when j + 1 < n && re.[j+1] = ']' ->
           (match List.assoc_opt (String.sub re (i + 2) (j - i - 2)) classes with
            | Some r -> Buffer.add_string b r ; bracket (j + 2) false
            | None -> raise Unsupported)
         | _ -> raise Unsupported)
      | '\\' -> bracket (i + 1) first
      | c -> Buffer.add_char b c ; bracket (i + 1) false in
  let rec go i =
    if i < n then
      match re.[i] with
      | '(' | ')' | '|' as c -> Buffer.add_char b '\\' ; Buffer.add_char b c ; go (i + 1)
      | '{' | '}' -> raise Unsupported
      | '[' -> Buffer.add_char b '[' ; go (bracket (i + 1) true)
      | '\\' when i + 1 < n ->
        (match re.[i+1] with
         | '.' | '*' | '+' | '?' | '[' | ']' | '^' | '$' | '\\' as c ->
           Buffer.add_char b '\\' ; Buffer.add_char b c ; go (i + 2)
         | '(' | ')' | '|' | '{' | '}' as c -> Buffer.add_char b c ; go (i + 2)
         | _ -> raise Unsupported)
      | c -> Buffer.add_char b c ; go (i + 1) in
  match go 0 with
  | () -> Some (Str.regexp (Buffer.contents b))
  | exception (Unsupported | Failure _ | Invalid_argument _) -> None

(* The names the package at [path] exports, sorted, as [getNamespaceExports]
   would list them once installed: those of NAMESPACE's [export] and
   [exportMethods] (S4 generics) directives, and those of [defined] (the
   package's top-level definitions) that match one of its [exportPattern]s.
   Left out: the objects R adds for S4 classes and method tables
   ([.__C__km], [.__T__show:methods]), which no R code calls. Without NAMESPACE, every name of [defined]. The patterns that cannot
   be read are returned too: every name of [defined] is then exported, which
   may be too many. *)
let exports path ~defined =
  let namespace = Filename.concat path "NAMESPACE" in
  if not (Sys.file_exists namespace) then List.sort_uniq String.compare defined, []
  else
    let text = In_channel.with_open_text namespace In_channel.input_all |> strip_comments in
    let positional args = List.filter (fun a -> not (String.contains a '=')) args in
    let named = calls "export" text @ calls "exportMethods" text
                |> List.concat_map (fun (_, args) -> positional args |> List.map string_value) in
    let patterns = calls "exportPattern" text |> List.concat_map (fun (_, args) ->
        positional args |> List.map string_value) in
    let matching, unreadable =
      List.fold_left (fun (matching, unreadable) p ->
        match str_of_ere p with
        | Some re ->
          (* As [grepl]: a match anywhere in the name. *)
          let matches name =
            match Str.search_forward re name 0 with _ -> true | exception Not_found -> false in
          (List.filter matches defined @ matching, unreadable)
        | None -> defined @ matching, p :: unreadable)
        ([], []) patterns in
    List.sort_uniq String.compare (named @ matching), List.rev unreadable

(* The [field] of the package's DESCRIPTION, if it has one (on one line). *)
let description_field path field =
  let f = Filename.concat path "DESCRIPTION" in
  if not (Sys.file_exists f) then None
  else In_channel.with_open_text f In_channel.input_lines
       |> List.find_map (fun l ->
         match String.index_opt l ':' with
         | Some i when String.sub l 0 i = field ->
           Some (String.trim (String.sub l (i+1) (String.length l - i - 1)))
         | _ -> None)

(* The packages an R file reaches with [pkg::name] or [pkg:::name]. *)
let qualified_packages files =
  let re = Str.regexp "\\([A-Za-z][A-Za-z0-9._]*\\):::?" in
  files |> List.concat_map (fun f ->
    let text = try In_channel.with_open_text f In_channel.input_all with _ -> "" in
    let rec go i acc = match Str.search_forward re text i with
      | _ -> go (Str.match_end ()) (Str.matched_group 1 text :: acc)
      | exception Not_found -> acc in
    go 0 [])
  |> List.sort_uniq String.compare

(* ===== r-typeshed ===== *)

(* The version an r-typeshed directory's signatures are written for, from its
   METADATA file (DCF: [Version: 1.2.0]). *)
let typeshed_version dir =
  let f = Filename.concat dir "METADATA" in
  if not (Sys.file_exists f) then None
  else In_channel.with_open_text f In_channel.input_lines
       |> List.find_map (fun l ->
         match String.index_opt l ':' with
         | Some i when String.trim (String.sub l 0 i) = "Version" ->
           Some (String.trim (String.sub l (i+1) (String.length l - i - 1)))
         | _ -> None)

(* The name of the package: the [Package] field of its DESCRIPTION, or the name
   of its directory. *)
let package_name path =
  let f = Filename.concat path "DESCRIPTION" in
  let from_description =
    if not (Sys.file_exists f) then None
    else In_channel.with_open_text f In_channel.input_lines
         |> List.find_map (fun l ->
           match String.index_opt l ':' with
           | Some i when String.sub l 0 i = "Package" ->
             Some (String.trim (String.sub l (i+1) (String.length l - i - 1)))
           | _ -> None) in
  Option.value from_description ~default:(Filename.basename path)

(* The directory of [pkg] in r-typeshed (the checkout [dir]): packages/<pkg>,
   or <pkg> in a checkout from before packages/. *)
let typeshed_dir dir pkg =
  let packages = Filename.concat dir "packages" in
  if Sys.file_exists packages && Sys.is_directory packages
  then Filename.concat packages pkg else Filename.concat dir pkg

(* The names [pkg] exports, from its EXPORTS files in the r-typeshed
   directories [dirs] (one name per line): all the names they list, if one
   of them has one. *)
let typeshed_exports dirs pkg =
  let read dir =
    let f = Filename.concat (typeshed_dir dir pkg) "EXPORTS" in
    if not (Sys.file_exists f) then None
    else Some (In_channel.with_open_text f In_channel.input_lines
               |> List.map String.trim |> List.filter (( <> ) "")) in
  match List.filter_map read dirs with
  | [] -> None
  | lists -> Some (List.concat lists |> List.sort_uniq String.compare)

type t = {
  name : string ;
  root : string ;
  r_files : string list ;
  c_files : string list ;
  prefix : string ;      (* [.fixes] prefix of the R-visible symbol names *)
  registered : R_c_typing.Package.registered list ;   (* cf. [native_symbol] *)
  imports : import list ;   (* NAMESPACE's, in its order *)
}

let imported_packages pkg =
  pkg.imports |> List.map (function Import (p, _) | ImportFrom (p, _) -> p)

(* A signature file of a package in an r-typeshed directory. *)
type typeshed_file = { ts_dir : string ; ts_file : string ; ts_version : string option }

(* The signature files in the r-typeshed directories [dirs] of the packages
   [pkg] imports or reaches qualified, other than itself: for each package
   that has one, its files in the order of [dirs] (cf. [Typeshed]). *)
let typeshed_files dirs pkg =
  let self = pkg.name in
  imported_packages pkg @ qualified_packages pkg.r_files
  |> List.sort_uniq String.compare
  |> List.filter (fun p -> p <> self)
  |> List.filter_map (fun p ->
    let files = dirs |> List.filter_map (fun dir ->
      let d = typeshed_dir dir p in
      let f = Filename.concat d (p ^ ".R") in
      if Sys.file_exists f
      then Some { ts_dir = dir ; ts_file = f ; ts_version = typeshed_version d }
      else None) in
    if files = [] then None else Some (p, files))

(* The native symbol an R-visible name refers to, called through [conv]: the
   name without the [.fixes] prefix, mapped by the registration tables, whose
   entries can name a function differently ([{"vctrs_split", (DL_FUNC)
   &vec_split, 2}]). R looks an unregistered [.Fortran] routine [x] up as the
   symbol [x_]. *)
let native_symbol pkg conv name =
  let prefix = pkg.prefix in
  let name =
    if prefix <> "" && String.starts_with ~prefix name
    then String.sub name (String.length prefix) (String.length name - String.length prefix)
    else name in
  let module P = R_c_typing.Package in
  match List.find_opt (fun (r : P.registered) -> r.r_name = name && r.convention = conv)
          pkg.registered with
  | Some r -> r.c_name
  | None when conv = P.Fortran -> String.lowercase_ascii name ^ "_"
  | None -> name

(* The types a [.C]/[.Fortran] routine is registered with, if any. *)
let registered_arg_types pkg c_name =
  let module P = R_c_typing.Package in
  pkg.registered |> List.find_map (fun (r : P.registered) ->
    match r.convention with
    | P.C | P.Fortran when r.c_name = c_name -> r.arg_types
    | _ -> None)

let scan root =
  if not (Sys.file_exists root && Sys.is_directory root) then
    failwith (Printf.sprintf "Not a package directory: %s" root) ;
  { name = package_name root ; root ; r_files = get_r_files root ; c_files = get_c_files root ;
    prefix = native_prefix root ;
    registered = R_c_typing.Package.registered_routines root ;
    imports = imports root }
