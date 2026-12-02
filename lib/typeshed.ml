(** Signatures of a package from several r-typeshed directories.

    [--typeshed] can be given several times: the hand-written r-typeshed
    first, then caches of signatures inferred by [--typedecl] (in the same
    layout). A package can be in several of them. Its files are merged per
    function: a function declared in a directory is not declared by the later
    ones, which only add the functions the earlier ones lack. The later files
    cannot just be loaded after the earlier ones: Rsem takes two signatures of
    the same [pkg::name] as two overloads, i.e. intersects them.

    The merge works on the [#|] annotations of the parsed files, grouped as
    Rsem groups them ([Driver.annotations]): a line and its continuation
    lines. Only the signatures of qualified names ([#| pkg::name : t]) are
    merged; any other declaration (an alias, a method...) is kept. *)

module StrPair = struct
  type t = string * string
  let compare = compare
end
module Keys = Set.Make (StrPair)

type extra = Tree_sitter_r.CST.extra

(* The [#|] annotations of [extras] with the extras they span, in order, and
   the extras that are not annotations. The rule for continuation lines is
   [Driver.annotations']. A continuation line that continues nothing is an
   annotation of its own here: Rsem reports it. *)
let groups (extras : extra list) =
  let is_continuation str =
    String.length str >= 2 &&
    match str.[0], str.[1] with
    | ' ', (' ' | '\t') | '\t', _ -> true
    | _ -> false in
  (* In reverse order: (row of the last line, text, extras in reverse order). *)
  let annots, others =
    List.fold_left (fun (annots, others) (extra : extra) ->
      match extra with
      | `Comment (loc, (_, str)) when String.starts_with ~prefix:"#|" str ->
        let row = loc.Tree_sitter_run.Loc.start.row in
        let str = String.sub str 2 (String.length str - 2) in
        (match annots with
         | (row', text, es) :: rest when is_continuation str && row' = row - 1 ->
           (row, text ^ " " ^ String.trim str, extra :: es) :: rest, others
         | _ -> (row, str, [ extra ]) :: annots, others)
      | _ -> annots, extra :: others)
      ([], []) extras in
  List.rev_map (fun (_, text, es) -> text, List.rev es) annots, List.rev others

(* The qualified name an annotation declares a signature for, if it does. *)
let key text =
  match R_types.IO.parse_def text with
  | R_types.Sigs.NsSig (ns, name, _) -> Some (ns, name)
  | _ -> None
  | exception _ -> None

(* The qualified names [extras] declares a signature for. *)
let declared extras =
  fst (groups extras) |> List.filter_map (fun (text, _) -> key text) |> Keys.of_list

(* [extras] without the signatures of the names of [keys]: the extras kept,
   and the names dropped. *)
let without keys extras =
  let annots, others = groups extras in
  let kept, dropped =
    List.partition_map (fun (text, es) ->
      match key text with
      | Some k when Keys.mem k keys -> Right k
      | _ -> Left es) annots in
  (* The order of the extras does not matter to Rsem but for continuation
     lines, which stay together. *)
  others @ List.concat kept, Keys.of_list dropped

(* ===== Comparing the signatures of two directories ===== *)

module TyScheme = Mlsem.Types.TyScheme
module GTy = Mlsem.Types.GTy
module TVOp = Mlsem.Types.TVOp
module Arrow = Mlsem.Types.Arrow
open Rstt

(* The content of [ty], a function type, with argument lists that carry no
   identifier. rstt gives each argument list it builds an identifier of its
   own (in its [id] field, cf. [Arg.mk]): two signatures built from the same
   text are then unrelated, the domain of each excluding the identifier of
   the other. Rebuilt with [Arg.mk_polymorphic], an argument list has a
   variable for identifier instead, then replaced by any identifier. As is
   if [ty] is not made of arrows of argument lists. *)
let without_ids ty =
  let content = Gen.content ty in
  if Ty.is_empty content || not (Ty.leq content Arrow.any) then content
  else
    let before = Arg.polymorphic_vars () in
    match
      Arrow.dnf content |> List.map (List.map (fun (dom, cod) ->
          let dom = Arg.destruct dom |> List.map (function
              | Arg.DefSite a -> Arg.mk_polymorphic a
              | Arg.CallSite a -> Arg.mk' a) |> Ty.disj in
          dom, cod))
    with
    | exception (Invalid_argument _ | Not_found) -> content
    | dnf ->
      let ids = VarSet.diff (Arg.polymorphic_vars ()) before |> VarSet.elements in
      Subst.apply (Subst.of_list1 (List.map (fun v -> v, Ty.any) ids)) (Arrow.of_dnf dnf)

(* Some instance of [s1] is a subtype of [s2], whose variables are kept as
   they are (they stand for any type): for function types, a function of
   type [s1] can be used wherever [s2] is expected. The quantified variables
   of [s1] are renamed to fresh ones, which tallying may instantiate.
   Tallying is what makes the check costly. *)
let leq s1 s2 =
  let _, t1 = TyScheme.get_fresh s1 in
  let _, t2 = TyScheme.get s2 in
  let mono = Mlsem.Types.MVarSet.union (GTy.fv t2) (TyScheme.fv s1) in
  let c f = without_ids (f t1), without_ids (f t2) in
  TVOp.tally ~record:false mono [ c GTy.lb ; c GTy.ub ] <> []

type comparison = Equivalent | First_leq | Second_leq | Unrelated

let compare s1 s2 =
  match leq s1 s2, leq s2 s1 with
  | true, true -> Equivalent
  | true, false -> First_leq
  | false, true -> Second_leq
  | false, false -> Unrelated
