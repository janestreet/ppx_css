open! Core
open! Ppxlib
open Css_parser
module Preprocess_arguments = Ppx_css_syntax.Preprocess_arguments

let mapper ~(f : Css_identifier.t -> Location.t -> string) =
  object
    inherit Css_parser.Traverse.map as super

    method! selector_with_loc (selector, selector_loc) =
      let selector =
        match selector with
        | Id (ident, flag) -> Selector.Id (f (Id ident) selector_loc, flag)
        | Class ident -> Class (f (Class ident) selector_loc)
        | other -> other
      in
      (selector, selector_loc) |> super#selector_with_loc

    (* Fetching custom css property declarations. This assumes that all custom property
       declarations are css variables, which is not always the case.

       We may want to consider parsing declarations with variants for custom and
       non-custom sometime in the future *)
    method! declaration (declaration : Declaration.t) =
      let (name, name_loc), comments = declaration.name in
      let name =
        match String.is_prefix name ~prefix:"--" with
        | true -> f (Variable name) name_loc
        | false -> name
      in
      let name = name, name_loc in
      let declaration = { declaration with name = name, comments } in
      super#declaration declaration

    (* Fetching all variables that refer to a custom css property. We may want to consider
       parsing css vars as their own thing in the future *)
    method! component_value (component_value : Component_value.t) =
      let component_value =
        match component_value with
        | Function
            ((("var", _) as fn_name_with_loc), (Ident (s, ident_loc), loc) :: remaining)
          when String.is_prefix s ~prefix:"--" ->
          let args : Component_value.t with_loc list =
            (Ident (f (Variable s) loc, ident_loc), loc) :: remaining
          in
          Component_value.Function (fn_name_with_loc, args)
        | _ -> component_value
      in
      super#component_value component_value
  end
;;

let map_stylesheet stylesheet ~f =
  let mapper = mapper ~f in
  Tuple2.map_fst stylesheet ~f:(Map.map ~f:mapper#rule)
;;

let map_rule rule ~f =
  let mapper = mapper ~f in
  mapper#rule rule
;;

(* Iterates over class, id, and variables in the file *)
let iter_identifiers stylesheet ~f =
  let f
    ((Css_identifier.Class identifier | Id identifier | Variable identifier) as case)
    _loc
    =
    f case;
    identifier
  in
  (ignore : Rule.t Rule_id.Map.t * location -> unit) (map_stylesheet stylesheet ~f)
;;

let raise_due_to_collision_with_existing_ident
  ~loc
  ~css_identifier
  ~ocaml_identifier
  ~other_matching_ocaml_identifier
  =
  Location.raise_errorf
    ~loc
    "Unsafe collision of names. Cannot rename css identifier '%s' to ocaml identifier \
     '%s' because an existing css identifier '%s' also maps to '%s'"
    css_identifier
    ocaml_identifier
    other_matching_ocaml_identifier
    ocaml_identifier
;;

let raise_due_to_collision_with_newly_minted_identifier
  ~loc
  ~other_matching_css_identifier
  ~css_identifier
  ~ocaml_identifier
  =
  Location.raise_errorf
    ~loc
    "Unsafe collisions of names. Two different css identifiers map to the same ocaml \
     identifier which might lead to unintended results. Both '%s' and '%s' map to '%s'"
    other_matching_css_identifier
    css_identifier
    ocaml_identifier
;;

let raise_if_identifier_collides_with_existing
  identifier
  ~loc
  ~css_identifier_to_ocaml_identifier
  ~ocaml_identifier_to_css_identifier
  =
  let ocaml_identifier = Css_identifier.extract_ocaml_identifier identifier in
  let css_identifier = Css_identifier.extract_css_identifier identifier in
  let other_matching_css_identifier =
    Hashtbl.find ocaml_identifier_to_css_identifier ocaml_identifier
  in
  let other_matching_ocaml_identifier =
    Hashtbl.find css_identifier_to_ocaml_identifier css_identifier
  in
  match
    ( `Check_ocaml_identifier other_matching_ocaml_identifier
    , `Check_css_identifier other_matching_css_identifier )
  with
  | `Check_ocaml_identifier (Some other_matching_ocaml_identifier), _
    when not (String.equal other_matching_ocaml_identifier ocaml_identifier) ->
    raise_due_to_collision_with_existing_ident
      ~loc
      ~css_identifier
      ~ocaml_identifier
      ~other_matching_ocaml_identifier
  | `Check_ocaml_identifier (Some _), _ -> ()
  | `Check_ocaml_identifier None, `Check_css_identifier None ->
    (* If there's no collision and there's no other matching css identifier, we need to
       add the current [css_identifier] to the hashmap to keep track of it
    *)
    Hashtbl.set
      ocaml_identifier_to_css_identifier
      ~key:ocaml_identifier
      ~data:css_identifier;
    Hashtbl.set
      css_identifier_to_ocaml_identifier
      ~key:css_identifier
      ~data:ocaml_identifier
  | `Check_ocaml_identifier _, `Check_css_identifier (Some other_matching_css_identifier)
    when not (String.equal other_matching_css_identifier css_identifier) ->
    (* If previously a different [css_identifier] mapped to this [ocaml_identifier], we
       will raise
    *)
    raise_due_to_collision_with_newly_minted_identifier
      ~loc
      ~other_matching_css_identifier
      ~css_identifier
      ~ocaml_identifier
  (* Otherwise, the same [css_identifier] is mapping to this [ocaml_identifier] so we
     don't need to raise *)
  | `Check_ocaml_identifier _, `Check_css_identifier _ -> ()
;;

let string_constant ~loc l =
  let open (val Ast_builder.make loc) in
  pexp_constant (Pconst_string (l, loc, Some ""))
;;

let raise_if_unused_dont_hash_identifiers
  ~loc
  ~unused_dont_hash_identifiers
  ~unused_allow_set
  =
  let unused_dont_hash_identifiers =
    Set.of_hash_set (module String) unused_dont_hash_identifiers
  in
  let identifier_allow_list =
    let { Preprocess_arguments.dont_hash; dont_hash_prefixes = _ } =
      Preprocess_arguments.get ()
    in
    Set.union_list (module String) [ dont_hash; unused_allow_set ]
  in
  match Set.is_subset unused_dont_hash_identifiers ~of_:identifier_allow_list with
  | true -> ()
  | false ->
    Location.raise_errorf
      ~loc
      "Unused keys: %s"
      (Sexp.to_string_hum ([%sexp_of: String.Set.t] unused_dont_hash_identifiers))
;;

let raise_if_unused_prefixes ~loc ~unused_prefixes =
  let prefix_allow_list =
    let { Preprocess_arguments.dont_hash = _; dont_hash_prefixes } =
      Preprocess_arguments.get ()
    in
    dont_hash_prefixes
  in
  match Set.is_subset unused_prefixes ~of_:prefix_allow_list with
  | true -> ()
  | false ->
    Location.raise_errorf
      ~loc
      "Unused prefixes: %s"
      (Sexp.to_string_hum ([%sexp_of: String.Set.t] unused_prefixes))
;;

let raise_if_unused_dont_hash_or_prefixes_or_collisions
  ~loc
  ~unused_allow_set
  ~unused_dont_hash
  ~unused_dont_hash_prefixes
  ~should_hash_identifier
  ~disable_hashing
  stylesheet
  =
  let css_identifier_to_ocaml_identifier = String.Table.create () in
  let ocaml_identifier_to_css_identifier = String.Table.create () in
  let unused_dont_hash = Set.to_list unused_dont_hash |> String.Hash_set.of_list in
  let unused_dont_hash_prefixes =
    Set.to_list unused_dont_hash_prefixes |> String.Hash_set.of_list
  in
  iter_identifiers stylesheet ~f:(fun identifier ->
    raise_if_identifier_collides_with_existing
      identifier
      ~loc
      ~css_identifier_to_ocaml_identifier
      ~ocaml_identifier_to_css_identifier;
    let css_identifier = Css_identifier.extract_css_identifier identifier in
    match should_hash_identifier identifier with
    | `Hash -> ()
    | `Dont_hash -> Hash_set.remove unused_dont_hash css_identifier
    | `Dont_hash_prefixes prefix -> Hash_set.remove unused_dont_hash_prefixes prefix);
  if not disable_hashing
  then (
    (* If we aren't hashing we don't really have to check to see if we're using these
       prefixes as we're probably running a test of some sort *)
    let unused_prefixes = String.Set.of_hash_set unused_dont_hash_prefixes in
    raise_if_unused_prefixes ~loc ~unused_prefixes;
    raise_if_unused_dont_hash_identifiers
      ~loc
      ~unused_dont_hash_identifiers:unused_dont_hash
      ~unused_allow_set)
;;

module Original_and_post_processed = struct
  type 'a t =
    { original : 'a
    ; post_processed : 'a
    }
end

module Transform = struct
  type result =
    { stylesheet : Rule.t Original_and_post_processed.t Rule_id.Map.t * location
    ; identifier_mapping : expression Css_identifier.Table.t
    ; hash : string
    }

  let generate_hash ~disable_hashing ~pos original_css_string =
    let filename = Ppx_here_expander.expand_filename pos.pos_fname in
    let hash_prefix = 10 in
    let hash =
      if disable_hashing
      then "HASHELIDED"
      else
        sprintf
          "%s:%d:%d:%s"
          filename
          pos.pos_lnum
          (pos.pos_cnum - pos.pos_bol)
          original_css_string
        |> Md5.digest_string
        |> Md5.to_hex
    in
    String.prefix hash hash_prefix
  ;;

  let f
    ~pos_for_hashing
    ~original_css_string
    ~should_hash_identifier
    ~disable_hashing
    parsed
    =
    let hash = generate_hash ~disable_hashing original_css_string ~pos:pos_for_hashing in
    let identifier_mapping = Css_identifier.Table.create () in
    let stylesheet =
      Tuple2.map_fst parsed ~f:(fun original_stylesheet ->
        Map.map original_stylesheet ~f:(fun original_rule ->
          let post_processed_rule =
            map_rule original_rule ~f:(fun identifier loc ->
              let css_identifier = Css_identifier.extract_css_identifier identifier in
              let ret =
                match should_hash_identifier identifier with
                | `Hash -> sprintf "%s_hash_%s" css_identifier hash
                | `Dont_hash | `Dont_hash_prefixes _ -> css_identifier
              in
              Hashtbl.update identifier_mapping identifier ~f:(fun prev ->
                match prev with
                | None -> string_constant ~loc ret
                | Some prev -> prev);
              ret)
          in
          { Original_and_post_processed.original = original_rule
          ; post_processed = post_processed_rule
          }))
    in
    { stylesheet; identifier_mapping; hash }
  ;;
end

let get_all_identifiers stylesheet =
  let out = Css_identifier.Hash_set.create () in
  iter_identifiers stylesheet ~f:(fun identifier -> Hash_set.add out identifier);
  Css_identifier.Set.of_hash_set out
;;

module For_testing = struct
  let map_style_sheet s ~f = map_stylesheet s ~f
end
