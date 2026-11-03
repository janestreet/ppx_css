open! Core
open! Ppxlib
open Css_parser

type t =
  { original_declaration_string : string loc
  ; inferred_do_not_hash : string list
  ; anonymous_variables : Anonymous_variable.Collection.t
  ; postprocessed_stylesheet : Stylesheet.t
  ; anonymous_class_name : string
  }
[@@deriving fields ~getters]

(* This function allows us to wrap a [Style_block.t] in a selector to create a stylesheet.
   The actual location of the selector doesn't exist, as it's added virtually. *)
let dummy_selector ~loc class_ : Selector_list.t =
  let classname = Selector.Class class_ in
  let compound_selector = [ (classname, loc), [] ] in
  let complex_selector =
    [ Complex_selector.Selector (compound_selector, loc), [] ], loc
  in
  [ complex_selector, [] ], loc
;;

(* Create a [Stylesheet.t] from a style block contents string. This allows us to parse the
   style block contents once and then pass it around within this module instead of parsing
   it 2 times within this module and then once again in [traverse_css].
*)
let style_block_contents_string_to_stylesheet
  ~string_loc
  ~anonymous_class_name
  original_declaration_string
  =
  let style_block =
    Css_parser.parse_style_block_contents
      ~parsing_config:Css_parser.Parsing_config.raise_on_recoverable_errors
      ~pos:string_loc.loc_start
      original_declaration_string
  in
  let rule =
    { Style_rule.selectors = dummy_selector ~loc:string_loc anonymous_class_name
    ; block = style_block
    ; loc = string_loc
    }
  in
  [ Rule.Style_rule rule ], string_loc
;;

let inferred_do_not_hash ~anonymous_class_name stylesheet =
  let style_sheet = Tuple2.map_fst ~f:Rule_id.identify_stylesheet stylesheet in
  let ( - ) = Set.remove in
  (Traverse_css.get_all_identifiers style_sheet
   |> String.Set.map ~f:Css_identifier.extract_css_identifier)
  - anonymous_class_name
  |> Set.to_list
;;

let ocaml_expression ({ txt; loc } : string Loc.t) =
  (* borrowed from [ppx_string] *)
  let lexbuf = Lexing.from_string txt in
  lexbuf.lex_abs_pos <- loc.loc_start.pos_cnum;
  lexbuf.lex_curr_p <- loc.loc_start;
  Parse.expression lexbuf
;;

module Find_anonymous_variables = struct
  type result =
    { anonymous_variables : Anonymous_variable.t list
    ; postprocessed_stylesheet : Stylesheet.t
    }

  let rec transform_interpolated_values
    ~(property_name : string with_loc option)
    ~(parent_functions : string with_loc list)
    ~f
    (values : Css_parser.Component_value.t with_loc list)
    : Css_parser.Component_value.t with_loc list
    =
    List.map values ~f:(fun (value, loc) ->
      let value =
        match value with
        | Function (name, values) ->
          let values =
            transform_interpolated_values
              ~parent_functions:(name :: parent_functions)
              ~property_name
              ~f
              values
          in
          Css_parser.Component_value.Function (name, values)
        | Ocaml_code (code, loc) ->
          let ident = f ~property_name ~parent_functions (code, loc) in
          Ident (ident, loc)
        | Paren_block values ->
          Paren_block
            (transform_interpolated_values ~property_name ~parent_functions ~f values)
        | Bracket_block values ->
          Bracket_block
            (transform_interpolated_values ~property_name ~parent_functions ~f values)
        | Brace_block values ->
          Brace_block
            (transform_interpolated_values ~property_name ~parent_functions ~f values)
        | other -> other
      in
      value, loc)
  ;;

  open Css_parser

  let mapper ~f =
    object
      inherit Css_parser.Traverse.map as super

      method! declaration declaration =
        let values, values_loc = declaration.value in
        let values =
          transform_interpolated_values
            ~property_name:(Some (fst declaration.name))
            ~parent_functions:[]
            ~f
            values
        in
        let declaration = { declaration with value = values, values_loc } in
        super#declaration declaration

      method! component_value =
        (* This should only be hit if we were unable to transform this in the declaration
           block *)
        function
        | Css_parser.Component_value.Ocaml_code (code, loc) ->
          Ident (f ~property_name:None ~parent_functions:[] (code, loc), loc)
          |> super#component_value
        | other -> super#component_value other
    end
  ;;

  let math_function_names =
    (* These are pulled from below:

       https://www.w3.org/TR/css-values-4/#calc-syntax

       We only select the ones that accept a [<calc-sum>] *)
    String.Set.of_list
      [ "calc"
      ; "min"
      ; "max"
      ; "clamp"
      ; "round"
      ; "mod"
      ; "rem"
      ; "sin"
      ; "cos"
      ; "tan"
      ; "asin"
      ; "acos"
      ; "atan"
      ; "atan2"
      ; "pow"
      ; "sqrt"
      ; "hypot"
      ; "log"
      ; "exp"
      ; "abs"
      ; "sign"
      ]
  ;;

  (** [get_math_function_data_types] recursively retrieves the syntax for [Category.t] and
      tries to retrieve the base types that the values in the syntax resolve to. These are
      filtered to only include data types that are usable in math functions *)
  let get_math_function_data_types =
    let open Css_values_common in
    let includes_one_of =
      (* A math expression may include one or more of the following, depending on the
         values its property accepts:

         https://www.w3.org/TR/css-values-4/#math *)
      String.Set.of_list
        (* We're using these string names as they match up directly with the CSS syntax. *)
        [ "length"
        ; "frequency"
        ; "angle"
        ; "time"
        ; "flex"
        ; "resolution"
        ; "percentage"
        ; "number"
        ; "integer"
        ]
    in
    let rec flatten
      ~(acc : String.Set.t)
      ~(types : (Consolidated_type.t * Name.Module.t) Category.Map.t For_.Map.t)
      ~(category : Category.t)
      (values : Value.t list)
      =
      match [%equal: String.Set.t] acc includes_one_of with
      | true -> acc
      | false ->
        List.fold ~init:acc values ~f:(fun acc value ->
          let acc =
            match value with
            | Data_type value when Set.mem includes_one_of value ->
              (* The only possible values for math functions currently are data types. I
                 don't expect this to ever change. *)
              Set.add acc value
            | _ -> acc
          in
          let category_map = Css_values_common.get_category_map ~for_:category types in
          let value_category : Category.t option =
            match value with
            | Data_type name -> Some (Type name)
            | Property_ref name -> Some (Property name)
            | Function_ref name -> Some (Function name)
            | _ -> None
          in
          match value_category with
          | None -> acc
          | Some value_category ->
            (match Map.find category_map value_category with
             | None | Some (Base _, _) -> acc
             | Some (Syntax values, _) ->
               Nonempty_set.to_list values |> flatten ~acc ~types ~category:value_category))
    in
    fun ~(types : (Consolidated_type.t * Name.Module.t) Category.Map.t For_.Map.t)
      ~(parent_functions : string with_loc list)
      property_name ->
      let all =
        (* [All] _must_ exist otherwise none of this works *)
        Map.find_exn types All
      in
      let property_category = Category.Property property_name, all in
      let categories =
        match
          List.find_map parent_functions ~f:(fun (name, _) ->
            (* Find the first non-math function from the list. We omit math functions
               because their types should resolve to the current type, and we also need
               the value for the math function to resolve to whatever its container is,
               which could be a function itself

               For example:

               [color] doesn't allow you to use [calc()] directly. However, if you're
               using one of the modern syntax color functions, like [rgba()], you should
               be able to use [calc] in the [from] position with all the data types valid
               in [rgba()].
            *)
            match Set.mem math_function_names name with
            | true -> None
            | false ->
              let category = Category.Function {%string|%{name}()|} in
              let category_map =
                (* We need to attempt to find the function from within the scope of the
                   property *)
                Css_values_common.get_category_map types ~for_:(Property property_name)
              in
              Some (category, category_map))
        with
        | None -> [ property_category ]
        | Some containing_fn -> [ property_category; containing_fn ]
      in
      let flattened_values =
        List.fold
          ~init:String.Set.empty
          categories
          ~f:(fun acc (category, category_map) ->
            let values =
              match%bind.Option Map.find category_map category with
              | Base _, _ -> None
              | Syntax values, _ -> Nonempty_set.to_list values |> Option.return
            in
            match values with
            | None -> acc
            | Some values -> flatten ~acc ~types ~category values)
      in
      Set.to_list flattened_values
      |> List.map ~f:(fun value ->
        (* All of the values in [flattened_values] are constrained by [includes_one_of],
           and all of those values are base types. This should be safe to do *)
        match Map.find_exn all (Type value) with
        (* For [Base] we use the name that is contained within the constructor. For
           [Syntax], we use the name that's included alongside the constructor *)
        | Base name, _ -> name
        | Syntax _, name -> name)
  ;;

  let to_ident ~loc s = { txt = Longident.parse s; loc }

  let get_pat_and_expr ident ~loc =
    let pat =
      to_ident ~loc {%string|%{ident}.t|}
      |> (* If used within the match arm, will output the [#<some_type>] for the
            following:

            {[
              | #<some_type>.t as t ->
            ]}
         *)
      Ast_builder.Default.ppat_type ~loc
    in
    let expr =
      to_ident ~loc {%string|%{ident}.to_string_css|}
      |> Ast_builder.Default.pexp_ident ~loc
    in
    [%pat? [%p pat] as t], [%expr [%e expr] t]
  ;;

  let f (stylesheet : Css_parser.Stylesheet.t) : result =
    let acc = ref Reversed_list.[] in
    let f
      ~(property_name : string with_loc option)
      ~(parent_functions : string with_loc list)
      ((code, (sigil : Interpolation_sigil.t)), string_loc)
      =
      let loc =
        let location_modifier =
          (* The ocaml tokenizer parses columns as 0-indexed but the css parser expects
             them to be 1-indexed. While the printed location is off by 1 when compared to
             other errors, the actual location that the user's cursor is taken to is
             correct when this value is 0. Leaving this here for symbolic purposes
          *)
          0
          (* We also have to add 2 to the start of the location since this is the code
             without the "%{" included, so we have to pretend like we've already parsed
             the first 2 characters *)
          + 2
        in
        let offset_position position offset =
          { position with pos_cnum = position.pos_cnum + offset }
        in
        let loc_start = offset_position string_loc.loc_start location_modifier
        and loc_end =
          (* We have to subtract 1 from the end of the location because we're
             missing the "}" that terminates the interpolated block here *)
          offset_position string_loc.loc_end (location_modifier - 1)
        in
        { string_loc with loc_start; loc_end }
      in
      let value, module_path =
        match Css_parser.Lexer.rsplit_on_hash code with
        | None -> code, None
        | Some (value, module_path) -> value, Some module_path
      in
      let ( (* Raise if invalid sigil + module path.

               [#{expr#Module_path}] accepts strings. It also accepts a module path, which
               it will then find [Module_path.to_string_css] and pass [expr] to it.
               [ %{expr} ] does not accept module paths
            *) )
        =
        match sigil, module_path with
        | Percent, Some _ ->
          Location.raise_errorf
            ~loc:string_loc
            "%s interpolation blocks do not accept module paths. Use #{ } if you want to \
             use a custom conversion function"
            "%{ }"
        | _ -> ()
      in
      let expression =
        let expression =
          Merlin_helpers.focus_expression
            (let value = ocaml_expression { txt = value; loc } in
             match sigil, module_path with
             | Percent, Some _ ->
               Location.raise_errorf
                 ~loc:string_loc
                 "%s interpolation blocks do not accept module paths. Use #{ } if you \
                  want to use a custom conversion function"
                 "%{ }"
             | Hash, Some module_path ->
               (* With implicit interpolation, hash interpolation should accept the module
                  path or accept a string. Without, it's percent interpolation that
                  accepts path or string *)
               let to_string_css =
                 let module_path_to_string = [%string "%{module_path}.to_string_css"] in
                 Ast_builder.Default.pexp_ident
                   ~loc
                   { txt = Longident.parse module_path_to_string; loc }
               in
               [%expr [%e to_string_css] [%e value]]
             | Percent, None ->
               (match property_name with
                | None ->
                  Location.raise_errorf
                    ~loc:string_loc
                    "Unable to infer the property for this value. Please use #{ } \
                     interpolation"
                | Some (property_name, _property_name_loc) ->
                  let types = force Css_values_category_map.types in
                  let all =
                    match Map.find types All with
                    | None ->
                      Location.raise_errorf
                        ~loc
                        "[BUG]: This should never happen! If you see this, please \
                         contact the maintainers of ppx_css."
                    | Some all -> all
                  in
                  let ( (* Check to ensure that the property exists *) ) =
                    match Map.find all (Property property_name) with
                    | Some _ -> ( (* Do nothing, the property exists *) )
                    | None ->
                      Location.raise_errorf
                        ~loc
                        "Unable to infer interpolated values for property [%s]. Please \
                         use #{ } interpolation instead."
                        property_name
                  in
                  let module_ident : string =
                    (* Compute the module path. We will also raise exns if we aren't able
                       to find certain things in the category map as that means the module
                       won't exist in [Css_values] either *)
                    let property_category =
                      Css_values_common.Category.Property property_name
                    in
                    let prop_name =
                      Css_values_common.Name.Module.(create property_category |> name)
                    in
                    let trailing =
                      match parent_functions with
                      | [] -> prop_name
                      | (function_name, _fn_loc) :: _
                      (* The trailing function names are currently only used by math
                         functions *) ->
                        let function_category =
                          (* Function names need to have the [()] added back in *)
                          Css_values_common.Category.Function
                            {%string|%{function_name}()|}
                        in
                        let found_in_scope =
                          let for_ = Css_values_common.For_.For_ property_category in
                          match Map.find types for_ with
                          | Some scoped -> Map.mem scoped function_category
                          | None -> false
                        in
                        let fn_name =
                          Css_values_common.Name.Module.(create function_category |> name)
                        in
                        (match found_in_scope with
                         | true -> {%string|%{prop_name}.%{fn_name}|}
                         | false ->
                           let ( (* Raise if we can't find the function *) ) =
                             if not (Map.mem all function_category)
                             then
                               Location.raise_errorf
                                 ~loc
                                 "Unable to find function [%s()] in scope of property \
                                  [%s]. If you are sure this function exists, please use \
                                  #{ } interpolation"
                                 function_name
                                 property_name
                           in
                           fn_name)
                    in
                    {%string|Ppx_css_runtime.Css_values.%{trailing}|}
                  in
                  let var_case : pattern * expression =
                    (* [var] needs to be treated differently since its [to_string_css]
                       accepts 2 arguments *)
                    (* We will always output [var_case] for css vars *)
                    let pat =
                      Ast_builder.Default.ppat_type
                        ~loc
                        (to_ident ~loc "Ppx_css_runtime.Css_values.Var.t")
                    in
                    ( [%pat? [%p pat] as value]
                    , [%expr
                        Ppx_css_runtime.Css_values.Var.to_string_css to_string_css' value]
                    )
                  in
                  let cases =
                    let is_math_function =
                      match parent_functions with
                      | [] -> false
                      | (fn_name, _) :: _ -> Set.mem math_function_names fn_name
                    in
                    match is_math_function with
                    | true ->
                      (* In the case of a math function, we want to solely output the
                         values that we've retrieved from the below function.

                         [<calc-value>] is both too permissive and too restrictive as it
                         allows for any value that could be used in [calc()], even if that
                         value is not valid for the property. It's too restrictive because
                         we cannot handle [<dimension>], so we wouldn't be able to use
                         things like [px].

                         This recursive searching only happens in math functions, so the
                         reduced performance should not be a big issue *)
                      (match
                         get_math_function_data_types
                           ~types
                           ~parent_functions
                           property_name
                       with
                       | [] ->
                         Location.raise_errorf
                           ~loc
                           "Property [%s] does not have values that can be used with a \
                            math function. If you think this is an error, use #{ } \
                            interpolation"
                           property_name
                       | data_types ->
                         List.map data_types ~f:(fun name ->
                           let name = Css_values_common.Name.Module.name name in
                           get_pat_and_expr ~loc name))
                    | false ->
                      (* Not a math function, just return the [to_string_css] of the
                         module *)
                      [ get_pat_and_expr ~loc module_ident ]
                  in
                  let cases =
                    var_case :: cases
                    |> List.map ~f:(fun (pat, expr) ->
                      { pc_lhs = pat; pc_guard = None; pc_rhs = expr })
                    |> Ast_builder.Default.pexp_function_cases ~loc
                  in
                  (* This comment addresses multiple design decisions:

                     * [Var.t] vs [Global_value.t] : We're intentionally using [Var] here
                     and not [Global_values].

                     Global keywords are only valid for properties (not functions), and
                     must be the entire value of the declaration. This means that the
                     global keywords are not just a value but instead are the entire
                     declaration value list, which isn't captured here

                     * Untyped argument: Surprisingly, typing the argument causes type
                     issues. Allowing the typechecker to infer the type makes the type
                     work as expected. In this statement, [t] refers to the [t] that
                     results from opening the property module, and the function module (if
                     provided).

                     * Recursive function: This allows users to call the [var()] function
                     with another var as the argument to the default value. It still
                     enforces the type of the nested var
                  *)
                  [%expr
                    (let rec to_string_css' = [%e cases] [@ocaml.warning "-11"] in
                     to_string_css')
                      [%e value]])
             | Hash, None ->
               (* String value *)
               [%expr [%e value]])
        in
        [%expr ([%e expression] : string)]
      in
      let anonymous_variable = Anonymous_variable.of_expression ~loc expression in
      acc := anonymous_variable :: !acc;
      let name = Anonymous_variable.name anonymous_variable in
      Anonymous_variable.Name.to_css_variable name
    in
    let postprocessed_stylesheet = (mapper ~f)#stylesheet stylesheet in
    let anonymous_variables = Reversed_list.rev !acc in
    { anonymous_variables; postprocessed_stylesheet }
  ;;
end

let anonymous_class_name location =
  let file_basename =
    match String.split ~on:'/' location.loc_start.pos_fname |> List.rev with
    | [] -> None
    | basename :: _ ->
      Option.map (String.lsplit2 ~on:'.' basename) ~f:(fun (name, _) ->
        String.filter name ~f:(function
          | '_' | 'a' .. 'z' | 'A' .. 'Z' -> true
          | _ -> false))
  in
  let name = "inline_class" in
  match file_basename with
  | None -> name
  | Some file_basename -> [%string "%{file_basename}__%{name}"]
;;

let create
  { Ppx_css_syntax.String_constant.css_string = original_declaration_string
  ; delimiter = _
  ; string_loc
  }
  =
  let anonymous_class_name = anonymous_class_name string_loc in
  let stylesheet =
    style_block_contents_string_to_stylesheet
      ~anonymous_class_name
      ~string_loc
      original_declaration_string
  in
  let inferred_do_not_hash = inferred_do_not_hash ~anonymous_class_name stylesheet in
  let%tydi { anonymous_variables; postprocessed_stylesheet } =
    Find_anonymous_variables.f stylesheet
  in
  let anonymous_variables = Anonymous_variable.Collection.of_list anonymous_variables in
  { original_declaration_string = { txt = original_declaration_string; loc = string_loc }
  ; inferred_do_not_hash
  ; anonymous_variables
  ; postprocessed_stylesheet
  ; anonymous_class_name
  }
;;

let always_hash t =
  let init = String.Set.singleton t.anonymous_class_name in
  List.fold t.anonymous_variables.variables ~init ~f:(fun acc variable ->
    let name = Anonymous_variable.name variable in
    Set.add acc ("--" ^ Anonymous_variable.Name.to_string name))
;;

let to_stylesheet_string t = stylesheet_to_string t.postprocessed_stylesheet

module%test [@name "Tests"] _ = struct
  let create = create

  let%expect_test "[always_hash]" =
    let test s =
      let string_constant =
        { Ppx_css_syntax.String_constant.css_string = s
        ; delimiter = Some ""
        ; string_loc = Location.none
        }
      in
      let result = create string_constant in
      print_s [%sexp (always_hash result : String.Set.t)]
    in
    test {|background-color: red;|};
    [%expect {| (inline_class) |}];
    (* (--red) is not hashed *)
    test {|background-color: var(--red);|};
    [%expect {| (inline_class) |}];
    test {|background-color: %{color};|};
    [%expect {| (--ppx_css__none__anon_variable_1 inline_class) |}]
  ;;

  let%expect_test "[inferred_do_not_hash]" =
    let test s =
      let string_constant =
        { Ppx_css_syntax.String_constant.css_string = s
        ; delimiter = None
        ; string_loc = Location.none
        }
      in
      let result = create string_constant in
      print_s [%sexp (result.inferred_do_not_hash : string list)]
    in
    test {|background-color: red;|};
    [%expect {| () |}];
    test {|background-color: %{color};|};
    [%expect {| () |}];
    test {|background-color: #{color#Module.Foo};|};
    [%expect {| () |}];
    test
      {|
    background-color: red;
    background-color: var(--foo);
  |};
    [%expect {| (--foo) |}];
    (* No trailing semi-colon on last declaration. *)
    test
      {|
    background-color: red;
    background-color: var(--foo);
    background-color: var(--beep);
  |};
    [%expect {| (--beep --foo) |}];
    test
      {|
    background-color: var(--i-have-slashes);
  |};
    [%expect {| (--i-have-slashes) |}];
    test
      {|
    --tom: tomato;
    background-color: var(--tom);
  |};
    [%expect {| (--tom) |}]
  ;;

  let%expect_test _ =
    let test s =
      Anonymous_variable.For_testing.restart_identifiers ();
      let string_constant =
        { Ppx_css_syntax.String_constant.css_string = s
        ; delimiter = None
        ; string_loc = Location.none
        }
      in
      create string_constant |> to_stylesheet_string |> print_endline
    in
    test {|background-color: blue;|};
    [%expect
      {|
      .inline_class {
        background-color: blue;
      }
      |}];
    test {|background-color: %{color};|};
    [%expect
      {|
      .inline_class {
        background-color: var(--ppx_css__none__anon_variable_1);
      }
      |}];
    test {|background-color: #{color#Module.Foo};|};
    [%expect
      {|
      .inline_class {
        background-color: var(--ppx_css__none__anon_variable_1);
      }
      |}];
    test
      {|
    background-color: red;
    background-color: var(--foo);
    --tom: tomato;
    --tom: #{color};
    background-color: %{f () () ()};
    background-color: #{g ()#Mod.Mod};

  |};
    [%expect
      {|
      .inline_class {
        background-color: red;
        background-color: var(--foo);
        --tom: tomato;
        --tom: var(--ppx_css__none__anon_variable_1);
        background-color: var(--ppx_css__none__anon_variable_2);
        background-color: var(--ppx_css__none__anon_variable_3);
      }
      |}]
  ;;
end

let inferred_do_not_hash t = t.inferred_do_not_hash

module For_stylesheet = struct
  type t =
    { original_stylesheet_string : string loc
    ; substituted_stylesheet : Stylesheet.t
    ; anonymous_variables : Anonymous_variable.Collection.t
    }

  let create
    { Ppx_css_syntax.String_constant.css_string = stylesheet_string
    ; string_loc
    ; delimiter = _
    }
    =
    let original_stylesheet_string = { txt = stylesheet_string; loc = string_loc } in
    let%tydi { anonymous_variables; postprocessed_stylesheet } =
      Find_anonymous_variables.f
        (parse_stylesheet
           ~parsing_config:Css_parser.Parsing_config.raise_on_recoverable_errors
           ~pos:string_loc.loc_start
           stylesheet_string)
    in
    let anonymous_variables = Anonymous_variable.Collection.of_list anonymous_variables in
    { original_stylesheet_string
    ; anonymous_variables
    ; substituted_stylesheet = postprocessed_stylesheet
    }
  ;;

  let anonymous_variables t = t.anonymous_variables
  let to_stylesheet_string t = stylesheet_to_string t.substituted_stylesheet

  let always_hash t =
    List.fold
      t.anonymous_variables.variables
      ~init:String.Set.empty
      ~f:(fun acc variable ->
        let name = Anonymous_variable.name variable in
        Set.add acc ("--" ^ Anonymous_variable.Name.to_string name))
  ;;
end
