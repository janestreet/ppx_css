open! Core
open Ppxlib

module Kind = struct
  type t =
    | Hex_color
    | Custom_property_name
    | Ident
    | Var
  [@@deriving enumerate]

  let name = function
    | Hex_color -> "hex_color"
    | Custom_property_name -> "custom_property_name"
    | Ident -> "ident"
    | Var -> "var"
  ;;
end

let expand_common ~loc ~name ~runtime_module_name ~create expression =
  let loc = { loc with loc_ghost = true } in
  match expression.pexp_desc with
  | Pexp_constant (Pconst_string (s, string_loc, _)) ->
    (match create s with
     | Ok _ ->
       let create_fun =
         { txt =
             "Ppx_css_runtime.Css_values." ^ runtime_module_name ^ ".create_exn"
             |> Ppxlib.Longident.parse
         ; loc
         }
         |> Ast_builder.Default.pexp_ident ~loc
       in
       [%expr [%e create_fun] [%e expression]]
     | Error e ->
       let error_string = Error.to_string_hum e in
       Location.raise_errorf "%s" error_string ~loc:string_loc)
  | _ ->
    Location.raise_errorf ~loc "Only constant strings can be used with [%s]" ("%" ^ name)
;;

let expand_var ~loc expression =
  let loc = { loc with loc_ghost = true } in
  match expression.pexp_desc with
  | Pexp_constant (Pconst_string (s, string_loc, _)) ->
    (match Or_error.try_with (fun () -> Css_data_type.Var.create_exn s) with
     | Ok _ -> [%expr Ppx_css_runtime.Css_values.Var.create_exn [%e expression]]
     | Error e ->
       let error_string = Error.to_string_hum e in
       Location.raise_errorf "%s" error_string ~loc:string_loc)
  | Pexp_apply
      ( { pexp_desc = Pexp_constant (Pconst_string (s, string_loc, _) as string_const); _ }
      , args ) ->
    (* This match arm matches on ["foo" ~default] or ["foo" ?default] which are,
       surprisingly, valid AST nodes. We cannot match on [~default "foo"] or
       [?default "foo"] unfortunately as those raise syntax errors. *)
    (match Or_error.try_with (fun () -> Css_data_type.Var.create_exn s) with
     | Ok _ ->
       let default =
         (* Normalize the default here so that we can use it with both [?] and [~] syntax *)
         match args with
         | [ (Labelled "default", expr) ] -> [%expr Some [%e expr]]
         | [ (Optional "default", expr) ] -> expr
         | _ ->
           Location.raise_errorf
             ~loc
             "Unexpected arguments for [%s]. Only [?default] or [~default] are allowed"
             "%css.var"
       in
       let expression = Ast_builder.Default.pexp_constant string_const ~loc:string_loc in
       [%expr
         Ppx_css_runtime.Css_values.Var.create_exn ?default:[%e default] [%e expression]]
     | Error e ->
       let error_string = Error.to_string_hum e in
       Location.raise_errorf "%s" error_string ~loc:string_loc)
  | _ ->
    Location.raise_errorf
      ~loc
      "Only constant strings can be used with [%s]. If you are trying to assign a \
       default value, it must come after the var name."
      "%css.var"
;;

let expand ~loc ~(kind : Kind.t) expression =
  match kind with
  | Hex_color ->
    expand_common
      ~loc
      ~name:"hex_color"
      ~runtime_module_name:"Color.Hex"
      ~create:Css_data_type.Color.Hex.create
      expression
  | Custom_property_name ->
    expand_common
      ~loc
      ~name:"custom_property_name"
      ~create:Css_data_type.Custom_property_name.create
      ~runtime_module_name:"Custom_property_name"
      expression
  | Ident ->
    expand_common
      ~loc
      ~name:"ident"
      ~create:Css_data_type.Ident.create
      ~runtime_module_name:"Ident"
      expression
  | Var -> expand_var ~loc expression
;;

let create_extension kind =
  let name = [%string "css.%{Kind.name kind}"] in
  Extension.declare
    name
    Extension.Context.expression
    Ast_pattern.(single_expr_payload __)
    (fun ~loc ~path:_ expression -> expand ~loc ~kind expression)
;;

let creation_extensions = lazy (List.map Kind.all ~f:create_extension)
