open! Core
open Ppxlib

let test = Test_util.test_expression
let test_struct = Test_util.test_struct
let loc = Test_util.loc_with_mock_name

let%expect_test "Works as expected for properties" =
  test
    [%expr
      {|
  height : %{`Auto};
  background-color: %{var};
|}];
  [%expect
    {xxx|
    Expression context:
    -------------------
    let module Ppx_css_anonymous_style__005_ =
      struct
        include
          struct
            let ppx_css__internal_anonymous_variables__001_ =
              let ppx_css_temp_variable__003_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Ppx_css_runtime.Css_values.Height.t as t ->
                            Ppx_css_runtime.Css_values.Height.to_string_css t)
                      [@ocaml.warning "-11"]) in
                    to_string_css') `Auto)
                [@merlin.focus ]) : string) in
              let ppx_css_temp_variable__004_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Ppx_css_runtime.Css_values.Background_color.t as t ->
                            Ppx_css_runtime.Css_values.Background_color.to_string_css
                              t)
                      [@ocaml.warning "-11"]) in
                    to_string_css') var)
                [@merlin.focus ]) : string) in
              Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
                [({|--ppx_css_foo_anon_variable_1_hash_dae5477d9f|},
                   ppx_css_temp_variable__003_);
                ({|--ppx_css_foo_anon_variable_2_hash_dae5477d9f|},
                  ppx_css_temp_variable__004_)]
            let foo__inline_class =
              ((Virtual_dom.Vdom.Attr.combine
                  (Virtual_dom.Vdom.Attr.class_
                     {|foo__inline_class_hash_dae5477d9f|})
                  ppx_css__internal_anonymous_variables__001_)
              [@merlin.focus ])
          end
      end in Ppx_css_anonymous_style__005_.foo__inline_class
    Hoisted context:
    ----------------
    let sheet_x__002___dae5477d9f__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__002___dae5477d9f__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .foo__inline_class_hash_dae5477d9f {
      height: var(--ppx_css_foo_anon_variable_1_hash_dae5477d9f);
      background-color: var(--ppx_css_foo_anon_variable_2_hash_dae5477d9f);
    }|})
    |xxx}]
;;

let%expect_test "Function (scoped)" =
  (* [fit-content] is defined with [for: height] *)
  test
    [%expr
      {|
  height : fit-content(%{`Percent (Percentage.of_mult 1.)});
|}];
  [%expect
    {xxx|
    Expression context:
    -------------------
    let module Ppx_css_anonymous_style__009_ =
      struct
        include
          struct
            let ppx_css__internal_anonymous_variables__006_ =
              let ppx_css_temp_variable__008_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Ppx_css_runtime.Css_values.Height.Fit_content_fn.t as
                            t ->
                            Ppx_css_runtime.Css_values.Height.Fit_content_fn.to_string_css
                              t)
                      [@ocaml.warning "-11"]) in
                    to_string_css') (`Percent (Percentage.of_mult 1.)))
                [@merlin.focus ]) : string) in
              Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
                [({|--ppx_css_foo_anon_variable_3_hash_945d69acb0|},
                   ppx_css_temp_variable__008_)]
            let foo__inline_class =
              ((Virtual_dom.Vdom.Attr.combine
                  (Virtual_dom.Vdom.Attr.class_
                     {|foo__inline_class_hash_945d69acb0|})
                  ppx_css__internal_anonymous_variables__006_)
              [@merlin.focus ])
          end
      end in Ppx_css_anonymous_style__009_.foo__inline_class
    Hoisted context:
    ----------------
    let sheet_x__007___945d69acb0__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__007___945d69acb0__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .foo__inline_class_hash_945d69acb0 {
      height: fit-content(var(--ppx_css_foo_anon_variable_3_hash_945d69acb0));
    }|})
    |xxx}]
;;

let%expect_test "Function (not scoped). Also [color] property is mapped to a base type" =
  test
    [%expr
      {|
  color : hsl(from red none %{`Percent (Percentage.of_mult 1.)} %{`Float 0.3} / ${`Float 0.5});
|}];
  [%expect
    {xxx|
    Expression context:
    -------------------
    let module Ppx_css_anonymous_style__014_ =
      struct
        include
          struct
            let ppx_css__internal_anonymous_variables__010_ =
              let ppx_css_temp_variable__012_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Ppx_css_runtime.Css_values.Hsl_fn.t as t ->
                            Ppx_css_runtime.Css_values.Hsl_fn.to_string_css t)
                      [@ocaml.warning "-11"]) in
                    to_string_css') (`Percent (Percentage.of_mult 1.)))
                [@merlin.focus ]) : string) in
              let ppx_css_temp_variable__013_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Ppx_css_runtime.Css_values.Hsl_fn.t as t ->
                            Ppx_css_runtime.Css_values.Hsl_fn.to_string_css t)
                      [@ocaml.warning "-11"]) in
                    to_string_css') (`Float 0.3))
                [@merlin.focus ]) : string) in
              Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
                [({|--ppx_css_foo_anon_variable_4_hash_fc11dbb699|},
                   ppx_css_temp_variable__012_);
                ({|--ppx_css_foo_anon_variable_5_hash_fc11dbb699|},
                  ppx_css_temp_variable__013_)]
            let foo__inline_class =
              ((Virtual_dom.Vdom.Attr.combine
                  (Virtual_dom.Vdom.Attr.class_
                     {|foo__inline_class_hash_fc11dbb699|})
                  ppx_css__internal_anonymous_variables__010_)
              [@merlin.focus ])
          end
      end in Ppx_css_anonymous_style__014_.foo__inline_class
    Hoisted context:
    ----------------
    let sheet_x__011___fc11dbb699__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__011___fc11dbb699__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .foo__inline_class_hash_fc11dbb699 {
      color: hsl(from red none var(--ppx_css_foo_anon_variable_4_hash_fc11dbb699) var(--ppx_css_foo_anon_variable_5_hash_fc11dbb699) / ${`Float 0.5});
    }|})
    |xxx}]
;;

let%expect_test "Works as expected for stylesheets" =
  test_struct
    [%expr
      stylesheet
        {|
.foo {
  height: %{`Auto};
  background-color: %{var};
 }
|}];
  [%expect
    {xxx|
    [@@@ocaml.warning "-32"]
    let __type_info_for_ppx_css :
      ?dont_hash:string list -> ?dont_hash_prefixes:string list -> string -> unit
      = fun ?dont_hash:_  ?dont_hash_prefixes:_  _ -> ()
    module type S  =
      sig
        module For_referencing : sig val foo : string end
        val foo : Virtual_dom.Vdom.Attr.t
      end
    type t = (module S)
    module Default : S =
      struct
        let ppx_css__internal_anonymous_variables__015_ =
          let ppx_css_temp_variable__017_ =
            ((((let rec to_string_css' =
                  ((function
                    | #Ppx_css_runtime.Css_values.Var.t as value ->
                        Ppx_css_runtime.Css_values.Var.to_string_css
                          to_string_css' value
                    | #Ppx_css_runtime.Css_values.Height.t as t ->
                        Ppx_css_runtime.Css_values.Height.to_string_css t)
                  [@ocaml.warning "-11"]) in
                to_string_css') `Auto)
            [@merlin.focus ]) : string) in
          let ppx_css_temp_variable__018_ =
            ((((let rec to_string_css' =
                  ((function
                    | #Ppx_css_runtime.Css_values.Var.t as value ->
                        Ppx_css_runtime.Css_values.Var.to_string_css
                          to_string_css' value
                    | #Ppx_css_runtime.Css_values.Background_color.t as t ->
                        Ppx_css_runtime.Css_values.Background_color.to_string_css
                          t)
                  [@ocaml.warning "-11"]) in
                to_string_css') var)
            [@merlin.focus ]) : string) in
          Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
            [({|--ppx_css_foo_anon_variable_6_hash_e34bf9efdf|},
               ppx_css_temp_variable__017_);
            ({|--ppx_css_foo_anon_variable_7_hash_e34bf9efdf|},
              ppx_css_temp_variable__018_)]
        module For_referencing = struct let foo = {|foo_hash_e34bf9efdf|} end
        let foo =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|foo_hash_e34bf9efdf|})
              ppx_css__internal_anonymous_variables__015_)
          [@merlin.focus ])
      end
    include Default
    let default : t = (module Default)

    Hoisted module:

    let sheet_x__016___e34bf9efdf__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__016___e34bf9efdf__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .foo_hash_e34bf9efdf {
      height: var(--ppx_css_foo_anon_variable_6_hash_e34bf9efdf);
      background-color: var(--ppx_css_foo_anon_variable_7_hash_e34bf9efdf);
    }|})
    |xxx}]
;;

let%expect_test "Math function (testing <flex> data type)" =
  test
    [%expr
      {|
  grid-template-columns: calc(%{`Fr 4.} + 1 + %{`Percent (Percent.of_mult 0.3)}) 1fr 200px;
|}];
  [%expect
    {xxx|
    Expression context:
    -------------------
    let module Ppx_css_anonymous_style__023_ =
      struct
        include
          struct
            let ppx_css__internal_anonymous_variables__019_ =
              let ppx_css_temp_variable__021_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Css_data_type.Flex_fr.t as t ->
                            Css_data_type.Flex_fr.to_string_css t
                        | #Css_data_type.Integer.t as t ->
                            Css_data_type.Integer.to_string_css t
                        | #Css_data_type.Length.t as t ->
                            Css_data_type.Length.to_string_css t
                        | #Css_data_type.Percentage.t as t ->
                            Css_data_type.Percentage.to_string_css t)
                      [@ocaml.warning "-11"]) in
                    to_string_css') (`Fr 4.))
                [@merlin.focus ]) : string) in
              let ppx_css_temp_variable__022_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Css_data_type.Flex_fr.t as t ->
                            Css_data_type.Flex_fr.to_string_css t
                        | #Css_data_type.Integer.t as t ->
                            Css_data_type.Integer.to_string_css t
                        | #Css_data_type.Length.t as t ->
                            Css_data_type.Length.to_string_css t
                        | #Css_data_type.Percentage.t as t ->
                            Css_data_type.Percentage.to_string_css t)
                      [@ocaml.warning "-11"]) in
                    to_string_css') (`Percent (Percent.of_mult 0.3)))
                [@merlin.focus ]) : string) in
              Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
                [({|--ppx_css_foo_anon_variable_8_hash_4be9c9fbdb|},
                   ppx_css_temp_variable__021_);
                ({|--ppx_css_foo_anon_variable_9_hash_4be9c9fbdb|},
                  ppx_css_temp_variable__022_)]
            let foo__inline_class =
              ((Virtual_dom.Vdom.Attr.combine
                  (Virtual_dom.Vdom.Attr.class_
                     {|foo__inline_class_hash_4be9c9fbdb|})
                  ppx_css__internal_anonymous_variables__019_)
              [@merlin.focus ])
          end
      end in Ppx_css_anonymous_style__023_.foo__inline_class
    Hoisted context:
    ----------------
    let sheet_x__020___4be9c9fbdb__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__020___4be9c9fbdb__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .foo__inline_class_hash_4be9c9fbdb {
      grid-template-columns: calc(var(--ppx_css_foo_anon_variable_8_hash_4be9c9fbdb) + 1 + var(--ppx_css_foo_anon_variable_9_hash_4be9c9fbdb)) 1fr 200px;
    }|})
    |xxx}]
;;

let%expect_test "Math function (outline doesn't accept percent)" =
  test
    [%expr
      {|
  outline: calc(%{`Float 4.} + 1 + %{`Percent (Percent.of_mult 0.3)} + %{`Named `Red}) solid green;
|}];
  [%expect
    {xxx|
    Expression context:
    -------------------
    let module Ppx_css_anonymous_style__029_ =
      struct
        include
          struct
            let ppx_css__internal_anonymous_variables__024_ =
              let ppx_css_temp_variable__026_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Css_data_type.Length.t as t ->
                            Css_data_type.Length.to_string_css t)
                      [@ocaml.warning "-11"]) in
                    to_string_css') (`Float 4.))
                [@merlin.focus ]) : string) in
              let ppx_css_temp_variable__027_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Css_data_type.Length.t as t ->
                            Css_data_type.Length.to_string_css t)
                      [@ocaml.warning "-11"]) in
                    to_string_css') (`Percent (Percent.of_mult 0.3)))
                [@merlin.focus ]) : string) in
              let ppx_css_temp_variable__028_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Css_data_type.Length.t as t ->
                            Css_data_type.Length.to_string_css t)
                      [@ocaml.warning "-11"]) in
                    to_string_css') (`Named `Red))
                [@merlin.focus ]) : string) in
              Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
                [({|--ppx_css_foo_anon_variable_10_hash_b14ab2b73c|},
                   ppx_css_temp_variable__026_);
                ({|--ppx_css_foo_anon_variable_11_hash_b14ab2b73c|},
                  ppx_css_temp_variable__027_);
                ({|--ppx_css_foo_anon_variable_12_hash_b14ab2b73c|},
                  ppx_css_temp_variable__028_)]
            let foo__inline_class =
              ((Virtual_dom.Vdom.Attr.combine
                  (Virtual_dom.Vdom.Attr.class_
                     {|foo__inline_class_hash_b14ab2b73c|})
                  ppx_css__internal_anonymous_variables__024_)
              [@merlin.focus ])
          end
      end in Ppx_css_anonymous_style__029_.foo__inline_class
    Hoisted context:
    ----------------
    let sheet_x__025___b14ab2b73c__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__025___b14ab2b73c__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .foo__inline_class_hash_b14ab2b73c {
      outline: calc(var(--ppx_css_foo_anon_variable_10_hash_b14ab2b73c) + 1 + var(--ppx_css_foo_anon_variable_11_hash_b14ab2b73c) + var(--ppx_css_foo_anon_variable_12_hash_b14ab2b73c)) solid green;
    }|})
    |xxx}]
;;

let%expect_test "Test property that accepts a color as well as a different type to \
                 ensure color isn't translated with [Color.With_var.t]"
  =
  test
    [%expr
      {|.foo { border: ${Px 3.} %{`Solid} %{(`Named `Red : Ppx_css_runtime.Css_values.Color.With_var.t)};}|}];
  [%expect
    {xxx|
    Expression context:
    -------------------
    let module Ppx_css_anonymous_style__034_ =
      struct
        include
          struct
            let ppx_css__internal_anonymous_variables__030_ =
              let ppx_css_temp_variable__032_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Ppx_css_runtime.Css_values.Border.t as t ->
                            Ppx_css_runtime.Css_values.Border.to_string_css t)
                      [@ocaml.warning "-11"]) in
                    to_string_css') `Solid)
                [@merlin.focus ]) : string) in
              let ppx_css_temp_variable__033_ =
                ((((let rec to_string_css' =
                      ((function
                        | #Ppx_css_runtime.Css_values.Var.t as value ->
                            Ppx_css_runtime.Css_values.Var.to_string_css
                              to_string_css' value
                        | #Ppx_css_runtime.Css_values.Border.t as t ->
                            Ppx_css_runtime.Css_values.Border.to_string_css t)
                      [@ocaml.warning "-11"]) in
                    to_string_css')
                     (`Named `Red : Ppx_css_runtime.Css_values.Color.With_var.t))
                [@merlin.focus ]) : string) in
              Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
                [({|--ppx_css_foo_anon_variable_13_hash_c30c4b8035|},
                   ppx_css_temp_variable__032_);
                ({|--ppx_css_foo_anon_variable_14_hash_c30c4b8035|},
                  ppx_css_temp_variable__033_)]
            let foo__inline_class =
              ((Virtual_dom.Vdom.Attr.combine
                  (Virtual_dom.Vdom.Attr.class_
                     {|foo__inline_class_hash_c30c4b8035|})
                  ppx_css__internal_anonymous_variables__030_)
              [@merlin.focus ])
          end
      end in Ppx_css_anonymous_style__034_.foo__inline_class
    Hoisted context:
    ----------------
    let sheet_x__031___c30c4b8035__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__031___c30c4b8035__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .foo__inline_class_hash_c30c4b8035 {
      .foo {
        border: ${Px 3.} var(--ppx_css_foo_anon_variable_13_hash_c30c4b8035) var(--ppx_css_foo_anon_variable_14_hash_c30c4b8035);
      }
    }|})
    |xxx}]
;;
