open! Core
open Ppxlib

let loc = Test_util.loc_with_mock_name

let test kind expression =
  let expression = Ppx_css.For_testing.Data_type_extension.expand ~kind ~loc expression in
  print_endline (Pprintast.string_of_expression expression)
;;

module%test Hex_color = struct
  let%expect_test "valid" =
    test Hex_color [%expr "#ffffff"];
    [%expect {| Ppx_css_runtime.Css_values.Color.Hex.create_exn "#ffffff" |}];
    test Hex_color [%expr "ffffff"];
    [%expect {| Ppx_css_runtime.Css_values.Color.Hex.create_exn "ffffff" |}]
  ;;

  let%expect_test "invalid" =
    Expect_test_helpers_core.require_does_raise (fun () -> test Hex_color [%expr "nope"]);
    [%expect {| ("[#nope] is not a valid hex color string") |}]
  ;;
end

module%test Custom_property_name = struct
  let%expect_test "valid" =
    test Custom_property_name [%expr "theme-color"];
    [%expect
      {| Ppx_css_runtime.Css_values.Custom_property_name.create_exn "theme-color" |}];
    test Custom_property_name [%expr "--theme-color"];
    [%expect
      {| Ppx_css_runtime.Css_values.Custom_property_name.create_exn "--theme-color" |}]
  ;;

  let%expect_test "invalid" =
    Expect_test_helpers_core.require_does_raise (fun () ->
      test Custom_property_name [%expr "--"]);
    [%expect
      {| ("[--] is normalized to [--] which is not a valid custom property name") |}]
  ;;
end

module%test Ident = struct
  let%expect_test "valid" =
    test Ident [%expr "regular-ident"];
    [%expect {| Ppx_css_runtime.Css_values.Ident.create_exn "regular-ident" |}]
  ;;

  let%expect_test "invalid" =
    Expect_test_helpers_core.require_does_raise (fun () -> test Ident [%expr "!@#"]);
    [%expect {| ("(\"Input string was normalized to an empty string\" (input !@#))") |}]
  ;;
end

module%test Var = struct
  let%expect_test "valid" =
    test Var [%expr "theme-color"];
    [%expect {| Ppx_css_runtime.Css_values.Var.create_exn "theme-color" |}];
    test Var [%expr "theme-color" ~default];
    [%expect
      {|
      Ppx_css_runtime.Css_values.Var.create_exn ?default:(Some default)
        "theme-color"
      |}];
    test Var [%expr "theme-color" ?default];
    [%expect {| Ppx_css_runtime.Css_values.Var.create_exn ?default "theme-color" |}]
  ;;

  let%expect_test "invalid name" =
    Expect_test_helpers_core.require_does_raise (fun () -> test Var [%expr "--"]);
    [%expect
      {| ("[--] is normalized to [--] which is not a valid custom property name") |}]
  ;;

  let%expect_test "invalid arguments" =
    Expect_test_helpers_core.require_does_raise (fun () ->
      test Var [%expr "theme-color" ~other:default]);
    [%expect
      {| ("Unexpected arguments for [%css.var]. Only [?default] or [~default] are allowed") |}]
  ;;
end
