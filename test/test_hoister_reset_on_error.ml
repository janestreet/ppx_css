open! Core
open Ppxlib

(* These tests drive [Ppxlib.Driver.map_structure] directly, in the same process, the way
   a long-lived driver such as the browser toplevel does. *)

let parse s = Parse.implementation (Lexing.from_string s)

let run_phrase s =
  match Driver.map_structure (parse s) with
  | structure ->
    let mentions_hoister =
      String.is_substring
        (Pprintast.string_of_structure structure)
        ~substring:"Ppx_css_hoister_do_not_collide"
    in
    print_s [%message "ok" (mentions_hoister : bool)]
  | exception exn ->
    (match Location.Error.of_exn exn with
     | Some error ->
       print_s [%message "raised" ~_:(Location.Error.message error : string)]
     | None -> raise exn)
;;

let%expect_test "a phrase that raises after registering css does not leak registrations \
                 into the next phrase"
  =
  run_phrase
    {src|
      module A = [%css stylesheet {|.a { color: red; }|}]
      module B = [%css stylesheet {|.b { color: blue |}]
    |src};
  [%expect {| (raised "Declaration must end with a semicolon.") |}];
  (* A's registrations were left in the registry by the failed run above; the next run
     must not emit them. *)
  run_phrase {| let x = 1 |};
  [%expect {| (ok (mentions_hoister false)) |}];
  (* And a phrase that does register css only emits its own registrations. *)
  run_phrase {src| module A = [%css stylesheet {|.a { color: red; }|}] |src};
  [%expect {| (ok (mentions_hoister true)) |}];
  run_phrase {| let y = 2 |};
  [%expect {| (ok (mentions_hoister false)) |}]
;;
