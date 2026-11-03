open! Core
open Ppxlib
open Ppx_css

let loc = Test_util.loc_with_mock_name

let catch_location_error ~f =
  try f () with
  | ex ->
    (match Location.Error.of_exn ex with
     | Some error -> print_endline (Location.Error.message error)
     | None -> raise ex)
;;

let test expr =
  catch_location_error ~f:(fun () ->
    let%tydi { txt = structure; hoisted_structure_items; _ } =
      expr |> For_testing.generate_struct ~loc ~disable_hashing:false
    in
    structure |> Pprintast.string_of_structure |> print_endline;
    print_endline (Pprintast.string_of_structure hoisted_structure_items))
;;

let%expect_test "basic" =
  test
    [%expr
      stylesheet
        {|.hello {
      background-color: #{color};
  }|}];
  [%expect
    {xxx|
    [@@@ocaml.warning "-32"]
    let __type_info_for_ppx_css :
      ?dont_hash:string list -> ?dont_hash_prefixes:string list -> string -> unit
      = fun ?dont_hash:_  ?dont_hash_prefixes:_  _ -> ()
    module type S  =
      sig
        module For_referencing : sig val hello : string end
        val hello : Virtual_dom.Vdom.Attr.t
      end
    type t = (module S)
    module Default : S =
      struct
        let ppx_css__internal_anonymous_variables__001_ =
          let ppx_css_temp_variable__003_ = (((color)[@merlin.focus ]) : string) in
          Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
            [({|--ppx_css_foo_anon_variable_1_hash_197dfae78d|},
               ppx_css_temp_variable__003_)]
        module For_referencing = struct let hello = {|hello_hash_197dfae78d|} end
        let hello =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|hello_hash_197dfae78d|})
              ppx_css__internal_anonymous_variables__001_)
          [@merlin.focus ])
      end
    include Default
    let default : t = (module Default)
    let sheet_x__002___197dfae78d__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__002___197dfae78d__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .hello_hash_197dfae78d {
      background-color: var(--ppx_css_foo_anon_variable_1_hash_197dfae78d);
    }|})
    |xxx}]
;;

let%expect_test "basic with many variables" =
  test
    [%expr
      stylesheet
        {|.hello {
      background-color: #{color};
      color: #{color2};
  }|}];
  [%expect
    {xxx|
    [@@@ocaml.warning "-32"]
    let __type_info_for_ppx_css :
      ?dont_hash:string list -> ?dont_hash_prefixes:string list -> string -> unit
      = fun ?dont_hash:_  ?dont_hash_prefixes:_  _ -> ()
    module type S  =
      sig
        module For_referencing : sig val hello : string end
        val hello : Virtual_dom.Vdom.Attr.t
      end
    type t = (module S)
    module Default : S =
      struct
        let ppx_css__internal_anonymous_variables__004_ =
          let ppx_css_temp_variable__006_ = (((color)[@merlin.focus ]) : string) in
          let ppx_css_temp_variable__007_ = (((color2)[@merlin.focus ]) : string) in
          Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
            [({|--ppx_css_foo_anon_variable_2_hash_80751110d9|},
               ppx_css_temp_variable__006_);
            ({|--ppx_css_foo_anon_variable_3_hash_80751110d9|},
              ppx_css_temp_variable__007_)]
        module For_referencing = struct let hello = {|hello_hash_80751110d9|} end
        let hello =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|hello_hash_80751110d9|})
              ppx_css__internal_anonymous_variables__004_)
          [@merlin.focus ])
      end
    include Default
    let default : t = (module Default)
    let sheet_x__005___80751110d9__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__005___80751110d9__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .hello_hash_80751110d9 {
      background-color: var(--ppx_css_foo_anon_variable_2_hash_80751110d9);
      color: var(--ppx_css_foo_anon_variable_3_hash_80751110d9);
    }|})
    |xxx}]
;;

let%expect_test "basic with modules" =
  test
    [%expr
      stylesheet
        {|.hello {
      background-color: #{color#Css_gen.Color};
      min-width: #{width#Css_gen.Length};
  }|}];
  [%expect
    {xxx|
    [@@@ocaml.warning "-32"]
    let __type_info_for_ppx_css :
      ?dont_hash:string list -> ?dont_hash_prefixes:string list -> string -> unit
      = fun ?dont_hash:_  ?dont_hash_prefixes:_  _ -> ()
    module type S  =
      sig
        module For_referencing : sig val hello : string end
        val hello : Virtual_dom.Vdom.Attr.t
      end
    type t = (module S)
    module Default : S =
      struct
        let ppx_css__internal_anonymous_variables__008_ =
          let ppx_css_temp_variable__010_ = (((Css_gen.Color.to_string_css color)
            [@merlin.focus ]) : string) in
          let ppx_css_temp_variable__011_ =
            (((Css_gen.Length.to_string_css width)[@merlin.focus ]) : string) in
          Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
            [({|--ppx_css_foo_anon_variable_4_hash_a2a280d7e4|},
               ppx_css_temp_variable__010_);
            ({|--ppx_css_foo_anon_variable_5_hash_a2a280d7e4|},
              ppx_css_temp_variable__011_)]
        module For_referencing = struct let hello = {|hello_hash_a2a280d7e4|} end
        let hello =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|hello_hash_a2a280d7e4|})
              ppx_css__internal_anonymous_variables__008_)
          [@merlin.focus ])
      end
    include Default
    let default : t = (module Default)
    let sheet_x__009___a2a280d7e4__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__009___a2a280d7e4__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .hello_hash_a2a280d7e4 {
      background-color: var(--ppx_css_foo_anon_variable_4_hash_a2a280d7e4);
      min-width: var(--ppx_css_foo_anon_variable_5_hash_a2a280d7e4);
    }|})
    |xxx}]
;;

let%expect_test "Evaluation order matters" =
  test
    [%expr
      stylesheet
        {|.hello {
      background-color: #{first ()#Css_gen.Color};
      background-color: #{second ()#Beep};
      background-color: #{third ()};
      background-color: #{fourth ()#Css_gen.Color};
  }|}];
  [%expect
    {xxx|
    [@@@ocaml.warning "-32"]
    let __type_info_for_ppx_css :
      ?dont_hash:string list -> ?dont_hash_prefixes:string list -> string -> unit
      = fun ?dont_hash:_  ?dont_hash_prefixes:_  _ -> ()
    module type S  =
      sig
        module For_referencing : sig val hello : string end
        val hello : Virtual_dom.Vdom.Attr.t
      end
    type t = (module S)
    module Default : S =
      struct
        let ppx_css__internal_anonymous_variables__012_ =
          let ppx_css_temp_variable__014_ =
            (((Css_gen.Color.to_string_css (first ()))[@merlin.focus ]) :
            string) in
          let ppx_css_temp_variable__015_ = (((Beep.to_string_css (second ()))
            [@merlin.focus ]) : string) in
          let ppx_css_temp_variable__016_ = (((third ())
            [@merlin.focus ]) : string) in
          let ppx_css_temp_variable__017_ =
            (((Css_gen.Color.to_string_css (fourth ()))
            [@merlin.focus ]) : string) in
          Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
            [({|--ppx_css_foo_anon_variable_6_hash_e5bb3f5b6c|},
               ppx_css_temp_variable__014_);
            ({|--ppx_css_foo_anon_variable_7_hash_e5bb3f5b6c|},
              ppx_css_temp_variable__015_);
            ({|--ppx_css_foo_anon_variable_8_hash_e5bb3f5b6c|},
              ppx_css_temp_variable__016_);
            ({|--ppx_css_foo_anon_variable_9_hash_e5bb3f5b6c|},
              ppx_css_temp_variable__017_)]
        module For_referencing = struct let hello = {|hello_hash_e5bb3f5b6c|} end
        let hello =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|hello_hash_e5bb3f5b6c|})
              ppx_css__internal_anonymous_variables__012_)
          [@merlin.focus ])
      end
    include Default
    let default : t = (module Default)
    let sheet_x__013___e5bb3f5b6c__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__013___e5bb3f5b6c__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .hello_hash_e5bb3f5b6c {
      background-color: var(--ppx_css_foo_anon_variable_6_hash_e5bb3f5b6c);
      background-color: var(--ppx_css_foo_anon_variable_7_hash_e5bb3f5b6c);
      background-color: var(--ppx_css_foo_anon_variable_8_hash_e5bb3f5b6c);
      background-color: var(--ppx_css_foo_anon_variable_9_hash_e5bb3f5b6c);
    }|})
    |xxx}]
;;

let%expect_test "Anonymous variable and user defined variable are both hashed (different \
                 from inline expression.)"
  =
  test
    [%expr
      stylesheet
        {|.hello {
      background-color: #{color};
      width : var(--bar);
  }|}];
  [%expect
    {xxx|
    [@@@ocaml.warning "-32"]
    let __type_info_for_ppx_css :
      ?dont_hash:string list -> ?dont_hash_prefixes:string list -> string -> unit
      = fun ?dont_hash:_  ?dont_hash_prefixes:_  _ -> ()
    module type S  =
      sig
        module Variables :
        sig
          val set : ?bar:string -> unit -> Virtual_dom.Vdom.Attr.t
          val set_all : bar:string -> Virtual_dom.Vdom.Attr.t
        end
        module For_referencing : sig val bar : string val hello : string end
        val hello : Virtual_dom.Vdom.Attr.t
      end
    type t = (module S)
    module Default : S =
      struct
        let ppx_css__internal_anonymous_variables__018_ =
          let ppx_css_temp_variable__020_ = (((color)[@merlin.focus ]) : string) in
          Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
            [({|--ppx_css_foo_anon_variable_10_hash_93ab590d6d|},
               ppx_css_temp_variable__020_)]
        module Variables =
          struct
            let ppx_css_variable_set__023_ ?bar () =
              let ppx_css_acc__021_ = [] in
              let ppx_css_acc__021_ =
                match bar with
                | None -> ppx_css_acc__021_
                | Some ppx_css_value__022_ ->
                    ({|--bar_hash_93ab590d6d|}, ppx_css_value__022_) ::
                    ppx_css_acc__021_ in
              Virtual_dom.Vdom.Attr.combine
                ppx_css__internal_anonymous_variables__018_
                (Virtual_dom.Vdom.Attr.__css_vars_no_kebabs ppx_css_acc__021_)
            let set = ppx_css_variable_set__023_
            let set_all ~bar = ppx_css_variable_set__023_ () ~bar
          end
        module For_referencing =
          struct
            let bar = {|--bar_hash_93ab590d6d|}
            let hello = {|hello_hash_93ab590d6d|}
          end
        let hello =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|hello_hash_93ab590d6d|})
              ppx_css__internal_anonymous_variables__018_)
          [@merlin.focus ])
      end
    include Default
    let default : t = (module Default)
    let sheet_x__019___93ab590d6d__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__019___93ab590d6d__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .hello_hash_93ab590d6d {
      background-color: var(--ppx_css_foo_anon_variable_10_hash_93ab590d6d);
      width: var(--bar_hash_93ab590d6d);
    }|})
    |xxx}]
;;

let%expect_test "Anonymous variable and user defined variable are both hashed (different \
                 from inline expression.)"
  =
  test
    [%expr
      stylesheet
        {|.hello {
      background-color: #{color};
      width : var(--bar);
  }|}
        ~rewrite:[ "--bar", "--foo" ]];
  [%expect
    {xxx|
    The use of ~rewrite is deprecated, please use ~dont_hash or ~dont_hash_prefixes
           instead. Alternatively, consider writing all of your CSS in the same %css
           stylesheet incantation. Deprecating ~rewrite allows for more optimiztions in ppx_css,
           at the expense of expressibility. We've audited bonsai apps and believe this expressibility
           was unused so we've removed it. If this conflicts with your use case please reach out.
    |xxx}]
;;

let%expect_test "dont hash" =
  test
    [%expr
      stylesheet
        {|.hello {
      background-color: #{color};
      width : var(--bar);
  }|}
        ~dont_hash:[ "--bar" ]];
  [%expect
    {xxx|
    [@@@ocaml.warning "-32"]
    let __type_info_for_ppx_css :
      ?dont_hash:string list -> ?dont_hash_prefixes:string list -> string -> unit
      = fun ?dont_hash:_  ?dont_hash_prefixes:_  _ -> ()
    module type S  =
      sig
        module Variables :
        sig
          val set : ?bar:string -> unit -> Virtual_dom.Vdom.Attr.t
          val set_all : bar:string -> Virtual_dom.Vdom.Attr.t
        end
        module For_referencing : sig val bar : string val hello : string end
        val hello : Virtual_dom.Vdom.Attr.t
      end
    type t = (module S)
    module Default : S =
      struct
        let ppx_css__internal_anonymous_variables__024_ =
          let ppx_css_temp_variable__026_ = (((color)[@merlin.focus ]) : string) in
          Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
            [({|--ppx_css_foo_anon_variable_11_hash_93ab590d6d|},
               ppx_css_temp_variable__026_)]
        module Variables =
          struct
            let ppx_css_variable_set__029_ ?bar () =
              let ppx_css_acc__027_ = [] in
              let ppx_css_acc__027_ =
                match bar with
                | None -> ppx_css_acc__027_
                | Some ppx_css_value__028_ -> ({|--bar|}, ppx_css_value__028_) ::
                    ppx_css_acc__027_ in
              Virtual_dom.Vdom.Attr.combine
                ppx_css__internal_anonymous_variables__024_
                (Virtual_dom.Vdom.Attr.__css_vars_no_kebabs ppx_css_acc__027_)
            let set = ppx_css_variable_set__029_
            let set_all ~bar = ppx_css_variable_set__029_ () ~bar
          end
        module For_referencing =
          struct let bar = {|--bar|}
                 let hello = {|hello_hash_93ab590d6d|} end
        let hello =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|hello_hash_93ab590d6d|})
              ppx_css__internal_anonymous_variables__024_)
          [@merlin.focus ])
      end
    include Default
    let default : t = (module Default)
    let sheet_x__025___93ab590d6d__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__025___93ab590d6d__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .hello_hash_93ab590d6d {
      background-color: var(--ppx_css_foo_anon_variable_11_hash_93ab590d6d);
      width: var(--bar);
    }|})
    |xxx}]
;;

let%expect_test "dont hash prefixes does not affect anonymous variables" =
  test
    [%expr
      stylesheet
        {|.hello {
      background-color: #{color};
      width : var(--bar);
  }|}
        ~dont_hash_prefixes:[ "--" ]];
  [%expect
    {xxx|
    [@@@ocaml.warning "-32"]
    let __type_info_for_ppx_css :
      ?dont_hash:string list -> ?dont_hash_prefixes:string list -> string -> unit
      = fun ?dont_hash:_  ?dont_hash_prefixes:_  _ -> ()
    module type S  =
      sig
        module Variables :
        sig
          val set : ?bar:string -> unit -> Virtual_dom.Vdom.Attr.t
          val set_all : bar:string -> Virtual_dom.Vdom.Attr.t
        end
        module For_referencing : sig val bar : string val hello : string end
        val hello : Virtual_dom.Vdom.Attr.t
      end
    type t = (module S)
    module Default : S =
      struct
        let ppx_css__internal_anonymous_variables__030_ =
          let ppx_css_temp_variable__032_ = (((color)[@merlin.focus ]) : string) in
          Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
            [({|--ppx_css_foo_anon_variable_12_hash_93ab590d6d|},
               ppx_css_temp_variable__032_)]
        module Variables =
          struct
            let ppx_css_variable_set__035_ ?bar () =
              let ppx_css_acc__033_ = [] in
              let ppx_css_acc__033_ =
                match bar with
                | None -> ppx_css_acc__033_
                | Some ppx_css_value__034_ -> ({|--bar|}, ppx_css_value__034_) ::
                    ppx_css_acc__033_ in
              Virtual_dom.Vdom.Attr.combine
                ppx_css__internal_anonymous_variables__030_
                (Virtual_dom.Vdom.Attr.__css_vars_no_kebabs ppx_css_acc__033_)
            let set = ppx_css_variable_set__035_
            let set_all ~bar = ppx_css_variable_set__035_ () ~bar
          end
        module For_referencing =
          struct let bar = {|--bar|}
                 let hello = {|hello_hash_93ab590d6d|} end
        let hello =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|hello_hash_93ab590d6d|})
              ppx_css__internal_anonymous_variables__030_)
          [@merlin.focus ])
      end
    include Default
    let default : t = (module Default)
    let sheet_x__031___93ab590d6d__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__031___93ab590d6d__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .hello_hash_93ab590d6d {
      background-color: var(--ppx_css_foo_anon_variable_12_hash_93ab590d6d);
      width: var(--bar);
    }|})
    |xxx}]
;;

let%expect_test "dont hash prefixes does not affect anonymous variables" =
  test
    [%expr
      stylesheet
        {|.hello {
      background-color: #{color};
      width : var(--bar);
  }|}
        ~dont_hash_prefixes:[ "--" ]];
  [%expect
    {xxx|
    [@@@ocaml.warning "-32"]
    let __type_info_for_ppx_css :
      ?dont_hash:string list -> ?dont_hash_prefixes:string list -> string -> unit
      = fun ?dont_hash:_  ?dont_hash_prefixes:_  _ -> ()
    module type S  =
      sig
        module Variables :
        sig
          val set : ?bar:string -> unit -> Virtual_dom.Vdom.Attr.t
          val set_all : bar:string -> Virtual_dom.Vdom.Attr.t
        end
        module For_referencing : sig val bar : string val hello : string end
        val hello : Virtual_dom.Vdom.Attr.t
      end
    type t = (module S)
    module Default : S =
      struct
        let ppx_css__internal_anonymous_variables__036_ =
          let ppx_css_temp_variable__038_ = (((color)[@merlin.focus ]) : string) in
          Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
            [({|--ppx_css_foo_anon_variable_13_hash_93ab590d6d|},
               ppx_css_temp_variable__038_)]
        module Variables =
          struct
            let ppx_css_variable_set__041_ ?bar () =
              let ppx_css_acc__039_ = [] in
              let ppx_css_acc__039_ =
                match bar with
                | None -> ppx_css_acc__039_
                | Some ppx_css_value__040_ -> ({|--bar|}, ppx_css_value__040_) ::
                    ppx_css_acc__039_ in
              Virtual_dom.Vdom.Attr.combine
                ppx_css__internal_anonymous_variables__036_
                (Virtual_dom.Vdom.Attr.__css_vars_no_kebabs ppx_css_acc__039_)
            let set = ppx_css_variable_set__041_
            let set_all ~bar = ppx_css_variable_set__041_ () ~bar
          end
        module For_referencing =
          struct let bar = {|--bar|}
                 let hello = {|hello_hash_93ab590d6d|} end
        let hello =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|hello_hash_93ab590d6d|})
              ppx_css__internal_anonymous_variables__036_)
          [@merlin.focus ])
      end
    include Default
    let default : t = (module Default)
    let sheet_x__037___93ab590d6d__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__037___93ab590d6d__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .hello_hash_93ab590d6d {
      background-color: var(--ppx_css_foo_anon_variable_13_hash_93ab590d6d);
      width: var(--bar);
    }|})
    |xxx}]
;;

let%expect_test "dont-hash-prefixes unused" =
  test
    [%expr
      stylesheet
        {|.hello {
      background-color: #{color};
  }|}
        ~dont_hash_prefixes:[ "--" ]];
  [%expect {xxx| Unused prefixes: (--) |xxx}]
;;

let%expect_test "duplicate classes, many classes" =
  (* Interpolation expressions are only evaluated once despite appearing in many spots. *)
  test
    [%expr
      stylesheet
        {|
        .a, .b, .c:not(.d) { background-color: #{f ()}; }

        .d:hover .a { background-color: #{g ()#Color}; }
        |}];
  [%expect
    {xxx|
    [@@@ocaml.warning "-32"]
    let __type_info_for_ppx_css :
      ?dont_hash:string list -> ?dont_hash_prefixes:string list -> string -> unit
      = fun ?dont_hash:_  ?dont_hash_prefixes:_  _ -> ()
    module type S  =
      sig
        module For_referencing :
        sig val a : string val b : string val c : string val d : string end
        val a : Virtual_dom.Vdom.Attr.t
        val b : Virtual_dom.Vdom.Attr.t
        val c : Virtual_dom.Vdom.Attr.t
        val d : Virtual_dom.Vdom.Attr.t
      end
    type t = (module S)
    module Default : S =
      struct
        let ppx_css__internal_anonymous_variables__043_ =
          let ppx_css_temp_variable__045_ = (((f ())[@merlin.focus ]) : string) in
          let ppx_css_temp_variable__046_ = (((Color.to_string_css (g ()))
            [@merlin.focus ]) : string) in
          Virtual_dom.Vdom.Attr.__css_vars_no_kebabs
            [({|--ppx_css_foo_anon_variable_15_hash_5a11a796c0|},
               ppx_css_temp_variable__045_);
            ({|--ppx_css_foo_anon_variable_16_hash_5a11a796c0|},
              ppx_css_temp_variable__046_)]
        module For_referencing =
          struct
            let a = {|a_hash_5a11a796c0|}
            let b = {|b_hash_5a11a796c0|}
            let c = {|c_hash_5a11a796c0|}
            let d = {|d_hash_5a11a796c0|}
          end
        let a =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|a_hash_5a11a796c0|})
              ppx_css__internal_anonymous_variables__043_)
          [@merlin.focus ])
        let b =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|b_hash_5a11a796c0|})
              ppx_css__internal_anonymous_variables__043_)
          [@merlin.focus ])
        let c =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|c_hash_5a11a796c0|})
              ppx_css__internal_anonymous_variables__043_)
          [@merlin.focus ])
        let d =
          ((Virtual_dom.Vdom.Attr.combine
              (Virtual_dom.Vdom.Attr.class_ {|d_hash_5a11a796c0|})
              ppx_css__internal_anonymous_variables__043_)
          [@merlin.focus ])
      end
    include Default
    let default : t = (module Default)
    let sheet_x__044___5a11a796c0__0 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let sheet_x__044___5a11a796c0__1 =
      let sheet = Inline_css.Private.create_stylesheet () in
      Inline_css.Private.append_stylesheet sheet; sheet
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__044___5a11a796c0__0
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .a_hash_5a11a796c0, .b_hash_5a11a796c0, .c_hash_5a11a796c0:not(.d_hash_5a11a796c0) {
      background-color: var(--ppx_css_foo_anon_variable_15_hash_5a11a796c0);
    }|})
    let () =
      Inline_css.Private.update_stylesheet' sheet_x__044___5a11a796c0__1
        (Inline_css.Ppx_css_runtime.string
           {|
    /* app/foo/foo.ml */

    .d_hash_5a11a796c0:hover .a_hash_5a11a796c0 {
      background-color: var(--ppx_css_foo_anon_variable_16_hash_5a11a796c0);
    }|})
    |xxx}]
;;
