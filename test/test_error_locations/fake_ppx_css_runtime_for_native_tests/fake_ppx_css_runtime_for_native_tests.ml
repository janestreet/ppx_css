open! Core

module Vdom = struct
  module Attr = struct
    type t = unit

    let __css_vars_no_kebabs _ = ()
    let combine () () = ()
    let class_ _ = ()
  end
end

module Css_gen = struct
  module Color = struct
    let to_string_css _ = "beep boop I am a test stub."
  end
end

module Js_of_ocaml = struct
  module Js = struct
    type js_string = string
    type 'a t = 'a
  end
end

module Inline_css = struct
  module Ppx_css_runtime = struct
    let string = Fn.id
  end

  module Private = struct
    module Stylesheet = struct
      type t = unit
    end

    let append _ = ()
    let append_stylesheet _ = ()
    let create_stylesheet () = ()
    let update_stylesheet _ _ = ()
    let update_stylesheet' _ _ = ()
  end
end

module Ppx_css_runtime = Ppx_css_runtime
