open! Core
open Ppxlib

(** [Data_type_extensions] are a list of exn functions that create [Css_data_type] values.
    The extensions allow us to raise the exception at compile-time instead of at runtime.
    For example:

    {[
      let hex_color = [%css.hex_color "#ffffff"]
      let custom_property_name = [%css.custom_property_name "--theme-color"]
      let ident = [%css.ident "regular-ident"]
      let variable = [%css.var "--theme-color"]
      let variable_with_default = [%css.var "--theme-color" ~default:"red"]
    ]} *)

module Kind : sig
  type t =
    | Hex_color
    | Custom_property_name
    | Ident
    | Var
end

val creation_extensions : Extension.t list Lazy.t
val expand : loc:location -> kind:Kind.t -> expression -> expression
