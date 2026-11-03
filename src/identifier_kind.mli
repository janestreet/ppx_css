open! Core

type t =
  | Pattern
  | Expression
[@@deriving variants, compare ~localize, sexp]

include Comparable.S with type t := t

val all : Set.t
