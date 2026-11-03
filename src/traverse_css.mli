open! Core
open! Ppxlib
open Css_parser

module Original_and_post_processed : sig
  type 'a t =
    { original : 'a
    ; post_processed : 'a
    }
end

module Transform : sig
  type result =
    { stylesheet : Rule.t Original_and_post_processed.t Rule_id.Map.t * location
    ; identifier_mapping : expression Css_identifier.Table.t
    ; hash : string
    }

  val generate_hash : disable_hashing:bool -> pos:position -> string -> string

  (* Transform takes a string of css and produces a new css string, with all of the
     identifiers ammended with a hash. The mapping from original identifier to hashed
     identifier is also returned.

     [pos] is the source-code-position of the css string in the ocaml file, so that error
     messages from parsing the css show up in the right location. *)
  val f
    :  pos_for_hashing:position
    -> original_css_string:string
    -> should_hash_identifier:
         (Css_identifier.t -> [ `Hash | `Dont_hash | `Dont_hash_prefixes of string ])
    -> disable_hashing:bool
    -> Stable_stylesheet.t
    -> result
end

val get_all_identifiers : Stable_stylesheet.t -> Css_identifier.Set.t

val raise_if_unused_dont_hash_or_prefixes_or_collisions
  :  loc:location
  -> unused_allow_set:String.Set.t
  -> unused_dont_hash:String.Set.t
  -> unused_dont_hash_prefixes:String.Set.t
  -> should_hash_identifier:
       (Css_identifier.t -> [ `Hash | `Dont_hash | `Dont_hash_prefixes of string ])
  -> disable_hashing:bool
  -> Stable_stylesheet.t
  -> unit

module For_testing : sig
  val map_style_sheet
    :  Stable_stylesheet.t
    -> f:(Css_identifier.t -> location -> label)
    -> Stable_stylesheet.t
end
