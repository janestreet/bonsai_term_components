open! Core

(** [Alignment.t] is how the tooltip / context menu should be attempted to be "centered"
    aligned depending relative to the [Direction] and the [Content]. *)

type t =
  | Start
  | Center
  | End
[@@deriving sexp_of]
