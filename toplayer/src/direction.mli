open! Core

(** [Resolved.t] is a concrete side of an anchor. *)
module Resolved : sig
  type t =
    | Left
    | Right
    | Top
    | Bottom
  [@@deriving sexp_of]
end

(** [Direction.t] controls where floating content is placed relative to its anchor.

    - [Auto] tries each side in the default order.
    - [Fixed side] always uses [side], cropping content that is off-screen.
    - [Prefer side] tries [side], then the opposite and perpendicular sides. *)
type t =
  | Auto
  | Fixed of Resolved.t
  | Prefer of Resolved.t
[@@deriving sexp_of]
