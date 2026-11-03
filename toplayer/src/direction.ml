open! Core

module Resolved = struct
  type t =
    | Left
    | Right
    | Top
    | Bottom
  [@@deriving sexp_of]
end

type t =
  | Auto
  | Fixed of Resolved.t
  | Prefer of Resolved.t
[@@deriving sexp_of]
