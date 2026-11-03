open! Core
open Bonsai_term

module Kind : sig
  type t =
    | Dot
    | Line
end

val component
  :  ?kind:Kind.t
  -> ?attrs:Attr.t list Bonsai.t
  -> Bonsai.graph @ local
  -> View.t Bonsai.t
