open! Core
open Bonsai_term

val component
  :  Bonsai_term.Bonsai.graph @ local
  -> (?attrs:Attr.t list -> string -> View.t) Bonsai_term.Bonsai.t
