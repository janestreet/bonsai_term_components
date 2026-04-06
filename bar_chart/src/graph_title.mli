open! Core
open Bonsai_term

val view
  :  string
  -> width:int
  -> text_color:Attr.Color.t option
  -> border_color:Attr.Color.t option
  -> View.t
