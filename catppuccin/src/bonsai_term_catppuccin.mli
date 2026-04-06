open! Core
open Bonsai_term
open Bonsai

(** This library contains hard-coded constants for Catppuccin colors:
    https://github.com/catppuccin/catppuccin *)

(** The color space that, combined with a [Flavor], become an actual [Rgb] value *)
type t =
  | Rosewater
  | Flamingo
  | Pink
  | Mauve
  | Red
  | Maroon
  | Peach
  | Yellow
  | Green
  | Teal
  | Sky
  | Sapphire
  | Blue
  | Lavender
  | Text
  | Subtext1
  | Subtext0
  | Overlay2
  | Overlay1
  | Overlay0
  | Surface2
  | Surface1
  | Surface0
  | Base
  | Mantle
  | Crust
[@@deriving sexp, equal, enumerate, compare, string]

include Comparable.S_plain with type t := t

module Rgb : sig
  type t =
    { r : int
    ; b : int
    ; g : int
    }
  [@@deriving globalize, sexp ~portable, equal ~portable, compare]
end

(** The mapping from the color space to concrete RGB values *)
module Flavor : sig
  type t =
    { rosewater : Rgb.t
    ; flamingo : Rgb.t
    ; pink : Rgb.t
    ; mauve : Rgb.t
    ; red : Rgb.t
    ; maroon : Rgb.t
    ; peach : Rgb.t
    ; yellow : Rgb.t
    ; green : Rgb.t
    ; teal : Rgb.t
    ; sky : Rgb.t
    ; sapphire : Rgb.t
    ; blue : Rgb.t
    ; lavender : Rgb.t
    ; text : Rgb.t
    ; subtext1 : Rgb.t
    ; subtext0 : Rgb.t
    ; overlay2 : Rgb.t
    ; overlay1 : Rgb.t
    ; overlay0 : Rgb.t
    ; surface2 : Rgb.t
    ; surface1 : Rgb.t
    ; surface0 : Rgb.t
    ; base : Rgb.t
    ; mantle : Rgb.t
    ; crust : Rgb.t
    ; is_dark : bool
    }
  [@@deriving sexp ~portable, equal ~portable, compare]

  val is_dark : t -> bool
end

module Latte : sig
  val flavor : Flavor.t
end

module Mocha : sig
  val flavor : Flavor.t
end

module Frappe : sig
  val flavor : Flavor.t
end

module Macchiato : sig
  val flavor : Flavor.t
end

(** A variant of the valid [Flavor]s defined in this library *)
module Flavor_name : sig
  type t =
    | Mocha
    | Macchiato
    | Frappe
    | Latte
  [@@deriving sexp ~portable, equal ~portable, compare ~portable, enumerate, string]

  val to_flavor : t -> Flavor.t
end

val color : flavor:Flavor.t -> t -> Attr.Color.t
val color' : t Bonsai.t -> local_ Bonsai.graph -> Attr.Color.t Bonsai.t
val flavor : local_ Bonsai.graph -> Flavor.t Bonsai.t

val set_flavor_within
  :  Flavor.t Bonsai.t
  -> (local_ Bonsai.graph -> 'a Bonsai.t)
  -> local_ Bonsai.graph
  -> 'a Bonsai.t

(** A version of [set_flavor_within] that is specialized for the common "application" type *)
val set_flavor_within_app
  :  Flavor.t Bonsai.t
  -> (local_ Bonsai.graph -> view:View.t Bonsai.t * handler:'b Bonsai.t)
  -> local_ Bonsai.graph
  -> view:View.t Bonsai.t * handler:'b Bonsai.t

val to_rgb : Flavor.t -> t -> Rgb.t
