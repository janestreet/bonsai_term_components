open! Core
open Bonsai_term

(** Floating tooltips for [Bonsai_term] views.

    For hover-driven tooltips to work, calling applications must:
    1. start with [~mouse:Mouse_reporting.All_mouse_events]
    2. thread [Bonsai_term_hover.handler] through the top-level event handler
    3. call [Bonsai_term_toplayer.resolve_toplayer] on the top-level view.

    An [`Always_show] tooltip is not hover-driven, so it only needs 3. *)

module Direction = Bonsai_term_toplayer.Direction
module Alignment = Bonsai_term_toplayer.Alignment

(** When the tooltip is visible. *)
module Behavior : sig
  type t =
    [ `Interactive
    | `Non_interactive
    | `Always_show
    ]
end

(** [component] attaches a floating tooltip to [anchor].

    Defaults:

    - [surface_attrs]: the color scheme's [Text] on [Surface1]
    - [direction]: [Direction.Auto]
    - [alignment]: [Alignment.Center]
    - [behavior]: [`Non_interactive]
    - [arrow]: [`Default]
    - [show_delay]: 150ms
    - [hide_grace_period]: 100ms

    [surface_attrs] are applied to the surface and arrow after the default colors. The
    [tooltip] view is not restyled, so callers should style custom content explicitly.

    [direction] defaults to [Auto]. Use [Fixed side] to require one side or [Prefer side]
    to fall back when the preferred side has too little room.

    [arrow] can be [`Default] or [`None].

    [hide_grace_period] only applies to [`Interactive] tooltips. *)
val component
  :  ?surface_attrs:Attr.t list Bonsai.t
  -> ?direction:Direction.t
  -> ?alignment:Alignment.t
  -> ?behavior:Behavior.t
  -> ?arrow:[ `Default | `None ]
  -> ?show_delay:Time_ns.Span.t
  -> ?hide_grace_period:Time_ns.Span.t
  -> anchor:View.t Bonsai.t
  -> tooltip:View.t Bonsai.t
  -> Bonsai.graph @ local
  -> View.t Bonsai.t

(** [text] is [component] specialized to text content. [tooltip] is word-wrapped to
    [max_width] terminal cells (default 40). [attrs] style the text, surface, and arrow.

    Wrapping happens before placement, so the tooltip is cropped rather than re-wrapped if
    it doesn't fit: on terminals that may be narrower than [max_width] + 4 (the border and
    padding), derive [max_width] from the app's [Dimensions.t]. *)
val text
  :  ?attrs:Attr.t list Bonsai.t
  -> ?direction:Direction.t
  -> ?alignment:Alignment.t
  -> ?behavior:Behavior.t
  -> ?arrow:[ `Default | `None ]
  -> ?show_delay:Time_ns.Span.t
  -> ?hide_grace_period:Time_ns.Span.t
  -> ?max_width:int Bonsai.t
  -> anchor:View.t Bonsai.t
  -> tooltip:string Bonsai.t
  -> Bonsai.graph @ local
  -> View.t Bonsai.t
