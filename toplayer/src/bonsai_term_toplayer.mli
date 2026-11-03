open! Core
open Bonsai_term
module Direction = Direction
module Alignment = Alignment

module Placement : sig
  (** Where a piece of floating content ended up. *)
  type t =
    { direction : Direction.Resolved.t
    (** The side of the anchor that the content was placed on. *)
    ; anchor : Region.t
    (** The anchor's region, relative to the floating content's own top-left corner. *)
    }
end

module Decoration : sig
  (** An overlay to decorate the appearance of some floating content. *)
  type t

  val none : t

  (** [overlay ~x ~y view] requests that [view] be drawn at [(x, y)] over the floating
      content. [resolve_toplayer] raises if any part of [view] falls outside the content. *)
  val overlay : x:int -> y:int -> View.t -> t
end

(** [tag ~floating_content:(View.text "hello") (View.text "anchor")] will attempt to
    "float" "hello" next to anchor.

    IMPORTANT NOTE: This library does not work unless you call [resolve_toplayer] in the
    top-level view of your app which will actually do the "placement" of your app.

    [direction] defaults to [Auto], which tries [Right], [Left], [Bottom], and [Top].
    [Fixed side] always uses [side]. [Prefer side] tries [side], then the opposite and
    perpendicular sides. If no side has enough room, placement uses [Right] and crops the
    content. Oversized content may also be cropped along the cross axis.

    [alignment] defaults to [Start] and controls placement along the cross axis.

    [decorate] runs after placement and returns an overlay for the floating content.

    If [backdrop] is supplied, [resolve_toplayer] passes it the screen dimensions and
    draws the resulting view directly below the floating content, covering lower layers. *)
val tag
  :  ?direction:Direction.t
  -> ?alignment:Alignment.t
  -> ?decorate:(Placement.t -> content_dimensions:Dimensions.t -> Decoration.t)
  -> ?backdrop:(dimensions:Dimensions.t -> View.t)
  -> floating_content:View.t
  -> View.t
  -> View.t

(** [resolve_toplayer] will "render" the top-layer elements of your app. If a floating
    content, decides to register some more elements of its own, this library will
    recursively "layer" / "render" all of the layers such that they fit within
    [dimensions]. *)
val resolve_toplayer : dimensions:Dimensions.t -> View.t -> View.t
