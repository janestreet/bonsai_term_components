open! Core
open Bonsai_term

(** A popover attaches floating content to a view. Callers open and close it by scheduling
    effects from event handlers or RPC completions. For content controlled only by hover,
    use [Bonsai_term_tooltip].

    Applications must:
    1. Call `Bonsai_term_toplayer.resolve_toplayer` on the top-level view.
    2. When [close_on_click_outside] is [true] or using click handlers in the anchor or
       content, thread `Bonsai_term_click_handler.handler` through the top-level event
       handler. *)

module Direction = Bonsai_term_toplayer.Direction
module Alignment = Bonsai_term_toplayer.Alignment

module Controls : sig
  (** Owns a popover's open state. Create one value per popover and pass it to
      [component]. The caller schedules [open_], [close], or [toggle] from its event
      handlers. *)
  type t =
    { is_open : bool Bonsai.t
    ; open_ : unit Effect.t Bonsai.t
    ; close : unit Effect.t Bonsai.t
    ; toggle : unit Effect.t Bonsai.t
    }

  val create : Bonsai.graph @ local -> t
end

(** [component] attaches a floating popover to [anchor], shown while [controls] is open.

    [content] is active only while the popover is open, but its state persists across
    closes. Reset it with [on_deactivate] or [Bonsai.with_model_resetter]. [content]
    receives [close] for close buttons and similar controls. When the application uses
    [Bonsai_term_click_handler.handler], the popover consumes otherwise-unhandled clicks
    inside its bounds.

    When [close_on_click_outside] is [true], a screen-sized transparent backdrop closes
    the popover when clicked. If several popovers are open, the topmost popover and its
    backdrop prevent clicks from reaching popovers below it. Stacking follows anchor/view
    composition order rather than the order in which popovers opened.

    [wrap_surface] wraps the rendered surface. For example, pass the [wrap] function from
    [Bonsai_term_hover.on_hover] to observe whether the pointer is over the popover
    (useful for keeping a hover-triggered popover open while interacting with its
    contents).

    Popovers do not handle Escape. Schedule [Controls.close] from the application's event
    handler.

    Defaults:

    - [surface_attrs]: the surface and arrow use the color scheme's [Text] on [Surface1].
      Supplied attributes take precedence. The [content] view is not restyled.
    - [direction]: [Direction.Auto]. Use [Direction.Prefer side] to fall back to another
      side, or [Direction.Fixed side] to require that side.
    - [alignment]: [Alignment.Center]
    - [arrow]: [`Default]
    - [close_on_click_outside]: [false]
    - [wrap_surface]: [Fn.id] *)
val component
  :  ?surface_attrs:Attr.t list Bonsai.t
  -> ?direction:Direction.t
  -> ?alignment:Alignment.t
  -> ?arrow:[ `Default | `None ]
  -> ?close_on_click_outside:bool Bonsai.t
  -> ?wrap_surface:(View.t -> View.t) Bonsai.t
  -> controls:Controls.t
  -> anchor:View.t Bonsai.t
  -> content:(close:unit Effect.t Bonsai.t -> Bonsai.graph @ local -> View.t Bonsai.t)
  -> Bonsai.graph @ local
  -> View.t Bonsai.t

(** Like [component], but always open when active. Use by computing / storing your own
    open state, and [match%sub]ing on it. For example:

    {[
      let view =
        match%sub is_open with
        | false -> anchor
        | true ->
          always_open
            ~on_dismiss
            ~anchor
            ~content:(fun graph -> ...)
            graph
      in
      ...
    ]}

    Typically, you'll calculate [is_open] as a function of some other state you own.

    When [close_on_click_outside] is enabled, clicking outside schedules [on_dismiss].
    [always_open] remains active until the caller changes its state; [content] can capture
    [on_dismiss] for a close button. *)
val always_open
  :  ?surface_attrs:Attr.t list Bonsai.t
  -> ?direction:Direction.t
  -> ?alignment:Alignment.t
  -> ?arrow:[ `Default | `None ]
  -> ?close_on_click_outside:bool Bonsai.t
  -> ?wrap_surface:(View.t -> View.t) Bonsai.t
  -> on_dismiss:unit Effect.t Bonsai.t
  -> anchor:View.t Bonsai.t
  -> content:(Bonsai.graph @ local -> View.t Bonsai.t)
  -> Bonsai.graph @ local
  -> View.t Bonsai.t
