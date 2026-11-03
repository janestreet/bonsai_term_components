open! Core
open Bonsai_term

(** Attach hover behavior to [bonsai_term] views.

    A view is "hovered" when the terminal reports the mouse cursor inside that view's
    rendered region. There is no event bubbling; when regions overlap, the topmost view
    (in paint order) wins, just like {!Bonsai_term_click_handler}.

    {b Important:} You must thread {!handler} at the top level of your app for hover
    tracking to work:

    {[
      let ~view, ~handler = ... in
      let handler = Bonsai_term_hover.handler ~view ~handler graph in
      ~view, ~handler
    ]}

    {b Hover reporting} (xterm mode 1003) must be enabled by the application itself; it is
    {e not} on by default. The default for [~mouse] in [Bonsai_term.start] is
    [Mouse_reporting.All_mouse_events_except_hover], which suppresses hover events. Either
    pass [~mouse:Mouse_reporting.All_mouse_events] to opt in at startup, or toggle it
    dynamically via [Mouse_reporting.set_mouse_reporting]. {!handler} does not enable
    hover reporting on your behalf.

    Only [Event.Mouse { kind = Hover; _ }] events drive hover state. Clicks, drags, and
    scrolls do not update the hovered region. *)

(** Re-export of {!Bonsai_term_click_handler.Context}; the two libraries share the same
    [Context.t] so callers don't have to convert between them. *)
module Context = Bonsai_term_click_handler.Context

(** Primitive: edge-triggered [on_enter] / [on_leave] effects for a single view. *)
val add_hover_handler
  :  Bonsai.graph @ local
  -> (View.t -> on_enter:unit Effect.t -> on_leave:unit Effect.t -> View.t) Bonsai.t

(** Like {!add_hover_handler}, but [on_enter] also receives a {!Context.t} describing
    where inside the view the pointer entered. *)
val add_hover_handler_with_context
  :  Bonsai.graph @ local
  -> (View.t -> on_enter:(Context.t -> unit Effect.t) -> on_leave:unit Effect.t -> View.t)
       Bonsai.t

(** [on_hover graph] is the main "styling on hover" API. It returns a reactive
    [is_hovered] bool and a [wrap] function that tags a view as hover-trackable:

    {[
      let ~is_hovered, ~wrap = Bonsai_term_hover.on_hover graph in
      let view =
        let%arr base_view and is_hovered and wrap in
        let base_view =
          if is_hovered then View.with_colors' ~bg:highlight base_view else base_view
        in
        wrap base_view
      in
    ]}

    Each call owns its own state; reuse the result for a single view. For many elements
    (list rows, grid cells, etc) that should share a single hover selection, see
    {!With_id.on_hover}. *)
val on_hover
  :  Bonsai.graph @ local
  -> is_hovered:bool Bonsai.t * wrap:(View.t -> View.t) Bonsai.t

(** Identity-based hover tracking for collections of similar elements (table rows, grid
    cells, etc). Each element is identified by a stable, user-provided ['id], so hover
    state is preserved as elements move in the layout. *)
module With_id : sig
  module type S = sig
    type t [@@deriving equal]
  end

  val add_hover_handler
    :  (module S with type t = 'id)
    -> Bonsai.graph @ local
    -> ('id -> View.t -> on_enter:unit Effect.t -> on_leave:unit Effect.t -> View.t)
         Bonsai.t

  val add_hover_handler_with_context
    :  (module S with type t = 'id)
    -> Bonsai.graph @ local
    -> ('id
        -> View.t
        -> on_enter:(Context.t -> unit Effect.t)
        -> on_leave:unit Effect.t
        -> View.t)
         Bonsai.t

  (** Like {!on_hover}, but one call site can track many elements distinguished by ['id].
      At most one id can be hovered at a time.

      {[
        let ~is_hovered, ~wrap = Bonsai_term_hover.With_id.on_hover (module Int) graph in
        let rows =
          let%arr row_ids and is_hovered and wrap in
          List.map row_ids ~f:(fun id ->
            let row_view = row_view id in
            let row_view =
              if is_hovered id then View.with_colors' ~bg:highlight row_view else row_view
            in
            wrap id row_view)
        in
      ]} *)
  val on_hover
    :  (module S with type t = 'id)
    -> Bonsai.graph @ local
    -> is_hovered:('id -> bool) Bonsai.t * wrap:('id -> View.t -> View.t) Bonsai.t
end

(** In order for hover tracking to work, you must thread this through your app's event
    handler:

    {[
      let ~view, ~handler = ... in
      let handler = Bonsai_term_hover.handler ~view ~handler graph in
      ~view, ~handler
    ]}

    [handler] consumes [Event.Mouse { kind = Hover; _ }] events (they do not reach the
    input [handler]). All other events are forwarded. *)
val handler
  :  view:View.t Bonsai.t
  -> handler:(Event.t -> unit Effect.t) Bonsai.t
  -> Bonsai.graph @ local
  -> (Event.t -> unit Effect.t) Bonsai.t
