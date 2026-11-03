open! Core
open Bonsai_term

(** Caller-supplied name for a tile or container. Must be unique within a given layout. *)
module Key : sig
  type t = string [@@deriving compare, equal, sexp_of]
end

(** A component for managing tile layout, where tiles are children of recursively nestable
    containers.

    Each tile occupies a non-overlapping rectangle. Container dividers can be dragged to
    resize. *)

module Orientation : sig
  type t =
    | Horizontal
    | Vertical
  [@@deriving sexp, equal]
end

module Size : sig
  (** A child's initial allocation along its parent container's axis.

      [Cells n] reserves up to [n] terminal cells. [Weight n] shares the space left after
      cell-sized children and dividers, relative to sibling weights. *)
  type t =
    | Cells of int
    | Weight of int
  [@@deriving sexp, equal]
end

module Content : sig
  type t =
    dimensions:Dimensions.t Bonsai.t
    -> is_focused:bool Bonsai.t
    -> Bonsai.graph @ local
    -> (view:View.t * handler:(Event.t -> Captured_or_ignored.t Effect.t)) Bonsai.t
end

(** A tile or container in the layout tree. *)
module Layout : sig
  type t
end

module Context : sig
  (** Information about the surrounding layout, provided to [tile_with_context] contents. *)
  type t =
    { dimensions_of : Key.t -> Dimensions.t option
    (** [dimensions_of key] returns the space currently allocated to the named node. Nodes
        that aren't contained within the subtree at the given root have zero dimensions. *)
    }
end

val tile
  :  ?initial_size:Size.t
  -> ?focusable:bool
  -> ?resizable:bool
  -> key:Key.t
  -> Content.t
  -> Layout.t

(** Like [tile], but the content additionally receives a [Context.t], e.g. for panels that
    render information about the space allocated to a sibling tile. *)
val tile_with_context
  :  ?initial_size:Size.t
  -> ?focusable:bool
  -> ?resizable:bool
  -> key:Key.t
  -> (Context.t Bonsai.t -> Content.t)
  -> Layout.t

val container
  :  ?initial_size:Size.t
  -> ?resizable:bool
  -> key:Key.t
  -> orientation:Orientation.t
  -> Layout.t Nonempty_list.t
  -> Layout.t

(** Focus state for a tile layout. Use with [component ?focus] when code outside the
    component needs to know which tile is focused. *)
module Focus : sig
  type t

  (** Constructs focus state for a tile layout, to be passed to [component].

      - [?initial]: the key of the tile that starts out focused. If omitted, no tile is
        focused until one is clicked or focused via [Actions]. *)
  val create : ?initial:Key.t -> Bonsai.graph @ local -> t
end

(** [focused t] returns the key of the currently focused tile, or [None] if no tile is
    focused. *)
val focused : Focus.t -> Key.t option Bonsai.t

module Focus_direction : sig
  type t =
    | Forward
    | Backward
end

module Actions : sig
  (** [focus] accepts the key of a focusable tile in this layout. [move_focus ~within]
      accepts the key of either a tile or a container in this layout and restricts
      traversal to its subtree. Keys that don't apply to any node in this layout are
      ignored. *)
  type t =
    { focus : Key.t option -> unit Effect.t
    ; move_focus : within:Key.t option -> Focus_direction.t -> unit Effect.t
    }
end

type t =
  { view : View.t
  ; handler : ?keyboard_fallback:Key.t -> Event.t -> Captured_or_ignored.t Effect.t
  ; actions : Actions.t
  }

(** [component] constructs all contents in [layout] and renders [root], which defaults to
    [layout]. The root must be [layout] or one of its descendants. Contents outside the
    selected root remain active with zero dimensions, so changing roots preserves state.

    Mouse events are translated into tile-local coordinates, and clicking a tile focuses
    it. Key and paste events go to the focused tile. If its handler ignores the event,
    [handler ~keyboard_fallback] sends it to the given fallback tile.

    Focus state lives in the [`Handle] handle when one is supplied; otherwise the
    component creates its own, starting at the tile named by [`Initial] when given.

    Raises if two nodes in [layout] share a key, or if [root] does not name a node in the
    layout. Unknown focus and keyboard-fallback keys are ignored.

    [component] deliberately does not install focus keybindings. Applications can use
    [actions] to implement conventions such as Tab traversal or Escape-to-content. *)
val component
  :  ?focus:[ `Initial of Key.t | `Handle of Focus.t ]
  -> ?root:Key.t Bonsai.t
  -> ?divider_attrs:Attr.t list Bonsai.t
  -> ?line_type:Bonsai_term_border_box.Line_type.t
  -> dimensions:Dimensions.t Bonsai.t
  -> layout:Layout.t
  -> Bonsai.graph @ local
  -> t Bonsai.t
