open! Core
open Bonsai_term

(** A shortcut for Bonsai_term TUIs (currently a key plus modifiers), normalized at
    creation (canonical modifier order, lowercased Ctrl-modified ASCII), with shared event
    matching and keyboard-hint rendering. *)
type t : immutable_data [@@deriving equal, sexp_of]

val create : ?mods:Event.Modifier.t list -> Event.Key.t -> t

(** Captures a key press as a shortcut, normalized like [create]. Returns [None] for mouse
    and paste events. Useful for "press a key combo to (re)bind it" UIs. *)
val of_event : Event.t -> t option

(** Incoming key presses are normalized like [create]; mouse and paste events never match. *)
val matches : t -> Event.t -> bool

module Style : sig
  type t =
    | Verbose (** "Ctrl+Shift+PageUp" *)
    | Emacs (** "C-S-PgUp" *)
  [@@deriving enumerate, sexp_of]
end

val to_string_hum : style:Style.t -> t -> string
