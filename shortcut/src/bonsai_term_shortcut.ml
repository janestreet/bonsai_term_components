open! Core
open Bonsai_term

type t =
  { key : Event.Key.t
  ; mods : Event.Modifier.t list
  }
[@@deriving equal, sexp_of]

let normalize_mods mods =
  (* NOTE: We want the rendered modifier key order to show up in the order "Ctrl-Alt-Shift-<key>" *)
  let rank_modifier : Event.Modifier.t -> int = function
    | Ctrl -> 0
    | Meta -> 1
    | Shift -> 2
  in
  List.dedup_and_sort ~compare:(Comparable.lift Int.compare ~f:rank_modifier) mods
;;

let normalize_key ~mods = function
  | Event.Key.ASCII char
    when List.mem mods Event.Modifier.Ctrl ~equal:Event.Modifier.equal ->
    Event.Key.ASCII (Char.lowercase char)
  | key -> key
;;

let create ?(mods = []) key =
  let mods = normalize_mods mods in
  let key = normalize_key ~mods key in
  { key; mods }
;;

let of_event : Event.t -> t option = function
  | Key_press { key; mods } -> Some (create ~mods key)
  | Mouse _ | Paste _ -> None
;;

let matches t event =
  match of_event event with
  | Some other -> equal t other
  | None -> false
;;

module Style = struct
  type t =
    | Verbose
    | Emacs
  [@@deriving enumerate, sexp_of]
end

let modifier_to_string ~(style : Style.t) : Event.Modifier.t -> string = function
  | Ctrl ->
    (match style with
     | Verbose -> "Ctrl"
     | Emacs -> "C")
  | Meta ->
    (match style with
     | Verbose -> "Alt"
     | Emacs -> "M")
  | Shift ->
    (match style with
     | Verbose -> "Shift"
     | Emacs -> "S")
;;

let key_to_string ~(style : Style.t) ~has_modifiers : Event.Key.t -> string = function
  | Escape ->
    (match style with
     | Verbose -> "Escape"
     | Emacs -> "Esc")
  | Enter -> "Enter"
  | Tab -> "Tab"
  | Backspace -> "Backspace"
  | Insert -> "Insert"
  | Delete -> "Delete"
  | Home -> "Home"
  | End -> "End"
  | Arrow `Up -> "Up"
  | Arrow `Down -> "Down"
  | Arrow `Left -> "Left"
  | Arrow `Right -> "Right"
  | Page `Up ->
    (match style with
     | Verbose -> "PageUp"
     | Emacs -> "PgUp")
  | Page `Down ->
    (match style with
     | Verbose -> "PageDown"
     | Emacs -> "PgDn")
  | Function number -> [%string "F%{number#Int}"]
  | Uchar uchar -> Uchar.Utf8.to_string uchar
  | ASCII ' ' ->
    (match style with
     | Verbose -> "Space"
     | Emacs -> "SPC")
  | ASCII char ->
    (match style with
     | Verbose -> String.of_char (if has_modifiers then Char.uppercase char else char)
     | Emacs -> String.of_char char)
;;

let to_string_hum ~(style : Style.t) { key; mods } =
  let sep =
    match style with
    | Verbose -> "+"
    | Emacs -> "-"
  in
  String.concat
    ~sep
    (List.map mods ~f:(modifier_to_string ~style)
     @ [ key_to_string ~style ~has_modifiers:(not (List.is_empty mods)) key ])
;;
