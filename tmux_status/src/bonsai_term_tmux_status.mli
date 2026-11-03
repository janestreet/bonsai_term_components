open! Core
open Bonsai_term

(** Whether status reporting is available and enabled for the current tmux pane. *)
val enabled : Bonsai.graph @ local -> bool Bonsai.t

(** This is a tiny library that lets [bonsai_term] apps report a custom status in the tmux
    "choose tree" viewers, normally opened with [<prefix> s] and [<prefix> w]. The default
    tmux prefix is [ctrl-b], but it may be rebound.

    Pass the result of [enabled] when the caller also uses it to gate expensive status
    inputs. When omitted, the component checks [enabled] itself. *)
val component
  :  ?title:string option Bonsai.t
  -> ?enabled:bool Bonsai.t
  -> status:View.t option Bonsai.t
  -> Bonsai.graph @ local
  -> unit

module For_testing : sig
  val component
    :  ?title:string option Bonsai.t
    -> status:View.t option Bonsai.t
    -> enabled:bool
    -> on_publish:(status:string option -> title:string option -> unit Effect.t)
    -> on_clear:unit Effect.t
    -> Bonsai.graph @ local
    -> unit

  module Tmux_format : sig
    val of_view : View.t -> string Or_error.t
  end

  val commands_for_values
    :  pane:string
    -> status:string option
    -> title:string option
    -> string list list

  val clear_commands : pane:string -> string list list
  val serialize_title : string option -> string option Or_error.t
end
