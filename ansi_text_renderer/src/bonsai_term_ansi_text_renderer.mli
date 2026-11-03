open! Core
open Bonsai_term

module Fill_width : sig
  (** [Fill_width.t] determines if [render] should add extra right-padding if a line is
      less wide than [fill_width]. This makes it possible for background color to fill a
      whole line even when content does not. *)
  type t =
    | No
    | Yes of { fill_width : int }
end

val render
  :  ?bg:Bonsai_term_color_scheme.t
  -> ?flavor:Bonsai_term_color_scheme.Flavor.t
  -> ?fill_width:Fill_width.t
  -> Ansi_text.t
  -> View.t

(** Like [render], but returns each line as a list of [(text, attrs)] runs instead of a
    composed view. Useful when the caller wants to re-render the styled text itself, e.g.
    to make it selectable. The rendered runs match what [render] would draw. *)
val to_lines_of_segments
  :  ?bg:Bonsai_term_color_scheme.t
  -> ?flavor:Bonsai_term_color_scheme.Flavor.t
  -> ?fill_width:Fill_width.t
  -> Ansi_text.t
  -> (string * Attr.t list) list list
