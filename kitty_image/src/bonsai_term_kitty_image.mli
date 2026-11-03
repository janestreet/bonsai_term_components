open! Core
open Bonsai_term

(** [Bonsai_term_kitty_image] renders a raster image (PNG bytes) inside a kitty-capable
    terminal using the
    {{:https://sw.kovidgoyal.net/kitty/graphics-protocol/} kitty graphics protocol}'s
    {e Unicode-placeholder / virtual-placement} method.

    The image is transmitted to the terminal once (in quiet mode) as a
    {e virtual placement}. The component then produces an ordinary [View.t] made of a
    [rows x cols] grid of the Unicode placeholder character [U+10EEEE]. Each placeholder
    cell encodes its row/column via combining diacritics, and the image id via the cell's
    24-bit foreground color. Because these are ordinary text cells, Notty lays them out,
    diffs them, and scrolls them like any other text; a kitty-capable terminal paints the
    bitmap over the placeholder cells.

    The image is transmitted once per active lifetime and whenever the image bytes (or the
    [dimensions] box) change while active. Transmissions are keyed on a content hash, so
    we don't re-send the bitmap every frame.

    {2 Terminal support}

    This only does something useful in terminals that implement the kitty graphics
    protocol with Unicode-placeholder support (e.g. kitty, ghostty, WezTerm). Use
    {!is_kitty_capable} / {!supported} to decide whether to call this primitive or fall
    back to some other rendering. When the terminal is not detected as kitty-capable, the
    component renders [fallback] instead and does not transmit anything. *)

module Image : sig
  (** A raster image to display, carrying the raw PNG-encoded bytes plus a content
      identity used for Bonsai cutoff and for keying (re)transmission.

      Two images are [equal] iff their PNG bytes hash to the same digest, which makes
      [Image.t Bonsai.t] cut off cleanly: the bitmap is only re-transmitted when the bytes
      actually change. *)
  type t [@@deriving equal, sexp_of]

  (** [of_png_bytes bytes] wraps raw PNG-encoded [bytes]. The identity used for cutoff is
      a digest of [bytes], computed once here. *)
  val of_png_bytes : string -> t

  (** The raw PNG bytes that were passed to [of_png_bytes]. *)
  val to_png_bytes : t -> string
end

module Capability : sig
  type t =
    | Supported
    | Unsupported
  [@@deriving equal, sexp_of]
end

(** [is_kitty_capable ()] is a best-effort, environment-based guess at whether the current
    terminal supports the kitty graphics protocol with Unicode placeholders. It is [true]
    when any of the following hold:

    - [$KITTY_WINDOW_ID] is set;
    - [$TERM] contains ["kitty"] or ["ghostty"];
    - [$TERM_PROGRAM] is ["ghostty"] or ["WezTerm"].

    It is forced to [false] when running inside Emacs (which cannot pass the escapes
    through). [?getenv] defaults to [Core.Sys.getenv] and exists so that the heuristic can
    be unit-tested.

    {b This is only a heuristic and can produce both false positives and false negatives.}
    Reading [$TERM]/[$TERM_PROGRAM] is unreliable: those variables are routinely rewritten
    by multiplexers, SSH, and shells, and many capable terminals are not on the list
    above. Per the
    {{:https://sw.kovidgoyal.net/kitty/graphics-protocol/#querying-support-and-available-transmission-mediums}
      kitty protocol docs},
    the only robust detection is a runtime round-trip: send a graphics {e query action}
    ([a=q]) followed by a primary device-attributes query ([ESC \[ c]); a graphics
    response means the protocol is supported, whereas getting only the device-attributes
    response means it is not. That requires reading the terminal's reply, which
    [bonsai_term] does not currently surface to components, so we fall back to this
    heuristic. Callers who know better (or who want to let the user opt in) can override
    the detected capability via [component]'s [?capability] argument. *)
val is_kitty_capable : ?getenv:(string -> string option) -> unit -> bool

(** [capability ()] is [Supported]/[Unsupported] version of {!is_kitty_capable}. *)
val capability : ?getenv:(string -> string option) -> unit -> Capability.t

(** [supported graph] reads {!capability} once (at activation) and exposes it as a
    [Bonsai.t], so callers can branch on it to render a fallback.

    Unlike the pure {!capability}, when the environment heuristic comes back [Unsupported]
    {e and} we are inside tmux (via [$TMUX]), this additionally asks tmux which terminal
    the client is attached through (the [#{client_termname}] format) and upgrades to
    [Supported] if that is a kitty-capable terminal. This catches the common "kitty ->
    tmux" case, where [$TERM] is rewritten to [tmux-256color] and the env heuristic cannot
    see the outer terminal. The result is still a name-based guess, not a true capability
    probe. *)
val supported
  :  ?getenv:(string -> string option)
  -> Bonsai.graph @ local
  -> Capability.t Bonsai.t

(** [component ~image ~dimensions graph] transmits [image] to the terminal once per
    activation, and again whenever [image] or [dimensions] changes while active. It
    returns a [View.t] of placeholder cells occupying a [dimensions.width] wide by
    [dimensions.height] tall box.

    The kitty terminal will scale [image] to fit the [dimensions] cell box, preserving
    aspect ratio.

    When the terminal is not detected as kitty-capable, nothing is transmitted and
    [fallback] is rendered instead. [fallback] defaults to a blank
    [dimensions.width x dimensions.height] rectangle so layout is preserved; callers are
    encouraged to pass something more meaningful.

    [?bg] sets the background color of the placeholder cells. Because the placeholder
    cells are ordinary text cells that the terminal paints the image over, this color
    shows through wherever [image] is transparent. Pass it (e.g. wired to your color
    scheme's background) to give transparent PNGs a backdrop; if omitted, transparent
    regions use the terminal's default cell background.

    Capability is determined by [?capability] if given, otherwise by {!supported} (which
    uses the {!is_kitty_capable} heuristic, optionally parameterized by [?getenv]).
    Because that heuristic is unreliable (see {!is_kitty_capable}), [?capability] lets
    callers override the decision: pass [Bonsai.return Supported] to "try anyways" and
    transmit even when detection says otherwise (the escapes are harmless no-ops in a
    terminal that ignores them), or wire it to a user-facing toggle. Passing [?capability]
    makes [?getenv] irrelevant.

    Each call to [component] allocates its own kitty image id, so multiple concurrent
    images rendered by different components do not collide. When the component is
    unmounted, it deletes its image from the terminal so transmitted bitmaps don't
    accumulate in the terminal emulator's memory across a dynamic UI's mounts/unmounts.

    When running inside tmux (detected via [$TMUX]), the bitmap transmission is wrapped in
    tmux's DCS passthrough sequence so it reaches the outer terminal. This requires tmux
    to be configured with [set -g allow-passthrough on].

    Note: the placeholder grid is capped at 297 cells per axis, so keep [dimensions]
    within 297 wide and 297 tall; larger boxes only paint that leading portion of the
    image. *)
val component
  :  ?fallback:View.t Bonsai.t
  -> ?bg:Attr.Color.t Bonsai.t
  -> ?getenv:(string -> string option)
  -> ?capability:Capability.t Bonsai.t
  -> image:Image.t Bonsai.t
  -> dimensions:Dimensions.t Bonsai.t
  -> Bonsai.graph @ local
  -> View.t Bonsai.t

module For_testing : sig
  (** The number of distinct row/column positions the kitty diacritic table can encode. *)
  val max_grid_dimension : int

  (** The list of escape sequences (one per protocol chunk) that {!component} transmits to
      create the virtual placement for [image] with the given [id] and box size. Exposed
      for tests. *)
  val transmission_escape_sequences
    :  image:Image.t
    -> id:int
    -> cols:int
    -> rows:int
    -> string list

  (** The placeholder [View.t] that {!component} renders for a given image [id] and box
      size. [?bg] sets the placeholder cells' background color (shown through transparent
      regions of the image). Exposed for tests. *)
  val placeholder_view
    :  ?bg:Attr.Color.t
    -> id:int
    -> cols:int
    -> rows:int
    -> unit
    -> View.t

  (** Wraps a single escape sequence in tmux's DCS passthrough form so tmux forwards it to
      the outer terminal. {!component} applies this to {!transmission_escape_sequences}
      when it detects it is running inside tmux (via [$TMUX]). Exposed for tests. *)
  val tmux_passthrough : string -> string
end
