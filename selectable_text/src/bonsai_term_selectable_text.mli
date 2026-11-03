open! Core
open Bonsai_term

(** Mouse-driven, "virtualized" text selection for [bonsai_term] apps.

    Only text that you explicitly mark with [selectable_text] participates in selection;
    everything else is inert. The user selects by pressing and dragging the mouse, and
    copies the current selection with a configurable set of copy events (right click or
    Ctrl-C by default). The selected text is highlighted in place.

    Selection is forgiving, like in a browser: the press and the drag don't have to land
    exactly on selectable text. A position on empty space is snapped to the nearest caret
    (a boundary between characters) in reading order, and the selection covers exactly the
    characters between its two endpoints. So a drag from the blank space above a paragraph
    to the blank space below it selects that whole paragraph (and nothing of its
    neighbors), and a drag entirely within blank space selects nothing.

    Multi-clicks widen the selection granularity, like in a text editor:

    - single click + drag selects by character;
    - double click selects the word under the cursor (a run of alphanumeric/underscore
      characters, or a run of punctuation / whitespace), and a subsequent drag extends the
      selection word-by-word;
    - triple click selects the whole "block" under the cursor (see [same_block] on
      [create]), and a subsequent drag extends the selection block-by-block.

    Terminals do not report double/triple clicks, so consecutive presses on the same cell
    within a short timeout are counted as a multi-click.

    This is built on the same [View.Tag] machinery as [Bonsai_term_click_handler]: each
    selectable line tags its rendered view with its text + region, and a top-level
    [handler] hit-tests pointer events against those regions.

    {b Usage:}

    {[
      let t = Bonsai_term_selectable_text.create (module Line_id) graph in
      let selectable_text = Bonsai_term_selectable_text.selectable_text t in
      let view =
        let%arr selectable_text in
        View.vcat
          [ selectable_text ~id:0 "this line is copyable"
          ; View.text "this line is not"
          ; selectable_text ~id:1 "and so is this one"
          ]
      in
      let handler =
        Bonsai_term_selectable_text.handler
          t
          ~view
          ~handler:(Bonsai.return (fun _ -> Effect.Ignore))
          graph
      in
      ~view, ~handler
    ]}

    {b Notes / limitations:}

    - Each [selectable_text] is expected to render a single visual line (no embedded
      newlines). Build multi-line / paragraph content by [View.vcat]-ing several
      selectable lines; selection then spans them naturally.
    - [id]s must be stable across re-renders and unique among all simultaneously-visible
      selectable lines. Reusing an [id] for content that moves is what keeps a selection
      attached to the right text (cf. [Bonsai_term_click_handler.With_id]).
    - Selection can survive its anchor, focus, and interior lines scrolling off-screen. *)

(** Configuration for scrolling the app while a drag-selection hovers near the edge of a
    scrollable viewport, so a selection can extend past what is currently on screen. What
    counts as a scroll region and how to scroll are app-specific; the selection component
    only drives the loop: while a drag's pointer sits in a region, it fires [scroll] once
    per period and re-resolves the selection focus at the (stationary) pointer position
    afterwards. *)
module Auto_scroll : sig
  type 'scroll_direction t =
    { region_at : Position.t -> 'scroll_direction option
    (** Which app-specific scroll region (if any) a pointer position is in. The direction
        can encode more than an axis and orientation; for example, an app with multiple
        columns can identify both the column and whether to scroll it up or down. *)
    ; scroll : 'scroll_direction -> unit Effect.t
    (** The app-specific scroll effect. It should scroll by about one line or column per
        call: selection continuity across scrolls relies on consecutive frames sharing
        some visible selectable text. It must be a no-op once the content can't scroll any
        further. *)
    }

  (** The scroll speed, which accelerates the longer the pointer stays parked in a scroll
      region: one [scroll] per [initial_period] to begin with (slow enough to extend a
      selection line-by-line), then one per [Acceleration.period] once the pointer has
      been parked for each [Acceleration.after] (in increasing order of [after]). Leaving
      the region resets the ramp. *)
  module Ramp : sig
    module Acceleration : sig
      type t =
        { after : Time_ns.Span.t
        ; period : Time_ns.Span.t
        }
    end

    type t =
      { initial_period : Time_ns.Span.t
      ; accelerations : Acceleration.t list
      }

    (** 100ms per line, accelerating to 30ms per line after 500ms and to 10ms per line
        after 2s. *)
    val default : t
  end
end

type 'id t

(** The default for [classify_copy_event] on [create]: Ctrl-C and a plain (unmodified)
    right click are copy events. *)
val default_classify_copy_event : Event.t -> [ `Copy | `Not_copy ]

(** [create id_module graph] builds a selection context.

    [highlight_attrs] are the attributes layered on top of selected text (default: reverse
    video).

    [copy_to_clipboard] is how a copy is performed; it defaults to
    [Bonsai_term_clipboard]. Override it (e.g. in tests) to observe what would be copied.

    [classify_copy_event] returns [`Copy] for events that should copy the current
    selection and [`Not_copy] otherwise (default: {!default_classify_copy_event}, i.e.
    Ctrl-C or a right click). Copy events are only captured while there is a selection;
    without one they fall through to the app's handler. Left press / drag / release are
    the selection gestures and are handled before this classification, so they cannot be
    used as copy events.

    [after_copy] is what happens to the selection after a copy (default:
    [`Keep_selection]). Note that keeping the selection means copy events keep being
    captured for as long as the selection is visible, so e.g. an app's own Ctrl-C binding
    stays shadowed until the user clears the selection with a click. [`Clear_selection]
    instead makes a copy event a one-shot "borrow": the selection is cleared by the copy,
    and the next copy event goes to the app again.

    [same_block] defines the "block" (logical paragraph) that a triple click selects: the
    visually-consecutive run of lines around the clicked line whose ids all satisfy
    [same_block] with each other. It defaults to [Id.equal], which (since ids are unique
    per line) makes a triple click select just the clicked line.

    [multi_click_timeout] is the maximum gap between two presses on the same cell for them
    to count as a multi-click (default: 500ms). *)
val create
  :  ?highlight_attrs:Attr.t list
  -> ?copy_to_clipboard:(string -> unit Or_error.t Effect.t) Bonsai.t
  -> ?classify_copy_event:(Event.t -> [ `Copy | `Not_copy ])
  -> ?after_copy:[ `Clear_selection | `Keep_selection ]
  -> ?same_block:('id -> 'id -> bool)
  -> ?multi_click_timeout:Time_ns.Span.t
  -> (module Comparable.S_plain with type t = 'id)
  -> local_ Bonsai.graph
  -> 'id t

(** Renders [text] as a single selectable line, highlighting whatever portion of it is
    currently selected. [attrs] are applied to the whole line (selected and unselected
    parts alike).

    [copy_as], when given, is what a selection of this line puts on the clipboard instead
    of the displayed text (e.g. copy a rendered markdown bullet [• ] as its source [- ]).
    The substitution is per Unicode grapheme cluster so partial selections still copy
    sensibly: the displayed text's [i]th grapheme is copied as [copy_as]'s [i]th grapheme
    (falling back to the displayed grapheme when [copy_as] is shorter).

    Set [continuation] when this visual line is a soft-wrapped continuation of the
    preceding visual line. Its value is copied at that boundary instead of a newline;
    typically it is empty because the wrapper retained the source whitespace on the
    preceding line, or it is the whitespace the renderer omitted at the wrap. *)
val selectable_text
  :  'id t
  -> (id:'id
      -> ?attrs:Attr.t list
      -> ?copy_as:string
      -> ?continuation:string
      -> string
      -> View.t)
       Bonsai.t

(** Like [selectable_text], but for a single line made of several styled segments (e.g. a
    markdown line with bold/colored spans). Selection and copy operate over the
    concatenated text of all segments; the highlight is layered on top of each segment's
    own attributes. [continuation] has the same meaning as for [selectable_text]. *)
val selectable_segments
  :  'id t
  -> (id:'id
      -> ?copy_as:string
      -> ?continuation:string
      -> (string * Attr.t list) list
      -> View.t)
       Bonsai.t

(** Wrap your top-level event handler so selection (and copy) works. You must call this
    with the fully-composed [view], exactly like [Bonsai_term_click_handler.handler].
    Pointer/copy events that interact with the selection are captured; everything else is
    forwarded to [handler].

    Selection state is preserved as lines scroll off-screen, so a selection (and the
    copied text) can span more than one screenful.

    When [auto_scroll] is provided, parking the pointer in one of its scroll regions
    during a drag-selection repeatedly scrolls the app (accelerating per
    [auto_scroll_ramp], default {!Auto_scroll.Ramp.default}) and extends the selection to
    the newly revealed content. *)
val handler
  :  ?auto_scroll:'scroll_direction Auto_scroll.t Bonsai.t
  -> ?auto_scroll_ramp:Auto_scroll.Ramp.t
  -> 'id t
  -> view:View.t Bonsai.t
  -> handler:(Event.t -> unit Effect.t) Bonsai.t
  -> local_ Bonsai.graph
  -> (Event.t -> unit Effect.t) Bonsai.t

(** The currently-selected text (with lines joined by newlines), or [None] when nothing is
    selected. *)
val selected_text : 'id t -> string option Bonsai.t

(** Copies the current selection to the clipboard. This is the same effect triggered by a
    copy event (including [after_copy]'s treatment of the selection), exposed so you can
    bind it elsewhere (e.g. a menu item). It is a no-op when there is no selection. *)
val copy_selection : 'id t -> unit Effect.t Bonsai.t
