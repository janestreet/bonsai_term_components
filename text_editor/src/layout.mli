open! Core

(** A greedily word-wrapped text layout. The API offers conversions between two coordinate
    systems:

    - Source positions are 1-dimensional Unicode-code-point offsets into the source text,
      used by the underlying [Zed_edit] model.
    - Visual positions are 2-dimensional coordinates (line and terminal column) that users
      experience and that govern cursor movement. Visual lines include soft-wrapped
      continuations. Wide code points can advance the column by more than one.

    Logical lines are separated by hard newlines. Within them, runs of ASCII spaces and
    tabs separate words. Separator characters that do not fit remain in the preceding
    line's source span but are not rendered; these characters are hanging whitespace. A
    word that does not fit starts on a fresh visual line. If it exceeds a full line's
    width, it is split by character from there.

    A source position at a soft-wrap boundary has visual representations at both the
    preceding EOL and the continuation BOL. Cursor affinity selects between them. Hard
    newlines remain unambiguous: the position before the newline stays on the preceding
    line and the position after it starts the following line.

    When hanging whitespace separates a preceding EOL from a continuation BOL, the two
    visual positions have different source positions. Positions inside the hidden run
    share the preceding line's right gutter; the position after the run starts the
    continuation. *)

module Visual_position : sig
  type t =
    { line : int
    ; column : int
    }
  [@@deriving sexp_of, compare]
end

module Cursor_affinity : sig
  type t =
    | Before
    | After
  [@@deriving sexp_of, equal, compare]
end

type t

(** Returns the width used by layouts created with the requested width. Layouts use a
    minimum width of five terminal cells. *)
val effective_width : int -> int

(** [create ~text ~width] constructs the wrapped layout for [text]. *)
val create : text:string -> width:int -> t

(** [visual_of_source_position t source_position ~affinity] returns the visual position
    selected by [affinity]. At a soft-wrap boundary, [Before] selects the preceding EOL
    and [After] selects the continuation BOL. Elsewhere both affinities return the same
    visual position. Invalid source positions return [None].

    The EOL before hanging whitespace and positions inside the hidden run have separate
    source positions. Affinity does not distinguish them: positions before and inside the
    hidden run share the right gutter. After the run, the cursor is at continuation BOL,
    or stays in the gutter at EOF or before a hard newline. *)
val visual_of_source_position
  :  t
  -> int
  -> affinity:Cursor_affinity.t
  -> Visual_position.t option

(** [source_of_visual_position t visual_position] returns the source position and affinity
    for [visual_position].

    A visual position with a negative coordinate or a line index outside the content lines
    returns [None]. A column beyond the end of a content line clamps to its source end.

    The preceding EOL of a soft-wrap boundary returns [Before], and the continuation BOL
    returns [After], with the same source position. Other positions return [After]. At a
    hard newline, the preceding EOL maps before the newline and the following BOL maps
    after it.

    With hanging whitespace, the preceding EOL returns the source position before the
    hidden run with [Before], while the continuation BOL returns the source position after
    the run with [After]. *)
val source_of_visual_position : t -> Visual_position.t -> (int * Cursor_affinity.t) option

(** Returns the source position on the adjacent visual line at [ideal_visual_column].
    Returns [None] when there is no adjacent visual line. *)
val vertical_target
  :  t
  -> source_position:int
  -> affinity:Cursor_affinity.t
  -> ideal_visual_column:int
  -> direction:[ `Up | `Down ]
  -> (int * Cursor_affinity.t) option

(** Returns the next source cursor stop, independently of line wrapping. Zero-width code
    points are grouped with the preceding character. A source position within such a group
    is first advanced past its zero-width suffix before stepping; Right at a trailing
    zero-width suffix reaches EOF. Invalid source positions return [None]. *)
val horizontal_target
  :  text:string
  -> source_position:int
  -> direction:[ `Left | `Right ]
  -> int option

(** Returns the number of content lines. *)
val visual_line_count : t -> int

type line_suffix =
  | Plain
  | Hanging_whitespace of int (** Positive count of hidden source characters. *)
  | Word_split (** The soft successor continues the same word. *)
[@@deriving sexp_of]

(** Folds over content lines in display order.

    [preceding_break] is [`Hard] for the first visual line of each hard-newline-delimited
    logical line and [`Soft] for a wrapped continuation.

    [source_position] is the absolute source position at the beginning of the line's
    complete source span. [line] contains only rendered text and omits hanging whitespace
    owned by that span. [suffix] describes the line's hidden whitespace or outgoing
    within-word wrap, derived from the layout. *)
val fold_visual_lines
  :  t
  -> init:'a
  -> f:
       ('a
        -> preceding_break:[ `Hard | `Soft ]
        -> source_position:int
        -> line:string
        -> suffix:line_suffix
        -> 'a)
  -> 'a

module For_testing : sig
  val lines : t -> ([ `Hard | `Soft ] * string * string) list
end
