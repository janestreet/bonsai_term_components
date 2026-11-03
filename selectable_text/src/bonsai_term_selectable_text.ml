open! Core
open Bonsai_term
open Bonsai.Let_syntax

(* [Char_layout] splits a single visual line into Unicode grapheme clusters (the
   user-perceived characters defined by Unicode text segmentation), recording the starting
   terminal column of each cluster. This lets us:

   - map a terminal column (relative to the start of the line) to the index of the
     character displayed there ([char_index_at_col]), and
   - reconstruct the substring covering a range of character indices ([slice]).

   We measure each cluster through [View.text] so that our column math exactly matches how
   the terminal view lays it out, including emoji presentation selected by U+FE0F. *)
module Char_layout = struct
  type t =
    { graphemes : string iarray
    ; start_cols : int iarray
        (* [start_cols.(i)] is the column at which grapheme [i] begins;
           [start_cols.(length)] is the total width *)
    ; copy_graphemes : string iarray
    (* the grapheme to put on the clipboard for each displayed grapheme; equal to
       [graphemes] unless a [copy_as] override was given (e.g. copy a markdown bullet [•]
       as its source [-]) *)
    }

  let decode_graphemes s =
    Uuseg_string.fold_utf_8
      `Grapheme_cluster
      (fun graphemes_rev grapheme -> Reversed_list.O.(grapheme :: graphemes_rev))
      Reversed_list.O.[]
      s
    |> Reversed_list.rev
  ;;

  let create ?copy_as s =
    let graphemes = decode_graphemes s in
    let _, start_cols_rev =
      List.fold graphemes ~init:(0, [ 0 ]) ~f:(fun (start_col, start_cols_rev) grapheme ->
        let start_col = start_col + View.width (View.text grapheme) in
        start_col, start_col :: start_cols_rev)
    in
    let graphemes = Iarray.of_list graphemes in
    let start_cols = Iarray.of_list (List.rev start_cols_rev) in
    let copy_graphemes =
      match copy_as with
      | None -> graphemes
      | Some copy_as ->
        (* Substitute per-grapheme, so partial selections still copy sensibly. Missing
           trailing graphemes fall back to the displayed ones; extras are dropped. *)
        let replacements = Iarray.of_list (decode_graphemes copy_as) in
        Iarray.mapi graphemes ~f:(fun i displayed ->
          if i < Iarray.length replacements then Iarray.get replacements i else displayed)
    in
    { graphemes; start_cols; copy_graphemes }
  ;;

  let length t = Iarray.length t.graphemes

  (* The index of the grapheme drawn at column [col], if any. *)
  let char_index_at_col t ~col =
    let n = length t in
    let result = ref None in
    for i = 0 to n - 1 do
      if Iarray.get t.start_cols i <= col && col < Iarray.get t.start_cols (i + 1)
      then result := Some i
    done;
    !result
  ;;

  let slice t ~lo ~hi =
    if hi <= lo
    then ""
    else String.concat (Iarray.to_list (Iarray.sub t.graphemes ~pos:lo ~len:(hi - lo)))
  ;;

  (* Like [slice], but yielding the text a selection of these graphemes should put on the
     clipboard (see [copy_as] on [create]). *)
  let slice_for_copy t ~lo ~hi =
    if hi <= lo
    then ""
    else
      String.concat (Iarray.to_list (Iarray.sub t.copy_graphemes ~pos:lo ~len:(hi - lo)))
  ;;

  (* Character classes for word-run expansion (double click). Mirrors what most editors
     do: a "word" is a maximal run of characters of the same class, so double-clicking on
     [->] selects [->], and double-clicking between words selects the whitespace gap.
     Non-ASCII characters (accented letters, CJK, emoji, ...) are treated as word
     characters. *)
  module Char_class = struct
    type t =
      | Word
      | Space
      | Punctuation
    [@@deriving equal]
  end

  let classify (char_slice : string) : Char_class.t =
    let dec = Stdlib.String.get_utf_8_uchar char_slice 0 in
    let code = Stdlib.Uchar.to_int (Stdlib.Uchar.utf_decode_uchar dec) in
    if code >= 128
    then Word
    else (
      let c = Char.of_int_exn code in
      if Char.is_alphanum c || Char.equal c '_'
      then Word
      else if Char.is_whitespace c
      then Space
      else Punctuation)
  ;;

  (* The maximal run [lo, hi) of graphemes sharing a class with the grapheme at
     [char_index]. *)
  let word_range t ~char_index =
    let n = length t in
    if n = 0
    then 0, 0
    else (
      let char_index = Int.clamp_exn char_index ~min:0 ~max:(n - 1) in
      let cls = classify (Iarray.get t.graphemes char_index) in
      let lo = ref char_index in
      while
        !lo > 0 && Char_class.equal (classify (Iarray.get t.graphemes (!lo - 1))) cls
      do
        Int.decr lo
      done;
      let hi = ref (char_index + 1) in
      while !hi < n && Char_class.equal (classify (Iarray.get t.graphemes !hi)) cls do
        Int.incr hi
      done;
      !lo, !hi)
  ;;
end

module Endpoint = struct
  type t =
    { line_index : int
    ; grapheme_index : int
    }
  [@@deriving compare]
end

module Granularity = struct
  type t =
    | Char
    | Word
    | Block
end

(* A resolved, per-grapheme-index selection range [lo, hi) within a single line. *)
module Range = struct
  type t =
    { low_inclusive : int
    ; high_exclusive : int
    }
  [@@deriving equal]
end

(* A line that has been "touched" by the current drag-selection, remembered so the
   selection survives that line scrolling out of the viewport.

   [content_row] is a scroll-invariant row index (it does not change as the content
   scrolls), so it can be used to order lines and to reconstruct blank-line gaps even for
   lines that are no longer on screen. [horizontal_column_index] is scroll-invariant and
   orders pieces that share a row (e.g. a list marker and its text). *)
module Cached_line = struct
  type t =
    { content_row : int
    ; horizontal_column_index : int
    ; layout : Char_layout.t
    ; continuation : string option
    }
end

module Auto_scroll = struct
  type 'scroll_direction t =
    { region_at : Position.t -> 'scroll_direction option
    ; scroll : 'scroll_direction -> unit Effect.t
    }

  module Ramp = struct
    module Acceleration = struct
      type t =
        { after : Time_ns.Span.t
        ; period : Time_ns.Span.t
        }
    end

    type t =
      { initial_period : Time_ns.Span.t
      ; accelerations : Acceleration.t list
      }

    (* One line per 100ms while the pointer first parks in a region (precise enough to
       grab "one more line"), accelerating to one line per 30ms after half a second (fast
       enough to travel), and to one line per 10ms after two seconds (for crossing a long
       buffer). *)
    let default =
      { initial_period = Time_ns.Span.of_int_ms 100
      ; accelerations =
          [ { after = Time_ns.Span.of_int_ms 500; period = Time_ns.Span.of_int_ms 30 }
          ; { after = Time_ns.Span.of_int_sec 2; period = Time_ns.Span.of_int_ms 10 }
          ]
      }
    ;;

    let period t ~parked_for =
      List.fold
        t.accelerations
        ~init:t.initial_period
        ~f:(fun period { Acceleration.after; period = accelerated_period } ->
          if Time_ns.Span.( >= ) parked_for after then accelerated_period else period)
    ;;
  end
end

let default_highlight_attrs = [ Attr.invert ]

let default_classify_copy_event : Event.t -> [ `Copy | `Not_copy ] = function
  | Key_press { mods = [ Ctrl ]; key = ASCII 'C' } -> `Copy
  | Mouse { kind = Right; mods = []; position = _ } -> `Copy
  | Key_press _ | Mouse _ | Paste _ -> `Not_copy
;;

type 'id t =
  { selectable_segments :
      (id:'id
       -> ?copy_as:string
       -> ?continuation:string
       -> (string * Attr.t list) list
       -> View.t)
        Bonsai.t
  ; selected_text : string option Bonsai.t
  ; copy_selection : unit Effect.t Bonsai.t
  ; make_top_level_app_handler :
      'scroll_direction.
      ?auto_scroll:'scroll_direction Auto_scroll.t Bonsai.t
      -> ?auto_scroll_ramp:Auto_scroll.Ramp.t
      -> view:View.t Bonsai.t
      -> default:(Event.t -> unit Effect.t) Bonsai.t
      -> local_ Bonsai.graph
      -> (Event.t -> unit Effect.t) Bonsai.t
  }

let selectable_segments t = t.selectable_segments

let selectable_text t =
  let%arr selectable_segments = t.selectable_segments in
  fun ~id ?(attrs = []) ?copy_as ?continuation text ->
    selectable_segments ~id ?copy_as ?continuation [ text, attrs ]
;;

let selected_text t = t.selected_text
let copy_selection t = t.copy_selection

let handler ?auto_scroll ?auto_scroll_ramp t ~view ~handler (local_ graph) =
  t.make_top_level_app_handler ?auto_scroll ?auto_scroll_ramp ~view ~default:handler graph
;;

let default_multi_click_timeout = Time_ns.Span.of_int_ms 500

let create
  (type id)
  ?(highlight_attrs = default_highlight_attrs)
  ?copy_to_clipboard
  ?(classify_copy_event = default_classify_copy_event)
  ?(after_copy = `Keep_selection)
  ?same_block
  ?(multi_click_timeout = default_multi_click_timeout)
  (module Id : Comparable.S_plain with type t = id)
  (local_ graph)
  : id t
  =
  let same_block = Option.value same_block ~default:Id.equal in
  (* Each selectable line tags its rendered view with this payload. As the view is
     composed and laid out, [transform_regions] keeps each [region] in absolute screen
     coordinates, exactly like [Bonsai_term_click_handler]'s region tags. *)
  let module Selectable = struct
    type t =
      { region : Region.t
      ; id : id
      ; layout : Char_layout.t
      ; continuation : string option
      }
  end
  in
  let tag : (unit, Selectable.t list) View.Tag.t =
    View.Tag.create
      (module Unit)
      ~transform_regions:(fun entries f ->
        List.map entries ~f:(fun (e : Selectable.t) -> { e with region = f e.region }))
      ~reduce:(fun a b -> b @ a)
  in
  let module Output = struct
    type t =
      { ranges : Range.t Id.Map.t
      ; text : string option
      }

    let empty = { ranges = Id.Map.empty; text = None }

    let equal a b =
      Option.equal String.equal a.text b.text && Map.equal Range.equal a.ranges b.ranges
    ;;
  end
  in
  (* The current selection, kept in its own state cell so that [selectable_text] (built
     before the view exists) can read it, while [handler] (built after the view exists)
     writes it. *)
  let output, set_output = Bonsai.state Output.empty ~equal:[%equal: Output.t] graph in
  let%sub { Output.ranges; text = selected_text } = output in
  (* Render styled [segments] as a single line, highlighting the character range
     [lo, hi) of the concatenated text. Each segment keeps its own attributes; the
     highlight attributes are layered on top of whatever part of a segment is selected. *)
  let render_segments_highlighted segments ~lo ~hi =
    let _, views =
      List.fold
        segments
        ~init:(0, [])
        ~f:(fun (segment_offset, views) (segment_text, attrs) ->
          let segment_layout = Char_layout.create segment_text in
          let segment_length = Char_layout.length segment_layout in
          let segment_low_inclusive =
            Int.clamp_exn (lo - segment_offset) ~min:0 ~max:segment_length
          in
          let segment_high_exclusive =
            Int.clamp_exn (hi - segment_offset) ~min:0 ~max:segment_length
          in
          let piece ?(extra = []) low_inclusive high_exclusive =
            let text =
              Char_layout.slice segment_layout ~lo:low_inclusive ~hi:high_exclusive
            in
            if String.is_empty text
            then None
            else Some (View.text ~attrs:(attrs @ extra) text)
          in
          let segment_views =
            if segment_high_exclusive <= segment_low_inclusive
            then [ Some (View.text ~attrs segment_text) ]
            else
              [ piece 0 segment_low_inclusive
              ; piece ~extra:highlight_attrs segment_low_inclusive segment_high_exclusive
              ; piece segment_high_exclusive segment_length
              ]
          in
          segment_offset + segment_length, views @ segment_views)
    in
    View.hcat (List.filter_opt views)
  in
  let mark_selectable ~id ~combined ?copy_as ?continuation view =
    let layout = Char_layout.create ?copy_as combined in
    View.Tag.mark view ~id:tag ~key:() ~f:(fun region ->
      [ { Selectable.region; id; layout; continuation } ])
  in
  let selectable_segments =
    let%arr ranges in
    fun ~id ?copy_as ?continuation segments ->
      let combined = String.concat (List.map segments ~f:fst) in
      let view =
        match Map.find ranges id with
        | None -> View.hcat (List.map segments ~f:(fun (s, attrs) -> View.text ~attrs s))
        | Some { Range.low_inclusive; high_exclusive } ->
          render_segments_highlighted segments ~lo:low_inclusive ~hi:high_exclusive
      in
      mark_selectable ~id ~combined ?copy_as ?continuation view
  in
  let copy_to_clipboard =
    match copy_to_clipboard with
    | Some copy -> copy
    | None ->
      let%arr copy = Bonsai_term_clipboard.copy_to_clipboard graph in
      fun s -> copy Bonsai_term_clipboard.Selection.Clipboard s
  in
  (* What a copy leaves behind is configurable (see [after_copy] in the mli): clearing the
     selection makes a copy event like Ctrl-C only "borrow" a single keypress while a
     selection is active, whereas keeping it leaves the highlight in place (and keeps
     capturing copy events) until the user clicks the selection away. *)
  let copy_selection =
    let%arr selected_text and copy_to_clipboard and set_output in
    match selected_text with
    | None -> Effect.Ignore
    | Some s ->
      let%bind.Effect (_ : unit Or_error.t) = copy_to_clipboard s in
      (match after_copy with
       | `Keep_selection -> Effect.Ignore
       | `Clear_selection -> set_output Output.empty)
  in
  (* Hit-test a screen position against the selectable lines, returning the line's [id]
     and the index of the character under the cursor. Overlapping regions resolve to the
     topmost one in paint order (first wins), matching the click handler. *)
  let resolve_at selectables (pos : Position.t) =
    List.find_map selectables ~f:(fun (s : Selectable.t) ->
      if Region.contains s.region pos
      then
        Option.map
          (Char_layout.char_index_at_col s.layout ~col:(pos.x - s.region.x))
          ~f:(fun i -> s.id, i)
      else None)
  in
  (* Like [resolve_at], but forgiving, browser-style: a position that doesn't land exactly
     on selectable text is snapped to the nearest *caret* (a boundary between characters,
     like in a browser) in reading order:

     - on a row that has selectable text: to the caret after the nearest piece to the
       left, or failing that the caret before the nearest piece to the right;
     - on a row without any (a blank spacer row, or above / below all the text): to the
       caret before the nearest row of text below, or failing that the caret after the
       nearest row above.

     Carets are encoded as out-of-range grapheme indices on a line: [-1] is the caret
     before the line's first grapheme and [length] the caret after its last.
     [resolve_selection] clamps them, which is what makes snapping direction-aware: a
     caret used as the selection start contributes nothing from the text before it, and as
     the selection end nothing after it. So a drag that starts on the blank row above a
     paragraph and ends on the blank row below it selects exactly that paragraph --
     without dragging in the last character of the paragraph above -- and a drag entirely
     within blank space (both endpoints snapping to the same caret) selects nothing. *)
  let resolve_near selectables (pos : Position.t) =
    match resolve_at selectables pos with
    | Some hit -> Some hit
    | None ->
      let caret_before (s : Selectable.t) = s.id, -1 in
      let caret_after (s : Selectable.t) = s.id, Char_layout.length s.layout in
      let left_edge (s : Selectable.t) = s.region.x in
      let right_edge (s : Selectable.t) = left_edge s + s.region.width in
      let row (s : Selectable.t) = s.region.y in
      let same_row =
        List.filter selectables ~f:(fun (s : Selectable.t) -> s.region.y = pos.y)
      in
      let to_the_left =
        List.filter same_row ~f:(fun s -> right_edge s <= pos.x)
        |> List.max_elt
             ~compare:
               (Comparable.lexicographic
                  [ Comparable.lift Int.compare ~f:right_edge
                  ; Comparable.lift Int.compare ~f:left_edge
                  ])
      in
      let to_the_right =
        List.filter same_row ~f:(fun (s : Selectable.t) -> s.region.x > pos.x)
        |> List.min_elt
             ~compare:
               (Comparable.lexicographic
                  [ Comparable.lift Int.compare ~f:left_edge
                  ; Comparable.lift Int.compare ~f:right_edge
                  ])
      in
      let above =
        List.filter selectables ~f:(fun (s : Selectable.t) -> s.region.y < pos.y)
        |> List.max_elt
             ~compare:
               (Comparable.lexicographic
                  [ Comparable.lift Int.compare ~f:row
                  ; Comparable.lift Int.compare ~f:right_edge
                  ])
      in
      let below =
        List.filter selectables ~f:(fun (s : Selectable.t) -> s.region.y > pos.y)
        |> List.min_elt
             ~compare:
               (Comparable.lexicographic
                  [ Comparable.lift Int.compare ~f:row
                  ; Comparable.lift Int.compare ~f:left_edge
                  ])
      in
      List.find_map
        [ to_the_left, caret_after
        ; to_the_right, caret_before
        ; below, caret_before
        ; above, caret_after
        ]
        ~f:(fun (candidate, to_caret) -> Option.map candidate ~f:to_caret)
  in
  (* Merge the currently-visible selectable lines into the drag's [cache].

     Because a line's [content_row] must be scroll-invariant, we don't trust the raw
     [region.y] across frames (the content may have scrolled). Instead we self-calibrate:
     if any currently-visible line is already in the cache, the difference between its
     cached [content_row] and its current [region.y] tells us how far the content has
     scrolled since the cache was seeded, and we assign that same offset to newly-seen
     lines. Auto-scroll advances one line at a time, so there is always overlap. *)
  let merge_visible cache (selectables : Selectable.t list) =
    let delta =
      List.find_map selectables ~f:(fun (s : Selectable.t) ->
        match Map.find cache s.id with
        | Some (c : Cached_line.t) -> Some (c.content_row - s.region.y)
        | None -> None)
      |> Option.value ~default:0
    in
    List.fold selectables ~init:cache ~f:(fun cache (s : Selectable.t) ->
      let data =
        match Map.find cache s.id with
        | Some cached ->
          { cached with
            horizontal_column_index = s.region.x
          ; layout = s.layout
          ; continuation = s.continuation
          }
        | None ->
          { Cached_line.content_row = s.region.y + delta
          ; horizontal_column_index = s.region.x
          ; layout = s.layout
          ; continuation = s.continuation
          }
      in
      Map.set cache ~key:s.id ~data)
  in
  (* Given an anchor and focus (each an [id] + character index), resolve the per-line
     selection ranges and the concatenated selected text, in reading order. This works
     over the drag's [cache] rather than only the visible lines, so a selection whose
     endpoints (or interior) have scrolled off-screen is still resolved and copied. *)
  let resolve_selection
    cache
    ~(granularity : Granularity.t)
    ~anchor:(anchor_id, anchor_char)
    ~focus:(focus_id, focus_char)
    : Output.t
    =
    let ordered =
      Map.to_alist cache
      |> List.sort ~compare:(fun (_, (a : Cached_line.t)) (_, (b : Cached_line.t)) ->
        [%compare: int * int]
          (a.content_row, a.horizontal_column_index)
          (b.content_row, b.horizontal_column_index))
      |> Array.of_list
    in
    let index_of id =
      Array.findi ordered ~f:(fun _ (i, _) -> Id.equal i id) |> Option.map ~f:fst
    in
    match index_of anchor_id, index_of focus_id with
    | Some anchor_line_index, Some focus_line_index ->
      let anchor : Endpoint.t =
        { line_index = anchor_line_index; grapheme_index = anchor_char }
      in
      let focus : Endpoint.t =
        { line_index = focus_line_index; grapheme_index = focus_char }
      in
      let start_endpoint, end_endpoint =
        if Endpoint.compare anchor focus <= 0 then anchor, focus else focus, anchor
      in
      (* Snap the endpoints outward according to the selection granularity:

         - [Char]: use the endpoints as-is.
         - [Word]: extend the start left to the beginning of its word run and the end
           right to the end of its word run.
         - [Block]: extend the start up through visually-consecutive lines of the same
           block (per [same_block]) and select from their beginning; symmetrically extend
           the end down and select through their end. Two lines are "visually consecutive"
           when they are on the same row (e.g. a marker next to its text) or on adjacent
           rows; a blank spacer row breaks the run. *)
      let cached_line_at line_index =
        let _, cached_line = ordered.(line_index) in
        cached_line
      in
      let layout_at line_index = (cached_line_at line_index).Cached_line.layout in
      let row_at line_index = (cached_line_at line_index).content_row in
      let id_at line_index = fst ordered.(line_index) in
      let start_endpoint, end_endpoint =
        match granularity with
        | Char -> start_endpoint, end_endpoint
        | Word ->
          let start_grapheme_index, _ =
            Char_layout.word_range
              (layout_at start_endpoint.line_index)
              ~char_index:start_endpoint.grapheme_index
          in
          let _, end_high_exclusive =
            Char_layout.word_range
              (layout_at end_endpoint.line_index)
              ~char_index:end_endpoint.grapheme_index
          in
          ( { start_endpoint with grapheme_index = start_grapheme_index }
          , { end_endpoint with grapheme_index = end_high_exclusive - 1 } )
        | Block ->
          let consecutive first second = row_at second - row_at first <= 1 in
          let rec first_line_in_block line_index =
            let previous = line_index - 1 in
            if previous >= 0
               && same_block (id_at previous) (id_at line_index)
               && consecutive previous line_index
            then first_line_in_block previous
            else line_index
          in
          let rec last_line_in_block line_index =
            let next = line_index + 1 in
            if next < Array.length ordered
               && same_block (id_at line_index) (id_at next)
               && consecutive line_index next
            then last_line_in_block next
            else line_index
          in
          let first_line_index = first_line_in_block start_endpoint.line_index in
          let last_line_index = last_line_in_block end_endpoint.line_index in
          let last_line_length = Char_layout.length (layout_at last_line_index) in
          ( { Endpoint.line_index = first_line_index; grapheme_index = 0 }
          , { line_index = last_line_index; grapheme_index = last_line_length - 1 } )
      in
      let ranges, pieces =
        Array.foldi
          ordered
          ~init:(Id.Map.empty, [])
          ~f:(fun j acc (id, (c : Cached_line.t)) ->
            let ranges, pieces = acc in
            if j < start_endpoint.line_index || j > end_endpoint.line_index
            then ranges, pieces
            else (
              let n = Char_layout.length c.layout in
              (* The [max]/[min] clamps also give carets (see [resolve_near]) their
                 direction-aware meaning: a start of [length] or an end of [-1] makes the
                 endpoint's own line contribute nothing. *)
              let lo =
                if Int.equal j start_endpoint.line_index
                then Int.max 0 start_endpoint.grapheme_index
                else 0
              in
              (* [+ 1] because the character under the focus is included. *)
              let hi =
                if Int.equal j end_endpoint.line_index
                then Int.min n (end_endpoint.grapheme_index + 1)
                else n
              in
              if hi <= lo
              then ranges, pieces
              else
                ( Map.set
                    ranges
                    ~key:id
                    ~data:{ Range.low_inclusive = lo; high_exclusive = hi }
                , ( c.content_row
                  , c.continuation
                  , Char_layout.slice_for_copy c.layout ~lo ~hi )
                  :: pieces )))
      in
      (* Continuation metadata belongs to the whole visual row, not only to the selected
         pieces on that row. This lets a selection ending in a wrapped list's indentation
         still recognize the soft-wrap boundary even though it does not include the text
         piece carrying the metadata. *)
      let continuation_by_row =
        Array.fold ordered ~init:Int.Map.empty ~f:(fun continuations (_, cached_line) ->
          match cached_line.Cached_line.continuation with
          | None -> continuations
          | Some continuation ->
            Map.set continuations ~key:cached_line.content_row ~data:continuation)
      in
      (* First combine all selected pieces that share a visual row (e.g. a list marker and
         its text). On a continuation row, copy only the continuation pieces: same-row
         non-continuations are visual indentation rather than characters from the logical
         line. *)
      let rows =
        List.fold (List.rev pieces) ~init:[] ~f:(fun rows (row, continuation, text) ->
          let continuation_text =
            Option.value_map continuation ~default:"" ~f:(fun _ -> text)
          in
          match rows with
          | (previous_row, previous_text, previous_continuation_text) :: rest
            when Int.equal row previous_row ->
            ( previous_row
            , previous_text ^ text
            , previous_continuation_text ^ continuation_text )
            :: rest
          | _ -> (row, text, continuation_text) :: rows)
        |> List.rev
        |> List.map ~f:(fun (row, text, continuation_text) ->
          row, Map.find continuation_by_row row, text, continuation_text)
      in
      (* Between ordinary rows, insert one newline per row of vertical gap, preserving
         blank spacer rows. A soft-wrapped row consumes the newline for its own visual-row
         boundary, so its text is concatenated directly with the preceding row. *)
      let _, text =
        List.fold
          rows
          ~init:(None, "")
          ~f:(fun (prev_row, acc) (row, continuation, text, continuation_text) ->
            let text =
              Option.value_map continuation ~default:text ~f:(fun _ -> continuation_text)
            in
            match prev_row with
            | None -> Some row, text
            | Some prev_row ->
              let newline_count =
                row - prev_row - Bool.to_int (Option.is_some continuation)
              in
              let separator = Option.value continuation ~default:"" in
              Some row, acc ^ String.make newline_count '\n' ^ separator ^ text)
      in
      (* An empty selection (e.g. both endpoints snapped to the same caret) is no
         selection at all. *)
      if Map.is_empty ranges then Output.empty else { Output.ranges; text = Some text }
    | _ -> Output.empty
  in
  (* The last mouse press, used to count double / triple clicks. Terminals don't report
     click counts, so consecutive presses on the same cell within [multi_click_timeout]
     are counted as a multi-click. This survives [Mouse_release] (unlike the rest of the
     drag state), since the presses of a multi-click are separated by releases. *)
  let module Multi_click = struct
    type t =
      { time : Time_ns.t
      ; position : Position.t
      ; count : int
      }
  end
  in
  let module Model = struct
    type t =
      { anchor : (id * int) option
      ; granularity : Granularity.t
      ; dragged : bool (* whether a selection has actually been made since mouse-down *)
      ; drag_pointer : Position.t option
          (* the last pointer position of the current drag, so auto-scroll can re-resolve
             the focus after scrolling moves the content under a stationary pointer *)
      ; cache : Cached_line.t Id.Map.t (* all lines touched by the current drag *)
      ; multi_click : Multi_click.t option
      }

    let empty =
      { anchor = None
      ; granularity = Granularity.Char
      ; dragged = false
      ; drag_pointer = None
      ; cache = Id.Map.empty
      ; multi_click = None
      }
    ;;
  end
  in
  let module Action = struct
    type t =
      | Mouse_down of Position.t
      | Mouse_drag of Position.t
      | Mouse_release
      | Re_resolve_focus
    (* Re-resolve the selection focus at the current pointer position, because content may
       have moved under the (stationary) pointer without any mouse event: the view changed
       while the mouse button is held (wheel scroll, streaming content, ...), or an
       auto-scroll tick fired. The pointer is deliberately not part of the action: it is
       read from the model at application time, so a stale re-resolve can never clobber
       the pointer of a more recent drag. *)
  end
  in
  let module Disposition = struct
    type t =
      | Captured
      | Ignored
  end
  in
  let apply_action
    ctx
    (input : (View.t * (Output.t -> unit Effect.t)) Bonsai.Computation_status.t)
    (model : Model.t)
    (action : Action.t)
    : Model.t * Disposition.t
    =
    match input with
    | Inactive -> model, Ignored
    | Active (view, set_output) ->
      let selectables =
        Option.value (View.Tag.find view ~id:tag ()) ~default:[]
        (* [View.crop] keeps cropped-away content in the composed view but zeroes its
           region's extent, so lines scrolled outside the viewport arrive here as empty
           regions clamped to the crop's edge. They are not on screen: hit-testing them
           would resolve a pointer to a line it isn't over, and caching them would file
           every one of them under the same [content_row], collapsing their order (see
           [merge_visible], whose [content_row] is deliberately never revised). Lines that
           scroll off mid-drag are still selectable via the cache; they just stop being
           re-merged. *)
        |> List.filter ~f:(fun (s : Selectable.t) ->
          s.region.width > 0 && s.region.height > 0)
      in
      (match action with
       | Mouse_down pos ->
         let now = Bonsai.Time_source.now (Bonsai.Apply_action_context.time_source ctx) in
         let count =
           match model.multi_click with
           | Some { time; position; count }
             when Time_ns.Span.( <= ) (Time_ns.diff now time) multi_click_timeout
                  && position.x = pos.x
                  && position.y = pos.y ->
             (* Clamp rather than cycle: pressing more than three times in a row keeps
                block granularity. *)
             Int.min 3 (count + 1)
           | Some (_ : Multi_click.t) | None -> 1
         in
         let multi_click = Some { Multi_click.time = now; position = pos; count } in
         let cache = merge_visible Id.Map.empty selectables in
         (* The immediate word / block selection of a double / triple click requires an
            exact hit on selectable text; a drag anchor is forgiving and snaps to the
            nearest selection point, so a drag that starts on empty space still selects
            (like in a browser). *)
         let exact_anchor = resolve_at selectables pos in
         let granularity : Granularity.t =
           match count with
           | 1 -> Char
           | 2 -> Word
           | _ -> Block
         in
         (match count, exact_anchor with
          | 1, _ | _, None ->
            (* A single click (or a multi-click that missed selectable text): clear the
               previous selection and let the event fall through, so click handlers,
               focus, etc. still work. Selection only materializes once the user drags, at
               which point we start capturing. We seed a fresh cache with the
               currently-visible lines. *)
            Bonsai.Apply_action_context.schedule_event ctx (set_output Output.empty);
            let anchor = resolve_near selectables pos in
            ( { Model.anchor
              ; granularity
              ; dragged = false
              ; drag_pointer = Some pos
              ; cache
              ; multi_click
              }
            , Disposition.Ignored )
          | _, Some anchor ->
            (* A double / triple click on selectable text: select the word / block under
               the cursor right away and capture, so the press doesn't also activate a
               click handler a second time. *)
            let out = resolve_selection cache ~granularity ~anchor ~focus:anchor in
            Bonsai.Apply_action_context.schedule_event ctx (set_output out);
            ( { Model.anchor = Some anchor
              ; granularity
              ; dragged = true
              ; drag_pointer = Some pos
              ; cache
              ; multi_click
              }
            , Captured ))
       | Mouse_drag pos ->
         (match model.anchor with
          | None -> model, Ignored
          | Some anchor ->
            let cache = merge_visible model.cache selectables in
            let model = { model with cache; drag_pointer = Some pos } in
            (match resolve_near selectables pos with
             | None -> model, if model.dragged then Captured else Ignored
             | Some focus ->
               let out =
                 resolve_selection cache ~granularity:model.granularity ~anchor ~focus
               in
               (match out.text with
                | None ->
                  (* The drag covers no characters (e.g. both endpoints snapped to the
                     same caret between paragraphs): there is no selection, so stay
                     passive and let events fall through until the drag actually covers
                     some text. *)
                  Bonsai.Apply_action_context.schedule_event ctx (set_output Output.empty);
                  model, if model.dragged then Captured else Ignored
                | Some (_ : string) ->
                  Bonsai.Apply_action_context.schedule_event ctx (set_output out);
                  { model with dragged = true }, Captured)))
       | Mouse_release ->
         (* Only swallow the release if we actually dragged out a selection; otherwise let
            it through so a plain click still registers. The multi-click history survives,
            so the next press of a double / triple click can still be counted. *)
         (match model.dragged with
          | true -> { Model.empty with multi_click = model.multi_click }, Captured
          | false -> { model with anchor = None; drag_pointer = None }, Ignored)
       | Re_resolve_focus ->
         (* Like a synthetic drag at the current pointer. The one difference from
            [Mouse_drag]: if no selection has been made yet and the content under the
            pointer still resolves to the anchor, nothing moved (e.g. an unrelated part of
            the view changed while pressing a button), so we stay passive rather than
            turning the click into a one-character selection. *)
         (match model.anchor, model.drag_pointer with
          | None, (_ : Position.t option) | (_ : (id * int) option), None ->
            model, Ignored
          | Some anchor, Some pointer ->
            let cache = merge_visible model.cache selectables in
            let model = { model with cache } in
            (match resolve_near selectables pointer with
             | None -> model, Ignored
             | Some focus ->
               let anchor_id, anchor_char = anchor in
               let focus_id, focus_char = focus in
               let focus_is_at_anchor =
                 Id.equal anchor_id focus_id && anchor_char = focus_char
               in
               if (not model.dragged) && focus_is_at_anchor
               then model, Ignored
               else (
                 let out =
                   resolve_selection cache ~granularity:model.granularity ~anchor ~focus
                 in
                 match out.text with
                 | None ->
                   Bonsai.Apply_action_context.schedule_event
                     ctx
                     (set_output Output.empty);
                   model, Ignored
                 | Some (_ : string) ->
                   Bonsai.Apply_action_context.schedule_event ctx (set_output out);
                   { model with dragged = true }, Ignored))))
  in
  let make_top_level_app_handler
    ?auto_scroll
    ?(auto_scroll_ramp = Auto_scroll.Ramp.default)
    ~view
    ~default
    (local_ graph)
    =
    let input =
      let%arr view and set_output in
      view, set_output
    in
    let model, inject =
      Bonsai.actor_with_input ~default_model:Model.empty ~recv:apply_action input graph
    in
    (* While the mouse button is held, re-resolve the selection whenever the view changes:
       scrolling or streaming content can move text under a stationary pointer, which
       produces no mouse events. Comparing views physically is cheap and conservative;
       [Re_resolve_focus] no-ops when nothing actually moved under the pointer. *)
    let pressed =
      let%arr { Model.anchor; _ } = model in
      Option.is_some anchor
    in
    let (_ : unit Bonsai.t) =
      match%sub pressed with
      | false -> Bonsai.return ()
      | true ->
        Bonsai.Edge.on_change
          ~equal:phys_equal
          view
          ~callback:
            (let%arr inject in
             fun (_ : View.t) ->
               let%bind.Effect (_ : Disposition.t) = inject Re_resolve_focus in
               Effect.Ignore)
          graph;
        Bonsai.return ()
    in
    (* While a drag-selection is in progress and the pointer is parked in one of the app's
       scroll regions, periodically fire the app's scroll effect and then re-resolve the
       focus at the (stationary) pointer: terminals send no mouse events when the mouse
       doesn't move, so we synthesize the re-drag ourselves. The clock only exists while a
       region is hovered, and [~trigger_on_activate] scrolls once immediately when the
       pointer enters it. *)
    (match auto_scroll with
     | None -> ()
     | Some auto_scroll ->
       let active_direction =
         let%arr { Model.dragged; drag_pointer; _ } = model
         and auto_scroll in
         match dragged, drag_pointer with
         | true, Some pointer -> auto_scroll.Auto_scroll.region_at pointer
         | (true | false), (Some (_ : Position.t) | None) -> None
       in
       let (_ : unit Bonsai.t) =
         match%sub active_direction with
         | None -> Bonsai.return ()
         | Some direction ->
           (* The scroll speed ramps up the longer the pointer stays parked: each tick
              accumulates how long the pointer has been parked (reset when it leaves the
              region and this arm deactivates), which shortens the period as the ramp's
              acceleration thresholds are crossed. *)
           Bonsai.with_model_resetter' graph ~f:(fun ~reset (local_ graph) ->
             Bonsai.Edge.lifecycle ~on_deactivate:reset graph;
             let parked_for, set_parked_for = Bonsai.state Time_ns.Span.zero graph in
             let period =
               let%arr parked_for in
               Auto_scroll.Ramp.period auto_scroll_ramp ~parked_for
             in
             let tick =
               let%arr auto_scroll
               and inject
               and direction
               and parked_for
               and period
               and set_parked_for in
               let%bind.Effect () =
                 set_parked_for (Time_ns.Span.( + ) parked_for period)
               in
               let%bind.Effect () = auto_scroll.Auto_scroll.scroll direction in
               let%bind.Effect (_ : Disposition.t) = inject Re_resolve_focus in
               Effect.Ignore
             in
             Bonsai.Clock.every
               ~when_to_start_next_effect:
                 `Wait_period_after_previous_effect_finishes_blocking
               ~trigger_on_activate:true
               period
               tick
               graph;
             Bonsai.return ())
       in
       ());
    let%arr default
    and inject
    and copy = copy_selection
    and selected_text in
    let dispatch action (event : Event.t) =
      match%bind.Effect inject action with
      | Disposition.Captured -> Effect.Ignore
      | Ignored -> default event
    in
    fun (event : Event.t) ->
      match event with
      | Mouse { kind = Left; position; mods = [] } -> dispatch (Mouse_down position) event
      | Mouse { kind = Drag; position; mods = [] } -> dispatch (Mouse_drag position) event
      | Mouse { kind = Release; position = _; mods = [] } -> dispatch Mouse_release event
      | _ ->
        (* Copy events (see [classify_copy_event]; right click or Ctrl-C by default) are
           only captured while there is a selection; without one they fall through to the
           app. *)
        (match classify_copy_event event with
         | `Copy ->
           (match selected_text with
            | Some (_ : string) -> copy
            | None -> default event)
         | `Not_copy -> default event)
  in
  { selectable_segments; selected_text; copy_selection; make_top_level_app_handler }
;;
