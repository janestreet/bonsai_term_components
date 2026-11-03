open! Core
open Bonsai_term

module Visual_position = struct
  type t =
    { line : int
    ; column : int
    }
  [@@deriving sexp_of, compare]
end

module Cursor_affinity = struct
  type t =
    | Before
    | After
  [@@deriving sexp_of, equal, compare]
end

let maximum_uchar_width = 5
let effective_width width = Int.max width maximum_uchar_width

type visual_line =
  { preceding_break : [ `Hard | `Soft ]
  ; rendered : string
  ; hanging : string
  }

type t =
  { width : int
  ; lines : visual_line list
  }

let uchar_width uchar = Int.min maximum_uchar_width (View.rendered_uchar_width uchar)
let uchars s = String.Utf8.to_list (String.Utf8.of_string s)
let ulength s = List.length (uchars s)
let line_source_length line = ulength line.rendered + ulength line.hanging
let source_uchars line = uchars line.rendered @ uchars line.hanging

let visual_width_of_source_prefix line length =
  List.take (source_uchars line) length |> List.sum (module Int) ~f:uchar_width
;;

let count_characters_before_visual_column characters visual_column =
  List.fold_until
    characters
    ~init:(0, 0)
    ~f:(fun (width, count) character ->
      let character_width = uchar_width character in
      if width >= visual_column && character_width > 0
      then Stop count
      else Continue (width + character_width, count + 1))
    ~finish:(fun (_, count) -> count)
;;

let is_separator uchar =
  Uchar.equal uchar (Uchar.of_char ' ') || Uchar.equal uchar (Uchar.of_char '\t')
;;

let characters_width characters = List.sum (module Int) characters ~f:uchar_width

let string_of_characters characters =
  characters |> List.map ~f:Uchar.Utf8.to_string |> String.concat
;;

let split_fitting_prefix characters ~available_width =
  let rec loop characters ~width ~prefix =
    match characters with
    | [] -> prefix, []
    | character :: remaining ->
      let width_with_character = width + uchar_width character in
      if width_with_character <= available_width
      then loop remaining ~width:width_with_character ~prefix:(prefix @ [ character ])
      else prefix, characters
  in
  loop characters ~width:0 ~prefix:[]
;;

let wrap_logical_line text ~width =
  let add_line rev_lines ~rendered ~hanging =
    { preceding_break = (if List.is_empty rev_lines then `Hard else `Soft)
    ; rendered = string_of_characters rendered
    ; hanging = string_of_characters hanging
    }
    :: rev_lines
  in
  let rec loop characters ~current_line ~rev_lines =
    match characters with
    | [] -> List.rev (add_line rev_lines ~rendered:current_line ~hanging:[])
    | character :: _ when is_separator character ->
      let separators, after_separators = List.split_while characters ~f:is_separator in
      let current_width = characters_width current_line in
      (match after_separators with
       | [] ->
         let rendered_separators, hanging =
           split_fitting_prefix separators ~available_width:(width - current_width)
         in
         List.rev
           (add_line rev_lines ~rendered:(current_line @ rendered_separators) ~hanging)
       | _ ->
         let word, remaining =
           List.split_while after_separators ~f:(Fn.non is_separator)
         in
         let separator_width = characters_width separators in
         let word_width = characters_width word in
         if current_width + separator_width + word_width <= width
         then loop remaining ~current_line:(current_line @ separators @ word) ~rev_lines
         else (
           let rendered_separators, hanging =
             split_fitting_prefix separators ~available_width:(width - current_width)
           in
           let rev_lines =
             add_line rev_lines ~rendered:(current_line @ rendered_separators) ~hanging
           in
           if word_width <= width
           then loop remaining ~current_line:word ~rev_lines
           else hard_wrap_word word ~remaining ~current_line:[] ~rev_lines))
    | _ ->
      let word, remaining = List.split_while characters ~f:(Fn.non is_separator) in
      let current_width = characters_width current_line in
      let word_width = characters_width word in
      if current_width + word_width <= width
      then loop remaining ~current_line:(current_line @ word) ~rev_lines
      else if word_width <= width
      then (
        let rev_lines = add_line rev_lines ~rendered:current_line ~hanging:[] in
        loop remaining ~current_line:word ~rev_lines)
      else hard_wrap_word word ~remaining ~current_line ~rev_lines
  and hard_wrap_word word ~remaining ~current_line ~rev_lines =
    match word with
    | [] -> loop remaining ~current_line ~rev_lines
    | character :: rest ->
      if characters_width current_line + uchar_width character <= width
      then
        hard_wrap_word
          rest
          ~remaining
          ~current_line:(current_line @ [ character ])
          ~rev_lines
      else (
        let rev_lines = add_line rev_lines ~rendered:current_line ~hanging:[] in
        hard_wrap_word word ~remaining ~current_line:[] ~rev_lines)
  in
  loop (uchars text) ~current_line:[] ~rev_lines:[]
;;

let create ~text ~width =
  let width = effective_width width in
  let lines =
    String.split text ~on:'\n'
    |> List.concat_map ~f:(fun logical_line -> wrap_logical_line logical_line ~width)
  in
  { width; lines }
;;

let source_position_at_line line ~visual_line_index ~previous_source_end =
  match line.preceding_break, visual_line_index with
  | `Hard, index when index > 0 -> previous_source_end + 1
  | (`Hard | `Soft), _ -> previous_source_end
;;

let visual_of_source_position t requested_source_position ~affinity =
  let rec loop lines ~visual_line_index ~previous_source_end =
    match lines with
    | [] -> None
    | line :: remaining ->
      let source_position =
        source_position_at_line line ~visual_line_index ~previous_source_end
      in
      let source_end = source_position + line_source_length line in
      if requested_source_position > source_end
      then
        loop
          remaining
          ~visual_line_index:(visual_line_index + 1)
          ~previous_source_end:source_end
      else (
        let source_column = requested_source_position - source_position in
        let visual_column = visual_width_of_source_prefix line source_column in
        let preceding =
          { Visual_position.line = visual_line_index
          ; column =
              (* The start and interior of a hanging run share the fixed gutter at
                 [t.width]. Clamping alone would leave the start of a hanging two-cell tab
                 one cell before the gutter when the rendered line is underfull. *)
              (if (not (String.is_empty line.hanging))
                  && source_column >= ulength line.rendered
               then t.width
               else Int.min visual_column t.width)
          }
        in
        match remaining, String.is_empty line.hanging, affinity with
        | { preceding_break = `Soft; _ } :: _, true, Cursor_affinity.After
          when requested_source_position = source_end ->
          Some { Visual_position.line = visual_line_index + 1; column = 0 }
        | { preceding_break = `Soft; _ } :: _, false, (Cursor_affinity.Before | After)
          when requested_source_position = source_end ->
          Some { Visual_position.line = visual_line_index + 1; column = 0 }
        | ( ({ preceding_break = `Hard | `Soft; _ } :: _ | [])
          , _
          , (Cursor_affinity.Before | After) ) -> Some preceding)
  in
  if requested_source_position < 0
  then None
  else loop t.lines ~visual_line_index:0 ~previous_source_end:0
;;

let source_of_visual_position t ({ line = requested_line; column } : Visual_position.t) =
  let rec loop lines ~visual_line_index ~previous_source_end =
    match lines with
    | [] -> None
    | line :: remaining ->
      let source_position =
        source_position_at_line line ~visual_line_index ~previous_source_end
      in
      if visual_line_index = requested_line
      then (
        let has_soft_successor =
          match remaining with
          | { preceding_break = `Soft; _ } :: _ -> true
          | { preceding_break = `Hard; _ } :: _ | [] -> false
        in
        let source_column =
          if (not has_soft_successor)
             && (not (String.is_empty line.hanging))
             && column >= t.width
          then line_source_length line
          else count_characters_before_visual_column (uchars line.rendered) column
        in
        let cursor_affinity =
          match line.preceding_break, source_column, remaining with
          | `Soft, 0, _ -> Cursor_affinity.After
          | _, source_column, { preceding_break = `Soft; _ } :: _
            when source_column = ulength line.rendered -> Before
          | (`Hard | `Soft), _, _ -> After
        in
        Some (source_position + source_column, cursor_affinity))
      else
        loop
          remaining
          ~visual_line_index:(visual_line_index + 1)
          ~previous_source_end:(source_position + line_source_length line)
  in
  if requested_line < 0 || column < 0
  then None
  else loop t.lines ~visual_line_index:0 ~previous_source_end:0
;;

let vertical_target t ~source_position ~affinity ~ideal_visual_column ~direction =
  let line_delta =
    match direction with
    | `Up -> -1
    | `Down -> 1
  in
  let%bind.Option { Visual_position.line; column = _ } =
    visual_of_source_position t source_position ~affinity
  in
  source_of_visual_position t { line = line + line_delta; column = ideal_visual_column }
;;

let horizontal_target ~text ~source_position ~direction =
  let characters = Array.of_list (uchars text) in
  let length = Array.length characters in
  let is_zero_width position = uchar_width characters.(position) = 0 in
  let rec skip_zero_width position =
    if position < length && is_zero_width position
    then skip_zero_width (position + 1)
    else position
  in
  let rec previous_character position =
    if position < 0
    then None
    else if is_zero_width position
    then previous_character (position - 1)
    else Some position
  in
  if source_position < 0 || source_position > length
  then None
  else (
    let position = skip_zero_width source_position in
    match direction with
    | `Left -> previous_character (position - 1)
    | `Right ->
      if position < length
      then Some (skip_zero_width (position + 1))
      else if position > source_position
      then Some position
      else None)
;;

let visual_line_count t = List.length t.lines

type line_suffix =
  | Plain
  | Hanging_whitespace of int
  | Word_split
[@@deriving sexp_of]

let fold_visual_lines t ~init ~f =
  let rec loop lines ~visual_line_index ~previous_source_end state =
    match lines with
    | [] -> state
    | line :: remaining ->
      let source_position =
        source_position_at_line line ~visual_line_index ~previous_source_end
      in
      let suffix =
        if not (String.is_empty line.hanging)
        then Hanging_whitespace (ulength line.hanging)
        else (
          match List.last (uchars line.rendered), remaining with
          | Some last, { preceding_break = `Soft; rendered; _ } :: _
            when not (is_separator last) ->
            (match List.hd (uchars rendered) with
             | Some first when not (is_separator first) -> Word_split
             | None | Some _ -> Plain)
          | _ -> Plain)
      in
      let state =
        f
          state
          ~preceding_break:line.preceding_break
          ~source_position
          ~line:line.rendered
          ~suffix
      in
      loop
        remaining
        ~visual_line_index:(visual_line_index + 1)
        ~previous_source_end:(source_position + line_source_length line)
        state
  in
  loop t.lines ~visual_line_index:0 ~previous_source_end:0 init
;;

module For_testing = struct
  let lines t =
    List.map t.lines ~f:(fun line -> line.preceding_break, line.rendered, line.hanging)
  ;;
end
