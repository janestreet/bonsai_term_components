open! Core
open Bonsai_term
open Bonsai.Let_syntax

module Image = struct
  type t =
    { png_bytes : string
    ; identity : Md5.t
    }

  let sexp_of_t t = [%sexp { identity = (Md5.to_hex t.identity : string) }]

  let equal a b =
    (* NOTE: We use equality on the [md5] for speed purposes to avoid doing a big image
       equality check on each frame even if there is no change. *)
    Md5.equal a.identity b.identity
  ;;

  let of_png_bytes png_bytes = { png_bytes; identity = Md5.digest_string png_bytes }
  let to_png_bytes t = t.png_bytes
end

module Capability = struct
  type t =
    | Supported
    | Unsupported
  [@@deriving equal, sexp_of]
end

(* The Unicode "placeholder" private-use character that kitty paints images over. *)
let placeholder_uchar = Uchar.of_scalar_exn 0x10EEEE
let placeholder_string = Uchar.Utf8.to_string placeholder_uchar

(* The combining diacritics used to encode a row/column number, in order. The index into
   this table is the encoded number. Generated from [rowcolumn-diacritics.txt]. *)
let row_column_diacritics = Row_column_diacritics.t
let max_grid_dimension = Array.length row_column_diacritics

(* The UTF-8 encodings of each diacritic, computed once. *)
let diacritic_strings =
  lazy
    (Array.map row_column_diacritics ~f:(fun scalar ->
       Uchar.Utf8.to_string (Uchar.of_scalar_exn scalar)))
;;

let next_image_id =
  (* kitty image ids are limited to 24 bits when (as here) we encode them in a true-color
     foreground. We hand out a fresh id per [component] instance from this counter so that
     distinct concurrent images do not collide.

     kitty image ids live in a global namespace shared by all programs talking to the same
     terminal, so two separate processes that both started counting from the same value
     would collide. We therefore seed the counter at a random point in the id space; a
     given process only allocates a handful of ids, so the chance of two processes
     overlapping is small.
  *)
  ref (1 + Random.int 0xFFFFFF)
;;

let alloc_image_id () =
  let id = !next_image_id in
  next_image_id := if id >= 0xFFFFFF then 1 else id + 1;
  id
;;

let foreground_of_image_id id =
  let r = (id lsr 16) land 0xFF
  and g = (id lsr 8) land 0xFF
  and b = id land 0xFF in
  Attr.fg (Attr.Color.rgb ~r ~g ~b)
;;

(* Kitty escape codes have a maximum length, so payloads are base64-encoded and split into
   chunks no larger than this. All but the last chunk must be a multiple of 4 bytes, which
   4096 is. *)
let max_chunk_size = 4096

let transmission_escape_sequences ~image ~id ~cols ~rows =
  let encoded = Base64.encode_string (Image.to_png_bytes image) in
  let length = String.length encoded in
  let num_chunks = Int.max 1 ((length + max_chunk_size - 1) / max_chunk_size) in
  List.init num_chunks ~f:(fun chunk_index ->
    let pos = chunk_index * max_chunk_size in
    let payload = String.sub encoded ~pos ~len:(Int.min max_chunk_size (length - pos)) in
    let is_last = chunk_index = num_chunks - 1 in
    let more = if is_last then 0 else 1 in
    let control =
      match chunk_index with
      (* The first chunk carries all the control keys: quiet mode ([q=2]), transmit and
         create a placement ([a=T]), data is transmitted directly and base64-encoded
         ([t=d]), PNG format ([f=100]), and a virtual placement ([U=1]) of [c]x[r] cells
         for image [i]. Subsequent chunks carry only [m] (and [q]). *)
      | 0 ->
        [%string
          "q=2,a=T,t=d,f=100,U=1,i=%{id#Int},c=%{cols#Int},r=%{rows#Int},m=%{more#Int}"]
      | _ -> [%string "q=2,m=%{more#Int}"]
    in
    [%string "\x1b_G%{control};%{payload}\x1b\\"])
;;

(* tmux does not forward the kitty graphics APC to the outer terminal on its own; with
   [allow-passthrough on] it only forwards sequences wrapped in its DCS passthrough form:
   [ESC P tmux ; <payload, with every ESC doubled> ESC \\]. The placeholder cells are
   ordinary text and need no wrapping, so this only applies to the bitmap transmission. *)
let tmux_passthrough escape =
  let doubled_escapes =
    String.substr_replace_all escape ~pattern:"\x1b" ~with_:"\x1b\x1b"
  in
  [%string "\x1bPtmux;%{doubled_escapes}\x1b\\"]
;;

(* [$TMUX] is set by tmux for every process running inside it, so it is the canonical way
   to detect that we need to wrap escapes for passthrough. *)
let in_tmux ?(getenv = Core.Sys.getenv) () = Option.is_some (getenv "TMUX")

let transmit ~write_string_to_tty ~in_tmux ~image ~id ~cols ~rows =
  transmission_escape_sequences ~image ~id ~cols ~rows
  |> List.map ~f:(if in_tmux then tmux_passthrough else Fn.id)
  |> String.concat
  |> write_string_to_tty
;;

(* kitty retains transmitted images (keyed by id) until they are overwritten or explicitly
   deleted, so when a component is unmounted we tell the terminal to drop its image. [a=d]
   is the delete action and [d=I] deletes the image with the given [i] *and* frees the
   data kitty has stored for it (lowercase [d=i] would only remove placements, leaving the
   bitmap in memory). [q=2] keeps the terminal quiet. *)
let delete_escape_sequence ~id = [%string "\x1b_Ga=d,d=I,i=%{id#Int},q=2\x1b\\"]

let delete ~write_string_to_tty ~in_tmux ~id =
  delete_escape_sequence ~id
  |> (if in_tmux then tmux_passthrough else Fn.id)
  |> write_string_to_tty
;;

let ensure_transmitted
  ~write_string_to_tty
  ~in_tmux
  ~image_id
  ~last_transmission
  capability
  image
  (dimensions : Dimensions.t)
  =
  match capability with
  | Capability.Unsupported -> Effect.Ignore
  | Supported ->
    let cols = dimensions.width
    and rows = dimensions.height in
    if cols <= 0 || rows <= 0
    then Effect.Ignore
    else (
      (* Both [on_activate] and [on_change] can request the same transmission in one
         frame. Defer this check until the effect runs so the first request records the
         terminal state and the second becomes a no-op. *)
      let%bind.Effect () = Effect.return () in
      let transmission = image, dimensions in
      match !last_transmission with
      | Some previous when [%equal: Image.t * Dimensions.t] previous transmission ->
        Effect.Ignore
      | None | Some _ ->
        last_transmission := Some transmission;
        transmit ~write_string_to_tty ~in_tmux ~image ~id:image_id ~cols ~rows)
;;

let delete_if_transmitted ~write_string_to_tty ~in_tmux ~image_id ~last_transmission =
  let%bind.Effect () = Effect.return () in
  match !last_transmission with
  | None -> Effect.Ignore
  | Some _ ->
    last_transmission := None;
    delete ~write_string_to_tty ~in_tmux ~id:image_id
;;

let placeholder_view ?bg ~id ~cols ~rows () =
  let cols = Int.min cols max_grid_dimension
  and rows = Int.min rows max_grid_dimension in
  if cols <= 0 || rows <= 0
  then View.none
  else (
    let diacritics = force diacritic_strings in
    let foreground = foreground_of_image_id id in
    (* The placeholder cells are ordinary text cells that kitty paints the image over.
       Wherever the image is transparent, the cell's own background color shows through,
       so setting [bg] here is what gives transparent images a backdrop. *)
    let attrs = foreground :: (Option.to_list bg |> List.map ~f:Attr.bg) in
    List.init rows ~f:(fun row ->
      let buffer = Buffer.create (cols * String.length placeholder_string) in
      for col = 0 to cols - 1 do
        (* Each cell is the placeholder char followed by its row then column diacritic.
           These form a single grapheme cluster, so Notty renders them in one cell. *)
        Buffer.add_string buffer placeholder_string;
        Buffer.add_string buffer diacritics.(row);
        Buffer.add_string buffer diacritics.(col)
      done;
      View.text ~attrs (Buffer.contents buffer))
    |> View.vcat)
;;

let is_kitty_capable ?(getenv = Core.Sys.getenv) () =
  let is_set var = Option.is_some (getenv var) in
  let term = Option.value (getenv "TERM") ~default:"" |> String.lowercase in
  let term_program = Option.value (getenv "TERM_PROGRAM") ~default:"" in
  let in_emacs = is_set "INSIDE_EMACS" in
  (not in_emacs)
  && (is_set "KITTY_WINDOW_ID"
      || String.is_substring term ~substring:"kitty"
      || String.is_substring term ~substring:"ghostty"
      || List.mem [ "ghostty"; "WezTerm" ] term_program ~equal:String.Caseless.equal)
;;

let capability ?getenv () : Capability.t =
  if is_kitty_capable ?getenv () then Supported else Unsupported
;;

(* Inside tmux, [$TERM] is rewritten to something like [tmux-256color] and tells us
   nothing about the outer terminal, but tmux knows the TERM of the client we're attached
   through and exposes it as [#{client_termname}]. Unlike [$KITTY_WINDOW_ID] (which is
   captured into the tmux server environment at start and not refreshed on re-attach),
   this reflects the current client, so it stays correct across detach/re-attach. We
   target the current pane via [$TMUX_PANE] so the right client is chosen when several are
   attached. *)
let tmux_client_capability ?(getenv = Core.Sys.getenv) () : Capability.t Async.Deferred.t =
  let open Async in
  let target =
    match getenv "TMUX_PANE" with
    | Some pane -> [ "-t"; pane ]
    | None -> []
  in
  let args =
    List.concat [ [ "display-message"; "-p" ]; target; [ "#{client_termname}" ] ]
  in
  match%map Process.run ~prog:"tmux" ~args () with
  | Error _ -> Capability.Unsupported
  | Ok output ->
    let termname = String.strip output |> String.lowercase in
    if String.is_substring termname ~substring:"kitty"
       || String.is_substring termname ~substring:"ghostty"
    then Capability.Supported
    else Unsupported
;;

let supported ?getenv (local_ graph) =
  let env_capability = Bonsai.Expert.thunk ~f:(fun () -> capability ?getenv ()) graph in
  (* If the environment already says we're kitty-capable, we trust it. Otherwise, when
     we're inside tmux, fall back to asking tmux what terminal the client is actually
     using (see {!tmux_client_capability}); this catches the common "kitty -> tmux" case
     where the env-based heuristic can't see the outer terminal. *)
  let tmux_capability, set_tmux_capability =
    Bonsai.state None ~equal:[%equal: Capability.t option] graph
  in
  let () =
    let on_activate =
      let%arr env_capability and set_tmux_capability in
      match env_capability with
      | Supported -> Effect.Ignore
      | Unsupported ->
        (match in_tmux ?getenv () with
         | false -> Effect.Ignore
         | true ->
           let%bind.Effect capability =
             Effect.of_deferred_thunk (fun () -> tmux_client_capability ?getenv ())
           in
           set_tmux_capability (Some capability))
    in
    Bonsai.Edge.lifecycle ~on_activate graph
  in
  let%arr env_capability and tmux_capability in
  Option.value tmux_capability ~default:env_capability
;;

let component ?fallback ?bg ?getenv ?capability ~image ~dimensions (local_ graph) =
  let capability =
    match capability with
    | Some capability -> capability
    | None -> supported ?getenv graph
  in
  let bg =
    match bg with
    | Some bg -> bg >>| Option.some
    | None -> Bonsai.return None
  in
  let image_id = Bonsai.Expert.thunk ~f:alloc_image_id graph in
  let in_tmux = Bonsai.Expert.thunk ~f:(fun () -> in_tmux ?getenv ()) graph in
  let write_string_to_tty = Bonsai_term.Expert.Write_to_tty.write_string_to_tty graph in
  let last_transmission = Bonsai.Expert.thunk ~f:(fun () -> ref None) graph in
  let ensure_transmitted =
    let%arr write_string_to_tty and image_id and in_tmux and last_transmission in
    ensure_transmitted ~write_string_to_tty ~in_tmux ~image_id ~last_transmission
  in
  (* (Re)transmit whenever the capability, image, or box size changes during an active
     lifetime, but only when the terminal is kitty-capable. *)
  let () =
    let trigger =
      let%arr capability and image and dimensions in
      capability, image, dimensions
    in
    let callback =
      let%arr ensure_transmitted in
      fun (capability, image, dimensions) ->
        ensure_transmitted capability image dimensions
    in
    Bonsai.Edge.on_change
      ~equal:[%equal: Capability.t * Image.t * Dimensions.t]
      trigger
      ~callback
      graph
  in
  (* [on_change] remembers its last trigger across deactivation, even though
     [on_deactivate] deletes the terminal image. Explicitly ensure that every activation
     restores the data referenced by the placeholder view. *)
  let () =
    let on_activate =
      let%arr ensure_transmitted and capability and image and dimensions in
      ensure_transmitted capability image dimensions
    in
    let on_deactivate =
      let%arr write_string_to_tty and image_id and in_tmux and last_transmission in
      delete_if_transmitted ~write_string_to_tty ~in_tmux ~image_id ~last_transmission
    in
    Bonsai.Edge.lifecycle ~on_activate ~on_deactivate graph
  in
  let fallback =
    match fallback with
    | Some fallback -> fallback
    | None ->
      let%arr dimensions in
      if dimensions.width <= 0 || dimensions.height <= 0
      then View.none
      else View.rectangle ~width:dimensions.width ~height:dimensions.height ()
  in
  let%arr image_id and dimensions and capability and fallback and bg in
  let cols = dimensions.width
  and rows = dimensions.height in
  match capability with
  | Supported when cols > 0 && rows > 0 ->
    placeholder_view ?bg ~id:image_id ~cols ~rows ()
  | Supported | Unsupported -> fallback
;;

module For_testing = struct
  let max_grid_dimension = max_grid_dimension
  let transmission_escape_sequences = transmission_escape_sequences
  let placeholder_view = placeholder_view
  let tmux_passthrough = tmux_passthrough
end
