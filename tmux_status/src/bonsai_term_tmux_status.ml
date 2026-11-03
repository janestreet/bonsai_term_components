open! Core
open! Async
open Bonsai_term
open Bonsai.Let_syntax

module Tmux_format = struct
  let escape_text text =
    String.concat_map text ~f:(function
      | '#' -> "##"
      | ',' -> "#,"
      | '}' -> "#}"
      | char -> String.of_char char)
  ;;

  let color = function
    | None -> "default"
    | Some color ->
      (match Notty.A.Private.color_to_repr color with
       | `Default -> "default"
       | `Palette_index index -> [%string "colour%{index#Int}"]
       | `Rgb_888 (red, green, blue) -> sprintf "#%02x%02x%02x" red green blue)
  ;;

  let style attr =
    let attributes =
      [ Notty.A.bold, "bold"
      ; Notty.A.italic, "italics"
      ; Notty.A.underline, "underscore"
      ; Notty.A.blink, "blink"
      ; Notty.A.reverse, "reverse"
      ]
      |> List.filter_map ~f:(fun (style, name) ->
        Option.some_if (Notty.A.Private.has_style attr style) name)
    in
    String.concat
      ~sep:","
      ([ "none"
       ; "fg=" ^ color (Notty.A.Private.fg_color attr)
       ; "bg=" ^ color (Notty.A.Private.bg_color attr)
       ]
       @ attributes)
    |> fun style -> "#[" ^ style ^ "]"
  ;;

  let rec render_operation buffer width = function
    | Notty.Operation.End -> width
    | Skip (columns, rest) ->
      Buffer.add_string buffer "#[default]";
      Buffer.add_string buffer (String.make columns ' ');
      render_operation buffer (width + columns) rest
    | Text (attr, text, rest) ->
      Buffer.add_string buffer (style attr);
      Buffer.add_string buffer (Notty.Text.to_string text |> escape_text);
      render_operation buffer (width + Notty.Text.width text) rest
  ;;

  let of_view view =
    let image = View.Private.notty_image view in
    let width = Notty.I.width image in
    let height = Notty.I.height image in
    match height with
    | 0 ->
      if width = 0
      then Ok ""
      else
        Ok
          ("#[push-default]#[default]"
           ^ String.make width ' '
           ^ "#[default]#[pop-default]")
    | 1 ->
      (match Notty.Operation.of_image (0, 0) (width, 1) image with
       | [ operation ] ->
         let buffer = Buffer.create 128 in
         Buffer.add_string buffer "#[push-default]";
         let rendered_width = render_operation buffer 0 operation in
         if rendered_width < width
         then (
           Buffer.add_string buffer "#[default]";
           Buffer.add_string buffer (String.make (width - rendered_width) ' '));
         Buffer.add_string buffer "#[default]#[pop-default]";
         Ok (Buffer.contents buffer)
       | operations ->
         Or_error.error_s
           [%message
             "Unexpected number of rows while rendering a one-row tmux status"
               (List.length operations : int)])
    | _ ->
      Or_error.error_s
        [%message
          "A tmux status view must contain at most one row" (width : int) (height : int)]
  ;;
end

module Serialized_status = struct
  type t =
    { status : string option
    ; title : string option
    }
  [@@deriving equal, sexp_of]
end

module Config = struct
  type t = { pane : string }

  let current_pane () =
    match Sys.getenv "TMUX", Sys.getenv "TMUX_PANE" with
    | Some _, Some pane when not (String.is_empty pane) -> Some { pane }
    | _ -> None
  ;;

  let enabled_by_environment () =
    Sys.getenv "BONSAI_TERM_TMUX_STATUS" |> Option.exists ~f:(String.equal "1")
  ;;

  let enabled_by_tmux_option () =
    match%map.Deferred
      Deferred.Or_error.try_with (fun () ->
        let%map.Deferred result =
          Process.run
            ~prog:"tmux"
            ~args:[ "show-option"; "-gqv"; "@bonsai_term_status_enabled" ]
            ()
        in
        match result with
        | Ok value -> String.equal (String.strip value) "1"
        | Error _ -> false)
    with
    | Ok return -> return
    | Error _ -> false
  ;;
end

let enabled graph =
  match Config.current_pane () with
  | None -> Bonsai.return false
  | Some _ ->
    let enabled_by_environment = Config.enabled_by_environment () in
    let enabled, set_enabled = Bonsai.state enabled_by_environment graph in
    if not enabled_by_environment
    then
      Bonsai.Edge.lifecycle
        ~on_activate:
          (let%arr set_enabled in
           let%bind.Effect enabled =
             Effect.of_deferred_thunk Config.enabled_by_tmux_option
           in
           set_enabled enabled)
        graph;
    enabled
;;

let run_commands commands =
  match commands with
  | [] -> Deferred.unit
  | commands ->
    let args = List.intersperse commands ~sep:[ ";" ] |> List.concat in
    let%map.Deferred (_ : unit Or_error.t) =
      Process.run_expect_no_stdout ~prog:"tmux" ~args ()
    in
    ()
;;

module Publisher = struct
  type t =
    { config : Config.t
    ; sequencer : unit Throttle.Sequencer.t
    }

  let option_names = [ "@bonsai_term_status_v1"; "@bonsai_term_title_v1" ]
  let set_option ~pane name value = [ "set-option"; "-pt"; pane; name; value ]
  let unset_option ~pane name = [ "set-option"; "-pu"; "-t"; pane; name ]

  let option_command ~pane name = function
    | Some value -> set_option ~pane name value
    | None -> unset_option ~pane name
  ;;

  let commands_for_values ~pane ~status ~title =
    [ option_command ~pane "@bonsai_term_status_v1" status
    ; option_command ~pane "@bonsai_term_title_v1" title
    ]
  ;;

  let run_commands t commands =
    Throttle.enqueue t.sequencer (fun () -> run_commands commands)
  ;;

  let clear_commands ~pane = List.map option_names ~f:(unset_option ~pane)
  let clear_deferred t = run_commands t (clear_commands ~pane:t.config.pane)
  let publishers_by_pane : t String.Table.t = String.Table.create ()

  let find_or_create (config : Config.t) =
    Hashtbl.find_or_add publishers_by_pane config.pane ~default:(fun () ->
      let t =
        { config; sequencer = Throttle.Sequencer.create ~continue_on_error:true () }
      in
      Shutdown.at_shutdown (fun () -> clear_deferred t);
      t)
  ;;

  let effect t commands = Effect.of_deferred_thunk (fun () -> run_commands t commands)

  let publish t ({ status; title } : Serialized_status.t) =
    commands_for_values ~pane:t.config.pane ~status ~title |> effect t
  ;;

  let clear t = clear_commands ~pane:t.config.pane |> effect t
end

let serialize_view = function
  | None -> Ok None
  | Some view -> Tmux_format.of_view view |> Or_error.map ~f:Option.some
;;

let serialize_title = function
  | None -> Ok None
  | Some title ->
    Tmux_format.of_view (View.text title)
    |> Or_error.map ~f:(fun title -> Option.some_if (not (String.is_empty title)) title)
;;

let component_with_publisher
  ?(title = Bonsai.return None)
  ~status
  ~enabled
  ~publish
  ~clear
  graph
  =
  let update_published_status = function
    | Ok status -> publish status
    | Error error ->
      let%bind.Effect () = clear () in
      Bonsai_term.Debug.log_s
        [%message "Unable to publish tmux status view" (error : Error.t)]
  in
  let serialized =
    match%sub enabled with
    | false -> Bonsai.return None
    | true ->
      let serialized =
        let%arr status and title in
        let open Or_error.Let_syntax in
        let%bind status = serialize_view status in
        let%map title = serialize_title title in
        { Serialized_status.status; title }
      in
      Bonsai.Edge.lifecycle
        ~on_activate:
          (let%arr serialized in
           update_published_status serialized)
        ~on_deactivate:(Bonsai.return (clear ()))
        graph;
      let%arr serialized in
      Some serialized
  in
  let on_change =
    let%arr () = Bonsai.return () in
    fun previous serialized ->
      match previous, serialized with
      | Some (Some _), Some serialized -> update_published_status serialized
      | _ -> Effect.Ignore
  in
  Bonsai.Edge.on_change'
    serialized
    ~trigger:`After_display
    ~equal:[%equal: Serialized_status.t Or_error.t option]
    ~callback:on_change
    graph
;;

let component ?title ?enabled:enabled_from_caller ~status graph =
  match Config.current_pane () with
  | None -> ()
  | Some config ->
    let publisher = lazy (Publisher.find_or_create config) in
    let enabled =
      match enabled_from_caller with
      | Some enabled -> enabled
      | None -> enabled graph
    in
    component_with_publisher
      ?title
      ~status
      ~enabled
      ~publish:(fun status -> Publisher.publish (Lazy.force publisher) status)
      ~clear:(fun () -> Publisher.clear (Lazy.force publisher))
      graph
;;

module For_testing = struct
  module Tmux_format = Tmux_format

  let component ?title ~status ~enabled ~on_publish ~on_clear graph =
    component_with_publisher
      ?title
      ~status
      ~enabled:(Bonsai.return enabled)
      ~publish:(fun ({ status; title } : Serialized_status.t) ->
        on_publish ~status ~title)
      ~clear:(fun () -> on_clear)
      graph
  ;;

  let commands_for_values = Publisher.commands_for_values
  let clear_commands = Publisher.clear_commands
  let serialize_title = serialize_title
end
