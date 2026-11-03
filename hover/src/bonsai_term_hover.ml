open! Core
open Bonsai_term
open Bonsai.Let_syntax

(* [Context] and [Identity] are shared with [Bonsai_term_click_handler]; both libraries
   want the same "opaque ['id] wrapper" and the same relative-position record. *)
module Context = Bonsai_term_click_handler.Context
module Identity = Bonsai_term_click_handler.Private.Identity

module Region_with_handler = struct
  type t =
    { region : Region.t
    ; on_enter : Context.t -> unit Effect.t
    ; on_leave : unit Effect.t
    ; path : Bonsai.Path.t
    ; identity : Identity.t
    }
end

let create_tag
  (type item comparator_witness)
  (m :
    (module Comparator.S
       with type t = item
        and type comparator_witness = comparator_witness))
  =
  View.Tag.create
    m
    ~transform_regions:(fun (regions_with_handlers : Region_with_handler.t list) f ->
      let%map.List ({ region; _ } as region_with_handlers) = regions_with_handlers in
      let region = f region in
      { region_with_handlers with region })
    ~reduce:(fun (a : Region_with_handler.t list) b -> b @ a)
;;

(* A single tag is enough: hover handlers are all collected into one list and we look up
   by position, matching click_handler's structure. *)
let hover_tag : (unit, Region_with_handler.t list) View.Tag.t = create_tag (module Unit)

let find_region_that_contains_position view position =
  match View.Tag.find view ~id:hover_tag () with
  | None -> None
  | Some regions_with_handlers ->
    (* Paint order: the head of the list was painted last (see [reduce] above), so it is
       on top. When regions overlap, the topmost wins. *)
    List.find regions_with_handlers ~f:(fun region_with_handler ->
      Region.contains region_with_handler.region position)
;;

module With_id = struct
  module type S = sig
    type t [@@deriving equal]
  end

  let generic_hover_handler (type id) (module Id : S with type t = id) (local_ graph) =
    let path = Bonsai.path graph in
    let identity_maker = Identity.Maker.create ~equal:Id.equal in
    let%arr path in
    fun ~(id : id) ~on_enter ~on_leave view ->
      let identity = Identity.Maker.make identity_maker id in
      View.Tag.mark view ~id:hover_tag ~key:() ~f:(fun region ->
        [ { Region_with_handler.on_enter; on_leave; region; path; identity } ])
  ;;

  let add_hover_handler_with_context id_module (local_ graph) =
    let%arr handler = generic_hover_handler id_module graph in
    fun id view ~on_enter ~on_leave -> handler ~id ~on_enter ~on_leave view
  ;;

  let add_hover_handler id_module (local_ graph) =
    let%arr handler = generic_hover_handler id_module graph in
    fun id view ~on_enter ~on_leave ->
      handler ~id ~on_enter:(fun (_ : Context.t) -> on_enter) ~on_leave view
  ;;

  let on_hover (type id) (module Id : S with type t = id) (local_ graph) =
    let hovered, set_hovered = Bonsai.state None graph in
    let add = add_hover_handler (module Id) graph in
    let is_hovered =
      let%arr hovered in
      fun id ->
        match hovered with
        | None -> false
        | Some h -> Id.equal h id
    in
    let wrap =
      let%arr add and set_hovered in
      fun id view ->
        add id view ~on_enter:(set_hovered (Some id)) ~on_leave:(set_hovered None)
    in
    ~is_hovered, ~wrap
  ;;
end

let add_hover_handler_with_context (local_ graph) =
  let path = Bonsai.path graph in
  let identity_maker = Identity.Maker.create ~equal:[%equal: unit] in
  let%arr path in
  fun view ~on_enter ~on_leave ->
    let identity = Identity.Maker.make identity_maker () in
    View.Tag.mark view ~id:hover_tag ~key:() ~f:(fun region ->
      [ { Region_with_handler.on_enter; on_leave; region; path; identity } ])
;;

let add_hover_handler (local_ graph) =
  let add = add_hover_handler_with_context graph in
  let%arr add in
  fun view ~on_enter ~on_leave ->
    add view ~on_enter:(fun (_ : Context.t) -> on_enter) ~on_leave
;;

let on_hover (local_ graph) =
  let is_hovered, set_is_hovered = Bonsai.state false graph in
  let add = add_hover_handler graph in
  let wrap =
    let%arr add and set_is_hovered in
    fun view -> add view ~on_enter:(set_is_hovered true) ~on_leave:(set_is_hovered false)
  in
  ~is_hovered, ~wrap
;;

module State_machine = struct
  module Model = struct
    type t = { hovered : Region_with_handler.t option }

    let default = { hovered = None }
  end

  module Action = struct
    type t = Hover of { position : Position.t }
  end

  (* Two [Region_with_handler.t] values are "the same element" iff they have the same
     region, same bonsai path (i.e. were produced by the same call site), and same
     identity. Comparing on region+path+identity means:

     - For [add_hover_handler] (flat): two views tagged via the same call site share a
       unit identity, so region is what distinguishes them.
     - For [With_id]: two elements with different ids have different identities, so they
       are correctly distinguished regardless of region.

     As in click handler, this does mean a flat-tagged view that moves across the screen
     will look like a "different element" to the state machine. Use [With_id] for movable
     elements. *)
  let same_element (a : Region_with_handler.t) (b : Region_with_handler.t) =
    [%equal: Region.t * Bonsai.Path.t] (a.region, a.path) (b.region, b.path)
    && Identity.same a.identity b.identity
  ;;

  let apply_action
    ctx
    (input : View.t Bonsai.Computation_status.t)
    (model : Model.t)
    (action : Action.t)
    =
    let schedule = Bonsai.Apply_action_context.schedule_event ctx in
    match action with
    | Hover { position = absolute_position } ->
      (match input with
       | Inactive ->
         (* The graph isn't active; don't change anything. This matches what the click
            handler does for the same situation. *)
         model, ()
       | Active view ->
         let next = find_region_that_contains_position view absolute_position in
         (match model.hovered, next with
          | None, None -> model, ()
          | Some prev, None ->
            schedule prev.on_leave;
            { hovered = None }, ()
          | None, Some cur ->
            let relative_position =
              { Position.x = absolute_position.x - cur.region.x
              ; y = absolute_position.y - cur.region.y
              }
            in
            schedule (cur.on_enter { Context.relative_position; absolute_position });
            { hovered = Some cur }, ()
          | Some prev, Some cur when same_element prev cur ->
            (* Still on the same element; nothing to do. *)
            model, ()
          | Some prev, Some cur ->
            schedule prev.on_leave;
            let relative_position =
              { Position.x = absolute_position.x - cur.region.x
              ; y = absolute_position.y - cur.region.y
              }
            in
            schedule (cur.on_enter { Context.relative_position; absolute_position });
            { hovered = Some cur }, ()))
  ;;

  let component (view : View.t Bonsai.t) (local_ graph) =
    let _model, inject =
      Bonsai.actor_with_input ~default_model:Model.default ~recv:apply_action view graph
    in
    inject
  ;;
end

let handler ~view ~handler:default_handler (local_ graph) =
  let inject = State_machine.component view graph in
  let%arr default_handler and inject in
  fun (event : Event.t) ->
    match event with
    | Mouse { kind = Hover; position; mods = _ } ->
      (* Consume hover events here so the rest of the app doesn't also see them. Most
         app-level handlers don't match on [kind = Hover], and if the user wants to
         observe hover positions directly, they can use [add_hover_handler] or [on_hover]. *)
      inject (Hover { position })
    | Mouse { kind = Left | Middle | Right | Scroll _ | Drag | Release; _ }
    | Key_press _ | Paste _ -> default_handler event
;;
