open! Core
open Bonsai_term
open Bonsai.Let_syntax
open Event
module Line_type = Bonsai_term_border_box.Line_type
module Key = String

module Orientation = struct
  type t =
    | Horizontal
    | Vertical
  [@@deriving sexp, equal]
end

module Size = struct
  type t =
    | Cells of int
    | Weight of int
  [@@deriving sexp, equal]

  let normalize = function
    | Cells cells -> Cells (Int.max 0 cells)
    | Weight weight -> Weight (Int.max 1 weight)
  ;;
end

module Content = struct
  type t =
    dimensions:Dimensions.t Bonsai.t
    -> is_focused:bool Bonsai.t
    -> Bonsai.graph @ local
    -> (view:View.t * handler:(Event.t -> Captured_or_ignored.t Effect.t)) Bonsai.t
end

module Layout = struct
  type t =
    { key : Key.t
    ; size : Size.t
    ; resizable : bool
    ; kind : kind
    }

  and kind =
    | Tile of
        { content : context Bonsai.t -> Content.t
        ; focusable : bool
        }
    | Container of
        { orientation : Orientation.t
        ; children : t list
        }

  and context = { dimensions_of : Key.t -> Dimensions.t option }
end

module Context = struct
  type t = Layout.context = { dimensions_of : Key.t -> Dimensions.t option }
end

let tile_with_context
  ?(initial_size = Size.Weight 1)
  ?(focusable = true)
  ?(resizable = true)
  ~key
  content
  =
  { Layout.key
  ; size = Size.normalize initial_size
  ; resizable
  ; kind = Tile { content; focusable }
  }
;;

let tile ?initial_size ?focusable ?resizable ~key content =
  tile_with_context
    ?initial_size
    ?focusable
    ?resizable
    ~key
    (fun (_ : Context.t Bonsai.t) -> content)
;;

let container
  ?(initial_size = Size.Weight 1)
  ?(resizable = true)
  ~key
  ~orientation
  children
  =
  { Layout.key
  ; size = Size.normalize initial_size
  ; resizable
  ; kind = Container { orientation; children = Nonempty_list.to_list children }
  }
;;

let with_size (layout : Layout.t) size = { layout with size }

let rec find (layout : Layout.t) key =
  if Key.equal layout.key key
  then Some layout
  else (
    match layout.kind with
    | Tile _ -> None
    | Container { children; _ } -> List.find_map children ~f:(fun child -> find child key))
;;

let rec keys (layout : Layout.t) =
  let children =
    match layout.kind with
    | Tile _ -> []
    | Container { children; _ } -> List.concat_map children ~f:keys
  in
  layout.key :: children
;;

let rec tile_keys (layout : Layout.t) =
  match layout.kind with
  | Tile _ -> [ layout.key ]
  | Container { children; _ } -> List.concat_map children ~f:tile_keys
;;

let rec tile_contents (layout : Layout.t) =
  match layout.kind with
  | Tile { content; focusable } -> [ layout.key, content, focusable ]
  | Container { children; _ } -> List.concat_map children ~f:tile_contents
;;

let rec focusable_tile_keys (layout : Layout.t) =
  match layout.kind with
  | Tile { focusable; _ } -> if focusable then [ layout.key ] else []
  | Container { children; _ } -> List.concat_map children ~f:focusable_tile_keys
;;

let validate_exn layout =
  match List.find_a_dup (keys layout) ~compare:Key.compare with
  | None -> ()
  | Some key -> raise_s [%message "Duplicate key in tile layout" (key : Key.t)]
;;

module Focus = struct
  type t =
    { focused : Key.t option Bonsai.t
    ; set_focused : (Key.t option -> unit Effect.t) Bonsai.t
    }

  let create ?initial (graph @ local) : t =
    let focused, set_focused =
      Bonsai.state ~equal:(Option.equal Key.equal) initial graph
    in
    { focused; set_focused }
  ;;
end

let focused (focus : Focus.t) = focus.focused

module Focus_direction = struct
  type t =
    | Forward
    | Backward
end

module Actions = struct
  type t =
    { focus : Key.t option -> unit Effect.t
    ; move_focus : within:Key.t option -> Focus_direction.t -> unit Effect.t
    }
end

type t =
  { view : View.t
  ; handler : ?keyboard_fallback:Key.t -> Event.t -> Captured_or_ignored.t Effect.t
  ; actions : Actions.t
  }

module Rect = struct
  type t =
    { x : int
    ; y : int
    ; width : int
    ; height : int
    }

  let dimensions { width; height; _ } = { Dimensions.width; height }

  let contains t ({ Position.x; y } : Position.t) =
    t.width > 0
    && t.height > 0
    && x >= t.x
    && x < t.x + t.width
    && y >= t.y
    && y < t.y + t.height
  ;;
end

module Geometry = struct
  module Cell = struct
    module T = struct
      type t = int * int [@@deriving compare, sexp_of]
    end

    include T
    include Comparator.Make (T)
  end

  module Divider = struct
    type t =
      { rect : Rect.t
      ; container_key : Key.t
      ; index : int
      ; before_key : Key.t
      ; after_key : Key.t
      ; orientation : Orientation.t
      ; resizable : bool
      ; before_size : int
      ; after_size : int
      ; sibling_allocations : (key:Key.t * size:Size.t * allocated_size:int) list
      }

    let cells (divider : t) =
      let { Rect.x; y; width; height } = divider.rect in
      List.init width ~f:(fun dx -> List.init height ~f:(fun dy -> x + dx, y + dy))
      |> List.concat
    ;;

    (* Check if [other] is perpendicular to [divider] and adjacent to [position].

       For example, if [divider] is a vertical divider containing a junction at position
       [b], as in the diagram below:

       {v
        a |
        b ├ - d
        c |
       v}

       [is_perpendicular_neighbor_at] would return true for the divider [other] containing
       position [d], which represents [b]'s right arm. *)
    let is_perpendicular_neighbor_at
      (divider : t)
      (other : t)
      ({ Position.x; y } : Position.t)
      =
      if Orientation.equal divider.orientation other.orientation
      then false
      else (
        let adjacent_positions =
          match divider.orientation with
          | Orientation.Horizontal ->
            [ { Position.x = x - 1; y }; { Position.x = x + 1; y } ]
          | Vertical -> [ { Position.x; y = y - 1 }; { Position.x; y = y + 1 } ]
        in
        List.exists adjacent_positions ~f:(Rect.contains other.rect))
    ;;

    (* A divider in a [Horizontal] container is a vertical line, and vice versa. Where a
       divider cell touches a perpendicular divider, extend its arms so the meeting point
       renders as a junction like [├] or [┼]. *)
    let render ~attrs ~line_type ~vertical_line_cells ~horizontal_line_cells divider =
      let glyph_at x y =
        let up, down, left, right =
          match divider.orientation with
          | Orientation.Horizontal ->
            let left = Set.mem horizontal_line_cells (x - 1, y) in
            let right = Set.mem horizontal_line_cells (x + 1, y) in
            true, true, left, right
          | Vertical ->
            let up = Set.mem vertical_line_cells (x, y - 1) in
            let down = Set.mem vertical_line_cells (x, y + 1) in
            up, down, true, true
        in
        Line_type.connector line_type ~up ~down ~left ~right |> Option.value ~default:" "
      in
      let { Rect.x; y; width; height } = divider.rect in
      match divider.orientation with
      | Orientation.Horizontal ->
        View.vcat (List.init height ~f:(fun dy -> View.text ~attrs (glyph_at x (y + dy))))
      | Vertical ->
        View.text
          ~attrs
          (String.concat (List.init width ~f:(fun dx -> glyph_at (x + dx) y)))
    ;;
  end

  type t =
    { rects_by_key : Rect.t Key.Map.t
    ; dividers : Divider.t list
    }
end

let crop_to_dimensions ({ Dimensions.width; height } : Dimensions.t) view =
  let right = Int.max 0 (View.width view - width) in
  let bottom = Int.max 0 (View.height view - height) in
  View.crop ~r:right ~b:bottom view
;;

let fit_to_dimensions dimensions view =
  if dimensions.Dimensions.width <= 0 || dimensions.height <= 0
  then View.none
  else
    View.zcat
      [ crop_to_dimensions dimensions view
      ; View.transparent_rectangle ~width:dimensions.width ~height:dimensions.height
      ]
;;

let allocate_sizes ~available specs =
  let available = Int.max 0 available in
  let cells_total =
    List.fold specs ~init:0 ~f:(fun total -> function
      | Size.Cells cells -> total + Int.min cells (available - total)
      | Weight _ -> total)
  in
  let weight_total =
    List.sum (module Float) specs ~f:(function
      | Size.Cells _ -> 0.
      | Weight weight -> Float.of_int weight)
  in
  let weighted_available = Int.max 0 (available - cells_total) in
  let _, weighted_requests =
    List.fold_map
      specs
      ~init:(weighted_available, weight_total)
      ~f:(fun (space, weight_left) -> function
      | Size.Cells cells -> (space, weight_left), cells
      | Weight weight ->
        let weight = Float.of_int weight in
        let requested =
          if Float.equal weight_left 0.
          then 0
          else
            Float.(of_int space * weight / weight_left)
            |> Float.iround_down_exn
            |> Int.min space
        in
        (space - requested, weight_left -. weight), requested)
  in
  let _, allocated =
    List.fold_map weighted_requests ~init:available ~f:(fun remaining requested ->
      let allocated = Int.min remaining requested in
      remaining - allocated, allocated)
  in
  allocated
;;

let compute_geometry ~(dimensions : Dimensions.t) layout =
  let rects_by_key = ref Key.Map.empty in
  let dividers = ref [] in
  let rec loop (layout : Layout.t) (rect : Rect.t) =
    rects_by_key := Map.set !rects_by_key ~key:layout.key ~data:rect;
    match layout.kind with
    | Tile _ -> ()
    | Container { orientation; children } ->
      let axis_length =
        match orientation with
        | Orientation.Horizontal -> rect.width
        | Vertical -> rect.height
      in
      let divider_thickness = if axis_length >= List.length children - 1 then 1 else 0 in
      let available = axis_length - (divider_thickness * (List.length children - 1)) in
      let allocated_sizes =
        allocate_sizes ~available (List.map children ~f:(fun child -> child.size))
      in
      let sibling_allocations =
        List.map2_exn children allocated_sizes ~f:(fun child allocated_size ->
          ~key:child.key, ~size:child.size, ~allocated_size)
      in
      let (_ : int) =
        List.foldi children ~init:0 ~f:(fun index offset child ->
          let size = List.nth_exn allocated_sizes index in
          let child_rect =
            match orientation with
            | Orientation.Horizontal ->
              { Rect.x = rect.x + offset; y = rect.y; width = size; height = rect.height }
            | Vertical ->
              { Rect.x = rect.x; y = rect.y + offset; width = rect.width; height = size }
          in
          loop child child_rect;
          if index < List.length children - 1
          then (
            let next_size = List.nth_exn allocated_sizes (index + 1) in
            let next_child = List.nth_exn children (index + 1) in
            let divider_rect =
              match orientation with
              | Orientation.Horizontal ->
                { Rect.x = child_rect.x + child_rect.width
                ; y = rect.y
                ; width = divider_thickness
                ; height = rect.height
                }
              | Vertical ->
                { Rect.x = rect.x
                ; y = child_rect.y + child_rect.height
                ; width = rect.width
                ; height = divider_thickness
                }
            in
            dividers
            := { Geometry.Divider.rect = divider_rect
               ; container_key = layout.key
               ; index
               ; before_key = child.key
               ; after_key = next_child.key
               ; orientation
               ; resizable = child.resizable && next_child.resizable
               ; before_size = size
               ; after_size = next_size
               ; sibling_allocations
               }
               :: !dividers);
          offset + size + divider_thickness)
      in
      ()
  in
  let root_rect =
    { Rect.x = 0; y = 0; width = dimensions.width; height = dimensions.height }
  in
  loop layout root_rect;
  { Geometry.rects_by_key = !rects_by_key; dividers = List.rev !dividers }
;;

let coordinate orientation ({ Position.x; y } : Position.t) =
  match orientation with
  | Orientation.Horizontal -> x
  | Vertical -> y
;;

let size_after_resize original size =
  match original with
  | Size.Cells _ -> Size.Cells size
  | Weight _ -> Weight (Int.max 1 size)
;;

let resize_container layout ~container_key ~sizes =
  let rec loop (layout : Layout.t) =
    if Key.equal layout.key container_key
    then (
      match layout.kind with
      | Tile _ -> layout
      | Container container ->
        let children =
          List.map container.children ~f:(fun child ->
            Map.find sizes child.key
            |> Option.value_map ~default:child ~f:(with_size child))
        in
        { layout with kind = Container { container with children } })
    else (
      match layout.kind with
      | Tile _ -> layout
      | Container container ->
        { layout with
          kind =
            Container { container with children = List.map container.children ~f:loop }
        })
  in
  loop layout
;;

module Resize = struct
  type t =
    { root_key : Key.t
    ; dimensions : Dimensions.t
    ; divider : Geometry.Divider.t
    ; start_coordinate : int
    }
end

module Action = struct
  type t =
    | Resize of
        { resizes : Resize.t Nonempty_list.t
        ; position : Position.t
        }
end

let apply_resize layout resizing ~position =
  let divider = resizing.Resize.divider in
  let delta = coordinate divider.orientation position - resizing.start_coordinate in
  let total = divider.before_size + divider.after_size in
  let before = Int.min total (Int.max 0 (divider.before_size + delta)) in
  let after = total - before in
  if Int.equal before divider.before_size && Int.equal after divider.after_size
  then layout
  else (
    let sizes =
      List.map divider.sibling_allocations ~f:(fun (~key, ~size, ~allocated_size) ->
        let is_before = Key.equal key divider.before_key in
        let is_after = Key.equal key divider.after_key in
        let allocated_size =
          if is_before then before else if is_after then after else allocated_size
        in
        let size =
          match size with
          | Size.Weight _ -> size_after_resize size allocated_size
          | Cells _ when is_before || is_after -> size_after_resize size allocated_size
          | Cells _ -> size
        in
        key, size)
      |> Key.Map.of_alist_exn
    in
    resize_container layout ~container_key:divider.container_key ~sizes)
;;

let apply_resizes layout resizes ~position =
  List.fold (Nonempty_list.to_list resizes) ~init:layout ~f:(fun layout resizing ->
    apply_resize layout resizing ~position)
;;

let translate_mouse_event (event : Event.t) ~(rect : Rect.t) =
  match event with
  | Mouse { kind; position; mods } ->
    Mouse
      { kind
      ; position = { Position.x = position.x - rect.x; y = position.y - rect.y }
      ; mods
      }
  | Key_press _ | Paste _ -> event
;;

let component
  ?focus
  ?root
  ?(divider_attrs = Bonsai.return [])
  ?(line_type = Line_type.Thin)
  ~dimensions
  ~layout
  (graph @ local)
  =
  validate_exn layout;
  let root = Option.value root ~default:(Bonsai.return layout.key) in
  let { Focus.focused; set_focused } =
    match focus with
    | Some (`Handle handle) -> handle
    | Some (`Initial key) -> Focus.create ~initial:key graph
    | None -> Focus.create graph
  in
  let tile_contents = tile_contents layout in
  let all_keys = Key.Set.of_list (keys layout) in
  let all_focusable_tile_keys = focusable_tile_keys layout in
  let active_resizes = ref None in
  let layout_state, inject =
    Bonsai.actor
      ~default_model:layout
      ~recv:(fun _ctx layout (Action.Resize { resizes; position }) ->
        apply_resizes layout resizes ~position, ())
      graph
  in
  let active_layout =
    let%arr layout_state and root in
    match find layout_state root with
    | Some root -> root
    | None ->
      raise_s [%message "Tile-layout root is not part of the layout" (root : Key.t)]
  in
  let geometry =
    let%arr dimensions and active_layout in
    compute_geometry ~dimensions active_layout
  in
  let focused_key =
    let%arr focused and active_layout in
    let focusable_tile_keys = focusable_tile_keys active_layout in
    Option.filter focused ~f:(fun key ->
      List.mem focusable_tile_keys key ~equal:Key.equal)
  in
  let actions =
    let%arr focused and layout_state and set_focused in
    let focus = function
      | None -> set_focused None
      | Some key when List.mem all_focusable_tile_keys key ~equal:Key.equal ->
        set_focused (Some key)
      | Some _ -> Effect.Ignore
    in
    let move_focus ~within direction =
      let candidates =
        match within with
        | None -> all_focusable_tile_keys
        | Some within ->
          (match find layout_state within with
           | None -> []
           | Some layout ->
             let descendants = Key.Set.of_list (tile_keys layout) in
             List.filter all_focusable_tile_keys ~f:(Set.mem descendants))
      in
      match candidates with
      | [] -> Effect.Ignore
      | _ ->
        let target =
          match
            List.findi candidates ~f:(fun _ key ->
              Option.equal Key.equal focused (Some key))
          with
          | None ->
            (match direction with
             | Focus_direction.Forward -> List.hd_exn candidates
             | Backward -> List.last_exn candidates)
          | Some (index, _) ->
            let length = List.length candidates in
            let index =
              match direction with
              | Focus_direction.Forward -> (index + 1) % length
              | Backward -> (index - 1 + length) % length
            in
            List.nth_exn candidates index
        in
        set_focused (Some target)
    in
    { Actions.focus; move_focus }
  in
  let context =
    let%arr geometry in
    { Context.dimensions_of =
        (fun key ->
          match Map.find geometry.Geometry.rects_by_key key with
          | Some rect -> Some (Rect.dimensions rect)
          | None when Set.mem all_keys key ->
            (* The node might be part of the layout but not in the visible subtree *)
            Some { Dimensions.width = 0; height = 0 }
          | None -> None)
    }
  in
  let content_outputs =
    List.map tile_contents ~f:(fun (key, content, _focusable) ->
      let content_dimensions =
        let%arr geometry in
        match Map.find geometry.Geometry.rects_by_key key with
        | Some rect -> Rect.dimensions rect
        | None -> { Dimensions.width = 0; height = 0 }
      in
      let is_focused =
        let%arr focused_key in
        Option.equal Key.equal focused_key (Some key)
      in
      let output = content context ~dimensions:content_dimensions ~is_focused graph in
      let%arr output in
      key, output)
    |> Bonsai.all
  in
  let render_layout geometry outputs ~divider_attrs layout =
    let divider_by_key container_key index =
      List.find geometry.Geometry.dividers ~f:(fun item ->
        Key.equal item.container_key container_key && item.index = index)
    in
    let cells_of_orientation orientation =
      List.filter geometry.Geometry.dividers ~f:(fun divider ->
        Orientation.equal divider.orientation orientation)
      |> List.concat_map ~f:Geometry.Divider.cells
      |> Set.of_list (module Geometry.Cell)
    in
    let vertical_line_cells = cells_of_orientation Horizontal in
    let horizontal_line_cells = cells_of_orientation Vertical in
    let rec render (layout : Layout.t) =
      let rect = Map.find_exn geometry.Geometry.rects_by_key layout.key in
      match layout.kind with
      | Tile _ ->
        let ~view, ~handler:_ = Map.find_exn outputs layout.key in
        fit_to_dimensions (Rect.dimensions rect) view
      | Container { orientation; children } ->
        let parts =
          List.concat_mapi children ~f:(fun index child ->
            let child = render child in
            match divider_by_key layout.key index with
            | None -> [ child ]
            | Some divider ->
              let divider =
                Geometry.Divider.render
                  ~attrs:divider_attrs
                  ~line_type
                  ~vertical_line_cells
                  ~horizontal_line_cells
                  divider
                |> fit_to_dimensions (Rect.dimensions divider.rect)
              in
              [ child; divider ])
        in
        (match orientation with
         | Orientation.Horizontal -> View.hcat parts
         | Vertical -> View.vcat parts)
        |> fit_to_dimensions (Rect.dimensions rect)
    in
    render layout
  in
  let output =
    let%arr active_layout
    and dimensions
    and divider_attrs
    and focused_key
    and geometry
    and inject
    and set_focused
    and actions
    and content_outputs in
    let all_tile_keys = tile_keys active_layout in
    let focusable_keys = Key.Set.of_list (focusable_tile_keys active_layout) in
    let outputs = Key.Map.of_alist_exn content_outputs in
    let view = render_layout geometry outputs ~divider_attrs active_layout in
    let handle_tile key event =
      let ~view:_, ~handler = Map.find_exn outputs key in
      match event with
      | Key_press _ | Paste _ -> handler event
      | Mouse _ ->
        let rect = Map.find_exn geometry.Geometry.rects_by_key key in
        handler (translate_mouse_event event ~rect)
    in
    let tile_at position =
      List.find all_tile_keys ~f:(fun key ->
        Rect.contains (Map.find_exn geometry.rects_by_key key) position)
    in
    let route_mouse event ~kind ~position =
      match tile_at position with
      | None -> Captured_or_ignored.ignore
      | Some key ->
        (match kind with
         | Left | Middle | Right ->
           if Set.mem focusable_keys key
           then (
             let%bind.Effect () = set_focused (Some key) in
             let%map.Effect result = handle_tile key event in
             Captured_or_ignored.any
               (Nonempty_list.create (Captured_or_ignored.captured ()) [ result ]))
           else handle_tile key event
         | Scroll _ | Hover | Drag | Release -> handle_tile key event)
    in
    let dividers_at position =
      let divider_at_position =
        List.find geometry.dividers ~f:(fun divider ->
          divider.Geometry.Divider.resizable && Rect.contains divider.rect position)
      in
      match divider_at_position with
      | None -> []
      | Some divider ->
        (* If [position] is at a junction (e.g., [├]), we should also support resizing on
           the perpendicular axis, so find the perpendicular dividers that represent the
           junction's arms. *)
        let perpendicular_neighbors =
          List.filter geometry.dividers ~f:(fun other ->
            other.Geometry.Divider.resizable
            && Geometry.Divider.is_perpendicular_neighbor_at divider other position)
        in
        divider :: perpendicular_neighbors
    in
    let finish_resizes resizes position =
      let%map.Effect () = inject (Action.Resize { resizes; position }) in
      Captured_or_ignored.captured ()
    in
    let resizes_are_active resizes =
      List.for_all (Nonempty_list.to_list resizes) ~f:(fun resizing ->
        let resizing_active_layout =
          Key.equal resizing.Resize.root_key active_layout.key
        in
        let dimensions_are_unchanged = Dimensions.equal resizing.dimensions dimensions in
        resizing_active_layout && dimensions_are_unchanged)
    in
    let handler ?keyboard_fallback (event : Event.t) =
      let handle_keyboard_fallback () =
        match keyboard_fallback with
        | Some fallback when Map.mem outputs fallback -> handle_tile fallback event
        | None | Some _ -> Captured_or_ignored.ignore
      in
      match event with
      | Mouse { kind = Left; position; _ } ->
        (match dividers_at position with
         | divider :: dividers ->
           let resize divider =
             { Resize.root_key = active_layout.key
             ; dimensions
             ; divider
             ; start_coordinate = coordinate divider.orientation position
             }
           in
           active_resizes
           := Some (Nonempty_list.create (resize divider) (List.map dividers ~f:resize));
           Captured_or_ignored.capture Effect.Ignore
         | [] -> route_mouse event ~kind:Left ~position)
      | Mouse { kind = Drag; position; _ } ->
        (match !active_resizes with
         | None -> route_mouse event ~kind:Drag ~position
         | Some resizes when resizes_are_active resizes ->
           Captured_or_ignored.capture (inject (Action.Resize { resizes; position }))
         | Some _ ->
           active_resizes := None;
           route_mouse event ~kind:Drag ~position)
      | Mouse { kind = Release; position; _ } ->
        (match !active_resizes with
         | None -> route_mouse event ~kind:Release ~position
         | Some resizes when resizes_are_active resizes ->
           active_resizes := None;
           finish_resizes resizes position
         | Some _ ->
           active_resizes := None;
           route_mouse event ~kind:Release ~position)
      | Mouse { kind; position; _ } -> route_mouse event ~kind ~position
      | Key_press _ | Paste _ ->
        (match focused_key with
         | None -> handle_keyboard_fallback ()
         | Some focused ->
           let focused_result = handle_tile focused event in
           (match keyboard_fallback with
            | Some fallback when not (Key.equal fallback focused) ->
              let%bind.Captured_or_ignored () = focused_result in
              handle_keyboard_fallback ()
            | None | Some _ -> focused_result))
    in
    { view; handler; actions }
  in
  output
;;
