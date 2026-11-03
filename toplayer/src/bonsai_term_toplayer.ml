open! Core
open Bonsai_term
module Direction = Direction
module Alignment = Alignment

module Placement = struct
  type t =
    { direction : Direction.Resolved.t
    ; anchor : Region.t
    }
end

module Decoration = struct
  type t =
    | None
    | Overlay of
        { x : int
        ; y : int
        ; view : View.t
        }

  let none = None
  let overlay ~x ~y view = Overlay { x; y; view }

  let apply_exn t ~(within : Dimensions.t) ~content =
    match t with
    | None -> content
    | Overlay { x; y; view } ->
      let overlay = View.dimensions view in
      let fits =
        x >= 0
        && y >= 0
        && overlay.width <= within.width - x
        && overlay.height <= within.height - y
      in
      if not fits
      then
        Error.raise_s
          [%message
            "Toplayer decoration must fit within the floating content"
              (within : Dimensions.t)
              (x : int)
              (y : int)
              (overlay : Dimensions.t)];
      View.zcat [ View.pad ~l:x ~t:y view; content ]
  ;;
end

module Floating_entry = struct
  type t =
    { anchor_region : Region.t
    ; direction : Direction.t
    ; alignment : Alignment.t
    ; floating_content : View.t
    ; decorate : (Placement.t -> content_dimensions:Dimensions.t -> Decoration.t) option
    ; backdrop : (dimensions:Dimensions.t -> View.t) option
    }
end

let toplayer_tag : (unit, Floating_entry.t list) View.Tag.t =
  View.Tag.create
    (module Unit)
    ~transform_regions:(fun (entries : Floating_entry.t list) f ->
      List.map entries ~f:(fun entry ->
        { entry with anchor_region = f entry.anchor_region }))
    ~reduce:(fun a b -> b @ a)
;;

let tag
  ?(direction = Direction.Auto)
  ?(alignment = Alignment.Start)
  ?decorate
  ?backdrop
  ~floating_content
  view
  =
  View.Tag.mark view ~id:toplayer_tag ~key:() ~f:(fun anchor_region ->
    [ { Floating_entry.anchor_region
      ; direction
      ; alignment
      ; floating_content
      ; decorate
      ; backdrop
      }
    ])
;;

let has_main_axis_room
  ~(dimensions : Dimensions.t)
  ~(anchor : Region.t)
  ~(floating : Dimensions.t)
  (direction : Direction.Resolved.t)
  =
  match direction with
  | Right -> anchor.x + anchor.width + floating.width <= dimensions.width
  | Left -> anchor.x - floating.width >= 0
  | Bottom -> anchor.y + anchor.height + floating.height <= dimensions.height
  | Top -> anchor.y - floating.height >= 0
;;

let sides_to_try : Direction.t -> Direction.Resolved.t list = function
  | Prefer Right -> [ Right; Left; Bottom; Top ]
  | Prefer Left -> [ Left; Right; Bottom; Top ]
  | Prefer Bottom -> [ Bottom; Top; Right; Left ]
  | Prefer Top -> [ Top; Bottom; Right; Left ]
  | Auto -> [ Right; Left; Bottom; Top ]
  | Fixed direction -> [ direction ]
;;

let resolve_direction
  ~(dimensions : Dimensions.t)
  ~(anchor : Region.t)
  ~(floating : Dimensions.t)
  ~(direction : Direction.t)
  : Direction.Resolved.t
  =
  match direction with
  | Fixed direction -> direction
  | Auto | Prefer _ ->
    (match
       List.find
         (sides_to_try direction)
         ~f:(has_main_axis_room ~dimensions ~anchor ~floating)
     with
     | Some direction -> direction
     | None ->
       (* [Right] keeps the start visible when the content must be cropped. *)
       Right)
;;

let compute_position
  ~(dimensions : Dimensions.t)
  ~(anchor : Region.t)
  ~(floating : Dimensions.t)
  ~(direction : Direction.Resolved.t)
  ~(alignment : Alignment.t)
  =
  let clamp ~lo ~hi v = Int.max lo (Int.min hi v) in
  let aligned_offset ~anchor_start ~anchor_size ~floating_size ~screen_size =
    let unbounded =
      match alignment with
      | Start -> anchor_start
      | Center -> anchor_start + (anchor_size / 2) - (floating_size / 2)
      | End -> anchor_start + anchor_size - floating_size
    in
    clamp ~lo:0 ~hi:(Int.max 0 (screen_size - floating_size)) unbounded
  in
  match direction with
  | Right ->
    let x = anchor.x + anchor.width in
    let y =
      aligned_offset
        ~anchor_start:anchor.y
        ~anchor_size:anchor.height
        ~floating_size:floating.height
        ~screen_size:dimensions.height
    in
    ~x, ~y
  | Left ->
    let x = anchor.x - floating.width in
    let y =
      aligned_offset
        ~anchor_start:anchor.y
        ~anchor_size:anchor.height
        ~floating_size:floating.height
        ~screen_size:dimensions.height
    in
    ~x, ~y
  | Bottom ->
    let x =
      aligned_offset
        ~anchor_start:anchor.x
        ~anchor_size:anchor.width
        ~floating_size:floating.width
        ~screen_size:dimensions.width
    in
    let y = anchor.y + anchor.height in
    ~x, ~y
  | Top ->
    let x =
      aligned_offset
        ~anchor_start:anchor.x
        ~anchor_size:anchor.width
        ~floating_size:floating.width
        ~screen_size:dimensions.width
    in
    let y = anchor.y - floating.height in
    ~x, ~y
;;

let resolve_toplayer ~dimensions view =
  let rec resolve view =
    match View.Tag.find view ~id:toplayer_tag () with
    | None -> view
    | Some [] -> view
    | Some entries ->
      let base = View.Tag.remove_all view ~id:toplayer_tag in
      let floating_views =
        List.concat_map
          entries
          ~f:
            (fun
              { anchor_region
              ; direction
              ; alignment
              ; floating_content
              ; decorate
              ; backdrop
              }
            ->
            let floating = View.dimensions floating_content in
            let direction =
              resolve_direction ~dimensions ~anchor:anchor_region ~floating ~direction
            in
            let ~x, ~y =
              compute_position
                ~dimensions
                ~anchor:anchor_region
                ~floating
                ~direction
                ~alignment
            in
            let anchor =
              { anchor_region with x = anchor_region.x - x; y = anchor_region.y - y }
            in
            let content =
              match decorate with
              | None -> floating_content
              | Some decorate ->
                decorate { Placement.direction; anchor } ~content_dimensions:floating
                |> Decoration.apply_exn ~within:floating ~content:floating_content
            in
            let positioned = View.pad ~l:x ~t:y content in
            match backdrop with
            | None -> [ positioned ]
            | Some backdrop -> [ positioned; backdrop ~dimensions ])
      in
      let combined = View.zcat (floating_views @ [ base ]) in
      (* Recursively resolve in case floating content itself has toplayer tags *)
      resolve combined
  in
  let resolved = resolve view in
  (* Crop to the screen dimensions so nothing overflows *)
  let resolved_dims = View.dimensions resolved in
  let excess_width = Int.max 0 (resolved_dims.width - dimensions.width) in
  let excess_height = Int.max 0 (resolved_dims.height - dimensions.height) in
  match excess_width > 0 || excess_height > 0 with
  | true -> View.crop ~r:excess_width ~b:excess_height resolved
  | false -> resolved
;;
