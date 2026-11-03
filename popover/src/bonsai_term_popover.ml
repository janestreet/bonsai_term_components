open! Core
open Bonsai_term
open Bonsai.Let_syntax
module Direction = Bonsai_term_toplayer.Direction
module Alignment = Bonsai_term_toplayer.Alignment

module Controls = struct
  type t =
    { is_open : bool Bonsai.t
    ; open_ : unit Effect.t Bonsai.t
    ; close : unit Effect.t Bonsai.t
    ; toggle : unit Effect.t Bonsai.t
    }

  let create (graph @ local) =
    let { Bonsai.Toggle.state = is_open; set_state; toggle } =
      Bonsai.toggle' ~default_model:false graph
    in
    let open_ =
      let%arr set_state in
      set_state true
    in
    let close =
      let%arr set_state in
      set_state false
    in
    { is_open; open_; close; toggle }
  ;;
end

let arrow_index ~anchor_center length =
  if length < 3 then None else Some (Int.clamp_exn anchor_center ~min:1 ~max:(length - 2))
;;

let add_arrow
  ~attrs
  { Bonsai_term_toplayer.Placement.direction; anchor }
  ~content_dimensions:{ Dimensions.width; height }
  =
  let overlay ~x ~y glyph =
    Bonsai_term_toplayer.Decoration.overlay ~x ~y (View.text ~attrs glyph)
  in
  let horizontal_arrow ~y glyph =
    match arrow_index ~anchor_center:(anchor.x + (anchor.width / 2)) width with
    | None -> Bonsai_term_toplayer.Decoration.none
    | Some x -> overlay ~x ~y glyph
  in
  let vertical_arrow ~x glyph =
    match arrow_index ~anchor_center:(anchor.y + (anchor.height / 2)) height with
    | None -> Bonsai_term_toplayer.Decoration.none
    | Some y -> overlay ~x ~y glyph
  in
  match direction with
  | Top -> horizontal_arrow ~y:(height - 1) "▼"
  | Bottom -> horizontal_arrow ~y:0 "▲"
  | Left -> vertical_arrow ~x:(width - 1) "▶"
  | Right -> vertical_arrow ~x:0 "◀"
;;

let surface ~surface_attrs content =
  Bonsai_term_border_box.view
    ~line_type:Round_corners
    ~left_padding:1
    ~right_padding:1
    ~attrs:surface_attrs
    content
;;

let with_default_colors surface_attrs (graph @ local) =
  let%arr surface_attrs
  and flavor = Bonsai_term_color_scheme.flavor graph in
  Attr.fg (Bonsai_term_color_scheme.color ~flavor Text)
  :: Attr.bg (Bonsai_term_color_scheme.color ~flavor Surface1)
  :: surface_attrs
;;

let attach
  ~surface_attrs
  ~direction
  ~alignment
  ~arrow
  ~backdrop
  ~wrap_content
  ~anchor
  ~content
  =
  let decorate =
    match arrow with
    | `Default -> Some (add_arrow ~attrs:surface_attrs)
    | `None -> None
  in
  Bonsai_term_toplayer.tag
    ~direction
    ~alignment
    ?decorate
    ?backdrop
    ~floating_content:(content |> surface ~surface_attrs |> wrap_content)
    anchor
;;

let always_open
  ?(surface_attrs = Bonsai.return [])
  ?(direction = Direction.Auto)
  ?(alignment = Alignment.Center)
  ?(arrow = `Default)
  ?(close_on_click_outside = Bonsai.return false)
  ?(wrap_surface = Bonsai.return Fn.id)
  ~on_dismiss
  ~anchor
  ~content
  (graph @ local)
  =
  let surface_attrs = with_default_colors surface_attrs graph in
  let content = content graph in
  let add_click_handler = Bonsai_term_click_handler.add_click_handler graph in
  let%arr anchor
  and content
  and surface_attrs
  and on_dismiss
  and add_click_handler
  and close_on_click_outside
  and wrap_surface in
  (* Put a click handler below [content] so that the popover consumes otherwise unhandled
     clicks without shadowing click handlers in [content]. *)
  let wrap_content floating =
    let floating = wrap_surface floating in
    let { Dimensions.width; height } = View.dimensions floating in
    View.zcat
      [ floating
      ; add_click_handler
          (View.transparent_rectangle ~width ~height)
          ~on_click:Effect.Ignore
      ]
  in
  let backdrop =
    match close_on_click_outside with
    | false -> None
    | true ->
      Some
        (fun ~dimensions:{ Dimensions.width; height } ->
          add_click_handler
            (View.transparent_rectangle ~width ~height)
            ~on_click:on_dismiss)
  in
  attach
    ~surface_attrs
    ~direction
    ~alignment
    ~arrow
    ~backdrop
    ~wrap_content
    ~anchor
    ~content
;;

let component
  ?surface_attrs
  ?direction
  ?alignment
  ?arrow
  ?close_on_click_outside
  ?wrap_surface
  ~controls
  ~anchor
  ~content
  (graph @ local)
  =
  let { Controls.is_open; close; _ } = controls in
  match%sub is_open with
  | false -> anchor
  | true ->
    always_open
      ?surface_attrs
      ?direction
      ?alignment
      ?arrow
      ?close_on_click_outside
      ?wrap_surface
      ~on_dismiss:close
      ~anchor
      ~content:(content ~close)
      graph
;;
