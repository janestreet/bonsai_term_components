open! Core
open Bonsai_term
open Bonsai.Let_syntax
module Direction = Bonsai_term_toplayer.Direction
module Alignment = Bonsai_term_toplayer.Alignment

module Behavior = struct
  type t =
    [ `Interactive
    | `Non_interactive
    | `Always_show
    ]
end

module Visibility = struct
  (* [epoch] invalidates pending timers when hover state changes. *)

  module Model = struct
    type t =
      { is_open : bool
      ; epoch : int
      }
    [@@deriving equal, sexp_of]

    let default = { is_open = false; epoch = 0 }
  end

  module Action = struct
    type t =
      | Hover_changed of bool
      | Timer_elapsed of
          { epoch : int
          ; is_hovered : bool
          }
    [@@deriving sexp_of]
  end

  let apply_action ~show_delay ~hide_grace_period context (model : Model.t) action =
    match (action : Action.t) with
    | Hover_changed is_hovered ->
      let epoch = model.epoch + 1 in
      let delay = if is_hovered then show_delay else hide_grace_period in
      let sleep =
        if Time_ns.Span.is_positive delay
        then
          Bonsai.Time_source.sleep (Bonsai.Apply_action_context.time_source context) delay
        else Effect.return ()
      in
      Bonsai.Apply_action_context.schedule_event
        context
        (let%bind.Effect () = sleep in
         Bonsai.Apply_action_context.inject
           context
           (Action.Timer_elapsed { epoch; is_hovered }));
      { model with epoch }
    | Timer_elapsed { epoch; is_hovered } ->
      if epoch = model.epoch then { model with is_open = is_hovered } else model
  ;;

  type t =
    { is_open : bool Bonsai.t
    ; wrap_anchor : (View.t -> View.t) Bonsai.t
    ; wrap_tooltip : (View.t -> View.t) Bonsai.t
    }

  let component ~behavior ~show_delay ~hide_grace_period (graph @ local) =
    let ~is_hovered:anchor_is_hovered, ~wrap:wrap_anchor =
      Bonsai_term_hover.on_hover graph
    in
    let ~is_hovered:tooltip_is_hovered, ~wrap:wrap_tooltip, ~hide_grace_period =
      match behavior with
      | `Non_interactive ->
        ( ~is_hovered:(Bonsai.return false)
        , ~wrap:(Bonsai.return Fn.id)
        , ~hide_grace_period:Time_ns.Span.zero )
      | `Interactive ->
        let ~is_hovered, ~wrap = Bonsai_term_hover.on_hover graph in
        ~is_hovered, ~wrap, ~hide_grace_period
    in
    let model, inject =
      Bonsai.state_machine
        graph
        ~equal:[%equal: Model.t]
        ~sexp_of_model:[%sexp_of: Model.t]
        ~sexp_of_action:[%sexp_of: Action.t]
        ~default_model:Model.default
        ~apply_action:(apply_action ~show_delay ~hide_grace_period)
    in
    let is_hovered =
      let%arr anchor_is_hovered and tooltip_is_hovered in
      anchor_is_hovered || tooltip_is_hovered
    in
    Bonsai.Edge.on_change
      is_hovered
      ~equal:Bool.equal
      ~callback:
        (let%arr inject in
         fun is_hovered -> inject (Hover_changed is_hovered))
      graph;
    let is_open =
      let%arr { Model.is_open; epoch = _ } = model in
      is_open
    in
    { is_open; wrap_anchor; wrap_tooltip }
  ;;
end

let arrow_index ~anchor_center length =
  if length < 3 then None else Some (Int.clamp_exn anchor_center ~min:1 ~max:(length - 2))
;;

(* [surface_attrs] styles things the tooltip draws itself, like border, padding,
   background behind the content, and arrow. The [View.t] the caller passes in is left
   exactly as-is. *)
let surface ~surface_attrs content =
  Bonsai_term_border_box.view
    ~line_type:Round_corners
    ~left_padding:1
    ~right_padding:1
    ~attrs:surface_attrs
    content
;;

let attach ~surface_attrs ~direction ~alignment ~arrow ~wrap_tooltip ~anchor ~tooltip =
  let add_arrow
    { Bonsai_term_toplayer.Placement.direction; anchor }
    ~content_dimensions:{ Dimensions.width; height }
    =
    let overlay ~x ~y glyph =
      Bonsai_term_toplayer.Decoration.overlay ~x ~y (View.text ~attrs:surface_attrs glyph)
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
  in
  let decorate =
    match arrow with
    | `Default -> Some add_arrow
    | `None -> None
  in
  Bonsai_term_toplayer.tag
    ~direction
    ~alignment
    ?decorate
    ~floating_content:(tooltip |> surface ~surface_attrs |> wrap_tooltip)
    anchor
;;

let with_default_colors surface_attrs (graph @ local) =
  let%arr surface_attrs
  and flavor = Bonsai_term_color_scheme.flavor graph in
  Attr.fg (Bonsai_term_color_scheme.color ~flavor Text)
  :: Attr.bg (Bonsai_term_color_scheme.color ~flavor Surface1)
  :: surface_attrs
;;

let component_impl
  ?(direction = Direction.Auto)
  ?(alignment = Alignment.Center)
  ?(behavior = `Non_interactive)
  ?(arrow = `Default)
  ?(show_delay = Time_ns.Span.of_ms 150.)
  ?(hide_grace_period = Time_ns.Span.of_ms 100.)
  ~surface_attrs
  ~anchor
  ~tooltip
  (graph @ local)
  =
  match behavior with
  | `Always_show ->
    let%arr surface_attrs and anchor and tooltip in
    attach
      ~surface_attrs
      ~direction
      ~alignment
      ~arrow
      ~wrap_tooltip:Fn.id
      ~anchor
      ~tooltip
  | (`Interactive | `Non_interactive) as behavior ->
    let { Visibility.is_open; wrap_anchor; wrap_tooltip } =
      Visibility.component ~behavior ~show_delay ~hide_grace_period graph
    in
    let%arr surface_attrs
    and anchor
    and tooltip
    and is_open
    and wrap_anchor
    and wrap_tooltip in
    let anchor = wrap_anchor anchor in
    if is_open
    then attach ~surface_attrs ~direction ~alignment ~arrow ~wrap_tooltip ~anchor ~tooltip
    else anchor
;;

let component
  ?(surface_attrs = Bonsai.return [])
  ?direction
  ?alignment
  ?behavior
  ?arrow
  ?show_delay
  ?hide_grace_period
  ~anchor
  ~tooltip
  (graph @ local)
  =
  component_impl
    ?direction
    ?alignment
    ?behavior
    ?arrow
    ?show_delay
    ?hide_grace_period
    ~surface_attrs:(with_default_colors surface_attrs graph)
    ~anchor
    ~tooltip
    graph
;;

let text
  ?(attrs = Bonsai.return [])
  ?direction
  ?alignment
  ?behavior
  ?arrow
  ?show_delay
  ?hide_grace_period
  ?(max_width = Bonsai.return 40)
  ~anchor
  ~tooltip
  (graph @ local)
  =
  let surface_attrs = with_default_colors attrs graph in
  let tooltip =
    let%arr tooltip and max_width and surface_attrs in
    Bonsai_term_typography.text_wrap ~attrs:surface_attrs ~max_width tooltip
  in
  component_impl
    ?direction
    ?alignment
    ?behavior
    ?arrow
    ?show_delay
    ?hide_grace_period
    ~surface_attrs
    ~anchor
    ~tooltip
    graph
;;
