open! Core
open! Bonsai_term
module Catppuccin = Bonsai_term_color_scheme_catppuccin
module Vscode_dark = Bonsai_term_color_scheme_vscode_dark
module Vscode_light = Bonsai_term_color_scheme_vscode_light
module Gruvbox_dark = Bonsai_term_color_scheme_gruvbox_dark
module Gruvbox_light = Bonsai_term_color_scheme_gruvbox_light
module Dracula = Bonsai_term_color_scheme_dracula
module Kanagawa = Bonsai_term_color_scheme_kanagawa
module Tokyo_night_dark = Bonsai_term_color_scheme_tokyo_night_dark
module Tokyo_night_light = Bonsai_term_color_scheme_tokyo_night_light
module Monokai = Bonsai_term_color_scheme_monokai
module Bluloco = Bonsai_term_color_scheme_bluloco
module Solarized_dark = Bonsai_term_color_scheme_solarized_dark
module Solarized_light = Bonsai_term_color_scheme_solarized_light
module Terminal_16 = Bonsai_term_color_scheme_terminal_16
module Terminal_16_inverted = Bonsai_term_color_scheme_terminal_16_inverted
include Catppuccin

module Flavor_name = struct
  type t =
    | Catppuccin of Catppuccin.Flavor_name.t [@nested]
    | Vscode_dark
    | Vscode_light
    | Gruvbox_dark
    | Gruvbox_light
    | Dracula
    | Kanagawa
    | Tokyo_night_dark
    | Tokyo_night_light
    | Monokai
    | Bluloco
    | Solarized_dark
    | Solarized_light
    | Terminal_16
    | Terminal_16_inverted
  [@@deriving sexp ~portable, equal ~portable, enumerate, compare ~portable, string]

  let to_string_hum = function
    | Catppuccin name -> Catppuccin.Flavor_name.to_string name
    | other -> to_string other
  ;;

  let of_string s =
    match Catppuccin.Flavor_name.of_string s with
    | name -> Catppuccin name
    | exception _ -> of_string s
  ;;

  let to_flavor = function
    | Vscode_dark -> Vscode_dark.flavor
    | Vscode_light -> Vscode_light.flavor
    | Gruvbox_dark -> Gruvbox_dark.flavor
    | Gruvbox_light -> Gruvbox_light.flavor
    | Dracula -> Dracula.flavor
    | Kanagawa -> Kanagawa.flavor
    | Tokyo_night_dark -> Tokyo_night_dark.flavor
    | Tokyo_night_light -> Tokyo_night_light.flavor
    | Monokai -> Monokai.flavor
    | Bluloco -> Bluloco.flavor
    | Solarized_dark -> Solarized_dark.flavor
    | Solarized_light -> Solarized_light.flavor
    | Terminal_16 -> Terminal_16.flavor
    | Terminal_16_inverted -> Terminal_16_inverted.flavor
    | Catppuccin flavor_name -> Catppuccin.Flavor_name.to_flavor flavor_name
  ;;
end

module Theme_file = struct
  module Color = struct
    module Hex = struct
      (* RGB serialized as a case-insensitive "#rrggbb" string. *)
      type t = Rgb.t

      let to_string { Rgb.r; g; b } = sprintf "#%02x%02x%02x" r g b

      let of_string string =
        let invalid () =
          raise_s
            [%message "expected a hex color of the form \"#rrggbb\"" (string : string)]
        in
        match String.chop_prefix string ~prefix:"#" with
        | None -> invalid ()
        | Some hex ->
          (match
             Int.equal (String.length hex) 6 && String.for_all hex ~f:Char.is_hex_digit
           with
           | false -> invalid ()
           | true ->
             let component pos = Int.of_string ("0x" ^ String.sub hex ~pos ~len:2) in
             { Rgb.r = component 0; g = component 2; b = component 4 })
      ;;

      include functor Sexpable.Of_stringable
    end

    type t =
      | Hex of Hex.t
      | Ansi_16 of Ansi_16.t
    [@@deriving sexp]

    let to_color_value = function
      | Hex rgb -> Color_value.Rgb rgb
      | Ansi_16 ansi -> Color_value.Ansi_16 ansi
    ;;
  end

  module Defaults_from = struct
    type t = Flavor_name.t

    let to_string = Flavor_name.to_string_hum
    let of_string = Flavor_name.of_string

    include functor Sexpable.Of_stringable
  end

  module V1 = struct
    type t =
      { defaults_from : Defaults_from.t option [@sexp.option]
      ; is_dark : bool option [@sexp.option]
      ; rosewater : Color.t option [@sexp.option]
      ; flamingo : Color.t option [@sexp.option]
      ; pink : Color.t option [@sexp.option]
      ; mauve : Color.t option [@sexp.option]
      ; red : Color.t option [@sexp.option]
      ; maroon : Color.t option [@sexp.option]
      ; peach : Color.t option [@sexp.option]
      ; yellow : Color.t option [@sexp.option]
      ; green : Color.t option [@sexp.option]
      ; teal : Color.t option [@sexp.option]
      ; sky : Color.t option [@sexp.option]
      ; sapphire : Color.t option [@sexp.option]
      ; blue : Color.t option [@sexp.option]
      ; lavender : Color.t option [@sexp.option]
      ; text : Color.t option [@sexp.option]
      ; subtext1 : Color.t option [@sexp.option]
      ; subtext0 : Color.t option [@sexp.option]
      ; overlay2 : Color.t option [@sexp.option]
      ; overlay1 : Color.t option [@sexp.option]
      ; overlay0 : Color.t option [@sexp.option]
      ; surface2 : Color.t option [@sexp.option]
      ; surface1 : Color.t option [@sexp.option]
      ; surface0 : Color.t option [@sexp.option]
      ; base : Color.t option [@sexp.option]
      ; mantle : Color.t option [@sexp.option]
      ; crust : Color.t option [@sexp.option]
      }
    [@@deriving sexp] [@@sexp.allow_extra_fields]

    let to_flavor t =
      let { defaults_from
          ; is_dark
          ; rosewater
          ; flamingo
          ; pink
          ; mauve
          ; red
          ; maroon
          ; peach
          ; yellow
          ; green
          ; teal
          ; sky
          ; sapphire
          ; blue
          ; lavender
          ; text
          ; subtext1
          ; subtext0
          ; overlay2
          ; overlay1
          ; overlay0
          ; surface2
          ; surface1
          ; surface0
          ; base
          ; mantle
          ; crust
          }
        =
        t
      in
      match defaults_from with
      | Some defaults_from ->
        let defaults = Flavor_name.to_flavor defaults_from in
        let overlay field ~default =
          Option.value_map field ~default ~f:Color.to_color_value
        in
        Ok
          { Flavor.rosewater = overlay rosewater ~default:defaults.rosewater
          ; flamingo = overlay flamingo ~default:defaults.flamingo
          ; pink = overlay pink ~default:defaults.pink
          ; mauve = overlay mauve ~default:defaults.mauve
          ; red = overlay red ~default:defaults.red
          ; maroon = overlay maroon ~default:defaults.maroon
          ; peach = overlay peach ~default:defaults.peach
          ; yellow = overlay yellow ~default:defaults.yellow
          ; green = overlay green ~default:defaults.green
          ; teal = overlay teal ~default:defaults.teal
          ; sky = overlay sky ~default:defaults.sky
          ; sapphire = overlay sapphire ~default:defaults.sapphire
          ; blue = overlay blue ~default:defaults.blue
          ; lavender = overlay lavender ~default:defaults.lavender
          ; text = overlay text ~default:defaults.text
          ; subtext1 = overlay subtext1 ~default:defaults.subtext1
          ; subtext0 = overlay subtext0 ~default:defaults.subtext0
          ; overlay2 = overlay overlay2 ~default:defaults.overlay2
          ; overlay1 = overlay overlay1 ~default:defaults.overlay1
          ; overlay0 = overlay overlay0 ~default:defaults.overlay0
          ; surface2 = overlay surface2 ~default:defaults.surface2
          ; surface1 = overlay surface1 ~default:defaults.surface1
          ; surface0 = overlay surface0 ~default:defaults.surface0
          ; base = overlay base ~default:defaults.base
          ; mantle = overlay mantle ~default:defaults.mantle
          ; crust = overlay crust ~default:defaults.crust
          ; is_dark = Option.value is_dark ~default:defaults.is_dark
          }
      | None ->
        let missing =
          [ "is_dark", Option.is_none is_dark
          ; "rosewater", Option.is_none rosewater
          ; "flamingo", Option.is_none flamingo
          ; "pink", Option.is_none pink
          ; "mauve", Option.is_none mauve
          ; "red", Option.is_none red
          ; "maroon", Option.is_none maroon
          ; "peach", Option.is_none peach
          ; "yellow", Option.is_none yellow
          ; "green", Option.is_none green
          ; "teal", Option.is_none teal
          ; "sky", Option.is_none sky
          ; "sapphire", Option.is_none sapphire
          ; "blue", Option.is_none blue
          ; "lavender", Option.is_none lavender
          ; "text", Option.is_none text
          ; "subtext1", Option.is_none subtext1
          ; "subtext0", Option.is_none subtext0
          ; "overlay2", Option.is_none overlay2
          ; "overlay1", Option.is_none overlay1
          ; "overlay0", Option.is_none overlay0
          ; "surface2", Option.is_none surface2
          ; "surface1", Option.is_none surface1
          ; "surface0", Option.is_none surface0
          ; "base", Option.is_none base
          ; "mantle", Option.is_none mantle
          ; "crust", Option.is_none crust
          ]
          |> List.filter_map ~f:(fun (name, is_missing) -> Option.some_if is_missing name)
        in
        (match missing with
         | _ :: _ ->
           Or_error.error_s
             [%message
               "Theme file does not specify [defaults_from], so [is_dark] and every \
                color must be specified"
                 (missing : string list)]
         | [] ->
           let required field = Color.to_color_value (Option.value_exn field) in
           Ok
             { Flavor.rosewater = required rosewater
             ; flamingo = required flamingo
             ; pink = required pink
             ; mauve = required mauve
             ; red = required red
             ; maroon = required maroon
             ; peach = required peach
             ; yellow = required yellow
             ; green = required green
             ; teal = required teal
             ; sky = required sky
             ; sapphire = required sapphire
             ; blue = required blue
             ; lavender = required lavender
             ; text = required text
             ; subtext1 = required subtext1
             ; subtext0 = required subtext0
             ; overlay2 = required overlay2
             ; overlay1 = required overlay1
             ; overlay0 = required overlay0
             ; surface2 = required surface2
             ; surface1 = required surface1
             ; surface0 = required surface0
             ; base = required base
             ; mantle = required mantle
             ; crust = required crust
             ; is_dark = Option.value_exn is_dark
             })
    ;;
  end

  type t = V1 of V1.t [@@deriving sexp]

  let to_flavor (V1 v1) = V1.to_flavor v1
end

let color_scheme_env_var_name = "BONSAI_TERM_COLOR_SCHEME"

let known_theme_names : Flavor_name.t String.Map.t ref =
  ref
    (List.map Flavor_name.all ~f:(fun name -> Flavor_name.to_string_hum name, name)
     |> String.Map.of_alist_exn)
;;

(* Keep track of whether or not we've emitted a warning about not being able to parse the
   color scheme env var, as it should only be emitted once. Without this guard, we would
   print the warning multiple times because [get_user_default_theme] is repeatedly called
   as the dynamic scope fallback.
*)
let emitted_env_var_warning = ref false

let warn_once message =
  match !emitted_env_var_warning with
  | true -> ()
  | false ->
    emitted_env_var_warning := true;
    eprintf "%s\n" message
;;

module Env_var_value = struct
  type t = File of string [@@deriving of_sexp]
end

let load_theme_file path =
  let%bind.Or_error theme =
    Or_error.try_with (fun () ->
      In_channel.read_all path |> Sexp.of_string |> Theme_file.t_of_sexp)
  in
  Theme_file.to_flavor theme
;;

module User_default_theme_source = struct
  (* The theme selected by [BONSAI_TERM_COLOR_SCHEME]: either a built-in [`Name], a
     file-based [`File] theme, or [None] when the variable is unset or invalid. *)
  type t = [ `Name of Flavor_name.t | `File of Flavor.t ] option
end

let resolve_user_default_theme_source () : User_default_theme_source.t =
  match Sys.getenv color_scheme_env_var_name with
  | None -> None
  | Some value ->
    (match Core.Map.find !known_theme_names value with
     | Some name -> Some (`Name name)
     | None ->
       (match
          Or_error.try_with (fun () -> Sexp.of_string value |> Env_var_value.t_of_sexp)
        with
        | Error (_ : Error.t) ->
          warn_once
            (sprintf
               "Warning: %s=%s is not a valid color scheme. Valid values: %s, or (File \
                /path/to/theme.sexp)"
               color_scheme_env_var_name
               value
               (Core.Map.keys !known_theme_names |> String.concat ~sep:", "));
          None
        | Ok (File path) ->
          (match load_theme_file path with
           | Ok flavor -> Some (`File flavor)
           | Error error ->
             warn_once
               (sprintf
                  "Warning: %s: failed to load theme file %s: %s"
                  color_scheme_env_var_name
                  path
                  (Error.to_string_hum error));
             None)))
;;

(* Cache the resolved env-var theme so the environment variable is read -- and any theme
   file read and parsed -- at most once per process. [default_flavor] (the [Dynamic_scope]
   fallback) calls this on every color recomputation, so without the cache a [(File ...)]
   env var would trigger synchronous file IO on every lookup. *)
let cached_user_default_theme_source
  : [ `Unresolved | `Resolved of User_default_theme_source.t ] ref
  =
  ref `Unresolved
;;

let get_user_default_theme_source () : User_default_theme_source.t =
  match !cached_user_default_theme_source with
  | `Resolved resolved -> resolved
  | `Unresolved ->
    let resolved = resolve_user_default_theme_source () in
    cached_user_default_theme_source := `Resolved resolved;
    resolved
;;

let get_user_default_theme_name () =
  match get_user_default_theme_source () with
  | Some (`Name name) -> Some name
  | Some (`File (_ : Flavor.t)) | None -> None
;;

let get_user_default_theme () =
  match get_user_default_theme_source () with
  | Some (`Name name) -> Some (Flavor_name.to_flavor name)
  | Some (`File flavor) -> Some flavor
  | None -> None
;;

module For_testing = struct
  let reset () =
    emitted_env_var_warning := false;
    cached_user_default_theme_source := `Unresolved
  ;;
end

let default_flavor () = Option.value (get_user_default_theme ()) ~default:Mocha.flavor

let variable =
  Bonsai.Dynamic_scope.create
    ~name:"bonsai-term-color-scheme-flavor"
    ~fallback:default_flavor
    ()
;;

let color' c (local_ graph) =
  let open Bonsai.Let_syntax in
  let get_flavor = Bonsai.Dynamic_scope.lookup variable graph in
  let%arr c and get_flavor in
  color ~flavor:(get_flavor ()) c
;;

let flavor graph =
  let open Bonsai.Let_syntax in
  let get_flavor = Bonsai.Dynamic_scope.lookup variable graph in
  let%arr get_flavor in
  get_flavor ()
;;

let set_flavor_within flavor inside =
  let open Bonsai.Let_syntax in
  let get_flavor =
    let%arr flavor in
    fun () -> flavor
  in
  Bonsai.Dynamic_scope.set variable get_flavor ~inside
;;

let set_flavor_within_app flavor inside (local_ graph) =
  let open Bonsai.Let_syntax in
  let get_flavor =
    let%arr flavor in
    fun () -> flavor
  in
  let%sub view, handler =
    Bonsai.Dynamic_scope.set variable get_flavor graph ~inside:(fun (local_ graph) ->
      let ~view, ~handler = inside graph in
      Bonsai.both view handler)
  in
  let view =
    let%arr view and get_flavor in
    let flavor = get_flavor () in
    let bg = color ~flavor Base
    and fg = color ~flavor Text in
    Bonsai_term.View.with_colors ~fill_backdrop:true view ~fg ~bg
  in
  ~view, ~handler
;;
