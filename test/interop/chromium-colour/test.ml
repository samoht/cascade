(** Wide-gamut colours against the bytes Chromium paints.

    CSS Color 4 sec. 10 leaves the precision of the predefined spaces to the
    engine, and Chromium converts them in 32-bit floats with skia's matrices and
    transfer functions, so a colour can paint a byte the reference arithmetic
    rounds the other way: [color-mix(in a98-rgb,red,blue)] is an sRGB red of
    128.518 in CSS Color 4 and paints 128.

    Traces: [traces/wide-gamut.tsv], each colour beside the bytes a headless
    Chromium canvas paints for it. Regenerate:
    [REGEN=1 dune build @@test/interop/chromium-colour/regen-traces]. *)

open Cascade

let trace_path = "traces/wide-gamut.tsv"

let read_lines path =
  let ic = open_in_bin path in
  let rec go acc =
    match input_line ic with
    | line -> go (line :: acc)
    | exception End_of_file ->
        close_in ic;
        List.rev acc
  in
  go []

type row = { css : string; bytes : int * int * int }

let rows =
  lazy
    (read_lines trace_path
    |> List.filter (fun l -> l <> "" && l.[0] <> '#')
    |> List.map (fun line ->
        match String.split_on_char '\t' line with
        | [ css; bytes ] -> (
            match List.map int_of_string (String.split_on_char ' ' bytes) with
            | [ r; g; b ] -> { css; bytes = (r, g, b) }
            | _ -> Fmt.failwith "bad bytes: %s" line)
        | _ -> Fmt.failwith "bad row: %s" line))

let space = function
  | "srgb" -> Some Color_space.Srgb
  | "srgb-linear" -> Some Srgb_linear
  | "display-p3" -> Some Display_p3
  | "a98-rgb" -> Some A98_rgb
  | "prophoto-rgb" -> Some Prophoto_rgb
  | "rec2020" -> Some Rec2020
  | "xyz" | "xyz-d65" -> Some Xyz_d65
  | "xyz-d50" -> Some Xyz_d50
  | _ -> None

let number s =
  let s = if String.length s > 0 && s.[0] = '.' then "0" ^ s else s in
  float_of_string s

(* [color(<space> x y z)] as a space and its coordinates. *)
let color_function s =
  let n = String.length s in
  if n > 7 && String.sub s 0 6 = "color(" && s.[n - 1] = ')' then
    match String.split_on_char ' ' (String.sub s 6 (n - 7)) with
    | [ sp; x; y; z ] ->
        Option.map (fun sp -> (sp, (number x, number y, number z))) (space sp)
    | _ -> None
  else None

let hex_bytes s =
  let byte i = int_of_string ("0x" ^ String.sub s i 2) in
  match s with
  | "red" -> Some (255, 0, 0)
  | "blue" -> Some (0, 0, 255)
  | _ when String.length s = 7 && s.[0] = '#' -> Some (byte 1, byte 3, byte 5)
  | _ when String.length s = 4 && s.[0] = '#' ->
      let d i = int_of_string ("0x" ^ String.make 2 s.[i]) in
      Some (d 1, d 2, d 3)
  | _ -> None

(* An operand of a mix, in the coordinates of [into]. *)
let operand into s =
  match hex_bytes s with
  | Some (r, g, b) ->
      let unit v = Float.of_int v /. 255. in
      Some (Color_space.engine_coords ~from:Srgb into (unit r, unit g, unit b))
  | None ->
      Option.map
        (fun (from, c) -> Color_space.engine_coords ~from into c)
        (color_function s)

(* [color-mix(in <space>,<a>[ <p>%],<b>)] painted by the emulation. *)
let mix s =
  let prefix = "color-mix(in " in
  let k = String.length prefix and n = String.length s in
  if n > k && String.sub s 0 k = prefix then
    match String.split_on_char ',' (String.sub s k (n - k - 1)) with
    | [ sp; a; b ] -> (
        let a, progress =
          match String.rindex_opt a ' ' with
          | Some i when a.[String.length a - 1] = '%' ->
              let p = String.sub a (i + 1) (String.length a - i - 2) in
              (String.sub a 0 i, 1. -. (float_of_string p /. 100.))
          | _ -> (a, 0.5)
        in
        match space sp with
        | None -> None
        | Some into -> (
            match (operand into a, operand into b) with
            | Some a, Some b ->
                Some
                  (Color_space.engine_srgb into
                     (Color_space.engine_mix ~progress (a, 1.) (b, 1.)))
            | _ -> None))
    | _ -> None
  else None

let engine_srgb css =
  match color_function css with
  | Some (sp, c) -> Some (Color_space.engine_srgb sp c)
  | None -> mix css

let pp_bytes ppf (r, g, b) = Fmt.pf ppf "%d,%d,%d" r g b

(* Every colour the emulation decides paints the byte Chromium paints. *)
let test_emulation () =
  let rows = Lazy.force rows in
  let decided =
    List.fold_left
      (fun decided { css; bytes } ->
        match engine_srgb css with
        | None -> Alcotest.failf "unread trace colour %s" css
        | Some srgb -> (
            match Color_space.engine_fold srgb with
            | Fold predicted ->
                if predicted <> bytes then
                  Alcotest.failf "%s: emulated %a, Chromium paints %a" css
                    pp_bytes predicted pp_bytes bytes;
                decided + 1
            | Ambiguous | Out_of_gamut -> decided))
      0 rows
  in
  (* A positive control: the random [color()] spellings leave the sRGB gamut a
     third of the time, and the emulation decides nearly every other one. *)
  if decided * 2 < List.length rows then
    Alcotest.failf "the emulation decides %d of %d colours" decided
      (List.length rows)

let minify css =
  let input = String.concat "" [ "a{color:"; css; "}" ] in
  match Css.of_string ~strict:false input with
  | Error e -> Alcotest.failf "%s: %s" css (Error.to_string e)
  | Ok parsed ->
      let out =
        parsed.stylesheet |> Css.optimize |> Css.to_string ~minify:true
      in
      let k = String.length "a{color:" in
      String.sub out k (String.length out - k - 1)

(* A colour respelt in its own [color()] space paints the bytes its source does.
   A source the emulation cannot decide, a byte a few ulps from a half, has no
   bytes to keep. *)
let test_respelling () =
  let rows = Lazy.force rows in
  List.iter
    (fun { css; bytes } ->
      match Option.map Color_space.engine_fold (engine_srgb css) with
      | Some (Fold _) -> (
          let out = minify css in
          match color_function out with
          | None -> ()
          | Some (sp, c) -> (
              match Color_space.engine_fold (Color_space.engine_srgb sp c) with
              | Fold painted when painted = bytes -> ()
              | verdict ->
                  Alcotest.failf "%s -> %s paints %s, not %a" css out
                    (match verdict with
                    | Fold b -> Fmt.str "%a" pp_bytes b
                    | Ambiguous -> "an undecided byte"
                    | Out_of_gamut -> "out of gamut")
                    pp_bytes bytes))
      | _ -> ())
    rows

(* A respelling is its own: minifying the output again changes nothing. *)
let test_idempotent () =
  List.iter
    (fun { css; _ } ->
      let once = minify css in
      let twice = minify once in
      if once <> twice then Alcotest.failf "%s -> %s -> %s" css once twice)
    (Lazy.force rows)

let () =
  Alcotest.run "chromium_colour"
    [
      ( "wide-gamut",
        [
          Alcotest.test_case "emulation" `Quick test_emulation;
          Alcotest.test_case "respelling" `Quick test_respelling;
          Alcotest.test_case "idempotent" `Quick test_idempotent;
        ] );
    ]
