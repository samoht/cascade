(** Unit tests for [Color_space]: known CSS Color 4 reference values plus
    roundtrip identities. *)

open Cascade

let eps = 1e-3
let tight_eps = 1e-12

let triplet =
  Alcotest.testable
    (fun ppf (a, b, c) -> Fmt.pf ppf "(%.4f %.4f %.4f)" a b c)
    (fun (a1, b1, c1) (a2, b2, c2) ->
      Float.abs (a1 -. a2) < eps
      && Float.abs (b1 -. b2) < eps
      && Float.abs (c1 -. c2) < eps)

let approx_float =
  Alcotest.testable Fmt.float (fun a b -> Float.abs (a -. b) < eps)

let approx_float_tight =
  Alcotest.testable Fmt.float (fun a b -> Float.abs (a -. b) < tight_eps)

let srgb_red = (1.0, 0.0, 0.0)
let srgb_blue = (0.0, 0.0, 1.0)
let srgb_green = (0.0, 1.0, 0.0)
let srgb_white = (1.0, 1.0, 1.0)

(* CSS Color 4 sec. 10.2 reference values for sRGB / linear sRGB. *)
let test_srgb_linearise () =
  Alcotest.(check approx_float) "0 -> 0" 0.0 (Color_space.linear_of_srgb 0.0);
  Alcotest.(check approx_float) "1 -> 1" 1.0 (Color_space.linear_of_srgb 1.0);
  Alcotest.(check approx_float)
    "0.5 (mid-grey) is ~0.2140 in linear" 0.21404
    (Color_space.linear_of_srgb 0.5);
  Alcotest.(check approx_float)
    "below toe scales by 1/12.92" (0.03 /. 12.92)
    (Color_space.linear_of_srgb 0.03)

let test_srgb_roundtrip () =
  let roundtrip v = Color_space.srgb_of_linear (Color_space.linear_of_srgb v) in
  Alcotest.(check approx_float) "0" 0.0 (roundtrip 0.0);
  Alcotest.(check approx_float) "0.04" 0.04 (roundtrip 0.04);
  Alcotest.(check approx_float) "0.5" 0.5 (roundtrip 0.5);
  Alcotest.(check approx_float) "1" 1.0 (roundtrip 1.0)

(* CSS Color 4 sec. 10.9: D65 white in XYZ should land at [(0.9505, 1.0,
   1.0890)] (CIE 1931 D65 with Y = 1). *)
let test_xyz65_of_linear_srgb () =
  let xyz_white = Color_space.xyz65_of_linear_srgb (1.0, 1.0, 1.0) in
  Alcotest.(check triplet)
    "linear-srgb white -> XYZ-D65" (0.95047, 1.0, 1.08883) xyz_white;
  let xyz_red = Color_space.xyz65_of_linear_srgb (1.0, 0.0, 0.0) in
  Alcotest.(check triplet)
    "linear-srgb red -> XYZ-D65" (0.4124, 0.2126, 0.0193) xyz_red

let test_oklab_of_linear_srgb_known () =
  (* Reference values from the OKLab paper (Ottosson) and confirmed by web.dev /
     WebKit fixtures: linear-sRGB red -> OKLab ~= (0.628 0.226 0.126); blue ->
     (0.452 -0.032 -0.312); white -> (1.0 0 0). *)
  let red = Color_space.oklab_of_linear_srgb (1.0, 0.0, 0.0) in
  Alcotest.(check triplet)
    "linear-srgb red -> OKLab"
    (0.6279554, 0.2248631, 0.1258462)
    red;
  let blue = Color_space.oklab_of_linear_srgb (0.0, 0.0, 1.0) in
  Alcotest.(check triplet)
    "linear-srgb blue -> OKLab"
    (0.4520137, -0.0324569, -0.3115459)
    blue;
  let white = Color_space.oklab_of_linear_srgb (1.0, 1.0, 1.0) in
  Alcotest.(check triplet)
    "linear-srgb white -> OKLab (L=1, a=b=0)" (1.0, 0.0, 0.0) white

let test_oklab_roundtrip () =
  let roundtrip rgb =
    rgb |> Color_space.oklab_of_linear_srgb |> Color_space.linear_srgb_of_oklab
  in
  Alcotest.(check triplet) "red roundtrip" srgb_red (roundtrip srgb_red);
  Alcotest.(check triplet) "blue roundtrip" srgb_blue (roundtrip srgb_blue);
  Alcotest.(check triplet) "green roundtrip" srgb_green (roundtrip srgb_green);
  Alcotest.(check triplet) "white roundtrip" srgb_white (roundtrip srgb_white)

let test_oklab_distance_formula () =
  (* CSS Color 4 defines OKLab as rectangular [L a b] coordinates; Cascade's
     approximation budget uses ordinary Euclidean distance in that space. *)
  let distance = Color_space.oklab_distance in
  Alcotest.(check approx_float_tight)
    "zero distance" 0.0
    (distance (0.5, 0.1, -0.05) (0.5, 0.1, -0.05));
  Alcotest.(check approx_float_tight)
    "single-axis L delta" 0.001
    (distance (0.5, 0.0, 0.0) (0.501, 0.0, 0.0));
  Alcotest.(check approx_float_tight)
    "single-axis a delta" 0.001
    (distance (0.5, 0.0, 0.0) (0.5, 0.001, 0.0));
  Alcotest.(check approx_float_tight)
    "3-4-12 millistep triangle" 0.013
    (distance (0.0, 0.0, 0.0) (0.003, 0.004, 0.012));
  Alcotest.(check approx_float_tight)
    "symmetric"
    (distance (0.2, -0.1, 0.3) (0.7, 0.4, -0.2))
    (distance (0.7, 0.4, -0.2) (0.2, -0.1, 0.3))

let test_oklab_distance_budget_edges () =
  let distance = Color_space.oklab_distance in
  Alcotest.(check approx_float_tight)
    "nearest 3-decimal rounding in all channels stays under 0.002"
    0.000866025403784
    (distance (0.5, 0.1, -0.05) (0.5005, 0.1005, -0.0495));
  Alcotest.(check bool)
    "nearest 3-decimal rounding is inside budget" true
    (distance (0.5, 0.1, -0.05) (0.5005, 0.1005, -0.0495) < 0.002);
  Alcotest.(check bool)
    "three millisteps on one channel exceed budget" true
    (distance (0.5, 0.1, -0.05) (0.503, 0.1, -0.05) > 0.002)

let test_oklab_distance_reference_colours () =
  (* OKLab reference coordinates for linear-sRGB primaries, generated from the
     CSS Color 4 OKLab matrices. These tests pin [oklab_distance] on realistic
     colour coordinates, independently of the conversion functions above. *)
  let red = (0.6279553606145516, 0.224863061065974, 0.1258462985307351) in
  let green = (0.8664396115356694, -0.2338875741879082, 0.1794984798967299) in
  let blue = (0.4520137183853429, -0.032456984168764, -0.3115281476783751) in
  let white = (0.9999999934735462, 0.0000000000809529, 0.0000000372739076) in
  let black = (0.0, 0.0, 0.0) in
  Alcotest.(check approx_float_tight)
    "red-blue OKLab distance" 0.53708981869576
    (Color_space.oklab_distance red blue);
  Alcotest.(check approx_float_tight)
    "red-green OKLab distance" 0.519812889267452
    (Color_space.oklab_distance red green);
  Alcotest.(check approx_float_tight)
    "green-blue OKLab distance" 0.673372298581318
    (Color_space.oklab_distance green blue);
  Alcotest.(check approx_float_tight)
    "black-white OKLab distance" 0.999999993473547
    (Color_space.oklab_distance black white)

let test_xyz_d65_d50_roundtrip () =
  let roundtrip xyz = Color_space.d65_of_xyz50 (Color_space.d50_of_xyz65 xyz) in
  let xyz_d65 = (0.41246, 0.21267, 0.01933) in
  Alcotest.(check triplet) "D65 red roundtrip" xyz_d65 (roundtrip xyz_d65);
  Alcotest.(check triplet)
    "D65 white roundtrip" (0.95047, 1.0, 1.08883)
    (roundtrip (0.95047, 1.0, 1.08883))

let test_lab_roundtrip () =
  let roundtrip lab = Color_space.lab_of_xyz50 (Color_space.xyz50_of_lab lab) in
  Alcotest.(check triplet)
    "(50 20 -30)" (50.0, 20.0, -30.0)
    (roundtrip (50.0, 20.0, -30.0));
  Alcotest.(check triplet)
    "(80 0 0)" (80.0, 0.0, 0.0)
    (roundtrip (80.0, 0.0, 0.0));
  Alcotest.(check triplet) "L=0" (0.0, 0.0, 0.0) (roundtrip (0.0, 0.0, 0.0));
  Alcotest.(check triplet)
    "L=100" (100.0, 0.0, 0.0)
    (roundtrip (100.0, 0.0, 0.0))

let test_lab_lch_roundtrip () =
  let lch1 = Color_space.lch_of_lab (50.0, 20.0, -30.0) in
  let back = Color_space.lab_of_lch lch1 in
  Alcotest.(check triplet) "(50 20 -30) lab<->lch" (50.0, 20.0, -30.0) back;
  let lch2 = Color_space.lch_of_lab (60.0, 0.0, 0.0) in
  Alcotest.(check approx_float)
    "C=0 when a=b=0" 0.0
    (let _, c, _ = lch2 in
     c)

(* CSS Color 4 (ED) sec. 9.5, "Converting Lab or Oklab colors to LCH or OkLCh
   colors": if C is not above epsilon, H is missing and C = 0, since a near-zero
   chroma gives an essentially random hue angle. Sec. 4.4.1 sets epsilon to
   0.0015 for LCH and 0.000004 for OkLCh; a missing hue reads as 0. *)
let test_powerless_hue () =
  let check name expected got = Alcotest.(check triplet) name expected got in
  check "lab noise" (100.0, 0.0, 0.0)
    (Color_space.lch_of_lab (100.0, 1e-15, -1e-15));
  check "lab at epsilon" (50.0, 0.0, 0.0)
    (Color_space.lch_of_lab (50.0, 0.0015, 0.0));
  check "oklab noise" (1.0, 0.0, 0.0)
    (Color_space.oklch_of_oklab (1.0, -1e-17, -1e-17));
  check "oklab at epsilon" (0.5, 0.0, 0.0)
    (Color_space.oklch_of_oklab (0.5, 0.0, 0.000004));
  (* Just above epsilon the hue stands. *)
  let _, _, h = Color_space.oklch_of_oklab (0.5, 0.0, 0.00001) in
  Alcotest.(check approx_float) "oklab above epsilon" 90.0 h

let test_display_p3_to_xyz () =
  (* Display-P3 with sRGB-identical gamma. linear (1, 1, 1) sums to a D65 white
     near (0.9505, 1.0, 1.0890) as well, since all wide-gamut RGB spaces share
     that whitepoint. *)
  let white = Color_space.xyz65_of_linear_p3 (1.0, 1.0, 1.0) in
  Alcotest.(check triplet)
    "linear-P3 white -> XYZ-D65" (0.95047, 1.0, 1.08883) white

let test_display_p3_grey_to_srgb () =
  (* Display-P3 50% grey (0.5, 0.5, 0.5) lands at a 50% grey in sRGB too: both
     spaces share the same whitepoint and gamma curve. *)
  let linear_p3 = Color_space.linear_rgb_of_rgb (0.5, 0.5, 0.5) in
  let xyz = Color_space.xyz65_of_linear_p3 linear_p3 in
  let linear_srgb = Color_space.linear_srgb_of_xyz65 xyz in
  let srgb = Color_space.rgb_of_linear_rgb linear_srgb in
  Alcotest.(check triplet)
    "Display-P3 0.5 grey -> sRGB grey" (0.5, 0.5, 0.5) srgb

let test_srgb_bytes_of_linear () =
  let fold = Color_space.srgb_bytes_of_linear in
  let of_oklch (l, c, h) =
    Color_space.linear_srgb_of_oklab (Color_space.oklab_of_oklch (l, c, h))
  in
  let of_lab (l, a, b) =
    Color_space.linear_srgb_of_xyz65
      (Color_space.d65_of_xyz50 (Color_space.xyz50_of_lab (l, a, b)))
  in
  let fold_lab c =
    Color_space.srgb_fold_of_linear ~error:Color_space.lab_conversion_error c
  in
  let folds = function Color_space.Fold _ -> true | _ -> false in
  Alcotest.(check bool)
    "authored sRGB red folds to its bytes" true
    (fold ~error:0. (Color_space.linear_rgb_of_rgb (1.0, 0.0, 0.0))
    = Some (255, 0, 0));
  Alcotest.(check bool)
    "the Lab family converts accurately enough to fold" true
    (folds (fold_lab (of_oklch (0.5, 0.2, 30.0))));
  Alcotest.(check bool)
    "a Lab-family channel near a half-integer still folds under its own bound"
    true
    (folds (fold_lab (of_oklch (0.5, 0.1, 20.0))));
  Alcotest.(check bool)
    "lab(50% 20 30) folds" true
    (folds (fold_lab (of_lab (50.0, 20.0, 30.0))));
  Alcotest.(check bool)
    "the wide-gamut bound covers the conversion error" true
    (match
       Color_space.srgb_fold_of_linear
         (Color_space.linear_rgb_of_rgb (0.5, 0.5, 0.5))
     with
    | Color_space.Ambiguous -> true
    | _ -> false);
  Alcotest.(check bool)
    "the same colour under the wide-gamut bound is ambiguous" true
    (match Color_space.srgb_fold_of_linear (of_oklch (0.5, 0.1, 20.0)) with
    | Color_space.Ambiguous -> true
    | _ -> false);
  Alcotest.(check bool)
    "an out-of-sRGB-gamut colour is not an sRGB spelling" true
    (match Color_space.srgb_fold_of_linear (2.0, 0.0, 0.0) with
    | Color_space.Out_of_gamut -> true
    | _ -> false)

(* CSS Color 4 sec. 14.2.2 "Binary Search Gamut Mapping with Local MINDE". The
   algorithm halves the OKLCh chroma at constant lightness and hue and returns a
   clipped sRGB colour whose deltaEOK from the searched colour is under one just
   noticeable difference, 0.02 in OKLab. Every bound below is that JND read back
   through the OKLCh geometry, so the assertions follow from the algorithm
   rather than from a captured result. *)
let jnd = 0.02

let oklch_of_srgb rgb =
  Color_space.oklch_of_oklab
    (Color_space.oklab_of_linear_srgb (Color_space.linear_rgb_of_rgb rgb))

let srgb_of_oklch (l, c, h) =
  Color_space.rgb_of_linear_rgb
    (Color_space.linear_srgb_of_oklab (Color_space.oklab_of_oklch (l, c, h)))

let check_in_srgb name (r, g, b) =
  let inside v = v >= 0.0 && v <= 1.0 in
  Alcotest.(check bool) name true (inside r && inside g && inside b)

(* The mapped colour sits within one JND of the constant-lightness, constant-hue
   ray through the origin: the lightness error is one component of that
   distance, and the hue error is the angle a chord of at most one JND subtends
   at the mapped chroma. *)
let check_on_origin_ray ~l ~c ~h mapped =
  let lm, cm, hm = oklch_of_srgb mapped in
  Alcotest.(check bool)
    "lightness stays within one JND" true
    (Float.abs (lm -. l) <= jnd);
  Alcotest.(check bool) "chroma is reduced, never raised" true (cm < c);
  let max_hue_error =
    if cm <= jnd then 180.0 else Float.asin (jnd /. cm) *. 180.0 /. Float.pi
  in
  let dh = Float.abs (hm -. h) in
  let dh = Float.min dh (360.0 -. dh) in
  Alcotest.(check bool)
    "hue stays inside the JND cone" true (dh <= max_hue_error)

let test_gamut_map_out_of_srgb () =
  let l, c, h = (0.7, 0.35, 150.0) in
  Alcotest.(check bool)
    "premise: oklch(.7 .35 150) is out of the sRGB gamut" true
    (Color_space.srgb_bytes_of_linear
       (Color_space.linear_srgb_of_oklab (Color_space.oklab_of_oklch (l, c, h)))
    = None);
  let mapped = Color_space.gamut_mapped_srgb_of_oklch (l, c, h) in
  check_in_srgb "mapped colour is writable in sRGB" mapped;
  check_on_origin_ray ~l ~c ~h mapped

let test_gamut_map_far_out_of_srgb () =
  (* Chroma 1.0 is several times the widest sRGB chroma at any lightness. *)
  let l, c, h = (0.5, 1.0, 300.0) in
  let mapped = Color_space.gamut_mapped_srgb_of_oklch (l, c, h) in
  check_in_srgb "far out-of-gamut colour is writable in sRGB" mapped;
  check_on_origin_ray ~l ~c ~h mapped;
  let _, cm, _ = oklch_of_srgb mapped in
  Alcotest.(check bool) "chroma falls by more than half" true (cm < c /. 2.0)

(* Relative colorimetric intent: sec. 14.2 leaves colours inside the destination
   gamut alone. *)
let test_gamut_map_in_srgb () =
  let l, c, h = (0.7, 0.1, 150.0) in
  let direct = srgb_of_oklch (l, c, h) in
  check_in_srgb "premise: oklch(.7 .1 150) is already in sRGB" direct;
  Alcotest.(check triplet)
    "in-gamut colour is converted, not mapped" direct
    (Color_space.gamut_mapped_srgb_of_oklch (l, c, h))

let test_gamut_map_achromatic () =
  let mapped = Color_space.gamut_mapped_srgb_of_oklch (0.5, 0.0, 0.0) in
  check_in_srgb "achromatic colour is writable in sRGB" mapped;
  Alcotest.(check triplet)
    "achromatic colour is the grey of its lightness"
    (srgb_of_oklch (0.5, 0.0, 0.0))
    mapped;
  let r, g, b = mapped in
  Alcotest.(check approx_float_tight) "grey: r = g" r g;
  Alcotest.(check approx_float_tight) "grey: g = b" g b

(* Sec. 14.2: lightness at or above 1.0 returns white, at or below 0.0 black,
   whatever the chroma. *)
let test_gamut_map_lightness_extremes () =
  Alcotest.(check triplet)
    "L = 1 is white" (1.0, 1.0, 1.0)
    (Color_space.gamut_mapped_srgb_of_oklch (1.0, 0.2, 150.0));
  Alcotest.(check triplet)
    "L above 1 is white" (1.0, 1.0, 1.0)
    (Color_space.gamut_mapped_srgb_of_oklch (1.5, 0.2, 150.0));
  Alcotest.(check triplet)
    "L = 0 is black" (0.0, 0.0, 0.0)
    (Color_space.gamut_mapped_srgb_of_oklch (0.0, 0.2, 150.0));
  Alcotest.(check triplet)
    "L below 0 is black" (0.0, 0.0, 0.0)
    (Color_space.gamut_mapped_srgb_of_oklch (-0.5, 0.2, 150.0))

(* WCAG 2.2's own reference points: black on white is the largest ratio, 21:1,
   and #767676 is the lightest grey that passes 4.5:1 on white, which #777777
   misses. *)
let test_wcag2_contrast () =
  let grey n =
    let v = float_of_int n /. 255. in
    (v, v, v)
  in
  let black = (0.0, 0.0, 0.0) in
  let ratio = Color_space.wcag2_contrast in
  let hundredths x = Float.round (x *. 100.) /. 100. in
  Alcotest.(check approx_float)
    "white" 1.0
    (Color_space.relative_luminance srgb_white);
  Alcotest.(check approx_float)
    "black" 0.0
    (Color_space.relative_luminance black);
  Alcotest.(check approx_float) "black on white" 21.0 (ratio black srgb_white);
  Alcotest.(check approx_float) "either order" 21.0 (ratio srgb_white black);
  Alcotest.(check approx_float) "same colour" 1.0 (ratio srgb_red srgb_red);
  Alcotest.(check approx_float)
    "#767676 on white" 4.54
    (hundredths (ratio (grey 0x76) srgb_white));
  Alcotest.(check approx_float)
    "#777777 on white" 4.48
    (hundredths (ratio (grey 0x77) srgb_white))

let test_hue_interpolation () =
  let hue m h1 h2 t = Color_space.interpolate_hue m h1 h2 t in
  Alcotest.(check approx_float)
    "shorter 350 -> 10 @ 0.5" 0.0
    (hue Shorter 350.0 10.0 0.5);
  Alcotest.(check approx_float)
    "longer 350 -> 10 @ 0.5" 180.0
    (hue Longer 350.0 10.0 0.5);
  Alcotest.(check approx_float)
    "increasing 350 -> 10 @ 0.5" 0.0
    (hue Increasing 350.0 10.0 0.5);
  Alcotest.(check approx_float)
    "decreasing 10 -> 350 @ 0.5" 0.0
    (hue Decreasing 10.0 350.0 0.5);
  Alcotest.(check approx_float)
    "shorter 0 -> 90 @ 0" 0.0 (hue Shorter 0.0 90.0 0.0);
  Alcotest.(check approx_float)
    "shorter 0 -> 90 @ 1" 90.0 (hue Shorter 0.0 90.0 1.0)

let suite =
  ( "color_space",
    [
      Alcotest.test_case "sRGB linearise reference values" `Quick
        test_srgb_linearise;
      Alcotest.test_case "sRGB linear roundtrip" `Quick test_srgb_roundtrip;
      Alcotest.test_case "linear sRGB to XYZ-D65" `Quick
        test_xyz65_of_linear_srgb;
      Alcotest.test_case "linear sRGB to OKLab reference values" `Quick
        test_oklab_of_linear_srgb_known;
      Alcotest.test_case "OKLab roundtrip" `Quick test_oklab_roundtrip;
      Alcotest.test_case "OKLab distance formula" `Quick
        test_oklab_distance_formula;
      Alcotest.test_case "OKLab distance budget edges" `Quick
        test_oklab_distance_budget_edges;
      Alcotest.test_case "OKLab distance reference colours" `Quick
        test_oklab_distance_reference_colours;
      Alcotest.test_case "XYZ D65/D50 Bradford roundtrip" `Quick
        test_xyz_d65_d50_roundtrip;
      Alcotest.test_case "Lab roundtrip" `Quick test_lab_roundtrip;
      Alcotest.test_case "Lab/LCH roundtrip" `Quick test_lab_lch_roundtrip;
      Alcotest.test_case "a near-zero chroma has no hue" `Quick
        test_powerless_hue;
      Alcotest.test_case "Display-P3 white -> XYZ-D65" `Quick
        test_display_p3_to_xyz;
      Alcotest.test_case "Display-P3 grey -> sRGB grey" `Quick
        test_display_p3_grey_to_srgb;
      Alcotest.test_case "fold linear sRGB to bytes within budget" `Quick
        test_srgb_bytes_of_linear;
      Alcotest.test_case "gamut map out-of-sRGB oklch" `Quick
        test_gamut_map_out_of_srgb;
      Alcotest.test_case "gamut map far out-of-sRGB oklch" `Quick
        test_gamut_map_far_out_of_srgb;
      Alcotest.test_case "gamut map leaves in-sRGB oklch alone" `Quick
        test_gamut_map_in_srgb;
      Alcotest.test_case "gamut map achromatic oklch" `Quick
        test_gamut_map_achromatic;
      Alcotest.test_case "gamut map lightness extremes" `Quick
        test_gamut_map_lightness_extremes;
      Alcotest.test_case "WCAG 2 contrast" `Quick test_wcag2_contrast;
      Alcotest.test_case "Hue interpolation methods" `Quick
        test_hue_interpolation;
    ] )
