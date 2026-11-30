open Alcotest
open Cascade
open Css.Values
open Css_test_helpers
open Values_helpers

let check_color_space =
  check_value_cursor "color_space" read_color_space pp_color_space

let check_hue = check_value_cursor "hue" read_hue pp_hue

let check_color_name =
  check_value_cursor "color_name" read_color_name pp_color_name

let check_alpha = check_value_cursor "alpha" read_alpha pp_alpha

let check_hue_interpolation =
  check_value_cursor "hue_interpolation" read_hue_interpolation
    pp_hue_interpolation

let check_system_color =
  check_value_cursor "system_color" read_system_color pp_system_color

let test_color () =
  (* Hex colors with #. Per CSS Color 4 section 5.2 the printer canonicalizes
     [#rrggbb] to [#rgb] under [~minify:true] when each channel pair matches,
     and lowercases the digits to match the consensus across Lightning CSS,
     esbuild, csso, cssnano, and clean-css. *)
  check_color "#fff";
  check_color ~expected:"#fff" "#FFF";
  check_color "#000";
  check_color "#123";
  check_color "#abc";
  check_color ~expected:"#abc" "#ABC";
  check_color "#123456";
  check_color "#abcdef";
  check_color ~expected:"#abcdef" "#ABCDEF";
  check_color ~expected:"#000" "#000000";
  check_color ~expected:"#fff" "#ffffff";
  check_color ~expected:"#fff" "#FFFFFF";
  (* Additional named colors *)
  check_color ~optimized:"#639" "rebeccapurple";
  check_color ~optimized:"#f0f8ff" "aliceblue";

  (* [hex] is a constructor, not a parser: a string it cannot decode denotes no
     colour, so it raises rather than handing back one the caller did not ask
     for. [hex_opt] is the deciding form. *)
  Alcotest.(check string)
    "hex accepts a bare spelling" "#fff"
    (Pp.to_string ~minify:true pp_color (hex "ffffff"));
  let rejects s =
    match hex s with _ -> false | exception Invalid_argument _ -> true
  in
  Alcotest.(check bool) "hex rejects a bad length" true (rejects "#12345");
  Alcotest.(check bool) "hex rejects a bad digit" true (rejects "gggggg");
  Alcotest.(check bool)
    "hex rejects an over-long spelling" true (rejects "#1234567");
  Alcotest.(check bool) "hex rejects the empty string" true (rejects "");
  Alcotest.(check bool) "hex_opt decides instead" true (hex_opt "#12345" = None);
  Alcotest.(check bool)
    "hex_opt accepts a good spelling" true
    (hex_opt "#abc" <> None);

  (* Modern color notations. pp preserves the authored function node; the
     equivalent hex form is the optimize+minify oracle. *)
  check_color ~expected:"hsl(180deg 50%25%)" ~optimized:"#206060"
    "hsl(180deg 50% 25%)";
  check_color ~expected:"hwb(90deg 10%20%)" ~optimized:"#73cc1a"
    "hwb(90deg 10% 20%)";
  check_color ~expected:"hsl(180 50%25%/.5)" ~optimized:"#20606080"
    "hsl(180 50% 25% / 0.5)";
  check_color ~expected:"hwb(90 10%20%)" ~optimized:"#73cc1a" "hwb(90 10% 20%)";
  check_color ~expected:"hwb(90 10%20%/.25)" ~optimized:"#73cc1a40"
    "hwb(90 10% 20% / 0.25)";
  (* CSS Color 4 section 4.2: alpha [<percentage>] is spec-equivalent to the
     corresponding [<number>] in [\[0, 1\]]; the printer canonicalizes to the
     number form per cssnano. *)
  check_color ~expected:"hsl(180deg 50%25%/30%)" ~optimized:"#2060604d"
    "hsl(180deg 50% 25% / 30%)";
  check_color "color(srgb 1 0 0)";
  check_color ~expected:"color(display-p3 .8 .2 .1/.5)"
    "color(display-p3 0.8 0.2 0.1 / 0.5)";
  check_color ~expected:"color(oklab 50% .1-.05)"
    ~optimized:"color(oklab .5 .1-.05)" "color(oklab 50% 0.1 -0.05)";
  check_color ~expected:"color(lch 50% 40 120)"
    ~optimized:"color(lch .5 40 120)" "color(lch 50% 40 120)";
  check_color ~expected:"color(xyz .3 .4 .5)" "color(xyz 0.3 0.4 0.5)";
  (* Additional color functions and forms *)
  check_color ~expected:"oklch(50%.2 30)" ~optimized:"oklch(.5 .2 30)"
    "oklch(50% 0.2 30)";
  (* Per CSS Color 4 section 5.1 the printer canonicalizes a percentage rgb()
     form to the equivalent named/hex spelling. *)
  check_color ~expected:"rgb(100%0%0%)" ~optimized:"red" "rgb(100% 0% 0%)";
  check_color ~expected:"oklab(50%.1-.05)" ~optimized:"oklab(.5 .1-.05)"
    "oklab(50% 0.1 -0.05)";
  check_color ~expected:"lch(50%40 120)" ~optimized:"lch(50 40 120)"
    "lch(50% 40 120)";
  check_color ~expected:"rgb(255 0 0/50%)" ~optimized:"#ff000080"
    "rgb(255 0 0 / 50%)";

  (* Mixed channel formats in modern rgb() syntax. Per CSS Color 4 section 5.1
     the printer canonicalizes a fully-opaque rgb() to the equivalent named/hex
     form when shorter, regardless of input channel format. *)
  check_color ~expected:"rgb(50%128 0)" ~optimized:"olive" "rgb(50% 128 0)";
  check_color ~expected:"rgb(255 0%0)" ~optimized:"red" "rgb(255 0% 0)";
  check_color ~optimized:"navy" "rgb(0 0 50%)";
  (* Mixed channels with alpha (numeric) *)
  check_color ~expected:"rgb(50%128 0/.5)" ~optimized:"#80800080"
    "rgb(50% 128 0 / 0.5)";

  (* Named colors - all variants. Under minification, named colors serialize to
     the shortest spec-equivalent spelling; equal-length named/hex ties use the
     hex spelling to match the documented minified-mode policy. *)
  check_color "red";
  check_color ~optimized:"#00f" "blue";
  check_color "green";
  check_color ~optimized:"#fff" "white";
  check_color ~optimized:"#000" "black";
  check_color ~optimized:"#ff0" "yellow";
  check_color ~optimized:"#0ff" "cyan";
  check_color ~optimized:"#f0f" "magenta";
  check_color "gray";
  check_color ~optimized:"gray" "grey";
  check_color "orange";
  check_color "purple";
  check_color "pink";
  check_color "silver";
  check_color "maroon";
  check_color ~optimized:"#f0f" "fuchsia";
  check_color ~optimized:"#0f0" "lime";
  check_color "olive";
  check_color "navy";
  check_color "teal";
  check_color ~optimized:"#0ff" "aqua";

  (* Special keywords. Per CSS Color 4 section 6.3 [transparent] canonicalizes
     to the shortest spec-equivalent spelling [#0000] under minify. *)
  check_color ~optimized:"#0000" "transparent";
  check_color "currentcolor";
  check_color "inherit";

  (* Test var() parsing in color context *)
  check_color "var(--primary-color)";

  (* Var with color fallback *)
  check_color ~expected:"var(--custom-color,red)" "var(--custom-color, red)";

  (* Nested var in color fallback *)
  check_color ~expected:"var(--primary,var(--secondary,red))"
    "var(--primary, var(--secondary, red))";

  (* Var with empty fallback *)
  check_color ~expected:"var(--color,)" "var(--color,)";

  (* Custom properties inline mode tests with complex color fallbacks *)
  check_color ~expected:"var(--theme-primary,hsl(210deg 75%50%))"
    ~optimized:"var(--theme-primary,#2080df)"
    "var(--theme-primary, hsl(210deg 75% 50%))";
  check_color ~expected:"var(--accent,rgb(255 0 128/80%))"
    ~optimized:"var(--accent,#ff0080cc)" "var(--accent, rgb(255 0 128 / 80%))";

  (* RGB functions - various formats. Per CSS Color 4 section 5.1 the printer
     canonicalizes a fully-opaque rgb() to the named-or-hex equivalent when
     shorter. *)
  check_color ~expected:"rgb(255 0 0)" ~optimized:"red" "rgb(255, 0, 0)";
  check_color ~expected:"rgb(0 0 0)" ~optimized:"#000" "rgb(0, 0, 0)";
  check_color ~expected:"rgb(255 255 255)" ~optimized:"#fff"
    "rgb(255, 255, 255)";
  check_color ~expected:"rgb(128 128 128)" ~optimized:"gray"
    "rgb(128, 128, 128)";

  (* RGBA decodes to the modern rgb(... / alpha) node; optimize then folds to
     the shortest hex/named form. *)
  check_color ~expected:"rgb(255 0 0/.5)" ~optimized:"#ff000080"
    "rgba(255, 0, 0, 0.5)";
  check_color ~expected:"rgb(255 0 0/0)" ~optimized:"#f000" "rgba(255, 0, 0, 0)";
  check_color ~expected:"rgb(255 0 0/1)" ~optimized:"red" "rgba(255, 0, 0, 1)";
  check_color ~expected:"rgb(0 0 0/.25)" ~optimized:"#00000040"
    "rgba(0, 0, 0, 0.25)";
  check_color ~expected:"rgb(128 128 128/.75)" ~optimized:"#808080bf"
    "rgba(128, 128, 128, 0.75)";
  neg_cursor read_color "invalid";
  neg_cursor read_color "abc";
  neg_cursor read_color "#gg";
  check_color ~expected:"rgb(255 0 0)" ~optimized:"red" "rgb(256, 0, 0)";
  check_color ~expected:"hsl(1 50%50%)" ~optimized:"#bf4240"
    "hsl(361, 50%, 50%)";
  neg_cursor read_color "";
  (* Unknown color keyword *)
  neg_cursor read_color "notacolor"

let lossless_color () =
  decl_lossless ~prop:"color" ~into:"oklch(.552 .016 285.938)"
    "oklch(55.2% .016 285.938)";
  decl_lossless ~prop:"color" ~into:"color-mix(in oklab,red,#00f)"
    "color-mix(in oklab, red 50%, blue 50%)";
  decl_lossless ~prop:"color" ~into:"red" "rgb(255 0 0)";
  decl_lossless ~prop:"color" ~into:"#0003" "rgb(0 0 0 / .2)";
  (* The README claim's other half: --lossless is a --minify modifier, so
     without --minify pretty keeps the authored percentage spelling and the
     exact hue (only same-node leading zeros drop); default minify would round
     to 285.9. *)
  check_value_cursor "color" read_color pp_color ~minify:false
    ~expected:"oklch(55.2% .016 285.938)" "oklch(55.2% 0.016 285.938)"

(* Alpha is a colour channel like any other, so --lossless suppresses its
   rounding too: every colour function keeps the authored 0.74567. *)
let lossless_alpha () =
  decl_lossless ~prop:"color" ~into:"rgb(10 20 30/.74567)"
    "rgb(10 20 30 / 0.74567)";
  decl_lossless ~prop:"color" ~into:"hsl(200 50%40%/.74567)"
    "hsl(200 50% 40% / 0.74567)";
  decl_lossless ~prop:"color" ~into:"hwb(200 20%30%/.74567)"
    "hwb(200 20% 30% / 0.74567)";
  decl_lossless ~prop:"color" ~into:"oklch(.55432 .12276 180.4567/.74567)"
    "oklch(0.55432 0.12276 180.4567 / 0.74567)";
  decl_lossless ~prop:"color" ~into:"lch(54.321 100.456 274.456/.74567)"
    "lch(54.321 100.456 274.456 / 0.74567)";
  decl_lossless ~prop:"color" ~into:"oklab(.65432-.23456 .18901/.74567)"
    "oklab(0.65432 -0.23456 0.18901 / 0.74567)";
  decl_lossless ~prop:"color" ~into:"lab(54.321-60.456 70.789/.74567)"
    "lab(54.321 -60.456 70.789 / 0.74567)";
  decl_lossless ~prop:"color"
    ~into:"color(display-p3 .97654 .12345 .01789/.74567)"
    "color(display-p3 0.97654 0.12345 0.01789 / 0.74567)";
  (* Control: plain minify keeps the 3-decimal alpha fold. It is a deliberate
     minification - sRGB alpha resolves to 1/255 ~ 0.004 - and only --lossless
     opts out of it. *)
  decl_optimizes ~prop:"color" ~into:"#0a141ebe" "rgb(10 20 30 / 0.74567)";
  decl_optimizes ~prop:"color" ~into:"oklch(.554 .123 180.457/.746)"
    "oklch(0.55432 0.12276 180.4567 / 0.74567)";
  decl_optimizes ~prop:"color" ~into:"color(display-p3 .977 .123 .018/.746)"
    "color(display-p3 0.97654 0.12345 0.01789 / 0.74567)"

(* pp prints the alpha it is given; rounding it, dropping an opaque one and
   spelling a percentage as a number are the optimizer's, for every colour
   function alike. *)
let alpha_folds_in_optimize () =
  decl_optimizes ~prop:"color" ~held:"rgb(10 20 30/.74567)" ~into:"#0a141ebe"
    "rgb(10 20 30 / 0.74567)";
  decl_optimizes ~prop:"color" ~held:"oklch(.55432 .12276 180.4567/.74567)"
    ~into:"oklch(.554 .123 180.457/.746)"
    "oklch(0.55432 0.12276 180.4567 / 0.74567)";
  decl_optimizes ~prop:"color" ~held:"lab(50%none 30/1)" ~into:"lab(50 none 30)"
    "lab(50% none 30 / 1)";
  decl_optimizes ~prop:"color" ~held:"lab(50%none 30/40%)"
    ~into:"lab(50 none 30/.4)" "lab(50% none 30 / 40%)";
  decl_optimizes ~prop:"color" ~held:"oklch(50%none 30/1)"
    ~into:"oklch(.5 none 30)" "oklch(50% none 30 / 1)";
  decl_optimizes ~prop:"color" ~held:"oklab(50%none .1/.12345)"
    ~into:"oklab(.5 none .1/.123)" "oklab(50% none 0.1 / 0.12345)";
  check_value_cursor "color" read_color pp_color ~minify:false
    ~expected:"lab(50% 20 30 / 40%)" "lab(50% 20 30 / 40%)"

(* Not a roundtrip test *)
let test_color_oklch_printing () =
  let open Css.Values in
  let c = oklch 50.0 0.123 30.0 in
  let s = Css.Pp.to_string pp_color c in
  Alcotest.(check string) "oklch printing" "oklch(50% .123 30)" s;
  let dynamic =
    Oklch
      {
        l = Some (Var (var_ref "l"));
        c = Some (Axis 0.237);
        h = Unitless 25.;
        alpha = None;
      }
  in
  Alcotest.(check string)
    "a dynamic lightness keeps its following separator"
    "oklch(var(--l) .237 25)"
    (Css.Pp.to_string ~minify:true pp_color dynamic)

(* A [none] hue is a missing component, not the number zero: it stays [none]
   through printing, and the colour cannot fold to a hex because a hex would pin
   the hue that interpolation is meant to take from the other colour. *)
(* Not a roundtrip test *)
let test_color_oklch_none_hue () =
  let open Css.Values in
  let c = oklch_none_hue 55.6 0.0 in
  let s = Css.Pp.to_string pp_color c in
  Alcotest.(check string) "oklch none hue printing" "oklch(55.6% 0 none)" s;
  (* Optimize still folds the lightness to its shorter number spelling, but the
     colour stays an oklch(): a hex would pin the missing hue. *)
  check_color ~expected:"oklch(55.6%0 none)" ~optimized:"oklch(.556 0 none)"
    "oklch(55.6% 0 none)"

(* CSS Color 4 sec. 14.2: an out-of-sRGB-gamut colour still has a writable sRGB
   answer, reached by the sec. 14.2.2 binary search on chroma at constant
   lightness and hue. For oklch(.7 .35 150) the search stops at chroma .224,
   where the clipped colour is one just noticeable difference away, and clipping
   there gives #00c248. *)
(* Not a roundtrip test *)
let test_gamut_map_color () =
  let open Css.Values in
  let parse s =
    match Css.parse_color s with
    | Some c -> c
    | None -> Alcotest.failf "failed to parse: %s" s
  in
  let map s = Css.Pp.to_string pp_color (gamut_map_color (parse s)) in
  Alcotest.(check string)
    "out-of-gamut oklch maps into sRGB" "#00c248"
    (map "oklch(0.7 0.35 150)");
  Alcotest.(check string)
    "alpha rides through the mapping" "#00c24880"
    (map "oklch(0.7 0.35 150 / 0.5)");
  Alcotest.(check string)
    "an in-gamut colour keeps its bytes" "#0088cc" (map "#0088cc");
  let dynamic = parse "var(--brand)" in
  Alcotest.(check bool)
    "a colour that is not static is left alone" true
    (equal_color (gamut_map_color dynamic) dynamic);
  (* Mapping is a rendering answer, not a shorter spelling: minify keeps the
     authored colour. *)
  check_color ~expected:"oklch(.7 .35 150)" "oklch(0.7 0.35 150)"

(* CSS Color 4 sec. 4.1 gives [<alpha-value>] a slot in every functional colour
   notation and in none of the others: a hex spells its alpha as a fourth pair
   of digits, so it cannot hold [calc()] or a percentage, and a named colour has
   no channel at all. Setting an alpha on one of those therefore has to re-spell
   the colour in the sRGB notation that does carry the slot, keeping the
   channels the author wrote. The sRGB bytes are the ones the spec's named
   colour table gives, so [red] is [rgb(255 0 0 / .5)]. *)
(* Not a roundtrip test *)
let test_with_alpha () =
  let open Css.Values in
  let parse s =
    match Css.parse_color s with
    | Some c -> c
    | None -> Alcotest.failf "failed to parse: %s" s
  in
  let check name a b = Alcotest.(check bool) name true (equal_color a b) in
  check "a hex keeps its channels and gains the slot"
    (with_alpha (hex "#3b82f6") (Num 0.5))
    (rgb ~alpha:0.5 59 130 246);
  check "an authored hex spelling reads the same channels"
    (with_alpha (parse "#3B82F6") (Num 0.5))
    (rgb ~alpha:0.5 59 130 246);
  check "a named colour resolves to its sRGB channels"
    (with_alpha (color_name Red) (Num 0.5))
    (rgb ~alpha:0.5 255 0 0);
  check "transparent is rgb(0 0 0) with an alpha of its own"
    (with_alpha transparent (Num 0.5))
    (rgb ~alpha:0.5 0 0 0);
  check "an rgb() without an alpha gains one"
    (with_alpha (rgb 59 130 246) (Num 0.5))
    (rgb ~alpha:0.5 59 130 246);
  (* A notation that already carries the slot keeps its own channels and
     notation: only the alpha moves. *)
  check "an alpha already written is replaced"
    (with_alpha (rgb ~alpha:0.2 59 130 246) (Num 0.5))
    (rgb ~alpha:0.5 59 130 246);
  check "an oklch() alpha is replaced in place"
    (with_alpha (parse "oklch(.5 .1 200/.2)") (Num 0.5))
    (parse "oklch(.5 .1 200/.5)");
  check "an oklch() without an alpha gains one"
    (with_alpha (parse "oklch(.5 .1 200)") (Num 0.5))
    (parse "oklch(.5 .1 200/.5)");
  (* [light-dark()] resolves to exactly one of its two arguments, so the colour
     with an alpha is the one whose arguments both carry it. *)
  check "light-dark() carries the alpha into both arguments"
    (with_alpha (Light_dark (hex "#3b82f6", hex "#000000")) (Num 0.5))
    (Light_dark (rgb ~alpha:0.5 59 130 246, rgb ~alpha:0.5 0 0 0));
  (* A colour whose channels are only known at used-value time has no channel to
     write, the same answer {!gamut_map_color} gives for one. *)
  check "a var() colour is left alone"
    (with_alpha (parse "var(--brand)") (Num 0.5))
    (parse "var(--brand)");
  check "currentcolor is left alone"
    (with_alpha current_color (Num 0.5))
    current_color

(* The rule [Declaration.hash] holds, one type down: a value that minifies to the
   text another value minifies to has to hash the same, or a table keyed on the
   fingerprint files one colour under two keys. As there, the rule is stated over
   the canonicalised node - [normalize_color] is the pass that gets a colour
   there - and equality is the finer relation, true for every pair below too.

   CSS Color 4 sec. 6.1 gives [red] the sRGB bytes 255, 0, 0, and sec. 4.1 says
   the functional notations name a colour by those same channels: [red],
   [#f00], [#ff0000] and [rgb(255 0 0)] are four spellings of one colour, so
   they are one node once canonicalised. *)
(* Not a roundtrip test *)
let test_hash_color () =
  let open Css.Values in
  let parse s =
    match Css.parse_color s with
    | Some c -> normalize_color c
    | None -> Alcotest.failf "failed to parse: %s" s
  in
  let text c = Css.Pp.to_string ~minify:true pp_color c in
  let same_text_same_hash label a b =
    Alcotest.(check string) (label ^ ": one minified text") (text a) (text b);
    Alcotest.(check int) (label ^ ": one hash") (hash_color a) (hash_color b);
    Alcotest.(check bool) (label ^ ": one colour") true (equal_color a b)
  in
  let red = parse "red" in
  same_text_same_hash "the three-digit hex" red (parse "#f00");
  same_text_same_hash "the six-digit hex" red (parse "#ff0000");
  same_text_same_hash "the sRGB function" red (parse "rgb(255 0 0)");
  same_text_same_hash "the legacy comma form" red (parse "rgba(255, 0, 0, 1)");
  (* Equal colours hash alike, whatever else they hold. *)
  let equal_pairs =
    [
      (hex "#3b82f6", hex "#3b82f6");
      (rgb ~alpha:0.5 1 2 3, rgb ~alpha:0.5 1 2 3);
      (parse "oklch(.5 .1 200/.2)", parse "oklch(.5 .1 200/.2)");
      (color_name Red, color_name Red);
      ( parse "color-mix(in oklab, red, blue)",
        parse "color-mix(in oklab, red, blue)" );
      (current_color, current_color);
    ]
  in
  let disagreeing =
    List.filter_map
      (fun (a, b) ->
        if equal_color a b && hash_color a <> hash_color b then Some (text a)
        else None)
      equal_pairs
  in
  Alcotest.(check (list string)) "equal colours hash alike" [] disagreeing;
  (* A hash that answered the same for every colour would satisfy the rules
     above and be useless, so pin that it separates the colours it can. *)
  Alcotest.(check bool)
    "two colours are not one bucket" false
    (hash_color (hex "#3b82f6") = hash_color (hex "#f63b82"))

(* Not a roundtrip test *)
let test_color_mix_printing () =
  let open Css.Values in
  let c1 = rgb 255 0 0 in
  let c2 = rgb 0 0 255 in
  let mix = color_mix ~in_space:Display_p3 ~percent1:30. ~percent2:70. c1 c2 in
  let s = Css.Pp.to_string pp_color mix in
  Alcotest.(check string)
    "color-mix printing"
    "color-mix(in display-p3, rgb(255 0 0) 30%, rgb(0 0 255) 70%)" s

let test_color_space () =
  check_color_space "srgb";
  check_color_space "display-p3";
  check_color_space "rec2020";
  neg_cursor read_color_space "invalid";
  neg_cursor read_color_space "abc";
  neg_cursor read_color_space ""

let test_hue () =
  (* A bare hue is degrees (CSS Color 4, the [<hue>] type), but [180] is another
     node than [180deg]; normalize drops the unit, the printer writes it. *)
  check_hue "180deg";
  check_hue ~expected:".5turn" "0.5turn";
  check_hue "200grad";
  check_hue "3.14159rad";
  neg_cursor read_hue "invalid";
  neg_cursor read_hue "abc";
  check_hue "180";
  neg_cursor read_hue ""

let test_color_name () =
  check_color_name "red";
  check_color_name "blue";
  check_color_name "rebeccapurple";
  neg_cursor read_color_name "invalid";
  neg_cursor read_color_name "notacolor";
  neg_cursor ~allow_partial:true read_color_name "123";
  neg_cursor read_color_name ""

(* CSS Color 4 sec. 6.1, the whole named-colour set, written out here rather
   than derived from the library so it can serve as the oracle: every name
   [pp_color_name] prints must read back through [read_color_name], and must
   read back as the constructor that prints it - [grey] is [Grey], not the
   [Gray] that prints [gray]. *)
let css_color_names =
  [
    "red";
    "blue";
    "green";
    "white";
    "black";
    "yellow";
    "cyan";
    "magenta";
    "gray";
    "grey";
    "orange";
    "purple";
    "pink";
    "silver";
    "maroon";
    "fuchsia";
    "lime";
    "olive";
    "navy";
    "teal";
    "aqua";
    "aliceblue";
    "antiquewhite";
    "aquamarine";
    "azure";
    "beige";
    "bisque";
    "blanchedalmond";
    "blueviolet";
    "brown";
    "burlywood";
    "cadetblue";
    "chartreuse";
    "chocolate";
    "coral";
    "cornflowerblue";
    "cornsilk";
    "crimson";
    "darkblue";
    "darkcyan";
    "darkgoldenrod";
    "darkgray";
    "darkgreen";
    "darkgrey";
    "darkkhaki";
    "darkmagenta";
    "darkolivegreen";
    "darkorange";
    "darkorchid";
    "darkred";
    "darksalmon";
    "darkseagreen";
    "darkslateblue";
    "darkslategray";
    "darkslategrey";
    "darkturquoise";
    "darkviolet";
    "deeppink";
    "deepskyblue";
    "dimgray";
    "dimgrey";
    "dodgerblue";
    "firebrick";
    "floralwhite";
    "forestgreen";
    "gainsboro";
    "ghostwhite";
    "gold";
    "goldenrod";
    "greenyellow";
    "honeydew";
    "hotpink";
    "indianred";
    "indigo";
    "ivory";
    "khaki";
    "lavender";
    "lavenderblush";
    "lawngreen";
    "lemonchiffon";
    "lightblue";
    "lightcoral";
    "lightcyan";
    "lightgoldenrodyellow";
    "lightgray";
    "lightgreen";
    "lightgrey";
    "lightpink";
    "lightsalmon";
    "lightseagreen";
    "lightskyblue";
    "lightslategray";
    "lightslategrey";
    "lightsteelblue";
    "lightyellow";
    "limegreen";
    "linen";
    "mediumaquamarine";
    "mediumblue";
    "mediumorchid";
    "mediumpurple";
    "mediumseagreen";
    "mediumslateblue";
    "mediumspringgreen";
    "mediumturquoise";
    "mediumvioletred";
    "midnightblue";
    "mintcream";
    "mistyrose";
    "moccasin";
    "navajowhite";
    "oldlace";
    "olivedrab";
    "orangered";
    "orchid";
    "palegoldenrod";
    "palegreen";
    "paleturquoise";
    "palevioletred";
    "papayawhip";
    "peachpuff";
    "peru";
    "plum";
    "powderblue";
    "rebeccapurple";
    "rosybrown";
    "royalblue";
    "saddlebrown";
    "salmon";
    "sandybrown";
    "seagreen";
    "seashell";
    "sienna";
    "skyblue";
    "slateblue";
    "slategray";
    "slategrey";
    "snow";
    "springgreen";
    "steelblue";
    "tan";
    "thistle";
    "tomato";
    "turquoise";
    "violet";
    "wheat";
    "whitesmoke";
    "yellowgreen";
  ]

let color_name_totality () =
  Alcotest.(check int)
    "the oracle lists every CSS named colour" 148
    (List.length css_color_names);
  List.iter (fun name -> check_color_name ~roundtrip:true name) css_color_names

(* [minify_color] keeps the name when it is no longer than the [#hex] it would
   print instead, so a six-letter name always beats a six-digit hex. The
   inversion has to agree: these seven fold, the equal-length ties below it do
   not. *)
let hex_folds_to_shorter_name () =
  check_color ~optimized:"bisque" "#ffe4c4";
  check_color ~optimized:"indigo" "#4b0082";
  check_color ~optimized:"orchid" "#da70d6";
  check_color ~optimized:"salmon" "#fa8072";
  check_color ~optimized:"sienna" "#a0522d";
  check_color ~optimized:"tomato" "#ff6347";
  check_color ~optimized:"violet" "#ee82ee";
  (* The same colour written as a function reaches the fold too. *)
  check_color ~optimized:"bisque" "rgb(255 228 196)";
  (* A name longer than its hex keeps the hex: the tie is not broken the other
     way. *)
  check_color "#00f";
  check_color "#f0f";
  check_color "#a9a9a9"

let test_alpha () =
  (* pp preserves percentage alpha spelling; optimize owns percentage->number
     conversion in colour contexts. *)
  check_alpha ~expected:".5" "0.5";
  check_alpha "50%";
  decl_optimizes ~prop:"color" ~into:"#00000080" "rgb(0 0 0 / 50%)";
  check_alpha "1";
  check_alpha "0";
  neg_cursor read_alpha "invalid";
  neg_cursor read_alpha "abc";
  check_alpha ~expected:"1" "1.5";
  check_alpha ~expected:"0" "-0.5";
  check_alpha ~expected:"100%" "150%";
  decl_optimizes ~prop:"color" ~into:"#000" "rgb(0 0 0 / 150%)";
  (* CSS Values 4 sec. 10.10.1: an alpha calc() resolves - a scaled or added
     alpha folds, and a percentage alpha that reaches 100% drops the channel. *)
  decl_optimizes ~prop:"color" ~into:"#ff000080" "rgb(255 0 0 / calc(0.5 * 1))";
  decl_optimizes ~prop:"color" ~into:"#ff00004d"
    "rgb(255 0 0 / calc(0.2 + 0.1))";
  decl_optimizes ~prop:"color" ~into:"red" "rgb(255 0 0 / calc(50% * 2))";
  neg_cursor read_alpha "1px"

let test_hue_interpolation () =
  check_hue_interpolation "shorter";
  check_hue_interpolation "longer";
  check_hue_interpolation "increasing";
  check_hue_interpolation "decreasing";
  neg_cursor read_hue_interpolation "invalid";
  neg_cursor read_hue_interpolation "abc";
  neg_cursor read_hue_interpolation ""

let test_component () =
  (* Component tests - various color component values *)
  (* [50%] is [.5] in a [color()] channel (CSS Color 4, the [color()] function), but another
     node: normalize scales it, the printer writes it. *)
  check_component "50%";
  check_component "128";
  check_component ~expected:".5" "0.5";
  neg_cursor read_component "invalid";
  neg_cursor read_component "abc";
  check_component ~expected:"0" "-1";
  (* Clamped in output *)
  check_component ~expected:"255" "256";
  (* Clamped in output *)
  check_component ~expected:"100%" "150%" (* Clamped in output *)

let test_channel () =
  check_channel "255";
  check_channel "50%";
  check_channel ~expected:".5" "0.5";
  neg_cursor read_channel "invalid";
  neg_cursor read_channel "abc";
  check_channel ~expected:"255" "256";
  check_channel ~expected:"0" "-1";
  check_channel ~expected:"100%" "150%";
  (* CSS Color 4 sec. 5.1 rounds an out-of-precision channel towards +infinity,
     which is nearest-with-ties-up rather than a ceiling. *)
  check_channel ~expected:"127" "127.2";
  check_channel ~expected:"128" "127.6";
  check_channel ~expected:"128" "127.5";
  check_channel ~expected:"127" "126.5";
  check_channel ~expected:"calc(sibling-index()*10)"
    "calc(sibling-index() * 10)";
  neg_cursor read_channel ""

let test_axis () =
  check_axis "12.5";
  check_axis ~expected:"-.5" "-0.5";
  check_axis ~expected:"calc(sibling-index()*.01)"
    "calc(sibling-index() * 0.01)";
  check_axis ~expected:"calc(sibling-count()*1%)" "calc(sibling-count() * 1%)";
  (* Only the colour function names the scale a percentage reads at. *)
  neg_cursor read_axis "10%";
  neg_cursor read_axis "1deg";
  neg_cursor read_axis "calc(sibling-index() * 1deg)"

let test_rgb () =
  (* RGB channel values *)
  check_rgb "255 0 0";
  check_rgb "128 128 128";
  check_rgb "0 255 0";
  check_rgb ~expected:"50%0%100%" "50% 0% 100%";
  check_rgb ~expected:"255 50%0" "255 50% 0";
  (* RGB with variables *)
  check_rgb "var(--r) 0 0";
  check_rgb "var(--rgb-channels)";
  neg_cursor read_rgb "invalid";
  neg_cursor read_rgb "abc";
  neg_cursor read_rgb "";
  neg_cursor read_rgb "255"

let test_system_color () =
  check_system_color ~expected:"accentcolor" "AccentColor";
  check_system_color ~expected:"canvastext" "CanvasText";
  check_system_color ~expected:"highlight" "Highlight";
  check_system_color ~expected:"buttonface" "ButtonFace";
  check_system_color ~expected:"field" "Field";
  neg_cursor read_system_color "";
  neg_cursor read_system_color "invalid-color"

let spec_values_color_current () =
  check_color ~expected:"oklch(50%.2 none)" ~optimized:"oklch(.5 .2 none)"
    "oklch(50% 0.2 none)";
  check_color ~optimized:"rgb(from #639 r g b)" "rgb(from rebeccapurple r g b)";
  check_color ~expected:"contrast-color(white)"
    ~optimized:"contrast-color(#fff)" "contrast-color(white)";
  check_color ~expected:"light-dark(black,white)"
    ~optimized:"light-dark(#000,#fff)" "light-dark(black, white)";
  check_duration ~expected:"calc(sibling-index()*100ms)"
    "calc(sibling-index() * 100ms)";
  neg_cursor read_color "rgb(from r g b)";
  neg_cursor read_color "contrast-color()";
  neg_cursor read_color "light-dark(black)"

let spec_color5_function_edges () =
  check_color ~expected:"lab(50%10 20)" ~optimized:"lab(50 10 20)"
    "lab(50% 10 20)";
  check_color ~expected:"lch(50%20 30)" ~optimized:"lch(50 20 30)"
    "lch(50% 20 30)";
  check_color ~expected:"oklab(50%.1 .2)" ~optimized:"oklab(.5 .1 .2)"
    "oklab(50% 0.1 0.2)";
  check_color ~expected:"oklch(50%.1 20/.5)" ~optimized:"oklch(.5 .1 20/.5)"
    "oklch(50% 0.1 20 / 0.5)";
  (* CSS Color 4 sec. 9.2/9.3: an oklab/oklch lightness number out of [0,1]
     clamps (like lab/lch on 0-100), instead of dropping the declaration. *)
  check_color ~expected:"oklch(1 .1 30)" "oklch(1.5 0.1 30)";
  check_color ~expected:"oklch(0 .1 30)" "oklch(-0.5 0.1 30)";
  check_color ~expected:"oklab(0 .1 .1)" "oklab(-1 0.1 0.1)";
  check_color ~expected:"color(srgb 1 0 0/.5)" "color(srgb 1 0 0 / 0.5)";
  check_color ~expected:"color(rec2020 .1 .2 .3)" "color(rec2020 0.1 0.2 0.3)";
  check_color ~expected:"color-mix(in lch longer hue,red 30%,blue)"
    ~optimized:"color-mix(in lch longer hue,red 30%,#00f)"
    "color-mix(in lch longer hue, red 30%, blue)";
  check_color ~expected:"color-mix(in hsl shorter hue,red,blue 40%)"
    ~optimized:"color-mix(in hsl,red,#00f 40%)"
    "color-mix(in hsl shorter hue, red, blue 40%)";
  (* CSS Color 4 sec. 9.2/9.3: lab/lch lightness uses a 0-100 number scale (a
     bare number L and the same number as a percentage are equal), so mixing two
     L=70 colours keeps L=70, not 70*100. *)
  check_color ~expected:"color-mix(in lch,lch(70 50 30),lch(70 50 60))"
    ~optimized:"lch(70 50 45)" "color-mix(in lch, lch(70 50 30), lch(70 50 60))";
  check_color ~expected:"color-mix(in lab,lab(50 10 10),lab(70-10 5))"
    ~optimized:"lab(60 0 6%)" "color-mix(in lab, lab(50 10 10), lab(70 -10 5))";
  (* CSS Color 5 sec. 3: the default hue interpolation is shorter; mixing hues
     350 and 10 takes the 20-degree arc through 0, not the linear average
     180. *)
  check_color ~expected:"color-mix(in oklch,oklch(.7 .15 350),oklch(.7 .15 10))"
    ~optimized:"oklch(.7 .15 0)"
    "color-mix(in oklch, oklch(0.7 0.15 350), oklch(0.7 0.15 10))";
  check_color ~expected:"color-mix(in lch,lch(70 50 350),lch(70 50 10))"
    ~optimized:"lch(70 50 0)" "color-mix(in lch, lch(70 50 350), lch(70 50 10))";
  (* CSS Color 5 (ED) sec. 3 takes any number of [<color> && <percentage>?]
     items, and sec. 3.3 mixes them in order, each into the result so far. A mix
     of three keeps all three; folding the first two alone loses the third. *)
  check_color ~expected:"color-mix(in srgb,red,blue,green)"
    ~optimized:"color-mix(in srgb,red,#00f,green)"
    "color-mix(in srgb, red, blue, green)";
  check_color ~expected:"color-mix(in srgb,red 20%,blue,green 30%)"
    ~optimized:"color-mix(in srgb,red 20%,#00f,green 30%)"
    "color-mix(in srgb, red 20%, blue, green 30%)";
  (* The list is [#], so one item is a mix too. Sec. 3.3 takes its colour,
     converted to the interpolation space, with its alpha scaled by what the
     percentage leaves over. Firefox reads it from 150. *)
  check_color ~expected:"color-mix(in srgb,blue)"
    ~optimized:"color-mix(in srgb,#00f)" "color-mix(in srgb, blue)";
  check_color ~expected:"color-mix(in srgb,blue 40%)"
    ~optimized:"color-mix(in srgb,#00f 40%)" "color-mix(in srgb, blue 40%)";
  (* CSS Color 4 sec. 13.3: [color-mix(in srgb, ...)] interpolates premultiplied
     channels then un-premultiplies by the interpolated alpha; the <100%-sum
     scaling applies only to the result alpha. *)
  (* Opaque 50/50: straight average. *)
  check_color ~expected:"color-mix(in srgb,#fff 25%,#000 75%)"
    ~optimized:"color(srgb .25 .25 .25)"
    "color-mix(in srgb, #fff 25%, #000 75%)";
  (* A transparent component must not bleed its zero channels: un-premultiply
     restores the opaque operand's colour, only the alpha halves. *)
  check_color ~expected:"color-mix(in srgb,#944a4b 50%,#0000)"
    ~optimized:"color(srgb .58 .29 .294/.5)"
    "color-mix(in srgb, #944a4b 50%, #0000)";
  check_color ~expected:"color-mix(in srgb,#0000,red)"
    ~optimized:"color(srgb 1 0 0/.5)" "color-mix(in srgb, #0000, red)";
  check_color ~expected:"color-mix(in srgb,transparent,red)"
    ~optimized:"color(srgb 1 0 0/.5)" "color-mix(in srgb, transparent, red)";
  (* Sec. 13.3 premultiplication applies in every interpolation space, not just
     sRGB. Mixing #0088cc 50% with transparent must restore #0088cc at half
     alpha in oklab/oklch/lab/lch too, never bleed transparent's zero
     coordinates in and darken the result. Each takes the shortest spelling that
     paints the mix's bytes: Chromium 153 paints the mix and each spelling below
     alike, as (0,135,203) at alpha 128 on a canvas. *)
  check_color ~expected:"color-mix(in oklab,#08c 50%,transparent)"
    ~optimized:"oklab(.6-.0673-31%/.5)"
    "color-mix(in oklab, #0088cc 50%, transparent)";
  check_color ~expected:"color-mix(in oklch,#08c 50%,transparent)"
    ~optimized:"oklch(.6 .141 241.5/.5)"
    "color-mix(in oklch, #0088cc 50%, transparent)";
  (* With the Editor's Draft D50 white the mix is lab(53.287 -12.256 -44.558),
     sRGB red 0 on the gamut edge: the nearest decimal (53.3 -12.3 -44.6) leaves
     the gamut by a byte, and (53.3 -12.3 -44.5) paints (0,136,204). *)
  check_color ~expected:"color-mix(in lab,#08c 50%,transparent)"
    ~optimized:"lab(53.3-12.3-44.5/.5)"
    "color-mix(in lab, #0088cc 50%, transparent)";
  (* The hue is the one the D50 white of CSS Color 4 (Editor's Draft) sec. 2, x
     0.3457 and y 0.3585, gives: 254.621, which paints as 254.6 does. *)
  check_color ~expected:"color-mix(in lch,#08c 50%,transparent)"
    ~optimized:"lch(53.3 46.2 254.6/.5)"
    "color-mix(in lch, #0088cc 50%, transparent)";
  (* No explicit percentage: the 50/50 default restores the colour the same
     way. *)
  check_color ~expected:"color-mix(in oklab,#08c,transparent)"
    ~optimized:"oklab(.6-.0673-31%/.5)"
    "color-mix(in oklab, #0088cc, transparent)";
  (* A zero-chroma operand (transparent) has a powerless hue in the polar spaces
     (sec. 4.4.1): it carries the opaque operand's hue over instead of
     interpolating toward an undefined angle, so red at half alpha stays red.
     Red's chroma sits on the sRGB gamut edge, and [.258] would leave it, where
     CSS Color 4 sec. 14.2 gamut maps rather than clips, so the fourth decimal
     stays. The hue takes two decimals: Chromium 153 paints the mix and
     [oklch(.628 .2577 29.24/.5)] alike, as (255,0,0) at alpha 128. *)
  check_color ~expected:"color-mix(in oklch,red 50%,transparent)"
    ~optimized:"oklch(.628 .2577 29.24/.5)"
    "color-mix(in oklch, red 50%, transparent)";
  (* Typed lab-family operands with partial alpha route through the
     premultiplied path too: mixing a colour 50% with a fully transparent one
     restores it at half alpha. *)
  check_color ~expected:"color-mix(in oklab,oklab(60%.1-.1),oklab(30%0 0/0))"
    ~optimized:"oklab(.6 .1-.1/.5)"
    "color-mix(in oklab, oklab(60% 0.1 -0.1), oklab(30% 0 0 / 0))";
  (* Percentages summing to <100% scale only the result alpha (here 60%), not
     the colour channels. *)
  check_color ~expected:"color-mix(in srgb,red 30%,blue 30%)"
    ~optimized:"color(srgb .5 0 .5/.6)" "color-mix(in srgb, red 30%, blue 30%)";
  (* A modern-space argument resolves and the mix folds in a single pass
     (idempotent minify), not only once both operands are already hex. Chromium
     153 paints the mix and [color(srgb .58 .295 .25/.5)] alike, as (147,76,64)
     at alpha 128. *)
  check_color ~expected:"color-mix(in srgb,oklch(50%.1 30) 50%,transparent)"
    ~optimized:"color(srgb .58 .295 .25/.5)"
    "color-mix(in srgb, oklch(50% 0.1 30) 50%, transparent)";
  check_color ~expected:"color-mix(in oklab,var(--a),var(--b))"
    ~optimized:"color-mix(in oklab,var(--a),var(--b))"
    "color-mix(in oklab, var(--a), var(--b))";
  check_color ~expected:"color-mix(var(--a),var(--b))"
    "color-mix(var(--a), var(--b))";
  neg_cursor read_color "lab(50% 10)";
  neg_cursor read_color "lch(50% 20)";
  neg_cursor read_color "oklch(50% .1 20 /)";
  neg_cursor read_color "color(unknown 1 0 0)";
  neg_cursor read_color "color-mix(in, red, blue)";
  neg_cursor read_color "color-mix(in srgb red blue)"

let spec_color5_srgb_float_mix () =
  (* CSS Color 5 sec. 3: convert modern operands to floating-point sRGB,
     interpolate there, and quantise only the result. The mix is color(srgb
     .209263 .222089 .257506), and Chromium 153 paints the shorter color(srgb
     .209 .223 .26) as (53,57,66) as it does the mix. *)
  check_color ~expected:"color-mix(in srgb,oklch(13%7%261.692),white 20%)"
    ~optimized:"color(srgb .209 .223 .26)"
    "color-mix(in srgb, oklch(13% .028 261.692), white 20%)";
  (* A nearby result that does not cross a byte-rounding boundary. *)
  check_color ~expected:"color-mix(in srgb,oklch(13%7%261.692),white 90%)"
    ~optimized:"color(srgb .901 .903 .907)"
    "color-mix(in srgb, oklch(13% .028 261.692), white 90%)";
  (* Premultiplication restores the transparent operand's partner channels; the
     40% percentage sum scales the resulting alpha to 10%. Chromium 153 paints
     the mix and [color(srgb .01 .028 .07/.1)] alike, as (0,10,20) at alpha
     26. *)
  check_color
    ~expected:"color-mix(in srgb,oklch(13%7%261.692/.5) 20%,transparent 20%)"
    ~optimized:"color(srgb .01 .028 .07/.1)"
    "color-mix(in srgb, oklch(13% .028 261.692 / .5) 20%, transparent 20%)"

(* CSS Color 5 sec. 3: the result of [color-mix()] is a colour in the named
   interpolation space, and CSS Color 4 sec. 10.1 keeps [color()] coordinates
   unclamped, so a mix that lands outside the sRGB gamut is still a value the
   fold can name - [color(srgb ...)] - not a reason to leave the [color-mix()]
   standing for the browser to recompute. The coefficients are the CSS Color 4
   sec. 19 reference conversions of each operand into sRGB, mixed premultiplied
   per sec. 13.3. Gamut mapping the result (sec. 14.2) is a rendering answer,
   not this value, so the fold must not reach for it. *)
let spec_color5_mix_out_of_srgb_gamut () =
  (* Display-P3 red is outside sRGB on the red axis and below zero on the other
     two. *)
  check_color
    ~expected:"color-mix(in srgb,color(display-p3 1 0 0) 50%,transparent)"
    ~optimized:"color(srgb 1.093-.227-.15/.5)"
    "color-mix(in srgb, color(display-p3 1 0 0) 50%, transparent)";
  (* The same holds for the other predefined RGB spaces and for XYZ: nothing
     here is specific to one [color()] space. *)
  check_color
    ~expected:"color-mix(in srgb,color(a98-rgb .2 .4 .6) 50%,transparent)"
    ~optimized:"color(srgb -.115 .401 .613/.5)"
    "color-mix(in srgb, color(a98-rgb 0.2 0.4 0.6) 50%, transparent)";
  check_color ~expected:"color-mix(in srgb,color(xyz .2 .3 .4) 50%,transparent)"
    ~optimized:"color(srgb -.115 .654 .644/.5)"
    "color-mix(in srgb, color(xyz 0.2 0.3 0.4) 50%, transparent)";
  (* Nor to [color()]: an [oklch()] operand whose mix leaves the gamut was held
     back by the same rule. *)
  check_color ~expected:"color-mix(in srgb,oklch(70%.15 200) 50%,transparent)"
    ~optimized:"color(srgb -.317 .724 .764/.5)"
    "color-mix(in srgb, oklch(70% 0.15 200) 50%, transparent)"

(* CSS Color 5 sec. 3 <rectangular-color-space>: [srgb], [srgb-linear],
   [display-p3], [a98-rgb], [prophoto-rgb], [rec2020], [lab], [oklab], [xyz],
   [xyz-d50] and [xyz-d65] are all interpolation spaces. Mixing red and blue in
   each folds to the colour the CSS Color 4 sec. 19 conversions give, a
   [color()] in that space (a mix is never a legacy colour, sec. 13.3), unless
   the mix prints shorter. *)
let spec_color5_mix_rectangular_spaces () =
  check_color ~expected:"color-mix(in srgb-linear,red,blue)"
    ~optimized:"color(srgb-linear .5 0 .5)"
    "color-mix(in srgb-linear, red, blue)";
  (* Red and blue in an XYZ space need six decimals to stay within the budget,
     which print longer than the mix. *)
  check_color ~expected:"color-mix(in xyz,red,blue)"
    ~optimized:"color-mix(in xyz,red,#00f)" "color-mix(in xyz, red, blue)";
  check_color ~expected:"color-mix(in xyz-d65,red,blue)"
    ~optimized:"color-mix(in xyz,red,#00f)" "color-mix(in xyz-d65, red, blue)";
  (* Chromium 153 paints this mix 188,0,188 on a canvas and [color(xyz-d50 .29
     .142 .364)] 188,1,188. The green channel the mix computes to lies on the
     sRGB gamut edge, so the rounding that keeps both verdicts, [.2896 .1416
     .364], prints longer than the mix. *)
  check_color ~expected:"color-mix(in xyz-d50,red,blue)"
    ~optimized:"color-mix(in xyz-d50,red,#00f)"
    "color-mix(in xyz-d50, red, blue)";
  (* Chromium 153 paints the mix and [color(display-p3 .458 .1 .55)] both
     128,10,145 on a canvas. *)
  check_color ~expected:"color-mix(in display-p3,red,blue)"
    ~optimized:"color(display-p3 .458 .1 .55)"
    "color-mix(in display-p3, red, blue)";
  (* Chromium 153 paints the mix 128,0,128 and its rounding [color(a98-rgb .43 0
     .491)] 129,0,129. *)
  check_color ~expected:"color-mix(in a98-rgb,red,blue)"
    ~optimized:"color-mix(in a98-rgb,red,#00f)"
    "color-mix(in a98-rgb, red, blue)";
  (* Chromium 153 paints the mix and [color(prophoto-rgb .519 .2066 .514)] both
     186,3,157, and [color(prophoto-rgb .519 .207 .514)] 186,4,157. *)
  check_color ~expected:"color-mix(in prophoto-rgb,red,blue)"
    ~optimized:"color(prophoto-rgb .519 .2066 .514)"
    "color-mix(in prophoto-rgb, red, blue)";
  (* Red and blue in rec2020 also leave the sRGB gamut, so the mix keeps its
     space rather than folding to a clip. *)
  check_color ~expected:"color-mix(in rec2020,red,blue)"
    ~optimized:"color(rec2020 .48 .141 .51)" "color-mix(in rec2020, red, blue)";
  (* Half-strength Display-P3 primaries stay outside sRGB, so the mix keeps the
     interpolation space it was asked for. *)
  check_color
    ~expected:
      "color-mix(in display-p3,color(display-p3 1 0 0),color(display-p3 0 0 1))"
    ~optimized:"color(display-p3 .5 0 .5)"
    "color-mix(in display-p3, color(display-p3 1 0 0), color(display-p3 0 0 1))"

let spec_color_invalid_mutation_matrix () =
  List.iter
    (fun input -> neg_cursor read_color input)
    [
      "#12";
      "#12345";
      "#123456789";
      "#ggg";
      "rgb()";
      "rgb(1 2)";
      "rgb(1, 2 3)";
      "rgb(1 2 3 4)";
      "hsl(0 50)";
      "hsl(0, 50%, 50% 1)";
      "hwb(0 0%)";
      "hwb(0 0% 0% 0%)";
      "lab(50% 10)";
      "lab(50% 10 20 30)";
      "lch(50% 20)";
      "oklab(50% .1)";
      "oklch(50% .1 20 /)";
      "color()";
      "color(display-p3 1 0)";
      "color(unknown 1 0 0)";
      "color(display-p3 1 0 0 1 2)";
      "color-mix(in srgb, red,)";
      "color-mix(in srgb, red 20% 30%, blue)";
      "light-dark(black)";
      "light-dark(black, white, red)";
      "rgb(from red r g)";
      "rgb(from red r g b extra)";
      "contrast-color()";
      "transparent()";
      "currentColor()";
      "rgb(255, 0, 0 / 50%)";
      "rgb(255 0 0, 50%)";
      "hsl(0deg, 50% 50%)";
      "hsl(0 50% 50%, .5)";
      "hwb(0deg, 0%, 0%)";
      "lab(50% 10px 20)";
      "lch(50% red 30)";
      "oklab(50% .1px .2)";
      "oklch(50% .1 red)";
      "color(srgb 1 0 / .5)";
      "color(srgb 1 0 0 / / .5)";
      "color-mix(in bogus, red, blue)";
      "color-mix(in srgb, red -10%, blue)";
      "color-mix(in srgb, red 110%, blue)";
      "light-dark()";
      "rgb(from red r g b /)";
    ]

(* CSS Color 4 sec. 13.3 interpolates two legacy sRGB colours (hex, named,
   [rgb()], [hsl()], [hwb()]) in sRGB and any other pair in Oklab, and sec. 13.4
   gives a [none] component the other colour's. Chromium 153 paints the middle
   of [linear-gradient(to right,color(srgb 1 0 0),color(srgb 0 0 1))] as
   (139,83,162) and of [linear-gradient(to right,red,#00f)] as (127,0,128), and
   a transition from [rgb(none 0 0)] to [red] passes through a colour no
   transition from [#000] reaches. Any colour value can be interpolated, so a
   fold keeps the class and the [none]. *)
let fold_keeps_interpolation_class () =
  let optimizes ~into input = decl_optimizes ~prop:"color" ~into input in
  optimizes ~into:"color(srgb 1 0 0)" "color(srgb 1 0 0)";
  optimizes ~into:"color(srgb 1 0 0/.5)" "color(srgb 1 0 0 / 0.5)";
  optimizes ~into:"oklch(.5 .2 30)" "oklch(50% 0.2 30)";
  optimizes ~into:"oklab(.5 .1-.05)" "oklab(50% 0.1 -0.05)";
  optimizes ~into:"lch(50 40 120)" "lch(50% 40 120)";
  optimizes ~into:"lab(50 40 30)" "lab(50% 40 30)";
  (* An all-[none] OKLab at zero alpha is not [transparent]: its axes take the
     other colour's in a transition. *)
  optimizes ~into:"oklab(0 none none/0)" "oklab(0% none none / 0)";
  optimizes ~into:"rgb(none 0 0)" "rgb(none 0 0)";
  (* Chromium 153 transitions [hsl(none 100% 50%)] to [hsl(120 100% 50%)]
     through [oklab(.747 -.004 .153)] and [red] through [rgb(128,128,0)];
     [hsl(120 none 50%)] and [hwb(none 10% 10%)] part from [gray] and [#e61a1a]
     the same way. *)
  optimizes ~into:"hsl(none 100%50%)" "hsl(none 100% 50%)";
  optimizes ~into:"hsl(120 none 50%)" "hsl(120 none 50%)";
  optimizes ~into:"hwb(none 10%10%)" "hwb(none 10% 10%)";
  (* A legacy colour still takes its shortest legacy spelling. *)
  optimizes ~into:"red" "rgb(255 0 0)";
  optimizes ~into:"#206060" "hsl(180deg 50% 25%)";
  (* CSS Color 5 sec. 3: a mix is a colour in its interpolation space, and an
     sRGB one is a [color(srgb ...)]; Chromium 153 computes [color-mix(in
     srgb,red,blue)] as [color(srgb 0.5 0 0.5)]. *)
  optimizes ~into:"color(srgb .5 0 .5)" "color-mix(in srgb, red, blue)";
  (* CSS Color 5 sec. 4.1: [color(from <origin> srgb r g b)] is a [color(srgb
     ...)] too. *)
  optimizes ~into:"color(srgb 1 0 0)" "color(from red srgb r g b)";
  (* In a gradient the stops keep their class, so the gradient keeps its
     interpolation space. *)
  decl_optimizes ~prop:"background-image"
    ~into:"linear-gradient(color(srgb 1 0 0),color(srgb 0 0 1))"
    "linear-gradient(color(srgb 1 0 0), color(srgb 0 0 1))"

(* CSS Color 4 sec. 4.4: a missing component behaves as zero at rest, the alpha
   included, so Chromium 153 computes [rgb(0 0 0 / none)] as [rgba(0, 0, 0, 0)]
   and [hsl(0 100% 50% / none)] as [rgba(255, 0, 0, 0)]: transparent, not
   opaque. Sec. 13.4 gives it the other colour's alpha in an interpolation, so
   it stays [none] rather than becoming a zero. *)
let alpha_none_is_missing () =
  let optimizes ~into input = decl_optimizes ~prop:"color" ~into input in
  optimizes ~into:"rgb(0 0 0/none)" "rgb(0 0 0 / none)";
  optimizes ~into:"hsl(0 100%50%/none)" "hsl(0 100% 50% / none)";
  optimizes ~into:"oklch(.5 .1 20/none)" "oklch(.5 .1 20 / none)";
  optimizes ~into:"lab(50 10 10/none)" "lab(50 10 10 / none)";
  optimizes ~into:"color(srgb 1 0 0/none)" "color(srgb 1 0 0 / none)";
  (* A mix over a missing alpha keeps its operands. *)
  optimizes ~into:"color-mix(in srgb,rgb(0 0 0/none),red)"
    "color-mix(in srgb, rgb(0 0 0 / none), red)"

(* CSS Color 4 sec. 9.3 and 9.4: a negative chroma clamps to zero at
   parsed-value time. Chromium 153 computes [lch(50% -10 0)] as [lch(50 0 0)]
   and [oklch(.5 -.1 20)] as [oklch(0.5 0 20)]. *)
let negative_chroma_clamps () =
  let optimizes ~into input = decl_optimizes ~prop:"color" ~into input in
  optimizes ~into:"lch(50 0 0)" "lch(50% -10 0)";
  optimizes ~into:"oklch(.5 0 20)" "oklch(.5 -.1 20)"

(* CSS Color 4 sec. 5.1 and 7.1: the legacy comma-separated [rgb()] and [hsl()]
   syntax takes no [none]; only the modern syntax does. Chromium 153 rejects
   [hsl(none,50%,50%)], [rgb(none,0,0)] and [rgb(0,0,0,none)], so a declaration
   of them is dropped and an earlier one applies. *)
let legacy_syntax_takes_no_none () =
  List.iter (neg_cursor read_color)
    [
      "hsl(none,50%,50%)";
      "hsl(0,none,50%)";
      "hsla(0,50%,50%,none)";
      "rgb(none,0,0)";
      "rgb(0,none,0)";
      "rgba(0,0,0,none)";
    ];
  check_color ~expected:"hsl(none 50%50%)" "hsl(none 50% 50%)";
  check_color ~expected:"rgb(none 0 0)" "rgb(none 0 0)"

(* CSS Color 4 sec. 5.1 and 7.1: the legacy [rgb()] syntax takes three
   percentages or three numbers, and the legacy [hsl()] syntax percentages for
   saturation and lightness and its alpha after a comma. Chromium 153 rejects
   [rgb(255,0%,0)], [rgb(100%,0,0)], [hsl(0,50,50)] and [hsl(0,50%,50%/.5)], and
   applies [rgb(255,0,0)], [rgb(100%,0%,0%)], [hsl(0,50%,50%,.5)] and the modern
   [hsl(0 50 50)]. *)
let legacy_syntax_keeps_its_grammar () =
  List.iter (neg_cursor read_color)
    [
      "rgb(255,0%,0)";
      "rgb(100%,0,0)";
      "rgba(255,0%,0,.5)";
      "hsl(0,50,50)";
      "hsl(0,50%,50)";
      "hsl(0,50%,50%/.5)";
      "hsla(0,50%,50%/.5)";
    ];
  let optimizes ~into input = decl_optimizes ~prop:"color" ~into input in
  optimizes ~into:"red" "rgb(255,0,0)";
  optimizes ~into:"red" "rgb(100%,0%,0%)";
  optimizes ~into:"#bf404080" "hsl(0,50%,50%,.5)";
  optimizes ~into:"#bf4040" "hsl(0 50 50)"

(* CSS Color 4 (Editor's Draft) sec. 2 defines the D50 white by its
   chromaticity, x 0.345700 and y 0.358500, and sec. 19 takes its XYZ from those
   figures, [D50 = [0.3457 / 0.3585, 1.00000, (1.0 - 0.3457 - 0.3585) /
   0.3585]], with the Bradford matrices derived from the same whites. sRGB white
   then adapts to that white exactly and is achromatic in Lab: LCh chroma 0 and
   hue 0. The TR's rounded white (0.96422, 1, 0.82521) leaves it a chroma of
   0.016 at hue 33.1. *)
let lab_family_uses_the_ed_d50_white () =
  decl_optimizes ~prop:"color" ~into:"lch(100 0 0)" "lch(from #fff l c h)"

(* CSS Values 4 (ED) sec. 10.1 puts a math function wherever a number, a
   dimension or a percentage stands, a colour channel included, and sec. 10.10
   simplifies a static one to the value it computes. Chromium 153 and WebKit
   26.5 keep each value below and compute it as the literal beside it; both drop
   the two at the end. *)
let math_in_colour_channel () =
  let minify css = Css.minify (Css.stylesheet css) in
  let color value = String.concat "" [ ".a{color:"; value; "}" ] in
  List.iter
    (fun (math, literal) ->
      Alcotest.(check string)
        math
        (minify (color literal))
        (minify (color math)))
    [
      ("rgb(calc(10%) 0 0)", "rgb(10% 0 0)");
      ("rgb(min(10%, 20%) 0 0)", "rgb(10% 0 0)");
      ("rgb(calc(min(10%, 20%)) 0 0)", "rgb(10% 0 0)");
      ("rgb(10% calc(50%) 0)", "rgb(10% 50% 0)");
      ("rgb(calc(10.6) 0 0)", "rgb(10.6 0 0)");
      ("hsl(calc(10deg) 50% 50%)", "hsl(10deg 50% 50%)");
      ("hsl(calc(10) 50% 50%)", "hsl(10 50% 50%)");
      ("hsl(calc(min(10deg, 20deg)) 50% 50%)", "hsl(10deg 50% 50%)");
      ("hsl(10 calc(50%) 50%)", "hsl(10 50% 50%)");
      ("hsl(10deg 50% min(50%, 60%))", "hsl(10deg 50% 50%)");
      ("hsl(calc(10deg), 50%, 50%)", "hsl(10deg, 50%, 50%)");
      ("hwb(calc(10deg) 10% 10%)", "hwb(10deg 10% 10%)");
      ("hwb(10 calc(10%) 10%)", "hwb(10 10% 10%)");
      ("lch(50% 30 calc(10deg))", "lch(50% 30 10deg)");
      ("oklch(50% 0.1 calc(10deg))", "oklch(50% 0.1 10deg)");
    ];
  List.iter
    (fun value -> Alcotest.(check string) value "" (minify (color value)))
    [ "rgb(calc(1px) 0 0)"; "hsl(calc(1px) 50% 50%)" ]

(* CSS Values 5 sec. 9 tree-counting functions are known only on an element, so
   a channel holding one is a math function no parse-time fold resolves.
   Chromium 153 keeps every colour below, and drops the three whose calculation
   has the wrong type for its channel. *)
let tree_counting_in_colour_channel () =
  let minify css = Css.minify (Css.stylesheet css) in
  let color value = String.concat "" [ ".a{color:"; value; "}" ] in
  List.iter
    (fun (value, fn, math) ->
      let out = minify (color value) in
      let prefix = String.concat "" [ ".a{color:"; fn; "(" ] in
      Alcotest.(check bool)
        (Fmt.str "%s keeps %s in %s" value math out)
        true
        (String.starts_with ~prefix out
        && Astring.String.is_infix ~affix:math out))
    [
      ( "hsl(calc(sibling-index()*10deg) 50% 50%)",
        "hsl",
        "calc(sibling-index()*10deg)" );
      ( "hsl(calc(sibling-index()*10) 50% 50%)",
        "hsl",
        "calc(sibling-index()*10)" );
      ("hsl(10 calc(sibling-index()*10%) 50%)", "hsl", "sibling-index()*10%");
      ("hsl(10,calc(sibling-index()*10%),50%)", "hsl", "sibling-index()*10%");
      ("rgb(calc(sibling-index()*10) 0 0)", "rgb", "calc(sibling-index()*10)");
      ("rgb(calc(sibling-index()*10%) 0 0)", "rgb", "sibling-index()*10%");
      ("rgb(calc(sibling-index()*10),0,0)", "rgb", "calc(sibling-index()*10)");
      ( "rgba(calc(sibling-index()*10),0,0,.5)",
        "rgb",
        "calc(sibling-index()*10)" );
      ( "hwb(calc(sibling-count()*10deg) 10% 10%)",
        "hwb",
        "calc(sibling-count()*10deg)" );
      ("hwb(10 calc(sibling-count()*10%) 10%)", "hwb", "sibling-count()*10%");
      ("lab(calc(sibling-index()*10) 0 0)", "lab", "calc(sibling-index()*10)");
      ("lab(calc(sibling-index()*10%) 0 0)", "lab", "sibling-index()*10%");
      ("lab(50 calc(sibling-index()*10) 0)", "lab", "calc(sibling-index()*10)");
      ("lab(50 calc(sibling-index()*1%) 0)", "lab", "calc(sibling-index()*1%)");
      ( "lch(50 30 calc(sibling-index()*10deg))",
        "lch",
        "calc(sibling-index()*10deg)" );
      ("lch(50 calc(sibling-index()*3) 10)", "lch", "calc(sibling-index()*3)");
      ("oklab(.5 calc(sibling-index()*.01) 0)", "oklab", "sibling-index()*.01");
      ("oklab(calc(sibling-index()*.1) 0 0)", "oklab", "sibling-index()*.1");
      ( "oklch(.5 .1 calc(sibling-index()*10deg))",
        "oklch",
        "calc(sibling-index()*10deg)" );
      ("oklch(.5 calc(sibling-index()*.01) 10)", "oklch", "sibling-index()*.01");
      ("color(srgb calc(sibling-index()*.1) 0 0)", "color", "sibling-index()*.1");
      ("rgb(0 0 0/calc(sibling-index()*.1))", "rgb", "sibling-index()*.1");
    ];
  List.iter
    (fun value -> Alcotest.(check string) value "" (minify (color value)))
    [
      "hsl(calc(sibling-index()*10px) 50% 50%)";
      "lab(50 calc(sibling-index()*1deg) 0)";
      "rgb(calc(sibling-index()*1deg) 0 0)";
    ]

(* A colour that stays in its own notation takes the shortest in-gamut spelling,
   at no more decimals per channel than the rounding keeps, that paints the
   bytes it paints. Chromium 153 converts [lab(53.29 -12.26 -44.56)] to
   [color(srgb -0.000930849 0.533398 0.800041)] and [lab(53.3 -12.3 -44.5)] to
   [color(srgb -0.000366949 0.533557 0.799734)], both painting (0,136,204) on a
   canvas. The nearest rounding [lab(53.3 -12.3 -44.6)] converts to a red of
   -0.005644, outside the gamut, where CSS Color 4 sec. 14.2 leaves the colour
   to the engine's gamut mapping. *)
let shortest_spelling_painting_alike () =
  let optimizes ~into input = decl_optimizes ~prop:"color" ~into input in
  optimizes ~into:"lab(53.3-12.3-44.5/.5)" "lab(53.29 -12.26 -44.56/.5)"

(* An operand respelt alone keeps its own bytes, not the mix's. Chromium 153
   paints [color-mix(in display-p3,color(a98-rgb .65 .90418 .5425) 79%,#fedb6b)]
   as 159,229,128 on a canvas, and the same mix over [color(a98-rgb .65 .904
   .543)], which paints alike alone, as 159,229,129. *)
let mix_operand_keeps_the_mix_bytes () =
  let optimizes ~into input = decl_optimizes ~prop:"color" ~into input in
  optimizes
    ~into:"color-mix(in display-p3,color(a98-rgb .65 .90418 .5425) 79%,#fedb6b)"
    "color-mix(in display-p3, color(a98-rgb 0.65 0.90418 0.5425) 79%, #fedb6b)";
  optimizes
    ~into:
      "color-mix(in display-p3,light-dark(color(a98-rgb .65 .90418 .5425),red) \
       79%,#fedb6b)"
    "color-mix(in display-p3, light-dark(color(a98-rgb 0.65 0.90418 0.5425), \
     red) 79%, #fedb6b)"

let suite =
  ( "values_color",
    [
      test_case "system_color" `Quick test_system_color;
      test_case "color" `Quick test_color;
      test_case "lossless color" `Quick lossless_color;
      test_case "lossless alpha" `Quick lossless_alpha;
      test_case "alpha folds in optimize" `Quick alpha_folds_in_optimize;
      test_case "oklch printing" `Quick test_color_oklch_printing;
      test_case "oklch none hue" `Quick test_color_oklch_none_hue;
      test_case "gamut map colour into sRGB" `Quick test_gamut_map_color;
      test_case "color-mix printing" `Quick test_color_mix_printing;
      test_case "with_alpha" `Quick test_with_alpha;
      test_case "hash_color" `Quick test_hash_color;
      test_case "color_space" `Quick test_color_space;
      test_case "hue" `Quick test_hue;
      test_case "color_name" `Quick test_color_name;
      test_case "color_name totality" `Quick color_name_totality;
      test_case "hex folds to a shorter name" `Quick hex_folds_to_shorter_name;
      test_case "alpha" `Quick test_alpha;
      test_case "hue_interpolation" `Quick test_hue_interpolation;
      test_case "component" `Quick test_component;
      test_case "channel" `Quick test_channel;
      test_case "axis" `Quick test_axis;
      test_case "rgb" `Quick test_rgb;
      test_case "spec values and color current-work" `Quick
        spec_values_color_current;
      test_case "spec color 5 function edges" `Quick spec_color5_function_edges;
      test_case "spec color 5 floating-point sRGB mix" `Quick
        spec_color5_srgb_float_mix;
      test_case "spec color 5 mix out of sRGB gamut" `Quick
        spec_color5_mix_out_of_srgb_gamut;
      test_case "spec color 5 mix in rectangular spaces" `Quick
        spec_color5_mix_rectangular_spaces;
      test_case "spec color invalid mutation matrix" `Quick
        spec_color_invalid_mutation_matrix;
      test_case "fold keeps interpolation class" `Quick
        fold_keeps_interpolation_class;
      test_case "alpha none is missing" `Quick alpha_none_is_missing;
      test_case "negative chroma clamps" `Quick negative_chroma_clamps;
      test_case "legacy syntax takes no none" `Quick legacy_syntax_takes_no_none;
      test_case "legacy syntax keeps its grammar" `Quick
        legacy_syntax_keeps_its_grammar;
      test_case "lab family uses the ED D50 white" `Quick
        lab_family_uses_the_ed_d50_white;
      test_case "math in a colour channel" `Quick math_in_colour_channel;
      test_case "tree-counting function in a colour channel" `Quick
        tree_counting_in_colour_channel;
      test_case "shortest spelling painting alike" `Quick
        shortest_spelling_painting_alike;
      test_case "mix operand keeps the mix bytes" `Quick
        mix_operand_keeps_the_mix_bytes;
    ] )
