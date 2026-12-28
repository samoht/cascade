(** Static colour-space conversion arithmetic for the optimiser.

    Implements the matrices and gamma-correction functions in CSS Color 4 sec.
    19. All functions operate on [float] triples where each component is the
    canonical floating-point representation for the named space (sRGB /
    Display-P3 in [[0, 1]], XYZ in tristimulus units, Lab L* in [[0, 100]],
    OKLab L in [[0, 1]], hue in degrees, ...).

    The arithmetic is pure: it has no opinion about CSS syntax, parsing, or
    pretty-printing. [Values.ml] is the only consumer; the optimiser folds
    static colours by routing them through this module. *)

type rgb = float * float * float
type xyz = float * float * float
type lab = float * float * float
type lch = float * float * float

(** {1 sRGB} *)

val linear_of_srgb : float -> float
(** CSS Color 4 sec. 10.2: [<R G B>] in [[0, 1]] linearised via the standard
    [(v + 0.055) / 1.055)^2.4] curve below the toe at [0.04045]. *)

val srgb_of_linear : float -> float
(** Inverse of {!val-linear_of_srgb}. *)

val linear_rgb_of_rgb : rgb -> rgb
(** Applies {!val-linear_of_srgb} to each channel. *)

val rgb_of_linear_rgb : rgb -> rgb
(** Applies {!val-srgb_of_linear} to each channel. *)

(** {1 Predefined RGB spaces} *)

val xyz65_of_linear_srgb : rgb -> xyz
(** Converts linear sRGB to XYZ with the D65 white point. *)

val linear_srgb_of_xyz65 : xyz -> rgb
(** Converts XYZ-D65 to linear sRGB. *)

val xyz65_of_linear_p3 : rgb -> xyz
(** Converts linear Display-P3 to XYZ-D65. *)

val linear_p3_of_xyz65 : xyz -> rgb
(** Converts XYZ-D65 to linear Display-P3. *)

val linear_of_display_p3 : float -> float
(** Linearises a Display-P3 channel. *)

val display_p3_of_linear : float -> float
(** Encodes a linear Display-P3 channel. *)

val xyz65_of_linear_a98 : rgb -> xyz
(** Converts linear A98-RGB to XYZ-D65. *)

val linear_a98_of_xyz65 : xyz -> rgb
(** Converts XYZ-D65 to linear A98-RGB. *)

val linear_of_a98_rgb : float -> float
(** Linearises an A98-RGB channel. *)

val a98_rgb_of_linear : float -> float
(** Encodes a linear A98-RGB channel. *)

val xyz50_of_linear_prophoto : rgb -> xyz
(** Converts linear ProPhoto-RGB to XYZ-D50. *)

val linear_prophoto_of_xyz50 : xyz -> rgb
(** Converts XYZ-D50 to linear ProPhoto-RGB. *)

val linear_of_prophoto_rgb : float -> float
(** Linearises a ProPhoto-RGB channel. *)

val prophoto_rgb_of_linear : float -> float
(** Encodes a linear ProPhoto-RGB channel. *)

val xyz65_of_linear_rec2020 : rgb -> xyz
(** Converts linear Rec.2020 to XYZ-D65. *)

val linear_rec2020_of_xyz65 : xyz -> rgb
(** Converts XYZ-D65 to linear Rec.2020. *)

val linear_of_rec2020 : float -> float
(** Linearises a Rec.2020 channel. *)

val rec2020_of_linear : float -> float
(** Encodes a linear Rec.2020 channel. *)

(** {1 Chromatic adaptation (Bradford)} *)

val d50_of_xyz65 : xyz -> xyz
(** Adapts XYZ-D65 coordinates to XYZ-D50. *)

val d65_of_xyz50 : xyz -> xyz
(** Adapts XYZ-D50 coordinates to XYZ-D65. *)

(** {1 CIE Lab / LCH} *)

val lab_of_xyz50 : xyz -> lab
(** Converts XYZ-D50 to CIE Lab. *)

val xyz50_of_lab : lab -> xyz
(** Converts CIE Lab to XYZ-D50. *)

val lch_of_lab : lab -> lch
(** Converts CIE Lab to polar LCH. A chroma at or below 0.0015 gives a chroma
    and hue of 0 (CSS Color 4 sec. 9.5). *)

val lab_of_lch : lch -> lab
(** Converts polar LCH to CIE Lab. *)

(** {1 OKLab / OKLCH} *)

val oklab_of_linear_srgb : rgb -> lab
(** Converts linear sRGB to OKLab. *)

val linear_srgb_of_oklab : lab -> rgb
(** Converts OKLab to linear sRGB. *)

val oklch_of_oklab : lab -> lch
(** Converts OKLab to OKLCH. A chroma at or below 0.000004 gives a chroma and
    hue of 0 (CSS Color 4 sec. 9.5). *)

val oklab_of_oklch : lch -> lab
(** Converts OKLCH to OKLab. *)

val oklab_distance : lab -> lab -> float
(** [oklab_distance a b] is the Euclidean distance between two OKLab colours,
    the perceptual difference metric used by the colour-folding budget. *)

(** {1 Contrast} *)

val relative_luminance : rgb -> float
(** [relative_luminance rgb] is the
    {{:https://www.w3.org/TR/WCAG22/#dfn-relative-luminance}relative luminance}
    of the sRGB colour [rgb]: the Y of its XYZ-D65, from [0.] for black to [1.]
    for white. *)

val wcag2_contrast : rgb -> rgb -> float
(** [wcag2_contrast a b] is the
    {{:https://www.w3.org/TR/WCAG22/#dfn-contrast-ratio}WCAG 2 contrast ratio}
    of the sRGB colours [a] and [b], in either order, from [1.] to [21.]: the
    [wcag2] algorithm of CSS Color 6 [contrast-color()]. WCAG 2.2 level AA asks
    text for 4.5, or 3 when it is large. *)

val conversion_error : float
(** The error an engine's conversion arithmetic leaves in a linear-light sRGB
    channel reached through a wide-gamut or XYZ matrix, as a fraction of the
    colour's largest linear channel: [0.0006], twice the largest measured by
    rendering display-p3 and xyz spellings of sRGB colours in a headless
    Chromium against their hex neighbours. *)

val lab_conversion_error : float
(** The same for the Lab family, which reaches sRGB through the transfer
    function alone: [0.00004], twice the largest measured there. *)

type srgb_fold = Fold of (int * int * int) | Ambiguous | Out_of_gamut

val equal_srgb_fold : srgb_fold -> srgb_fold -> bool
(** [equal_srgb_fold a b] is [true] when the two verdicts are the same,
    including the bytes of a {!constructor-Fold}. *)

val srgb_fold_of_linear : ?error:float -> rgb -> srgb_fold
(** [srgb_fold_of_linear linear] is what a browser paints for the linear-sRGB
    colour [linear], as a minifier needs it. {!constructor-Fold} is an in-gamut
    colour every channel of which quantises unambiguously, so its bytes are the
    pixel every engine paints and a hex/named form may replace the spelling.
    {!constructor-Ambiguous} is in gamut but has a channel within [error]
    (default {!conversion_error}) of a half-integer byte, the error carried
    through the sRGB encode curve's slope at that channel, so which way it
    rounds is the engine's arithmetic and not the colour: no shorter spelling is
    guaranteed to paint the same pixel. {!constructor-Out_of_gamut} is converted
    away from the sRGB gamut, where CSS Color 4 sec. 14.2 has the engine gamut
    map it with an algorithm of its choosing. [error = 0.] quantises every
    channel to the byte it rounds to, which is what an authored sRGB value does.
    Alpha is not considered. *)

val srgb_bytes_of_linear : ?error:float -> rgb -> (int * int * int) option
(** [srgb_bytes_of_linear linear] is the bytes of {!srgb_fold_of_linear} when it
    is {!constructor-Fold}, and [None] for {!constructor-Ambiguous} or
    {!constructor-Out_of_gamut}. *)

val gamut_mapped_srgb_of_oklch : lch -> rgb
(** [gamut_mapped_srgb_of_oklch (l, c, h)] is the sRGB colour, channels in
    [[0, 1]], that CSS Color 4 sec. 14.2.2 renders for the OKLCh colour
    [(l, c, h)]: a binary search that halves the chroma at constant lightness
    and hue until the clipped result is within one just noticeable difference,
    [0.02] in {!val-oklab_distance}, of the colour it searched. A colour already
    inside the sRGB gamut converts unchanged; [l >= 1.] is white and [l <= 0.]
    is black. Alpha is not considered.

    This is the rendering answer {!val-srgb_bytes_of_linear} declines to give:
    that one reports whether a colour is representable, this one names the
    colour to write when it is not. *)

(** {1 Chromium's arithmetic}

    CSS Color 4 sec. 10 defines the predefined spaces but not the precision an
    engine converts them with. Chromium 153 converts in 32-bit floats through
    XYZ-D50, with skia's ICC-derived matrices and parametric transfer functions:
    a98-rgb is a 2.2 power where sec. 10.6 has 563/256, so
    [color-mix(in a98-rgb,red,blue)], whose sRGB red CSS Color 4 computes to
    128.518, paints 128. These functions reproduce its bytes. *)

(** The [color()] spaces Chromium converts through XYZ-D50. *)
type predefined =
  | Srgb
  | Srgb_linear
  | Display_p3
  | A98_rgb
  | Prophoto_rgb
  | Rec2020
  | Xyz_d50
  | Xyz_d65

val engine_srgb : predefined -> float * float * float -> rgb
(** [engine_srgb space c] is the gamma-encoded sRGB colour Chromium paints for
    [color(space c)], before quantisation. *)

val engine_coords :
  from:predefined ->
  predefined ->
  float * float * float ->
  float * float * float
(** [engine_coords ~from space c] is [color(from c)] in [space]'s coordinates,
    as Chromium converts a [color-mix()] operand into its interpolation space. A
    legacy sRGB colour is [from:Srgb] at its bytes over 255. *)

val engine_mix :
  progress:float ->
  (float * float * float) * float ->
  (float * float * float) * float ->
  float * float * float
(** [engine_mix ~progress (a, alpha_a) (b, alpha_b)] is the channels of
    Chromium's premultiplied interpolation [progress] of the way from [a] to
    [b]. *)

val engine_fold : rgb -> srgb_fold
(** [engine_fold srgb] is the bytes Chromium paints for the {!engine_srgb}
    colour [srgb], a channel past the sRGB gamut clamped to it:
    {!constructor-Ambiguous} when a channel lies so close to a half-integer byte
    that a few single-precision ulps decide it. It is never
    {!constructor-Out_of_gamut}. *)

(** {1 Hue interpolation} *)

type hue_interpolation =
  | Shorter  (** Default per CSS Color 4 sec. 13.4. *)
  | Longer
  | Increasing
  | Decreasing

val interpolate_hue : hue_interpolation -> float -> float -> float -> float
(** [interpolate_hue method h1 h2 t] returns the hue at parameter [t] in
    [[0, 1]] along the path from [h1] to [h2] using the given interpolation
    [method]. The result is normalised to [\[0, 360)]. *)
