(** Static colour-space conversion arithmetic for the optimiser.

    All matrices and constants are the CSS Color 4 sec. 19 reference values. The
    conversions are pure floating-point arithmetic; no CSS syntax knowledge
    lives here. *)

type rgb = float * float * float
type xyz = float * float * float
type lab = float * float * float
type lch = float * float * float

let matrix_mul ((a, b, c), (d, e, f), (g, h, i)) (x, y, z) =
  ( (a *. x) +. (b *. y) +. (c *. z),
    (d *. x) +. (e *. y) +. (f *. z),
    (g *. x) +. (h *. y) +. (i *. z) )

(* sRGB <-> linear-sRGB. CSS Color 4 sec. 10.2. *)

let linear_of_srgb v =
  let s = Float.copy_sign 1.0 v in
  let v = Float.abs v in
  if v <= 0.04045 then s *. (v /. 12.92)
  else s *. (((v +. 0.055) /. 1.055) ** 2.4)

let srgb_of_linear v =
  let s = Float.copy_sign 1.0 v in
  let v = Float.abs v in
  if v <= 0.0031308 then s *. (v *. 12.92)
  else s *. ((1.055 *. (v ** (1.0 /. 2.4))) -. 0.055)

let linear_rgb_of_rgb (r, g, b) =
  (linear_of_srgb r, linear_of_srgb g, linear_of_srgb b)

let rgb_of_linear_rgb (r, g, b) =
  (srgb_of_linear r, srgb_of_linear g, srgb_of_linear b)

(* Linear sRGB <-> XYZ-D65. CSS Color 4 sec. 19 reference matrix. *)

let m_xyz65_of_linear_srgb =
  ( (0.4123907992659593, 0.357584339383878, 0.1804807884018343),
    (0.21263900587151025, 0.715168678767756, 0.07219231536073371),
    (0.01933081871559185, 0.11919477979462598, 0.9505321522496607) )

let m_linear_srgb_of_xyz65 =
  ( (3.2409699419045226, -1.537383177570094, -0.4986107602930034),
    (-0.9692436362808796, 1.8759675015077202, 0.04155505740717561),
    (0.05563007969699366, -0.20397695888897652, 1.0569715142428786) )

let xyz65_of_linear_srgb rgb = matrix_mul m_xyz65_of_linear_srgb rgb
let linear_srgb_of_xyz65 xyz = matrix_mul m_linear_srgb_of_xyz65 xyz

(* Display-P3 <-> XYZ-D65. CSS Color 4 sec. 19 reference matrix. The
   non-linearity is identical to sRGB. *)

let linear_of_display_p3 = linear_of_srgb
let display_p3_of_linear = srgb_of_linear

let m_p3_xyz65 =
  ( (0.4865709486482162, 0.26566769316909306, 0.1982172852343625),
    (0.2289745640697488, 0.6917385218365064, 0.079286914093745),
    (0.0, 0.04511338185890264, 1.043944368900976) )

let m_xyz65_p3 =
  ( (2.4934969119414255, -0.9313836179191242, -0.40271078445071684),
    (-0.8294889695615747, 1.7626640603183465, 0.023624685841943573),
    (0.03584583024378445, -0.07617238926804184, 0.9568845240076872) )

let xyz65_of_linear_p3 rgb = matrix_mul m_p3_xyz65 rgb
let linear_p3_of_xyz65 xyz = matrix_mul m_xyz65_p3 xyz

(* A98-RGB <-> XYZ-D65. CSS Color 4 sec. 10.6: the non-linearity is a fixed
   [256/563] power, equivalent to a gamma of [1/(563/256)] = [1/2.1992...]. *)

let a98_rgb_gamma = 563.0 /. 256.0

let linear_of_a98_rgb v =
  let s = Float.copy_sign 1.0 v in
  s *. (Float.abs v ** a98_rgb_gamma)

let a98_rgb_of_linear v =
  let s = Float.copy_sign 1.0 v in
  s *. (Float.abs v ** (1.0 /. a98_rgb_gamma))

let m_xyz65_of_linear_a98 =
  ( (0.5766690429101305, 0.18555823790654632, 0.1882286462349947),
    (0.29734497525053605, 0.6273635662554661, 0.07529145849399788),
    (0.02703136138641234, 0.07068885253582723, 0.9913375368376388) )

let m_linear_a98_of_xyz65 =
  ( (2.0415879038107465, -0.5650069742788596, -0.34473135077832957),
    (-0.9692436362808795, 1.8759675015077202, 0.04155505740717561),
    (0.013444280632031142, -0.11836239223101838, 1.0151749943912054) )

let xyz65_of_linear_a98 rgb = matrix_mul m_xyz65_of_linear_a98 rgb
let linear_a98_of_xyz65 xyz = matrix_mul m_linear_a98_of_xyz65 xyz

(* ProPhoto-RGB <-> XYZ-D50. CSS Color 4 sec. 10.7: piecewise gamma with toe at
   [1/512] and a fixed 1.8 exponent above. *)

let linear_of_prophoto_rgb v =
  let s = Float.copy_sign 1.0 v in
  let av = Float.abs v in
  if av <= 16.0 /. 512.0 then s *. (av /. 16.0) else s *. (av ** 1.8)

let prophoto_rgb_of_linear v =
  let s = Float.copy_sign 1.0 v in
  let av = Float.abs v in
  if av >= 1.0 /. 512.0 then s *. (av ** (1.0 /. 1.8)) else s *. (16.0 *. av)

let m_prophoto_xyz50 =
  ( (0.7977666449006423, 0.13518129740053308, 0.0313477341283042),
    (0.2880748288194013, 0.711835234241873, 0.00008993693872564),
    (0.0, 0.0, 0.8251046025104602) )

let m_xyz50_prophoto =
  ( (1.3457868816471585, -0.2555720873797946, -0.05110186497554868),
    (-0.5446307051249019, 1.5082477428451437, 0.020533836549400985),
    (0.0, 0.0, 1.2119675456389452) )

let xyz50_of_linear_prophoto rgb = matrix_mul m_prophoto_xyz50 rgb
let linear_prophoto_of_xyz50 xyz = matrix_mul m_xyz50_prophoto xyz

(* Rec2020 <-> XYZ-D65. CSS Color 4 sec. 10.8: piecewise gamma with a low-end
   linear segment and a 1/0.45 power for the upper segment. *)

let rec2020_alpha = 1.09929682680944
let rec2020_beta = 0.018053968510807

let linear_of_rec2020 v =
  let s = Float.copy_sign 1.0 v in
  let av = Float.abs v in
  if av < rec2020_beta *. 4.5 then s *. (av /. 4.5)
  else s *. (((av +. rec2020_alpha -. 1.0) /. rec2020_alpha) ** (1.0 /. 0.45))

let rec2020_of_linear v =
  let s = Float.copy_sign 1.0 v in
  let av = Float.abs v in
  if av < rec2020_beta then s *. (4.5 *. av)
  else s *. ((rec2020_alpha *. (av ** 0.45)) -. (rec2020_alpha -. 1.0))

let m_xyz65_of_linear_rec2020 =
  ( (0.6369580483012914, 0.14461690358620832, 0.1688809751641721),
    (0.2627002120112671, 0.6779980715188708, 0.05930171646986196),
    (0.0, 0.028072693049087428, 1.060985057710791) )

let m_linear_rec2020_of_xyz65 =
  ( (1.7166511879712674, -0.35567078377639233, -0.25336628137365974),
    (-0.6666843518324892, 1.6164812366349395, 0.01576854581391113),
    (0.017639857445310783, -0.042770613257808524, 0.9421031212354738) )

let xyz65_of_linear_rec2020 rgb = matrix_mul m_xyz65_of_linear_rec2020 rgb
let linear_rec2020_of_xyz65 xyz = matrix_mul m_linear_rec2020_of_xyz65 xyz

(* XYZ chromatic adaptation, Bradford method, between the D65 and D50 whites of
   CSS Color 4 (Editor's Draft) sec. 2, as the sec. 19 sample code gives it. *)

let m_d50_of_xyz65 =
  ( (1.0479297925449969, 0.022946870601609652, -0.05019226628920524),
    (0.02962780877005599, 0.9904344267538799, -0.017073799063418826),
    (-0.009243040646204504, 0.015055191490298152, 0.7518742814281371) )

let m_d65_of_xyz50 =
  ( (0.955473421488075, -0.02309845494876471, 0.06325924320057072),
    (-0.0283697093338637, 1.0099953980813041, 0.021041441191917323),
    (0.012314014864481998, -0.020507649298898964, 1.330365926242124) )

let d50_of_xyz65 xyz = matrix_mul m_d50_of_xyz65 xyz
let d65_of_xyz50 xyz = matrix_mul m_d65_of_xyz50 xyz

(* CIE Lab <-> XYZ-D50. CSS Color 4 sec. 19, with the D50 white sec. 2 defines
   by its chromaticity (x 0.3457, y 0.3585) in the Editor's Draft. *)

let lab_kappa = 24389.0 /. 27.0
let lab_epsilon = 216.0 /. 24389.0
let lab_d50_white = (0.3457 /. 0.3585, 1.0, (1.0 -. 0.3457 -. 0.3585) /. 0.3585)

let f_lab v =
  if v > lab_epsilon then v ** (1.0 /. 3.0)
  else ((lab_kappa *. v) +. 16.0) /. 116.0

let f_lab_inv v =
  let v3 = v ** 3.0 in
  if v3 > lab_epsilon then v3 else ((116.0 *. v) -. 16.0) /. lab_kappa

let lab_of_xyz50 (x, y, z) =
  let wx, wy, wz = lab_d50_white in
  let fx = f_lab (x /. wx) in
  let fy = f_lab (y /. wy) in
  let fz = f_lab (z /. wz) in
  ((116.0 *. fy) -. 16.0, 500.0 *. (fx -. fy), 200.0 *. (fy -. fz))

let xyz50_of_lab (l, a, b) =
  let fy = (l +. 16.0) /. 116.0 in
  let fx = (a /. 500.0) +. fy in
  let fz = fy -. (b /. 200.0) in
  let wx, wy, wz = lab_d50_white in
  (wx *. f_lab_inv fx, wy *. f_lab_inv fy, wz *. f_lab_inv fz)

(* OKLab <-> linear sRGB. CSS Color 4 sec. 19: a two-stage matrix with a
   cube-root non-linearity sandwiched between the two stages. *)

let m_linear_srgb_to_lms =
  ( (0.4122214708, 0.5363325363, 0.0514459929),
    (0.2119034982, 0.6806995451, 0.1073969566),
    (0.0883024619, 0.2817188376, 0.6299787005) )

let m_lms_to_oklab =
  ( (0.2104542553, 0.793617785, -0.0040720468),
    (1.9779984951, -2.428592205, 0.4505937099),
    (0.0259040371, 0.7827717662, -0.808675766) )

let m_oklab_to_lms =
  ( (1.0, 0.3963377774, 0.2158037573),
    (1.0, -0.1055613458, -0.0638541728),
    (1.0, -0.0894841775, -1.291485548) )

let m_lms_to_linear_srgb =
  ( (4.0767416621, -3.3077115913, 0.2309699292),
    (-1.2684380046, 2.6097574011, -0.3413193965),
    (-0.0041960863, -0.7034186147, 1.707614701) )

let cbrt v =
  let s = Float.copy_sign 1.0 v in
  s *. (Float.abs v ** (1.0 /. 3.0))

let oklab_of_linear_srgb rgb =
  let l, m, s = matrix_mul m_linear_srgb_to_lms rgb in
  matrix_mul m_lms_to_oklab (cbrt l, cbrt m, cbrt s)

let linear_srgb_of_oklab lab =
  let l, m, s = matrix_mul m_oklab_to_lms lab in
  matrix_mul m_lms_to_linear_srgb (l *. l *. l, m *. m *. m, s *. s *. s)

(* Lab / LCH polar form. CSS Color 4 sec. 9.5: CIE Lab and OKLab share the same
   polar transform, and a chroma at or below the space's epsilon (sec. 4.4.1)
   has a missing hue, which reads as 0, and a chroma of 0. *)

let polar_of_rect ~epsilon (l, a, b) =
  let c = Float.sqrt ((a *. a) +. (b *. b)) in
  if c <= epsilon then (l, 0.0, 0.0)
  else
    let h = Float.atan2 b a *. 180.0 /. Float.pi in
    let h = if h < 0.0 then h +. 360.0 else h in
    (l, c, h)

let lch_of_lab = polar_of_rect ~epsilon:0.0015

let lab_of_lch (l, c, h) =
  let h_rad = h *. Float.pi /. 180.0 in
  (l, c *. Float.cos h_rad, c *. Float.sin h_rad)

let oklch_of_oklab = polar_of_rect ~epsilon:0.000004
let oklab_of_oklch = lab_of_lch

(* CSS Color 4 perceptual difference: Euclidean distance in OKLab. *)
let oklab_distance (l1, a1, b1) (l2, a2, b2) =
  let dl = l1 -. l2 and da = a1 -. a2 and db = b1 -. b2 in
  Float.sqrt ((dl *. dl) +. (da *. da) +. (db *. db))

(* WCAG 2.2 relative luminance and contrast ratio. *)
let relative_luminance rgb =
  let _, y, _ = xyz65_of_linear_srgb (linear_rgb_of_rgb rgb) in
  y

let wcag2_contrast a b =
  let a = relative_luminance a and b = relative_luminance b in
  (Float.max a b +. 0.05) /. (Float.min a b +. 0.05)

(* Fold a colour given as linear sRGB to its nearest 8-bit sRGB byte triple,
   when that is sound. Returns [None] when the colour is out of the sRGB gamut,
   or when the 8-bit quantisation drifts past [budget] (default the documented
   0.002, ~10% of an OKLab JND) in OKLab distance - a wide-gamut /
   high-precision source whose nearest byte triple is perceptibly off keeps its
   functional spelling. Alpha is not considered here: 8-bit alpha is the
   canonical hex form and is handled by the caller. *)
(* The error an engine's conversion arithmetic leaves in a linear-light sRGB
   channel, as a fraction of the colour's largest linear channel. Measured on
   Chrome 153 by rendering display-p3, xyz, oklch and lab spellings of sRGB
   colours whose one channel sits a known distance from a half-integer byte
   against the hex on either side: the XYZ-D65 to sRGB step carries 1.5e-4 to
   3e-4 (a saturated green's red channel of 5.95/255 painted as 5, the P3 grey
   127.5 as 127 in one channel and 128 in the others), the Lab family and the
   transfer function alone below 2e-5. Each bound is the largest observed. *)
let conversion_error = 3e-4
let lab_conversion_error = 2e-5

(* d(sRGB)/d(linear) at a linear-light value: the encode curve's slope, 12.92 on
   the toe and steeper the darker the channel above it. *)
let encode_slope lin =
  let lin = Float.abs lin in
  if lin <= 0.0031308 then 12.92
  else 1.055 /. 2.4 *. (lin ** ((1.0 /. 2.4) -. 1.0))

(* What a browser paints for a colour, as a minifier needs it to decide whether
   a shorter spelling can stand for the authored one. *)
type srgb_fold =
  | Fold of (int * int * int)
    (* In the sRGB gamut with every channel unambiguous: this spelling paints
       these bytes in every engine, so a hex/named form may replace it. *)
  | Ambiguous
    (* In gamut, but a channel lies within the conversion error of a
       half-integer byte, where which way it rounds is the engine's arithmetic
       and not the colour, so no shorter spelling is guaranteed to paint the
       same pixel. *)
  | Out_of_gamut
(* The conversion leaves the sRGB gamut. CSS Color 4 sec. 14.2 has the engine
   gamut map it for the display with an algorithm of its choosing, so its
   painted colour is the engine's and no sRGB spelling is it. *)

let equal_srgb_fold (a : srgb_fold) (b : srgb_fold) = a = b

let srgb_fold_of_linear ?(error = conversion_error) (linear : rgb) : srgb_fold =
  let lr, lg, lb = linear in
  let r, g, b = rgb_of_linear_rgb linear in
  let in_gamut v = v >= -1e-3 && v <= 1.0 +. 1e-3 in
  if not (in_gamut r && in_gamut g && in_gamut b) then Out_of_gamut
  else
    let lmax =
      Float.max (Float.abs lr) (Float.max (Float.abs lg) (Float.abs lb))
    in
    let ambiguous = ref false in
    let channel lin v =
      (* A channel the conversion pushed out of [\[0, 1\]] paints the sRGB gamut
         edge exactly, in every engine: nothing stands between it and the byte
         it clamps to. Only an in-range channel near a half-integer is the
         engine's arithmetic to round, and the wider the channel's own slope the
         further the error reaches. *)
      if v <= 0. then 0
      else if v >= 1. then 255
      else
        let x = v *. 255.0 in
        let byte = Float.to_int (Float.round x) in
        let window = 255.0 *. encode_slope lin *. error *. lmax in
        let half = Float.floor x +. 0.5 in
        (* A channel that rounds to a gamut edge is that edge: an engine clamps
           what crosses [0, 1], so the byte is not one its arithmetic rounds
           off. Only an interior channel is the engine's to round, and the wider
           its own slope the further the error reaches. *)
        if byte <> 0 && byte <> 255 && Float.abs (x -. half) < window then
          ambiguous := true;
        byte
    in
    let rb = channel lr r and gb = channel lg g and bb = channel lb b in
    if !ambiguous then Ambiguous else Fold (rb, gb, bb)

(* Fold a colour given as linear sRGB to the 8-bit sRGB byte triple a browser
   paints for it, when that is one triple: [None] when the colour is out of the
   sRGB gamut, and when a channel lies within the conversion error of a
   half-integer byte. See {!srgb_fold_of_linear}. [error] is the space's own;
   [error = 0.] quantises every channel to the byte it rounds to, which is what
   an authored sRGB value, a scaled percentage or an alpha does. The error is
   carried through the encode curve's slope at the channel, so a dark channel of
   a bright colour is ambiguous over a wider band than a mid-tone. Alpha is not
   considered. *)
let srgb_bytes_of_linear ?error (linear : rgb) : (int * int * int) option =
  match srgb_fold_of_linear ?error linear with
  | Fold bytes -> Some bytes
  | Ambiguous | Out_of_gamut -> None

(* CSS Color 4 sec. 14.2.2 "Binary Search Gamut Mapping with Local MINDE": halve
   the OKLCh chroma at constant lightness and hue until the sRGB clip of the
   searched colour lies within one just noticeable difference of it. *)

let gamut_jnd = 0.02
let gamut_epsilon = 0.0001

let gamut_mapped_srgb_of_oklch ((l, chroma, h) : lch) : rgb =
  if l >= 1.0 then (1.0, 1.0, 1.0)
  else if l <= 0.0 then (0.0, 0.0, 0.0)
  else
    let srgb c =
      rgb_of_linear_rgb (linear_srgb_of_oklab (oklab_of_oklch (l, c, h)))
    in
    let in_gamut (r, g, b) =
      let inside v = v >= 0.0 && v <= 1.0 in
      inside r && inside g && inside b
    in
    let clip (r, g, b) =
      let clamp v = Float.max 0.0 (Float.min 1.0 v) in
      (clamp r, clamp g, clamp b)
    in
    let delta clipped c =
      oklab_distance
        (oklab_of_linear_srgb (linear_rgb_of_rgb clipped))
        (oklab_of_oklch (l, c, h))
    in
    let origin = srgb chroma in
    if in_gamut origin then origin
    else
      let clipped = clip origin in
      if delta clipped chroma < gamut_jnd then clipped
      else
        (* [lo_in_gamut] drops the first time the difference, rather than the
           gamut, admits a chroma; past that the surface no longer bounds the
           search, so testing it again would raise the lower end wrongly. *)
        let rec search ~lo ~hi ~lo_in_gamut clipped =
          if hi -. lo <= gamut_epsilon then clipped
          else
            let c = (lo +. hi) /. 2.0 in
            let current = srgb c in
            if lo_in_gamut && in_gamut current then
              search ~lo:c ~hi ~lo_in_gamut clipped
            else
              let clipped = clip current in
              let e = delta clipped c in
              if e >= gamut_jnd then search ~lo ~hi:c ~lo_in_gamut clipped
              else if gamut_jnd -. e < gamut_epsilon then clipped
              else search ~lo:c ~hi ~lo_in_gamut:false clipped
        in
        search ~lo:0.0 ~hi:chroma ~lo_in_gamut:true clipped

(* Chromium's arithmetic for the predefined spaces, which CSS Color 4 sec. 10
   leaves to the engine's precision. Blink's [Color] keeps 32-bit floats and
   converts through XYZ-D50 with skia's ICC-derived matrices and parametric
   transfer functions (third_party/blink/renderer/platform/graphics/color.cc
   [GetSkColorSpaceParams], skia/ext/skcms_ext.cc), so a98-rgb is a 2.2 power
   where sec. 10.6 has 563/256, rec2020 a five-digit fit of sec. 10.8, and the
   sRGB matrix the ICC one. Each step below is one float operation of that code,
   rounded to single precision. *)

type predefined =
  | Srgb
  | Srgb_linear
  | Display_p3
  | A98_rgb
  | Prophoto_rgb
  | Rec2020
  | Xyz_d50
  | Xyz_d65

let single f = Int32.float_of_bits (Int32.bits_of_float f)
let ( +! ) a b = single (a +. b)
let ( -! ) a b = single (a -. b)
let ( *! ) a b = single (a *. b)
let ( /! ) a b = single (a /. b)
let single3 (x, y, z) = (single x, single y, single z)
let single_matrix (r0, r1, r2) = (single3 r0, single3 r1, single3 r2)

(* skcms [Matrix3x3_apply]: each row a left-to-right sum of products. *)
let single_mul ((a, b, c), (d, e, f), (g, h, i)) (x, y, z) =
  ( (a *! x) +! (b *! y) +! (c *! z),
    (d *! x) +! (e *! y) +! (f *! z),
    (g *! x) +! (h *! y) +! (i *! z) )

(* skcms [skcms_Matrix3x3_concat]: row [r] of [m n] is [n] transposed applied to
   row [r] of [m]. *)
let single_concat (m0, m1, m2) ((a, b, c), (d, e, f), (g, h, i)) =
  let columns = ((a, d, g), (b, e, h), (c, f, i)) in
  (single_mul columns m0, single_mul columns m1, single_mul columns m2)

(* skcms [skcms_Matrix3x3_invert]: the cofactors in double precision, each entry
   rounded to single once. *)
let single_invert ((a00, a10, a20), (a01, a11, a21), (a02, a12, a22)) =
  let b0 = (a00 *. a11) -. (a01 *. a10)
  and b1 = (a00 *. a12) -. (a02 *. a10)
  and b2 = (a01 *. a12) -. (a02 *. a11) in
  let det = (b0 *. a22) -. (b1 *. a21) +. (b2 *. a20) in
  let inv = 1.0 /. det in
  let b0 = b0 *. inv and b1 = b1 *. inv and b2 = b2 *. inv in
  let b3 = a20 *. inv and b4 = a21 *. inv and b5 = a22 *. inv in
  ( ( single ((a11 *. b5) -. (a12 *. b4)),
      single ((a12 *. b3) -. (a10 *. b5)),
      single ((a10 *. b4) -. (a11 *. b3)) ),
    ( single ((a02 *. b4) -. (a01 *. b5)),
      single ((a00 *. b5) -. (a02 *. b3)),
      single ((a01 *. b3) -. (a00 *. b4)) ),
    (single b2, single (-.b1), single b0) )

let fixed v = single (Float.of_int v *. (1.0 /. 65536.0))
let fixed3 (a, b, c) = (fixed a, fixed b, fixed c)

(* SkNamedGamut: each a linear-light space to XYZ-D50. *)
let gamut_srgb =
  ( fixed3 (0x6FA2, 0x6299, 0x24A0),
    fixed3 (0x38F5, 0xB785, 0x0F84),
    fixed3 (0x0390, 0x18DA, 0xB6CF) )

let gamut_adobe_rgb =
  ( fixed3 (0x9c18, 0x348d, 0x2631),
    fixed3 (0x4fa5, 0xa02c, 0x102f),
    fixed3 (0x04fc, 0x0f95, 0xbe9c) )

let gamut_display_p3 =
  single_matrix
    ( (0.515102, 0.291965, 0.157153),
      (0.241182, 0.692236, 0.0665819),
      (-0.00104941, 0.0418818, 0.784378) )

let gamut_rec2020 =
  single_matrix
    ( (0.673459, 0.165661, 0.125100),
      (0.279033, 0.675338, 0.0456288),
      (-0.00193139, 0.0299794, 0.797162) )

(* skcms [skcms_AdaptToXYZD50]: Bradford from the white [(wx, wy)] to D50. *)
let adapt_to_d50 wx wy =
  let wx = single wx and wy = single wy in
  let white = (wx /! wy, 1.0, (1.0 -! wx -! wy) /! wy) in
  let d50 = (single 0.96422, 1.0, single 0.82521) in
  let xyz_to_lms =
    single_matrix
      ( (0.8951, 0.2664, -0.1614),
        (-0.7502, 1.7135, 0.0367),
        (0.0389, -0.0685, 1.0296) )
  in
  let lms_to_xyz =
    single_matrix
      ( (0.9869929, -0.1470543, 0.1599627),
        (0.4323053, 0.5183603, 0.0492912),
        (-0.0085287, 0.0400428, 0.9684867) )
  in
  let s0, s1, s2 = single_mul xyz_to_lms white in
  let d0, d1, d2 = single_mul xyz_to_lms d50 in
  let scale = ((d0 /! s0, 0., 0.), (0., d1 /! s1, 0.), (0., 0., d2 /! s2)) in
  single_concat lms_to_xyz (single_concat scale xyz_to_lms)

(* skcms [skcms_PrimariesToXYZD50]. *)
let primaries_to_d50 (rx, ry) (gx, gy) (bx, by) (wx, wy) =
  let rx = single rx and ry = single ry and gx = single gx in
  let gy = single gy and bx = single bx and by = single by in
  let wx = single wx and wy = single wy in
  let primaries =
    ( (rx, gx, bx),
      (ry, gy, by),
      (1.0 -! rx -! ry, 1.0 -! gx -! gy, 1.0 -! bx -! by) )
  in
  let white = (wx /! wy, 1.0, (1.0 -! wx -! wy) /! wy) in
  let x, y, z = single_mul (single_invert primaries) white in
  let to_xyz =
    single_concat primaries ((x, 0., 0.), (0., y, 0.), (0., 0., z))
  in
  single_concat (adapt_to_d50 wx wy) to_xyz

let gamut_prophoto_rgb =
  primaries_to_d50 (0.7347, 0.2653) (0.1596, 0.8404) (0.0366, 0.0001)
    (0.34567, 0.35850)

let gamut_xyz_d65 = adapt_to_d50 0.3127 0.3290
let gamut_xyz_d50 = ((1., 0., 0.), (0., 1., 0.), (0., 0., 1.))

(* A skcms transfer function: [c x + f] up to [d], [(a x + b)^g + e] above. *)
type transfer = {
  g : float;
  a : float;
  b : float;
  c : float;
  d : float;
  e : float;
  f : float;
}

let parametric ~g ~a ~b ~c ~d =
  {
    g = single g;
    a = single a;
    b = single b;
    c = single c;
    d = single d;
    e = 0.;
    f = 0.;
  }

let tf_srgb =
  parametric ~g:2.4 ~a:(1. /. 1.055) ~b:(0.055 /. 1.055) ~c:(1. /. 12.92)
    ~d:0.04045

let tf_power g = parametric ~g ~a:1. ~b:0. ~c:0. ~d:0.

let tf_rec2020 =
  parametric ~g:2.22222 ~a:0.909672 ~b:0.0903276 ~c:0.222222 ~d:0.0812429

let tf_linear = tf_power 1.

let space_params = function
  | Srgb -> (gamut_srgb, tf_srgb)
  | Srgb_linear -> (gamut_srgb, tf_linear)
  | Display_p3 -> (gamut_display_p3, tf_srgb)
  | A98_rgb -> (gamut_adobe_rgb, tf_power 2.2)
  | Prophoto_rgb -> (gamut_prophoto_rgb, tf_power 1.8)
  | Rec2020 -> (gamut_rec2020, tf_rec2020)
  | Xyz_d50 -> (gamut_xyz_d50, tf_linear)
  | Xyz_d65 -> (gamut_xyz_d65, tf_linear)

let single_pow x y = single (Float.pow x y)

(* skia/ext/skcms_ext.cc [TransferFunction_eval], over the power [pow]. *)
let eval_transfer pow t x =
  let sign = if x < 0. then -1. else 1. in
  let ax = Float.abs x in
  if ax <= t.d then sign *. ((t.c *! ax) +! t.f)
  else
    let base = Float.max ((t.a *! ax) +! t.b) 0. in
    if Float.equal t.g 1. then sign *. (base +! t.e)
    else sign *. (pow base t.g +! t.e)

(* skia/ext/skcms_ext.cc [TransferFunction_invert], over the power [pow]. *)
let invert_transfer pow (s : transfer) =
  let d = (s.c *! s.d) +! s.f in
  let c, f = if d > 0. then (1. /! s.c, -.s.f /! s.c) else (0., 0.) in
  let k = pow s.a (-.s.g) in
  let inv =
    { g = 1. /! s.g; a = k; b = -.k *! s.e; c; d; e = -.s.b /! s.a; f }
  in
  let inv =
    if (inv.a *! inv.d) +! inv.b < 0. then { inv with b = -.inv.a *! inv.d }
    else inv
  in
  let s1 = eval_transfer pow s 1. in
  let sign = if s1 < 0. then -1. else 1. in
  let s1 = s1 *. sign in
  if s1 < inv.d then { inv with f = 1. -! (sign *. (inv.c *! s1)) }
  else { inv with e = 1. -! (sign *. pow ((inv.a *! s1) +! inv.b) inv.g) }

(* skcms [log2f_], [exp2f_] and [powf_], the approximations skcms evaluates its
   own transfer functions with. *)
let approx_log2 x =
  let bits = Int32.bits_of_float x in
  let e = single (Int32.to_float bits) *. (1.0 /. 8388608.0) in
  let m =
    Int32.float_of_bits
      (Int32.logor (Int32.logand bits 0x007fffffl) 0x3f000000l)
  in
  e -! single 124.225514990
  -! (single 1.498030302 *! m)
  -! (single 1.725879990 /! (single 0.3520887068 +! m))

let approx_exp2 x =
  if x > 128. then Float.infinity
  else if x < -127. then 0.
  else
    let fract = x -! Float.floor x in
    let fbits =
      8388608.0
      *! (x +! single 121.274057500
         -! (single 1.490129070 *! fract)
         +! (single 27.728023300 /! (single 4.84252568 -! fract)))
    in
    if fbits < 0. then 0. else Int32.float_of_bits (Int32.of_float fbits)

let approx_pow x y =
  if x <= 0. then 0.
  else if Float.equal x 1. then 1.
  else approx_exp2 (approx_log2 x *! y)

(* skcms [skcms_TransferFunction_eval] over the approximate power. *)
let eval_transfer_approx t x =
  let sign = if x < 0. then -1. else 1. in
  let ax = Float.abs x in
  if ax < t.d then sign *. ((t.c *! ax) +! t.f)
  else sign *. (approx_pow ((t.a *! ax) +! t.b) t.g +! t.e)

let srgb_inverse_matrix = single_invert gamut_srgb
let srgb_encode = eval_transfer single_pow (invert_transfer single_pow tf_srgb)

(* Blink's [Color::ToSRGB] for [color(srgb-linear ...)] still goes through
   skcms's approximations (crbug.com/450045076). *)
let srgb_linear_encode =
  eval_transfer_approx (invert_transfer approx_pow tf_srgb)

let engine_xyz50 space coords =
  let m, t = space_params space in
  let x, y, z = single3 coords in
  let decode = eval_transfer single_pow t in
  single_mul m (decode x, decode y, decode z)

let engine_srgb space coords : rgb =
  match space with
  | Srgb -> single3 coords
  | Srgb_linear ->
      let r, g, b = single3 coords in
      (srgb_linear_encode r, srgb_linear_encode g, srgb_linear_encode b)
  | Display_p3 | A98_rgb | Prophoto_rgb | Rec2020 | Xyz_d50 | Xyz_d65 ->
      let r, g, b =
        single_mul srgb_inverse_matrix (engine_xyz50 space coords)
      in
      (srgb_encode r, srgb_encode g, srgb_encode b)

(* Blink's [Color::ConvertToColorSpace] between two predefined spaces: through
   XYZ-D50, or [ToSRGB] into sRGB. *)
let engine_coords ~from space coords =
  if from = space then single3 coords
  else
    match space with
    | Srgb -> engine_srgb from coords
    | Xyz_d50 -> engine_xyz50 from coords
    | Srgb_linear | Xyz_d65 ->
        let m, _ = space_params space in
        single_mul (single_invert m) (engine_xyz50 from coords)
    | Display_p3 | A98_rgb | Prophoto_rgb | Rec2020 ->
        let m, t = space_params space in
        let x, y, z = single_mul (single_invert m) (engine_xyz50 from coords) in
        let encode = eval_transfer single_pow (invert_transfer single_pow t) in
        (encode x, encode y, encode z)

(* Blink's [Color::InterpolateColors] in a rectangular space: premultiply,
   [Blend] each channel and the alpha, unpremultiply. *)
let engine_mix ~progress ((x1, y1, z1), a1) ((x2, y2, z2), a2) =
  let a1 = single a1 and a2 = single a2 in
  let blend a b = single (a +. ((b -. a) *. progress)) in
  let alpha = blend a1 a2 in
  let channel v1 v2 =
    let v = blend (v1 *! a1) (v2 *! a2) in
    if Float.equal alpha 0. then v else v /! alpha
  in
  (channel x1 x2, channel y1 y2, channel z1 z2)

(* How close a channel may come to a half-integer byte before the emulation
   above, which reproduces Chromium 153's bytes, cannot say which way the engine
   rounds: far wider than the few single-precision ulps a different [pow] or a
   fused multiply-add moves it. *)
let engine_window = 2e-3

let engine_fold ((r, g, b) : rgb) : srgb_fold =
  (* Skia's [to_unorm]: clamp, scale, add a half and truncate. Chromium maps no
     [color()] into the sRGB gamut, so a channel past it clamps. *)
  let channel v =
    let x = Float.min 1. (Float.max 0. v) *! 255. in
    let byte = Float.to_int (Float.floor (x +! 0.5)) in
    let half = Float.floor x +. 0.5 in
    if byte <> 0 && byte <> 255 && Float.abs (x -. half) < engine_window then
      None
    else Some byte
  in
  match (channel r, channel g, channel b) with
  | Some r, Some g, Some b -> Fold (r, g, b)
  | _ -> Ambiguous

(* Hue interpolation. CSS Color 4 sec. 13.4. *)

type hue_interpolation = Shorter | Longer | Increasing | Decreasing

let normalise_hue h =
  let h = Float.rem h 360.0 in
  if h < 0.0 then h +. 360.0 else h

let interpolate_hue method_ h1 h2 t =
  let h1 = normalise_hue h1 in
  let h2 = normalise_hue h2 in
  let diff = h2 -. h1 in
  let diff =
    match method_ with
    | Shorter ->
        if diff > 180.0 then diff -. 360.0
        else if diff < -180.0 then diff +. 360.0
        else diff
    | Longer ->
        if diff > 0.0 && diff < 180.0 then diff -. 360.0
        else if diff < 0.0 && diff > -180.0 then diff +. 360.0
        else diff
    | Increasing -> if diff < 0.0 then diff +. 360.0 else diff
    | Decreasing -> if diff > 0.0 then diff -. 360.0 else diff
  in
  normalise_hue (h1 +. (t *. diff))
