(* css-flexbox-1: the flex container and item properties. flex-direction,
   flex-wrap, flex-flow, the flex shorthand and its grow/shrink/basis longhands,
   and order.

   The -webkit- aliases of each of these reuse these printers and readers
   verbatim; only their dispatch arms live in properties.ml.

   This module has no .mli and is private to the library; [Properties] includes
   it, so every name here stays visible under [Css.Properties] exactly as when
   it lived in properties.ml. *)

open Values
open Properties_intf

let rec read_flex_direction t : flex_direction =
  Cursor.enum_or_var "flex-direction"
    [
      ("row", (Row : flex_direction));
      ("row-reverse", Row_reverse);
      ("column", Column);
      ("column-reverse", Column_reverse);
      ("inherit", Inherit);
      ("initial", Initial);
      ("unset", Unset);
      ("revert", Revert);
      ("revert-layer", Revert_layer);
    ]
    ~var:(fun t -> Var (Values.read_var read_flex_direction t))
    t

let rec numeric_flex_factor_calc_leaves : flex_factor calc -> flex_factor calc =
  function
  | Val (Number n) -> Num n
  | Nested inner -> Nested (numeric_flex_factor_calc_leaves inner)
  | Parens inner -> Parens (numeric_flex_factor_calc_leaves inner)
  | Expr (left, op, right) ->
      Expr
        ( numeric_flex_factor_calc_leaves left,
          op,
          numeric_flex_factor_calc_leaves right )
  | other -> other

(* Sec. 7.2 gives both factors a [0,inf] [<number>], and CSS Values 4 sec. 10.12
   clamps a math function past that range at computed-value time: unwrapping a
   negative one would write CSS a browser drops. *)
let rec normalize_flex_factor (value : flex_factor) : flex_factor =
  match value with
  | Calc c -> (
      match eval_calc (numeric_flex_factor_calc_leaves c) with
      | Num f when f >= 0. -> Number f
      | Val v -> normalize_flex_factor v
      | folded -> if folded == c then value else Calc folded)
  | _ -> value

(* [read_length] hands every authored spelling that is not already the canonical
   one - [10.0px], [1e1px], [+10px] among them - to [Dimension], which keeps the
   text so that printing a sheet nobody optimised gives it back. Optimising
   drops that text from the output, so a node left apart from the [Px 10.] the
   canonical spelling reads as costs a merge: the two print alike and still hash
   apart, and the rules holding them only join on a second pass. Fold a known
   unit back onto its own variant and leave an unknown one alone. *)
let flex_basis_of_unit n : string -> flex_basis option = function
  | "%" -> Some (Pct n : flex_basis)
  | "px" -> Some (Px n : flex_basis)
  | "cm" -> Some (Cm n : flex_basis)
  | "mm" -> Some (Mm n : flex_basis)
  | "q" -> Some (Q n : flex_basis)
  | "in" -> Some (In n : flex_basis)
  | "pt" -> Some (Pt n : flex_basis)
  | "pc" -> Some (Pc n : flex_basis)
  | "rem" -> Some (Rem n : flex_basis)
  | "em" -> Some (Em n : flex_basis)
  | "ex" -> Some (Ex n : flex_basis)
  | "cap" -> Some (Cap n : flex_basis)
  | "ic" -> Some (Ic n : flex_basis)
  | "ric" -> Some (Ric n : flex_basis)
  | "rlh" -> Some (Rlh n : flex_basis)
  | "vw" -> Some (Vw n : flex_basis)
  | "vh" -> Some (Vh n : flex_basis)
  | "vmin" -> Some (Vmin n : flex_basis)
  | "vmax" -> Some (Vmax n : flex_basis)
  | "vi" -> Some (Vi n : flex_basis)
  | "vb" -> Some (Vb n : flex_basis)
  | "dvh" -> Some (Dvh n : flex_basis)
  | "dvw" -> Some (Dvw n : flex_basis)
  | "dvmin" -> Some (Dvmin n : flex_basis)
  | "dvmax" -> Some (Dvmax n : flex_basis)
  | "lvh" -> Some (Lvh n : flex_basis)
  | "lvw" -> Some (Lvw n : flex_basis)
  | "lvmin" -> Some (Lvmin n : flex_basis)
  | "lvmax" -> Some (Lvmax n : flex_basis)
  | "svh" -> Some (Svh n : flex_basis)
  | "svw" -> Some (Svw n : flex_basis)
  | "svmin" -> Some (Svmin n : flex_basis)
  | "svmax" -> Some (Svmax n : flex_basis)
  | "ch" -> Some (Ch n : flex_basis)
  | "lh" -> Some (Lh n : flex_basis)
  | _ -> None

(* The unit and coefficient a flex-basis leaf spells, the inverse of
   [flex_basis_of_unit], so a basis can take the typed length fold. *)
let flex_basis_unit : flex_basis -> (string * float) option = function
  | Zero -> Some ("px", 0.)
  | Pct n -> Some ("%", n)
  | Px n -> Some ("px", n)
  | Cm n -> Some ("cm", n)
  | Mm n -> Some ("mm", n)
  | Q n -> Some ("q", n)
  | In n -> Some ("in", n)
  | Pt n -> Some ("pt", n)
  | Pc n -> Some ("pc", n)
  | Rem n -> Some ("rem", n)
  | Em n -> Some ("em", n)
  | Ex n -> Some ("ex", n)
  | Cap n -> Some ("cap", n)
  | Ic n -> Some ("ic", n)
  | Ric n -> Some ("ric", n)
  | Rlh n -> Some ("rlh", n)
  | Vw n -> Some ("vw", n)
  | Vh n -> Some ("vh", n)
  | Vmin n -> Some ("vmin", n)
  | Vmax n -> Some ("vmax", n)
  | Vi n -> Some ("vi", n)
  | Vb n -> Some ("vb", n)
  | Dvh n -> Some ("dvh", n)
  | Dvw n -> Some ("dvw", n)
  | Dvmin n -> Some ("dvmin", n)
  | Dvmax n -> Some ("dvmax", n)
  | Lvh n -> Some ("lvh", n)
  | Lvw n -> Some ("lvw", n)
  | Lvmin n -> Some ("lvmin", n)
  | Lvmax n -> Some ("lvmax", n)
  | Svh n -> Some ("svh", n)
  | Svw n -> Some ("svw", n)
  | Svmin n -> Some ("svmin", n)
  | Svmax n -> Some ("svmax", n)
  | Ch n -> Some ("ch", n)
  | Lh n -> Some ("lh", n)
  | _ -> None

(* CSS Values 4 sec. 10.10.1: a static product over a percentage or a length
   folds as it does in [width], so [calc(.5 * 100%)] is [50%]. The untyped fold
   cannot scale a typed leaf, so a [calc()] with no [var()] is read as a length
   calc and folded there; one holding a [var()] keeps the untyped path. *)
let static_flex_basis_calc ~ctx (c : flex_basis calc) : flex_basis option =
  match
    map_calc_opt
      (fun b ->
        Option.map (fun (u, v) -> length_from_calc_unit u v) (flex_basis_unit b))
      c
  with
  | None -> None
  | Some lc -> (
      match eval_length_calc ~ctx lc with
      | Val l -> (
          match calc_length_unit l with
          | Some (u, v) -> flex_basis_of_unit v u
          | None -> None)
      | _ -> None)

let rec normalize_flex_basis ?(ctx = default_calc_ctx) (value : flex_basis) :
    flex_basis =
  match value with
  | Px 0.
  | Cm 0.
  | Mm 0.
  | Q 0.
  | In 0.
  | Pt 0.
  | Pc 0.
  | Rem 0.
  | Em 0.
  | Ex 0.
  | Cap 0.
  | Ic 0.
  | Ric 0.
  | Rlh 0.
  | Vw 0.
  | Vh 0.
  | Vmin 0.
  | Vmax 0.
  | Vi 0.
  | Vb 0.
  | Dvh 0.
  | Dvw 0.
  | Dvmin 0.
  | Dvmax 0.
  | Lvh 0.
  | Lvw 0.
  | Lvmin 0.
  | Lvmax 0.
  | Svh 0.
  | Svw 0.
  | Svmin 0.
  | Svmax 0.
  | Ch 0.
  | Lh 0. ->
      Zero
  | Calc c -> (
      (* CSS Flexbox 1 sec. 7.2.3 reads the basis as a [<'width'>], [0,inf], and
         CSS Values 4 sec. 10.12 clamps a call past that range at computed-value
         time: a call folding below zero keeps its wrapper, since the bare
         negative literal is refused. *)
      let negative v =
        match flex_basis_unit v with Some (_, n) -> n < 0. | None -> false
      in
      match static_flex_basis_calc ~ctx c with
      | Some v when negative v -> Calc (Val v)
      | Some v -> normalize_flex_basis ~ctx v
      | None -> (
          match eval_calc ~ctx c with
          | Val v when negative v -> Calc (Val v)
          | Val v -> normalize_flex_basis ~ctx v
          (* A product with a zero factor folds to a bare [0]; the operands were
             a basis, so the result is a zero length, never the number [calc(0)]
             the property refuses. *)
          | Num z when Float.equal z 0. -> Zero
          | folded -> if folded == c then value else Calc folded))
  | Dimension { value = n; unit; _ } -> (
      match flex_basis_of_unit n (String.lowercase_ascii unit) with
      | Some folded -> normalize_flex_basis ~ctx folded
      | None -> value)
  | _ -> value

(* Whether a basis written alone in [flex] reads back as that basis. A bare
   number reads as the grow factor (sec. 7.2), a CSS-wide keyword names the
   whole value, and a [var()], or a math function that may hold one, may
   substitute factors or a number of its own (CSS Variables 1 sec. 3). *)
let basis_stands_alone : flex_basis -> bool = function
  | Content | Fit_content | Fit_content_arg _ | Max_content | Min_content | Px _
  | Cm _ | Mm _ | Q _ | In _ | Pt _ | Pc _ | Rem _ | Em _ | Ex _ | Cap _ | Ic _
  | Ric _ | Rlh _ | Pct _ | Vw _ | Vh _ | Vmin _ | Vmax _ | Vi _ | Vb _ | Dvh _
  | Dvw _ | Dvmin _ | Dvmax _ | Lvh _ | Lvw _ | Lvmin _ | Lvmax _ | Svh _
  | Svw _ | Svmin _ | Svmax _ | Ch _ | Lh _ | Dimension _ ->
      true
  | Auto | Num _ | Zero | Inherit | Initial | Unset | Revert | Revert_layer
  | Clamp _ | Min _ | Max _ | Round _ | Mod _ | Rem_fn _ | Hypot _ | Abs _
  | Calc _ | Calc_size _ | Var _ ->
      false

(* The [flex-basis] a [flex] of one or two factors omits. CSS Flexible Box 1
   (ED) sec. 7.1 gives it the specified value [0], a length; Chrome 157 computes
   it as [0%], which against an indefinite container sizes the item from its
   content. The default targets read Chrome's, [enforce_spec] the Editor's
   Draft's. *)
let omitted_flex_basis ~enforce_spec : flex_basis =
  if enforce_spec then Zero else Pct 0.

let is_omitted_flex_basis ~enforce_spec (b : flex_basis) =
  match b with
  | Zero -> enforce_spec
  | Pct p -> Float.equal p 0. && not enforce_spec
  | _ -> false

let normalize_flex ?(ctx = default_calc_ctx) ~enforce_spec (value : flex) : flex
    =
  match value with
  | Grow f ->
      let f' = normalize_flex_factor f in
      if f' == f then value else Grow f'
  | Basis b -> (
      (* CSS Flexbox 1 sec. 7.2 reads a lone unitless number as the grow factor,
         so a zero basis on its own keeps a length unit. *)
      match (normalize_flex_basis ~ctx b, b) with
      | Zero, Px 0. -> value
      | Zero, _ -> Basis (Px 0.)
      | b', _ -> if b' == b then value else Basis b')
  | Grow_shrink (g, s) -> (
      let g' = normalize_flex_factor g in
      let s' = normalize_flex_factor s in
      match s' with
      | Number 1. -> Grow g'
      | _ -> if g' == g && s' == s then value else Grow_shrink (g', s'))
  | Full (g, s, b) -> (
      let g' = normalize_flex_factor g in
      let s' = normalize_flex_factor s in
      (* A [var()] factor may supply no factor at all (CSS Variables 1 sec. 3),
         and a bare [0] after one factor is the shrink (sec. 7.2), so the zero
         basis keeps the unit it was written with. *)
      let substituted =
        match (g', s') with
        | (Var _ : flex_factor), _ | _, Var _ -> true
        | _ -> false
      in
      let b' =
        match normalize_flex_basis ~ctx b with
        | Zero when substituted -> b
        | b' -> b'
      in
      (* For the same reason a zero length stays the basis a [var()] factor is
         written beside. *)
      let omitted b =
        is_omitted_flex_basis ~enforce_spec b
        && not (substituted && enforce_spec)
      in
      (* CSS Flexbox 1 sec. 7.1.1 gives [none] and [auto] as the one-word names
         of [0 0 auto] and [1 1 auto], and the shorter spelling wins. *)
      match (g', s', b') with
      | Number 0., Number 0., (Auto : flex_basis) -> None
      | Number 1., Number 1., Auto -> Auto
      (* Sec. 7.1.1: an omitted shrink is [1], and the basis one or two factors
         omit is {!omitted_flex_basis}, so [g 1 b] is [g] and [g s b] is [g s]
         for that [b]. The other zero basis is another computed value, written
         as a lone basis below. *)
      | _, Number 1., b when omitted b -> Grow g'
      | _, _, b when omitted b -> Grow_shrink (g', s')
      (* Sec. 7.1: an omitted grow factor is 1 as well, so a lone basis is [1 1
         <basis>]. *)
      | Number 1., Number 1., Zero -> Basis (Px 0.)
      | Number 1., Number 1., b' when basis_stands_alone b' -> Basis b'
      | _ -> if g' == g && s' == s && b' == b then value else Full (g', s', b'))
  | _ -> value

let rec pp_order : order Pp.t =
 fun ctx -> function
  | Int i -> Pp.int ctx i
  | Calc c ->
      Values_calc.pp_calc_with ~unwrap_num:false ~bare_call:true
        ~bare_number_call:true pp_order ctx c
  | Inherit -> Pp.string ctx "inherit"
  | Initial -> Pp.string ctx "initial"
  | Unset -> Pp.string ctx "unset"
  | Revert -> Pp.string ctx "revert"
  | Revert_layer -> Pp.string ctx "revert-layer"
  | Var v -> pp_var pp_order ctx v

let rec pp_flex_direction : flex_direction Pp.t =
 fun ctx -> function
  | Var v -> pp_var pp_flex_direction ctx v
  | Row -> Pp.string ctx "row"
  | Row_reverse -> Pp.string ctx "row-reverse"
  | Column -> Pp.string ctx "column"
  | Column_reverse -> Pp.string ctx "column-reverse"
  | Inherit -> Pp.string ctx "inherit"
  | Initial -> Pp.string ctx "initial"
  | Unset -> Pp.string ctx "unset"
  | Revert -> Pp.string ctx "revert"
  | Revert_layer -> Pp.string ctx "revert-layer"

let rec pp_flex_wrap : flex_wrap Pp.t =
 fun ctx -> function
  | Var v -> pp_var pp_flex_wrap ctx v
  | Nowrap -> Pp.string ctx "nowrap"
  | Wrap -> Pp.string ctx "wrap"
  | Wrap_reverse -> Pp.string ctx "wrap-reverse"
  | Balance -> Pp.string ctx "balance"
  | Wrap_reverse_balance -> Pp.string ctx "wrap-reverse balance"
  | Inherit -> Pp.string ctx "inherit"
  | Initial -> Pp.string ctx "initial"
  | Unset -> Pp.string ctx "unset"
  | Revert -> Pp.string ctx "revert"
  | Revert_layer -> Pp.string ctx "revert-layer"

let rec pp_flex_flow : flex_flow Pp.t =
 fun ctx -> function
  | Var v -> pp_var pp_flex_flow ctx v
  | Flow (direction, wrap) -> (
      match (direction, wrap) with
      | Some direction, Some wrap ->
          pp_flex_direction ctx direction;
          Pp.space ctx ();
          pp_flex_wrap ctx wrap
      | Some direction, None -> pp_flex_direction ctx direction
      | None, Some wrap -> pp_flex_wrap ctx wrap
      | None, None -> Pp.string ctx "row")
  | Inherit -> Pp.string ctx "inherit"
  | Initial -> Pp.string ctx "initial"
  | Unset -> Pp.string ctx "unset"
  | Revert -> Pp.string ctx "revert"
  | Revert_layer -> Pp.string ctx "revert-layer"

(* CSS Flexbox 1 sec. 5.1: a component left out takes its longhand's initial -
   [row] for the direction (sec. 5.1) and [nowrap] for the wrap (sec. 5.2) - so
   writing one out names what leaving it out names, and the shorter spelling
   wins. Drained of both, the printer says [row], which names the same pair. *)
let normalize_flex_flow : flex_flow -> flex_flow =
 fun value ->
  match value with
  | Flow (direction, wrap) ->
      let direction =
        match direction with
        | Some (Row : flex_direction) -> Option.None
        | direction -> direction
      in
      let wrap =
        match wrap with
        | Some (Nowrap : flex_wrap) -> Option.None
        | wrap -> wrap
      in
      Flow (direction, wrap)
  | other -> other

let rec pp_flex_factor : flex_factor Pp.t =
 fun ctx -> function
  | Var v -> pp_var pp_flex_factor ctx v
  | Number value -> Pp.float ctx value
  (* Sec. 7.2 refuses a negative factor written on its own, so the wrapper comes
     off only around a leaf that is a factor by itself. *)
  | Calc c ->
      Values_calc.pp_calc_with ~bare_call:true ~bare_number_call:true
        ~unwrap_num:(match c with Num f -> f >= 0. | _ -> true)
        ~unwrap:(fun (v : flex_factor) ->
          match v with Number f -> f >= 0. | _ -> true)
        pp_flex_factor ctx c
  | Inherit -> Pp.string ctx "inherit"
  | Initial -> Pp.string ctx "initial"
  | Unset -> Pp.string ctx "unset"
  | Revert -> Pp.string ctx "revert"
  | Revert_layer -> Pp.string ctx "revert-layer"

let rec pp_flex_basis : flex_basis Pp.t =
 fun ctx -> function
  | Auto -> Pp.string ctx "auto"
  | Content -> Pp.string ctx "content"
  | Px f -> Pp.unit ctx f "px"
  | Cm f -> Pp.unit ctx f "cm"
  | Mm f -> Pp.unit ctx f "mm"
  | Q f -> Pp.unit ctx f "q"
  | In f -> Pp.unit ctx f "in"
  | Pt f -> Pp.unit ctx f "pt"
  | Pc f -> Pp.unit ctx f "pc"
  | Rem f -> Pp.unit ctx f "rem"
  | Em f -> Pp.unit ctx f "em"
  | Ex f -> Pp.unit ctx f "ex"
  | Cap f -> Pp.unit ctx f "cap"
  | Ic f -> Pp.unit ctx f "ic"
  | Ric f -> Pp.unit ctx f "ric"
  | Rlh f -> Pp.unit ctx f "rlh"
  | Pct f -> Pp.pct ctx f
  | Vw f -> Pp.unit ctx f "vw"
  | Vh f -> Pp.unit ctx f "vh"
  | Vmin f -> Pp.unit ctx f "vmin"
  | Vmax f -> Pp.unit ctx f "vmax"
  | Vi f -> Pp.unit ctx f "vi"
  | Vb f -> Pp.unit ctx f "vb"
  | Dvh f -> Pp.unit ctx f "dvh"
  | Dvw f -> Pp.unit ctx f "dvw"
  | Dvmin f -> Pp.unit ctx f "dvmin"
  | Dvmax f -> Pp.unit ctx f "dvmax"
  | Lvh f -> Pp.unit ctx f "lvh"
  | Lvw f -> Pp.unit ctx f "lvw"
  | Lvmin f -> Pp.unit ctx f "lvmin"
  | Lvmax f -> Pp.unit ctx f "lvmax"
  | Svh f -> Pp.unit ctx f "svh"
  | Svw f -> Pp.unit ctx f "svw"
  | Svmin f -> Pp.unit ctx f "svmin"
  | Svmax f -> Pp.unit ctx f "svmax"
  | Ch f -> Pp.unit ctx f "ch"
  | Lh f -> Pp.unit ctx f "lh"
  | Num f -> Pp.float ctx f
  | Zero -> Pp.char ctx '0'
  | Inherit -> Pp.string ctx "inherit"
  | Initial -> Pp.string ctx "initial"
  | Unset -> Pp.string ctx "unset"
  | Revert -> Pp.string ctx "revert"
  | Revert_layer -> Pp.string ctx "revert-layer"
  | Fit_content -> Pp.string ctx "fit-content"
  | Fit_content_arg length ->
      Pp.string ctx "fit-content(";
      pp_length ctx length;
      Pp.char ctx ')'
  | Max_content -> Pp.string ctx "max-content"
  | Min_content -> Pp.string ctx "min-content"
  (* Math functions mirror [length]; reuse its printer. *)
  | Clamp (a, b, c) -> pp_length ctx (Clamp (a, b, c))
  | Calc_size (basis, calc) -> pp_length ctx (Calc_size (basis, calc))
  | Min xs -> pp_length ctx (Min xs)
  | Max xs -> pp_length ctx (Max xs)
  | Round (s, a, b) -> pp_length ctx (Round (s, a, b))
  | Mod (a, b) -> pp_length ctx (Mod (a, b))
  | Rem_fn (a, b) -> pp_length ctx (Rem_fn (a, b))
  | Hypot xs -> pp_length ctx (Hypot xs)
  | Abs a -> pp_length ctx (Abs a)
  | Dimension { value; unit; repr } ->
      pp_length ctx (Dimension { value; unit; repr })
  | Var v -> pp_var pp_flex_basis ctx v
  (* Sec. 7.2.3 refuses a negative basis written bare, so a call holding one
     keeps the wrapper that makes it a clamped value (CSS Values 4 sec.
     10.12). *)
  | Calc cv ->
      pp_calc
        ~unwrap:(fun v ->
          match flex_basis_unit v with Some (_, n) -> n >= 0. | None -> true)
        pp_flex_basis ctx cv

let rec pp_flex : flex Pp.t =
 fun ctx -> function
  | Var v -> pp_var pp_flex ctx v
  | Initial -> Pp.string ctx "initial"
  | Inherit -> Pp.string ctx "inherit"
  | Unset -> Pp.string ctx "unset"
  | Revert -> Pp.string ctx "revert"
  | Revert_layer -> Pp.string ctx "revert-layer"
  | Auto -> Pp.string ctx "auto"
  | None -> Pp.string ctx "none"
  | Grow f -> pp_flex_factor ctx f
  (* Sec. 7.2 reads a lone [0] as the grow factor, so a lone zero basis has no
     unitless spelling and prints as the zero length it stands for. *)
  | Basis Zero -> Pp.unit ctx 0. "px"
  | Basis fb -> pp_flex_basis ctx fb
  | Grow_shrink (grow, shrink) ->
      pp_flex_factor ctx grow;
      Pp.space ctx ();
      pp_flex_factor ctx shrink
  | Full (grow, shrink, basis) ->
      pp_flex_factor ctx grow;
      Pp.space ctx ();
      (* CSS Flexbox 1 sec. 7.1.1: an omitted flex-shrink is [1], so [g b] reads
         back as [g 1 b]. A basis that serialises as a bare number ([0], [0px]
         -> [0], or a unitless basis) would reparse as the shrink factor, so the
         shrink stays to disambiguate. Leaving out a [0%] basis reads back as
         another node, {!normalize_flex}'s to make. *)
      let shrink_is_default =
        match shrink with Number 1.0 -> true | _ -> false
      in
      let basis_bare_number =
        match basis with Num _ | Zero | Px 0.0 -> true | _ -> false
      in
      if (not shrink_is_default) || basis_bare_number then (
        pp_flex_factor ctx shrink;
        Pp.space ctx ());
      pp_flex_basis ctx basis

let rec read_order t : order =
  let read_calc_order t =
    match read_integer_calc "order" t with
    | `Int n -> (Int n : order)
    | `Calc expr -> (Calc expr : order)
  in
  let read_var t : order = Var (read_var read_order t) in
  Cursor.enum_or_calls "order"
    [
      ("inherit", (Inherit : order));
      ("initial", Initial);
      ("unset", Unset);
      ("revert", Revert);
      ("revert-layer", Revert_layer);
    ]
    ~calls:
      (("calc", read_calc_order) :: ("var", read_var)
      :: Values.math_function_calls read_calc_order)
    ~default:(fun t -> (Int (Cursor.int t) : order))
    t

(* [[ wrap | wrap-reverse ] || balance] is order-free and takes each side at
   most once, so the pair reads either way round and [balance] alone stands for
   [wrap balance]. *)
let read_flex_wrap_balance_pair t : flex_wrap =
  let direction = ref Option.None and balance = ref false in
  let rec loop seen =
    Cursor.ws t;
    match Cursor.peek_keyword t with
    | Some "balance" when not !balance ->
        let _ = Cursor.ident t in
        balance := true;
        loop true
    | Some (("wrap" | "wrap-reverse") as d) when Option.is_none !direction ->
        let _ = Cursor.ident t in
        direction := Option.Some d;
        loop true
    | _ -> if not seen then Cursor.err_expected t "flex-wrap"
  in
  loop false;
  if not !balance then Cursor.err_expected t "balance";
  match !direction with
  | Option.Some "wrap-reverse" -> Wrap_reverse_balance
  | _ -> Balance

let rec read_flex_wrap t : flex_wrap =
  Cursor.enum_or_var "flex-wrap"
    [
      ("nowrap", (Nowrap : flex_wrap));
      ("inherit", Inherit);
      ("initial", Initial);
      ("unset", Unset);
      ("revert", Revert);
      ("revert-layer", Revert_layer);
    ]
    ~var:(fun t -> Var (Values.read_var read_flex_wrap t))
    ~default:(fun t ->
      Cursor.one_of
        [
          read_flex_wrap_balance_pair;
          (fun t ->
            Cursor.enum "flex-wrap"
              [ ("wrap", (Wrap : flex_wrap)); ("wrap-reverse", Wrap_reverse) ]
              t);
        ]
        t)
    t

let read_flex_flow_direction t : flex_direction =
  Cursor.enum "flex-flow direction"
    [
      ("row", (Row : flex_direction));
      ("row-reverse", Row_reverse);
      ("column", Column);
      ("column-reverse", Column_reverse);
    ]
    t

let read_flex_flow_wrap t : flex_wrap =
  Cursor.one_of
    [
      read_flex_wrap_balance_pair;
      (fun t ->
        Cursor.enum "flex-flow wrap"
          [
            ("nowrap", (Nowrap : flex_wrap));
            ("wrap", Wrap);
            ("wrap-reverse", Wrap_reverse);
          ]
          t);
    ]
    t

let read_flex_flow_part (direction : flex_direction option ref)
    (wrap : flex_wrap option ref) t =
  match (!direction, Cursor.option read_flex_flow_direction t) with
  | None, Some value ->
      direction := Some value;
      true
  | Some _, Some _ -> Cursor.err_invalid t "duplicate flex direction"
  | _, None -> (
      match (!wrap, Cursor.option read_flex_flow_wrap t) with
      | None, Some value ->
          wrap := Some value;
          true
      | Some _, Some _ -> Cursor.err_invalid t "duplicate flex wrap"
      | _, None -> Cursor.err_expected t "flex-flow")

let rec read_flex_flow t : flex_flow =
  Cursor.enum_or_var "flex-flow"
    [
      ("inherit", (Inherit : flex_flow));
      ("initial", Initial);
      ("unset", Unset);
      ("revert", Revert);
      ("revert-layer", Revert_layer);
    ]
    ~var:(fun t -> Var (Values.read_var read_flex_flow t))
    ~default:(fun t ->
      let direction : flex_direction option ref =
        ref (None : flex_direction option)
      in
      let wrap : flex_wrap option ref = ref (None : flex_wrap option) in
      let seen = ref false in
      (* CSS Flexbox 1 sec. 5.3: [flex-flow] is at most two values
         ([flex-direction] || [flex-wrap]). Stop once both slots are filled, and
         break on the first iteration where neither matches instead of letting
         [read_flex_flow_part] raise on the trailing [;] / [!important]. *)
      let rec loop () =
        Cursor.ws t;
        if Cursor.is_done t then ()
        else if Option.is_some !direction && Option.is_some !wrap then ()
        else
          let before = Cursor.save t in
          match read_flex_flow_part direction wrap t with
          | true ->
              seen := true;
              loop ()
          | false -> Cursor.restore t before
          | exception Cursor.Parse_error _ -> Cursor.restore t before
      in
      loop ();
      if not !seen then Cursor.err_expected t "flex-flow";
      Flow (!direction, !wrap))
    t

let read_non_negative_flex_number t =
  let value =
    match Cursor.peek t with
    | Some (Component.Preserved { kind = Token.Number_tok _; _ }) -> (
        let n, unit = Cursor.number_with_unit t in
        match unit with
        | None -> n
        | Some u ->
            Cursor.err_invalid t (String.concat "" [ "flex factor unit: "; u ]))
    | _ -> (
        match (Values.read_number t : Values.number) with
        | Values.Num value -> value
        | _ -> Cursor.err_invalid t "flex number must resolve to a number")
  in
  if value < 0. then Cursor.err_invalid t "negative number not allowed";
  value

let rec read_flex_factor t : flex_factor =
  let read_number t =
    (Number (read_non_negative_flex_number t) : flex_factor)
  in
  (* A bare call carries no [calc()] wrapper for a printer to put back, so one
     that folds to a factor the literal grammar takes is that factor. CSS Values
     4 sec. 10.12 keeps a call whose value leaves the [0,inf] range instead of
     invalidating it, and only the call round-trips. *)
  let read_math t : flex_factor =
    match read_calc ~result_type:`Number read_flex_factor t with
    | Num n when n >= 0. -> Number n
    | expr -> Calc expr
  in
  Cursor.enum_or_calls "flex factor"
    [
      ("inherit", (Inherit : flex_factor));
      ("initial", Initial);
      ("unset", Unset);
      ("revert", Revert);
      ("revert-layer", Revert_layer);
    ]
    ~calls:
      (("var", fun t -> Var (Values.read_var read_flex_factor t))
      :: ("calc", read_math)
      :: Values.math_function_calls read_math)
    ~default:read_number t

let flex_basis_of_length t (length : length) : flex_basis =
  match length with
  | Px n -> Px n
  | Rem n -> Rem n
  | Em n -> Em n
  | Ex n -> Ex n
  | Pct n -> Pct n
  | Cm n -> Cm n
  | Mm n -> Mm n
  | Q n -> Q n
  | In n -> In n
  | Pt n -> Pt n
  | Pc n -> Pc n
  | Cap n -> Cap n
  | Ic n -> Ic n
  | Ric n -> Ric n
  | Rlh n -> Rlh n
  | Vw n -> Vw n
  | Vh n -> Vh n
  | Vmin n -> Vmin n
  | Vmax n -> Vmax n
  | Vi n -> Vi n
  | Vb n -> Vb n
  | Dvh n -> Dvh n
  | Dvw n -> Dvw n
  | Dvmin n -> Dvmin n
  | Dvmax n -> Dvmax n
  | Lvh n -> Lvh n
  | Lvw n -> Lvw n
  | Lvmin n -> Lvmin n
  | Lvmax n -> Lvmax n
  | Svh n -> Svh n
  | Svw n -> Svw n
  | Svmin n -> Svmin n
  | Svmax n -> Svmax n
  | Ch n -> Ch n
  | Lh n -> Lh n
  | Zero -> Zero
  | Fit_content -> Fit_content
  | Fit_content_arg arg -> (Fit_content_arg arg : flex_basis)
  | Max_content -> Max_content
  | Min_content -> Min_content
  | Inherit -> Inherit
  | Initial -> Initial
  | Unset -> Unset
  | Revert -> Revert
  | Revert_layer -> Revert_layer
  (* [read_length_unit] wraps a known-unit zero in [Dimension { unit; repr }] to
     preserve the authored spelling. Map back to the typed [flex_basis] form so
     [flex-basis: 0px] / [flex-basis: 0%] type-check. CSS Flexbox 1 sec. 7.2:
     [flex-basis] accepts [<'width'>] which accepts [<length-percentage>]. *)
  | Dimension { value = 0.; unit = "%"; _ } -> Pct 0.
  | Dimension { value = 0.; unit = "px"; _ } -> Px 0.
  | Dimension { value = 0.; unit = "cm"; _ } -> Cm 0.
  | Dimension { value = 0.; unit = "mm"; _ } -> Mm 0.
  | Dimension { value = 0.; unit = "q"; _ } -> Q 0.
  | Dimension { value = 0.; unit = "in"; _ } -> In 0.
  | Dimension { value = 0.; unit = "pt"; _ } -> Pt 0.
  | Dimension { value = 0.; unit = "pc"; _ } -> Pc 0.
  | Dimension { value = 0.; unit = "rem"; _ } -> Rem 0.
  | Dimension { value = 0.; unit = "em"; _ } -> Em 0.
  | Dimension { value = 0.; unit = "ex"; _ } -> Ex 0.
  | Dimension { value = 0.; unit = "cap"; _ } -> Cap 0.
  | Dimension { value = 0.; unit = "ic"; _ } -> Ic 0.
  | Dimension { value = 0.; unit = "ric"; _ } -> Ric 0.
  | Dimension { value = 0.; unit = "rlh"; _ } -> Rlh 0.
  | Dimension { value = 0.; unit = "vw"; _ } -> Vw 0.
  | Dimension { value = 0.; unit = "vh"; _ } -> Vh 0.
  | Dimension { value = 0.; unit = "vmin"; _ } -> Vmin 0.
  | Dimension { value = 0.; unit = "vmax"; _ } -> Vmax 0.
  | Dimension { value = 0.; unit = "vi"; _ } -> Vi 0.
  | Dimension { value = 0.; unit = "vb"; _ } -> Vb 0.
  | Dimension { value = 0.; unit = "dvh"; _ } -> Dvh 0.
  | Dimension { value = 0.; unit = "dvw"; _ } -> Dvw 0.
  | Dimension { value = 0.; unit = "dvmin"; _ } -> Dvmin 0.
  | Dimension { value = 0.; unit = "dvmax"; _ } -> Dvmax 0.
  | Dimension { value = 0.; unit = "lvh"; _ } -> Lvh 0.
  | Dimension { value = 0.; unit = "lvw"; _ } -> Lvw 0.
  | Dimension { value = 0.; unit = "lvmin"; _ } -> Lvmin 0.
  | Dimension { value = 0.; unit = "lvmax"; _ } -> Lvmax 0.
  | Dimension { value = 0.; unit = "svh"; _ } -> Svh 0.
  | Dimension { value = 0.; unit = "svw"; _ } -> Svw 0.
  | Dimension { value = 0.; unit = "svmin"; _ } -> Svmin 0.
  | Dimension { value = 0.; unit = "svmax"; _ } -> Svmax 0.
  | Dimension { value = 0.; unit = "ch"; _ } -> Ch 0.
  | Dimension { value = 0.; unit = "lh"; _ } -> Lh 0.
  (* Math functions over <length-percentage> carry across unchanged:
     [flex_basis] mirrors [length]'s constructors. [Sign] (a <number>) and
     [Minmax] (grid only) are not valid here, so they stay rejected. *)
  | Clamp (a, b, c) -> Clamp (a, b, c)
  | Min xs -> Min xs
  | Max xs -> Max xs
  | Round (s, a, b) -> Round (s, a, b)
  | Mod (a, b) -> Mod (a, b)
  | Rem_fn (a, b) -> Rem_fn (a, b)
  | Hypot xs -> Hypot xs
  | Abs a -> Abs a
  | Calc_size (basis, calc) -> Calc_size (basis, calc)
  (* Every other authored spelling reaches [length] as a [Dimension] carrying
     its own text, [1e3px] and [10.0px] among them, and sec. 7.2 takes each of
     them as a [<length-percentage>]. *)
  | Dimension { value; unit; repr } -> Dimension { value; unit; repr }
  (* A length in a unit no constructor above names, a container unit of CSS
     Values 4 sec. 6.1.4 among them, is a [<length-percentage>] all the same and
     keeps its unit as a dimension. *)
  | length -> (
      match calc_length_unit length with
      | Some (unit, value) ->
          Dimension { value; unit; repr = Pp.string_of_float value }
      | None -> Cursor.err_invalid t "unsupported flex-basis value")

(* CSS Values 4 sec. 10.8 gives an operand no keyword: [auto], [content], the
   intrinsic sizes and the CSS-wide keywords are not [<calc-value>]s, so
   [keywords] is off here and [calc(auto)] fails the way the browser drops it.
   Sec. 10.12 checks the range on the value the calculation resolves to, so an
   operand, the only reading with [keywords] off, takes either sign. *)
let rec read_flex_basis_in_math t : flex_basis =
  read_flex_basis_with ~keywords:false t

and read_flex_basis_with ?(keywords = true) t : flex_basis =
  Cursor.enum_or_calls "flex-basis"
    (if keywords then
       [
         ("auto", (Auto : flex_basis));
         ("content", Content);
         ("inherit", Inherit);
         ("initial", Initial);
         ("unset", Unset);
         ("revert", Revert);
         ("revert-layer", Revert_layer);
       ]
     else [])
    ~calls:
      [
        ("var", fun t -> Var (read_var (read_flex_basis_with ~keywords) t));
        ( "calc",
          fun t ->
            Calc (read_calc ~result_type:`Value read_flex_basis_in_math t) );
        (* CSS Sizing 4 (ED) sec. 7 takes for the basis any sizing keyword the
           context allows, and [flex-basis] allows [content]. *)
        ( "calc-size",
          fun t ->
            flex_basis_of_length t (Values.read_calc_size ~content:true t) );
      ]
      (* CSS Flexbox 1 sec. 7.2.3 reads the basis as a [<'width'>], so it takes
         the intrinsic sizes the box sizes take. *)
    ~default:(fun t ->
      let size t =
        read_length ~allow_negative:(not keywords) ~sizing:true
          ~with_keywords:keywords t
        |> flex_basis_of_length t
      in
      let pos = Cursor.save t in
      match Cursor.option Cursor.number_with_unit t with
      | Some (0.0, None) -> (Zero : flex_basis)
      | Some _ ->
          Cursor.restore t pos;
          size t
      | None -> size t)
    t

let read_flex_basis t : flex_basis = read_flex_basis_with t

module Flex = struct
  (* Helper functions for flex parsing *)
  (* [flex: auto] is [1 1 auto], which the flex value spells [Auto] rather than
     as a basis of its own. *)
  (* Sec. 7.1 gives [flex] the [<'flex-basis'>] grammar, but Chromium 153 drops
     [flex:1 calc-size(auto,size)] and [flex:calc-size(content,size)] where it
     reads the same [flex-basis], and no shipping engine paints either, so the
     default mode refuses a [calc-size()] basis there and keeps the fallback
     before it. [enforce_spec] relies on the specification alone and reads it. *)
  let read_shorthand_basis t : flex_basis =
    match read_flex_basis t with
    | Calc_size _ when not (Cursor.enforce_spec t) ->
        Cursor.err_invalid t "calc-size() as a flex basis"
    | basis -> basis

  let read_basis_only t =
    match (read_shorthand_basis t : flex_basis) with
    | Auto -> (Auto : flex)
    | basis -> Basis basis

  let read_factor t : flex_factor =
    (* A flex factor is a [<number>]: a [var()], a math function (held unfolded;
       the optimize+minify pass folds a constant one to a literal), or a literal
       number. *)
    if Cursor.looking_at_func "var" t then Var (read_var read_flex_factor t)
    else if Cursor.looking_at_func "calc" t || Values.looking_at_math_function t
    then Calc (read_calc ~result_type:`Number read_flex_factor t)
    else Number (read_non_negative_flex_number t)

  let read_grow_shrink_basis t =
    (* Parse grow [shrink] [basis]; a [50%] / [10px] is a basis, not a
       factor. *)
    let grow = read_factor t in
    let shrink =
      Cursor.option
        (fun t ->
          Cursor.ws t;
          read_factor t)
        t
    in
    (* Optional basis (defaults to 0%) *)
    let basis =
      Cursor.option
        (fun t ->
          Cursor.ws t;
          read_shorthand_basis t)
        t
    in
    match (shrink, basis) with
    | None, None -> Grow grow
    | Some s, None -> Grow_shrink (grow, s)
    | _, Some b -> Full (grow, Option.value shrink ~default:(Number 1.0), b)

  (* Sec. 7.1.1 joins the factor group and the basis with a [||], so the basis
     may lead. An omitted shrink is 1. *)
  let read_basis_grow_shrink t =
    let basis = read_shorthand_basis t in
    Cursor.ws t;
    let grow = read_factor t in
    let shrink =
      Cursor.option
        (fun t ->
          Cursor.ws t;
          read_factor t)
        t
    in
    Full (grow, Option.value shrink ~default:(Number 1.0), basis)
end

let rec read_flex t : flex =
  Cursor.enum_or_var "flex"
    [
      ("initial", (Initial : flex));
      ("inherit", Inherit);
      ("unset", Unset);
      ("revert", Revert);
      ("revert-layer", Revert_layer);
      (* [none] is the whole value on its own; [auto] and [content] are also the
         basis half of the [||], so they are left to the basis reader. *)
      ("none", (None : flex));
    ]
    ~var:(fun t ->
      (* A lone var() is the whole value; a var() followed by more components is
         a grow/shrink/basis sequence whose first factor happens to be a var. *)
      let snap = Cursor.save t in
      let v = read_var read_flex t in
      Cursor.ws t;
      if Cursor.is_done t || Cursor.peek_comma t then (Var v : flex)
      else (
        Cursor.restore t snap;
        Cursor.one_of
          [
            Flex.read_grow_shrink_basis;
            Flex.read_basis_grow_shrink;
            Flex.read_basis_only;
          ]
          t))
    ~default:
      (Cursor.one_of
         [
           Flex.read_grow_shrink_basis;
           Flex.read_basis_grow_shrink;
           Flex.read_basis_only;
         ])
    t
