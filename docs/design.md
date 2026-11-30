# Design notes

How the implementation keeps the guarantees in
[invariants.md](invariants.md). The invariants are the contract; these notes
describe the mechanisms behind them and change with the code.

## Authored spellings

A few parser nodes keep the text the author wrote beside the value:
`Authored_hex` for a hex colour, the number text of a `Dimension`, and the
quote and source text of a quoted `content` string. The pretty printer writes
that text back (`0.90rem`, `#0000FF` and `"\66oo"` print as read), the
minified printer writes the value, and normalize drops the text, so two
spellings of one value are one normal form with one `Declaration.hash`, which
factoring buckets on. `Css.of_string ~preserve_source:true` keeps the
byte-exact input in a separate `source` snapshot, which optimising and the
other transforms leave untouched.

A number's value stops where its print does. The printer writes a number to
eight decimals, so the lexer reads a representation running past them, or
carrying an exponent, as the value that print reads back as (`Pp.printed`):
`33.33333333333333%` is the node `33.33333333%` is. The representation keeps
every authored digit (`Token.authored_value`), and the minifier of an opaque
stream guards on it, so a stream printed as written loses none.

A number an unknown can scale or amplify is the exception. CSS Values 4 sec.
5.3 (Real Numbers: the `<number>` type) makes a `<number>` a real number, sec.
10.2 to 10.7 define every math function on the reals, and Chromium keeps the
double: with `--k:100000000` it computes
`calc(.123456789px*var(--k) - 12345678px)` as .890625px and the eight-decimal
`.12345679px` spelling as 1px. An unknown is a `var()`, `sibling-index()`, an
`attr()`, a typed leaf, or a math function holding one; anything else is a
number known at minify time (`Values_calc.static_number`). A number is scaled,
keeps the double of all its digits and prints the shortest digits of it,
wherever an unknown can set the weight its rounding reaches the result with
(`Values_calc.operands_scaled`):

- a factor of a `*` or `/` whose other factor is an unknown;
- a divisor holding an unknown, since `1/x` amplifies near zero;
- any argument of `pow()`, `sqrt()`, `exp()`, `log()`, `tan()`, `asin()`,
  `acos()`, `atan2()`, `sign()`, `round()`, `mod()` or `rem()` holding an
  unknown, whose derivative an argument can make unbounded or whose result
  jumps where an argument crosses a point an unknown can move it to;
- anything inside a scaled operand.

Measured in Chromium 153 against the eight-decimal spelling in one `calc()`,
`pow(var(--k), 1.234567894)` moves by 1.41 at `--k:1000000`,
`pow(1.0000000123, var(--k))` by 197669 at `--k:1000000000`,
`round(var(--k), 1.234567891)` by .8, `exp(1.123456789 + var(--k))` by about
200 at `--k:25`, and `sign(1.234567891 + var(--k))` by 1 at
`--k:-1.23456789`. A sum, and the arguments of `min()`, `max()`, `clamp()`,
`abs()`, `hypot()`, `sin()`, `cos()` and `atan()`, pass the rounding through
at a weight of at most one, so their operands are scaled only where the call
is: `min(12345678.123456789, var(--k))` and its eight-decimal spelling compute
alike.

The calc reader reads a product, or a math function, holding an unknown again
over the components with every number at its authored value and takes the
scaled operands from that reading (`Values_calc.with_scaled_numbers`); the
printer sets `Pp.exact` on the same operands. Reader and printer decide on one
predicate over one tree, so a scaled number prints the digits that read back
as its node and every other number prints the eight decimals that do: two
spellings that print alike are still one node, and the output settles in one
pass. The optimiser folds a scaled operand without rounding it, and leaves a
sum of two typed leaves there unfolded, since that fold rounds. A quotient
Cascade computes keeps its six-figure budget beside a typed leaf, which is
most often the literal it reads as (`calc(1/3*100%)`), and loses it beside a
substitution. A sum and a product of known numbers keep the budget.

A colour function (rgb, hsl, hwb, lab, lch, oklab, oklch, color, but not a
relative one) with a number whose readings differ, a `var()` fallback's or a
math function's included, is read twice more, once with every number as its
double (`Token.authored_value`) and once as its nearest 32-bit float.
`Values_color_fold.decidable_channels` compares the bytes the three paint, the
32-bit reading in 32-bit arithmetic. A colour whose bytes wait on a
substitution or on a construct cascade does not compute is compared by its
numbers as printed against the doubles, and by its alpha and rgb channel bytes
under the 32-bit reading. When they differ the reader returns
`Authored_color`, the source with its whitespace minified, which no fold
rewrites and the printer writes back as it is. `Variables` collects the
references of its reading, `Css.inline_vars` substitutes into its printed
tokens and reads the result again, and `Context.eval` does the same through
`Context_paint`. The alpha rounding of a colour the fold leaves a function
takes the fewest decimals from three whose byte is the authored one under
both readings.

A custom property's tokens keep their spelling. Normalize removes only the
whitespace CSS reads as nothing (`canonicalize_math_whitespace_components`).
The minified printer (`Parser.to_string_custom_minified`) writes each other
token from its representation, so no number, sign, ident case, url quote,
colour or `calc()` is respelled. A string is the exception: it prints in
double quotes with its escapes resolved (`'\66oo'` as `"foo"`), which reads
back as the same token. The printer drops whitespace only between two tokens
that read back as the same two without it. A hash never ends a token by
itself, since its name runs over every name code point.

## Math functions over several units

A comparison over units with a fixed ratio (`Values_calc.compared_results`)
compares their values in the type's canonical unit and answers the argument
it picks, as written, so no converted coefficient reaches the print; two
values a conversion leaves a hair apart (`1cm`, `10mm`) are one
(`same_quantity`). A sum converts a time through `ms` and an angle through
`deg`, where whole values stay whole and the folded leaf reads back to the
same float. `rad` has an irrational ratio, so a sum holding one stays, and
`hypot()`, `round()`, `mod()` and `rem()` fold over one unit only, since
their result is a coefficient no literal spells exactly. A call that does not
fold prints bare only where the printer passes `~bare_call` to
`pp_calc_with`: a time, a percentage, `font-stretch`, `font-size-adjust`,
`text-size-adjust` and `border-image-slice` read the bare call back as the
same calculation node, while a length slot reads a bare `min()` into its own
typed node, so a length calculation keeps its `calc()`.

## Substitutions beside components

A typed reader gives a `var()` beside other components one slot of the
property's grammar and decides defaults, elisions and order around it. The
declaration reader keeps such a reading only when its pretty print passes
`Declaration_core.slots_kept` against the source: every substitution call as
written, among the same separators and inside the same functions, with no
component added, dropped or moved. Otherwise it keeps the value as an
`Unknown_property` token stream under the property's name.
`Declaration.normalize` applies the same test to each fold of such a value and
keeps the value when a fold fails it. A substitution may supply commas, so a
comma list is compared run by run: a segment holding a substitution keeps its
slots, and a run of segments holding none stays on each side where it was,
free to fold inside. The normalisers keep what the test would refuse whole: a
`box-shadow` keeps an `inset` written after a body holding a `var()`
(`Trailing`), a gradient keeps a direction written before a `var()` first
stop and never merges two `var()` stops, and `flex` keeps the unit of a zero
basis after a `var()` factor: the factor may supply nothing, and a bare `0`
after one factor is the shrink. That is the one respelling in place that
moves a component to another slot. A zero length loses its unit only where no
`<number>` can stand, and beside a `var()` that slot may shift, which matters
only where a neighbouring slot takes a number: `flex` does; `font` does not,
since a `0` there cannot be a weight (its range starts at 1) and Chromium 153
reads it as the size either way. `Context.eval` substitutes the references a
context binds into such a stream and reads the result again, so a value that
types once substituted evaluates as any other.

## Colour folds

`Values.normalize_color` keeps a colour in its interpolation class: a legacy
sRGB colour folds to hex or a name through its sRGB bytes, and a Lab-family or
`color()` colour stays in its own notation, its coefficients rounded to the
canonical budget and up to five decimals finer where the coarser rounding
would change the sRGB fold verdict (`verdict_preserving`). The verdict is
taken in two arithmetics. CSS Color 4's, with its conversion bound, stands for
every engine. Chromium's stands for what Chromium paints wherever its
arithmetic departs: for every predefined `color()` space but `srgb`, CSS
Color 4 sec. 10 leaves the precision to the engine, and Chromium converts in
32-bit floats through XYZ-D50 with skia's ICC-derived matrices, a 2.2 power
for a98-rgb where sec. 10.6 has 563/256, and skcms's approximate power for
`srgb-linear` (`Color_space.engine_srgb`, which reproduces Chromium 153's canvas
bytes on the 3000 colours of `test/interop/chromium-colour`). A rounding keeps
both verdicts. When both are the same known bytes, the rounding is a bound
rather than the answer: each coefficient may take the exact value rounded
down or up at no more decimals than the rounding kept, and the colour takes
the shortest such spelling that paints those bytes in both, as a double and
as a 32-bit float, within the 0.002 OKLab budget. A value whose own move
leaves the budget is dropped before the search. Where CSS Color 4 places the
colour out of gamut and Chromium's bytes are known, a rounding that moves those
bytes first tries the other rounding of each coefficient at the same precision,
so the result is its own rounding and a second pass keeps it. A static
`color-mix()` or relative colour folds to the colour it computes to, a
`color(srgb ...)` for an
sRGB mix, and the fold is kept only when it prints no longer than the call.
A mix that involves a departing space verdicts on what Chromium paints for
the mix itself, which is not always what it paints for the colour the mix
computes to: CSS Color 4 computes `color-mix(in a98-rgb,red,blue)` to an
sRGB red of 128.518, Chromium paints the mix 128 and that colour, rounded, 129.
Where cascade does not reproduce Chromium's conversion of an operand, or the
emulated byte lies within 0.002 of a half, the mix stays a call. A `none`
component is never resolved, so the canonical projection adds no colour
normalisation of its own.

## Interning and physical identity

`Declaration.v` and `Declaration.theme_guarded` intern each declaration in a
per-domain weak table (`lib/declaration_core.ml`), so equal declarations built
in one domain are one object and `equal_declaration` answers most pairs with
`==`. A pass returns its input physically when it changes nothing
(`map_preserve`, `x == y` checks). `List.memq` over declarations, in
`lib/rule_trace.ml`, `lib/rule_order.ml` and `lib/rule.ml`, asks whether a pass
kept a declaration equal to the one given, which holds only under both
properties. "optimize preserves physical identity on a fixed point" in
`test/test_optimize.ml` and `fuzz/fuzz_optimize.ml`, and "equal_declaration
agrees with compare" in `fuzz/fuzz_declaration.ml`, check them.

## The canonical comparison

Each side runs `Css.optimize ~regroup:false`, judged for the default targets
unless `--enforce-spec` (`?judge`), then `Css.flatten_nesting`, the optimiser
again and `Css.canonicalize_rule_order`, and the two minified prints are
compared byte for byte (`canonical_of_stylesheet` in
`lib/diff/css_compare.ml`). Regrouping is off because it depends on how the
input happened to order its rules.

The projection (`lib/rule_order.mli`) adds normalisations emission does not
make:

- `@media not all and (X)` against `not (X)` (Media Queries 4 sec. 2.2.1,
  2.3 and 2.5), and `min-X`/`max-X` against the range form (sec. 2.4.3 and
  2.4.4), which a Level 3 parser rejects, so `--enforce-spec` emission keeps
  the long forms;
- in a custom property's tokens, a quoted font family against its ident
  sequence where a bare generic family proves a font stack, a time (`500ms`
  against `.5s`) and, bar `--lossless`, an angle; emission keeps the tokens as
  written;
- a repeating quotient against its six-figure value (`calc(1/3*100%)` against
  `33.3333%`), bar `--lossless`, the bound M6 sets;
- a run of `@property` rules sorted by name, keeping the last registration of
  each (CSS Properties and Values API 1 sec. 3), which is the last valid one
  since the reader keeps no other as an `@property` (under `--enforce-spec`
  one a shipping engine drops stays as an unknown at-rule, which splits the
  run), and a top-level `@layer a,b;` name the following blocks already
  declare in that order (CSS Cascade 5 sec. 6.4.3);
- a legacy name alias (CSS Cascade 5 sec. 3.1, WHATWG Compatibility sec.
  3.4.1) read as its property where every release from the floors that parses
  one spelling of its value parses the other (`Declaration.fallback_for`, both
  ways), and a keyframe's declarations sorted as a rule's are;
- nested `@media` blocks read as the conjunction of their queries (CSS
  Conditional 3 sec. 2): each query splits into the conjuncts it is the `and`
  of, a media type alone and `all` and `only` dropping out (Media Queries 4
  sec. 2.2 and 2.3), and the sorted, deduplicated conjuncts nest one block
  each, while a negated query, a list and an `or` stay whole;
- `@keyframes` and `@font-face` rules gathered after the other statements of
  the stretch of their block that no statement holding one splits, by name,
  keeping the order of one keyframes name or font family.

The projection also reads every rule selector through
`Selector.sort_compounds`, which puts the simple selectors of a compound
between its type selector and its first pseudo-element in one order
(Selectors 4 sec. 3.1), so `.a.b` and `.b.a` compare as one selector.
Emission keeps the author's order, which nesting synthesis reads as a
prefix.

Beyond the optimiser's own deduplication, the projection deletes an
`@supports` guard false in every release of B, as one over a
`<general-enclosed>` term is (CSS Conditional 3 sec. 6), a superseded
registration or layer name, and, when judging, a prefix no target reads and
a rule no target parses. The structural diff's comparison key
(`Css.declaration_value_for_equivalence`) equates values of a proven type by
their minified spelling. A phantom canonical difference on equal content is
a projection gap in `rule_order.ml` or `rule_trace.ml`.

## The trace

The projection reads a run of style rules as the trace of its declarations:
an entry per declaration under its selector and conditions, two entries
ordered only where swapping them side by side could change a computed value,
and the form printed is a function of that partial order and the entries'
text. Where the run's rules begin and end, and which occurrences of a selector
were folded in which order, never reach it. A fact that frees a pair by
reading a third entry (a slot a later write of the group rewrites, a later
twin of one in the other's group) never rests on an entry the projection
drops: an entry is dropped only when it is redundant in the run's own order
and no such fact about another entry of its group is read off it. The
projection compares declarations by node, in normal form. Shorthand
composition runs on the rules the trace prints and keeps their order: the
box merge (`Shorthand_box.absorb_box_longhands`) folds a longhand into an
earlier shorthand only past declarations that write none of its slots, so a
printed form projects to itself.

## Target decisions

A target version is a floor: that release and every later one in the data.

`Supports.implemented_by` decides an `@supports` guard over those releases
when the run judges for targets (`?judge`). A declaration leaf is true from
the first release that parses every production its declaration uses, value
included, and is unknown in an engine whose releases disagree on it. `not`,
`and` and `or` follow CSS Conditional 3 sec. 6's three-valued logic engine by
engine, so the guard is unwrapped when true in every release and dropped when
false in every one. `Supports.never_holds` answers for a `<general-enclosed>`
term.

`Declaration.fallback_for` decides whether an earlier declaration is dead. It
is when, in each engine, the first release that parses it
(`Declaration.first_release`) parses the later one too, so, a shipped
production staying, no release from the floor to the newest in the data paints
it. It is asked of the same floors (`Ctx.floors`) by in-rule deduplication
(`Shorthand_dedup.deduplicate_step`), by same-selector shadowing across rules
(`Cover.covered`, `Rule.drop_shadowed`) and by the projection (`Rule_order`),
so whatever the minifier deletes the judge also counts dead.

The data has no key for a vendor-prefixed or legacy keyword (`-webkit-box`,
`-webkit-sticky`). `fallback_for` compares the prefixed words of the two
values and keeps an earlier value of the property before a later one using
such a keyword the earlier does not, where counting the key as read would
drop it. A prefixed value before one every floor parses (`display:flex`) is
dead in B and goes, inside one rule as across two. Any other production the
dataset names no key for counts as parsed, except the ones
`Declaration.first_release` knows a recorded release drops, a `clamp()` bound
of `none` and a CSS-wide keyword the dataset does not name (`revert-rule`):
their first release is `Support.Unrecorded`, so a fallback before them stays
and a guard over them is undecided.

`Declaration.composes` asks the same question of a shorthand against the
declarations it replaces. `Rule_index.splice`, the gate every indexed composer
emits through, and the box and overflow folds of `Shorthand_box` refuse a
composition it rejects.

`Merge.compatible` lists two selectors only when every engine ships them in
the same release. The projection splits a selector list into one rule per
branch only when `Merge.listable` says every release reads its branches alike
(`Rule_order.expand_lists`); any other list stays one rule. When judging, it
first drops a rule each target engine drops in every release
(`Merge.parsed_by_none`, `Rule_order.drop_unparsed_rules`). Only the recorded
facts about prefixed names settle that. An unshipped key does not, since the
data records a partial implementation as none.

## Cost models

Factoring, its preflight and the rule graph weigh a declaration by the length
of its minified print under the run's own `--lossless` and `--enforce-spec`,
which choose some spellings (an oklch chroma's `76%` or `.304`, a family
name's quotes). `Declaration.size` caches the default print's length; a
`Size.print`, which `Rule_graph.of_rules` and `Preflight.summarize` take,
carries the run's flags, and `Size.decl` measures the flagged print when one
is set. `optimize_factor` "factoring weighs the flagged print" checks it. A
rule weighs everything it prints, its nested statements included:
`Size.block` measures a rule with nested content by printing it. The `size`
case "rule size counts nested content" and the `rule_graph` case "node size
counts nested content" check it.

## Typed property decisions

The optimiser decides on the property, with two exceptions that read its
name. `Shorthand.read_by_no_target` matches a `-ms-`, `-o-` or `-khtml-`
prefix and the names `font-smooth` and `font-smoothing`, typed properties
such as `-ms-transform` included, and the projection drops such a declaration
when it judges for targets (`Rule_order.canonical_vendor_aliases`). The
vendor-twin drop of an untyped prefixed declaration (`text_vendor_alias_twin`
in `lib/shorthand_dedup.ml`) strips the prefix from its name and compares the
rest with the twin's name.

`Properties.is_vendor_prefixed` and `Properties.legacy_alias` match the
property GADT with no wildcard, so a new constructor fails the build until it
is classified. Each legacy name alias of the WHATWG Compatibility Standard
sec. 3.4.1 is a constructor typed under its unprefixed property's grammar,
which the reader picks once, so `legacy_alias` maps a typed case to a typed
case and an unknown property is no alias. A listed name is left out when some
target engine does not read it as its property under that grammar: the
`-webkit-mask-box-image` set, since no Chromium or Firefox release reads
`mask-border`; `-webkit-perspective` and `-webkit-background-origin`, whose
values Chromium reads past the unprefixed grammar (`5`, `padding`); and
`-webkit-mask`, which WebKit parses as a shorthand of its own.
`properties` "vendor prefix and aliases are property facts" checks the list,
and `css_compare_structure` "the mask-box-image set is no alias" the
comparison.

## Rewrites that move rules

Factoring a default value into a shared block keeps a rule's own declaration
when an earlier overlapping rule writes a different value.

Whether nesting may stay is `Ctx.parses_nesting`: every engine of the floors
at or past `css.selectors.nesting` in the compat data, and never under
`--enforce-spec`. Otherwise `Optimize.stylesheet` runs `Flatten.block` before
the pipeline. When it holds but `Ctx.parses_nested_declarations` does not
(every engine of the floors at or past `api.CSSNestedDeclarations`),
`Flatten.rules_with_nested_declarations` still flattens each rule holding a
nested declarations rule. The `&` relaxation and synthesis run only when
`Ctx.parses_nesting` holds.

Nesting synthesis is adjacent-only, within one cascade context, with an exact
selector extension under a non-list parent that carries no pseudo-element. It
leaves no `&` in what remains of the child, since CSS Nesting 1 sec. 4 has
that `&` name `:scope` or the enclosing rule, and it runs only when it
shortens the output.
Every composition goes through `Nest.substitute`, which splices in for `&`
only the parent branches without a pseudo-element and stands `:is()` of the
parent for an `&` left with none, a selector `Nest.keep_readable_branches`
then drops. In an `@scope` block `Flatten` composes under the parent with the
implied root spelled out (`& <parent>`, which sec. 3.5.1 weighs at zero) and
prints the bare composition when the nested selector starts with its parent
(`Nest.parent_first`); `Nest.merge_lone` merges there only in that case.

A rule holding `revert-rule` (`Declaration.rolls_back_rule`, which the reader
makes true by keeping every such declaration as tokens) is a run of its own in
the optimiser (`Optimize.rolls_back`, read where a run is collected, rejoined
and split after nested rules are lifted) and a barrier in the projection
(`Rule_order.element_rules`). `Cover.covered` and the projection's shadowing
never let such a declaration cover an earlier rule's write, and
`Nest.hoist_declaration_runs` leaves it in its nested declarations rule.

The rule graph (`lib/rule_graph.ml`) that factoring and merging reorder over
reads a rule with nested content as parts: its own declarations under its
selector, and each rule its body holds at any depth under the composed
selector `Nest.leaves` gives it, a conditional group's rules as though the
condition held. Two nodes conflict when one part of each does. The indexes
file a node under the union of its parts, and such a node stays out of the
compact runs, which assume one declaration per node. The factoring scan and
`Rule_graph.facts` read the same parts. A rule whose body holds an `@scope`
has no selector to weigh its scoped rules by, so factoring takes it as a
barrier and factors the runs on either side apart.

## Speed

Speed on real stylesheets is a requirement, and a slow path on realistic input
is a defect. `bench/corpus_sweep.sh` measures the SatCSS corpus.

## Registrations

`Optimize.known_registrations` is the one answer to what a custom property's
registration is. It knows none in a fragment. Under `--scope=stylesheet` it
takes the last `@property` for a name at the top level or in an `@layer`; one
inside another block, or kept as an unknown at-rule, leaves the name unknown.
The calc-simplifier context, the typed promotion of custom-property values and
the fold of a registered `var()` into a shorthand all read it.

## Partial shorthands

`Ctx.resets_held` answers whether a shorthand composed under
`--scope=stylesheet` resets a slot something else holds. `Optimize` builds it
from a count, per slot and importance, of the sheet's declarations that hold a
slot at other than its initial value, less the composing rule's own, and from
the slots the user-agent sheet holds: `font-weight`, `font-style`,
`font-size`, `font-family`, `background-color` and `background-image`.
`Shorthand_common.guard_reset` applies it to every composer that builds a
shorthand from part of its family. The default scope builds none: the border
composers, which leave out the `border-image` that `border` resets, compose
there only where the rule writes every `border-image` slot again after the
run (`Shorthand_held.bi_rewritten_after`).
