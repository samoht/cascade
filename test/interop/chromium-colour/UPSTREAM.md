# Chromium colour bytes provenance

- Oracle: headless Chromium, the version on the first line of
  `traces/wide-gamut.tsv` (Google Chrome for Testing 153.0.8010.12)
- Imported material: none. `scripts/generate.js` draws 3000 wide-gamut
  `color()` and `color-mix()` spellings from a fixed seed, fills a canvas
  pixel with each, and records the bytes `getImageData` reads back.
- License: the traces are cascade's own measurements, under the project's
  licence, reproduced in [LICENSE](LICENSE).

Normal tests read only the committed trace; the browser runs only during an
explicit refresh, which reads `CHROME` or takes the newest
`chromium-headless-shell` in the playwright cache:

```sh
REGEN=1 dune build @test/interop/chromium-colour/regen-traces
```
