// Paint wide-gamut colours on a canvas in headless Chromium and record the
// sRGB bytes of each: node generate.js CHROME OUT.tsv
//
// The colours are color() spellings in every predefined space but srgb and
// color-mix() of two hex colours, or a hex and a color(), in each of those
// spaces, drawn from a fixed seed, plus the hand-picked cases at the top.
"use strict";
const fs = require("fs");
const os = require("os");
const path = require("path");
const { execFileSync } = require("child_process");

const [, , chrome, out] = process.argv;
const N = 3000;

let seed = 0x5eed;
const rnd = () => {
  seed = (seed + 0x6d2b79f5) | 0;
  let t = seed;
  t = Math.imul(t ^ (t >>> 15), t | 1);
  t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
  return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
};
const pick = (xs) => xs[Math.floor(rnd() * xs.length)];
const spaces = ["srgb-linear", "display-p3", "a98-rgb", "prophoto-rgb",
  "rec2020", "xyz", "xyz-d50", "xyz-d65"];
const hex = () => "#" + [0, 1, 2].map(() =>
  Math.floor(rnd() * 256).toString(16).padStart(2, "0")).join("");
const number = () => {
  const d = 2 + Math.floor(rnd() * 4);
  return String(Math.round(rnd() * 10 ** d) / 10 ** d);
};
const color = (space) =>
  `color(${space} ${number()} ${number()} ${number()})`;

const colours = [
  "color-mix(in a98-rgb,red,blue)",
  "color-mix(in a98-rgb,red,#00f)",
  "color(a98-rgb .43 0 .491)",
  "color(a98-rgb .429 0 .49)",
  "color(a98-rgb .4293 0 .4905)",
];
while (colours.length < N) {
  const space = pick(spaces);
  const r = rnd();
  if (r < 0.45) colours.push(color(space));
  else if (r < 0.85) colours.push(`color-mix(in ${space},${hex()},${hex()})`);
  else {
    const p = Math.round(rnd() * 100);
    colours.push(`color-mix(in ${space},${color(pick(spaces))} ${p}%,${hex()})`);
  }
}

const page = `<!doctype html><pre id=o></pre><script>
const cs = ${JSON.stringify(colours)};
const cv = document.createElement("canvas");
cv.width = cs.length; cv.height = 1;
const cx = cv.getContext("2d", { willReadFrequently: true });
cs.forEach((c, i) => { cx.fillStyle = "#000"; cx.fillStyle = c; cx.fillRect(i, 0, 1, 1); });
const d = cx.getImageData(0, 0, cs.length, 1).data;
const rows = cs.map((c, i) => c + "\\t" + [d[4*i], d[4*i+1], d[4*i+2]].join(" "));
document.getElementById("o").textContent = "<" + "<<" + rows.join("\\n") + ">" + ">>";
</script>`;
const dir = fs.mkdtempSync(path.join(os.tmpdir(), "cascade-colour-"));
const file = path.join(dir, "page.html");
fs.writeFileSync(file, page);
const dom = execFileSync(chrome, ["--headless", "--disable-gpu", "--dump-dom",
  "file://" + file], { maxBuffer: 1 << 28 }).toString();
const version = execFileSync(chrome, ["--version"]).toString().trim();
const body = dom.match(/&lt;&lt;&lt;([\s\S]*?)&gt;&gt;&gt;/)[1];
fs.writeFileSync(out, `# ${version}, canvas bytes of each colour\n${body}\n`);
fs.rmSync(dir, { recursive: true });
