// Pandoc and pub.py emit escaped TeX in plain span.math elements.
const katex = require("./files/katex/katex.min.js");
const input = require("node:fs").readFileSync(0, "utf8");
const entities = { lt: "<", gt: ">", amp: "&", quot: '"', apos: "'" };
const macros = {
  "\\C": "\\mathbb{C}",
  "\\F": "\\mathbb{F}",
  "\\e": "\\varepsilon",
  "\\eps": "\\varepsilon",
  "\\mex": "\\mathop{\\operatorname{mex}}",
  "\\lcm": "\\mathop{\\operatorname{lcm}}",
  "\\dist": "\\mathop{\\operatorname{dist}}",
  "\\bigtriangleright": "{\\mathop{\\Large \\triangleright}}",
  "\\bigtriangleleft": "{\\mathop{\\Large \\triangleleft}}",
  "\\set": "\\left\\{ #1 \\right\\}",
  "\\floor": "\\left\\lfloor #1 \\right\\rfloor",
  "\\ceil": "\\left\\lceil #1 \\right\\rceil",
  "\\abs": "\\left| #1 \\right|",
  "\\norm": "\\left\\| #1 \\right\\|"
};

function decode(source) {
  return source.replace(/&(lt|gt|amp|quot|apos|#\d+|#x[\da-f]+);/gi, (_, key) =>
    entities[key] ?? String.fromCodePoint(Number(key.slice(1).replace(/^x/i, "0x"))));
}

const math = /<span\s+class="math(?: (inline|display))?">([^<]*)<\/span>/g;
process.stdout.write(input.replace(math, (_, mode, tex) =>
  katex.renderToString(decode(tex), {
    displayMode: mode === "display",
    output: process.argv.includes("--feed") ? "mathml" : "htmlAndMathml",
    macros: { ...macros },
    strict: "ignore",
  })));
