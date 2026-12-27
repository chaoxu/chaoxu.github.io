// Pandoc and pub.py emit escaped TeX in plain span.math elements.
const katex = require("./files/katex/katex.min.js");
const input = require("node:fs").readFileSync(0, "utf8");
const isFeed = process.argv.includes("--feed");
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

function cleanFeedMath(rendered) {
  // Strip KaTeX wrapper spans and <semantics>/<annotation> so RSS readers
  // receive clean standalone MathML with zero duplicated TeX text.
  return rendered
    .replace(/<annotation\s+encoding="application\/x-tex">[\s\S]*?<\/annotation>/g, "")
    .replace(/<semantics>([\s\S]*?)<\/semantics>/g, "$1")
    .replace(/^<span class="katex-display"><span class="katex">([\s\S]*)<\/span><\/span>$/, "$1")
    .replace(/^<span class="katex">([\s\S]*)<\/span>$/, "$1");
}

const math = /<span\s+class="math(?: (inline|display))?">([^<]*)<\/span>/g;
process.stdout.write(input.replace(math, (_, mode, tex) => {
  const rendered = katex.renderToString(decode(tex), {
    displayMode: mode === "display",
    output: isFeed ? "mathml" : "htmlAndMathml",
    macros: { ...macros },
    strict: "ignore",
  });
  return isFeed ? cleanFeedMath(rendered) : rendered;
}));
