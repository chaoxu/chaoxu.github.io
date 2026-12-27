import argparse
import html
import json
import os
import re
import subprocess
import sys
from pathlib import Path

import mistune
import yaml
from jinja2 import Environment, FileSystemLoader

SPLIT_MARKER = "<!--PUB_ABSTRACT_SPLIT_9f4b2c-->"

SELECTED_WRITING = [
    {
        "date": "2026-07-18",
        "title": "AI Agents for the Working Mathematician",
        "url": "/posts/2026-07-18-ai-agents-for-the-working-mathematician.html",
    },
    {
        "date": "2026-01-20",
        "title": "Use a box spread as a line of credit",
        "url": "/posts/2026-01-20-use-a-box-spread-as-a-line-of-credit.html",
    },
    {
        "date": "2025-11-22",
        "title": "IHG point value",
        "url": "/pages/ihg-point-value.html",
    },
    {
        "date": "2020-07-11",
        "title": "Yotta Savings and covering designs",
        "url": "/posts/2020-07-11-yotta-savings-and-covering-designs.html",
    },
    {
        "date": "2019-11-27",
        "title": "Bounds on number of cuts",
        "url": "/posts/2019-11-27-bounds-on-cuts.html",
    },
    {
        "date": "2019-06-15",
        "title": "An algorithm for covert back-to-back ticketing",
        "url": "/posts/2019-06-15-covert-back-to-back-ticketing.html",
    },
]


def render_inline_math(renderer, text):
    return r'<span class="math">' + html.escape(text) + r"</span>"


def parse_inline_math(inline, m, state):
    text = m.group("math")
    state.append_token({"type": "inline_math", "raw": text})
    return m.end()


INLINE_MATH_PATTERN = r"\$(?P<math>.+?)\$"
mk = mistune.create_markdown(escape=False)
mk.inline.register("inline_math", INLINE_MATH_PATTERN, parse_inline_math, before="link")
mk.renderer.register("inline_math", render_inline_math)


def mki(x):
    rendered = mk(x)
    if rendered.startswith("<p>") and rendered.endswith("</p>\n"):
        return rendered[3:-5]
    return rendered


parse = mk
parsei = mki


def coauthor_list(xs, links):
    y = []
    for x in xs:
        link = ""
        if x != "Chao Xu":
            link = links.get(x) or ""
        y.append({"name": x, "link": link})
    return y


def yaml_loader(filepath):
    with open(filepath, "r", encoding="utf-8") as f:
        return list(yaml.load_all(f.read(), Loader=yaml.FullLoader))


def render_math(text):
    proc = subprocess.run(
        ["node", "render-math.cjs"],
        input=text,
        capture_output=True,
        encoding="utf-8",
        check=True,
    )
    return proc.stdout


def compact_lines(text):
    lines = [line for line in text.splitlines() if not re.match(r"^\s*$", line)]
    return "\n".join(lines) + "\n"


def mark_active_nav(html_text, active_href):
    nav_start = html_text.find('<nav class="pf-essay-navlinks"')
    if nav_start == -1:
        return html_text
    nav_end = html_text.find("</nav>", nav_start)
    if nav_end == -1:
        return html_text
    target = f'href="{active_href}"'
    nav_slice = html_text[nav_start:nav_end].replace(
        target, f'{target} aria-current="page"', 1
    )
    return html_text[:nav_start] + nav_slice + html_text[nav_end:]


def atomic_write(path: Path, content: str):
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_name(path.name + ".new")
    tmp.write_text(content, encoding="utf-8")
    os.replace(tmp, path)


def build_site_pages():
    docs = yaml_loader("pub.yaml")
    venues = docs[0]["venues"]
    people = docs[0]["people"]
    types = docs[0]["types"]
    papers_raw = docs[1:]

    abstract_fragments = []
    abstract_ids = []
    pub_ids = []

    def build_paper(paper):
        paper = dict(paper)
        pub_ids.append(paper["id"])
        paper["show"] = list(paper.get("show") or [])
        paper["title"] = parsei(paper["title"])
        paper["authors"] = coauthor_list(paper.get("authors") or [], people)
        if "notes" in paper:
            paper["notes"] = [parsei(note) for note in paper["notes"]]
        if "pub" in paper:
            name = paper["pub"]
            paper["pub"] = {"name": name, "venue": venues.get(name, name)}

        has_abstract = "abstract" in paper and bool(paper["abstract"])
        if has_abstract:
            paper["show"].append("a")
            frag = parse(paper["abstract"]).strip()
            if "dedication" in paper and paper["dedication"]:
                frag += f'\n<aside class="pub-dedication">{parsei(paper["dedication"])}</aside>'
            abstract_ids.append(paper["id"])
            abstract_fragments.append(frag)
        paper["has_abstract"] = has_abstract
        paper["selected"] = "cv-selected" if paper.get("selected") else "cv-non-selected"
        return paper

    parsed = []
    for key, title in types.items():
        parsed.append(
            {
                "title": title,
                "papers": [build_paper(p) for p in papers_raw if p["type"] == key],
            }
        )

    # Pre-render all abstracts through KaTeX in one batch for /files/pub-abstracts.json
    abstracts_map = {}
    if abstract_fragments:
        joined = f"\n{SPLIT_MARKER}\n".join(abstract_fragments)
        rendered_joined = render_math(joined)
        parts = rendered_joined.split(SPLIT_MARKER)
        if len(parts) != len(abstract_ids):
            raise RuntimeError(
                f"Abstract split mismatch: expected {len(abstract_ids)}, got {len(parts)}"
            )
        for pid, rendered_frag in zip(abstract_ids, parts):
            abstracts_map[pid] = rendered_frag.strip()

    env = Environment(loader=FileSystemLoader("."))

    index_tpl = env.get_template("index_template.html")
    index_html = compact_lines(
        index_tpl.render(
            selected_writing=SELECTED_WRITING,
            pub_ids_json=json.dumps(pub_ids, ensure_ascii=False),
        )
    )

    pub_tpl = env.get_template("publications_template.html")
    pub_raw = compact_lines(pub_tpl.render(pub_types=parsed))
    pub_html = render_math(mark_active_nav(pub_raw, "/publications.html"))

    abstracts_json = json.dumps(abstracts_map, ensure_ascii=False, separators=(",", ":"))
    return index_html, pub_html, abstracts_json


def main():
    parser = argparse.ArgumentParser(description="Build homepage, publications page, and abstracts JSON.")
    parser.add_argument(
        "--out-dir",
        type=Path,
        default=None,
        help="Output site directory (writes index.html, publications.html, and files/pub-abstracts.json).",
    )
    args = parser.parse_args()

    index_html, pub_html, abstracts_json = build_site_pages()

    if args.out_dir is not None:
        atomic_write(args.out_dir / "index.html", index_html)
        atomic_write(args.out_dir / "publications.html", pub_html)
        atomic_write(args.out_dir / "files" / "pub-abstracts.json", abstracts_json)
    else:
        default_site = Path("_site")
        if default_site.is_dir():
            atomic_write(default_site / "publications.html", pub_html)
            atomic_write(default_site / "files" / "pub-abstracts.json", abstracts_json)
        sys.stdout.write(index_html)


if __name__ == "__main__":
    main()
