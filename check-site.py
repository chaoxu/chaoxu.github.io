#!/usr/bin/env python3
"""Offline checks for a clean Hakyll build after pub.py has run."""
import json
import re
import sys
import xml.etree.ElementTree as ET
from collections import Counter
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urljoin, urlsplit

ROOT = "https://chaoxu.prof/"
HOSTS = {"chaoxu.prof", "www.chaoxu.prof", "chaoxu.github.io"}
VOID = set("area base br col embed hr img input link meta param source track wbr".split())
errors = []
targets = {}
links = []
redirects = {}


def css_urls(path, css):
    css = re.sub(r"/\*.*?\*/", "", css, flags=re.S)
    for match in re.finditer(r"""(?:url\(\s*|@import\s+(?!url\())["']?([^"'\s)]+)""", css, re.I):
        links.append((path, match[1]))


class Page(HTMLParser):
    def __init__(self, path, fragment=False):
        super().__init__()
        self.path = path
        self.fragment = fragment
        self.site = not fragment and not path.startswith("files/")
        self.ids = set()
        self.stack = []
        self.count = Counter()
        self.level = 0

    def error(self, msg):
        errors.append(f"{self.path}:{self.getpos()[0]}: {msg}")

    def handle_starttag(self, tag, attrs):
        a = dict(attrs)
        self.count[tag] += 1
        if len(a) != len(attrs):
            self.error(f"duplicate attribute on {tag}")
        if tag not in VOID:
            self.stack.append(tag)
        if "id" in a:
            if not a["id"] or a["id"] in self.ids:
                self.error(f"empty or duplicate id {a['id']!r}")
            self.ids.add(a["id"])
        if tag == "a" and a.get("name"):
            self.ids.add(a["name"])
        for key in ("href", "src", "poster", "action", "data-src", "xlink:href",
                    "data-background-image", "data-background-video"):
            if key in a:
                self.link(a[key])
        if tag == "object" and "data" in a:
            self.link(a["data"])
        for key in ("srcset", "data-srcset"):
            for entry in a.get(key, "").split(","):
                if entry.strip():
                    self.link(entry.split()[0])
        if "style" in a:
            css_urls(self.path, a["style"])
        if tag == "meta" and a.get("http-equiv", "").lower() == "refresh":
            dest = re.search(r";\s*url\s*=\s*(.+)", a.get("content", ""), re.I)
            if dest:
                redirects[self.path] = dest[1].strip("'\" ")
                self.link(redirects[self.path])
            else:
                self.error("invalid refresh redirect")
        if tag == "img" and "alt" not in a:
            self.error("missing alt")
        if self.site:
            if tag == "html" and not a.get("lang"):
                self.error("missing language")
            if tag == "iframe" and not a.get("title"):
                self.error("missing frame title")
            if re.fullmatch("h[1-6]", tag):
                if int(tag[1]) > self.level + 1:
                    self.error("skipped heading level")
                self.level = int(tag[1])
            for key in ("aria-labelledby", "aria-controls", "for"):
                for value in a.get(key, "").split():
                    self.link("#" + value)
            if tag == "span" and "katex" in a.get("class", "").split():
                self.count["katex"] += 1
        if (self.site or self.fragment) and tag == "span":
            if {"math", "katex-error"}.intersection(a.get("class", "").split()):
                self.error("unrendered math")

    def handle_data(self, data):
        if self.stack[-1:] == ["style"]:
            css_urls(self.path, data)

    def handle_startendtag(self, tag, attrs):
        self.handle_starttag(tag, attrs)
        if tag not in VOID:
            self.handle_endtag(tag)

    def handle_endtag(self, tag):
        if self.stack[-1:] == [tag]:
            self.stack.pop()
        elif self.site:
            self.error(f"unexpected closing {tag}, expected {self.stack[-1:]}")

    def link(self, url):
        if not url:
            self.error("empty URL")
        elif self.fragment and not urlsplit(url).scheme:
            self.error(f"relative feed URL {url}")
        else:
            links.append((self.path, url))

    def check(self, text):
        self.feed(text)
        self.close()
        if not self.fragment and not text.lstrip().lower().startswith("<!doctype html>"):
            self.error("missing doctype")
        if self.site:
            if self.stack:
                self.error(f"unclosed tags {self.stack[:3]}")
            for tag in ("html", "head", "title", "body", "main", "h1"):
                if self.count[tag] != 1:
                    self.error(f"expected one {tag}, got {self.count[tag]}")
            if self.count["katex"] != self.count["math"]:
                self.error("KaTeX / MathML count mismatch")


def resolve(path, url):
    parsed = urlsplit(urljoin(ROOT + path, url))
    if parsed.hostname not in HOSTS:
        return None, None
    target = unquote(parsed.path).lstrip("/")
    if not target or target.endswith("/"):
        target += "index.html"
    return target, unquote(parsed.fragment)


def check_xml(root, pages):
    if root.tag != "{http://www.sitemaps.org/schemas/sitemap/0.9}urlset":
        errors.append("invalid sitemap root")
    urls = [e.findtext("{*}loc") or "" for e in root.findall("{*}url")]
    expected = {ROOT + ("" if p == "index.html" else p)
                for p in pages - redirects.keys()
                if p not in {"404.html", "README.html", "pages/math-harness.html"}}
    if set(urls) != expected or len(urls) != len(expected):
        errors.append(f"sitemap coverage or duplicates: {sorted(expected ^ set(urls))}")
    for url in urls:
        links.append(("sitemap.xml", url))
    for date in root.findall("{*}url/{*}lastmod"):
        if not re.fullmatch(r"\d{4}-\d{2}-\d{2}", date.text or ""):
            errors.append(f"invalid lastmod {date.text}")


def check_feed(path, root, prefix):
    if root.tag != "rss" or root.get("version") != "2.0":
        errors.append(f"{path}: expected RSS 2.0")
    self_link = root.find("channel/{http://www.w3.org/2005/Atom}link[@rel='self']")
    if self_link is None or self_link.get("href") != ROOT + path:
        errors.append(f"{path}: incorrect Atom self link")
    items = root.findall("channel/item")
    expected = sorted((ROOT + p for p in targets if p.startswith(prefix)), reverse=True)[:10]
    actual = [i.findtext("link") for i in items]
    if not items or actual != expected:
        errors.append(f"{path}: wrong latest posts")
    for elem in root.iter():
        if elem.tag == "link" or elem.tag == "guid":
            links.append((path, elem.text or ""))
        elif elem.tag == "{http://www.w3.org/2005/Atom}link":
            links.append((path, elem.get("href", "")))
    for item in items:
        if item.findtext("guid") != item.findtext("link"):
            errors.append(f"{path}: mismatched guid")
        if any(not item.findtext(k) for k in ("title", "description", "link", "pubDate")):
            errors.append(f"{path}: incomplete item")
        desc = item.findtext("description") or ""
        if "katex-html" in desc or "<annotation" in desc:
            errors.append(f"{path}: duplicated/CSS-dependent math in feed description")
        Page(path, fragment=True).check(desc)


def main(site):
    files = {f.relative_to(site).as_posix() for f in site.rglob("*") if f.is_file()}
    pages = set()
    formulas = 0
    for path in sorted(files):
        if path.endswith(".css"):
            css_urls(path, (site / path).read_text())
        if not path.endswith(".html"):
            continue
        text = (site / path).read_text()
        if text.strip() == "google-site-verification: " + path:
            continue
        page = Page(path)
        page.check(text)
        targets[path] = page.ids
        if page.site:
            pages.add(path)
            formulas += page.count["math"]
    for path in ("index.html", "publications.html", "blog.html", "cnblog.html", "404.html"):
        if path not in pages:
            errors.append("missing " + path)
    if "pages/churn-cn.html" in files:
        errors.append("retired pages/churn-cn.html should not be built")
    if "robots.txt" not in files:
        errors.append("missing robots.txt")
    else:
        robots = (site / "robots.txt").read_text()
        if "Sitemap: https://chaoxu.prof/sitemap.xml" not in robots:
            errors.append("robots.txt missing sitemap declaration")
    if "files/pub-abstracts.json" not in files:
        errors.append("missing files/pub-abstracts.json")
    else:
        abstracts = json.loads((site / "files/pub-abstracts.json").read_text())
        if not isinstance(abstracts, dict) or not abstracts:
            errors.append("files/pub-abstracts.json is empty or invalid")
        for pid, frag in abstracts.items():
            if 'class="math' in frag or "katex-error" in frag:
                errors.append(f"files/pub-abstracts.json:{pid}: unrendered math")
    for folder in ("posts", "cnposts", "pages"):
        for source in (Path(__file__).parent / folder).glob("*.md"):
            if folder + "/" + source.with_suffix(".html").name not in pages:
                errors.append(f"missing output for {source.name}")
    if redirects.get("pages/tools.html") != "/blog.html":
        errors.append("missing Tools redirect to the writing archive")
    check_xml(ET.parse(site / "sitemap.xml").getroot(), pages)
    for prefix in ("", "cn"):
        path = prefix + "rss.xml"
        check_feed(path, ET.parse(site / path).getroot(), prefix + "posts/")
    checked = 0
    for path, url in links:
        target, anchor = resolve(path, url)
        if target is None:
            continue
        checked += 1
        seen = set()
        while target in redirects and target not in seen:
            seen.add(target)
            target, fragment = resolve(target, redirects[target])
            anchor = fragment or anchor
        if target is None:
            continue
        if target in seen or target not in files:
            errors.append(f"{path}: missing target or redirect loop {url}")
        elif anchor and target in targets and anchor.lower() != "top":
            # Reveal uses #/slide-id for slide navigation.
            if target.startswith("files/presentations/"):
                anchor = anchor.lstrip("/")
            if anchor not in targets[target]:
                errors.append(f"{path}: unknown fragment {url}")
    for error in sorted(set(errors)):
        print(error, file=sys.stderr)
    print(f"{len(pages)} pages, {len(targets)-len(pages)} embedded HTML files, "
          f"{formulas} formulas, {checked} internal references, {len(redirects)} redirects, "
          f"2 RSS feeds, 1 sitemap, {len(errors)} errors")
    return int(bool(errors))


if __name__ == "__main__":
    try:
        sys.exit(main(Path(sys.argv[1] if len(sys.argv) > 1 else "_site")))
    except (ET.ParseError, OSError, ValueError) as exc:
        sys.exit(f"site check failed: {exc}")
