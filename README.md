---
title: README
---

# Technology

1.  The source of the blog is on a [git repository](https://github.com/chaoxu/chaoxu.github.io/tree/develop). 
2.  html files are hosted on [GitHub Pages](https://pages.github.com). 
3.  The blog source is compiled by [hakyll](http://jaspervdj.be/hakyll/).
4.  The content is written use my variation of [Pandoc's Markdown](http://johnmacfarlane.net/pandoc/README.html#pandocs-markdown), I call it [ChaoDoc](https://github.com/chaoxu/chaoxu.github.io/blob/develop/ChaoDoc.hs).
5.  Coded most of the things in [Sublime Text 3](http://www.sublimetext.com/3).
9.  The site uses [chao-ui](https://github.com/chaoxu/chao-ui)'s technical essay profile. Shared styles live in `css/theme.css` and `css/essay.css`. Site-specific layout lives in `css/site-home.css` and `css/site-blog.css`.
10. The math are shown with [KaTex](https://katex.org/), rendered offline.
11. Typography and reusable visual components follow the [chao-ui essay guidance](https://github.com/chaoxu/chao-ui/blob/main/docs/essay.md). Mathematical notation uses KaTeX's coordinated fonts.
12. To compile just `ChaoDoc.hs`, you need `pandoc` and `citeproc`. To compile the `site.hs`, additionally you need `hakyll`.
13. The homepage uses Python, Jinja2, Mistune and PyYAML. Install the versions in `requirements.txt` in a virtual environment.
14. Node runs `render-math.cjs` for posts, pages, feeds and the homepage. The KaTeX 0.19.1 distribution and font licenses in `files/katex/` come from chao-ui.

## Local verification

With the Stack dependencies for LTS 20.26 and the Python environment ready, run the following from the repository root.

```sh
stack build
stack exec chaosite clean
stack exec chaosite build
python3 pub.py > _site/index.html
python3 check-site.py _site
```

The checker reads the output directory without making network requests. It checks local targets, fragments, CSS assets, HTML structure, MathML, both RSS feeds and sitemap coverage. A clean build removes stale files that could hide broken links.

With Playwright and Chromium available, run `node tests/archive-search.cjs _site` to test archive search against the rendered math.

# Notes

- I made an [syntax highlighting file](https://gist.github.com/chaoxu/195ce33124f384a2f4e4) for sublime 3, so in Markdown it can also highlight latex codes.

## KB-backed pages

`pages/math-harness.md` is generated from the canonical math-harness essay in the author's Knowledge Base. Edit that source, run `python3 sync-kb-math-harness.py`, commit and push the generated page on `develop`, then run `./push.sh` to update its stable URL.
