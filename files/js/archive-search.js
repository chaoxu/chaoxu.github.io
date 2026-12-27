(function () {
  const input = document.querySelector(".archive-filter-input");
  const table = document.querySelector(".postindex");
  if (!input || !table) return;

  const tbody = table.querySelector("tbody");
  const thead = table.querySelector("thead");
  const tagBar = document.getElementById("post-tags");
  const statusEl =
    document.getElementById("post-filter-status") ||
    document.getElementById("cnpost-filter-status");
  const emptyEl =
    document.getElementById("post-empty") ||
    document.getElementById("cnpost-empty");
  const isZh = document.documentElement.lang.startsWith("zh");

  const DISPLAY_LABELS = {
    "algorithm": "Algorithm",
    "math": "Math",
    "haskell": "Haskell",
    "bsu reu": "BSU REU",
    "graph theory": "Graph Theory",
    "combinatorial optimization": "Combinatorial Optimization",
    "data structure": "Data Structure",
    "computational geometry": "Computational Geometry",
    "braid group": "Braid Group",
    "puzzle": "Puzzle",
    "optimization": "Optimization",
    "group theory": "Group Theory",
    "computational complexity": "Computational Complexity",
    "random": "Random",
    "matching": "Matching",
    "classical": "Classical",
    "flow": "Flow",
    "tax": "Tax",
    "finance": "Finance",
  };

  function canonicalTag(raw) {
    const low = raw.trim().replace(/\s+/g, " ").toLowerCase();
    if (low === "algorithms") return "algorithm";
    if (low === "classic") return "classical";
    return low;
  }

  function labelForTag(key) {
    if (DISPLAY_LABELS[key]) return DISPLAY_LABELS[key];
    return key.replace(/\b\w/g, ch => ch.toUpperCase());
  }

  const tagCounts = new Map();
  const rows = Array.from(tbody.querySelectorAll("tr"), row => {
    // Search the visible formula once. Keep the live MathML for screen readers.
    const copy = row.cloneNode(true);
    copy.querySelectorAll(".katex-mathml").forEach(node => node.remove());
    const visibleText = copy.textContent.replace(/\u200b/g, "").replace(/\s+/g, " ").toLowerCase();

    const rawAttr = row.getAttribute("data-tags") || "";
    const rawTags = rawAttr.split(",").map(t => t.trim()).filter(Boolean);
    const canonSet = new Set();
    rawTags.forEach(raw => {
      const c = canonicalTag(raw);
      if (!c) return;
      if (!canonSet.has(c)) {
        canonSet.add(c);
        tagCounts.set(c, (tagCounts.get(c) || 0) + 1);
      }
    });

    const tagSearchParts = rawTags.map(t => t.toLowerCase()).concat(Array.from(canonSet));
    const searchText = (visibleText + " " + tagSearchParts.join(" ")).trim();
    return { row, searchText, tags: canonSet };
  });

  const CURATED_PILLS = [
    "algorithm",
    "math",
    "combinatorial optimization",
    "graph theory",
    "computational geometry",
    "haskell",
    "puzzle",
    "tax",
    "finance",
  ];

  let activeTag = "";
  let tagButtons = [];

  if (tagBar && tagCounts.size > 0) {
    const featuredTags = CURATED_PILLS.filter(tag => tagCounts.has(tag));

    if (featuredTags.length > 0) {
      const makeBtn = (tagKey, label, pressed) => {
        const btn = document.createElement("button");
        btn.type = "button";
        btn.className = "archive-tag-pill" + (pressed ? " is-active" : "");
        btn.setAttribute("data-tag", tagKey);
        btn.setAttribute("aria-pressed", String(pressed));
        btn.textContent = label;
        btn.addEventListener("click", () => {
          activeTag = activeTag === tagKey ? "" : tagKey;
          syncTagButtons();
          applyFilter();
        });
        tagBar.appendChild(btn);
        tagButtons.push(btn);
      };

      makeBtn("", "All", true);
      featuredTags.forEach(tagKey => makeBtn(tagKey, labelForTag(tagKey), false));
    }
  }

  function syncTagButtons() {
    tagButtons.forEach(btn => {
      const key = btn.getAttribute("data-tag") || "";
      const active = key === activeTag;
      btn.classList.toggle("is-active", active);
      btn.setAttribute("aria-pressed", String(active));
    });
  }

  function applyFilter() {
    const query = input.value.trim().replace(/\s+/g, " ").toLowerCase();
    const isFiltering = Boolean(query || activeTag);
    let shown = 0;

    rows.forEach(({ row, searchText, tags }) => {
      const matchesTag = !activeTag || tags.has(activeTag);
      const matchesQuery = !query || searchText.includes(query);
      const visible = matchesTag && matchesQuery;
      row.hidden = !visible;
      if (visible) shown++;
    });

    if (thead) thead.hidden = shown === 0;
    if (emptyEl) emptyEl.hidden = shown !== 0;

    if (statusEl) {
      if (!isFiltering) {
        statusEl.hidden = true;
        statusEl.textContent = "";
      } else {
        statusEl.hidden = false;
        if (isZh) {
          statusEl.textContent = `显示 ${shown} / ${rows.length} 篇文章`;
        } else {
          const noun = shown === 1 ? "post" : "posts";
          const suffix = activeTag ? ` in ${labelForTag(activeTag)}` : "";
          statusEl.textContent = `${shown} of ${rows.length} ${noun}${suffix}`;
        }
      }
    }
  }

  input.addEventListener("input", applyFilter);
})();
