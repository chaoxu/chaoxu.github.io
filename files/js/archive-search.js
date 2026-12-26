(function () {
  const input = document.querySelector(".archive-filter-input");
  const rows = Array.from(document.querySelectorAll(".postindex tbody tr"), row => {
    // Search the visible formula once. Keep the live MathML for screen readers.
    const copy = row.cloneNode(true);
    copy.querySelectorAll(".katex-mathml").forEach(node => node.remove());
    return { row, text: copy.textContent.toLowerCase() };
  });

  input.addEventListener("input", () => {
    const query = input.value.trim().toLowerCase();
    rows.forEach(({ row, text }) => {
      row.hidden = !text.includes(query);
    });
  });
})();
