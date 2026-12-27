// docmath.js
document.addEventListener('DOMContentLoaded', () => {
  const vars = Object.create(null);

  function parseNumber(text) {
    const cleaned = String(text).replace(/[$,%\s,]/g, '').trim();
    const v = parseFloat(cleaned);
    return Number.isNaN(v) ? 0 : v;
  }

  function formatValue(value, fmt) {
    if (fmt === undefined) return String(value);

    if (fmt === "int")
      return Math.round(value).toString();

    if (fmt === "percent")
      return value.toFixed(2) + "%";

    if (fmt === "currency")
      return "$" + value.toFixed(2);

    const n = parseInt(fmt, 10);
    if (!Number.isNaN(n))
      return value.toFixed(n);

    return String(value);
  }

  function recompute() {
    const exprEls = document.querySelectorAll('.dm-expr');
    const env = Object.assign({}, vars);

    exprEls.forEach(el => {
      const name = el.dataset.name;
      const expr = el.dataset.expr || "";
      const fmt = el.dataset.format;

      try {
        const fn = Function(...Object.keys(env), "return " + expr);
        const value = fn(...Object.values(env));

        if (typeof value === 'number' && Number.isFinite(value)) {
          el.textContent = formatValue(value, fmt);
        } else {
          el.textContent = String(value);
        }

        if (name) env[name] = value;
      } catch (e) {
        el.textContent = 'ERR';
      }
    });
  }

  const varEls = document.querySelectorAll('.dm-var');

  varEls.forEach(el => {
    const name = el.dataset.name;
    if (!name) return;

    const initial =
      el.dataset.value !== undefined
        ? el.dataset.value
        : el.textContent;

    const value = parseNumber(initial);
    vars[name] = value;

    const trimmedInitial = String(initial).trim();
    el.textContent = el.dataset.format
      ? formatValue(value, el.dataset.format)
      : (trimmedInitial || String(value));

    el.addEventListener('keydown', e => {
      if (e.key === 'Enter') {
        e.preventDefault();
        el.blur();
      }
    });

    el.addEventListener('input', () => {
      vars[name] = parseNumber(el.textContent);
      recompute();
    });
  });

  recompute();
});
