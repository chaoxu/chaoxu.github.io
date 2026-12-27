// Run after building the site, with Playwright and Chromium available.
const assert = require("node:assert/strict");
const path = require("node:path");
const { chromium } = require("playwright");

async function check() {
  const site = path.resolve(process.argv[2] || "_site");
  const browser = await chromium.launch();
  try {
    const page = await browser.newPage();
    // Serve only local build output, without starting a server.
    await page.route("**/*", route => {
      const url = new URL(route.request().url());
      if (url.origin !== "https://site.invalid") return route.abort();
      return route.fulfill({ path: path.join(site, url.pathname) });
    });
    await page.goto("https://site.invalid/blog.html");
    const input = page.locator("#post-filter");
    const rows = page.locator("#post-table tbody tr:visible");
    const status = page.locator("#post-filter-status");
    const emptyMsg = page.locator("#post-empty");
    const count = await rows.count();
    const link = page.locator('a[href="/posts/2019-01-31-bottleneck-k-link-path.html"]');
    const ihgLink = page.locator('a[href="/pages/ihg-point-value.html"]');
    assert.equal(await ihgLink.count(), 1, "IHG point value should be listed in Writing");
    assert.equal(await link.locator(".katex-mathml").count(), 1);
    assert.ok(await status.isHidden(), "Status hidden when unfiltered");

    await input.fill("Bottleneck k-link path");
    assert.ok(await link.isVisible(), "Bottleneck k-link path should match its visible title");
    assert.equal(await rows.count(), 1);
    assert.ok(await status.isVisible());

    await input.fill("Bottleneck kkk-link path");
    assert.equal(await rows.count(), 0);
    assert.ok(await emptyMsg.isVisible(), "Empty state visible when no posts match");

    await input.fill("2019");
    assert.ok(await link.isVisible());
    assert.ok(await emptyMsg.isHidden());

    // Search by tag text
    await input.fill("travel");
    assert.ok(await ihgLink.isVisible(), "Tag text search should match IHG point value");

    // Combine tag pill + text search
    assert.equal(await page.locator("#post-tags .archive-tag-pill").count(), 10, "Should display 10 compact tag pills");
    await input.clear();
    const financePill = page.locator('#post-tags button[data-tag="finance"]');
    await financePill.click();
    assert.equal(await financePill.getAttribute("aria-pressed"), "true");
    assert.ok(await ihgLink.isVisible());
    assert.equal(await rows.count(), 2);

    await input.fill("box spread");
    assert.equal(await rows.count(), 1);
    assert.ok(await ihgLink.isHidden());

    // Reset via All pill and clear input
    await input.clear();
    await page.locator('#post-tags button[data-tag=""]').click();
    assert.equal(await rows.count(), count);
    assert.ok(await status.isHidden());
    assert.equal(await link.locator(".katex-mathml").count(), 1);

    await page.goto("https://site.invalid/cnblog.html");
    await page.locator("#cnpost-filter").fill("覆盖问题");
    const chinese = page.locator("#cnpost-table tbody tr:visible");
    assert.equal(await chinese.count(), 1);
    assert.match(await chinese.innerText(), /覆盖问题/);
    console.log("Archive search passed for visible math, tag pills, tag search, status, empty state, IHG listing, and Chinese title.");
  } finally {
    await browser.close();
  }
}

check().catch(error => {
  console.error(error);
  process.exitCode = 1;
});
