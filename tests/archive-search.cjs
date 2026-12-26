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
    const count = await rows.count();
    const link = page.locator('a[href="/posts/2019-01-31-bottleneck-k-link-path.html"]');
    assert.equal(await link.locator(".katex-mathml").count(), 1);
    await input.fill("Bottleneck k-link path");
    assert.ok(await link.isVisible(), "Bottleneck k-link path should match its visible title");
    assert.equal(await rows.count(), 1);
    await input.fill("Bottleneck kkk-link path");
    assert.equal(await rows.count(), 0);
    await input.fill("2019");
    assert.ok(await link.isVisible());
    await input.clear();
    assert.equal(await rows.count(), count);
    assert.equal(await link.locator(".katex-mathml").count(), 1);
    await page.goto("https://site.invalid/cnblog.html");
    await page.locator("#cnpost-filter").fill("覆盖问题");
    const chinese = page.locator("#cnpost-table tbody tr:visible");
    assert.equal(await chinese.count(), 1);
    assert.match(await chinese.innerText(), /覆盖问题/);
    console.log("Archive search passed for visible math, duplicate text, year, reset and Chinese title.");
  } finally {
    await browser.close();
  }
}

check().catch(error => {
  console.error(error);
  process.exitCode = 1;
});
