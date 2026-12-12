const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");

async function verifyPages(browser, url, axePath, screenshots, form = process.env.MIND_ATLAS_BROWSER_FORM || "both") {
  assert(["mini", "long", "both"].includes(form), "Choose mini, long or both");
  const context = await browser.newContext({
    viewport: {width: 390, height: 844}, reducedMotion: "reduce"
  });
  const page = await context.newPage();
  const errors = [];
  page.on("crash", () => console.error("Chromium renderer crashed"));
  page.on("pageerror", error => errors.push(error.message));
  page.on("console", message => {
    if (message.type() === "error") errors.push(message.text());
  });
  try {
    await page.goto(new URL("../../", url).href, {waitUntil: "domcontentloaded"});
    await page.getByRole("link", {name: "Open The Mind Atlas", exact: true}).press("Enter");
    await page.waitForURL(url);
    const locator = page.frameLocator("iframe.app-frame");
    await locator.locator("#catalog-mini-ipip-20").waitFor({timeout: 120000});
    const frame = await (await page.locator("iframe.app-frame").elementHandle()).contentFrame();
    assert(frame, "Shinylive app frame is missing");
    const click = selector => locator.locator(selector).click();
    const select = (id, value) => locator.locator("#" + id).selectOption(value);
    const hasText = (selector, expected) => frame.waitForFunction(
      ([selector, text]) => document.querySelector(selector)?.textContent.includes(text), [selector, expected]);
    const checked = () => locator.locator("[data-mind-response]:checked").count();
    const storage = () => frame.evaluate(() => Object.keys(localStorage)
      .filter(key => key.startsWith("beautiful-chaos:mind-atlas:report:")));
    const screenshot = name => screenshots && page.screenshot({path: path.join(screenshots, name + ".png")});
    const axe = async mode => {
      if (!axePath) return;
      if (!await frame.evaluate(() => Boolean(window.axe))) await frame.addScriptTag({path: axePath});
      const violations = await frame.evaluate(async () => (await window.axe.run({
        runOnly: {type: "tag", values: ["wcag2a", "wcag2aa", "wcag21a", "wcag21aa", "wcag22aa"]}
      })).violations.map(rule => [rule.id, rule.nodes.map(node => [node.target, node.failureSummary])]));
      assert.deepEqual(violations, [], mode + " axe scan");
      assert(await frame.evaluate(() => document.documentElement.scrollWidth <= document.documentElement.clientWidth),
        mode + " horizontal overflow");
      console.log("PASS " + mode + " axe and layout");
    };
    assert.equal(await locator.locator("a.curio-back").getAttribute("href"), "../../../");
    assert(await frame.evaluate(() => matchMedia("(prefers-reduced-motion: reduce)").matches));
    const complete = async (n, answer, itemIds) => {
      for (let item = 1; item <= n; item++) {
        const itemId = itemIds[item - 1];
        await frame.waitForFunction(id => document.querySelector("[data-mind-runner]")?.dataset.itemId === id,
          itemId, {polling: 50, timeout: 8000}).catch(async error => {
            const progress = await locator.locator("#assessment-progress").textContent({timeout: 1000}).catch(() => null);
            throw new Error("Waiting for " + itemId + ". Progress: " + progress, {cause: error});
          });
        await frame.evaluate(({answer, action}) => {
          document.getElementById("assessment-response-" + answer).checked = true;
          document.getElementById("assessment-" + action).click();
        }, {answer, action: item === n ? "finish" : "next"});
      }
      await hasText("#results-title", "Your profile");
      await locator.locator(".mind-svg-dot").nth(4).waitFor({state: "attached"});
      assert.equal(await locator.locator(".mind-svg-dot").count(), 5);
    };
    const fixturePath = path.join(__dirname, "fixtures", "ipip-official-keys.csv");
    const rows = fs.readFileSync(fixturePath, "utf8").trim().split(/\r?\n/).slice(1);
    const ids = form => rows.map(row => row.split(",")).filter(row => row[0] === form).map(row => row[1]);
    const download = async (id, format) => {
      const link = locator.locator("#results-" + id);
      await frame.waitForFunction(id => document.getElementById("results-" + id)?.href.includes("/download/"), id);
      return link.evaluate(async (node, format) => {
        const response = await fetch(node.href);
        if (!response.ok) throw Error("Report download failed: " + response.status);
        return format === "json" ? response.json() : response.text();
      }, format);
    };
    if (form !== "long") {
      await axe("library mobile dark");
      await select("catalog-category", "experimental");
      await hasText("#catalog-cards", "No assessments match");
      await select("catalog-category", "personality");
      await click("#catalog-mini-ipip-20");
      await click("#mind-start");
      await hasText("#assessment-progress", "Item 1 of 20");
      assert.equal(await checked(), 0);
      await locator.locator("#assessment-next").press("Enter");
      await hasText("#assessment-error", "Choose a response before continuing");
      await locator.locator("#assessment-response-3").press("Space");
      await locator.locator("#assessment-next").press("Enter");
      await hasText("#assessment-progress", "Item 2 of 20");
      assert.equal(await checked(), 0);
      await frame.waitForFunction(() => document.activeElement.id === "assessment-prompt");
      await click("#assessment-previous");
      await hasText("#assessment-progress", "Item 1 of 20");
      assert(await locator.locator("#assessment-response-3").isChecked());
      await click("#assessment-next");
      await hasText("#assessment-progress", "Item 2 of 20");
      await click('summary:has-text("Review items")');
      await select("assessment-jump-to", "20");
      await click("#assessment-jump");
      await hasText("#assessment-progress", "Item 20 of 20");
      await click("#assessment-response-3");
      await click("#assessment-finish");
      await hasText("#assessment-error", "Unanswered items are 2, 3");
      await click('summary:has-text("Review items")');
      await click("#assessment-first");
      await hasText("#assessment-progress", "Item 1 of 20");
      await axe("runner mobile dark");
      await screenshot("mind-atlas-assessment");

      await complete(20, 3, ids("mini-ipip-20"));
      await hasText("#results-map", "Extraversion 50, Neuroticism 50");
      await axe("results mobile dark");
      await click("#curio-theme");
      assert.equal(await locator.locator("html").getAttribute("data-theme"), "light");
      await axe("results mobile light");
      await select("results-x", "agreeableness");
      await select("results-y", "agreeableness");
      await hasText("#results-map", "Choose two different dimensions");
      await select("results-y", "neuroticism");
      await click("#results-swap");
      await hasText("#results-map", "Neuroticism 50, Agreeableness 50");
      await click('[data-dimension="intellect_imagination"]');
      await hasText("#results-trait_detail", "Intellect/Imagination");

      const mini = await download("json", "json");
      assert.equal(mini.instrument_id, "mini-ipip-20");
      assert.deepEqual(mini.scales.map(scale => scale.raw_sum), [12, 12, 12, 12, 12]);
      assert.deepEqual(mini.scales.map(scale => scale.scale_position), [50, 50, 50, 50, 50]);
      const csv = await download("csv");
      assert.equal(csv.trim().split(/\r?\n/).length, 6);
      assert(csv.includes("scale_position") && csv.includes("instrument_version") && !csv.includes("IPIP_BFFM_"));
      const html = await download("html");
      assert(html.includes("Neuroticism") && html.includes("Official IPIP scoring key") && !html.includes("IPIP_BFFM_"));
      assert.equal((await storage()).length, 0);
      await click('summary:has-text("Save on this browser")');
      await click("#results-save");
      await hasText("#results-save-feedback", "Report saved on this browser");
      assert.equal((await storage()).length, 1);
      const saved = await frame.evaluate(() => JSON.parse(localStorage.getItem(Object.keys(localStorage)
        .find(key => key.startsWith("beautiful-chaos:mind-atlas:report:")))));
      assert.deepEqual(saved.totals, mini.totals);
      assert.equal(Object.keys(saved).length, 7);
      await click("#mind-saved");
      await hasText("[data-mind-history-status]", "1 saved report.");
      await click("[data-mind-saved-key]");
      await hasText("#results-title", "Your profile");
      await click("#mind-saved");
      await click("[data-mind-history-delete]");
      await hasText("[data-mind-history-status]", "Saved reports deleted");
      assert.equal((await storage()).length, 0);
      console.log("PASS all 20 Mini-IPIP items, charts, exports and opt-in report storage");
    }

    if (form !== "mini") {
      await click("#mind-library");
      await select("mind-locale", "ar");
      await locator.locator('#mind-screen [dir="rtl"]').first().waitFor();
      await click("#catalog-ipip-bffm-50");
      await click("#mind-start");
      await locator.locator('fieldset[lang="en"][dir="ltr"]').waitFor();
      assert.equal(await checked(), 0);
      await select("mind-locale", "en");
      await locator.locator('#mind-screen > [lang="en"]').waitFor();
      await complete(50, 5, ids("ipip-bffm-50"));
      const long = await download("json", "json");
      assert.equal(long.instrument_id, "ipip-bffm-50");
      assert.deepEqual(long.scales.map(scale => scale.raw_sum), [30, 34, 34, 18, 38]);
      await hasText("#results-map", "Extraversion 50, Emotional Stability 20");
      await page.setViewportSize({width: 1440, height: 1040});
      if (await locator.locator("html").getAttribute("data-theme") !== "light") await click("#curio-theme");
      await axe("results desktop light");
      await click("#curio-theme");
      await axe("results desktop dark");
      await frame.evaluate(() => document.getElementById("results-title").scrollIntoView({block: "start"}));
      await screenshot("mind-atlas-profile");
      if (screenshots) {
        await locator.locator(".mind-map-card").screenshot({path: path.join(screenshots, "mind-atlas-map.png")});
      }
      console.log("PASS all 50 Factor Markers, item order, expected scores and RTL");
    }
    assert.equal(page.url(), url);
    assert.equal((await storage()).length, 0);
  } catch (error) {
    console.error(errors.slice(-10));
    if (screenshots && !page.isClosed()) {
      await page.screenshot({path: path.join(screenshots, "mind-atlas-failure.png"), timeout: 3000}).catch(() => {});
    }
    throw error;
  } finally {
    await context.close();
  }
}

module.exports = {verifyPages};

if (require.main === module) (async () => {
  const {chromium} = require("playwright-core");
  const [url, axePath, screenshots] = process.argv.slice(2);
  if (!url) throw Error("Pass the exported Pages app URL, then optional axe and screenshot paths.");
  const browser = process.env.MIND_ATLAS_CDP_PORT
    ? await chromium.connectOverCDP("http://127.0.0.1:" + process.env.MIND_ATLAS_CDP_PORT)
    : await chromium.launch({executablePath: process.env.CHROMOTE_CHROME});
  try {
    await verifyPages(browser, url, axePath, screenshots);
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
