const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");

async function verify(browser, base, scenario, axeFile, images) {
  const context = await browser.newContext({viewport: {width: 390, height: 844}, reducedMotion: "reduce"});
  const page = await context.newPage();
  const logs = [];
  page.on("pageerror", error => logs.push(error.message));
  page.on("console", entry => {
    if (entry.type() === "error" && !entry.text().startsWith("Failed to load resource")) logs.push(entry.text());
  });
  page.on("dialog", dialog => dialog.accept());
  if (images) fs.mkdirSync(images, {recursive: true});
  const screenshot = async name => {
    if (images) await page.screenshot({path: path.join(images, name + ".png")});
  };
  async function open(slug) {
    await page.goto(new URL("apps/" + slug + "/", base).href, {waitUntil: "domcontentloaded"});
    const ui = page.frameLocator("iframe.app-frame");
    await ui.locator("#curio-main h1").waitFor({timeout: 120000});
    const frame = await (await page.locator("iframe.app-frame").elementHandle()).contentFrame();
    const el = selector => ui.locator(selector);
    const button = label => ui.getByRole("button", {name: label, exact: true});
    const text = (selector, words) => frame.waitForFunction(
      ([selector, words]) => document.querySelector(selector)?.textContent.includes(words),
      [selector, words], {polling: 60, timeout: 16000});
    const scan = async theme => {
      if (await el("html").getAttribute("data-theme") !== theme) await el("#curio-theme").click();
      if (axeFile && !await frame.evaluate(() => Boolean(window.axe))) await frame.addScriptTag({path: axeFile});
      if (axeFile) {
        const violations = await frame.evaluate(async () => (await axe.run({
          runOnly: {type: "tag", values: ["wcag2a", "wcag2aa", "wcag21a", "wcag21aa", "wcag22aa"]}
        })).violations.map(rule => [rule.id, rule.nodes.map(node => [node.target, node.failureSummary])]));
        assert.deepEqual(violations, [], slug + " " + theme + " axe scan");
      }
      assert(await frame.evaluate(() => document.documentElement.scrollWidth <= document.documentElement.clientWidth),
        slug + " " + theme + " overflowed");
    };
    const report = async selector => {
      await frame.waitForFunction(selector => document.querySelector(selector)?.href.includes("/download/"), selector);
      return el(selector).evaluate(async link => {
        const answer = await fetch(link.href);
        if (!answer.ok) throw Error("Report returned HTTP " + answer.status);
        return answer.text();
      });
    };
    return {frame, el, button, text, scan, report};
  }

  try {
    if (scenario === "hub") {
      await page.goto(base);
      const launcher = page.getByRole("link", {name: "Open The Mind Laboratory", exact: true});
      assert.equal(await launcher.getAttribute("href"), "./apps/mind-laboratory/");
      const a = await open("mind-laboratory");
      await a.el('[data-lab-experience="mind-atlas"]').waitFor();
      await a.scan("dark");
      await screenshot("mind-laboratory-mobile");
      await a.el("#hub-query").fill("muller no-result");
      await a.text("#hub-catalog", "Nothing matched");
      await a.el("#hub-query").fill("confidence");
      await a.el('[data-lab-experience="confidence-trap"]').waitFor();
      await a.el("#hub-query").fill("");
      await a.el("#hub-collection").selectOption("Living Atlas");
      await a.button("Open your archive").click();
      assert(await a.el("details.lab-archive").evaluate(node => node.open));
      await a.text("[data-lab-archive-status]", "No reports saved here yet.");
      const choices = JSON.parse(await a.el("[data-lab-surprise]").getAttribute("data-lab-surprise"))
        .map(href => new URL(href, new URL("apps/mind-laboratory/view/", base)).pathname);
      assert.equal(choices.length, 4);
      await a.button("Surprise Me").click();
      await page.waitForURL(url => choices.includes(url.pathname), {timeout: 12000});
      console.log("PASS launcher, search, collections, archive and Surprise Me");
    } else if (scenario === "confidence") {
      const a = await open("confidence-trap");
      await a.el("#confidence-start").click();
      for (let i = 0; i < 12; i++) {
        await a.text("#confidence-runner", "Question " + (i + 1) + " of 12");
        await a.el("#confidence-choice-a").check();
        await a.el("#confidence-confidence").selectOption("70");
        await a.button("Submit answer").click();
      }
      await a.text("#confidence-results-panel", "0.290");
      await a.text("#confidence-results-panel", "6 of 12 (50.0%)");
      await a.scan("dark");
      assert((await a.report("#confidence-results-html")).includes("Answer key and explanations"));
      await page.setViewportSize({width: 1280, height: 1000});
      await a.el("#confidence-results-panel").evaluate(node => node.scrollIntoView({block: "start"}));
      await screenshot("confidence-trap-calibration");
      await a.el("#confidence-mode").selectOption("immediate");
      await a.el("#confidence-start").click();
      for (let i = 0; i < 12; i++) {
        await a.text("#confidence-runner", "Question " + (i + 1) + " of 12");
        const id = await a.el("#confidence-runner form").getAttribute("data-trial");
        const choice = parseInt(id.slice(3), 10) % 2 === 1 ? "a" : "b";
        await a.el("#confidence-choice-" + choice).check();
        await a.el("#confidence-confidence").selectOption("100");
        await a.button("Submit answer").click();
        await a.text("#confidence-runner h2", "Correct");
        await a.button(i === 11 ? "See results" : "Next question").click();
      }
      await a.text("#confidence-results-panel", "0.000");
      console.log("PASS 12 verified questions in both feedback modes, Brier and HTML calibration report");
    } else if (scenario === "reality") {
      const a = await open("reality-lab");
      const match = choice => a.el("#reality-adjustment").evaluate((input, value) => {
        input.value = value;
        input.dispatchEvent(new Event("input", {bubbles: true}));
      }, choice);
      await a.el("#reality-adjustment").press("ArrowRight");
      await match(54);
      assert.equal(await a.el("[data-reality-variable]").getAttribute("r"), "27");
      await a.button("Commit and reveal").click();
      await a.text("#reality-results-panel", "+0 units");
      await a.scan("dark");
      await a.button("Save summary on this browser").click();
      await a.text("#reality-results-notice", "Summary saved");
      await a.button("Save summary on this browser").click();
      await a.text("#reality-results-notice", "already saved");
      await a.el("#reality-again").click();
      await match(68);
      await a.button("Commit and reveal").click();
      await a.text("#reality-results-panel", "+14 units");
      await a.button("Save summary on this browser").click();
      await a.text("#reality-results-notice", "Summary saved");
      await a.el("#reality-condition").selectOption("fins-55");
      await a.el('[data-reality-scene="fins"]').waitFor();
      await match(165);
      assert.equal(await a.el("[data-reality-shaft]").getAttribute("x2"), "295");
      await a.button("Commit and reveal").click();
      await a.text("#reality-results-panel", "+15 units (+10.0%)");
      await a.scan("light");
      assert((await a.report("#reality-results-html")).includes("165"));
      await a.scan("dark");
      await a.el("#reality-scene").evaluate(node => node.scrollIntoView({block: "start"}));
      await screenshot("reality-lab-muller-lyer");
      if (images) await a.el(".reality-figure").screenshot({path: path.join(images, "reality-lab-geometry.png")});
      const hub = await open("mind-laboratory");
      await hub.el("details.lab-archive > summary").click();
      await hub.text("[data-lab-archive-status]", "2 saved reports");
      await hub.el("svg.lab-timeline").waitFor();
      const exported = page.waitForEvent("download");
      await hub.el("[data-lab-archive-list] button").first().click();
      assert.equal((await exported).suggestedFilename(), "reality-lab-summary.json");
      await hub.button("Delete the reports shown here").click();
      await hub.text("[data-lab-archive-status]", "Saved reports deleted");
      console.log("PASS both live SVG illusions, measured errors, HTML and same-origin archive timeline");
    } else if (scenario === "atlas") {
      const a = await open("mind-atlas");
      await a.el("#mind-constellation").click();
      await a.text("#constellation-body", "Complete an assessment");
      for (const [form, n, value] of [["mini-ipip-20", 20, 3], ["ipip-bffm-50", 50, 5]]) {
        await a.el("#mind-library").click();
        await a.el("#catalog-" + form).click();
        await a.el("#mind-start").click();
        for (let i = 1; i <= n; i++) {
          await a.text("#assessment-progress", "Item " + i + " of " + n);
          await a.frame.evaluate(([value, last]) => {
            document.getElementById("assessment-response-" + value).checked = true;
            document.getElementById(last ? "assessment-finish" : "assessment-next").click();
          }, [value, i === n]);
        }
        await a.text("#results-title", "Your profile");
        await a.el("#mind-constellation").click();
        const count = form === "mini-ipip-20" ? 5 : 10;
        await a.frame.waitForFunction(n => document.querySelectorAll("[data-mind-node]").length === n, count);
      }
      await a.el('#constellation-dimension').selectOption("ipip-bffm-50/emotional_stability");
      await a.text("#constellation-detail", "18 raw sum");
      await a.el('[data-mind-node="mini-ipip-20/neuroticism"] .mind-network-value').click();
      await a.text("#constellation-detail", "12 raw sum");
      await a.button("Zoom in").press("Enter");
      const zoomed = await a.el(".mind-network-svg").getAttribute("viewBox");
      assert.notEqual(zoomed, "0 0 860 510");
      await a.button("Pan right").press("Enter");
      assert.notEqual(await a.el(".mind-network-svg").getAttribute("viewBox"), zoomed);
      await a.button("Reset view").press("Enter");
      assert.equal(await a.el(".mind-network-svg").getAttribute("viewBox"), "0 0 860 510");
      await a.scan("dark");
      await a.scan("light");
      await a.scan("dark");
      await page.setViewportSize({width: 1280, height: 960});
      await a.el("#constellation-body").evaluate(node => node.scrollIntoView({block: "start"}));
      await screenshot("chaos-constellation");
      console.log("PASS both scored assessments, ten genuine nodes, selection, zoom and pan");
    } else {
      const mode = scenario === "arrows" ? "arrows" : "colors";
      const a = await open("stroop-challenge");
      await a.el("#stroop-mode").selectOption(mode);
      await a.el("#stroop-prepare").click();
      const config = JSON.parse(await a.el("[data-stroop-task]").getAttribute("data-stroop-config"));
      const answer = async (trial, choose) => {
        await a.el('[data-stroop-phase="answering"]').waitFor();
        await page.waitForTimeout(190);
        const index = config.keys.indexOf(choose || trial.target) + 1;
        await page.keyboard.press(String(index));
      };
      for (let i = 0; i < config.practice.length; i++) {
        await a.el("[data-stroop-next]").click();
        await answer(config.practice[i]);
        await a.text("[data-stroop-status]", "The target was");
      }
      await a.button("Finish practice").click();
      await a.button("Start timed trials").click();
      for (let i = 0; i < config.trials.length; i++) {
        await a.text("[data-stroop-status]", "Timed trial " + (i + 1) + " of 24");
        if (i === 2) {
          await a.el('[data-stroop-phase="answering"]').waitFor();
          await a.frame.evaluate(() => window.dispatchEvent(new Event("blur")));
          await a.text("[data-stroop-status]", "This trial was interrupted");
          await a.button("Resume").click();
        } else if (i === 4 && mode === "colors") {
          await a.text("[data-stroop-status]", "Timed trial 6 of 24");
        } else {
          const trial = config.trials[i];
          await answer(trial, i === 1 ? config.keys.find(key => key !== trial.target) : null);
        }
      }
      await a.text("#stroop-results-panel", "1 interrupted");
      await a.text("#stroop-results-panel", mode === "arrows" ? "95.7%" : "91.3%");
      await a.scan(mode === "arrows" ? "light" : "dark");
      assert((await a.report("#stroop-results-html")).includes("Timed trial details"));
      await page.setViewportSize({width: 1280, height: 950});
      await a.el("#stroop-results-panel").evaluate(node => node.scrollIntoView({block: "start"}));
      await screenshot("stroop-" + mode);
      console.log("PASS " + mode + " practice, 24 browser-timed trials, error, interruption and correct-trial distributions");
    }
  } catch (error) {
    console.error(scenario, logs.slice(-10));
    if (images && !page.isClosed()) {
      await page.screenshot({path: path.join(images, scenario + "-failure.png"), timeout: 3000}).catch(() => {});
    }
    throw error;
  } finally {
    await context.close();
  }
}

module.exports = {verify};

if (require.main === module) (async () => {
  const [base, scenario, axeFile, images] = process.argv.slice(2);
  if (!base || !["hub", "atlas", "confidence", "reality", "stroop", "arrows"].includes(scenario)) {
    throw Error("Pass the Pages root URL and a scenario: hub, atlas, confidence, reality, stroop or arrows.");
  }
  const {chromium} = require("playwright-core");
  const browser = process.env.MIND_ATLAS_CDP_PORT
    ? await chromium.connectOverCDP("http://127.0.0.1:" + process.env.MIND_ATLAS_CDP_PORT)
    : await chromium.launch({executablePath: process.env.CHROMOTE_CHROME});
  try { await verify(browser, base, scenario, axeFile, images); }
  finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
