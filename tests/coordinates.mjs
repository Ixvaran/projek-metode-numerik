import assert from "node:assert/strict";
import { chromium } from "playwright";

const browser = await chromium.launch({ channel: "chrome" });
try {
  const page = await browser.newPage({ reducedMotion: "reduce" });
  await page.goto(
    (process.env.NUMERIKA_URL || "http://127.0.0.1:5173/") + "#kalkulator",
  );
  const chart = page.locator(".calc-chart");
  const slider = chart.getByRole("slider");
  async function coordinates() {
    const label = await chart.locator("label").innerText();
    const pair = label.match(/x\s*=\s*([\d.]+)\s*.*?y\s*=\s*([\d.]+)/is);
    assert.ok(pair, label);
    const y = await chart.locator(".calc-key strong").first().innerText();
    assert.equal(pair[2], y);
    return pair.slice(1);
  }
  for (const width of [1366, 360]) {
    await page.setViewportSize({ width, height: 870 });
    if (width === 360) await page.locator(".theme").click();
    await slider.press("Home");
    const start = await coordinates();
    const box = await slider.boundingBox();
    await slider.press("ArrowRight");
    const next = await coordinates();
    assert.notEqual(start[0], next[0]);
    assert.notEqual(start[1], next[1]);
    assert.equal((await slider.boundingBox()).width, box.width);
    await chart.locator("svg").hover({ position: { x: 130, y: 100 } });
    assert.notDeepEqual(await coordinates(), next);
    assert.ok(
      await page.evaluate(() => document.body.scrollWidth <= innerWidth),
    );
    if (process.env.SHOTS)
      await chart.screenshot({
        path: process.env.SHOTS + "/xy-" + width + ".png",
      });
    console.log(width, "px · x dan y sinkron");
  }
  await page.getByLabel("Bagian hasil").selectOption("3");
  assert.doesNotMatch(await chart.locator("label").innerText(), /y\s*=/);
} finally {
  await browser.close();
}
