import { chromium } from "playwright";
import assert from "node:assert/strict";
const browser = await chromium.launch({ channel: "chrome" });
try {
  const url = process.env.NUMERIKA_URL || "http://127.0.0.1:5173/";
  const page = await browser.newPage({ colorScheme: "dark" });
  const errors = [];
  page.on("pageerror", (e) => errors.push(e.message));
  await page.goto(url);
  await page.getByRole("button", { name: "Gunakan mode terang" }).click();
  await page.reload();
  await page.getByRole("button", { name: "Gunakan mode gelap" }).waitFor();
  for (const width of [1366, 360, 840]) {
    await page.setViewportSize({ width, height: 850 });
    for (const id of [
      "beranda",
      "data",
      "interpolasi",
      "diferensiasi",
      "lab",
      "kalkulator",
      "analisis",
      "tentang",
    ]) {
      await page.goto(url + "#" + id);
      await page.waitForFunction(
        (id) =>
          location.hash === "#" + id &&
          document.querySelector("main") &&
          document
            .querySelector("h1")
            ?.innerText.toLowerCase()
            .startsWith(id === "beranda" ? "tujuh" : id),
        id,
      );
      await page.evaluate(() => document.fonts.ready);
      for (const theme of ["light", "dark"]) {
        assert.equal(
          await page.locator("html").getAttribute("data-theme"),
          theme,
        );
        const w = await page.evaluate(() => document.body.scrollWidth);
        if (w > width) errors.push([width, w, id]);
        if (process.env.SHOTS && width !== 840)
          await page.screenshot({
            path: process.env.SHOTS + "/" + id + theme + width + ".png",
          });
        await page.locator(".theme").click();
      }
    }
  }
  console.log(errors);
  assert.deepEqual(errors, []);
} finally {
  await browser.close();
}
