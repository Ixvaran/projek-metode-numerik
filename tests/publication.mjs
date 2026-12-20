import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { chromium } from "playwright";
import group from "../src/kelompok.json" with { type: "json" };
import rows from "../src/results.json" with { type: "json" };

const url = process.env.NUMERIKA_URL || "http://127.0.0.1:4173/";
const browser = await chromium.launch({ channel: "chrome" });
try {
  const page = await browser.newPage({ reducedMotion: "reduce" });
  await page.goto(url + "#tentang");
  await page.locator("article ol li").first().waitFor();
  assert.deepEqual(
    await page.locator("article ol li").allTextContents(),
    group.anggota,
  );
  const format = (n, d) => n.toFixed(d).replace(".", ",");
  const table = page.locator("article tbody tr");
  for (const [i, row] of rows.entries()) {
    assert.deepEqual(
      await table.nth(i).locator("th, td").allTextContents(),
      row.map((n, j) => format(n, j === 0 ? 1 : 6)),
    );
  }
  const links = await page
    .locator("article a[download]")
    .evaluateAll((nodes) => nodes.map((a) => new URL(a.href).pathname));
  assert.equal(links.length, 11);
  for (const path of links) {
    const response = await page.request.get(new URL(path, url).href);
    assert.equal(response.status(), 200, path);
    assert.ok(
      (await response.body()).equals(await readFile("public" + path)),
      path,
    );
  }
  await page.goto(url + "#analisis");
  await page.getByText(/R menghitung nilai acuan/).waitFor();
  const text = await page.locator("article").innerText();
  assert.doesNotMatch(text, /Vandermonde/);
  assert.match(text, /rata-rata geometrik/);
  await page.goto(url + "#kalkulator");
  const calc = page.locator(".calc");
  await calc.getByRole("button", { name: "Interpolasi", exact: true }).click();
  assert.equal(
    await calc.locator(".calc-choices option").first().textContent(),
    "Newton Maju",
  );
  await calc.getByRole("button", { name: "Diferensiasi", exact: true }).click();
  assert.equal(
    await calc.locator(".calc-choices option").nth(1).textContent(),
    "y′ Maju",
  );
  console.log(
    url,
    "OK · identitas, hasil, 11 unduhan, analisis dan label kalkulator",
  );
} finally {
  await browser.close();
}
