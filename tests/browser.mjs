import { chromium } from "playwright";
import assert from "node:assert/strict";
const b = await chromium.launch({ channel: "chrome" });
try {
  const page = await b.newPage();
  const errors = [];
  page.on("pageerror", (e) => errors.push(e));
  const url = process.env.NUMERIKA_URL || "http://127.0.0.1:5173/";
  await page.goto(url);
  const click = async (label) =>
    page.getByText(label, { exact: true }).first().click({ timeout: 15000 });
  await click("Mulai belajar");
  await click("Derajat 4");
  await page.getByText(/Tepat!/).waitFor({ timeout: 10000 });
  await click("Eksperimen");
  await page.locator("input[type=number]").nth(2).fill("3.0043");
  await click("Terapkan");
  await page
    .getByText(/7,39188352/)
    .first()
    .waitFor({ timeout: 10000 });
  await click("Data soal");
  await click("Selesai & lanjut");
  for (let name of [
    "Newton Mundur",
    "Newton Umum",
    "Gauss Maju",
    "Gauss Mundur",
    "Stirling",
    "Lagrange",
  ])
    await click(name);
  await click("Selesai & lanjut");
  await click("Turunan kedua");
  await click("Selesai & lanjut");
  await click("2D");
  await click("3D");
  await click("Analisis");
  await click("Putar");
  await click("Jeda");
  await click("Jalankan R");
  await page.getByText(/Selisih maksimum antara hasil R/).waitFor({ timeout: 130000 });
  await click("Tentang");
  assert.equal(await page.locator("a[download]").count(), 11);
  await page.getByRole("button", {name: /Gunakan mode/}).focus();
  await page.keyboard.press("ArrowLeft");
  assert.equal(new URL(page.url()).hash, "#tentang");
  await page.locator(".bottom").getByText("Analisis").click();
  await page.waitForURL("**/#analisis", { timeout: 10000 });

  assert.deepEqual(errors, []);
  console.log("NUMERIKA browser checks passed");
} finally {
  await b.close();
}
