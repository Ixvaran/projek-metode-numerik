import { chromium } from "playwright";
import assert from "node:assert/strict";
const b = await chromium.launch({ channel: "chrome" });
try {
  const p = await b.newPage({ viewport: { width: 1366, height: 920 } });
  const errors = [];
  p.on("pageerror", (e) => {
    errors.push(e.message);
    console.log(e.message);
  });
  p.on("requestfailed", (r) => console.log(r.url(), r.failure()));
  await p.goto(
    (process.env.NUMERIKA_URL || "http://127.0.0.1:5173/") + "#kalkulator",
  );
  const calc = p.locator(".calc");
  await calc.waitFor({ timeout: 12000 });
  await p.waitForTimeout(900);
  if (process.env.SHOTS)
    await p.screenshot({ path: process.env.SHOTS + "/calc.png" });
  assert.match(await calc.locator("table").innerText(), /7.391926/);
  const field = calc.locator("textarea");
  const submit = () =>
    calc.getByRole("button", { name: "Hitung", exact: true }).click();
  await field.nth(0).fill("0,1,1");
  await field.nth(1).fill("0,1,1");
  await submit();
  assert.match(await calc.getByRole("alert").innerText(), /berbeda/);
  await field.nth(0).fill("3,0,1");
  await field.nth(1).fill("9,0,1");
  await field.nth(2).fill("2,4");
  await calc.locator("form select").first().selectOption("0");
  await submit();
  await calc.locator("section[aria-busy=false]").waitFor({ timeout: 135000 });
  if (await calc.getByRole("alert").count())
    throw Error(await calc.getByRole("alert").innerText());
  assert.match(
    await calc.locator("table").innerText(),
    /4.000000\s+4.000000\s+2.000000/,
  );
  assert.match(await calc.innerText(), /Ekstrapolasi/);
  await calc.getByText("Pakai data contoh").click();
  for (const i of [1, 2, 3, 4, 0]) {
    await calc.getByLabel("Bagian hasil").selectOption(String(i));
    await calc.locator("figure svg").first().waitFor();
  }
  for (const tab of ["Interpolasi", "Diferensiasi", "Data"]) {
    await calc.getByRole("button", { name: tab, exact: true }).click();
    if (tab !== "Data")
      await calc
        .getByLabel("Bagian hasil")
        .selectOption(tab === "Interpolasi" ? "8" : "6");
    assert.ok((await calc.locator("pre").innerText()).length > 100);
  }
  assert.deepEqual(errors, []);
  console.log("Kalkulator OK");
} finally {
  await b.close();
}
