const cdn = "https://webr.r-wasm.org/v0.6.0/webr.mjs";

async function start() {
  const [{ WebR, ChannelType }, response] = await Promise.all([
    import(/* @vite-ignore */ cdn),
    fetch("/r/hitung.R"),
  ]);
  if (!response.ok) throw new Error("Kode R gagal diunduh.");
  const runtime = new WebR({ channelType: ChannelType.PostMessage });
  await runtime.init();
  await runtime.evalRVoid(await response.text());
  return runtime;
}

let session: ReturnType<typeof start> | undefined;

export async function runR(y: number[], t: number): Promise<number[]> {
  if (y.length !== 5 || ![...y, t].every(Number.isFinite)) {
    throw new Error("Isi lima nilai y dan satu titik evaluasi.");
  }
  // Only finite numeric literals cross into the R expression.
  const input = `hitung(c(${y.join(",")}), ${t})`;
  const csv = await evaluate(`paste(sprintf("%.17g", ${input}), collapse=",")`);
  const values = csv.split(",").map(Number);
  if (values.length !== 9 || !values.every(Number.isFinite))
    throw new Error("Hasil R tidak valid.");
  return values;
}

export async function calculate(
  x: number[],
  y: number[],
  t: number[],
  ref: number,
  digits: number,
  symbol: boolean,
): Promise<string> {
  if (![...x, ...y, ...t, ref, digits].every(Number.isFinite))
    throw new Error("Periksa angka masukan.");
  return evaluate(
    `kalkulator(c(${x}),c(${y}),c(${t}),${ref},${digits},${symbol ? "TRUE" : "FALSE"})`,
  );
}

async function evaluate(expression: string): Promise<string> {
  let timer: number | undefined;
  try {
    session ??= start();
    const timeout = new Promise<never>((_, reject) => {
      timer = window.setTimeout(
        () =>
          reject(new Error("WebR belum siap. Periksa jaringan dan coba lagi.")),
        120000,
      );
    });
    const runtime = await Promise.race([session, timeout]);
    return await runtime.evalRString(expression);
  } catch (error) {
    session = undefined;
    throw error;
  } finally {
    window.clearTimeout(timer);
  }
}
