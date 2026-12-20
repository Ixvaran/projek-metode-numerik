import { useState } from "react";
import { ArrowRight, RotateCcw, Download } from "lucide-react";
import { calculate } from "./webr";
import { CalcChart } from "./CalcChart";
import { decode, example, graph, graphs, inputs, refs } from "./calculation";
import sample from "./contoh.txt?raw";
import "./calculator.css";

const tabs = ["Grafik", "Data", "Interpolasi", "Diferensiasi"];
const sections = [
  graphs,
  [],
  [
    "Newton Maju",
    "Newton Mundur",
    "Newton Umum",
    "Lagrange",
    "Gauss Maju",
    "Gauss Mundur",
    "Stirling",
    "Rekapitulasi",
    "Galat",
  ],
  [
    "Dasar perhitungan",
    "y′ Maju",
    "y′ Mundur",
    "y″ Maju",
    "y″ Mundur",
    "Rekapitulasi",
    "Pengaruh orde",
  ],
];
const initial = decode(sample, example);

export default function Calculator() {
  const [form, edit] = useState(example),
    [result, show] = useState(initial);
  const [tab, open] = useState(0),
    [part, select] = useState(0),
    [k, point] = useState(1);
  const [status, setStatus] = useState<{ busy: boolean; error?: string }>({
    busy: false,
  });
  const { v, notes, tables } = result;
  const changed = JSON.stringify(form) !== JSON.stringify(result.form);
  const set = (patch: Partial<typeof form>) => {
    edit({ ...form, ...patch });
    setStatus({ busy: false });
  };
  async function run() {
    try {
      const { x, y, t } = inputs(form);
      setStatus({ busy: true });
      const raw = await calculate(x, y, t, form.ref, form.digits, form.symbol);
      show(decode(raw, form));
      point(1);
      setStatus({ busy: false });
    } catch (e) {
      setStatus({
        busy: false,
        error:
          e instanceof Error && !e.message.includes("Error in")
            ? e.message
            : "Perhitungan gagal. Periksa rentang angka dan koneksi WebR.",
      });
    }
  }
  return (
    <div className="calc">
      <form
        onSubmit={(e) => {
          e.preventDefault();
          void run();
        }}
      >
        <fieldset disabled={status.busy}>
          <legend>Data masukan</legend>
          <p>
            Masukkan 3–10 pasangan data. Gunakan titik untuk desimal dan koma
            atau spasi untuk memisahkan angka.
          </p>
          {(["x", "y", "t"] as const).map((key, i) => (
            <label key={key}>
              {["Nilai x", "Nilai y", "Titik evaluasi (1–8)"][i]}
              <textarea
                rows={i === 2 ? 1 : 2}
                spellCheck={false}
                value={form[key]}
                onChange={(e) => set({ [key]: e.target.value })}
              />
            </label>
          ))}
          <div className="calc-options">
            <label>
              Pembanding
              <select
                value={form.ref}
                onChange={(e) => set({ ref: +e.target.value })}
              >
                {refs.map((name, i) => (
                  <option key={i} value={i}>
                    {name}
                  </option>
                ))}
              </select>
            </label>
            <label>
              Desimal
              <select
                value={form.digits}
                onChange={(e) => set({ digits: +e.target.value })}
              >
                {Array.from({ length: 9 }, (_, i) => (
                  <option key={i}>{i + 2}</option>
                ))}
              </select>
            </label>
          </div>
          <label>
            <input
              type="checkbox"
              checked={form.symbol}
              onChange={(e) => set({ symbol: e.target.checked })}
            />{" "}
            Gunakan simbol Δ dan ∇
          </label>
          <button className="primary">
            {status.busy ? "Menghitung di WebR…" : "Hitung"}
            <ArrowRight size={18} />
          </button>
          <button
            type="button"
            onClick={() => {
              edit(example);
              show(initial);
              point(1);
              setStatus({ busy: false });
            }}
          >
            <RotateCcw size={15} />
            Pakai data contoh
          </button>
        </fieldset>
        {status.error && <p role="alert">{status.error}</p>}
        <p>
          Perhitungan baru memerlukan internet untuk memuat WebR. Data Anda
          diproses di browser.
        </p>
      </form>
      <section aria-label="Hasil perhitungan" aria-busy={status.busy}>
        <div className="calc-tabs">
          {tabs.map((name, i) => (
            <button
              key={i}
              aria-pressed={tab === i}
              onClick={() => {
                open(i);
                select(0);
              }}
            >
              {name}
            </button>
          ))}
        </div>
        <div role="status">
          {status.busy
            ? "Menunggu hasil R…"
            : changed
              ? "Masukan berubah. Tekan Hitung untuk memperbarui hasil."
              : result === initial
                ? "Hasil data contoh"
                : "Hasil WebR"}{" "}
          · {v.x.length} pasangan data
        </div>
        {notes.map((note) => (
          <p className="calc-note" key={note}>
            {note}
          </p>
        ))}
        <div className="calc-choices">
          {sections[tab].length > 0 && (
            <select
              aria-label="Bagian hasil"
              value={part}
              onChange={(e) => select(+e.target.value)}
            >
              {sections[tab].map((name, i) => (
                <option key={i} value={i}>
                  {name}
                </option>
              ))}
            </select>
          )}
          {!tab && (part === 1 || part === 4) && (
            <select
              aria-label="Titik grafik"
              value={k}
              onChange={(e) => point(+e.target.value)}
            >
              {v.t.map((t, i) => (
                <option key={i} value={i + 1}>
                  x = {t}
                </option>
              ))}
            </select>
          )}
        </div>
        {!tab ? (
          <>
            <CalcChart
              key={part + "-" + k + "-" + JSON.stringify(result.form)}
              chart={graph(result, part, k)}
            />
            {part === 2 && (
              <p>
                Setiap batang menunjukkan rata-rata geometrik galat pemotongan
                dari 1 hingga {v.x.length - 1} suku. Untuk menghitung logaritma,
                galat di bawah 10⁻¹⁵ dibatasi pada 10⁻¹⁵.{" "}
                {v.sama[0]
                  ? "Grafik mencakup semua metode yang berlaku. Tabel Galat hanya membandingkan metode beda hingga. Newton Umum mengikuti Newton Maju, sedangkan jumlah sebagian suku Lagrange bergantung pada urutan titik."
                  : "Untuk jarak x yang tidak seragam, grafik dan tabel Galat membandingkan Newton Umum dan Lagrange."}
              </p>
            )}
          </>
        ) : (
          <pre data-lenis-prevent tabIndex={0}>
            {tables[[0, 0, 1, 10][tab] + part]}
          </pre>
        )}
        <div className="calc-table" data-lenis-prevent>
          <table>
            <thead>
              <tr>
                {["x", "P(x)", "P′(x)", "P″(x)"].map((s) => (
                  <th key={s}>{s}</th>
                ))}
              </tr>
            </thead>
            <tbody>
              {v.t.map((x, i) => (
                <tr key={i}>
                  <th>{x}</th>
                  {[v.pt, v.dt, v.ddt].map((a, j) => (
                    <td key={j}>{a[i].toFixed(result.form.digits)}</td>
                  ))}
                </tr>
              ))}
            </tbody>
          </table>
        </div>
        <a
          download="numerika-hasil.txt"
          href={
            "data:text/plain;charset=utf-8," +
            encodeURIComponent(tables.join("\n\n"))
          }
        >
          <Download size={16} />
          Unduh seluruh tabel · TXT
        </a>
      </section>
    </div>
  );
}
