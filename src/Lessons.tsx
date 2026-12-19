import React, { useState, type ReactNode } from "react";
import katex from "katex";
import { Lightbulb, Pause, Play } from "lucide-react";
import { X, basis, derivative, diff, names, p, terms } from "./math";
import "./lessons.css";

type Props = {
  deriv: boolean;
  y: number[];
  t: number;
  setT: (n: number) => void;
};
const fmt = (v: number, n = 6) =>
  (Math.abs(v) < 0.5 * 10 ** -n ? 0 : v).toFixed(n).replace(".", ",");
const tex = String.raw;
const description = [
  "Gunakan titik pertama sebagai acuan, lalu baca beda maju pada baris teratas dari kiri ke kanan.",
  "Dari titik terakhir, ikuti diagonal tabel untuk membaca beda mundur.",
  "Pada tiap tahap, kurangi dua nilai yang berurutan, lalu bagi selisihnya dengan jarak antara kedua nilai x terluar yang dipakai. Cara ini juga berlaku jika jarak antartitik berbeda.",
  "Di titik xᵢ, hanya Lᵢ yang bernilai satu. Empat fungsi basis lainnya bernilai nol. Itu sebabnya jumlah semua suku yⱼLⱼ(xᵢ) tepat sama dengan yᵢ.",
  "Dari titik tengah, ambil selisih dengan titik di sebelah kanan terlebih dahulu. Perhatikan bagaimana letak sel berwarna bergeser setiap dua suku.",
  "Kali ini kita mulai dari titik tengah dan memakai titik di sebelah kiri lebih dulu. Sel mana yang berubah jika Anda beralih ke Gauss Maju?",
  "Gunakan titik tengah sebagai acuan. Untuk beda orde ganjil, hitung rata-rata dari dua beda yang mengapit titik tengah.",
];
const formula = [
  tex`\sum_{k=0}^4\frac{\Delta^k y_0}{k!}\prod_{j=0}^{k-1}(s-j)`,
  tex`\sum_{k=0}^4\frac{\nabla^k y_4}{k!}\prod_{j=0}^{k-1}(s+j)`,
  tex`\sum_{k=0}^4 f[x_0,\dots,x_k]\prod_{j=0}^{k-1}(x-x_j)`,
  tex`\sum_{i=0}^4 y_i L_i(x),\qquad L_i(x)=\prod_{j\ne i}\frac{x-x_j}{x_i-x_j}`,
  tex`y_2+s\Delta y_2+\tfrac{s(s-1)}{2}\Delta^2y_1+\tfrac{s(s^2-1)}{6}\Delta^3y_1+\tfrac{s(s^2-1)(s-2)}{24}\Delta^4y_0`,
  tex`y_2+s\Delta y_1+\tfrac{s(s+1)}{2}\Delta^2y_1+\tfrac{s(s^2-1)}{6}\Delta^3y_0+\tfrac{s(s^2-1)(s+2)}{24}\Delta^4y_0`,
  tex`y_2+s\tfrac{\Delta y_1+\Delta y_2}{2}+\tfrac{s^2}{2}\Delta^2y_1+\tfrac{s(s^2-1)}{6}\tfrac{\Delta^3 y_0+\Delta^3y_1}{2}+\tfrac{s^2(s^2-1)}{24}\Delta^4y_0`,
];
const paths = [
  [0, 0, 0, 0, 0],
  [4, 3, 2, 1, 0],
  [0, 0, 0, 0, 0],
  [],
  [2, 2, 1, 1, 0],
  [2, 1, 1, 0, 0],
  [2, 1, 1, 0, 0],
];
function Equation({ value }: { value: string }) {
  return (
    <div
      className="ls-equation"
      tabIndex={0}
      dangerouslySetInnerHTML={{
        __html: katex.renderToString(value, { throwOnError: false }),
      }}
    />
  );
}
function Table({
  headers,
  rows,
  title,
}: {
  headers: string[];
  rows: ReactNode[][];
  title: string;
}) {
  return (
    <div className="ls-scroll" tabIndex={0} role="region" aria-label={title}>
      <table aria-label={title}>
        <thead>
          <tr>
            {headers.map((s) => (
              <th key={s} scope="col">
                {s}
              </th>
            ))}
          </tr>
        </thead>
        <tbody>
          {rows.map(([a, ...rest], i) => (
            <tr key={i}>
              <th scope="row">{a}</th>
              {rest.map((v, j) => (
                <td key={j}>{v}</td>
              ))}
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}
function Differences({ y, m }: { y: number[]; m: number }) {
  const [[i, k], select] = useState([0, 1]);
  const D = diff(y, m === 2);
  const minus = k
    ? "(" + fmt(D[i + 1][k - 1]) + " − " + fmt(D[i][k - 1]) + ")"
    : "Data pada x = " + fmt(X[i], 1);
  const divisor =
    m === 2 && k ? " / (" + fmt(X[i + k], 1) + " − " + fmt(X[i], 1) + ")" : "";
  return (
    <div className="ls-panel">
      <h3>{m === 2 ? "Beda terbagi" : "Beda hingga"}</h3>
      <p>
        Rumus ini memakai angka yang dicetak tebal.
        {m === 1 ? " Setiap ∇ᵏy₄ sama dengan Δᵏy₄₋ₖ." : ""} Pilih satu sel untuk
        melihat perhitungannya.
      </p>
      <Table
        title="Tabel beda"
        headers={
          m === 2
            ? ["xᵢ", "yᵢ", "Orde 1", "Orde 2", "Orde 3", "Orde 4"]
            : ["xᵢ", "yᵢ", "Δyᵢ", "Δ²yᵢ", "Δ³yᵢ", "Δ⁴yᵢ"]
        }
        rows={X.map((x, r) => [
          fmt(x, 1),
          ...X.map((_, j) => {
            if (j + r > 4) return null;
            const marked =
              paths[m][j] === r ||
              (m === 6 && j % 2 === 1 && r === paths[m][j] + 1);
            return (
              <button
                className={marked ? "ls-used" : ""}
                key={j}
                onClick={() => select([r, j])}
                aria-pressed={i === r && k === j}
              >
                {fmt(D[r][j], m === 2 ? 6 : 4)}
              </button>
            );
          }),
        ])}
      />
      <div className="ls-detail" aria-live="polite">
        {minus}
        {divisor} = <strong>{fmt(D[i][k])}</strong>
      </div>
    </div>
  );
}

const colors = [
  "var(--mint)",
  "var(--purple)",
  "var(--orange)",
  "var(--blue)",
  "var(--rose)",
];
const grid = Array.from({ length: 161 }, (_, i) => 0.1 + i / 80);
type Curve = {
  label: string;
  fn: (x: number) => number;
  color: string;
  dashed?: boolean;
};
function Graph({
  curves,
  t,
  move,
}: {
  curves: Curve[];
  t: number;
  move: (x: number) => void;
}) {
  const setPoint = (e: React.PointerEvent<SVGSVGElement>) => {
    const svg = e.currentTarget;
    const point = new DOMPoint(e.clientX, e.clientY).matrixTransform(
      svg.getScreenCTM()!.inverse(),
    );
    move(
      Math.round(
        Math.max(0.1, Math.min(2.1, 0.1 + (point.x - 54) / 260)) * 100,
      ) / 100,
    );
  };
  const points = curves.map((c) => grid.map(c.fn));
  const top = Math.max(1, ...points.flat()),
    bottom = Math.min(0, ...points.flat());
  const px = (x: number) => 54 + 260 * (x - 0.1),
    py = (v: number) => 230 - (204 * (v - bottom)) / (top - bottom);
  return (
    <>
      <svg
        viewBox="-28 0 628 266"
        onPointerDown={(e) => {
          e.currentTarget.setPointerCapture(e.pointerId);
          setPoint(e);
        }}
        onPointerMove={(e) => {
          if (e.currentTarget.hasPointerCapture(e.pointerId)) setPoint(e);
        }}
        role="img"
        aria-label={curves.map((c) => c.label).join(", ")}
      >
        {Array.from(
          { length: 5 },
          (_, j) => top - (j * (top - bottom)) / 4,
        ).map((v) => (
          <g key={v}>
            <path stroke="var(--grid)" d={"M54 " + py(v) + "h520"} />
            <text x={46} y={py(v) + 5} textAnchor="end">
              {fmt(v, 1)}
            </text>
          </g>
        ))}
        {X.map((x) => (
          <g key={x}>
            <path stroke="var(--grid)" d={"M" + px(x) + " 26v204"} />
            <text x={px(x)} y="254" textAnchor="middle">
              {fmt(x, 1)}
            </text>
          </g>
        ))}
        <path
          stroke="var(--muted)"
          strokeDasharray="3 5"
          d={"M" + px(t) + " 26v204"}
        />
        {curves.map((c, i) => (
          <g key={c.label}>
            <polyline
              points={points[i]
                .map((v, j) => px(grid[j]) + "," + py(v))
                .join(" ")}
              stroke={c.color}
              strokeWidth={c.dashed ? 2 : 3}
              strokeDasharray={c.dashed ? "7 6" : undefined}
              fill="none"
            />
            <circle
              cx={px(t)}
              cy={py(c.fn(t))}
              r={5}
              fill={c.color}
              stroke="var(--surface)"
              strokeWidth={1.5}
            />
          </g>
        ))}
      </svg>
      <div className="ls-row">
        {curves.map((c) => (
          <span style={{ color: c.color }} key={c.label}>
            {c.label} {fmt(c.fn(t), 4)}
          </span>
        ))}
      </div>
    </>
  );
}
function BasisPlay({ t, y, setT }: Pick<Props, "t" | "y" | "setT">) {
  const [active, toggle] = useState(X.map(() => true));
  const [weighted, weight] = useState(false);
  const curves = X.flatMap((_, i) =>
    active[i]
      ? [
          {
            label: "L" + i + (weighted ? " × y" + i : ""),
            fn: (x: number) => basis(i, x) * (weighted ? y[i] : 1),
            color: colors[i],
          },
        ]
      : [],
  );
  return (
    <div className="ls-panel">
      <h3>Eksplorasi basis Lagrange</h3>
      <p>
        Coba matikan satu fungsi basis, lalu geser penanda x. Pilih “Kalikan
        dengan yᵢ” untuk melihat seberapa besar pengaruh tiap titik pada hasil
        interpolasi.
      </p>
      <div className="ls-row">
        {active.map((on, i) => (
          <button
            key={i}
            aria-pressed={on}
            style={on ? { color: colors[i], borderColor: colors[i] } : {}}
            onClick={() => toggle(active.map((v, j) => (j === i ? !v : v)))}
          >
            L{i}
          </button>
        ))}
        <button
          className={weighted ? "active" : ""}
          aria-pressed={weighted}
          onClick={() => weight(!weighted)}
        >
          Kalikan dengan yᵢ
        </button>
      </div>
      <Graph
        t={t}
        move={setT}
        curves={[
          ...curves,
          {
            label: "Jumlah",
            fn: (x) => curves.reduce((v, c) => v + c.fn(x), 0),
            color: "var(--ink)",
            dashed: true,
          },
        ]}
      />
      <p>
        {!weighted
          ? "Jika kelima basis aktif, jumlahnya selalu 1 pada setiap x."
          : "Saat kelima fungsi basis aktif, garis putus-putus menunjukkan polinom interpolasi."}
      </p>
      <Table
        title="Penyebut basis"
        headers={["i", "xᵢ", "yᵢ", "∏ (xᵢ − xⱼ), j ≠ i", "Lᵢ(x)"]}
        rows={X.map((x, i) => [
          i,
          fmt(x, 1),
          fmt(y[i], 4),
          fmt(X.reduce((v, u, j) => (j === i ? v : v * (x - u)), 1)),
          fmt(basis(i, t)),
        ])}
      />
    </div>
  );
}
function Tangent({ t, setT, y }: Omit<Props, "deriv">) {
  const [run, play] = useState(false);
  const [both, setBoth] = useState(false);
  React.useEffect(() => {
    if (!run) return;
    const id = setTimeout(() => {
      if (t >= 2.1) play(false);
      else setT(Math.min(2.1, Math.round((t + 0.02) * 100) / 100));
    }, 65);
    return () => clearTimeout(id);
  }, [t, run, setT]);
  return (
    <div className="ls-panel">
      <div className="ls-row">
        <button
          aria-pressed={!both}
          className={!both ? "active" : ""}
          onClick={() => setBoth(false)}
        >
          Garis singgung
        </button>
        <button
          aria-pressed={both}
          className={both ? "active" : ""}
          onClick={() => setBoth(true)}
        >
          Kurva turunan
        </button>
      </div>
      <Graph
        t={t}
        move={(x) => {
          play(false);
          setT(x);
        }}
        curves={
          both
            ? [
                { label: "P′(x)", fn: (x) => p(x, y, 1), color: colors[1] },
                { label: "P″(x)", fn: (x) => p(x, y, 2), color: colors[3] },
              ]
            : [
                { label: "P(x)", fn: (x) => p(x, y), color: colors[0] },
                {
                  label: "Garis singgung",
                  fn: (x) => p(t, y) + (x - t) * p(t, y, 1),
                  color: colors[2],
                  dashed: true,
                },
              ]
        }
      />
      <div className="ls-range">
        <button
          aria-label={run ? "Jeda" : "Putar"}
          onClick={() => {
            if (!run && t >= 2) setT(0.1);
            play(!run);
          }}
        >
          {run ? <Pause size={16} /> : <Play size={16} />}
        </button>
        <input
          aria-label="Posisi x"
          type="range"
          min=".1"
          max="2.1"
          step=".01"
          value={t}
          onChange={(e) => {
            play(false);
            setT(+e.target.value);
          }}
        />
        <b>x = {fmt(t, 3)}</b>
      </div>
      <p>
        Di titik ini, kemiringan garis singgung P′(x) sebesar{" "}
        <strong>{fmt(p(t, y, 1))}</strong>. Laju perubahan kemiringan itu,
        P″(x), sebesar <strong>{fmt(p(t, y, 2))}</strong>.
      </p>
    </div>
  );
}
function Quiz({ deriv }: { deriv: boolean }) {
  const [answer, pick] = useState("");
  const [question, correct, other, hint, reason] = deriv
    ? [
        "Kita sudah menghitung turunan kedua terhadap s. Jika h = 0,5, berapa kali lipat hasilnya saat kita menghitung turunan kedua terhadap x?",
        "4",
        "2",
        "Setiap kali menurunkan terhadap x, kalikan dengan 1/h.",
        "Setiap kali kita menurunkan terhadap x, muncul faktor 1/h. Untuk turunan kedua, pengalinya jadi 1/h² = 4.",
      ]
    : [
        "Kelima titik data punya nilai x yang berbeda. Bisakah dua polinom yang berbeda melalui kelimanya jika derajat masing-masing paling tinggi empat?",
        "Tidak",
        "Bisa",
        "Coba hitung berapa akar yang harus dimiliki selisih kedua polinom.",
        "Selisih kedua polinom memiliki lima akar. Karena derajatnya paling tinggi empat, selisihnya pasti identik nol.",
      ];
  return (
    <div className="ls-panel ls-quiz">
      <h3>
        <Lightbulb size={20} /> Coba tebak
      </h3>
      <p>{question}</p>
      <div className="ls-row">
        {[other, correct].map((a) => (
          <button
            key={a}
            aria-pressed={a === answer}
            className={a === answer ? "active" : ""}
            onClick={() => pick(a)}
          >
            {a}
          </button>
        ))}
      </div>
      <div role="status">
        {answer && (
          <p>
            {answer === correct ? (
              <>
                <strong>Tepat! </strong>
                {reason}
              </>
            ) : (
              <>Belum tepat. {hint}</>
            )}
          </p>
        )}
      </div>
    </div>
  );
}

function Steps({ y, t, m, setT, deriv }: Props & { m: number }) {
  const [d, setD] = useState(1);
  const back = m === 1;
  const ref = X[back ? 4 : m > 3 ? 2 : 0];
  const index = back ? 4 : m > 3 ? 2 : 0;
  const q = deriv ? d : 0;
  const s = (t - ref) / 0.5;
  const partial = (k: number) =>
    k < q
      ? 0
      : deriv
        ? derivative(back, t, y, d, k)
        : terms(m, t, y)
            .slice(0, k + 1)
            .reduce((v, w) => v + w, 0);
  const evaluate = (x: number) =>
    deriv
      ? derivative(back, x, y, d)
      : terms(m, x, y).reduce((v, w) => v + w, 0);
  const D = diff(y, m === 2);
  const coefficients = X.map((_, k) =>
    m === 3
      ? y[k]
      : m === 6 && k % 2 === 1
        ? (D[paths[m][k]][k] + D[paths[m][k] + 1][k]) / 2
        : D[paths[m][k]][k],
  );
  const label = deriv ? (d === 1 ? "P′" : "P″") : "P";
  return (
    <>
      <div className="ls-panel">
        <h3>{names[m]}</h3>
        <p>{description[m]}</p>
        <Equation value={"P(x)=" + formula[m]} />
        {m !== 2 && m !== 3 && (
          <p>
            Dengan h = 0,5 dan x<sub>{index}</sub> = {fmt(ref, 1)}, diperoleh s
            = ({fmt(t, 3)} − {fmt(ref, 1)}) / 0,5 = <strong>{fmt(s, 3)}</strong>
            .
          </p>
        )}
        {deriv && (
          <>
            <div className="ls-row">
              {["Turunan pertama", "Turunan kedua"].map((v, i) => (
                <button
                  key={v}
                  aria-pressed={d === i + 1}
                  className={d === i + 1 ? "active" : ""}
                  onClick={() => setD(i + 1)}
                >
                  {v}
                </button>
              ))}
            </div>
            <Equation
              value={
                d === 1
                  ? tex`P'(x)=\frac{1}{h}\frac{dP}{ds}`
                  : tex`P''(x)=\frac{1}{h^2}\frac{d^2P}{ds^2}`
              }
            />
            <p>
              Turunkan setiap suku {d === 1 ? "sekali" : "dua kali"} terhadap s,
              kemudian kalikan dengan {d === 1 ? "1/h = 2" : "1/h² = 4"}. Suku
              berderajat di bawah {d} menjadi nol.
            </p>
          </>
        )}
      </div>
      {m === 3 ? (
        <BasisPlay setT={setT} y={y} t={t} />
      ) : (
        <Differences y={y} m={m} />
      )}
      <div className="ls-panel">
        <h3>Kontribusi suku pada x = {fmt(t, 3)}</h3>
        <Table
          title="Jumlah kumulatif"
          headers={[
            m === 3 ? "i" : "Orde",
            m === 3 ? "yᵢ" : "Beda",
            "Kontribusi",
            "Kumulatif",
          ]}
          rows={X.map((_, k) => [
            k,
            fmt(coefficients[k]),
            fmt(partial(k) - partial(k - 1), 8),
            fmt(partial(k), 8),
          ]).slice(q)}
        />
        <p>
          {label}({fmt(t, 3)}) = <strong>{fmt(partial(4), 8)}</strong>
        </p>
        {deriv ? (
          <>
            <h3>Pengaruh orde beda</h3>
            <p>
              Bandingkan hasil Newton Maju dan Newton Mundur dari satu baris ke
              baris berikutnya. Saat kita menyertakan semua suku sampai orde
              empat, hasil turunannya sama.
            </p>
            <Table
              title="Hasil per orde"
              headers={["Orde", "Maju", "Mundur", "|Selisih|"]}
              rows={X.map((_, k) => {
                const f = derivative(false, t, y, d, k),
                  b = derivative(true, t, y, d, k);
                return [
                  k,
                  fmt(f, 8),
                  fmt(b, 8),
                  Math.abs(f - b).toExponential(2),
                ];
              }).slice(d)}
            />
          </>
        ) : null}
        <h3>Kedua titik soal</h3>
        <div className="ls-row">
          {[2, 0.5].map((x) => (
            <span key={x}>
              {label}({fmt(x, 1)}) = <strong>{fmt(evaluate(x), 8)}</strong>
            </span>
          ))}
        </div>
      </div>
    </>
  );
}
export default function Lessons(props: Props) {
  const [method, choose] = useState(0);
  const [back, change] = useState(0);
  const { deriv } = props;
  const m = deriv ? back : method;
  return (
    <div className="lessons">
      {deriv && <Tangent {...props} />}
      <div className="ls-row ls-methods" role="group" aria-label="Pilih metode">
        {names.slice(0, deriv ? 2 : 7).map((name, i) => (
          <button
            key={name}
            aria-pressed={m === i}
            className={m === i ? "active" : ""}
            onClick={() => (deriv ? change : choose)(i)}
          >
            {name}
          </button>
        ))}
      </div>
      <Steps {...props} m={m} />
      <Quiz key={String(deriv)} deriv={deriv} />
    </div>
  );
}
