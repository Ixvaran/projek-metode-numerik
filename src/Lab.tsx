import { useEffect, useMemo, useRef, useState } from "react";
import {
  ChevronLeft,
  ChevronRight,
  Minus,
  Plus,
  RotateCcw,
} from "lucide-react";
import { X, basis, p } from "./math";
import "./lab.css";

const outputs = ["P", "P′", "P″"];
const amplitude = 0.0005;
const fmt = (n: number, digits = 8) =>
  Number(n.toFixed(digits)).toLocaleString("id-ID", {
    maximumFractionDigits: digits,
  });
const signed = (n: number) => (n > 1e-12 ? "+" : "") + fmt(n);
const sample = (n: number) =>
  Array.from({ length: n + 1 }, (_, j) => (2 * j) / n - 1);
const xAt = (u: number) => X[0] + ((u + 1) * (X[4] - X[0])) / 2;
type Point = [number, number];
type View = { yaw: number; pitch: number; zoom: number };
const home: View = { yaw: -0.63, pitch: 0.55, zoom: 1 };

function renderSurface(
  canvas: HTMLCanvasElement,
  { yaw, pitch, zoom }: View,
  curve: number[],
  scale: number,
  marker: number[],
  zTitle: string,
  light: boolean,
) {
  const ctx = canvas.getContext("2d");
  if (!ctx) return;
  const css = getComputedStyle(canvas);
  const token = (name: string) => css.getPropertyValue("--" + name).trim();
  const grid = token("grid"),
    axis = token("muted"),
    accent = token("mint");
  const w = canvas.clientWidth,
    h = canvas.clientHeight;
  const px = Math.min(window.devicePixelRatio, 2);
  canvas.width = w * px;
  canvas.height = h * px;
  ctx.scale(px, px);
  const c = Math.cos(yaw),
    s = Math.sin(yaw),
    sp = Math.sin(pitch),
    cp = Math.cos(pitch);
  const k = zoom * Math.min((w - 66) / 3.45, (h - 74) / 2.95);
  const span = Math.min(1.45 * k, (zoom * (w - 76)) / 3.4);
  const at = (u: number, v: number, z: number): Point => [
    w / 2 + span * (1.35 * u * c + v * s),
    h / 2 + k * ((1.35 * u * s - v * c) * sp - 0.91 * z * cp),
  ];
  function trace(points: Point[], color: string, width = 1, fill?: string) {
    if (!ctx) return;
    ctx.beginPath();
    points.forEach(([x, y], j) => (j ? ctx.lineTo(x, y) : ctx.moveTo(x, y)));
    if (fill) {
      ctx.closePath();
      ctx.fillStyle = fill;
      ctx.fill();
    }
    ctx.lineWidth = width;
    ctx.strokeStyle = color;
    ctx.stroke();
  }
  function label([x, y]: Point, text: string, color = axis) {
    if (!ctx) return;
    ctx.fillStyle = color;
    ctx.font = "500 12px ui-monospace, monospace";
    ctx.textAlign = "center";
    const margin = ctx.measureText(text).width / 2 + 5;
    ctx.fillText(
      text,
      Math.max(margin, Math.min(w - margin, x)),
      Math.max(14, Math.min(h - 5, y + 4)),
    );
  }
  const frontX = s < 0 ? -1 : 1,
    frontY = c < 0 ? 1 : -1;
  const uAxis = sample(curve.length - 1),
    vAxis = sample(26);
  for (const q of sample(12)) {
    trace([at(q, -1, -1), at(q, 1, -1)], grid);
    trace([at(-1, q, -1), at(1, q, -1)], grid);
    trace([at(-frontX, q, -1), at(-frontX, q, 1)], grid);
    trace([at(q, -frontY, -1), at(q, -frontY, 1)], grid);
  }
  for (const q of sample(6)) {
    trace(
      [at(frontX, -frontY, q), at(-frontX, -frontY, q), at(-frontX, frontY, q)],
      grid,
    );
  }

  trace([at(-frontX, frontY, -1), at(frontX, frontY, -1)], axis);
  trace([at(frontX, -frontY, -1), at(frontX, frontY, -1)], axis);
  trace([at(frontX, -frontY, -1), at(frontX, -frontY, 1)], axis);
  label(at(0, frontY * 1.2, -1.12), "x");
  label(at(frontX * 1.16, 0, -1.12), "Δy");
  label(at(frontX, -frontY, 1.19), zTitle, accent);
  for (const q of [-1, 1]) {
    label(at(0.85 * q, frontY * 1.21, -1.14), fmt(xAt(q), 1));
    if (w > 470) label(at(frontX * 1.28, 0.7 * q, -1.1), signed(q * amplitude));
  }
  const cells = [];
  for (let i = 1; i < uAxis.length; i++)
    for (let j = 1; j < vAxis.length; j++) {
      const u = uAxis[i - 1],
        v = vAxis[j - 1],
        u1 = uAxis[i],
        v1 = vAxis[j];
      const a = curve[i - 1] / scale,
        b = curve[i] / scale;
      const z = (a + b) * (v + v1) * 0.25;
      const hue = 216 - 55 * Math.tanh(z * 3);
      cells.push({
        points: [
          at(u, v, a * v),
          at(u1, v, b * v),
          at(u1, v1, b * v1),
          at(u, v1, a * v1),
        ],
        depth: 1.35 * u * s - v * c,
        hue,
        luminosity: light ? 56 + 12 * Math.abs(z) : 31 + 26 * Math.abs(z),
      });
    }
  cells.sort((a, b) => a.depth - b.depth);
  for (const { points, hue, luminosity } of cells) {
    trace(
      points,
      `hsla(${hue},98%,81%,.52)`,
      0.65,
      `hsl(${hue},75%,${luminosity}%)`,
    );
  }
  const [u, v, z] = marker;
  const slice = uAxis.map((x, i) => at(x, v, (curve[i] * v) / scale));
  trace(slice, token("surface"), 4.5);
  trace(slice, accent, 2.5);
  if (Math.abs(u) > 1 + 1e-12) return;
  const dot = at(u, v, z);
  ctx.setLineDash([3, 4]);
  trace([at(u, v, -1), dot], token("purple"), 1.3);
  ctx.setLineDash([]);
  ctx.beginPath();
  ctx.arc(...dot, 5, 0, 2 * Math.PI);
  ctx.strokeStyle = "#101322";
  ctx.lineWidth = 3;
  ctx.stroke();
  ctx.fillStyle = "white";
  ctx.fill();
}

type LabProps = { y: number[]; t: number; light: boolean };
export default function Lab({ y, t, light }: LabProps) {
  const [i, setI] = useState(2),
    [d, setD] = useState(2),
    [ticks, setTicks] = useState(1);
  const [flat, setFlat] = useState(false),
    [view, setView] = useState(home);
  const canvas = useRef<HTMLCanvasElement>(null);
  const drag = useRef<Point | null>(null);
  const curve = useMemo(
    () => sample(72).map((u) => basis(i, xAt(u), d)),
    [i, d],
  );
  const scale = Math.max(...curve.map(Math.abs));
  const delta = ticks / 10000,
    effect = basis(i, t, d) * delta,
    before = p(t, y, d);
  const title = "Δ" + outputs[d];
  const u = (2 * (t - X[0])) / (X[4] - X[0]) - 1;
  const inside = Math.abs(u) <= 1 + 1e-12;
  useEffect(() => {
    const el = canvas.current;
    if (!el) return;
    if (!el.getContext("2d")) {
      setFlat(true);
      return;
    }
    const draw = () =>
      renderSurface(
        el,
        view,
        curve,
        scale,
        [u, delta / amplitude, effect / (scale * amplitude)],
        title,
        light,
      );
    draw();
    const observer = new ResizeObserver(draw);
    observer.observe(el);
    return () => observer.disconnect();
  }, [curve, view, u, delta, effect, scale, title, flat, light]);
  function rotate(yaw: number, pitch = 0, zoom = 0) {
    setView((a) => ({
      yaw: a.yaw + yaw,
      pitch: Math.max(0.15, Math.min(1.45, a.pitch + pitch)),
      zoom: Math.min(2, Math.max(0.6, a.zoom + zoom)),
    }));
  }
  const height = (value: number) => 155 - (value / (scale * amplitude)) * 116;
  return (
    <div className="sensitivity">
      <section className="sl-chart">
        <div className="sl-bar">
          <strong>Perubahan {outputs[d]}(x)</strong>
          <div>
            {["3D", "2D"].map((name, j) => (
              <button
                key={name}
                aria-pressed={flat === !!j}
                onClick={() => setFlat(!!j)}
              >
                {name}
              </button>
            ))}
          </div>
        </div>
        {flat ? (
          <svg
            className="sl-image"
            viewBox="0 0 500 310"
            role="img"
            aria-label={title + " sepanjang rentang x"}
          >
            {[-1, -0.5, 0, 0.5, 1].map((q) => (
              <g key={q}>
                <path
                  stroke="var(--grid)"
                  d={`M96 ${155 - q * 116}H466 M${281 + 185 * q} 39V271`}
                />
                <text x="88" y={160 - q * 116} textAnchor="end">
                  {fmt(scale * amplitude * q, 6)}
                </text>
                <text x={281 + 185 * q} y="291" textAnchor="middle">
                  {fmt(xAt(q), 1)}
                </text>
              </g>
            ))}
            <text x="96" y="24">
              {title}
            </text>
            <text x="481" y="291">
              x
            </text>
            <polyline
              points={curve
                .map((v, j) =>
                  [96 + (370 * j) / (curve.length - 1), height(v * delta)].join(
                    ",",
                  ),
                )
                .join(" ")}
              fill="none"
              stroke="var(--mint)"
              strokeWidth="2.5"
            />
            {inside && (
              <circle
                cx={281 + 185 * u}
                cy={height(effect)}
                r="5"
                fill="white"
                stroke="#101322"
                strokeWidth="2"
              />
            )}
          </svg>
        ) : (
          <canvas
            ref={canvas}
            className="sl-image"
            aria-label="Pengaruh perubahan y terhadap hasil di setiap x. Gunakan tombol panah untuk memutar grafik."
            tabIndex={0}
            onKeyDown={(e) => {
              if (!e.key.startsWith("Arrow")) return;
              e.preventDefault();
              rotate(
                e.key === "ArrowRight"
                  ? 0.14
                  : e.key === "ArrowLeft"
                    ? -0.14
                    : 0,
                e.key === "ArrowUp" ? 0.12 : e.key === "ArrowDown" ? -0.12 : 0,
              );
            }}
            onPointerDown={(e) => {
              e.currentTarget.setPointerCapture(e.pointerId);
              drag.current = [e.clientX, e.clientY];
            }}
            onLostPointerCapture={() => (drag.current = null)}
            onPointerMove={(e) => {
              if (
                !drag.current ||
                !e.currentTarget.hasPointerCapture(e.pointerId)
              )
                return;
              rotate(
                (e.clientX - drag.current[0]) * 0.009,
                (e.clientY - drag.current[1]) * 0.008,
              );
              drag.current = [e.clientX, e.clientY];
            }}
          />
        )}
        {!flat && (
          <div className="sl-camera">
            <button aria-label="Putar kiri" onClick={() => rotate(-0.3)}>
              <ChevronLeft />
            </button>
            <button aria-label="Putar kanan" onClick={() => rotate(0.3)}>
              <ChevronRight />
            </button>
            <button
              aria-label="Perkecil"
              disabled={view.zoom <= 0.6}
              onClick={() => rotate(0, 0, -0.2)}
            >
              <Minus />
            </button>
            <button
              aria-label="Perbesar"
              disabled={view.zoom >= 2}
              onClick={() => rotate(0, 0, 0.2)}
            >
              <Plus />
            </button>
            <button
              aria-label="Atur ulang kamera"
              onClick={() => setView(home)}
            >
              <RotateCcw />
            </button>
          </div>
        )}
        <p>
          {flat
            ? "Penampang"
            : "Seret grafik untuk memutarnya. Garis hijau menunjukkan penampang"}{" "}
          pada Δy = {signed(delta)}.{" "}
          {inside
            ? "Titik putih menandai nilai x yang Anda pilih."
            : "Titik evaluasi di luar grafik."}
        </p>
      </section>
      <section className="sl-controls">
        <strong>Ubah satu nilai y</strong>
        <div className="sl-pick">
          {outputs.map((name, j) => (
            <button key={j} aria-pressed={d === j} onClick={() => setD(j)}>
              {name}(x)
            </button>
          ))}
        </div>
        <label>
          Pilih titik data
          <select value={i} onChange={(e) => setI(+e.target.value)}>
            {X.map((x, j) => (
              <option value={j} key={x}>
                x = {fmt(x)} · y = {fmt(y[j])}
              </option>
            ))}
          </select>
        </label>
        <label>
          Perubahan y (Δy) <output>{signed(delta)}</output>
          <input
            type="range"
            min="-5"
            max="5"
            value={ticks}
            onChange={(e) => setTicks(+e.target.value)}
          />
        </label>
        <div className="sl-result" aria-live="polite">
          <div>
            Sebelum <span>{fmt(before)}</span>
          </div>
          <div>
            Sesudah <span>{fmt(before + effect)}</span>
          </div>
          <div>
            {title}({fmt(t)}) <span>{signed(effect)}</span>
          </div>
        </div>
        <p>
          {delta === 0 ? (
            "Geser Δy sedikit ke kiri atau ke kanan, lalu bandingkan hasilnya."
          ) : (
            <>
              Pada x = {fmt(t)}, besar perubahan {outputs[d]} sama dengan{" "}
              <b>{fmt(Math.abs(basis(i, t, d)), 4)} kali</b> |Δy|.
            </>
          )}{" "}
          Simulasi ini tidak mengubah data awal.
        </p>
      </section>
    </div>
  );
}
