import { useState, useRef, useEffect } from "react";
import "./chart.css";

export type Chart = {
  title: string;
  axis: string;
  labels?: string[];
  series: {
    name: string;
    x: number[];
    y: (number | null)[];
    kind: "line" | "dots" | "both" | "dash" | "bar";
  }[];
};

const colors = [
  "mint",
  "purple",
  "orange",
  "blue",
  "rose",
  "gold",
  "stone",
  "ink",
];
const color = (i: number) => "var(--" + colors[i % colors.length] + ")";
function fmt(n: number, digits = 6) {
  return Number(n.toPrecision(digits)).toString();
}

export function CalcChart({ chart }: { chart: Chart }) {
  const series = chart.series.filter((s) => s.y.some(Number.isFinite));
  if (!series.length) return <p>Grafik tidak tersedia untuk data ini.</p>;
  return (
    <Plot
      key={JSON.stringify([chart.title, ...series.map((s) => s.name)])}
      chart={{ ...chart, series }}
    />
  );
}

function Plot({ chart: { title, axis, series, labels } }: { chart: Chart }) {
  const host = useRef<HTMLElement>(null);
  const [width, setWidth] = useState(640);
  const [focus, setFocus] = useState<number>();
  const [hidden, setHidden] = useState<number[]>([]);
  useEffect(() => {
    const observer = new ResizeObserver(([entry]) =>
      setWidth(Math.max(220, Math.floor(entry.contentRect.width))),
    );
    observer.observe(host.current!);
    return () => observer.disconnect();
  }, []);

  const bars = series[0]?.kind === "bar";
  const visible = series
    .map((s, i) => ({ ...s, i }))
    .filter((s) => !hidden.includes(s.i));
  const xs = [...new Set(visible.flatMap((s) => s.x))].sort((a, b) => a - b);
  const ys = visible
    .flatMap((s) => s.y)
    .filter((y): y is number => y !== null && Number.isFinite(y));

  const left = 66,
    right = width - 23,
    top = 19,
    bottom = width < 500 ? 217 : 287;
  const xmin = xs[0] - (bars ? 0.5 : 0),
    xmax = xs.at(-1)! + (bars ? 0.5 : 0);
  const ymin = Math.min(...ys),
    ymax = Math.max(...ys);
  const pad = (ymax - ymin) * 0.08 || Math.abs(ymax) * 0.05 || 1;
  const lo = bars ? Math.floor(ymin) - 0.2 : ymin - pad,
    hi = bars ? ymax + 1 : ymax + pad;
  const X = (x: number) =>
    xmin === xmax
      ? (left + right) / 2
      : left + (right - left) * ((x - xmin) / (xmax - xmin));
  const Y = (y: number) => bottom - (bottom - top) * ((y - lo) / (hi - lo));
  const label = (x: number) => labels?.[x - 1] ?? fmt(x, 5);
  const small = right - left < xs.length * 123;
  const count = width < 450 ? 2 : width < 650 ? 4 : 6;
  const ticks =
    bars || xs.length <= count + 1
      ? xs
      : Array.from(
          { length: count + 1 },
          (_, j) => xs[Math.round((j * (xs.length - 1)) / count)],
        );
  const index =
    focus === undefined
      ? Math.floor(xs.length / 2)
      : Math.min(focus, xs.length - 1);
  const selected = xs[index];
  function inspect(pixel: number) {
    // Prefer measured and evaluation points to nearby samples on a smooth curve.
    const marker = visible
      .filter((s) => s.kind === "dots")
      .flatMap((s) => s.x)
      .sort((a, b) => Math.abs(pixel - X(a)) - Math.abs(pixel - X(b)))[0];
    if (marker !== undefined && Math.abs(pixel - X(marker)) < 6)
      setFocus(xs.indexOf(marker));
    else
      setFocus(
        xs.reduce(
          (best, x, i) =>
            Math.abs(pixel - X(x)) < Math.abs(pixel - X(xs[best])) ? i : best,
          0,
        ),
      );
  }
  const readings = visible.flatMap((s) => {
    const y = s.y[s.x.indexOf(selected)];
    return y == null
      ? []
      : [{ ...s, value: bars ? (10 ** y).toExponential(3) : fmt(y, 9), y }];
  });
  const polynomial = series.find((s) => s.name === "P(x)");
  const y = polynomial?.y[polynomial.x.indexOf(selected)];
  const coordinates =
    y == null
      ? null
      : {
          x: `x = ${fmt(selected, 9)}`,
          y: `y = ${fmt(y, 9)}`,
        };
  const group = ((right - left) / xs.length) * 0.83;
  const barWidth = group / visible.length;
  return (
    <figure className="calc-chart" ref={host}>
      <figcaption>{title}</figcaption>
      <svg
        viewBox={`0 0 ${width} ${bottom + (bars && small ? 48 : 38)}`}
        width="100%"
        role="img"
        aria-label={title}
        onPointerMove={(e) => {
          if (e.pointerType === "mouse")
            inspect(e.clientX - e.currentTarget.getBoundingClientRect().left);
        }}
        onPointerDown={(e) =>
          inspect(e.clientX - e.currentTarget.getBoundingClientRect().left)
        }
      >
        {Array.from({ length: 5 }, (_, j) => {
          const y = lo + ((hi - lo) * j) / 4;
          return (
            <g key={j}>
              <line
                x1={left}
                x2={right}
                y1={Y(y)}
                y2={Y(y)}
                stroke="var(--edge)"
              />
              <text x={left - 9} y={Y(y) + 4} textAnchor="end">
                {bars ? (10 ** y).toExponential(0) : fmt(y, 4)}
              </text>
            </g>
          );
        })}
        {ticks.map((x) => (
          <text key={x} x={X(x)} y={bottom + 21} textAnchor="middle">
            {bars && small ? x : label(x)}
          </text>
        ))}
        {!bars && (
          <line
            x1={X(selected)}
            x2={X(selected)}
            y1={top}
            y2={bottom}
            stroke="var(--outline)"
            strokeDasharray="3 4"
          />
        )}
        {visible.map(({ x, y, i, kind }, rank) => {
          const points = x.map((v, j) =>
            y[j] == null ? null : [X(v), Y(y[j])],
          );
          return (
            <g key={i} fill={color(i)}>
              {kind !== "dots" && kind !== "bar" && (
                <path
                  d={points
                    .map((p, j) =>
                      p ? (points[j - 1] ? "L" : "M") + p.join(",") : "",
                    )
                    .join(" ")}
                  fill="none"
                  stroke={color(i)}
                  strokeWidth={2.4}
                  strokeDasharray={kind === "dash" ? "6 5" : undefined}
                />
              )}
              {kind === "bar"
                ? points.map(
                    (p, j) =>
                      p && (
                        <rect
                          key={j}
                          x={p[0] - group / 2 + barWidth * rank}
                          width={barWidth * 0.91}
                          y={p[1]}
                          height={bottom - p[1]}
                          rx={Math.min(3, barWidth / 5)}
                          opacity={selected === x[j] ? 1 : 0.65}
                        />
                      ),
                  )
                : (kind === "dots" || kind === "both" || points.length === 1) &&
                  points.map(
                    (p, j) =>
                      p && (
                        <circle
                          key={j}
                          cx={p[0]}
                          cy={p[1]}
                          r={kind === "dots" ? 5 : 3.5}
                          stroke="var(--surface)"
                          strokeWidth={1.4}
                        />
                      ),
                  )}
            </g>
          );
        })}
        {!bars &&
          readings.map((s) => (
            <circle
              key={s.i}
              cx={X(selected)}
              cy={Y(s.y)}
              r={5}
              stroke={color(s.i)}
              strokeWidth={2}
              fill="var(--surface)"
            />
          ))}
      </svg>
      <label>
        {coordinates ? (
          <span className="calc-coordinates">
            <span>{coordinates.x}</span>
            <strong>{coordinates.y}</strong>
          </span>
        ) : (
          <>
            {axis} · {bars && small ? selected + " · " : ""}
            {bars ? label(selected) : fmt(selected, 9)}
          </>
        )}
        <input
          type="range"
          min="0"
          max={xs.length - 1}
          value={index}
          onChange={(e) => setFocus(+e.target.value)}
          aria-label={axis}
          aria-valuetext={[
            coordinates
              ? coordinates.x + ", " + coordinates.y
              : label(selected),
            ...readings
              .filter((s) => s.name !== polynomial?.name)
              .map((s) => s.name + " " + s.value),
          ].join(", ")}
        />
      </label>
      <div className="calc-key">
        {series.map(({ name, kind }, i) => {
          const on = !hidden.includes(i);
          return (
            <button
              type="button"
              key={i}
              aria-pressed={on}
              onClick={() => {
                setHidden(
                  on && visible.length === 1
                    ? []
                    : on
                      ? [...hidden, i]
                      : hidden.filter((j) => i !== j),
                );
                setFocus(undefined);
              }}
            >
              <span style={{ color: color(i) }}>
                {kind === "dash" ? "┄" : kind === "bar" ? "▪" : "●"}
              </span>
              {name}
              <strong>{readings.find((s) => s.i === i)?.value ?? "—"}</strong>
            </button>
          );
        })}
      </div>
      {bars && (
        <small>
          Rata-rata geometrik galat pada skala logaritmik. Nilai di bawah 10⁻¹⁵
          dihitung sebagai 10⁻¹⁵.
        </small>
      )}
    </figure>
  );
}
