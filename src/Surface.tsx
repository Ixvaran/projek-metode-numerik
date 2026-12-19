import { useEffect, useRef, useState } from "react";
import { Pause, Play, RotateCcw, Move3d } from "lucide-react";
import "./surface.css";

type Pose = { azimuth: number; elevation: number; time: number };
const home: Pose = { azimuth: 0, elevation: 0.43, time: 0 };
const { cos, sin, PI } = Math;
const width = 900,
  height = 548;
const clamp = (value: number, min: number, max: number) =>
  Math.max(min, Math.min(max, value));

// Continuous gradients and bundled paths avoid individual draw calls per grid cell.
function makeRenderer(canvas: HTMLCanvasElement, light: boolean) {
  const ctx = canvas.getContext("2d");
  if (!ctx) return () => {};
  const g = ctx;
  const gradient = (colors: string[]) => {
    const p = g.createLinearGradient(60, 0, 840, 0);
    colors.forEach((hex, i) => p.addColorStop(i / (colors.length - 1), hex));
    return p;
  };
  const veil = gradient(
    light
      ? ["#028867", "#14bb9f", "#29adcb", "#3878c9", "#7450db", "#9c35b7"]
      : ["#00d497", "#00ffc3", "#00c7ff", "#337aff", "#9b65ff", "#d86dff"],
  );
  const wire = gradient(
    light
      ? ["#007767", "#06887b", "#227999", "#0f56ac", "#5721a5", "#752094"]
      : ["#65ffd2", "#54ffe1", "#50e8ff", "#64b4ff", "#bb89ff", "#ec93ff"],
  );
  const haze = g.createRadialGradient(0, 0, 0, 0, 0, 46);
  haze.addColorStop(0, "#fff");
  haze.addColorStop(0.25, "#b9f3ff99");
  haze.addColorStop(1, "#9dfbff00");
  const dotColor = light ? "#243052" : "#fff";
  return ({ time, azimuth, elevation }: Pose) => {
    const ratio = canvas.width / width;
    g.setTransform(ratio, 0, 0, ratio, 0, 0);
    g.clearRect(0, 0, width, height);
    const ca = cos(azimuth),
      sa = sin(azimuth),
      ce = cos(elevation),
      se = sin(elevation);
    const scale = Math.min(
      1,
      236 / ((400 * Math.abs(sa) + 158 * Math.abs(ca)) * se + 170 * ce),
    );
    function project(x: number, y: number, z: number) {
      return {
        x: 450 + scale * (ca * x - sa * y),
        y: 255 + scale * ((sa * x + ca * y) * se - z * ce),
      };
    }
    const phase = time * 0.37;
    function wave(u: number, v: number) {
      const height =
        (-110 + 25 * cos(3 * v + phase)) *
          cos(4.45 * u + v * 0.7 + 0.15 * sin(phase)) +
        34 * sin(3.7 * v - 1.8 * u + phase) * cos(3 * u) +
        22 * sin(4 * v + 2 * u - phase);
      return project(348 * u - 65 * v, 158 * v, height);
    }
    // The projection plane stays fixed while the surface underneath the thread breathes.
    g.fillStyle = light ? "#047b86" : "#5fdde8";
    for (let r = -8; r < 9; r++) {
      g.beginPath();
      for (let s = -17; s <= 17; s++) {
        const a = project(s * 23 + r * 16, s * -4 + r * 22, -189);
        if (a.x > 28 && a.x < 872 && a.y < 523) g.rect(a.x, a.y, 1.65, 1.65);
      }
      g.globalAlpha = 0.42 * (1 - (r / 9) ** 2);
      g.fill();
    }
    g.globalAlpha = 0.68;
    g.fillStyle = light ? "#314861" : "#cbdfeb";
    g.strokeStyle = g.fillStyle;
    g.lineWidth = 1;
    g.font = "italic 20px Georgia, serif";
    const origin = project(0, 0, -168);
    for (const [i, end] of [
      project(-347, 142, -168),
      project(352, 128, -168),
      project(0, 0, 226),
    ].entries()) {
      const angle = Math.atan2(end.y - origin.y, end.x - origin.x);
      g.beginPath();
      g.moveTo(origin.x, origin.y);
      g.lineTo(end.x, end.y);
      g.stroke();
      g.save();
      g.translate(end.x, end.y);
      g.rotate(angle);
      g.beginPath();
      g.moveTo(0, 0);
      g.lineTo(-9, 3.5);
      g.lineTo(-9, -3.5);
      g.fill();
      g.restore();
      g.fillText("xyz"[i], end.x + (i === 0 ? -17 : 9), end.y + 4);
    }
    const rows = 28,
      cols = 54;
    const grid = Array.from({ length: rows + 1 }, (_, j) =>
      Array.from({ length: cols + 1 }, (_, i) =>
        wave((i * 2) / cols - 1, (j * 2) / rows - 1),
      ),
    );
    g.lineJoin = "round";
    for (let j = 0; j < rows; j++) {
      const a = grid[j],
        b = grid[j + 1];
      g.beginPath();
      for (const p of a) g.lineTo(p.x, p.y);
      for (let k = cols; k >= 0; k--) g.lineTo(b[k].x, b[k].y);
      g.closePath();
      g.globalAlpha =
        (light ? 0.22 : 0.11) + 0.19 * (1 + cos(j * 0.33 + phase)) * 0.5;
      g.fillStyle = veil;
      g.fill();
    }
    const mesh = new Path2D();
    for (const row of grid) {
      mesh.moveTo(row[0].x, row[0].y);
      for (const p of row) mesh.lineTo(p.x, p.y);
    }
    for (let k = 0; k <= cols; k++) {
      mesh.moveTo(grid[0][k].x, grid[0][k].y);
      for (const row of grid) mesh.lineTo(row[k].x, row[k].y);
    }
    g.strokeStyle = wire;
    if (!light) {
      g.lineWidth = 5;
      g.globalAlpha = 0.068;
      g.stroke(mesh);
    }
    g.globalAlpha = light ? 0.55 : 0.74;
    g.lineWidth = 1.05;
    g.stroke(mesh);
    const edge = new Path2D();
    for (const row of [grid[0], grid[rows]]) {
      edge.moveTo(row[0].x, row[0].y);
      for (const p of row) edge.lineTo(p.x, p.y);
    }
    g.globalAlpha = 0.95;
    g.lineWidth = 1.6;
    g.stroke(edge);
    const thread = new Path2D();
    for (let s = 0; s <= 150; s++) {
      const p = wave((s - 75) / 75, 0);
      thread.lineTo(p.x, p.y);
    }
    g.lineCap = "round";
    g.strokeStyle = "#fff";
    for (const size of [30, 16, 8]) {
      g.globalAlpha = light ? 0.18 : (0.04 * 30) / size;
      g.lineWidth = size;
      g.stroke(thread);
    }
    g.strokeStyle = dotColor;
    g.lineWidth = 3.3;
    g.globalAlpha = 1;
    g.stroke(thread);
    for (const u of [-0.8, -0.4, 0, 0.4, 0.8]) {
      const { x, y } = wave(u, 0);
      g.save();
      g.translate(x, y);
      if (!light) {
        g.fillStyle = haze;
        g.fillRect(-46, -46, 92, 92);
      }
      g.beginPath();
      g.arc(0, 0, 9.4, 0, 2 * PI);
      g.fillStyle = dotColor;
      g.fill();
      if (light) {
        g.lineWidth = 2;
        g.strokeStyle = "white";
        g.stroke();
      }
      g.restore();
    }
  };
}

export default function Surface({ light }: { light: boolean }) {
  const ref = useRef<HTMLCanvasElement>(null);
  const [paused, pause] = useState(false);
  const pose = useRef({ ...home });
  const reset = useRef(() => {});
  useEffect(() => {
    const el = ref.current!;
    const reduced = matchMedia("(prefers-reduced-motion: reduce)");
    const draw = makeRenderer(el, light);
    const current = pose.current;
    let id = 0,
      last = 0,
      visible = false,
      pointer = -1,
      px = 0,
      py = 0,
      spin = 0;
    const animate = () => !paused && !reduced.matches;
    function schedule() {
      if (!id && visible && !document.hidden) id = requestAnimationFrame(frame);
    }
    function frame(now: number) {
      id = 0;
      const dt = last ? Math.min((now - last) / 1000, 0.05) : 0;
      last = now;
      if (animate() && pointer === -1) {
        current.time += dt;
        current.azimuth += spin * dt;
        spin *= Math.exp(-dt * 6);
      }
      draw(current);
      if (animate() && pointer === -1) schedule();
    }
    function sync() {
      cancelAnimationFrame(id);
      id = 0;
      last = 0;
      spin = 0;
      schedule();
    }
    function resize() {
      const ratio = Math.min(2.5, devicePixelRatio || 1);
      const w = Math.round(el.clientWidth * ratio);
      if (!w) return;
      if (el.width !== w) {
        el.width = w;
        el.height = Math.round((w * height) / width);
      }
      schedule();
    }
    function start(e: PointerEvent) {
      if (!e.isPrimary || e.button !== 0) return;
      pointer = e.pointerId;
      px = e.clientX;
      py = e.clientY;
      spin = 0;
      el.setPointerCapture(pointer);
    }
    function move(e: PointerEvent) {
      if (e.pointerId !== pointer) return;
      const dx = (e.clientX - px) * 0.008;
      current.azimuth += dx;
      current.elevation = clamp(
        current.elevation + (e.clientY - py) * 0.005,
        0.1,
        1.13,
      );
      spin = clamp(dx * 32, -2, 2);
      px = e.clientX;
      py = e.clientY;
      schedule();
    }
    function release(e: PointerEvent) {
      if (e.pointerId !== pointer) return;
      pointer = -1;
      last = 0;
      schedule();
    }
    function homeView() {
      Object.assign(current, home);
      sync();
    }
    reset.current = homeView;
    function key(e: KeyboardEvent) {
      if (e.key === "Home") homeView();
      else if (e.key === "ArrowLeft" || e.key === "ArrowRight")
        current.azimuth += e.key === "ArrowLeft" ? -0.15 : 0.15;
      else if (e.key === "ArrowUp" || e.key === "ArrowDown")
        current.elevation = clamp(
          current.elevation + (e.key === "ArrowUp" ? -0.09 : 0.09),
          0.1,
          1.13,
        );
      else return;
      e.preventDefault();
      sync();
    }
    const io = new IntersectionObserver(([entry]) => {
      visible = entry.isIntersecting;
      sync();
    });
    const ro = new ResizeObserver(resize);
    io.observe(el);
    ro.observe(el);
    resize();
    document.addEventListener("visibilitychange", sync);
    reduced.addEventListener("change", sync);
    el.addEventListener("pointerdown", start);
    el.addEventListener("pointermove", move);
    el.addEventListener("lostpointercapture", release);
    el.addEventListener("dblclick", homeView);
    el.addEventListener("keydown", key);
    return () => {
      io.disconnect();
      ro.disconnect();
      cancelAnimationFrame(id);
      document.removeEventListener("visibilitychange", sync);
      reduced.removeEventListener("change", sync);
      el.removeEventListener("pointerdown", start);
      el.removeEventListener("pointermove", move);
      el.removeEventListener("lostpointercapture", release);
      el.removeEventListener("dblclick", homeView);
      el.removeEventListener("keydown", key);
    };
  }, [light, paused]);
  const label = paused ? "Putar animasi" : "Jeda animasi";
  return (
    <div className="scene">
      <canvas
        ref={ref}
        tabIndex={0}
        width={900}
        height={548}
        aria-label="Ilustrasi permukaan 3D. Seret atau gunakan tombol panah untuk memutar. Klik dua kali untuk mengatur ulang."
      />
      <div className="mesh-tools">
        <Move3d size={16} aria-hidden="true" /> Seret untuk memutar
        <button
          type="button"
          title="Atur ulang sudut pandang"
          aria-label="Atur ulang sudut pandang"
          onClick={() => reset.current()}
        >
          <RotateCcw size={15} />
        </button>
        <button
          type="button"
          className="mesh-pause"
          title={label}
          aria-label={label}
          onClick={() => pause((p) => !p)}
        >
          {paused ? <Play size={15} /> : <Pause size={15} />}
        </button>
      </div>
    </div>
  );
}
