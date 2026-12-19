import { useEffect, useRef } from "react";
import { ArrowUpRight } from "lucide-react";
import { X, Y, p } from "./math";
import "./story.css";

const steps = [
  {
    name: "Interpolasi",
    title: "Di antara lima titik",
    description:
      "Data hanya memberi lima nilai. Untuk menaksir nilai di antaranya, kita cari polinom berderajat paling tinggi empat yang melalui kelima titik itu.",
    link: "#interpolasi",
    action: "Bandingkan tujuh metode",
  },
  {
    name: "Garis singgung",
    title: "Seberapa curam kurvanya?",
    description:
      "Pada x = 0,5, garis singgung menyentuh kurva di ketinggian sekitar 1,648. Kemiringannya sedikit lebih besar, yaitu 1,659. Inilah nilai turunan pertama di titik itu.",
    link: "#diferensiasi",
    action: "Coba garis singgung",
  },
  {
    name: "Turunan",
    title: "Kemiringannya berubah",
    description:
      "Di x = 2, kemiringan garis singgung sudah mencapai 7,375. Turunan kedua memberi tahu kita seberapa cepat kemiringan itu berubah.",
    link: "#analisis",
    action: "Lihat hasil di kedua titik",
  },
];

const px = (x: number) => 50 + 285 * (x - 0.1);
const py = (y: number) => 330 - 35 * y;
const fmt = (v: number, n = 4) => v.toFixed(n).replace(".", ",");
const curve = Array.from({ length: 201 }, (_, i) => {
  const x = 0.1 + i / 100;
  return (i ? "L" : "M") + px(x) + " " + py(p(x, Y));
}).join(" ");
function ramp(value: number) {
  const t = Math.max(0, Math.min(1, value));
  return t * t * (3 - 2 * t);
}

export default function Story() {
  const root = useRef<HTMLElement>(null);
  const text = useRef<HTMLDivElement>(null);
  const stage = useRef<HTMLElement>(null);
  const line = useRef<SVGPathElement>(null);
  const tangent = useRef<SVGGElement>(null);
  const contact = useRef<SVGGElement>(null);
  const values = useRef<HTMLDListElement>(null);
  const controls = useRef<HTMLDivElement>(null);

  useEffect(() => {
    const section = root.current!,
      column = text.current!,
      figure = stage.current!;
    const labels = Array.from(values.current!.querySelectorAll("dd"));
    const buttons = Array.from(controls.current!.querySelectorAll("button"));
    const reduce = matchMedia("(prefers-reduced-motion: reduce)");
    let frame = 0,
      visible = false,
      last = -1,
      previous = -1;
    // Each step's centre maps to a whole number, even when the graph sits above the copy.
    function paint() {
      frame = 0;
      const rect = column.getBoundingClientRect();
      const size = rect.height / steps.length;
      const style = getComputedStyle(figure);
      const anchor = parseFloat(style.top) + size / 2;
      const progress =
        style.position === "static" ? 2 : (anchor - rect.top) / size - 0.5;
      const index = Math.min(
        steps.length - 1,
        Math.max(0, Math.round(progress)),
      );
      if (index !== last) {
        buttons.forEach((button, i) =>
          button.setAttribute("aria-current", i === index ? "step" : "false"),
        );
        last = index;
      }
      const phase = reduce.matches ? index : progress;
      // The measured plot is static. Only the trace, the tangent and three labels move.
      line.current!.style.strokeDashoffset = String(
        1 - ramp((phase + 0.44) / 0.44),
      );
      tangent.current!.style.opacity = String(ramp((phase - 0.22) / 0.46));
      const t = 0.5 + 1.5 * ramp((phase - 1.08) / 0.86);
      if (previous === t) return;
      previous = t;
      const value = p(t, Y),
        slope = p(t, Y, 1);
      contact.current!.setAttribute(
        "transform",
        "translate(" + px(t) + " " + py(value) + ")",
      );
      const angle = (Math.atan2(-35 * slope, 285) * 180) / Math.PI;
      tangent.current!.setAttribute("transform", "rotate(" + angle + ")");
      [t, value, slope].forEach((n, i) => {
        labels[i].textContent = fmt(n, i ? 4 : 3);
      });
    }
    function schedule() {
      if (visible && !frame) frame = requestAnimationFrame(paint);
    }
    const io = new IntersectionObserver(
      ([entry]) => {
        visible = entry.isIntersecting;
        schedule();
      },
      { rootMargin: "120px" },
    );
    const ro = new ResizeObserver(schedule);
    io.observe(section);
    ro.observe(column);
    ro.observe(figure);
    reduce.addEventListener("change", schedule);
    window.addEventListener("scroll", schedule, { passive: true });
    window.addEventListener("resize", schedule);
    return () => {
      cancelAnimationFrame(frame);
      io.disconnect();
      ro.disconnect();
      reduce.removeEventListener("change", schedule);
      window.removeEventListener("scroll", schedule);
      window.removeEventListener("resize", schedule);
    };
  }, []);

  function jump(i: number) {
    const top = text.current!.children[i].getBoundingClientRect().top;
    const offset = parseFloat(getComputedStyle(stage.current!).top);
    window.scrollBy({
      top: top - offset,
      behavior: matchMedia("(prefers-reduced-motion: reduce)").matches
        ? "instant"
        : "smooth",
    });
  }

  return (
    <section
      className="nm-story"
      ref={root}
      aria-label="Dari interpolasi ke turunan"
    >
      <figure ref={stage}>
        <div
          className="nm-steps"
          ref={controls}
          aria-label="Pilih tahap grafik"
        >
          {steps.map(({ name }, i) => (
            <button type="button" key={name} onClick={() => jump(i)}>
              {name}
            </button>
          ))}
        </div>
        <svg
          viewBox="0 0 664 378"
          aria-label="Polinom melalui lima titik data beserta garis singgungnya"
          role="img"
          fill="none"
        >
          {[0, 2, 4, 6, 8].map((n) => (
            <g key={n}>
              <path
                d={"M40 " + py(n) + "H634"}
                stroke="var(--grid)"
                opacity={n ? 0.5 : 1}
              />
              <text x="17" y={py(n) + 6}>
                {n}
              </text>
            </g>
          ))}
          {X.map((x) => (
            <g key={x}>
              <path
                stroke="var(--grid)"
                strokeDasharray="3 6"
                opacity=".68"
                d={"M" + px(x) + " 18V330"}
              />
              <text x={px(x)} y="362" textAnchor="middle">
                {fmt(x, 1)}
              </text>
            </g>
          ))}
          <text x="645" y="336" fontStyle="italic">
            x
          </text>
          <text x="17" y="22" fontStyle="italic">
            y
          </text>
          <path
            d={curve}
            ref={line}
            stroke="var(--mint)"
            strokeWidth="4"
            strokeLinecap="round"
            pathLength="1"
            strokeDasharray="1"
          />
          {X.map((x, i) => (
            <circle
              key={x}
              cx={px(x)}
              cy={py(Y[i])}
              r="6.5"
              fill="var(--mint)"
              stroke="var(--bg)"
              strokeWidth="2"
            />
          ))}
          <g
            ref={contact}
            transform={"translate(" + px(0.5) + " " + py(p(0.5, Y)) + ")"}
          >
            <g ref={tangent} style={{ opacity: 0 }}>
              <path
                d="M-158 0H94"
                stroke="var(--purple)"
                strokeWidth="3.2"
                strokeLinecap="round"
              />
              <circle r="20" fill="var(--purple)" opacity=".18" />
              <circle
                r="8"
                fill="var(--purple)"
                stroke="var(--bg)"
                strokeWidth="3"
              />
            </g>
          </g>
        </svg>
        <dl ref={values}>
          <div>
            <dt>x</dt>
            <dd>0,500</dd>
          </div>
          <div>
            <dt>P₄(x)</dt>
            <dd>{fmt(p(0.5, Y))}</dd>
          </div>
          <div>
            <dt>P₄′(x)</dt>
            <dd>{fmt(p(0.5, Y, 1))}</dd>
          </div>
        </dl>
      </figure>
      <div ref={text} className="nm-narrative">
        {steps.map((step) => (
          <div key={step.name}>
            <h2>{step.title}</h2>
            <p>{step.description}</p>
            <a href={step.link}>
              {step.action} <ArrowUpRight size={18} />
            </a>
          </div>
        ))}
      </div>
    </section>
  );
}
