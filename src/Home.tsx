import { ArrowRight, Box, Check, ArrowUp, ArrowDown } from 'lucide-react'
import katex from 'katex'
import { X,Y,p } from './math'
import Story from './Story'
import Surface from './Surface'
const formulas = [
  ["D=\\{(x_i,y_i)\\}", "P(x)=\\sum_{k=0}^{4} a_k x^k"],
  [
    "P(x)=\\sum_{i=0}^4 y_i L_i(x)",
    "L_i=\\prod_{j\\ne i}\\frac{x-x_j}{x_i-x_j}",
  ],
  ["P'(x)=\\frac{dP}{dx}", "m=P'(a)"],
];
function Diagram({ i }: { i: number }) {
  const px = (x: number) => 26 + 95 * (x - 0.1);
  const py = (v: number) => 129 - 13 * v;
  const slope = p(1.6, Y, 1);
  const tangent = (x: number) => py(Y[3] + (x - 1.6) * slope);
  return (
    <div className="diagram" aria-hidden="true">
      <svg viewBox="0 0 240 155" fill="none">
        <path
          d="M16 10V129H230m-4-3 4 3-4 3M13 14l3-5 3 5"
          stroke="var(--muted)"
        />
        {[0, 4, 8].map((v) => (
          <text key={v} x="1" y={py(v) + 4} fill="var(--muted)" fontSize="12">
            {v}
          </text>
        ))}
        {X.map((x, k) => (
          <g key={x}>
            <text
              x={px(x)}
              y="146"
              fill="var(--muted)"
              textAnchor="middle"
              fontSize="12"
            >
              {x.toFixed(1).replace(".", ",")}
            </text>
            <path
              d={"M" + px(x) + " 129V" + py(Y[k])}
              stroke="var(--grid)"
              strokeDasharray="3 4"
            />
          </g>
        ))}
        {i > 0 && (
          <polyline
            points={Array.from({ length: 101 }, (_, j) => {
              const x = 0.1 + j * 0.02;
              return [px(x), py(p(x, Y))].join(",");
            }).join(" ")}
            stroke="var(--purple)"
            strokeWidth="2.6"
          />
        )}
        {i === 2 && (
          <line
            x1={px(0.65)}
            y1={tangent(0.65)}
            x2={px(2.2)}
            y2={tangent(2.2)}
            stroke="var(--orange)"
            strokeWidth="2.4"
          />
        )}
        {X.map(
          (x, k) =>
            (i !== 2 || k === 3) && (
              <circle
                key={x}
                cx={px(x)}
                cy={py(Y[k])}
                r="4.8"
                fill="var(--mint)"
              />
            ),
        )}
      </svg>
      <div>
        {formulas[i].map((f) => (
          <span
            key={f}
            dangerouslySetInnerHTML={{
              __html: katex.renderToString(f, { output: "html" }),
            }}
          />
        ))}
      </div>
    </div>
  );
}
export default function Home({
  done,
  light,
}: {
  done: number[];
  light: boolean;
}) {
  return (
    <>
      <section className="hero">
        <div>
          <h1>
            <span><span>Tujuh metode.</span></span>{" "}
            <span><em>Satu polinom.</em></span>
          </h1>
          <p>
            Bagaimana tujuh metode interpolasi bisa menghasilkan kurva yang sama? Mulailah dengan lima titik data.
          </p>
          <div className="actions">
            <a className="primary" href="#data">
              <span className="face"><i className="reflection"/>Mulai belajar <ArrowRight /></span>
            </a>
            <a href="#lab">
              <span className="face"><i className="reflection"/><Box /> Lab 3D</span>
            </a>
          </div>
        </div>
        <div className="parallax"><Surface light={light} /></div>
      </section>
      <section className="pathway" aria-label="Jalur belajar"><div className="row">
        <h2>Jalur belajar</h2>
        <div className="progress">
          <span>Progres belajar</span>
          <progress aria-label="Modul selesai" max="3" value={done.length} />
          {done.length} / 3
        </div>
      </div>
      <div className="modules">
        {["Data & Polinom", "Interpolasi", "Diferensiasi"].map((s, i) => (
          <a href={"#" + ["data", "interpolasi", "diferensiasi"][i]} key={s} data-order={i}>
            <div className="face"><i className="reflection"/>
            <Diagram i={i} />
            <strong>
              <b>{done.includes(i) ? <Check size={16} /> : "0" + (i + 1)}</b>
              {s}
              <ArrowRight size={20} />
            </strong></div>
          </a>
        ))}
      </div>
      <button className="follow" onClick={()=>document.getElementById('cerita')?.scrollIntoView({behavior:matchMedia('(prefers-reduced-motion: reduce)').matches?'instant':'smooth'})}>Ikuti perjalanan kurva <ArrowDown size={16}/></button>
      </section>
            <div className="metrics" aria-label="Angka kunci">
        {([[5,"titik data yang dilalui polinom"],[7,"metode interpolasi dibandingkan"],[4,"derajat polinom unik"],[2,"titik evaluasi: x = 0,5 dan x = 2,0"]] as [number,string][]).map(([n,t])=>(
          <div key={t}><b data-count={n}>0</b><span>{t}</span></div>
        ))}
      </div>
      <div id="cerita"><Story/></div>
      <footer className="journey-end">
        <div><h2>Uji hasilnya sendiri.</h2><p>Bandingkan ketujuh metode pada x = 0,5 dan x = 2,0, lalu periksa perhitungannya dengan R.</p></div>
        <div className="actions"><a href="#analisis" className="primary">Buka analisis <ArrowRight size={19}/></a></div>
      </footer>
      <div className="credits"><a href="#tentang">Statistika · Universitas Diponegoro</a><button aria-label="Kembali ke atas" onClick={()=>window.scrollTo({top:0,behavior:matchMedia('(prefers-reduced-motion: reduce)').matches?'instant':'smooth'})}><ArrowUp size={18}/></button></div>
    </>
  );
}
