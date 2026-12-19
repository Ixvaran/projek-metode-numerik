import { createRoot } from "react-dom/client";
import { lazy, Suspense, useState, useEffect } from "react";
import {
  ArrowRight,
  ArrowLeft,
  Menu,
  Sun,
  Moon,
  ChevronDown,
  X as Close,
} from "lucide-react";
import "@fontsource-variable/plus-jakarta-sans";
import "katex/dist/katex.min.css";
import "./style.css";
import { Motion } from "./Motion";
import { Cinema } from "./Cinema";
import Home from "./Home";
import Lessons from "./Lessons";
import Lab from "./Lab";
import { X, Y } from "./math";
import { Data, Analysis, About, Verify, f } from "./Explore";
import "./motion.css";
const Calculator = lazy(() => import("./Calculator"));
const pages = [
  "beranda",
  "data",
  "interpolasi",
  "diferensiasi",
  "lab",
  "kalkulator",
  "analisis",
  "tentang",
];
const titles = [
  "Beranda",
  "Data & Polinom",
  "Interpolasi",
  "Diferensiasi",
  "Lab 3D",
  "Kalkulator R",
  "Analisis",
  "Tentang",
];
const current = () => Math.max(0, pages.indexOf(location.hash.slice(1)));
function App() {
  const [light, setLight] = useState(
    document.documentElement.dataset.theme === "light",
  );
  const themeLabel = light ? "Gunakan mode gelap" : "Gunakan mode terang";
  function toggleTheme() {
    const next = light ? "dark" : "light";
    document.documentElement.dataset.theme = next;
    document
      .querySelector('meta[name="theme-color"]')
      ?.setAttribute("content", light ? "#0b0e16" : "#f7f9fb");
    try {
      localStorage.setItem("numerika-theme", next);
    } catch {}
    setLight(!light);
  }
  const [i, setPage] = useState(current),
    [mobile, toggle] = useState(false),
    [menu, drop] = useState(false);
  const [t, setT] = useState(2),
    [y, setY] = useState(Y),
    [edit, experiment] = useState(false);
  const [done, save] = useState<number[]>(() => {
    try {
      const stored=JSON.parse(localStorage.getItem("numerika-progress") || "[]")
      if(Array.isArray(stored))return [0,1,2].filter(n=>stored.includes(n))
    }catch{}
    return []
  });
  function close() {
    drop(false);
    toggle(false);
  }
  useEffect(() => {
    const hash = () => {
      setPage(current());
      close();
      window.scrollTo({top:0,behavior:"instant"});
    };
    const key = (e: KeyboardEvent) => {
      if (e.key === "Escape") close();
    };
    window.addEventListener("hashchange", hash);
    document.addEventListener("keydown", key);
    return () => {
      window.removeEventListener("hashchange", hash);
      document.removeEventListener("keydown", key);
    };
  }, []);
  function link(n: number) {
    return (
      <a
        key={n}
        href={"#" + pages[n]}
        aria-current={i === n ? "page" : undefined}
        onClick={close}
      >
        {titles[n]}
      </a>
    );
  }
  function finish() {
    if (done.includes(i - 1)) return;
    const updated = [...done, i - 1];
    save(updated);
    try{localStorage.setItem("numerika-progress", JSON.stringify(updated));}catch{}
  }
  const props = { t, y, setT };
  return (
    <div className="wrap">
      <Motion page={i}/>
      <Cinema page={i}/>
      <header>
        <a className="brand" href="#beranda" onClick={close}>
          <span className="logo" aria-hidden="true" />
          NUMERIKA
        </a>
        <nav className={mobile ? "opened" : ""}>
          {link(0)}
          <div>
            <button
              aria-expanded={menu}
              aria-current={i > 0 && i < 4 ? "page" : undefined}
              onClick={() => drop(!menu)}
            >
              Materi <ChevronDown size={16} />
            </button>
            {menu && <aside>{[1, 2, 3].map(link)}</aside>}
          </div>
          {[4, 5, 6, 7].map(link)}
        </nav>
        <div className="tools">
          <button
            className="theme"
            type="button"
            title={themeLabel}
            aria-label={themeLabel}
            onClick={toggleTheme}
          >
            {light ? <Moon size={20} /> : <Sun size={21} />}
          </button>
          <button
            className="hamb"
            aria-label="Navigasi"
            aria-expanded={mobile}
            onClick={() => toggle(!mobile)}
          >
            {mobile ? <Close /> : <Menu />}
          </button>
        </div>
      </header>
      <main onClick={close} key={i} className={i===0?"landing":"workspace"}>
        {i === 0 ? (
          <Home done={done} light={light} />
        ) : (
          <article>
            <h1>{titles[i]}</h1>
            {(i < 5 || i === 6) && (
              <>
                <div className="bar toolbar">
                  <button
                    aria-pressed={!edit}
                    className={!edit ? "active" : ""}
                    onClick={() => {
                      setY(Y);
                      experiment(false);
                      setT(2);
                    }}
                  >
                    Data soal
                  </button>
                  <button
                    aria-pressed={edit}
                    className={edit ? "active" : ""}
                    onClick={() => experiment(true)}
                  >
                    Eksperimen
                  </button>
                  <span>Titik x</span>
                  {[0.5, 2].map((x) => (
                    <button
                      key={x}
                      aria-pressed={x === t}
                      className={x === t ? "active" : ""}
                      onClick={() => setT(x)}
                    >
                      {f(x, 1)}
                    </button>
                  ))}
                  {i !== 3 && (
                    <input
                      aria-label="Titik x"
                      type="range"
                      min=".1"
                      max="2.1"
                      step=".001"
                      value={t}
                      onChange={(e) => setT(+e.target.value)}
                    />
                  )}
                  {i !== 3 && <output>{f(t, 3)}</output>}
                </div>
                {edit && (
                  <form
                    className="bar panel"
                    onSubmit={(e) => {
                      e.preventDefault();
                      setY(
                        Array.from(
                          new FormData(e.currentTarget).values(),
                          Number,
                        ),
                      );
                    }}
                  >
                    {X.map((x, j) => (
                      <label key={x}>
                        y({f(x, 1)}){" "}
                        <input
                          required
                          name={"y" + j}
                          type="number"
                          min="-10000"
                          max="10000"
                          step="any"
                          defaultValue={y[j]}
                        />
                      </label>
                    ))}
                    <button className="primary">Terapkan</button>
                  </form>
                )}
              </>
            )}
            {i === 1 ? (
              <Data {...props} />
            ) : i <= 3 ? (
              <Lessons deriv={i === 3} {...props} />
            ) : i === 4 ? (
              <Lab {...props} light={light} />
            ) : i === 5 ? (
              <Suspense fallback={<p>Memuat kalkulator…</p>}><Calculator /></Suspense>
            ) : i === 6 ? (
              <Analysis {...props} />
            ) : (
              <About />
            )}
            {(i === 1 || i === 6) && (
              <Verify key={y.join() + ":" + t} {...props} />
            )}
            <div className="actions bottom">
              <a href={"#" + pages[i - 1]}>
                <ArrowLeft />
                {titles[i - 1]}
              </a>
              <a
                className="primary"
                onClick={i <= 3 ? finish : undefined}
                href={"#" + pages[(i + 1) % pages.length]}
              >
                {i <= 3 ? "Selesai & lanjut" : titles[(i + 1) % pages.length]}
                <ArrowRight />
              </a>
            </div>
          </article>
        )}
      </main>
    </div>
  );
}
createRoot(document.getElementById("root")!).render(<App />);
