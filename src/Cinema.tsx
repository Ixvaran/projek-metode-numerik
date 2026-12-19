import { useEffect, useLayoutEffect, useRef } from "react";
import Lenis from "lenis";
import { gsap } from "gsap";
import { ScrollTrigger } from "gsap/ScrollTrigger";
import "./cinema.css";

gsap.registerPlugin(ScrollTrigger);

const reduced = () => matchMedia("(prefers-reduced-motion: reduce)").matches;
const finePointer = () => matchMedia("(hover: hover) and (pointer: fine)").matches;

/** Smooth inertial scrolling, driven by GSAP's ticker so ScrollTrigger stays in sync. */
function useSmoothScroll() {
  useEffect(() => {
    if (reduced()) return;
    const lenis = new Lenis({ lerp: 0.09, wheelMultiplier: 0.95 });
    lenis.on("scroll", ScrollTrigger.update);
    const tick = (t: number) => lenis.raf(t * 1000);
    gsap.ticker.add(tick);
    gsap.ticker.lagSmoothing(0);
    const toTop = () => lenis.scrollTo(0, { immediate: true });
    window.addEventListener("hashchange", toTop);
    return () => {
      window.removeEventListener("hashchange", toTop);
      gsap.ticker.remove(tick);
      lenis.destroy();
    };
  }, []);
}

/** Staggered scroll reveals for content blocks. Runs again on every page change. */
function useReveals(page: number) {
  useLayoutEffect(() => {
    if (reduced()) return;
    const ctx = gsap.context(() => {
      const hero = document.querySelectorAll(".landing .hero p,.landing .hero .actions");
      if (hero.length)
        gsap.from(hero, { y: 24, opacity: 0, duration: 1, ease: "expo.out", stagger: 0.12, delay: 0.25, clearProps: "all" });

      ScrollTrigger.batch(
        ".landing .row, .landing .modules a, .landing .metrics > div, .landing .journey-end > *, .workspace article > *",
        {
          start: "top 90%",
          once: true,
          onEnter: (els) =>
            gsap.from(els, {
              y: 38,
              opacity: 0,
              duration: 1.1,
              ease: "expo.out",
              stagger: 0.09,
              clearProps: "transform,opacity",
            }),
        },
      );
    });
    ScrollTrigger.refresh();
    return () => ctx.revert();
  }, [page]);
}

/** Floating particle field that drifts with scroll velocity and parts around the cursor. */
function Particles() {
  const ref = useRef<HTMLCanvasElement>(null);
  useEffect(() => {
    if (reduced()) return;
    const canvas = ref.current!;
    const g = canvas.getContext("2d")!;
    let w = 0, h = 0, raf = 0, running = true, scrollV = 0, lastY = scrollY;
    const mouse = { x: -999, y: -999 };
    const dpr = Math.min(devicePixelRatio || 1, 2);
    type P = { x: number; y: number; r: number; vx: number; vy: number; a: number; z: number };
    let ps: P[] = [];
    const resize = () => {
      w = innerWidth; h = innerHeight;
      canvas.width = w * dpr; canvas.height = h * dpr;
      g.setTransform(dpr, 0, 0, dpr, 0, 0);
      const n = Math.round(Math.min(90, (w * h) / 16000));
      ps = Array.from({ length: n }, () => ({
        x: Math.random() * w, y: Math.random() * h,
        r: Math.random() * 1.6 + 0.4, z: Math.random() * 0.8 + 0.2,
        vx: (Math.random() - 0.5) * 0.12, vy: -Math.random() * 0.18 - 0.03,
        a: Math.random() * 0.5 + 0.15,
      }));
    };
    const frame = () => {
      raf = requestAnimationFrame(frame);
      if (!running) return;
      const dy = scrollY - lastY; lastY = scrollY;
      scrollV += (dy - scrollV) * 0.1;
      g.clearRect(0, 0, w, h);
      const style = getComputedStyle(document.documentElement);
      const tint = style.getPropertyValue("--mint").trim() || "#68f5ca";
      g.fillStyle = tint;
      for (const p of ps) {
        const mx = p.x - mouse.x, my = p.y - mouse.y, d2 = mx * mx + my * my;
        if (d2 < 14000) { const f = (1 - d2 / 14000) * 1.6; p.vx += (mx / Math.sqrt(d2 + 1)) * f * 0.05; p.vy += (my / Math.sqrt(d2 + 1)) * f * 0.05; }
        p.vx *= 0.985; p.vy = p.vy * 0.985 + (-0.06 * 0.015);
        p.x += p.vx + 0;
        p.y += p.vy - scrollV * p.z * 0.35;
        if (p.y < -10) p.y = h + 10; else if (p.y > h + 10) p.y = -10;
        if (p.x < -10) p.x = w + 10; else if (p.x > w + 10) p.x = -10;
        // Velocity stretches particles into small streaks (motion blur simulation).
        const streak = Math.min(14, Math.abs(scrollV) * p.z * 0.6);
        g.globalAlpha = p.a * (0.5 + p.z * 0.5);
        if (streak > 1.5) g.fillRect(p.x - p.r / 2, p.y, p.r, streak);
        else { g.beginPath(); g.arc(p.x, p.y, p.r, 0, 6.2832); g.fill(); }
      }
      g.globalAlpha = 1;
    };
    const move = (e: PointerEvent) => { mouse.x = e.clientX; mouse.y = e.clientY; };
    const vis = () => { running = !document.hidden; };
    resize();
    addEventListener("resize", resize);
    addEventListener("pointermove", move, { passive: true });
    document.addEventListener("visibilitychange", vis);
    raf = requestAnimationFrame(frame);
    return () => {
      cancelAnimationFrame(raf);
      removeEventListener("resize", resize);
      removeEventListener("pointermove", move);
      document.removeEventListener("visibilitychange", vis);
    };
  }, []);
  return <canvas ref={ref} className="particles" aria-hidden="true" />;
}

/** Magnetic pull for primary calls to action. */
function useMagnetic(page: number) {
  useEffect(() => {
    if (reduced() || !finePointer()) return;
    const els = document.querySelectorAll<HTMLElement>(".journey-end .actions a,.follow,.brand,.theme");
    const cleanups: (() => void)[] = [];
    els.forEach((el) => {
      const xTo = gsap.quickTo(el, "x", { duration: 0.6, ease: "elastic.out(1,0.4)" });
      const yTo = gsap.quickTo(el, "y", { duration: 0.6, ease: "elastic.out(1,0.4)" });
      const move = (e: PointerEvent) => {
        const r = el.getBoundingClientRect();
        xTo((e.clientX - (r.left + r.width / 2)) * 0.3);
        yTo((e.clientY - (r.top + r.height / 2)) * 0.3);
      };
      const leave = () => { xTo(0); yTo(0); };
      el.addEventListener("pointermove", move);
      el.addEventListener("pointerleave", leave);
      cleanups.push(() => { el.removeEventListener("pointermove", move); el.removeEventListener("pointerleave", leave); gsap.set(el, { clearProps: "x,y" }); });
    });
    return () => cleanups.forEach((c) => c());
  }, [page]);
}

/** Count-up numbers: any element with data-count animates once when scrolled into view. */
function useCounters(page: number) {
  useEffect(() => {
    const els = document.querySelectorAll<HTMLElement>("[data-count]");
    if (!els.length) return;
    const io = new IntersectionObserver((entries) => {
      for (const e of entries) {
        if (!e.isIntersecting) continue;
        io.unobserve(e.target);
        const el = e.target as HTMLElement;
        const to = Number(el.dataset.count);
        if (reduced()) { el.textContent = String(to); continue; }
        const o = { v: 0 };
        gsap.to(o, { v: to, duration: 1.8, ease: "power3.out", onUpdate: () => (el.textContent = String(Math.round(o.v))) });
      }
    }, { threshold: 0.6 });
    els.forEach((el) => io.observe(el));
    return () => io.disconnect();
  }, [page]);
}

/** Per-line (word-masked) heading reveals. Only plain-text headings are split. */
function useHeadingReveals(page: number) {
  useLayoutEffect(() => {
    if (reduced()) return;
    const heads = Array.from(document.querySelectorAll<HTMLElement>(".landing h2,.workspace h1,.workspace h2,.journey-end h2"))
      .filter((h) => !h.children.length && h.textContent);
    heads.forEach((h) => {
      const text = h.textContent!;
      h.setAttribute("aria-label", text);
      h.innerHTML = text.split(" ").map((w) => `<span class="mask" aria-hidden="true"><span class="word">${w}</span></span>`).join(" ");
    });
    const ctx = gsap.context(() => {
      heads.forEach((h) =>
        gsap.from(h.querySelectorAll(".word"), {
          yPercent: 110, rotate: 4, duration: 1.1, ease: "expo.out", stagger: 0.07,
          scrollTrigger: { trigger: h, start: "top 92%", once: true },
        }),
      );
    });
    return () => ctx.revert();
  }, [page]);
}

/** Tactile tilt with a cursor-following highlight for workspace panels. */
function useTilt(page: number) {
  useEffect(() => {
    if (reduced() || !finePointer()) return;
    const els = document.querySelectorAll<HTMLElement>(".workspace :is(.ls-panel,.panel,.sensitivity section),.metrics>div");
    const off: (() => void)[] = [];
    els.forEach((el) => {
      el.classList.add("tilt");
      const rx = gsap.quickTo(el, "rotationX", { duration: 0.5, ease: "power3.out" });
      const ry = gsap.quickTo(el, "rotationY", { duration: 0.5, ease: "power3.out" });
      const move = (e: PointerEvent) => {
        const r = el.getBoundingClientRect();
        const x = (e.clientX - r.left) / r.width, y = (e.clientY - r.top) / r.height;
        ry((x - 0.5) * 3); rx((0.5 - y) * 3);
        el.style.setProperty("--mx", x * 100 + "%"); el.style.setProperty("--my", y * 100 + "%");
      };
      const leave = () => { rx(0); ry(0); };
      el.addEventListener("pointermove", move); el.addEventListener("pointerleave", leave);
      off.push(() => { el.removeEventListener("pointermove", move); el.removeEventListener("pointerleave", leave); el.classList.remove("tilt"); gsap.set(el, { clearProps: "rotationX,rotationY,transform" }); });
    });
    return () => off.forEach((f) => f());
  }, [page]);
}

export function Cinema({ page }: { page: number }) {
  useSmoothScroll();
  useReveals(page);
  useMagnetic(page);
  useCounters(page);
  useHeadingReveals(page);
  useTilt(page);
  return (
    <>
      <Particles />
      <div className="grain" aria-hidden="true" />
    </>
  );
}
