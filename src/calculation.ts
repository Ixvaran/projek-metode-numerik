import type { Chart } from "./CalcChart";
export const refs = [
  "Tanpa pembanding",
  "eˣ",
  "ln(x)",
  "sin(x)",
  "cos(x)",
  "√x",
  "x²",
  "x³",
  "1/x",
];
export const graphs = [
  "Kurva polinom",
  "Konvergensi suku",
  "Perbandingan galat",
  "Kurva turunan",
  "Konvergensi turunan",
];
export const example = {
  x: "0.1, 0.6, 1.1, 1.6, 2.1",
  y: "1.1052, 1.8221, 3.0042, 4.9530, 8.1662",
  t: "2.0, 0.5",
  ref: 1,
  digits: 6,
  symbol: true,
};

export function inputs(form: typeof example) {
  function numbers(text: string) {
    const fields = text.split(/[,;\s]+/).filter(Boolean);
    if (
      fields.some(
        (s) =>
          !/^[-+]?(?:\d+\.?\d*|\.\d+)(?:e[-+]?\d+)?$/i.test(s) ||
          !Number.isFinite(Number(s)),
      )
    )
      throw Error(
        "Gunakan angka dengan titik desimal. Pisahkan nilai dengan koma atau spasi.",
      );
    return fields.map(Number);
  }
  const [x, y, t] = [form.x, form.y, form.t].map(numbers);
  if (x.length < 3 || x.length > 10)
    throw Error("Masukkan 3 sampai 10 nilai x.");
  if (x.length !== y.length)
    throw Error(`Jumlah x (${x.length}) dan y (${y.length}) harus sama.`);
  if (new Set(x).size !== x.length)
    throw Error("Setiap nilai x harus berbeda.");
  if (!t.length || t.length > 8)
    throw Error("Masukkan 1 sampai 8 titik evaluasi.");
  return { x, y, t };
}

// Format keluaran kalkulator() di tests/bridge.R. Tabel tetap persis seperti keluaran Shiny.
export function decode(raw: string, form: typeof example) {
  const [rows, methods, ...tables] = raw.trimEnd().split("\x1e");
  if (tables.length !== 17) throw Error("Hasil perhitungan R tidak lengkap.");
  const v: Record<string, number[]> = Object.fromEntries(
    rows.split("\n").map((row) => {
      const [name, data] = row.split("=");
      return [name, data.split(",").map(Number)];
    }),
  );
  const outside = v.t.filter(
    (x) => x < v.x[0] - 1e-12 || x > v.x.at(-1)! + 1e-12,
  );
  const notes = [];
  if (!v.sama[0])
    notes.push(
      "Jarak x tidak seragam. Hanya Newton Umum dan Lagrange yang berlaku. Kurva turunan berasal dari polinom interpolasi.",
    );
  else if (v.x.length % 2 === 0)
    notes.push(
      "Jumlah titik genap. Stirling memerlukan jumlah ganjil. Gauss Maju dan Mundur memakai pusat berbeda.",
    );
  if (outside.length)
    notes.push(
      "Ekstrapolasi pada x = " +
        outside.join(", ") +
        ". Hasil di luar rentang data kurang andal.",
    );
  if (v.ref?.some(Number.isNaN))
    notes.push("Sebagian kurva pembanding berada di luar domain fungsi.");
  return { form, v, methods: methods.split("\n"), tables, notes };
}
export function graph(
  { v, methods, form }: ReturnType<typeof decode>,
  index: number,
  k: number,
): Chart {
  const list: Chart["series"] = [];
  const add = (
    name: string,
    x: number[],
    y: number[],
    kind: Chart["series"][number]["kind"] = "line",
  ) =>
    list.push({
      name,
      x,
      y: y.map((n) => (Number.isFinite(n) ? n : null)),
      kind,
    });
  const order = (arr: unknown[], start = 1) => arr.map((_, i) => i + start);
  let axis = "x";
  switch (index) {
    case 0:
      add("P(x)", v.xs, v.p);
      if (v.ref) add(refs[form.ref] + " · pembanding", v.xs, v.ref, "dash");
      add("Data", v.x, v.y, "dots");
      add("Evaluasi", v.t, v.pt, "dots");
      break;
    case 1:
      axis = "Banyak suku";
      methods.forEach((m) => add(m, order(v.x), v[k + " " + m], "both"));
      add("Nilai akhir", [1, v.x.length], [v.pt[k - 1], v.pt[k - 1]], "dash");
      break;
    case 2:
      axis = "Metode";
      v.t.forEach((t, i) =>
        add("x = " + t, order(methods), v[i + 1 + " galat"], "bar"),
      );
      break;
    case 3:
      add("P′(x)", v.xs, v.d1);
      add("P″(x)", v.xs, v.d2);
      add("P′ di titik evaluasi", v.t, v.dt, "dots");
      add("P″ di titik evaluasi", v.t, v.ddt, "dots");
      break;
    case 4:
      axis = "Orde";
      if (v.sama[0])
        for (const p of [1, 2])
          for (const dir of ["maju", "mundur"]) {
            const y = v[[k, p, dir].join(" ")];
            add((p === 1 ? "y′ " : "y″ ") + dir, order(y, p), y, "both");
          }
  }
  return {
    title: graphs[index],
    axis,
    series: list,
    labels: index === 2 ? methods.map((m) => m.split(" (")[0]) : undefined,
  };
}
