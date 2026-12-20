import kelompok from "./kelompok.json";
import { useState, useEffect } from "react";
import { names, p, X, Y, terms, official, derivative } from "./math";
import { Play, Download } from "lucide-react";
import { runR } from "./webr";
export const f = (x: number, n = 8) => x.toFixed(n).replace(".", ",");
type Props = { y: number[]; t: number };
const sum = (a: number[]) => a.reduce((s, x) => s + x, 0);
export function Data({ y, t }: Props) {
  const [answer, choose] = useState(0);
  const values = Array.from({ length: 201 }, (_, i) => p(0.1 + i * 0.01, y));
  const min = Math.min(...values),
    range = Math.max(...values) - min || 1;
  const px = (x: number) => 40 + 245 * (x - 0.1),
    py = (v: number) => 230 - (190 * (v - min)) / range;
  return (
    <>
      <div className="split">
        <div className="panel">
          <h2>Lima titik data</h2>
          <p>
            Setiap kali berpindah satu baris ke bawah, nilai x bertambah 0,5.
            Jarak ini kita sebut h. Coba geser x dan perhatikan titik jingga
            pada kurva.
          </p>
          <table>
            <thead>
              <tr>
                <th>i</th>
                <th>xᵢ</th>
                <th>yᵢ</th>
              </tr>
            </thead>
            <tbody>
              {X.map((x, i) => (
                <tr key={i}>
                  <td>{i}</td>
                  <td>{f(x, 1)}</td>
                  <td>{f(y[i], 4)}</td>
                </tr>
              ))}
            </tbody>
          </table>
        </div>
        <div className="panel">
          <h2>Polinom interpolasi</h2>
          <svg viewBox="0 0 570 272" width="100%">
            {X.map((x, i) => (
              <g key={x}>
                <path
                  stroke="var(--grid)"
                  strokeDasharray="3 4"
                  d={"M40 " + py(y[i]) + "H530M" + px(x) + " 20V240"}
                />
                <text fill="var(--muted)" x={px(x)} y="260" textAnchor="middle">
                  {f(x, 1)}
                </text>
              </g>
            ))}
            <polyline
              fill="none"
              stroke="var(--mint)"
              strokeWidth="3"
              points={values
                .map((v, i) => [40 + i * 2.45, py(v)].join(","))
                .join(" ")}
            />
            {X.map((x, i) => (
              <circle
                key={x}
                cx={px(x)}
                cy={py(y[i])}
                r="5"
                fill="var(--ink)"
              />
            ))}
            <path
              d={"M" + px(t) + " 240V" + py(p(t, y))}
              stroke="var(--orange)"
              strokeDasharray="4"
            />
            <circle cx={px(t)} cy={py(p(t, y))} r="7" fill="var(--orange)" />
          </svg>
          <strong>
            P({f(t, 3)}) = {f(p(t, y))}
          </strong>
        </div>
      </div>
      <div className="panel">
        <h2>
          Sampai derajat berapa kita bisa menjamin hanya ada satu polinom yang
          melalui kelima titik ini?
        </h2>
        <div className="bar">
          {[3, 4, 5].map((n) => (
            <button
              key={n}
              className={answer === n ? "active" : ""}
              onClick={() => choose(n)}
            >
              Derajat {n}
            </button>
          ))}
        </div>
        {answer !== 0 && (
          <p role="status">
            {answer === 4
              ? "Tepat! Setiap titik memberi satu persamaan P(xᵢ) = yᵢ. Karena kelima nilai x berbeda, kita bisa menentukan kelima koefisiennya."
              : answer === 5
                ? "Polinom derajat lima memiliki enam koefisien. Lima persamaan belum cukup untuk menentukan semuanya."
                : "Polinom kubik hanya punya empat koefisien. Kalau tiap titik memberi satu persamaan, berapa koefisien yang kita perlukan untuk lima titik?"}
          </p>
        )}
        {y === Y && (
          <p>
            Untuk data soal, P(x) = 1,00492448 + 0,9338448x + 0,692068x² −
            0,04272x³ + 0,1308x⁴.
          </p>
        )}
      </div>
    </>
  );
}
export function Verify({ y, t }: Props) {
  const [r, set] = useState<number[] | string>("");
  const expected = [
    ...names.map((_, i) => sum(terms(i, t, y))),
    p(t, y, 1),
    p(t, y, 2),
  ];
  return (
    <div className="panel">
      <h2>Verifikasi dengan R</h2>
      <p>
        Pilih “Jalankan R” untuk menghitung ulang nilai interpolasi serta
        turunan pertama dan kedua pada x = {f(t, 3)}. Saat pertama kali
        digunakan, WebR perlu koneksi internet.
      </p>
      <button
        className="primary"
        disabled={r === "loading"}
        onClick={async () => {
          set("loading");
          try {
            set(await runR(y, t));
          } catch {
            set(
              "Gagal memuat WebR. Periksa koneksi atau unduh program R di halaman Tentang.",
            );
          }
        }}
      >
        <Play size={17} />
        {r === "loading" ? "Menjalankan R…" : "Jalankan R"}
      </button>
      {Array.isArray(r) ? (
        <>
          <p role="status">
            Selisih maksimum antara hasil R dan hasil simulasi ={" "}
            {Math.max(
              ...r.map((v, i) => Math.abs(v - expected[i])),
            ).toExponential(3)}
          </p>
          <div className="scroll">
            <table>
              <thead>
                <tr>
                  <th>Metode</th>
                  <th>WebR</th>
                  <th>Web</th>
                </tr>
              </thead>
              <tbody>
                {r.map((x, i) => (
                  <tr key={i}>
                    <td>{[...names, "P′", "P″"][i]}</td>
                    <td>{f(x)}</td>
                    <td>{f(expected[i])}</td>
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
        </>
      ) : (
        r !== "loading" && <p>{r}</p>
      )}
    </div>
  );
}
export function Analysis({ y, t }: Props) {
  const [k, step] = useState(5),
    [playing, play] = useState(false);
  useEffect(() => {
    if (playing) {
      const id = setInterval(() => step((v) => Math.min(v + 1, 5)), 1000);
      return () => clearInterval(id);
    }
  }, [playing]);
  useEffect(() => {
    if (k === 5) play(false);
  }, [k]);
  const paths = names.map((_, i) =>
    terms(i, t, y).map((_, j, a) => sum(a.slice(0, j + 1))),
  );
  const truncation = [0, 1, 4, 5, 6].map((i) =>
    [0, 1, 2, 3].map((j) => Math.abs(paths[i][j] - paths[i][4])),
  );
  const flat = paths.flat(),
    min = Math.min(...flat),
    range = Math.max(...flat) - min || 1;
  const colors = [
    "var(--mint)",
    "var(--purple)",
    "var(--orange)",
    "var(--blue)",
    "var(--rose)",
    "var(--gold)",
    "var(--stone)",
  ];
  return (
    <>
      <div className="panel">
        <h2>Kapan ketujuh hasilnya sama?</h2>
        <p>
          Pilih “Putar” untuk menambahkan satu suku tiap langkah pada x ={" "}
          {f(t, 3)}. Garis yang berimpit menunjukkan jumlah yang sama. Untuk
          Lagrange, urutan penjumlahan yᵢLᵢ(x) mengikuti indeks i dari 0 sampai
          4.
        </p>
        <div className="bar">
          <button
            className="primary"
            onClick={() => {
              if (k === 5) step(1);
              play(!playing);
            }}
          >
            {playing ? "Jeda" : "Putar"}
          </button>
          <input
            aria-label="Jumlah suku"
            type="range"
            min="1"
            max="5"
            value={k}
            onChange={(e) => {
              play(false);
              step(+e.target.value);
            }}
          />{" "}
          {k} / 5 suku
        </div>
        <div className="split">
          <svg viewBox="0 0 480 275" width="100%">
            {X.map((_, i) => (
              <g key={i}>
                <path
                  d={"M" + (30 + 104 * i) + " 15v225"}
                  stroke="var(--grid)"
                />
                <text x={25 + 104 * i} y={262} fill="var(--ink)">
                  {i + 1}
                </text>
              </g>
            ))}
            {paths.map((path, i) => (
              <g key={i} stroke={colors[i]}>
                <polyline
                  fill="none"
                  strokeWidth="2"
                  points={path
                    .slice(0, k)
                    .map((v, j) =>
                      [30 + 104 * j, 230 - (205 * (v - min)) / range].join(","),
                    )
                    .join(" ")}
                />
                <circle
                  cx={30 + (k - 1) * 104}
                  cy={230 - (205 * (path[k - 1] - min)) / range}
                  fill={colors[i]}
                  r="5"
                />
              </g>
            ))}
          </svg>
          <table>
            <thead>
              <tr>
                <th>Metode</th>
                <th>Jumlah</th>
              </tr>
            </thead>
            <tbody>
              {names.map((n, i) => (
                <tr key={n}>
                  <td style={{ color: colors[i] }}>{n}</td>
                  <td>{f(paths[i][k - 1])}</td>
                </tr>
              ))}
            </tbody>
          </table>
        </div>
      </div>
      <div className="panel">
        <h2>Galat pemotongan</h2>
        <p>
          Pada x = {f(t, 3)}, setiap kolom menunjukkan selisih mutlak antara
          hasil sementara dan hasil lengkap lima suku. Tanda ★
          menunjukkan galat terkecil di kolom tersebut.
        </p>
        <p>
          Tabel ini membandingkan lima metode. Pada data berjarak sama ini,
          Newton Umum memberi pendekatan yang sama dengan Newton Maju pada
          setiap langkah. Pada Lagrange, tiap polinom basis tetap berderajat
          empat meskipun baru sebagian suku yang dijumlahkan.
        </p>
        <div className="scroll" tabIndex={0} aria-label="Galat per jumlah suku">
          <table>
            <thead>
              <tr>
                <th>Metode</th>
                {[1, 2, 3, 4].map((k) => (
                  <th key={k}>{k} suku</th>
                ))}
              </tr>
            </thead>
            <tbody>
              {truncation.map((row, r) => (
                <tr key={r}>
                  <td>{names[[0, 1, 4, 5, 6][r]]}</td>
                  {row.map((g, c) => (
                    <td key={c}>
                      {g.toExponential(2).replace(".", ",")}
                      {g === Math.min(...truncation.map((q) => q[c])) ? " ★" : ""}
                    </td>
                  ))}
                </tr>
              ))}
            </tbody>
          </table>
        </div>
        <p>
          Grafik Perbandingan Galat di <a href="#kalkulator">Kalkulator R</a>{" "}
          mencakup ketujuh metode untuk data soal. Grafik merangkum galat
          dari satu hingga empat suku dengan rata-rata geometrik. Untuk
          menghitung logaritma, setiap galat di bawah 10⁻¹⁵ dianggap 10⁻¹⁵.
        </p>
        {y === Y && (
          <p>
            Pada x = 2,0, Newton Mundur memiliki rata-rata geometrik galat
            terkecil. Pada x = 0,5, Newton Maju dan Newton Umum berbagi
            posisi pertama dengan nilai yang sama.
          </p>
        )}
      </div>
      <div className="panel">
        <h2>Hasil di kedua titik</h2>
        <p>
          {y === Y
            ? "Kita gunakan hasil perhitungan R sebagai acuan."
            : "Tabel ini memakai data yang Anda ubah."}{" "}
          Kolom terakhir menunjukkan selisih antara hasil terbesar dan terkecil
          dari ketujuh metode.
        </p>
        <details>
          <summary>Mengapa hasil akhirnya sama?</summary>
          <p>
            Misalkan dua polinom berderajat paling tinggi empat melalui kelima
            titik itu. Selisih keduanya bernilai nol pada lima nilai x yang
            berbeda. Karena polinom tak nol berderajat empat atau kurang hanya
            bisa memiliki paling banyak empat akar berbeda, selisih itu harus
            identik nol. Artinya, kedua polinom sama.
          </p>
        </details>

        <div className="scroll">
          <table>
            <thead>
              <tr>
                <th>x</th>
                <th>P(x)</th>
                <th>P′(x)</th>
                <th>P″(x)</th>
                <th>Hasil terbesar − terkecil</th>
              </tr>
            </thead>
            <tbody>
              {official.map(([x, ...a]) => {
                const b = names.map((_, i) => sum(terms(i, x, y)));
                return (
                  <tr key={x}>
                    <td>{f(x, 1)}</td>
                    {a.map((v, i) => (
                      <td key={i}>{f(y === Y ? v : p(x, y, i))}</td>
                    ))}
                    <td>
                      {(Math.max(...b) - Math.min(...b)).toExponential(2)}
                    </td>
                  </tr>
                );
              })}
            </tbody>
          </table>
        </div>
        <div className="scroll">
          <table>
            <thead>
              <tr>
                <th>Interpolasi</th>
                <th>x = 2,0</th>
                <th>x = 0,5</th>
              </tr>
            </thead>
            <tbody>
              {names.map((name, i) => (
                <tr key={i}>
                  <td>{name}</td>
                  {[2, 0.5].map((x) => (
                    <td key={x}>{f(sum(terms(i, x, y)))}</td>
                  ))}
                </tr>
              ))}
            </tbody>
          </table>
        </div>
        {y === Y && (
          <p>
            R menghitung nilai acuan P(x) dengan rumus Newton beda terbagi.
            Pada kedua titik evaluasi, hasil ketujuh metode cocok dengan
            nilai acuan hingga delapan angka di belakang koma.
          </p>
        )}
        <h3>Turunan Newton Maju dan Newton Mundur</h3>
        <p>
          Jika semua suku dipakai, kedua metode menghasilkan polinom yang sama.
          Karena itu, hasilnya tetap sama setelah kita turunkan sekali maupun
          dua kali. Selisih kecil bisa muncul akibat pembulatan dalam
          perhitungan komputer.
        </p>
        <div className="scroll">
          <table>
            <thead>
              <tr>
                <th>x</th>
                <th>Turunan</th>
                <th>Maju</th>
                <th>Mundur</th>
                {y === Y && <th>|Hasil − eˣ|</th>}
              </tr>
            </thead>
            <tbody>
              {[2, 0.5].flatMap((x) =>
                [1, 2].map((d) => (
                  <tr key={x + "-" + d}>
                    <td>{f(x, 1)}</td>
                    <td>{d}</td>
                    <td>{f(derivative(false, x, y, d))}</td>
                    <td>{f(derivative(true, x, y, d))}</td>
                    {y === Y && (
                      <td>{f(Math.abs(p(x, y, d) - Math.exp(x)))}</td>
                    )}
                  </tr>
                )),
              )}
            </tbody>
          </table>
        </div>
        {y === Y && (
          <p>
            Jika kita membulatkan eˣ hingga empat angka di belakang koma,
            hasilnya cocok dengan kelima nilai y pada soal. Soal tidak
            menyebutkan fungsi asalnya, jadi kita hanya memakai eˣ sebagai
            pembanding. Selisih absolut antara P(x) dan eˣ sebesar 0,002870 pada
            x = 2 dan 0,001022 pada x = 0,5. Coba perhatikan baris untuk x =
            0,5. Di titik ini, nilai turunan kedua justru lebih dekat ke eˣ
            daripada nilai turunan pertama.
          </p>
        )}
      </div>
      {y === Y && <ErrorGraph t={t} />}
    </>
  );
}
export function About() {
  return (
    <div className="panel">
      <h2>Implementasi Interpolasi dan Diferensiasi Numerik Menggunakan R</h2>
      <p>
        Metode Numerik · Departemen Statistika, FSM, Universitas Diponegoro ·
        Semarang 2026
      </p>
      <h3>
        Kelompok {kelompok.nomor} · Kelas {kelompok.kelas}
      </h3>
      <p>Dosen pengampu {kelompok.dosen}</p>
      <ol>
        {kelompok.anggota.map((nama, i) => (
          <li key={i}>{nama}</li>
        ))}
      </ol>
      <h3>Hasil website</h3>
      <p>
        Pada <a href="#data">lima titik data soal</a>, ketujuh metode{" "}
        <a href="#interpolasi">interpolasi</a> menghasilkan polinom yang sama.
        Tabel berikut merangkum nilai polinom dan kedua{" "}
        <a href="#diferensiasi">turunannya</a> hingga enam angka desimal
        seperti pada laporan.
      </p>
      <div className="scroll" tabIndex={0} aria-label="Ringkasan hasil proyek">
        <table>
          <thead>
            <tr><th>x</th><th>P(x)</th><th>P′(x)</th><th>P″(x)</th></tr>
          </thead>
          <tbody>
            {official.map(([x, ...values]) => (
              <tr key={x}>
                <th scope="row">{f(x, 1)}</th>
                {values.map((v, i) => <td key={i}>{f(v, 6)}</td>)}
              </tr>
            ))}
          </tbody>
        </table>
      </div>
      <p>
        Di <a href="#analisis">Analisis</a>, pilih <strong>Jalankan R</strong>{" "}
        untuk memeriksa hasil pada titik yang Anda pilih. Gunakan{" "}
        <a href="#lab">Lab 3D</a> untuk mengamati pengaruh perubahan satu
        nilai data atau <a href="#kalkulator">Kalkulator R</a> untuk mencoba
        data sendiri.
      </p>
      <h3>Unduh program</h3>
      <div className="actions">
        {["app", "proyek", "hitung"].map((s, i) => (
          <a key={s} download={s === "app" ? "SHINY_METNUM_KELOMPOK_4.R" : s + ".R"} href={"/r/" + s + ".R"}>
            <Download size={17} />
            {["R Shiny", "Skrip R", "Kode WebR"][i]}
          </a>
        ))}
      </div>
      <p>
        Untuk menjalankan aplikasi Shiny, pastikan paket shiny dan plotly sudah
        terpasang. Buka berkas Shiny di RStudio, lalu pilih Run App. Jika ingin melihat
        seluruh langkah perhitungan, jalankan proyek.R di sesi R baru karena
        skrip ini menghapus objek di ruang kerja.
      </p>
      <div className="actions">
        <a download href="/r/grafik.png">
          <Download size={17} />
          Grafik soal · PNG
        </a>
        {["1_Kurva_Polinom_Interpolasi","2_Konvergensi_Suku_x2.0","3_Konvergensi_Suku_x0.5","4_Perbandingan_Galat","5_Kurva_Turunan","6_Konvergensi_Turunan"].map((g, i) => (
          <a key={g} download href={"/r/grafik/Grafik_" + g + ".png"}>
            <Download size={17} />
            Grafik {i + 1} · PNG
          </a>
        ))}
        <a download href="/r/hasil.txt">
          <Download size={17} />
          Hasil lengkap · TXT
        </a>
      </div>
      <h3>Referensi</h3>
      <p>
        <a href="https://dlmf.nist.gov/3.3">NIST · Interpolasi</a> ·{" "}
        <a href="https://dlmf.nist.gov/3.4">NIST · Diferensiasi</a> ·{" "}
        <a href="https://docs.r-wasm.org/webr/latest/">WebR</a>
      </p>
    </div>
  );
}

function ErrorGraph({ t }: { t: number }) {
  const [mode, setMode] = useState(0);
  const delta = (x: number) => Math.abs(p(x, Y, mode) - Math.exp(x));
  const xs = Array.from({ length: 401 }, (_, i) => 0.1 + i / 200);
  const max = Math.max(...xs.map(delta));
  const pt = (x: number) => [
    70 + 310 * (x - 0.1),
    190 - (166 * delta(x)) / max,
  ];
  return (
    <div className="panel">
      <h2>Selisih absolut terhadap eˣ</h2>
      <p>
        Turunan pertama dan kedua eˣ tetap eˣ. Pilih salah satu grafik untuk
        melihat di mana selisihnya paling besar. Periksa angka pada sumbu
        vertikal saat berpindah grafik karena skalanya berbeda.
      </p>
      <div className="bar">
        {["P(x)", "P′(x)", "P″(x)"].map((s, i) => (
          <button
            key={s}
            className={mode === i ? "active" : ""}
            onClick={() => setMode(i)}
          >
            {s}
          </button>
        ))}
      </div>
      <svg width="100%" viewBox="0 0 730 230" aria-label="Selisih absolut">
        <path d="M70 24V190H690" stroke="var(--muted)" fill="none" />
        <g fill="var(--ink)" fontSize="14">
          <text x="0" y="28">
            {f(max, 5)}
          </text>
          <text x="48" y="190">
            0
          </text>
          {X.map((x) => (
            <text key={x} x={pt(x)[0]} y="215" textAnchor="middle">
              {f(x, 1)}
            </text>
          ))}
        </g>
        <polyline
          points={xs.map((x) => pt(x).join(",")).join(" ")}
          stroke="var(--mint)"
          strokeWidth="2.5"
          fill="none"
        />
        {X.map((x) => (
          <circle key={x} cx={pt(x)[0]} cy={pt(x)[1]} r="4" fill="var(--ink)" />
        ))}
        <circle cx={pt(t)[0]} cy={pt(t)[1]} r="6" fill="var(--orange)" />
      </svg>
      <strong>
        Pada x = {f(t, 3)}, selisihnya {f(delta(t))}
      </strong>
    </div>
  );
}
