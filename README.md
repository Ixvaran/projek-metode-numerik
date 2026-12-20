<div align="center">

# NUMERIKA

**Laboratorium interaktif interpolasi dan diferensiasi numerik**

Tujuh metode interpolasi · Turunan Newton · Visualisasi 3D · Perhitungan R langsung di browser

[**🌐 Buka situs**](https://numerika-statistika.vercel.app) · [Laporan hasil R](public/r/hasil.txt) · [Kode R](public/r/proyek.R)

<sub>Tugas Proyek Metode Numerik · Departemen Statistika, FSM, Universitas Diponegoro · 2026</sub>

</div>

---

## Tentang proyek

Dari lima titik data berjarak sama (h = 0,5), tujuh metode interpolasi menghasilkan **satu polinom derajat empat yang sama**. NUMERIKA mengajak pengunjung membuktikannya sendiri, lalu menurunkan polinom itu untuk mendapatkan y′(x) dan y″(x).

| x | y |
| ---: | ---: |
| 0,1 | 1,1052 |
| 0,6 | 1,8221 |
| 1,1 | 3,0042 |
| 1,6 | 4,9530 |
| 2,1 | 8,1662 |

Titik evaluasi: **x = 2,0** dan **x = 0,5**.

## Isi situs

| Halaman | Yang bisa dilakukan |
| --- | --- |
| **Beranda** | Permukaan 3D interaktif, cerita kurva yang mengikuti scroll, angka kunci |
| **Data & Polinom** | Tabel data, polinom interpolasi, titik yang bisa digeser |
| **Interpolasi** | Newton Maju/Mundur, Newton Umum, Lagrange, Gauss Maju/Mundur, Stirling beserta tabel bedanya |
| **Diferensiasi** | Turunan pertama dan kedua dengan Newton Maju dan Mundur |
| **Lab 3D** | Permukaan 3D yang menunjukkan efek perubahan satu nilai y |
| **Kalkulator R** | 3–10 pasangan data, 1–8 titik evaluasi, 8 fungsi pembanding opsional, 5 grafik dan tabel yang dapat diunduh. Contoh tersedia langsung. Hitung ulang memerlukan internet untuk memuat WebR. |
| **Analisis** | Perbandingan tujuh metode, galat pemotongan, perbandingan turunan, jalankan R di browser (WebR) |
| **Tentang** | Identitas kelompok, unduhan program R, hasil, dan grafik |

Tersedia mode gelap (bawaan) dan terang. Pilihan tema dan progres belajar tersimpan di browser.

## Efek gerak dan tampilan

Lenis (scroll halus) · GSAP ScrollTrigger (reveal, judul per kata) · partikel kanvas yang bereaksi pada kursor dan kecepatan scroll · tombol magnetis · kartu dan panel yang miring mengikuti kursor · counter angka · grain film. Semua efek mati otomatis bila perangkat memakai *reduced motion*.

## Menjalankan di laptop

Butuh Node 22.12 atau lebih baru.

```bash
npm ci          # sekali saja
npm run dev     # server pengembangan
npm run build   # hasil produksi di folder dist
npm run preview # mencoba hasil build
```

## Identitas kelompok

Kelompok 4 · Kelas Statistika B · Dosen pengampu Dr. Abdul Hoyyi, S.Si., M.Si. Identitas web ada di [kelompok.json](src/kelompok.json). Urutan nama tidak menunjukkan jabatan. Urutan mengikuti sampul laporan. Samakan nama di proyek.R sebelum membuat ulang hasil.txt.

## Pengujian

```bash
npm test                                                   # implementasi TypeScript vs data acuan R
Rscript tests/reference.R                                  # perbarui hitung.R, contoh.txt dan results.json (R + jsonlite)
Rscript tests/exports.R                                    # perbarui hasil.txt dan tujuh PNG dari proyek.R
NUMERIKA_URL=http://localhost:4173/ node tests/publication.mjs # cek identitas, tabel dan 11 unduhan
NUMERIKA_URL=http://localhost:4173/ node tests/browser.mjs # uji interaksi (butuh Chrome, jalankan preview dulu)
NUMERIKA_URL=http://localhost:4173/ node tests/calculator.mjs
NUMERIKA_URL=http://localhost:4173/ node tests/theme.mjs   # uji tema pada lebar 360, 840, 1366
```

> Skrip acuan mengambil fungsi langsung dari app.R tanpa membuka Shiny. Skrip ini tidak menulis hasil.txt atau grafik dari proyek.R.

## Program R

| File | Fungsi |
| --- | --- |
| [`proyek.R`](public/r/proyek.R) | Skrip utama: tabel beda, seluruh metode, turunan, galat, dan enam grafik. Hanya base R. Jalankan di sesi R baru karena skrip menghapus isi ruang kerja. |
| [`app.R`](public/r/app.R) | Salinan SHINY_METNUM_KELOMPOK_4.R dengan data bebas, tabel dan grafik (shiny dan plotly). |
| [`hitung.R`](public/r/hitung.R) | Potongan rumus yang dijalankan WebR di browser. |
| [`hasil.txt`](public/r/hasil.txt) | Keluaran lengkap `proyek.R`. |
| [`grafik/`](public/r/grafik) | Enam grafik PNG hasil `proyek.R`. |

## Publikasi

Proyek ini terhubung ke Vercel (preset Vite, build `npm run build`, output `dist`). Setiap push ke `main` otomatis dideploy ulang. Alternatifnya, unggah isi folder `dist` ke hosting statis mana pun.

## Struktur

```
src/            antarmuka React + TypeScript (Home, Lessons, Lab, Explore, Cinema, ...)
public/r/       program R, hasil, dan grafik yang bisa diunduh
tests/          pengujian matematika, browser, dan tema
```

## Teknologi

React 19 · TypeScript · Vite · KaTeX · GSAP · Lenis · WebR · Playwright

---

<div align="center"><sub>Dibuat oleh kelompok Statistika Undip 2026</sub></div>
