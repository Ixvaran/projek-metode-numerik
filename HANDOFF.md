# HANDOFF · NUMERIKA

Dokumen serah terima untuk melanjutkan pengembangan (mis. dengan Codex). Baca ini dulu sebelum mengubah apa pun.

## Konteks

Tugas kuliah Metode Numerik (Statistika Undip, batas kumpul **21 Des 2026**): interpolasi dan diferensiasi numerik dengan R. Kelompok sudah punya skrip R dan app Shiny. Situs ini adalah presentasi interaktifnya: tujuh metode interpolasi (Newton Maju/Mundur, Newton Umum, Lagrange, Gauss Maju/Mundur, Stirling), turunan Newton, visualisasi 3D, dan WebR.

- Data: x = 0,1; 0,6; 1,1; 1,6; 2,1 · y = 1,1052; 1,8221; 3,0042; 4,9530; 8,1662 (h = 0,5)
- Titik evaluasi: x = 2,0 dan x = 0,5
- Soal tidak menyebut fungsi asal. eˣ hanya dipakai sebagai pembanding.

## Status saat ini

| Hal | Keadaan |
| --- | --- |
| Repo | https://github.com/Ixvaran/projek-metode-numerik (public, branch `main`) |
| Produksi | https://numerika-statistika.vercel.app (proyek Vercel `numerika`, tim `ixvaran-s-projects`) |
| Deploy | Otomatis tiap push ke `main` |
| Build dan `npm test` | Lolos |
| Tes browser | Jalankan tests/browser.mjs, tests/theme.mjs dan tests/calculator.mjs dengan server lokal aktif. |

## Stack

React 19 + TypeScript + Vite, KaTeX, WebR (dimuat dari CDN saat menekan "Hitung" atau "Jalankan R"), GSAP + ScrollTrigger, Lenis. Navigasi lewat hash (`#beranda`, `#data`, `#interpolasi`, `#diferensiasi`, `#lab`, `#kalkulator`, `#analisis`, `#tentang`), tanpa router.

## Peta kode

| File | Peran |
| --- | --- |
| `src/main.tsx` | Root, header, tema, routing hash, state bersama (`t`, `y`, mode eksperimen) |
| `src/math.ts` | Perhitungan TypeScript: beda hingga/terbagi, basis Lagrange, `terms()` untuk ketujuh metode, turunan |
| `src/results.json` | Nilai acuan dari R (dibuat `tests/reference.R`) |
| `src/Home.tsx`, `Story.tsx`, `Surface.tsx` | Beranda, cerita yang mengikuti scroll, permukaan 3D |
| `src/Lessons.tsx` | Halaman Data, Interpolasi, Diferensiasi |
| `src/Lab.tsx` | Lab 3D (sensitivitas satu ordinat) |
| `src/Explore.tsx` | Halaman Analisis, Verifikasi WebR, Tentang |
| `src/Calculator.tsx`, `src/calculation.ts`, `src/CalcChart.tsx` | Kalkulator WebR sesuai Shiny. Penghubung di tests/bridge.R. Grafik galat mencakup seluruh metode, tabel A.9 mengikuti mesin R. |
| `src/Motion.tsx` + `motion.css` | Lapisan gerak asli: parallax, spotlight, tilt kartu beranda |
| `src/Cinema.tsx` + `cinema.css` | Lapisan sinematik: Lenis, reveal GSAP, partikel, grain, magnetik, counter, judul per kata, tilt panel |
| `src/kelompok.json` | Identitas kelompok |
| `public/r/` | `proyek.R`, `app.R`, `hitung.R`, `hasil.txt`, `grafik.png`, `grafik/Grafik_1..6` |
| `tests/` | `math.mjs`, `browser.mjs`, `theme.mjs` (Chrome sistem), `reference.R` |

## Keputusan penting (jangan dibatalkan tanpa alasan)

1. **`public/r/proyek.R` adalah file revisi teman, disalin apa adanya.** Pemilik proyek menegaskan file itu tidak boleh diubah. Website yang menyesuaikan, bukan sebaliknya.
2. `public/r/app.R` adalah salinan persis app (4).R. Setelah revisi, jalankan `Rscript tests/reference.R`. Skrip ini sudah diperbaiki dan hanya menghasilkan hitung.R, src/contoh.txt dan src/results.json. Grafik dan isi perhitungan hasil.txt tetap dari proyek.R. Sampul TXT sudah disesuaikan secara manual.
3. Panel "Galat pemotongan" di Analisis hanya memuat 5 metode (tanpa Lagrange dan Newton Umum), mengikuti tabel A.9 di R. Alasan: jumlah sebagian suku Lagrange bukan polinom berderajat lebih rendah, dan Newton Umum identik dengan Newton Maju.
4. Semua efek gerak harus tetap mati pada `prefers-reduced-motion: reduce`. Efek pointer hanya untuk `(hover: hover) and (pointer: fine)`.
5. `main` di-remount tiap ganti halaman (`key={i}`). Hook di `Cinema.tsx` bergantung pada `page`, jadi pasang ulang efek saat halaman berganti.

## Yang belum selesai

- [x] Kelompok 4, Statistika B, Dr. Abdul Hoyyi, S.Si., M.Si. sudah tercantum di halaman Tentang dan hasil.txt.
- [ ] `KELOMPOK` di `public/r/proyek.R` masih placeholder "Nama Ketua .... NIM ....". Minta teman memperbaikinya, lalu salin ulang file dan regenerasi `hasil.txt` serta grafik (`Rscript proyek.R` di folder bersih, hasilnya ke `Grafik_Output/`).
- [ ] Catatan di `proyek.R` revisi (belum dibenahi, itu hak pemilik file): Grafik 4 ikut menyertakan Lagrange dan Newton Umum padahal tabel A.9 tidak; label sumbunya sebenarnya rata-rata geometrik; header menyebut nama file yang berbeda.
- [ ] Belum diuji di perangkat sungguhan: tilt, magnetik, dan efek kata pada kursor asli; tampilan HP asli; performa 60 FPS pada laptop biasa.
- [ ] Belum ada: halaman `og:image`/favicon besar untuk pratinjau tautan, sitemap.
- [ ] Gagasan lanjutan: reveal judul per baris di Lessons/Lab, efek bloom pada permukaan 3D, tombol ekspor laporan PDF/A4 sesuai ketentuan tugas (cover contoh ada di PDF penugasan).
- [ ] `NUMERIKA-web.zip` dan `NUMERIKA-source.zip` di folder lokal diabaikan git (`*.zip`) dan bisa usang. Buat ulang dari `dist` bila perlu: `(cd dist && zip -qr ../NUMERIKA-web.zip .)`.

## Cara bekerja

```bash
npm ci
npm run dev                       # pengembangan
npm run build && npm test         # wajib hijau sebelum push
npm run preview                   # port 4173
NUMERIKA_URL=http://localhost:4173/ node tests/browser.mjs
```

`tests/*.mjs` memakai Chrome sistem (`channel: "chrome"`). Chromium bawaan Playwright tidak terpasang.

Alur rilis: commit, `git push origin main`, Vercel membangun otomatis. Domain `numerika.vercel.app` sudah dimiliki akun lain, jadi jangan dicoba lagi. Alias cadangan: `numerika-ixvaran-s-projects.vercel.app`.

## Catatan gaya

- Bahasa antarmuka: Indonesia, ragam bahan ajar, kalimat pendek. Lihat `Catatan-suntingan.md` untuk pilihan kata dan ukuran yang sudah dipakai.
- Jangan menambah klaim yang tidak ada di soal. Angka yang tampil harus cocok dengan keluaran R.
- Aksesibilitas: pertahankan `aria-label`, fokus terlihat, dan kontras di kedua tema.
