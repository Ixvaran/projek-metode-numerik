# NUMERIKA

**Laboratorium interaktif untuk interpolasi dan diferensiasi numerik**<br>
Kelompok 4 · Statistika B · Universitas Diponegoro · 2026

[**Buka NUMERIKA**](https://numerika-statistika.vercel.app/) · [Kalkulator R](https://numerika-statistika.vercel.app/#kalkulator) · [Lab 3D](https://numerika-statistika.vercel.app/#lab) · [Hasil lengkap R](public/r/hasil.txt)

Mengapa tujuh metode interpolasi menghasilkan nilai akhir yang sama, tetapi pendekatannya berbeda ketika baru beberapa suku dipakai? Di NUMERIKA, Anda bisa mengikuti perubahan hasil tiap suku, menggeser titik evaluasi, lalu memeriksa hasilnya dengan R langsung di browser.

## Hasil proyek

Kelima titik data berjarak sama dengan *h* = 0,5. Angka berikut mengikuti pembulatan enam desimal dalam laporan.

| Titik evaluasi | Interpolasi P(x) | Turunan pertama P′(x) | Turunan kedua P″(x) |
| ---: | ---: | ---: | ---: |
| 2,0 | 7,391926 | 7,375077 | 7,149896 |
| 0,5 | 1,647699 | 1,659273 | 1,648376 |

[![Enam grafik hasil R mencakup kurva interpolasi, konvergensi suku pada dua titik, galat pemotongan, kurva turunan dan konvergensi turunan](public/r/grafik.png)](public/r/grafik.png)

[Perbesar gambar](public/r/grafik.png) · [Lihat enam grafik secara terpisah](public/r/grafik/)

**Mengapa hasilnya sama?** Lima titik dengan absis berbeda menentukan tepat satu polinom berderajat paling tinggi empat. Untuk data soal, Newton Maju, Newton Mundur, Newton Umum, Lagrange, Gauss Maju, Gauss Mundur, dan Stirling membentuk polinom derajat empat yang sama saat seluruh suku dipakai. Karena itu, turunan Newton Maju dan Newton Mundur juga sama hingga batas presisi komputer.

**Bagaimana membaca galat?** Soal tidak menyebutkan fungsi asal. Nilai eˣ yang dibulatkan hingga empat desimal cocok dengan data, sehingga eˣ digunakan sebagai pembanding. Galat pemotongan mengukur selisih mutlak antara hasil sebagian suku dan hasil lengkap.

- Tabel galat pemotongan A.9 membandingkan lima metode beda hingga. Newton Umum mengikuti urutan pendekatan Newton Maju pada data ini. Pada Lagrange, setiap polinom basis tetap berderajat empat meski hanya sebagian suku dijumlahkan.
- Grafik 4 merangkum ketujuh metode dengan rata-rata geometrik galat dari satu hingga empat suku. Untuk perhitungan logaritma, galat di bawah 10⁻¹⁵ dibatasi pada 10⁻¹⁵. Nilai terkecil diperoleh Newton Mundur pada x = 2,0 serta Newton Maju dan Newton Umum pada x = 0,5.

## Coba di browser

| Halaman | Percobaan |
| --- | --- |
| [Data & Polinom](https://numerika-statistika.vercel.app/#data) | Geser titik evaluasi dan amati letaknya terhadap lima titik data. |
| [Interpolasi](https://numerika-statistika.vercel.app/#interpolasi) | Pilih metode, telusuri rumus, lalu bandingkan kontribusi tiap suku. |
| [Diferensiasi](https://numerika-statistika.vercel.app/#diferensiasi) | Periksa garis singgung dan pengaruh orde beda terhadap dua turunan. |
| [Lab 3D](https://numerika-statistika.vercel.app/#lab) | Naikkan y pada x = 1,1 sebesar 0,0001. Pada x = 2,0, P″ berubah dari 7,149896 menjadi 7,152784. |
| [Kalkulator R](https://numerika-statistika.vercel.app/#kalkulator) | Masukkan 3–10 pasangan data dan 1–8 titik evaluasi. Pilih salah satu dari delapan fungsi pembanding atau tanpa pembanding, telusuri lima grafik, lalu unduh tabel sebagai TXT. |
| [Analisis](https://numerika-statistika.vercel.app/#analisis) | Pilih **Putar** untuk melihat konvergensi dan **Jalankan R** untuk membandingkan simulasi dengan WebR. |
| [Tentang](https://numerika-statistika.vercel.app/#tentang) | Lihat anggota kelompok, ringkasan hasil, program R dan grafik yang bisa diunduh. |

### Reproduksi data soal

Salin setiap baris ke kolom yang sesuai di Kalkulator R. Gunakan **titik untuk desimal** dan koma atau spasi untuk memisahkan angka.

| Kolom | Masukan |
| --- | --- |
| Nilai x | `0.1, 0.6, 1.1, 1.6, 2.1` |
| Nilai y | `1.1052, 1.8221, 3.0042, 4.9530, 8.1662` |
| Titik evaluasi | `2.0, 0.5` |

Pilih **Pakai data contoh** untuk memulihkan nilai tersebut. Pada **Kurva polinom**, geser penunjuk untuk membaca x dan y secara bersamaan. Jika jarak x tidak seragam, kalkulator memakai Newton Umum dan Lagrange. Stirling memerlukan jumlah titik ganjil dengan jarak seragam.

Data contoh tersedia tanpa menunggu WebR. Saat pertama kali menghitung ulang, browser memerlukan koneksi internet untuk memuat WebR. Perhitungan berlangsung di perangkat Anda tanpa instalasi R lokal.

## Menjalankan proyek

### Situs web

Gunakan Node.js 22.12 atau lebih baru dan npm. Dari terminal, jalankan perintah berikut.

```bash
git clone https://github.com/Ixvaran/projek-metode-numerik.git
cd projek-metode-numerik
npm ci
npm run dev
```

Buka alamat yang ditampilkan Vite, biasanya [localhost:5173](http://localhost:5173/). Situs memakai React, TypeScript, Vite, KaTeX, GSAP dan Lenis. Tema gelap aktif secara bawaan. Pilihan tema dan progres belajar disimpan di browser.

### Aplikasi Shiny dan skrip R

Jalankan perintah berikut dari akar repositori dalam sesi R. [app.R](public/r/app.R) merupakan salinan `SHINY_METNUM_KELOMPOK_4.R`. Skrip akan mencoba memasang paket `shiny` dan `plotly` jika belum tersedia.

```r
shiny::runApp("public/r/app.R")
```

Untuk menghasilkan tabel dan enam grafik tanpa membuka Shiny, jalankan [proyek.R](public/r/proyek.R) dalam proses tersendiri. Skrip ini menggunakan R dasar, membersihkan ruang kerja saat dimulai, dan menyimpan gambar ke folder `Grafik_Output/` di direktori kerja.

```bash
Rscript public/r/proyek.R
```

## Pengujian dan pemeliharaan

```bash
npm test
npm run build
npm run preview -- --host 127.0.0.1
```

`npm test` membandingkan perhitungan TypeScript dengan [nilai acuan R](src/results.json). Perintah build memeriksa tipe dan menghasilkan folder `dist/`. Vercel membangun ulang situs setiap kali ada perubahan di cabang `main`.

<details>
<summary>Uji situs dengan Playwright dan Google Chrome</summary>

Biarkan server pratinjau berjalan. Di terminal kedua, sesuaikan alamat berikut dengan keluaran Vite. Pengujian yang menjalankan WebR memerlukan akses internet.

```bash
export NUMERIKA_URL=http://127.0.0.1:4173/
node tests/browser.mjs
node tests/calculator.mjs
node tests/coordinates.mjs
node tests/theme.mjs
node tests/publication.mjs
```

Pengujian mencakup navigasi, perhitungan data khusus, koordinat grafik, tema terang dan gelap, identitas kelompok, serta kesesuaian 11 berkas unduhan dengan salinan lokal.

</details>

<details>
<summary>Perbarui hasil acuan dan unduhan setelah revisi R</summary>

Kedua perintah ini memerlukan paket R `jsonlite` dan menulis ulang berkas di repositori. Jalankan dari akar proyek, lalu periksa perubahan sebelum melakukan commit.

```bash
Rscript tests/reference.R
Rscript tests/exports.R
npm test
npm run build
```

- [reference.R](tests/reference.R) mengambil fungsi dari aplikasi Shiny dan menggabungkannya dengan [bridge.R](tests/bridge.R) untuk menghasilkan [hitung.R](public/r/hitung.R), data contoh kalkulator dan nilai acuan.
- [exports.R](tests/exports.R) menjalankan skrip proyek di direktori sementara, memeriksa identitas dan angka hasil, lalu memperbarui [hasil.txt](public/r/hasil.txt), enam grafik terpisah dan satu gambar gabungan.
- Jika susunan anggota berubah, sesuaikan [kelompok.json](src/kelompok.json) dan [proyek.R](public/r/proyek.R) sebelum membuat ulang hasil.

</details>

## Kelompok 4 · Statistika B

**Mata kuliah Metode Numerik** · Departemen Statistika, Fakultas Sains dan Matematika, Universitas Diponegoro<br>
**Dosen pengampu** Dr. Abdul Hoyyi, S.Si., M.Si.

1. Sam Alinskie
2. Nadhif Nuril Fajrin
3. Virziankha Merdeka Darwanto
4. Nabilatuz Zahra
5. Muhammad Farhan Fauzul Adzim
