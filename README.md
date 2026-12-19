# NUMERIKA

Laboratorium interpolasi dan diferensiasi numerik, Statistika FSM Undip 2026.

## Menjalankan di laptop

Gunakan Node 22.12 atau lebih baru. Jalankan `npm ci` satu kali, kemudian `npm run dev`. Buka alamat lokal yang dicetak Vite. Progres belajar tersimpan di browser saat memilih Selesai & lanjut.

## Identitas dan publikasi

Edit [src/kelompok.json](src/kelompok.json). Urutan nama tidak menunjukkan jabatan. Jika nama berubah, perbarui juga kel_default di public/r/app.R dan KELOMPOK di public/r/proyek.R, lalu jalankan `Rscript tests/reference.R` untuk memperbarui hasil unduhan.

Gunakan `npm run build` setelah mengubah identitas. Unggah isi folder `dist` ke hosting statis, atau impor proyek sumber ke Vercel dengan preset Vite, perintah build `npm run build`, dan output `dist`. ZIP statis yang disertakan mencerminkan versi saat dikemas. Untuk memperbaruinya setelah build, jalankan `(cd dist && zip -qr ../NUMERIKA-web.zip .)`. Periksa identitas dan kode yang dapat diunduh sebelum membagikan tautan.

## Perhitungan dan pengecekan

- `npm test` memeriksa implementasi TypeScript terhadap data acuan R dan polinom uji.
- `Rscript tests/reference.R` meregenerasi data acuan, ekstrak rumus WebR, grafik dan keluaran teks. Memerlukan R, shiny, plotly dan jsonlite. Jalankan build lagi jika ada perubahan.
- `npm run preview` menyajikan hasil build. Dengan Chrome terpasang, jalankan `NUMERIKA_URL=http://localhost:4173/ node tests/browser.mjs` di terminal lain, sesuaikan dengan alamat preview.
- Grafik utama dan interaksi memakai perhitungan lokal dengan lima absis soal, h = 0,5. Ubah ordinat melalui Eksperimen dan pilih Terapkan. Data soal memulihkan nilai awal. Ilustrasi di beranda bersifat konseptual. Permukaan Lab 3D menampilkan perubahan hasil akibat perubahan satu ordinat.
- WebR dimuat lewat internet ketika tombol Jalankan R dipilih. Pengujian R memakai fungsi di public/r/hitung.R. Unduhan hasil TXT dan PNG selalu memakai data soal.
- Untuk mengganti absis, memasukkan dua titik evaluasi bebas sekaligus, atau mengunduh laporan eksperimen, buka public/r/app.R di RStudio dengan paket shiny dan plotly. Pilih Run App. Skrip public/r/proyek.R membersihkan lingkungan R saat dijalankan, jadi gunakan sesi baru.

## Tema dan tampilan

NUMERIKA dibuka dalam mode gelap kecuali Anda pernah memilih mode terang. Pilih ikon bulan atau matahari di kanan atas untuk berganti tema. Browser menyimpan pilihan di perangkat tersebut.

Untuk memeriksa kedua tema di Chrome saat server lokal berjalan, jalankan `node tests/theme.mjs`. Pengujian memeriksa tujuh halaman pada lebar 360, 840, dan 1366 piksel serta memastikan pilihan tema bertahan saat halaman dimuat ulang.
