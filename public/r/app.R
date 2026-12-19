################################################################################
##                                                                            ##
##   APLIKASI WEB INTERAKTIF (R SHINY + PLOTLY)  -  VERSI LENGKAP             ##
##   Tugas Proyek Metode Numerik - Departemen Statistika FSM Undip 2026       ##
##                                                                            ##
##   Isi dashboard NUMERIKA:                                                  ##
##     - Data, parameter, polinom eksplisit                                   ##
##     - Bagian A : 7 metode interpolasi (rumus, tabel beda, rincian suku)    ##
##                  + A.8 rekapitulasi & uji kesamaan                         ##
##     - Bagian B : diferensiasi numerik (B.1-B.4), rekap (B.5), orde (B.6)   ##
##     - Bagian C : analisis hasil & kesimpulan                               ##
##     - Grafik interaktif (Plotly) + laporan teks lengkap + unduh PNG/TXT    ##
##                                                                            ##
##   Cara menjalankan : buka di RStudio, klik tombol "Run App"                ##
##   Paket dibutuhkan : shiny, plotly                                         ##
##   (Jika belum ada  : install.packages(c("shiny", "plotly")))               ##
##   Simpan file ini dengan encoding UTF-8 (File > Save with Encoding).       ##
##                                                                            ##
################################################################################

library(shiny)
library(plotly)

x_default <- c(0.1, 0.6, 1.1, 1.6, 2.1)
y_default <- c(1.1052, 1.8221, 3.0042, 4.9530, 8.1662)
t_default <- c(2.0, 0.5)
kel_default <- c(
  "Virziankha Merdeka Darwanto",
  "Sam Alinskie",
  "Nadhif Nuril Fajrin",
  "Nabilatuz Zahra",
  "Muhammad Farhan Fauzul Adzim"
)

# ============================================================================ #
#  MESIN HITUNG: seluruh logika file proyek dibungkus dalam satu fungsi.       #
#  Hasilnya sebuah 'environment' berisi semua data, fungsi, dan laporan.       #
# ============================================================================ #
bangun_model <- function(x, y, titik) {

  KELOMPOK      <- rep("", 6)      # diisi dari kolom identitas di dashboard
  KELAS         <- ""
  PAKAI_UNICODE <- TRUE
  DESIMAL       <- 6
  LEBAR         <- 90

  nd <- function(v) {              # banyak desimal yang perlu ditampilkan
    for (d in 1:6) if (all(abs(v * 10^d - round(v * 10^d)) < 1e-7)) return(d)
    6
  }
  n  <- length(x)
  h  <- (x[n] - x[1]) / (n - 1)
  pc <- (n + 1) / 2
  DX <- nd(x); DT <- nd(titik); DH <- nd(h)

# ============================================================================ #
#  2. PERANTI TAMPILAN & FORMAT TABEL                                          #
# ============================================================================ #
if (PAKAI_UNICODE) {
  K <- list(h = "─", v = "│", tl = "┌", tm = "┬", tr = "┐", ml = "├", mm = "┼",
            mr = "┤", bl = "└", bm = "┴", br = "┘", H = "═", sq = "#",
            arrow = ">>", ok = "[OK]", D = "Δ", N = "∇", sigma = "Sum", dot = "*",
            sup = c("", "^2", "^3", "^4"))
} else {
  K <- list(h = "-", v = "|", tl = "+", tm = "+", tr = "+", ml = "+", mm = "+",
            mr = "+", bl = "+", bm = "+", br = "+", H = "=", sq = "#",
            arrow = ">>", ok = "[OK]", D = "D", N = "V", sigma = "Sum", dot = "*",
            sup = c("", "^2", "^3", "^4"))
}

lb <- function(simbol, k, idx) {
  sep <- if (idx < 0) "_" else ""
  if (k == 0) paste0("y", sep, idx) else paste0(simbol, K$sup[k], "y", sep, idx)
}
hd <- function(simbol, k) if (k == 0) "yi" else paste0(simbol, K$sup[k], "y")

f <- function(v, d = DESIMAL) {
  v <- ifelse(!is.na(v) & abs(v) < 0.5 * 10^(-d), 0, v)
  ifelse(is.na(v), "", formatC(v, format = "f", digits = d))
}
fe <- function(v) formatC(v, format = "e", digits = 2)

pad <- function(s, w, rata = "kanan") {
  sp <- pmax(w - nchar(s), 0)
  switch(rata,
         kanan  = paste0(strrep(" ", sp), s),
         kiri   = paste0(s, strrep(" ", sp)),
         tengah = paste0(strrep(" ", sp %/% 2), s, strrep(" ", sp - sp %/% 2)))
}

cat0     <- function(...) cat(..., "\n", sep = "")
garis    <- function(ch = K$h) cat0(strrep(ch, LEBAR))
bagian   <- function(teks) { cat("\n"); garis(K$H); cat0(pad(teks, LEBAR, "tengah")); garis(K$H) }
subjudul <- function(kode, teks) { cat("\n"); cat0(K$sq, " ", kode, "  ", toupper(teks)); garis(K$h) }
para     <- function(teks, indent = 2) {
  cat(strwrap(teks, width = LEBAR - indent, indent = indent, exdent = indent + 2), sep = "\n")
  cat("\n")
}

# Pencetak tabel berbingkai simetris -----------------------------------------
cetak_tabel <- function(m, rata = NULL, indent = 2, pemisah = NULL) {
  m <- as.matrix(m); jdl <- colnames(m); nc <- ncol(m)
  if (is.null(rata)) rata <- rep("kanan", nc)
  w   <- vapply(seq_len(nc), function(j) max(nchar(c(jdl[j], m[, j]))), 0)
  sp  <- strrep(" ", indent)
  gar <- function(l, mid, r) paste0(sp, l, paste(strrep(K$h, w + 2), collapse = mid), r)
  brs <- function(sel, ra) paste0(sp, K$v, " ",
           paste(mapply(pad, sel, w, ra, USE.NAMES = FALSE), collapse = paste0(" ", K$v, " ")),
           " ", K$v)
  cat0(gar(K$tl, K$tm, K$tr))
  cat0(brs(jdl, rep("tengah", nc)))
  cat0(gar(K$ml, K$mm, K$mr))
  for (i in seq_len(nrow(m))) {
    if (i %in% pemisah) cat0(gar(K$ml, K$mm, K$mr))
    cat0(brs(m[i, ], rata))
  }
  cat0(gar(K$bl, K$bm, K$br))
}

tandai <- function(v, aktif) {
  ifelse(v == "", "", ifelse(aktif, paste0("[", v, "]"), paste0(" ", v, " ")))
}

# Tabel beda sejajar baris (Newton Maju / Mundur) ----------------------------
tabel_baris <- function(tipe, mask, d = 4) {
  simbol <- if (tipe == "maju") K$D else K$N
  jdl <- c("i", "xi", vapply(1:n, function(k) hd(simbol, k - 1), ""))
  m <- matrix("", n, n + 2, dimnames = list(NULL, jdl))
  for (i in 1:n) {
    m[i, 1] <- as.character(i - 1)
    m[i, 2] <- f(x[i], DX)
    for (k in 1:n) {
      j <- if (tipe == "maju") i else i - (k - 1)
      if (j >= 1 && j <= n - k + 1) m[i, k + 2] <- tandai(f(D[j, k], d), mask[j, k])
    }
  }
  cetak_tabel(m, rata = c("tengah", "kanan", rep("kanan", n)))
}

# Tabel beda zig-zag (Gauss, Stirling, Beda Terbagi) -------------------------
tabel_zigzag <- function(M, idx, jdl_kol, mask, d = 4) {
  baris <- 2 * n - 1
  m <- matrix("", baris, n + 2, dimnames = list(NULL, c("i", "xi", jdl_kol)))
  for (L in 1:baris) {
    if (L %% 2 == 1) {
      i <- (L + 1) / 2
      m[L, 1] <- as.character(idx[i]); m[L, 2] <- f(x[i], DX)
    }
    for (k in 1:n) {
      j2 <- L - k + 2
      if (j2 %% 2 == 0) {
        j <- j2 / 2
        if (j >= 1 && j <= n - k + 1) m[L, k + 2] <- tandai(f(M[j, k], d), mask[j, k])
      }
    }
  }
  cetak_tabel(m, rata = c("tengah", "kanan", rep("kanan", n)))
}

# Tabel rincian suku untuk satu titik evaluasi -------------------------------
tampil_suku <- function(r, jf = "Faktor", jb = "Beda", db = 4) {
  kon <- r$faktor * r$beda
  m <- cbind(r$lab, f(r$faktor), f(r$beda, db), f(kon), f(cumsum(kon)))
  colnames(m) <- c("Suku", jf, jb, "Kontribusi", "Kumulatif")
  cetak_tabel(m, rata = c("kiri", "kanan", "kanan", "kanan", "kanan"))
}

# ============================================================================ #
#  3. TABEL BEDA HINGGA & BEDA TERBAGI                                         #
# ============================================================================ #
beda_hingga <- function(v) {
  m <- length(v); M <- matrix(NA_real_, m, m); M[, 1] <- v
  for (k in 2:m) for (j in 1:(m - k + 1)) M[j, k] <- M[j + 1, k - 1] - M[j, k - 1]
  M
}
beda_terbagi <- function(xx, v) {
  m <- length(v); M <- matrix(NA_real_, m, m); M[, 1] <- v
  for (k in 2:m) for (j in 1:(m - k + 1))
    M[j, k] <- (M[j + 1, k - 1] - M[j, k - 1]) / (xx[j + k - 1] - xx[j])
  M
}
D  <- beda_hingga(y)
DD <- beda_terbagi(x, y)

# ============================================================================ #
#  4. 7 METODE INTERPOLASI                                                     #
# ============================================================================ #
suku_maju <- function(xv) {
  s <- (xv - x[1]) / h; k <- 0:(n - 1)
  list(s = s,
       lab    = vapply(k, function(i) lb(K$D, i, 0), ""),
       faktor = vapply(k, function(i) prod(s - seq_len(i) + 1) / factorial(i), 0),
       beda   = vapply(k, function(i) D[1, i + 1], 0))
}
suku_mundur <- function(xv) {
  s <- (xv - x[n]) / h; k <- 0:(n - 1)
  list(s = s,
       lab    = vapply(k, function(i) lb(K$N, i, n - 1), ""),
       faktor = vapply(k, function(i) prod(s + seq_len(i) - 1) / factorial(i), 0),
       beda   = vapply(k, function(i) D[n - i, i + 1], 0))
}
suku_newton_umum <- function(xv) {
  k <- 0:(n - 1)
  list(s = NULL,
       lab    = vapply(k, function(i) paste0("f[", paste0("x", 0:i, collapse = ","), "]"), ""),
       faktor = vapply(k, function(i) prod(xv - x[seq_len(i)]), 0),
       beda   = DD[1, k + 1])
}
suku_lagrange <- function(xv) {
  L <- vapply(seq_len(n), function(i) prod((xv - x[-i]) / (x[i] - x[-i])), 0)
  list(s = NULL,
       lab    = paste0("L", 0:(n - 1), "(x)", K$dot, "y", 0:(n - 1)),
       faktor = L, beda = y)
}
U_MAJU   <- c(0, as.vector(rbind(1:n, -(1:n))))
U_MUNDUR <- c(0, as.vector(rbind(-(1:n), 1:n)))
suku_gauss_maju <- function(xv) {
  s <- (xv - x[pc]) / h; k <- 0:(n - 1); rel <- -(k %/% 2)
  list(s = s,
       lab    = mapply(function(i, r) lb(K$D, i, r), k, rel),
       faktor = vapply(k, function(i) prod(s - U_MAJU[seq_len(i)]) / factorial(i), 0),
       beda   = mapply(function(i, r) D[pc + r, i + 1], k, rel))
}
suku_gauss_mundur <- function(xv) {
  s <- (xv - x[pc]) / h; k <- 0:(n - 1); rel <- -ceiling(k / 2)
  list(s = s,
       lab    = mapply(function(i, r) lb(K$D, i, r), k, rel),
       faktor = vapply(k, function(i) prod(s - U_MUNDUR[seq_len(i)]) / factorial(i), 0),
       beda   = mapply(function(i, r) D[pc + r, i + 1], k, rel))
}
suku_stirling <- function(xv) {
  s <- (xv - x[pc]) / h; k <- 0:(n - 1)
  fk <- function(i) {
    if (i == 0) return(1)
    m <- i %/% 2
    if (i %% 2 == 1) s * prod(s^2 - seq_len(m)^2) / factorial(i)
    else             s^2 * prod(s^2 - seq_len(m - 1)^2) / factorial(i)
  }
  bk <- function(i) {
    if (i == 0) return(D[pc, 1])
    m <- i %/% 2
    if (i %% 2 == 1) (D[pc - (m + 1), i + 1] + D[pc - m, i + 1]) / 2 else D[pc - i / 2, i + 1]
  }
  lk <- function(i) {
    if (i == 0) return(lb(K$D, 0, 0))
    m <- i %/% 2
    if (i %% 2 == 1) paste0("(", lb(K$D, i, -(m + 1)), "+", lb(K$D, i, -m), ")/2")
    else lb(K$D, i, -i / 2)
  }
  list(s = s, lab = vapply(k, lk, ""), faktor = vapply(k, fk, 0), beda = vapply(k, bk, 0))
}

mask_kosong <- function() matrix(FALSE, n, n)
mask_maju   <- { m <- mask_kosong(); m[1, ] <- TRUE; m }
mask_mundur <- { m <- mask_kosong(); for (k in 0:(n - 1)) m[n - k, k + 1] <- TRUE; m }
mask_gm     <- { m <- mask_kosong(); for (k in 0:(n - 1)) m[pc - k %/% 2, k + 1] <- TRUE; m }
mask_gb     <- { m <- mask_kosong(); for (k in 0:(n - 1)) m[pc - ceiling(k / 2), k + 1] <- TRUE; m }
mask_st     <- { m <- mask_kosong()
  for (k in 0:(n - 1)) {
    if (k == 0) m[pc, 1] <- TRUE
    else if (k %% 2 == 0) m[pc - k / 2, k + 1] <- TRUE
    else { mm <- k %/% 2; m[pc - mm - 1, k + 1] <- TRUE; m[pc - mm, k + 1] <- TRUE }
  }; m }

# ============================================================================ #
#  5. VALIDASI POLINOM VANDERMONDE & DIFERENSIASI NUMERIK                      #
# ============================================================================ #
FUN_INTERP <- list("Newton Maju"                  = suku_maju,
                   "Newton Mundur"                = suku_mundur,
                   "Newton Umum (Beda Terbagi)"   = suku_newton_umum,
                   "Lagrange"                     = suku_lagrange,
                   "Gauss Maju"                   = suku_gauss_maju,
                   "Gauss Mundur"                 = suku_gauss_mundur,
                   "Stirling"                     = suku_stirling)
nilai_interp <- function(fn, xv) { r <- fn(xv); sum(r$faktor * r$beda) }
HASIL <- t(vapply(FUN_INTERP, function(fn) vapply(titik, function(t) nilai_interp(fn, t), 0), numeric(length(titik))))
colnames(HASIL) <- f(titik, DT)

V     <- outer(x, 0:(n - 1), "^")
koef  <- solve(V, y)
poli  <- function(t) vapply(t, function(u) sum(koef * u^(0:(n - 1))), 0)
poli1 <- function(t) vapply(t, function(u) sum((1:(n - 1)) * koef[-1] * u^(0:(n - 2))), 0)
poli2 <- function(t) vapply(t, function(u) sum((2:(n - 1)) * (1:(n - 2)) * koef[3:n] * u^(0:(n - 3))), 0)

koef1 <- function(arah, s) if (arah == "maju")
  c(1, (2 * s - 1) / 2, (3 * s^2 - 6 * s + 2) / 6, (4 * s^3 - 18 * s^2 + 22 * s - 6) / 24) else
  c(1, (2 * s + 1) / 2, (3 * s^2 + 6 * s + 2) / 6, (4 * s^3 + 18 * s^2 + 22 * s + 6) / 24)
koef2 <- function(arah, s) if (arah == "maju")
  c(1, s - 1, (6 * s^2 - 18 * s + 11) / 12) else
  c(1, s + 1, (6 * s^2 + 18 * s + 11) / 12)
beda_t <- function(arah, k) if (arah == "maju") D[1, k + 1] else D[n - k, k + 1]

hit_turunan <- function(p, arah, xv) {
  s  <- if (arah == "maju") (xv - x[1]) / h else (xv - x[n]) / h
  ks <- p:(n - 1)
  co <- if (p == 1) koef1(arah, s) else koef2(arah, s)
  bd <- vapply(ks, function(k) beda_t(arah, k), 0)
  list(s = s, ks = ks, koef = co, beda = bd, kon = co * bd,
       hasil = sum(co * bd) / h^p)
}
turunan <- function(p, arah, xv, orde = n - 1) {
  r <- hit_turunan(p, arah, xv); sum(r$kon[r$ks <= orde]) / h^p
}

# ============================================================================ #
#  6. LAPORAN TERSTRUKTUR                                                      #
# ============================================================================ #
laporan <- function() {

  garis(K$H)
  cat0(pad("TUGAS PROYEK  -  METODE NUMERIK", LEBAR, "tengah"))
  cat0(pad("Implementasi Interpolasi dan Diferensiasi Numerik Menggunakan R", LEBAR, "tengah"))
  cat0(pad(paste0("Kelas ", KELAS), LEBAR, "tengah"))
  garis(K$H)
  cat0("  Disusun oleh :")
  kel <- KELOMPOK[nzchar(trimws(KELOMPOK))]
  for (i in seq_along(kel)) cat0("    ", i, ". ", kel[i])
  cat0("  Departemen Statistika - FSM - Universitas Diponegoro - Semarang 2026")
  cat0("  Dijalankan   : ", format(Sys.time(), "%d-%m-%Y  %H:%M:%S"))

  bagian("DATA, PARAMETER, DAN POLINOM EKSPLISIT")
  m <- cbind(as.character(0:(n - 1)), f(x, DX), f(y, 4), f(exp(x), 4))
  colnames(m) <- c("i", "xi", "yi (data)", "e^xi (pembanding)")
  cetak_tabel(m, rata = c("tengah", "kanan", "kanan", "kanan"))
  cat("\n")
  cat0("  Banyak titik data (n)         : ", n)
  cat0("  Jarak antar titik (h)         : ", f(h, DH), "   (data berjarak sama)")
  cat0("  Derajat maksimal polinom interpolasi   : ", n - 1, "   (n titik  =>  polinom tunggal berderajat paling tinggi n-1)")
  cat0("  Titik evaluasi                : x = ", paste(f(titik, DT), collapse = "  dan  x = "))
  cat0("  Rentang data                  : [", f(x[1], DX), " , ", f(x[n], DX), "]  =>  ", if (all(titik >= x[1] - 1e-12 & titik <= x[n] + 1e-12)) "kedua titik di dalam rentang (interpolasi)" else "ada titik di luar rentang (ekstrapolasi, galat dapat membesar)")
  cat0("  Titik pusat (Gauss/Stirling)  : x0 = ", f(x[pc], DX))
  cat0("  Penanda [ ] pada tabel beda   : elemen beda yang masuk dalam rumus metode")
  cat("\n")
  cat0("  Persamaan Polinom Interpolasi Berderajat Maksimal 4 (hasil sistem Vandermonde):")
  cat0(sprintf("    P4(x) = %.6f + %.6f*x + %.6f*x^2 + %.6f*x^3 + %.6f*x^4",
               koef[1], koef[2], koef[3], koef[4], koef[5]))

  # ============================ BAGIAN A =================================== #
  bagian("BAGIAN A  -  INTERPOLASI NUMERIK")

  subjudul("A.1", "Interpolasi Newton Maju")
  para(paste0("Rumus : Pn(x) = y0 + s", K$dot, K$D, "y0 + s(s-1)/2!", K$dot, K$D, K$sup[2], "y0 + s(s-1)(s-2)/3!",
              K$dot, K$D, K$sup[3], "y0 + s(s-1)(s-2)(s-3)/4!", K$dot, K$D, K$sup[4],
              "y0 ,   dengan  s = (x - x0)/h  dan acuan x0 = ", f(x[1], DX)))
  cat0("  Tabel beda hingga maju (", K$D, "):")
  tabel_baris("maju", mask_maju)
  tampil_metode("maju", suku_maju, "Faktor", "Beda", 4)

  subjudul("A.2", "Interpolasi Newton Mundur")
  para(paste0("Rumus : Pn(x) = yn + s", K$dot, K$N, "yn + s(s+1)/2!", K$dot, K$N, K$sup[2], "yn + s(s+1)(s+2)/3!",
              K$dot, K$N, K$sup[3], "yn + s(s+1)(s+2)(s+3)/4!", K$dot, K$N, K$sup[4],
              "yn ,   dengan  s = (x - xn)/h  dan acuan xn = ", f(x[n], DX)))
  cat0("  Tabel beda hingga mundur (", K$N, "):")
  tabel_baris("mundur", mask_mundur)
  tampil_metode("mundur", suku_mundur, "Faktor", "Beda", 4)

  subjudul("A.3", "Interpolasi Newton Umum (Beda Terbagi)")
  para(paste0("Rumus : Pn(x) = f[x0] + f[x0,x1](x-x0) + f[x0,x1,x2](x-x0)(x-x1) + ... ",
              "+ f[x0,...,x4](x-x0)(x-x1)(x-x2)(x-x3).  Berlaku untuk jarak titik sembarang."))
  cat0("  Tabel beda terbagi (divided difference):")
  tabel_zigzag(DD, 0:(n - 1), c("f[xi]", "f[,]", "f[,,]", "f[,,,]", "f[,,,,]"), mask_maju, d = 6)
  tampil_metode("umum", suku_newton_umum, "Prod(x - xj)", "Beda terbagi", 6)

  subjudul("A.4", "Interpolasi Lagrange")
  para(paste0("Rumus : Pn(x) = Sum yi", K$dot, "Li(x) ,   Li(x) = Prod (x - xj)/(xi - xj) ,  j != i.  ",
              "Metode ini tidak memakai tabel beda; yang disusun adalah penyebut Prod(xi - xj)."))
  cat0("  Tabel penyebut Lagrange:")
  w_i <- vapply(seq_len(n), function(i) prod(x[i] - x[-i]), 0)
  m <- cbind(as.character(0:(n - 1)), f(x, DX), f(y, 4), f(w_i, 6))
  colnames(m) <- c("i", "xi", "yi", "Prod (xi - xj)")
  cetak_tabel(m, rata = c("tengah", "kanan", "kanan", "kanan"))
  tampil_metode("lagrange", suku_lagrange, "Li(x)", "yi", 4)

  subjudul("A.5", "Interpolasi Gauss Maju")
  para(paste0("Rumus : Pn(x) = y0 + s", K$dot, K$D, "y0 + s(s-1)/2!", K$dot, K$D, K$sup[2], "y_-1",
              " + (s+1)s(s-1)/3!", K$dot, K$D, K$sup[3], "y_-1",
              " + (s+1)s(s-1)(s-2)/4!", K$dot, K$D, K$sup[4], "y_-2",
              " ,   s = (x - x0)/h  dengan pusat x0 = ", f(x[pc], DX)))
  cat0("  Tabel beda pusat (zig-zag):")
  tabel_zigzag(D, -(pc - 1):(n - pc), c("yi", vapply(1:(n - 1), function(k) hd(K$D, k), "")), mask_gm)
  tampil_metode("gm", suku_gauss_maju, "Faktor", "Beda", 4)

  subjudul("A.6", "Interpolasi Gauss Mundur")
  para(paste0("Rumus : Pn(x) = y0 + s", K$dot, K$D, "y_-1", " + (s+1)s/2!", K$dot, K$D, K$sup[2], "y_-1",
              " + (s+1)s(s-1)/3!", K$dot, K$D, K$sup[3], "y_-2",
              " + (s+2)(s+1)s(s-1)/4!", K$dot, K$D, K$sup[4], "y_-2",
              " ,   s = (x - x0)/h  dengan pusat x0 = ", f(x[pc], DX)))
  cat0("  Tabel beda pusat (zig-zag):")
  tabel_zigzag(D, -(pc - 1):(n - pc), c("yi", vapply(1:(n - 1), function(k) hd(K$D, k), "")), mask_gb)
  tampil_metode("gb", suku_gauss_mundur, "Faktor", "Beda", 4)

  subjudul("A.7", "Interpolasi Stirling")
  para(paste0("Rumus : Pn(x) = y0 + s", K$dot, "(", K$D, "y_-1+", K$D, "y0)/2 + s", K$sup[2], "/2!", K$dot, K$D, K$sup[2], "y_-1",
              " + s(s", K$sup[2], "-1)/3!", K$dot, "(", K$D, K$sup[3], "y_-2+", K$D, K$sup[3], "y_-1)/2",
              " + s", K$sup[2], "(s", K$sup[2], "-1)/4!", K$dot, K$D, K$sup[4], "y_-2",
              " ,   s = (x - x0)/h  dengan pusat x0 = ", f(x[pc], DX)))
  cat0("  Tabel beda pusat (zig-zag):")
  tabel_zigzag(D, -(pc - 1):(n - pc), c("yi", vapply(1:(n - 1), function(k) hd(K$D, k), "")), mask_st)
  tampil_metode("st", suku_stirling, "Faktor", "Beda", 4)

  subjudul("A.8", "Rekapitulasi dan Uji Kesamaan Seluruh Metode")
  kontrol <- poli(titik); pembanding <- exp(titik)
  rentang <- apply(HASIL, 2, function(v) max(v) - min(v))
  gal_k   <- apply(HASIL, 1, function(v) max(abs(v - kontrol)))
  m <- rbind(cbind(rownames(HASIL), f(HASIL[, 1]), f(HASIL[, 2]), fe(gal_k)),
             c("Polinom kontrol (sistem Vandermonde)", f(kontrol[1]), f(kontrol[2]), "-"),
             c("Pembanding: e^x",  f(pembanding[1]),   f(pembanding[2]),   "-"))
  colnames(m) <- c("Metode", paste0("P(", f(titik[1], DT), ")"), paste0("P(", f(titik[2], DT), ")"), "|Selisih| vs kontrol")
  cetak_tabel(m, rata = c("kiri", "kanan", "kanan", "kanan"), pemisah = nrow(HASIL) + 1)
  cat("\n")
  cat0("  Rentang antar-metode (maks - min) :  x = ", f(titik[1], DT), " -> ", fe(rentang[1]),
       "    x = ", f(titik[2], DT), " -> ", fe(rentang[2]))
  sama <- all(rentang < 1e-9)
  cat0("  Uji kesamaan (toleransi 1e-09)    :  ",
       if (sama) paste(K$ok, "SEMUA METODE MENGHASILKAN NILAI YANG SAMA") else "ADA METODE YANG BERBEDA - periksa input")

  cat("\n  Parameter s yang dipakai tiap metode (|s| kecil = titik dekat dengan acuan):\n")
  nm_s <- c("Newton Maju", "Newton Mundur", "Gauss Maju", "Gauss Mundur", "Stirling")
  ms <- t(vapply(nm_s, function(nm) vapply(titik, function(t) FUN_INTERP[[nm]](t)$s, 0), numeric(length(titik))))
  m  <- cbind(nm_s, f(ms[, 1], 4), f(ms[, 2], 4))
  colnames(m) <- c("Metode", paste0("s  (x = ", f(titik[1], DT), ")"), paste0("s  (x = ", f(titik[2], DT), ")"))
  cetak_tabel(m, rata = c("kiri", "kanan", "kanan"))

  # ============================ BAGIAN B =================================== #
  bagian("BAGIAN B  -  DIFERENSIASI NUMERIK")
  para(paste0("Turunan diperoleh dengan menurunkan polinom Newton terhadap x, memakai dx = h",
              K$dot, "ds, sehingga  y'(x) = (1/h)", K$dot, "dP/ds  dan  y''(x) = (1/h", K$sup[2], ")", K$dot, "d", K$sup[2], "P/ds", K$sup[2],
              ".  Dihitung di x = ", paste(f(titik, DT), collapse = " dan x = "),
              " dengan seluruh beda sampai orde ", n - 1, "."))

  tampil_turunan("B.1", 1, "maju")
  tampil_turunan("B.2", 1, "mundur")
  tampil_turunan("B.3", 2, "maju")
  tampil_turunan("B.4", 2, "mundur")

  subjudul("B.5", "Rekapitulasi dan Perbandingan Newton Maju vs Newton Mundur")
  baris <- list()
  for (p in 1:2) for (xv in titik) {
    a <- turunan(p, "maju", xv); b <- turunan(p, "mundur", xv)
    kt <- if (p == 1) poli1(xv) else poli2(xv)
    baris[[length(baris) + 1]] <- c(if (p == 1) "y'(x)" else "y''(x)", f(xv, DT), f(a), f(b), fe(abs(a - b)), f(kt))
  }
  m <- do.call(rbind, baris)
  colnames(m) <- c("Turunan", "x", "Newton Maju", "Newton Mundur", "|Selisih|", "Polinom kontrol")
  cetak_tabel(m, rata = c("kiri", "tengah", "kanan", "kanan", "kanan", "kanan"), pemisah = 3)

  cat("\n  Pembanding terhadap e^x (fungsi pembanding; semua turunan e^x = e^x):\n")
  baris <- list()
  for (p in 1:2) for (xv in titik) {
    a <- turunan(p, "maju", xv)
    baris[[length(baris) + 1]] <- c(if (p == 1) "y'(x)" else "y''(x)", f(xv, DT), f(a), f(exp(xv)),
                                    fe(abs(a - exp(xv))), formatC(100 * abs(a - exp(xv)) / exp(xv), format = "f", digits = 4))
  }
  m <- do.call(rbind, baris)
  colnames(m) <- c("Turunan", "x", "Hasil numerik", "Nilai e^x", "Galat mutlak", "Galat relatif (%)")
  cetak_tabel(m, rata = c("kiri", "tengah", "kanan", "kanan", "kanan", "kanan"), pemisah = 3)

  subjudul("B.6", "Tambahan: Pengaruh Banyak Suku (Orde) pada Hasil Turunan")
  para("Bila deret dipotong lebih awal, hasil Newton Maju dan Mundur dapat berbeda. Setelah semua suku dipakai (orde 4) keduanya bertemu pada nilai yang sama.")
  for (p in 1:2) {
    cat0("  ", if (p == 1) "Turunan pertama y'(x)" else "Turunan kedua y''(x)", " :")
    ords <- p:(n - 1)
    m <- cbind(as.character(ords),
               f(vapply(ords, function(o) turunan(p, "maju",   titik[1], o), 0)),
               f(vapply(ords, function(o) turunan(p, "mundur", titik[1], o), 0)),
               f(vapply(ords, function(o) turunan(p, "maju",   titik[2], o), 0)),
               f(vapply(ords, function(o) turunan(p, "mundur", titik[2], o), 0)))
    colnames(m) <- c("Orde", paste0("Maju x=", f(titik[1], DT)), paste0("Mundur x=", f(titik[1], DT)),
                     paste0("Maju x=", f(titik[2], DT)), paste0("Mundur x=", f(titik[2], DT)))
    cetak_tabel(m, rata = c("tengah", "kanan", "kanan", "kanan", "kanan"))
    cat("\n")
  }

  # ============================ BAGIAN C =================================== #
  bagian("BAGIAN C  -  ANALISIS HASIL")
  TC <- teks_C()
  subjudul("C.1", "Perbandingan hasil interpolasi berbagai metode");           for (p in TC$C1) para(p)
  subjudul("C.2", "Apakah seluruh metode menghasilkan nilai yang sama?");        for (p in TC$C2) para(p)
  subjudul("C.3", "Turunan pertama dan kedua: Newton Maju vs Newton Mundur");    for (p in TC$C3) para(p)
  subjudul("C.4", "Kesimpulan");                                                 for (i in seq_along(TC$C4)) para(paste0(i, ". ", TC$C4[i]))

  garis(K$H)
  cat0(pad("SELESAI", LEBAR, "tengah"))
  garis(K$H)
  invisible(NULL)
}

# ---- Penampil satu metode interpolasi ---------------------------------------
tampil_metode <- function(kode, fn, jf, jb, db) {
  for (xv in titik) {
    r <- fn(xv)
    cat("\n")
    cat0("  ", K$arrow, " Titik evaluasi  x = ", f(xv, DT),
         if (!is.null(r$s)) paste0("      s = ", f(r$s, 4)) else "")
    tampil_suku(r, jf, jb, db)
    if (kode == "lagrange") cat0("    Pemeriksaan: Sum Li(x) = ", f(sum(r$faktor), 6), "  (harus 1)")
    cat0("    ", K$arrow, " P(", f(xv, DT), ") = ", f(sum(r$faktor * r$beda)))
  }
}

# ---- Penampil turunan -------------------------------------------------------
tampil_turunan <- function(kode, p, arah) {
  nm   <- paste0("Turunan ", if (p == 1) "pertama" else "kedua", " dengan Interpolasi Newton ", if (arah == "maju") "Maju" else "Mundur")
  simb <- if (arah == "maju") K$D else K$N
  idx  <- if (arah == "maju") 0 else n - 1
  subjudul(kode, nm)
  rms <- if (p == 1) {
    if (arah == "maju")
      paste0("y'(x) = (1/h)[", K$D, "y0 + (2s-1)/2", K$dot, K$D, K$sup[2], "y0 + (3s", K$sup[2], "-6s+2)/6", K$dot, K$D, K$sup[3],
             "y0 + (4s^3-18s", K$sup[2], "+22s-6)/24", K$dot, K$D, K$sup[4], "y0] ,   s = (x - x0)/h")
    else
      paste0("y'(x) = (1/h)[", K$N, "yn + (2s+1)/2", K$dot, K$N, K$sup[2], "yn + (3s", K$sup[2], "+6s+2)/6", K$dot, K$N, K$sup[3],
             "yn + (4s^3+18s", K$sup[2], "+22s+6)/24", K$dot, K$N, K$sup[4], "yn] ,   s = (x - xn)/h")
  } else {
    if (arah == "maju")
      paste0("y''(x) = (1/h", K$sup[2], ")[", K$D, K$sup[2], "y0 + (s-1)", K$dot, K$D, K$sup[3], "y0 + (6s", K$sup[2], "-18s+11)/12", K$dot,
             K$D, K$sup[4], "y0] ,   s = (x - x0)/h")
    else
      paste0("y''(x) = (1/h", K$sup[2], ")[", K$N, K$sup[2], "yn + (s+1)", K$dot, K$N, K$sup[3], "yn + (6s", K$sup[2], "+18s+11)/12", K$dot,
             K$N, K$sup[4], "yn] ,   s = (x - xn)/h")
  }
  para(paste("Rumus :", rms))

  R <- lapply(titik, function(xv) hit_turunan(p, arah, xv))
  nk <- length(R[[1]]$ks)
  jdl <- c("Suku", "Beda")
  for (t in titik) jdl <- c(jdl, paste0("Koef. (x=", f(t, DT), ")"), "Kontribusi")
  m <- matrix("", nk + 2, length(jdl), dimnames = list(NULL, jdl))
  for (i in 1:nk) {
    m[i, 1] <- lb(simb, R[[1]]$ks[i], idx)
    m[i, 2] <- f(R[[1]]$beda[i], 4)
    for (j in seq_along(titik)) {
      m[i, 1 + 2 * j] <- f(R[[j]]$koef[i]); m[i, 2 + 2 * j] <- f(R[[j]]$kon[i])
    }
  }
  m[nk + 1, 1] <- paste0(K$sigma, " kontribusi")
  m[nk + 2, 1] <- paste0("Hasil = ", K$sigma, " / h", if (p == 2) K$sup[2] else "", "  (", f(h^p, 2), ")")
  for (j in seq_along(titik)) {
    m[nk + 1, 2 + 2 * j] <- f(sum(R[[j]]$kon))
    m[nk + 2, 2 + 2 * j] <- f(R[[j]]$hasil)
  }
  cetak_tabel(m, rata = c("kiri", rep("kanan", length(jdl) - 1)), pemisah = nk + 1)
  cat("\n")
  for (j in seq_along(titik))
    cat0("    ", K$arrow, " ", if (p == 1) "y'(" else "y''(", f(titik[j], DT), ") = ", f(R[[j]]$hasil),
         "      (s = ", f(R[[j]]$s, 4), ")")
}

# ============================================================================ #
#  7. VISUALISASI MULTI-PANEL (IMPROVISASI KELOMPOK)                           #
# ============================================================================ #
buat_grafik <- function() {
  xs <- seq(x[1] - 0.05, x[n] + 0.05, length.out = 400)
  op <- par(mfrow = c(1, 3), mar = c(4.5, 4.2, 3.5, 1.2), bg = "white")
  on.exit(par(op))
  warna <- list(poli = "#1F4E79", eks = "#595959", data = "#F28E2B", eval = "#D62728")

  plot(xs, poli(xs), type = "n", xlab = "x", ylab = "y",
       main = "1. Polinom Interpolasi P4(x)", cex.main = 1.05)
  grid(col = "grey90", lty = 1)
  lines(xs, exp(xs), col = warna$eks, lty = 2, lwd = 2)
  lines(xs, poli(xs), col = warna$poli, lwd = 2.8)
  points(x, y, pch = 21, bg = warna$data, col = "white", cex = 1.9)
  points(titik, poli(titik), pch = 23, bg = warna$eval, col = "white", cex = 2.1)
  text(titik, poli(titik), labels = sprintf("P(%s)=%.4f", f(titik, DT), poli(titik)),
       pos = c(2, 3), cex = 0.78, col = warna$eval, font = 2)
  legend("topleft", bty = "n", cex = 0.8,
         legend = c("P4(x) (7 metode)", "e^x (pembanding)", "Titik data", "Titik evaluasi"),
         col = c(warna$poli, warna$eks, warna$data, warna$eval),
         lty = c(1, 2, NA, NA), lwd = c(2.8, 2, NA, NA), pch = c(NA, NA, 16, 18))

  yl <- range(poli1(xs), poli2(xs))
  plot(xs, poli1(xs), type = "n", ylim = yl, xlab = "x", ylab = "Nilai Turunan",
       main = "2. Turunan Pertama & Kedua", cex.main = 1.05)
  grid(col = "grey90", lty = 1)
  lines(xs, poli1(xs), col = "#2E7D32", lwd = 2.8)
  lines(xs, poli2(xs), col = "#8E24AA", lwd = 2.8)
  v1 <- vapply(titik, function(t) turunan(1, "maju", t), 0)
  v2 <- vapply(titik, function(t) turunan(2, "maju", t), 0)
  points(titik, v1, pch = 23, bg = warna$eval, col = "white", cex = 2.1)
  points(titik, v2, pch = 23, bg = warna$eval, col = "white", cex = 2.1)
  text(titik, v1, labels = sprintf("%.3f", v1), pos = c(2, 3), cex = 0.78, font = 2, col = "#2E7D32")
  text(titik, v2, labels = sprintf("%.3f", v2), pos = c(2, 3), cex = 0.78, font = 2, col = "#8E24AA")
  legend("topleft", bty = "n", cex = 0.8, legend = c("y'(x)", "y''(x)", "Titik evaluasi"),
         col = c("#2E7D32", "#8E24AA", warna$eval), lty = c(1, 1, NA), lwd = c(2.8, 2.8, NA),
         pch = c(NA, NA, 18))

  err <- abs(poli(xs) - exp(xs))
  plot(xs, err, type = "l", col = "#C62828", lwd = 2.5, xlab = "x", ylab = "|P4(x) - e^x|",
       main = "3. Profil Galat vs e^x", cex.main = 1.05)
  grid(col = "grey90", lty = 1)
  points(x, abs(y - exp(x)), pch = 21, bg = warna$data, col = "white", cex = 1.8)
  points(titik, abs(poli(titik) - exp(titik)), pch = 23, bg = warna$eval, col = "white", cex = 2.0)
  legend("top", bty = "n", cex = 0.8, legend = c("Kurva galat", "Galat titik data", "Titik evaluasi"),
         col = c("#C62828", warna$data, warna$eval), lty = c(1, NA, NA), lwd = c(2.5, NA, NA),
         pch = c(NA, 16, 18))
}


  # ---- Teks analisis Bagian C (dipakai laporan teks & tampilan dashboard) ----
  teks_C <- function() {
    pembanding   <- exp(titik)
    rentang <- apply(HASIL, 2, function(v) max(v) - min(v))
    sama    <- all(rentang < 1e-9)
    Pm      <- unname(colMeans(HASIL))
    t1 <- f(titik[1], DT); t2 <- f(titik[2], DT)
    dekat <- vapply(titik, function(tt) {
      if (abs(tt - x[1]) <= abs(tt - x[n]))
        paste0("x = ", f(tt, DT), " dekat ujung awal data (Newton Maju, |s| = ", f(abs(suku_maju(tt)$s), 2), ")")
      else
        paste0("x = ", f(tt, DT), " dekat ujung akhir data (Newton Mundur, |s| = ", f(abs(suku_mundur(tt)$s), 2), ")")
    }, "")
    d1 <- vapply(titik, function(tt) turunan(1, "maju", tt), 0)
    d2 <- vapply(titik, function(tt) turunan(2, "maju", tt), 0)
    sel <- c(vapply(titik, function(tt) turunan(1, "maju", tt) - turunan(1, "mundur", tt), 0),
             vapply(titik, function(tt) turunan(2, "maju", tt) - turunan(2, "mundur", tt), 0))

    C1 <- c(
      if (sama) sprintf(paste0("Ketujuh metode memberi P(%s) = %s dan P(%s) = %s. Selisih terbesar antar-metode hanya %s (x = %s) dan %s (x = %s), ",
                               "jauh di bawah ketelitian data (4 desimal). Nilai ini juga sama dengan polinom kontrol hasil penyelesaian sistem Vandermonde, ",
                               "sehingga seluruh implementasi terverifikasi dengan cara yang berbeda."),
                        t1, f(Pm[1]), t2, f(Pm[2]), fe(rentang[1]), t1, fe(rentang[2]), t2)
      else sprintf("Ketujuh metode TIDAK memberi nilai yang sama: selisih antar-metode mencapai %s (x = %s) dan %s (x = %s). Periksa kembali data masukan.",
                   fe(rentang[1]), t1, fe(rentang[2]), t2),
      sprintf("Selisih mutlak dari fungsi pembanding e^x adalah %s di x = %s dan %s di x = %s. Soal tidak menetapkan fungsi asal data.",
              fe(abs(Pm[1] - pembanding[1])), t1, fe(abs(Pm[2] - pembanding[2])), t2),
      paste0("Secara praktis, bentuk yang paling 'alami' adalah yang acuannya dekat dengan titik evaluasi: ", paste(dekat, collapse = "; "),
             ". Gauss dan Stirling berpusat di x = ", f(x[pc], DX),
             ". Perbedaan acuan hanya mengubah cara suku-suku disusun, bukan hasil akhirnya."))

    C2 <- if (sama) paste0("YA. Lima titik data menentukan secara tunggal satu polinom berderajat paling tinggi 4 (teorema keunikan polinom interpolasi). ",
                           "Newton Maju/Mundur, Beda Terbagi, Lagrange, Gauss dan Stirling hanyalah cara berbeda menuliskan polinom yang sama. ",
                           "Perbedaan yang tampak (orde ", fe(max(rentang)), ") murni galat pembulatan bilangan floating point komputer.")
          else "Terdapat selisih yang melebihi toleransi antar-metode. Periksa kembali data masukan dan rumus."

    C3 <- c(sprintf(paste0("Turunan pertama: y'(%s) = %s dan y'(%s) = %s. Turunan kedua: y''(%s) = %s dan y''(%s) = %s. ",
                           "Selisih Newton Maju dan Mundur paling besar %s, sehingga keduanya dapat dianggap identik."),
                    t1, f(d1[1]), t2, f(d1[2]), t1, f(d2[1]), t2, f(d2[2]), fe(max(abs(sel)))),
            paste0("Alasannya: dengan semua beda sampai orde 4, kedua rumus menurunkan polinom interpolasi yang sama persis, sehingga turunannya pun sama. ",
                   "Dengan sebagian suku, keduanya dapat berbeda karena memakai titik acuan yang berbeda (lihat B.6)."),
            sprintf("Selisih mutlak turunan pertama dan kedua dari e^x di x = %s sebesar %s dan %s. Di x = %s, selisihnya %s dan %s. Urutan besarnya selisih dapat berubah menurut posisi evaluasi.",
                    t1, fe(abs(d1[1]-pembanding[1])), fe(abs(d2[1]-pembanding[1])), t2, fe(abs(d1[2]-pembanding[2])), fe(abs(d2[2]-pembanding[2]))))

    C4 <- c(paste0("Ketujuh metode interpolasi menghasilkan polinom berderajat maksimal 4 yang sama; P(", t1, ") = ", f(Pm[1]), " dan P(", t2, ") = ", f(Pm[2]), "."),
            "Turunan pertama dan kedua dari Newton Maju dan Newton Mundur bernilai sama bila seluruh suku dipakai.",
            "Pemilihan metode lebih ditentukan oleh kemudahan perhitungan (posisi titik terhadap acuan, jarak titik sama/tidak) daripada ketelitian hasil.",
            "Diferensiasi dapat memperbesar dampak perubahan kecil pada data.")
    list(C1 = C1, C2 = C2, C3 = C3, C4 = C4)
  }

  environment()
}


# ============================================================================ #
#  PERANTI TAMPILAN (HTML)                                                     #
# ============================================================================ #
esc <- function(s) {
  s <- gsub("&", "&amp;", s, fixed = TRUE)
  s <- gsub("<", "&lt;",  s, fixed = TRUE)
  gsub(">", "&gt;", s, fixed = TRUE)
}
sup_ui <- function(s) {
  s <- gsub("^2", "\u00B2", s, fixed = TRUE)
  s <- gsub("^3", "\u00B3", s, fixed = TRUE)
  gsub("^4", "\u2074", s, fixed = TRUE)
}
tandai_ui <- function(v, aktif) ifelse(v == "", "", ifelse(aktif, paste0("<span class='pakai'>", v, "</span>"), v))

html_table <- function(m, rata = NULL, pemisah = NULL, tebal = NULL) {
  m <- as.matrix(m); m[is.na(m)] <- ""
  nc <- ncol(m); jdl <- colnames(m)
  if (is.null(rata)) rata <- rep("r", nc)
  cls  <- unname(c(l = "tl", r = "tr", c = "tc")[rata])
  cell <- function(v) if (startsWith(v, "<span")) v else esc(sup_ui(v))
  th   <- paste0("<th>", vapply(jdl, function(s) esc(sup_ui(s)), ""), "</th>", collapse = "")
  rows <- vapply(seq_len(nrow(m)), function(i) {
    rc <- c(if (i %in% pemisah) "sep", if (i %in% tebal) "tot")
    paste0("<tr", if (length(rc)) paste0(" class='", paste(rc, collapse = " "), "'") else "", ">",
           paste0("<td class='", cls, "'>", vapply(unname(m[i, ]), cell, ""), "</td>", collapse = ""), "</tr>")
  }, "")
  div(class = "tbl-wrap",
      HTML(paste0("<table class='tbl'><thead><tr>", th, "</tr></thead><tbody>",
                  paste(rows, collapse = ""), "</tbody></table>")))
}
para_ui  <- function(teks) tags$p(class = "para", sup_ui(teks))
rumus_ui <- function(teks) div(class = "rumus", sup_ui(teks))

# ---- Tabel beda sejajar baris (Newton Maju / Mundur) -------------------------
tbl_baris_ui <- function(M, tipe, mask, d = 4) {
  n <- M$n; x <- M$x; D <- M$D; K <- M$K; f <- M$f
  simbol <- if (tipe == "maju") K$D else K$N
  jdl <- c("i", "xi", vapply(1:n, function(k) M$hd(simbol, k - 1), ""))
  m <- matrix("", n, n + 2, dimnames = list(NULL, jdl))
  for (i in 1:n) {
    m[i, 1] <- as.character(i - 1); m[i, 2] <- f(x[i], M$DX)
    for (k in 1:n) {
      j <- if (tipe == "maju") i else i - (k - 1)
      if (j >= 1 && j <= n - k + 1) m[i, k + 2] <- tandai_ui(f(D[j, k], d), mask[j, k])
    }
  }
  html_table(m, rata = c("c", rep("r", n + 1)))
}

# ---- Tabel beda zig-zag (Gauss, Stirling, Beda Terbagi) ----------------------
zigzag_ui <- function(M, Mx, idx, jdl_kol, mask, d = 4) {
  n <- M$n; x <- M$x; f <- M$f
  baris <- 2 * n - 1
  m <- matrix("", baris, n + 2, dimnames = list(NULL, c("i", "xi", jdl_kol)))
  for (L in 1:baris) {
    if (L %% 2 == 1) { i <- (L + 1) / 2; m[L, 1] <- as.character(idx[i]); m[L, 2] <- f(x[i], M$DX) }
    for (k in 1:n) {
      j2 <- L - k + 2
      if (j2 %% 2 == 0) {
        j <- j2 / 2
        if (j >= 1 && j <= n - k + 1) m[L, k + 2] <- tandai_ui(f(Mx[j, k], d), mask[j, k])
      }
    }
  }
  html_table(m, rata = c("c", rep("r", n + 1)))
}

# ---- Rincian suku satu titik evaluasi ---------------------------------------
suku_ui <- function(M, r, jf, jb, db) {
  f <- M$f
  kon <- r$faktor * r$beda
  m <- cbind(r$lab, f(r$faktor), f(r$beda, db), f(kon), f(cumsum(kon)))
  colnames(m) <- c("Suku", jf, jb, "Kontribusi", "Kumulatif")
  html_table(m, rata = c("l", "r", "r", "r", "r"))
}

# ============================================================================ #
#  DEFINISI 7 METODE INTERPOLASI                                               #
# ============================================================================ #
dlabel <- function(M) c("yi", vapply(1:(M$n - 1), function(k) M$hd(M$K$D, k), ""))

METODE <- list(
  list(id = "maju", kode = "A.1", tab = "Newton Maju", nama = "Interpolasi Newton Maju", fn = "suku_maju",
       jf = "Faktor", jb = "Beda", db = 4,
       rumus = function(M) paste0("Pn(x) = y0 + s\u00B7\u0394y0 + s(s-1)/2!\u00B7\u0394\u00B2y0 + s(s-1)(s-2)/3!\u00B7\u0394\u00B3y0 + s(s-1)(s-2)(s-3)/4!\u00B7\u0394\u2074y0\n",
                                  "s = (x - x0)/h ,   acuan x0 = ", M$f(M$x[1], M$DX)),
       judul_tabel = "Tabel beda hingga maju (\u0394)",
       tabel = function(M) tbl_baris_ui(M, "maju", M$mask_maju)),
  list(id = "mundur", kode = "A.2", tab = "Newton Mundur", nama = "Interpolasi Newton Mundur", fn = "suku_mundur",
       jf = "Faktor", jb = "Beda", db = 4,
       rumus = function(M) paste0("Pn(x) = yn + s\u00B7\u2207yn + s(s+1)/2!\u00B7\u2207\u00B2yn + s(s+1)(s+2)/3!\u00B7\u2207\u00B3yn + s(s+1)(s+2)(s+3)/4!\u00B7\u2207\u2074yn\n",
                                  "s = (x - xn)/h ,   acuan xn = ", M$f(M$x[M$n], M$DX)),
       judul_tabel = "Tabel beda hingga mundur (\u2207)",
       tabel = function(M) tbl_baris_ui(M, "mundur", M$mask_mundur)),
  list(id = "umum", kode = "A.3", tab = "Newton Umum", nama = "Interpolasi Newton Umum (Beda Terbagi)", fn = "suku_newton_umum",
       jf = "\u03A0(x - xj)", jb = "Beda terbagi", db = 6,
       rumus = function(M) paste0("Pn(x) = f[x0] + f[x0,x1](x-x0) + f[x0,x1,x2](x-x0)(x-x1) + ... + f[x0,...,x4](x-x0)(x-x1)(x-x2)(x-x3)\n",
                                  "Berlaku untuk jarak titik sembarang."),
       judul_tabel = "Tabel beda terbagi (divided difference)",
       tabel = function(M) zigzag_ui(M, M$DD, 0:(M$n - 1), c("f[xi]", "f[,]", "f[,,]", "f[,,,]", "f[,,,,]"), M$mask_maju, d = 6)),
  list(id = "lagrange", kode = "A.4", tab = "Lagrange", nama = "Interpolasi Lagrange", fn = "suku_lagrange",
       jf = "Li(x)", jb = "yi", db = 4,
       rumus = function(M) paste0("Pn(x) = \u03A3 yi\u00B7Li(x) ,   Li(x) = \u03A0 (x - xj)/(xi - xj) ,  j \u2260 i\n",
                                  "Metode ini tidak memakai tabel beda; yang disusun adalah penyebut \u03A0(xi - xj)."),
       judul_tabel = "Tabel penyebut Lagrange",
       tabel = function(M) {
         w_i <- vapply(seq_len(M$n), function(i) prod(M$x[i] - M$x[-i]), 0)
         m <- cbind(as.character(0:(M$n - 1)), M$f(M$x, M$DX), M$f(M$y, 4), M$f(w_i, 6))
         colnames(m) <- c("i", "xi", "yi", "\u03A0 (xi - xj)")
         html_table(m, rata = c("c", "r", "r", "r"))
       }),
  list(id = "gm", kode = "A.5", tab = "Gauss Maju", nama = "Interpolasi Gauss Maju", fn = "suku_gauss_maju",
       jf = "Faktor", jb = "Beda", db = 4,
       rumus = function(M) paste0("Pn(x) = y0 + s\u00B7\u0394y0 + s(s-1)/2!\u00B7\u0394\u00B2y_-1 + (s+1)s(s-1)/3!\u00B7\u0394\u00B3y_-1 + (s+1)s(s-1)(s-2)/4!\u00B7\u0394\u2074y_-2\n",
                                  "s = (x - x0)/h ,   pusat x0 = ", M$f(M$x[M$pc], M$DX)),
       judul_tabel = "Tabel beda pusat (zig-zag)",
       tabel = function(M) zigzag_ui(M, M$D, -(M$pc - 1):(M$n - M$pc), dlabel(M), M$mask_gm)),
  list(id = "gb", kode = "A.6", tab = "Gauss Mundur", nama = "Interpolasi Gauss Mundur", fn = "suku_gauss_mundur",
       jf = "Faktor", jb = "Beda", db = 4,
       rumus = function(M) paste0("Pn(x) = y0 + s\u00B7\u0394y_-1 + (s+1)s/2!\u00B7\u0394\u00B2y_-1 + (s+1)s(s-1)/3!\u00B7\u0394\u00B3y_-2 + (s+2)(s+1)s(s-1)/4!\u00B7\u0394\u2074y_-2\n",
                                  "s = (x - x0)/h ,   pusat x0 = ", M$f(M$x[M$pc], M$DX)),
       judul_tabel = "Tabel beda pusat (zig-zag)",
       tabel = function(M) zigzag_ui(M, M$D, -(M$pc - 1):(M$n - M$pc), dlabel(M), M$mask_gb)),
  list(id = "st", kode = "A.7", tab = "Stirling", nama = "Interpolasi Stirling", fn = "suku_stirling",
       jf = "Faktor", jb = "Beda", db = 4,
       rumus = function(M) paste0("Pn(x) = y0 + s\u00B7(\u0394y_-1 + \u0394y0)/2 + s\u00B2/2!\u00B7\u0394\u00B2y_-1 + s(s\u00B2-1)/3!\u00B7(\u0394\u00B3y_-2 + \u0394\u00B3y_-1)/2 + s\u00B2(s\u00B2-1)/4!\u00B7\u0394\u2074y_-2\n",
                                  "s = (x - x0)/h ,   pusat x0 = ", M$f(M$x[M$pc], M$DX)),
       judul_tabel = "Tabel beda pusat (zig-zag)",
       tabel = function(M) zigzag_ui(M, M$D, -(M$pc - 1):(M$n - M$pc), dlabel(M), M$mask_st))
)

konten_metode <- function(M, md) {
  f <- M$f; fn <- get(md$fn, envir = M)
  tagList(
    h4(paste(md$kode, md$nama)),
    rumus_ui(md$rumus(M)),
    p(class = "cap", md$judul_tabel, if (md$id != "lagrange") " \u2014 sel berlatar kuning = elemen yang dipakai rumus"),
    md$tabel(M),
    lapply(M$titik, function(xv) {
      r <- fn(xv)
      tagList(
        div(class = "eval", HTML(paste0("&raquo; Titik evaluasi x = <b>", f(xv, M$DT), "</b>",
                                        if (!is.null(r$s)) paste0(" &nbsp;&nbsp; s = <b>", f(r$s, 4), "</b>") else ""))),
        suku_ui(M, r, md$jf, md$jb, md$db),
        if (md$id == "lagrange") div(class = "cek", paste0("Pemeriksaan: \u03A3 Li(x) = ", f(sum(r$faktor), 6), "  (harus 1)")),
        div(class = "hasil", HTML(paste0("P(", f(xv, M$DT), ") = <b>", f(sum(r$faktor * r$beda)), "</b>")))
      )
    })
  )
}

# ---- A.8 Rekapitulasi dan uji kesamaan --------------------------------------
ui_A8 <- function(M) {
  f <- M$f; fe <- M$fe; titik <- M$titik; DT <- M$DT
  HASIL <- M$HASIL
  kontrol <- M$poli(titik); pembanding <- exp(titik)
  rentang <- apply(HASIL, 2, function(v) max(v) - min(v))
  gal_k   <- apply(HASIL, 1, function(v) max(abs(v - kontrol)))
  sama    <- all(rentang < 1e-9)
  m <- rbind(cbind(rownames(HASIL), f(HASIL[, 1]), f(HASIL[, 2]), fe(gal_k)),
             c("Polinom kontrol (sistem Vandermonde)", f(kontrol[1]), f(kontrol[2]), "-"),
             c("Pembanding: e^x", f(pembanding[1]),   f(pembanding[2]),   "-"))
  colnames(m) <- c("Metode", paste0("P(", f(titik[1], DT), ")"), paste0("P(", f(titik[2], DT), ")"), "|Selisih| vs kontrol")
  nm_s <- c("Newton Maju", "Newton Mundur", "Gauss Maju", "Gauss Mundur", "Stirling")
  ms <- t(vapply(nm_s, function(nm) vapply(titik, function(tt) M$FUN_INTERP[[nm]](tt)$s, 0), numeric(length(titik))))
  m2 <- cbind(nm_s, f(ms[, 1], 4), f(ms[, 2], 4))
  colnames(m2) <- c("Metode", paste0("s  (x = ", f(titik[1], DT), ")"), paste0("s  (x = ", f(titik[2], DT), ")"))
  tagList(
    h4("A.8 Rekapitulasi dan Uji Kesamaan Seluruh Metode"),
    html_table(m, rata = c("l", "r", "r", "r"), pemisah = nrow(HASIL) + 1),
    div(class = "cek", HTML(paste0("Rentang antar-metode (maks - min): x = ", f(titik[1], DT), " &rarr; <b>", fe(rentang[1]),
                                   "</b> &nbsp;&nbsp; x = ", f(titik[2], DT), " &rarr; <b>", fe(rentang[2]), "</b>"))),
    div(class = if (sama) "status ok" else "status bad",
        if (sama) "\u2714  Uji kesamaan (toleransi 1e-09): SEMUA METODE MENGHASILKAN NILAI YANG SAMA"
        else "\u2716  Ada metode yang berbeda \u2014 periksa data masukan"),
    p(class = "cap", "Parameter s yang dipakai tiap metode (|s| kecil = titik dekat dengan acuan)"),
    html_table(m2, rata = c("l", "r", "r"))
  )
}

# ============================================================================ #
#  DIFERENSIASI NUMERIK                                                        #
# ============================================================================ #
RUMUS_TURUNAN <- list(
  "1maju"   = "y'(x) = (1/h)[\u0394y0 + (2s-1)/2\u00B7\u0394\u00B2y0 + (3s\u00B2-6s+2)/6\u00B7\u0394\u00B3y0 + (4s\u00B3-18s\u00B2+22s-6)/24\u00B7\u0394\u2074y0] ,   s = (x - x0)/h",
  "1mundur" = "y'(x) = (1/h)[\u2207yn + (2s+1)/2\u00B7\u2207\u00B2yn + (3s\u00B2+6s+2)/6\u00B7\u2207\u00B3yn + (4s\u00B3+18s\u00B2+22s+6)/24\u00B7\u2207\u2074yn] ,   s = (x - xn)/h",
  "2maju"   = "y''(x) = (1/h\u00B2)[\u0394\u00B2y0 + (s-1)\u00B7\u0394\u00B3y0 + (6s\u00B2-18s+11)/12\u00B7\u0394\u2074y0] ,   s = (x - x0)/h",
  "2mundur" = "y''(x) = (1/h\u00B2)[\u2207\u00B2yn + (s+1)\u00B7\u2207\u00B3yn + (6s\u00B2+18s+11)/12\u00B7\u2207\u2074yn] ,   s = (x - xn)/h")

ui_turunan <- function(M, kode, p, arah) {
  n <- M$n; K <- M$K; f <- M$f; titik <- M$titik; DT <- M$DT
  simb <- if (arah == "maju") K$D else K$N
  idx  <- if (arah == "maju") 0 else n - 1
  R  <- lapply(titik, function(xv) M$hit_turunan(p, arah, xv))
  nk <- length(R[[1]]$ks)
  jdl <- c("Suku", "Beda")
  for (tt in titik) jdl <- c(jdl, paste0("Koef. (x=", f(tt, DT), ")"), "Kontribusi")
  m <- matrix("", nk + 2, length(jdl), dimnames = list(NULL, jdl))
  for (i in 1:nk) {
    m[i, 1] <- M$lb(simb, R[[1]]$ks[i], idx)
    m[i, 2] <- f(R[[1]]$beda[i], 4)
    for (j in seq_along(titik)) { m[i, 1 + 2 * j] <- f(R[[j]]$koef[i]); m[i, 2 + 2 * j] <- f(R[[j]]$kon[i]) }
  }
  m[nk + 1, 1] <- "\u03A3 kontribusi"
  m[nk + 2, 1] <- paste0("Hasil = \u03A3 / h", if (p == 2) "^2" else "", "  (", f(M$h^p, 2), ")")
  for (j in seq_along(titik)) {
    m[nk + 1, 2 + 2 * j] <- f(sum(R[[j]]$kon))
    m[nk + 2, 2 + 2 * j] <- f(R[[j]]$hasil)
  }
  nm <- paste0("Turunan ", if (p == 1) "pertama" else "kedua", " dengan Interpolasi Newton ", if (arah == "maju") "Maju" else "Mundur")
  tagList(
    h4(paste(kode, nm)),
    rumus_ui(RUMUS_TURUNAN[[paste0(p, arah)]]),
    html_table(m, rata = c("l", rep("r", length(jdl) - 1)), pemisah = nk + 1, tebal = c(nk + 1, nk + 2)),
    lapply(seq_along(titik), function(j)
      div(class = "hasil", HTML(paste0(if (p == 1) "y'(" else "y''(", f(titik[j], DT), ") = <b>", f(R[[j]]$hasil),
                                       "</b> &nbsp;&nbsp; (s = ", f(R[[j]]$s, 4), ")"))))
  )
}

ui_B5 <- function(M) {
  f <- M$f; fe <- M$fe; titik <- M$titik; DT <- M$DT
  b1 <- list(); b2 <- list()
  for (p in 1:2) for (xv in titik) {
    a <- M$turunan(p, "maju", xv); b <- M$turunan(p, "mundur", xv)
    kt <- if (p == 1) M$poli1(xv) else M$poli2(xv)
    b1[[length(b1) + 1]] <- c(if (p == 1) "y'(x)" else "y''(x)", f(xv, DT), f(a), f(b), fe(abs(a - b)), f(kt))
    b2[[length(b2) + 1]] <- c(if (p == 1) "y'(x)" else "y''(x)", f(xv, DT), f(a), f(exp(xv)), fe(abs(a - exp(xv))),
                              formatC(100 * abs(a - exp(xv)) / exp(xv), format = "f", digits = 4))
  }
  m1 <- do.call(rbind, b1); colnames(m1) <- c("Turunan", "x", "Newton Maju", "Newton Mundur", "|Selisih|", "Polinom kontrol")
  m2 <- do.call(rbind, b2); colnames(m2) <- c("Turunan", "x", "Hasil numerik", "Nilai e^x", "Galat mutlak", "Galat relatif (%)")
  tagList(
    h4("B.5 Rekapitulasi dan Perbandingan Newton Maju vs Newton Mundur"),
    html_table(m1, rata = c("l", "c", "r", "r", "r", "r"), pemisah = length(titik) + 1),
    p(class = "cap", "Pembanding terhadap e^x (fungsi pembanding; semua turunan e^x = e^x)"),
    html_table(m2, rata = c("l", "c", "r", "r", "r", "r"), pemisah = length(titik) + 1)
  )
}

ui_B6 <- function(M) {
  n <- M$n; f <- M$f; titik <- M$titik; DT <- M$DT
  tagList(
    h4("B.6 Tambahan: Pengaruh Banyak Suku (Orde) pada Hasil Turunan"),
    para_ui("Bila deret dipotong lebih awal, hasil Newton Maju dan Mundur dapat berbeda. Setelah semua suku dipakai (orde 4) keduanya bertemu pada nilai yang sama."),
    lapply(1:2, function(p) {
      ords <- p:(n - 1)
      m <- cbind(as.character(ords),
                 f(vapply(ords, function(o) M$turunan(p, "maju",   titik[1], o), 0)),
                 f(vapply(ords, function(o) M$turunan(p, "mundur", titik[1], o), 0)),
                 f(vapply(ords, function(o) M$turunan(p, "maju",   titik[2], o), 0)),
                 f(vapply(ords, function(o) M$turunan(p, "mundur", titik[2], o), 0)))
      colnames(m) <- c("Orde", paste0("Maju x=", f(titik[1], DT)), paste0("Mundur x=", f(titik[1], DT)),
                       paste0("Maju x=", f(titik[2], DT)), paste0("Mundur x=", f(titik[2], DT)))
      tagList(p(class = "cap", if (p == 1) "Turunan pertama y'(x)" else "Turunan kedua y''(x)"),
              html_table(m, rata = c("c", "r", "r", "r", "r")))
    })
  )
}

BT <- list(list(id = "b1", kode = "B.1", tab = "Turunan 1 \u2013 Maju",   p = 1, arah = "maju"),
           list(id = "b2", kode = "B.2", tab = "Turunan 1 \u2013 Mundur", p = 1, arah = "mundur"),
           list(id = "b3", kode = "B.3", tab = "Turunan 2 \u2013 Maju",   p = 2, arah = "maju"),
           list(id = "b4", kode = "B.4", tab = "Turunan 2 \u2013 Mundur", p = 2, arah = "mundur"))

# ============================================================================ #
#  TAB DATA & POLINOM, TAB ANALISIS                                            #
# ============================================================================ #
ui_data <- function(M) {
  n <- M$n; f <- M$f; titik <- M$titik
  m <- cbind(as.character(0:(n - 1)), f(M$x, M$DX), f(M$y, 4), f(exp(M$x), 4))
  colnames(m) <- c("i", "xi", "yi (data)", "e^xi (pembanding)")
  dalam <- all(titik >= M$x[1] - 1e-12 & titik <= M$x[n] + 1e-12)
  prm <- rbind(c("Banyak titik data (n)", n),
               c("Jarak antar titik (h)", paste0(f(M$h, M$DH), "   (data berjarak sama)")),
               c("Derajat maksimal polinom interpolasi", paste0(n - 1, "   (n titik \u21D2 polinom tunggal berderajat paling tinggi n-1)")),
               c("Titik evaluasi", paste0("x = ", paste(f(titik, M$DT), collapse = "  dan  x = "))),
               c("Rentang data", paste0("[ ", f(M$x[1], M$DX), " , ", f(M$x[n], M$DX), " ]  \u21D2  ",
                                        if (dalam) "kedua titik di dalam rentang (interpolasi)" else "ada titik di luar rentang (ekstrapolasi, galat dapat membesar)")),
               c("Titik pusat (Gauss/Stirling)", paste0("x0 = ", f(M$x[M$pc], M$DX))))
  colnames(prm) <- c("Parameter", "Nilai")
  k <- M$koef
  mk <- matrix(f(k), nrow = 1, dimnames = list(NULL, c("a0", "a1", "a2", "a3", "a4")))
  tagList(
    h4("Data, Parameter, dan Polinom Eksplisit"),
    html_table(m, rata = c("c", "r", "r", "r")),
    p(class = "cap", "Parameter"),
    html_table(prm, rata = c("l", "l")),
    p(class = "cap", "Persamaan polinom interpolasi berderajat maksimal 4 (hasil sistem Vandermonde)"),
    rumus_ui(sprintf("P4(x) = %.6f + %.6f*x + %.6f*x^2 + %.6f*x^3 + %.6f*x^4", k[1], k[2], k[3], k[4], k[5])),
    html_table(mk, rata = rep("r", 5)),
    p(class = "cap", "Catatan: sel berlatar kuning pada tabel beda = elemen beda yang masuk dalam rumus metode terkait.")
  )
}

ui_C <- function(M) {
  TC <- M$teks_C()
  tagList(
    h3("BAGIAN C \u2013 ANALISIS HASIL"),
    h4("C.1 Perbandingan hasil interpolasi berbagai metode"),   lapply(TC$C1, para_ui),
    h4("C.2 Apakah seluruh metode menghasilkan nilai yang sama?"), lapply(TC$C2, para_ui),
    h4("C.3 Turunan pertama dan kedua: Newton Maju vs Newton Mundur"), lapply(TC$C3, para_ui),
    h4("C.4 Kesimpulan"), tags$ol(lapply(TC$C4, function(z) tags$li(sup_ui(z))))
  )
}

# ============================================================================ #
#  GAYA TAMPILAN                                                               #
# ============================================================================ #
CSS <- "
body { background:#f4f6f9; font-family:'Segoe UI',sans-serif; }
.header-banner { background:linear-gradient(135deg,#1F4E79,#2E75B6); color:white; padding:20px 25px;
                 border-radius:8px; margin-bottom:20px; box-shadow:0 4px 10px rgba(0,0,0,.1); }
.header-banner h3 { margin-top:0; } .header-banner p { margin:2px 0; opacity:.92; }
.header-banner ol { margin:6px 0 0 0; padding-left:20px; opacity:.95; font-size:13px; }
.card-box { background:white; padding:18px; border-radius:8px; margin-bottom:18px; box-shadow:0 2px 6px rgba(0,0,0,.06); }
.well { background:transparent; border:none; box-shadow:none; padding:0; }
.tbl-wrap { overflow-x:auto; margin:6px 0 12px; }
table.tbl { border-collapse:collapse; font-size:13px; background:white; }
table.tbl th { background:#1F4E79; color:white; padding:6px 12px; text-align:center; font-weight:600; white-space:nowrap; }
table.tbl td { padding:5px 12px; border-bottom:1px solid #e3e8ef; font-family:Consolas,'DejaVu Sans Mono',monospace; white-space:nowrap; }
table.tbl td.tl { text-align:left; } table.tbl td.tr { text-align:right; } table.tbl td.tc { text-align:center; }
table.tbl tr.sep td { border-top:2px solid #1F4E79; }
table.tbl tr.tot td { font-weight:700; background:#EEF4FA; }
span.pakai { background:#FFF0B3; border:1px solid #E6B800; border-radius:3px; padding:1px 5px; font-weight:700; }
.rumus { background:#F1F5FA; border-left:4px solid #2E75B6; padding:9px 14px; margin:8px 0 12px; border-radius:4px;
         font-family:Consolas,'DejaVu Sans Mono',monospace; font-size:13px; white-space:pre-wrap; }
.cap { color:#44546A; font-weight:600; margin:12px 0 2px; }
.eval { margin-top:16px; font-weight:600; color:#1F4E79; }
.hasil { background:#E8F3EA; border-left:4px solid #2E7D32; padding:6px 14px; margin:4px 0 8px; border-radius:4px; font-size:15px; }
.cek { color:#44546A; font-size:13px; margin:4px 0; }
.status { padding:9px 14px; border-radius:5px; font-weight:700; margin:10px 0; }
.status.ok { background:#E8F3EA; color:#1B5E20; } .status.bad { background:#FDECEA; color:#B71C1C; }
.para { text-align:justify; line-height:1.55; }
.nav-pills > li > a { padding:6px 12px; }
pre.shiny-text-output { font-size:12px; font-family:'DejaVu Sans Mono',Consolas,'Courier New',monospace; line-height:1.25; overflow-x:auto; white-space:pre; }
"

# ============================================================================ #
#  ANTARMUKA PENGGUNA (UI)                                                     #
# ============================================================================ #
ui <- fluidPage(
  tags$head(tags$style(HTML(CSS))),
  uiOutput("ui_header"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      div(class = "card-box",
          h4(strong("1. Titik Evaluasi")),
          fluidRow(column(6, numericInput("t1", "x pertama:", t_default[1], step = 0.1)),
                   column(6, numericInput("t2", "x kedua:",   t_default[2], step = 0.1))),
          helpText("Default sesuai soal: x = 2.0 dan x = 0.5."),
          hr(),
          h4(strong("2. Data Input (5 Titik)")),
          textInput("in_x", "Vektor x (pisah koma):", value = paste(x_default, collapse = ", ")),
          textInput("in_y", "Vektor y (pisah koma):", value = paste(y_default, collapse = ", ")),
          actionButton("btn_reset", "Kembalikan data soal", class = "btn-default btn-sm"),
          helpText("Harus tepat 5 titik, x terurut naik dan berjarak sama (syarat metode beda hingga)."),
          hr(),
          h4(strong("3. Identitas Kelompok")),
          textAreaInput("in_kelompok", NULL, value = paste(kel_default, collapse = "\n"), rows = 6, width = "100%"),
          textInput("in_kelas", "Kelas:", value = "A/B/C/D/E"),
          hr(),
          h4(strong("4. Persamaan Polinom")),
          verbatimTextOutput("teks_polinom"),
          hr(),
          h4(strong("5. Unduh")),
          downloadButton("dl_png", "Grafik (.png)", class = "btn-sm"),
          downloadButton("dl_txt", "Laporan (.txt)", class = "btn-sm")
      )
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        type = "tabs",
        tabPanel("Data & Polinom", br(), div(class = "card-box", uiOutput("ui_data"))),
        tabPanel("A. Interpolasi", br(),
                 div(class = "card-box",
                     do.call(tabsetPanel, c(list(type = "pills"),
                       lapply(METODE, function(md) tabPanel(paste(md$kode, md$tab), br(), uiOutput(paste0("ui_", md$id)))),
                       list(tabPanel("A.8 Rekap & Uji", br(), uiOutput("ui_A8"))))))),
        tabPanel("B. Diferensiasi", br(),
                 div(class = "card-box",
                     para_ui(paste0("Turunan diperoleh dengan menurunkan polinom Newton terhadap x, memakai dx = h\u00B7ds, sehingga y'(x) = (1/h)\u00B7dP/ds ",
                                    "dan y''(x) = (1/h\u00B2)\u00B7d\u00B2P/ds\u00B2. Dihitung di kedua titik evaluasi dengan seluruh beda sampai orde 4.")),
                     do.call(tabsetPanel, c(list(type = "pills"),
                       lapply(BT, function(b) tabPanel(paste(b$kode, b$tab), br(), uiOutput(paste0("ui_", b$id)))),
                       list(tabPanel("B.5 Rekap", br(), uiOutput("ui_B5")),
                            tabPanel("B.6 Pengaruh Orde", br(), uiOutput("ui_B6"))))))),
        tabPanel("C. Analisis & Kesimpulan", br(), div(class = "card-box", uiOutput("ui_C"))),
        tabPanel("Grafik Interaktif", br(),
                 div(class = "card-box",
                     sliderInput("x_eval", "Geser titik x untuk melihat nilai di kurva:", min = 0.1, max = 2.1, value = 2.0, step = 0.01, width = "100%"),
                     actionButton("btn_x1", "Ke titik evaluasi pertama", class = "btn-primary btn-sm"),
                     actionButton("btn_x2", "Ke titik evaluasi kedua",   class = "btn-info btn-sm"),
                     uiOutput("ui_slider_info")),
                 div(class = "card-box",
                     h4(strong("Kurva Polinom Interpolasi P4(x) vs Pembanding e^x")),
                     p("Arahkan kursor ke titik/kurva untuk melihat nilai presisi; gunakan ikon di pojok grafik untuk zoom/pan."),
                     plotlyOutput("plot_interp", height = "420px")),
                 div(class = "card-box",
                     h4(strong("Kurva Turunan Pertama y'(x) dan Turunan Kedua y''(x)")),
                     plotlyOutput("plot_turunan", height = "380px")),
                 div(class = "card-box",
                     h4(strong("Profil Galat Absolut |P4(x) - e^x| Sepanjang Rentang Data")),
                     plotlyOutput("plot_galat", height = "380px"))),
        tabPanel("Laporan Teks Lengkap", br(),
                 div(class = "card-box",
                     p("Isi laporan ini sama dengan keluaran file proyek di konsol R."),
                     verbatimTextOutput("txt_laporan")))
      )
    )
  )
)

# ============================================================================ #
#  LOGIKA SERVER                                                               #
# ============================================================================ #
server <- function(input, output, session) {

  # ---- masukan -----------------------------------------------------------------
  data_input <- reactive({
    xv <- suppressWarnings(as.numeric(trimws(strsplit(input$in_x, "[,;]")[[1]])))
    yv <- suppressWarnings(as.numeric(trimws(strsplit(input$in_y, "[,;]")[[1]])))
    validate(need(length(xv) == 5 && length(yv) == 5 && all(is.finite(xv)) && all(is.finite(yv)),
                  "Pastikan vektor x dan y masing-masing berisi tepat 5 angka valid yang dipisahkan koma."))
    validate(need(all(diff(xv) > 0), "Nilai x harus terurut naik."),
             need(max(abs(diff(xv) - (xv[5] - xv[1]) / 4)) < 1e-9,
                  "Titik x harus berjarak sama (syarat Newton Maju/Mundur, Gauss, dan Stirling)."))
    list(x = xv, y = yv)
  })
  titik_input <- reactive({
    ok <- function(v) !is.null(v) && length(v) == 1 && !is.na(v) && is.finite(v)
    validate(need(ok(input$t1) && ok(input$t2), "Isi kedua titik evaluasi dengan angka."))
    c(input$t1, input$t2)
  })
  model <- reactive(bangun_model(data_input()$x, data_input()$y, titik_input()))

  teks_laporan <- reactive({
    M <- model()
    kel <- strsplit(if (is.null(input$in_kelompok)) "" else input$in_kelompok, "\n")[[1]]
    assign("KELOMPOK", kel, envir = M)
    assign("KELAS", if (is.null(input$in_kelas)) "" else input$in_kelas, envir = M)
    capture.output(M$laporan())
  })

  # ---- tombol & penyesuaian slider -----------------------------------------------
  observeEvent(input$btn_x1, updateSliderInput(session, "x_eval", value = titik_input()[1]))
  observeEvent(input$btn_x2, updateSliderInput(session, "x_eval", value = titik_input()[2]))
  observeEvent(input$btn_reset, {
    updateTextInput(session, "in_x", value = paste(x_default, collapse = ", "))
    updateTextInput(session, "in_y", value = paste(y_default, collapse = ", "))
    updateNumericInput(session, "t1", value = t_default[1])
    updateNumericInput(session, "t2", value = t_default[2])
  })
  observe({
    d <- tryCatch(data_input(), error = function(e) NULL)
    if (is.null(d)) return()
    t1 <- isolate(input$t1)
    v  <- if (!is.null(t1) && !is.na(t1) && t1 >= min(d$x) && t1 <= max(d$x)) t1 else mean(range(d$x))
    updateSliderInput(session, "x_eval", min = min(d$x), max = max(d$x), value = v)
  })

  # ---- header & polinom ------------------------------------------------------------
  output$ui_header <- renderUI({
    kel <- trimws(strsplit(if (is.null(input$in_kelompok)) "" else input$in_kelompok, "\n")[[1]]); kel <- kel[nzchar(kel)]
    div(class = "header-banner",
        h3(strong("Dashboard Interaktif: Interpolasi & Diferensiasi Numerik")),
        p("Tugas Proyek Metode Numerik | Departemen Statistika - FSM - Universitas Diponegoro 2026"),
        if (!is.null(input$in_kelas) && nzchar(trimws(input$in_kelas))) p(strong(paste("Kelas", input$in_kelas))),
        if (length(kel)) tags$ol(lapply(kel, tags$li)))
  })
  output$teks_polinom <- renderText({
    k <- model()$koef
    sprintf("P4(x) =\n  %.4f\n+ %.4f*x\n+ %.4f*x^2\n+ %.4f*x^3\n+ %.4f*x^4", k[1], k[2], k[3], k[4], k[5])
  })

  # ---- tab-tab isi -----------------------------------------------------------------
  output$ui_data <- renderUI(ui_data(model()))
  output$ui_A8   <- renderUI(ui_A8(model()))
  output$ui_B5   <- renderUI(ui_B5(model()))
  output$ui_B6   <- renderUI(ui_B6(model()))
  output$ui_C    <- renderUI(ui_C(model()))
  lapply(METODE, function(md) output[[paste0("ui_", md$id)]] <- renderUI(konten_metode(model(), md)))
  lapply(BT,     function(b)  output[[paste0("ui_", b$id)]]  <- renderUI(ui_turunan(model(), b$kode, b$p, b$arah)))
  output$txt_laporan <- renderText(paste(teks_laporan(), collapse = "\n"))

  # ---- grafik interaktif -----------------------------------------------------------
  xs_of <- function(M) seq(min(M$x), max(M$x), length.out = 300)

  output$ui_slider_info <- renderUI({
    M <- model(); req(input$x_eval); xe <- input$x_eval; f <- M$f
    m <- cbind(f(xe, 2), f(M$poli(xe)), f(exp(xe)), M$fe(abs(M$poli(xe) - exp(xe))),
               f(M$turunan(1, "maju", xe)), f(M$turunan(2, "maju", xe)))
    colnames(m) <- c("x", "P4(x)", "e^x", "|P4 - e^x|", "y'(x)", "y''(x)")
    html_table(m, rata = rep("r", 6))
  })

  output$plot_interp <- renderPlotly({
    M <- model(); req(input$x_eval); xe <- input$x_eval; xs <- xs_of(M)
    plot_ly() %>%
      add_lines(x = xs, y = exp(xs), name = "Pembanding e^x", line = list(color = "#7F8C8D", dash = "dash", width = 2)) %>%
      add_lines(x = xs, y = M$poli(xs), name = "Polinom Interpolasi P4(x)", line = list(color = "#1F4E79", width = 3)) %>%
      add_markers(x = M$x, y = M$y, name = "Titik Data (xi, yi)",
                  marker = list(color = "#F28E2B", size = 10, line = list(color = "white", width = 1.5))) %>%
      add_markers(x = M$titik, y = M$poli(M$titik), name = "Titik Evaluasi",
                  marker = list(color = "#D62728", size = 13, symbol = "diamond"),
                  text = sprintf("P(%s) = %.6f", M$f(M$titik, M$DT), M$poli(M$titik)), hoverinfo = "text") %>%
      add_markers(x = xe, y = M$poli(xe), name = sprintf("Titik slider (x = %.2f)", xe),
                  marker = list(color = "#00897B", size = 11, symbol = "circle-open", line = list(width = 3))) %>%
      layout(xaxis = list(title = "Nilai x"), yaxis = list(title = "Nilai y / P4(x)"),
             hovermode = "x unified", legend = list(x = 0.02, y = 0.98))
  })

  output$plot_turunan <- renderPlotly({
    M <- model(); req(input$x_eval); xe <- input$x_eval; xs <- xs_of(M)
    v1 <- vapply(M$titik, function(t0) M$turunan(1, "maju", t0), 0)
    v2 <- vapply(M$titik, function(t0) M$turunan(2, "maju", t0), 0)
    plot_ly() %>%
      add_lines(x = xs, y = M$poli1(xs), name = "Turunan Pertama y'(x)", line = list(color = "#2E7D32", width = 3)) %>%
      add_lines(x = xs, y = M$poli2(xs), name = "Turunan Kedua y''(x)",   line = list(color = "#8E24AA", width = 3)) %>%
      add_markers(x = M$titik, y = v1, name = "y' di titik evaluasi",
                  marker = list(color = "#D62728", size = 12, symbol = "diamond")) %>%
      add_markers(x = M$titik, y = v2, name = "y'' di titik evaluasi",
                  marker = list(color = "#D62728", size = 12, symbol = "diamond-open", line = list(width = 3))) %>%
      add_markers(x = c(xe, xe), y = c(M$poli1(xe), M$poli2(xe)), name = sprintf("Titik slider (x = %.2f)", xe),
                  marker = list(color = "#00897B", size = 11, symbol = "circle-open", line = list(width = 3))) %>%
      layout(xaxis = list(title = "Nilai x"), yaxis = list(title = "Nilai Turunan"),
             hovermode = "x unified", legend = list(x = 0.02, y = 0.98))
  })

  output$plot_galat <- renderPlotly({
    M <- model(); req(input$x_eval); xe <- input$x_eval; xs <- xs_of(M)
    plot_ly() %>%
      add_lines(x = xs, y = abs(M$poli(xs) - exp(xs)), name = "|P4(x) - e^x|",
                line = list(color = "#C62828", width = 2.5), fill = "tozeroy", fillcolor = "rgba(198,40,40,0.1)") %>%
      add_markers(x = M$x, y = abs(M$y - exp(M$x)), name = "Galat titik data",
                  marker = list(color = "#F28E2B", size = 10, line = list(color = "white", width = 1.5))) %>%
      add_markers(x = M$titik, y = abs(M$poli(M$titik) - exp(M$titik)), name = "Titik evaluasi",
                  marker = list(color = "#1F4E79", size = 12, symbol = "diamond")) %>%
      add_markers(x = xe, y = abs(M$poli(xe) - exp(xe)), name = sprintf("Titik slider (x = %.2f)", xe),
                  marker = list(color = "#00897B", size = 11, symbol = "circle-open", line = list(width = 3))) %>%
      layout(xaxis = list(title = "Nilai x"), yaxis = list(title = "Galat Absolut"), hovermode = "x unified")
  })

  # ---- unduhan -----------------------------------------------------------------------
  output$dl_png <- downloadHandler(
    filename = function() "Grafik_Proyek_Metode_Numerik.png",
    content  = function(file) {
      M <- model()
      png(file, width = 2400, height = 900, res = 220)
      on.exit(dev.off(), add = TRUE)
      M$buat_grafik()
    })
  output$dl_txt <- downloadHandler(
    filename = function() "Output_Proyek_Metode_Numerik.txt",
    content  = function(file) {
      con <- file(file, open = "w", encoding = "UTF-8")
      on.exit(close(con), add = TRUE)
      writeLines(teks_laporan(), con)
    })
}

shinyApp(ui = ui, server = server)
