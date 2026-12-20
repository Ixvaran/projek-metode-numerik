################################################################################
##                                                                            ##
##   TUGAS PROYEK METODE NUMERIK                                              ##
##   Implementasi Interpolasi dan Diferensiasi Numerik Menggunakan R          ##
##   Departemen Statistika - FSM - Universitas Diponegoro - 2026              ##
##                                                                            ##
##   Cara menjalankan : buka file ini di RStudio, lalu tekan Ctrl+Shift+S     ##
##                      (Source) atau jalankan  source("proyek.R")
##   Paket tambahan   : TIDAK ADA (hanya R dasar / base R)                    ##
##                                                                            ##
################################################################################

rm(list = ls())

# ============================================================================ #
#  0. PENGATURAN  (silakan ubah bagian ini sesuai data kelompok Anda)          #
# ============================================================================ #
KELOMPOK <- c("Sam Alinskie",
              "Nadhif Nuril Fajrin",
              "Virziankha Merdeka Darwanto",
              "Nabilatuz Zahra",
              "Muhammad Farhan Fauzul Adzim")
KELAS <- "B"
DOSEN <- "Dr. Abdul Hoyyi, S.Si., M.Si."
PAKAI_UNICODE  <- TRUE             # TRUE = garis tabel menyambung mulus tanpa celah
DESIMAL        <- 6                # jumlah desimal hasil perhitungan
LEBAR          <- 90               # lebar bingkai tabel & garis laporan
GRAFIK_JENDELA_BARU <- TRUE        # TRUE = grafik tampil di jendela terpisah yang lebar
                                   # FALSE = grafik tampil di panel Plots RStudio

# ============================================================================ #
#  1. DATA & VALIDASI AWAL                                                     #
# ============================================================================ #
x     <- c(0.1, 0.6, 1.1, 1.6, 2.1)
y     <- c(1.1052, 1.8221, 3.0042, 4.9530, 8.1662)
titik <- c(2.0, 0.5)                       # titik yang dievaluasi

n  <- length(x)
h  <- (x[n] - x[1]) / (n - 1)              # jarak antar titik (data berjarak sama)
pc <- (n + 1) / 2                          # indeks titik pusat (untuk Gauss & Stirling)

stopifnot("Program disusun untuk 5 titik data sesuai soal" = n == 5,
          "Panjang x dan y harus sama"                    = length(y) == n,
          "Titik x harus berjarak sama"                   = max(abs(diff(x) - h)) < 1e-9)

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
    m[i, 2] <- f(x[i], 1)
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
      m[L, 1] <- as.character(idx[i]); m[L, 2] <- f(x[i], 1)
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
#  5. REKAP NILAI INTERPOLASI & DIFERENSIASI NUMERIK                           #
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
colnames(HASIL) <- f(titik, 1)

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
#  6. FUNGSI PENAMPIL TABEL HASIL                                              #
# ============================================================================ #

# ---- Penampil satu metode interpolasi ---------------------------------------
tampil_metode <- function(kode, fn, jf, jb, db) {
  for (xv in titik) {
    r <- fn(xv)
    cat("\n")
    cat0("  ", K$arrow, " Titik evaluasi  x = ", f(xv, 1),
         if (!is.null(r$s)) paste0("      p = ", f(r$s, 4)) else "")
    tampil_suku(r, jf, jb, db)
    cat0("    ", K$arrow, " P(", f(xv, 1), ") = ", f(sum(r$faktor * r$beda)))
  }
}

# ---- Rumus Lagrange berbentuk pecahan (seperti tulisan dosen) ---------------
cetak_pecahan <- function(num, den, belakang, judul = "") {
  w   <- max(nchar(num), nchar(den))
  ind <- strrep(" ", 12)
  cat0(ind, pad(num, w, "tengah"))
  cat0(pad(judul, 12, "kiri"), strrep(K$h, w), " ", belakang)
  cat0(ind, pad(den, w, "tengah"))
}

# ---- Penampil Lagrange: pembilang, penyebut, Li(x), lalu dijumlahkan -------
tampil_lagrange <- function() {
  for (xv in titik) {
    if (xv != titik[1]) cat("\n")
    cat0("  ", K$arrow, " Titik evaluasi  x = ", f(xv, 1))
    idx  <- seq_len(n)
    pemb <- vapply(idx, function(i) prod(xv - x[-i]), 0)
    peny <- vapply(idx, function(i) prod(x[i] - x[-i]), 0)
    L    <- pemb / peny
    kon  <- L * y
    m <- cbind(as.character(idx - 1), f(pemb), f(peny), f(L), f(y, 4), f(kon))
    colnames(m) <- c("i", "Hasil kali (x-xj)", "Hasil kali (xi-xj)", "Li(x)", "yi", "Li(x)*yi")
    cetak_tabel(m, rata = c("tengah", rep("kanan", 5)))
    cat0("    Pemeriksaan: Sum Li(x) = ", f(sum(L), 6), "  (harus 1)")
    cat0("    ", K$arrow, " P(", f(xv, 1), ") = ", f(sum(kon)))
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
      paste0("y'(x) = (1/h)[", K$D, "y0 + (2u-1)/2", K$dot, K$D, K$sup[2], "y0 + (3u", K$sup[2], "-6u+2)/6", K$dot, K$D, K$sup[3],
             "y0 + (4u^3-18u", K$sup[2], "+22u-6)/24", K$dot, K$D, K$sup[4], "y0] ,   u = (x-x0)/h")
    else
      paste0("y'(x) = (1/h)[", K$N, "yn + (2u+1)/2", K$dot, K$N, K$sup[2], "yn + (3u", K$sup[2], "+6u+2)/6", K$dot, K$N, K$sup[3],
             "yn + (4u^3+18u", K$sup[2], "+22u+6)/24", K$dot, K$N, K$sup[4], "yn] ,   u = (x-xn)/h")
  } else {
    if (arah == "maju")
      paste0("y''(x) = (1/h", K$sup[2], ")[", K$D, K$sup[2], "y0 + (u-1)", K$dot, K$D, K$sup[3], "y0 + (6u", K$sup[2], "-18u+11)/12", K$dot,
             K$D, K$sup[4], "y0] ,   u = (x-x0)/h")
    else
      paste0("y''(x) = (1/h", K$sup[2], ")[", K$N, K$sup[2], "yn + (u+1)", K$dot, K$N, K$sup[3], "yn + (6u", K$sup[2], "+18u+11)/12", K$dot,
             K$N, K$sup[4], "yn] ,   u = (x-xn)/h")
  }
  para(paste("Rumus :", rms))

  R <- lapply(titik, function(xv) hit_turunan(p, arah, xv))
  nk <- length(R[[1]]$ks)
  jdl <- c("Suku", "Beda")
  for (t in titik) jdl <- c(jdl, paste0("Koef. (x=", f(t, 1), ")"), "Kontribusi")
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
    cat0("    ", K$arrow, " ", if (p == 1) "y'(" else "y''(", f(titik[j], 1), ") = ", f(R[[j]]$hasil))
}

# ---- Galat pemotongan: bila hanya k suku pertama yang dipakai -----------------
MET_ORDE <- list("Newton Maju" = suku_maju, "Newton Mundur" = suku_mundur, "Gauss Maju" = suku_gauss_maju,
                 "Gauss Mundur" = suku_gauss_mundur, "Stirling" = suku_stirling)
galat_pemotongan <- function(xv) {
  g <- t(sapply(MET_ORDE, function(fn) {
    r <- fn(xv); kum <- cumsum(r$faktor * r$beda)
    abs(kum[1:(n - 1)] - kum[n])
  }))
  colnames(g) <- 1:(n - 1)
  g
}

# ============================================================================ #
#  7. GRAFIK (6 PANEL)                                                         #
# ============================================================================ #
poli  <- function(t) vapply(t, function(u) sum(DD[1, ] * cumprod(c(1, u - x[-n]))), 0)   # bentuk Newton umum
poli1 <- function(t) vapply(t, function(u) turunan(1, "maju", u), 0)
poli2 <- function(t) vapply(t, function(u) turunan(2, "maju", u), 0)

# ---- Daftar 7 metode & galat pemotongan KHUSUS grafik (tidak memengaruhi tabel console)
MET_GRAFIK <- list("Newton Maju" = suku_maju, "Newton Mundur" = suku_mundur, "Newton Umum" = suku_newton_umum,
                   "Lagrange" = suku_lagrange, "Gauss Maju" = suku_gauss_maju, "Gauss Mundur" = suku_gauss_mundur,
                   "Stirling" = suku_stirling)
galat_grafik <- function(xv) {
  g <- t(sapply(MET_GRAFIK, function(fn) {
    r <- fn(xv); kum <- cumsum(r$faktor * r$beda)
    abs(kum[1:(n - 1)] - kum[n])
  }))
  colnames(g) <- 1:(n - 1)
  g
}

buat_grafik <- function(panel = 1:6) {      # panel = nomor grafik (1-6); default: semua dalam satu jendela
  ada <- function(i) i %in% panel
  z   <- if (length(panel) == 6) 1 else 1.4  # grafik tunggal: huruf & label diperbesar
  xs  <- seq(x[1] - 0.05, x[n] + 0.05, length.out = 400)
  op  <- par(mfrow = if (length(panel) == 6) c(2, 3) else c(1, 1), mar = c(4.2, if (length(panel) == 6) 4.2 else 5.4, 3.2, 1), mgp = c(2.4, 0.7, 0), bg = "white")
  on.exit(par(op))
  wr     <- c("#1F4E79", "#2E7D32", "#8E24AA", "#EF6C00", "#C62828")
  wr7    <- c(wr, "#00838F", "#6D4C41")      # warna untuk 7 metode
  pch7   <- c(15, 16, 17, 18, 19, 1, 2)       # simbol untuk 7 metode
  merah  <- "#D62728"
  oranye <- "#F28E2B"

  # 1. Kurva polinom interpolasi ------------------------------------------------
  if (ada(1)) {
  plot(xs, poli(xs), type = "n", xlab = "x", ylab = "y", main = "1. Kurva Polinom Interpolasi")
  grid(col = "grey90", lty = 1)
  lines(xs, exp(xs), col = "#7F7F7F", lty = 2, lwd = 2)
  lines(xs, poli(xs), col = wr[1], lwd = 3)
  points(x, y, pch = 21, bg = oranye, col = "white", cex = 2)
  points(titik, poli(titik), pch = 23, bg = merah, col = "white", cex = 2.2)
  text(titik, poli(titik), labels = sprintf("P(%.1f)=%.4f", titik, poli(titik)),
       pos = c(2, 1), cex = 0.8, font = 2, col = merah)
  legend("topleft", bty = "n", cex = 0.85, legend = c("Polinom (7 metode)", "e^x (pembanding)", "Titik data", "Titik evaluasi"),
         col = c(wr[1], "#7F7F7F", oranye, merah), lty = c(1, 2, NA, NA), lwd = c(3, 2, NA, NA), pch = c(NA, NA, 16, 18))
  }

  # 2 & 3. Konvergensi suku kumulatif tiap metode --------------------------------
  met <- MET_GRAFIK
  for (k in seq_along(titik)) {
    if (!ada(1 + k)) next
    xv  <- titik[k]
    kum <- sapply(met, function(fn) { r <- fn(xv); cumsum(r$faktor * r$beda) })
    plot(1:n, kum[, 1], type = "n", ylim = range(kum), xaxt = "n", xlab = "Banyak suku yang dipakai",
         ylab = "Nilai interpolasi kumulatif", main = sprintf("%d. Konvergensi Suku (x = %.1f)", 1 + k, xv))
    axis(1, at = 1:n)
    grid(col = "grey90", lty = 1)
    abline(h = kum[n, 1], lty = 2, col = "grey40")
    for (j in seq_along(met)) lines(1:n, kum[, j], type = "b", col = wr7[j], lwd = 2.2, pch = pch7[j], cex = 1.2)
    legend(if (k == 1) "bottomright" else "topright", bty = "n", cex = 0.7, legend = names(met),
           col = wr7, lwd = 2.2, pch = pch7)
  }

  # 4. Diagram batang perbandingan galat ------------------------------------------
  if (ada(4)) {
  G    <- lapply(titik, galat_grafik)
  skor <- sapply(G, function(g) rowMeans(log10(pmax(g, 1e-15))))   # rata-rata log10 galat orde 1..n-1
  nm   <- rownames(G[[1]]); nr <- length(nm)
  lo   <- floor(min(skor)) - 0.2
  hi   <- max(skor) + 1.0
  tk   <- seq(ceiling(lo), floor(hi))
  wb   <- c("#1F4E79", "#EF6C00")
  plot(NA, xlim = c(0.4, nr + 0.6), ylim = c(lo, hi), axes = FALSE, xlab = "",
       ylab = "Rata-rata geometrik galat pemotongan (skala log)", main = "4. Perbandingan Galat Tiap Metode")
  abline(h = tk, col = "grey90")
  for (g in seq_along(titik)) {
    xm <- 1:nr + c(-0.2, 0.2)[g]
    rect(xm - 0.18, lo, xm + 0.18, skor[, g], col = wb[g], border = NA)
    im <- which.min(skor[, g])
    rect(xm[im] - 0.18, lo, xm[im] + 0.18, skor[im, g], border = "#111111", lwd = 3)
    text(xm, skor[, g] + 0.18, sprintf("%.1e", 10^skor[, g]), cex = 0.48 * z, font = 2, col = wb[g])
    text(xm[im], skor[im, g] + 0.55, "terkecil", cex = 0.62 * (1 + (z - 1) / 2), font = 2, col = "#111111")
  }
  axis(1, at = 1:nr, labels = sub(" ", "\n", nm), tick = FALSE, cex.axis = 0.62 * z, padj = 0.4)
  axis(2, at = tk, labels = formatC(10^tk, format = "e", digits = 0), las = 1, cex.axis = 0.75)
  box(col = "grey40")
  legend("topright", bty = "n", cex = 0.85, fill = wb, ncol = 2, legend = sprintf("x = %.1f", titik))
  }

  # 5. Kurva turunan --------------------------------------------------------------
  if (ada(5)) {
  v1 <- poli1(titik); v2 <- poli2(titik)
  plot(xs, poli1(xs), type = "n", ylim = range(poli1(xs), poli2(xs)), xlab = "x", ylab = "Nilai turunan",
       main = "5. Kurva Turunan Pertama dan Kedua")
  grid(col = "grey90", lty = 1)
  lines(xs, poli1(xs), col = wr[2], lwd = 3)
  lines(xs, poli2(xs), col = wr[3], lwd = 3)
  points(titik, v1, pch = 23, bg = merah, col = "white", cex = 2.1)
  points(titik, v2, pch = 23, bg = merah, col = "white", cex = 2.1)
  text(titik, v1, labels = sprintf("%.3f", v1), pos = 3, cex = 0.8, font = 2, col = wr[2])
  text(titik, v2, labels = sprintf("%.3f", v2), pos = 1, cex = 0.8, font = 2, col = wr[3])
  legend("topleft", bty = "n", cex = 0.85, legend = c("y'(x)", "y''(x)", "Titik evaluasi"),
         col = c(wr[2], wr[3], merah), lwd = c(3, 3, NA), pch = c(NA, NA, 18))
  }

  # 6. Konvergensi turunan: Maju vs Mundur ---------------------------------------
  if (ada(6)) {
  xv <- titik[1]; o1 <- 1:(n - 1); o2 <- 2:(n - 1)
  d1m <- sapply(o1, function(o) turunan(1, "maju",   xv, o)); d1b <- sapply(o1, function(o) turunan(1, "mundur", xv, o))
  d2m <- sapply(o2, function(o) turunan(2, "maju",   xv, o)); d2b <- sapply(o2, function(o) turunan(2, "mundur", xv, o))
  plot(o1, d1m, type = "n", ylim = range(d1m, d1b, d2m, d2b), xaxt = "n", xlab = "Orde beda yang dipakai",
       ylab = "Nilai turunan", main = sprintf("6. Konvergensi Turunan (x = %.1f)", xv))
  axis(1, at = o1)
  grid(col = "grey90", lty = 1)
  lines(o1, d1m, type = "b", col = wr[2], lwd = 2.4, pch = 16)
  lines(o1, d1b, type = "b", col = wr[2], lwd = 2.4, pch = 1, lty = 2)
  lines(o2, d2m, type = "b", col = wr[3], lwd = 2.4, pch = 16)
  lines(o2, d2b, type = "b", col = wr[3], lwd = 2.4, pch = 1, lty = 2)
  legend("bottomright", bty = "n", cex = 0.8, legend = c("y' Maju", "y' Mundur", "y'' Maju", "y'' Mundur"),
         col = c(wr[2], wr[2], wr[3], wr[3]), lwd = 2.4, lty = c(1, 2, 1, 2), pch = c(16, 1, 16, 1))
  }
}

# ---- Tampilkan tiap grafik SATU PER SATU + simpan sebagai PNG besar (senyap, tanpa pesan console)
NAMA_GRAFIK <- c("1_Kurva_Polinom_Interpolasi", "2_Konvergensi_Suku_x2.0", "3_Konvergensi_Suku_x0.5",
                 "4_Perbandingan_Galat", "5_Kurva_Turunan", "6_Konvergensi_Turunan")
grafik_satu_satu <- function(simpan = TRUE) {
  folder <- file.path(getwd(), "Grafik_Output")
  if (simpan) suppressWarnings(dir.create(folder, showWarnings = FALSE))
  for (i in 1:6) {
    if (simpan) {
      png(file.path(folder, paste0("Grafik_", NAMA_GRAFIK[i], ".png")), width = 2000, height = 1300, res = 200)
      try(buat_grafik(i), silent = TRUE)
      dev.off()
    }
    if (interactive()) {
      if (GRAFIK_JENDELA_BARU) try(dev.new(width = 11, height = 7.2, noRStudioGD = TRUE), silent = TRUE)
      try(buat_grafik(i), silent = TRUE)
    }
  }
  invisible(NULL)
}

# ============================================================================ #
#  HASIL                                                                       #
# ============================================================================ #
tampilkan_hasil <- function() {
  if (interactive()) cat("\014")      # bersihkan console: hanya hasil yang tersisa

  garis(K$H)
  cat0(pad("TUGAS PROYEK  -  METODE NUMERIK", LEBAR, "tengah"))
  cat0(pad("Implementasi Interpolasi dan Diferensiasi Numerik Menggunakan R", LEBAR, "tengah"))
  cat0(pad(paste0("Kelompok 4 · Kelas Statistika ", KELAS), LEBAR, "tengah"))
  cat0(pad(paste0("Dosen pengampu: ", DOSEN), LEBAR, "tengah"))
  garis(K$H)
  cat0("  Disusun oleh :")
  for (i in seq_along(KELOMPOK)) cat0("    ", i, ". ", KELOMPOK[i])
  cat0("  Departemen Statistika - FSM - Universitas Diponegoro - Semarang 2026")
  cat0("  Dijalankan   : ", format(Sys.time(), "%d-%m-%Y  %H:%M:%S"))

  bagian("DATA DAN PARAMETER")
  m <- cbind(as.character(0:(n - 1)), f(x, 1), f(y, 4), f(exp(x), 4))
  colnames(m) <- c("i", "xi", "yi (data)", "e^xi (pembanding)")
  cetak_tabel(m, rata = c("tengah", "kanan", "kanan", "kanan"))
  cat("\n")
  cat0("  Banyak titik data (n)         : ", n)
  cat0("  Jarak antar titik (h)         : ", f(h, 1), "   (data berjarak sama)")
  cat0("  Derajat polinom interpolasi   : ", n - 1, "   (n titik  =>  polinom tunggal derajat n-1)")
  cat0("  Titik evaluasi                : x = ", paste(f(titik, 1), collapse = "  dan  x = "))
  cat0("  Rentang data                  : [", f(x[1], 1), " , ", f(x[n], 1), "]  =>  kedua titik di dalam rentang (interpolasi)")
  cat0("  Penanda [ ] pada tabel beda   : elemen beda yang masuk dalam rumus metode")

  # ============================ BAGIAN A =================================== #
  bagian("BAGIAN A  -  INTERPOLASI NUMERIK")

  subjudul("A.1", "Interpolasi Newton Maju")
  para(paste0("Rumus : Pn(x) = y0 + p", K$dot, K$D, "y0 + p(p-1)/2!", K$dot, K$D, K$sup[2], "y0 + p(p-1)(p-2)/3!",
              K$dot, K$D, K$sup[3], "y0 + p(p-1)(p-2)(p-3)/4!", K$dot, K$D, K$sup[4],
              "y0 ,   dengan  p = (x - x0)/h  dan acuan x0 = ", f(x[1], 1)))
  cat0("  Tabel beda hingga maju (", K$D, "):")
  tabel_baris("maju", mask_maju)
  tampil_metode("maju", suku_maju, "Faktor", "Beda", 4)

  subjudul("A.2", "Interpolasi Newton Mundur")
  para(paste0("Rumus : Pn(x) = yn + p", K$dot, K$N, "yn + p(p+1)/2!", K$dot, K$N, K$sup[2], "yn + p(p+1)(p+2)/3!",
              K$dot, K$N, K$sup[3], "yn + p(p+1)(p+2)(p+3)/4!", K$dot, K$N, K$sup[4],
              "yn ,   dengan  p = (x - xn)/h  dan acuan xn = ", f(x[n], 1)))
  cat0("  Tabel beda hingga mundur (", K$N, "):")
  tabel_baris("mundur", mask_mundur)
  tampil_metode("mundur", suku_mundur, "Faktor", "Beda", 4)

  subjudul("A.3", "Interpolasi Newton Umum (Beda Terbagi)")
  para(paste0("Rumus : Pn(x) = f[x0] + f[x0,x1](x-x0) + f[x0,x1,x2](x-x0)(x-x1) + ... ",
              "+ f[x0,...,x4](x-x0)(x-x1)(x-x2)(x-x3).  Berlaku untuk jarak titik sembarang."))
  cat0("  Tabel beda terbagi (divided difference):")
  tabel_zigzag(DD, 0:(n - 1), c("yi", paste0("f^", 1:(n - 1))), mask_maju, d = 6)
  tampil_metode("umum", suku_newton_umum, "Hasil kali", "Beda terbagi", 6)

  subjudul("A.4", "Interpolasi Lagrange")
  cat0("  Rumus  (n = ", n - 1, ", yaitu ", n, " titik data x0, x1, ..., xn):\n")
  cetak_pecahan("(x-x1)(x-x2)(x-x3) ... (x-xn)",
                "(x0-x1)(x0-x2)(x0-x3) ... (x0-xn)", "y0  +", "  Pn(x) =")
  cat("\n")
  cetak_pecahan("(x-x0)(x-x2)(x-x3) ... (x-xn)",
                "(x1-x0)(x1-x2)(x1-x3) ... (x1-xn)", "y1  +")
  cat("\n")
  cetak_pecahan("(x-x0)(x-x1)(x-x3) ... (x-xn)",
                "(x2-x0)(x2-x1)(x2-x3) ... (x2-xn)", "y2  +")
  cat0(strrep(" ", 30), ":\n", strrep(" ", 30), ":\n")
  cetak_pecahan("(x-x0)(x-x1)(x-x2) ... (x-x(n-1))",
                "(xn-x0)(xn-x1)(xn-x2) ... (xn-x(n-1))", "yn")
  cat("\n")
  para(paste0("Pembilang = hasil kali (x - xj) dan penyebut = hasil kali (xi - xj) untuk j = 0, 1, ..., n ; j != i.  ",
              "Metode ini tidak memakai tabel beda."))
  tampil_lagrange()

  subjudul("A.5", "Interpolasi Gauss Maju")
  para(paste0("Rumus : Pn(x) = y0 + p", K$dot, K$D, "y0 + p(p-1)/2!", K$dot, K$D, K$sup[2], "y_-1",
              " + (p+1)p(p-1)/3!", K$dot, K$D, K$sup[3], "y_-1",
              " + (p+1)p(p-1)(p-2)/4!", K$dot, K$D, K$sup[4], "y_-2",
              " ,   p = (x - x0)/h  dengan pusat x0 = ", f(x[pc], 1)))
  cat0("  Tabel beda pusat (zig-zag):")
  tabel_zigzag(D, -(pc - 1):(n - pc), c("yi", vapply(1:(n - 1), function(k) hd(K$D, k), "")), mask_gm)
  tampil_metode("gm", suku_gauss_maju, "Faktor", "Beda", 4)

  subjudul("A.6", "Interpolasi Gauss Mundur")
  para(paste0("Rumus : Pn(x) = y0 + p", K$dot, K$D, "y_-1", " + (p+1)p/2!", K$dot, K$D, K$sup[2], "y_-1",
              " + (p+1)p(p-1)/3!", K$dot, K$D, K$sup[3], "y_-2",
              " + (p+2)(p+1)p(p-1)/4!", K$dot, K$D, K$sup[4], "y_-2",
              " ,   p = (x - x0)/h  dengan pusat x0 = ", f(x[pc], 1)))
  cat0("  Tabel beda pusat (zig-zag):")
  tabel_zigzag(D, -(pc - 1):(n - pc), c("yi", vapply(1:(n - 1), function(k) hd(K$D, k), "")), mask_gb)
  tampil_metode("gb", suku_gauss_mundur, "Faktor", "Beda", 4)

  subjudul("A.7", "Interpolasi Stirling")
  para(paste0("Rumus : Pn(x) = y0 + p", K$dot, "(", K$D, "y_-1+", K$D, "y0)/2 + p", K$sup[2], "/2!", K$dot, K$D, K$sup[2], "y_-1",
              " + p(p", K$sup[2], "-1)/3!", K$dot, "(", K$D, K$sup[3], "y_-2+", K$D, K$sup[3], "y_-1)/2",
              " + p", K$sup[2], "(p", K$sup[2], "-1)/4!", K$dot, K$D, K$sup[4], "y_-2",
              " ,   p = (x - x0)/h  dengan pusat x0 = ", f(x[pc], 1)))
  cat0("  Tabel beda pusat (zig-zag):")
  tabel_zigzag(D, -(pc - 1):(n - pc), c("yi", vapply(1:(n - 1), function(k) hd(K$D, k), "")), mask_st)
  tampil_metode("st", suku_stirling, "Faktor", "Beda", 4)

  subjudul("A.8", "Rekapitulasi dan Uji Kesamaan Seluruh Metode")
  eksak   <- exp(titik)
  rentang <- apply(HASIL, 2, function(v) max(v) - min(v))
  m <- rbind(cbind(rownames(HASIL), f(HASIL[, 1]), f(HASIL[, 2])),
             c("Pembanding: e^x (dugaan fungsi asal)", f(eksak[1]), f(eksak[2])))
  colnames(m) <- c("Metode", paste0("P(", f(titik[1], 1), ")"), paste0("P(", f(titik[2], 1), ")"))
  cetak_tabel(m, rata = c("kiri", "kanan", "kanan"), pemisah = nrow(HASIL) + 1)

  cat("\n  Tabel selisih nilai interpolasi terhadap Newton Maju:\n")
  sel <- abs(sweep(HASIL, 2, HASIL[1, ]))
  m <- cbind(rownames(HASIL), fe(sel[, 1]), fe(sel[, 2]))
  colnames(m) <- c("Metode", paste0("|Selisih| x = ", f(titik[1], 1)), paste0("|Selisih| x = ", f(titik[2], 1)))
  cetak_tabel(m, rata = c("kiri", "kanan", "kanan"))
  cat("\n")
  cat0("  Rentang antar-metode (maks - min) :  x = ", f(titik[1], 1), " -> ", fe(rentang[1]),
       "    x = ", f(titik[2], 1), " -> ", fe(rentang[2]))
  sama <- all(rentang < 1e-9)
  cat0("  Uji kesamaan (toleransi 1e-09)    :  ",
       if (sama) paste(K$ok, "SEMUA METODE MENGHASILKAN NILAI YANG SAMA") else "ADA METODE YANG BERBEDA - periksa input")

  # ============================ BAGIAN B =================================== #
  subjudul("A.9", "Perbandingan Galat Tiap Metode")
  cat0("  Galat total terhadap e^x (pembanding):")
  ge <- abs(sweep(HASIL, 2, exp(titik)))
  m  <- cbind(rownames(HASIL), fe(ge[, 1]), fe(ge[, 2]))
  colnames(m) <- c("Metode", paste0("Galat x = ", f(titik[1], 1)), paste0("Galat x = ", f(titik[2], 1)))
  cetak_tabel(m, rata = c("kiri", "kanan", "kanan"))
  para(paste0("Ketujuh metode memakai polinom yang sama, sehingga galat totalnya sama. Perbedaan baru terlihat pada ",
              "galat pemotongan, yaitu selisih terhadap hasil akhir bila deret dihentikan setelah k suku."))
  para("Tabel galat pemotongan membandingkan lima metode beda hingga. Grafik 4 memuat ketujuh metode dan memakai rata-rata geometrik galat dari satu hingga empat suku, dengan batas bawah 10^-15.")
  cat0("  Galat pemotongan (tanda * = terkecil pada kolom tersebut):")
  for (xv in titik) {
    g     <- galat_pemotongan(xv)
    tanda <- apply(g, 2, function(v) v == min(v))
    m <- cbind(rownames(g), matrix(paste0(fe(as.vector(g)), ifelse(as.vector(tanda), " *", "  ")), nrow = nrow(g)))
    colnames(m) <- c(paste0("x = ", f(xv, 1)), paste0(1:(n - 1), " suku"))
    cat("\n")
    cetak_tabel(m, rata = c("kiri", rep("kanan", n - 1)))
    skor <- rowMeans(log10(pmax(g, 1e-15)))
    cat0("    ", K$arrow, " Paling cepat konvergen di x = ", f(xv, 1), " : ", names(which.min(skor)))
  }

  bagian("BAGIAN B  -  DIFERENSIASI NUMERIK")
  para(paste0("Turunan diperoleh dengan menurunkan polinom Newton terhadap x, memakai dx = h", K$dot, "du, sehingga  y'(x) = (1/h)", K$dot,
              "dP/du  dan  y''(x) = (1/h", K$sup[2], ")", K$dot, "d", K$sup[2], "P/du", K$sup[2],
              ".  Dihitung di x = ", paste(f(titik, 1), collapse = " dan x = "),
              " dengan seluruh beda sampai orde ", n - 1, ".  Variabel u = (x - x0)/h (maju) atau u = (x - xn)/h (mundur)."))

  tampil_turunan("B.1", 1, "maju")
  tampil_turunan("B.2", 1, "mundur")
  tampil_turunan("B.3", 2, "maju")
  tampil_turunan("B.4", 2, "mundur")

  subjudul("B.5", "Rekapitulasi dan Perbandingan Newton Maju vs Newton Mundur")
  baris <- list()
  for (p in 1:2) for (xv in titik) {
    a <- turunan(p, "maju", xv); b <- turunan(p, "mundur", xv)
    baris[[length(baris) + 1]] <- c(if (p == 1) "y'(x)" else "y''(x)", f(xv, 1), f(a), f(b), fe(abs(a - b)))
  }
  m <- do.call(rbind, baris)
  colnames(m) <- c("Turunan", "x", "Newton Maju", "Newton Mundur", "|Selisih|")
  cetak_tabel(m, rata = c("kiri", "tengah", "kanan", "kanan", "kanan"), pemisah = 3)

  cat("\n  Pembanding terhadap e^x (dugaan fungsi asal; semua turunan e^x = e^x):\n")
  baris <- list()
  for (p in 1:2) for (xv in titik) {
    a <- turunan(p, "maju", xv)
    baris[[length(baris) + 1]] <- c(if (p == 1) "y'(x)" else "y''(x)", f(xv, 1), f(a), f(exp(xv)),
                                    fe(abs(a - exp(xv))), formatC(100 * abs(a - exp(xv)) / exp(xv), format = "f", digits = 4))
  }
  m <- do.call(rbind, baris)
  colnames(m) <- c("Turunan", "x", "Hasil numerik", "Nilai e^x", "Galat mutlak", "Galat relatif (%)")
  cetak_tabel(m, rata = c("kiri", "tengah", "kanan", "kanan", "kanan", "kanan"), pemisah = 3)

  subjudul("B.6", "Tambahan: Pengaruh Banyak Suku (Orde) pada Hasil Turunan")
  para("Bila deret dipotong lebih awal, hasil Newton Maju dan Mundur berbeda. Setelah semua suku dipakai (orde 4) keduanya bertemu pada nilai yang sama.")
  for (p in 1:2) {
    cat0("  ", if (p == 1) "Turunan pertama y'(x)" else "Turunan kedua y''(x)", " :")
    ords <- p:(n - 1)
    m <- cbind(as.character(ords),
               f(vapply(ords, function(o) turunan(p, "maju",   titik[1], o), 0)),
               f(vapply(ords, function(o) turunan(p, "mundur", titik[1], o), 0)),
               f(vapply(ords, function(o) turunan(p, "maju",   titik[2], o), 0)),
               f(vapply(ords, function(o) turunan(p, "mundur", titik[2], o), 0)))
    colnames(m) <- c("Orde", paste0("Maju x=", f(titik[1], 1)), paste0("Mundur x=", f(titik[1], 1)),
                     paste0("Maju x=", f(titik[2], 1)), paste0("Mundur x=", f(titik[2], 1)))
    cetak_tabel(m, rata = c("tengah", "kanan", "kanan", "kanan", "kanan"))
    cat("\n")
  }

  garis(K$H)

  grafik_satu_satu()
  invisible(NULL)
}

tampilkan_hasil()
