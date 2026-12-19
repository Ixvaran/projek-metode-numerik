################################################################################
##   APLIKASI SHINY - INTERPOLASI DAN DIFERENSIASI NUMERIK                      ##
##   (Tema Natal)                                                               ##
##                                                                              ##
##   Cara menjalankan : buka file ini di RStudio lalu klik "Run App",           ##
##                      atau di console:  shiny::runApp("app.R")                ##
##   Paket            : shiny, plotly (dipasang otomatis bila belum ada)        ##
################################################################################

paket <- c("shiny", "plotly")
hilang <- paket[!vapply(paket, requireNamespace, logical(1), quietly = TRUE)]
if (length(hilang)) {
  message("Memasang paket: ", paste(hilang, collapse = ", "))
  install.packages(hilang)
}
library(shiny)
library(plotly)

MAXT <- 8     # maksimum banyak titik evaluasi

# Data contoh (sama dengan soal) ------------------------------------------------
DEF <- list(x = "0.1, 0.6, 1.1, 1.6, 2.1",
            y = "1.1052, 1.8221, 3.0042, 4.9530, 8.1662",
            titik = "2.0, 0.5")

# Fungsi pembanding (dugaan fungsi asal) beserta turunannya --------------------
PEMBANDING <- list(
  "e^x"     = list(nama = "e^x",     f = exp,                    d1 = exp,                       d2 = exp),
  "ln(x)"   = list(nama = "ln(x)",   f = log,                    d1 = function(x) 1 / x,         d2 = function(x) -1 / x^2),
  "sin(x)"  = list(nama = "sin(x)",  f = sin,                    d1 = cos,                       d2 = function(x) -sin(x)),
  "cos(x)"  = list(nama = "cos(x)",  f = cos,                    d1 = function(x) -sin(x),       d2 = function(x) -cos(x)),
  "sqrt(x)" = list(nama = "sqrt(x)", f = sqrt,                   d1 = function(x) 0.5 / sqrt(x), d2 = function(x) -0.25 * x^(-1.5)),
  "x^2"     = list(nama = "x^2",     f = function(x) x^2,        d1 = function(x) 2 * x,         d2 = function(x) 2 + 0 * x),
  "x^3"     = list(nama = "x^3",     f = function(x) x^3,        d1 = function(x) 3 * x^2,       d2 = function(x) 6 * x),
  "1/x"     = list(nama = "1/x",     f = function(x) 1 / x,      d1 = function(x) -1 / x^2,      d2 = function(x) 2 / x^3)
)

NAMA7 <- c("Newton Maju", "Newton Mundur", "Newton Umum (Beda Terbagi)", "Lagrange",
           "Gauss Maju", "Gauss Mundur", "Stirling")
WARNA <- c("#1F4E79", "#2E7D32", "#8E24AA", "#EF6C00", "#C62828", "#00838F", "#6D4C41")
SIMBOL7 <- c("square", "circle", "triangle-up", "diamond", "pentagon", "circle-open", "triangle-up-open")
WARNA_TITIK <- c("#1F4E79", "#EF6C00", "#2E7D32", "#8E24AA", "#C62828", "#00838F", "#6D4C41", "#F9A825")

parse_angka <- function(s) {
  v <- strsplit(trimws(s), "[,;[:space:]]+")[[1]]
  v <- v[nzchar(v)]
  suppressWarnings(as.numeric(v))
}

# ============================================================================== #
#  MESIN PERHITUNGAN  (isi sama dengan skrip R: semua tabel dibuat sebagai teks) #
# ============================================================================== #
engine <- function(x, y, titik, fb = NULL, DESIMAL = 6, LEBAR = 90, SIMBOL = TRUE) {

  n  <- length(x); mt <- length(titik)
  h  <- (x[n] - x[1]) / (n - 1)
  sama   <- max(abs(diff(x) - h)) < 1e-9 * max(1, abs(h))     # data berjarak sama?
  ganjil <- (n %% 2 == 1)
  pcm <- if (ganjil) (n + 1) / 2 else n / 2                    # pusat Gauss Maju (& Stirling)
  pcb <- if (ganjil) (n + 1) / 2 else n / 2 + 1                # pusat Gauss Mundur
  pc  <- pcm
  dalam <- titik >= x[1] - 1e-12 & titik <= x[n] + 1e-12

  # ---------------- simbol & penampung teks ---------------------------------- #
  K <- list(h = "\u2500", v = "\u2502", tl = "\u250c", tm = "\u252c", tr = "\u2510",
            ml = "\u251c", mm = "\u253c", mr = "\u2524", bl = "\u2514", bm = "\u2534",
            br = "\u2518", H = "\u2550", sq = "#", arrow = ">>", ok = "[OK]",
            D = if (SIMBOL) "\u0394" else "D", N = if (SIMBOL) "\u2207" else "V",
            sigma = "Sum", dot = "*", sup = c("", paste0("^", 2:10)))

  buf <- character(0)
  cat0 <- function(...) { buf <<- c(buf, paste0(..., collapse = "")); invisible(NULL) }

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
  fx <- function(v) vapply(v, function(u) {          # tampilan nilai x: 2 -> "2.0", 1.25 -> "1.25"
    s <- sub("0+$", "", formatC(u, format = "f", digits = 6))
    if (grepl("\\.$", s)) paste0(s, "0") else s
  }, "")
  fbv <- function(g, v) suppressWarnings(g(v))

  nk <- function(s) {
    s <- as.character(s); Encoding(s) <- "UTF-8"
    r <- nchar(s, type = "chars", allowNA = TRUE)
    ifelse(is.na(r), nchar(s, type = "bytes"), r)
  }
  pad <- function(s, w, rata = "kanan") {
    sp <- pmax(w - nk(s), 0)
    switch(rata,
           kanan  = paste0(strrep(" ", sp), s),
           kiri   = paste0(s, strrep(" ", sp)),
           tengah = paste0(strrep(" ", sp %/% 2), s, strrep(" ", sp - sp %/% 2)))
  }
  garis    <- function(ch = K$h) cat0(strrep(ch, LEBAR))
  bagian   <- function(teks) { cat0(""); garis(K$H); cat0(pad(teks, LEBAR, "tengah")); garis(K$H) }
  subjudul <- function(kode, teks) { cat0(""); cat0(K$sq, " ", kode, "  ", toupper(teks)); garis(K$h) }
  para     <- function(teks, indent = 2) {
    buf <<- c(buf, strwrap(teks, width = LEBAR - indent, indent = indent, exdent = indent + 2))
    invisible(NULL)
  }
  catatan_n <- if (n != 5) paste0("  [Untuk n = ", n, " titik, suku dipakai sampai orde ", n - 1, "]") else ""

  cetak_tabel <- function(m, rata = NULL, indent = 2, pemisah = NULL) {
    m <- as.matrix(m); jdl <- colnames(m); nc <- ncol(m)
    if (is.null(rata)) rata <- rep("kanan", nc)
    w   <- vapply(seq_len(nc), function(j) max(nk(c(jdl[j], m[, j]))), 0)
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

  tandai <- function(v, aktif) ifelse(v == "", "", ifelse(aktif, paste0("[", v, "]"), paste0(" ", v, " ")))

  # ---------------- tabel beda hingga & beda terbagi ------------------------- #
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

  tabel_baris <- function(tipe, mask, d = 4) {
    simbol <- if (tipe == "maju") K$D else K$N
    jdl <- c("i", "xi", vapply(1:n, function(k) hd(simbol, k - 1), ""))
    m <- matrix("", n, n + 2, dimnames = list(NULL, jdl))
    for (i in 1:n) {
      m[i, 1] <- as.character(i - 1)
      m[i, 2] <- fx(x[i])
      for (k in 1:n) {
        j <- if (tipe == "maju") i else i - (k - 1)
        if (j >= 1 && j <= n - k + 1) m[i, k + 2] <- tandai(f(D[j, k], d), mask[j, k])
      }
    }
    cetak_tabel(m, rata = c("tengah", "kanan", rep("kanan", n)))
  }
  tabel_zigzag <- function(M, idx, jdl_kol, mask, d = 4) {
    baris <- 2 * n - 1
    m <- matrix("", baris, n + 2, dimnames = list(NULL, c("i", "xi", jdl_kol)))
    for (L in 1:baris) {
      if (L %% 2 == 1) {
        i <- (L + 1) / 2
        m[L, 1] <- as.character(idx[i]); m[L, 2] <- fx(x[i])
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
  tampil_suku <- function(r, jf = "Faktor", jb = "Beda", db = 4) {
    kon <- r$faktor * r$beda
    m <- cbind(r$lab, f(r$faktor), f(r$beda, db), f(kon), f(cumsum(kon)))
    colnames(m) <- c("Suku", jf, jb, "Kontribusi", "Kumulatif")
    cetak_tabel(m, rata = c("kiri", "kanan", "kanan", "kanan", "kanan"))
  }

  # ---------------- 7 metode interpolasi ------------------------------------- #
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
    s <- (xv - x[pcm]) / h; k <- 0:(n - 1); rel <- -(k %/% 2)
    list(s = s,
         lab    = mapply(function(i, r) lb(K$D, i, r), k, rel),
         faktor = vapply(k, function(i) prod(s - U_MAJU[seq_len(i)]) / factorial(i), 0),
         beda   = mapply(function(i, r) D[pcm + r, i + 1], k, rel))
  }
  suku_gauss_mundur <- function(xv) {
    s <- (xv - x[pcb]) / h; k <- 0:(n - 1); rel <- -ceiling(k / 2)
    list(s = s,
         lab    = mapply(function(i, r) lb(K$D, i, r), k, rel),
         faktor = vapply(k, function(i) prod(s - U_MUNDUR[seq_len(i)]) / factorial(i), 0),
         beda   = mapply(function(i, r) D[pcb + r, i + 1], k, rel))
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
  mask_gm     <- { m <- mask_kosong(); for (k in 0:(n - 1)) m[pcm - k %/% 2, k + 1] <- TRUE; m }
  mask_gb     <- { m <- mask_kosong(); for (k in 0:(n - 1)) m[pcb - ceiling(k / 2), k + 1] <- TRUE; m }
  mask_st     <- { m <- mask_kosong()
    if (ganjil) for (k in 0:(n - 1)) {
      if (k == 0) m[pc, 1] <- TRUE
      else if (k %% 2 == 0) m[pc - k / 2, k + 1] <- TRUE
      else { mm <- k %/% 2; m[pc - mm - 1, k + 1] <- TRUE; m[pc - mm, k + 1] <- TRUE }
    }; m }

  # Metode yang tersedia untuk data ini
  MET <- list("Newton Umum (Beda Terbagi)" = suku_newton_umum, "Lagrange" = suku_lagrange)
  if (sama) {
    MET <- c(list("Newton Maju" = suku_maju, "Newton Mundur" = suku_mundur), MET,
             list("Gauss Maju" = suku_gauss_maju, "Gauss Mundur" = suku_gauss_mundur))
    if (ganjil) MET <- c(MET, list("Stirling" = suku_stirling))
  }

  nilai_interp <- function(fn, xv) { r <- fn(xv); sum(r$faktor * r$beda) }
  HASIL <- matrix(0, length(MET), mt, dimnames = list(names(MET), fx(titik)))
  for (a in seq_along(MET)) for (b in seq_len(mt)) HASIL[a, b] <- nilai_interp(MET[[a]], titik[b])

  # ---------------- turunan -------------------------------------------------- #
  pmul_lin <- function(cf, r) c(0, cf) - r * c(cf, 0)        # (s - r) * polinom
  pder     <- function(cf) if (length(cf) <= 1) 0 else cf[-1] * seq_len(length(cf) - 1)
  peval    <- function(cf, s) sum(cf * s^(seq_along(cf) - 1))
  poli_faktor <- function(arah, k) {
    cf <- 1
    if (k > 0) for (j in 0:(k - 1)) cf <- pmul_lin(cf, if (arah == "maju") j else -j)
    cf / factorial(k)
  }
  koef_turun <- function(p, arah, k, s) {
    cf <- poli_faktor(arah, k)
    for (i in seq_len(p)) cf <- pder(cf)
    peval(cf, s)
  }
  beda_t <- function(arah, k) if (arah == "maju") D[1, k + 1] else D[n - k, k + 1]
  hit_turunan <- function(p, arah, xv) {
    s  <- if (arah == "maju") (xv - x[1]) / h else (xv - x[n]) / h
    ks <- p:(n - 1)
    co <- vapply(ks, function(k) koef_turun(p, arah, k, s), 0)
    bd <- vapply(ks, function(k) beda_t(arah, k), 0)
    list(s = s, ks = ks, koef = co, beda = bd, kon = co * bd, hasil = sum(co * bd) / h^p)
  }
  turunan <- function(p, arah, xv, orde = n - 1) {
    r <- hit_turunan(p, arah, xv); sum(r$kon[r$ks <= orde]) / h^p
  }

  # polinom dalam bentuk monomial (dipusatkan) -> untuk kurva & data tak seragam
  xm <- mean(x)
  PC <- { total <- rep(0, n); basis <- 1
    for (k in 0:(n - 1)) {
      if (k > 0) basis <- pmul_lin(basis, x[k] - xm)
      total[seq_along(basis)] <- total[seq_along(basis)] + DD[1, k + 1] * basis
    }
    total }
  poli  <- function(t) vapply(t, function(u) sum(DD[1, ] * cumprod(c(1, u - x[-n]))), 0)
  poli1 <- function(t) vapply(t, function(u) peval(pder(PC), u - xm), 0)
  poli2 <- function(t) vapply(t, function(u) peval(pder(pder(PC)), u - xm), 0)
  nilai_t <- function(p, xv) if (sama) turunan(p, "maju", xv) else if (p == 1) poli1(xv) else poli2(xv)

  # ---------------- galat pemotongan ----------------------------------------- #
  galat_dari <- function(daftar, xv) {
    g <- t(sapply(daftar, function(fn) {
      r <- fn(xv); kum <- cumsum(r$faktor * r$beda)
      abs(kum[1:(n - 1)] - kum[n])
    }))
    colnames(g) <- 1:(n - 1)
    g
  }
  MET_ORDE <- MET[intersect(names(MET), c("Newton Maju", "Newton Mundur", "Gauss Maju", "Gauss Mundur", "Stirling"))]
  if (length(MET_ORDE) == 0) MET_ORDE <- MET
  galat_pemotongan <- function(xv) galat_dari(MET_ORDE, xv)
  galat_grafik     <- function(xv) galat_dari(MET, xv)

  # ============================================================================ #
  #  BAGIAN-BAGIAN LAPORAN (tiap bagian = satu tab di aplikasi)                  #
  # ============================================================================ #
  tdk_tersedia <- function(kode, nama, alasan) {
    subjudul(kode, nama)
    para(paste0("Tidak tersedia untuk data ini. ", alasan))
  }
  ALASAN_SAMA <- "Metode ini memerlukan titik x berjarak sama (h konstan). Gunakan Newton Umum atau Lagrange."

  sec_data <- function() {
    m <- cbind(as.character(0:(n - 1)), fx(x), f(y, 4))
    jd <- c("i", "xi", "yi (data)")
    if (!is.null(fb)) { m <- cbind(m, f(fbv(fb$f, x), 4)); jd <- c(jd, paste0(fb$nama, " (pembanding)")) }
    colnames(m) <- jd
    cetak_tabel(m, rata = c("tengah", rep("kanan", ncol(m) - 1)))
    cat0("")
    cat0("  Banyak titik data (n)         : ", n)
    cat0("  Jarak antar titik (h)         : ", if (sama) paste0(fx(h), "   (data berjarak sama)") else "tidak seragam (hanya Newton Umum & Lagrange yang berlaku)")
    cat0("  Derajat polinom interpolasi   : ", n - 1, "   (n titik  =>  polinom tunggal derajat n-1)")
    cat0("  Titik evaluasi                : x = ", paste(fx(titik), collapse = "  dan  x = "))
    cat0("  Rentang data                  : [", fx(x[1]), " , ", fx(x[n]), "]  =>  ",
         if (all(dalam)) "semua titik evaluasi di dalam rentang (interpolasi)"
         else paste0("titik x = ", paste(fx(titik[!dalam]), collapse = ", "), " di luar rentang (EKSTRAPOLASI, kurang andal)"))
    cat0("  Metode yang dipakai           : ", paste(names(MET), collapse = ", "))
    cat0("  Penanda [ ] pada tabel beda   : elemen beda yang masuk dalam rumus metode")
  }

  sec_A1 <- function() {
    if (!sama) return(tdk_tersedia("A.1", "Interpolasi Newton Maju", ALASAN_SAMA))
    subjudul("A.1", "Interpolasi Newton Maju")
    para(paste0("Rumus : Pn(x) = y0 + p", K$dot, K$D, "y0 + p(p-1)/2!", K$dot, K$D, K$sup[2], "y0 + p(p-1)(p-2)/3!",
                K$dot, K$D, K$sup[3], "y0 + p(p-1)(p-2)(p-3)/4!", K$dot, K$D, K$sup[4],
                "y0 ,   dengan  p = (x - x0)/h  dan acuan x0 = ", fx(x[1]), catatan_n))
    cat0("  Tabel beda hingga maju (", K$D, "):")
    tabel_baris("maju", mask_maju)
    tampil_metode(suku_maju, "Faktor", "Beda", 4)
  }
  tampil_metode <- function(fn, jf, jb, db) {
    for (xv in titik) {
      r <- fn(xv)
      cat0("")
      cat0("  ", K$arrow, " Titik evaluasi  x = ", fx(xv),
           if (!is.null(r$s)) paste0("      p = ", f(r$s, 4)) else "",
           if (xv < x[1] - 1e-12 || xv > x[n] + 1e-12) "      [di luar rentang: ekstrapolasi]" else "")
      tampil_suku(r, jf, jb, db)
      cat0("    ", K$arrow, " P(", fx(xv), ") = ", f(sum(r$faktor * r$beda)))
    }
  }
  sec_A2 <- function() {
    if (!sama) return(tdk_tersedia("A.2", "Interpolasi Newton Mundur", ALASAN_SAMA))
    subjudul("A.2", "Interpolasi Newton Mundur")
    para(paste0("Rumus : Pn(x) = yn + p", K$dot, K$N, "yn + p(p+1)/2!", K$dot, K$N, K$sup[2], "yn + p(p+1)(p+2)/3!",
                K$dot, K$N, K$sup[3], "yn + p(p+1)(p+2)(p+3)/4!", K$dot, K$N, K$sup[4],
                "yn ,   dengan  p = (x - xn)/h  dan acuan xn = ", fx(x[n]), catatan_n))
    cat0("  Tabel beda hingga mundur (", K$N, "):")
    tabel_baris("mundur", mask_mundur)
    tampil_metode(suku_mundur, "Faktor", "Beda", 4)
  }
  sec_A3 <- function() {
    subjudul("A.3", "Interpolasi Newton Umum (Beda Terbagi)")
    para(paste0("Rumus : Pn(x) = f[x0] + f[x0,x1](x-x0) + f[x0,x1,x2](x-x0)(x-x1) + ... ",
                "+ f[x0,...,x", n - 1, "](x-x0)...(x-x", n - 2, ").  Berlaku untuk jarak titik sembarang."))
    cat0("  Tabel beda terbagi (divided difference):")
    tabel_zigzag(DD, 0:(n - 1), c("yi", paste0("f^", 1:(n - 1))), mask_maju, d = 6)
    tampil_metode(suku_newton_umum, "Hasil kali", "Beda terbagi", 6)
  }

  cetak_pecahan <- function(num, den, belakang, judul = "") {
    w   <- max(nk(num), nk(den))
    ind <- strrep(" ", 12)
    cat0(ind, pad(num, w, "tengah"))
    cat0(pad(judul, 12, "kiri"), strrep(K$h, w), " ", belakang)
    cat0(ind, pad(den, w, "tengah"))
  }
  sec_A4 <- function() {
    subjudul("A.4", "Interpolasi Lagrange")
    cat0("  Rumus  (n = ", n - 1, ", yaitu ", n, " titik data x0, x1, ..., xn):\n")
    cetak_pecahan("(x-x1)(x-x2)(x-x3) ... (x-xn)",
                  "(x0-x1)(x0-x2)(x0-x3) ... (x0-xn)", "y0  +", "  Pn(x) =")
    cat0("")
    cetak_pecahan("(x-x0)(x-x2)(x-x3) ... (x-xn)",
                  "(x1-x0)(x1-x2)(x1-x3) ... (x1-xn)", "y1  +")
    cat0("")
    cetak_pecahan("(x-x0)(x-x1)(x-x3) ... (x-xn)",
                  "(x2-x0)(x2-x1)(x2-x3) ... (x2-xn)", "y2  +")
    cat0(strrep(" ", 30), ":\n", strrep(" ", 30), ":\n")
    cetak_pecahan("(x-x0)(x-x1)(x-x2) ... (x-x(n-1))",
                  "(xn-x0)(xn-x1)(xn-x2) ... (xn-x(n-1))", "yn")
    cat0("")
    para(paste0("Pembilang = hasil kali (x - xj) dan penyebut = hasil kali (xi - xj) untuk j = 0, 1, ..., n ; j != i.  ",
                "Metode ini tidak memakai tabel beda."))
    for (a in seq_len(mt)) {
      xv <- titik[a]
      if (a > 1) cat0("")
      cat0("  ", K$arrow, " Titik evaluasi  x = ", fx(xv))
      idx  <- seq_len(n)
      pemb <- vapply(idx, function(i) prod(xv - x[-i]), 0)
      peny <- vapply(idx, function(i) prod(x[i] - x[-i]), 0)
      L    <- pemb / peny
      kon  <- L * y
      m <- cbind(as.character(idx - 1), f(pemb), f(peny), f(L), f(y, 4), f(kon))
      colnames(m) <- c("i", "Hasil kali (x-xj)", "Hasil kali (xi-xj)", "Li(x)", "yi", "Li(x)*yi")
      cetak_tabel(m, rata = c("tengah", rep("kanan", 5)))
      cat0("    Pemeriksaan: Sum Li(x) = ", f(sum(L), 6), "  (harus 1)")
      cat0("    ", K$arrow, " P(", fx(xv), ") = ", f(sum(kon)))
    }
  }
  sec_A5 <- function() {
    if (!sama) return(tdk_tersedia("A.5", "Interpolasi Gauss Maju", ALASAN_SAMA))
    subjudul("A.5", "Interpolasi Gauss Maju")
    para(paste0("Rumus : Pn(x) = y0 + p", K$dot, K$D, "y0 + p(p-1)/2!", K$dot, K$D, K$sup[2], "y_-1",
                " + (p+1)p(p-1)/3!", K$dot, K$D, K$sup[3], "y_-1",
                " + (p+1)p(p-1)(p-2)/4!", K$dot, K$D, K$sup[4], "y_-2",
                " ,   p = (x - x0)/h  dengan pusat x0 = ", fx(x[pcm]), catatan_n))
    cat0("  Tabel beda pusat (zig-zag):")
    tabel_zigzag(D, -(pcm - 1):(n - pcm), c("yi", vapply(1:(n - 1), function(k) hd(K$D, k), "")), mask_gm)
    tampil_metode(suku_gauss_maju, "Faktor", "Beda", 4)
  }
  sec_A6 <- function() {
    if (!sama) return(tdk_tersedia("A.6", "Interpolasi Gauss Mundur", ALASAN_SAMA))
    subjudul("A.6", "Interpolasi Gauss Mundur")
    para(paste0("Rumus : Pn(x) = y0 + p", K$dot, K$D, "y_-1", " + (p+1)p/2!", K$dot, K$D, K$sup[2], "y_-1",
                " + (p+1)p(p-1)/3!", K$dot, K$D, K$sup[3], "y_-2",
                " + (p+2)(p+1)p(p-1)/4!", K$dot, K$D, K$sup[4], "y_-2",
                " ,   p = (x - x0)/h  dengan pusat x0 = ", fx(x[pcb]), catatan_n))
    cat0("  Tabel beda pusat (zig-zag):")
    tabel_zigzag(D, -(pcb - 1):(n - pcb), c("yi", vapply(1:(n - 1), function(k) hd(K$D, k), "")), mask_gb)
    tampil_metode(suku_gauss_mundur, "Faktor", "Beda", 4)
  }
  sec_A7 <- function() {
    if (!sama) return(tdk_tersedia("A.7", "Interpolasi Stirling", ALASAN_SAMA))
    if (!ganjil) return(tdk_tersedia("A.7", "Interpolasi Stirling",
                                     "Metode Stirling memerlukan jumlah titik ganjil agar ada titik pusat yang simetris."))
    subjudul("A.7", "Interpolasi Stirling")
    para(paste0("Rumus : Pn(x) = y0 + p", K$dot, "(", K$D, "y_-1+", K$D, "y0)/2 + p", K$sup[2], "/2!", K$dot, K$D, K$sup[2], "y_-1",
                " + p(p", K$sup[2], "-1)/3!", K$dot, "(", K$D, K$sup[3], "y_-2+", K$D, K$sup[3], "y_-1)/2",
                " + p", K$sup[2], "(p", K$sup[2], "-1)/4!", K$dot, K$D, K$sup[4], "y_-2",
                " ,   p = (x - x0)/h  dengan pusat x0 = ", fx(x[pc]), catatan_n))
    cat0("  Tabel beda pusat (zig-zag):")
    tabel_zigzag(D, -(pc - 1):(n - pc), c("yi", vapply(1:(n - 1), function(k) hd(K$D, k), "")), mask_st)
    tampil_metode(suku_stirling, "Faktor", "Beda", 4)
  }
  sec_A8 <- function() {
    subjudul("A.8", "Rekapitulasi dan Uji Kesamaan Seluruh Metode")
    rentang <- apply(HASIL, 2, function(v) max(v) - min(v))
    m <- cbind(rownames(HASIL), apply(HASIL, 2, f))
    if (!is.null(fb))
      m <- rbind(m, c(paste0("Pembanding: ", fb$nama, " (dugaan fungsi asal)"), f(fbv(fb$f, titik))))
    colnames(m) <- c("Metode", paste0("P(", fx(titik), ")"))
    cetak_tabel(m, rata = c("kiri", rep("kanan", mt)), pemisah = if (!is.null(fb)) nrow(HASIL) + 1 else NULL)

    cat0("")
    cat0("  Tabel selisih nilai interpolasi terhadap ", rownames(HASIL)[1], ":")
    sel <- abs(sweep(HASIL, 2, HASIL[1, ]))
    m <- cbind(rownames(HASIL), apply(sel, 2, fe))
    colnames(m) <- c("Metode", paste0("|Selisih| x = ", fx(titik)))
    cetak_tabel(m, rata = c("kiri", rep("kanan", mt)))
    cat0("")
    cat0("  Rentang antar-metode (maks - min) :  ",
         paste0("x = ", fx(titik), " -> ", fe(rentang), collapse = "    "))
    sm <- all(rentang <= 1e-8 * pmax(1, abs(HASIL[1, ])))
    cat0("  Uji kesamaan (toleransi relatif 1e-08) :  ",
         if (sm) paste(K$ok, "SEMUA METODE MENGHASILKAN NILAI YANG SAMA") else "ADA METODE YANG BERBEDA - periksa input")
  }
  sec_A9 <- function() {
    subjudul("A.9", "Perbandingan Galat Tiap Metode")
    if (!is.null(fb)) {
      cat0("  Galat total terhadap ", fb$nama, " (pembanding):")
      ge <- abs(sweep(HASIL, 2, fbv(fb$f, titik)))
      m  <- cbind(rownames(HASIL), apply(ge, 2, fe))
      colnames(m) <- c("Metode", paste0("Galat x = ", fx(titik)))
      cetak_tabel(m, rata = c("kiri", rep("kanan", mt)))
    } else {
      para("Fungsi pembanding tidak dipilih, sehingga galat total terhadap fungsi asal tidak dihitung.")
    }
    para(paste0("Semua metode memakai polinom yang sama, sehingga galat totalnya sama. Perbedaan baru terlihat pada ",
                "galat pemotongan, yaitu selisih terhadap hasil akhir bila deret dihentikan setelah k suku."))
    cat0("  Galat pemotongan (tanda * = terkecil pada kolom tersebut):")
    for (xv in titik) {
      g     <- galat_pemotongan(xv)
      tanda <- apply(g, 2, function(v) v == min(v))
      m <- cbind(rownames(g), matrix(paste0(fe(as.vector(g)), ifelse(as.vector(tanda), " *", "  ")), nrow = nrow(g)))
      colnames(m) <- c(paste0("x = ", fx(xv)), paste0(1:(n - 1), " suku"))
      cat0("")
      cetak_tabel(m, rata = c("kiri", rep("kanan", n - 1)))
      skor <- rowMeans(log10(pmax(g, 1e-15)))
      cat0("    ", K$arrow, " Paling cepat konvergen di x = ", fx(xv), " : ", names(which.min(skor)))
    }
  }

  # ---- Bagian B: diferensiasi ------------------------------------------------ #
  sec_B0 <- function() {
    para(paste0("Turunan diperoleh dengan menurunkan polinom Newton terhadap x, memakai dx = h", K$dot, "du, sehingga  y'(x) = (1/h)", K$dot,
                "dP/du  dan  y''(x) = (1/h", K$sup[2], ")", K$dot, "d", K$sup[2], "P/du", K$sup[2],
                ".  Dihitung di x = ", paste(fx(titik), collapse = " dan x = "),
                " dengan seluruh beda sampai orde ", n - 1, ".  Variabel u = (x - x0)/h (maju) atau u = (x - xn)/h (mundur)."))
  }
  tampil_turunan <- function(kode, p, arah) {
    nm   <- paste0("Turunan ", if (p == 1) "pertama" else "kedua", " dengan Interpolasi Newton ", if (arah == "maju") "Maju" else "Mundur")
    if (!sama) return(tdk_tersedia(kode, nm, ALASAN_SAMA))
    simb <- if (arah == "maju") K$D else K$N
    idx  <- if (arah == "maju") 0 else n - 1
    subjudul(kode, nm)
    if (n == 5) {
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
    } else {
      rms <- paste0("y", if (p == 1) "'" else "''", "(x) = (1/h", if (p == 2) K$sup[2] else "", ") Sum_k [ d", if (p == 2) K$sup[2] else "",
                    "/du", if (p == 2) K$sup[2] else "", " C(u,k) ]", K$dot, simb, "^k y", idx,
                    " ,  k = ", p, " .. ", n - 1, " ,   u = (x-", if (arah == "maju") "x0" else "xn", ")/h")
    }
    para(paste("Rumus :", rms))

    R <- lapply(titik, function(xv) hit_turunan(p, arah, xv))
    nks <- length(R[[1]]$ks)
    jdl <- c("Suku", "Beda")
    for (tt in titik) jdl <- c(jdl, paste0("Koef. (x=", fx(tt), ")"), "Kontribusi")
    m <- matrix("", nks + 2, length(jdl), dimnames = list(NULL, jdl))
    for (i in 1:nks) {
      m[i, 1] <- lb(simb, R[[1]]$ks[i], idx)
      m[i, 2] <- f(R[[1]]$beda[i], 4)
      for (j in seq_along(titik)) {
        m[i, 1 + 2 * j] <- f(R[[j]]$koef[i]); m[i, 2 + 2 * j] <- f(R[[j]]$kon[i])
      }
    }
    m[nks + 1, 1] <- paste0(K$sigma, " kontribusi")
    m[nks + 2, 1] <- paste0("Hasil = ", K$sigma, " / h", if (p == 2) K$sup[2] else "", "  (", f(h^p, 2), ")")
    for (j in seq_along(titik)) {
      m[nks + 1, 2 + 2 * j] <- f(sum(R[[j]]$kon))
      m[nks + 2, 2 + 2 * j] <- f(R[[j]]$hasil)
    }
    cetak_tabel(m, rata = c("kiri", rep("kanan", length(jdl) - 1)), pemisah = nks + 1)
    cat0("")
    for (j in seq_along(titik))
      cat0("    ", K$arrow, " ", if (p == 1) "y'(" else "y''(", fx(titik[j]), ") = ", f(R[[j]]$hasil))
  }
  sec_B1 <- function() tampil_turunan("B.1", 1, "maju")
  sec_B2 <- function() tampil_turunan("B.2", 1, "mundur")
  sec_B3 <- function() tampil_turunan("B.3", 2, "maju")
  sec_B4 <- function() tampil_turunan("B.4", 2, "mundur")
  sec_B5 <- function() {
    if (sama) {
      subjudul("B.5", "Rekapitulasi dan Perbandingan Newton Maju vs Newton Mundur")
      baris <- list()
      for (p in 1:2) for (xv in titik) {
        a <- turunan(p, "maju", xv); b <- turunan(p, "mundur", xv)
        baris[[length(baris) + 1]] <- c(if (p == 1) "y'(x)" else "y''(x)", fx(xv), f(a), f(b), fe(abs(a - b)))
      }
      m <- do.call(rbind, baris)
      colnames(m) <- c("Turunan", "x", "Newton Maju", "Newton Mundur", "|Selisih|")
      cetak_tabel(m, rata = c("kiri", "tengah", "kanan", "kanan", "kanan"), pemisah = mt + 1)
    } else {
      subjudul("B.5", "Turunan dari Polinom Interpolasi (Newton Umum)")
      para("Jarak titik tidak seragam, sehingga turunan dihitung dengan menurunkan langsung polinom Newton Umum.")
      baris <- list()
      for (p in 1:2) for (xv in titik)
        baris[[length(baris) + 1]] <- c(if (p == 1) "y'(x)" else "y''(x)", fx(xv), f(nilai_t(p, xv)))
      m <- do.call(rbind, baris)
      colnames(m) <- c("Turunan", "x", "Hasil numerik")
      cetak_tabel(m, rata = c("kiri", "tengah", "kanan"), pemisah = mt + 1)
    }
    if (!is.null(fb)) {
      cat0("")
      cat0("  Pembanding terhadap ", fb$nama, " (dugaan fungsi asal):")
      baris <- list()
      for (p in 1:2) for (xv in titik) {
        a  <- nilai_t(p, xv)
        ex <- fbv(if (p == 1) fb$d1 else fb$d2, xv)
        baris[[length(baris) + 1]] <- c(if (p == 1) "y'(x)" else "y''(x)", fx(xv), f(a), f(ex),
                                        fe(abs(a - ex)), formatC(100 * abs(a - ex) / abs(ex), format = "f", digits = 4))
      }
      m <- do.call(rbind, baris)
      colnames(m) <- c("Turunan", "x", "Hasil numerik", paste0("Nilai turunan ", fb$nama), "Galat mutlak", "Galat relatif (%)")
      cetak_tabel(m, rata = c("kiri", "tengah", "kanan", "kanan", "kanan", "kanan"), pemisah = mt + 1)
    }
  }
  sec_B6 <- function() {
    if (!sama) return(tdk_tersedia("B.6", "Tambahan: Pengaruh Banyak Suku (Orde) pada Hasil Turunan", ALASAN_SAMA))
    subjudul("B.6", "Tambahan: Pengaruh Banyak Suku (Orde) pada Hasil Turunan")
    para(paste0("Bila deret dipotong lebih awal, hasil Newton Maju dan Mundur berbeda. Setelah semua suku dipakai (orde ", n - 1,
                ") keduanya bertemu pada nilai yang sama."))
    for (p in 1:2) {
      cat0("  ", if (p == 1) "Turunan pertama y'(x)" else "Turunan kedua y''(x)", " :")
      ords <- p:(n - 1)
      m <- as.character(ords); jd <- "Orde"
      for (xv in titik) {
        m  <- cbind(m, f(vapply(ords, function(o) turunan(p, "maju", xv, o), 0)),
                       f(vapply(ords, function(o) turunan(p, "mundur", xv, o), 0)))
        jd <- c(jd, paste0("Maju x=", fx(xv)), paste0("Mundur x=", fx(xv)))
      }
      colnames(m) <- jd
      cetak_tabel(m, rata = c("tengah", rep("kanan", ncol(m) - 1)))
      cat0("")
    }
  }

  SEC <- list(data = sec_data, A1 = sec_A1, A2 = sec_A2, A3 = sec_A3, A4 = sec_A4, A5 = sec_A5,
              A6 = sec_A6, A7 = sec_A7, A8 = sec_A8, A9 = sec_A9, B0 = sec_B0, B1 = sec_B1,
              B2 = sec_B2, B3 = sec_B3, B4 = sec_B4, B5 = sec_B5, B6 = sec_B6)

  laporan <- function() {
    buf <<- character(0)
    garis(K$H)
    cat0(pad("TUGAS PROYEK  -  METODE NUMERIK", LEBAR, "tengah"))
    cat0(pad("Implementasi Interpolasi dan Diferensiasi Numerik Menggunakan R", LEBAR, "tengah"))
    garis(K$H)
    cat0("  Dijalankan   : ", format(Sys.time(), "%d-%m-%Y  %H:%M:%S"))
    bagian("DATA DAN PARAMETER"); sec_data()
    bagian("BAGIAN A  -  INTERPOLASI NUMERIK")
    for (id in paste0("A", 1:9)) SEC[[id]]()
    bagian("BAGIAN B  -  DIFERENSIASI NUMERIK")
    sec_B0()
    for (id in paste0("B", 1:6)) SEC[[id]]()
    cat0("")
    garis(K$H)
    paste(buf, collapse = "\n")
  }
  teks <- function(id) {
    if (id == "all") return(laporan())
    buf <<- character(0)
    SEC[[id]]()
    paste(buf, collapse = "\n")
  }

  environment()
}

# ============================================================================== #
#  FUNGSI GRAFIK (plotly)                                                        #
# ============================================================================== #
fx_global <- function(v) vapply(v, function(u) {
  s <- sub("0+$", "", formatC(u, format = "f", digits = 6))
  if (grepl("\\.$", s)) paste0(s, "0") else s
}, "")

plot_kosong <- function(pesan) {
  plot_ly() %>% layout(title = list(text = pesan, font = list(size = 14)),
                       xaxis = list(visible = FALSE), yaxis = list(visible = FALSE))
}
rentang_x <- function(e) {
  r <- range(c(e$x, e$titik)); pd <- 0.05 * diff(r)
  seq(r[1] - pd, r[2] + pd, length.out = 400)
}

# ---- gaya umum grafik: ruang (margin) lega agar judul, sumbu, dan legenda tidak mepet -------
jdl    <- function(t) list(text = paste0("<b>", t, "</b>"), font = list(size = 18, color = "#b71c1c"),
                           x = 0.5, xanchor = "center", y = 0.97, yanchor = "top")
sb     <- function(t) list(text = t, standoff = 18, font = list(size = 13))
MARGIN <- list(t = 95, r = 45, b = 150, l = 90, pad = 6)
LEG    <- list(orientation = "h", x = 0.5, xanchor = "center", y = -0.32, yanchor = "top",
               font = list(size = 12), tracegroupgap = 8)

g_kurva <- function(e) {
  xs <- rentang_x(e); fb <- e$fb
  p <- plot_ly()
  if (!is.null(fb))
    p <- add_trace(p, x = xs, y = suppressWarnings(fb$f(xs)), type = "scatter", mode = "lines",
                   name = paste0(fb$nama, " (pembanding)"), line = list(color = "#7F7F7F", width = 2, dash = "dash"),
                   hovertemplate = paste0(fb$nama, "<br>x = %{x:.4f}<br>y = %{y:.4f}<extra></extra>"))
  p <- add_trace(p, x = xs, y = e$poli(xs), type = "scatter", mode = "lines", name = "Polinom interpolasi",
                 line = list(color = WARNA[1], width = 3),
                 hovertemplate = "Polinom<br>x = %{x:.4f}<br>P(x) = %{y:.6f}<extra></extra>")
  p <- add_trace(p, x = e$x, y = e$y, type = "scatter", mode = "markers", name = "Titik data",
                 marker = list(color = "#F28E2B", size = 11, line = list(color = "white", width = 1.5)),
                 hovertemplate = "Data<br>x = %{x}<br>y = %{y}<extra></extra>")
  pv <- e$poli(e$titik)
  p <- add_trace(p, x = e$titik, y = pv, type = "scatter", mode = "markers+text", name = "Titik evaluasi",
                 marker = list(color = "#D62728", size = 13, symbol = "diamond", line = list(color = "white", width = 1.5)),
                 text = sprintf("P(%s)=%.4f", fx_global(e$titik), pv), textposition = "top left",
                 textfont = list(color = "#D62728", size = 12),
                 hovertemplate = "Evaluasi<br>x = %{x}<br>P(x) = %{y:.6f}<extra></extra>")
  layout(p, margin = MARGIN, title = jdl("Kurva Polinom Interpolasi"), xaxis = list(title = sb("x"), automargin = TRUE), yaxis = list(title = sb("y"), automargin = TRUE),
         legend = LEG, hovermode = "closest")
}

g_konv_suku <- function(e, k) {
  xv <- e$titik[k]; n <- e$n
  p <- plot_ly()
  for (nm in names(e$MET)) {
    r <- e$MET[[nm]](xv); kum <- cumsum(r$faktor * r$beda)
    i <- match(nm, NAMA7)
    p <- add_trace(p, x = 1:n, y = kum, type = "scatter", mode = "lines+markers", name = nm,
                   line = list(color = WARNA[i], width = 2.2),
                   marker = list(symbol = SIMBOL7[i], size = 10, color = WARNA[i]),
                   hovertemplate = paste0(nm, "<br>suku ke-%{x}<br>nilai = %{y:.6f}<extra></extra>"))
  }
  fin <- e$HASIL[1, k]
  layout(p, margin = MARGIN, title = jdl(sprintf("Konvergensi Suku (x = %s)", fx_global(xv))),
         xaxis = list(title = sb("Banyak suku yang dipakai"), automargin = TRUE, dtick = 1),
         yaxis = list(title = sb("Nilai interpolasi kumulatif"), automargin = TRUE),
         shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = fin, y1 = fin,
                            line = list(dash = "dash", color = "grey"))),
         legend = LEG)
}

g_galat <- function(e) {
  mt <- length(e$titik)
  G    <- lapply(e$titik, e$galat_grafik)
  skor <- sapply(G, function(g) rowMeans(log10(pmax(g, 1e-15))))
  skor <- matrix(skor, ncol = mt)
  nm   <- rownames(G[[1]])
  lo <- floor(min(skor)) - 0.2; hi <- max(skor) + 1.0
  tk <- seq(ceiling(lo), floor(hi))
  p <- plot_ly()
  for (k in seq_len(mt)) {
    sk <- skor[, k]; im <- seq_along(sk) == which.min(sk)
    lab <- sprintf("%.1e", 10^sk)
    p <- add_bars(p, x = nm, y = sk - lo, base = lo, name = paste0("x = ", fx_global(e$titik[k])),
                  marker = list(color = WARNA_TITIK[k], line = list(color = "#111111", width = ifelse(im, 3, 0))),
                  text = ifelse(im, paste0(lab, "<br><b>terkecil</b>"), lab), textposition = "outside",
                  hovertext = paste0(nm, "<br>x = ", fx_global(e$titik[k]), "<br>rata-rata galat = ", lab),
                  hoverinfo = "text")
  }
  layout(p, margin = MARGIN, title = jdl("Perbandingan Galat Tiap Metode"), barmode = "group",
         xaxis = list(title = sb(""), automargin = TRUE, categoryorder = "array", categoryarray = nm),
         yaxis = list(title = sb("Rata-rata galat pemotongan (skala log)"), automargin = TRUE, range = c(lo, hi),
                      tickvals = tk, ticktext = formatC(10^tk, format = "e", digits = 0)),
         legend = LEG)
}

g_turunan <- function(e) {
  xs <- rentang_x(e); v1 <- e$poli1(e$titik); v2 <- e$poli2(e$titik)
  plot_ly() %>%
    add_trace(x = xs, y = e$poli1(xs), type = "scatter", mode = "lines", name = "y'(x)",
              line = list(color = WARNA[2], width = 3),
              hovertemplate = "y'(x)<br>x = %{x:.4f}<br>nilai = %{y:.6f}<extra></extra>") %>%
    add_trace(x = xs, y = e$poli2(xs), type = "scatter", mode = "lines", name = "y''(x)",
              line = list(color = WARNA[3], width = 3),
              hovertemplate = "y''(x)<br>x = %{x:.4f}<br>nilai = %{y:.6f}<extra></extra>") %>%
    add_trace(x = e$titik, y = v1, type = "scatter", mode = "markers+text", name = "y' di titik evaluasi",
              marker = list(color = "#D62728", size = 12, symbol = "diamond", line = list(color = "white", width = 1.5)),
              text = sprintf("%.4f", v1), textposition = "top center", textfont = list(color = WARNA[2]),
              hovertemplate = "y'<br>x = %{x}<br>nilai = %{y:.6f}<extra></extra>") %>%
    add_trace(x = e$titik, y = v2, type = "scatter", mode = "markers+text", name = "y'' di titik evaluasi",
              marker = list(color = "#D62728", size = 12, symbol = "diamond-open", line = list(color = "#D62728", width = 2)),
              text = sprintf("%.4f", v2), textposition = "bottom center", textfont = list(color = WARNA[3]),
              hovertemplate = "y''<br>x = %{x}<br>nilai = %{y:.6f}<extra></extra>") %>%
    layout(margin = MARGIN, title = jdl("Kurva Turunan Pertama dan Kedua"), xaxis = list(title = sb("x"), automargin = TRUE),
           yaxis = list(title = sb("Nilai turunan"), automargin = TRUE), legend = LEG)
}

g_konv_turunan <- function(e, k) {
  if (!e$sama) return(plot_kosong("Grafik ini memerlukan titik x berjarak sama (Newton Maju/Mundur)."))
  xv <- e$titik[k]; n <- e$n; o1 <- 1:(n - 1); o2 <- 2:(n - 1)
  d1m <- sapply(o1, function(o) e$turunan(1, "maju",   xv, o)); d1b <- sapply(o1, function(o) e$turunan(1, "mundur", xv, o))
  d2m <- sapply(o2, function(o) e$turunan(2, "maju",   xv, o)); d2b <- sapply(o2, function(o) e$turunan(2, "mundur", xv, o))
  tr <- function(p, o, v, nm, col, sym, dash)
    add_trace(p, x = o, y = v, type = "scatter", mode = "lines+markers", name = nm,
              line = list(color = col, width = 2.4, dash = dash), marker = list(symbol = sym, size = 9, color = col),
              hovertemplate = paste0(nm, "<br>orde %{x}<br>nilai = %{y:.6f}<extra></extra>"))
  plot_ly() %>%
    tr(o1, d1m, "y' Maju",    WARNA[2], "circle",      "solid") %>%
    tr(o1, d1b, "y' Mundur",  WARNA[2], "circle-open", "dash") %>%
    tr(o2, d2m, "y'' Maju",   WARNA[3], "circle",      "solid") %>%
    tr(o2, d2b, "y'' Mundur", WARNA[3], "circle-open", "dash") %>%
    layout(margin = MARGIN, title = jdl(sprintf("Konvergensi Turunan (x = %s)", fx_global(xv))),
           xaxis = list(title = sb("Orde beda yang dipakai"), automargin = TRUE, dtick = 1), yaxis = list(title = sb("Nilai turunan"), automargin = TRUE),
           legend = LEG)
}

# ============================================================================== #
#  ANTARMUKA                                                                     #
# ============================================================================== #
vt <- function(id) verbatimTextOutput(paste0("t_", id))

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background:linear-gradient(180deg,#fdf6f0 0%,#eef6ef 100%); background-attachment:fixed; }
    .hero { background:linear-gradient(100deg,#b71c1c 0%,#8e1b1b 45%,#1b5e20 100%); color:#fff;
            border-radius:12px; padding:18px 24px; margin:12px 0 16px 0; position:relative; overflow:hidden;
            box-shadow:0 3px 10px rgba(0,0,0,.18); border-bottom:5px dashed #ffd54f; }
    .hero h2 { margin:0; font-weight:800; letter-spacing:.3px; }
    .hero .sub { color:#ffe9b0; margin-top:4px; }
    .lampu { position:absolute; top:0; left:0; right:0; height:10px; background:
             repeating-linear-gradient(90deg,#ffd54f 0 14px,#ef5350 14px 28px,#66bb6a 28px 42px,#42a5f5 42px 56px); opacity:.9; }
    .salju { position:fixed; top:-30px; color:#fff; text-shadow:0 0 4px #90a4ae; opacity:.85;
             pointer-events:none; z-index:9999; animation-name:jatuh; animation-iteration-count:infinite;
             animation-timing-function:linear; }
    @keyframes jatuh { 0% { transform:translateY(0) translateX(0); } 50% { transform:translateY(55vh) translateX(25px); }
                       100% { transform:translateY(110vh) translateX(-15px); } }
    .well { background:#fff; border:1px solid #e3d5d5; border-top:4px solid #2e7d32; border-radius:10px; }
    h4 { color:#b71c1c; font-weight:700; }
    .btn-primary { background:#c62828; border-color:#b71c1c; font-weight:600; }
    .btn-primary:hover, .btn-primary:focus { background:#2e7d32; border-color:#1b5e20; }
    .btn-default { border-color:#2e7d32; color:#2e7d32; font-weight:600; }
    .btn-default:hover { background:#e8f5e9; color:#1b5e20; }
    .salam { text-align:center; margin-top:14px; color:#b71c1c; font-weight:700; }
    .nav-tabs > li.active > a, .nav-tabs > li.active > a:hover, .nav-tabs > li.active > a:focus
      { color:#b71c1c; border-top:3px solid #c62828; font-weight:700; }
    .nav-tabs > li > a { color:#2e7d32; }
    pre.shiny-text-output {
      white-space:pre !important; word-wrap:normal !important; overflow-x:auto;
      font-family:'Cascadia Mono','Consolas','DejaVu Sans Mono','Menlo','Courier New',monospace;
      font-size:12.5px; line-height:1.18; background:#fffdf9; border:1px solid #e3d5d5;
      border-left:4px solid #c62828; padding:12px;
    }
    .nav-tabs > li > a { padding:8px 12px; }
    .bantuan { font-size:12px; color:#777; margin-top:-6px; margin-bottom:10px; }
    .tab-content { padding-top:10px; }
  "))),
  lapply(1:28, function(i) span(class = "salju", HTML("&#10052;"),
         style = sprintf("left:%d%%; font-size:%dpx; animation-duration:%ds; animation-delay:-%ds;",
                         (i * 37) %% 100, 10 + (i * 7) %% 16, 9 + (i * 5) %% 9, (i * 3) %% 12))),
  div(class = "hero", div(class = "lampu"),
      h2(HTML("&#127876; Interpolasi dan Diferensiasi Numerik &#127876;")),
      div(class = "sub", "Metode Numerik - hitung interaktif dengan tabel dan grafik")),
  sidebarLayout(
    sidebarPanel(width = 3,
      h4("Data"),
      textAreaInput("x", "Nilai x", DEF$x, rows = 2, resize = "vertical"),
      textAreaInput("y", "Nilai y", DEF$y, rows = 2, resize = "vertical"),
      div(class = "bantuan", "Pisahkan dengan koma, spasi, atau baris baru. Desimal memakai titik. Minimal 3 dan maksimal 10 titik."),
      textInput("titik", "Titik evaluasi", DEF$titik),
      div(class = "bantuan", paste0("Boleh 1 sampai ", MAXT, " titik, contoh: 2.0, 0.5")),
      selectInput("pembanding", "Fungsi pembanding (dugaan fungsi asal)", c("Tidak ada", names(PEMBANDING)), "e^x"),
      numericInput("desimal", "Jumlah desimal hasil", 6, min = 2, max = 10, step = 1),
      checkboxInput("simbol", HTML("Pakai simbol &Delta; dan &nabla; (matikan bila tabel terlihat tidak sejajar)"), TRUE),
      actionButton("hitung", "Hitung", class = "btn-primary", width = "100%"),
      div(style = "height:8px"),
      actionButton("contoh", "Pakai data contoh", width = "100%"),
      div(class = "salam", HTML("&#127877; Selamat Natal &amp; Tahun Baru &#10024;"))
    ),
    mainPanel(width = 9,
      uiOutput("catatan"),
      tabsetPanel(id = "utama",
        tabPanel("Data", br(), vt("data")),
        tabPanel("A. Interpolasi", br(),
          tabsetPanel(
            tabPanel("A.1 Newton Maju", br(), vt("A1")),
            tabPanel("A.2 Newton Mundur", br(), vt("A2")),
            tabPanel("A.3 Newton Umum", br(), vt("A3")),
            tabPanel("A.4 Lagrange", br(), vt("A4")),
            tabPanel("A.5 Gauss Maju", br(), vt("A5")),
            tabPanel("A.6 Gauss Mundur", br(), vt("A6")),
            tabPanel("A.7 Stirling", br(), vt("A7")),
            tabPanel("A.8 Rekapitulasi", br(), vt("A8")),
            tabPanel("A.9 Galat", br(), vt("A9")))),
        tabPanel("B. Diferensiasi", br(), vt("B0"),
          tabsetPanel(
            tabPanel("B.1 y' Maju", br(), vt("B1")),
            tabPanel("B.2 y' Mundur", br(), vt("B2")),
            tabPanel("B.3 y'' Maju", br(), vt("B3")),
            tabPanel("B.4 y'' Mundur", br(), vt("B4")),
            tabPanel("B.5 Rekapitulasi", br(), vt("B5")),
            tabPanel("B.6 Pengaruh Orde", br(), vt("B6")))),
        tabPanel("Grafik", br(),
          tabsetPanel(
            tabPanel("Kurva Polinom", br(), plotlyOutput("g1", height = "520px")),
            tabPanel("Konvergensi Suku", br(), uiOutput("ui_konv")),
            tabPanel("Perbandingan Galat", br(), plotlyOutput("g4", height = "520px")),
            tabPanel("Kurva Turunan", br(), plotlyOutput("g5", height = "520px")),
            tabPanel("Konvergensi Turunan", br(), uiOutput("ui_kturun"))))
      )
    )
  )
)

# ============================================================================== #
#  SERVER                                                                        #
# ============================================================================== #
server <- function(input, output, session) {

  param <- reactiveVal(list(x = DEF$x, y = DEF$y, titik = DEF$titik, pemb = "e^x", des = 6, simbol = TRUE))

  observeEvent(input$hitung, {
    param(list(x = input$x, y = input$y, titik = input$titik, pemb = input$pembanding,
               des = input$desimal, simbol = input$simbol))
  })
  observeEvent(input$contoh, {
    updateTextAreaInput(session, "x", value = DEF$x)
    updateTextAreaInput(session, "y", value = DEF$y)
    updateTextInput(session, "titik", value = DEF$titik)
    updateSelectInput(session, "pembanding", selected = "e^x")
    param(list(x = DEF$x, y = DEF$y, titik = DEF$titik, pemb = "e^x",
               des = if (is.null(input$desimal) || is.na(input$desimal)) 6 else input$desimal,
               simbol = isTRUE(input$simbol)))
  })

  model <- reactive({
    p  <- param()
    xs <- parse_angka(p$x); ys <- parse_angka(p$y); ts <- parse_angka(p$titik)
    validate(
      need(length(xs) >= 3, "Data x minimal 3 titik."),
      need(length(xs) <= 10, "Data x maksimal 10 titik."),
      need(!anyNA(xs) && !anyNA(ys) && !anyNA(ts),
           "Ada isian yang bukan angka. Pisahkan dengan koma/spasi dan gunakan titik sebagai desimal."),
      need(length(xs) == length(ys), paste0("Banyak x (", length(xs), ") harus sama dengan banyak y (", length(ys), ").")),
      need(!anyDuplicated(xs), "Nilai x tidak boleh ada yang kembar."),
      need(length(ts) >= 1 && length(ts) <= MAXT, paste0("Isi 1 sampai ", MAXT, " titik evaluasi."))
    )
    o  <- order(xs); xs <- xs[o]; ys <- ys[o]
    fb <- if (p$pemb == "Tidak ada") NULL else PEMBANDING[[p$pemb]]
    des <- if (is.null(p$des) || is.na(p$des)) 6 else max(2, min(10, round(p$des)))
    engine(xs, ys, ts, fb, DESIMAL = des, SIMBOL = isTRUE(p$simbol))
  })

  output$catatan <- renderUI({
    e <- model(); psn <- character(0)
    if (!e$sama) psn <- c(psn, "Jarak antar titik x tidak seragam: hanya Newton Umum dan Lagrange yang dihitung, dan Newton Maju/Mundur, Gauss, Stirling serta turunan beda hingga tidak tersedia.")
    if (e$sama && !e$ganjil) psn <- c(psn, "Jumlah titik genap: interpolasi Stirling tidak tersedia (memerlukan jumlah titik ganjil). Gauss Maju dan Gauss Mundur memakai titik pusat yang berbeda.")
    if (any(!e$dalam)) psn <- c(psn, paste0("Titik evaluasi x = ", paste(fx_global(e$titik[!e$dalam]), collapse = ", "),
                                           " berada di luar rentang data (ekstrapolasi), hasilnya kurang andal."))
    tagList(lapply(psn, function(m) div(class = "alert alert-warning", style = "padding:8px 12px; margin-bottom:8px;", m)))
  })

  for (id in c("data", paste0("A", 1:9), "B0", paste0("B", 1:6))) local({
    i <- id
    output[[paste0("t_", i)]] <- renderText({ model()$teks(i) })
  })

  output$g1 <- renderPlotly(g_kurva(model()))
  output$g4 <- renderPlotly(g_galat(model()))
  output$g5 <- renderPlotly(g_turunan(model()))

  output$ui_konv <- renderUI({
    e <- model()
    tagList(lapply(seq_along(e$titik), function(k) plotlyOutput(paste0("konv", k), height = "480px")))
  })
  output$ui_kturun <- renderUI({
    e <- model()
    tagList(lapply(seq_along(e$titik), function(k) plotlyOutput(paste0("kturun", k), height = "480px")))
  })
  for (k in seq_len(MAXT)) local({
    kk <- k
    output[[paste0("konv", kk)]]   <- renderPlotly({ e <- model(); req(kk <= length(e$titik)); g_konv_suku(e, kk) })
    output[[paste0("kturun", kk)]] <- renderPlotly({ e <- model(); req(kk <= length(e$titik)); g_konv_turunan(e, kk) })
  })
}

shinyApp(ui, server)
