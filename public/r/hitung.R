# Dibuat dari app.R dan tests/bridge.R oleh tests/reference.R.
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
rentang_x <- function(e) {
  r <- range(c(e$x, e$titik)); pd <- 0.05 * diff(r)
  seq(r[1] - pd, r[2] + pd, length.out = 400)
}

# Antarmuka untuk latihan lima titik dan kalkulator bebas.
hitung <- function(y, titik) {
  e <- engine(parse_angka(DEF$x), y, titik)
  c(e$HASIL[, 1], e$turunan(1, "maju", titik), e$turunan(2, "maju", titik))
}

kalkulator <- function(x, y, titik, pemb, des, simbol) {
  stopifnot(length(x) %in% 3:10, length(x) == length(y), !anyDuplicated(x),
            length(titik) %in% seq_len(MAXT), all(is.finite(c(x,y,titik))))
  o <- order(x)
  fb <- if (pemb == 0) NULL else PEMBANDING[[pemb]]
  e <- engine(x[o], y[o], titik, fb, DESIMAL = des, SIMBOL = simbol)
  xs <- sort(unique(c(rentang_x(e), x, titik)))
  # Tiap seri numerik dikirim sebagai satu baris, tanpa paket tambahan di WebR.
  seri <- list(x=e$x, y=e$y, t=titik, sama=as.numeric(e$sama), xs=xs,
               p=e$poli(xs), d1=e$poli1(xs), d2=e$poli2(xs),
               pt=e$poli(titik), dt=e$poli1(titik), ddt=e$poli2(titik))
  if (!is.null(fb)) seri$ref <- suppressWarnings(fb$f(xs))
  for (k in seq_along(titik)) {
    t <- titik[k]
    for (nm in names(e$MET)) {
      r <- e$MET[[nm]](t)
      seri[[paste(k,nm)]] <- cumsum(r$faktor * r$beda)
    }
    seri[[paste(k,"galat")]] <- rowMeans(log10(pmax(e$galat_grafik(t), 1e-15)))
    if (e$sama) for (p in 1:2) for (arah in c("maju","mundur"))
      seri[[paste(k,p,arah)]] <- vapply(p:(e$n-1), function(j) e$turunan(p,arah,t,j), 0)
  }
  angka <- vapply(names(seri), function(nm) {
    v <- seri[[nm]]
    if (nm != "ref" && any(!is.finite(v))) stop("Rentang angka terlalu besar.")
    paste(nm, paste(ifelse(is.finite(v),sprintf("%.17g",v),"null"),collapse=","),sep="=")
  }, "")
  paste(c(paste(angka,collapse="\n"), paste(names(e$MET), collapse="\n"),
          vapply(names(e$SEC), e$teks, "")), collapse=intToUtf8(30))
}
