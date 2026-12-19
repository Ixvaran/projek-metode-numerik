# NUMERIKA • Ekstrak rumus dari app.R untuk satu titik evaluasi
hitung <- function(y, titik) {
  x <- c(0.1, 0.6, 1.1, 1.6, 2.1)
  n <- length(x); h <- 0.5; pc <- 3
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

  suku_maju <- function(xv) {
    s <- (xv - x[1]) / h; k <- 0:(n - 1)
    list(s = s,
         faktor = vapply(k, function(i) prod(s - seq_len(i) + 1) / factorial(i), 0),
         beda   = vapply(k, function(i) D[1, i + 1], 0))
  }
  suku_mundur <- function(xv) {
    s <- (xv - x[n]) / h; k <- 0:(n - 1)
    list(s = s,
         faktor = vapply(k, function(i) prod(s + seq_len(i) - 1) / factorial(i), 0),
         beda   = vapply(k, function(i) D[n - i, i + 1], 0))
  }
  suku_newton_umum <- function(xv) {
    k <- 0:(n - 1)
    list(s = NULL,
         faktor = vapply(k, function(i) prod(xv - x[seq_len(i)]), 0),
         beda   = DD[1, k + 1])
  }
  suku_lagrange <- function(xv) {
    L <- vapply(seq_len(n), function(i) prod((xv - x[-i]) / (x[i] - x[-i])), 0)
    list(s = NULL,
         faktor = L, beda = y)
  }
  U_MAJU   <- c(0, as.vector(rbind(1:n, -(1:n))))
  U_MUNDUR <- c(0, as.vector(rbind(-(1:n), 1:n)))
  suku_gauss_maju <- function(xv) {
    s <- (xv - x[pc]) / h; k <- 0:(n - 1); rel <- -(k %/% 2)
    list(s = s,
         faktor = vapply(k, function(i) prod(s - U_MAJU[seq_len(i)]) / factorial(i), 0),
         beda   = mapply(function(i, r) D[pc + r, i + 1], k, rel))
  }
  suku_gauss_mundur <- function(xv) {
    s <- (xv - x[pc]) / h; k <- 0:(n - 1); rel <- -ceiling(k / 2)
    list(s = s,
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
    list(s = s, faktor = vapply(k, fk, 0), beda = vapply(k, bk, 0))
  }

  FUN_INTERP <- list("Newton Maju"                  = suku_maju,
                     "Newton Mundur"                = suku_mundur,
                     "Newton Umum (Beda Terbagi)"   = suku_newton_umum,
                     "Lagrange"                     = suku_lagrange,
                     "Gauss Maju"                   = suku_gauss_maju,
                     "Gauss Mundur"                 = suku_gauss_mundur,
                     "Stirling"                     = suku_stirling)
  nilai_interp <- function(fn, xv) { r <- fn(xv); sum(r$faktor * r$beda) }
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

  c(vapply(FUN_INTERP, nilai_interp, 0, xv = titik),
    turunan(1, 'maju', titik), turunan(2, 'maju', titik))
}
