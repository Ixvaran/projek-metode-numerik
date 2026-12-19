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
