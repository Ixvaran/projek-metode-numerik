# Jalankan dengan Rscript tests/reference.R dari direktori proyek.
source("public/r/app.R")
m <- bangun_model(x_default, y_default, t_default)
m$KELOMPOK <- kel_default
v <- cbind(t_default, m$poli(t_default), m$poli1(t_default), m$poli2(t_default))
stopifnot(all(abs(sweep(m$HASIL, 2, v[,2])) < 1e-12))
jsonlite::write_json(unname(round(v, 10)), "src/results.json", digits=10, pretty=TRUE)

# Salin perhitungan base R tanpa antarmuka Shiny atau kode laporan.
src <- readLines("public/r/app.R")
bagian <- function(start, stop) src[match(start, src):(match(stop, src) - 1)]
rumus <- c(bagian("beda_hingga <- function(v) {", "mask_kosong <- function() matrix(FALSE, n, n)"),
           bagian(grep("^FUN_INTERP <-",src,value=TRUE),grep("^HASIL <-",src,value=TRUE)),
           bagian(grep("^koef1 <-",src,value=TRUE),"laporan <- function() {"))
rumus <- rumus[!grepl("^#|^ *lab +=" ,rumus)]
# Hilangkan fungsi label Stirling karena WebR hanya membutuhkan angkanya.
rumus <- rumus[-which(rumus == "  lk <- function(i) {")[1] - (0:5)]
rumus <- sub('lab = vapply(k, lk, ""), ', '', rumus, fixed=TRUE)
writeLines(c("# NUMERIKA • Ekstrak rumus dari app.R untuk satu titik evaluasi",
             "hitung <- function(y, titik) {", "  x <- c(0.1, 0.6, 1.1, 1.6, 2.1)",
             "  n <- length(x); h <- 0.5; pc <- 3",
             trimws(paste0("  ",rumus), which="right"),
             "  c(vapply(FUN_INTERP, nilai_interp, 0, xv = titik),",
             "    turunan(1, 'maju', titik), turunan(2, 'maju', titik))", "}"),"public/r/hitung.R")
source("public/r/hitung.R")
for (i in seq_len(nrow(v))) {
  stopifnot(max(abs(hitung(y_default, v[i,1]) - c(rep(v[i,2],7),v[i,3:4]))) < 1e-12)
}
print(v)
writeLines(capture.output(m$laporan()),"public/r/hasil.txt")
png("public/r/grafik.png",width=3000,height=1200,res=220)
m$buat_grafik()
dev.off()
