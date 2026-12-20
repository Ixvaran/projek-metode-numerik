# Ekstrak fungsi dari sumber Shiny tanpa menjalankan UI atau mengubah keluaran proyek.R.
src <- readLines("public/r/app.R", warn=FALSE, encoding="UTF-8")
blok <- function(a,b) {
  awal <- grep(a,src); akhir <- grep(b,src)
  stopifnot(length(awal)==1, length(akhir)==1, awal<akhir)
  src[awal:(akhir-1)]
}
kode <- c("# Dibuat dari app.R dan tests/bridge.R oleh tests/reference.R.",
          blok("^MAXT <-","^fx_global <-"), blok("^rentang_x <-","^jdl +<-"),
          readLines("tests/bridge.R"))
kode <- trimws(kode, which = "right")
eval(parse(text=kode))
x <- parse_angka(DEF$x); y <- parse_angka(DEF$y); t <- parse_angka(DEF$titik)
m <- engine(x,y,t)
v <- cbind(t, m$poli(t), m$poli1(t), m$poli2(t))
for (i in seq_along(t))
  stopifnot(max(abs(hitung(y,t[i])-c(rep(v[i,2],7),v[i,3:4]))) < 1e-12)
contoh <- kalkulator(x,y,t,1,6,TRUE)
for(n in 3:10) for (acak in c(FALSE,TRUE)) {
  u <- rev(seq_len(n))
  if (acak) u[1] <- n+1
  hasil <- kalkulator(u,u^2,1:8,n-2,8,FALSE)
  stopifnot(length(strsplit(hasil,intToUtf8(30))[[1]])==19)
}
writeLines(kode,"public/r/hitung.R")
writeLines(contoh,"src/contoh.txt")
jsonlite::write_json(unname(round(v,10)), "src/results.json", digits=10, pretty=TRUE)
print(v)
