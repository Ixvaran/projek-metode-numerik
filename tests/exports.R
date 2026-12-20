# Jalankan dari akar repo. Isolasi skrip yang membersihkan ruang kerja dan menulis PNG.
export <- function() {
  dest <- normalizePath("public/r")
  group <- jsonlite::read_json("src/kelompok.json", simplifyVector = TRUE)
  expected <- jsonlite::read_json("src/results.json", simplifyVector = TRUE)
  work <- tempfile()
  dir.create(work)
  old <- setwd(work)
  on.exit({ setwd(old); unlink(work, recursive=TRUE) })
  r <- new.env()
  lines <- capture.output(source(file.path(dest, "proyek.R"), local=r, encoding="UTF-8"))
  stopifnot(identical(r$KELOMPOK, group$anggota), identical(r$DOSEN, group$dosen),
            identical(paste("Statistika",r$KELAS),group$kelas),
            max(abs(sweep(r$HASIL, 2, expected[,2]))) < 1e-12)
  for (i in 1:2) for (direction in c("maju","mundur")) {
    values <- vapply(expected[,1], function(t) r$turunan(i, direction, t), 0)
    stopifnot(max(abs(values - expected[,i+2])) < 1e-12)
  }
  png("grafik.png",width=3600,height=1800,res=210)
  r$buat_grafik()
  dev.off()
  files <- list.files("Grafik_Output",full.names=TRUE)
  stopifnot(length(files)==6, all(file.size(files)>10000))
  writeLines(trimws(lines,which="right"),file.path(dest,"hasil.txt"))
  stopifnot(file.copy("grafik.png",dest,overwrite=TRUE),
            all(file.copy(files,file.path(dest,"grafik"),overwrite=TRUE)))
}
export()
