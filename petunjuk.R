# Kode R petunjuk — buku1-dasar
# Diekstrak otomatis dari petunjuk.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript petunjuk.R

## -----------------------------------------------------------------------------
#| include: false
versi_r <- paste(R.version$major, R.version$minor, sep = ".")
versi_paket <- function(p) as.character(utils::packageVersion(p))

