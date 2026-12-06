# Kode R bab04 — buku1-dasar
# Diekstrak otomatis dari bab04.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab04.R

## -----------------------------------------------------------------------------
#| label: setup-bab04
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "\u2212", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
ilmiah <- function(x, d = 2) {
  e <- floor(log10(abs(x)))
  paste0(angka(x / 10^e, d), " × 10^", sub("-", "−", e), "^")
}
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)


## \begin{tikzpicture}[font=\footnotesize,
##   kotak/.style={draw=#1, fill=#1!12, line width=0.9pt, rounded corners=2pt,
##                 align=center, text width=4.9cm, minimum height=1.1cm},
##   panah/.style={-{Stealth[length=2.2mm]}, line width=0.9pt, seriabu}]
##   \node[kotak=seriabu, text width=8.4cm] (tanya)
##     {Pertanyaan atasan:\\ apakah pengangguran kabupaten lebih tinggi daripada angka nasional?};
##   \node[kotak=serisawo, below left=1.0cm and -2.45cm of tanya] (nasional)
##     {Angka nasional yang sudah terbit:\\ 4,85\%};
##   \node[kotak=seribata, below right=1.0cm and -2.45cm of tanya] (survei)
##     {Survei kecil kabupaten:\\ 14 dari 200 responden menganggur};
##   \node[kotak=seritoska, below=1.0cm of $(nasional)!0.5!(survei)$, text width=8.4cm] (hasil)
##     {Satu pernyataan peluang:\\ seberapa yakin tingkat pengangguran melebihi angka nasional};
##   \draw[panah] (tanya) -- (nasional);
##   \draw[panah] (tanya) -- (survei);
##   \draw[panah] (nasional) -- (hasil);
##   \draw[panah] (survei) -- (hasil);
##   \node[font=\scriptsize, text=seriabu, anchor=north east] at ($(hasil.south east)+(0,-0.15)$) {Kisah rekaan};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: laplace
perempuan_paris <- 241945
laki_paris <- 251527
n_paris <- perempuan_paris + laki_paris
a_paris <- perempuan_paris + 1
b_paris <- laki_paris + 1

a_paris / (a_paris + b_paris)                      # rata-rata posterior
qbeta(c(0.025, 0.975), a_paris, b_paris)           # interval 95%
pbeta(0.5, a_paris, b_paris, lower.tail = FALSE)   # P(theta >= 0,5)


## -----------------------------------------------------------------------------
#| label: data-fig-kompromi
#| include: false
n_grid <- round(10^seq(1, 4, length.out = 60))
a_k <- 4.85
b_k <- 95.15
p_sampel <- 0.07
rerata_post <- (a_k + p_sampel * n_grid) / (a_k + b_k + n_grid)
kompromi <- data.frame(
  n = n_grid, rerata = rerata_post,
  bobot_prior = (a_k + b_k) / (a_k + b_k + n_grid),
  rerata_prior = a_k / (a_k + b_k), p_sampel = p_sampel
)
arrow::write_parquet(kompromi, "data-gambar/bab04-kompromi.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab04-kompromi.parquet")
## fig, ax = plt.subplots()
## ax.plot(d["n"], d["rerata"], color=TOSKA, linewidth=2,
##         label="Rata-rata posterior")
## ax.axhline(d["rerata_prior"][0], color=SAWO, linestyle="--",
##            label="Rata-rata prior")
## ax.axhline(d["p_sampel"][0], color=BATA, linestyle=":",
##            label="Proporsi sampel")
## ax.set_xscale("log")
## ax.set_xlabel("Ukuran sampel $n$ (skala logaritma)")
## ax.set_ylabel(r"$\theta$")
## koma_desimal(ax, "y")
## ax.legend()
## tampil(fig, "bab04-kompromi")

## -----------------------------------------------------------------------------
#| label: prior-tpt
tpt_nasional <- 0.0485   # TPT Agustus 2025 (BPS, BRS 5 November 2025)
bobot_prior <- 100
a0 <- tpt_nasional * bobot_prior
b0 <- (1 - tpt_nasional) * bobot_prior
c(a0 = a0, b0 = b0)


## \begin{tikzpicture}[font=\small]
##   \node[const] (a) {$a$};
##   \node[const, right=1.2cm of a] (b) {$b$};
##   \node[latent, below=0.9cm of $(a)!0.5!(b)$, draw=seritoska,
##         line width=1.1pt, minimum size=10mm] (theta) {$\theta$};
##   \node[obs, below=1.0cm of theta, fill=seriabu!25, draw=seriabu,
##         minimum size=10mm] (y) {$y$};
##   \node[const, left=1.0cm of y] (n) {$n$};
##   \edge {a, b} {theta};
##   \edge {theta, n} {y};
##   \node[right=0.4cm of theta, align=left, font=\footnotesize,
##         text=seritoska] {$\theta \sim \mathrm{Beta}(a, b)$};
##   \node[right=0.4cm of y, align=left, font=\footnotesize,
##         text=seriabu] {$y \mid \theta \sim \mathrm{Binomial}(n, \theta)$};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: posterior-tpt
n_survei <- 200
y_survei <- 14
a1 <- a0 + y_survei
b1 <- b0 + n_survei - y_survei

rerata_post <- a1 / (a1 + b1)
interval_post <- qbeta(c(0.025, 0.975), a1, b1)
p_lebih_tinggi <- pbeta(tpt_nasional, a1, b1, lower.tail = FALSE)
c(rerata = rerata_post, bawah = interval_post[1],
  atas = interval_post[2], p_lebih_tinggi = p_lebih_tinggi)


## -----------------------------------------------------------------------------
#| label: data-fig-data-semu
#| include: false
semu <- data.frame(
  baris = c("Prior (pengamatan khayal)", "Survei (pengamatan nyata)",
            "Posterior (jumlah keduanya)"),
  penganggur = c(a0, y_survei, a1),
  bukan = c(b0, n_survei - y_survei, b1)
)
semu$ket <- sprintf("%s dari %s", angka(semu$penganggur, 2),
                    angka(semu$penganggur + semu$bukan, 0))
arrow::write_parquet(semu, "data-gambar/bab04-data-semu.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab04-data-semu.parquet")
## fig, ax = plt.subplots(figsize=(5.2, 2.6))
## y = list(range(len(d)))[::-1]
## ax.barh(y, d["penganggur"], color=BATA, height=0.55, label="Penganggur")
## ax.barh(y, d["bukan"], left=d["penganggur"], color=TOSKA, alpha=0.35,
##         height=0.55, label="Bukan penganggur")
## for yi, tot, ket in zip(y, d["penganggur"] + d["bukan"], d["ket"]):
##     ax.text(tot, yi + 0.33, ket + " menganggur", va="bottom",
##             ha="left" if tot < 150 else "right", fontsize=8.5)
## ax.set_yticks(y)
## ax.set_yticklabels(d["baris"])
## ax.set_xlim(0, 330)
## ax.set_ylim(-0.5, 2.95)
## ax.set_xlabel("Banyaknya pengamatan")
## ax.grid(axis="y", visible=False)
## koma_desimal(ax, "x")
## ax.legend(loc="upper center", fontsize=8.5, ncol=2,
##           bbox_to_anchor=(0.4, -0.32))
## tampil(fig, "bab04-data-semu")

## -----------------------------------------------------------------------------
#| label: data-fig-prior-posterior
#| include: false
grid_t <- seq(0.001, 0.20, length.out = 600)
kurva <- data.frame(
  theta = rep(grid_t, 3),
  densitas = c(dbeta(grid_t, a0, b0),
               dbeta(grid_t, y_survei + 1, n_survei - y_survei + 1),
               dbeta(grid_t, a1, b1)),
  kurva = rep(c("Prior", "Likelihood (dinormalkan)", "Posterior"),
              each = length(grid_t)),
  tpt = tpt_nasional,
  modus_prior = (a0 - 1) / (a0 + b0 - 2)
)
arrow::write_parquet(kurva, "data-gambar/bab04-prior-posterior.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab04-prior-posterior.parquet")
## gaya_garis = {"Prior": (SAWO, "--"),
##               "Likelihood (dinormalkan)": (BATA, ":"),
##               "Posterior": (TOSKA, "-")}
## fig, ax = plt.subplots()
## for nama, (warna, pola) in gaya_garis.items():
##     k = d[d["kurva"] == nama]
##     ax.plot(k["theta"], k["densitas"], color=warna, linestyle=pola,
##             linewidth=2, label=nama)
## ax.axvline(d["tpt"].iloc[0], color=ABU, linewidth=1)
## ax.axvline(d["modus_prior"].iloc[0], color=SAWO, linewidth=1,
##            linestyle=(0, (1, 2)))
## ax.set_xlabel(r"Tingkat pengangguran $\theta$")
## ax.set_ylabel("Densitas")
## koma_desimal(ax, "x")
## ax.legend()
## tampil(fig, "bab04-prior-posterior")

## -----------------------------------------------------------------------------
#| label: periksa-tpt
tak_ternormal <- function(t) {
  dbeta(t, a0, b0) * dbinom(y_survei, n_survei, t)
}
konstanta <- integrate(tak_ternormal, 0, 1)$value
rerata_numerik <- integrate(function(t) t * tak_ternormal(t),
                            0, 1)$value / konstanta
c(rumus = rerata_post, numerik = rerata_numerik)

theta_sampel <- rbeta(20000, a1, b1)
c(rumus = p_lebih_tinggi, simulasi = mean(theta_sampel > tpt_nasional))


## -----------------------------------------------------------------------------
#| label: tbl-kepekaan-tpt
#| tbl-cap: "Kepekaan posterior tingkat pengangguran terhadap pilihan prior"
ringkas_prior <- function(a, b) {
  a1 <- a + y_survei
  b1 <- b + n_survei - y_survei
  c(rerata = a1 / (a1 + b1),
    bawah = qbeta(0.025, a1, b1), atas = qbeta(0.975, a1, b1),
    p_lebih = pbeta(tpt_nasional, a1, b1, lower.tail = FALSE))
}
pilihan <- list(c(1, 1), c(a0, b0), 5 * c(a0, b0))
kepekaan <- as.data.frame(do.call(rbind, lapply(pilihan, function(p) {
  ringkas_prior(p[1], p[2])
})))
kepekaan <- cbind(
  Prior = c("Seragam, Beta(1, 1)", "TPT nasional, bobot 100",
            "TPT nasional, bobot 500"),
  kepekaan
)
knitr::kable(kepekaan, digits = c(0, 3, 3, 3, 2),
             format.args = list(decimal.mark = ","),
             col.names = c("Prior", "Rata-rata", "Batas bawah 95%",
                           "Batas atas 95%", "P(θ > TPT nasional)"))


## -----------------------------------------------------------------------------
#| label: bertahap
putaran <- data.frame(n = c(100, 100), y = c(8, 6))
a_t <- a0
b_t <- b0
for (i in seq_len(nrow(putaran))) {
  a_t <- a_t + putaran$y[i]
  b_t <- b_t + putaran$n[i] - putaran$y[i]
}
c(bertahap_a = a_t, sekaligus_a = a1,
  bertahap_b = b_t, sekaligus_b = b1)
all.equal(c(a_t, b_t), c(a1, b1))


## -----------------------------------------------------------------------------
#| label: data-fig-bertahap
#| include: false
grid_b <- seq(0.001, 0.2, length.out = 600)
a_p1 <- a0 + putaran$y[1]
b_p1 <- b0 + putaran$n[1] - putaran$y[1]
tahap <- c(sprintf("Prior Beta(%s; %s)", angka(a0, 2), angka(b0, 2)),
           sprintf("Setelah putaran 1: Beta(%s; %s)", angka(a_p1, 2),
                   angka(b_p1, 2)),
           sprintf("Setelah putaran 2: Beta(%s; %s)", angka(a_t, 2),
                   angka(b_t, 2)))
arrow::write_parquet(
  data.frame(theta = rep(grid_b, 3),
             densitas = c(dbeta(grid_b, a0, b0),
                          dbeta(grid_b, a_p1, b_p1),
                          dbeta(grid_b, a_t, b_t)),
             tahap = rep(tahap, each = length(grid_b))),
  "data-gambar/bab04-bertahap.parquet")
sb_tahap <- sqrt(c(a0 * b0 / ((a0 + b0)^2 * (a0 + b0 + 1)),
                   a_p1 * b_p1 / ((a_p1 + b_p1)^2 * (a_p1 + b_p1 + 1)),
                   a_t * b_t / ((a_t + b_t)^2 * (a_t + b_t + 1))))


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab04-bertahap.parquet")
## fig, ax = plt.subplots()
## for (nama, k), warna, pola in zip(d.groupby("tahap", sort=False),
##                                   [SAWO, BATA, TOSKA], ["--", ":", "-"]):
##     _ = ax.plot(k["theta"], k["densitas"], color=warna, linestyle=pola,
##                 linewidth=2, label=nama)
## ax.set_xlabel(r"Tingkat pengangguran $\theta$")
## ax.set_ylabel("Densitas")
## koma_desimal(ax)
## ax.legend(fontsize=8.5)
## tampil(fig, "bab04-bertahap")

## -----------------------------------------------------------------------------
#| label: sektor-posterior
data("CPS1985", package = "AER")
tab <- table(CPS1985$sector, CPS1985$union)
sektor <- data.frame(
  sektor = c("Manufaktur dan pertambangan", "Konstruksi", "Lainnya"),
  n = as.vector(rowSums(tab)), y = as.vector(tab[, "yes"])
)
sektor$a <- 1 + sektor$y
sektor$b <- 1 + sektor$n - sektor$y
sektor$rerata <- sektor$a / (sektor$a + sektor$b)
sektor$bawah <- qbeta(0.025, sektor$a, sektor$b)
sektor$atas <- qbeta(0.975, sektor$a, sektor$b)
sektor[, c("sektor", "n", "y", "rerata", "bawah", "atas")]
lebar <- sektor$atas - sektor$bawah


## -----------------------------------------------------------------------------
#| label: data-fig-sektor
#| include: false
grid_s <- seq(0.001, 0.7, length.out = 600)
kurva_satu <- function(i) {
  data.frame(theta = grid_s,
             densitas = dbeta(grid_s, sektor$a[i], sektor$b[i]),
             sektor = sprintf("%s (n = %d)", sektor$sektor[i],
                              sektor$n[i]))
}
kurva_sektor <- do.call(rbind, lapply(seq_len(nrow(sektor)),
                                      kurva_satu))
arrow::write_parquet(kurva_sektor, "data-gambar/bab04-sektor.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, PALET
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab04-sektor.parquet")
## fig, ax = plt.subplots()
## for warna, (nama, k) in zip(PALET, d.groupby("sektor", sort=False)):
##     ax.plot(k["theta"], k["densitas"], color=warna, linewidth=2,
##             label=nama)
## ax.set_xlabel(r"Proporsi pekerjaan berserikat $\theta$")
## ax.set_ylabel("Densitas posterior")
## koma_desimal(ax)
## ax.legend()
## tampil(fig, "bab04-sektor")
