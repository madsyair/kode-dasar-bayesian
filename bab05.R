# Kode R bab05 — buku1-dasar
# Diekstrak otomatis dari bab05.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab05.R

## -----------------------------------------------------------------------------
#| label: setup-bab05
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "\u2212", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
selang <- function(x, d = 1) {
  paste0("[", angka(x[1], d), "; ", angka(x[2], d), "]")
}
huruf <- function(i) {
  c("satu", "dua", "tiga", "empat", "lima", "enam", "tujuh",
    "delapan", "sembilan")[i]
}
urutan <- function(i) {
  ifelse(i == 1, "pertama", paste0("ke", huruf(i)))
}
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)


## \begin{tikzpicture}[font=\footnotesize,
##   baris/.style={draw=#1, fill=#1!12, line width=0.9pt, rounded corners=2pt,
##                 align=left, text width=4.6cm, minimum height=0.95cm},
##   sisi/.style={font=\footnotesize, text=seriabu, align=left, text width=4.2cm}]
##   \node[baris=seribata] (atas) {Puncak daftar:\\ kecamatan kecil};
##   \node[baris=seriabu, below=0.45cm of atas] (tengah) {Tengah daftar:\\ kecamatan besar};
##   \node[baris=serisawo, below=0.45cm of tengah] (bawah) {Dasar daftar:\\ kecamatan kecil lain};
##   \node[sisi, right=0.4cm of atas] {Penduduk beberapa ribu jiwa, hanya satu kasus};
##   \node[sisi, right=0.4cm of tengah] {Kasus jauh lebih banyak,\\ laju tampak biasa saja};
##   \node[sisi, right=0.4cm of bawah] {Penduduk beberapa ribu jiwa, tanpa satu kasus pun};
##   \draw[-{Stealth[length=2.2mm]}, line width=0.9pt, seriabu]
##     ([xshift=-0.5cm]atas.north west) -- ([xshift=-0.5cm]bawah.south west)
##     node[midway, left, rotate=90, anchor=south, font=\scriptsize] {laju mentah menurun};
##   \node[font=\scriptsize, text=seriabu, anchor=north west] at ($(bawah.south west)+(0,-0.15)$) {Cerita rekaan};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: asma
a_asma <- 3
b_asma <- 5
c(rerata = a_asma / b_asma, modus = (a_asma - 1) / b_asma,
  kuantil_975 = qgamma(0.975, a_asma, b_asma))

# Satu tahun: 3 kematian, eksposur 2 (200.000 penduduk)
post_1 <- c(a_asma + 3, b_asma + 2)
c(rerata = post_1[1] / post_1[2],
  p_lebih_1 = pgamma(1, post_1[1], post_1[2], lower.tail = FALSE))

# Sepuluh tahun: 30 kematian, eksposur 20
post_10 <- c(a_asma + 30, b_asma + 20)
c(rerata = post_10[1] / post_10[2],
  p_lebih_1 = pgamma(1, post_10[1], post_10[2], lower.tail = FALSE))


## -----------------------------------------------------------------------------
#| label: data-fig-asma
#| include: false
grid_a <- seq(0, 3, length.out = 601)
arrow::write_parquet(
  data.frame(
    theta = rep(grid_a, 3),
    densitas = c(dgamma(grid_a, a_asma, b_asma),
                 dgamma(grid_a, post_1[1], post_1[2]),
                 dgamma(grid_a, post_10[1], post_10[2])),
    kurva = rep(c("Prior Gamma(3, 5)", "Posterior 1 tahun",
                  "Posterior 10 tahun"), each = length(grid_a)),
    laju_mentah = 3 / 2),
  "data-gambar/bab05-asma.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA
## from gaya_gambar import ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab05-asma.parquet")
## warna = {"Prior Gamma(3, 5)": SAWO, "Posterior 1 tahun": BATA,
##          "Posterior 10 tahun": TOSKA}
## fig, ax = plt.subplots()
## for nama, w in warna.items():
##     k = d[d["kurva"] == nama]
##     _ = ax.plot(k["theta"], k["densitas"], color=w, linewidth=2,
##                 label=nama)
## _ = ax.axvline(d["laju_mentah"].iloc[0], color=ABU, linestyle="--",
##                linewidth=1)
## ax.set_xlabel(r"Laju kematian $\theta$ per 100.000 penduduk per tahun")
## ax.set_ylabel("Densitas")
## koma_desimal(ax, "x")
## koma_desimal(ax, "y")
## ax.legend()
## tampil(fig, "bab05-asma")

## -----------------------------------------------------------------------------
#| label: data-kecamatan
n_kec <- 40
penduduk <- round(exp(runif(n_kec, log(5000), log(300000))), -2)
eksposur <- penduduk / 1e5        # satuan 100.000 penduduk-tahun
laju_benar <- rgamma(n_kec, shape = 20, rate = 2)
kasus <- rpois(n_kec, eksposur * laju_benar)
laju_mentah <- kasus / eksposur
summary(penduduk)
c(kecamatan_tanpa_kasus = sum(kasus == 0),
  laju_mentah_min = min(laju_mentah),
  laju_mentah_maks = max(laju_mentah))


## \begin{tikzpicture}[font=\small]
##   \node[const] (a) {$a$};
##   \node[const, right=1.2cm of a] (b) {$b$};
##   \node[latent, below=0.9cm of $(a)!0.5!(b)$, draw=seritoska,
##         line width=1.1pt, minimum size=10mm] (theta) {$\theta_j$};
##   \node[obs, below=1.0cm of theta, fill=seriabu!25, draw=seriabu,
##         minimum size=10mm] (y) {$y_j$};
##   \node[const, left=1.0cm of y] (x) {$x_j$};
##   \edge {a, b} {theta};
##   \edge {theta, x} {y};
##   \plate[inner sep=0.25cm, draw=seriabu] {kec} {(theta)(y)(x)}
##     {$j = 1, \dots, 40$};
##   \node[right=0.6cm of theta, align=left, font=\footnotesize,
##         text=seritoska] {$\theta_j \sim \mathrm{Gamma}(a, b)$};
##   \node[right=0.6cm of y, align=left, font=\footnotesize,
##         text=seriabu] {$y_j \mid \theta_j \sim \mathrm{Poisson}(x_j\theta_j)$};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: posterior-kecamatan
a0 <- 20
b0 <- 2
a_post <- a0 + kasus
b_post <- b0 + eksposur
rerata_post <- a_post / b_post
bawah <- qgamma(0.025, a_post, b_post)
atas <- qgamma(0.975, a_post, b_post)
bobot_prior <- b0 / (b0 + eksposur)
range(rerata_post)
range(bobot_prior)


## -----------------------------------------------------------------------------
#| label: tbl-mentah-tertinggi
#| tbl-cap: "Lima kecamatan dengan laju mentah tertinggi"
lima <- order(laju_mentah, decreasing = TRUE)[1:5]
knitr::kable(
  data.frame(penduduk = penduduk[lima], kasus = kasus[lima],
             mentah = laju_mentah[lima], rerata = rerata_post[lima],
             bawah = bawah[lima], atas = atas[lima],
             benar = laju_benar[lima]),
  digits = 1, format.args = list(decimal.mark = ",", big.mark = "."),
  col.names = c("Penduduk", "Kasus", "Mentah", "Posterior",
                "Bawah", "Atas", "Benar"))


## -----------------------------------------------------------------------------
#| label: data-fig-kecamatan
#| include: false
arrow::write_parquet(
  data.frame(penduduk = penduduk, mentah = laju_mentah,
             posterior = rerata_post, benar = laju_benar,
             rerata_prior = a0 / b0),
  "data-gambar/bab05-kecamatan.parquet")


## -----------------------------------------------------------------------------
#| label: data-fig-eksposur-semu
#| include: false
kecil <- which.min(penduduk)
besar <- which.max(penduduk)
semu_x <- data.frame(
  baris = c("Kecamatan terkecil", "Kecamatan terbesar"),
  prior = rep(b0, 2),
  data = eksposur[c(kecil, besar)],
  bobot = bobot_prior[c(kecil, besar)]
)
arrow::write_parquet(semu_x, "data-gambar/bab05-eksposur-semu.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab05-eksposur-semu.parquet")
## fig, ax = plt.subplots(figsize=(5.2, 2.2))
## y = [1, 0]
## ax.barh(y, d["prior"], color=SAWO, height=0.5, label="Eksposur semu prior")
## ax.barh(y, d["data"], left=d["prior"], color=TOSKA, alpha=0.6,
##         height=0.5, label="Eksposur data")
## for yi, p, x, w in zip(y, d["prior"], d["data"], d["bobot"]):
##     ax.text(p + x + 0.08, yi,
##             "bobot prior " + f"{w:.2f}".replace(".", ","),
##             va="center", fontsize=8.5)
## ax.set_yticks(y)
## ax.set_yticklabels(d["baris"])
## ax.set_xlim(0, 7)
## ax.set_ylim(-0.5, 1.5)
## ax.set_xlabel("Eksposur (100.000 penduduk-tahun)")
## ax.grid(axis="y", visible=False)
## koma_desimal(ax, "x")
## ax.legend(loc="upper center", fontsize=8.5, ncol=2,
##           bbox_to_anchor=(0.45, -0.55))
## tampil(fig, "bab05-eksposur-semu")

## -----------------------------------------------------------------------------
#| label: periksa-numerik
j <- lima[1]
inti <- function(t) {
  dgamma(t, a0, b0) * dpois(kasus[j], eksposur[j] * t)
}
konstanta <- integrate(inti, 0, Inf)$value
rerata_num <- integrate(function(t) t * inti(t), 0, Inf)$value /
  konstanta
c(rumus = rerata_post[j], numerik = rerata_num)


## \begin{tikzpicture}[font=\footnotesize,
##   kotak/.style={draw=#1, fill=#1!12, line width=0.9pt, rounded corners=2pt,
##                 align=center, text width=3.6cm, minimum height=1.3cm},
##   panah/.style={-{Stealth[length=2.2mm]}, line width=0.9pt, seriabu}]
##   \node[kotak=seritoska] (satu) {Tahap 1: pilih laju\\ $\theta \sim \mathrm{Gamma}(a, b)$};
##   \node[kotak=seribata, right=1.1cm of satu] (dua) {Tahap 2: bangkitkan cacahan\\ $y \mid \theta \sim \mathrm{Poisson}(x\theta)$};
##   \node[kotak=seriabu, right=1.1cm of dua] (hasil) {Hasil: cacahan $y$ saja\\ binomial negatif};
##   \draw[panah] (satu) -- (dua);
##   \draw[panah] (dua) -- (hasil);
##   \node[font=\scriptsize, text=seriabu, below=0.15cm of hasil, text width=3.6cm, align=center]
##     {$\mathrm{size} = a$, $p = b / (b + x)$};
##   \node[font=\scriptsize, text=seriabu, below=0.15cm of satu, text width=3.6cm, align=center]
##     {laju $\theta$ tidak dicatat};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: periksa-prediktif
k <- which.min(penduduk)
laju_tiruan <- rgamma(20000, a0, b0)
y_tiruan <- rpois(20000, eksposur[k] * laju_tiruan)
rbind(
  simulasi = sapply(0:3, function(v) mean(y_tiruan == v)),
  rumus = dnbinom(0:3, size = a0, prob = b0 / (b0 + eksposur[k]))
)


## -----------------------------------------------------------------------------
#| label: periksa-janggal
p_atas <- pnbinom(kasus - 1, size = a0, prob = b0 / (b0 + eksposur),
                  lower.tail = FALSE)
round(p_atas[j], 3)
janggal <- which(p_atas < 0.05)
data.frame(penduduk = penduduk[janggal], kasus = kasus[janggal],
           peluang = round(p_atas[janggal], 3))
stopifnot(p_atas[j] > 0.05, length(janggal) > 0)


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab05-kecamatan.parquet")
## fig, (kiri, kanan) = plt.subplots(1, 2, sharey=True,
##                                   figsize=(LEBAR, 3.0))
## for ax, kolom, warna, judul in [(kiri, "mentah", BATA, "Laju mentah"),
##                                 (kanan, "posterior", TOSKA,
##                                  "Rata-rata posterior")]:
##     _ = ax.scatter(d["penduduk"], d[kolom], color=warna, s=18)
##     _ = ax.axhline(d["rerata_prior"].iloc[0], color=ABU,
##                    linestyle="--", linewidth=1)
##     ax.set_xscale("log")
##     ax.set_title(judul, loc="left")
##     ax.set_xlabel("Penduduk (skala logaritma)")
## kiri.set_ylabel("Kasus per 100.000 penduduk")
## koma_desimal(kiri, "y")
## label_panel((kiri, kanan))
## fig.tight_layout()
## tampil(fig, "bab05-kecamatan")

## -----------------------------------------------------------------------------
#| label: galat-taksiran
c(galat_mentah = mean(abs(laju_mentah - laju_benar)),
  galat_posterior = mean(abs(rerata_post - laju_benar)))
tertinggi <- which.max(laju_benar)
urut_mentah <- rank(-laju_mentah)[tertinggi]
urut_post <- rank(-rerata_post)[tertinggi]
c(urut_mentah = urut_mentah, urut_posterior = urut_post)
stopifnot(tertinggi %in% lima,
          all(penduduk[lima[1:2]] < median(penduduk)))


## -----------------------------------------------------------------------------
#| label: tbl-kepekaan-kecamatan
#| tbl-cap: "Kepekaan estimasi laju kecamatan terhadap kekuatan prior"
nilai_prior <- function(a, b) {
  rp <- (a + kasus) / (b + eksposur)
  c(a = a, b = b, rerata_min = min(rp), rerata_maks = max(rp),
    galat = mean(abs(rp - laju_benar)))
}
kepekaan <- as.data.frame(rbind(nilai_prior(2, 0.2),
                                nilai_prior(20, 2),
                                nilai_prior(200, 20)))
knitr::kable(kepekaan, digits = 2,
             format.args = list(decimal.mark = ","),
             col.names = c("a", "b", "Terkecil", "Terbesar", "Galat"))


## -----------------------------------------------------------------------------
#| label: asuransi
data("Insurance", package = "MASS")
per_distrik <- aggregate(cbind(Claims, Holders) ~ District,
                         data = Insurance, FUN = sum)
x_polis <- per_distrik$Holders / 100   # satuan 100 polis
a_ins <- 2
b_ins <- 0.1
a_ins_post <- a_ins + per_distrik$Claims
b_ins_post <- b_ins + x_polis
ringkas_ins <- data.frame(
  distrik = per_distrik$District, polis = per_distrik$Holders,
  klaim = per_distrik$Claims,
  mentah = per_distrik$Claims / x_polis,
  rerata = a_ins_post / b_ins_post,
  bawah = qgamma(0.025, a_ins_post, b_ins_post),
  atas = qgamma(0.975, a_ins_post, b_ins_post))
ringkas_ins


## -----------------------------------------------------------------------------
#| label: asuransi-banding
tiruan_ins <- sapply(1:4, function(d) {
  rgamma(20000, a_ins_post[d], b_ins_post[d])
})
p_kota <- mean(tiruan_ins[, 4] > apply(tiruan_ins[, 1:3], 1, max))
p_kota


## -----------------------------------------------------------------------------
#| label: data-fig-asuransi
#| include: false
arrow::write_parquet(ringkas_ins, "data-gambar/bab05-asuransi.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR
## from gaya_gambar import TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab05-asuransi.parquet")
## fig, ax = plt.subplots(figsize=(LEBAR, 2.4))
## for i, r in d.reset_index(drop=True).iterrows():
##     warna = BATA if str(r["distrik"]) == "4" else TOSKA
##     _ = ax.plot([r["bawah"], r["atas"]], [i, i], color=warna,
##                 linewidth=3)
##     _ = ax.plot(r["rerata"], i, "o", color=warna)
## ax.set_yticks(range(len(d)))
## ax.set_yticklabels([f"Distrik {v}" for v in d["distrik"]])
## ax.set_xlabel("Klaim per 100 polis per triwulan")
## koma_desimal(ax, "x")
## tampil(fig, "bab05-asuransi")
