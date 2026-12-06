# Kode R bab03 — buku1-dasar
# Diekstrak otomatis dari bab03.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab03.R

## -----------------------------------------------------------------------------
#| label: setup-bab03
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "\u2212", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)


## \begin{tikzpicture}[font=\small,
##   kotak/.style={rounded corners=2pt, draw=seriabu, fill=seriabu!15,
##                 minimum width=30mm, minimum height=13mm, align=center}]
##   \node[kotak] (M) at (0, 0) {Penduduk miskin\\ ($M$)};
##   \node[kotak] (T) at (7, 0) {Ditandai alat\\ ($T$)};
##   \draw[-{Stealth[length=2.5mm]}, seritoska, line width=1.1pt]
##     (M.north east) to[bend left=20]
##     node[above, align=center] {dari uji coba\\ $P(T \mid M)$} (T.north west);
##   \draw[-{Stealth[length=2.5mm]}, seribata, line width=1.1pt, dashed]
##     (T.south west) to[bend left=20]
##     node[below, align=center] {ditanya atasan\\ $P(M \mid T)$} (M.south east);
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: penyaring
prevalensi <- 0.0825    # BPS: penduduk miskin September 2025, nasional
sensitivitas <- 0.90    # P(T | M), angka ilustrasi
spesifisitas <- 0.90    # P(T^c | M^c), angka ilustrasi

p_ditandai <- sensitivitas * prevalensi +
  (1 - spesifisitas) * (1 - prevalensi)
p_miskin_bila_ditandai <- sensitivitas * prevalensi / p_ditandai
c(p_ditandai = p_ditandai,
  p_miskin_bila_ditandai = p_miskin_bila_ditandai)


## -----------------------------------------------------------------------------
#| label: periksa-penyaring
n_penduduk <- 4000
miskin <- n_penduduk * prevalensi
frekuensi <- c(
  miskin_ditandai = miskin * sensitivitas,
  miskin_lolos = miskin * (1 - sensitivitas),
  tidak_miskin_ditandai = (n_penduduk - miskin) * (1 - spesifisitas),
  tidak_miskin_lolos = (n_penduduk - miskin) * spesifisitas
)
frekuensi
tandai <- frekuensi[["miskin_ditandai"]] +
  frekuensi[["tidak_miskin_ditandai"]]
frekuensi[["miskin_ditandai"]] / tandai

n_sim <- 100000
m_sim <- rbinom(n_sim, 1, prevalensi)
t_sim <- ifelse(m_sim == 1, rbinom(n_sim, 1, sensitivitas),
                rbinom(n_sim, 1, 1 - spesifisitas))
mean(m_sim[t_sim == 1])


## -----------------------------------------------------------------------------
#| label: data-fig-waffle
#| include: false
label_kat <- c("Miskin, ditandai", "Miskin, tidak ditandai",
               "Tidak miskin, ditandai",
               "Tidak miskin, tidak ditandai")
kategori <- rep(label_kat, times = round(frekuensi))
arrow::write_parquet(data.frame(kategori = kategori),
                     "data-gambar/bab03-waffle.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import numpy as np
## import pandas as pd
## import matplotlib.pyplot as plt
## from matplotlib.colors import ListedColormap
## from matplotlib.patches import Patch
## from gaya_gambar import gaya, tampil, TOSKA, SAWO, BATA, LEBAR
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab03-waffle.parquet")
## urutan = ["Miskin, ditandai", "Tidak miskin, ditandai",
##           "Miskin, tidak ditandai", "Tidak miskin, tidak ditandai"]
## warna = [TOSKA, SAWO, BATA, "#E5E7EB"]
## kode = pd.Categorical(d["kategori"], categories=urutan).codes
## kode = np.sort(kode).reshape(40, 100)
## fig, ax = plt.subplots(figsize=(LEBAR, 2.9))
## ax.imshow(kode, cmap=ListedColormap(warna), aspect="equal",
##           interpolation="nearest")
## ax.set_axis_off()
## ax.legend(handles=[Patch(color=w, label=u) for w, u in zip(warna, urutan)],
##           loc="upper center", bbox_to_anchor=(0.5, -0.02), ncol=2,
##           fontsize=8.5)
## tampil(fig, "bab03-waffle")

## -----------------------------------------------------------------------------
#| label: tbl-kepekaan-penyaring
#| tbl-cap: "Peluang miskin bila ditandai menurut peluang dasar dan spesifisitas alat"
posterior_miskin <- function(prev, sens, spes) {
  sens * prev / (sens * prev + (1 - spes) * (1 - prev))
}
wilayah <- c(Perkotaan = 0.0660, Nasional = 0.0825, Perdesaan = 0.1072)
kepekaan <- data.frame(
  row.names = NULL,
  Wilayah = names(wilayah),
  Prevalensi = unname(wilayah),
  Spesifisitas_90 = posterior_miskin(wilayah, sensitivitas, 0.90),
  Spesifisitas_95 = posterior_miskin(wilayah, sensitivitas, 0.95)
)
knitr::kable(kepekaan, digits = c(0, 4, 2, 2),
             format.args = list(decimal.mark = ","),
             col.names = c("Wilayah", "Peluang dasar",
                           "Spesifisitas 0,90", "Spesifisitas 0,95"))


## -----------------------------------------------------------------------------
#| label: jebakan-bersyarat
#| include: false
# kekeliruan pembela (angka Blitzstein dan Hwang, contoh 2.8.2):
# P(A | G, M), P(G | M), P(A | G^c, M)
p_a_g <- 0.5
p_g <- 0.2
p_a_bukan <- 0.1
p_g_bila_a <- p_a_g * p_g / (p_a_g * p_g + p_a_bukan * (1 - p_g))
stopifnot(abs(p_g_bila_a - 5 / 9) < 1e-12)


## -----------------------------------------------------------------------------
#| label: tbl-simpson
#| tbl-cap: "Angkatan kerja dan penganggur di dua provinsi rekaan"
#| echo: false
# paradoks Simpson: dua provinsi rekaan menurut wilayah
simpson <- data.frame(
  provinsi = rep(c("A", "B"), each = 2),
  wilayah = rep(c("perkotaan", "perdesaan"), 2),
  ak = c(5000, 2000, 2000, 5000),
  nganggur = c(300, 60, 140, 175))
simpson$tpt <- simpson$nganggur / simpson$ak
tpt_gabung <- tapply(simpson$nganggur, simpson$provinsi, sum) /
  tapply(simpson$ak, simpson$provinsi, sum)
tpt_w <- function(prov, wil) {
  simpson$tpt[simpson$provinsi == prov & simpson$wilayah == wil]
}
stopifnot(tpt_w("B", "perkotaan") > tpt_w("A", "perkotaan"),
          tpt_w("B", "perdesaan") > tpt_w("A", "perdesaan"),
          tpt_gabung[["B"]] < tpt_gabung[["A"]])
knitr::kable(
  data.frame(simpson$provinsi, simpson$wilayah, angka(simpson$ak, 0),
             angka(simpson$nganggur, 0), persen(simpson$tpt)),
  align = "llrrr",
  col.names = c("Provinsi", "Wilayah", "Angkatan kerja", "Penganggur",
                "TPT"))


## \begin{tikzpicture}[font=\small,
##   simpul/.style={circle, draw=seritoska, line width=1.1pt,
##                  minimum size=11mm}]
##   \node[simpul] (t) at (0, 0) {$\theta$};
##   \node[simpul, fill=seriabu!25, draw=seriabu] (y) at (5.4, 0) {$y$};
##   \draw[-{Stealth[length=2.5mm]}, seritoska, line width=1pt]
##     (t.north east) to[bend left=25]
##     node[above, align=center] {model\\$p(\theta)\,p(y \mid \theta)$}
##     (y.north west);
##   \draw[-{Stealth[length=2.5mm]}, seribata, line width=1pt, dashed]
##     (y.south west) to[bend left=25]
##     node[below, align=center] {inferensi\\$p(\theta \mid y)$}
##     (t.south east);
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: tbl-dua-arah
#| tbl-cap: "Peluang binomial jumlah penganggur $y$ dari tiga responden"
theta_kecil <- c(0.1, 0.2, 0.3, 0.4, 0.5)
dua_arah <- sapply(0:3, function(x) dbinom(x, 3, prob = theta_kecil))
jumlah_kolom <- colSums(dua_arah)
dua_arah <- cbind(dua_arah, rowSums(dua_arah))
dua_arah <- rbind(dua_arah, c(jumlah_kolom, NA))
rownames(dua_arah) <- c(paste("θ =", angka(theta_kecil, 1)),
                        "Jumlah")
colnames(dua_arah) <- c(paste("y =", 0:3), "Jumlah")
options(knitr.kable.NA = "")
knitr::kable(dua_arah, digits = 2,
             format.args = list(decimal.mark = ","))


## -----------------------------------------------------------------------------
#| label: data-fig-dua-arah-baca
#| include: false
theta_tetap <- 0.3
y_tetap <- 1
n_kecil <- 3
baris_pmf <- dbinom(0:n_kecil, n_kecil, prob = theta_tetap)
grid_kecil <- seq(0, 1, length.out = 401)
kolom_lik <- dbinom(y_tetap, n_kecil, prob = grid_kecil)
titik_lik <- dbinom(y_tetap, n_kecil, prob = theta_kecil)
luas_kolom <- integrate(function(t) dbinom(y_tetap, n_kecil, prob = t),
                        lower = 0, upper = 1)$value
sel_bersama <- dbinom(y_tetap, n_kecil, prob = theta_tetap)
baris_tabel <- which(abs(theta_kecil - theta_tetap) < 1e-9)
isi_baris <- unname(dua_arah[baris_tabel, 1:4])
stopifnot(isTRUE(all.equal(sum(baris_pmf), 1)),
          isTRUE(all.equal(isi_baris, baris_pmf)),
          isTRUE(all.equal(luas_kolom, 1 / (n_kecil + 1))))
arrow::write_parquet(
  data.frame(jenis = c(rep("batang", n_kecil + 1),
                       rep("kurva", length(grid_kecil)),
                       rep("titik", length(theta_kecil))),
             x = c(0:n_kecil, grid_kecil, theta_kecil),
             nilai = c(baris_pmf, kolom_lik, titik_lik),
             theta_tetap = theta_tetap, y_tetap = y_tetap,
             luas = luas_kolom),
  "data-gambar/bab03-dua-arah-baca.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, BATA
## 
## 
## def koma(nilai, digit):
##     return f"{nilai:.{digit}f}".replace(".", ",")
## 
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab03-dua-arah-baca.parquet")
## theta_tetap = d["theta_tetap"].iloc[0]
## y_tetap = int(d["y_tetap"].iloc[0])
## batang = d[d["jenis"] == "batang"]
## kurva = d[d["jenis"] == "kurva"]
## titik = d[d["jenis"] == "titik"]
## fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(LEBAR, 2.7))
## warna_batang = [BATA if int(x) == y_tetap else TOSKA for x in batang["x"]]
## _ = ax1.bar(batang["x"], batang["nilai"], width=0.6, color=warna_batang)
## for x, v in zip(batang["x"], batang["nilai"]):
##     _ = ax1.text(x, v + 0.015, koma(v, 2), ha="center", va="bottom",
##                  fontsize=8)
## _ = ax1.set_xticks(batang["x"].astype(int))
## _ = ax1.set_ylim(0, 0.55)
## _ = ax1.set_xlabel(r"Banyak penganggur $y$")
## _ = ax1.set_ylabel("Peluang")
## _ = ax1.set_title(rf"$\theta$ = {koma(theta_tetap, 1)} tetap: jumlah = "
##                   f"{koma(batang['nilai'].sum(), 0)}", loc="left")
## koma_desimal(ax1, "y")
## _ = ax2.fill_between(kurva["x"], kurva["nilai"], color=TOSKA, alpha=0.2)
## _ = ax2.plot(kurva["x"], kurva["nilai"], color=TOSKA, linewidth=1.8)
## _ = ax2.plot(titik["x"], titik["nilai"], "o", color=TOSKA, markersize=4)
## sama = titik[(titik["x"] - theta_tetap).abs() < 1e-9]
## _ = ax2.plot(sama["x"], sama["nilai"], "s", color=BATA, markersize=6)
## _ = ax2.annotate(koma(sama["nilai"].iloc[0], 2),
##                  (sama["x"].iloc[0], sama["nilai"].iloc[0]),
##                  xytext=(-6, 6), textcoords="offset points", ha="right",
##                  fontsize=8, color=BATA)
## _ = ax2.set_ylim(0, 0.55)
## _ = ax2.set_xlabel(r"Tingkat pengangguran $\theta$")
## _ = ax2.set_ylabel("Likelihood", fontstyle="italic")
## _ = ax2.set_title(rf"$y$ = {y_tetap} tetap: luas = "
##                   f"{koma(d['luas'].iloc[0], 2)}", loc="left")
## koma_desimal(ax2)
## label_panel((ax1, ax2), y=1.1)
## tampil(fig, "bab03-dua-arah-baca")

## -----------------------------------------------------------------------------
#| label: likelihood-bukan-densitas
lik <- function(theta) dbinom(14, size = 200, prob = theta)
integrate(lik, lower = 0, upper = 1)$value
1 / (200 + 1)


## -----------------------------------------------------------------------------
#| label: anatomi
grid_t <- seq(0, 1, length.out = 2001)
lebar <- grid_t[2] - grid_t[1]
prior_g <- dbeta(grid_t, 5, 95)
lik_g <- dbinom(14, size = 200, prob = grid_t)
p_y <- sum(prior_g * lik_g * lebar)
post_g <- prior_g * lik_g / p_y
luas <- c(prior = sum(prior_g * lebar),
          likelihood = sum(lik_g * lebar),
          posterior = sum(post_g * lebar))
luas
p_y
puncak <- sapply(list(prior_g, lik_g, post_g),
                 function(f) grid_t[which.max(f)])
puncak


## -----------------------------------------------------------------------------
#| label: data-fig-anatomi
#| include: false
sempit <- grid_t <= 0.2
arrow::write_parquet(
  data.frame(theta = rep(grid_t[sempit], 3),
             nilai = c(prior_g[sempit], lik_g[sempit], post_g[sempit]),
             komponen = rep(c("Prior", "Likelihood", "Posterior"),
                            each = sum(sempit)),
             luas = rep(luas, each = sum(sempit))),
  "data-gambar/bab03-anatomi.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab03-anatomi.parquet")
## urutan = [("Prior", SAWO), ("Likelihood", BATA), ("Posterior", TOSKA)]
## fig, sumbu = plt.subplots(3, 1, sharex=True, figsize=(LEBAR, 5.0))
## for ax, (nama, warna) in zip(sumbu, urutan):
##     k = d[d["komponen"] == nama]
##     _ = ax.plot(k["theta"], k["nilai"], color=warna, linewidth=1.8)
##     _ = ax.fill_between(k["theta"], k["nilai"], color=warna, alpha=0.2)
##     teks = f"{nama}: luas = {k['luas'].iloc[0]:.5f}".replace(".", ",")
##     _ = ax.set_title(teks, loc="left")
##     koma_desimal(ax, "y")
## sumbu[-1].set_xlabel(r"Tingkat pengangguran $\theta$")
## koma_desimal(sumbu[-1], "x")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab03-anatomi")

## -----------------------------------------------------------------------------
#| label: odds-penyaring
odds_prior <- prevalensi / (1 - prevalensi)
rasio_likelihood <- sensitivitas / (1 - spesifisitas)
odds_posterior <- odds_prior * rasio_likelihood
c(odds_prior = odds_prior, rasio = rasio_likelihood,
  peluang = odds_posterior / (1 + odds_posterior))


## -----------------------------------------------------------------------------
#| label: hemofilia
prior_gen <- c(pembawa = 0.5, bukan = 0.5)
lik_satu <- c(pembawa = 0.5, bukan = 1)       # P(putra tak terdampak)

post_dua <- prior_gen * lik_satu^2 / sum(prior_gen * lik_satu^2)
post_tiga <- post_dua * lik_satu / sum(post_dua * lik_satu)
sekaligus <- prior_gen * lik_satu^3 / sum(prior_gen * lik_satu^3)
rbind(dua_putra = post_dua, tiga_putra = post_tiga,
      tiga_sekaligus = sekaligus)


## -----------------------------------------------------------------------------
#| label: data-fig-silsilah
#| include: false
arrow::write_parquet(
  data.frame(tahap = c("Tanpa putra", "Dua putra", "Tiga putra"),
             putra = c(0, 2, 3),
             peluang = c(prior_gen[["pembawa"]], post_dua[["pembawa"]],
                         post_tiga[["pembawa"]])),
  "data-gambar/bab03-silsilah.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from matplotlib.patches import Rectangle, Circle
## from gaya_gambar import gaya, tampil, label_panel, LEBAR
## from gaya_gambar import TOSKA, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab03-silsilah.parquet")
## 
## 
## def lelaki(ax, x, y, isi=False):
##     ax.add_patch(Rectangle((x - 0.17, y - 0.17), 0.34, 0.34,
##                            facecolor=ABU if isi else "white",
##                            edgecolor=ABU, linewidth=1.2))
## 
## 
## def perempuan(ax, x, y, titik=False, warna="white"):
##     ax.add_patch(Circle((x, y), 0.19, facecolor=warna, edgecolor=ABU,
##                         linewidth=1.2))
##     if titik:
##         ax.add_patch(Circle((x, y), 0.06, facecolor=ABU, edgecolor=ABU))
## 
## 
## fig, sumbu = plt.subplots(1, 3, figsize=(LEBAR, 2.7))
## for ax, (_, r) in zip(sumbu, d.iterrows()):
##     ax.set_xlim(-1.2, 1.2)
##     ax.set_ylim(-1.75, 1.35)
##     ax.set_aspect("equal")
##     ax.axis("off")
##     # generasi I
##     lelaki(ax, -0.5, 1.0)
##     perempuan(ax, 0.5, 1.0, titik=True)
##     ax.plot([-0.33, 0.31], [1.0, 1.0], color=ABU, lw=1)
##     ax.plot([0.1, 0.1], [1.0, 0.45], color=ABU, lw=1)
##     ax.plot([-0.5, 0.5], [0.45, 0.45], color=ABU, lw=1)
##     # generasi II
##     lelaki(ax, -0.5, 0.0, isi=True)
##     perempuan(ax, 0.5, 0.0, warna=BATA)
##     ax.plot([-0.5, -0.5], [0.45, 0.17], color=ABU, lw=1)
##     ax.plot([0.5, 0.5], [0.45, 0.19], color=ABU, lw=1)
##     ax.text(0.5, 0.0, "?", ha="center", va="center", fontsize=8,
##             color="white")
##     # generasi III
##     n = int(r["putra"])
##     if n > 0:
##         xs = [0.5 + (k - (n - 1) / 2) * 0.5 for k in range(n)]
##         ax.plot([0.5, 0.5], [-0.19, -0.5], color=ABU, lw=1)
##         ax.plot([min(xs), max(xs)], [-0.5, -0.5], color=ABU, lw=1)
##         for x in xs:
##             ax.plot([x, x], [-0.5, -0.67], color=ABU, lw=1)
##             lelaki(ax, x, -0.84)
##     ax.text(0.0, -1.5,
##             "peluang pembawa\n" + f"{r['peluang']:.2f}".replace(".", ","),
##             ha="center", va="center", fontsize=8.5, color=TOSKA)
## label_panel(sumbu, x=0.02, y=0.98)
## tampil(fig, "bab03-silsilah")

## -----------------------------------------------------------------------------
#| label: tbl-diskrit
#| tbl-cap: "Prior, *likelihood*, dan posterior tingkat pengangguran untuk lima nilai kandidat"
kandidat <- c(0.03, 0.05, 0.07, 0.09, 0.11)
prior_d <- rep(1 / length(kandidat), length(kandidat))
lik_d <- dbinom(14, size = 200, prob = kandidat)
post_d <- prior_d * lik_d / sum(prior_d * lik_d)
kali_d <- prior_d * lik_d
diskrit <- data.frame(theta = c(kandidat, NA), prior = c(prior_d, 1),
                      likelihood = c(lik_d, sum(lik_d)),
                      kali = c(kali_d, sum(kali_d)),
                      posterior = c(post_d, sum(post_d)))
knitr::kable(diskrit, digits = c(2, 2, 4, 4, 2),
             format.args = list(decimal.mark = ","),
             col.names = c("θ", "Prior", "*Likelihood*",
                           "Prior × *likelihood*", "Posterior"))


## -----------------------------------------------------------------------------
#| label: diskrit-bertahap
lik_putaran <- function(y, n) dbinom(y, size = n, prob = kandidat)
post_1 <- prior_d * lik_putaran(8, 100)
post_1 <- post_1 / sum(post_1)
post_2 <- post_1 * lik_putaran(6, 100)
post_2 <- post_2 / sum(post_2)
all.equal(post_2, post_d)


## -----------------------------------------------------------------------------
#| label: data-fig-diskrit
#| include: false
arrow::write_parquet(
  data.frame(theta = rep(kandidat, 2), peluang = c(prior_d, post_d),
             jenis = rep(c("Prior", "Posterior"),
                         each = length(kandidat))),
  "data-gambar/bab03-diskrit.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import numpy as np
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab03-diskrit.parquet")
## pr = d[d["jenis"] == "Prior"]
## po = d[d["jenis"] == "Posterior"]
## x = np.arange(len(pr))
## fig, ax = plt.subplots()
## ax.bar(x - 0.2, pr["peluang"], width=0.4, color=SAWO, label="Prior")
## ax.bar(x + 0.2, po["peluang"], width=0.4, color=TOSKA, label="Posterior")
## ax.set_xticks(x)
## ax.set_xticklabels([f"{t:.2f}".replace(".", ",") for t in pr["theta"]])
## ax.set_xlabel(r"Nilai kandidat $\theta$")
## ax.set_ylabel("Peluang")
## koma_desimal(ax, "y")
## ax.legend()
## tampil(fig, "bab03-diskrit")

## -----------------------------------------------------------------------------
#| label: statistik-cukup
status <- c(rep(1, 14), rep(0, 186))
urutan_a <- sample(status)
urutan_b <- sort(status, decreasing = TRUE)
lik_urutan <- function(x) {
  sapply(kandidat, function(t) prod(dbinom(x, size = 1, prob = t)))
}
all.equal(lik_urutan(urutan_a), lik_urutan(urutan_b))
lik_urutan(urutan_a) / dbinom(14, size = 200, prob = kandidat)


## -----------------------------------------------------------------------------
#| label: aturan-berhenti
lik_binomial <- dbinom(14, size = 200, prob = kandidat)
lik_binom_negatif <- dnbinom(186, size = 14, prob = kandidat)
lik_binomial / lik_binom_negatif

post_binomial <- prior_d * lik_binomial / sum(prior_d * lik_binomial)
post_negatif <- prior_d * lik_binom_negatif /
  sum(prior_d * lik_binom_negatif)
all.equal(post_binomial, post_negatif)


## -----------------------------------------------------------------------------
#| label: data-fig-dua-petugas
#| include: false
grid_dp <- seq(0.001, 0.2, length.out = 800)
lebar_dp <- grid_dp[2] - grid_dp[1]
lik_dp <- list(Binomial = dbinom(14, size = 200, prob = grid_dp),
               "Binomial negatif" = dnbinom(186, size = 14,
                                            prob = grid_dp))
post_dp <- lapply(lik_dp, function(l) l / sum(l * lebar_dp))
arrow::write_parquet(
  data.frame(theta = rep(grid_dp, 2),
             rancangan = rep(names(lik_dp), each = length(grid_dp)),
             likelihood = unlist(lik_dp, use.names = FALSE),
             posterior = unlist(post_dp, use.names = FALSE)),
  "data-gambar/bab03-dua-petugas.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab03-dua-petugas.parquet")
## gaya_garis = {"Binomial": (TOSKA, "-", 2.4),
##               "Binomial negatif": (BATA, "--", 1.6)}
## fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(LEBAR, 2.8))
## for nama, (warna, pola, tebal) in gaya_garis.items():
##     k = d[d["rancangan"] == nama]
##     _ = ax1.plot(k["theta"], k["likelihood"], color=warna, linestyle=pola,
##                  linewidth=tebal, label=nama)
##     _ = ax2.plot(k["theta"], k["posterior"], color=warna, linestyle=pola,
##                  linewidth=tebal, label=nama)
## ax1.set_ylabel("Likelihood")
## ax2.set_ylabel("Densitas posterior")
## for ax in (ax1, ax2):
##     ax.set_xlabel(r"$\theta$")
##     koma_desimal(ax)
## ax1.legend(fontsize=8, loc="upper right")
## label_panel((ax1, ax2))
## tampil(fig, "bab03-dua-petugas")

## -----------------------------------------------------------------------------
#| label: nilai-p-dua-petugas
theta_nol <- c(0.10, 0.105)
p_binomial <- pbinom(14, size = 200, prob = theta_nol)
p_negatif <- pnbinom(185, size = 14, prob = theta_nol,
                     lower.tail = FALSE)
p_negatif_cek <- pbinom(13, size = 199, prob = theta_nol)
stopifnot(all.equal(p_negatif, p_negatif_cek),
          p_binomial[2] > 0.05, p_negatif[2] < 0.05)
rbind(theta_nol, p_binomial, p_negatif)

