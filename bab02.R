# Kode R bab02 — buku1-dasar
# Diekstrak otomatis dari bab02.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab02.R

## -----------------------------------------------------------------------------
#| label: setup-bab02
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


## -----------------------------------------------------------------------------
#| label: data-cps
data("CPS1985", package = "AER")
cps <- CPS1985
nrow(cps)
table(cps$union)


## -----------------------------------------------------------------------------
#| label: tbl-sektor
#| tbl-cap: "Status pekerjaan berserikat menurut sektor pada CPS 1985"
#| tbl-colwidths: [34, 16, 16, 12, 22]
tab <- table(cps$sector, cps$union)
sektor <- data.frame(
  Sektor = c("Manufaktur dan pertambangan", "Konstruksi", "Lainnya"),
  Tidak = as.vector(tab[, "no"]),
  Berserikat = as.vector(tab[, "yes"]),
  Jumlah = as.vector(rowSums(tab)),
  P_berserikat = as.vector(tab[, "yes"] / rowSums(tab))
)
knitr::kable(
  sektor, digits = 2, format.args = list(decimal.mark = ","),
  col.names = c("Sektor", "Tidak berserikat", "Berserikat", "Jumlah",
                "P(berserikat | sektor)")
)


## -----------------------------------------------------------------------------
#| label: bersyarat-sektor
#| include: false
p_kons <- tab["construction", "yes"] / sum(tab["construction", ])
p_lain <- tab["other", "yes"] / sum(tab["other", ])
p_kons_balik <- tab["construction", "yes"] / sum(tab[, "yes"])
porsi_kons <- sum(tab["construction", ]) / sum(tab)


## -----------------------------------------------------------------------------
#| label: data-fig-mosaik-sektor
#| include: false
arrow::write_parquet(data.frame(
  sektor = c("Manufaktur dan\npertambangan", "Konstruksi", "Lainnya"),
  porsi = as.vector(rowSums(tab)) / sum(tab),
  p_serikat = as.vector(tab[, "yes"] / rowSums(tab)),
  bagian_serikat = as.vector(tab[, "yes"]) / sum(tab[, "yes"])
), "data-gambar/bab02-mosaik-sektor.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, TOSKA, SAWO
## 
## 
## def koma(x, d=2):
##     return f"{x:.{d}f}".replace(".", ",")
## 
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab02-mosaik-sektor.parquet")
## fig, ax = plt.subplots(figsize=(LEBAR, 3.4))
## kiri = 0.0
## for _, r in d.iterrows():
##     w, h = r["porsi"], r["p_serikat"]
##     _ = ax.bar(kiri, h, width=w, align="edge", color=TOSKA,
##                edgecolor="white", linewidth=1.5)
##     _ = ax.bar(kiri, 1 - h, width=w, bottom=h, align="edge", color=SAWO,
##                alpha=0.35, edgecolor="white", linewidth=1.5)
##     _ = ax.text(kiri + w / 2, h + 0.03,
##                 f"{koma(h)}\n({koma(r['bagian_serikat'])})",
##                 ha="center", va="bottom", fontsize=8.5, color=TOSKA)
##     tinggi_label = 0.72 if r["sektor"] == "Konstruksi" else 0.95
##     _ = ax.text(kiri + w / 2, tinggi_label, r["sektor"], ha="center",
##                 va="top", fontsize=8.5)
##     kiri += w
## ax.set_xlim(0, 1)
## ax.set_ylim(0, 1)
## ax.set_xticks([])
## ax.set_ylabel("P(berserikat | sektor)")
## ax.grid(False)
## koma_desimal(ax, "y")
## tampil(fig, "bab02-mosaik-sektor")

## -----------------------------------------------------------------------------
#| label: bebas-gender
p_serikat_gender <- prop.table(table(cps$gender, cps$union), margin = 1)
p_serikat_gender


## \begin{tikzpicture}[
##   every node/.style={font=\small},
##   akar/.style={circle, draw=seritoska, line width=1pt, minimum size=8mm},
##   cabang/.style={rounded corners=2pt, draw=seritoska, fill=seritoska!8,
##                  minimum width=30mm, minimum height=7mm},
##   ujung/.style={rounded corners=2pt, draw=seriabu, minimum width=21mm,
##                 minimum height=6mm},
##   ujungA/.style={ujung, draw=seribata, fill=seribata!10, line width=0.9pt},
##   garis/.style={-{Stealth[length=2mm]}, seriabu}]
## \node[akar] (O) at (0,0) {$\Omega$};
## \node[cabang] (B1) at (3.2, 2.2) {$B_1$: manufaktur, tambang};
## \node[cabang] (B2) at (3.2, 0)   {$B_2$: konstruksi};
## \node[cabang] (B3) at (3.2,-2.2) {$B_3$: lainnya};
## \foreach \i/\y in {1/2.2, 2/0, 3/-2.2} {
##   \node[ujungA] (A\i) at (7.3, \y+0.5) {$A$: berserikat};
##   \node[ujung]  (N\i) at (7.3, \y-0.5) {$A^c$: tidak};
##   \draw[garis] (B\i.east) -- (A\i.west)
##     node[pos=0.55, above=1pt] {$P(A \mid B_\i)$};
##   \draw[garis] (B\i.east) -- (N\i.west);
## }
## \draw[garis] (O) -- (B1.west) node[pos=0.45, above left=0pt] {$P(B_1)$};
## \draw[garis] (O) -- (B2.west) node[pos=0.5, above=1pt] {$P(B_2)$};
## \draw[garis] (O) -- (B3.west) node[pos=0.45, below left=0pt] {$P(B_3)$};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: peluang-total
p_sektor <- prop.table(table(cps$sector))               # P(B_k)
p_serikat_sektor <- prop.table(tab, margin = 1)[, "yes"]   # P(A | B_k)
lewat_pohon <- sum(p_serikat_sektor * p_sektor)
langsung <- mean(cps$union == "yes")
c(lewat_pohon = lewat_pohon, langsung = langsung)
all.equal(lewat_pohon, langsung)


## \begin{tikzpicture}[
##   every node/.style={font=\small},
##   pokok/.style={rounded corners=2pt, draw=seritoska, line width=1pt,
##                 fill=seritoska!8, align=center, text width=28mm,
##                 minimum height=16mm},
##   hasil/.style={rounded corners=2pt, line width=0.9pt, align=left,
##                 text width=31mm, minimum height=13mm},
##   tanya/.style={font=\footnotesize\itshape, align=center, text width=46mm,
##                 inner sep=2pt, text=seritoska,
##                 execute at begin node={\hyphenpenalty=10000}},
##   garis/.style={-{Stealth[length=2mm]}, seriabu, line width=0.8pt}]
## \node[pokok, execute at begin node={\hyphenpenalty=10000}] (B) at (0, 0)
##   {\textbf{Proses Bernoulli}\\[1pt] setiap percobaan hanya terjadi (1)
##    atau tidak (0), peluang $\theta$};
## \node[hasil, draw=seritoska] (Bin) at (9.2, 2.5)
##   {\textbf{Binomial}$(n, \theta)$\\ $y = 0, 1, \dots, n$\\ \texttt{dbinom()}};
## \node[hasil, draw=serisawo] (Poi) at (9.2, 0)
##   {\textbf{Poisson}$(\lambda)$, $\lambda = n\theta$\\ $y = 0, 1, 2, \dots$\\
##    \texttt{dpois()}};
## \node[hasil, draw=seribata] (Geo) at (9.2, -2.5)
##   {\textbf{Geometrik}$(\theta)$\\ $y = 0, 1, 2, \dots$\\ \texttt{dgeom()}};
## \draw[garis] (B.east) -- ++(0.35, 0) |- (Bin.west)
##   node[tanya, above, pos=0.75] {Berapa kejadian dalam $n$ percobaan?
##   Banyaknya percobaan dibatasi.};
## \draw[garis] (B.east) -- (Poi.west)
##   node[tanya, above, pos=0.55] {Berapa kejadian per satuan waktu atau
##   wilayah? Kesempatan tidak dibatasi: banyak sekali, masing-masing
##   berpeluang kecil.};
## \draw[garis] (B.east) -- ++(0.35, 0) |- (Geo.west)
##   node[tanya, above, pos=0.75] {Berapa kegagalan sebelum sukses pertama?
##   Penghitungan berhenti di sukses pertama.};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: binomial
n_survei <- 200
theta_sebenarnya <- 0.06
dbinom(12, size = n_survei, prob = theta_sebenarnya)      # P(Y = 12)
pbinom(10, size = n_survei, prob = theta_sebenarnya)      # P(Y <= 10)

# 10.000 survei tiruan dengan theta yang sama
y_tiruan <- rbinom(10000, size = n_survei, prob = theta_sebenarnya)
mean(y_tiruan <= 10)


## -----------------------------------------------------------------------------
#| label: data-fig-binomial
#| include: false
nilai_y <- 0:30
arrow::write_parquet(data.frame(
  y = nilai_y,
  frek_tiruan = as.vector(table(factor(y_tiruan, levels = nilai_y))) /
    length(y_tiruan),
  fmp = dbinom(nilai_y, n_survei, theta_sebenarnya),
  label_tiruan = paste("Frekuensi relatif", angka(length(y_tiruan), 0),
                       "survei tiruan"),
  label_fmp = "Fungsi massa peluang binomial"
), "data-gambar/bab02-binomial.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab02-binomial.parquet")
## fig, ax = plt.subplots()
## ax.bar(d["y"], d["frek_tiruan"], width=0.8, color=SAWO, alpha=0.8,
##        label=d["label_tiruan"][0])
## ax.plot(d["y"], d["fmp"], "o", color=TOSKA, markersize=4,
##         label=d["label_fmp"][0])
## ax.set_xlabel("Jumlah penganggur dalam sampel, $y$")
## ax.set_ylabel("Peluang")
## koma_desimal(ax, "y")
## ax.legend()
## tampil(fig, "bab02-binomial")

## \begin{tikzpicture}[font=\small, x=11cm]
##   \foreach \n/\y in {10/2.2, 50/1.0, 200/-0.2} {
##     \node[font=\footnotesize, anchor=east, seriabu] at (-0.02, \y + 0.2) {$n = \n$};
##     \foreach \t in {0.125, 0.472, 0.488} {
##       \pgfmathtruncatemacro{\k}{floor(\t*\n)}
##       \fill[seribata!25] ({\k/\n}, \y) rectangle ({(\k+1)/\n}, \y + 0.4);
##     }
##     \draw[seriabu, line width=0.5pt] (0, \y) rectangle (1, \y + 0.4);
##     \ifnum\n<100
##       \foreach \k in {1,...,\n} {
##         \draw[seriabu, line width=0.3pt] ({\k/\n}, \y) -- ({\k/\n}, \y + 0.4);
##       }
##     \fi
##     \foreach \t/\u in {0.125/0, 0.472/0, 0.488/0} {
##       \fill[seribata] (\t, \y + 0.2) circle (1.6pt);
##     }
##   }
##   % dua kecelakaan dalam satu interval (n = 10): digeser agar tampak
##   \node[font=\scriptsize, seribata, anchor=south] at (0.48, 2.65) {dua kejadian dalam satu interval};
##   \node[font=\scriptsize, seriabu, anchor=north] at (0.5, -0.3) {awal bulan $\rightarrow$ akhir bulan};
##   \node[font=\scriptsize, seriabu, anchor=north, align=center] at (0.5, -0.65)
##     {interval berisi kejadian berwarna; titik merah menandai tiga kecelakaan};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: poisson-limit
lambda_jalan <- 3
n_kesempatan <- c(10, 50, 200, 10000)
selisih_maks <- sapply(n_kesempatan, function(n) {
  y <- 0:20
  max(abs(dbinom(y, n, lambda_jalan / n) - dpois(y, lambda_jalan)))
})
names(selisih_maks) <- paste0("n_", n_kesempatan)
signif(selisih_maks, 3)
peluang_05 <- rbind(binomial = dbinom(0:5, 10000, lambda_jalan / 10000),
                    poisson = dpois(0:5, lambda_jalan))
colnames(peluang_05) <- paste0("y=", 0:5)
round(peluang_05, 4)


## -----------------------------------------------------------------------------
#| label: cek-poisson-limit
#| include: false
stopifnot(all(diff(selisih_maks) < 0), selisih_maks[4] < 1e-4,
          all(round(peluang_05[1, ], 3) == round(peluang_05[2, ], 3)))


## -----------------------------------------------------------------------------
#| label: poisson
temuan <- as.numeric(discoveries)
c(tahun = length(temuan), rerata = mean(temuan), ragam = var(temuan))
lambda_topi <- mean(temuan)
c(amatan_nol = mean(temuan == 0), poisson_nol = dpois(0, lambda_topi))


## -----------------------------------------------------------------------------
#| label: data-fig-poisson
#| include: false
nilai_t <- 0:max(temuan)
arrow::write_parquet(data.frame(
  y = nilai_t,
  amatan = as.vector(table(factor(temuan, levels = nilai_t))),
  harapan = length(temuan) * dpois(nilai_t, lambda_topi)
), "data-gambar/bab02-poisson.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, TOSKA, SAWO
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab02-poisson.parquet")
## fig, ax = plt.subplots()
## ax.bar(d["y"], d["amatan"], width=0.8, color=SAWO, alpha=0.8, label="Amatan")
## ax.plot(d["y"], d["harapan"], "o-", color=TOSKA, markersize=4,
##         linewidth=1, label="Harapan Poisson")
## ax.set_xlabel("Jumlah penemuan dalam setahun")
## ax.set_ylabel("Banyaknya tahun")
## ax.legend()
## tampil(fig, "bab02-poisson")

## -----------------------------------------------------------------------------
#| label: geometrik
dgeom(0, prob = theta_sebenarnya)                # P(Y = 0)
1 - pgeom(19, prob = theta_sebenarnya)           # P(Y >= 20)
qgeom(0.5, prob = theta_sebenarnya)              # median
rerata_geom <- (1 - theta_sebenarnya) / theta_sebenarnya
y_geom <- 0:5000
c(rumus = rerata_geom,
  jumlah = sum(y_geom * dgeom(y_geom, theta_sebenarnya)))


## -----------------------------------------------------------------------------
#| label: cek-geometrik
#| include: false
stopifnot(abs(sum(y_geom * dgeom(y_geom, theta_sebenarnya)) -
                rerata_geom) < 1e-8,
          qgeom(0.5, theta_sebenarnya) < rerata_geom,
          sqrt(1 - theta_sebenarnya) / theta_sebenarnya > rerata_geom)


## -----------------------------------------------------------------------------
#| label: data-fig-pencacah
#| include: false
semai_lama <- .Random.seed
set.seed(2027)
n_pencacah <- 12
y_pencacah <- rgeom(n_pencacah, theta_sebenarnya)
assign(".Random.seed", semai_lama, envir = globalenv())
median_geom <- qgeom(0.5, theta_sebenarnya)
n_di_bawah_median <- sum(y_pencacah <= median_geom)
n_di_atas_rerata <- sum(y_pencacah > rerata_geom)
arrow::write_parquet(
  data.frame(pencacah = seq_len(n_pencacah), bekerja = y_pencacah,
             median = median_geom, rerata = rerata_geom),
  "data-gambar/bab02-pencacah.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, LEBAR, TOSKA, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab02-pencacah.parquet")
## fig, ax = plt.subplots(figsize=(LEBAR, 3.2))
## for _, r in d.iterrows():
##     i, y = int(r["pencacah"]), int(r["bekerja"])
##     _ = ax.barh(i, y, left=0, height=0.7, color=ABU, alpha=0.35)
##     _ = ax.barh(i, 1, left=y, height=0.7, color=BATA)
## med, rer = d["median"].iloc[0], d["rerata"].iloc[0]
## _ = ax.axvline(med + 0.5, color=TOSKA, linestyle="--", linewidth=1)
## _ = ax.axvline(rer + 0.5, color=TOSKA, linestyle=":", linewidth=1.4)
## _ = ax.text(med + 0.8, 0.0, "median", color=TOSKA, fontsize=8, va="center")
## _ = ax.text(rer + 0.8, 0.0, "rata-rata", color=TOSKA, fontsize=8,
##             va="center")
## ax.set_ylim(-0.7, d["pencacah"].max() + 0.7)
## ax.invert_yaxis()
## ax.set_yticks([1, 6, 12])
## ax.set_ylabel("Pencacah")
## ax.set_xlabel("Responden bekerja sebelum penganggur pertama")
## tampil(fig, "bab02-pencacah")

## -----------------------------------------------------------------------------
#| label: normal
log_upah <- log(cps$wage)
menceng <- function(x) mean((x - mean(x))^3) / sd(x)^3
c(upah = menceng(cps$wage), log_upah = menceng(log_upah))
mu_topi <- mean(log_upah)
sigma_topi <- sd(log_upah)
c(mu = mu_topi, sigma = sigma_topi)

batas_bawah <- 1.5
batas_atas <- 2.5
data_selang <- mean(log_upah > batas_bawah & log_upah <= batas_atas)
normal_selang <- pnorm(batas_atas, mu_topi, sigma_topi) -
  pnorm(batas_bawah, mu_topi, sigma_topi)
c(data = data_selang, normal = normal_selang)


## -----------------------------------------------------------------------------
#| label: data-fig-normal
#| include: false
arrow::write_parquet(data.frame(log_upah = log_upah),
                     "data-gambar/bab02-upah.parquet")
grid_x <- seq(min(log_upah) - 0.3, max(log_upah) + 0.3,
              length.out = 400)
kurva <- data.frame(x = grid_x,
                    densitas = dnorm(grid_x, mu_topi, sigma_topi))
arrow::write_parquet(kurva, "data-gambar/bab02-normal.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## import seaborn as sns
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO
## 
## gaya()
## u = pd.read_parquet("data-gambar/bab02-upah.parquet")
## k = pd.read_parquet("data-gambar/bab02-normal.parquet")
## fig, ax = plt.subplots()
## sns.histplot(u["log_upah"], stat="density", bins=30, color=SAWO,
##              alpha=0.6, edgecolor="white", ax=ax)
## ax.plot(k["x"], k["densitas"], color=TOSKA, linewidth=2)
## ax.set_xlabel("ln upah per jam")
## ax.set_ylabel("Densitas")
## koma_desimal(ax)
## tampil(fig, "bab02-normal-upah")

## -----------------------------------------------------------------------------
#| label: data-fig-beta-gamma
#| include: false
param_beta <- list(c(1, 1), c(2, 8), c(5, 5), c(6, 94))
grid_t <- seq(0.001, 0.999, length.out = 500)
beta_df <- do.call(rbind, lapply(param_beta, function(p) data.frame(
  theta = grid_t, densitas = dbeta(grid_t, p[1], p[2]),
  label = sprintf("Beta(%g, %g)", p[1], p[2]))))
param_gamma <- list(c(1, 1), c(3, 1), c(31, 10))
grid_l <- seq(0.001, 8, length.out = 500)
gamma_df <- do.call(rbind, lapply(param_gamma, function(p) data.frame(
  lambda = grid_l, densitas = dgamma(grid_l, shape = p[1], rate = p[2]),
  label = sprintf("Gamma(%g, %g)", p[1], p[2]))))
arrow::write_parquet(beta_df, "data-gambar/bab02-beta.parquet")
arrow::write_parquet(gamma_df, "data-gambar/bab02-gamma.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, PALET, LEBAR, TINGGI
## from gaya_gambar import label_panel
## 
## gaya()
## b = pd.read_parquet("data-gambar/bab02-beta.parquet")
## g = pd.read_parquet("data-gambar/bab02-gamma.parquet")
## fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(LEBAR, TINGGI))
## for warna, (label, d) in zip(PALET, b.groupby("label", sort=False)):
##     ax1.plot(d["theta"], d["densitas"], color=warna, linewidth=1.6,
##              label=label)
## ax1.set_ylim(0, 6)
## ax1.set_xlabel(r"$\theta$")
## ax1.set_ylabel("Densitas")
## ax1.legend(fontsize=8)
## for warna, (label, d) in zip(PALET, g.groupby("label", sort=False)):
##     ax2.plot(d["lambda"], d["densitas"], color=warna, linewidth=1.6,
##              label=label)
## ax2.set_xlabel(r"$\lambda$")
## ax2.legend(fontsize=8)
## koma_desimal(ax1)
## koma_desimal(ax2)
## label_panel((ax1, ax2))
## tampil(fig, "bab02-beta-gamma")

## -----------------------------------------------------------------------------
#| label: rerata-beta
integrate(function(t) t * dbeta(t, 6, 94), lower = 0, upper = 1)$value
6 / (6 + 94)


## -----------------------------------------------------------------------------
#| label: cek-rerata-ragam
c(rerata_tiruan = mean(y_tiruan), n_theta = n_survei * theta_sebenarnya)
c(ragam_tiruan = var(y_tiruan),
  rumus = n_survei * theta_sebenarnya * (1 - theta_sebenarnya))


## -----------------------------------------------------------------------------
#| label: lln
x_bernoulli <- rbinom(10000, size = 1, prob = theta_sebenarnya)
rerata_berjalan <- cumsum(x_bernoulli) / seq_along(x_bernoulli)
rerata_berjalan[c(10, 100, 1000, 10000)]


## -----------------------------------------------------------------------------
#| label: data-fig-lln
#| include: false
arrow::write_parquet(data.frame(
  n = seq_along(rerata_berjalan), rerata = rerata_berjalan,
  theta = theta_sebenarnya
), "data-gambar/bab02-lln.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab02-lln.parquet")
## fig, ax = plt.subplots()
## ax.plot(d["n"], d["rerata"], color=TOSKA, linewidth=1.2)
## ax.axhline(d["theta"][0], color=BATA, linestyle="--", linewidth=1.2)
## ax.set_xscale("log")
## ax.set_xlabel("Banyaknya tiruan (skala logaritma)")
## ax.set_ylabel("Rata-rata berjalan")
## koma_desimal(ax, "y")
## tampil(fig, "bab02-lln")

## -----------------------------------------------------------------------------
#| label: permainan-hipotetis
#| include: false
taruhan <- 10000; p_menang <- 0.45; modal_awal <- 500000
n_pemain <- 1000; n_putaran <- 500
ekspektasi_putaran <- taruhan * p_menang - taruhan * (1 - p_menang)
semai_lama <- .Random.seed
set.seed(2026)
hasil_putaran <- matrix(
  ifelse(runif(n_pemain * n_putaran) < p_menang, taruhan, -taruhan),
  nrow = n_pemain, ncol = n_putaran)
assign(".Random.seed", semai_lama, envir = globalenv())
saldo_judi <- matrix(modal_awal, n_pemain, n_putaran + 1)
ikut_main <- matrix(FALSE, n_pemain, n_putaran)
for (t in seq_len(n_putaran)) {
  ikut_main[, t] <- saldo_judi[, t] > 0
  saldo_judi[, t + 1] <- saldo_judi[, t] +
    ifelse(ikut_main[, t], hasil_putaran[, t], 0)
}
proporsi_habis <- colMeans(saldo_judi[, -1] <= 0)
rerata_putaran <- sum(hasil_putaran * ikut_main) / sum(ikut_main)
rerata_saldo_akhir <- mean(saldo_judi[, n_putaran + 1])
stopifnot(ekspektasi_putaran < 0,
          abs(rerata_putaran - ekspektasi_putaran) < 100,
          all(diff(proporsi_habis) >= 0))
# target Bagas: harapan pemain, bukan ekspektasi permainan
target <- 5000000
saldo_tertinggi <- max(saldo_judi)
proporsi_target <- mean(apply(saldo_judi, 1, max) >= target)
# peluang mencapai target sebelum modal habis bila putaran tidak
# dibatasi, dalam skala log: (r^i - 1) / (r^N - 1), r = (1 - p) / p
log_rasio <- log((1 - p_menang) / p_menang)
log_p_target <- log(expm1(modal_awal / taruhan * log_rasio)) -
  log(expm1(target / taruhan * log_rasio))
p_target <- exp(log_p_target)
stopifnot(proporsi_target == 0, saldo_tertinggi < target,
          p_target < 1e-30)
n_lintasan <- 30
lintasan <- do.call(rbind, lapply(seq_len(n_lintasan), function(i)
  data.frame(n = 0:n_putaran, seri = paste0("pemain-", i),
             saldo = saldo_judi[i, ] / 1000)))
rerata_lintasan <- data.frame(n = 0:n_putaran, seri = "rerata",
                              saldo = colMeans(saldo_judi) / 1000)
target_gambar <- data.frame(n = 0, seri = "target",
                            saldo = target / 1000)
garis_ekspektasi <- data.frame(
  n = 0:n_putaran, seri = "ekspektasi",
  saldo = pmax(modal_awal + ekspektasi_putaran * (0:n_putaran), 0) /
    1000)
arrow::write_parquet(rbind(lintasan, rerata_lintasan, garis_ekspektasi,
                           target_gambar),
                     "data-gambar/bab02-judi-saldo.parquet")
arrow::write_parquet(
  data.frame(n = seq_len(n_putaran), proporsi = proporsi_habis),
  "data-gambar/bab02-judi-habis.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import (gaya, tampil, koma_desimal, label_panel,
##                          TOSKA, SAWO, BATA, ABU)
## 
## gaya()
## s = pd.read_parquet("data-gambar/bab02-judi-saldo.parquet")
## h = pd.read_parquet("data-gambar/bab02-judi-habis.parquet")
## fig, (a, b) = plt.subplots(1, 2, figsize=(5.2, 2.4))
## for _, g in s[s["seri"].str.startswith("pemain")].groupby("seri"):
##     _ = a.plot(g["n"], g["saldo"], color=ABU, alpha=0.35, linewidth=0.6)
## r = s[s["seri"] == "rerata"]
## e = s[s["seri"] == "ekspektasi"]
## _ = a.plot(r["n"], r["saldo"], color=TOSKA, linewidth=1.8, label="rata-rata")
## _ = a.plot(e["n"], e["saldo"], color=BATA, linestyle="--", linewidth=1.6,
##            label="ekspektasi")
## a.set_xlabel("Putaran")
## a.set_ylabel("Saldo (ribu rupiah)")
## a.legend(fontsize=7, loc="upper right")
## target = s.loc[s["seri"] == "target", "saldo"].iloc[0]
## _ = a.annotate(
##     "target " + f"{target:,.0f}".replace(",", ".") + "\n(di luar sumbu)",
##     xy=(0.04, 1.0), xytext=(0.04, 0.80), xycoords="axes fraction",
##     fontsize=6.5, color=SAWO, ha="left", va="top",
##     arrowprops=dict(arrowstyle="-|>", color=SAWO, lw=0.9))
## koma_desimal(a, "y")
## _ = b.plot(h["n"], h["proporsi"], color=TOSKA, linewidth=1.8)
## b.set_xlabel("Putaran")
## b.set_ylabel("Proporsi modal habis")
## b.set_ylim(0, 1)
## koma_desimal(b, "y")
## label_panel([a, b])
## tampil(fig, "bab02-judi")

## -----------------------------------------------------------------------------
#| label: tbl-gabungan
#| tbl-cap: "Distribusi gabungan jenis kelamin dan status pekerjaan berserikat, CPS 1985"
gabungan <- prop.table(table(cps$gender, cps$union))
dengan_marginal <- addmargins(gabungan)
dimnames(dengan_marginal) <- list(
  c("Laki-laki", "Perempuan", "Jumlah"),
  c("Tidak berserikat", "Berserikat", "Jumlah")
)
knitr::kable(dengan_marginal, digits = 2,
             format.args = list(decimal.mark = ","))


## -----------------------------------------------------------------------------
#| label: gabungan-bersyarat
p_perempuan <- sum(gabungan["female", ])                 # marginal
p_serikat_bila_perempuan <- gabungan["female", "yes"] / p_perempuan
c(perempuan = p_perempuan,
  berserikat_bila_perempuan = p_serikat_bila_perempuan)


## -----------------------------------------------------------------------------
#| label: gabungan-kontinu
korelasi <- cor(cps$education, log_upah)
rerata_12 <- mean(log_upah[cps$education == 12])
rerata_16 <- mean(log_upah[cps$education == 16])
c(korelasi = korelasi, sekolah_12 = rerata_12, sekolah_16 = rerata_16)


## -----------------------------------------------------------------------------
#| label: data-fig-gabungan
#| include: false
pasangan <- data.frame(pendidikan = cps$education, log_upah = log_upah)
arrow::write_parquet(pasangan, "data-gambar/bab02-gabungan.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## import seaborn as sns
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab02-gabungan.parquet")
## g = sns.JointGrid(data=d, x="pendidikan", y="log_upah", height=3.6, ratio=4)
## _ = g.plot_joint(sns.scatterplot, color=TOSKA, alpha=0.45, s=14,
##                  edgecolor="none")
## _ = g.plot_marginals(sns.histplot, color=SAWO, bins=18, edgecolor="white")
## _ = g.set_axis_labels("Lama sekolah (tahun)", "ln upah per jam")
## koma_desimal(g.ax_joint, "y")
## tampil(g.figure, "bab02-gabungan")

## -----------------------------------------------------------------------------
#| label: campuran-diskret
campuran_nol <- 0.5 * dpois(0, 1) + 0.5 * dpois(0, 5)
c(campuran = campuran_nol, poisson_3 = dpois(0, 3))


## -----------------------------------------------------------------------------
#| label: data-fig-campuran-diskret
#| include: false
nilai_d <- 0:14
arrow::write_parquet(data.frame(
  y = nilai_d,
  laju_1 = dpois(nilai_d, 1),
  laju_5 = dpois(nilai_d, 5),
  campuran = 0.5 * dpois(nilai_d, 1) + 0.5 * dpois(nilai_d, 5),
  poisson_3 = dpois(nilai_d, 3)),
  "data-gambar/bab02-campuran-diskret.parquet")
mode_campuran <- nilai_d[which.max(0.5 * dpois(nilai_d, 1) +
                                      0.5 * dpois(nilai_d, 5))]


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, label_panel, LEBAR
## from gaya_gambar import TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab02-campuran-diskret.parquet")
## fig, sumbu = plt.subplots(1, 3, figsize=(LEBAR, 2.3), sharey=True)
## _ = sumbu[0].bar(d["y"], d["laju_1"], width=0.8, color=TOSKA)
## _ = sumbu[1].bar(d["y"], d["laju_5"], width=0.8, color=SAWO)
## _ = sumbu[2].bar(d["y"], d["campuran"], width=0.8, color=BATA, alpha=0.8,
##                  label="Campuran")
## _ = sumbu[2].plot(d["y"], d["poisson_3"], "o", color="black", markersize=3,
##                   label="Poisson(3)")
## for ax, nama in zip(sumbu, ["$\\lambda$ = 1", "$\\lambda$ = 5",
##                             "bobot sama"]):
##     ax.set_title(nama, fontsize=9)
##     ax.set_xlabel("$y$")
##     koma_desimal(ax, "y")
## sumbu[0].set_ylabel("Peluang")
## _ = sumbu[2].legend(fontsize=7, loc="center right")
## label_panel(sumbu, x=-0.05)
## tampil(fig, "bab02-campuran-diskret")

## -----------------------------------------------------------------------------
#| label: campuran-simulasi
m_temuan <- mean(temuan)
v_temuan <- var(temuan)
a_laju <- m_temuan^2 / (v_temuan - m_temuan)
b_laju <- m_temuan / (v_temuan - m_temuan)
laju_unit <- rgamma(10000, shape = a_laju, rate = b_laju)
y_unit <- rpois(10000, laju_unit)
c(a = a_laju, b = b_laju)
c(rerata = mean(y_unit), ragam = var(y_unit),
  rumus_ragam = a_laju / b_laju + a_laju / b_laju^2)


## -----------------------------------------------------------------------------
#| label: data-fig-campuran
#| include: false
nilai_c <- 0:14
arrow::write_parquet(data.frame(
  y = nilai_c,
  frek = as.vector(table(factor(y_unit, levels = nilai_c))) /
    length(y_unit),
  poisson = dpois(nilai_c, m_temuan),
  label_frek = paste("Campuran Poisson–gamma,",
                     angka(length(y_unit), 0), "unit simulasi"),
  label_poisson = paste0("Poisson dengan rata-rata ",
                         angka(m_temuan, 1))
), "data-gambar/bab02-campuran.parquet")


## -----------------------------------------------------------------------------
#| label: cek-campuran
#| include: false
stopifnot(var(y_unit) > 1.4 * mean(y_unit),
          mean(y_unit == 0) > 1.5 * dpois(0, m_temuan),
          mean(y_unit >= 8) >
            1.5 * ppois(7, m_temuan, lower.tail = FALSE))


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab02-campuran.parquet")
## fig, ax = plt.subplots()
## ax.bar(d["y"], d["frek"], width=0.8, color=SAWO, alpha=0.8,
##        label=d["label_frek"][0])
## ax.plot(d["y"], d["poisson"], "o-", color=TOSKA, markersize=4,
##         linewidth=1, label=d["label_poisson"][0])
## ax.set_xlabel("Cacahan per unit, $y$")
## ax.set_ylabel("Peluang")
## koma_desimal(ax, "y")
## ax.legend()
## tampil(fig, "bab02-campuran")

## -----------------------------------------------------------------------------
#| label: campuran-nb
nb_rumus <- dnbinom(0:4, size = a_laju, mu = a_laju / b_laju)
nb_integral <- sapply(0:4, function(y) {
  integrate(function(l) dpois(y, l) * dgamma(l, a_laju, b_laju),
            0, Inf)$value
})
nb_tabel <- rbind(integral = nb_integral, rumus = nb_rumus,
                  simulasi = sapply(0:4, function(y) mean(y_unit == y)))
colnames(nb_tabel) <- paste0("y=", 0:4)
round(nb_tabel, 5)


## -----------------------------------------------------------------------------
#| label: campuran-discoveries
n_tahun <- length(temuan)
c(amatan_nol = mean(temuan == 0), poisson_nol = dpois(0, m_temuan),
  nb_nol = dnbinom(0, size = a_laju, mu = m_temuan))
c(amatan_7 = sum(temuan >= 7),
  poisson_7 = n_tahun * ppois(6, m_temuan, lower.tail = FALSE),
  nb_7 = n_tahun * pnbinom(6, size = a_laju, mu = m_temuan,
                           lower.tail = FALSE))


## -----------------------------------------------------------------------------
#| label: cek-campuran-discoveries
#| include: false
stopifnot(all.equal(nb_integral, nb_rumus, tolerance = 1e-6),
          abs(dnbinom(0, size = a_laju, mu = m_temuan) -
                mean(temuan == 0)) < 0.01,
          abs(n_tahun * pnbinom(6, size = a_laju, mu = m_temuan,
                                lower.tail = FALSE) -
                sum(temuan >= 7)) < 1)

