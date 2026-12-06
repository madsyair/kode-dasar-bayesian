# Kode R bab06 — buku1-dasar
# Diekstrak otomatis dari bab06.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab06.R

## -----------------------------------------------------------------------------
#| label: setup-bab06
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "\u2212", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)


## \begin{tikzpicture}[font=\small,
##   titik/.style={circle, fill=#1, minimum size=2.6mm, inner sep=0pt},
##   ket/.style={align=center, font=\footnotesize},
##   panah/.style={-{Stealth[length=2.2mm]}, line width=0.9pt}]
##   \draw[seriabu, line width=1pt] (-0.6, 0) -- (9.0, 0);
##   \foreach \x in {0, 3.5, 8} {
##     \draw[seriabu!60, dashed] (\x, 0) -- (\x, 2.75);
##   }
##   \node[titik=serisawo] at (0, 0) {};
##   \node[titik=seritoska] at (3.5, 0) {};
##   \node[titik=seribata] at (8, 0) {};
##   \node[ket, below=0.15cm, text=serisawo] at (0, 0)
##     {$\mu_0$\\ rata-rata prior};
##   \node[ket, below=0.15cm, text=seritoska] at (3.5, 0)
##     {$\mu_1$\\ rata-rata posterior};
##   \node[ket, below=0.15cm, text=seribata] at (8, 0)
##     {$y$\\ estimasi langsung};
##   \draw[{Stealth[length=2.2mm]}-{Stealth[length=2.2mm]}, seriabu,
##         line width=0.9pt] (0, 2.45) -- (8, 2.45)
##     node[midway, above, ket, text=black] {selisih $y - \mu_0$};
##   \draw[panah, seritoska] (0, 1.55) -- (3.5, 1.55)
##     node[midway, above, ket, text=black]
##     {prior digeser ke data:\\ $(1 - w)(y - \mu_0)$};
##   \draw[panah, seribata] (8, 0.65) -- (3.5, 0.65)
##     node[midway, above, ket, text=black]
##     {data ditarik ke prior: $w\,(y - \mu_0)$};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: data-fig-banyak
#| include: false
# satuan baku, rekaan
mu0_b <- 0; tau0_b <- 1; sigma_b <- 1; ybar_b <- 1
n_b <- c(1, 5, 25)
grid_b <- seq(-3, 3.5, length.out = 400)
banyak <- do.call(rbind, lapply(n_b, function(n) {
  pres <- 1 / tau0_b^2 + n / sigma_b^2
  mu_n <- (mu0_b / tau0_b^2 + n * ybar_b / sigma_b^2) / pres
  sd_n <- sqrt(1 / pres)
  data.frame(
    n = n, theta = rep(grid_b, 3),
    densitas = c(dnorm(grid_b, mu0_b, tau0_b),
                 dnorm(grid_b, ybar_b, sigma_b / sqrt(n)),
                 dnorm(grid_b, mu_n, sd_n)),
    kurva = rep(c("Prior", "Likelihood", "Posterior"),
                each = length(grid_b)),
    rerata_post = mu_n, sb_post = sd_n)
}))
arrow::write_parquet(banyak, "data-gambar/bab06-banyak.parquet")
ringkas_b <- unique(banyak[, c("n", "rerata_post", "sb_post")])


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import (gaya, tampil, koma_desimal, label_panel,
##                          TOSKA, SAWO, BATA)
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab06-banyak.parquet")
## gaya_garis = {"Prior": (SAWO, "--"), "Likelihood": (BATA, ":"),
##               "Posterior": (TOSKA, "-")}
## fig, sumbu = plt.subplots(1, 3, sharey=True, figsize=(7.0, 2.4))
## for ax, (n, g) in zip(sumbu, d.groupby("n")):
##     for nama, (warna, pola) in gaya_garis.items():
##         k = g[g["kurva"] == nama]
##         ax.plot(k["theta"], k["densitas"], color=warna, linestyle=pola,
##                 linewidth=1.8, label=nama)
##     ax.set_title(f"$n$ = {int(n)}", fontsize=10)
##     ax.set_xlabel(r"$\theta$")
##     koma_desimal(ax, "x")
## sumbu[0].set_ylabel("Densitas")
## koma_desimal(sumbu[0], "y")
## sumbu[0].legend(fontsize=8)
## label_panel(sumbu)
## tampil(fig, "bab06-banyak")

## -----------------------------------------------------------------------------
#| label: data-pengeluaran
y_langsung <- 1800   # estimasi langsung, ribu Rp/kapita/bulan
galat_baku <- 120    # galat baku dari rancangan sampel
rerata_prov <- 1650  # rata-rata provinsi


## \begin{tikzpicture}[font=\small]
##   \node[const] (m) {$\mu_0$};
##   \node[const, right=1.2cm of m] (t) {$\tau_0$};
##   \node[latent, below=0.9cm of $(m)!0.5!(t)$, draw=seritoska,
##         line width=1.1pt, minimum size=10mm] (theta) {$\theta$};
##   \node[obs, below=1.0cm of theta, fill=seriabu!25, draw=seriabu,
##         minimum size=10mm] (y) {$y$};
##   \node[const, left=1.0cm of y] (s) {$\sigma$};
##   \edge {m, t} {theta};
##   \edge {theta, s} {y};
##   \node[right=0.4cm of theta, align=left, font=\footnotesize,
##         text=seritoska] {$\theta \sim \mathrm{N}(\mu_0, \tau_0^2)$};
##   \node[right=0.4cm of y, align=left, font=\footnotesize,
##         text=seriabu] {$y \mid \theta \sim \mathrm{N}(\theta, \sigma^2)$};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: posterior-pengeluaran
mu0 <- 1600
tau0 <- 100
presisi_post <- 1 / tau0^2 + 1 / galat_baku^2
mu1 <- (mu0 / tau0^2 + y_langsung / galat_baku^2) / presisi_post
tau1 <- sqrt(1 / presisi_post)
w <- galat_baku^2 / (galat_baku^2 + tau0^2)   # bobot prior
interval <- qnorm(c(0.025, 0.975), mu1, tau1)
p_lebih <- pnorm(rerata_prov, mu1, tau1, lower.tail = FALSE)
c(rerata = mu1, simpangan_baku = tau1, bobot_prior = w,
  bawah = interval[1], atas = interval[2], p_lebih = p_lebih)


## -----------------------------------------------------------------------------
#| label: data-fig-pengeluaran
#| include: false
grid_p <- seq(1200, 2200, length.out = 801)
arrow::write_parquet(
  data.frame(
    theta = rep(grid_p, 3),
    densitas = c(dnorm(grid_p, mu0, tau0),
                 dnorm(grid_p, y_langsung, galat_baku),
                 dnorm(grid_p, mu1, tau1)),
    kurva = rep(c("Prior", "Likelihood (dinormalkan)", "Posterior"),
                each = length(grid_p)),
    rerata_prov = rerata_prov),
  "data-gambar/bab06-pengeluaran.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import (gaya, tampil, koma_desimal, label_panel,
##                          TOSKA, SAWO, BATA)
## from gaya_gambar import ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab06-pengeluaran.parquet")
## warna = {"Prior": SAWO, "Likelihood (dinormalkan)": BATA,
##          "Posterior": TOSKA}
## fig, ax = plt.subplots()
## for nama, w in warna.items():
##     k = d[d["kurva"] == nama]
##     _ = ax.plot(k["theta"], k["densitas"], color=w, linewidth=2,
##                 label=nama)
## _ = ax.axvline(d["rerata_prov"].iloc[0], color=ABU, linestyle="--",
##                linewidth=1)
## ax.set_xlabel(r"Rata-rata pengeluaran $\theta$ (ribu rupiah)")
## ax.set_ylabel("Densitas")
## koma_desimal(ax, "y")
## ax.legend()
## tampil(fig, "bab06-pengeluaran")

## -----------------------------------------------------------------------------
#| label: periksa-grid
grid_t <- seq(800, 2600, by = 0.5)
pembilang <- dnorm(grid_t, mu0, tau0) *
  dnorm(y_langsung, grid_t, galat_baku)
post_grid <- pembilang / sum(pembilang)
rerata_grid <- sum(grid_t * post_grid)
sb_grid <- sqrt(sum((grid_t - rerata_grid)^2 * post_grid))
rbind(rumus = c(mu1, tau1), grid = c(rerata_grid, sb_grid))


## -----------------------------------------------------------------------------
#| label: periksa-tiga
c(tertimbang = w * mu0 + (1 - w) * y_langsung,
  prior_digeser = mu0 + (y_langsung - mu0) * tau0^2 /
    (galat_baku^2 + tau0^2),
  data_ditarik = y_langsung - (y_langsung - mu0) * galat_baku^2 /
    (galat_baku^2 + tau0^2))


## -----------------------------------------------------------------------------
#| label: tbl-kepekaan-normal
#| tbl-cap: "Kepekaan posterior rata-rata pengeluaran kabupaten terhadap simpangan baku prior"
ringkas_tau <- function(tau) {
  pr <- 1 / tau^2 + 1 / galat_baku^2
  m <- (mu0 / tau^2 + y_langsung / galat_baku^2) / pr
  s <- sqrt(1 / pr)
  c(tau0 = tau, bobot_prior = galat_baku^2 / (galat_baku^2 + tau^2),
    rerata = m, simpangan_baku = s,
    p_lebih = pnorm(rerata_prov, m, s, lower.tail = FALSE))
}
kepekaan <- as.data.frame(do.call(rbind, lapply(c(50, 100, 500),
                                                ringkas_tau)))
knitr::kable(kepekaan, digits = c(0, 2, 0, 1, 2),
             format.args = list(decimal.mark = ",", big.mark = "."),
             col.names = c("$\\tau_0$", "Bobot prior",
                           "Rata-rata posterior", "Simpangan baku",
                           "P(θ > rata-rata provinsi)"))


## -----------------------------------------------------------------------------
#| label: rasio-konflik
#| include: false
rasio_konflik <- (y_langsung - mu0) / sqrt(galat_baku^2 + tau0^2)
stopifnot(abs(rasio_konflik) < 2)


## -----------------------------------------------------------------------------
#| label: data-fig-sb-sama
#| include: false
grid_s <- seq(1200, 2600, length.out = 500)
y_dua <- c(y_langsung, 2200)
sb_sama <- do.call(rbind, lapply(y_dua, function(yy) {
  m1 <- (mu0 / tau0^2 + yy / galat_baku^2) / presisi_post
  data.frame(
    y = yy, theta = rep(grid_s, 3),
    densitas = c(dnorm(grid_s, mu0, tau0),
                 dnorm(grid_s, yy, galat_baku),
                 dnorm(grid_s, m1, tau1)),
    kurva = rep(c("Prior", "Likelihood", "Posterior"),
                each = length(grid_s)),
    rerata_post = m1, sb_post = tau1)
}))
arrow::write_parquet(sb_sama, "data-gambar/bab06-sb-sama.parquet")
rerata_dua <- unique(sb_sama[, c("y", "rerata_post")])


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import (gaya, tampil, koma_desimal, label_panel,
##                          TOSKA, SAWO, BATA)
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab06-sb-sama.parquet")
## gaya_garis = {"Prior": (SAWO, "--"), "Likelihood": (BATA, ":"),
##               "Posterior": (TOSKA, "-")}
## fig, sumbu = plt.subplots(1, 2, sharey=True, figsize=(6.4, 2.6))
## for ax, (y, g) in zip(sumbu, d.groupby("y")):
##     for nama, (warna, pola) in gaya_garis.items():
##         k = g[g["kurva"] == nama]
##         ax.plot(k["theta"], k["densitas"], color=warna, linestyle=pola,
##                 linewidth=1.8, label=nama)
##     ax.set_title(f"Estimasi langsung {y:,.0f}".replace(",", "."),
##                  fontsize=10)
##     ax.set_xlabel("Rata-rata pengeluaran (ribu rupiah)")
##     koma_desimal(ax, "x")
## sumbu[0].set_ylabel("Densitas")
## koma_desimal(sumbu[0], "y")
## sumbu[0].legend(fontsize=8)
## label_panel(sumbu)
## tampil(fig, "bab06-sb-sama")

## -----------------------------------------------------------------------------
#| label: tbl-tiga-kabupaten
#| tbl-cap: "Posterior tiga kabupaten dengan estimasi langsung sama dan galat baku berbeda"
galat_kab <- c(40, 120, 300)
bobot_kab <- galat_kab^2 / (galat_kab^2 + tau0^2)
tiga <- data.frame(
  galat_baku = galat_kab, bobot_prior = bobot_kab,
  rerata_posterior = bobot_kab * mu0 + (1 - bobot_kab) * y_langsung,
  simpangan_baku = sqrt(1 / (1 / tau0^2 + 1 / galat_kab^2)))
knitr::kable(tiga, digits = c(0, 2, 0, 1),
             format.args = list(decimal.mark = ",", big.mark = "."),
             col.names = c("Galat baku", "Bobot prior",
                           "Rata-rata posterior", "Simpangan baku"))


## -----------------------------------------------------------------------------
#| label: data-fig-tiga-kabupaten
#| include: false
arrow::write_parquet(
  data.frame(
    kabupaten = paste("Galat baku", galat_kab),
    y = y_langsung,
    y_bawah = y_langsung - qnorm(0.975) * galat_kab,
    y_atas = y_langsung + qnorm(0.975) * galat_kab,
    post = tiga$rerata_posterior,
    post_bawah = qnorm(0.025, tiga$rerata_posterior,
                       tiga$simpangan_baku),
    post_atas = qnorm(0.975, tiga$rerata_posterior,
                      tiga$simpangan_baku),
    mu0 = mu0),
  "data-gambar/bab06-tiga-kabupaten.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from matplotlib.lines import Line2D
## from gaya_gambar import gaya, tampil, LEBAR, TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab06-tiga-kabupaten.parquet")
## fig, ax = plt.subplots(figsize=(LEBAR, 2.9))
## for i, r in d.reset_index(drop=True).iterrows():
##     tinggi = len(d) - 1 - i
##     _ = ax.plot([r["y_bawah"], r["y_atas"]], [tinggi + 0.15] * 2,
##                 color=BATA, linewidth=2)
##     _ = ax.plot(r["y"], tinggi + 0.15, "o", color=BATA)
##     _ = ax.plot([r["post_bawah"], r["post_atas"]], [tinggi - 0.15] * 2,
##                 color=TOSKA, linewidth=2)
##     _ = ax.plot(r["post"], tinggi - 0.15, "o", color=TOSKA)
##     _ = ax.annotate("", xy=(r["post"], tinggi - 0.08),
##                     xytext=(r["y"], tinggi + 0.08),
##                     arrowprops=dict(arrowstyle="-|>", color="#222222",
##                                     lw=0.9))
## _ = ax.axvline(d["mu0"].iloc[0], color=SAWO, linestyle="--", linewidth=1.2)
## ax.set_yticks(range(len(d)))
## ax.set_yticklabels(list(d["kabupaten"])[::-1])
## ax.set_ylim(-0.6, len(d) - 0.4)
## ax.set_xlabel("Rata-rata pengeluaran (ribu rupiah)")
## ax.legend(handles=[
##     Line2D([0], [0], color=BATA, marker="o", label="Estimasi langsung"),
##     Line2D([0], [0], color=TOSKA, marker="o", label="Posterior"),
##     Line2D([0], [0], color=SAWO, linestyle="--", label="Rata-rata prior")],
##     fontsize=8, loc="upper center", bbox_to_anchor=(0.5, -0.32), ncol=3)
## tampil(fig, "bab06-tiga-kabupaten")

## -----------------------------------------------------------------------------
#| label: morley
kecepatan <- split(morley$Speed, morley$Expt)
sigma_m <- sqrt(mean(sapply(kecepatan, var)))   # dianggap diketahui
mu_m <- 850
tau_m <- 200                                     # prior lemah
hasil <- data.frame(eksperimen = 0, rerata = mu_m, sb = tau_m)
for (e in 1:5) {
  y_e <- kecepatan[[e]]
  pr <- 1 / tau_m^2 + length(y_e) / sigma_m^2
  mu_m <- (mu_m / tau_m^2 + sum(y_e) / sigma_m^2) / pr
  tau_m <- sqrt(1 / pr)
  hasil <- rbind(hasil, data.frame(eksperimen = e, rerata = mu_m,
                                   sb = tau_m))
}
hasil


## -----------------------------------------------------------------------------
#| label: morley-sekaligus
semua <- morley$Speed
pr_all <- 1 / 200^2 + length(semua) / sigma_m^2
mu_all <- (850 / 200^2 + sum(semua) / sigma_m^2) / pr_all
c(bertahap = mu_m, sekaligus = mu_all)


## -----------------------------------------------------------------------------
#| label: periksa-morley
rerata_eks <- sapply(kecepatan, mean)
sb_amatan <- sd(rerata_eks)
sb_tiruan <- replicate(10000, {
  sd(rnorm(5, mean = mu_m, sd = sigma_m / sqrt(20)))
})
c(sb_amatan = sb_amatan, sb_harapan = sigma_m / sqrt(20),
  p_tiruan_lebih = mean(sb_tiruan >= sb_amatan))
z_eks <- (rerata_eks - mu_m) / (sigma_m / sqrt(20))
round(z_eks, 2)
stopifnot(z_eks[1] > 2, abs(z_eks[-1]) < 2, z_eks[4] < -1.5)


## -----------------------------------------------------------------------------
#| label: data-fig-morley
#| include: false
arrow::write_parquet(
  data.frame(eksperimen = 1:5, rerata = rerata_eks,
             sb_harapan = sigma_m / sqrt(20), mu_akhir = mu_m),
  "data-gambar/bab06-morley.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab06-morley.parquet")
## m = d["mu_akhir"].iloc[0]
## s = d["sb_harapan"].iloc[0]
## fig, ax = plt.subplots(figsize=(5.2, 2.8))
## _ = ax.axhspan(m - 2 * s, m + 2 * s, color=TOSKA, alpha=0.15)
## _ = ax.axhline(m, color=TOSKA, linewidth=1.5)
## _ = ax.plot(d["eksperimen"], d["rerata"], "o", color=BATA, markersize=7)
## ax.set_xticks(d["eksperimen"])
## ax.set_xlabel("Eksperimen")
## ax.set_ylabel("Kecepatan − 299.000\n(km/detik)")
## koma_desimal(ax, "y")
## tampil(fig, "bab06-morley")
