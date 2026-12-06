# Kode R bab09 — buku1-dasar
# Diekstrak otomatis dari bab09.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab09.R

## -----------------------------------------------------------------------------
#| label: setup-bab09
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "\u2212", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
selang <- function(x, d = 3) {
  paste0("[", angka(x[1], d), "; ", angka(x[2], d), "]")
}
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)
options(width = 70)


## -----------------------------------------------------------------------------
#| label: tiga-titik
a_k <- 1 + 2
b_k <- 1 + 28
titik <- c(rata_rata = a_k / (a_k + b_k),
           median = qbeta(0.5, a_k, b_k),
           modus = (a_k - 1) / (a_k + b_k - 2))
titik


## -----------------------------------------------------------------------------
#| label: data-fig-tiga-titik
#| include: false
grid_k <- seq(0, 0.35, length.out = 701)
arrow::write_parquet(
  data.frame(theta = grid_k, densitas = dbeta(grid_k, a_k, b_k)),
  "data-gambar/bab09-tiga-titik.parquet")
arrow::write_parquet(
  data.frame(nama = c("Rata-rata", "Median", "Modus"),
             nilai = unname(titik)),
  "data-gambar/bab09-tiga-titik-garis.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA
## from gaya_gambar import ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab09-tiga-titik.parquet")
## g = pd.read_parquet("data-gambar/bab09-tiga-titik-garis.parquet")
## fig, ax = plt.subplots()
## _ = ax.plot(d["theta"], d["densitas"], color=TOSKA, linewidth=2)
## _ = ax.fill_between(d["theta"], d["densitas"], color=TOSKA, alpha=0.15)
## for (_, r), warna, gaya_g in zip(g.iterrows(), [BATA, SAWO, ABU],
##                                  ["-", "--", ":"]):
##     _ = ax.axvline(r["nilai"], color=warna, linestyle=gaya_g,
##                    linewidth=1.6, label=r["nama"])
## ax.set_xlabel(r"Tingkat pengangguran $\theta$")
## ax.set_ylabel("Densitas posterior")
## koma_desimal(ax, "x")
## ax.legend()
## tampil(fig, "bab09-tiga-titik")

## -----------------------------------------------------------------------------
#| label: data-fig-selang-nol-satu
#| include: false
setengah <- c(0.10, 0.04, 0.01)
grid_e <- seq(0.001, 0.30, by = 0.0005)
g_s <- seq(0.002, 0.30, length.out = 400)
sel_01 <- do.call(rbind, lapply(setengah, function(h) {
  massa <- pbeta(grid_e + h, a_k, b_k) - pbeta(grid_e - h, a_k, b_k)
  e <- grid_e[which.max(massa)]
  data.frame(h = h, theta = g_s, densitas = dbeta(g_s, a_k, b_k),
             terbaik = e, massa = max(massa), modus = titik[["modus"]])
}))
arrow::write_parquet(sel_01,
                     "data-gambar/bab09-selang-nol-satu.parquet")
terbaik_01 <- sapply(setengah, function(h) {
  sel_01$terbaik[sel_01$h == h][1]
})
massa_01 <- sapply(setengah, function(h) sel_01$massa[sel_01$h == h][1])
stopifnot(all(diff(abs(terbaik_01 - titik[["modus"]])) < 0),
          abs(terbaik_01[3] - titik[["modus"]]) < 0.005,
          all(diff(massa_01) < 0))


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab09-selang-nol-satu.parquet")
## fig, sumbu = plt.subplots(1, 3, figsize=(LEBAR, 2.4), sharey=True)
## for ax, (h, k) in zip(sumbu, d.groupby("h", sort=False)):
##     e = k["terbaik"].iloc[0]
##     dalam = (k["theta"] >= e - h) & (k["theta"] <= e + h)
##     _ = ax.plot(k["theta"], k["densitas"], color=TOSKA, linewidth=1.8)
##     _ = ax.fill_between(k["theta"], 0, k["densitas"], where=dalam,
##                         color=SAWO, alpha=0.7)
##     _ = ax.axvline(k["modus"].iloc[0], color=BATA, linestyle="--",
##                    linewidth=1.2)
##     ax.set_title(f"h = {100 * h:g} poin".replace(".", ","), fontsize=8)
##     ax.set_xlabel(r"$\theta$")
##     ax.set_yticks([])
##     koma_desimal(ax, "x")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab09-selang-nol-satu")

## -----------------------------------------------------------------------------
#| label: kerugian
theta_s <- rbeta(40000, a_k, b_k)
grid_est <- seq(0.01, 0.25, by = 0.0005)
k0 <- 3   # bobot kerugian bila estimasi terlalu rendah
k1 <- 1   # bobot kerugian bila estimasi terlalu tinggi
rugi <- data.frame(
  est = grid_est,
  kuadrat = sapply(grid_est, function(e) mean((theta_s - e)^2)),
  mutlak = sapply(grid_est, function(e) mean(abs(theta_s - e))),
  tak_simetris = sapply(grid_est, function(e) {
    mean(ifelse(theta_s >= e, k0 * (theta_s - e), k1 * (e - theta_s)))
  }))
rbind(
  minimum_numerik = c(rugi$est[which.min(rugi$kuadrat)],
                      rugi$est[which.min(rugi$mutlak)],
                      rugi$est[which.min(rugi$tak_simetris)]),
  rumus = c(titik[["rata_rata"]], titik[["median"]],
            qbeta(k0 / (k0 + k1), a_k, b_k)))
arrow::write_parquet(rugi, "data-gambar/bab09-kerugian.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab09-kerugian.parquet")
## fig, sumbu = plt.subplots(1, 3, figsize=(LEBAR, 2.4))
## for ax, kolom, warna, judul in [
##         (sumbu[0], "kuadrat", TOSKA, "Kuadrat"),
##         (sumbu[1], "mutlak", SAWO, "Mutlak"),
##         (sumbu[2], "tak_simetris", BATA, "Tak simetris (3 : 1)")]:
##     _ = ax.plot(d["est"], d[kolom], color=warna, linewidth=1.8)
##     i = d[kolom].idxmin()
##     _ = ax.plot(d["est"][i], d[kolom][i], "o", color=warna)
##     ax.set_title(judul)
##     ax.set_xlabel(r"$\hat{\theta}$")
##     ax.set_yticks([])
##     koma_desimal(ax, "x")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab09-kerugian")

## -----------------------------------------------------------------------------
#| label: hpd-beta
hpd_beta <- function(a, b, tingkat = 0.95) {
  lebar <- function(p) qbeta(p + tingkat, a, b) - qbeta(p, a, b)
  p <- optimize(lebar, c(0, 1 - tingkat))$minimum
  qbeta(c(p, p + tingkat), a, b)
}
sentral_k <- qbeta(c(0.025, 0.975), a_k, b_k)
hpd_k <- hpd_beta(a_k, b_k)
rbind(sentral = c(sentral_k, lebar = diff(sentral_k)),
      hpd = c(hpd_k, lebar = diff(hpd_k)))


## -----------------------------------------------------------------------------
#| label: data-fig-hpd-sentral-09
#| include: false
d_sentral <- dbeta(sentral_k, a_k, b_k)
d_hpd <- dbeta(hpd_k, a_k, b_k)
arrow::write_parquet(
  data.frame(theta = grid_k, densitas = dbeta(grid_k, a_k, b_k),
             sentral = grid_k >= sentral_k[1] & grid_k <= sentral_k[2],
             hpd = grid_k >= hpd_k[1] & grid_k <= hpd_k[2]),
  "data-gambar/bab09-hpd-sentral.parquet")
arrow::write_parquet(
  data.frame(jenis = rep(c("sentral", "hpd"), each = 2),
             theta = c(sentral_k, hpd_k),
             densitas = c(d_sentral, d_hpd)),
  "data-gambar/bab09-hpd-sentral-ujung.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab09-hpd-sentral.parquet")
## u = pd.read_parquet("data-gambar/bab09-hpd-sentral-ujung.parquet")
## fig, sumbu = plt.subplots(1, 2, sharey=True, figsize=(LEBAR, 2.6))
## for ax, kolom, warna, judul in [(sumbu[0], "sentral", SAWO, "Sentral"),
##                                 (sumbu[1], "hpd", BATA, "HPD")]:
##     _ = ax.plot(d["theta"], d["densitas"], color=TOSKA, linewidth=1.8)
##     _ = ax.fill_between(d["theta"], d["densitas"], where=d[kolom],
##                         color=warna, alpha=0.5)
##     k = u[u["jenis"] == kolom]
##     _ = ax.plot(k["theta"], k["densitas"], "o", color=ABU, markersize=4)
##     for _, r in k.iterrows():
##         _ = ax.axhline(r["densitas"], color=ABU, linestyle=":",
##                        linewidth=0.9)
##     ax.set_title(judul)
##     ax.set_xlabel(r"$\theta$")
##     koma_desimal(ax)
## sumbu[0].set_ylabel("Densitas posterior")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab09-hpd-sentral")

## -----------------------------------------------------------------------------
#| label: bimodal
grid_b <- seq(-5, 5, length.out = 4001)
lebar_b <- grid_b[2] - grid_b[1]
dens_b <- 0.5 * dnorm(grid_b, -2, 0.6) + 0.5 * dnorm(grid_b, 2, 0.6)
massa <- dens_b * lebar_b
kumulatif <- cumsum(massa)
sentral_b <- grid_b[c(which(kumulatif >= 0.025)[1],
                      which(kumulatif >= 0.975)[1])]
urut <- order(dens_b, decreasing = TRUE)
ambang <- dens_b[urut][which(cumsum(massa[urut]) >= 0.95)[1]]
dalam_hpd <- dens_b >= ambang
c(sentral_bawah = sentral_b[1], sentral_atas = sentral_b[2],
  massa_hpd = sum(massa[dalam_hpd]),
  densitas_di_nol = dens_b[which.min(abs(grid_b))])
arrow::write_parquet(
  data.frame(theta = grid_b, densitas = dens_b, hpd = dalam_hpd,
             sentral = grid_b >= sentral_b[1] & grid_b <= sentral_b[2]),
  "data-gambar/bab09-bimodal.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab09-bimodal.parquet")
## fig, sumbu = plt.subplots(1, 2, sharey=True, figsize=(LEBAR, 2.6))
## for ax, kolom, warna, judul in [(sumbu[0], "sentral", SAWO, "Sentral"),
##                                 (sumbu[1], "hpd", BATA, "HPD")]:
##     _ = ax.plot(d["theta"], d["densitas"], color=TOSKA, linewidth=1.8)
##     _ = ax.fill_between(d["theta"], d["densitas"], where=d[kolom],
##                         color=warna, alpha=0.5)
##     ax.set_title(judul)
##     ax.set_xlabel(r"$\theta$")
##     ax.set_yticks([])
##     koma_desimal(ax, "x")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab09-bimodal")

## -----------------------------------------------------------------------------
#| label: rasio-desa
theta_1 <- rbeta(40000, 3, 29)
theta_2 <- rbeta(40000, 9, 63)
rasio <- theta_2 / theta_1
c(median_rasio = median(rasio),
  bawah = unname(quantile(rasio, 0.025)),
  atas = unname(quantile(rasio, 0.975)),
  p_desa2_lebih = mean(theta_2 > theta_1))


## -----------------------------------------------------------------------------
#| label: odds-transformasi
odds <- function(p) p / (1 - p)
odds_s <- odds(rbeta(40000, a_k, b_k))
rbind(median = c(dari_sampel = median(odds_s),
                 transformasi = odds(qbeta(0.5, a_k, b_k))),
      rata_rata = c(dari_sampel = mean(odds_s),
                    transformasi = odds(a_k / (a_k + b_k))))


## -----------------------------------------------------------------------------
#| label: miskin-ringkas
p_desa <- 0.1072
a0 <- 50 * p_desa
b0 <- 50 * (1 - p_desa)
a1 <- a0 + 7
b1 <- b0 + 40 - 7
ringkas <- c(
  rata_rata = a1 / (a1 + b1), median = qbeta(0.5, a1, b1),
  modus = (a1 - 1) / (a1 + b1 - 2),
  simpangan_baku = sqrt(a1 * b1 / ((a1 + b1)^2 * (a1 + b1 + 1))),
  p_di_atas_desa = pbeta(p_desa, a1, b1, lower.tail = FALSE))
round(ringkas, 4)
sentral_90 <- qbeta(c(0.05, 0.95), a1, b1)
hpd_90 <- hpd_beta(a1, b1, 0.90)
rbind(sentral = sentral_90, hpd = hpd_90)


## -----------------------------------------------------------------------------
#| label: miskin-periksa
sampel_m <- rbeta(40000, a1, b1)
rbind(rumus = c(ringkas[["rata_rata"]], ringkas[["median"]],
                sentral_90),
      simulasi = c(mean(sampel_m), median(sampel_m),
                   quantile(sampel_m, c(0.05, 0.95))))


## -----------------------------------------------------------------------------
#| label: tbl-pagu
#| tbl-cap: "Estimasi Bayes persentase penduduk miskin kecamatan menurut rasio kerugian"
rasio_k <- c(1, 2, 3, 5)
pagu <- data.frame(
  rasio = paste0(rasio_k, " : 1"),
  kuantil = rasio_k / (rasio_k + 1),
  estimasi = qbeta(rasio_k / (rasio_k + 1), a1, b1) * 100)
knitr::kable(pagu, digits = c(0, 2, 1),
             format.args = list(decimal.mark = ","),
             col.names = c("Rasio kerugian", "Kuantil posterior",
                           "Estimasi (persen)"))


## -----------------------------------------------------------------------------
#| label: data-fig-taylor
#| include: false
n_h <- c(30, 300)
y_h <- c(2, 20)
taylor <- do.call(rbind, lapply(seq_along(n_h), function(i) {
  n <- n_h[i]
  y <- y_h[i]
  m <- y / n
  info <- n / (m * (1 - m))
  g <- seq(max(0.002, m - 4 / sqrt(info)), m + 4 / sqrt(info),
           length.out = 300)
  lnp <- function(x) dbeta(x, y + 1, n - y + 1, log = TRUE)
  data.frame(n = n, theta = g, ln_posterior = lnp(g) - lnp(m),
             parabola = -0.5 * info * (g - m)^2, modus = m,
             sb = 1 / sqrt(info))
}))
arrow::write_parquet(taylor, "data-gambar/bab09-taylor.parquet")
selisih_taylor <- sapply(n_h, function(n) {
  k <- taylor[taylor$n == n, ]
  dekat <- abs(k$theta - k$modus) <= 2 * k$sb
  max(abs(k$ln_posterior - k$parabola)[dekat])
})
stopifnot(selisih_taylor[1] > 3 * selisih_taylor[2])


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab09-taylor.parquet")
## fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, 2.8))
## for ax, (n, k) in zip(sumbu, d.groupby("n")):
##     _ = ax.plot(k["theta"], k["ln_posterior"], color=TOSKA, linewidth=1.8,
##                 label="Ln posterior")
##     _ = ax.plot(k["theta"], k["parabola"], color=BATA, linestyle="--",
##                 linewidth=1.4, label="Parabola")
##     ax.set_ylim(-8, 0.5)
##     ax.set_xlabel(r"$\theta$")
##     koma_desimal(ax, "x")
## sumbu[0].set_ylabel("Ln posterior relatif")
## sumbu[0].legend(fontsize=7, loc="lower center")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab09-taylor")

## -----------------------------------------------------------------------------
#| label: asimtotik
tpt0 <- 0.0485
ukuran <- c(30, 300, 3000, 30000)
y_ukuran <- rbinom(length(ukuran), ukuran, tpt0)
asim <- t(sapply(seq_along(ukuran), function(i) {
  n <- ukuran[i]
  y <- y_ukuran[i]
  mode <- y / n
  c(n = n, y = y, sb_posterior = sqrt((y + 1) * (n - y + 1) /
                                         ((n + 2)^2 * (n + 3))),
    sb_hampiran = sqrt(mode * (1 - mode) / n),
    bawah = qbeta(0.025, y + 1, n - y + 1),
    atas = qbeta(0.975, y + 1, n - y + 1),
    bawah_normal = mode - 1.96 * sqrt(mode * (1 - mode) / n),
    atas_normal = mode + 1.96 * sqrt(mode * (1 - mode) / n))
}))
round(asim, 4)


## -----------------------------------------------------------------------------
#| label: data-fig-asimtotik
#| include: false
kurva_asim <- do.call(rbind, lapply(seq_along(ukuran), function(i) {
  n <- ukuran[i]
  y <- y_ukuran[i]
  m <- y / n
  s <- sqrt(m * (1 - m) / n)
  g <- seq(max(0, m - 5 * max(s, 0.01)), m + 5 * max(s, 0.01),
           length.out = 400)
  data.frame(n = n, theta = g, posterior = dbeta(g, y + 1, n - y + 1),
             hampiran = if (s > 0) dnorm(g, m, s) else NA_real_,
             tpt0 = tpt0)
}))
arrow::write_parquet(kurva_asim, "data-gambar/bab09-asimtotik.parquet")


## -----------------------------------------------------------------------------
#| label: cap-asimtotik
#| include: false
knitr::opts_chunk$set(fig.cap = paste0(
  "Posterior beta dan hampiran normal menurut ukuran sampel: ",
  paste0("(", letters[1:4], ") n = ", angka(ukuran, 0),
         collapse = ", ")))


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab09-asimtotik.parquet")
## fig, sumbu = plt.subplots(2, 2, figsize=(LEBAR, 4.2))
## for ax, (n, k) in zip(sumbu.flat, d.groupby("n")):
##     _ = ax.plot(k["theta"], k["posterior"], color=TOSKA, linewidth=1.8)
##     _ = ax.plot(k["theta"], k["hampiran"], color=BATA, linestyle="--",
##                 linewidth=1.4)
##     _ = ax.axvline(k["tpt0"].iloc[0], color=ABU, linewidth=1)
##     ax.set_title(f"n = {int(n):,}".replace(",", "."))
##     ax.set_yticks([])
##     koma_desimal(ax, "x")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab09-asimtotik")

## -----------------------------------------------------------------------------
#| label: reset-cap-asimtotik
#| include: false
knitr::opts_chunk$set(fig.cap = NULL)


## -----------------------------------------------------------------------------
#| label: gagal-batas
y0 <- 0
n0 <- 50
c(modus = y0 / n0, sb_hampiran = sqrt((y0 / n0) * (1 - y0 / n0) / n0),
  rata_rata_posterior = (y0 + 1) / (n0 + 2),
  batas_atas_95 = qbeta(0.95, y0 + 1, n0 - y0 + 1))

