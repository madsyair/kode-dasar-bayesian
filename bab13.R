# Kode R bab13 — buku1-dasar
# Diekstrak otomatis dari bab13.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab13.R

## -----------------------------------------------------------------------------
#| label: setup-bab13
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "−", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)


## -----------------------------------------------------------------------------
#| label: fungsi-dirichlet
rdirichlet <- function(S, alpha) {
  x <- matrix(rgamma(S * length(alpha), shape = alpha),
              ncol = length(alpha), byrow = TRUE)
  x / rowSums(x)
}
uji <- rdirichlet(100000, c(2, 3, 5))
rbind(rata_sampel = colMeans(uji), rata_teori = c(2, 3, 5) / 10)


## -----------------------------------------------------------------------------
#| label: data-fig-simpleks
#| include: false
alpha_simpleks <- c(0.5, 1, 10)
sampel_simpleks <- do.call(rbind, lapply(alpha_simpleks, function(a) {
  th <- rdirichlet(1500, rep(a, 3))
  data.frame(t1 = th[, 1], t2 = th[, 2], t3 = th[, 3], alpha = a)
}))
arrow::write_parquet(sampel_simpleks,
                     "data-gambar/bab13-simpleks.parquet")


## -----------------------------------------------------------------------------
#| label: cap-simpleks
#| include: false
knitr::opts_chunk$set(fig.cap = local({
  a <- sub(".", ",", as.character(alpha_simpleks), fixed = TRUE)
  paste0(
    "Sampel Dirichlet simetris tiga kategori pada simpleks: ",
    paste0("(", letters[1:3], ") α = (", a, "; ", a, "; ", a, ")",
           collapse = ", "))
}))


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import numpy as np
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, TOSKA, ABU, LEBAR, label_panel
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab13-simpleks.parquet")
## sudut = np.array([[0, 0], [1, 0], [0.5, np.sqrt(3) / 2]])
## fig, axes = plt.subplots(1, 3, figsize=(LEBAR, 2.0))
## for ax, (a, k) in zip(axes, d.groupby("alpha")):
##     xy = k[["t1", "t2", "t3"]].to_numpy() @ sudut
##     _ = ax.scatter(xy[:, 0], xy[:, 1], s=1.5, color=TOSKA, alpha=0.35,
##                    linewidths=0)
##     _ = ax.plot(*np.vstack([sudut, sudut[:1]]).T, color=ABU,
##                 linewidth=0.8)
##     for (x, y), nama in zip(sudut, ["1", "2", "3"]):
##         _ = ax.text(x, y, nama, ha="center", va="center", fontsize=7,
##                     color=ABU, bbox=dict(fc="white", ec="none", pad=0.5))
##     ax.set_title(f"α = ({a:g}; {a:g}; {a:g})".replace(".", ","),
##                  fontsize=8)
##     ax.set_aspect("equal")
##     ax.axis("off")
## label_panel(axes)
## tampil(fig, "bab13-simpleks")

## -----------------------------------------------------------------------------
#| label: reset-cap-simpleks
#| include: false
knitr::opts_chunk$set(fig.cap = NULL)


## -----------------------------------------------------------------------------
#| label: jajak-1988
th_cbs <- rdirichlet(10000, c(1, 1, 1) + c(727, 583, 137))
selisih_cbs <- th_cbs[, 1] - th_cbs[, 2]
c(p_bush_unggul = mean(selisih_cbs > 0),
  quantile(selisih_cbs, c(0.025, 0.5, 0.975)))


## -----------------------------------------------------------------------------
#| label: data-tpak
y_kab <- c(bekerja = 262, menganggur = 22, bukan_ak = 116)
n_kab <- sum(y_kab)
c(n = n_kab,
  tpt_sampel = y_kab[["menganggur"]] /
    (y_kab[["bekerja"]] + y_kab[["menganggur"]]),
  tpak_sampel = (y_kab[["bekerja"]] + y_kab[["menganggur"]]) / n_kab)


## -----------------------------------------------------------------------------
#| label: prior-tpak
tpak_nas <- 0.7059   # TPAK Agustus 2025 (BPS, BRS 5 November 2025)
tpt_nas <- 0.0485    # TPT Agustus 2025
m0 <- c(tpak_nas * (1 - tpt_nas), tpak_nas * tpt_nas, 1 - tpak_nas)
alpha0 <- 100
alpha_prior <- alpha0 * m0
alpha_post <- alpha_prior + y_kab
rbind(komposisi_nasional = m0, alpha_prior = alpha_prior,
      alpha_post = alpha_post)


## -----------------------------------------------------------------------------
#| label: data-fig-prior-data-13
#| include: false
arrow::write_parquet(
  data.frame(kategori = c("Bekerja", "Menganggur",
                          "Bukan angkatan kerja"),
             prior = as.numeric(alpha_prior),
             data = as.numeric(y_kab),
             bagian_prior = as.numeric(alpha_prior / alpha_post)),
  "data-gambar/bab13-prior-data.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, LEBAR
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab13-prior-data.parquet")
## fig, ax = plt.subplots(figsize=(LEBAR, 2.2))
## y = range(len(d))[::-1]
## bp = 100 * d["bagian_prior"]
## _ = ax.barh(y, bp, color=SAWO, label="Bagian prior ($\\alpha_j$)")
## _ = ax.barh(y, 100 - bp, left=bp, color=TOSKA,
##             label="Bagian data ($y_j$)")
## for yi, (_, r) in zip(y, d.iterrows()):
##     f = 100 * r["bagian_prior"]
##     _ = ax.text(f / 2, yi, f"{r['prior']:.1f}".replace(".", ","),
##                 ha="center", va="center", fontsize=7)
##     _ = ax.text(f + (100 - f) / 2, yi, f"{r['data']:.0f}",
##                 ha="center", va="center", fontsize=7, color="white")
## ax.set_yticks(list(y))
## ax.set_yticklabels(d["kategori"])
## ax.set_xlim(0, 100)
## ax.set_xlabel("Bagian dari parameter posterior (%)")
## ax.legend(loc="upper center", bbox_to_anchor=(0.5, 1.22), ncol=2,
##           frameon=False, fontsize=7)
## koma_desimal(ax, "x")
## tampil(fig, "bab13-prior-data")

## \begin{tikzpicture}[font=\small]
##   \node[const] (a) {$\alpha$};
##   \node[latent, below=0.9cm of a, draw=seritoska, line width=1.1pt,
##         minimum size=10mm] (theta) {$\theta$};
##   \node[obs, below=1.0cm of theta, fill=seriabu!25, draw=seriabu,
##         minimum size=10mm] (y) {$y$};
##   \node[det, right=1.6cm of theta, draw=serisawo, line width=1.1pt,
##         minimum size=14mm, inner sep=1pt, yshift=0.8cm] (tpt) {TPT};
##   \node[det, right=1.6cm of theta, draw=serisawo, line width=1.1pt,
##         minimum size=14mm, inner sep=1pt, yshift=-1.0cm] (tpak) {TPAK};
##   \edge {a} {theta};
##   \edge {theta} {y};
##   \edge {theta} {tpt, tpak};
##   \node[left=0.4cm of theta, align=right, font=\footnotesize,
##         text=seritoska] {$\theta \sim \mathrm{Dirichlet}(\alpha)$};
##   \node[left=0.4cm of y, align=right, font=\footnotesize,
##         text=seriabu] {$y \mid \theta \sim \mathrm{Multinomial}(n, \theta)$};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: posterior-tpak
th_kab <- rdirichlet(10000, alpha_post)
tpt_post <- th_kab[, 2] / (th_kab[, 1] + th_kab[, 2])
tpak_post <- th_kab[, 1] + th_kab[, 2]
ringkas <- function(x) c(rata = mean(x), quantile(x, c(0.025, 0.975)))
rbind(TPT = ringkas(tpt_post), TPAK = ringkas(tpak_post))
p_tpt_lebih <- mean(tpt_post > tpt_nas)
p_tpak_kurang <- mean(tpak_post < tpak_nas)
c(p_tpt_lebih = p_tpt_lebih, p_tpak_kurang = p_tpak_kurang)


## -----------------------------------------------------------------------------
#| label: data-fig-tpak
#| include: false
arrow::write_parquet(
  data.frame(tpt = tpt_post, tpak = tpak_post,
             tpt_nas = tpt_nas, tpak_nas = tpak_nas),
  "data-gambar/bab13-tpak.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from matplotlib.ticker import PercentFormatter
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA
## from gaya_gambar import LEBAR, label_panel
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab13-tpak.parquet")
## fig, (a1, a2) = plt.subplots(1, 2, figsize=(LEBAR, 2.6))
## for ax, kol, nas, w, judul in [(a1, "tpt", "tpt_nas", SAWO, "TPT"),
##                                (a2, "tpak", "tpak_nas", TOSKA, "TPAK")]:
##     _ = ax.hist(100 * d[kol], bins=50, density=True, color=w,
##                 alpha=0.7, linewidth=0)
##     _ = ax.axvline(100 * d[nas].iloc[0], color=BATA, linestyle="--",
##                    linewidth=1.6, zorder=3)
##     ax.set_xlabel(f"{judul} (%)")
##     ax.set_yticks([])
##     koma_desimal(ax, "x")
## a1.set_ylabel("Densitas posterior")
## label_panel((a1, a2))
## fig.tight_layout()
## tampil(fig, "bab13-tpak")

## -----------------------------------------------------------------------------
#| label: periksa-tpak
rbind(
  TPT_simulasi = quantile(tpt_post, c(0.025, 0.5, 0.975)),
  TPT_beta = qbeta(c(0.025, 0.5, 0.975), alpha_post[2],
                   alpha_post[1]),
  TPAK_simulasi = quantile(tpak_post, c(0.025, 0.5, 0.975)),
  TPAK_beta = qbeta(c(0.025, 0.5, 0.975),
                    alpha_post[1] + alpha_post[2], alpha_post[3]))
c(p_tpt_beta = pbeta(tpt_nas, alpha_post[2], alpha_post[1],
                     lower.tail = FALSE),
  korelasi_tpt_tpak = cor(tpt_post, tpak_post))


## -----------------------------------------------------------------------------
#| label: data-fig-pencar-tpak-13
#| include: false
arrow::write_parquet(
  data.frame(tpt = tpt_post[1:1500], tpak = tpak_post[1:1500],
             korelasi = cor(tpt_post, tpak_post)),
  "data-gambar/bab13-pencar-tpak.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, LEBAR
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab13-pencar-tpak.parquet")
## fig, ax = plt.subplots(figsize=(LEBAR, 2.8))
## _ = ax.scatter(100 * d["tpak"], 100 * d["tpt"], s=4, color=TOSKA,
##                alpha=0.35, linewidths=0)
## ax.set_xlabel("TPAK (%)")
## ax.set_ylabel("TPT (%)")
## koma_desimal(ax, "xy")
## tampil(fig, "bab13-pencar-tpak")

## -----------------------------------------------------------------------------
#| label: tbl-kepekaan-dirichlet
#| tbl-cap: "Kepekaan posterior TPT kabupaten terhadap prior Dirichlet"
ringkas_prior <- function(alpha) {
  a <- alpha + y_kab
  c(rata = a[[2]] / (a[[1]] + a[[2]]),
    bawah = qbeta(0.025, a[[2]], a[[1]]),
    atas = qbeta(0.975, a[[2]], a[[1]]),
    p_lebih = pbeta(tpt_nas, a[[2]], a[[1]], lower.tail = FALSE))
}
daftar_prior <- list(c(1, 1, 1), 3 * m0, 100 * m0, 300 * m0,
                     1000 * m0)
kepekaan_dir <- t(sapply(daftar_prior, ringkas_prior))
tabel_dir <- data.frame(
  prior = c("Seragam", "Nasional, 3", "Nasional, 100",
            "Nasional, 300", "Nasional, 1.000"),
  100 * kepekaan_dir[, 1:3], p_lebih = kepekaan_dir[, 4])
knitr::kable(tabel_dir, digits = c(0, 1, 1, 1, 2),
             format.args = list(decimal.mark = ","),
             col.names = c("Prior (bobot $\\alpha_0$)",
                           "Rata-rata TPT (%)", "Batas bawah (%)",
                           "Batas atas (%)", "P(TPT > nasional)"))


## -----------------------------------------------------------------------------
#| label: data-fig-kepekaan-13
#| include: false
arrow::write_parquet(
  data.frame(prior = tabel_dir$prior, rata = tabel_dir$rata,
             bawah = tabel_dir$bawah, atas = tabel_dir$atas,
             tpt_nas = tpt_nas),
  "data-gambar/bab13-kepekaan.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, LEBAR
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab13-kepekaan.parquet")
## fig, ax = plt.subplots(figsize=(LEBAR, 2.6))
## y = list(range(len(d)))[::-1]
## _ = ax.hlines(y, d["bawah"], d["atas"], color=TOSKA, linewidth=2)
## _ = ax.plot(d["rata"], y, "o", color=TOSKA, markersize=4.5)
## _ = ax.axvline(100 * d["tpt_nas"].iloc[0], color=BATA, linestyle="--",
##                linewidth=1.6, zorder=0)
## ax.set_yticks(y)
## ax.set_yticklabels(d["prior"])
## ax.set_xlabel("TPT kabupaten (%)")
## koma_desimal(ax, "x")
## tampil(fig, "bab13-kepekaan")

## \begin{tikzpicture}[font=\small]
##   \node[latent, draw=seritoska, line width=1.1pt,
##         minimum size=10mm] (t1) {$\theta_1$};
##   \node[latent, right=2.6cm of t1, draw=seritoska, line width=1.1pt,
##         minimum size=10mm] (t2) {$\theta_2$};
##   \node[obs, below=1.0cm of t1, fill=seriabu!25, draw=seriabu,
##         minimum size=10mm] (y1) {$y_1$};
##   \node[obs, below=1.0cm of t2, fill=seriabu!25, draw=seriabu,
##         minimum size=10mm] (y2) {$y_2$};
##   \node[det, above=0.9cm of $(t1)!0.5!(t2)$, draw=serisawo,
##         line width=1.1pt, minimum size=10mm] (d) {$\delta$};
##   \edge {t1} {y1};
##   \edge {t2} {y2};
##   \edge {t1, t2} {d};
##   \node[right=0.3cm of d, font=\footnotesize, text=serisawo]
##     {$\delta = \theta_1 - \theta_2$};
##   \node[left=0.3cm of y1, font=\footnotesize, text=seriabu]
##     {$\mathrm{Bin}(n_1, \theta_1)$};
##   \node[right=0.3cm of y2, font=\footnotesize, text=seriabu]
##     {$\mathrm{Bin}(n_2, \theta_2)$};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: serikat-gender
data("CPS1985", package = "AER")
tab_gs <- table(CPS1985$gender, CPS1985$union)
tab_gs
y_l <- tab_gs["male", "yes"]
n_l <- sum(tab_gs["male", ])
y_p <- tab_gs["female", "yes"]
n_p <- sum(tab_gs["female", ])
th_l <- rbeta(10000, 1 + y_l, 1 + n_l - y_l)   # prior seragam
th_p <- rbeta(10000, 1 + y_p, 1 + n_p - y_p)
selisih_s <- th_l - th_p
rasio_s <- th_l / th_p
rbind(selisih = ringkas(selisih_s), rasio = ringkas(rasio_s))
p_l_lebih <- mean(selisih_s > 0)
p_l_lebih


## -----------------------------------------------------------------------------
#| label: data-fig-serikat
#| include: false
arrow::write_parquet(data.frame(selisih = selisih_s),
                     "data-gambar/bab13-serikat.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab13-serikat.parquet")
## fig, ax = plt.subplots(figsize=(5.2, 2.6))
## _ = ax.hist(d["selisih"], bins=50, density=True, color=TOSKA,
##             alpha=0.7, linewidth=0)
## _ = ax.axvline(0, color=ABU, linestyle="--", linewidth=1.2)
## ax.set_xlabel(r"Selisih proporsi $\theta_{\mathrm{L}} - \theta_{\mathrm{P}}$")
## ax.set_ylabel("Densitas posterior")
## koma_desimal(ax)
## tampil(fig, "bab13-serikat")

## -----------------------------------------------------------------------------
#| label: upah-gender
log_upah <- log(CPS1985$wage)
y_lk <- log_upah[CPS1985$gender == "male"]
y_pr <- log_upah[CPS1985$gender == "female"]
sampel_mu <- function(y, S = 10000) {
  n <- length(y)
  sigma2 <- (n - 1) * var(y) / rchisq(S, df = n - 1)
  rnorm(S, mean(y), sqrt(sigma2 / n))
}
selisih_u <- sampel_mu(y_lk) - sampel_mu(y_pr)
rbind(selisih_log = ringkas(selisih_u),
      rasio_upah = ringkas(exp(selisih_u)))
c(sb_laki = sd(y_lk), sb_perempuan = sd(y_pr),
  p_laki_lebih = mean(selisih_u > 0))


## -----------------------------------------------------------------------------
#| label: banding-welch
welch <- t.test(y_lk, y_pr)$conf.int
rbind(bayes = quantile(selisih_u, c(0.025, 0.975)),
      welch = as.vector(welch))

