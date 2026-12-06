# Kode R bab15 — buku1-dasar
# Diekstrak otomatis dari bab15.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab15.R

## -----------------------------------------------------------------------------
#| label: setup-bab15
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "−", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
ilmiah <- function(x, d = 1) {
  e <- floor(log10(x))
  paste0(angka(x / 10^e, d), " \u00d7 10^", sub("^-", "\u2212", e), "^")
}
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)


## -----------------------------------------------------------------------------
#| label: data-fig-prior-campuran-15
#| include: false
tpt_nas <- 0.0485    # TPT nasional Agustus 2025, sama dengan di bawah
p_h0 <- 0.5
grid_pc <- seq(0, 1, length.out = 501)
arrow::write_parquet(
  data.frame(theta = grid_pc, dens = dbeta(grid_pc, 1, 1),
             theta0 = tpt_nas, p_h0 = p_h0),
  "data-gambar/bab15-prior-campuran.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab15-prior-campuran.parquet")
## t0 = 100 * d["theta0"].iloc[0]
## p0 = d["p_h0"].iloc[0]
## fig, (a1, a2) = plt.subplots(1, 2, figsize=(LEBAR, 2.6), sharey=True)
## _ = a1.plot(100 * d["theta"], d["dens"], color=SAWO, linewidth=2)
## _ = a1.fill_between(100 * d["theta"], d["dens"], color=SAWO, alpha=0.2)
## _ = a1.plot([t0], [0], "o", color=BATA, markersize=6, clip_on=False,
##             zorder=4)
## _ = a1.annotate("luas di titik = 0", (t0, 0), xytext=(30, 0.35),
##                 fontsize=7, color=BATA,
##                 arrowprops=dict(arrowstyle="->", color=BATA,
##                                 linewidth=0.8))
## a1.set_ylabel("Densitas prior")
## _ = a2.plot(100 * d["theta"], (1 - p0) * d["dens"], color=SAWO,
##             linewidth=2)
## _ = a2.fill_between(100 * d["theta"], (1 - p0) * d["dens"], color=SAWO,
##                     alpha=0.2)
## _ = a2.annotate("", (t0, 1.12), xytext=(t0, 0),
##                 arrowprops=dict(arrowstyle="-|>", color=BATA,
##                                 linewidth=2.2, mutation_scale=9))
## _ = a2.text(t0 + 4, 0.95, r"massa $p(H_0)$ di $\theta_0$", fontsize=7,
##             color=BATA)
## _ = a2.text(55, 0.62, r"luas $1 - p(H_0)$", fontsize=7, color="black")
## for a in (a1, a2):
##     a.set_xlabel("TPT (%)")
##     a.set_xlim(0, 100)
##     a.set_ylim(0, 1.25)
##     koma_desimal(a, "x")
## label_panel((a1, a2), x=-0.12)
## fig.tight_layout()
## tampil(fig, "bab15-prior-campuran")

## -----------------------------------------------------------------------------
#| label: hemofilia-bf
lik_h0 <- 0.5^2    # pembawa: dua putra tidak terdampak
lik_h1 <- 1^2      # bukan pembawa
bf_10 <- lik_h1 / lik_h0
odds_post <- 1 * bf_10
c(faktor_bayes = bf_10, odds_posterior = odds_post,
  p_pembawa = 1 / (1 + odds_post))


## -----------------------------------------------------------------------------
#| label: bf-tpt
y_k <- 14
n_k <- 200
tpt_nas <- 0.0485
log_ml_beta <- function(y, n, a, b) {
  lchoose(n, y) + lbeta(a + y, b + n - y) - lbeta(a, b)
}
bf01_proporsi <- function(a, b, y = y_k, n = n_k, theta0 = tpt_nas) {
  exp(dbinom(y, n, theta0, log = TRUE) - log_ml_beta(y, n, a, b))
}
prior_pusat <- lapply(c(10, 100, 1000), function(k) {
  c(tpt_nas * k, (1 - tpt_nas) * k)
})
prior_h1 <- c(list(c(1, 1), c(0.5, 0.5)), prior_pusat)
ringkas_bf <- t(sapply(prior_h1, function(ab) {
  bf <- bf01_proporsi(ab[1], ab[2])
  c(bf01 = bf, p_h0 = bf / (1 + bf),
    bawah = qbeta(0.025, ab[1] + y_k, ab[2] + n_k - y_k),
    atas = qbeta(0.975, ab[1] + y_k, ab[2] + n_k - y_k))
}))
ringkas_bf


## -----------------------------------------------------------------------------
#| label: tbl-bf-tpt
#| tbl-cap: "Faktor Bayes untuk $H_0$ menurut prior di bawah $H_1$"
tabel_bf <- data.frame(
  prior = c("Seragam", "Jeffreys", "Nasional, bobot 10",
            "Nasional, bobot 100", "Nasional, bobot 1.000"),
  bf = angka(ringkas_bf[, "bf01"], 2),
  ph0 = angka(ringkas_bf[, "p_h0"], 2),
  interval = paste0(angka(100 * ringkas_bf[, "bawah"], 1), "–",
                    angka(100 * ringkas_bf[, "atas"], 1)))
knitr::kable(tabel_bf, align = "lrrr",
             col.names = c("Prior di bawah $H_1$", "$\\text{BF}_{01}$",
                           "$p(H_0 \\mid y)$", "Interval $H_1$ (%)"))


## -----------------------------------------------------------------------------
#| label: data-fig-lik-marginal-15
#| include: false
grid_lm <- seq(0.0005, 0.3, length.out = 600)
ml_seragam <- exp(log_ml_beta(y_k, n_k, 1, 1))
ml_nas100 <- exp(log_ml_beta(y_k, n_k, prior_pusat[[2]][1],
                             prior_pusat[[2]][2]))
lik_nol <- dbinom(y_k, n_k, tpt_nas)
arrow::write_parquet(
  data.frame(theta = grid_lm,
             prior_seragam = dbeta(grid_lm, 1, 1),
             prior_nas = dbeta(grid_lm, prior_pusat[[2]][1],
                               prior_pusat[[2]][2]),
             lik = dbinom(y_k, n_k, grid_lm)),
  "data-gambar/bab15-lik-marginal.parquet")
arrow::write_parquet(
  data.frame(theta0 = tpt_nas, lik_nol = lik_nol,
             ml_seragam = ml_seragam, ml_nas = ml_nas100),
  "data-gambar/bab15-lik-marginal-garis.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab15-lik-marginal.parquet")
## g = pd.read_parquet("data-gambar/bab15-lik-marginal-garis.parquet")
## fig, (a1, a2) = plt.subplots(1, 2, figsize=(LEBAR, 2.8))
## _ = a1.plot(100 * d["theta"], d["prior_seragam"], color=SAWO,
##             linewidth=1.8, label="Seragam")
## _ = a1.plot(100 * d["theta"], d["prior_nas"], color=TOSKA,
##             linewidth=1.8, label="Nasional, bobot 100")
## a1.set_ylabel("Densitas prior")
## a1.legend(fontsize=7)
## _ = a2.plot(100 * d["theta"], d["lik"], color=ABU, linewidth=1.8)
## _ = a2.axhline(g["ml_seragam"].iloc[0], color=SAWO, linestyle="--",
##                linewidth=1.4)
## _ = a2.axhline(g["ml_nas"].iloc[0], color=TOSKA, linestyle="--",
##                linewidth=1.4)
## _ = a2.plot(100 * g["theta0"].iloc[0], g["lik_nol"].iloc[0], "o",
##             color=BATA, markersize=5)
## a2.set_ylabel(r"$p(y \mid \theta)$")
## for a in (a1, a2):
##     a.set_xlabel("TPT (%)")
##     a.set_xlim(0, 30)
##     koma_desimal(a)
## label_panel((a1, a2), x=-0.12)
## fig.tight_layout()
## tampil(fig, "bab15-lik-marginal")

## -----------------------------------------------------------------------------
#| label: lambert-ml
data_l <- rep(3:7, each = 3)
ml_lambert <- function(a, x = data_l, ukuran = 10) {
  s <- sum(x)
  m <- length(x) * ukuran
  exp(sum(lchoose(ukuran, x)) + lbeta(a + s, a + m - s) - lbeta(a, a))
}
nilai_a <- c(1, 10, 20)
ml_l <- sapply(nilai_a, ml_lambert)
post_l <- t(sapply(nilai_a, function(a) {
  s <- sum(data_l)
  m <- length(data_l) * 10
  c(a = a, likelihood_marginal = ml_lambert(a),
    rata_post = (a + s) / (2 * a + m),
    sb_post = sqrt((a + s) * (a + m - s) /
                     ((2 * a + m)^2 * (2 * a + m + 1))))
}))
post_l


## -----------------------------------------------------------------------------
#| label: data-fig-lambert
#| include: false
grid_l <- seq(0.001, 0.999, length.out = 999)
arrow::write_parquet(
  do.call(rbind, lapply(nilai_a, function(a) {
    s <- sum(data_l)
    m <- length(data_l) * 10
    data.frame(a = a, theta = grid_l,
               prior = dbeta(grid_l, a, a),
               posterior = dbeta(grid_l, a + s, a + m - s),
               ml = ml_lambert(a))
  })),
  "data-gambar/bab15-lambert.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, LEBAR
## from gaya_gambar import label_panel
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab15-lambert.parquet")
## fig, axes = plt.subplots(1, 3, figsize=(LEBAR, 2.4), sharey=True)
## for ax, (a, k) in zip(axes, d.groupby("a")):
##     _ = ax.plot(k["theta"], k["prior"], color=SAWO, linewidth=1.8,
##                 label="Prior")
##     _ = ax.plot(k["theta"], k["posterior"], color=TOSKA, linewidth=1.8,
##                 label="Posterior")
##     m, e = f"{k['ml'].iloc[0]:.1e}".split("e")
##     ax.set_title(f"a = {a:g};  p(y) = {m.replace('.', ',')}" +
##                  r"$\times 10^{" + str(int(e)) + "}$", fontsize=8)
##     ax.set_xlabel(r"$\theta$")
##     koma_desimal(ax)
## axes[0].set_ylabel("Densitas")
## axes[0].legend(fontsize=7)
## label_panel(axes, x=-0.08)
## fig.tight_layout()
## tampil(fig, "bab15-lambert")

## -----------------------------------------------------------------------------
#| label: data-fig-kepekaan-bf-15
#| include: false
bobot <- 10^seq(0, 4, length.out = 200)
bf_bobot <- data.frame(
  bobot = bobot,
  bf = sapply(bobot, function(k) {
    bf01_proporsi(tpt_nas * k, (1 - tpt_nas) * k)
  }))
arrow::write_parquet(bf_bobot, "data-gambar/bab15-kepekaan-bf.parquet")
arrow::write_parquet(
  data.frame(prior = tabel_bf$prior, bf = ringkas_bf[, "bf01"],
             bobot = c(NA, NA, 10, 100, 1000)),
  "data-gambar/bab15-kepekaan-bf-prior.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR
## from gaya_gambar import TOSKA, SAWO, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab15-kepekaan-bf.parquet")
## t = pd.read_parquet("data-gambar/bab15-kepekaan-bf-prior.parquet")
## fig, ax = plt.subplots(figsize=(LEBAR, 2.9))
## _ = ax.plot(d["bobot"], d["bf"], color=TOSKA, linewidth=2)
## _ = ax.axhline(1, color=ABU, linewidth=1.0, linestyle=":")
## _ = ax.text(1.1, 0.88, r"$\mathrm{BF}_{01} = 1$", fontsize=7, color=ABU,
##             va="top")
## m = t.dropna(subset=["bobot"])
## _ = ax.plot(m["bobot"], m["bf"], "o", color=BATA, markersize=5, zorder=4)
## for _, r in m.iterrows():
##     teks = f"{r['bobot']:,.0f}".replace(",", ".")
##     _ = ax.annotate(teks, (r["bobot"], r["bf"]), xytext=(0, 7),
##                     textcoords="offset points", ha="center",
##                     fontsize=7, color=BATA)
## ax.set_xscale("log")
## ax.set_yscale("log")
## ax.set_xlabel("Bobot prior $H_1$ (pengamatan khayal)")
## ax.set_ylabel(r"$\mathrm{BF}_{01}$")
## ax.set_ylim(0.7, 20)
## ax.set_yticks([1, 2, 5, 10])
## ax.set_yticklabels(["1", "2", "5", "10"])
## ax.minorticks_off()
## ax.set_xticks([1, 10, 100, 1000, 10000])
## ax.set_xticklabels(["1", "10", "100", "1.000", "10.000"])
## tampil(fig, "bab15-kepekaan-bf")

## -----------------------------------------------------------------------------
#| label: savage-dickey-tangan
tinggi_prior <- dbeta(0.5, 1, 1)
tinggi_post <- dbeta(0.5, 1 + 9, 1 + 10 - 9)    # posterior Beta(10, 2)
bf01_soal <- tinggi_post / tinggi_prior
lik_h0_soal <- dbinom(9, 10, 0.5)
ml_h1_soal <- integrate(function(t) dbinom(9, 10, t), 0, 1)$value
stopifnot(abs(ml_h1_soal - 1 / 11) < 1e-8,
          abs(lik_h0_soal / ml_h1_soal - bf01_soal) < 1e-8)
c(prior = tinggi_prior, posterior = tinggi_post, bf01 = bf01_soal,
  lewat_integral = lik_h0_soal / ml_h1_soal)


## -----------------------------------------------------------------------------
#| label: periksa-savage-dickey
savage_dickey <- function(a, b, y = y_k, n = n_k, theta0 = tpt_nas) {
  dbeta(theta0, a + y, b + n - y) / dbeta(theta0, a, b)
}
sapply(prior_h1, function(ab) {
  c(marginal = bf01_proporsi(ab[1], ab[2]),
    savage_dickey = savage_dickey(ab[1], ab[2]))
})


## -----------------------------------------------------------------------------
#| label: data-fig-savage-dickey
#| include: false
grid_sd <- seq(0.001, 0.2, length.out = 800)
arrow::write_parquet(
  data.frame(theta = grid_sd, prior = dbeta(grid_sd, 1, 1),
             posterior = dbeta(grid_sd, 1 + y_k, 1 + n_k - y_k),
             theta0 = tpt_nas,
             d_prior = dbeta(tpt_nas, 1, 1),
             d_post = dbeta(tpt_nas, 1 + y_k, 1 + n_k - y_k)),
  "data-gambar/bab15-savage-dickey.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab15-savage-dickey.parquet")
## t0 = d["theta0"].iloc[0]
## fig, ax = plt.subplots(figsize=(5.2, 2.8))
## _ = ax.plot(100 * d["theta"], d["prior"], color=SAWO, linewidth=2,
##             label="Prior seragam")
## _ = ax.plot(100 * d["theta"], d["posterior"], color=TOSKA, linewidth=2,
##             label="Posterior")
## _ = ax.axvline(100 * t0, color=ABU, linestyle="--", linewidth=1)
## _ = ax.plot([100 * t0] * 2, [d["d_prior"].iloc[0], d["d_post"].iloc[0]],
##             "o", color=ABU, markersize=5)
## ax.set_xlabel("TPT kabupaten (%)")
## ax.set_ylabel("Densitas")
## koma_desimal(ax)
## ax.legend(fontsize=8)
## tampil(fig, "bab15-savage-dickey")

## -----------------------------------------------------------------------------
#| label: lebar-prior-bf
bf01_seragam_c <- function(c, y = y_k, n = n_k, theta0 = tpt_nas) {
  tinggi_post <- dbeta(theta0, 1 + y, 1 + n - y) /
    pbeta(c, 1 + y, 1 + n - y)
  tinggi_post / (1 / c)
}
lebar_c <- c(1, 0.5, 0.25, 0.125, 0.1, 0.08)
bf_c <- sapply(lebar_c, bf01_seragam_c)
# pemeriksaan lewat integral likelihood marginal
bf_c_integral <- sapply(lebar_c, function(c) {
  ml <- integrate(function(t) dbinom(y_k, n_k, t) / c, 0, c)$value
  dbinom(y_k, n_k, tpt_nas) / ml
})
rasio_lipat <- bf_c[1:3] / bf_c[2:4]
bf_c_min <- optimize(bf01_seragam_c, c(0.06, 0.3))
stopifnot(all(abs(bf_c / bf_c_integral - 1) < 1e-6),
          bf_c_min$objective > 0.9,
          all(abs(rasio_lipat - 2) < 0.02), bf_c[6] > bf_c[5],
          bf_c[5] < bf_c[4])
rbind(c = lebar_c, bf01 = bf_c,
      massa_dalam_prior = pbeta(lebar_c, 1 + y_k, 1 + n_k - y_k))


## -----------------------------------------------------------------------------
#| label: batas-rope
ak_kab <- 120000     # angkatan kerja kabupaten (rekaan)
per_paket <- 600     # satu paket program per 600 penganggur (rekaan)
w_rope <- per_paket / ak_kab
stopifnot(abs(w_rope - 0.005) < 1e-12)


## -----------------------------------------------------------------------------
#| label: rope-tpt
rope_tpt <- tpt_nas + c(-w_rope, w_rope)
hdi_beta <- function(a, b, tingkat = 0.95) {
  lebar <- function(p) qbeta(p + tingkat, a, b) - qbeta(p, a, b)
  p <- optimize(lebar, c(0, 1 - tingkat))$minimum
  qbeta(c(p, p + tingkat), a, b)
}
keputusan_rope <- function(hdi, rope) {
  if (hdi[1] > rope[2] || hdi[2] < rope[1]) return("tolak")
  if (hdi[1] >= rope[1] && hdi[2] <= rope[2]) return("terima")
  "tunda"
}
survei <- data.frame(n = c(200, 2000, 20000), y = c(14, 140, 980))
a0 <- tpt_nas * 100
b0 <- (1 - tpt_nas) * 100
hasil_rope <- do.call(rbind, lapply(seq_len(nrow(survei)), function(i) {
  a <- a0 + survei$y[i]
  b <- b0 + survei$n[i] - survei$y[i]
  h <- hdi_beta(a, b)
  data.frame(n = survei$n[i], y = survei$y[i], bawah = h[1],
             atas = h[2],
             p_rope = pbeta(rope_tpt[2], a, b) -
               pbeta(rope_tpt[1], a, b),
             keputusan = keputusan_rope(h, rope_tpt))
}))
hasil_rope


## -----------------------------------------------------------------------------
#| label: data-fig-rope
#| include: false
grid_r <- seq(0.02, 0.12, length.out = 1000)
arrow::write_parquet(
  do.call(rbind, lapply(seq_len(nrow(survei)), function(i) {
    a <- a0 + survei$y[i]
    b <- b0 + survei$n[i] - survei$y[i]
    data.frame(survei = paste0("n = ", angka(survei$n[i], 0)),
               urutan = i, theta = grid_r,
               densitas = dbeta(grid_r, a, b),
               bawah = hasil_rope$bawah[i], atas = hasil_rope$atas[i],
               rope_bawah = rope_tpt[1], rope_atas = rope_tpt[2])
  })),
  "data-gambar/bab15-rope.parquet")


## -----------------------------------------------------------------------------
#| label: tbl-rope
#| tbl-cap: "Aturan keputusan HPD+ROPE untuk TPT kabupaten pada tiga survei rekaan"
knitr::kable(
  data.frame(angka(hasil_rope$n, 0), angka(hasil_rope$y, 0),
             paste0(angka(100 * hasil_rope$bawah, 1), "–",
                    angka(100 * hasil_rope$atas, 1)),
             angka(hasil_rope$p_rope, 3), hasil_rope$keputusan),
  align = "rrrrl",
  col.names = c("$n$", "$y$", "HPD 95% (%)", "Peluang dalam ROPE",
                "Keputusan"))


## -----------------------------------------------------------------------------
#| label: cap-rope
#| include: false
knitr::opts_chunk$set(fig.cap = paste0(
  "Posterior TPT kabupaten pada tiga survei rekaan: ",
  paste0("(", letters[1:3], ") n = ", angka(survei$n, 0),
         collapse = ", ")))


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, ABU, LEBAR
## from gaya_gambar import label_panel
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab15-rope.parquet")
## fig, axes = plt.subplots(3, 1, figsize=(LEBAR, 4.2), sharex=True)
## for ax, (_, k) in zip(axes, d.groupby("urutan")):
##     _ = ax.axvspan(100 * k["rope_bawah"].iloc[0],
##                    100 * k["rope_atas"].iloc[0], color=ABU, alpha=0.2,
##                    linewidth=0)
##     _ = ax.plot(100 * k["theta"], k["densitas"], color=TOSKA,
##                 linewidth=1.8)
##     tinggi = k["densitas"].max()
##     _ = ax.plot([100 * k["bawah"].iloc[0], 100 * k["atas"].iloc[0]],
##                 [-0.06 * tinggi] * 2, color=TOSKA, linewidth=4,
##                 solid_capstyle="butt")
##     ax.set_yticks([])
##     ax.set_ylabel(k["survei"].iloc[0].strip(), fontsize=8)
## axes[-1].set_xlabel("TPT kabupaten (%)")
## koma_desimal(axes[-1], "x")
## label_panel(axes)
## fig.tight_layout()
## tampil(fig, "bab15-rope")

## -----------------------------------------------------------------------------
#| label: reset-cap-rope
#| include: false
knitr::opts_chunk$set(fig.cap = NULL)


## -----------------------------------------------------------------------------
#| label: data-fig-enam-kasus-15
#| include: false
kasus <- data.frame(
  bagian = letters[1:6],
  pusat = c(3, 0.1, 0.6, 1.2, 0.8, 0),
  sb = c(0.6, 0.35, 0.15, 0.3, 0.6, 1.2))
kasus$bawah <- kasus$pusat - qnorm(0.975) * kasus$sb
kasus$atas <- kasus$pusat + qnorm(0.975) * kasus$sb
rope_kasus <- c(-1, 1)
kasus$keputusan <- mapply(
  function(l, u) keputusan_rope(c(l, u), rope_kasus),
  kasus$bawah, kasus$atas)
kasus$nol_di_hpd <- kasus$bawah <= 0 & kasus$atas >= 0
stopifnot(identical(kasus$keputusan, c("tolak", "terima", "terima",
                                       "tunda", "tunda", "tunda")),
          identical(kasus$nol_di_hpd, c(FALSE, TRUE, FALSE, FALSE, TRUE,
                                        TRUE)))
grid_k <- seq(-4.5, 5, length.out = 600)
arrow::write_parquet(
  do.call(rbind, lapply(seq_len(nrow(kasus)), function(i) {
    data.frame(bagian = kasus$bagian[i], theta = grid_k,
               densitas = dnorm(grid_k, kasus$pusat[i], kasus$sb[i]),
               bawah = kasus$bawah[i], atas = kasus$atas[i],
               keputusan = kasus$keputusan[i])
  })),
  "data-gambar/bab15-enam-kasus.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, ABU, BATA, LEBAR
## from gaya_gambar import label_panel
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab15-enam-kasus.parquet")
## nama = {"tolak": "Tolak", "terima": "Terima", "tunda": "Tunda"}
## fig, axes = plt.subplots(3, 2, figsize=(LEBAR, 4.6), sharex=True)
## for ax, (_, k) in zip(axes.flat, d.groupby("bagian")):
##     _ = ax.axvspan(-1, 1, color=ABU, alpha=0.2, linewidth=0)
##     _ = ax.axvline(0, color=BATA, linestyle="--", linewidth=1)
##     _ = ax.plot(k["theta"], k["densitas"], color=TOSKA, linewidth=1.6)
##     tinggi = k["densitas"].max()
##     _ = ax.plot([k["bawah"].iloc[0], k["atas"].iloc[0]],
##                 [-0.08 * tinggi] * 2, color=TOSKA, linewidth=4,
##                 solid_capstyle="butt")
##     ax.set_title(nama[k["keputusan"].iloc[0]], fontsize=8)
##     ax.set_yticks([])
## for ax in axes[-1]:
##     ax.set_xlabel("Nilai parameter")
##     koma_desimal(ax, "x")
## label_panel(axes)
## fig.tight_layout()
## tampil(fig, "bab15-enam-kasus")

## -----------------------------------------------------------------------------
#| label: nilai-p-sampel-besar
#| include: false
# TPT sampel tepat 1,96 galat baku di atas TPT nasional untuk tiga
# ukuran survei; y = n * theta_topi boleh tidak bulat karena koefisien
# binomial saling menghapus dalam BF01
n_lindley <- c(200, 2000, 20000)
z_lindley <- qnorm(0.975)
bf01_kontinu <- function(y, n, a, b, theta0 = tpt_nas) {
  exp(y * log(theta0) + (n - y) * log(1 - theta0) -
        (lbeta(a + y, b + n - y) - lbeta(a, b)))
}
lindley <- data.frame(n = n_lindley)
lindley$theta_topi <- tpt_nas +
  z_lindley * sqrt(tpt_nas * (1 - tpt_nas) / n_lindley)
lindley$nilai_p <- 2 * pnorm(-z_lindley)
lindley$bf01 <- bf01_kontinu(n_lindley * lindley$theta_topi, n_lindley,
                             prior_pusat[[2]][1], prior_pusat[[2]][2])
lindley$p_h0 <- lindley$bf01 / (1 + lindley$bf01)
# pemeriksaan: untuk y bulat, bf01_kontinu sama dengan bf01_proporsi
rasio_cek <- bf01_kontinu(y_k, n_k, 1, 1) / bf01_proporsi(1, 1)
stopifnot(abs(rasio_cek - 1) < 1e-10,
          all(diff(lindley$p_h0) > 0), lindley$p_h0[3] > 0.6,
          lindley$p_h0[1] < 0.5)


## -----------------------------------------------------------------------------
#| label: periksa-rope
sampel_tpt <- rbeta(40000, a0 + survei$y[1],
                    b0 + survei$n[1] - survei$y[1])
uji_setara <- bayestestR::equivalence_test(
  sampel_tpt, range = rope_tpt, ci = 0.95, ci_method = "HDI")
# nama kolom batas: CI_low/CI_high (lama), HDI_low/HDI_high (0.17)
kolom_hdi <- intersect(c("CI_low", "CI_high", "HDI_low", "HDI_high"),
                       names(uji_setara))
hdi_paket <- unlist(uji_setara[kolom_hdi])
stopifnot(length(hdi_paket) == 2)
data.frame(keputusan = uji_setara$ROPE_Equivalence,
           hdi_bawah = hdi_paket[[1]], hdi_atas = hdi_paket[[2]])


## \begin{tikzpicture}[font=\small,
##   tanya/.style={rounded corners=3pt, draw=seritoska, fill=seritoska!10,
##                 line width=0.9pt, text width=4.6cm, align=center,
##                 minimum height=1.3cm, inner sep=4pt},
##   alat/.style={rounded corners=3pt, line width=0.9pt, text width=5.6cm,
##                align=center, minimum height=1.3cm, inner sep=4pt},
##   pan/.style={-{Stealth[length=2.5mm]}, seriabu, line width=1pt}]
##   \node[tanya] (q1) at (0, 3.0) {Berapa besar parameter,\\ dan ke arah mana?};
##   \node[tanya] (q2) at (0, 1.0) {Apakah perbedaannya cukup kecil untuk diabaikan?};
##   \node[tanya] (q3) at (0, -1.0)
##     {Model mana yang lebih didukung data, dan alternatifnya diskret?};
##   \node[alat, draw=serisawo, fill=serisawo!15] (a1) at (6.2, 3.0)
##     {Peluang posterior searah dan interval posterior};
##   \node[alat, draw=serisawo, fill=serisawo!15] (a2) at (6.2, 1.0)
##     {Aturan HPD+ROPE, dengan ROPE yang dapat dipertanggungjawabkan};
##   \node[alat, draw=seribata, fill=seribata!10] (a3) at (6.2, -1.0)
##     {Faktor Bayes, dengan prior \emph{proper} dan kepekaan yang dilaporkan};
##   \draw[pan] (q1) -- (a1);
##   \draw[pan] (q2) -- (a2);
##   \draw[pan] (q3) -- (a3);
## \end{tikzpicture}
