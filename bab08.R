# Kode R bab08 — buku1-dasar
# Diekstrak otomatis dari bab08.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab08.R

## -----------------------------------------------------------------------------
#| label: setup-bab08
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "−", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)
tpt_nasional <- 0.0485   # BPS: TPT Agustus 2025
m_lalu <- 0.06    # estimasi TPT survei tahun lalu (Bab 7)
s_lalu <- 0.012   # galat baku estimasi itu
# penyamaan momen beta (Bab 7)
beta_dari_momen <- function(m, s) {
  k <- m * (1 - m) / s^2 - 1
  c(a = m * k, b = (1 - m) * k)
}
prior_lalu <- beta_dari_momen(m_lalu, s_lalu)
# prior pakar Bab 7: median 5,5% dan 90% yakin di bawah 8%
selisih <- function(log_ab) {
  ab <- exp(log_ab)
  (qbeta(0.5, ab[1], ab[2]) - 0.055)^2 +
    (qbeta(0.9, ab[1], ab[2]) - 0.08)^2
}
prior_pakar <- exp(optim(log(c(5, 80)), selisih)$par)


## \begin{tikzpicture}[font=\small, >={Stealth[length=2.5mm]},
##   kotak/.style={draw=#1, fill=#1!10, rounded corners=2pt, thick,
##     align=center, minimum height=1.8cm, text width=3.5cm}]
##   \node[kotak=seritoska] (a) at (0, 0)
##     {\textbf{1. Asal prior}\\ Berasal dari luar data?};
##   \node[kotak=serisawo] (b) at (4.6, 0)
##     {\textbf{2. Konflik}\\ Prior dan data bertentangan?};
##   \node[kotak=seribata] (c) at (9.2, 0)
##     {\textbf{3. Kepekaan}\\ Kesimpulan berubah bila prior diganti?};
##   \draw[->, thick, seriabu] (a) -- (b);
##   \draw[->, thick, seriabu] (b) -- (c);
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: data-dua-kali
#| include: false
# survei tahun ini: 14 penganggur dari 200 responden
y_ini <- 14
n_ini <- 200
# prior dari proporsi dan galat baku satu survei (perlu 0 < y < n)
prior_dari <- function(y, n = n_ini) {
  p <- y / n
  beta_dari_momen(p, sqrt(p * (1 - p) / n))
}
prior_sama <- prior_dari(y_ini)
prior_ab <- list(datar = c(1, 1), sama = prior_sama, lalu = prior_lalu)
post_ab <- lapply(prior_ab, function(ab) ab + c(y_ini, n_ini - y_ini))
lebar_dua <- sapply(post_ab, function(ab) {
  diff(qbeta(c(0.025, 0.975), ab[1], ab[2]))
})
rerata_dua <- sapply(post_ab, function(ab) ab[[1]] / sum(ab))
sd_datar <- sqrt(rerata_dua[["datar"]] * (1 - rerata_dua[["datar"]]) /
                   (sum(post_ab$datar) + 1))
# cakupan yang diharapkan (pendekatan normal) dari rasio lebar
rasio_lebar <- lebar_dua[["sama"]] / lebar_dua[["datar"]]
z_sempit <- qnorm(0.975) * rasio_lebar
cakupan_teori <- 2 * pnorm(z_sempit) - 1
g_dua <- seq(0.02, 0.14, length.out = 400)
arrow::write_parquet(data.frame(
  theta = rep(g_dua, 3),
  prior = rep(c("Datar", "Data sama", "Tahun lalu"),
              each = length(g_dua)),
  densitas = unlist(lapply(post_ab, function(ab) {
    dbeta(g_dua, ab[1], ab[2])
  }))), "data-gambar/bab08-dua-kali.parquet")
# cakupan eksak: jumlah atas semua hasil survei y = 0, ..., n,
# dengan TPT sebenarnya 7%
theta_benar <- 0.07
nilai <- 0:n_ini
p_y <- dbinom(nilai, n_ini, theta_benar)
sah <- nilai > 0 & nilai < n_ini
masuk <- function(a, b) {
  qbeta(0.025, a, b) < theta_benar & theta_benar < qbeta(0.975, a, b)
}
ab_y <- t(sapply(nilai[sah], prior_dari))
cak_eksak <- c(
  datar = sum(p_y * masuk(1 + nilai, 1 + n_ini - nilai)),
  # survei kembar: survei kedua berukuran sama, saling bebas
  kembar = sum(p_y[sah] * apply(ab_y, 1, function(ab) {
    sum(p_y * masuk(ab[1] + nilai, ab[2] + n_ini - nilai))
  })),
  sama = sum(p_y[sah] * masuk(ab_y[, 1] + nilai[sah],
                              ab_y[, 2] + n_ini - nilai[sah])))
arrow::write_parquet(data.frame(
  prior = c("Datar", "Survei kembar", "Data sama"),
  cakupan = unname(cak_eksak)), "data-gambar/bab08-cakupan.parquet")
# pemeriksaan dengan simulasi: 2.000 ulangan survei
set.seed(2026)
n_ulang <- 2000
y_s <- rbinom(n_ulang, n_ini, theta_benar)
y_kembar <- rbinom(n_ulang, n_ini, theta_benar)
stopifnot(all(y_s > 0), all(y_kembar > 0))
cakup <- function(ab, y) masuk(ab[1] + y, ab[2] + n_ini - y)
cak_sim <- c(
  datar = mean(sapply(y_s, function(y) cakup(c(1, 1), y))),
  kembar = mean(mapply(function(y, yk) cakup(prior_dari(yk), y),
                       y_s, y_kembar)),
  sama = mean(sapply(y_s, function(y) cakup(prior_dari(y), y))))
mcse <- sqrt(cak_eksak * (1 - cak_eksak) / n_ulang)
stopifnot(sum(p_y[!sah]) < 1e-5,
          all(abs(cak_sim - cak_eksak) < 4 * mcse),
          abs(cak_eksak[["datar"]] - 0.95) < 0.02,
          cak_eksak[["datar"]] > 0.95,
          abs(cak_eksak[["kembar"]] - 0.95) < 0.02,
          cak_eksak[["sama"]] < 0.88,
          cak_eksak[["kembar"]] - cak_eksak[["sama"]] > 0.06,
          abs(rasio_lebar - 1 / sqrt(2)) < 0.03,
          abs(cak_eksak[["sama"]] - cakupan_teori) < 0.02,
          lebar_dua[["sama"]] < 0.8 * lebar_dua[["datar"]],
          lebar_dua[["lalu"]] < lebar_dua[["sama"]],
          abs(rerata_dua[["sama"]] - rerata_dua[["datar"]]) <
            0.3 * sd_datar)


## \begin{tikzpicture}[font=\small, >={Stealth[length=2.5mm]},
##   kotak/.style={draw=#1, fill=#1!10, rounded corners=2pt, thick,
##     align=center, minimum height=1.1cm, text width=3.1cm}]
##   \node[kotak=seriabu] (data) at (0, 0) {Data survei};
##   \node[kotak=seribata] (prior) at (4.6, 1.5) {Prior dari data yang sama};
##   \node[kotak=seritoska] (post) at (9.2, 0) {Posterior};
##   \draw[->, thick, seribata] (data) -- (prior)
##     node[midway, above left, font=\footnotesize, seribata] {kali pertama};
##   \draw[->, thick, seribata] (prior) -- (post);
##   \draw[->, thick, seritoska] (data) -- (post)
##     node[midway, below, font=\footnotesize, seritoska]
##     {kali kedua, lewat \textit{likelihood}};
## \end{tikzpicture}

## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA, ABU, PALET, LEBAR, TINGGI
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab08-dua-kali.parquet")
## c = pd.read_parquet("data-gambar/bab08-cakupan.parquet")
## warna = {"Datar": ABU, "Data sama": BATA, "Tahun lalu": TOSKA,
##          "Survei kembar": PALET[4]}
## fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(LEBAR, TINGGI))
## for label, g in d.groupby("prior", sort=False):
##     ax1.plot(100 * g["theta"], g["densitas"], color=warna[label],
##              linewidth=1.6, label=label)
## ax1.set_xlabel("TPT (%)")
## ax1.set_ylabel("Densitas posterior")
## ax1.set_ylim(0, 1.3 * d["densitas"].max())
## ax1.legend(fontsize=7, loc="upper right", title="Prior",
##            title_fontsize=7)
## ax2.bar(range(len(c)), c["cakupan"], color=[warna[p] for p in c["prior"]])
## ax2.axhline(0.95, color=SAWO, linestyle="--", linewidth=1.2)
## ax2.set_xticks(range(len(c)))
## ax2.set_xticklabels(c["prior"].str.replace(" ", "\n"), fontsize=8)
## ax2.set_ylim(0, 1)
## ax2.set_ylabel("Cakupan")
## koma_desimal(ax1, "x")
## koma_desimal(ax2, "y")
## label_panel((ax1, ax2))
## tampil(fig, "bab08-dua-kali")

## -----------------------------------------------------------------------------
#| label: pseudo-prior
#| include: false
# dua model untuk data yang sama: M1 prior tahun lalu, M2 prior datar,
# peluang prior setiap model 1/2
ab_m <- rbind(m1 = prior_lalu, m2 = c(1, 1))
# ln likelihood marginal = ln peluang prediktif prior beta-binomial
ln_bb <- function(y, n, a, b) {
  lchoose(n, y) + lbeta(a + y, b + n - y) - lbeta(a, b)
}
marg <- exp(ln_bb(y_ini, n_ini, ab_m[, 1], ab_m[, 2]))
p_m1_tepat <- marg[[1]] / sum(marg)
# pseudo-prior q tidak dikalikan likelihood: hanya luasnya (= 1) yang
# masuk ke p(M1 | y); diperiksa dengan integral numerik untuk dua q
g_q <- (seq_len(20000) - 0.5) / 20000
luas <- function(f) mean(f(g_q))
q_post <- function(k) {
  function(t) dbeta(t, ab_m[k, 1] + y_ini, ab_m[k, 2] + n_ini - y_ini)
}
q_beta22 <- function(t) dbeta(t, 2, 2)
p_m1_q <- c(
  posterior = marg[[1]] * luas(q_post(2)) /
    (marg[[1]] * luas(q_post(2)) + marg[[2]] * luas(q_post(1))),
  beta22 = marg[[1]] * luas(q_beta22) /
    (marg[[1]] * luas(q_beta22) + marg[[2]] * luas(q_beta22)))
stopifnot(abs(marg[[2]] - 1 / (n_ini + 1)) < 1e-12,
          marg[[1]] > 10 * marg[[2]],
          all(abs(p_m1_q - p_m1_tepat) < 1e-6),
          p_m1_tepat > 0.9)


## -----------------------------------------------------------------------------
#| label: konflik-prior
#| include: false
# survei tahun ini: 14 dari 200 (tanpa konflik) dan 30 dari 200
# sesudah pabrik tutup; prior survei tahun lalu
y_kf <- c(biasa = y_ini, konflik = 30)
p_kf <- y_kf[["konflik"]] / n_ini
batas_ekor <- 0.001
batas_r <- 2
t_uji <- 0.15
# letak data pada distribusi prediktif prior (beta-binomial,
# ln_bb dari chunk pseudo-prior)
nilai_kf <- 0:n_ini
pp_lalu <- exp(ln_bb(nilai_kf, n_ini, prior_lalu[1], prior_lalu[2]))
kum_lalu <- cumsum(pp_lalu)
rentang_pp <- c(nilai_kf[which(kum_lalu >= 0.025)[1]],
                nilai_kf[which(kum_lalu >= 0.975)[1]])
ekor_kf <- sapply(y_kf, function(y) sum(pp_lalu[nilai_kf >= y]))
# selisih terbakukan seperti rasio_konflik Bab 6
rasio_kf <- sapply(y_kf, function(y) {
  p <- y / n_ini
  (p - m_lalu) / sqrt(p * (1 - p) / n_ini + s_lalu^2)
})
# penyebut dengan m sebagai pengganti proporsi sampel
rasio_m <- (p_kf - m_lalu) /
  sqrt(m_lalu * (1 - m_lalu) / n_ini + s_lalu^2)
ki_kf <- qbeta(c(0.025, 0.975), prior_lalu[1] + y_kf[["konflik"]],
               prior_lalu[2] + n_ini - y_kf[["konflik"]])
ki_datar <- qbeta(c(0.025, 0.975), 1 + y_kf[["konflik"]],
                  1 + n_ini - y_kf[["konflik"]])
# prior campuran: tahun lalu dan Beta(2, 30) dari subbab prior nol
ab_kf <- rbind(lalu = prior_lalu, lebar = c(2, 30))
lam_kf <- c(lalu = 0.8, lebar = 0.2)
bobot_kf <- sapply(y_kf, function(y) {
  lw <- log(lam_kf) + ln_bb(y, n_ini, ab_kf[, 1], ab_kf[, 2])
  exp(lw - max(lw)) / sum(exp(lw - max(lw)))
})
rerata_kf <- sapply(names(y_kf), function(k) {
  y <- y_kf[[k]]
  c(beta = (prior_lalu[[1]] + y) / (sum(prior_lalu) + n_ini),
    campuran = sum(bobot_kf[, k] * (ab_kf[, 1] + y) /
                     (rowSums(ab_kf) + n_ini)))
})
d_lalu15 <- dbeta(t_uji, prior_lalu[1], prior_lalu[2])
d_camp15 <- sum(lam_kf * dbeta(t_uji, ab_kf[, 1], ab_kf[, 2]))
# peluang prediktif prior setiap komponen, p_k(y), dan rasionya
pk_kf <- sapply(y_kf, function(y) {
  exp(ln_bb(y, n_ini, ab_kf[, 1], ab_kf[, 2]))
})
rasio_pk <- c(biasa = pk_kf["lalu", "biasa"] / pk_kf["lebar", "biasa"],
              konflik = pk_kf["lebar", "konflik"] /
                pk_kf["lalu", "konflik"])
# data gambar: posterior kedua prior dan posterior prior datar
g_kf <- seq(0.005, 0.25, length.out = 500)
post_camp <- function(y, k) {
  rowSums(sapply(1:2, function(j) {
    bobot_kf[j, k] *
      dbeta(g_kf, ab_kf[j, 1] + y, ab_kf[j, 2] + n_ini - y)
  }))
}
arrow::write_parquet(do.call(rbind, lapply(names(y_kf), function(k) {
  y <- y_kf[[k]]
  data.frame(
    kasus = k, theta = rep(g_kf, 4),
    kurva = rep(c("Prior tahun lalu", "Data saja (prior datar)",
                  "Posterior, prior beta", "Posterior, prior campuran"),
                each = length(g_kf)),
    densitas = c(dbeta(g_kf, prior_lalu[1], prior_lalu[2]),
                 dbeta(g_kf, 1 + y, 1 + n_ini - y),
                 dbeta(g_kf, prior_lalu[1] + y,
                       prior_lalu[2] + n_ini - y),
                 post_camp(y, k)))
})), "data-gambar/bab08-konflik.parquet")
# pemeriksaan dengan grid
g_cek <- (seq_len(20000) - 0.5) / 20000
rerata_grid <- sapply(y_kf, function(y) {
  f <- (lam_kf[1] * dbeta(g_cek, ab_kf[1, 1], ab_kf[1, 2]) +
          lam_kf[2] * dbeta(g_cek, ab_kf[2, 1], ab_kf[2, 2])) *
    dbinom(y, n_ini, g_cek)
  sum(g_cek * f) / sum(f)
})
stopifnot(ki_kf[1] > m_lalu, ki_kf[2] < p_kf,
          diff(ki_kf) < 0.6 * diff(ki_datar),
          y_kf[["konflik"]] > rentang_pp[2],
          y_kf[["biasa"]] >= rentang_pp[1],
          y_kf[["biasa"]] <= rentang_pp[2],
          ekor_kf[["konflik"]] < batas_ekor, ekor_kf[["biasa"]] > 0.2,
          rasio_kf[["konflik"]] > batas_r, abs(rasio_kf[["biasa"]]) < 1,
          rasio_m > rasio_kf[["konflik"]],
          d_lalu15 < batas_ekor, d_camp15 > 0.1,
          d_camp15 / d_lalu15 > 1e4, all(rasio_pk > 1),
          ekor_kf[["konflik"]] < 0.025 / 10,
          bobot_kf["lalu", "biasa"] > lam_kf[["lalu"]],
          bobot_kf["lebar", "konflik"] > 0.9,
          abs(rerata_kf["campuran", "biasa"] -
                rerata_kf["beta", "biasa"]) < 0.002,
          abs(rerata_kf["campuran", "konflik"] - p_kf) <
            0.5 * abs(rerata_kf["beta", "konflik"] - p_kf),
          all(abs(rerata_grid - rerata_kf["campuran", ]) < 1e-6))


## -----------------------------------------------------------------------------
#| label: prosedur-prediktif-prior
#| include: false
# prosedur dua langkah untuk distribusi prediktif prior; status RNG
# dikembalikan agar simulasi lain di bab ini tidak berubah
rng_lama <- .Random.seed
set.seed(808)
n_dualangkah <- 10000
theta_dualangkah <- rbeta(n_dualangkah, prior_lalu[1], prior_lalu[2])
y_dualangkah <- rbinom(n_dualangkah, n_ini, theta_dualangkah)
rentang_dualangkah <- quantile(y_dualangkah, c(0.025, 0.975), type = 1)
assign(".Random.seed", rng_lama, envir = globalenv())
stopifnot(all(abs(rentang_dualangkah - rentang_pp) <= 1))


## -----------------------------------------------------------------------------
#| label: data-fig-prediktif-prior
#| include: false
tampil_pp <- nilai_kf <= 45
arrow::write_parquet(
  data.frame(y = nilai_kf[tampil_pp], peluang = pp_lalu[tampil_pp],
             dalam = nilai_kf[tampil_pp] >= rentang_pp[1] &
               nilai_kf[tampil_pp] <= rentang_pp[2],
             biasa = y_kf[["biasa"]], konflik = y_kf[["konflik"]],
             n = n_ini),
  "data-gambar/bab08-prediktif-prior.parquet")
stopifnot(sum(pp_lalu[!tampil_pp]) < 1e-6)


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab08-prediktif-prior.parquet")
## yb, yk, n = (int(d[k][0]) for k in ("biasa", "konflik", "n"))
## fig, ax = plt.subplots()
## warna = [TOSKA if x else ABU for x in d["dalam"]]
## _ = ax.bar(d["y"], d["peluang"], color=warna, width=0.8)
## _ = ax.axvline(yb, color=BATA, linestyle="--", linewidth=1.4)
## _ = ax.axvline(yk, color=BATA, linewidth=1.8)
## ax.text(yb + 0.5, d["peluang"].max(), f"{yb} (tanpa konflik)",
##         color=BATA, fontsize=8, va="top")
## ax.text(yk - 0.5, 0.6 * d["peluang"].max(), f"{yk} (konflik)",
##         color=BATA, fontsize=8, ha="right", va="top")
## ax.set_xlabel(f"Banyaknya penganggur dari {n} responden")
## ax.set_ylabel("Peluang prediktif prior")
## koma_desimal(ax, "y")
## tampil(fig, "bab08-prediktif-prior")

## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA, ABU, LEBAR, TINGGI
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab08-konflik.parquet")
## garis = {"Prior tahun lalu": (ABU, ":"),
##          "Data saja (prior datar)": (BATA, "-."),
##          "Posterior, prior beta": (SAWO, "--"),
##          "Posterior, prior campuran": (TOSKA, "-")}
## fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, TINGGI))
## for ax, kasus in zip(sumbu, ["biasa", "konflik"]):
##     k = d[d["kasus"] == kasus]
##     for nama, (warna, jenis) in garis.items():
##         g = k[k["kurva"] == nama]
##         _ = ax.plot(100 * g["theta"], g["densitas"], color=warna,
##                     linestyle=jenis, linewidth=1.6, label=nama)
##     ax.set_xlabel("TPT (%)")
##     koma_desimal(ax, "x")
## sumbu[0].set_ylabel("Densitas")
## # ruang di atas kurva panel (a) agar legenda tidak menutupi kurva
## sumbu[0].set_ylim(0, 1.8 * d[d["kasus"] == "biasa"]["densitas"].max())
## sumbu[0].legend(fontsize=7, loc="upper right")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab08-konflik")

## -----------------------------------------------------------------------------
#| label: prior-t
#| include: false
# prior t di skala logit: pusat dan skala dari hampiran normal prior
# tahun lalu di skala logit (metode delta), derajat bebas nu
pusat_t <- qlogis(m_lalu)
skala_t <- s_lalu / (m_lalu * (1 - m_lalu))
nu_t <- c(cauchy = 1, normal = 1000)
g_logit <- seq(-8, 1, length.out = 6001)
post_t <- function(y, nu, n = n_ini) {
  w <- dt((g_logit - pusat_t) / skala_t, nu) *
    dbinom(y, n, plogis(g_logit))
  w <- w / sum(w)
  th <- plogis(g_logit)
  kum <- cumsum(w)
  c(rerata = sum(w * th), bawah = th[which(kum >= 0.025)[1]],
    atas = th[which(kum >= 0.975)[1]])
}
hasil_t <- lapply(y_kf, function(y) {
  sapply(nu_t, function(v) post_t(y, v))
})
# jarak data konflik dari pusat prior, dalam satuan skala, dan rasio
# densitas Cauchy terhadap normal di titik itu
z_kf <- (qlogis(p_kf) - pusat_t) / skala_t
rasio_ekor <- dt(z_kf, 1) / dnorm(z_kf)
stopifnot(abs(hasil_t$biasa["rerata", "cauchy"] -
                hasil_t$biasa["rerata", "normal"]) < 0.002,
          abs(hasil_t$konflik["rerata", "normal"] -
                rerata_kf["beta", "konflik"]) < 0.01,
          abs(hasil_t$konflik["rerata", "cauchy"] - p_kf) <
            0.25 * abs(hasil_t$konflik["rerata", "normal"] - p_kf),
          diff(hasil_t$konflik[c("bawah", "atas"), "cauchy"]) >
            diff(hasil_t$konflik[c("bawah", "atas"), "normal"]),
          diff(hasil_t$konflik[c("bawah", "atas"), "cauchy"]) >
            0.85 * diff(ki_datar),
          z_kf > 4, rasio_ekor > 100)


## -----------------------------------------------------------------------------
#| label: tbl-kepekaan-prior
#| tbl-cap: "Posterior TPT kabupaten menurut prior dan ukuran sampel"
#| tbl-colwidths: [28, 12, 12, 12, 12, 12, 12]
daftar_prior <- list(
  "Seragam" = c(1, 1),
  "Jeffreys" = c(0.5, 0.5),
  "Tahun lalu" = prior_lalu,
  "Tahun lalu, dilebarkan" = prior_lalu / 4,
  "Pakar" = prior_pakar)
ukuran <- c(100, 200, 2000)
stopifnot(all(abs(0.07 * ukuran - round(0.07 * ukuran)) < 1e-8))
kepekaan <- do.call(rbind, lapply(names(daftar_prior), function(nm) {
  p <- daftar_prior[[nm]]
  do.call(rbind, lapply(ukuran, function(n) {
    y <- round(0.07 * n)
    a1 <- p[1] + y
    b1 <- p[2] + n - y
    data.frame(prior = nm, n = n, rerata = a1 / (a1 + b1),
               p_lebih = pbeta(tpt_nasional, a1, b1,
                               lower.tail = FALSE))
  }))
}))
tabel_lebar <- reshape(kepekaan, idvar = "prior", timevar = "n",
                       direction = "wide")
knitr::kable(tabel_lebar, digits = 3, row.names = FALSE,
             format.args = list(decimal.mark = ","),
             col.names = c("Prior", "$\\bar\\theta_{100}$", "$P_{100}$",
                           "$\\bar\\theta_{200}$", "$P_{200}$",
                           "$\\bar\\theta_{2000}$", "$P_{2000}$"))


## -----------------------------------------------------------------------------
#| label: data-fig-kepekaan
#| include: false
n_grid <- round(10^seq(log10(20), log10(5000), length.out = 60))
kurva <- do.call(rbind, lapply(names(daftar_prior), function(nm) {
  p <- daftar_prior[[nm]]
  y <- 0.07 * n_grid
  data.frame(prior = nm, n = n_grid,
             rerata = (p[1] + y) / (p[1] + p[2] + n_grid))
}))
kurva$tpt_nasional <- tpt_nasional
arrow::write_parquet(kurva, "data-gambar/bab08-kepekaan.parquet")
rentang_p <- tapply(kepekaan$p_lebih, kepekaan$n, range)
# ukuran sampel terkecil yang memenuhi tiap kriteria (y = 0,07 n)
p_n <- function(n) {
  sapply(daftar_prior, function(p) {
    pbeta(tpt_nasional, p[1] + 0.07 * n, p[2] + 0.93 * n,
          lower.tail = FALSE)
  })
}
n_cari <- 20:5000
p_cari <- sapply(n_cari, p_n)
n_semua_09 <- n_cari[which(apply(p_cari, 2, min) > 0.9)[1]]
n_selisih_001 <- n_cari[which(apply(p_cari, 2, function(v) {
  diff(range(v))
}) < 0.01)[1]]
stopifnot(all(apply(p_cari[, n_cari >= n_semua_09], 2, min) > 0.9))
# prior tahun lalu: rata-rata terendah, peluang tertinggi
for (n in c(100, 200)) {
  k <- kepekaan[kepekaan$n == n, ]
  stopifnot(k$rerata[k$prior == "Tahun lalu"] <= sort(k$rerata)[2],
            k$p_lebih[k$prior == "Tahun lalu"] == max(k$p_lebih))
}
p_prior_lalu <- pbeta(tpt_nasional, prior_lalu[1], prior_lalu[2],
                      lower.tail = FALSE)
# arah gambar: noninformatif dari atas, informatif dari bawah; prior
# tahun lalu paling jauh dari 7% pada n terbesar
info <- kurva$prior %in% c("Tahun lalu", "Tahun lalu, dilebarkan",
                           "Pakar")
n_maks <- kurva$n == max(n_grid)
stopifnot(all(kurva$rerata[!info] > 0.07),
          all(kurva$rerata[info] < 0.07),
          kurva$prior[n_maks][which.max(abs(kurva$rerata[n_maks] -
                                                0.07))] == "Tahun lalu")


## -----------------------------------------------------------------------------
#| label: periksa-peluang
set.seed(2026)
n_mc <- 1e5
p_lalu <- daftar_prior[["Tahun lalu"]]
tarik <- rbeta(n_mc, p_lalu[1] + 7, p_lalu[2] + 93)
p_mc <- mean(tarik > tpt_nasional)
p_rumus <- kepekaan$p_lebih[kepekaan$prior == "Tahun lalu" &
                              kepekaan$n == 100]
round(c(monte_carlo = p_mc, mcse = sqrt(p_mc * (1 - p_mc) / n_mc),
        rumus = p_rumus), 4)


## -----------------------------------------------------------------------------
#| label: cek-peluang
#| include: false
stopifnot(abs(p_mc - p_rumus) < 4 * sqrt(p_mc * (1 - p_mc) / n_mc))


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, PALET, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab08-kepekaan.parquet")
## fig, ax = plt.subplots()
## # garis utuh: prior noninformatif; garis putus-putus: prior informatif
## jenis = {"Seragam": "-", "Jeffreys": "-"}
## for warna, (nama, k) in zip(PALET, d.groupby("prior", sort=False)):
##     _ = ax.plot(k["n"], 100 * k["rerata"], color=warna, linewidth=1.8,
##                 linestyle=jenis.get(nama, "--"), label=nama)
## _ = ax.axhline(100 * d["tpt_nasional"].iloc[0], color=ABU, linestyle=":",
##                linewidth=1)
## ax.set_xscale("log")
## ax.set_xlabel("Ukuran sampel $n$ (skala logaritma)")
## ax.set_ylabel("Rata-rata posterior TPT (%)")
## koma_desimal(ax, "y")
## ax.legend(fontsize=8)
## tampil(fig, "bab08-kepekaan-prior")
