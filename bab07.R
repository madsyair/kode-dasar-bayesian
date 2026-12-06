# Kode R bab07 — buku1-dasar
# Diekstrak otomatis dari bab07.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab07.R

## -----------------------------------------------------------------------------
#| label: setup-bab07
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "\u2212", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)
tpt_nasional <- 0.0485   # BPS: TPT Agustus 2025
m_lalu <- 0.06    # estimasi TPT survei tahun lalu
s_lalu <- 0.012   # galat baku estimasi itu


## \begin{tikzpicture}[font=\small, >={Stealth[length=2.5mm]},
##   kotak/.style={draw=#1, fill=#1!10, rounded corners=2pt, thick,
##     align=center, minimum height=1.1cm, text width=3.1cm}]
##   \node[kotak=seriabu] (data) at (0, 0) {Data survei\\ kabupaten kecil};
##   \node[kotak=seritoska] (p1) at (4.6, 1.3) {Prior survei\\ tahun lalu};
##   \node[kotak=serisawo] (p2) at (4.6, -1.3) {Prior seragam};
##   \node[kotak=seritoska] (e1) at (9.2, 1.3) {Estimasi TPT\\ analis pertama};
##   \node[kotak=serisawo] (e2) at (9.2, -1.3) {Estimasi TPT\\ analis kedua};
##   \draw[->, thick, seriabu] (data.east) -- (p1.west);
##   \draw[->, thick, seriabu] (data.east) -- (p2.west);
##   \draw[->, thick, seritoska] (p1) -- (e1);
##   \draw[->, thick, serisawo] (p2) -- (e2);
##   \draw[<->, thick, seribata, dashed] (e1) -- (e2)
##     node[midway, right, seribata, font=\large\bfseries] {?};
## \end{tikzpicture}

## \begin{tikzpicture}[font=\small, scale=1.2,
##   titik/.style={circle, fill=#1, minimum size=3mm, inner sep=0pt},
##   ket/.style={align=center, font=\footnotesize, text width=2.5cm}]
##   \shade[left color=seriabu!15, right color=seritoska!60]
##     (0, -0.12) rectangle (10.4, 0.12);
##   \draw[-{Stealth[length=3mm]}, seritoska, line width=1pt]
##     (0, 0) -- (10.8, 0);
##   \node[anchor=west, font=\footnotesize, seriabu] at (0, 0.45)
##     {sedikit informasi};
##   \node[anchor=east, font=\footnotesize, seritoska] at (10.8, 0.45)
##     {banyak informasi};
##   \foreach \x/\w/\j/\c in {
##       0.8/seriabu/Noninformatif/{Beta(1, 1)\\ Beta(0,5; 0,5)},
##       3.8/serisawo/{\textit{Weakly informative}}/{TPT hampir\\ pasti $<$ 30\%},
##       6.8/seritoska/Informatif/{TPT tahun lalu\\ $6 \pm 1{,}2$\%},
##       9.8/seribata/Bernilai nol/{TPT pasti\\ $<$ 6\%}} {
##     \node[titik=\w] at (\x, 0) {};
##     \node[ket, below=0.25cm] at (\x, 0) {\textbf{\j}\\ \c};
##   }
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: momen-beta
beta_dari_momen <- function(m, s) {
  k <- m * (1 - m) / s^2 - 1
  c(a = m * k, b = (1 - m) * k)
}
prior_lalu <- beta_dari_momen(m_lalu, s_lalu)
prior_lalu
sum(prior_lalu)   # prior sample size


## -----------------------------------------------------------------------------
#| label: elisitasi
pakar <- data.frame(
  pakar = rep(1:6, each = 2),
  peluang = rep(c(0.25, 0.75), times = 6),
  kuantil = c(6, 10, 5, 9, 7, 12, 4, 8, 6, 11, 8, 13)
)
pakar$z <- qnorm(pakar$peluang)
garis <- lm(kuantil ~ z, data = pakar)
mu_pakar <- unname(coef(garis)[1])
sigma_pakar <- unname(coef(garis)[2])
c(mu = mu_pakar, sigma = sigma_pakar)


## -----------------------------------------------------------------------------
#| label: data-fig-elisitasi
#| include: false
z_garis <- seq(-1, 1, length.out = 50)
arrow::write_parquet(
  data.frame(pakar,
             z_geser = pakar$z + runif(nrow(pakar), -0.04, 0.04)),
  "data-gambar/bab07-elisitasi.parquet")
arrow::write_parquet(
  data.frame(z = z_garis, kuantil = mu_pakar + sigma_pakar * z_garis),
  "data-gambar/bab07-elisitasi-garis.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab07-elisitasi.parquet")
## g = pd.read_parquet("data-gambar/bab07-elisitasi-garis.parquet")
## fig, ax = plt.subplots()
## _ = ax.scatter(d["z_geser"], d["kuantil"], color=BATA, s=24,
##                label="Jawaban pakar")
## _ = ax.plot(g["z"], g["kuantil"], color=TOSKA, linewidth=2,
##             label="Garis regresi")
## ax.set_xlabel("Kuantil normal baku $z$")
## ax.set_ylabel("Tambahan upah per tahun sekolah (%)")
## koma_desimal(ax, "x")
## ax.legend()
## tampil(fig, "bab07-elisitasi")

## -----------------------------------------------------------------------------
#| label: elisitasi-beta
selisih <- function(log_ab) {
  ab <- exp(log_ab)
  (qbeta(0.5, ab[1], ab[2]) - 0.055)^2 +
    (qbeta(0.9, ab[1], ab[2]) - 0.08)^2
}
cocok <- optim(log(c(5, 80)), selisih)
prior_pakar <- exp(cocok$par)
c(a = prior_pakar[1], b = prior_pakar[2],
  median = qbeta(0.5, prior_pakar[1], prior_pakar[2]),
  kuantil_90 = qbeta(0.9, prior_pakar[1], prior_pakar[2]))


## -----------------------------------------------------------------------------
#| label: lemah-rasio
pbeta(0.6, 20, 20) - pbeta(0.4, 20, 20)


## -----------------------------------------------------------------------------
#| label: lemah-logit
plogis(c(-5, 5))


## -----------------------------------------------------------------------------
#| label: lemah-langka
post_seragam <- c(1 + 0, 1 + 100)
c(rerata = post_seragam[1] / sum(post_seragam),
  batas_atas_95 = qbeta(0.975, post_seragam[1], post_seragam[2]))


## -----------------------------------------------------------------------------
#| label: haldane
inti_haldane <- function(t) t^(0 - 1) * (1 - t)^(200 - 1)
batas <- c(1e-2, 1e-4, 1e-6, 1e-8)
sapply(batas, function(e) integrate(inti_haldane, e, 1)$value)


## -----------------------------------------------------------------------------
#| label: reparam
theta_seragam <- runif(50000)
tersirat <- data.frame(
  theta = theta_seragam, kuadrat = theta_seragam^2,
  logit = qlogis(theta_seragam))
c(p_kuadrat_kecil = mean(tersirat$kuadrat < 0.1),
  p_logit_tengah = mean(abs(tersirat$logit) < 1))
arrow::write_parquet(tersirat, "data-gambar/bab07-reparam.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab07-reparam.parquet")
## fig, sumbu = plt.subplots(1, 3, figsize=(LEBAR, 2.4))
## for ax, kolom, warna, judul in [
##         (sumbu[0], "theta", SAWO, r"$\theta$"),
##         (sumbu[1], "kuadrat", BATA, r"$\theta^2$"),
##         (sumbu[2], "logit", TOSKA, r"logit $\theta$")]:
##     _ = ax.hist(d[kolom], bins=40, density=True, color=warna,
##                 alpha=0.8)
##     ax.set_title(judul)
##     ax.set_yticks([])
##     koma_desimal(ax, "x")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab07-reparam")

## -----------------------------------------------------------------------------
#| label: tiga-noninformatif
y_obs <- 14
n_obs <- 200
noninf <- list(seragam = c(1, 1), jeffreys = c(0.5, 0.5),
               haldane = c(0, 0))
t(sapply(noninf, function(p) {
  a1 <- p[1] + y_obs
  b1 <- p[2] + n_obs - y_obs
  c(rerata = a1 / (a1 + b1), bawah = qbeta(0.025, a1, b1),
    atas = qbeta(0.975, a1, b1))
}))


## -----------------------------------------------------------------------------
#| label: prior-nol
grid_t <- seq(0.0001, 0.3, length.out = 3000)
lik <- dbinom(20, 200, grid_t)
normal_grid <- function(f) f / sum(f)
post_potong <- normal_grid(dunif(grid_t, 0, 0.06) * lik)
post_mulus <- normal_grid(dbeta(grid_t, 2, 30) * lik)
c(rerata_potong = sum(grid_t * post_potong),
  rerata_mulus = sum(grid_t * post_mulus),
  massa_potong_dekat_batas = sum(post_potong[grid_t > 0.055]))
arrow::write_parquet(
  data.frame(theta = rep(grid_t, 2),
             densitas = c(post_potong, post_mulus) /
               (grid_t[2] - grid_t[1]),
             prior = rep(c("seragam (0; 0,06)", "Beta(2, 30)"),
                         each = length(grid_t)),
             p_sampel = 20 / 200),
  "data-gambar/bab07-prior-nol.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab07-prior-nol.parquet")
## fig, ax = plt.subplots()
## for nama, warna in [("seragam (0; 0,06)", BATA), ("Beta(2, 30)", TOSKA)]:
##     k = d[d["prior"] == nama]
##     _ = ax.plot(k["theta"], k["densitas"], color=warna, linewidth=2,
##                 label=f"Posterior dari prior {nama}")
## _ = ax.axvline(d["p_sampel"].iloc[0], color=ABU, linestyle="--",
##                linewidth=1)
## ax.set_xlim(0, 0.2)
## ax.set_xlabel(r"Tingkat pengangguran $\theta$")
## ax.set_ylabel("Densitas posterior")
## koma_desimal(ax, "x")
## ax.legend()
## tampil(fig, "bab07-prior-nol")

## -----------------------------------------------------------------------------
#| label: tbl-konjugat-07
#| tbl-cap: "Pasangan prior konjugat yang dipakai buku ini"
#| tbl-colwidths: [27, 15, 28, 30]
#| echo: false
konjugat <- data.frame(
  lik = c("Bernoulli atau binomial: $y$ dari $n$",
          "Geometrik: $y$ kegagalan sebelum sukses pertama",
          "Poisson dengan eksposur $x_i$",
          "Normal, $\\sigma^2$ diketahui: $n$ pengamatan"),
  prior = c("Beta($a$, $b$)", "Beta($a$, $b$)", "Gamma($a$, $b$)",
            "$\\mathrm{N}(\\mu_0, \\tau_0^2)$"),
  post = c("Beta($a + y$, $b + n - y$)", "Beta($a + 1$, $b + y$)",
           "Gamma($a + \\sum_i y_i$, $b + \\sum_i x_i$)",
           "$\\mathrm{N}(\\mu_n, \\tau_n^2)$"),
  semu = c("$a$ keberhasilan dan $b$ kegagalan: $a + b$ pengamatan",
           "sama dengan baris pertama: $a + b$ pengamatan",
           "$a$ kejadian dalam $b$ satuan eksposur",
           "$\\sigma^2/\\tau_0^2$ pengamatan bernilai $\\mu_0$"))
knitr::kable(konjugat, escape = FALSE,
             col.names = c("*Likelihood*", "Prior", "Posterior",
                           "*Prior sample size*"))


## -----------------------------------------------------------------------------
#| label: data-semu
temuan <- as.numeric(discoveries)
kecepatan_1 <- morley$Speed[morley$Expt == 1]
sigma_m <- sqrt(mean(tapply(morley$Speed, morley$Expt, var)))
c(beta_semu = sum(prior_lalu), gamma_kejadian = 2,
  gamma_tahun = 0.5, normal_semu = sigma_m^2 / 200^2)
c(data_survei = 200, data_kejadian = sum(temuan),
  data_tahun = length(temuan), data_morley = length(kecepatan_1))


## -----------------------------------------------------------------------------
#| label: data-fig-data-semu
#| include: false
semu_dat <- data.frame(
  kasus = c("Beta–binomial", "Gamma–Poisson", "Normal–normal"),
  satuan = c("responden", "tahun", "pengukuran"),
  semu = c(sum(prior_lalu), 0.5, sigma_m^2 / 200^2),
  data = c(200, length(temuan), length(kecepatan_1)))
semu_dat$bobot <- semu_dat$semu / (semu_dat$semu + semu_dat$data)
semu_dat$etiket <- paste0(semu_dat$kasus, "\n",
  angka(semu_dat$semu, 1), " semu, ", angka(semu_dat$data, 0), " data")
stopifnot(semu_dat$bobot[1] > 10 * max(semu_dat$bobot[2:3]))
arrow::write_parquet(semu_dat, "data-gambar/bab07-data-semu.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab07-data-semu.parquet")
## fig, ax = plt.subplots()
## y = range(len(d))[::-1]
## _ = ax.barh(list(y), 100 * d["bobot"], color=SAWO,
##             label="Prior (pengamatan khayal)")
## _ = ax.barh(list(y), 100 * (1 - d["bobot"]), left=100 * d["bobot"],
##             color=TOSKA, label="Data")
## ax.set_yticks(list(y))
## ax.set_yticklabels(d["etiket"])
## ax.set_xlim(0, 100)
## ax.set_xlabel("Bagian dari seluruh informasi (%)")
## koma_desimal(ax, "x")
## ax.legend(loc="upper center", bbox_to_anchor=(0.5, 1.12), ncol=2,
##           frameon=False)
## tampil(fig, "bab07-data-semu")

## -----------------------------------------------------------------------------
#| label: cek-konjugat-grid
rerata_grid <- function(g, inti) sum(g * inti) / sum(inti)
a_l <- prior_lalu[["a"]]
b_l <- prior_lalu[["b"]]
g_p <- seq(0.00005, 0.99995, by = 0.0001)
g_l <- seq(0.001, 10, by = 0.001)
ln_lik_l <- sapply(g_l, function(l) sum(dpois(temuan, l, log = TRUE)))
g_m <- seq(600, 1300, by = 0.05)
ln_lik_m <- sapply(g_m, function(m) {
  sum(dnorm(kecepatan_1, m, sigma_m, log = TRUE))
})
presisi_n <- 1 / 200^2 + length(kecepatan_1) / sigma_m^2
mu_n <- (850 / 200^2 + sum(kecepatan_1) / sigma_m^2) / presisi_n
cek_konjugat <- rbind(
  beta_binomial = c((a_l + 14) / (a_l + b_l + 200),
    rerata_grid(g_p, dbeta(g_p, a_l, b_l) * dbinom(14, 200, g_p))),
  beta_geometrik = c((a_l + 1) / (a_l + b_l + 1 + 25),
    rerata_grid(g_p, dbeta(g_p, a_l, b_l) * dgeom(25, g_p))),
  gamma_poisson = c((2 + sum(temuan)) / (0.5 + length(temuan)),
    rerata_grid(g_l, dgamma(g_l, 2, 0.5) *
                  exp(ln_lik_l - max(ln_lik_l)))),
  normal_normal = c(mu_n,
    rerata_grid(g_m, dnorm(g_m, 850, 200) *
                  exp(ln_lik_m - max(ln_lik_m)))))
colnames(cek_konjugat) <- c("rumus", "grid")
round(cek_konjugat, 5)


## -----------------------------------------------------------------------------
#| label: cek-konjugat-sama
#| include: false
stopifnot(all(abs(cek_konjugat[, 1] - cek_konjugat[, 2]) /
                abs(cek_konjugat[, 1]) < 1e-5),
          round(100 * a_l / (a_l + b_l), 1) >
            round(100 * cek_konjugat["beta_geometrik", 1], 1))


## -----------------------------------------------------------------------------
#| label: prior-campuran
prior_campuran <- function(t) {
  0.5 * dbeta(t, 8, 192) + 0.5 * dbeta(t, 18, 182)
}
g_c <- seq(0.0001, 0.4, by = 0.0001)
lebar_c <- g_c[2] - g_c[1]
m_c <- sum(g_c * prior_campuran(g_c)) * lebar_c
s_c <- sqrt(sum((g_c - m_c)^2 * prior_campuran(g_c)) * lebar_c)
prior_satu <- beta_dari_momen(m_c, s_c)
normalkan <- function(f) f / sum(f)
post_c <- normalkan(prior_campuran(g_c) * dbinom(3, 50, g_c))
post_1 <- normalkan(dbeta(g_c, prior_satu[1], prior_satu[2]) *
                      dbinom(3, 50, g_c))
puncak <- function(w) g_c[which(diff(sign(diff(w))) < 0) + 1]
rbind(campuran = c(rerata = sum(g_c * post_c),
                   p_lebih = sum(post_c[g_c > tpt_nasional])),
      satu_beta = c(rerata = sum(g_c * post_1),
                    p_lebih = sum(post_1[g_c > tpt_nasional])))
c(beta_satu = prior_satu, puncak_posterior_campuran = puncak(post_c))
a_k <- c(8, 18)
b_k <- c(192, 182)
ln_bobot <- log(0.5) + lbeta(a_k + 3, b_k + 47) - lbeta(a_k, b_k)
bobot_post <- exp(ln_bobot - max(ln_bobot))
bobot_post <- bobot_post / sum(bobot_post)
rerata_tertutup <- sum(bobot_post * (a_k + 3) / (a_k + b_k + 50))
ln_b10 <- log(0.5) + lbeta(a_k + 10, b_k + 40) - lbeta(a_k, b_k)
bobot_10 <- exp(ln_b10 - max(ln_b10))
bobot_10 <- bobot_10 / sum(bobot_10)
bobot_tabel <- rbind(bobot_3_dari_50 = bobot_post,
                     bobot_10_dari_50 = bobot_10)
colnames(bobot_tabel) <- c("pakar_1", "pakar_2")
bobot_tabel
c(tertutup = rerata_tertutup, grid = sum(g_c * post_c))


## -----------------------------------------------------------------------------
#| label: data-fig-prior-campuran
#| include: false
arrow::write_parquet(data.frame(
  theta = rep(g_c, 4),
  densitas = c(prior_campuran(g_c),
               dbeta(g_c, prior_satu[1], prior_satu[2]),
               post_c / lebar_c, post_1 / lebar_c),
  jenis = rep(c("prior", "prior", "posterior", "posterior"),
              each = length(g_c)),
  sumber = rep(c("campuran dua beta", "satu beta", "campuran dua beta",
                 "satu beta"), each = length(g_c))
), "data-gambar/bab07-prior-campuran.parquet")


## -----------------------------------------------------------------------------
#| label: cek-prior-campuran
#| include: false
stopifnot(length(puncak(prior_campuran(g_c))) == 2,
          length(puncak(post_c)) == 2,
          length(puncak(post_1)) == 1,
          dbeta(0.06, prior_satu[1], prior_satu[2]) >
            prior_campuran(0.06),
          abs(rerata_tertutup - sum(g_c * post_c)) < 1e-6,
          abs(bobot_post[1] - 0.5) < 0.01, bobot_10[2] > 0.9,
          round(bobot_post[1], 2) == round(bobot_post[2], 2))
# puncak kedua posterior campuran lebih rendah dan lembahnya dangkal
pk <- match(puncak(post_c), g_c)
lembah <- min(post_c[pk[1]:pk[2]])
stopifnot(post_c[pk[2]] < 0.9 * post_c[pk[1]],
          lembah > 0.8 * post_c[pk[2]])


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab07-prior-campuran.parquet")
## fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, 2.4), sharey=True)
## for ax, jenis in zip(sumbu, ["prior", "posterior"]):
##     for sumber, warna, gaya_garis in [("campuran dua beta", TOSKA, "-"),
##                                       ("satu beta", SAWO, "--")]:
##         k = d[(d["jenis"] == jenis) & (d["sumber"] == sumber)]
##         _ = ax.plot(k["theta"], k["densitas"], color=warna,
##                     linestyle=gaya_garis, linewidth=1.8, label=sumber)
##     ax.set_xlim(0, 0.2)
##     ax.set_xlabel(r"TPT kecamatan $\theta$")
##     koma_desimal(ax, "x")
## sumbu[0].set_ylabel("Densitas")
## sumbu[0].legend()
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab07-prior-campuran")

## -----------------------------------------------------------------------------
#| label: prior-logit-07
m_logit <- qlogis(tpt_nasional)
s_logit <- 0.5
g_phi <- seq(m_logit - 4, m_logit + 4, by = 0.001)
theta_phi <- plogis(g_phi)
prior_phi <- normalkan(dnorm(g_phi, m_logit, s_logit))
post_phi <- normalkan(prior_phi * dbinom(3, 50, theta_phi))
m_pl <- sum(theta_phi * prior_phi)
s_pl <- sqrt(sum((theta_phi - m_pl)^2 * prior_phi))
hasil_logit <- c(
  prior_bawah = plogis(m_logit - 1.96 * s_logit),
  prior_atas = plogis(m_logit + 1.96 * s_logit),
  rerata = sum(theta_phi * post_phi),
  p_lebih = sum(post_phi[theta_phi > tpt_nasional]),
  setara_responden = sum(beta_dari_momen(m_pl, s_pl)))
round(hasil_logit, 4)


## -----------------------------------------------------------------------------
#| label: cek-prior-logit-07
#| include: false
inti_phi <- function(f) {
  dnorm(f, m_logit, s_logit) * dbinom(3, 50, plogis(f))
}
z_phi <- integrate(inti_phi, -Inf, Inf)$value
rerata_int <- integrate(function(f) plogis(f) * inti_phi(f),
                        -Inf, Inf)$value / z_phi
stopifnot(abs(hasil_logit[["rerata"]] - rerata_int) < 1e-6,
          2 * pnorm(-4 / s_logit) < 1e-12,
          hasil_logit[["rerata"]] < sum(g_c * post_c),
          hasil_logit[["p_lebih"]] < sum(post_c[g_c > tpt_nasional]),
          m_logit < qlogis(m_c),
          hasil_logit[["setara_responden"]] > 50)


## \begin{tikzpicture}[font=\small, >={Stealth[length=2.5mm]},
##   tanya/.style={draw=seritoska, fill=seritoska!10, rounded corners=2pt,
##     thick, align=center, minimum height=1cm, text width=4.6cm},
##   hasil/.style={draw=#1, fill=#1!15, rounded corners=2pt, thick,
##     align=center, minimum height=1cm, text width=4.4cm},
##   ya/.style={font=\footnotesize\bfseries, above, seriabu},
##   tidak/.style={font=\footnotesize\bfseries, left, seriabu}]
##   \node[tanya] (q1) at (0, 0) {Posterior baku (konjugat)?};
##   \node[tanya] (q2) at (0, -2.1) {Distribusi bersyarat penuh baku?};
##   \node[tanya] (q3) at (0, -4.2) {Ada parameter diskret?};
##   \node[hasil=seribata] (h1) at (6.2, 0) {Rumus tertutup};
##   \node[hasil=serisawo] (h2) at (6.2, -2.1) {\textit{Sampler} Gibbs};
##   \node[hasil=seriabu] (h3) at (6.2, -4.2)
##     {Jumlahkan secara analitis, lalu NUTS};
##   \node[hasil=seritoska] (h4) at (0, -6.3)
##     {Metropolis atau NUTS (Stan)};
##   \draw[->, thick, seriabu] (q1) -- node[ya] {ya} (h1);
##   \draw[->, thick, seriabu] (q2) -- node[ya] {ya} (h2);
##   \draw[->, thick, seriabu] (q3) -- node[ya] {ya} (h3);
##   \draw[->, thick, seriabu] (q1) -- node[right, font=\footnotesize\bfseries,
##     seriabu] {tidak} (q2);
##   \draw[->, thick, seriabu] (q2) -- node[right, font=\footnotesize\bfseries,
##     seriabu] {tidak} (q3);
##   \draw[->, thick, seriabu] (q3) -- node[right, font=\footnotesize\bfseries,
##     seriabu] {tidak} (h4);
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: pembagi-prior
sb_beta <- function(p) {
  sqrt(p[[1]] * p[[2]] / (sum(p)^2 * (sum(p) + 1)))
}
pembagi <- t(sapply(c(1, 2, 4, 10), function(d) {
  p <- prior_lalu / d
  c(pembagi = d, semu = sum(p), w = sum(p) / (sum(p) + n_obs),
    sb_persen = 100 * sb_beta(p))
}))
round(pembagi, 3)


## -----------------------------------------------------------------------------
#| label: cek-pembagi
#| include: false
w_d <- setNames(pembagi[, "w"], pembagi[, "pembagi"])
sb_d <- setNames(pembagi[, "sb_persen"], pembagi[, "pembagi"])
stopifnot(abs(pembagi[3, "semu"] - sum(prior_lalu) / 4) < 1e-9,
          w_d[["1"]] > 0.5, w_d[["2"]] > 0.45, w_d[["2"]] < 0.5,
          abs(w_d[["4"]] - 1 / 3) < 0.01, w_d[["10"]] < 0.2,
          sb_d[["4"]] / sb_d[["1"]] > 1.9,
          sb_d[["4"]] / sb_d[["1"]] < 2.1)


## -----------------------------------------------------------------------------
#| label: data-fig-lima-prior
#| include: false
lima_prior <- list("Seragam" = c(1, 1), "Jeffreys" = c(0.5, 0.5),
                   "Tahun lalu" = prior_lalu,
                   "Tahun lalu, dilebarkan" = prior_lalu / 4,
                   "Pakar" = prior_pakar)
grid_lp <- seq(0.002, 0.15, length.out = 600)
arrow::write_parquet(
  do.call(rbind, lapply(names(lima_prior), function(nm) {
    p <- lima_prior[[nm]]
    data.frame(prior = nm, theta = grid_lp,
               densitas = dbeta(grid_lp, p[1], p[2]))
  })),
  "data-gambar/bab07-lima-prior.parquet")
modus <- sapply(lima_prior[3:5], function(p) {
  (p[[1]] - 1) / (sum(p) - 2)
})
tinggi <- sapply(lima_prior[3:5], function(p) {
  max(dbeta(grid_lp, p[[1]], p[[2]]))
})
stopifnot(tinggi[["Tahun lalu"]] > tinggi[["Pakar"]],
          tinggi[["Pakar"]] > tinggi[["Tahun lalu, dilebarkan"]],
          modus[["Tahun lalu, dilebarkan"]] <
            modus[["Tahun lalu"]] - 0.005)


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, PALET
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab07-lima-prior.parquet")
## fig, ax = plt.subplots()
## for warna, (nama, k) in zip(PALET, d.groupby("prior", sort=False)):
##     _ = ax.plot(k["theta"], k["densitas"], color=warna, linewidth=1.8,
##                 label=nama)
## batas = d[~d["prior"].isin(["Seragam", "Jeffreys"])]["densitas"].max()
## ax.set_ylim(0, 1.08 * batas)
## ax.set_xlabel(r"Tingkat pengangguran $\theta$")
## ax.set_ylabel("Densitas prior")
## koma_desimal(ax, "x")
## ax.legend(fontsize=8)
## tampil(fig, "bab07-lima-prior")

## -----------------------------------------------------------------------------
#| label: tbl-prior-tpt-07
#| tbl-cap: "Kekuatan lima prior dan posterior TPT kabupaten"
#| tbl-colwidths: [22, 9, 9, 15, 17, 14, 14]
kuat <- do.call(rbind, lapply(names(lima_prior), function(nm) {
  p <- lima_prior[[nm]]
  a1 <- p[[1]] + y_obs
  b1 <- p[[2]] + n_obs - y_obs
  data.frame(prior = nm, semu = sum(p), w = sum(p) / (sum(p) + n_obs),
             m_prior = p[[1]] / sum(p), rerata = a1 / (a1 + b1),
             bawah = qbeta(0.025, a1, b1), atas = qbeta(0.975, a1, b1))
}))
tabel_kuat <- kuat
tabel_kuat[4:7] <- 100 * kuat[4:7]
knitr::kable(tabel_kuat, digits = c(0, 1, 3, 1, 1, 1, 1),
             row.names = FALSE, format.args = list(decimal.mark = ","),
             col.names = c("Prior", "$a + b$", "$w$", "Rata-rata prior",
                           "Rata-rata posterior", "Batas bawah",
                           "Batas atas"))


## -----------------------------------------------------------------------------
#| label: periksa-prior-tpt
m_prior <- sapply(lima_prior, function(p) p[[1]] / sum(p))
kompromi <- kuat$w * m_prior + (1 - kuat$w) * y_obs / n_obs
grid_p <- seq(0.0001, 0.4, length.out = 4000)
post_p <- dbeta(grid_p, prior_pakar[1], prior_pakar[2]) *
  dbinom(y_obs, n_obs, grid_p)
post_p <- post_p / sum(post_p)
round(c(selisih_kompromi = max(abs(kompromi - kuat$rerata)),
        pakar_grid = sum(grid_p * post_p),
        pakar_rumus = kuat$rerata[kuat$prior == "Pakar"]), 6)


## -----------------------------------------------------------------------------
#| label: cek-prior-tpt
#| include: false
r_k <- setNames(kuat$rerata, kuat$prior)
w_k <- setNames(kuat$w, kuat$prior)
bawah_k <- setNames(kuat$bawah, kuat$prior)
atas_k <- setNames(kuat$atas, kuat$prior)
lebar_k <- setNames(kuat$atas - kuat$bawah, kuat$prior)
p_obs <- y_obs / n_obs
lebar <- "Tahun lalu, dilebarkan"
stopifnot(max(abs(kompromi - kuat$rerata)) < 1e-12,
          abs(sum(grid_p * post_p) - r_k[["Pakar"]]) < 1e-5,
          which.max(kuat$w) == 3, which.min(lebar_k) == 3,
          which.max(lebar_k) == 1, w_k[["Tahun lalu"]] > 0.5,
          r_k[["Tahun lalu"]] < r_k[["Pakar"]],
          r_k[["Pakar"]] < r_k[[lebar]],
          min(r_k[1:2]) > max(r_k[3:5]), r_k[["Seragam"]] > p_obs,
          round(w_k[["Seragam"]], 2) == 0.01,
          abs(w_k[[lebar]] - 1 / 3) < 0.01,
          abs(w_k[[lebar]] * m_lalu + (1 - w_k[[lebar]]) * p_obs -
                r_k[[lebar]]) < 1e-12,
          lebar_k[["Tahun lalu"]] < 0.6 * lebar_k[["Seragam"]])

