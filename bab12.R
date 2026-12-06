# Kode R bab12 — buku1-dasar
# Diekstrak otomatis dari bab12.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab12.R

## -----------------------------------------------------------------------------
#| label: setup-bab12
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "−", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)


## \begin{tikzpicture}[font=\small,
##   kotak/.style={rectangle, rounded corners=3pt, draw=#1, line width=1pt,
##                 fill=#1!12, minimum width=3.5cm, minimum height=1.2cm,
##                 align=center},
##   panah/.style={-{Stealth[length=2.5mm]}, line width=1pt, seritoska}]
##   \node[kotak=serisawo] (a) at (0, 0)
##     {Bangkitkan $\theta_2^{(s)}$\\ dari $p(\theta_2 \mid y)$};
##   \node[kotak=seribata] (b) at (4.6, 0)
##     {Bangkitkan $\theta_1^{(s)}$\\ dari $p(\theta_1 \mid \theta_2^{(s)}, y)$};
##   \node[kotak=seritoska] (c) at (9.2, 0.95)
##     {Simpan $\theta_1^{(s)}$\\ sampel dari $p(\theta_1 \mid y)$};
##   \node[kotak=seriabu, dashed] (d) at (9.2, -0.95)
##     {Abaikan $\theta_2^{(s)}$};
##   \draw[panah] (a) -- (b);
##   \draw[panah] (b.east) -- (c.west);
##   \draw[panah, seriabu, dashed] (b.east) -- (d.west);
## \end{tikzpicture}

## \begin{tikzpicture}[font=\small]
##   \node[latent, draw=seritoska, line width=1.1pt,
##         minimum size=10mm] (mu) {$\mu$};
##   \node[latent, right=1.8cm of mu, draw=seritoska, line width=1.1pt,
##         minimum size=10mm] (s) {$\sigma^2$};
##   \node[obs, below=1.2cm of $(mu)!0.5!(s)$, fill=seriabu!25,
##         draw=seriabu, minimum size=10mm] (y) {$y_i$};
##   \edge {mu, s} {y};
##   \plate[inner sep=0.25cm, draw=seriabu] {p} {(y)} {$i = 1, \dots, n$};
##   \node[right=0.5cm of s, align=left, font=\footnotesize,
##         text=seritoska] {$p(\mu, \sigma^2) \propto (\sigma^2)^{-1}$};
##   \node[right=1.3cm of y, align=left, font=\footnotesize,
##         text=seriabu] {$y_i \mid \mu, \sigma^2 \sim \mathrm{N}(\mu, \sigma^2)$};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: fungsi-sampel-normal
sampel_normal <- function(y, S = 10000) {
  n <- length(y)
  s2 <- var(y)
  sigma2 <- (n - 1) * s2 / rchisq(S, df = n - 1)  # Inv-chi2(n-1, s2)
  mu <- rnorm(S, mean = mean(y), sd = sqrt(sigma2 / n))
  data.frame(mu = mu, sigma2 = sigma2)
}


## -----------------------------------------------------------------------------
#| label: campuran-t
x1 <- morley$Speed[morley$Expt == 1]
n1 <- length(x1)
ybar1 <- mean(x1)
s1 <- sd(x1)
sigma2_c <- (n1 - 1) * s1^2 / rchisq(30, df = n1 - 1)
grid_m <- seq(ybar1 - 6 * s1 / sqrt(n1), ybar1 + 6 * s1 / sqrt(n1),
              length.out = 401)
bersyarat <- sapply(sigma2_c, function(v) {
  dnorm(grid_m, ybar1, sqrt(v / n1))
})
dens_t <- dt((grid_m - ybar1) / (s1 / sqrt(n1)), df = n1 - 1) /
  (s1 / sqrt(n1))
dens_n <- dnorm(grid_m, ybar1, s1 / sqrt(n1))
ekor <- c(t = 2 * pt(-3, df = n1 - 1), normal = 2 * pnorm(-3))
ekor


## -----------------------------------------------------------------------------
#| label: data-fig-campuran-t
#| include: false
arrow::write_parquet(
  data.frame(mu = rep(grid_m, 30),
             densitas = as.vector(bersyarat),
             bangkitan = rep(1:30, each = length(grid_m))),
  "data-gambar/bab12-campuran.parquet")
arrow::write_parquet(
  data.frame(mu = grid_m, t = dens_t, normal = dens_n),
  "data-gambar/bab12-campuran-t.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, ABU
## 
## gaya()
## c = pd.read_parquet("data-gambar/bab12-campuran.parquet")
## d = pd.read_parquet("data-gambar/bab12-campuran-t.parquet")
## fig, ax = plt.subplots()
## for _, k in c.groupby("bangkitan"):
##     _ = ax.plot(k["mu"], k["densitas"], color=ABU, linewidth=0.6,
##                 alpha=0.5)
## _ = ax.plot(d["mu"], d["t"], color=TOSKA, linewidth=2.2,
##             label="Campuran (distribusi t)")
## _ = ax.plot(d["mu"], d["normal"], color=BATA, linewidth=1.6,
##             linestyle="--", label="Normal dengan ragam sampel")
## ax.set_xlabel(r"Rata-rata $\mu$ (kecepatan − 299.000 km/detik)")
## ax.set_ylabel("Densitas")
## koma_desimal(ax, "y")
## ax.legend(loc="upper left", fontsize=8)
## tampil(fig, "bab12-campuran")

## -----------------------------------------------------------------------------
#| label: tbl-grid-analitik
#| tbl-cap: "Ringkasan posterior eksperimen pertama Michelson menurut grid dan rumus analitik"
mu_g <- seq(820, 1000, length.out = 200)
sigma_g <- seq(50, 200, length.out = 200)
log_inti <- outer(mu_g, sigma_g, Vectorize(function(m, s) {
  sum(dnorm(x1, m, s, log = TRUE)) - log(s)
}))
post2 <- exp(log_inti - max(log_inti))
post2 <- post2 / sum(post2)
p_mu <- rowSums(post2)
rata_g <- sum(p_mu * mu_g)
sb_g <- sqrt(sum(p_mu * (mu_g - rata_g)^2))
sigma_rata_g <- sum(colSums(post2) * sigma_g)
sigma_rata_a <- s1 * sqrt((n1 - 1) / 2) *
  exp(lgamma((n1 - 2) / 2) - lgamma((n1 - 1) / 2))
banding <- data.frame(
  cara = c("Grid 200 × 200", "Analitik"),
  rata_mu = c(rata_g, ybar1),
  sb_mu = c(sb_g, s1 / sqrt(n1) * sqrt((n1 - 1) / (n1 - 3))),
  rata_sigma = c(sigma_rata_g, sigma_rata_a))
knitr::kable(banding, digits = 2,
             format.args = list(decimal.mark = ",", big.mark = "."),
             col.names = c("Cara", "Rata-rata μ", "Simpangan baku μ",
                           "Rata-rata σ"))


## -----------------------------------------------------------------------------
#| label: data-fig-data-newcomb-12
#| include: false
nc_urut <- sort(MASS::newcomb)
arrow::write_parquet(data.frame(nilai = MASS::newcomb),
                     "data-gambar/bab12-data-newcomb.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import numpy as np
## import pandas as pd
## import matplotlib.pyplot as plt
## from matplotlib.ticker import MaxNLocator
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab12-data-newcomb.parquet")
## fig, ax = plt.subplots(figsize=(5.2, 2.4))
## _ = ax.hist(d["nilai"], bins=np.arange(-46, 44, 2), color=TOSKA,
##             alpha=0.8, linewidth=0)
## ax.set_xlabel("Selisih waktu tempuh terhadap 24.800 nanodetik")
## ax.set_ylabel("Banyaknya pengukuran")
## ax.yaxis.set_major_locator(MaxNLocator(integer=True))
## koma_desimal(ax, "x")
## tampil(fig, "bab12-data-newcomb")

## -----------------------------------------------------------------------------
#| label: newcomb
y_nc <- MASS::newcomb
n_nc <- length(y_nc)
ybar_nc <- mean(y_nc)
s_nc <- sd(y_nc)
t_krit <- qt(0.975, df = n_nc - 1)
int_t <- ybar_nc + c(-1, 1) * t_krit * s_nc / sqrt(n_nc)
sim_nc <- sampel_normal(y_nc, S = 10000)
int_sim <- quantile(sim_nc$mu, c(0.025, 0.5, 0.975))
c(n = n_nc, rata = ybar_nc, sb = s_nc, t_krit = t_krit)
rbind(analitik = c(int_t[1], ybar_nc, int_t[2]), simulasi = int_sim)


## -----------------------------------------------------------------------------
#| label: data-fig-newcomb
#| include: false
grid_nc <- seq(ybar_nc - 5 * s_nc / sqrt(n_nc),
               ybar_nc + 5 * s_nc / sqrt(n_nc), length.out = 401)
arrow::write_parquet(
  data.frame(mu = sim_nc$mu[1:2000],
             sigma = sqrt(sim_nc$sigma2[1:2000])),
  "data-gambar/bab12-newcomb-sampel.parquet")
arrow::write_parquet(
  data.frame(mu = grid_nc,
             densitas = dt((grid_nc - ybar_nc) / (s_nc / sqrt(n_nc)),
                           df = n_nc - 1) / (s_nc / sqrt(n_nc))),
  "data-gambar/bab12-newcomb-t.parquet")
arrow::write_parquet(data.frame(mu = sim_nc$mu),
                     "data-gambar/bab12-newcomb-mu.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, LEBAR
## from gaya_gambar import label_panel
## 
## gaya()
## s = pd.read_parquet("data-gambar/bab12-newcomb-sampel.parquet")
## m = pd.read_parquet("data-gambar/bab12-newcomb-mu.parquet")
## t = pd.read_parquet("data-gambar/bab12-newcomb-t.parquet")
## fig, (a1, a2) = plt.subplots(1, 2, figsize=(LEBAR, 2.8))
## _ = a1.scatter(s["mu"], s["sigma"], s=3, color=TOSKA, alpha=0.3,
##                linewidths=0)
## a1.set_xlabel(r"Rata-rata $\mu$")
## a1.set_ylabel(r"Simpangan baku $\sigma$")
## _ = a2.hist(m["mu"], bins=50, density=True, color=SAWO, alpha=0.6,
##             linewidth=0)
## _ = a2.plot(t["mu"], t["densitas"], color=TOSKA, linewidth=2)
## a2.set_xlabel(r"Rata-rata $\mu$")
## a2.set_ylabel("Densitas")
## for a in (a1, a2):
##     koma_desimal(a)
## label_panel((a1, a2))
## fig.tight_layout()
## tampil(fig, "bab12-newcomb")

## -----------------------------------------------------------------------------
#| label: newcomb-min
min_tiruan <- vapply(seq_len(nrow(sim_nc)), function(s) {
  min(rnorm(n_nc, sim_nc$mu[s], sqrt(sim_nc$sigma2[s])))
}, numeric(1))
p_min <- mean(min_tiruan <= min(y_nc))
c(min_amatan = min(y_nc), p_B = p_min,
  min_tiruan_terendah = min(min_tiruan))
arrow::write_parquet(data.frame(minimum = min_tiruan,
                                amatan = min(y_nc)),
                     "data-gambar/bab12-newcomb-min.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab12-newcomb-min.parquet")
## fig, ax = plt.subplots(figsize=(5.2, 2.6))
## _ = ax.hist(d["minimum"], bins=40, color=TOSKA, alpha=0.7, linewidth=0)
## _ = ax.axvline(d["amatan"].iloc[0], color=BATA, linewidth=2)
## ax.set_xlabel("Nilai terkecil dalam set data")
## ax.set_ylabel("Banyaknya set tiruan")
## tampil(fig, "bab12-newcomb-min")

## -----------------------------------------------------------------------------
#| label: prediktif-newcomb
y_baru <- rnorm(nrow(sim_nc), sim_nc$mu, sqrt(sim_nc$sigma2))
skala_pred <- sqrt(1 + 1 / n_nc) * s_nc
int_pred <- ybar_nc + qt(c(0.025, 0.975), df = n_nc - 1) * skala_pred
rbind(analitik = int_pred,
      simulasi = quantile(y_baru, c(0.025, 0.975)))


## -----------------------------------------------------------------------------
#| label: data-upah
data("CPS1985", package = "AER")
log_upah <- log(CPS1985$wage)
konstruksi <- CPS1985$sector == "construction"
y_k <- log_upah[konstruksi]
y_lain <- log_upah[!konstruksi]
c(n = length(y_k), rata = mean(y_k), sb = sd(y_k),
  n_lain = length(y_lain), rata_lain = mean(y_lain),
  sb_lain = sd(y_lain))


## -----------------------------------------------------------------------------
#| label: data-fig-data-upah-12
#| include: false
urut_g <- (rank(c(y_k, y_lain), ties.method = "first") * 0.618034) %% 1
arrow::write_parquet(
  data.frame(ln_upah = c(y_k, y_lain),
             kelompok = rep(
               c(paste0("Konstruksi (", length(y_k), ")"),
                 paste0("Sektor lain (", length(y_lain), ")")),
               c(length(y_k), length(y_lain))),
             geser = (urut_g - 0.5) * 0.7,
             rata = rep(c(mean(y_k), mean(y_lain)),
                        c(length(y_k), length(y_lain)))),
  "data-gambar/bab12-data-upah.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, TOSKA, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab12-data-upah.parquet")
## fig, ax = plt.subplots(figsize=(LEBAR, 2.3))
## urutan = list(dict.fromkeys(d["kelompok"]))
## for i, (nama, warna) in enumerate(zip(urutan, [TOSKA, ABU])):
##     k = d[d["kelompok"] == nama]
##     y0 = len(urutan) - 1 - i
##     _ = ax.scatter(k["ln_upah"], y0 + k["geser"], s=9, color=warna,
##                    alpha=0.6, linewidth=0)
##     _ = ax.plot([k["rata"].iloc[0]] * 2, [y0 - 0.4, y0 + 0.4], color=BATA,
##                 linewidth=2)
## ax.set_yticks(range(len(urutan)))
## ax.set_yticklabels(urutan[::-1])
## ax.set_ylim(-0.6, len(urutan) - 0.4)
## ax.set_xlabel("Logaritma upah per jam")
## koma_desimal(ax, "x")
## tampil(fig, "bab12-data-upah")

## -----------------------------------------------------------------------------
#| label: posterior-upah
posterior_nix <- function(y, mu0, kappa0, nu0, sigma20) {
  n <- length(y)
  ybar <- mean(y)
  kappa_n <- kappa0 + n
  nu_n <- nu0 + n
  mu_n <- (kappa0 * mu0 + n * ybar) / kappa_n
  ss_n <- nu0 * sigma20 + (n - 1) * var(y) +
    kappa0 * n / kappa_n * (ybar - mu0)^2
  list(mu_n = mu_n, kappa_n = kappa_n, nu_n = nu_n,
       sigma2_n = ss_n / nu_n)
}
mu0_k <- mean(y_lain)
post_k <- posterior_nix(y_k, mu0 = mu0_k, kappa0 = 4, nu0 = 4,
                        sigma20 = var(y_lain))
skala_k <- sqrt(post_k$sigma2_n / post_k$kappa_n)
int_k <- post_k$mu_n + qt(c(0.025, 0.975), post_k$nu_n) * skala_k
p_lebih_k <- pt((mu0_k - post_k$mu_n) / skala_k, post_k$nu_n,
                lower.tail = FALSE)
c(mu_n = post_k$mu_n, skala = skala_k, nu_n = post_k$nu_n,
  bawah = int_k[1], atas = int_k[2], p_lebih = p_lebih_k)
exp(c(post_k$mu_n, int_k))   # dolar per jam


## -----------------------------------------------------------------------------
#| label: data-fig-upah
#| include: false
n_k <- length(y_k)
grid_u <- seq(1.6, 2.6, length.out = 501)
dens_tl <- function(x, lokasi, skala, nu) {
  dt((x - lokasi) / skala, df = nu) / skala
}
arrow::write_parquet(
  data.frame(
    mu = rep(grid_u, 3),
    densitas = c(
      dens_tl(grid_u, mu0_k, sqrt(var(y_lain) / 4), 4),
      dens_tl(grid_u, mean(y_k), sd(y_k) / sqrt(n_k), n_k - 1),
      dens_tl(grid_u, post_k$mu_n, skala_k, post_k$nu_n)),
    kurva = rep(c("Prior", "Posterior noninformatif",
                  "Posterior konjugat"), each = length(grid_u)),
    mu0 = mu0_k),
  "data-gambar/bab12-upah.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA
## from gaya_gambar import ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab12-upah.parquet")
## gaya_kurva = {"Prior": (SAWO, "-"),
##               "Posterior noninformatif": (BATA, "--"),
##               "Posterior konjugat": (TOSKA, "-")}
## fig, ax = plt.subplots()
## for nama, (w, g) in gaya_kurva.items():
##     k = d[d["kurva"] == nama]
##     _ = ax.plot(k["mu"], k["densitas"], color=w, linestyle=g,
##                 linewidth=2, label=nama)
## _ = ax.axvline(d["mu0"].iloc[0], color=ABU, linestyle=":", linewidth=1)
## ax.set_xlabel(r"Rata-rata ln upah $\mu$")
## ax.set_ylabel("Densitas")
## koma_desimal(ax)
## ax.legend(fontsize=8)
## tampil(fig, "bab12-upah")

## -----------------------------------------------------------------------------
#| label: periksa-upah
S <- 10000
sigma2_k <- post_k$nu_n * post_k$sigma2_n / rchisq(S, post_k$nu_n)
mu_k <- rnorm(S, post_k$mu_n, sqrt(sigma2_k / post_k$kappa_n))
rbind(simulasi = quantile(mu_k, c(0.025, 0.5, 0.975)),
      analitik = post_k$mu_n +
        qt(c(0.025, 0.5, 0.975), post_k$nu_n) * skala_k)


## -----------------------------------------------------------------------------
#| label: ppc-upah
ekstrem <- t(vapply(seq_len(S), function(s) {
  z <- rnorm(n_k, mu_k[s], sqrt(sigma2_k[s]))
  c(min(z), max(z))
}, numeric(2)))
p_min_k <- mean(ekstrem[, 1] <= min(y_k))
p_max_k <- mean(ekstrem[, 2] >= max(y_k))
c(p_min = p_min_k, p_max = p_max_k)


## -----------------------------------------------------------------------------
#| label: tbl-kepekaan-nix
#| tbl-cap: "Kepekaan posterior rata-rata logaritma upah pekerja konstruksi terhadap kekuatan prior konjugat"
ringkas_nix <- function(k0, nu0, s20) {
  p <- posterior_nix(y_k, mu0 = mu0_k, kappa0 = k0, nu0 = nu0,
                     sigma20 = s20)
  sk <- sqrt(p$sigma2_n / p$kappa_n)
  c(rata = p$mu_n, sb = sk * sqrt(p$nu_n / (p$nu_n - 2)),
    bawah = p$mu_n + qt(0.025, p$nu_n) * sk,
    atas = p$mu_n + qt(0.975, p$nu_n) * sk,
    p_lebih = pt((mu0_k - p$mu_n) / sk, p$nu_n, lower.tail = FALSE))
}
eps <- 1e-9
kepekaan_nix <- rbind(ringkas_nix(eps, -1 + eps, eps),
                      t(sapply(c(1, 4, 12, n_k), function(k) {
                        ringkas_nix(k, k, var(y_lain))
                      })))
stopifnot(abs(kepekaan_nix[1, "rata"] - mean(y_k)) < 1e-6,
          abs(kepekaan_nix[1, "sb"] - sd(y_k) / sqrt(n_k) *
                sqrt((n_k - 1) / (n_k - 3))) < 1e-6)
tabel_nix <- data.frame(prior = c("Noninformatif", "1", "4", "12",
                                  as.character(n_k)),
                        kepekaan_nix)
knitr::kable(tabel_nix, digits = c(0, 3, 3, 3, 3, 2),
             format.args = list(decimal.mark = ","),
             col.names = c("$\\kappa_0 = \\nu_0$", "Rata-rata",
                           "Simpangan baku", "Batas bawah 95%",
                           "Batas atas 95%",
                           "$P(\\mu > \\mu_0)$"))

