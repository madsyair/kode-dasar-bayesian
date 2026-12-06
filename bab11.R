# Kode R bab11 — buku1-dasar
# Diekstrak otomatis dari bab11.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab11.R

## -----------------------------------------------------------------------------
#| label: setup-bab11
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "−", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)
options(width = 70)
tpt_nasional <- 0.0485   # BPS: TPT Agustus 2025


## \begin{tikzpicture}[font=\small,
##   kotak/.style={rectangle, rounded corners=3pt, draw=#1, line width=1pt,
##                 fill=#1!12, minimum width=3.0cm, minimum height=0.95cm,
##                 align=center},
##   panah/.style={-{Stealth[length=2.5mm]}, line width=1pt, seritoska}]
##   \node[kotak=seritoska, minimum height=1.6cm] (awal) at (0, 0)
##     {Prior logit\\ $\times$ data survei};
##   \node[kotak=serisawo] (grid) at (4.6, 1.5) {Aproksimasi grid};
##   \node[kotak=serisawo] (mc) at (4.6, 0) {Sampel dari grid\\ (Monte Carlo)};
##   \node[kotak=serisawo] (tolak) at (4.6, -1.5)
##     {\textit{Rejection}\\ \textit{sampling}};
##   \node[kotak=seribata, minimum height=1.6cm] (akhir) at (9.2, 0)
##     {Ringkasan\\ posterior TPT};
##   \foreach \k/\y in {grid/0.45, mc/0, tolak/-0.45} {
##     \draw[panah] (awal.east) -- (\k.west);
##     \draw[panah] (\k.east) -- ($(akhir.west) + (0, \y)$);
##   }
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: prior-logit
m0 <- qlogis(tpt_nasional)
s0 <- 0.5
plogis(m0 + c(-1.96, 1.96) * s0)   # rentang 95% prior untuk TPT
prior_logit <- function(t) dnorm(qlogis(t), m0, s0) / (t * (1 - t))
inti <- function(t) prior_logit(t) * dbinom(14, 200, t)


## -----------------------------------------------------------------------------
#| label: grid-satu
rata_grid <- function(n_titik) {
  g <- seq(0.001, 0.3, length.out = n_titik)
  w <- inti(g)
  w <- w / sum(w)
  sum(g * w)
}
hasil_grid <- sapply(c(10, 50, 1000), rata_grid)
rata_integrate <- integrate(function(t) t * inti(t), 0, 1)$value /
  integrate(inti, 0, 1)$value
c(grid_10 = hasil_grid[1], grid_50 = hasil_grid[2],
  grid_1000 = hasil_grid[3], integrate = rata_integrate)


## -----------------------------------------------------------------------------
#| label: data-fig-grid
#| include: false
grid_plot <- do.call(rbind, lapply(c(10, 50, 1000), function(n) {
  g <- seq(0.001, 0.3, length.out = n)
  w <- inti(g)
  data.frame(n = n, theta = g, densitas = w / sum(w) / (g[2] - g[1]))
}))
arrow::write_parquet(grid_plot, "data-gambar/bab11-grid.parquet")


## -----------------------------------------------------------------------------
#| label: massa-atas-grid
#| include: false
massa_atas <- integrate(inti, 0.3, 1)$value /
  integrate(inti, 0, 1)$value


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab11-grid.parquet")
## fig, sumbu = plt.subplots(1, 3, sharey=True, figsize=(LEBAR, 2.4))
## for ax, (n, k), warna in zip(sumbu, d.groupby("n"), [BATA, SAWO, TOSKA]):
##     if n < 1000:
##         _ = ax.bar(k["theta"], k["densitas"], width=k["theta"].diff().min(),
##                    color=warna, alpha=0.7, linewidth=0)
##     else:
##         _ = ax.plot(k["theta"], k["densitas"], color=warna, linewidth=1.8)
##     ax.set_title(f"{int(n):,} titik".replace(",", "."))
##     ax.set_xlim(0, 0.2)
##     ax.set_xlabel(r"$\theta$")
##     koma_desimal(ax, "x")
## sumbu[0].set_ylabel("Densitas")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab11-grid")

## -----------------------------------------------------------------------------
#| label: sampel-grid
g <- seq(0.001, 0.3, length.out = 2000)
w <- inti(g) / sum(inti(g))
jarak <- g[2] - g[1]
theta_grid <- sample(g, 20000, replace = TRUE, prob = w) +
  runif(20000, -jarak / 2, jarak / 2)
c(rata_rata = mean(theta_grid),
  bawah = unname(quantile(theta_grid, 0.025)),
  atas = unname(quantile(theta_grid, 0.975)),
  p_di_atas_nasional = mean(theta_grid > tpt_nasional))


## -----------------------------------------------------------------------------
#| label: data-fig-cdf-invers-11
#| include: false
g_kasar <- seq(0.001, 0.3, length.out = 30)
cdf_kasar <- cumsum(inti(g_kasar)) / sum(inti(g_kasar))
u_contoh <- c(0.15, 0.5, 0.85)
theta_contoh <- sapply(u_contoh, function(u) g_kasar[cdf_kasar >= u][1])
arrow::write_parquet(data.frame(theta = g_kasar, cdf = cdf_kasar),
                     "data-gambar/bab11-cdf-invers.parquet")
arrow::write_parquet(data.frame(u = u_contoh, theta = theta_contoh),
                     "data-gambar/bab11-cdf-invers-u.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab11-cdf-invers.parquet")
## u = pd.read_parquet("data-gambar/bab11-cdf-invers-u.parquet")
## fig, ax = plt.subplots(figsize=(5.2, 2.8))
## _ = ax.step(d["theta"], d["cdf"], where="post", color=TOSKA,
##             linewidth=1.8)
## _ = ax.plot(d["theta"], d["cdf"], "o", color=TOSKA, markersize=3)
## for _, r in u.iterrows():
##     _ = ax.annotate("", xy=(r["theta"], r["u"]), xytext=(0, r["u"]),
##                     arrowprops=dict(arrowstyle="->", color=BATA, lw=1.2))
##     _ = ax.annotate("", xy=(r["theta"], 0), xytext=(r["theta"], r["u"]),
##                     arrowprops=dict(arrowstyle="->", color=BATA, lw=1.2,
##                                     linestyle="--"))
## ax.set_xlim(0, 0.2)
## ax.set_ylim(0, 1.03)
## ax.set_xlabel(r"Titik grid $\theta$")
## ax.set_ylabel("Peluang kumulatif grid")
## koma_desimal(ax)
## tampil(fig, "bab11-cdf-invers")

## -----------------------------------------------------------------------------
#| label: grid-dua
x1 <- morley$Speed[morley$Expt == 1]
mu_g <- seq(820, 1000, length.out = 200)
sigma_g <- seq(50, 200, length.out = 200)
log_inti <- outer(mu_g, sigma_g, Vectorize(function(m, s) {
  sum(dnorm(x1, m, s, log = TRUE)) - log(s)
}))
post2 <- exp(log_inti - max(log_inti))
post2 <- post2 / sum(post2)
c(rata_mu = sum(rowSums(post2) * mu_g),
  rata_sigma = sum(colSums(post2) * sigma_g),
  rata_sampel = mean(x1), sb_sampel = sd(x1))
arrow::write_parquet(
  data.frame(mu = rep(mu_g, times = length(sigma_g)),
             sigma = rep(sigma_g, each = length(mu_g)),
             densitas = as.vector(post2)),
  "data-gambar/bab11-grid-dua.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab11-grid-dua.parquet")
## lebar = d.pivot(index="sigma", columns="mu", values="densitas")
## fig, ax = plt.subplots()
## _ = ax.contourf(lebar.columns, lebar.index, lebar.values, levels=12,
##                 cmap="Greens")
## _ = ax.contour(lebar.columns, lebar.index, lebar.values, levels=6,
##                colors="#0F3D3E", linewidths=0.6)
## ax.set_xlabel(r"Rata-rata $\mu$ (km/detik − 299.000)")
## ax.set_ylabel(r"Simpangan baku $\sigma$")
## tampil(fig, "bab11-grid-dua")

## -----------------------------------------------------------------------------
#| label: tbl-kutukan
#| tbl-cap: "Banyaknya evaluasi densitas grid dan perkiraan waktunya menurut banyaknya parameter"
dimensi <- c(1, 2, 3, 5, 10, 42)
evaluasi <- 100^dimensi
detik <- evaluasi * 1e-6
pangkat <- function(x) {
  e <- floor(log10(x))
  m <- x / 10^e
  ifelse(abs(m - 1) < 1e-9, paste0("10^", e, "^"),
         paste0(angka(m, 1), " × 10^", e, "^"))
}
waktu <- ifelse(detik < 60, paste(angka(detik, 4), "detik"),
         ifelse(detik < 3.2e7, paste(angka(detik / 3600, 1), "jam"),
                paste(pangkat(detik / 3.2e7), "tahun")))
kutukan <- data.frame(parameter = dimensi,
                      evaluasi = pangkat(evaluasi), waktu = waktu)
knitr::kable(kutukan,
             col.names = c("Banyak parameter", "Evaluasi densitas",
                           "Perkiraan waktu"))


## -----------------------------------------------------------------------------
#| label: galat-mc
a1 <- 4.85 + 14
b1 <- 95.15 + 186
p_benar <- pbeta(tpt_nasional, a1, b1, lower.tail = FALSE)
sb_post <- sqrt(a1 * b1 / ((a1 + b1)^2 * (a1 + b1 + 1)))
ukuran_s <- c(100, 400, 2500, 10000)
galat <- t(sapply(ukuran_s, function(S) {
  ulang <- replicate(2000, {
    th <- rbeta(S, a1, b1)
    c(mean(th), mean(th > tpt_nasional))
  })
  c(S = S, sb_rata = sd(ulang[1, ]), rumus_rata = sb_post / sqrt(S),
    sb_peluang = sd(ulang[2, ]),
    rumus_peluang = sqrt(p_benar * (1 - p_benar) / S))
}))
signif(galat, 3)
arrow::write_parquet(as.data.frame(galat),
                     "data-gambar/bab11-galat-mc.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab11-galat-mc.parquet")
## fig, ax = plt.subplots()
## _ = ax.plot(d["S"], d["rumus_peluang"], color=TOSKA, linewidth=1.8,
##             label=r"Rumus $\sqrt{p(1-p)/S}$")
## _ = ax.plot(d["S"], d["sb_peluang"], "o", color=BATA, label="Ulangan")
## ax.set_xscale("log")
## ax.set_yscale("log")
## ax.set_xlabel("Banyaknya sampel $S$")
## ax.set_ylabel("Galat Monte Carlo")
## ax.legend()
## tampil(fig, "bab11-galat-mc")

## -----------------------------------------------------------------------------
#| label: konstanta-mc
p_y <- integrate(inti, 0, 1)$value
estimasi_py <- function(S) {
  mean(dbinom(14, 200, plogis(rnorm(S, m0, s0))))
}
cv <- sapply(c(100, 10000), function(S) {
  u <- replicate(500, estimasi_py(S))
  sd(u) / mean(u)
})
c(p_y = p_y, kv_100 = cv[1], kv_10000 = cv[2])


## -----------------------------------------------------------------------------
#| label: penolakan
grid_m <- seq(0.0005, 0.5, length.out = 20000)
tolak <- function(f, S = 20000) {
  g_fun <- function(t) dbeta(t, a1 * f, b1 * f)
  M <- max(inti(grid_m) / g_fun(grid_m)) * 1.05
  calon <- rbeta(S, a1 * f, b1 * f)
  u <- runif(S)
  terima <- u < inti(calon) / (M * g_fun(calon))
  list(M = M, calon = calon, u = u, terima = terima, g_fun = g_fun)
}
amplop_sempit <- tolak(1)
amplop_lebar <- tolak(0.5)
theta_tolak <- amplop_lebar$calon[amplop_lebar$terima]
rbind(sempit = c(M = amplop_sempit$M,
                 laju_terima = mean(amplop_sempit$terima)),
      lebar = c(M = amplop_lebar$M,
                laju_terima = mean(amplop_lebar$terima)))
c(rata_rata = mean(theta_tolak), rata_integrate = rata_integrate)
arrow::write_parquet(
  data.frame(theta = amplop_lebar$calon[1:2000],
             tinggi = amplop_lebar$u[1:2000] * amplop_lebar$M *
               amplop_lebar$g_fun(amplop_lebar$calon[1:2000]),
             terima = amplop_lebar$terima[1:2000]),
  "data-gambar/bab11-penolakan.parquet")
arrow::write_parquet(
  data.frame(theta = grid_m, target = inti(grid_m),
             amplop = amplop_lebar$M * amplop_lebar$g_fun(grid_m)),
  "data-gambar/bab11-penolakan-kurva.parquet")


## -----------------------------------------------------------------------------
#| label: rasio-amplop
titik_r <- c(0.01, 0.03, 0.065, 0.2, 0.3, 0.5)
rasio_r <- inti(titik_r) / amplop_sempit$g_fun(titik_r)
data.frame(theta = titik_r, rasio = signif(rasio_r, 2))


## -----------------------------------------------------------------------------
#| label: data-fig-envelope-11
#| include: false
rasio_g <- inti(grid_m) / amplop_sempit$g_fun(grid_m)
stopifnot(which.max(rasio_g) == length(grid_m),
          all(diff(rasio_g[grid_m > titik_r[3]]) > 0))
arrow::write_parquet(
  data.frame(theta = rep(grid_m, 3),
             nilai = c(inti(grid_m),
                       amplop_sempit$M * amplop_sempit$g_fun(grid_m),
                       amplop_lebar$M * amplop_lebar$g_fun(grid_m)),
             seri = rep(c("Target tak ternormal", "Envelope pertama",
                          "Envelope kedua"), each = length(grid_m))),
  "data-gambar/bab11-envelope-kurva.parquet")
arrow::write_parquet(
  data.frame(theta = grid_m, rasio = rasio_g, M = amplop_sempit$M,
             theta_rata = titik_r[3]),
  "data-gambar/bab11-envelope-rasio.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, BATA, ABU
## 
## gaya()
## k = pd.read_parquet("data-gambar/bab11-envelope-kurva.parquet")
## q = pd.read_parquet("data-gambar/bab11-envelope-rasio.parquet")
## fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, 2.6))
## for nama, warna, lw in [("Target tak ternormal", TOSKA, 2.0),
##                         ("Envelope pertama", BATA, 1.5),
##                         ("Envelope kedua", SAWO, 1.5)]:
##     z = k[k["seri"] == nama]
##     _ = sumbu[0].plot(z["theta"], z["nilai"], color=warna, linewidth=lw,
##                       label=nama)
## _ = sumbu[1].plot(q["theta"], q["rasio"], color=TOSKA, linewidth=2)
## _ = sumbu[1].axhline(q["M"].iloc[0], color=BATA, linestyle="--",
##                      linewidth=1)
## _ = sumbu[1].axvline(q["theta_rata"].iloc[0], color=ABU, linestyle=":",
##                      linewidth=1)
## for ax in sumbu:
##     ax.set_yscale("log")
##     ax.set_xlabel(r"$\theta$")
##     koma_desimal(ax, "x")
## sumbu[0].set_ylabel("Densitas tak ternormal")
## sumbu[1].set_ylabel("Rasio terhadap envelope pertama")
## sumbu[0].legend(fontsize=7, loc="upper right")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab11-envelope")

## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab11-penolakan.parquet")
## k = pd.read_parquet("data-gambar/bab11-penolakan-kurva.parquet")
## fig, ax = plt.subplots()
## _ = ax.scatter(d.loc[d["terima"], "theta"], d.loc[d["terima"], "tinggi"],
##                s=4, color=TOSKA, alpha=0.5)
## _ = ax.scatter(d.loc[~d["terima"], "theta"], d.loc[~d["terima"], "tinggi"],
##                s=4, color=BATA, alpha=0.5)
## _ = ax.plot(k["theta"], k["amplop"], color=ABU, linewidth=1.5,
##             label=r"$\mathit{Envelope}$ $M g(\theta)$")
## _ = ax.plot(k["theta"], k["target"], color=TOSKA, linewidth=2,
##             label="Target tak ternormal")
## ax.set_xlim(0.02, 0.14)
## ax.set_xlabel(r"$\theta$")
## ax.set_yticks([])
## koma_desimal(ax, "x")
## ax.legend()
## tampil(fig, "bab11-penolakan")

## -----------------------------------------------------------------------------
#| label: tbl-tiga-metode
#| tbl-cap: "Ringkasan posterior TPT kabupaten dengan prior logit menurut metode komputasi"
ringkas_s <- function(th) {
  c(mean(th), quantile(th, c(0.025, 0.975)), mean(th > tpt_nasional))
}
cdf_grid <- cumsum(w)
banding <- rbind(
  "Grid (2.000 titik)" = c(sum(g * w), g[which(cdf_grid >= 0.025)[1]],
                           g[which(cdf_grid >= 0.975)[1]],
                           sum(w[g > tpt_nasional])),
  "Sampel grid" = ringkas_s(theta_grid),
  "Sampel penolakan" = ringkas_s(theta_tolak),
  "Beta konjugat (bab 4)" = c(a1 / (a1 + b1),
                              qbeta(c(0.025, 0.975), a1, b1),
                              p_benar))
th_prior <- plogis(rnorm(50000, m0, s0))
sb_prior_logit <- sd(th_prior)
sb_prior_beta <- sqrt(4.85 * 95.15 / (100^2 * 101))
knitr::kable(banding, digits = c(4, 4, 4, 2),
             format.args = list(decimal.mark = ","),
             col.names = c("Rata-rata", "Batas bawah 95%",
                           "Batas atas 95%", "P(θ > TPT nasional)"))


## -----------------------------------------------------------------------------
#| label: data-fig-prior-logit-11
#| include: false
grid_pl <- seq(0.001, 0.2, length.out = 600)
konst_logit <- integrate(inti, 0, 1)$value
silang_prior <- uniroot(function(t) prior_logit(t) -
                          dbeta(t, 4.85, 95.15), c(0.03, 0.15))$root
arrow::write_parquet(
  data.frame(theta = rep(grid_pl, 4),
             densitas = c(prior_logit(grid_pl),
                          dbeta(grid_pl, 4.85, 95.15),
                          inti(grid_pl) / konst_logit,
                          dbeta(grid_pl, a1, b1)),
             tahap = rep(c("prior", "prior", "posterior", "posterior"),
                         each = length(grid_pl)),
             prior = rep(c("logit", "beta", "logit", "beta"),
                         each = length(grid_pl)),
             tpt_nasional = tpt_nasional),
  "data-gambar/bab11-prior-logit.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab11-prior-logit.parquet")
## fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, 2.6))
## for ax, tahap, judul in [(sumbu[0], "prior", "Prior"),
##                          (sumbu[1], "posterior", "Posterior")]:
##     for nama, warna, garis, label in [
##             ("logit", TOSKA, "-", "Prior logit"),
##             ("beta", SAWO, "--", "Prior beta bab 4")]:
##         k = d[(d["tahap"] == tahap) & (d["prior"] == nama)]
##         _ = ax.plot(k["theta"], k["densitas"], color=warna,
##                     linestyle=garis, linewidth=1.8, label=label)
##     _ = ax.axvline(d["tpt_nasional"].iloc[0], color=ABU, linestyle=":",
##                    linewidth=1)
##     ax.set_title(judul)
##     ax.set_xlabel(r"$\theta$")
##     ax.set_yticks([])
##     koma_desimal(ax, "x")
## sumbu[0].legend(fontsize=7)
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab11-prior-logit")
