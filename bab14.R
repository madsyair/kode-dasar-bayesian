# Kode R bab14 — buku1-dasar
# Diekstrak otomatis dari bab14.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab14.R

## -----------------------------------------------------------------------------
#| label: setup-bab14
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "−", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)


## -----------------------------------------------------------------------------
#| label: guci
peluang_urutan <- function(urutan, merah = 3, biru = 3) {
  p <- 1
  for (bola in urutan) {
    total <- merah + biru
    if (bola == "M") {
      p <- p * merah / total
      merah <- merah - 1
    } else {
      p <- p * biru / total
      biru <- biru - 1
    }
  }
  p
}
urutan <- list(c("M", "B", "M"), c("M", "M", "B"), c("B", "M", "M"))
sapply(urutan, peluang_urutan)
c(p_kedua_merah_jika_pertama_merah = 2 / 5, p_kedua_merah = 3 / 6)


## \begin{tikzpicture}[font=\small,
##   simpul/.style={circle, draw=seritoska, line width=0.8pt,
##                  minimum size=6mm, inner sep=0pt, font=\footnotesize},
##   merah/.style={simpul, fill=seribata!25},
##   biru/.style={simpul, fill=seritoska!15},
##   daun/.style={rounded corners=2pt, draw=seriabu, minimum height=5mm,
##                inner sep=2pt, anchor=west, font=\footnotesize},
##   sorot/.style={daun, draw=seribata, fill=seribata!10, line width=0.9pt},
##   garis/.style={seriabu, line width=0.7pt},
##   pel/.style={font=\scriptsize, text=seritoska, fill=white, inner sep=1pt}]
##   \node[simpul] (o) at (0, 0) {};
##   \node[merah] (M) at (2.0, 1.4) {M};
##   \node[biru]  (B) at (2.0, -1.4) {B};
##   \node[merah] (MM) at (4.0, 2.1) {M};
##   \node[biru]  (MB) at (4.0, 0.7) {B};
##   \node[merah] (BM) at (4.0, -0.7) {M};
##   \node[biru]  (BB) at (4.0, -2.1) {B};
##   \draw[garis] (o) -- node[pel, above left=-1pt] {$\frac{3}{6}$} (M);
##   \draw[garis] (o) -- node[pel, below left=-1pt] {$\frac{3}{6}$} (B);
##   \draw[garis] (M) -- node[pel, above=1pt] {$\frac{2}{5}$} (MM);
##   \draw[garis] (M) -- node[pel, below=1pt] {$\frac{3}{5}$} (MB);
##   \draw[garis] (B) -- node[pel, above=1pt] {$\frac{3}{5}$} (BM);
##   \draw[garis] (B) -- node[pel, below=1pt] {$\frac{2}{5}$} (BB);
##   \foreach \kiri/\y/\pa/\pb/\ta/\tb/\ga/\gb in {
##       MM/2.1/1/3/MMM/MMB/daun/sorot,
##       MB/0.7/2/2/MBM/MBB/sorot/daun,
##       BM/-0.7/2/2/BMM/BMB/sorot/daun,
##       BB/-2.1/3/1/BBM/BBB/daun/daun} {
##     \node[merah] (\kiri-a) at (6.0, \y + 0.35) {M};
##     \node[biru]  (\kiri-b) at (6.0, \y - 0.35) {B};
##     \draw[garis] (\kiri) -- node[pel, above=0pt, pos=0.55]
##       {$\frac{\pa}{4}$} (\kiri-a);
##     \draw[garis] (\kiri) -- node[pel, below=0pt, pos=0.55]
##       {$\frac{\pb}{4}$} (\kiri-b);
##     \node[\ga] at (6.5, \y + 0.35) {\ta};
##     \node[\gb] at (6.5, \y - 0.35) {\tb};
##   }
##   \foreach \y/\pb/\pc in {1.75/2/3, 1.05/3/2, -0.35/3/2} {
##     \node[anchor=west, font=\footnotesize, text=seribata] at (7.4, \y)
##       {$= \frac{3}{6} \cdot \frac{\pb}{5} \cdot \frac{\pc}{4}
##         = \frac{18}{120}$};
##   }
##   \node[font=\footnotesize, text=seriabu] at (2.0, 2.9) {bola 1};
##   \node[font=\footnotesize, text=seriabu] at (4.0, 2.9) {bola 2};
##   \node[font=\footnotesize, text=seriabu] at (6.0, 2.9) {bola 3};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: batas-diaconis-freedman
#| include: false
# batas f(n) n / N (Proposisi 4.19 Bernardo dan Smith) untuk besaran
# kontinu, f(n) = n - 1, dengan n = J kabupaten
J_kab <- 10
N_kumpulan <- c(1000, 10000)
batas_df <- (J_kab - 1) * J_kab / N_kumpulan
stopifnot(batas_df[1] < 0.1, batas_df[2] < 0.01)


## \begin{tikzpicture}[font=\small,
##   th/.style={circle, draw=seritoska, fill=seritoska!15, minimum size=7mm,
##              inner sep=0pt, font=\footnotesize},
##   yy/.style={rectangle, draw=seriabu, fill=seriabu!15, minimum size=6mm,
##              inner sep=1pt, font=\footnotesize},
##   pan/.style={-{Stealth[length=2mm]}, seriabu, line width=0.7pt}]
##   \draw[serisawo, fill=serisawo!25, line width=1pt]
##     plot[domain=-3.2:3.2, samples=60] (\x * 1.15, {1.9 * exp(-\x * \x / 2)})
##     -- (3.68, 0) -- (-3.68, 0) -- cycle;
##   \draw[seriabu, line width=0.8pt] (-4.2, 0) -- (4.2, 0);
##   \draw[serisawo!70!black, dashed] (0, 0) -- (0, 2.1);
##   \node[above, text=serisawo!50!black] at (0, 2.1) {$\mu$};
##   \draw[<->, serisawo!70!black] (0, 0.9) -- node[above, font=\footnotesize]
##     {$\tau$} (1.15, 0.9);
##   \node[text=black!70!serisawo, font=\footnotesize, anchor=west]
##     at (2.0, 1.7) {populasi $\mathrm{N}(\mu, \tau^2)$};
##   \node[th] (t1) at (-2.6, -1.0) {$\theta_1$};
##   \node[th] (t2) at (-0.9, -1.0) {$\theta_2$};
##   \node[th] (t3) at (0.8, -1.0) {$\theta_3$};
##   \node[th] (t4) at (3.0, -1.0) {$\theta_J$};
##   \node[font=\footnotesize] at (1.9, -1.0) {$\cdots$};
##   \foreach \i in {1,2,3,4} {
##     \draw[pan] (0, -0.05) -- (t\i.north);
##     \node[yy, below=0.8cm of t\i] (y\i) {};
##     \draw[pan] (t\i) -- (y\i);
##   }
##   \node[yy, below=0.8cm of t1] {$y_1$};
##   \node[yy, below=0.8cm of t2] {$y_2$};
##   \node[yy, below=0.8cm of t3] {$y_3$};
##   \node[yy, below=0.8cm of t4] {$y_J$};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: bobot-dua-kabupaten
data("milk", package = "sae")
# SD = galat baku rata-rata area; dikali sqrt(ni) menjadi
# simpangan baku antarrumah tangga
sb_rt <- median(milk$SD * sqrt(milk$ni))
tau_ilus <- 0.23           # antarkabupaten, dekat estimasi data susu
n_kab <- c(kecil = 12, besar = 400)
presisi_data <- n_kab / sb_rt^2          # 1 / sigma_j^2
presisi_kab <- 1 / tau_ilus^2           # 1 / tau^2
lambda_kab <- presisi_data / (presisi_data + presisi_kab)
rata_prov <- 1.0                         # rata-rata provinsi
rata_kab <- c(kecil = 1.5, besar = 1.5)  # rata-rata sampel kabupaten
estimasi_kab <- lambda_kab * rata_kab + (1 - lambda_kab) * rata_prov
round(rbind(sigma_j = sb_rt / sqrt(n_kab), lambda = lambda_kab,
            estimasi = estimasi_kab), 3)
n_setara <- sb_rt^2 / tau_ilus^2


## \begin{tikzpicture}[font=\small,
##   titik/.style={circle, minimum size=4mm, inner sep=0pt, line width=0.8pt},
##   teks/.style={align=center, font=\footnotesize, text width=3.4cm}]
##   \draw[seriabu, line width=1.2pt, -{Stealth[length=2.5mm]}]
##     (-0.3, 0) -- (10.3, 0);
##   \node[titik, draw=seribata, fill=seribata!30] (c) at (0.6, 0) {};
##   \node[titik, draw=seritoska, fill=seritoska!30] (p) at (5.0, 0) {};
##   \node[titik, draw=serisawo, fill=serisawo!40] (n) at (9.4, 0) {};
##   \node[above=2mm of c] {$\lambda_j = 0$};
##   \node[above=2mm of p] {$0 < \lambda_j < 1$};
##   \node[above=2mm of n] {$\lambda_j = 1$};
##   \node[teks, below=3mm of c, text=seribata] {\textbf{\emph{Complete pooling}}\\
##     semua kelompok\\ memakai $\bar{y}_{..}$};
##   \node[teks, below=3mm of p, text=seritoska] {\textbf{\emph{Partial pooling}}\\
##     campuran $\bar{y}_{.j}$ dan $\bar{y}_{..}$, bobotnya ditaksir dari data};
##   \node[teks, below=3mm of n, text=black!70!serisawo]
##     {\textbf{\emph{No pooling}}\\ kelompok $j$ memakai $\bar{y}_{.j}$ saja};
## \end{tikzpicture}

## \begin{tikzpicture}[font=\small]
##   \node[latent, draw=serisawo, line width=1.1pt,
##         minimum size=10mm] (mu) {$\mu$};
##   \node[latent, right=1.6cm of mu, draw=serisawo, line width=1.1pt,
##         minimum size=10mm] (tau) {$\tau$};
##   \node[latent, below=1.0cm of $(mu)!0.5!(tau)$, draw=seritoska,
##         line width=1.1pt, minimum size=10mm] (theta) {$\theta_j$};
##   \node[obs, below=1.0cm of theta, fill=seriabu!25, draw=seriabu,
##         minimum size=10mm] (y) {$y_j$};
##   \node[const, left=1.0cm of y] (s) {$\sigma_j$};
##   \edge {mu, tau} {theta};
##   \edge {theta, s} {y};
##   \plate[inner sep=0.25cm, draw=seriabu] {kel} {(theta)(y)(s)}
##     {$j = 1, \dots, J$};
##   \node[right=0.6cm of tau, align=left, font=\footnotesize,
##         text=serisawo] {$p(\mu, \tau) \propto p(\tau)$};
##   \node[right=0.9cm of theta, align=left, font=\footnotesize,
##         text=seritoska] {$\theta_j \sim \mathrm{N}(\mu, \tau^2)$};
##   \node[right=0.9cm of y, align=left, font=\footnotesize,
##         text=seriabu] {$y_j \sim \mathrm{N}(\theta_j, \sigma_j^2)$};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: fungsi-hierarkis
normal_hierarkis <- function(y, s, grid_tau, S = 10000,
                             log_prior_tau = function(t) 0) {
  log_post_tau <- sapply(grid_tau, function(t) {
    v <- s^2 + t^2
    v_mu <- 1 / sum(1 / v)
    mu_topi <- v_mu * sum(y / v)
    log_prior_tau(t) + 0.5 * log(v_mu) - 0.5 * sum(log(v)) -
      0.5 * sum((y - mu_topi)^2 / v)
  })
  p_tau <- exp(log_post_tau - max(log_post_tau))
  p_tau <- p_tau / sum(p_tau)
  tau <- sample(grid_tau, S, replace = TRUE, prob = p_tau)
  mu <- vapply(tau, function(t) {
    v <- s^2 + t^2
    rnorm(1, sum(y / v) / sum(1 / v), sqrt(1 / sum(1 / v)))
  }, numeric(1))
  presisi <- outer(1 / tau^2, 1 / s^2, "+")          # S x J
  rata <- (outer(mu / tau^2, rep(1, length(y))) +
             outer(rep(1, S), y / s^2)) / presisi
  theta <- matrix(rnorm(S * length(y), rata, sqrt(1 / presisi)),
                  nrow = S)
  list(grid_tau = grid_tau, p_tau = p_tau, tau = tau, mu = mu,
       theta = theta)
}


## -----------------------------------------------------------------------------
#| label: data-sekolah
sekolah <- data.frame(
  sekolah = LETTERS[1:8],
  y = c(28, 8, -3, 7, -1, 1, 18, 12),
  s = c(15, 10, 16, 11, 9, 11, 10, 18))
w_gab <- 1 / sekolah$s^2
gabung <- sum(w_gab * sekolah$y) / sum(w_gab)
c(estimasi_gabungan = gabung, ragam = 1 / sum(w_gab),
  galat_baku = sqrt(1 / sum(w_gab)))


## -----------------------------------------------------------------------------
#| label: hierarkis-sekolah
grid_ts <- seq(0.01, 40, length.out = 2000)
h_sek <- normal_hierarkis(sekolah$y, sekolah$s, grid_ts)
quantile(h_sek$tau, c(0.025, 0.5, 0.975))
rasio_10 <- approx(grid_ts, h_sek$p_tau, xout = 10)$y / h_sek$p_tau[1]
p_tau_25 <- sum(h_sek$p_tau[grid_ts > 25])
c(rasio_densitas_10_vs_0 = rasio_10, p_tau_lebih_25 = p_tau_25)


## -----------------------------------------------------------------------------
#| label: data-fig-sekolah
#| include: false
rata_bersyarat <- function(t, y, s) {
  v <- s^2 + t^2
  mu_topi <- sum(y / v) / sum(1 / v)
  (y / s^2 + mu_topi / t^2) / (1 / s^2 + 1 / t^2)
}
grid_gambar <- seq(0.01, 30, length.out = 300)
kurva_rb <- do.call(rbind, lapply(grid_gambar, function(t) {
  data.frame(tau = t, sekolah = sekolah$sekolah,
             rata = rata_bersyarat(t, sekolah$y, sekolah$s))
}))
arrow::write_parquet(kurva_rb,
                     "data-gambar/bab14-sekolah-rata.parquet")
arrow::write_parquet(
  data.frame(tau = grid_ts,
             densitas = h_sek$p_tau / diff(grid_ts)[1]),
  "data-gambar/bab14-sekolah-tau.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, PALET, LEBAR
## from gaya_gambar import label_panel
## 
## gaya()
## t = pd.read_parquet("data-gambar/bab14-sekolah-tau.parquet")
## rb = pd.read_parquet("data-gambar/bab14-sekolah-rata.parquet")
## fig, (a1, a2) = plt.subplots(1, 2, figsize=(LEBAR, 2.8))
## t = t[t["tau"] <= 30]
## _ = a1.plot(t["tau"], t["densitas"], color=TOSKA, linewidth=2)
## a1.set_xlabel(r"$\tau$")
## a1.set_ylabel(r"$p(\tau \mid y)$")
## warna8 = PALET + ["#7A6C9E", "#C1666B"]
## akhir = rb[rb["tau"] == rb["tau"].max()].sort_values("rata")
## posisi, batas = {}, -1e9
## for _, b in akhir.iterrows():
##     batas = max(b["rata"], batas + 1.6)
##     posisi[b["sekolah"]] = batas
## for w, (nama, k) in zip(warna8, rb.groupby("sekolah")):
##     _ = a2.plot(k["tau"], k["rata"], color=w, linewidth=1.3)
##     _ = a2.text(30.8, posisi[nama], nama, fontsize=7, va="center",
##                 color=w)
## a2.set_xlabel(r"$\tau$")
## a2.set_ylabel(r"$E[\theta_j \mid \tau, y]$")
## for a in (a1, a2):
##     koma_desimal(a)
## label_panel((a1, a2))
## fig.tight_layout()
## tampil(fig, "bab14-sekolah")

## -----------------------------------------------------------------------------
#| label: tbl-sekolah
#| tbl-cap: "Estimasi mentah dan posterior hierarkis efek bimbingan di delapan sekolah"
ring_sek <- t(apply(h_sek$theta, 2, quantile, c(0.025, 0.5, 0.975)))
tabel_sek <- data.frame(sekolah$sekolah, angka(sekolah$y, 0),
                        sekolah$s, matrix(angka(ring_sek, 1), ncol = 3))
knitr::kable(tabel_sek, align = "lrrrrr",
             col.names = c("Sekolah", "$y_j$", "$\\sigma_j$",
                           "Batas bawah 95%", "Median",
                           "Batas atas 95%"))
p_a_28 <- mean(h_sek$theta[, 1] > 28)


## -----------------------------------------------------------------------------
#| label: data-fig-pooling-14
#| include: false
sb_gab <- sqrt(1 / sum(w_gab))
arrow::write_parquet(
  data.frame(
    sekolah = rep(sekolah$sekolah, 3),
    cara = rep(c("No pooling", "Complete pooling", "Partial pooling"),
               each = 8),
    tengah = c(sekolah$y, rep(gabung, 8), ring_sek[, 2]),
    bawah = c(sekolah$y - 1.96 * sekolah$s,
              rep(gabung - 1.96 * sb_gab, 8), ring_sek[, 1]),
    atas = c(sekolah$y + 1.96 * sekolah$s,
             rep(gabung + 1.96 * sb_gab, 8), ring_sek[, 3])),
  "data-gambar/bab14-pooling.parquet")
lebih_sempit <- all(ring_sek[, 3] - ring_sek[, 1] <
                      2 * 1.96 * sekolah$s)


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab14-pooling.parquet")
## urutan = sorted(d["sekolah"].unique(), reverse=True)
## posisi = {s: i for i, s in enumerate(urutan)}
## fig, ax = plt.subplots(figsize=(5.2, 3.4))
## for cara, warna, geser, tanda in [("No pooling", SAWO, 0.22, "s"),
##                                   ("Partial pooling", TOSKA, 0, "o"),
##                                   ("Complete pooling", BATA, -0.22, "D")]:
##     k = d[d["cara"] == cara]
##     y = [posisi[s] + geser for s in k["sekolah"]]
##     _ = ax.hlines(y, k["bawah"], k["atas"], color=warna, linewidth=1.4)
##     _ = ax.plot(k["tengah"], y, tanda, color=warna, markersize=4,
##                 linestyle="none", label=cara)
## ax.set_yticks(range(len(urutan)))
## ax.set_yticklabels(urutan)
## ax.set_xlabel("Efek bimbingan pada skor SAT-V")
## ax.set_ylabel("Sekolah")
## ax.grid(axis="y", visible=False)
## koma_desimal(ax, "x")
## ax.legend(fontsize=7, loc="lower right")
## tampil(fig, "bab14-pooling")

## -----------------------------------------------------------------------------
#| label: periksa-sekolah
t10 <- 10
v10 <- sekolah$s^2 + t10^2
mu10 <- sum(sekolah$y / v10) / sum(1 / v10)
vmu10 <- 1 / sum(1 / v10)
b10 <- (1 / t10^2) / (1 / sekolah$s[1]^2 + 1 / t10^2)
e_a <- rata_bersyarat(t10, sekolah$y, sekolah$s)[1]
sd_a <- sqrt(1 / (1 / sekolah$s[1]^2 + 1 / t10^2) + b10^2 * vmu10)
c(rata_A = e_a, sb_A = sd_a, p_A_kurang_28 = pnorm((28 - e_a) / sd_a))


## -----------------------------------------------------------------------------
#| label: data-susu
data("milk", package = "sae")
susu <- milk
c(J = nrow(susu), n_min = min(susu$ni), n_maks = max(susu$ni),
  cv_median = median(susu$CV), cv_maks = max(susu$CV))


## -----------------------------------------------------------------------------
#| label: hierarkis-susu
grid_susu <- seq(0.001, 0.8, length.out = 2000)
h_susu <- normal_hierarkis(susu$yi, susu$SD, grid_susu)
rbind(tau = quantile(h_susu$tau, c(0.025, 0.5, 0.975)),
      mu = quantile(h_susu$mu, c(0.025, 0.5, 0.975)))
rata_h <- colMeans(h_susu$theta)
sb_h <- apply(h_susu$theta, 2, sd)
cv_h <- sb_h / rata_h
c(rasio_sb_median = median(sb_h / susu$SD),
  cv_langsung_median = median(susu$CV),
  cv_hierarkis_median = median(cv_h))


## -----------------------------------------------------------------------------
#| label: data-fig-susu
#| include: false
arrow::write_parquet(
  data.frame(area = susu$SmallArea, langsung = susu$yi,
             hierarkis = rata_h, sd = susu$SD,
             mu = median(h_susu$mu)),
  "data-gambar/bab14-susu.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from matplotlib import colormaps
## from gaya_gambar import gaya, tampil, koma_desimal, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab14-susu.parquet")
## peta = colormaps["YlGnBu"]
## batas = (d["sd"].min(), d["sd"].max())
## fig, ax = plt.subplots(figsize=(4.2, 3.4))
## for _, b in d.iterrows():
##     u = 0.25 + 0.75 * (b["sd"] - batas[0]) / (batas[1] - batas[0])
##     _ = ax.plot([0, 1], [b["langsung"], b["hierarkis"]], color=peta(u),
##                 linewidth=1, marker="o", markersize=3)
## _ = ax.axhline(d["mu"].iloc[0], color=ABU, linestyle="--", linewidth=1)
## ax.set_xticks([0, 1])
## ax.set_xticklabels(["Estimasi langsung", "Posterior hierarkis"])
## ax.set_xlim(-0.2, 1.2)
## ax.set_ylabel("Rata-rata pengeluaran susu segar")
## koma_desimal(ax, "y")
## tampil(fig, "bab14-susu")

## -----------------------------------------------------------------------------
#| label: periksa-susu
susu$ragam <- susu$SD^2
fh <- sae::eblupFH(yi ~ 1, vardir = ragam, data = susu)
c(tau_reml = sqrt(fh$fit$refvar),
  tau_median_bayes = median(h_susu$tau),
  selisih_maks = max(abs(fh$eblup[, 1] - rata_h)))


## -----------------------------------------------------------------------------
#| label: periksa-tau-ilustrasi
#| include: false
# tau pada contoh dua kabupaten (@sec-penggabungan) dekat estimasi data
stopifnot(abs(sqrt(fh$fit$refvar) - tau_ilus) < 0.01,
          abs(median(h_susu$tau) - tau_ilus) < 0.03)


## -----------------------------------------------------------------------------
#| label: tbl-kepekaan-tau
#| tbl-cap: "Kepekaan posterior model hierarkis data susu terhadap prior simpangan baku antararea"
prior_tau <- list(
  "Seragam" = function(t) 0,
  "Setengah-normal, skala 0,5" = function(t) {
    dnorm(t, 0, 0.5, log = TRUE)
  },
  "Setengah-normal, skala 0,1" = function(t) {
    dnorm(t, 0, 0.1, log = TRUE)
  })
kepekaan_tau <- t(sapply(prior_tau, function(lp) {
  h <- normal_hierarkis(susu$yi, susu$SD, grid_susu, S = 4000,
                        log_prior_tau = lp)
  r <- colMeans(h$theta)
  c(tau = median(h$tau), sb_rel = median(apply(h$theta, 2, sd) /
                                          susu$SD),
    beda_maks = max(abs(r - rata_h)))
}))
knitr::kable(data.frame(prior = rownames(kepekaan_tau), kepekaan_tau),
             digits = c(0, 3, 2, 3), row.names = FALSE,
             format.args = list(decimal.mark = ","),
             col.names = c("Prior $\\tau$", "Median $\\tau$",
                           "Median rasio simpangan baku",
                           "Selisih maksimum rata-rata"))


## -----------------------------------------------------------------------------
#| label: michelson-hierarkis
kec <- split(morley$Speed, morley$Expt)
sigma_m <- sqrt(mean(sapply(kec, var)))
y_eks <- sapply(kec, mean)
s_eks <- rep(sigma_m / sqrt(20), 5)
h_mic <- normal_hierarkis(y_eks, s_eks,
                          seq(0.1, 250, length.out = 2000))
rbind(tau = quantile(h_mic$tau, c(0.025, 0.5, 0.975)),
      mu = quantile(h_mic$mu, c(0.025, 0.5, 0.975)))
c(sb_mu_hierarkis = sd(h_mic$mu), sb_mu_bab6 = sigma_m / sqrt(100))


## -----------------------------------------------------------------------------
#| label: data-bisbol-14
#| include: false
# Tabel 1 Efron dan Morris (1975): pukulan berhasil dalam 45
# kesempatan pertama musim 1970 dan rata-rata pukulan sisa musim
bisbol <- data.frame(
  pemain = c("Clemente", "F. Robinson", "F. Howard", "Johnstone",
             "Berry", "Spencer", "Kessinger", "L. Alvarado", "Santo",
             "Swoboda", "Unser", "Williams", "Scott", "Petrocelli",
             "E. Rodriguez", "Campaneris", "Munson", "Alvis"),
  hits = c(18, 17, 16, 15, 14, 14, 13, 12, 11, 11, 10, 10, 10, 10,
           10, 9, 8, 7),
  sisa = c(0.346, 0.298, 0.276, 0.222, 0.273, 0.270, 0.263, 0.210,
           0.269, 0.230, 0.264, 0.256, 0.303, 0.264, 0.226, 0.285,
           0.316, 0.200))


## -----------------------------------------------------------------------------
#| label: bisbol-hierarkis-14
#| include: false
# Pemain yang memburuk menurut model hierarkis bab ini (Latihan 12)
set.seed(2026)
y_bb <- bisbol$hits / 45
p_bb <- mean(y_bb)
s_bb <- rep(sqrt(p_bb * (1 - p_bb) / 45), nrow(bisbol))
h_bb <- normal_hierarkis(y_bb, s_bb,
                         seq(0.0005, 0.15, length.out = 2000))
post_bb <- colMeans(h_bb$theta)
n_buruk_bb <- sum(abs(post_bb - bisbol$sisa) >
                    abs(y_bb - bisbol$sisa))
stopifnot(n_buruk_bb < 3)


## -----------------------------------------------------------------------------
#| label: data-bisbol-14-tampil
#| ref.label: data-bisbol-14
#| eval: false
# NA

