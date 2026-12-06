# Kode R bab10 — buku1-dasar
# Diekstrak otomatis dari bab10.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab10.R

## -----------------------------------------------------------------------------
#| label: setup-bab10
#| include: false
angka <- function(x, d = 2) {
  sub("^-", "−", formatC(x, format = "f", digits = d,
                               decimal.mark = ",", big.mark = "."))
}
persen <- function(x, d = 1) paste0(angka(100 * x, d), "%")
selang <- function(x, d = 0) {
  paste0("[", angka(x[1], d), "; ", angka(x[2], d), "]")
}
dir.create("data-gambar", showWarnings = FALSE)
set.seed(2026)


## \begin{tikzpicture}[font=\small,
##   papan/.style={rectangle, rounded corners=3pt, draw=#1, line width=1pt,
##                 fill=#1!8, minimum width=5.2cm, minimum height=3.1cm},
##   judul/.style={font=\small\bfseries, anchor=south},
##   garis/.style={line width=1.2pt, seritoska}]
##   \node[papan=seriabu] (a) at (0, 0) {};
##   \node[papan=seritoska] (b) at (6.0, 0) {};
##   \node[judul] at (0, 1.65) {(a) Satu angka};
##   \node[judul] at (6.0, 1.65) {(b) Angka dengan rentang};
##   \node[align=center] at (0, 0.75) {sekitar sekian\\ penganggur};
##   \node[align=center] at (6.0, 0.75) {sekitar sekian penganggur,\\ rentang 90\%};
##   \fill[seribata] (0, -0.35) circle (2.5pt);
##   \draw[garis] (4.4, -0.35) -- (7.6, -0.35);
##   \draw[garis] (4.4, -0.2) -- (4.4, -0.5);
##   \draw[garis] (7.6, -0.2) -- (7.6, -0.5);
##   \fill[seribata] (6.0, -0.35) circle (2.5pt);
##   \node[font=\footnotesize, text=seriabu, align=center] at (0, -1.05)
##     {tampak tegas};
##   \node[font=\footnotesize, text=seritoska, align=center] at (6.0, -1.05)
##     {memuat ketidakpastian};
## \end{tikzpicture}

## \begin{tikzpicture}[font=\small,
##   kotak/.style={rectangle, rounded corners=3pt, draw=#1, line width=1pt,
##                 fill=#1!12, minimum width=2.6cm, minimum height=1cm,
##                 align=center},
##   panah/.style={-{Stealth[length=2.5mm]}, line width=1pt, seritoska}]
##   \node[kotak=seritoska] (post) at (0, 0)
##     {Posterior\\ $p(\theta \mid y)$};
##   \node[kotak=serisawo] (theta) at (4.4, 0)
##     {Bangkitkan\\ $\theta^{(s)}$};
##   \node[kotak=seribata] (samp) at (9.0, 0)
##     {Bangkitkan\\ $\tilde{y}^{(s)} \sim p(\tilde{y} \mid \theta^{(s)})$};
##   \draw[panah] (post) -- node[above, font=\footnotesize] {tahap 1} (theta);
##   \draw[panah] (theta) -- node[above, font=\footnotesize] {tahap 2} (samp);
##   \draw[panah, seriabu, dashed] (samp.south) -- ++(0, -0.7)
##     -| node[pos=0.25, below, font=\footnotesize, text=seriabu]
##        {ulangi untuk $s = 1, \dots, S$} (post.south);
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: prediktif-prior
d_betabinom <- function(k, m, a, b) {
  exp(lchoose(m, k) + lbeta(a + k, b + m - k) - lbeta(a, b))
}
n_survei <- 200
nilai_y <- 0:n_survei
a0 <- 4.85
b0 <- 95.15
pp_seragam <- d_betabinom(nilai_y, n_survei, 1, 1)
pp_tpt <- d_betabinom(nilai_y, n_survei, a0, b0)
c(jumlah_seragam = sum(pp_seragam), jumlah_tpt = sum(pp_tpt),
  peluang_tiap_y_seragam = pp_seragam[1])
kum <- cumsum(pp_tpt)
batas_pp <- c(nilai_y[which(kum >= 0.05)[1]],
              nilai_y[which(kum >= 0.95)[1]])
batas_pp


## -----------------------------------------------------------------------------
#| label: data-fig-prediktif-prior
#| include: false
arrow::write_parquet(
  data.frame(y = rep(nilai_y, 2), peluang = c(pp_seragam, pp_tpt),
             prior = rep(c("Prior seragam Beta(1, 1)",
                           "Prior TPT Beta(4,85; 95,15)"),
                         each = length(nilai_y)),
             y_amatan = 14),
  "data-gambar/bab10-prediktif-prior.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
## from gaya_gambar import TOSKA, SAWO, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab10-prediktif-prior.parquet")
## fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, 2.6))
## for ax, (nama, warna) in zip(sumbu, [("Prior seragam Beta(1, 1)", SAWO),
##                                      ("Prior TPT Beta(4,85; 95,15)", TOSKA)]):
##     k = d[d["prior"] == nama]
##     k = k[k["y"] <= 60] if "TPT" in nama else k
##     _ = ax.bar(k["y"], k["peluang"], width=1.0, color=warna,
##                linewidth=0)
##     _ = ax.axvline(d["y_amatan"].iloc[0], color=ABU, linestyle="--",
##                    linewidth=1)
##     ax.set_title(nama, fontsize=9)
##     ax.set_xlabel("Jumlah penganggur")
##     koma_desimal(ax, "y")
## sumbu[0].set_ylabel("Peluang prediktif")
## label_panel(sumbu)
## fig.tight_layout()
## tampil(fig, "bab10-prediktif-prior")

## -----------------------------------------------------------------------------
#| label: posterior-bab06
#| include: false
presisi_6 <- 1 / 100^2 + 1 / 120^2
mu_6 <- (1600 / 100^2 + 1800 / 120^2) / presisi_6
tau_6 <- sqrt(1 / presisi_6)


## -----------------------------------------------------------------------------
#| label: prediktif-normal
# posterior dari bab 6: prior N(1600, 100^2), estimasi 1800, galat 120
presisi <- 1 / 100^2 + 1 / 120^2
mu1 <- (1600 / 100^2 + 1800 / 120^2) / presisi
tau1 <- sqrt(1 / presisi)
sigma_baru <- 120
sb_prediktif <- sqrt(sigma_baru^2 + tau1^2)
c(sb_prediktif = sb_prediktif,
  bawah = mu1 - 1.645 * sb_prediktif,
  atas = mu1 + 1.645 * sb_prediktif)


## -----------------------------------------------------------------------------
#| label: prediksi-survei
a1 <- a0 + 14
b1 <- b0 + 186
theta_rata <- a1 / (a1 + b1)
m_survei <- 300
k_survei <- 0:m_survei
pred_bayes <- d_betabinom(k_survei, m_survei, a1, b1)
pred_titik <- dbinom(k_survei, m_survei, theta_rata)
selang_pred <- function(p, k) {
  kum <- cumsum(p)
  c(k[which(kum >= 0.05)[1]], k[which(kum >= 0.95)[1]])
}
rbind(
  bayes = c(rata_rata = sum(k_survei * pred_bayes),
            sb = sqrt(sum(k_survei^2 * pred_bayes) -
                        sum(k_survei * pred_bayes)^2),
            selang_pred(pred_bayes, k_survei)),
  titik = c(rata_rata = m_survei * theta_rata,
            sb = sqrt(m_survei * theta_rata * (1 - theta_rata)),
            selang_pred(pred_titik, k_survei)))


## -----------------------------------------------------------------------------
#| label: data-fig-prediksi
#| include: false
arrow::write_parquet(
  data.frame(k = rep(k_survei, 2), peluang = c(pred_bayes, pred_titik),
             jenis = rep(c("Prediktif posterior", "Ramalan titik"),
                         each = length(k_survei))),
  "data-gambar/bab10-prediksi.parquet")


## -----------------------------------------------------------------------------
#| label: prediksi-kabupaten
m_kab <- 150000
theta_s <- rbeta(20000, a1, b1)
y_kab <- rbinom(20000, m_kab, theta_s)
y_kab_titik <- rbinom(20000, m_kab, theta_rata)
rbind(bayes = c(rata_rata = mean(y_kab), sb = sd(y_kab),
                quantile(y_kab, c(0.05, 0.95))),
      titik = c(rata_rata = mean(y_kab_titik), sb = sd(y_kab_titik),
                quantile(y_kab_titik, c(0.05, 0.95))))


## -----------------------------------------------------------------------------
#| label: periksa-prediksi
y_sim <- rbinom(20000, m_survei, rbeta(20000, a1, b1))
rbind(rumus = pred_bayes[k_survei %in% c(10, 20, 30)],
      simulasi = sapply(c(10, 20, 30), function(v) mean(y_sim == v)))


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab10-prediksi.parquet")
## d = d[d["k"] <= 50]
## b = d[d["jenis"] == "Prediktif posterior"]
## t = d[d["jenis"] == "Ramalan titik"]
## fig, ax = plt.subplots()
## _ = ax.bar(b["k"], b["peluang"], width=1.0, color=TOSKA, alpha=0.7,
##            linewidth=0,
##            label="Prediktif posterior")
## _ = ax.plot(t["k"], t["peluang"], color=BATA, linewidth=1.8,
##             label="Ramalan titik")
## ax.set_xlabel("Jumlah penganggur dalam survei berikutnya")
## ax.set_ylabel("Peluang")
## koma_desimal(ax, "y")
## ax.legend()
## tampil(fig, "bab10-prediksi")

## -----------------------------------------------------------------------------
#| label: data-fig-sd-m-10
#| include: false
sd_theta <- sqrt(a1 * b1 / ((a1 + b1)^2 * (a1 + b1 + 1)))
m_grid <- sort(unique(c(10^seq(0, 6, length.out = 61),
                        m_survei, m_kab)))
sd_titik <- sqrt(m_grid * theta_rata * (1 - theta_rata))
sd_param <- m_grid * sd_theta
sd_total <- sqrt(m_grid * a1 * b1 * (a1 + b1 + m_grid) /
                   ((a1 + b1)^2 * (a1 + b1 + 1)))
m_silang <- theta_rata * (1 - theta_rata) / sd_theta^2
stopifnot(all.equal(sd_total^2,
  m_grid * (theta_rata * (1 - theta_rata) - sd_theta^2) + sd_param^2))
arrow::write_parquet(
  data.frame(m = rep(m_grid, 3), sd = c(sd_titik, sd_param, sd_total),
             sumber = rep(c("Variasi penarikan sampel (ramalan titik)",
                            "Ketidakpastian parameter",
                            "Prediktif posterior"),
                          each = length(m_grid)),
             m_silang = m_silang, m_survei = m_survei, m_kab = m_kab),
  "data-gambar/bab10-sd-m.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from matplotlib.ticker import FuncFormatter
## from gaya_gambar import gaya, tampil, LEBAR, TOSKA, SAWO, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab10-sd-m.parquet")
## fig, ax = plt.subplots(figsize=(LEBAR, 2.9))
## for nama, warna, gaya_garis, lw in [
##         ("Variasi penarikan sampel (ramalan titik)", BATA, "-", 1.6),
##         ("Ketidakpastian parameter", SAWO, "--", 1.8),
##         ("Prediktif posterior", TOSKA, "-", 2.2)]:
##     k = d[d["sumber"] == nama]
##     _ = ax.plot(k["m"], k["sd"], color=warna, linestyle=gaya_garis,
##                 linewidth=lw,
##                 label=nama.replace("penarikan sampel", "sampel"))
## for m in (d["m_survei"].iloc[0], d["m_kab"].iloc[0]):
##     _ = ax.axvline(m, color=ABU, linestyle=":", linewidth=1)
## 
## 
## def angka_id(v, _=None):
##     teks = f"{v:,.10g}".replace(",", "_")
##     return teks.replace(".", ",").replace("_", ".")
## 
## 
## ax.set_xscale("log")
## ax.set_yscale("log")
## ax.set_xlim(1, 1e6)
## ax.set_ylim(0.1, 3e4)
## ax.xaxis.set_major_formatter(FuncFormatter(angka_id))
## ax.yaxis.set_major_formatter(FuncFormatter(angka_id))
## for m, rata in zip(d[["m_survei", "m_kab"]].iloc[0], ["left", "right"]):
##     ax.text(m * (1.15 if rata == "left" else 0.87), 0.14, angka_id(m),
##             color=ABU, fontsize=8, ha=rata, va="center")
## ax.set_xlabel("Banyaknya pengamatan baru, $m$ (orang)")
## ax.set_ylabel("Simpangan baku (orang)")
## ax.legend(loc="upper left", fontsize=8, frameon=False)
## tampil(fig, "bab10-sd-m")

## \begin{tikzpicture}[font=\small,
##   kotak/.style={rectangle, rounded corners=3pt, draw=#1, line width=1pt,
##                 fill=#1!12, minimum width=3.2cm, minimum height=1.3cm,
##                 align=center},
##   panah/.style={-{Stealth[length=2.5mm]}, line width=1pt, seritoska}]
##   \node[kotak=seritoska] (post) at (0, 0) {Posterior\\ $p(\theta \mid y)$};
##   \node[kotak=serisawo] (yt) at (6.2, 1.2)
##     {$\tilde{y}$: besaran baru\\ ukuran $m$ bebas};
##   \node[kotak=seribata] (yr) at (6.2, -1.2)
##     {$y^{\text{rep}}$: replikasi\\ rancangan sama dengan $y$};
##   \node[right=0.3cm of yt, align=left, font=\footnotesize, text=seriabu]
##     {tujuan: meramal};
##   \node[right=0.3cm of yr, align=left, font=\footnotesize, text=seriabu]
##     {tujuan: bandingkan\\ $T(y^{\text{rep}})$ dengan $T(y)$};
##   \draw[panah] (post.east) -- ++(1.0, 0) |- node[pos=0.25, left,
##     font=\footnotesize] {(a)} (yt.west);
##   \draw[panah] (post.east) -- ++(1.0, 0) |- node[pos=0.25, left,
##     font=\footnotesize] {(b)} (yr.west);
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: cek-pergantian
y_biner <- c(1, 1, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0)
pergantian <- function(v) sum(diff(v) != 0)
c(T_amatan = pergantian(y_biner), jumlah_satu = sum(y_biner))
T_rep <- replicate(10000, {
  theta <- rbeta(1, 1 + sum(y_biner), 1 + 20 - sum(y_biner))
  pergantian(rbinom(20, 1, theta))
})
c(p_kurang_sama = mean(T_rep <= pergantian(y_biner)),
  rata_rata_T_rep = mean(T_rep))
arrow::write_parquet(data.frame(T_rep = T_rep, T_amatan = 3),
                     "data-gambar/bab10-pergantian.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab10-pergantian.parquet")
## hitung = d["T_rep"].value_counts().sort_index()
## fig, ax = plt.subplots()
## _ = ax.bar(hitung.index, hitung.values / len(d), width=0.8, color=TOSKA)
## ax.set_xticks(range(0, int(hitung.index.max()) + 1, 2))
## _ = ax.axvline(d["T_amatan"].iloc[0], color=BATA, linewidth=2)
## ax.set_xlabel("Banyaknya pergantian pada data replikasi")
## ax.set_ylabel("Proporsi replikasi")
## koma_desimal(ax, "y")
## tampil(fig, "bab10-pergantian")

## -----------------------------------------------------------------------------
#| label: cek-statistik-cukup
T_jumlah <- replicate(10000, {
  theta <- rbeta(1, 1 + sum(y_biner), 1 + 20 - sum(y_biner))
  sum(rbinom(20, 1, theta))
})
c(p_atas = mean(T_jumlah >= sum(y_biner)),
  p_bawah = mean(T_jumlah <= sum(y_biner)))


## -----------------------------------------------------------------------------
#| label: cek-temuan
temuan <- as.numeric(discoveries)
a_t <- 2 + sum(temuan)
b_t <- 0.5 + length(temuan)
ragam_rep <- replicate(10000, {
  lam <- rgamma(1, a_t, b_t)
  var(rpois(length(temuan), lam))
})
c(ragam_amatan = var(temuan), rata_rata_amatan = mean(temuan),
  median_ragam_rep = median(ragam_rep),
  p_B = mean(ragam_rep >= var(temuan)))


## -----------------------------------------------------------------------------
#| label: data-fig-cek-temuan-10
#| include: false
arrow::write_parquet(data.frame(ragam_rep = ragam_rep,
                                ragam_amatan = var(temuan)),
                     "data-gambar/bab10-cek-temuan.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab10-cek-temuan.parquet")
## fig, ax = plt.subplots(figsize=(5.2, 2.6))
## _ = ax.hist(d["ragam_rep"], bins=50, density=True, color=TOSKA,
##             alpha=0.7, linewidth=0)
## _ = ax.axvline(d["ragam_amatan"].iloc[0], color=BATA, linewidth=2)
## ax.set_xlabel("Ragam sampel banyaknya penemuan per tahun")
## ax.set_ylabel("Densitas")
## koma_desimal(ax)
## tampil(fig, "bab10-cek-temuan")
