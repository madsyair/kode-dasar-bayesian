# Kode R bab01 — buku1-dasar
# Diekstrak otomatis dari bab01.qmd dan diuji berjalan mandiri oleh harness.
# Jalankan dari folder ini: Rscript bab01.R

## -----------------------------------------------------------------------------
#| label: setup-bab01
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
tpt <- 0.0485   # BPS: TPT Agustus 2025


## \begin{tikzpicture}[font=\small,
##   orang/.style={circle, draw=seriabu, fill=seriabu!15, minimum size=5mm,
##                 inner sep=0pt},
##   nganggur/.style={circle, draw=seritoska, fill=seritoska, minimum size=5mm,
##                    inner sep=0pt},
##   panah/.style={-{Stealth[length=2.2mm]}, line width=0.9pt}]
##   % (a) ulangan acak
##   \node[font=\bfseries\small, seritoska] at (2.2, 2.3) {(a) Dapat diulang};
##   \node[font=\scriptsize, seriabu, align=center] at (2.2, 1.7)
##     {tarik satu orang, catat, kembalikan};
##   \foreach \i/\j in {0/1, 1/1, 2/1, 3/1, 4/1} {
##     \pgfmathsetmacro{\x}{0.1 + 0.95*\i}
##     \node[orang] (u\i) at (\x, 0.6) {};
##   }
##   \node[nganggur] at (1.05, 0.6) {};
##   \draw[panah, seritoska] (0.1, -0.2) -- (4.0, -0.2);
##   \node[font=\scriptsize, seriabu, align=center] at (2.2, -0.75)
##     {ulangan 1, 2, 3, $\dots$: seberapa sering \\ yang terpilih menganggur?};
##   % (b) satu kejadian
##   \node[font=\bfseries\small, seribata] at (8.0, 2.3) {(b) Terjadi sekali};
##   \node[font=\scriptsize, seriabu, align=center] at (8.0, 1.7)
##     {TPT Agustus 2025 diketahui, Agustus 2026 belum};
##   \draw[seriabu, line width=1pt] (5.9, 0.6) -- (10.1, 0.6);
##   \node[circle, fill=seritoska, inner sep=2pt] at (6.5, 0.6) {};
##   \node[font=\scriptsize, seritoska] at (6.5, 1.05) {Agu 2025};
##   \node[circle, draw=seribata, fill=white, line width=1pt, inner sep=2pt]
##     at (9.5, 0.6) {};
##   \node[font=\scriptsize, seribata] at (9.5, 1.05) {Agu 2026};
##   \node[font=\scriptsize, seribata] at (9.5, 0.15) {?};
##   \node[font=\scriptsize, seriabu, align=center] at (8.0, -0.75)
##     {tidak ada ulangan: \\ seberapa yakin TPT-nya lebih rendah?};
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: lima-survei
n_survei <- 200
y_lima <- rbinom(5, size = n_survei, prob = tpt)
y_lima
y_lima / n_survei


## -----------------------------------------------------------------------------
#| label: taruhan-hitung
#| include: false
hadiah <- 1000000  # hadiah setiap tiket (rupiah)
p_analis <- c(turun = 0.6, tidak_turun = 0.5)   # peluang menurut analis
harga <- p_analis * hadiah
# Hasil bersih analis (rupiah) pada setiap keadaan dunia
bayar_turun <- c(1, 0) * hadiah   # tiket "turun": TPT turun
bayar_tidak <- c(0, 1) * hadiah   # tiket "tidak turun"
bersih <- bayar_turun + bayar_tidak - sum(harga)
names(bersih) <- c("TPT turun", "TPT tidak turun")
bersih


## -----------------------------------------------------------------------------
#| label: taruhan-periksa
#| include: false
p_tiket <- 0.6                       # peluang pada contoh harga tiket
p_koheren <- c(p_analis[["turun"]], 1 - p_analis[["turun"]])
bersih_koheren <- c(hadiah, hadiah) - sum(p_koheren * hadiah)
# masukan Latihan 5(d) dan Latihan 6
p_l5 <- 0.4; q_l5 <- 0.5; r_l5 <- 0.3
p_l6 <- c(0.3, 0.3, 0.3)
# peluang analis tidak koheren; rugi pada setiap keadaan
stopifnot(sum(p_analis) > 1,
          all(bersih < 0),
          # besar rugi sama: kerugian pasti
          length(unique(bersih)) == 1,
          isTRUE(all.equal(-bersih[[1]], sum(harga) - hadiah)),
          # peluang koheren: hasil bersih nol
          all(abs(bersih_koheren) < 1e-9),
          # Latihan 5(d) dan Latihan 6 memang tidak koheren
          abs(r_l5 - p_l5 * q_l5) > 0,
          sum(p_l6) < 1)


## -----------------------------------------------------------------------------
#| label: taruhan
#| ref.label: taruhan-hitung


## \begin{tikzpicture}[font=\small,
##   simpul/.style={circle, draw=seritoska, line width=1.1pt,
##                  minimum size=10mm},
##   data/.style={rectangle, rounded corners=2pt, draw=seriabu,
##                fill=seriabu!20, minimum width=11mm, minimum height=7mm},
##   panah/.style={-{Stealth[length=2.2mm]}, line width=0.9pt}]
##   % Frekuentis
##   \node[font=\bfseries\small, seritoska] at (1.6, 2.1) {(a) Frekuentis};
##   \node[simpul, fill=seritoska!15] (t) at (1.6, 1.0) {$\theta$};
##   \node[font=\scriptsize, seriabu, anchor=west] at (2.2, 1.0) {tetap};
##   \foreach \x/\i in {0/1, 1.6/2, 3.2/3} {
##     \node[data] (y\i) at (\x, -1.3) {$y^{(\i)}$};
##     \draw[panah, seritoska] (t) -- (y\i);
##   }
##   \node[font=\scriptsize, seriabu, align=center] at (1.6, -2.25)
##     {banyak sampel yang mungkin};
##   % Bayesian
##   \node[font=\bfseries\small, seribata] at (7.4, 2.1) {(b) Bayesian};
##   \begin{scope}[shift={(6.0, 0.55)}]
##     \fill[seribata!20] (0, 0) -- plot[domain=0:2.8, samples=60]
##       (\x, {1.1*exp(-((\x-1.3)^2)/0.25)}) -- (2.8, 0) -- cycle;
##     \draw[seribata, line width=1.1pt] plot[domain=0:2.8, samples=60]
##       (\x, {1.1*exp(-((\x-1.3)^2)/0.25)});
##     \draw[seriabu] (0, 0) -- (2.8, 0);
##     \node[font=\scriptsize, seriabu, anchor=west] at (2.0, 0.9) {$p(\theta \mid y)$};
##   \end{scope}
##   \node[data] (yb) at (7.4, -1.3) {$y$};
##   \node[font=\scriptsize, seriabu, align=center] at (7.4, -2.25)
##     {satu data teramati};
##   \draw[panah, seribata, dashed] (yb) -- (7.3, 0.5);
## \end{tikzpicture}

## \begin{tikzpicture}[font=\scriptsize,
##   titik/.style={circle, fill=seritoska, inner sep=1.4pt},
##   label/.style={align=center, text width=17mm, inner sep=1pt}]
##   % segmen 1: 1750--1830, skala 0,04 cm per tahun
##   \draw[seriabu, line width=1pt] (0, 0) -- (3.3, 0);
##   \draw[seriabu, line width=1pt] (3.5, 0) -- (12.6, 0);
##   \draw[seriabu] (3.25, -0.12) -- (3.35, 0.12);
##   \draw[seriabu] (3.45, -0.12) -- (3.55, 0.12);
##   % segmen 2: 1930--2020, skala 0,1 cm per tahun mulai x = 3,6
##   \foreach \x in {0, 2, 3.6, 5.6, 7.6, 9.6, 11.6} {
##     \draw[seriabu] (\x, -0.08) -- (\x, 0.08);
##   }
##   \foreach \x/\y/\teks in {
##       0.52/1.0/{1763\\Esai Bayes,\\disunting Price},
##       0.96/-1.25/{1774\\Memoar\\Laplace},
##       2.8/1.0/{1820\\\emph{Théorie\\analytique}},
##       3.9/-1.25/{1933\\Aksioma\\Kolmogorov},
##       5.5/1.0/{1949--1953\\Metropolis,\\Ulam},
##       6.0/-1.25/{1954\\Savage},
##       6.7/1.85/{1961\\Jeffreys,\\edisi ketiga},
##       7.0/-2.15/{1965\\Lindley;\\Good},
##       7.6/1.0/{1970\\Hastings},
##       8.0/-1.25/{1974\\de Finetti},
##       9.0/1.85/{1984\\Geman \&\\Geman},
##       9.6/-1.25/{1990\\Gelfand \&\\Smith},
##       11.9/1.0/{2013\\Gelman dkk.\\memakai Stan}} {
##     \pgfmathsetmacro{\ujung}{\y > 0 ? \y - 0.45 : \y + 0.45}
##     \node[titik] at (\x, 0) {};
##     \draw[seriabu!70] (\x, 0) -- (\x, \ujung);
##     \node[label, text=seritoska] at (\x, \y) {\teks};
##   }
## \end{tikzpicture}

## -----------------------------------------------------------------------------
#| label: tbl-tokoh
#| tbl-cap: "Beberapa tokoh perkembangan metode Bayesian dan bab yang membahas gagasan mereka"
#| echo: false
tokoh <- data.frame(
  tokoh = c("Jacob Bernoulli", "Thomas Bayes", "Richard Price",
            "Pierre Simon Laplace", "Andrey N. Kolmogorov",
            "Harold Jeffreys", "Bruno de Finetti",
            "I. J. Good dan D. V. Lindley",
            "Metropolis, Ulam, dan Hastings", "Gelfand dan Smith"),
  kontribusi = c(
    "Hukum lemah bilangan besar",
    "Esai 1763: membalik pernyataan peluang; prior seragam",
    "Menyunting dan mengirimkan esai Bayes ke Royal Society",
    "Probabilitas invers 1774; bentuk umum aturan Bayes",
    "Aksioma teori peluang",
    paste("Pandangan induktif; prior yang tidak berubah",
          "bila parameter ditulis ulang"),
    "Keterpertukaran",
    "Buku pengantar awal (Lindley); model hierarkis (Good)",
    "Simulasi rantai Markov",
    "Metode Gibbs untuk inferensi Bayesian"),
  bab = c("Bab 2", "Bab 3 dan 4", "Bab 3", "Bab 3, 4, dan 10", "Bab 2",
          "Bab 7", "Bab 14", "Bab 14", "Bab 11 dan Buku 2", "Buku 2"))
knitr::kable(tokoh, col.names = c("Tokoh", "Kontribusi utama",
                                  "Dibahas di"))


## -----------------------------------------------------------------------------
#| label: cakupan
n_ulang <- 10000
y_ulang <- rbinom(n_ulang, size = n_survei, prob = tpt)
interval <- t(sapply(y_ulang, function(y) {
  prop.test(y, n_survei, correct = FALSE)$conf.int
}))
mencakup <- interval[, 1] <= tpt & tpt <= interval[, 2]
mean(mencakup)


## -----------------------------------------------------------------------------
#| label: data-fig-cakupan
#| include: false
arrow::write_parquet(
  data.frame(survei = 1:50, bawah = interval[1:50, 1],
             atas = interval[1:50, 2], mencakup = mencakup[1:50],
             tpt = tpt),
  "data-gambar/bab01-cakupan.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR
## from gaya_gambar import TOSKA, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab01-cakupan.parquet")
## fig, ax = plt.subplots(figsize=(LEBAR, 4.2))
## for _, r in d.iterrows():
##     warna = TOSKA if r["mencakup"] else BATA
##     _ = ax.plot([r["bawah"], r["atas"]], [r["survei"]] * 2,
##                 color=warna, linewidth=1.6)
## _ = ax.axvline(d["tpt"].iloc[0], color=ABU, linestyle="--", linewidth=1)
## ax.set_xlabel("Tingkat pengangguran")
## ax.set_ylabel("Survei ke-")
## koma_desimal(ax, "x")
## tampil(fig, "bab01-cakupan")

## -----------------------------------------------------------------------------
#| label: dua-interval
y_obs <- 14
ik <- prop.test(y_obs, n_survei, correct = FALSE)$conf.int
ikr <- qbeta(c(0.025, 0.975), 1 + y_obs, 1 + n_survei - y_obs)
rbind(kepercayaan = ik[1:2], kredibel = ikr)


## -----------------------------------------------------------------------------
#| label: selisih-dua-interval
#| include: false
selisih_200 <- max(abs(ikr - ik[1:2]))
stopifnot(selang(ik) == selang(ikr))


## -----------------------------------------------------------------------------
#| label: sampel-kecil
n_kec <- 15
y_kec <- 0
ik_kec <- prop.test(y_kec, n_kec, correct = FALSE)$conf.int
a0 <- 100 * tpt
b0 <- 100 * (1 - tpt)
post_kec <- c(a0 + y_kec, b0 + n_kec - y_kec)
ikr_kec <- qbeta(c(0.025, 0.975), post_kec[1], post_kec[2])
rerata_kec <- post_kec[1] / sum(post_kec)
list(estimasi_langsung = y_kec / n_kec, kepercayaan = ik_kec[1:2],
     rerata_posterior = rerata_kec, kredibel = ikr_kec)


## -----------------------------------------------------------------------------
#| label: data-fig-penyusutan
#| include: false
arrow::write_parquet(
  data.frame(
    nama = c("Estimasi langsung", "Rata-rata posterior",
             "TPT nasional"),
    nilai = c(y_kec / n_kec, rerata_kec, tpt),
    bobot_prior = (a0 + b0) / (a0 + b0 + n_kec)),
  "data-gambar/bab01-penyusutan.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, LEBAR
## from gaya_gambar import TOSKA, SAWO, BATA, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab01-penyusutan.parquet")
## v = dict(zip(d["nama"], d["nilai"]))
## fig, ax = plt.subplots(figsize=(LEBAR, 2.6))
## warna = {"Estimasi langsung": SAWO, "Rata-rata posterior": TOSKA,
##          "TPT nasional": ABU}
## urut = ["Estimasi langsung", "Rata-rata posterior", "TPT nasional"]
## for i, n in enumerate(urut):
##     _ = ax.barh(i, v[n], color=warna[n], height=0.55)
##     _ = ax.text(v[n] + 0.0008, i, str(round(100 * v[n], 2)).replace(".", ",")
##                 + "%", va="center", fontsize=8.5)
## _ = ax.annotate("", xy=(v["Rata-rata posterior"], 0.5),
##                 xytext=(v["Estimasi langsung"], 0.5),
##                 arrowprops=dict(arrowstyle="-|>", color=BATA, lw=1.4))
## _ = ax.axvline(v["TPT nasional"], color=ABU, linestyle="--", linewidth=1)
## ax.set_yticks(range(3))
## ax.set_yticklabels(urut)
## ax.invert_yaxis()
## ax.set_xlim(0, 0.062)
## ax.set_xlabel("Tingkat pengangguran")
## koma_desimal(ax, "x")
## tampil(fig, "bab01-penyusutan")

## -----------------------------------------------------------------------------
#| label: sampel-besar
n_besar <- 20000
y_besar <- 1400
ik_besar <- prop.test(y_besar, n_besar, correct = FALSE)$conf.int
ikr_besar <- qbeta(c(0.025, 0.975), a0 + y_besar,
                   b0 + n_besar - y_besar)
rbind(kepercayaan = ik_besar[1:2], kredibel = ikr_besar)


## -----------------------------------------------------------------------------
#| label: data-fig-interval-tiga
#| include: false
keadaan <- paste0("$n$ = ", angka(c(n_survei, n_kec, n_besar), 0),
                  c(", prior seragam", rep(", prior berbobot 100", 2)))
titik_kredibel <- c((1 + y_obs) / (2 + n_survei), rerata_kec,
                    (a0 + y_besar) / (a0 + b0 + n_besar))
arrow::write_parquet(
  data.frame(
    keadaan = rep(keadaan, each = 2),
    jenis = rep(c("Interval kepercayaan", "Interval kredibel"), 3),
    bawah = c(ik[1], ikr[1], ik_kec[1], ikr_kec[1],
              ik_besar[1], ikr_besar[1]),
    atas = c(ik[2], ikr[2], ik_kec[2], ikr_kec[2],
             ik_besar[2], ikr_besar[2]),
    titik = c(y_obs / n_survei, titik_kredibel[1], y_kec / n_kec,
              titik_kredibel[2], y_besar / n_besar, titik_kredibel[3]),
    tpt = tpt),
  "data-gambar/bab01-interval-tiga.parquet")


## import sys
## sys.path[:0] = ["../_bersama", "."]
## import pandas as pd
## import matplotlib.pyplot as plt
## from gaya_gambar import gaya, tampil, koma_desimal, label_panel, LEBAR
## from gaya_gambar import TOSKA, SAWO, ABU
## 
## gaya()
## d = pd.read_parquet("data-gambar/bab01-interval-tiga.parquet")
## warna = {"Interval kepercayaan": SAWO, "Interval kredibel": TOSKA}
## fig, sumbu = plt.subplots(3, 1, figsize=(LEBAR, 4.4))
## for ax, (nama, k) in zip(sumbu, d.groupby("keadaan", sort=False)):
##     for i, (_, r) in enumerate(k.iterrows()):
##         _ = ax.plot([r["bawah"], r["atas"]], [1 - i, 1 - i],
##                     color=warna[r["jenis"]], linewidth=3)
##         _ = ax.plot(r["titik"], 1 - i, "o", color=warna[r["jenis"]],
##                     markeredgecolor="white")
##     _ = ax.axvline(k["tpt"].iloc[0], color=ABU, linestyle="--",
##                    linewidth=1)
##     ax.set_yticks([1, 0])
##     ax.set_yticklabels(["Kepercayaan", "Kredibel"])
##     ax.set_ylim(-0.6, 1.6)
##     ax.set_title(nama, loc="left", fontsize=9.5)
##     koma_desimal(ax, "x")
## sumbu[-1].set_xlabel("Tingkat pengangguran")
## label_panel(sumbu, x=-0.2)
## tampil(fig, "bab01-interval-tiga")
