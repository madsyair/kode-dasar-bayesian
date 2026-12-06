# Kode *Dasar-Dasar Statistika Bayesian*

Kode R, Python, dan TikZ untuk buku *Dasar-Dasar Statistika Bayesian* (Buku 1 seri Statistika Bayesian),
karya Achmad Syahrul Choir dan Nur Iriawan.

Semua berkas diekstrak otomatis dari naskah buku dan diuji berjalan mandiri sebelum buku dirender.
Perbaikan dilakukan di naskah, lalu kode di sini diperbarui; jangan menyunting berkas di sini secara langsung.

## Isi per bab

| Berkas | Isi | Cara menjalankan |
| --- | --- | --- |
| `bab01.R` | Semua kode R bab 1 (survei tiruan, taruhan tak koheren, simulasi cakupan interval, sampel kecil dan besar) | `Rscript bab01.R` |
| `bab01_gambar.py` | Kode Python untuk grafik cakupan interval bab 1 | `python3 bab01_gambar.py` (setelah `bab01.R`) |
| `bab01_fig-dua-pandangan.tex` | Diagram TikZ cara pandang frekuentis dan Bayesian | `pdflatex bab01_fig-dua-pandangan.tex` |
| `bab02.R` | Semua kode R bab 2, termasuk kode yang menulis data gambar | `Rscript bab02.R` |
| `bab02_gambar.py` | Kode Python (matplotlib, seaborn) untuk grafik bab 2 | `python3 bab02_gambar.py` (setelah `bab02.R`) |
| `bab02_fig-pohon.tex` | Diagram TikZ pohon peluang total | `pdflatex bab02_fig-pohon.tex` |
| `gaya_gambar.py` | Gaya gambar bersama seri (palet, huruf, desimal koma) | diimpor oleh skrip gambar |
| `bab03.R` | Semua kode R bab 3 (peluang dasar kemiskinan, empat komponen teorema Bayes, hemofilia, kotak Bayes nilai terbatas, pembaruan berurutan, statistik cukup, prinsip likelihood) | `Rscript bab03.R` |
| `bab03_gambar.py` | Kode Python untuk grafik bab 3 | `python3 bab03_gambar.py` (setelah `bab03.R`) |
| `bab03_fig-arah.tex` | Diagram TikZ arah penalaran teorema Bayes | `pdflatex bab03_fig-arah.tex` |
| `bab04.R` | Semua kode R bab 4 (beta–binomial, Laplace, uji kepekaan, CPS 1985) | `Rscript bab04.R` |
| `bab04_gambar.py` | Kode Python untuk grafik bab 4 | `python3 bab04_gambar.py` (setelah `bab04.R`) |
| `bab04_fig-dag-bb.tex` | DAG TikZ model beta–binomial | `pdflatex bab04_fig-dag-bb.tex` |
| `bab05.R` | Semua kode R bab 5 (contoh asma, simulasi 40 kecamatan, pemeriksaan prediktif binomial negatif, klaim asuransi MASS) | `Rscript bab05.R` |
| `bab05_gambar.py` | Kode Python untuk grafik bab 5 | `python3 bab05_gambar.py` (setelah `bab05.R`) |
| `bab05_fig-dag-pg.tex` | DAG TikZ model Poisson–gamma banyak kecamatan | `pdflatex bab05_fig-dag-pg.tex` |
| `bab06.R` | Semua kode R bab 6 (posterior normal, pengeluaran per kapita kabupaten, data morley) | `Rscript bab06.R` |
| `bab06_gambar.py` | Kode Python untuk grafik bab 6 | `python3 bab06_gambar.py` (setelah `bab06.R`) |
| `bab06_fig-dag-normal.tex` | DAG TikZ model normal dengan ragam diketahui | `pdflatex bab06_fig-dag-normal.tex` |
| `bab07.R` | Semua kode R bab 7 (penyamaan momen, elisitasi pakar, prior lemah informatif, prior tak wajar, Jeffreys, prior bernilai nol, data semu, pola konjugasi, prior campuran dan logit, contoh utama lima prior) | `Rscript bab07.R` |
| `bab07_gambar.py` | Kode Python untuk grafik bab 7 | `python3 bab07_gambar.py` (setelah `bab07.R`) |
| `bab07_fig-spektrum-prior.tex` | Diagram TikZ spektrum informasi prior | `pdflatex bab07_fig-spektrum-prior.tex` |
| `bab08.R` | Semua kode R bab 8 (prior dari data yang sama dan cakupan tepat, model gabungan dan *pseudo-prior*, konflik prior dan data, kepekaan TPT kabupaten terhadap prior) | `Rscript bab08.R` |
| `bab08_gambar.py` | Kode Python untuk grafik bab 8 | `python3 bab08_gambar.py` (setelah `bab08.R`) |
| `bab09.R` | Semua kode R bab 9 (ringkasan titik, fungsi kerugian, interval sentral dan HPD, simulasi, contoh kemiskinan kecamatan, asimtotik) | `Rscript bab09.R` |
| `bab09_gambar.py` | Kode Python untuk grafik bab 9 | `python3 bab09_gambar.py` (setelah `bab09.R`) |
| `bab10.R` | Semua kode R bab 10 (prediktif prior dan posterior, beta–binomial, ramalan penganggur kabupaten, cek prediktif posterior) | `Rscript bab10.R` |
| `bab10_gambar.py` | Kode Python untuk grafik bab 10 | `python3 bab10_gambar.py` (setelah `bab10.R`) |
| `bab10_fig-dua-tahap.tex` | Diagram TikZ simulasi dua tahap | `pdflatex bab10_fig-dua-tahap.tex` |
| `bab11.R` | Semua kode R bab 11 (aproksimasi grid satu dan dua dimensi, galat Monte Carlo, penarikan sampel penolakan) | `Rscript bab11.R` |
| `bab11_gambar.py` | Kode Python untuk grafik bab 11 | `python3 bab11_gambar.py` (setelah `bab11.R`) |
| `bab12.R` | Semua kode R bab 12 (posterior normal dua parameter, campuran normal menjadi distribusi t, data Newcomb, cek nilai terkecil, prior konjugat normal–inverse-χ² untuk upah konstruksi) | `Rscript bab12.R` |
| `bab12_gambar.py` | Kode Python untuk grafik bab 12 | `python3 bab12_gambar.py` (setelah `bab12.R`) |
| `bab12_fig-dag-normal-dua.tex` | Diagram TikZ model normal dua parameter | `pdflatex bab12_fig-dag-normal-dua.tex` |
| `bab13.R` | Semua kode R bab 13 (sampel Dirichlet, jajak pendapat 1988, TPT dan TPAK kabupaten, selisih dua proporsi dan dua rata-rata) | `Rscript bab13.R` |
| `bab13_gambar.py` | Kode Python untuk grafik bab 13 | `python3 bab13_gambar.py` (setelah `bab13.R`) |
| `bab13_fig-dag-multinomial.tex`, `bab13_fig-dag-dua-kelompok.tex` | Diagram TikZ model multinomial–Dirichlet dan model dua proporsi | `pdflatex <nama berkas>` |
| `bab14.R` | Semua kode R bab 14 (guci tanpa pengembalian, model normal hierarkis dengan grid, delapan sekolah, pengeluaran susu area kecil, Michelson hierarkis) | `Rscript bab14.R` |
| `bab14_gambar.py` | Kode Python untuk grafik bab 14 | `python3 bab14_gambar.py` (setelah `bab14.R`) |
| `bab14_fig-dag-hierarkis.tex` | Diagram TikZ model normal hierarkis | `pdflatex bab14_fig-dag-hierarkis.tex` |
| `bab15.R` | Semua kode R bab 15 (faktor Bayes hemofilia dan TPT, kepekaan likelihood marginal, rasio Savage–Dickey, aturan HDI+ROPE) | `Rscript bab15.R` |
| `bab15_gambar.py` | Kode Python untuk grafik bab 15 | `python3 bab15_gambar.py` (setelah `bab15.R`) |
| `index.R` | Kode kecil pada prakata (versi perangkat lunak) | `Rscript index.R` |

Urutan untuk satu bab: jalankan skrip R lebih dahulu karena skrip itu menulis
berkas `data-gambar/*.parquet`. Skrip Python hanya membaca berkas tersebut dan
menyimpan gambar ke folder `gambar/` dalam format PDF dan PNG.

## Lingkungan yang dipakai untuk menguji

- Buku 1: R 4.6.1, knitr 1.52, rmarkdown 2.32, AER 1.2.17, arrow 25.0.1
- Python 3.13, matplotlib 3.11.2, seaborn 0.13.2, pandas 3.0.5, pyarrow 26.0.0
- Quarto 1.10.19, XeTeX (TeX Live 2023)

Paket R dapat dipasang dengan

```r
install.packages(c("AER", "arrow", "bayestestR", "knitr", "MASS", "rmarkdown", "sae"))
```

dan pustaka Python dengan

```bash
pip install matplotlib seaborn pandas pyarrow
```

## Lisensi

Lisensi kode belum ditetapkan. Hak cipta © 2026 Achmad Syahrul Choir dan Nur Iriawan.
