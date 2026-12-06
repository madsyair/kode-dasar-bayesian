"""Kode gambar bab10 (Python: matplotlib dan seaborn).

Jalankan setelah bab10.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-prediktif-prior ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, ABU

gaya()
d = pd.read_parquet("data-gambar/bab10-prediktif-prior.parquet")
fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, 2.6))
for ax, (nama, warna) in zip(sumbu, [("Prior seragam Beta(1, 1)", SAWO),
                                     ("Prior TPT Beta(4,85; 95,15)", TOSKA)]):
    k = d[d["prior"] == nama]
    k = k[k["y"] <= 60] if "TPT" in nama else k
    _ = ax.bar(k["y"], k["peluang"], width=1.0, color=warna,
               linewidth=0)
    _ = ax.axvline(d["y_amatan"].iloc[0], color=ABU, linestyle="--",
                   linewidth=1)
    ax.set_title(nama, fontsize=9)
    ax.set_xlabel("Jumlah penganggur")
    koma_desimal(ax, "y")
sumbu[0].set_ylabel("Peluang prediktif")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab10-prediktif-prior")

# ---- fig-prediksi ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab10-prediksi.parquet")
d = d[d["k"] <= 50]
b = d[d["jenis"] == "Prediktif posterior"]
t = d[d["jenis"] == "Ramalan titik"]
fig, ax = plt.subplots()
_ = ax.bar(b["k"], b["peluang"], width=1.0, color=TOSKA, alpha=0.7,
           linewidth=0,
           label="Prediktif posterior")
_ = ax.plot(t["k"], t["peluang"], color=BATA, linewidth=1.8,
            label="Ramalan titik")
ax.set_xlabel("Jumlah penganggur dalam survei berikutnya")
ax.set_ylabel("Peluang")
koma_desimal(ax, "y")
ax.legend()
tampil(fig, "bab10-prediksi")

# ---- fig-sd-m-10 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.ticker import FuncFormatter
from gaya_gambar import gaya, tampil, LEBAR, TOSKA, SAWO, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab10-sd-m.parquet")
fig, ax = plt.subplots(figsize=(LEBAR, 2.9))
for nama, warna, gaya_garis, lw in [
        ("Variasi penarikan sampel (ramalan titik)", BATA, "-", 1.6),
        ("Ketidakpastian parameter", SAWO, "--", 1.8),
        ("Prediktif posterior", TOSKA, "-", 2.2)]:
    k = d[d["sumber"] == nama]
    _ = ax.plot(k["m"], k["sd"], color=warna, linestyle=gaya_garis,
                linewidth=lw,
                label=nama.replace("penarikan sampel", "sampel"))
for m in (d["m_survei"].iloc[0], d["m_kab"].iloc[0]):
    _ = ax.axvline(m, color=ABU, linestyle=":", linewidth=1)


def angka_id(v, _=None):
    teks = f"{v:,.10g}".replace(",", "_")
    return teks.replace(".", ",").replace("_", ".")


ax.set_xscale("log")
ax.set_yscale("log")
ax.set_xlim(1, 1e6)
ax.set_ylim(0.1, 3e4)
ax.xaxis.set_major_formatter(FuncFormatter(angka_id))
ax.yaxis.set_major_formatter(FuncFormatter(angka_id))
for m, rata in zip(d[["m_survei", "m_kab"]].iloc[0], ["left", "right"]):
    ax.text(m * (1.15 if rata == "left" else 0.87), 0.14, angka_id(m),
            color=ABU, fontsize=8, ha=rata, va="center")
ax.set_xlabel("Banyaknya pengamatan baru, $m$ (orang)")
ax.set_ylabel("Simpangan baku (orang)")
ax.legend(loc="upper left", fontsize=8, frameon=False)
tampil(fig, "bab10-sd-m")

# ---- fig-pergantian ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab10-pergantian.parquet")
hitung = d["T_rep"].value_counts().sort_index()
fig, ax = plt.subplots()
_ = ax.bar(hitung.index, hitung.values / len(d), width=0.8, color=TOSKA)
ax.set_xticks(range(0, int(hitung.index.max()) + 1, 2))
_ = ax.axvline(d["T_amatan"].iloc[0], color=BATA, linewidth=2)
ax.set_xlabel("Banyaknya pergantian pada data replikasi")
ax.set_ylabel("Proporsi replikasi")
koma_desimal(ax, "y")
tampil(fig, "bab10-pergantian")

# ---- fig-cek-temuan-10 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab10-cek-temuan.parquet")
fig, ax = plt.subplots(figsize=(5.2, 2.6))
_ = ax.hist(d["ragam_rep"], bins=50, density=True, color=TOSKA,
            alpha=0.7, linewidth=0)
_ = ax.axvline(d["ragam_amatan"].iloc[0], color=BATA, linewidth=2)
ax.set_xlabel("Ragam sampel banyaknya penemuan per tahun")
ax.set_ylabel("Densitas")
koma_desimal(ax)
tampil(fig, "bab10-cek-temuan")
