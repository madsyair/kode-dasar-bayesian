"""Kode gambar bab08 (Python: matplotlib dan seaborn).

Jalankan setelah bab08.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-dua-kali ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, label_panel
from gaya_gambar import TOSKA, SAWO, BATA, ABU, PALET, LEBAR, TINGGI

gaya()
d = pd.read_parquet("data-gambar/bab08-dua-kali.parquet")
c = pd.read_parquet("data-gambar/bab08-cakupan.parquet")
warna = {"Datar": ABU, "Data sama": BATA, "Tahun lalu": TOSKA,
         "Survei kembar": PALET[4]}
fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(LEBAR, TINGGI))
for label, g in d.groupby("prior", sort=False):
    ax1.plot(100 * g["theta"], g["densitas"], color=warna[label],
             linewidth=1.6, label=label)
ax1.set_xlabel("TPT (%)")
ax1.set_ylabel("Densitas posterior")
ax1.set_ylim(0, 1.3 * d["densitas"].max())
ax1.legend(fontsize=7, loc="upper right", title="Prior",
           title_fontsize=7)
ax2.bar(range(len(c)), c["cakupan"], color=[warna[p] for p in c["prior"]])
ax2.axhline(0.95, color=SAWO, linestyle="--", linewidth=1.2)
ax2.set_xticks(range(len(c)))
ax2.set_xticklabels(c["prior"].str.replace(" ", "\n"), fontsize=8)
ax2.set_ylim(0, 1)
ax2.set_ylabel("Cakupan")
koma_desimal(ax1, "x")
koma_desimal(ax2, "y")
label_panel((ax1, ax2))
tampil(fig, "bab08-dua-kali")

# ---- fig-prediktif-prior-08 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab08-prediktif-prior.parquet")
yb, yk, n = (int(d[k][0]) for k in ("biasa", "konflik", "n"))
fig, ax = plt.subplots()
warna = [TOSKA if x else ABU for x in d["dalam"]]
_ = ax.bar(d["y"], d["peluang"], color=warna, width=0.8)
_ = ax.axvline(yb, color=BATA, linestyle="--", linewidth=1.4)
_ = ax.axvline(yk, color=BATA, linewidth=1.8)
ax.text(yb + 0.5, d["peluang"].max(), f"{yb} (tanpa konflik)",
        color=BATA, fontsize=8, va="top")
ax.text(yk - 0.5, 0.6 * d["peluang"].max(), f"{yk} (konflik)",
        color=BATA, fontsize=8, ha="right", va="top")
ax.set_xlabel(f"Banyaknya penganggur dari {n} responden")
ax.set_ylabel("Peluang prediktif prior")
koma_desimal(ax, "y")
tampil(fig, "bab08-prediktif-prior")

# ---- fig-konflik-prior ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, label_panel
from gaya_gambar import TOSKA, SAWO, BATA, ABU, LEBAR, TINGGI

gaya()
d = pd.read_parquet("data-gambar/bab08-konflik.parquet")
garis = {"Prior tahun lalu": (ABU, ":"),
         "Data saja (prior datar)": (BATA, "-."),
         "Posterior, prior beta": (SAWO, "--"),
         "Posterior, prior campuran": (TOSKA, "-")}
fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, TINGGI))
for ax, kasus in zip(sumbu, ["biasa", "konflik"]):
    k = d[d["kasus"] == kasus]
    for nama, (warna, jenis) in garis.items():
        g = k[k["kurva"] == nama]
        _ = ax.plot(100 * g["theta"], g["densitas"], color=warna,
                    linestyle=jenis, linewidth=1.6, label=nama)
    ax.set_xlabel("TPT (%)")
    koma_desimal(ax, "x")
sumbu[0].set_ylabel("Densitas")
# ruang di atas kurva panel (a) agar legenda tidak menutupi kurva
sumbu[0].set_ylim(0, 1.8 * d[d["kasus"] == "biasa"]["densitas"].max())
sumbu[0].legend(fontsize=7, loc="upper right")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab08-konflik")

# ---- fig-kepekaan-prior ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, PALET, ABU

gaya()
d = pd.read_parquet("data-gambar/bab08-kepekaan.parquet")
fig, ax = plt.subplots()
# garis utuh: prior noninformatif; garis putus-putus: prior informatif
jenis = {"Seragam": "-", "Jeffreys": "-"}
for warna, (nama, k) in zip(PALET, d.groupby("prior", sort=False)):
    _ = ax.plot(k["n"], 100 * k["rerata"], color=warna, linewidth=1.8,
                linestyle=jenis.get(nama, "--"), label=nama)
_ = ax.axhline(100 * d["tpt_nasional"].iloc[0], color=ABU, linestyle=":",
               linewidth=1)
ax.set_xscale("log")
ax.set_xlabel("Ukuran sampel $n$ (skala logaritma)")
ax.set_ylabel("Rata-rata posterior TPT (%)")
koma_desimal(ax, "y")
ax.legend(fontsize=8)
tampil(fig, "bab08-kepekaan-prior")
