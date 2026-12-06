"""Kode gambar bab01 (Python: matplotlib dan seaborn).

Jalankan setelah bab01.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-cakupan ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR
from gaya_gambar import TOSKA, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab01-cakupan.parquet")
fig, ax = plt.subplots(figsize=(LEBAR, 4.2))
for _, r in d.iterrows():
    warna = TOSKA if r["mencakup"] else BATA
    _ = ax.plot([r["bawah"], r["atas"]], [r["survei"]] * 2,
                color=warna, linewidth=1.6)
_ = ax.axvline(d["tpt"].iloc[0], color=ABU, linestyle="--", linewidth=1)
ax.set_xlabel("Tingkat pengangguran")
ax.set_ylabel("Survei ke-")
koma_desimal(ax, "x")
tampil(fig, "bab01-cakupan")

# ---- fig-penyusutan-01 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR
from gaya_gambar import TOSKA, SAWO, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab01-penyusutan.parquet")
v = dict(zip(d["nama"], d["nilai"]))
fig, ax = plt.subplots(figsize=(LEBAR, 2.6))
warna = {"Estimasi langsung": SAWO, "Rata-rata posterior": TOSKA,
         "TPT nasional": ABU}
urut = ["Estimasi langsung", "Rata-rata posterior", "TPT nasional"]
for i, n in enumerate(urut):
    _ = ax.barh(i, v[n], color=warna[n], height=0.55)
    _ = ax.text(v[n] + 0.0008, i, str(round(100 * v[n], 2)).replace(".", ",")
                + "%", va="center", fontsize=8.5)
_ = ax.annotate("", xy=(v["Rata-rata posterior"], 0.5),
                xytext=(v["Estimasi langsung"], 0.5),
                arrowprops=dict(arrowstyle="-|>", color=BATA, lw=1.4))
_ = ax.axvline(v["TPT nasional"], color=ABU, linestyle="--", linewidth=1)
ax.set_yticks(range(3))
ax.set_yticklabels(urut)
ax.invert_yaxis()
ax.set_xlim(0, 0.062)
ax.set_xlabel("Tingkat pengangguran")
koma_desimal(ax, "x")
tampil(fig, "bab01-penyusutan")

# ---- fig-interval-tiga-01 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, label_panel, LEBAR
from gaya_gambar import TOSKA, SAWO, ABU

gaya()
d = pd.read_parquet("data-gambar/bab01-interval-tiga.parquet")
warna = {"Interval kepercayaan": SAWO, "Interval kredibel": TOSKA}
fig, sumbu = plt.subplots(3, 1, figsize=(LEBAR, 4.4))
for ax, (nama, k) in zip(sumbu, d.groupby("keadaan", sort=False)):
    for i, (_, r) in enumerate(k.iterrows()):
        _ = ax.plot([r["bawah"], r["atas"]], [1 - i, 1 - i],
                    color=warna[r["jenis"]], linewidth=3)
        _ = ax.plot(r["titik"], 1 - i, "o", color=warna[r["jenis"]],
                    markeredgecolor="white")
    _ = ax.axvline(k["tpt"].iloc[0], color=ABU, linestyle="--",
                   linewidth=1)
    ax.set_yticks([1, 0])
    ax.set_yticklabels(["Kepercayaan", "Kredibel"])
    ax.set_ylim(-0.6, 1.6)
    ax.set_title(nama, loc="left", fontsize=9.5)
    koma_desimal(ax, "x")
sumbu[-1].set_xlabel("Tingkat pengangguran")
label_panel(sumbu, x=-0.2)
tampil(fig, "bab01-interval-tiga")
