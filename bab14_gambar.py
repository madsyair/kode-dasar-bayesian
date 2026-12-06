"""Kode gambar bab14 (Python: matplotlib dan seaborn).

Jalankan setelah bab14.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-sekolah ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, PALET, LEBAR
from gaya_gambar import label_panel

gaya()
t = pd.read_parquet("data-gambar/bab14-sekolah-tau.parquet")
rb = pd.read_parquet("data-gambar/bab14-sekolah-rata.parquet")
fig, (a1, a2) = plt.subplots(1, 2, figsize=(LEBAR, 2.8))
t = t[t["tau"] <= 30]
_ = a1.plot(t["tau"], t["densitas"], color=TOSKA, linewidth=2)
a1.set_xlabel(r"$\tau$")
a1.set_ylabel(r"$p(\tau \mid y)$")
warna8 = PALET + ["#7A6C9E", "#C1666B"]
akhir = rb[rb["tau"] == rb["tau"].max()].sort_values("rata")
posisi, batas = {}, -1e9
for _, b in akhir.iterrows():
    batas = max(b["rata"], batas + 1.6)
    posisi[b["sekolah"]] = batas
for w, (nama, k) in zip(warna8, rb.groupby("sekolah")):
    _ = a2.plot(k["tau"], k["rata"], color=w, linewidth=1.3)
    _ = a2.text(30.8, posisi[nama], nama, fontsize=7, va="center",
                color=w)
a2.set_xlabel(r"$\tau$")
a2.set_ylabel(r"$E[\theta_j \mid \tau, y]$")
for a in (a1, a2):
    koma_desimal(a)
label_panel((a1, a2))
fig.tight_layout()
tampil(fig, "bab14-sekolah")

# ---- fig-pooling-14 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab14-pooling.parquet")
urutan = sorted(d["sekolah"].unique(), reverse=True)
posisi = {s: i for i, s in enumerate(urutan)}
fig, ax = plt.subplots(figsize=(5.2, 3.4))
for cara, warna, geser, tanda in [("No pooling", SAWO, 0.22, "s"),
                                  ("Partial pooling", TOSKA, 0, "o"),
                                  ("Complete pooling", BATA, -0.22, "D")]:
    k = d[d["cara"] == cara]
    y = [posisi[s] + geser for s in k["sekolah"]]
    _ = ax.hlines(y, k["bawah"], k["atas"], color=warna, linewidth=1.4)
    _ = ax.plot(k["tengah"], y, tanda, color=warna, markersize=4,
                linestyle="none", label=cara)
ax.set_yticks(range(len(urutan)))
ax.set_yticklabels(urutan)
ax.set_xlabel("Efek bimbingan pada skor SAT-V")
ax.set_ylabel("Sekolah")
ax.grid(axis="y", visible=False)
koma_desimal(ax, "x")
ax.legend(fontsize=7, loc="lower right")
tampil(fig, "bab14-pooling")

# ---- fig-susu ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib import colormaps
from gaya_gambar import gaya, tampil, koma_desimal, ABU

gaya()
d = pd.read_parquet("data-gambar/bab14-susu.parquet")
peta = colormaps["YlGnBu"]
batas = (d["sd"].min(), d["sd"].max())
fig, ax = plt.subplots(figsize=(4.2, 3.4))
for _, b in d.iterrows():
    u = 0.25 + 0.75 * (b["sd"] - batas[0]) / (batas[1] - batas[0])
    _ = ax.plot([0, 1], [b["langsung"], b["hierarkis"]], color=peta(u),
                linewidth=1, marker="o", markersize=3)
_ = ax.axhline(d["mu"].iloc[0], color=ABU, linestyle="--", linewidth=1)
ax.set_xticks([0, 1])
ax.set_xticklabels(["Estimasi langsung", "Posterior hierarkis"])
ax.set_xlim(-0.2, 1.2)
ax.set_ylabel("Rata-rata pengeluaran susu segar")
koma_desimal(ax, "y")
tampil(fig, "bab14-susu")
