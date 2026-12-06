"""Kode gambar bab02 (Python: matplotlib dan seaborn).

Jalankan setelah bab02.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-mosaik-sektor-02 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, TOSKA, SAWO


def koma(x, d=2):
    return f"{x:.{d}f}".replace(".", ",")


gaya()
d = pd.read_parquet("data-gambar/bab02-mosaik-sektor.parquet")
fig, ax = plt.subplots(figsize=(LEBAR, 3.4))
kiri = 0.0
for _, r in d.iterrows():
    w, h = r["porsi"], r["p_serikat"]
    _ = ax.bar(kiri, h, width=w, align="edge", color=TOSKA,
               edgecolor="white", linewidth=1.5)
    _ = ax.bar(kiri, 1 - h, width=w, bottom=h, align="edge", color=SAWO,
               alpha=0.35, edgecolor="white", linewidth=1.5)
    _ = ax.text(kiri + w / 2, h + 0.03,
                f"{koma(h)}\n({koma(r['bagian_serikat'])})",
                ha="center", va="bottom", fontsize=8.5, color=TOSKA)
    tinggi_label = 0.72 if r["sektor"] == "Konstruksi" else 0.95
    _ = ax.text(kiri + w / 2, tinggi_label, r["sektor"], ha="center",
                va="top", fontsize=8.5)
    kiri += w
ax.set_xlim(0, 1)
ax.set_ylim(0, 1)
ax.set_xticks([])
ax.set_ylabel("P(berserikat | sektor)")
ax.grid(False)
koma_desimal(ax, "y")
tampil(fig, "bab02-mosaik-sektor")

# ---- fig-binomial ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO

gaya()
d = pd.read_parquet("data-gambar/bab02-binomial.parquet")
fig, ax = plt.subplots()
ax.bar(d["y"], d["frek_tiruan"], width=0.8, color=SAWO, alpha=0.8,
       label=d["label_tiruan"][0])
ax.plot(d["y"], d["fmp"], "o", color=TOSKA, markersize=4,
        label=d["label_fmp"][0])
ax.set_xlabel("Jumlah penganggur dalam sampel, $y$")
ax.set_ylabel("Peluang")
koma_desimal(ax, "y")
ax.legend()
tampil(fig, "bab02-binomial")

# ---- fig-poisson ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, TOSKA, SAWO

gaya()
d = pd.read_parquet("data-gambar/bab02-poisson.parquet")
fig, ax = plt.subplots()
ax.bar(d["y"], d["amatan"], width=0.8, color=SAWO, alpha=0.8, label="Amatan")
ax.plot(d["y"], d["harapan"], "o-", color=TOSKA, markersize=4,
        linewidth=1, label="Harapan Poisson")
ax.set_xlabel("Jumlah penemuan dalam setahun")
ax.set_ylabel("Banyaknya tahun")
ax.legend()
tampil(fig, "bab02-poisson")

# ---- fig-pencacah-02 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, LEBAR, TOSKA, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab02-pencacah.parquet")
fig, ax = plt.subplots(figsize=(LEBAR, 3.2))
for _, r in d.iterrows():
    i, y = int(r["pencacah"]), int(r["bekerja"])
    _ = ax.barh(i, y, left=0, height=0.7, color=ABU, alpha=0.35)
    _ = ax.barh(i, 1, left=y, height=0.7, color=BATA)
med, rer = d["median"].iloc[0], d["rerata"].iloc[0]
_ = ax.axvline(med + 0.5, color=TOSKA, linestyle="--", linewidth=1)
_ = ax.axvline(rer + 0.5, color=TOSKA, linestyle=":", linewidth=1.4)
_ = ax.text(med + 0.8, 0.0, "median", color=TOSKA, fontsize=8, va="center")
_ = ax.text(rer + 0.8, 0.0, "rata-rata", color=TOSKA, fontsize=8,
            va="center")
ax.set_ylim(-0.7, d["pencacah"].max() + 0.7)
ax.invert_yaxis()
ax.set_yticks([1, 6, 12])
ax.set_ylabel("Pencacah")
ax.set_xlabel("Responden bekerja sebelum penganggur pertama")
tampil(fig, "bab02-pencacah")

# ---- fig-normal-upah ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO

gaya()
u = pd.read_parquet("data-gambar/bab02-upah.parquet")
k = pd.read_parquet("data-gambar/bab02-normal.parquet")
fig, ax = plt.subplots()
sns.histplot(u["log_upah"], stat="density", bins=30, color=SAWO,
             alpha=0.6, edgecolor="white", ax=ax)
ax.plot(k["x"], k["densitas"], color=TOSKA, linewidth=2)
ax.set_xlabel("ln upah per jam")
ax.set_ylabel("Densitas")
koma_desimal(ax)
tampil(fig, "bab02-normal-upah")

# ---- fig-beta-gamma ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, PALET, LEBAR, TINGGI
from gaya_gambar import label_panel

gaya()
b = pd.read_parquet("data-gambar/bab02-beta.parquet")
g = pd.read_parquet("data-gambar/bab02-gamma.parquet")
fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(LEBAR, TINGGI))
for warna, (label, d) in zip(PALET, b.groupby("label", sort=False)):
    ax1.plot(d["theta"], d["densitas"], color=warna, linewidth=1.6,
             label=label)
ax1.set_ylim(0, 6)
ax1.set_xlabel(r"$\theta$")
ax1.set_ylabel("Densitas")
ax1.legend(fontsize=8)
for warna, (label, d) in zip(PALET, g.groupby("label", sort=False)):
    ax2.plot(d["lambda"], d["densitas"], color=warna, linewidth=1.6,
             label=label)
ax2.set_xlabel(r"$\lambda$")
ax2.legend(fontsize=8)
koma_desimal(ax1)
koma_desimal(ax2)
label_panel((ax1, ax2))
tampil(fig, "bab02-beta-gamma")

# ---- fig-lln ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab02-lln.parquet")
fig, ax = plt.subplots()
ax.plot(d["n"], d["rerata"], color=TOSKA, linewidth=1.2)
ax.axhline(d["theta"][0], color=BATA, linestyle="--", linewidth=1.2)
ax.set_xscale("log")
ax.set_xlabel("Banyaknya tiruan (skala logaritma)")
ax.set_ylabel("Rata-rata berjalan")
koma_desimal(ax, "y")
tampil(fig, "bab02-lln")

# ---- fig-judi-02 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import (gaya, tampil, koma_desimal, label_panel,
                         TOSKA, SAWO, BATA, ABU)

gaya()
s = pd.read_parquet("data-gambar/bab02-judi-saldo.parquet")
h = pd.read_parquet("data-gambar/bab02-judi-habis.parquet")
fig, (a, b) = plt.subplots(1, 2, figsize=(5.2, 2.4))
for _, g in s[s["seri"].str.startswith("pemain")].groupby("seri"):
    _ = a.plot(g["n"], g["saldo"], color=ABU, alpha=0.35, linewidth=0.6)
r = s[s["seri"] == "rerata"]
e = s[s["seri"] == "ekspektasi"]
_ = a.plot(r["n"], r["saldo"], color=TOSKA, linewidth=1.8, label="rata-rata")
_ = a.plot(e["n"], e["saldo"], color=BATA, linestyle="--", linewidth=1.6,
           label="ekspektasi")
a.set_xlabel("Putaran")
a.set_ylabel("Saldo (ribu rupiah)")
a.legend(fontsize=7, loc="upper right")
target = s.loc[s["seri"] == "target", "saldo"].iloc[0]
_ = a.annotate(
    "target " + f"{target:,.0f}".replace(",", ".") + "\n(di luar sumbu)",
    xy=(0.04, 1.0), xytext=(0.04, 0.80), xycoords="axes fraction",
    fontsize=6.5, color=SAWO, ha="left", va="top",
    arrowprops=dict(arrowstyle="-|>", color=SAWO, lw=0.9))
koma_desimal(a, "y")
_ = b.plot(h["n"], h["proporsi"], color=TOSKA, linewidth=1.8)
b.set_xlabel("Putaran")
b.set_ylabel("Proporsi modal habis")
b.set_ylim(0, 1)
koma_desimal(b, "y")
label_panel([a, b])
tampil(fig, "bab02-judi")

# ---- fig-gabungan ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO

gaya()
d = pd.read_parquet("data-gambar/bab02-gabungan.parquet")
g = sns.JointGrid(data=d, x="pendidikan", y="log_upah", height=3.6, ratio=4)
_ = g.plot_joint(sns.scatterplot, color=TOSKA, alpha=0.45, s=14,
                 edgecolor="none")
_ = g.plot_marginals(sns.histplot, color=SAWO, bins=18, edgecolor="white")
_ = g.set_axis_labels("Lama sekolah (tahun)", "ln upah per jam")
koma_desimal(g.ax_joint, "y")
tampil(g.figure, "bab02-gabungan")

# ---- fig-campuran-diskret-02 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, label_panel, LEBAR
from gaya_gambar import TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab02-campuran-diskret.parquet")
fig, sumbu = plt.subplots(1, 3, figsize=(LEBAR, 2.3), sharey=True)
_ = sumbu[0].bar(d["y"], d["laju_1"], width=0.8, color=TOSKA)
_ = sumbu[1].bar(d["y"], d["laju_5"], width=0.8, color=SAWO)
_ = sumbu[2].bar(d["y"], d["campuran"], width=0.8, color=BATA, alpha=0.8,
                 label="Campuran")
_ = sumbu[2].plot(d["y"], d["poisson_3"], "o", color="black", markersize=3,
                  label="Poisson(3)")
for ax, nama in zip(sumbu, ["$\\lambda$ = 1", "$\\lambda$ = 5",
                            "bobot sama"]):
    ax.set_title(nama, fontsize=9)
    ax.set_xlabel("$y$")
    koma_desimal(ax, "y")
sumbu[0].set_ylabel("Peluang")
_ = sumbu[2].legend(fontsize=7, loc="center right")
label_panel(sumbu, x=-0.05)
tampil(fig, "bab02-campuran-diskret")

# ---- fig-campuran-02 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO

gaya()
d = pd.read_parquet("data-gambar/bab02-campuran.parquet")
fig, ax = plt.subplots()
ax.bar(d["y"], d["frek"], width=0.8, color=SAWO, alpha=0.8,
       label=d["label_frek"][0])
ax.plot(d["y"], d["poisson"], "o-", color=TOSKA, markersize=4,
        linewidth=1, label=d["label_poisson"][0])
ax.set_xlabel("Cacahan per unit, $y$")
ax.set_ylabel("Peluang")
koma_desimal(ax, "y")
ax.legend()
tampil(fig, "bab02-campuran")
