"""Kode gambar bab03 (Python: matplotlib dan seaborn).

Jalankan setelah bab03.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-waffle ----
import sys
sys.path[:0] = ["../_bersama", "."]
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.colors import ListedColormap
from matplotlib.patches import Patch
from gaya_gambar import gaya, tampil, TOSKA, SAWO, BATA, LEBAR

gaya()
d = pd.read_parquet("data-gambar/bab03-waffle.parquet")
urutan = ["Miskin, ditandai", "Tidak miskin, ditandai",
          "Miskin, tidak ditandai", "Tidak miskin, tidak ditandai"]
warna = [TOSKA, SAWO, BATA, "#E5E7EB"]
kode = pd.Categorical(d["kategori"], categories=urutan).codes
kode = np.sort(kode).reshape(40, 100)
fig, ax = plt.subplots(figsize=(LEBAR, 2.9))
ax.imshow(kode, cmap=ListedColormap(warna), aspect="equal",
          interpolation="nearest")
ax.set_axis_off()
ax.legend(handles=[Patch(color=w, label=u) for w, u in zip(warna, urutan)],
          loc="upper center", bbox_to_anchor=(0.5, -0.02), ncol=2,
          fontsize=8.5)
tampil(fig, "bab03-waffle")

# ---- fig-dua-arah-baca-03 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, BATA


def koma(nilai, digit):
    return f"{nilai:.{digit}f}".replace(".", ",")


gaya()
d = pd.read_parquet("data-gambar/bab03-dua-arah-baca.parquet")
theta_tetap = d["theta_tetap"].iloc[0]
y_tetap = int(d["y_tetap"].iloc[0])
batang = d[d["jenis"] == "batang"]
kurva = d[d["jenis"] == "kurva"]
titik = d[d["jenis"] == "titik"]
fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(LEBAR, 2.7))
warna_batang = [BATA if int(x) == y_tetap else TOSKA for x in batang["x"]]
_ = ax1.bar(batang["x"], batang["nilai"], width=0.6, color=warna_batang)
for x, v in zip(batang["x"], batang["nilai"]):
    _ = ax1.text(x, v + 0.015, koma(v, 2), ha="center", va="bottom",
                 fontsize=8)
_ = ax1.set_xticks(batang["x"].astype(int))
_ = ax1.set_ylim(0, 0.55)
_ = ax1.set_xlabel(r"Banyak penganggur $y$")
_ = ax1.set_ylabel("Peluang")
_ = ax1.set_title(rf"$\theta$ = {koma(theta_tetap, 1)} tetap: jumlah = "
                  f"{koma(batang['nilai'].sum(), 0)}", loc="left")
koma_desimal(ax1, "y")
_ = ax2.fill_between(kurva["x"], kurva["nilai"], color=TOSKA, alpha=0.2)
_ = ax2.plot(kurva["x"], kurva["nilai"], color=TOSKA, linewidth=1.8)
_ = ax2.plot(titik["x"], titik["nilai"], "o", color=TOSKA, markersize=4)
sama = titik[(titik["x"] - theta_tetap).abs() < 1e-9]
_ = ax2.plot(sama["x"], sama["nilai"], "s", color=BATA, markersize=6)
_ = ax2.annotate(koma(sama["nilai"].iloc[0], 2),
                 (sama["x"].iloc[0], sama["nilai"].iloc[0]),
                 xytext=(-6, 6), textcoords="offset points", ha="right",
                 fontsize=8, color=BATA)
_ = ax2.set_ylim(0, 0.55)
_ = ax2.set_xlabel(r"Tingkat pengangguran $\theta$")
_ = ax2.set_ylabel("Likelihood", fontstyle="italic")
_ = ax2.set_title(rf"$y$ = {y_tetap} tetap: luas = "
                  f"{koma(d['luas'].iloc[0], 2)}", loc="left")
koma_desimal(ax2)
label_panel((ax1, ax2), y=1.1)
tampil(fig, "bab03-dua-arah-baca")

# ---- fig-anatomi ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab03-anatomi.parquet")
urutan = [("Prior", SAWO), ("Likelihood", BATA), ("Posterior", TOSKA)]
fig, sumbu = plt.subplots(3, 1, sharex=True, figsize=(LEBAR, 5.0))
for ax, (nama, warna) in zip(sumbu, urutan):
    k = d[d["komponen"] == nama]
    _ = ax.plot(k["theta"], k["nilai"], color=warna, linewidth=1.8)
    _ = ax.fill_between(k["theta"], k["nilai"], color=warna, alpha=0.2)
    teks = f"{nama}: luas = {k['luas'].iloc[0]:.5f}".replace(".", ",")
    _ = ax.set_title(teks, loc="left")
    koma_desimal(ax, "y")
sumbu[-1].set_xlabel(r"Tingkat pengangguran $\theta$")
koma_desimal(sumbu[-1], "x")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab03-anatomi")

# ---- fig-silsilah-03 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.patches import Rectangle, Circle
from gaya_gambar import gaya, tampil, label_panel, LEBAR
from gaya_gambar import TOSKA, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab03-silsilah.parquet")


def lelaki(ax, x, y, isi=False):
    ax.add_patch(Rectangle((x - 0.17, y - 0.17), 0.34, 0.34,
                           facecolor=ABU if isi else "white",
                           edgecolor=ABU, linewidth=1.2))


def perempuan(ax, x, y, titik=False, warna="white"):
    ax.add_patch(Circle((x, y), 0.19, facecolor=warna, edgecolor=ABU,
                        linewidth=1.2))
    if titik:
        ax.add_patch(Circle((x, y), 0.06, facecolor=ABU, edgecolor=ABU))


fig, sumbu = plt.subplots(1, 3, figsize=(LEBAR, 2.7))
for ax, (_, r) in zip(sumbu, d.iterrows()):
    ax.set_xlim(-1.2, 1.2)
    ax.set_ylim(-1.75, 1.35)
    ax.set_aspect("equal")
    ax.axis("off")
    # generasi I
    lelaki(ax, -0.5, 1.0)
    perempuan(ax, 0.5, 1.0, titik=True)
    ax.plot([-0.33, 0.31], [1.0, 1.0], color=ABU, lw=1)
    ax.plot([0.1, 0.1], [1.0, 0.45], color=ABU, lw=1)
    ax.plot([-0.5, 0.5], [0.45, 0.45], color=ABU, lw=1)
    # generasi II
    lelaki(ax, -0.5, 0.0, isi=True)
    perempuan(ax, 0.5, 0.0, warna=BATA)
    ax.plot([-0.5, -0.5], [0.45, 0.17], color=ABU, lw=1)
    ax.plot([0.5, 0.5], [0.45, 0.19], color=ABU, lw=1)
    ax.text(0.5, 0.0, "?", ha="center", va="center", fontsize=8,
            color="white")
    # generasi III
    n = int(r["putra"])
    if n > 0:
        xs = [0.5 + (k - (n - 1) / 2) * 0.5 for k in range(n)]
        ax.plot([0.5, 0.5], [-0.19, -0.5], color=ABU, lw=1)
        ax.plot([min(xs), max(xs)], [-0.5, -0.5], color=ABU, lw=1)
        for x in xs:
            ax.plot([x, x], [-0.5, -0.67], color=ABU, lw=1)
            lelaki(ax, x, -0.84)
    ax.text(0.0, -1.5,
            "peluang pembawa\n" + f"{r['peluang']:.2f}".replace(".", ","),
            ha="center", va="center", fontsize=8.5, color=TOSKA)
label_panel(sumbu, x=0.02, y=0.98)
tampil(fig, "bab03-silsilah")

# ---- fig-diskrit ----
import sys
sys.path[:0] = ["../_bersama", "."]
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO

gaya()
d = pd.read_parquet("data-gambar/bab03-diskrit.parquet")
pr = d[d["jenis"] == "Prior"]
po = d[d["jenis"] == "Posterior"]
x = np.arange(len(pr))
fig, ax = plt.subplots()
ax.bar(x - 0.2, pr["peluang"], width=0.4, color=SAWO, label="Prior")
ax.bar(x + 0.2, po["peluang"], width=0.4, color=TOSKA, label="Posterior")
ax.set_xticks(x)
ax.set_xticklabels([f"{t:.2f}".replace(".", ",") for t in pr["theta"]])
ax.set_xlabel(r"Nilai kandidat $\theta$")
ax.set_ylabel("Peluang")
koma_desimal(ax, "y")
ax.legend()
tampil(fig, "bab03-diskrit")

# ---- fig-dua-petugas-03 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab03-dua-petugas.parquet")
gaya_garis = {"Binomial": (TOSKA, "-", 2.4),
              "Binomial negatif": (BATA, "--", 1.6)}
fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(LEBAR, 2.8))
for nama, (warna, pola, tebal) in gaya_garis.items():
    k = d[d["rancangan"] == nama]
    _ = ax1.plot(k["theta"], k["likelihood"], color=warna, linestyle=pola,
                 linewidth=tebal, label=nama)
    _ = ax2.plot(k["theta"], k["posterior"], color=warna, linestyle=pola,
                 linewidth=tebal, label=nama)
ax1.set_ylabel("Likelihood")
ax2.set_ylabel("Densitas posterior")
for ax in (ax1, ax2):
    ax.set_xlabel(r"$\theta$")
    koma_desimal(ax)
ax1.legend(fontsize=8, loc="upper right")
label_panel((ax1, ax2))
tampil(fig, "bab03-dua-petugas")
