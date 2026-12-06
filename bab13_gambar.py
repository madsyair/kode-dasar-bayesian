"""Kode gambar bab13 (Python: matplotlib dan seaborn).

Jalankan setelah bab13.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-simpleks ----
import sys
sys.path[:0] = ["../_bersama", "."]
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, TOSKA, ABU, LEBAR, label_panel

gaya()
d = pd.read_parquet("data-gambar/bab13-simpleks.parquet")
sudut = np.array([[0, 0], [1, 0], [0.5, np.sqrt(3) / 2]])
fig, axes = plt.subplots(1, 3, figsize=(LEBAR, 2.0))
for ax, (a, k) in zip(axes, d.groupby("alpha")):
    xy = k[["t1", "t2", "t3"]].to_numpy() @ sudut
    _ = ax.scatter(xy[:, 0], xy[:, 1], s=1.5, color=TOSKA, alpha=0.35,
                   linewidths=0)
    _ = ax.plot(*np.vstack([sudut, sudut[:1]]).T, color=ABU,
                linewidth=0.8)
    for (x, y), nama in zip(sudut, ["1", "2", "3"]):
        _ = ax.text(x, y, nama, ha="center", va="center", fontsize=7,
                    color=ABU, bbox=dict(fc="white", ec="none", pad=0.5))
    ax.set_title(f"α = ({a:g}; {a:g}; {a:g})".replace(".", ","),
                 fontsize=8)
    ax.set_aspect("equal")
    ax.axis("off")
label_panel(axes)
tampil(fig, "bab13-simpleks")

# ---- fig-prior-data-13 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, LEBAR

gaya()
d = pd.read_parquet("data-gambar/bab13-prior-data.parquet")
fig, ax = plt.subplots(figsize=(LEBAR, 2.2))
y = range(len(d))[::-1]
bp = 100 * d["bagian_prior"]
_ = ax.barh(y, bp, color=SAWO, label="Bagian prior ($\\alpha_j$)")
_ = ax.barh(y, 100 - bp, left=bp, color=TOSKA,
            label="Bagian data ($y_j$)")
for yi, (_, r) in zip(y, d.iterrows()):
    f = 100 * r["bagian_prior"]
    _ = ax.text(f / 2, yi, f"{r['prior']:.1f}".replace(".", ","),
                ha="center", va="center", fontsize=7)
    _ = ax.text(f + (100 - f) / 2, yi, f"{r['data']:.0f}",
                ha="center", va="center", fontsize=7, color="white")
ax.set_yticks(list(y))
ax.set_yticklabels(d["kategori"])
ax.set_xlim(0, 100)
ax.set_xlabel("Bagian dari parameter posterior (%)")
ax.legend(loc="upper center", bbox_to_anchor=(0.5, 1.22), ncol=2,
          frameon=False, fontsize=7)
koma_desimal(ax, "x")
tampil(fig, "bab13-prior-data")

# ---- fig-tpak ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.ticker import PercentFormatter
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA
from gaya_gambar import LEBAR, label_panel

gaya()
d = pd.read_parquet("data-gambar/bab13-tpak.parquet")
fig, (a1, a2) = plt.subplots(1, 2, figsize=(LEBAR, 2.6))
for ax, kol, nas, w, judul in [(a1, "tpt", "tpt_nas", SAWO, "TPT"),
                               (a2, "tpak", "tpak_nas", TOSKA, "TPAK")]:
    _ = ax.hist(100 * d[kol], bins=50, density=True, color=w,
                alpha=0.7, linewidth=0)
    _ = ax.axvline(100 * d[nas].iloc[0], color=BATA, linestyle="--",
                   linewidth=1.6, zorder=3)
    ax.set_xlabel(f"{judul} (%)")
    ax.set_yticks([])
    koma_desimal(ax, "x")
a1.set_ylabel("Densitas posterior")
label_panel((a1, a2))
fig.tight_layout()
tampil(fig, "bab13-tpak")

# ---- fig-pencar-tpak-13 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, LEBAR

gaya()
d = pd.read_parquet("data-gambar/bab13-pencar-tpak.parquet")
fig, ax = plt.subplots(figsize=(LEBAR, 2.8))
_ = ax.scatter(100 * d["tpak"], 100 * d["tpt"], s=4, color=TOSKA,
               alpha=0.35, linewidths=0)
ax.set_xlabel("TPAK (%)")
ax.set_ylabel("TPT (%)")
koma_desimal(ax, "xy")
tampil(fig, "bab13-pencar-tpak")

# ---- fig-kepekaan-13 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, LEBAR

gaya()
d = pd.read_parquet("data-gambar/bab13-kepekaan.parquet")
fig, ax = plt.subplots(figsize=(LEBAR, 2.6))
y = list(range(len(d)))[::-1]
_ = ax.hlines(y, d["bawah"], d["atas"], color=TOSKA, linewidth=2)
_ = ax.plot(d["rata"], y, "o", color=TOSKA, markersize=4.5)
_ = ax.axvline(100 * d["tpt_nas"].iloc[0], color=BATA, linestyle="--",
               linewidth=1.6, zorder=0)
ax.set_yticks(y)
ax.set_yticklabels(d["prior"])
ax.set_xlabel("TPT kabupaten (%)")
koma_desimal(ax, "x")
tampil(fig, "bab13-kepekaan")

# ---- fig-serikat ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab13-serikat.parquet")
fig, ax = plt.subplots(figsize=(5.2, 2.6))
_ = ax.hist(d["selisih"], bins=50, density=True, color=TOSKA,
            alpha=0.7, linewidth=0)
_ = ax.axvline(0, color=ABU, linestyle="--", linewidth=1.2)
ax.set_xlabel(r"Selisih proporsi $\theta_{\mathrm{L}} - \theta_{\mathrm{P}}$")
ax.set_ylabel("Densitas posterior")
koma_desimal(ax)
tampil(fig, "bab13-serikat")
