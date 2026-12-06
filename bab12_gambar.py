"""Kode gambar bab12 (Python: matplotlib dan seaborn).

Jalankan setelah bab12.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-campuran-t ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, ABU

gaya()
c = pd.read_parquet("data-gambar/bab12-campuran.parquet")
d = pd.read_parquet("data-gambar/bab12-campuran-t.parquet")
fig, ax = plt.subplots()
for _, k in c.groupby("bangkitan"):
    _ = ax.plot(k["mu"], k["densitas"], color=ABU, linewidth=0.6,
                alpha=0.5)
_ = ax.plot(d["mu"], d["t"], color=TOSKA, linewidth=2.2,
            label="Campuran (distribusi t)")
_ = ax.plot(d["mu"], d["normal"], color=BATA, linewidth=1.6,
            linestyle="--", label="Normal dengan ragam sampel")
ax.set_xlabel(r"Rata-rata $\mu$ (kecepatan − 299.000 km/detik)")
ax.set_ylabel("Densitas")
koma_desimal(ax, "y")
ax.legend(loc="upper left", fontsize=8)
tampil(fig, "bab12-campuran")

# ---- fig-data-newcomb-12 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.ticker import MaxNLocator
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA

gaya()
d = pd.read_parquet("data-gambar/bab12-data-newcomb.parquet")
fig, ax = plt.subplots(figsize=(5.2, 2.4))
_ = ax.hist(d["nilai"], bins=np.arange(-46, 44, 2), color=TOSKA,
            alpha=0.8, linewidth=0)
ax.set_xlabel("Selisih waktu tempuh terhadap 24.800 nanodetik")
ax.set_ylabel("Banyaknya pengukuran")
ax.yaxis.set_major_locator(MaxNLocator(integer=True))
koma_desimal(ax, "x")
tampil(fig, "bab12-data-newcomb")

# ---- fig-newcomb ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, LEBAR
from gaya_gambar import label_panel

gaya()
s = pd.read_parquet("data-gambar/bab12-newcomb-sampel.parquet")
m = pd.read_parquet("data-gambar/bab12-newcomb-mu.parquet")
t = pd.read_parquet("data-gambar/bab12-newcomb-t.parquet")
fig, (a1, a2) = plt.subplots(1, 2, figsize=(LEBAR, 2.8))
_ = a1.scatter(s["mu"], s["sigma"], s=3, color=TOSKA, alpha=0.3,
               linewidths=0)
a1.set_xlabel(r"Rata-rata $\mu$")
a1.set_ylabel(r"Simpangan baku $\sigma$")
_ = a2.hist(m["mu"], bins=50, density=True, color=SAWO, alpha=0.6,
            linewidth=0)
_ = a2.plot(t["mu"], t["densitas"], color=TOSKA, linewidth=2)
a2.set_xlabel(r"Rata-rata $\mu$")
a2.set_ylabel("Densitas")
for a in (a1, a2):
    koma_desimal(a)
label_panel((a1, a2))
fig.tight_layout()
tampil(fig, "bab12-newcomb")

# ---- fig-newcomb-min ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab12-newcomb-min.parquet")
fig, ax = plt.subplots(figsize=(5.2, 2.6))
_ = ax.hist(d["minimum"], bins=40, color=TOSKA, alpha=0.7, linewidth=0)
_ = ax.axvline(d["amatan"].iloc[0], color=BATA, linewidth=2)
ax.set_xlabel("Nilai terkecil dalam set data")
ax.set_ylabel("Banyaknya set tiruan")
tampil(fig, "bab12-newcomb-min")

# ---- fig-data-upah-12 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, TOSKA, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab12-data-upah.parquet")
fig, ax = plt.subplots(figsize=(LEBAR, 2.3))
urutan = list(dict.fromkeys(d["kelompok"]))
for i, (nama, warna) in enumerate(zip(urutan, [TOSKA, ABU])):
    k = d[d["kelompok"] == nama]
    y0 = len(urutan) - 1 - i
    _ = ax.scatter(k["ln_upah"], y0 + k["geser"], s=9, color=warna,
                   alpha=0.6, linewidth=0)
    _ = ax.plot([k["rata"].iloc[0]] * 2, [y0 - 0.4, y0 + 0.4], color=BATA,
                linewidth=2)
ax.set_yticks(range(len(urutan)))
ax.set_yticklabels(urutan[::-1])
ax.set_ylim(-0.6, len(urutan) - 0.4)
ax.set_xlabel("Logaritma upah per jam")
koma_desimal(ax, "x")
tampil(fig, "bab12-data-upah")

# ---- fig-upah ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA
from gaya_gambar import ABU

gaya()
d = pd.read_parquet("data-gambar/bab12-upah.parquet")
gaya_kurva = {"Prior": (SAWO, "-"),
              "Posterior noninformatif": (BATA, "--"),
              "Posterior konjugat": (TOSKA, "-")}
fig, ax = plt.subplots()
for nama, (w, g) in gaya_kurva.items():
    k = d[d["kurva"] == nama]
    _ = ax.plot(k["mu"], k["densitas"], color=w, linestyle=g,
                linewidth=2, label=nama)
_ = ax.axvline(d["mu0"].iloc[0], color=ABU, linestyle=":", linewidth=1)
ax.set_xlabel(r"Rata-rata ln upah $\mu$")
ax.set_ylabel("Densitas")
koma_desimal(ax)
ax.legend(fontsize=8)
tampil(fig, "bab12-upah")
