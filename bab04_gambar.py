"""Kode gambar bab04 (Python: matplotlib dan seaborn).

Jalankan setelah bab04.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-kompromi ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab04-kompromi.parquet")
fig, ax = plt.subplots()
ax.plot(d["n"], d["rerata"], color=TOSKA, linewidth=2,
        label="Rata-rata posterior")
ax.axhline(d["rerata_prior"][0], color=SAWO, linestyle="--",
           label="Rata-rata prior")
ax.axhline(d["p_sampel"][0], color=BATA, linestyle=":",
           label="Proporsi sampel")
ax.set_xscale("log")
ax.set_xlabel("Ukuran sampel $n$ (skala logaritma)")
ax.set_ylabel(r"$\theta$")
koma_desimal(ax, "y")
ax.legend()
tampil(fig, "bab04-kompromi")

# ---- fig-data-semu-04 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab04-data-semu.parquet")
fig, ax = plt.subplots(figsize=(5.2, 2.6))
y = list(range(len(d)))[::-1]
ax.barh(y, d["penganggur"], color=BATA, height=0.55, label="Penganggur")
ax.barh(y, d["bukan"], left=d["penganggur"], color=TOSKA, alpha=0.35,
        height=0.55, label="Bukan penganggur")
for yi, tot, ket in zip(y, d["penganggur"] + d["bukan"], d["ket"]):
    ax.text(tot, yi + 0.33, ket + " menganggur", va="bottom",
            ha="left" if tot < 150 else "right", fontsize=8.5)
ax.set_yticks(y)
ax.set_yticklabels(d["baris"])
ax.set_xlim(0, 330)
ax.set_ylim(-0.5, 2.95)
ax.set_xlabel("Banyaknya pengamatan")
ax.grid(axis="y", visible=False)
koma_desimal(ax, "x")
ax.legend(loc="upper center", fontsize=8.5, ncol=2,
          bbox_to_anchor=(0.4, -0.32))
tampil(fig, "bab04-data-semu")

# ---- fig-prior-posterior ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab04-prior-posterior.parquet")
gaya_garis = {"Prior": (SAWO, "--"),
              "Likelihood (dinormalkan)": (BATA, ":"),
              "Posterior": (TOSKA, "-")}
fig, ax = plt.subplots()
for nama, (warna, pola) in gaya_garis.items():
    k = d[d["kurva"] == nama]
    ax.plot(k["theta"], k["densitas"], color=warna, linestyle=pola,
            linewidth=2, label=nama)
ax.axvline(d["tpt"].iloc[0], color=ABU, linewidth=1)
ax.axvline(d["modus_prior"].iloc[0], color=SAWO, linewidth=1,
           linestyle=(0, (1, 2)))
ax.set_xlabel(r"Tingkat pengangguran $\theta$")
ax.set_ylabel("Densitas")
koma_desimal(ax, "x")
ax.legend()
tampil(fig, "bab04-prior-posterior")

# ---- fig-bertahap-04 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab04-bertahap.parquet")
fig, ax = plt.subplots()
for (nama, k), warna, pola in zip(d.groupby("tahap", sort=False),
                                  [SAWO, BATA, TOSKA], ["--", ":", "-"]):
    _ = ax.plot(k["theta"], k["densitas"], color=warna, linestyle=pola,
                linewidth=2, label=nama)
ax.set_xlabel(r"Tingkat pengangguran $\theta$")
ax.set_ylabel("Densitas")
koma_desimal(ax)
ax.legend(fontsize=8.5)
tampil(fig, "bab04-bertahap")

# ---- fig-sektor ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, PALET

gaya()
d = pd.read_parquet("data-gambar/bab04-sektor.parquet")
fig, ax = plt.subplots()
for warna, (nama, k) in zip(PALET, d.groupby("sektor", sort=False)):
    ax.plot(k["theta"], k["densitas"], color=warna, linewidth=2,
            label=nama)
ax.set_xlabel(r"Proporsi pekerjaan berserikat $\theta$")
ax.set_ylabel("Densitas posterior")
koma_desimal(ax)
ax.legend()
tampil(fig, "bab04-sektor")
