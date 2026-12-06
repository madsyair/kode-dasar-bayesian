"""Kode gambar bab05 (Python: matplotlib dan seaborn).

Jalankan setelah bab05.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-asma ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA
from gaya_gambar import ABU

gaya()
d = pd.read_parquet("data-gambar/bab05-asma.parquet")
warna = {"Prior Gamma(3, 5)": SAWO, "Posterior 1 tahun": BATA,
         "Posterior 10 tahun": TOSKA}
fig, ax = plt.subplots()
for nama, w in warna.items():
    k = d[d["kurva"] == nama]
    _ = ax.plot(k["theta"], k["densitas"], color=w, linewidth=2,
                label=nama)
_ = ax.axvline(d["laju_mentah"].iloc[0], color=ABU, linestyle="--",
               linewidth=1)
ax.set_xlabel(r"Laju kematian $\theta$ per 100.000 penduduk per tahun")
ax.set_ylabel("Densitas")
koma_desimal(ax, "x")
koma_desimal(ax, "y")
ax.legend()
tampil(fig, "bab05-asma")

# ---- fig-eksposur-semu-05 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO

gaya()
d = pd.read_parquet("data-gambar/bab05-eksposur-semu.parquet")
fig, ax = plt.subplots(figsize=(5.2, 2.2))
y = [1, 0]
ax.barh(y, d["prior"], color=SAWO, height=0.5, label="Eksposur semu prior")
ax.barh(y, d["data"], left=d["prior"], color=TOSKA, alpha=0.6,
        height=0.5, label="Eksposur data")
for yi, p, x, w in zip(y, d["prior"], d["data"], d["bobot"]):
    ax.text(p + x + 0.08, yi,
            "bobot prior " + f"{w:.2f}".replace(".", ","),
            va="center", fontsize=8.5)
ax.set_yticks(y)
ax.set_yticklabels(d["baris"])
ax.set_xlim(0, 7)
ax.set_ylim(-0.5, 1.5)
ax.set_xlabel("Eksposur (100.000 penduduk-tahun)")
ax.grid(axis="y", visible=False)
koma_desimal(ax, "x")
ax.legend(loc="upper center", fontsize=8.5, ncol=2,
          bbox_to_anchor=(0.45, -0.55))
tampil(fig, "bab05-eksposur-semu")

# ---- fig-kecamatan ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab05-kecamatan.parquet")
fig, (kiri, kanan) = plt.subplots(1, 2, sharey=True,
                                  figsize=(LEBAR, 3.0))
for ax, kolom, warna, judul in [(kiri, "mentah", BATA, "Laju mentah"),
                                (kanan, "posterior", TOSKA,
                                 "Rata-rata posterior")]:
    _ = ax.scatter(d["penduduk"], d[kolom], color=warna, s=18)
    _ = ax.axhline(d["rerata_prior"].iloc[0], color=ABU,
                   linestyle="--", linewidth=1)
    ax.set_xscale("log")
    ax.set_title(judul, loc="left")
    ax.set_xlabel("Penduduk (skala logaritma)")
kiri.set_ylabel("Kasus per 100.000 penduduk")
koma_desimal(kiri, "y")
label_panel((kiri, kanan))
fig.tight_layout()
tampil(fig, "bab05-kecamatan")

# ---- fig-asuransi ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR
from gaya_gambar import TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab05-asuransi.parquet")
fig, ax = plt.subplots(figsize=(LEBAR, 2.4))
for i, r in d.reset_index(drop=True).iterrows():
    warna = BATA if str(r["distrik"]) == "4" else TOSKA
    _ = ax.plot([r["bawah"], r["atas"]], [i, i], color=warna,
                linewidth=3)
    _ = ax.plot(r["rerata"], i, "o", color=warna)
ax.set_yticks(range(len(d)))
ax.set_yticklabels([f"Distrik {v}" for v in d["distrik"]])
ax.set_xlabel("Klaim per 100 polis per triwulan")
koma_desimal(ax, "x")
tampil(fig, "bab05-asuransi")
