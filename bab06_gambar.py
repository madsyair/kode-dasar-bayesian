"""Kode gambar bab06 (Python: matplotlib dan seaborn).

Jalankan setelah bab06.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-banyak-06 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import (gaya, tampil, koma_desimal, label_panel,
                         TOSKA, SAWO, BATA)

gaya()
d = pd.read_parquet("data-gambar/bab06-banyak.parquet")
gaya_garis = {"Prior": (SAWO, "--"), "Likelihood": (BATA, ":"),
              "Posterior": (TOSKA, "-")}
fig, sumbu = plt.subplots(1, 3, sharey=True, figsize=(7.0, 2.4))
for ax, (n, g) in zip(sumbu, d.groupby("n")):
    for nama, (warna, pola) in gaya_garis.items():
        k = g[g["kurva"] == nama]
        ax.plot(k["theta"], k["densitas"], color=warna, linestyle=pola,
                linewidth=1.8, label=nama)
    ax.set_title(f"$n$ = {int(n)}", fontsize=10)
    ax.set_xlabel(r"$\theta$")
    koma_desimal(ax, "x")
sumbu[0].set_ylabel("Densitas")
koma_desimal(sumbu[0], "y")
sumbu[0].legend(fontsize=8)
label_panel(sumbu)
tampil(fig, "bab06-banyak")

# ---- fig-pengeluaran ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import (gaya, tampil, koma_desimal, label_panel,
                         TOSKA, SAWO, BATA)
from gaya_gambar import ABU

gaya()
d = pd.read_parquet("data-gambar/bab06-pengeluaran.parquet")
warna = {"Prior": SAWO, "Likelihood (dinormalkan)": BATA,
         "Posterior": TOSKA}
fig, ax = plt.subplots()
for nama, w in warna.items():
    k = d[d["kurva"] == nama]
    _ = ax.plot(k["theta"], k["densitas"], color=w, linewidth=2,
                label=nama)
_ = ax.axvline(d["rerata_prov"].iloc[0], color=ABU, linestyle="--",
               linewidth=1)
ax.set_xlabel(r"Rata-rata pengeluaran $\theta$ (ribu rupiah)")
ax.set_ylabel("Densitas")
koma_desimal(ax, "y")
ax.legend()
tampil(fig, "bab06-pengeluaran")

# ---- fig-sb-sama-06 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import (gaya, tampil, koma_desimal, label_panel,
                         TOSKA, SAWO, BATA)

gaya()
d = pd.read_parquet("data-gambar/bab06-sb-sama.parquet")
gaya_garis = {"Prior": (SAWO, "--"), "Likelihood": (BATA, ":"),
              "Posterior": (TOSKA, "-")}
fig, sumbu = plt.subplots(1, 2, sharey=True, figsize=(6.4, 2.6))
for ax, (y, g) in zip(sumbu, d.groupby("y")):
    for nama, (warna, pola) in gaya_garis.items():
        k = g[g["kurva"] == nama]
        ax.plot(k["theta"], k["densitas"], color=warna, linestyle=pola,
                linewidth=1.8, label=nama)
    ax.set_title(f"Estimasi langsung {y:,.0f}".replace(",", "."),
                 fontsize=10)
    ax.set_xlabel("Rata-rata pengeluaran (ribu rupiah)")
    koma_desimal(ax, "x")
sumbu[0].set_ylabel("Densitas")
koma_desimal(sumbu[0], "y")
sumbu[0].legend(fontsize=8)
label_panel(sumbu)
tampil(fig, "bab06-sb-sama")

# ---- fig-tiga-kabupaten-06 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from gaya_gambar import gaya, tampil, LEBAR, TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab06-tiga-kabupaten.parquet")
fig, ax = plt.subplots(figsize=(LEBAR, 2.9))
for i, r in d.reset_index(drop=True).iterrows():
    tinggi = len(d) - 1 - i
    _ = ax.plot([r["y_bawah"], r["y_atas"]], [tinggi + 0.15] * 2,
                color=BATA, linewidth=2)
    _ = ax.plot(r["y"], tinggi + 0.15, "o", color=BATA)
    _ = ax.plot([r["post_bawah"], r["post_atas"]], [tinggi - 0.15] * 2,
                color=TOSKA, linewidth=2)
    _ = ax.plot(r["post"], tinggi - 0.15, "o", color=TOSKA)
    _ = ax.annotate("", xy=(r["post"], tinggi - 0.08),
                    xytext=(r["y"], tinggi + 0.08),
                    arrowprops=dict(arrowstyle="-|>", color="#222222",
                                    lw=0.9))
_ = ax.axvline(d["mu0"].iloc[0], color=SAWO, linestyle="--", linewidth=1.2)
ax.set_yticks(range(len(d)))
ax.set_yticklabels(list(d["kabupaten"])[::-1])
ax.set_ylim(-0.6, len(d) - 0.4)
ax.set_xlabel("Rata-rata pengeluaran (ribu rupiah)")
ax.legend(handles=[
    Line2D([0], [0], color=BATA, marker="o", label="Estimasi langsung"),
    Line2D([0], [0], color=TOSKA, marker="o", label="Posterior"),
    Line2D([0], [0], color=SAWO, linestyle="--", label="Rata-rata prior")],
    fontsize=8, loc="upper center", bbox_to_anchor=(0.5, -0.32), ncol=3)
tampil(fig, "bab06-tiga-kabupaten")

# ---- fig-morley ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab06-morley.parquet")
m = d["mu_akhir"].iloc[0]
s = d["sb_harapan"].iloc[0]
fig, ax = plt.subplots(figsize=(5.2, 2.8))
_ = ax.axhspan(m - 2 * s, m + 2 * s, color=TOSKA, alpha=0.15)
_ = ax.axhline(m, color=TOSKA, linewidth=1.5)
_ = ax.plot(d["eksperimen"], d["rerata"], "o", color=BATA, markersize=7)
ax.set_xticks(d["eksperimen"])
ax.set_xlabel("Eksperimen")
ax.set_ylabel("Kecepatan − 299.000\n(km/detik)")
koma_desimal(ax, "y")
tampil(fig, "bab06-morley")
