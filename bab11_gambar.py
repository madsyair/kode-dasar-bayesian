"""Kode gambar bab11 (Python: matplotlib dan seaborn).

Jalankan setelah bab11.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-grid ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab11-grid.parquet")
fig, sumbu = plt.subplots(1, 3, sharey=True, figsize=(LEBAR, 2.4))
for ax, (n, k), warna in zip(sumbu, d.groupby("n"), [BATA, SAWO, TOSKA]):
    if n < 1000:
        _ = ax.bar(k["theta"], k["densitas"], width=k["theta"].diff().min(),
                   color=warna, alpha=0.7, linewidth=0)
    else:
        _ = ax.plot(k["theta"], k["densitas"], color=warna, linewidth=1.8)
    ax.set_title(f"{int(n):,} titik".replace(",", "."))
    ax.set_xlim(0, 0.2)
    ax.set_xlabel(r"$\theta$")
    koma_desimal(ax, "x")
sumbu[0].set_ylabel("Densitas")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab11-grid")

# ---- fig-cdf-invers-11 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab11-cdf-invers.parquet")
u = pd.read_parquet("data-gambar/bab11-cdf-invers-u.parquet")
fig, ax = plt.subplots(figsize=(5.2, 2.8))
_ = ax.step(d["theta"], d["cdf"], where="post", color=TOSKA,
            linewidth=1.8)
_ = ax.plot(d["theta"], d["cdf"], "o", color=TOSKA, markersize=3)
for _, r in u.iterrows():
    _ = ax.annotate("", xy=(r["theta"], r["u"]), xytext=(0, r["u"]),
                    arrowprops=dict(arrowstyle="->", color=BATA, lw=1.2))
    _ = ax.annotate("", xy=(r["theta"], 0), xytext=(r["theta"], r["u"]),
                    arrowprops=dict(arrowstyle="->", color=BATA, lw=1.2,
                                    linestyle="--"))
ax.set_xlim(0, 0.2)
ax.set_ylim(0, 1.03)
ax.set_xlabel(r"Titik grid $\theta$")
ax.set_ylabel("Peluang kumulatif grid")
koma_desimal(ax)
tampil(fig, "bab11-cdf-invers")

# ---- fig-grid-dua ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal

gaya()
d = pd.read_parquet("data-gambar/bab11-grid-dua.parquet")
lebar = d.pivot(index="sigma", columns="mu", values="densitas")
fig, ax = plt.subplots()
_ = ax.contourf(lebar.columns, lebar.index, lebar.values, levels=12,
                cmap="Greens")
_ = ax.contour(lebar.columns, lebar.index, lebar.values, levels=6,
               colors="#0F3D3E", linewidths=0.6)
ax.set_xlabel(r"Rata-rata $\mu$ (km/detik − 299.000)")
ax.set_ylabel(r"Simpangan baku $\sigma$")
tampil(fig, "bab11-grid-dua")

# ---- fig-galat-mc ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab11-galat-mc.parquet")
fig, ax = plt.subplots()
_ = ax.plot(d["S"], d["rumus_peluang"], color=TOSKA, linewidth=1.8,
            label=r"Rumus $\sqrt{p(1-p)/S}$")
_ = ax.plot(d["S"], d["sb_peluang"], "o", color=BATA, label="Ulangan")
ax.set_xscale("log")
ax.set_yscale("log")
ax.set_xlabel("Banyaknya sampel $S$")
ax.set_ylabel("Galat Monte Carlo")
ax.legend()
tampil(fig, "bab11-galat-mc")

# ---- fig-envelope-11 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, BATA, ABU

gaya()
k = pd.read_parquet("data-gambar/bab11-envelope-kurva.parquet")
q = pd.read_parquet("data-gambar/bab11-envelope-rasio.parquet")
fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, 2.6))
for nama, warna, lw in [("Target tak ternormal", TOSKA, 2.0),
                        ("Envelope pertama", BATA, 1.5),
                        ("Envelope kedua", SAWO, 1.5)]:
    z = k[k["seri"] == nama]
    _ = sumbu[0].plot(z["theta"], z["nilai"], color=warna, linewidth=lw,
                      label=nama)
_ = sumbu[1].plot(q["theta"], q["rasio"], color=TOSKA, linewidth=2)
_ = sumbu[1].axhline(q["M"].iloc[0], color=BATA, linestyle="--",
                     linewidth=1)
_ = sumbu[1].axvline(q["theta_rata"].iloc[0], color=ABU, linestyle=":",
                     linewidth=1)
for ax in sumbu:
    ax.set_yscale("log")
    ax.set_xlabel(r"$\theta$")
    koma_desimal(ax, "x")
sumbu[0].set_ylabel("Densitas tak ternormal")
sumbu[1].set_ylabel("Rasio terhadap envelope pertama")
sumbu[0].legend(fontsize=7, loc="upper right")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab11-envelope")

# ---- fig-penolakan ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab11-penolakan.parquet")
k = pd.read_parquet("data-gambar/bab11-penolakan-kurva.parquet")
fig, ax = plt.subplots()
_ = ax.scatter(d.loc[d["terima"], "theta"], d.loc[d["terima"], "tinggi"],
               s=4, color=TOSKA, alpha=0.5)
_ = ax.scatter(d.loc[~d["terima"], "theta"], d.loc[~d["terima"], "tinggi"],
               s=4, color=BATA, alpha=0.5)
_ = ax.plot(k["theta"], k["amplop"], color=ABU, linewidth=1.5,
            label=r"$\mathit{Envelope}$ $M g(\theta)$")
_ = ax.plot(k["theta"], k["target"], color=TOSKA, linewidth=2,
            label="Target tak ternormal")
ax.set_xlim(0.02, 0.14)
ax.set_xlabel(r"$\theta$")
ax.set_yticks([])
koma_desimal(ax, "x")
ax.legend()
tampil(fig, "bab11-penolakan")

# ---- fig-prior-logit-11 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, ABU

gaya()
d = pd.read_parquet("data-gambar/bab11-prior-logit.parquet")
fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, 2.6))
for ax, tahap, judul in [(sumbu[0], "prior", "Prior"),
                         (sumbu[1], "posterior", "Posterior")]:
    for nama, warna, garis, label in [
            ("logit", TOSKA, "-", "Prior logit"),
            ("beta", SAWO, "--", "Prior beta bab 4")]:
        k = d[(d["tahap"] == tahap) & (d["prior"] == nama)]
        _ = ax.plot(k["theta"], k["densitas"], color=warna,
                    linestyle=garis, linewidth=1.8, label=label)
    _ = ax.axvline(d["tpt_nasional"].iloc[0], color=ABU, linestyle=":",
                   linewidth=1)
    ax.set_title(judul)
    ax.set_xlabel(r"$\theta$")
    ax.set_yticks([])
    koma_desimal(ax, "x")
sumbu[0].legend(fontsize=7)
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab11-prior-logit")
