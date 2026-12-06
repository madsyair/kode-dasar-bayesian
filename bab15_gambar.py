"""Kode gambar bab15 (Python: matplotlib dan seaborn).

Jalankan setelah bab15.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-prior-campuran-15 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab15-prior-campuran.parquet")
t0 = 100 * d["theta0"].iloc[0]
p0 = d["p_h0"].iloc[0]
fig, (a1, a2) = plt.subplots(1, 2, figsize=(LEBAR, 2.6), sharey=True)
_ = a1.plot(100 * d["theta"], d["dens"], color=SAWO, linewidth=2)
_ = a1.fill_between(100 * d["theta"], d["dens"], color=SAWO, alpha=0.2)
_ = a1.plot([t0], [0], "o", color=BATA, markersize=6, clip_on=False,
            zorder=4)
_ = a1.annotate("luas di titik = 0", (t0, 0), xytext=(30, 0.35),
                fontsize=7, color=BATA,
                arrowprops=dict(arrowstyle="->", color=BATA,
                                linewidth=0.8))
a1.set_ylabel("Densitas prior")
_ = a2.plot(100 * d["theta"], (1 - p0) * d["dens"], color=SAWO,
            linewidth=2)
_ = a2.fill_between(100 * d["theta"], (1 - p0) * d["dens"], color=SAWO,
                    alpha=0.2)
_ = a2.annotate("", (t0, 1.12), xytext=(t0, 0),
                arrowprops=dict(arrowstyle="-|>", color=BATA,
                                linewidth=2.2, mutation_scale=9))
_ = a2.text(t0 + 4, 0.95, r"massa $p(H_0)$ di $\theta_0$", fontsize=7,
            color=BATA)
_ = a2.text(55, 0.62, r"luas $1 - p(H_0)$", fontsize=7, color="black")
for a in (a1, a2):
    a.set_xlabel("TPT (%)")
    a.set_xlim(0, 100)
    a.set_ylim(0, 1.25)
    koma_desimal(a, "x")
label_panel((a1, a2), x=-0.12)
fig.tight_layout()
tampil(fig, "bab15-prior-campuran")

# ---- fig-lik-marginal-15 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab15-lik-marginal.parquet")
g = pd.read_parquet("data-gambar/bab15-lik-marginal-garis.parquet")
fig, (a1, a2) = plt.subplots(1, 2, figsize=(LEBAR, 2.8))
_ = a1.plot(100 * d["theta"], d["prior_seragam"], color=SAWO,
            linewidth=1.8, label="Seragam")
_ = a1.plot(100 * d["theta"], d["prior_nas"], color=TOSKA,
            linewidth=1.8, label="Nasional, bobot 100")
a1.set_ylabel("Densitas prior")
a1.legend(fontsize=7)
_ = a2.plot(100 * d["theta"], d["lik"], color=ABU, linewidth=1.8)
_ = a2.axhline(g["ml_seragam"].iloc[0], color=SAWO, linestyle="--",
               linewidth=1.4)
_ = a2.axhline(g["ml_nas"].iloc[0], color=TOSKA, linestyle="--",
               linewidth=1.4)
_ = a2.plot(100 * g["theta0"].iloc[0], g["lik_nol"].iloc[0], "o",
            color=BATA, markersize=5)
a2.set_ylabel(r"$p(y \mid \theta)$")
for a in (a1, a2):
    a.set_xlabel("TPT (%)")
    a.set_xlim(0, 30)
    koma_desimal(a)
label_panel((a1, a2), x=-0.12)
fig.tight_layout()
tampil(fig, "bab15-lik-marginal")

# ---- fig-lambert ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, LEBAR
from gaya_gambar import label_panel

gaya()
d = pd.read_parquet("data-gambar/bab15-lambert.parquet")
fig, axes = plt.subplots(1, 3, figsize=(LEBAR, 2.4), sharey=True)
for ax, (a, k) in zip(axes, d.groupby("a")):
    _ = ax.plot(k["theta"], k["prior"], color=SAWO, linewidth=1.8,
                label="Prior")
    _ = ax.plot(k["theta"], k["posterior"], color=TOSKA, linewidth=1.8,
                label="Posterior")
    m, e = f"{k['ml'].iloc[0]:.1e}".split("e")
    ax.set_title(f"a = {a:g};  p(y) = {m.replace('.', ',')}" +
                 r"$\times 10^{" + str(int(e)) + "}$", fontsize=8)
    ax.set_xlabel(r"$\theta$")
    koma_desimal(ax)
axes[0].set_ylabel("Densitas")
axes[0].legend(fontsize=7)
label_panel(axes, x=-0.08)
fig.tight_layout()
tampil(fig, "bab15-lambert")

# ---- fig-kepekaan-bf-15 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR
from gaya_gambar import TOSKA, SAWO, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab15-kepekaan-bf.parquet")
t = pd.read_parquet("data-gambar/bab15-kepekaan-bf-prior.parquet")
fig, ax = plt.subplots(figsize=(LEBAR, 2.9))
_ = ax.plot(d["bobot"], d["bf"], color=TOSKA, linewidth=2)
_ = ax.axhline(1, color=ABU, linewidth=1.0, linestyle=":")
_ = ax.text(1.1, 0.88, r"$\mathrm{BF}_{01} = 1$", fontsize=7, color=ABU,
            va="top")
m = t.dropna(subset=["bobot"])
_ = ax.plot(m["bobot"], m["bf"], "o", color=BATA, markersize=5, zorder=4)
for _, r in m.iterrows():
    teks = f"{r['bobot']:,.0f}".replace(",", ".")
    _ = ax.annotate(teks, (r["bobot"], r["bf"]), xytext=(0, 7),
                    textcoords="offset points", ha="center",
                    fontsize=7, color=BATA)
ax.set_xscale("log")
ax.set_yscale("log")
ax.set_xlabel("Bobot prior $H_1$ (pengamatan khayal)")
ax.set_ylabel(r"$\mathrm{BF}_{01}$")
ax.set_ylim(0.7, 20)
ax.set_yticks([1, 2, 5, 10])
ax.set_yticklabels(["1", "2", "5", "10"])
ax.minorticks_off()
ax.set_xticks([1, 10, 100, 1000, 10000])
ax.set_xticklabels(["1", "10", "100", "1.000", "10.000"])
tampil(fig, "bab15-kepekaan-bf")

# ---- fig-savage-dickey ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, ABU

gaya()
d = pd.read_parquet("data-gambar/bab15-savage-dickey.parquet")
t0 = d["theta0"].iloc[0]
fig, ax = plt.subplots(figsize=(5.2, 2.8))
_ = ax.plot(100 * d["theta"], d["prior"], color=SAWO, linewidth=2,
            label="Prior seragam")
_ = ax.plot(100 * d["theta"], d["posterior"], color=TOSKA, linewidth=2,
            label="Posterior")
_ = ax.axvline(100 * t0, color=ABU, linestyle="--", linewidth=1)
_ = ax.plot([100 * t0] * 2, [d["d_prior"].iloc[0], d["d_post"].iloc[0]],
            "o", color=ABU, markersize=5)
ax.set_xlabel("TPT kabupaten (%)")
ax.set_ylabel("Densitas")
koma_desimal(ax)
ax.legend(fontsize=8)
tampil(fig, "bab15-savage-dickey")

# ---- fig-rope ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, ABU, LEBAR
from gaya_gambar import label_panel

gaya()
d = pd.read_parquet("data-gambar/bab15-rope.parquet")
fig, axes = plt.subplots(3, 1, figsize=(LEBAR, 4.2), sharex=True)
for ax, (_, k) in zip(axes, d.groupby("urutan")):
    _ = ax.axvspan(100 * k["rope_bawah"].iloc[0],
                   100 * k["rope_atas"].iloc[0], color=ABU, alpha=0.2,
                   linewidth=0)
    _ = ax.plot(100 * k["theta"], k["densitas"], color=TOSKA,
                linewidth=1.8)
    tinggi = k["densitas"].max()
    _ = ax.plot([100 * k["bawah"].iloc[0], 100 * k["atas"].iloc[0]],
                [-0.06 * tinggi] * 2, color=TOSKA, linewidth=4,
                solid_capstyle="butt")
    ax.set_yticks([])
    ax.set_ylabel(k["survei"].iloc[0].strip(), fontsize=8)
axes[-1].set_xlabel("TPT kabupaten (%)")
koma_desimal(axes[-1], "x")
label_panel(axes)
fig.tight_layout()
tampil(fig, "bab15-rope")

# ---- fig-enam-kasus-15 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, ABU, BATA, LEBAR
from gaya_gambar import label_panel

gaya()
d = pd.read_parquet("data-gambar/bab15-enam-kasus.parquet")
nama = {"tolak": "Tolak", "terima": "Terima", "tunda": "Tunda"}
fig, axes = plt.subplots(3, 2, figsize=(LEBAR, 4.6), sharex=True)
for ax, (_, k) in zip(axes.flat, d.groupby("bagian")):
    _ = ax.axvspan(-1, 1, color=ABU, alpha=0.2, linewidth=0)
    _ = ax.axvline(0, color=BATA, linestyle="--", linewidth=1)
    _ = ax.plot(k["theta"], k["densitas"], color=TOSKA, linewidth=1.6)
    tinggi = k["densitas"].max()
    _ = ax.plot([k["bawah"].iloc[0], k["atas"].iloc[0]],
                [-0.08 * tinggi] * 2, color=TOSKA, linewidth=4,
                solid_capstyle="butt")
    ax.set_title(nama[k["keputusan"].iloc[0]], fontsize=8)
    ax.set_yticks([])
for ax in axes[-1]:
    ax.set_xlabel("Nilai parameter")
    koma_desimal(ax, "x")
label_panel(axes)
fig.tight_layout()
tampil(fig, "bab15-enam-kasus")
