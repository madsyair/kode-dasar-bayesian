"""Kode gambar bab09 (Python: matplotlib dan seaborn).

Jalankan setelah bab09.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-tiga-titik ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO, BATA
from gaya_gambar import ABU

gaya()
d = pd.read_parquet("data-gambar/bab09-tiga-titik.parquet")
g = pd.read_parquet("data-gambar/bab09-tiga-titik-garis.parquet")
fig, ax = plt.subplots()
_ = ax.plot(d["theta"], d["densitas"], color=TOSKA, linewidth=2)
_ = ax.fill_between(d["theta"], d["densitas"], color=TOSKA, alpha=0.15)
for (_, r), warna, gaya_g in zip(g.iterrows(), [BATA, SAWO, ABU],
                                 ["-", "--", ":"]):
    _ = ax.axvline(r["nilai"], color=warna, linestyle=gaya_g,
                   linewidth=1.6, label=r["nama"])
ax.set_xlabel(r"Tingkat pengangguran $\theta$")
ax.set_ylabel("Densitas posterior")
koma_desimal(ax, "x")
ax.legend()
tampil(fig, "bab09-tiga-titik")

# ---- fig-selang-nol-satu-09 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab09-selang-nol-satu.parquet")
fig, sumbu = plt.subplots(1, 3, figsize=(LEBAR, 2.4), sharey=True)
for ax, (h, k) in zip(sumbu, d.groupby("h", sort=False)):
    e = k["terbaik"].iloc[0]
    dalam = (k["theta"] >= e - h) & (k["theta"] <= e + h)
    _ = ax.plot(k["theta"], k["densitas"], color=TOSKA, linewidth=1.8)
    _ = ax.fill_between(k["theta"], 0, k["densitas"], where=dalam,
                        color=SAWO, alpha=0.7)
    _ = ax.axvline(k["modus"].iloc[0], color=BATA, linestyle="--",
                   linewidth=1.2)
    ax.set_title(f"h = {100 * h:g} poin".replace(".", ","), fontsize=8)
    ax.set_xlabel(r"$\theta$")
    ax.set_yticks([])
    koma_desimal(ax, "x")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab09-selang-nol-satu")

# ---- fig-kerugian ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab09-kerugian.parquet")
fig, sumbu = plt.subplots(1, 3, figsize=(LEBAR, 2.4))
for ax, kolom, warna, judul in [
        (sumbu[0], "kuadrat", TOSKA, "Kuadrat"),
        (sumbu[1], "mutlak", SAWO, "Mutlak"),
        (sumbu[2], "tak_simetris", BATA, "Tak simetris (3 : 1)")]:
    _ = ax.plot(d["est"], d[kolom], color=warna, linewidth=1.8)
    i = d[kolom].idxmin()
    _ = ax.plot(d["est"][i], d[kolom][i], "o", color=warna)
    ax.set_title(judul)
    ax.set_xlabel(r"$\hat{\theta}$")
    ax.set_yticks([])
    koma_desimal(ax, "x")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab09-kerugian")

# ---- fig-hpd-sentral-09 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab09-hpd-sentral.parquet")
u = pd.read_parquet("data-gambar/bab09-hpd-sentral-ujung.parquet")
fig, sumbu = plt.subplots(1, 2, sharey=True, figsize=(LEBAR, 2.6))
for ax, kolom, warna, judul in [(sumbu[0], "sentral", SAWO, "Sentral"),
                                (sumbu[1], "hpd", BATA, "HPD")]:
    _ = ax.plot(d["theta"], d["densitas"], color=TOSKA, linewidth=1.8)
    _ = ax.fill_between(d["theta"], d["densitas"], where=d[kolom],
                        color=warna, alpha=0.5)
    k = u[u["jenis"] == kolom]
    _ = ax.plot(k["theta"], k["densitas"], "o", color=ABU, markersize=4)
    for _, r in k.iterrows():
        _ = ax.axhline(r["densitas"], color=ABU, linestyle=":",
                       linewidth=0.9)
    ax.set_title(judul)
    ax.set_xlabel(r"$\theta$")
    koma_desimal(ax)
sumbu[0].set_ylabel("Densitas posterior")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab09-hpd-sentral")

# ---- fig-bimodal ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab09-bimodal.parquet")
fig, sumbu = plt.subplots(1, 2, sharey=True, figsize=(LEBAR, 2.6))
for ax, kolom, warna, judul in [(sumbu[0], "sentral", SAWO, "Sentral"),
                                (sumbu[1], "hpd", BATA, "HPD")]:
    _ = ax.plot(d["theta"], d["densitas"], color=TOSKA, linewidth=1.8)
    _ = ax.fill_between(d["theta"], d["densitas"], where=d[kolom],
                        color=warna, alpha=0.5)
    ax.set_title(judul)
    ax.set_xlabel(r"$\theta$")
    ax.set_yticks([])
    koma_desimal(ax, "x")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab09-bimodal")

# ---- fig-taylor-09 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab09-taylor.parquet")
fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, 2.8))
for ax, (n, k) in zip(sumbu, d.groupby("n")):
    _ = ax.plot(k["theta"], k["ln_posterior"], color=TOSKA, linewidth=1.8,
                label="Ln posterior")
    _ = ax.plot(k["theta"], k["parabola"], color=BATA, linestyle="--",
                linewidth=1.4, label="Parabola")
    ax.set_ylim(-8, 0.5)
    ax.set_xlabel(r"$\theta$")
    koma_desimal(ax, "x")
sumbu[0].set_ylabel("Ln posterior relatif")
sumbu[0].legend(fontsize=7, loc="lower center")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab09-taylor")

# ---- fig-asimtotik ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab09-asimtotik.parquet")
fig, sumbu = plt.subplots(2, 2, figsize=(LEBAR, 4.2))
for ax, (n, k) in zip(sumbu.flat, d.groupby("n")):
    _ = ax.plot(k["theta"], k["posterior"], color=TOSKA, linewidth=1.8)
    _ = ax.plot(k["theta"], k["hampiran"], color=BATA, linestyle="--",
                linewidth=1.4)
    _ = ax.axvline(k["tpt0"].iloc[0], color=ABU, linewidth=1)
    ax.set_title(f"n = {int(n):,}".replace(",", "."))
    ax.set_yticks([])
    koma_desimal(ax, "x")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab09-asimtotik")
