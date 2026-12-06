"""Kode gambar bab07 (Python: matplotlib dan seaborn).

Jalankan setelah bab07.R: skrip R menulis data ke data-gambar/,
skrip ini hanya membaca data itu dan menggambar."""

# ---- fig-elisitasi ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA

gaya()
d = pd.read_parquet("data-gambar/bab07-elisitasi.parquet")
g = pd.read_parquet("data-gambar/bab07-elisitasi-garis.parquet")
fig, ax = plt.subplots()
_ = ax.scatter(d["z_geser"], d["kuantil"], color=BATA, s=24,
               label="Jawaban pakar")
_ = ax.plot(g["z"], g["kuantil"], color=TOSKA, linewidth=2,
            label="Garis regresi")
ax.set_xlabel("Kuantil normal baku $z$")
ax.set_ylabel("Tambahan upah per tahun sekolah (%)")
koma_desimal(ax, "x")
ax.legend()
tampil(fig, "bab07-elisitasi")

# ---- fig-reparam ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO, BATA

gaya()
d = pd.read_parquet("data-gambar/bab07-reparam.parquet")
fig, sumbu = plt.subplots(1, 3, figsize=(LEBAR, 2.4))
for ax, kolom, warna, judul in [
        (sumbu[0], "theta", SAWO, r"$\theta$"),
        (sumbu[1], "kuadrat", BATA, r"$\theta^2$"),
        (sumbu[2], "logit", TOSKA, r"logit $\theta$")]:
    _ = ax.hist(d[kolom], bins=40, density=True, color=warna,
                alpha=0.8)
    ax.set_title(judul)
    ax.set_yticks([])
    koma_desimal(ax, "x")
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab07-reparam")

# ---- fig-prior-nol ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, BATA, ABU

gaya()
d = pd.read_parquet("data-gambar/bab07-prior-nol.parquet")
fig, ax = plt.subplots()
for nama, warna in [("seragam (0; 0,06)", BATA), ("Beta(2, 30)", TOSKA)]:
    k = d[d["prior"] == nama]
    _ = ax.plot(k["theta"], k["densitas"], color=warna, linewidth=2,
                label=f"Posterior dari prior {nama}")
_ = ax.axvline(d["p_sampel"].iloc[0], color=ABU, linestyle="--",
               linewidth=1)
ax.set_xlim(0, 0.2)
ax.set_xlabel(r"Tingkat pengangguran $\theta$")
ax.set_ylabel("Densitas posterior")
koma_desimal(ax, "x")
ax.legend()
tampil(fig, "bab07-prior-nol")

# ---- fig-data-semu-07 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, TOSKA, SAWO

gaya()
d = pd.read_parquet("data-gambar/bab07-data-semu.parquet")
fig, ax = plt.subplots()
y = range(len(d))[::-1]
_ = ax.barh(list(y), 100 * d["bobot"], color=SAWO,
            label="Prior (pengamatan khayal)")
_ = ax.barh(list(y), 100 * (1 - d["bobot"]), left=100 * d["bobot"],
            color=TOSKA, label="Data")
ax.set_yticks(list(y))
ax.set_yticklabels(d["etiket"])
ax.set_xlim(0, 100)
ax.set_xlabel("Bagian dari seluruh informasi (%)")
koma_desimal(ax, "x")
ax.legend(loc="upper center", bbox_to_anchor=(0.5, 1.12), ncol=2,
          frameon=False)
tampil(fig, "bab07-data-semu")

# ---- fig-prior-campuran-07 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, LEBAR, label_panel
from gaya_gambar import TOSKA, SAWO

gaya()
d = pd.read_parquet("data-gambar/bab07-prior-campuran.parquet")
fig, sumbu = plt.subplots(1, 2, figsize=(LEBAR, 2.4), sharey=True)
for ax, jenis in zip(sumbu, ["prior", "posterior"]):
    for sumber, warna, gaya_garis in [("campuran dua beta", TOSKA, "-"),
                                      ("satu beta", SAWO, "--")]:
        k = d[(d["jenis"] == jenis) & (d["sumber"] == sumber)]
        _ = ax.plot(k["theta"], k["densitas"], color=warna,
                    linestyle=gaya_garis, linewidth=1.8, label=sumber)
    ax.set_xlim(0, 0.2)
    ax.set_xlabel(r"TPT kecamatan $\theta$")
    koma_desimal(ax, "x")
sumbu[0].set_ylabel("Densitas")
sumbu[0].legend()
label_panel(sumbu)
fig.tight_layout()
tampil(fig, "bab07-prior-campuran")

# ---- fig-lima-prior-07 ----
import sys
sys.path[:0] = ["../_bersama", "."]
import pandas as pd
import matplotlib.pyplot as plt
from gaya_gambar import gaya, tampil, koma_desimal, PALET

gaya()
d = pd.read_parquet("data-gambar/bab07-lima-prior.parquet")
fig, ax = plt.subplots()
for warna, (nama, k) in zip(PALET, d.groupby("prior", sort=False)):
    _ = ax.plot(k["theta"], k["densitas"], color=warna, linewidth=1.8,
                label=nama)
batas = d[~d["prior"].isin(["Seragam", "Jeffreys"])]["densitas"].max()
ax.set_ylim(0, 1.08 * batas)
ax.set_xlabel(r"Tingkat pengangguran $\theta$")
ax.set_ylabel("Densitas prior")
koma_desimal(ax, "x")
ax.legend(fontsize=8)
tampil(fig, "bab07-lima-prior")
