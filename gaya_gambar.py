"""Gaya gambar bersama seri Statistika Bayesian.

Semua grafik data dibuat dengan matplotlib dan seaborn memakai modul ini agar
ketiga buku seragam. Angka yang digambar selalu dibaca dari berkas keluaran R
(folder data-gambar/); modul ini tidak menghitung apa pun.
"""
import logging
import os
import warnings
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib import font_manager
from matplotlib.ticker import FuncFormatter
import seaborn as sns

# Palet Buku 1 (sama dengan sampul)
TOSKA = "#0F3D3E"
SAWO = "#F2A541"
BATA = "#E4572E"
ABU = "#6B7280"
KREM = "#F7F3E3"
PALET = [TOSKA, SAWO, BATA, ABU, "#3D8B85", "#9C6644"]

# Palet Buku 2 (sama dengan sampul Buku 2): nila, biru langit, magenta
NILA = "#1B1B4B"
LANGIT = "#4CC9F0"
MAGENTA = "#F72585"
PALET_BUKU2 = [NILA, LANGIT, MAGENTA, ABU, "#7B6CF6", "#2A9D8F"]

# Palet Buku 3 (sama dengan sampul Buku 3): hijau hutan, kuning emas, hijau mint.
# EMAS dan MINT terang di atas putih: pakai untuk isian/pita; untuk garis tipis
# dan titik pakai EMAS_TUA dan MINT_TUA.
HUTAN = "#1E3B2F"
EMAS = "#FFC857"
MINT = "#7FD1AE"
EMAS_TUA = "#C98A0B"
MINT_TUA = "#2F8F6B"
PALET_BUKU3 = [HUTAN, EMAS_TUA, MINT_TUA, ABU, MINT, EMAS]

# Ukuran asli 5,2 in (132 mm); di PDF diperkecil ke lebar kolom teks 120 mm (faktor 0,91)
LEBAR = 5.2
TINGGI = 3.2

# Huruf gambar = huruf teks buku (keputusan 2026-11-11: huruf templat Springer,
# opsi "springer" skill buku-ajar): TeX Gyre Termes untuk label dan angka, TeX
# Gyre Termes Math untuk mathtext dan glif yang tidak ada di Termes (≤, ≈,
# huruf Yunani). Opsi dibaca dari harness/konfig.json lewat _bersama/huruf.py;
# variabel lingkungan BUKU_HURUF menimpa konfig (uji). Berkas OTF dibawa TeX Live.
_FON_CALON = [Path("/usr/share/texlive/texmf-dist/fonts/opentype/public/tex-gyre"),
              Path("/usr/share/texlive/texmf-dist/fonts/opentype/public/tex-gyre-math"),
              Path("/usr/share/texlive/texmf-dist/fonts/opentype/public/libertinus-fonts")]
_OTF_BAWAAN = {"regular": "texgyretermes-regular.otf", "italic": "texgyretermes-italic.otf",
               "bold": "texgyretermes-bold.otf", "bolditalic": "texgyretermes-bolditalic.otf",
               "math": "texgyretermes-math.otf"}


def _opsi_huruf():
    """Opsi huruf dari _bersama/huruf.py dan harness/konfig.json (None bila tidak ada)."""
    import importlib.util
    import json
    sini = Path(__file__).resolve().parent
    if not (sini / "huruf.py").exists():
        return None
    konfig = sini.parent / "harness" / "konfig.json"
    k = json.loads(konfig.read_text(encoding="utf-8")) if konfig.exists() else {}
    spek = importlib.util.spec_from_file_location("huruf", sini / "huruf.py")
    huruf = importlib.util.module_from_spec(spek)
    spek.loader.exec_module(huruf)
    return huruf.opsi(os.environ.get("BUKU_HURUF") or k.get("huruf", "springer"))


def _cari_otf(nama):
    import subprocess
    try:
        jalur = subprocess.run(["kpsewhich", nama], capture_output=True, text=True).stdout.strip()
        if jalur:
            return Path(jalur)
    except OSError:
        pass
    for p in _FON_CALON:
        if (p / nama).exists():
            return p / nama
    return None


def _daftarkan_fon():
    """Daftarkan OTF teks dan matematika opsi; kembalikan (keluarga teks,
    keluarga matematika)."""
    o = _opsi_huruf()
    otf = o["otf"] if o else _OTF_BAWAAN
    keluarga, kel_math, kami = "serif", None, set()
    for peran, berkas in otf.items():
        jalur = _cari_otf(berkas)
        if jalur is None:
            continue
        font_manager.fontManager.addfont(str(jalur))
        kami.add(str(jalur))
        nama = font_manager.FontProperties(fname=str(jalur)).get_name()
        if peran == "regular":
            keluarga = nama
        elif peran == "math":
            kel_math = nama
    # Hanya berkas opsi yang boleh dipilih untuk nama keluarga itu
    font_manager.fontManager.ttflist = [
        f for f in font_manager.fontManager.ttflist
        if f.name not in {keluarga, kel_math} or f.fname in kami]
    return keluarga, kel_math


def _ukuran_dari_huruf_opsi():
    """mathtext custom mengambil varian ukuran simbol (akar, kurung besar) dari
    huruf cadangan STIX meskipun huruf matematika opsi punya glifnya; glif
    diambil dari huruf opsi satu ukuran saja (cukup untuk label gambar). API
    privat matplotlib: dilewati bila berubah."""
    try:
        from matplotlib import _mathtext
        _mathtext.UnicodeFonts.get_sized_alternatives_for_symbol = \
            lambda self, fontname, sym: [(fontname, sym)]
    except (ImportError, AttributeError):
        pass


def gaya(palet=None):
    """Terapkan tema seaborn dan rcParams seri (palet bawaan: Buku 1)."""
    logging.getLogger("matplotlib.font_manager").setLevel(logging.ERROR)
    warnings.filterwarnings("ignore")
    keluarga, kel_math = _daftarkan_fon()
    # Glif yang tidak ada di huruf teks (≤, ≈, huruf Yunani) diambil dari huruf
    # matematika opsi, bukan DejaVu bawaan matplotlib.
    daftar = [keluarga] + ([kel_math] if kel_math else [])
    _ukuran_dari_huruf_opsi()
    sns.set_theme(style="whitegrid", palette=palet or PALET, font=keluarga)
    plt.rcParams.update({
        "figure.figsize": (LEBAR, TINGGI),
        "figure.dpi": 150,
        "axes.edgecolor": ABU,
        "axes.labelcolor": "#222222",
        # Ukuran ditetapkan untuk Libertinus (dinaikkan ±8% dari Pagella);
        # dipertahankan untuk Termes agar tata letak gambar tidak berubah.
        "axes.titlesize": 11.5,
        "axes.labelsize": 11,
        "xtick.labelsize": 9.5,
        "ytick.labelsize": 9.5,
        "legend.fontsize": 9.5,
        "legend.frameon": False,
        "grid.color": "#E5E7EB",
        "axes.spines.top": False,
        "axes.spines.right": False,
        "font.family": daftar,
        "font.serif": daftar,
        "font.cursive": daftar,
        "font.fantasy": daftar,
        "mathtext.fontset": "custom",
        "mathtext.rm": kel_math or keluarga,
        "mathtext.it": keluarga + ":italic",
        "mathtext.bf": keluarga + ":bold",
        "mathtext.sf": keluarga,
        "mathtext.tt": keluarga,
        "mathtext.cal": keluarga + ":italic",
        # Cadangan STIX hanya untuk glif yang tidak ada di Termes/Termes Math;
        # G-HURUF menandai bila STIXGeneral ikut tersemat.
        "mathtext.fallback": "stix",
        # Huruf OTF-CFF (TeX Gyre) salah disematkan mode Type 42 (TrueType),
        # jadi huruf gambar disematkan sebagai Type 3.
        "pdf.fonttype": 3,
    })


def _koma(x, _pos=None):
    teks = f"{x:g}"
    return teks.replace("-", "−").replace(".", ",")


def koma_desimal(ax, sumbu="xy"):
    """Tampilkan desimal dengan koma (EYD V) pada sumbu yang dipilih."""
    if "x" in sumbu:
        ax.xaxis.set_major_formatter(FuncFormatter(_koma))
    if "y" in sumbu:
        ax.yaxis.set_major_formatter(FuncFormatter(_koma))


def tampil(fig, nama, folder="gambar"):
    """Simpan gambar (PDF dan PNG) lalu tampilkan.

    Di dalam Quarto, plt.show() ditangkap knitr sebagai gambar bab.
    Dijalankan mandiri (skrip lampiran), gambar tersimpan di folder `gambar/`.
    """
    os.makedirs(folder, exist_ok=True)
    fig.tight_layout()
    fig.savefig(os.path.join(folder, f"{nama}.pdf"))
    fig.savefig(os.path.join(folder, f"{nama}.png"), dpi=300)
    plt.show()
    plt.close(fig)


def label_panel(axes, mulai=0, x=-0.02, y=1.02):
    """Beri label (a), (b), (c), ... di pojok kiri atas setiap panel.

    Gaya seri: gambar berpanel banyak selalu berlabel huruf, dan keterangan
    gambar menyebut isi setiap huruf. Label diletakkan sedikit di luar
    pojok kiri atas sumbu sehingga tidak bertabrakan dengan judul panel.
    Posisi (x, y) dalam koordinat sumbu dapat digeser bila label menimpa
    angka sumbu atau isi panel.
    """
    import numpy as _np
    for i, ax in enumerate(_np.ravel(axes)):
        ax.text(x, y, f"({chr(97 + mulai + i)})", transform=ax.transAxes,
                ha="right", va="bottom", fontsize=11.5, fontweight="bold",
                color="#222222")
