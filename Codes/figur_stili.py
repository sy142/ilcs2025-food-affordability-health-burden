"""Tek stil kaynağı: yazı ailesi, palet, yazı boyutları, çizgi kalınlıkları, figür genişlikleri,
kategori-renk eşlemesi, etiketler ve kayıt. Bütün figürler bunu kullanır.

Renkler OKLCH (L, C, h) değerlerinden üretilir; sRGB dışına taşan ton yalnız kromadan kısılır.
Yazı ailesi Codes/fonts/ altından kaydedilir (OFL lisansı aynı klasörde); sistem fontuna güvenilmez.
"""
import json
import math
from pathlib import Path

import matplotlib as mpl

mpl.use("Agg")
import matplotlib.pyplot as plt
from matplotlib import font_manager
from PIL import Image

import sayi_bicim

try:
    import word_dogal
except ImportError:
    word_dogal = None

KOK = Path(__file__).resolve().parents[1]
VERI = KOK / "R_Data ve Python Data" / "figur_verileri"
if not VERI.is_dir():
    VERI = KOK / "Results" / "figur_verileri"
FIG = KOK / "Figures"
FIG_EK = FIG / "Supplementary"
FONT = KOK / "Codes" / "fonts"

CM = 1 / 2.54
TAM_CM = 17.4
SUTUN_CM = 13.8
TAM = TAM_CM * CM
SUTUN = SUTUN_CM * CM

DERGI = {"en_kucuk": 7.0, "panel_buyuk_harf": False}
S_KUCUK = DERGI["en_kucuk"]
S_ORTA = S_KUCUK + 1.0


def oklch(L, C, h):
    c = C
    while True:
        a, b = c * math.cos(math.radians(h)), c * math.sin(math.radians(h))
        l_ = L + 0.3963377774 * a + 0.2158037573 * b
        m_ = L - 0.1055613458 * a - 0.0638541728 * b
        s_ = L - 0.0894841775 * a - 1.2914855480 * b
        l, m, s = l_ ** 3, m_ ** 3, s_ ** 3
        rgb = (4.0767416621 * l - 3.3077115913 * m + 0.2309699292 * s,
               -1.2684380046 * l + 2.6097574011 * m - 0.3413193965 * s,
               -0.0041960863 * l - 0.7034186147 * m + 1.7076147010 * s)
        if all(-1e-6 <= v <= 1 + 1e-6 for v in rgb) or c <= 0:
            break
        c -= 0.002
    out = []
    for v in rgb:
        v = min(max(v, 0.0), 1.0)
        v = 12.92 * v if v <= 0.0031308 else 1.055 * v ** (1 / 2.4) - 0.055
        out.append(round(v * 255))
    return "#%02X%02X%02X" % tuple(out)


def karistir(renk, oran):
    r = [int(renk[i:i + 2], 16) for i in (1, 3, 5)]
    return "#" + "".join(f"{round(255 - (255 - c) * oran):02X}" for c in r)


SISTEM = "Public Sans (tablo rakamlı) ve 'Canlı' palet: kobalt ve mandalina karşılanabilirlik çifti, menekşe şiddet rampası, macenta, kehribar ve yeşim besin tonları, nötr griler"
AILE = "Public Sans Tab"
DIZIN = "publicsans"
AGIR = "semibold"
A0 = oklch(0.48, 0.15, 252)
A1 = oklch(0.69, 0.17, 50)
SIDDET = [oklch(0.85, 0.06, 290), oklch(0.63, 0.13, 292), oklch(0.42, 0.15, 295)]
GIDA_RAMPA = {
    "et_tavuk_balik_siklik": [oklch(0.85, 0.06, 355), oklch(0.64, 0.15, 355), oklch(0.43, 0.16, 355)],
    "meyve_siklik": [oklch(0.92, 0.06, 78), oklch(0.81, 0.15, 78), oklch(0.66, 0.15, 78)],
    "sebze_siklik": [oklch(0.89, 0.06, 165), oklch(0.71, 0.13, 165), oklch(0.53, 0.12, 165)],
}
GIDA_ARA = {"et_tavuk_balik_siklik": oklch(0.745, 0.105, 355), "meyve_siklik": oklch(0.865, 0.105, 78), "sebze_siklik": oklch(0.80, 0.095, 165)}
GIDA_RENK = {g: r[2] for g, r in GIDA_RAMPA.items()}
GRUP_RENK = {"yas3": oklch(0.77, 0.11, 215), "kronik": oklch(0.42, 0.08, 205), "gali": oklch(0.62, 0.14, 292), "gelir1": oklch(0.40, 0.05, 60)}
RAMPA = [oklch(L, C, 252) for L, C in zip([0.86, 0.74, 0.62, 0.50, 0.38], [0.05, 0.09, 0.13, 0.15, 0.13])]
MUREKKEP = oklch(0.24, 0.012, 260)
IKINCIL = oklch(0.47, 0.012, 260)
REFERANS = oklch(0.66, 0.008, 260)
IZGARA = oklch(0.93, 0.004, 260)
CIZGI = 0.75
INCE = 0.5
EKSEN = 0.5
BAGLANTI = 0.6
ISARET = 3.4
ISARET_KENAR = 0.8
KESIK = (0, (2.5, 2.0))
CUBUK_CM = 0.26
A_DOLU = {0: False, 1: True}

ET = json.loads((KOK / "Codes" / "etiketler.json").read_text(encoding="utf-8"))
OGE = json.loads((KOK / "Codes" / "oge_sirasi.json").read_text(encoding="utf-8"))

A_RENK = {0: A0, 1: A1}
A_AD = {int(k): v for k, v in ET["karsilanabilirlik"].items()}
def siklik_renk(gida, k):
    return GIDA_RAMPA[gida][int(k) - 1]


def eksi(x, ondalik=1):
    s = f"{abs(x):.{ondalik}f}"
    return ("−" + s) if x < 0 and float(s) != 0 else s


def tam_sayi(n):
    return sayi_bicim.tam_sayi(n)


def sayi(x, d=1):
    return sayi_bicim.sayi(x, d)


def stil_kur():
    for p in sorted((FONT / DIZIN).glob("*Tab-*.ttf")):
        font_manager.fontManager.addfont(str(p))
    for agirlik in ("normal", AGIR):
        yol = font_manager.findfont(font_manager.FontProperties(family=AILE, weight=agirlik), fallback_to_default=False)
        if not Path(yol).name.startswith(AILE.replace(" ", "")):
            raise SystemExit("yazı ailesi bulunamadı: %s (%s)" % (AILE, agirlik))
    mpl.rcParams.update({
        "font.family": AILE, "font.size": S_KUCUK, "axes.labelsize": S_KUCUK, "axes.titlesize": S_ORTA,
        "xtick.labelsize": S_KUCUK, "ytick.labelsize": S_KUCUK, "legend.fontsize": S_KUCUK,
        "axes.edgecolor": IKINCIL, "axes.labelcolor": MUREKKEP, "axes.linewidth": EKSEN,
        "xtick.color": IKINCIL, "ytick.color": IKINCIL, "xtick.labelcolor": IKINCIL, "ytick.labelcolor": IKINCIL,
        "xtick.major.width": EKSEN, "ytick.major.width": EKSEN, "xtick.major.size": 2.0, "ytick.major.size": 2.0,
        "xtick.major.pad": 2.0, "ytick.major.pad": 2.0, "axes.labelpad": 3.0, "text.color": MUREKKEP,
        "axes.spines.top": True, "axes.spines.right": True, "axes.grid": False, "legend.frameon": False,
        "axes.facecolor": "white", "figure.facecolor": "white", "savefig.facecolor": "white",
        "pdf.fonttype": 42, "ps.fonttype": 42, "svg.fonttype": "none", "axes.unicode_minus": True,
        "figure.dpi": 100, "savefig.dpi": 600, "lines.solid_capstyle": "butt", "mathtext.default": "regular",
    })


def panel_harfi(fig, x, y, harf):
    h = harf.upper() if DERGI["panel_buyuk_harf"] else harf
    fig.text(x, y, f"({h})", fontsize=S_ORTA, fontweight=AGIR, color=MUREKKEP, ha="left", va="baseline")


def numara(icerik):
    no = OGE["figurler"].get(icerik)
    if no is None:
        raise SystemExit("Codes/oge_sirasi.json içinde figür yok: %s" % icerik)
    return no


def dosya_adi(icerik):
    return numara(icerik).replace(" ", "") + "_" + icerik


def cercevele(fig):
    for ax in fig.axes:
        if not ax.axison:
            continue
        xr = getattr(ax, "cerceve_x", ax.get_xlim())
        for yan in ("left", "right", "bottom", "top"):
            ax.spines[yan].set_visible(True)
            if yan == "right" and hasattr(ax, "cerceve_x"):
                ax.spines[yan].set_position(("data", xr[1]))
            ax.spines[yan].set_bounds(*(ax.get_ylim() if yan in ("left", "right") else xr))
            ax.spines[yan].set_zorder(6)


def kaydet(fig, icerik):
    no = numara(icerik)
    cercevele(fig)
    klasor = FIG_EK if no.startswith("Figure S") else FIG
    klasor.mkdir(parents=True, exist_ok=True)
    for eski in klasor.glob("Figure*_" + icerik + ".*"):
        if not eski.name.startswith(dosya_adi(icerik) + "."):
            eski.unlink()
    taban = klasor / dosya_adi(icerik)
    fig.savefig(taban.with_suffix(".png"), dpi=600, metadata={"Software": None})
    with Image.open(taban.with_suffix(".png")) as im:
        rgb = im.convert("RGB")
    rgb.save(taban.with_suffix(".png"), dpi=(600, 600), optimize=True)
    rgb.save(taban.with_suffix(".tiff"), dpi=(600, 600), compression="tiff_lzw")
    fig.savefig(taban.with_suffix(".pdf"), metadata={"Creator": None, "Producer": None, "CreationDate": None})
    plt.close(fig)
    dosyalar = [taban.with_suffix(u) for u in (".png", ".tiff", ".pdf")]
    for yol in (dosyalar if word_dogal is not None else []):
        durum = word_dogal.gorsel_temizle(str(yol))
        if "izi var" in durum:
            raise SystemExit("%s: %s" % (yol.name, durum))
    return dosyalar
