"""Renk denetimi: OKLab uzaklığı (ΔE × 100), renk körlüğü benzetimi (Machado, Oliveira ve Fernandes 2009,
şiddet 1.0; doğrusal sRGB'de) ve gri tonlama açıklık farkı (OKLab L × 100).

Kullanım: from renk_denetim import cift_tablosu; cift_tablosu({"ad": "#RRGGBB", ...}, [("ad1", "ad2"), ...])
"""
import math

MACHADO = {
    "deuteranopi": ((0.367322, 0.860646, -0.227968), (0.280085, 0.672501, 0.047413), (-0.011820, 0.042940, 0.968881)),
    "protanopi": ((0.152286, 1.052583, -0.204868), (0.114503, 0.786281, 0.099216), (-0.003882, -0.048116, 1.051998)),
    "tritanopi": ((1.255528, -0.076749, -0.178779), (-0.078411, 0.930809, 0.147602), (0.004733, 0.691367, 0.303900)),
}


def _dogrusal(c):
    return c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4


def hex_rgb(h):
    return tuple(_dogrusal(int(h[i:i + 2], 16) / 255) for i in (1, 3, 5))


def oklab(rgb):
    r, g, b = rgb
    l = 0.4122214708 * r + 0.5363325363 * g + 0.0514459929 * b
    m = 0.2119034982 * r + 0.6806995451 * g + 0.1073969566 * b
    s = 0.0883024619 * r + 0.2817188376 * g + 0.6299787005 * b
    l, m, s = (math.copysign(abs(v) ** (1 / 3), v) for v in (l, m, s))
    return (0.2104542553 * l + 0.7936177850 * m - 0.0040720468 * s,
            1.9779984951 * l - 2.4285922050 * m + 0.4505937099 * s,
            0.0259040371 * l + 0.7827717662 * m - 0.8086757660 * s)


def benzet(rgb, tur):
    if tur == "normal":
        return rgb
    M = MACHADO[tur]
    return tuple(min(max(sum(M[i][j] * rgb[j] for j in range(3)), 0.0), 1.0) for i in range(3))


def gri(rgb):
    y = 0.2126 * rgb[0] + 0.7152 * rgb[1] + 0.0722 * rgb[2]
    return (y, y, y)


def de(h1, h2, tur="normal"):
    a, b = hex_rgb(h1), hex_rgb(h2)
    if tur == "gri":
        return 100 * abs(oklab(gri(a))[0] - oklab(gri(b))[0])
    p, q = oklab(benzet(a, tur)), oklab(benzet(b, tur))
    return 100 * math.dist(p, q)


TURLER = ("normal", "deuteranopi", "protanopi", "tritanopi", "gri")


def cift_tablosu(renkler, ciftler):
    satir = []
    for x, y in ciftler:
        d = {t: round(de(renkler[x], renkler[y], t), 1) for t in TURLER}
        d.update(cift=f"{x}–{y}", en_kucuk_cvd=min(d["deuteranopi"], d["protanopi"], d["tritanopi"]))
        satir.append(d)
    return satir


def L(h):
    return 100 * oklab(hex_rgb(h))[0]


def kontrast(h1, h2="#FFFFFF"):
    def y(h):
        r, g, b = hex_rgb(h)
        return 0.2126 * r + 0.7152 * g + 0.0722 * b
    a, b = sorted((y(h1), y(h2)), reverse=True)
    return (a + 0.05) / (b + 0.05)
