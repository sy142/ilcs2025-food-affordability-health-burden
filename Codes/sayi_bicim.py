"""Sayı yazımı: R tarafındaki Codes/sayi_bicim.R ile aynı kurallar.

- Ondalık ayırıcı nokta, baştaki sıfır yazılır (0.167).
- Tam kısmı 4 basamaklı sayıda binlik ayırıcı yok (1000, 7587); 5 basamaktan itibaren virgül (10,000).
- Eksi işareti U+2212.
- Aralık: en dash (U+2013); uçlardan biri negatifse "to".
- Boş değeri (fark 0, oran 1) dışlayan aralıkta o değere yuvarlanan uç, farklı basamak görünene kadar uzatılır (−0.03; 1.0002).
- Yuvarlama: sayının 15 anlamlı basamaklı ondalık gösterimi d basamağa yarıdan uzağa yuvarlanır (0.0425 -> 0.043, 0.05 -> 0.1).
  R tarafı (sayi_bicim.R) aynı algoritmayı kullanır; iki dil ve iki platform aynı metni verir (analiz.R başta sınar).
"""
import math

EKSI = "−"
CIZGI = "–"


def _bos_mu(x):
    try:
        return x is None or math.isnan(float(x))
    except (TypeError, ValueError):
        return True


def _yuvarla(x, d):
    """15 anlamlı basamaklı ondalık gösterimin d basamağa yarıdan uzağa yuvarlanması; R tarafındaki yuvarla() ile aynı algoritma."""
    x = float(x)
    if x == 0 or not math.isfinite(x):
        return 0.0 if x == 0 else x
    s = f"{abs(x):.14e}"
    rakam = s[0] + s[2:16]
    k = int(s[17:]) + 1 + d
    if k >= 15:
        r = float(s)
    elif k < 0:
        r = 0.0
    else:
        tut = int(rakam[:k]) if k > 0 else 0
        if int(rakam[k]) >= 5:
            tut += 1
        r = tut / 10 ** d
    return math.copysign(r, x) if r != 0 else 0.0


def sayi(x, d=1):
    if _bos_mu(x):
        return ""
    r = _yuvarla(x, d)
    if r == 0:
        r = 0.0
    govde = f"{abs(r):.{d}f}"
    tam = govde.split(".")[0]
    if len(tam) >= 5:
        govde = f"{abs(r):,.{d}f}"
    return (EKSI if r < 0 else "") + govde


def tam_sayi(n):
    return sayi(n, 0)


def _sinir(x, d, kapsar, bos=0):
    dd = d
    if not kapsar and x != bos:
        while _yuvarla(x, dd) == bos and dd < d + 6:
            dd += 1
    return sayi(x, dd), _yuvarla(x, dd)


def aralik(l, u, d=1, bos=0):
    """Aralık boş değeri (fark için 0, oran için 1) dışlıyorsa o değere yuvarlanan uç, farklı basamak görünene kadar uzatılır."""
    if _bos_mu(l) or _bos_mu(u):
        return ""
    l, u = float(l), float(u)
    kapsar = l <= bos <= u
    ls, lr = _sinir(l, d, kapsar, bos)
    us, ur = _sinir(u, d, kapsar, bos)
    negatif = lr < 0 or ur < 0
    return f"{ls}{' to ' if negatif else CIZGI}{us}"


def tahmin_ga(e, l, u, d=1, bos=0):
    if _bos_mu(e):
        return ""
    return f"{sayi(e, d)} ({aralik(l, u, d, bos)})"


def eksen_bicimleyici(d=0, yuzde=False):
    """matplotlib eksen etiketleri için: aynı kural, isteğe bağlı % işareti."""
    from matplotlib.ticker import FuncFormatter

    return FuncFormatter(lambda v, _p: sayi(v, d) + ("%" if yuzde else ""))


SINAMA = [0.05, -0.05, 0.45, 1.05, 0.0425, 0.155, -0.155, 9.995, 0.0049, -0.0349, 1234.5, 12345.65, 0.95, 99.95, 2.675, 0.125, 1.0002, -2.5]


def sinama_metni():
    """R ile karşılaştırma için: her değer 0-3 basamakta sayi() ve tahmin_ga ile aralik örnekleri."""
    out = [sayi(x, d) for x in SINAMA for d in (0, 1, 2, 3)]
    out += [aralik(-3.05, -0.029, 1), aralik(0.0425, 1.0002, 2, 1), aralik(-0.05, 0.05, 1), tahmin_ga(0.0425, 0.0049, 0.155, 2)]
    return out


if __name__ == "__main__":
    import sys

    sys.stdout.reconfigure(encoding="utf-8")
    print(chr(10).join(sinama_metni()))
