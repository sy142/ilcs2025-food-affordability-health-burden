"""Makale figürleri. İçerik adıyla üretilir; numara ve dosya adı Codes/oge_sirasi.json'dan gelir.

Kullanım (proje kökünden): python Codes/figurler.py [içerik_adı ...]
Figür kodu veri hesaplamaz: yalnız analiz.R ve kesif.R'nin yazdığı toplulaştırılmış dosyaları okur.
Stil (yazı ailesi, palet, boyutlar) Codes/figur_stili.py, figür içi metin Codes/etiketler.json.
"""
import json
import math
import sys

import pandas as pd
from matplotlib.lines import Line2D
from matplotlib.patches import Rectangle

import figur_stili as st

ET = st.ET
plt = st.plt


def oku(ad):
    return pd.read_csv(st.VERI / ad)


def var_mi(ad):
    return (st.VERI / ad).exists()


def sayilar():
    return json.loads((st.VERI / "sayilar.json").read_text(encoding="utf-8"))


def eksen_cm(fig, W, H, x, y, w, h):
    return fig.add_axes([x / W, y / H, w / W, h / H])


def sade(ax, sol=True, alt=True):
    ax.spines["left"].set_visible(sol)
    ax.spines["bottom"].set_visible(alt)
    if not sol:
        ax.tick_params(axis="y", length=0)
    if not alt:
        ax.tick_params(axis="x", length=0)


def x_eksen(ax, ticks, etiket=None, baslik=None, ondalik=0):
    ax.set_xticks(ticks)
    ax.set_xticklabels(etiket if etiket is not None else [st.eksi(t, ondalik) for t in ticks])
    ax.spines["bottom"].set_bounds(ticks[0], ticks[-1])
    if baslik:
        ax.set_xlabel(baslik)


def y_eksen(ax, ticks, etiket=None, baslik=None, ondalik=0):
    ax.set_yticks(ticks)
    ax.set_yticklabels(etiket if etiket is not None else [st.eksi(t, ondalik) for t in ticks])
    ax.spines["left"].set_bounds(ticks[0], ticks[-1])
    if baslik:
        ax.set_ylabel(baslik)


def adim_sec(ust, hedef=5):
    for a in (1, 2, 2.5, 5, 10, 20, 25, 50):
        if ust / a <= hedef:
            return a
    return 100


def tick_dizi(alt, ust, adim):
    a = math.floor(alt / adim) * adim
    b = math.ceil(ust / adim) * adim
    return [round(a + i * adim, 6) for i in range(int(round((b - a) / adim)) + 1)]


def yatay_ga(ax, y, t, a, u, renk, dolu=True, boyut=None, z=4, lw=None, isaret="o"):
    ax.plot([a, u], [y, y], color=renk, lw=lw or st.CIZGI, zorder=z - 1, solid_capstyle="butt")
    ax.plot([t], [y], marker=isaret, ms=boyut or st.ISARET, mfc=renk if dolu else "white", mec=renk, mew=st.ISARET_KENAR, zorder=z, ls="none")


def dikey_ga(ax, x, t, a, u, renk, dolu=True, boyut=None, z=4, lw=None, isaret="o", kenar=None):
    ax.plot([x, x], [a, u], color=kenar or renk, lw=lw or st.CIZGI, zorder=z - 1, solid_capstyle="butt")
    ax.plot([x], [t], marker=isaret, ms=boyut or st.ISARET, mfc=renk if dolu else "white", mec=kenar or renk, mew=st.ISARET_KENAR, zorder=z, ls="none")


def olcu(df, o, sutun="olcu"):
    x = df[df[sutun] == o]
    if len(x) != 1:
        raise SystemExit("ölçü bulunamadı ya da birden çok: %s (%d satır)" % (o, len(x)))
    r = x.iloc[0]
    return float(r.tahmin), float(r.alt), float(r.ust)


UST = 0.43
SATIR = st.S_KUCUK * 1.2 / 72 * 2.54
_OLCUM = {}


def metin_gen(metin, boyut=None, agir="normal"):
    if "fig" not in _OLCUM:
        _OLCUM["fig"] = plt.figure(figsize=(4, 4), dpi=600)
        _OLCUM["r"] = _OLCUM["fig"].canvas.get_renderer()
    f = _OLCUM["fig"]
    t = f.text(0, 0, metin, fontsize=boyut or st.S_KUCUK, fontweight=agir)
    w = t.get_window_extent(_OLCUM["r"]).width / f.dpi * 2.54
    t.remove()
    return w


def sar(metin, gen_cm, boyut=None):
    out, satir = [], ""
    for k in metin.split():
        aday = (satir + " " + k).strip()
        if satir and metin_gen(aday, boyut) > gen_cm:
            out.append(satir)
            satir = k
        else:
            satir = aday
    out.append(satir)
    return out


KISA_SOZ = {"of", "in", "by", "to", "and", "or", "with", "for", "the", "a", "an", "at", "on", "from", "vs", "not"}


def kirma_cezasi(k, i):
    onceki, sonraki = k[i - 1], k[i]
    if (i == len(k) - 1 and len(sonraki) <= 3) or (i == 1 and len(onceki) <= 3):
        return 3
    if onceki.endswith(",") or sonraki.startswith("("):
        return 0
    if onceki.lower() in KISA_SOZ or onceki[-1].isdigit():
        return 2
    return 1


def dengeli_sar(metin, gen_cm, boyut=None):
    satirlar = sar(metin, gen_cm, boyut)
    if len(satirlar) != 2:
        return satirlar
    k = metin.split()
    adaylar = [(kirma_cezasi(k, i), max(metin_gen(" ".join(k[:i]), boyut), metin_gen(" ".join(k[i:]), boyut)), i) for i in range(1, len(k))]
    uygun = [a for a in adaylar if a[1] <= gen_cm]
    if not uygun:
        return satirlar
    i = min(uygun)[2]
    return [" ".join(k[:i]), " ".join(k[i:])]


def yuk_ust():
    s = sayilar()
    h1 = pd.read_csv(st.VERI / "H1_hane_gcomp_sonuclari.csv")
    h1 = h1[h1.model == s["H1_hane"]["model"]]
    ust = [olcu(h1, o)[2] for o in ("p00", "p01", "p10", "p11", "pA0", "pA1")]
    e2 = oku("kesif_E2.csv")
    ust += list(e2[e2.analiz.isin(["E2_M3", "E2_65_Y_saglik_yuk"]) & e2.olcu.str.match(r"^p[01](_M\d|\d)$")].ust)
    e1 = oku("kesif_E1.csv")
    ust += list(e1[(e1.analiz == "E1_ana") & e1.olcu.str.match(r"^p[01][01]$")].ust)
    e3 = oku("kesif_E3.csv")
    ust += list(e3[(e3.analiz == "E3_Y_saglik_yuk") & e3.olcu.str.match(r"^p[01](_Q\d)?$")].ust)
    duy = pd.read_csv(st.VERI / "duyarlilik_H1.csv")
    ust += list(duy[duy.analiz.isin(["15_tibbi_bilesen", "16_ilac_bilesen"]) & duy.olcu.isin(["pA0", "pA1"])].ust)
    c = oku("fig4c_lca_yuk.csv")
    ust += list(c[(c.model == "ortak") & (c.sonuc == "Y_saglik_yuk") & (c.olcu == "prevalence") & c.ayar.isin(["adjusted", "adjusted + A"])].ust)
    m = max(float(u) for u in ust)
    return tick_dizi(0, m, adim_sec(m, 5))


def isaret_cizgi(fig, W, H, x, yc, renk, ls="-", gen=0.38, lw=None, dolu=True, isaret="o", kenar=None):
    fig.lines.append(Line2D([x / W, (x + gen) / W], [yc / H, yc / H], transform=fig.transFigure, color=kenar or renk, lw=lw or st.CIZGI, ls=ls))
    fig.lines.append(Line2D([(x + gen / 2) / W], [yc / H], transform=fig.transFigure, marker=isaret, ms=st.ISARET, mfc=renk if dolu else "white",
                            mec=kenar or renk, mew=st.ISARET_KENAR, ls="none", zorder=3))


def isaret_anahtar(fig, W, H, x0, y_taban, ogeler, cizgi=True):
    x = x0
    for og in ogeler:
        renk, ad = og[0], og[1]
        dolu = og[2] if len(og) > 2 else True
        isaret = og[3] if len(og) > 3 else "o"
        kenar = og[4] if len(og) > 4 else None
        yc = y_taban + 0.07
        if cizgi:
            isaret_cizgi(fig, W, H, x, yc, renk, dolu=dolu, isaret=isaret, kenar=kenar)
        else:
            fig.lines.append(Line2D([(x + 0.19) / W], [yc / H], transform=fig.transFigure, marker="o", ms=st.ISARET, mfc=renk, mec=renk,
                                    mew=st.ISARET_KENAR, ls="none"))
        fig.text((x + 0.5) / W, y_taban / H, ad, ha="left", va="baseline", fontsize=st.S_KUCUK, color=st.MUREKKEP)
        x += 0.5 + metin_gen(ad) + 0.4
    return x - 0.4


def anahtar_gen(ogeler):
    return sum(0.5 + metin_gen(og[1]) + 0.4 for og in ogeler) - 0.4


def model_anahtar(fig, W, H, x0, y_taban, ara=0.32):
    son = x0
    for k, (oran, ad) in enumerate(((0.45, ET["e4"]["tek"]), (1.0, ET["e4"]["karsilikli"]))):
        yb = y_taban - k * ara
        for j, renk in enumerate((st.A1, st.MUREKKEP)):
            isaret_cizgi(fig, W, H, x0 + 0.4 * j, yb + 0.07, st.karistir(renk, oran) if oran < 1 else renk, gen=0.32)
        fig.text((x0 + 0.86) / W, yb / H, ad, ha="left", va="baseline", fontsize=st.S_KUCUK, color=st.MUREKKEP)
        son = max(son, x0 + 0.86 + metin_gen(ad))
    return son


def harf_gen():
    return metin_gen("(a)", st.S_ORTA, st.AGIR) + 0.12


def harf_baslik(fig, W, H, x_cm, y_cm, harf, satirlar=(), ad=None):
    st.panel_harfi(fig, x_cm / W, y_cm / H, harf)
    if ad:
        fig.text((x_cm + harf_gen()) / W, y_cm / H, ad, ha="left", va="baseline", fontsize=st.S_KUCUK, color=st.IKINCIL)
    for i, s in enumerate(satirlar):
        fig.text((x_cm + harf_gen()) / W, (y_cm - i * SATIR) / H, s, ha="left", va="baseline", fontsize=st.S_KUCUK, color=st.MUREKKEP)


def kirilganlik_ortusme():
    e0 = oku("kesif_E0.csv")
    g = e0[e0.bolum == "E0_grup"].set_index("grup")
    eu = oku("kesif_E0_eurostat.csv") if var_mi("kesif_E0_eurostat.csv") else None
    gr, kr, E = ET["gruplar"], ET["kirilganlik"], ET["e0"]
    ad_renk = {gr[k]: v for k, v in st.GRUP_RENK.items()}
    girinti = 0.35
    bloklar = [(None, [(gr["tum"], gr["tum"])]),
               (E["grup_baslik"], [(E["veri_anahtari"].get(k, gr[k]), gr[k]) for k in ("yas1", "yas2", "yas3", "kronik", "gali", "gelir1")]),
               (kr["baslik_kisa"], [(f"Vulnerability markers: {k}", kr[str(k)]) for k in range(4)])]
    eu_adlar = [E["eu_satir"][k] for k in ("1", "0")] if eu is not None else []
    girintili = [ad for bas, og in bloklar if bas for _, ad in og] + eu_adlar
    sol = max([0.15 + metin_gen(gr["tum"])] + [0.15 + girinti + metin_gen(ad) for ad in girintili]) + 0.4
    satirlar, basliklar, eu_satir = [], [], []
    y = 0.0

    def baslik_ekle(metin, y):
        sat = dengeli_sar(metin, sol + 1.0)
        y += 0.45
        basliklar.append(("\n".join(sat), y + 0.36 * (len(sat) - 1)))
        return y + 1.0 + 0.72 * (len(sat) - 1)

    for bas, ogeler in bloklar:
        if bas:
            y = baslik_ekle(bas, y)
        for anahtar, ad in ogeler:
            if anahtar not in g.index:
                raise SystemExit("E0 grubu yok: %s" % anahtar)
            satirlar.append((ad, g.loc[anahtar], y, 0.15 if bas is None else 0.15 + girinti, ad_renk.get(ad, st.MUREKKEP)))
            y += 1.0
    if eu is not None:
        y = baslik_ekle(E["eu_baslik"], y)
        for _, r in eu.sort_values("kisitli").iterrows():
            eu_satir.append((E["eu_satir"][str(int(r.kisitli))], r, y, 0.15 + girinti, st.GRUP_RENK["gali"] if int(r.kisitli) == 1 else st.MUREKKEP))
            y += 1.0
    ymax = y - 1.0
    W = st.TAM_CM
    satir_h = 0.42
    alt, ust_bos = 1.02, 0.75
    eks_h = (ymax + 1.1) * satir_h
    H = alt + eks_h + ust_bos
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    gen_a = 6.6
    x_b = sol + gen_a + 0.85
    ax = eksen_cm(fig, W, H, sol, alt, gen_a, eks_h)
    bx = eksen_cm(fig, W, H, x_b, alt, W - x_b - 0.15, eks_h)
    for a_ in (ax, bx):
        a_.set_ylim(ymax + 0.6, -0.6)
        a_.set_yticks([])
    sade(ax, sol=False)
    sade(bx, sol=False, alt=False)
    bx.set_xticks([])
    tum = g.loc[gr["tum"]]
    xmax = math.ceil(max([float(s[1].A1_ust) for s in satirlar] + [float(s[1].ust) for s in eu_satir] + [float(s[1].AB27_2025) for s in eu_satir]) / 10) * 10
    ax.plot([tum.A1_yuzde, tum.A1_yuzde], [basliklar[0][1] + 0.3, satirlar[-1][2] + 0.5], color=st.REFERANS, lw=st.INCE, ls=st.KESIK, zorder=1)
    for ad, r, yy, _, renk in satirlar:
        yatay_ga(ax, yy, r.A1_yuzde, r.A1_alt, r.A1_ust, renk)
    for i, (ad, r, yy, _, renk) in enumerate(eu_satir):
        yatay_ga(ax, yy, r.yuzde, r.alt, r.ust, renk)
        ax.plot([r.AB27_2025], [yy], marker="D", ms=st.ISARET * 0.9, mfc="white", mec=st.IKINCIL, mew=st.ISARET_KENAR, ls="none", zorder=2)
    for ad, _, yy, xl, _r in satirlar + eu_satir:
        fig.text(xl / W, ax.transData.transform((0, yy))[1] / fig.bbox.height, ad, ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    for bas, yy in basliklar:
        fig.text(0.15 / W, ax.transData.transform((0, yy))[1] / fig.bbox.height, bas, ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP,
                 fontweight=st.AGIR, linespacing=1.05)
    ax.set_xlim(0, xmax)
    x_eksen(ax, tick_dizi(0, xmax, adim_sec(xmax, 6)), baslik=ET["eksen"]["pay_karsilayamayan"])
    if eu_satir:
        ab_ad = ET["isaret"]["ab27"]
        kx = sol + gen_a - 0.45 - metin_gen(ab_ad)
        if kx < 0.15 + metin_gen(E["eu_baslik"], st.S_KUCUK, st.AGIR) + 0.4:
            raise SystemExit("kirilganlik_ortusme: AB anahtarı başlığa çarpıyor")
        ky = ax.transData.transform((0, basliklar[-1][1]))[1] / fig.bbox.height
        fig.lines.append(Line2D([(kx + 0.15) / W], [ky], transform=fig.transFigure, marker="D", ms=st.ISARET * 0.9, mfc="white", mec=st.IKINCIL,
                                mew=st.ISARET_KENAR, ls="none"))
        fig.text((kx + 0.45) / W, ky, ab_ad, ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    gri = st.karistir(st.REFERANS, 0.5)
    m_max = max(float(s[1].temsil_milyon) for s in satirlar)
    etiketler = []
    for i, (ad, r, yy, _, _r) in enumerate(satirlar):
        et = f"{st.sayi(r.A1_milyon, 1)} {E['milyon_ara']} {st.sayi(r.temsil_milyon, 1)}" + (f" {ET['eksen']['milyon']}" if i == 0 else "")
        etiketler.append(et)
        cb = st.CUBUK_CM / satir_h
        bx.add_patch(Rectangle((0, yy - cb / 2), float(r.temsil_milyon), cb, facecolor=gri, edgecolor="none", zorder=2))
        bx.add_patch(Rectangle((0, yy - cb / 2), float(r.A1_milyon), cb, facecolor=st.A1, edgecolor="none", zorder=3))
        bx.text(float(r.temsil_milyon) + 0.02 * m_max, yy, et, ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    bx_gen = W - x_b - 0.15
    lab_gen = max(metin_gen(et) for et in etiketler)
    bx.set_xlim(0, m_max / (1 - (lab_gen + 0.4) / bx_gen))
    harf_baslik(fig, W, H, 0.15, H - UST, "a")
    harf_baslik(fig, W, H, x_b - 0.6, H - UST, "b")
    xx = x_b + 0.3
    for renk, ad in ((st.A1, E["milyon_A1"]), (gri, E["milyon_tum"])):
        fig.patches.append(Rectangle((xx / W, (H - UST - 0.02) / H), 0.3 / W, 0.2 / H, transform=fig.transFigure, facecolor=renk, edgecolor="none"))
        fig.text((xx + 0.4) / W, (H - UST) / H, ad, ha="left", va="baseline", fontsize=st.S_KUCUK, color=st.MUREKKEP)
        xx += 0.4 + metin_gen(ad) + 0.4
    return st.kaydet(fig, "kirilganlik_ortusme")


GIDA_SONUC = [("et_tavuk_balik_siklik", "et_haftada_az"), ("meyve_siklik", "meyve_gunluk_degil"), ("sebze_siklik", "sebze_gunluk_degil")]
E5_GRUP = [("tum", None, None), ("yas3", "E5_yas", "PD_G3"), ("kronik", "E5_kronik", "PD_G1"), ("gali", "E5_gali", "PD_G1")]


def satir_anahtar(fig, W, H, x0, y_taban, ogeler):
    x = x0
    for renk, ad in ogeler:
        fig.patches.append(Rectangle((x / W, (y_taban - 0.02) / H), 0.3 / W, 0.2 / H, transform=fig.transFigure, facecolor=renk, edgecolor="none"))
        fig.text((x + 0.4) / W, y_taban / H, ad, ha="left", va="baseline", fontsize=st.S_KUCUK, color=st.MUREKKEP)
        x += 0.4 + metin_gen(ad) + 0.45
    return x


def seri_ek():
    return max(metin_gen(t) for t in st.A_AD.values()) + 0.3


def hucre_paneli(ax, xs, hucreler, bek=None, xetiket=None, ymax=None, ybaslik=None, seri_etiket=True, ysayi=True, bek_etiket=False):
    w_cm = ax.get_position().width * ax.figure.get_figwidth() * 2.54
    ek = seri_ek() if seri_etiket else 0.0
    sol_x, sag_x = xs[0] - 0.4, xs[-1] + 0.4
    birim = (w_cm - ek) / (sag_x - sol_x)
    for a in (0, 1):
        pts = [(x, *hucreler[(a, i)]) for i, x in enumerate(xs)]
        renk = st.A_RENK[a]
        dx = 0.06 if a == 1 else -0.06
        ax.plot([p[0] + dx for p in pts], [p[1] for p in pts], color=st.karistir(renk, 0.4), lw=st.BAGLANTI, zorder=2)
        for x, t, lo, hi in pts:
            dikey_ga(ax, x + dx, t, lo, hi, renk, dolu=st.A_DOLU[a])
        if seri_etiket:
            # son sütunda beklenti çizgisi etiketle aynı yükseklikteyse lejant işareti gibi okunur:
            # etiket çizginin üstüne ya da altına alınır
            y_et, va_et = pts[-1][1], "center"
            for x, v in (bek or []):
                if x == xs[-1] and abs(y_et - v) < 0.06 * ymax:
                    y_et, va_et = (max(y_et, v) + 0.03 * ymax, "bottom") if y_et >= v else (min(y_et, v) - 0.03 * ymax, "top")
            ax.text(sag_x + 0.15 / birim, y_et, st.A_AD[a], ha="left", va=va_et, fontsize=st.S_KUCUK, color=st.MUREKKEP, clip_on=False)
    if bek:
        for x, v in bek:
            ax.plot([x + 0.06 + 0.09, x + 0.06 + 0.31], [v, v], color=st.REFERANS, lw=st.CIZGI, zorder=1, solid_capstyle="butt")
        if bek_etiket:
            x, v = bek[0]
            ust_ga = hucreler[(1, xs.index(x))][1]
            y_et = min(v, ust_ga) - 0.012 * ymax
            ax.text(x + 0.06 + 0.31, y_et, ET["isaret"]["beklenen"].replace(" if ", " if\n", 1), ha="right", va="top", fontsize=st.S_KUCUK, color=st.IKINCIL,
                    linespacing=1.0, zorder=5)
    ax.set_xlim(sol_x, sag_x + ek / birim)
    ax.set_xticks(xs)
    ax.set_xticklabels(xetiket)
    ax.tick_params(axis="x", length=0, labelcolor=st.MUREKKEP)
    ax.spines["bottom"].set_bounds(sol_x, sag_x)
    yt = tick_dizi(0, ymax, adim_sec(ymax, 5))
    ax.set_ylim(0, yt[-1])
    y_eksen(ax, yt, baslik=ybaslik)
    if not ysayi:
        ax.set_yticklabels([])
        sade(ax, sol=False)


def diyet_kirilgan():
    fr = oku("kesif_E0_tuketim_sikligi_figur.csv")
    e5 = oku("kesif_E5.csv")
    h2 = pd.read_csv(st.VERI / "H2_gcomp_sonuclari.csv")
    h2 = h2[h2.model == "nihai"]
    gr = ET["gruplar"]
    for g, _, _ in E5_GRUP:
        if gr[g] not in set(fr.grup):
            raise SystemExit("sıklık verisinde grup yok: %s" % gr[g])
    fr = fr[fr.grup.isin([gr[g] for g, _, _ in E5_GRUP])]
    if (fr.kucuk == "suppressed").any():
        raise SystemExit("sıklık figüründe n < 20 dilim var; figür çizilmedi")
    duzen, y = [], 0.0
    for g, _, _ in E5_GRUP:
        duzen.append((g, y, y + 1.0, y + 1.9))
        y += 1.9 + 1.3
    ymax = duzen[-1][3]
    pd_ = {}
    for gida, v in GIDA_SONUC:
        for g, an, ol in E5_GRUP:
            if an is None:
                pd_[(gida, g)] = olcu(h2[h2.sonuc == v], "PD")
            else:
                pd_[(gida, g)] = olcu(e5[(e5.analiz == an) & (e5.sonuc == v)], ol)
    pd_ust = max(max(v[2] for v in pd_.values()), 0)
    pd_alt = min(min(v[1] for v in pd_.values()), 0)
    adim = next(a for a in (1, 2, 5, 10, 15, 20, 25, 50) if math.ceil(pd_ust / a) - math.floor(pd_alt / a) <= 2)
    pd_t = tick_dizi(pd_alt, pd_ust, adim)
    W = st.TAM_CM
    lab, s_w, ara1, d_w, ara2 = 3.1, 2.0, 0.75, 1.5, 0.6
    birim = 0.36
    alt = 1.3
    eks_h = (ymax + 1.15) * birim
    W_kul = lab + 3 * (s_w + ara1 + d_w) + 2 * ara2
    if W_kul > W - 0.3:
        raise SystemExit("diyet_kirilgan genişliği aşıyor: %.2f cm" % W_kul)
    baslik_y = alt + eks_h + 0.3
    H = baslik_y + 0.55 + UST
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    for i, (gida, v) in enumerate(GIDA_SONUC):
        x0 = lab + i * (s_w + ara1 + d_w + ara2)
        ax = eksen_cm(fig, W, H, x0, alt, s_w, eks_h)
        dx = eksen_cm(fig, W, H, x0 + s_w + ara1, alt, d_w, eks_h)
        for g, yb, y0, y1 in duzen:
            for a, yy in ((0, y0), (1, y1)):
                d = fr[(fr.grup == gr[g]) & (fr.gida == gida) & (fr.A == a)].sort_values("k")
                if d.empty:
                    raise SystemExit("sıklık satırı yok: %s %s %s" % (g, gida, a))
                sol = 0.0
                cb = st.CUBUK_CM / birim
                for _, r in d.iterrows():
                    ax.add_patch(Rectangle((sol, yy - cb / 2), r.yuzde, cb, facecolor=st.siklik_renk(gida, int(r.k)), edgecolor="none"))
                    sol += r.yuzde
            t, lo, hi = pd_[(gida, g)]
            yatay_ga(dx, (y0 + y1) / 2, t, lo, hi, st.GRUP_RENK.get(g, st.MUREKKEP))
        tum_pd = pd_[(gida, "tum")][0]
        dx.plot([tum_pd, tum_pd], [duzen[1][1] + 0.3, ymax + 0.5], color=st.REFERANS, lw=st.INCE, ls=st.KESIK, zorder=1)
        dx.axvline(0, color=st.IKINCIL, lw=st.EKSEN, zorder=1)
        for a_ in (ax, dx):
            a_.set_ylim(ymax + 0.65, -0.5)
            a_.set_yticks([])
            sade(a_, sol=False)
        ax.set_xlim(0, 100)
        x_eksen(ax, [0, 50, 100], baslik=ET["eksen"]["yuzde_yetiskin"] if i == 0 else None)
        dx.set_xlim(pd_t[0], pd_t[-1])
        x_eksen(dx, pd_t, baslik="\n".join(dengeli_sar(ET["eksen"]["fark"], d_w + 0.6)) if i == 0 else None)
        harf_baslik(fig, W, H, 0.15 if i == 0 else x0, H - UST, "abc"[i], ad=ET["gida"][gida])
    ax0 = fig.axes[0]
    for g, yb, y0, y1 in duzen:
        yf = ax0.transData.transform((0, yb))[1] / fig.bbox.height
        fig.text(0.15 / W, yf, gr[g], ha="left", va="center", fontsize=st.S_KUCUK, fontweight=st.AGIR, color=st.MUREKKEP)
        for a, yy in ((0, y0), (1, y1)):
            yf = ax0.transData.transform((0, yy))[1] / fig.bbox.height
            fig.text(0.5 / W, yf, st.A_AD[a], ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    kat = ET["siklik_figur"]["et_tavuk_balik_siklik"]
    for gida, _ in GIDA_SONUC:
        if ET["siklik_figur"][gida] != kat:
            raise SystemExit("sıklık kategorileri gıdalar arasında farklı; tek anahtar kullanılamaz")
    x = lab
    for k, ad in kat.items():
        for j, (gida, _) in enumerate(GIDA_SONUC):
            fig.patches.append(Rectangle(((x + 0.2 * j) / W, (baslik_y - 0.02) / H), 0.2 / W, 0.2 / H, transform=fig.transFigure,
                                         facecolor=st.siklik_renk(gida, int(k)), edgecolor="none"))
        fig.text((x + 0.7) / W, baslik_y / H, ad, ha="left", va="baseline", fontsize=st.S_KUCUK, color=st.MUREKKEP)
        x += 0.7 + metin_gen(ad) + 0.5
    return st.kaydet(fig, "diyet_kirilgan")


def iki_satir(metin):
    k = metin.split()
    if len(k) < 2:
        return metin
    en_iyi = min(range(1, len(k)), key=lambda i: abs(len(" ".join(k[:i])) - len(" ".join(k[i:]))))
    return " ".join(k[:en_iyi]) + "\n" + " ".join(k[en_iyi:])


def gelir_yuk():
    e3 = oku("kesif_E3.csv")
    e3 = e3[e3.analiz == "E3_Y_saglik_yuk"]
    s = sayilar()
    h1 = pd.read_csv(st.VERI / "H1_hane_gcomp_sonuclari.csv")
    h1 = h1[h1.model == s["H1_hane"]["model"]]
    duy = pd.read_csv(st.VERI / "duyarlilik_H1.csv")
    G = ET["gelir_yuk"]
    dil = [q for q in range(1, 6) if (e3.olcu == f"p0_Q{q}").any()]
    gad = ET["gelir"]
    birlesik = len(dil) == 4
    satir_a = []
    for q in dil:
        ad = gad["4_5"] if birlesik and q == 4 else gad[str(q)]
        if q == 1:
            ad += f" ({gad['uclar'][0]})"
        if q == dil[-1]:
            ad += f" ({gad['uclar'][1]})"
        satir_a.append((ad, olcu(e3, f"p0_Q{q}"), olcu(e3, f"p1_Q{q}")))
    satir_b = []
    for k, an in (("tibbi", "15_tibbi_bilesen"), ("ilac", "16_ilac_bilesen")):
        x = duy[duy.analiz == an]
        satir_b.append((G["bilesen"][k], olcu(x, "pA0"), olcu(x, "pA1")))
    girinti = 0.35
    hc = pd.read_csv(st.VERI / "kesif_hucre_sayilari.csv")
    hc = hc[(hc.analiz == "E3_Y_saglik_yuk") & (hc.A == 1)]
    isaretli = {gad["4_5"] if birlesik and q == 4 else gad[str(q)] for q in hc.loc[hc.kucuk == "flag", "gelir_E3"].astype(int)}
    if (hc.kucuk == "suppressed").any():
        raise SystemExit("gelir dilimi figüründe n < 20 hücre var; figür çizilmedi")
    satirlar = [(G["tum"], olcu(h1, "pA0"), olcu(h1, "pA1"), 0.0, 0.15)]
    basliklar, y = [], 1.0
    for bas, blok in ((G["blok_gelir"], satir_a), (G["blok_bilesen"], satir_b)):
        y += 0.45
        basliklar.append((bas, y))
        y += 1.0
        for r in blok:
            satirlar.append((*r, y, 0.15 + girinti))
            y += 1.0
    ymax = y - 1.0
    xt = yuk_ust()
    W = st.SUTUN_CM
    birim = 0.5
    alt = 1.02
    eks_h = (ymax + 1.0) * birim
    H = alt + eks_h + 0.3
    sol = max(xl + metin_gen(ad) for ad, _, _, _, xl in satirlar) + 0.4
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    ax_w = W - sol - 0.35
    ax = eksen_cm(fig, W, H, sol, alt, ax_w, eks_h)
    ax.set_ylim(ymax + 0.5, -0.5)
    for ad, p0, p1, yy, xl in satirlar:
        yatay_ga(ax, yy - 0.16, *p0, st.A0, dolu=st.A_DOLU[0])
        yatay_ga(ax, yy + 0.16, *p1, st.A1, dolu=st.A_DOLU[1])
        if any(ad.startswith(k) for k in isaretli) and yy > 0:
            ax.text(p1[2] + 0.12, yy + 0.16, G["kucuk"], ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)
        fig.text(xl / W, ax.transData.transform((0, yy))[1] / fig.bbox.height, ad, ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    for bas, yy in basliklar:
        fig.text(0.15 / W, ax.transData.transform((0, yy))[1] / fig.bbox.height, bas, ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP,
                 fontweight=st.AGIR)
    ax.set_xlim(0, xt[-1])
    ax.set_yticks([])
    sade(ax, sol=False)
    x_eksen(ax, xt, baslik=G["eksen"])
    # doğrudan etiket: ilk satırda karşılayabilenin solunda, karşılayamayanın sağında
    _, p0, p1, yy, _ = satirlar[0]
    cm_birim = xt[-1] / ax_w
    bos = 0.15 * cm_birim
    sol_et = p0[1] - bos - metin_gen(st.A_AD[0]) * cm_birim
    sag_et = p1[2] + bos + metin_gen(st.A_AD[1]) * cm_birim
    if sol_et < 0 or sag_et > xt[-1]:
        raise SystemExit("gelir_yuk: doğrudan etiketlere yer yok")
    ax.text(p0[1] - bos, yy - 0.16, st.A_AD[0], ha="right", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    ax.text(p1[2] + bos, yy + 0.16, st.A_AD[1], ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    return st.kaydet(fig, "gelir_yuk")


E4_SIRA = st.ET["e4"]["sira"]
E4_TUKETIM = ["et_haftada_az", "meyve_gunluk_degil", "sebze_gunluk_degil"]


def e4_etiket(gv):
    return "\n".join(dengeli_sar(ET["e4"][gv], 2.9))


def ozgulluk_aralik(d, yv):
    x = d[d.analiz.isin(["E4_tek", "E4_karsilikli"]) & (d.sonuc == yv) & d.olcu.isin([f"PD_{gv}" for gv in E4_SIRA])]
    return min(float(x.alt.min()), 0.0), max(float(x.ust.max()), 0.0)


def ozgulluk_paneli(ax, d, yv, satir_etiketi=None, baslik=None, xt=None):
    tek = d[(d.analiz == "E4_tek") & (d.sonuc == yv)]
    kar = d[(d.analiz == "E4_karsilikli") & (d.sonuc == yv)]
    degerler = []
    for j, gv in enumerate(E4_SIRA):
        renk = st.A1 if gv == "A" else st.MUREKKEP
        t1 = olcu(tek[tek.gosterge == gv], f"PD_{gv}")
        t2 = olcu(kar, f"PD_{gv}")
        yatay_ga(ax, j - 0.17, *t1, st.karistir(renk, 0.45))
        yatay_ga(ax, j + 0.17, *t2, renk)
        degerler += [t1[1], t1[2], t2[1], t2[2]]
        if satir_etiketi:
            w_cm = ax.get_position().width * ax.figure.get_figwidth() * 2.54
            ax.text(-0.25 / w_cm, j, satir_etiketi(gv), transform=ax.get_yaxis_transform(), ha="right", va="center", fontsize=st.S_KUCUK,
                    color=st.MUREKKEP, linespacing=1.05)
    ax.axvline(0, color=st.IKINCIL, lw=st.EKSEN, zorder=1)
    if xt is None:
        lo, hi = min(degerler + [0]), max(degerler + [0])
        xt = tick_dizi(lo, hi, adim_sec(hi - lo, 4))
    ax.set_xlim(xt[0], xt[-1])
    x_eksen(ax, xt, baslik=baslik)
    ax.set_ylim(len(E4_SIRA) - 0.5, -0.5)
    ax.set_yticks([])
    sade(ax, sol=False)


def yiyememek_yememek():
    d = oku("kesif_E1.csv")
    ana = d[d.analiz == "E1_ana"]
    es = pd.read_csv(st.VERI / "kesif_E1_esdegerlik.csv")
    es = es[(es.analiz == "E1_ana") & (es.birincil)].iloc[0]
    e4 = oku("kesif_E4.csv")
    e1 = ET["e1"]
    hc = {(a, b): olcu(ana, f"p{a}{b}") for a in (0, 1) for b in (0, 1)}
    W = st.TAM_CM
    alt, eks_h = 1.01, 5.2
    H = alt + eks_h + 0.55 + 0.32 + 0.2
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    a_x, a_w = 1.2, 2.8
    ax = eksen_cm(fig, W, H, a_x, alt, a_w, eks_h)
    ymax = yuk_ust()[-1]
    hucre_paneli(ax, [0, 1], hc, xetiket=[iki_satir(e1["B0_kisa"]), iki_satir(e1["B1_kisa"])], ymax=ymax, ybaslik=ET["eksen"]["yuzde_yuk"],
                 seri_etiket=False)
    karsit = ["K3", "K1", "K2", "K4", "Etkilesim"]
    b_et = {k: e1[k].replace(", ", ",\n") for k in karsit}
    b_lab = max(metin_gen(x) for v in b_et.values() for x in v.split("\n")) + 0.25
    b_harf = a_x + a_w + 0.45
    bx0 = b_harf + b_lab
    b_w = 3.35
    bx = eksen_cm(fig, W, H, bx0, alt, b_w, eks_h)
    marj = float(es.marj)
    bx.axvline(0, color=st.IKINCIL, lw=st.EKSEN, zorder=1)
    degerler = {k: olcu(ana, k) for k in karsit}
    for j, k in enumerate(karsit):
        t, lo, hi = degerler[k]
        renk = st.A1 if k in ("K1", "K3") else st.MUREKKEP
        if k == "K2":
            for m in (-marj, marj):
                bx.plot([m, m], [j - 0.42, j + 0.42], color=st.REFERANS, lw=st.CIZGI, ls=st.KESIK, zorder=1)
            bx.text(-marj, j - 0.47, ET["isaret"]["marj"].format(m=st.sayi(marj, 0) if float(marj).is_integer() else st.sayi(marj, 1)), ha="center", va="bottom",
                    fontsize=st.S_KUCUK, color=st.IKINCIL)
        yatay_ga(bx, j, t, lo, hi, renk)
        bx.text(-0.03, j, b_et[k], transform=bx.get_yaxis_transform(), ha="right", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP, linespacing=1.05)
    bx.set_ylim(len(karsit) - 0.45, -0.75)
    bx.set_yticks([])
    sade(bx, sol=False)
    alt_s = min([v[1] for v in degerler.values()] + [-marj])
    ust_s = max([v[2] for v in degerler.values()] + [marj])
    for adim in (1, 2, 2.5, 5, 10, 20, 25, 50):
        xt = tick_dizi(alt_s, ust_s, adim)
        if adim * b_w / (xt[-1] - xt[0]) >= 0.8:
            break
    bx.set_xlim(xt[0], xt[-1])
    x_eksen(bx, xt, baslik=ET["eksen"]["fark"])
    c_et = {gv: e4_etiket(gv) for gv in E4_SIRA}
    c_lab = max(metin_gen(x) for v in c_et.values() for x in v.split("\n")) + 0.25
    c_harf = bx0 + b_w + 0.45
    cx0 = c_harf + c_lab
    if W - cx0 - 0.35 < 2.5:
        raise SystemExit("yiyememek_yememek (c) paneli çok dar: %.2f cm" % (W - cx0 - 0.35))
    cx = eksen_cm(fig, W, H, cx0, alt, W - cx0 - 0.35, eks_h)
    ozgulluk_paneli(cx, e4, "Y_saglik_yuk", satir_etiketi=lambda gv: c_et[gv], baslik=ET["eksen"]["fark"])
    cx.set_ylim(len(E4_SIRA) - 0.45, -0.75)
    harf_baslik(fig, W, H, 0.15, H - UST, "a")
    harf_baslik(fig, W, H, b_harf, H - UST, "b")
    harf_baslik(fig, W, H, c_harf, H - UST, "c")
    for k, a in enumerate((1, 0)):
        xx = isaret_anahtar(fig, W, H, 0.15 + harf_gen() + 0.1, H - UST - 0.32 * k, [(st.A_RENK[a], st.A_AD[a], st.A_DOLU[a])])
        if xx > b_harf - 0.2:
            raise SystemExit("yiyememek_yememek (a) anahtarı (b) alanına taşıyor")
    if model_anahtar(fig, W, H, c_harf + harf_gen() + 0.1, H - UST) > W - 0.2:
        raise SystemExit("yiyememek_yememek (c) anahtarı figür dışına taşıyor")
    return st.kaydet(fig, "yiyememek_yememek")


def ozgulluk():
    d = oku("kesif_E4.csv")
    W = st.TAM_CM
    satir_h = 0.74
    et = {gv: e4_etiket(gv) for gv in E4_SIRA}
    sol = max(metin_gen(x) for v in et.values() for x in v.split("\n")) + 0.4
    ara = 0.85
    n = len(E4_TUKETIM)
    xts = [tick_dizi(*ozgulluk_aralik(d, yv), 5) for yv in E4_TUKETIM]
    kul = W - sol - 0.35 - ara * (n - 1)
    birim = kul / sum(x[-1] - x[0] for x in xts)
    genler = [(x[-1] - x[0]) * birim for x in xts]
    if min(genler) < 1.6:
        print("uyarı: ozgulluk panelleri ortak ölçekte çok dar; eşit genişlik kullanıldı")
        genler = [kul / n] * n
    H = 1.1 + len(E4_SIRA) * satir_h + UST + 0.62 + 0.32
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    x0 = sol
    for i, yv in enumerate(E4_TUKETIM):
        ax = eksen_cm(fig, W, H, x0, 1.1, genler[i], len(E4_SIRA) * satir_h)
        ozgulluk_paneli(ax, d, yv, satir_etiketi=(lambda gv: et[gv]) if i == 0 else None, xt=xts[i])
        harf_baslik(fig, W, H, 0.15 if i == 0 else x0, H - UST, "abc"[i], ad=ET["gida"][dict((v, g) for g, v in GIDA_SONUC)[yv]])
        x0 += genler[i] + ara
    fig.text((sol + (W - 0.35 - sol) / 2) / W, 0.15 / H, ET["eksen"]["fark"], ha="center", va="bottom", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    if model_anahtar(fig, W, H, 0.15 + harf_gen() + 0.1, H - UST - 0.32) > sol + genler[0]:
        raise SystemExit("ozgulluk anahtarı (b) alanına taşıyor")
    return st.kaydet(fig, "ozgulluk")


def akis_ortusme():
    d = oku("fig1_akis.csv").set_index("adim")["n"]
    k = oku("kesif_ek2_akis.csv").set_index("adim")["n"]
    e = ET["akis"]
    eo = ET["akis_ortusme"]
    if d["k2025_kisi"] - d["dis_0_14"] - d["dis_15plus_kayitsiz"] != d["k2025_fkayit"] or d["k2025_fkayit"] - d["dis_15_17"] != d["analitik_yetiskin"]:
        raise SystemExit("akış sayıları tutmuyor (kişi)")
    if d["k2025_hane"] - d["dis_hane_yetiskinsiz"] != d["analitik_hane"]:
        raise SystemExit("akış sayıları tutmuyor (hane)")
    if k["analitik_hane"] != d["analitik_hane"] or k["analitik_yetiskin"] != d["analitik_yetiskin"]:
        raise SystemExit("kronik akışı ana akışla tutmuyor")
    if k["kronik_hane"] + k["kronik_disi_hane"] != k["analitik_hane"] or k["kronik_hane_A0"] + k["kronik_hane_A1"] != k["kronik_hane"]:
        raise SystemExit("kronik hane sayıları tutmuyor")
    if k["kronik_yetiskin"] + k["kronik_disi_yetiskin"] != k["analitik_yetiskin"] or k["kronik_yetiskin_A0"] + k["kronik_yetiskin_A1"] != k["kronik_yetiskin"]:
        raise SystemExit("kronik yetişkin sayıları tutmuyor")
    et_n = sayilar()["H2"]["et_haftada_az"]["n"]
    if et_n != d["analitik_yetiskin"] - d["et_vejetaryen_dislandi"]:
        raise SystemExit("et sonucu örneklemi akışla tutmuyor")
    W = st.TAM_CM
    kg = 4.4
    xh, xk = 0.2 + kg / 2, 8.15 + kg / 2
    dh0, dk0 = xh + 1.2, 8.15 + kg + 0.4
    dh_w, dk_w = 8.15 - 0.4 - dh0, W - 0.2 - dk0
    pad, sp = 0.2, 0.33
    T = st.tam_sayi
    dolgu = st.karistir(st.GRUP_RENK["kronik"], 0.16)

    def satirlar(ust, sayi=None, birim="", gen=kg, agir="normal"):
        out = [(x, agir) for x in dengeli_sar(ust, gen - 2 * pad)]
        if sayi is not None:
            out.append((f"{T(sayi)} {birim}".strip(), st.AGIR))
        return out

    def yuks(sat):
        return 2 * pad + len(sat) * sp

    def dar(sat, gen):
        return min(gen, max(metin_gen(t, agir=a) for t, a in sat) + 2 * pad + 0.05)

    s1h = satirlar(e["hane_kaynak"], d["k2025_hane"], e["hane_birim"])
    s1k = satirlar(e["kisi_kaynak"], d["k2025_kisi"], e["kisi_birim"])
    s2k = satirlar(e["fkayit"], d["k2025_fkayit"], e["kisi_birim"])
    s3h = satirlar(e["hane_analitik"], d["analitik_hane"], e["hane_birim"])
    s3k = satirlar(e["yetiskin_analitik"], d["analitik_yetiskin"], e["yetiskin_birim"])
    a_sat = lambda a, n: (f"{st.A_AD[a]}: {T(n)}", "normal")
    s4h = satirlar(eo["kronik_hane"], k["kronik_hane"], e["hane_birim"]) + [a_sat(1, k["kronik_hane_A1"]), a_sat(0, k["kronik_hane_A0"])]
    s4k = satirlar(eo["kronik_yetiskin"], k["kronik_yetiskin"], e["yetiskin_birim"]) + [a_sat(1, k["kronik_yetiskin_A1"]), a_sat(0, k["kronik_yetiskin_A0"])]
    baslik = [(e["dislandi"], st.AGIR)]
    dis_h = baslik + satirlar(f"{e['dis_hane']}: {T(d['dis_hane_yetiskinsiz'])}", gen=dh_w)
    dis_k1 = baslik + satirlar(f"{e['dis_0_14']}: {T(d['dis_0_14'])}", gen=dk_w) + satirlar(f"{e['dis_15plus']}: {T(d['dis_15plus_kayitsiz'])}", gen=dk_w)
    dis_k2 = baslik + satirlar(f"{e['dis_15_17']}: {T(d['dis_15_17'])}", gen=dk_w)
    dis_et = satirlar(e["et_dis_baslik"], gen=dk_w, agir=st.AGIR) + satirlar(f"{e['et_dis_neden']}: {T(d['et_vejetaryen_dislandi'])}", gen=dk_w)
    yan_h = satirlar(f"{eo['kronik_dis_hane']}: {T(k['kronik_disi_hane'])}", gen=dh_w) + satirlar(f"{eo['bilinmeyen']}: {T(k['kronik_bilinmeyen_hane'])}", gen=dh_w)
    yan_k = satirlar(f"{eo['kronik_dis_yetiskin']}: {T(k['kronik_disi_yetiskin'])}", gen=dk_w)
    h1 = max(yuks(s1h), yuks(s1k))
    h2 = yuks(s2k)
    h3 = max(yuks(s3h), yuks(s3k))
    h4 = max(yuks(s4h), yuks(s4k))
    ara = max(1.35, 0.3 + (yuks(dis_k1) + yuks(dis_k2)) / 2 - h2, 2 * (0.3 + (yuks(dis_k2) + yuks(dis_et)) / 2) - h3)
    ara4 = max(1.25, yuks(yan_h) + 0.35)
    w_sag = max(dar(x, dk_w) for x in (dis_k1, dis_k2, dis_et, yan_k))
    kay = max(0.0, (W - (dk0 + w_sag) - 0.4 + 0.21) / 2)
    xh, xk, dh0, dk0 = xh + kay, xk + kay, dh0 + kay, dk0 + kay
    H = 0.2 + h1 + ara + h2 + ara + h3 + ara4 + h4 + 0.2
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    ax = fig.add_axes([0, 0, 1, 1])
    ax.set_xlim(0, W)
    ax.set_ylim(0, H)
    ax.axis("off")

    def kutu(x0, yu, gen, sat, h=None, kenar=st.MUREKKEP, ls="-", hiza="center", yuz="white", isaret=None):
        h = h or yuks(sat)
        ax.add_patch(Rectangle((x0, yu - h), gen, h, facecolor=yuz, edgecolor=kenar, lw=st.CIZGI, ls=ls, zorder=2))
        y0 = yu - (h - len(sat) * sp) / 2
        xt = x0 + gen / 2 if hiza == "center" else x0 + pad
        for i, (t, agir) in enumerate(sat):
            yi = y0 - (i + 0.5) * sp
            if isaret and i in isaret:
                a = isaret[i]
                tg = metin_gen(t)
                xs = x0 + gen / 2 - (tg + 0.3) / 2
                ax.plot([xs + 0.09], [yi], marker="o", ms=st.ISARET + 0.6, mfc=st.A_RENK[a] if st.A_DOLU[a] else "white", mec=st.A_RENK[a],
                        mew=st.ISARET_KENAR, ls="none", zorder=3)
                ax.text(xs + 0.3, yi, t, ha="left", va="center", fontsize=st.S_KUCUK, fontweight=agir, color=st.MUREKKEP, zorder=3)
            else:
                ax.text(xt, yi, t, ha=hiza, va="center", fontsize=st.S_KUCUK, fontweight=agir, color=st.MUREKKEP, zorder=3)
        return yu - h

    def ok(x0, y0, x1, y1, ls="-", stil="-|>"):
        ax.annotate("", xy=(x1, y1), xytext=(x0, y0), arrowprops=dict(arrowstyle=stil, color=st.MUREKKEP, lw=st.CIZGI, mutation_scale=6, shrinkA=0, shrinkB=0, ls=ls),
                    zorder=1)

    def dis(xm, yc, x0, gen, sat, ls="-"):
        h = yuks(sat)
        kutu(x0, yc + h / 2, gen, sat, hiza="left", ls=ls)
        ok(xm, yc, x0, yc)

    y1 = H - 0.2
    b1h = kutu(xh - kg / 2, y1, kg, s1h, h1)
    b1k = kutu(xk - kg / 2, y1, kg, s1k, h1)
    y2 = b1k - ara
    b2k = kutu(xk - kg / 2, y2, kg, s2k, h2)
    y3 = b2k - ara
    b3h = kutu(xh - kg / 2, y3, kg, s3h, h3)
    b3k = kutu(xk - kg / 2, y3, kg, s3k, h3)
    ok(xh, b1h, xh, y3)
    ok(xk, b1k, xk, y2)
    ok(xk, b2k, xk, y3)
    dis(xh, (b1h + y3) / 2, dh0, dar(dis_h, dh_w), dis_h)
    dis(xk, (b1k + y2) / 2, dk0, w_sag, dis_k1)
    dis(xk, (b2k + y3) / 2, dk0, w_sag, dis_k2)
    dis(xk + kg / 2, y3 - h3 / 2, dk0, w_sag, dis_et, ls=st.KESIK)
    y4 = b3h - ara4
    n_bas = len(s4h) - 2
    b4h = kutu(xh - kg / 2, y4, kg, s4h, h4, kenar=st.GRUP_RENK["kronik"], yuz=dolgu, isaret={n_bas: 1, n_bas + 1: 0})
    kutu(xk - kg / 2, y4, kg, s4k, h4, kenar=st.GRUP_RENK["kronik"], yuz=dolgu, isaret={len(s4k) - 2: 1, len(s4k) - 1: 0})
    ok(xh, b3h, xh, y4)
    ok(xk, b3k, xk, y4)
    dis(xh, (b3h + y4) / 2, dh0, dar(yan_h, dh_w), yan_h, ls=st.KESIK)
    dis(xk, (b3k + y4) / 2, dk0, w_sag, yan_k, ls=st.KESIK)
    yb = y4 - h4 / 2
    ok(xk - kg / 2, yb, xh + kg / 2, yb, ls=st.KESIK)
    ax.text((xh + kg / 2 + xk - kg / 2) / 2, yb + 0.12, eo["ayni_hane"], ha="center", va="bottom", fontsize=st.S_KUCUK, color=st.IKINCIL, zorder=3)
    return st.kaydet(fig, "akis_ortusme")


def merdiven():
    fo = oku("fig4d_duyarlilik_orman.csv")
    m = ET["merdiven"]
    satir, ust_bas, alt_bas, y, onceki = [], [], [], 0.0, None
    for ust, alt, kodlar in m["gruplar"]:
        if ust != onceki:
            if onceki is not None:
                y += 0.6
            ust_bas.append((ust, y))
            y += 1.5
            onceki = ust
        alt_bas.append((alt, y))
        y += 1.0
        for kod in kodlar:
            an, _, ol = kod.partition("|")
            x = fo[(fo.analiz == an) & ((fo.olcu == ol) if ol else True)]
            if len(x) != 1:
                raise SystemExit("merdiven satırı yok ya da birden çok: %s" % kod)
            r = x.iloc[0]
            satir.append((kod, float(r.tahmin), float(r.alt), float(r.ust), y, ust))
            y += 1.0
        y += 0.3
    ymax = y - 1.3
    W = st.SUTUN_CM
    girinti = 0.5
    sol = 0.25 + girinti + max(metin_gen(m["ad"][k]) for k, *_ in satir) + 0.4
    birim = 0.3
    alt = 1.05
    H = alt + (ymax + 1.2) * birim + 0.2
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    ax = eksen_cm(fig, W, H, sol, alt, W - sol - 0.35, (ymax + 1.2) * birim)
    ax.set_ylim(ymax + 0.7, -0.5)
    lo = min(v[2] for v in satir)
    hi = max(v[3] for v in satir)
    xt = tick_dizi(min(lo, 0), hi, adim_sec(hi - min(lo, 0), 6))
    ax.plot([0, 0], [satir[0][4] - 0.5, ymax + 0.7], color=st.IKINCIL, lw=st.EKSEN, zorder=1)
    for ust, _ in ust_bas:
        blok = [v for v in satir if v[5] == ust]
        ana = [v for v in blok if v[0] in m["ana"]]
        if len(ana) != 1:
            raise SystemExit("merdiven: %s bloğunda ana model bir değil" % ust)
        ax.plot([ana[0][1]] * 2, [blok[0][4] - 0.5, blok[-1][4] + 0.5], color=st.REFERANS, lw=st.INCE, ls=st.KESIK, zorder=1)
    koyu = st.oklch(0.30, 0.06, 205)
    for kod, t, a, u, yy, _ in satir:
        ana = kod in m["ana"]
        renk = koyu if ana else (st.GRUP_RENK["gali"] if kod.startswith("04c") or kod.startswith("04d") else st.GRUP_RENK["kronik"])
        yatay_ga(ax, yy, t, a, u, renk, boyut=st.ISARET * (1.15 if ana else 1.0), isaret="D" if ana else "o")
        fig.text((0.25 + girinti) / W, ax.transData.transform((0, yy))[1] / fig.bbox.height, m["ad"][kod], ha="left", va="center", fontsize=st.S_KUCUK,
                 color=st.MUREKKEP)
    for metin, yy, boy in [(b, v, st.S_ORTA) for b, v in ust_bas] + [(b, v, st.S_KUCUK) for b, v in alt_bas]:
        fig.text(0.25 / W, ax.transData.transform((0, yy))[1] / fig.bbox.height, metin, ha="left", va="center", fontsize=boy, fontweight=st.AGIR,
                 color=st.MUREKKEP)
    ax.set_xlim(xt[0], xt[-1])
    ax.set_yticks([])
    sade(ax, sol=False)
    x_eksen(ax, xt, baslik=ET["eksen"]["delta"])
    return st.kaydet(fig, "merdiven")


def simulasyon():
    oz = pd.read_csv(st.VERI / "simulasyon_ozet.csv")
    sm = ET["simulasyon"]
    h = oz[(oz.duzey == "hane") & (oz.yanlilik_turu == "yok")]
    hb = oz[(oz.duzey == "hane") & (oz.tahminci == "lojistik_ana_etki")]
    W, H = st.TAM_CM, 6.12
    alt = 1.02
    eh = H - alt - (UST + 0.3)
    konum = [(1.2, 4.4), (6.5, 4.4), (12.2, W - 0.35 - 12.2)]
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    axs = [eksen_cm(fig, W, H, x, alt, w, eh) for x, w in konum]
    xt = sorted(h.Delta_nominal.unique())
    petrol = [st.oklch(0.32, 0.07, 205), st.oklch(0.52, 0.09, 205), st.oklch(0.71, 0.08, 205)]
    seriler_a = [("lojistik_ana_etki", petrol[0], "o"), ("lojistik_esnek", petrol[1], "s"), ("dogrusal_olasilik", petrol[2], "^")]
    seriler_b = seriler_a[:2]
    seriler_c = [("yok", "-"), ("toplamsal", (0, (0.9, 1.5))), ("carpimsal", (0, (3, 1.6)))]
    lw = st.CIZGI * 1.3
    boy = {"o": st.ISARET * 0.85, "s": st.ISARET * 0.8, "^": st.ISARET * 0.95}

    def ciz(ax, d, x, y, renk, ls="-", isaret="o"):
        d = d.sort_values(x)
        ax.plot(d[x], d[y], color=renk, lw=lw, ls=ls, zorder=3, solid_joinstyle="round")
        ax.plot(d[x], d[y], ls="none", marker=isaret, ms=boy[isaret], mfc=renk, mec=renk, zorder=4)

    def anahtar(ax, w_cm, ogeler, ust=0.985):
        gl = 0.45
        for i, (renk, ad, ls, isaret) in enumerate(ogeler):
            yy = ust - i * 0.33 / eh
            ax.plot([0.04, 0.04 + gl / w_cm], [yy, yy], transform=ax.transAxes, color=renk, lw=lw, ls=ls, clip_on=False)
            ax.plot([0.04 + gl / 2 / w_cm], [yy], transform=ax.transAxes, marker=isaret, ms=boy[isaret], mfc=renk, mec=renk, ls="none", clip_on=False)
            ax.text(0.04 + (gl + 0.12) / w_cm, yy, ad, transform=ax.transAxes, ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)

    for t, renk, isaret in seriler_a:
        ciz(axs[0], h[h.tahminci == t], "gercek_Delta", "red_iki_yonlu", renk, isaret=isaret)
    for t, renk, isaret in seriler_b:
        ciz(axs[1], h[h.tahminci == t], "gercek_Delta", "red_carpim", renk, isaret=isaret)
    for k, ls in seriler_c:
        ciz(axs[2], hb[hb.yanlilik_turu == k], "gercek_Delta", "yanlilik", petrol[0], ls)
    for ax in axs[:2]:
        for r in (0.05, 0.8):
            ax.axhline(r, color=st.REFERANS, lw=st.INCE, ls=st.KESIK, zorder=1)
        ax.set_ylim(0, 1.0)
        y_eksen(ax, [0, 0.2, 0.4, 0.6, 0.8, 1.0], etiket=["0", "20", "40", "60", "80", "100"])
    axs[0].set_ylabel(sm["y_red"])
    axs[2].axhline(0, color=st.IKINCIL, lw=st.EKSEN, zorder=1)
    yv = hb.yanlilik
    yt = tick_dizi(min(yv.min(), 0), max(yv.max(), 0), adim_sec(max(yv.max(), 0) - min(yv.min(), 0), 5))
    axs[2].set_ylim(yt[0], yt[-1])
    y_eksen(axs[2], yt, baslik=sm["y_yanlilik"], ondalik=0 if float(yt[1] - yt[0]).is_integer() else 1)
    for i, ax in enumerate(axs):
        ax.set_xlim(xt[0] - 0.2, xt[-1] + 0.2)
        x_eksen(ax, xt)
        ax.spines["bottom"].set_bounds(xt[0] - 0.2, xt[-1] + 0.2)
    fig.text((konum[0][0] + (konum[2][0] + konum[2][1] - konum[0][0]) / 2) / W, 0.19 / H, sm["x"], ha="center", va="bottom", fontsize=st.S_KUCUK,
             color=st.MUREKKEP)
    harf_baslik(fig, W, H, 0.15, H - UST, "a")
    harf_baslik(fig, W, H, konum[1][0], H - UST, "b")
    harf_baslik(fig, W, H, konum[2][0] - 1.05, H - UST, "c")
    anahtar(axs[1], konum[1][1], [(renk, sm["tahminci"][t], "-", isaret) for t, renk, isaret in seriler_a], ust=0.74)
    anahtar(axs[2], konum[2][1], [(petrol[0], sm["yanlilik"][k], ls, "o") for k, ls in seriler_c])
    return st.kaydet(fig, "simulasyon")

def lca_profil():
    a = oku("fig3a_lca_profil.csv")
    a = a[a.model == "ortak"]
    c = oku("fig4c_lca_yuk.csv")
    c = c[(c.model == "ortak") & (c.sonuc == "Y_saglik_yuk") & (c.olcu == "prevalence") & c.ayar.isin(["adjusted", "adjusted + A"])]
    L = ET["lca"]
    siniflar = a[["sinif", "sinif_ad", "sinif_payi"]].drop_duplicates().sort_values("sinif")
    K = len(siniflar)
    W = st.TAM_CM
    lab, kol, ara, ara2 = 3.45, 1.95, 0.8, 0.65
    eks_h = K * 1.0
    alt = 1.27
    gidalar = {"et": "et_tavuk_balik_siklik", "meyve": "meyve_siklik", "sebze": "sebze_siklik"}
    renk_kat = {"he090": {0: st.A_RENK[0], 1: st.A_RENK[1]}}
    for gv, gida in gidalar.items():
        r3 = st.GIDA_RAMPA[gida]
        renk_kat[gv] = {0: r3[0], 1: r3[1], 2: r3[2]} if gv == "et" else {0: r3[0], 1: st.GIDA_ARA[gida], 2: r3[1], 3: r3[2]}
    kk = L["kategori_kisa"]
    an_satir = max(len(kk[gv]) for gv, _ in L["gostergeler"])
    basliklar = {gv: dengeli_sar(gad, kol) for gv, gad in L["gostergeler"]}
    n_bas = max(len(v) for v in basliklar.values())
    kt = SATIR * 1.12
    cip = 0.16
    an_ust = alt + eks_h + 0.2 + an_satir * kt
    baslik_y = an_ust + 0.12
    H = baslik_y + n_bas * SATIR + 0.25
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    for i, (gv, gad) in enumerate(L["gostergeler"]):
        x0 = lab + i * (kol + ara)
        ax = eksen_cm(fig, W, H, x0, alt, kol, eks_h)
        for j, r in enumerate(siniflar.itertuples()):
            d = a[(a.sinif == r.sinif) & (a.gosterge == gv)].sort_values("kategori_kod", ascending=gv != "he090")
            if d.empty:
                raise SystemExit("LCA profili yok: %s %s" % (gv, r.sinif))
            sol = 0.0
            for q in d.itertuples():
                ax.add_patch(Rectangle((sol, j - 0.15), 100 * q.olasilik, 0.3, facecolor=renk_kat[gv][int(q.kategori_kod)], edgecolor="none"))
                sol += 100 * q.olasilik
        ax.set_xlim(0, 100)
        ax.set_ylim(K - 0.5, -0.5)
        ax.set_yticks([])
        sade(ax, sol=False)
        x_eksen(ax, [0, 100])
        fig.text(x0 / W, baslik_y / H, "\n".join(basliklar[gv]), ha="left", va="bottom", fontsize=st.S_KUCUK, color=st.MUREKKEP, fontweight=st.AGIR, linespacing=1.05)
        for q, (k_, ad) in enumerate(sorted(kk[gv].items(), key=lambda t: int(t[0]))):
            yy = an_ust - (q + 0.5) * kt
            fig.patches.append(Rectangle((x0 / W, (yy - 0.11) / H), cip / W, 0.22 / H, transform=fig.transFigure, facecolor=renk_kat[gv][int(k_)], edgecolor="none"))
            fig.text((x0 + cip + 0.12) / W, yy / H, ad, ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    son_x = lab + 3 * (kol + ara) + cip + 0.12 + max(metin_gen(ad) for ad in kk[L["gostergeler"][-1][0]].values())
    eksen_y = alt - 0.5
    fig.text((lab + 2 * kol + 1.5 * ara) / W, eksen_y / H, L["eksen_profil"], ha="center", va="top", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    ax0 = fig.axes[0]
    for j, r in enumerate(siniflar.itertuples()):
        yf = ax0.transData.transform((0, j))[1] / fig.bbox.height
        satirlar = dengeli_sar(r.sinif_ad, lab - 0.35) + [f"{st.sayi(r.sinif_payi, 1)}% {L['pay']}"]
        for q, sat in enumerate(satirlar):
            fig.text(0.15 / W, yf + ((len(satirlar) - 1) / 2 - q) * SATIR / H, sat, ha="left", va="center", fontsize=st.S_KUCUK,
                     color=st.MUREKKEP if q < len(satirlar) - 1 else st.IKINCIL)
    dx0 = lab + 4 * kol + 3 * ara + ara2
    if son_x > dx0 - 0.15:
        raise SystemExit("LCA sıklık anahtarı (b) alanına taşıyor")
    b_w = W - dx0 - 0.4
    bx = eksen_cm(fig, W, H, dx0, alt, b_w, eks_h)
    stiller = [("adjusted", st.karistir(st.MUREKKEP, 0.45), -0.14), ("adjusted + A", st.MUREKKEP, 0.14)]
    for ay, renk, dy in stiller:
        x = c[c.ayar == ay]
        for j, r in enumerate(siniflar.itertuples()):
            q = x[x.sinif == r.sinif]
            if len(q) != 1:
                raise SystemExit("LCA yük satırı yok: %s %s" % (ay, r.sinif))
            q = q.iloc[0]
            yatay_ga(bx, j + dy, q.tahmin, q.alt, q.ust, renk)
    xt = yuk_ust()
    bx.set_xlim(0, xt[-1])
    bx.set_ylim(K - 0.5, -0.5)
    bx.set_yticks([])
    sade(bx, sol=False)
    x_eksen(bx, xt)
    fig.text((dx0 + b_w / 2) / W, eksen_y / H, "\n".join(dengeli_sar(L["eksen_yuk"], b_w + 0.1)), ha="center", va="top",
             fontsize=st.S_KUCUK, color=st.MUREKKEP, linespacing=1.05)
    yy = H - 0.2 - 1.5 * kt
    for ay, renk, _ in stiller:
        satirlar = sar(L["ayar"][ay], b_w - 0.5)
        isaret_cizgi(fig, W, H, dx0, yy, renk)
        for q, sat in enumerate(satirlar):
            fig.text((dx0 + 0.5) / W, (yy - q * kt) / H, sat, ha="left", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)
        yy -= len(satirlar) * kt
    if yy + 0.5 * kt < alt + eks_h + 0.1:
        raise SystemExit("LCA (b) anahtarı eksene iniyor")
    harf_baslik(fig, W, H, 0.15, H - UST, "a")
    harf_baslik(fig, W, H, dx0, H - UST, "b")
    return st.kaydet(fig, "lca_profil")


def duzey_bantlari(ax, xs, renkler, alt, ust, gen=0.86, oran=0.28):
    for x, r in zip(xs, renkler):
        ax.add_patch(Rectangle((x - gen / 2, alt), gen, ust - alt, facecolor=st.karistir(r, oran), edgecolor="none", zorder=0))


def siddet():
    e6 = oku("kesif_E6.csv")
    hc = oku("kesif_E6_hucre.csv")
    hc = hc[hc.analiz == "E6"]
    if (hc[["n", "olay"]].min(axis=1) < 20).any():
        raise SystemExit("siddet: n < 20 hücre var; figür çizilmedi")
    S = ET["siddet"]
    xs = [0, 1, 2]
    W = st.TAM_CM
    alt, eks_h = 1.55, 4.6
    H = alt + eks_h + 0.68
    sol_a, w_a = 1.25, 6.6
    sol_b = sol_a + w_a + 1.55
    w_b = W - sol_b - 0.2
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    ax = eksen_cm(fig, W, H, sol_a, alt, w_a, eks_h)
    bx = eksen_cm(fig, W, H, sol_b, alt, w_b, eks_h)
    p = {(a, s): olcu(e6, f"temel.p{a}_S{s}") for a in (0, 1) for s in xs}
    ymax = max(v[2] for v in p.values())
    yt = tick_dizi(0, ymax, adim_sec(ymax, 5))
    duzey_bantlari(ax, xs, st.SIDDET, 0, yt[-1])
    for a in (0, 1):
        dx = 0.11 if a else -0.11
        ax.plot([x + dx for x in xs], [p[(a, s)][0] for s in xs], color=st.karistir(st.A_RENK[a], 0.45), lw=st.BAGLANTI, zorder=2)
        for s in xs:
            dikey_ga(ax, s + dx, *p[(a, s)], st.A_RENK[a], dolu=st.A_DOLU[a], boyut=st.ISARET + 0.6)
    ax.set_ylim(0, yt[-1])
    ax.set_xlim(-0.5, 2.5)
    y_eksen(ax, yt, baslik=S["eksen_y"])
    d = {(m, s): olcu(e6, f"{m}.D{s}") for m in ("temel", "ihtiyac") for s in xs}
    lo = min(0, min(v[1] for v in d.values()))
    hi = max(v[2] for v in d.values())
    dt = tick_dizi(lo, hi, adim_sec(hi - lo, 5))
    duzey_bantlari(bx, xs, st.SIDDET, dt[0], dt[-1])
    bx.axhline(0, color=st.IKINCIL, lw=st.EKSEN, zorder=1)
    for m, dx, dolu, isaret in (("temel", -0.12, True, "o"), ("ihtiyac", 0.12, False, "D")):
        for s in xs:
            dikey_ga(bx, s + dx, *d[(m, s)], st.MUREKKEP, dolu=dolu, boyut=st.ISARET + (0.6 if isaret == "o" else 0.2), isaret=isaret)
    bx.set_ylim(dt[0], dt[-1])
    bx.set_xlim(-0.5, 2.5)
    y_eksen(bx, dt, baslik=S["eksen_fark"])
    for a_ in (ax, bx):
        a_.set_xticks(xs)
        a_.set_xticklabels(["\n".join(dengeli_sar(t, 1.9)) for t in S["duzey"]])
        a_.tick_params(axis="x", length=0, labelcolor=st.MUREKKEP)
        a_.spines["bottom"].set_bounds(-0.5, 2.5)
    fig.text((sol_a + (sol_b + w_b - sol_a) / 2) / W, 0.18 / H, S["eksen_x"], ha="center", va="bottom", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    harf_baslik(fig, W, H, 0.15, H - UST, "a")
    harf_baslik(fig, W, H, sol_b - 1.2, H - UST, "b")
    yb = H - UST
    isaret_anahtar(fig, W, H, 0.15 + harf_gen(), yb, [(st.A_RENK[1], st.A_AD[1], st.A_DOLU[1]), (st.A_RENK[0], st.A_AD[0], st.A_DOLU[0])])
    isaret_anahtar(fig, W, H, sol_b - 1.2 + harf_gen(), yb, [(st.MUREKKEP, S["model"]["temel"], True), (st.MUREKKEP, S["model"]["ihtiyac"], False, "D")])
    return st.kaydet(fig, "siddet")


def yuk_kronik():
    s = sayilar()
    h1 = pd.read_csv(st.VERI / "H1_hane_gcomp_sonuclari.csv")
    h1 = h1[h1.model == s["H1_hane"]["model"]]
    hc = {(a, c): olcu(h1, f"p{a}{c}") for a in (0, 1) for c in (0, 1)}
    ymax = max(v[2] for v in hc.values())
    W = 9.0
    alt, eks_h = 0.95, 4.6
    H = alt + eks_h + 0.35
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    ax = eksen_cm(fig, W, H, 1.35, alt, W - 1.35 - 0.15, eks_h)
    renk_c = [st.IKINCIL, st.GRUP_RENK["kronik"]]
    duzey_bantlari(ax, [0, 1], renk_c, 0, tick_dizi(0, ymax, adim_sec(ymax, 5))[-1], gen=0.8, oran=0.16)
    hucre_paneli(ax, [0, 1], hc, bek=[(1, olcu(h1, "beklenti11")[0])], xetiket=[iki_satir(t) for t in ET["hucre_x"]["kronik"]],
                 ymax=ymax, ybaslik=ET["eksen"]["yuzde_yuk"], seri_etiket=True, bek_etiket=True)
    return st.kaydet(fig, "yuk_kronik")


def kisitlilik_baglam():
    eu = oku("kesif_ek2_eurostat.csv")
    e1 = oku("kesif_E1_bilesenler.csv")
    e1 = e1[e1.analiz == "E1_bilesen_G"]
    B = ET["baglam"]
    D3 = ET["siddet"]["duzey"]
    W = st.TAM_CM
    sol, sag, ara = 1.25, 0.2, 0.6
    pw = (W - sol - sag - 2 * ara) / 3
    alt_d, eks_d = 1.0, 2.9
    ust_d = alt_d + eks_d
    cap_y = ust_d + 1.25
    alt, eks_h = cap_y + 1.05, 4.2
    H = alt + eks_h + 0.85 + 0.42
    yb = H - UST - 0.42
    eu_kenar = [st.oklch(0.72, 0.09, 290), st.SIDDET[1], st.SIDDET[2]]
    fig = plt.figure(figsize=(W * st.CM, H * st.CM))
    gos = ["meal", "medical", "medicines"]
    ymax = max(eu[["ust", "eurostat_TR_2025", "eurostat_EU27_2025"]].max())
    yt = tick_dizi(0, ymax, adim_sec(ymax, 5))
    for i, g in enumerate(gos):
        x_sol = sol + i * (pw + ara)
        ax = eksen_cm(fig, W, H, x_sol, alt, pw, eks_h)
        d = eu[eu.gosterge == g].sort_values("duzey")
        for _, r in d.iterrows():
            x = int(r.duzey)
            renk = st.SIDDET[x]
            ax.bar(x - 0.19, r.eurostat_TR_2025, 0.36, color=renk, edgecolor="none", zorder=2)
            ax.bar(x + 0.19, r.eurostat_EU27_2025, 0.36, facecolor="white", edgecolor=eu_kenar[x], lw=0.8, hatch="//////", zorder=2)
            dikey_ga(ax, x - 0.19, r.yuzde, r.alt, r.ust, st.MUREKKEP, dolu=False, boyut=st.ISARET - 0.4, z=5)
        ax.set_ylim(0, yt[-1])
        ax.set_xlim(-0.55, 2.55)
        ax.set_xticks([0, 1, 2])
        ax.set_xticklabels(["\n".join(dengeli_sar(t, 1.5)) for t in D3])
        ax.tick_params(axis="x", length=0, labelcolor=st.MUREKKEP)
        if i == 0:
            y_eksen(ax, yt, baslik=B["eksen_y"])
        else:
            y_eksen(ax, yt)
            ax.set_yticklabels([])
        harf_baslik(fig, W, H, x_sol - (0.85 if i == 0 else 0.3), H - UST, "abc"[i], ad=B["panel"][g])
    fig.text((sol + (3 * pw + 2 * ara) / 2) / W, cap_y / H, B["eksen_x"], ha="center", va="baseline", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    x = 0.15 + harf_gen()
    for ad, tur in ((B["seri"]["TR"], "dolu"), (B["seri"]["EU"], "tarali")):
        for j in range(3):
            kenar = st.SIDDET[j] if tur == "dolu" else eu_kenar[j]
            fig.patches.append(Rectangle(((x + 0.22 * j) / W, (yb - 0.02) / H), 0.2 / W, 0.2 / H, transform=fig.transFigure,
                                         facecolor=st.SIDDET[j] if tur == "dolu" else "white", edgecolor=kenar, lw=0.6, hatch="//////" if tur == "tarali" else None))
        fig.text((x + 0.78) / W, yb / H, ad, ha="left", va="baseline", fontsize=st.S_KUCUK, color=st.MUREKKEP)
        x += 0.78 + metin_gen(ad) + 0.45
    fig.lines.append(Line2D([(x + 0.15) / W], [(yb + 0.07) / H], transform=fig.transFigure, marker="o", ms=st.ISARET - 0.4, mfc="white", mec=st.MUREKKEP, mew=st.ISARET_KENAR, ls="none"))
    fig.text((x + 0.4) / W, yb / H, B["seri"]["yerel"], ha="left", va="baseline", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    etiket_gen = max(metin_gen(B["e1_sonuc"][o], agir=st.AGIR) for o in ("N", "Y"))
    duzey_gen = max(metin_gen(t) for t in B["e1_duzey"].values())
    x_bas = sol - 0.85
    xd = x_bas + etiket_gen + 0.5 + duzey_gen + 0.25
    wd = W - xd - sag - 0.3
    dx = eksen_cm(fig, W, H, xd, alt_d, wd, eks_d)
    ytr = dx.get_yaxis_transform()
    satir = [("N", 0), ("N", 1), ("Y", 0), ("Y", 1)]
    vals = {(o, g): olcu(e1, f"{o}.D_G{g}") for o, g in satir}
    lo = min(0, min(v[1] for v in vals.values()))
    hi = max(v[2] for v in vals.values())
    xt = tick_dizi(lo, hi, adim_sec(hi - lo, 4))
    ypos = {("N", 0): 0, ("N", 1): 0.75, ("Y", 0): 2.0, ("Y", 1): 2.75}
    for k, yy in ypos.items():
        renk = st.GRUP_RENK["gali"] if k[1] == 1 else st.IKINCIL
        yatay_ga(dx, yy, *vals[k], renk, dolu=True, boyut=st.ISARET + 0.4)
        dx.text(-0.25 / wd, yy, B["e1_duzey"][str(k[1])], transform=ytr, ha="right", va="center", fontsize=st.S_KUCUK, color=st.MUREKKEP)
    for o, yy in (("N", 0.375), ("Y", 2.375)):
        dx.text((x_bas - xd) / wd, yy, B["e1_sonuc"][o], transform=ytr, ha="left", va="center", fontsize=st.S_KUCUK, fontweight=st.AGIR, color=st.MUREKKEP)
    dx.axvline(0, color=st.IKINCIL, lw=st.EKSEN, zorder=1)
    dx.set_ylim(3.2, -0.45)
    dx.set_yticks([])
    sade(dx, sol=False)
    dx.set_xlim(xt[0], xt[-1])
    x_eksen(dx, xt, baslik=B["e1_eksen"])
    harf_baslik(fig, W, H, sol - 0.85, ust_d + 0.45, "d", ad=B["panel"]["e1"])
    return st.kaydet(fig, "kisitlilik_baglam")



ICERIK = {
    "akis_ortusme": akis_ortusme,
    "kirilganlik_ortusme": kirilganlik_ortusme,
    "diyet_kirilgan": diyet_kirilgan,
    "yuk_kronik": yuk_kronik,
    "siddet": siddet,
    "yiyememek_yememek": yiyememek_yememek,
    "ozgulluk": ozgulluk,
    "gelir_yuk": gelir_yuk,
    "merdiven": merdiven,
    "lca_profil": lca_profil,
    "simulasyon": simulasyon,
    "kisitlilik_baglam": kisitlilik_baglam,
}


def main():
    st.stil_kur()
    istenen = sys.argv[1:] or list(ICERIK)
    for ad in istenen:
        if ad not in ICERIK:
            raise SystemExit("bilinmeyen figür: %s" % ad)
        for yol in ICERIK[ad]():
            print(yol.relative_to(st.KOK))


if __name__ == "__main__":
    main()
