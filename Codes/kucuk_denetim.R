# Küçük hücre denetimi. analiz.R sonunda, sayilar.json yazıldıktan sonra çalışır; Rscript ile tek başına da çalışır.
# Denetlenen: (1) hücre CSV'lerinde ve sayilar.json'da 20'den küçük n ya da olay yok; (2) gizli hücresi olan her A satırında en az iki hücre gizli
# (tamamlayıcı gizleme satır içinde; satır toplamı yayımlanmış olsa da tek hücre türetilemez); (3) gizli hücresi olan analizlerin tahmin
# CSV'lerinde olay toplamı ve küçük hücreye dayanan Delta/RERI/AP yok; (4) ek_E1 tablosu ile kesif_hucre_sayilari.csv aynı hücreyi gizliyor (tablolar.R içinde).
suppressPackageStartupMessages({ library(data.table); library(jsonlite) })
kucuk_denetim <- function(kok = ".") {
  yol <- function(...) file.path(kok, ...)
  hata <- character(0)
  # hücre dosyaları ve tamamlayıcı gizleme grupları (analiz.R ve kesif.R'deki kucuk_maskele çağrılarıyla aynı)
  hucre_dosya <- list("Results/kesif_hucre_sayilari.csv" = c("analiz", "sonuc", "A"), "Results/ikincil_hucre_sayilari.csv" = c("analiz", "A"),
                      "Results/on_kontroller/ok4_eski_hipotez_hucre.csv" = "A", "Results/on_kontroller/ok9_kategori_hane.csv" = "degisken",
                      "Results/on_kontroller/ok9_kategori_yetiskin.csv" = "degisken", "Results/on_kontroller/ok9_kategori_yetiskin_et.csv" = "degisken",
                      "Results/table1_veri_uzun.csv" = c("degisken", "g"), "Results/tableS1_veri_uzun.csv" = c("degisken", "g"),
                      "Results/kesif_E6_hucre_sayilari.csv" = c("analiz", "sonuc", "A"), "Results/kesif_E1_bilesenler_hucre.csv" = c("analiz", "sonuc", "degistirici", "A"))
  gizli_an <- character(0)
  for (f in names(hucre_dosya)) {
    h <- fread(yol(f))
    for (v in intersect(c("n", "olay"), names(h))) if (any(!is.na(h[[v]]) & h[[v]] < 20)) hata <- c(hata, paste0(f, ": ", v, " < 20"))
    h[, gizli_ := is.na(n)]
    sat <- h[, .(gizli = sum(gizli_)), by = c(hucre_dosya[[f]])]
    if (any(sat$gizli == 1L)) hata <- c(hata, paste0(f, ": tek gizli hücreli grup"))
    if ("analiz" %in% names(h)) gizli_an <- union(gizli_an, unique(h[gizli_ == TRUE, analiz]))
  }
  for (f in c("Results/kesif_E0_tuketim_sikligi.csv", "Results/tuketim_sikligi_dagilim.csv")) {
    if (any(c("n", "N") %in% names(fread(yol(f), nrows = 1)))) hata <- c(hata, paste0(f, ": hücre düzeyinde ağırlıksız sayım var"))
  }
  ik <- fread(yol("Results/ikincil_kesifsel_sonuclar.csv"))
  e1 <- fread(yol("Results/kesif_E1_yiyememek_yememek.csv"))
  tah <- rbind(ik[, .(analiz, olcu, tahmin, olay)], e1[, .(analiz, olcu, tahmin, olay)], fill = TRUE)
  tah[analiz == "eski_hipotez_AxB", analiz := "E1_D6_plan_kesifsel"]
  bak <- tah[analiz %in% gizli_an]
  if (any(!is.na(bak$olay))) hata <- c(hata, "gizli hücreli analizde olay toplamı açık")
  if (any(!is.na(bak[olcu %in% c("Delta", "RERI", "AP"), tahmin]))) hata <- c(hata, "gizli hücreli analizde Delta/RERI/AP açık")
  ok4 <- fread(yol("Results/on_kontroller/ok4_eski_hipotez_hucre.csv"))
  mde <- fread(yol("Results/on_kontroller/mde_kaba.csv"))
  if (anyNA(ok4$olay) && any(!is.na(mde[duzey == "eski_hipotez", delta_ham]))) hata <- c(hata, "mde_kaba.csv: gizli hücreli eski hipotezde kaba Δ açık")
  yuru <- function(x, y) {
    if (is.data.frame(x)) {
      for (v in intersect(c("n", "olay"), names(x))) {
        s <- suppressWarnings(as.numeric(x[[v]]))
        if (any(!is.na(s) & s < 20)) hata <<- c(hata, paste0("sayilar.json", y, ": ", v, " < 20"))
      }
    } else if (is.list(x)) {
      if (all(c("n", "olay") %in% names(x))) for (v in c("n", "olay")) {
        s <- suppressWarnings(as.numeric(unlist(x[[v]])))
        if (any(!is.na(s) & s < 20)) hata <<- c(hata, paste0("sayilar.json", y, ": ", v, " < 20"))
      }
      for (k in seq_along(x)) yuru(x[[k]], paste0(y, "/", if (is.null(names(x))) k else names(x)[k]))
    }
  }
  yuru(fromJSON(yol("Results/sayilar.json")), "")
  # genel tarama: Results/ altındaki bütün CSV'lerde (tablolar hariç; onlar aşağıda) sütun adından
  # bağımsız olarak tamsayı yazılmış her hücrede 1–19 değeri aranır; metin ya da ondalık içeren karma sütunlar da taranır. Beyaz liste: kod, anahtar, sınıf ve
  # parametre sütunları (her dosyada); dosyaya özgü kod sütunları ve bilinçli akış ve eksik veri sayıları (K85). Results/eurostat/ taranmaz: Eurostat'ın
  # yayımladığı yüzdelerdir, sayım değildir (ek 2, K92).
  kod_sutun <- c("A", "B", "B_hane", "C_fert", "C_hane", "C_hane_gali", "M3", "E65", "gelir_E3", "yas3", "gali", "kir_E5", "k", "K", "sira", "sinif", "kategori",
                 "kategori_kod", "kesme", "npar", "df", "df1", "df2", "homojenlik_df", "dec", "gelir_dilim5", "tr63_haric", "kisitli", "birincil", "aralik90_icinde", "turetilmis",
                 "baslangic", "yakinsayan", "yakinsadi", "en_iyi_tekrar_yuzde", "stepmix_sinif", "polca_sinif", "MODUL1_H_1", "tabaka", "seyrek_tabaka", "hucre_z_gt3",
                 "Delta_nominal", "gercek_Delta", "marj", "red_carpim", "red_iki_yonlu")
  bilincli <- c("ok3_kronik_eksik.csv:yetiskinsiz_hane", "ok7_eksik_veri.csv:eksik",
                "ok9_kategori_hane.csv:deger", "ok9_kategori_yetiskin.csv:deger", "ok9_kategori_yetiskin_et.csv:deger", "table1_veri_uzun.csv:g",
                "tableS1_veri_uzun.csv:g", "H2_gelir_dilimine_gore.csv:gelir", "kesif_E1_esdegerlik.csv:en_kucuk_marj_izgara",
                "kesif_E6_hucre_sayilari.csv:S", "kesif_E1_bilesenler_hucre.csv:G", "ek2_kapi_sayimlar.csv:beklenen", "ek2_kapi_sayimlar.csv:bulunan",
                paste0("kesif_E6_bootstrap_kayit.csv:", c("iter_medyan", "iter_maks", "basarisiz", "yakinsamadi", "bos_duzey", "sonlu_degil")),
                "kesif_E6_ortak_destek.csv:tabaka_hucre_bos", "kesif_E6_ortak_destek.csv:tabaka_hucre_20_alti",
                paste0("kesif_ek2_eurostat_karsilastirma.csv:", c("duzey", "eurostat_TR_2025", "eurostat_EU27_2025")), "kesif_ek2_eurostat_yerel.csv:duzey")
  bilincli_json <- c("^/kesif_ek2/kapi/[0-9]+/(beklenen|bulunan)$", "^/kesif_ek2/E6/hucre/[0-9]+/S$", "^/kesif_ek2/E6/ortak_destek/[0-9]+/tabaka_hucre_(bos|20_alti)$",
                     "^/kesif_ek2/E6/bootstrap_kayit/[0-9]+/(iter_medyan|iter_maks|basarisiz|yakinsamadi|bos_duzey|sonlu_degil)$", "^/kesif_ek2/medeni_durum/medeni_eksik$",
                     "^/kesif_ek2/eurostat/[0-9]+/(duzey|eurostat_TR_2025|eurostat_EU27_2025)$")
  yayimlanmis <- function(f) grepl("/eurostat/", gsub("\\\\", "/", f))
  for (f in list.files(yol("Results"), pattern = "[.]csv$", recursive = TRUE, full.names = TRUE)) {
    if (startsWith(basename(f), "._") || startsWith(basename(f), "Table") || yayimlanmis(f)) next
    d <- tryCatch(fread(f, colClasses = "character"), error = function(e) NULL)
    if (is.null(d)) { hata <- c(hata, paste0(basename(f), ": okunamadı")); next }
    for (v in setdiff(names(d), kod_sutun)) {
      if (paste0(basename(f), ":", v) %in% bilincli) next
      x <- trimws(d[[v]][!is.na(d[[v]])])
      s <- as.numeric(x[grepl("^[0-9]+$", x)])
      if (any(s >= 1 & s < 20)) hata <- c(hata, paste0(basename(f), ": ", v, " sütununda 1–19 tamsayı"))
    }
  }
  # aynı genel tarama Results/ altındaki JSON dosyalarında (sayilar.json ve kapı kopyası): her tamsayı yaprak; anahtar adı (dizi öğesinde üst anahtar) beyaz listede değilse 1–19 hata
  jyuru <- function(x, y, ad, f) {
    if (is.list(x)) {
      for (k in seq_along(x)) {
        a <- if (is.null(names(x)) || names(x)[k] == "") ad else names(x)[k]
        jyuru(x[[k]], paste0(y, "/", if (is.null(names(x)) || names(x)[k] == "") k else names(x)[k]), a, f)
      }
    } else if (is.numeric(x) && length(x) == 1L && !is.na(x) && x == round(x) && x >= 1 && x < 20 && !ad %in% kod_sutun && !any(vapply(bilincli_json, grepl, logical(1), x = y))) {
      hata <<- c(hata, paste0(basename(f), y, ": 1–19 tamsayı"))
    }
  }
  for (f in list.files(yol("Results"), pattern = "[.]json$", recursive = TRUE, full.names = TRUE)) {
    if (startsWith(basename(f), "._") || yayimlanmis(f)) next
    jyuru(fromJSON(f, simplifyVector = FALSE), "", "", f)
  }
  # tablolar: bir blokta bir sayım sütununda tek gizli hücre ("<20" ya da "–") varsa ve öbür hücreler sayımsa, blok toplamından türetilebilir
  for (f in list.files(yol("Results"), pattern = "^Table.*[.]csv$", recursive = TRUE, full.names = TRUE)) {
    if (startsWith(basename(f), "._")) next
    m <- as.matrix(fread(f, colClasses = "character", fill = TRUE))
    m[is.na(m)] <- ""
    k <- ncol(m)
    if (k < 3) next
    bas <- apply(m[, 2:(k - 1), drop = FALSE], 1, function(r) all(r == ""))
    blok <- cumsum(bas)
    for (b in unique(blok)) {
      ix <- which(blok == b & !bas)
      for (j in 2:k) {
        x <- trimws(m[ix, j])
        x <- x[x != ""]
        cift <- grepl("^[^/]+ / [^/]+$", x)
        alt <- if (any(cift)) list(sol = sub(" / .*$", "", x[cift]), sag = sub("^.* / ", "", x[cift])) else list(tek = x)
        for (a in names(alt)) {
          z <- trimws(alt[[a]])
          gz <- startsWith(z, "<20") | z == "–"
          sy <- grepl("^[0-9][0-9,]*$", z)
          if (sum(gz) == 1L && any(sy) && all(gz | sy)) hata <- c(hata, paste0(basename(f), ": blok ", b, ", sütun ", j, if (a != "tek") paste0(" (", a, ")") else "", ": tek gizli sayım"))
        }
      }
    }
  }
  # log: data.table baskılarında "n" ya da "olay" sütununda 20'den küçük değer (başlık satırı + "1:" ile başlayan satırlar; sütun sayısı tutan satırlar)
  for (f in list.files(yol("Results", "log"), pattern = "[.]txt$", full.names = TRUE)) {
    s <- iconv(readLines(f, warn = FALSE), "UTF-8", "UTF-8", sub = "?")
    bas <- NULL
    for (x in s) {
      tk <- strsplit(trimws(x), "\\s+")[[1]]
      if (grepl("^\\s*[0-9]+:\\s", x)) {
        if (!is.null(bas) && length(tk) == length(bas) + 1L) for (v in intersect(c("n", "olay"), bas)) {
          d <- suppressWarnings(as.numeric(tk[match(v, bas) + 1L]))
          if (!is.na(d) && d < 20) hata <- c(hata, paste0(basename(f), ": ", v, " < 20 (", trimws(x), ")"))
        }
      } else if (!grepl("^\\s*<", x)) bas <- if (any(tk %in% c("n", "olay"))) tk else NULL
    }
  }
  hata
}
if (sys.nframe() == 0L) {
  a <- commandArgs(trailingOnly = TRUE)
  h <- kucuk_denetim(if (length(a)) a[1] else ".")
  if (length(h)) { cat("HATA\n", paste0("- ", unique(h), "\n"), sep = "") ; quit(status = 1) }
  cat("küçük hücre denetimi: HATA 0\n")
}
