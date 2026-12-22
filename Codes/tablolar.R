suppressPackageStartupMessages({
  library(flextable)
  library(officer)
  library(openxlsx)
})
oge <- fromJSON("Codes/oge_sirasi.json")
tno <- function(k) {
  r <- oge$tablolar[[k]]
  if (is.null(r)) stop("Codes/oge_sirasi.json içinde tablo yok: ", k)
  r
}
dosya_adi <- function(k) paste0(gsub(" ", "", tno(k), fixed = TRUE), "_", k)
tablo_klasor <- function(k) if (grepl("^Table S", tno(k))) "Results/Supplementary" else "Results"
word_sablon <- file.path(ddir, "word_bos.docx")
py_word <- Sys.getenv("PYTHON_WORD", py)
word_var <- file.exists("Codes/word_dogal.py")
if (word_var && !file.exists(word_sablon)) system2(py_word, c("-I", shQuote(normalizePath("Codes/word_dogal.py")), "--sablon-olustur", shQuote(file.path(normalizePath(ddir), "word_bos.docx"))))
if (word_var && !file.exists(word_sablon)) stop("Word boş belge şablonu oluşturulamadı: ", word_sablon)
tyazi <- "Palatino Linotype"
simge_re <- "(_|\\^)\\{([^}]*)\\}"
duz <- function(x) gsub(simge_re, "\\2", x)
parcala <- function(s) {
  m <- gregexpr(simge_re, s, perl = TRUE)[[1]]
  bas <- c(1, m + attr(m, "match.length"))
  out <- list()
  for (k in seq_along(m)) {
    if (m[k] > bas[k]) out[[length(out) + 1]] <- as_chunk(substr(s, bas[k], m[k] - 1))
    tok <- substr(s, m[k], m[k] + attr(m, "match.length")[k] - 1)
    ic <- sub(simge_re, "\\2", tok)
    out[[length(out) + 1]] <- if (substr(tok, 1, 1) == "_") as_sub(ic) else as_sup(ic)
  }
  if (bas[length(bas)] <= nchar(s)) out[[length(out) + 1]] <- as_chunk(substr(s, bas[length(bas)], nchar(s)))
  out
}
hucre_ceviri <- c(ortak = "Joint affordability × meat indicator", dort = "Four separate indicators", unadjusted = "Unadjusted", adjusted = "Adjusted",
                  `adjusted + A` = "Adjusted, plus food affordability", `A = 0 (standardized over class and covariates)` = "Able to afford (standardized over class and covariates)",
                  `A = 1 (standardized over class and covariates)` = "Unable to afford (standardized over class and covariates)", `A = 1 vs A = 0, net of class` = "Unable vs able to afford, net of class",
                  prevalence = "Prevalence, %", `prevalence by A` = "Prevalence, %", `PD vs reference` = "PD vs reference class, pp", `PR vs reference` = "PR vs reference class",
                  `PD A1 vs A0` = "PD, pp", `PR A1 vs A0` = "PR")
kucuk_not <- "† 20–50 events or observations in the cell; cells with fewer than 20 are not shown."
tasarim_not <- "Strata and primary sampling units are not released with the data; intervals account for household clustering only and may be too narrow."
tasarim_disi <- c("ek_simulasyon", "ek_yazilim", "ek_tanimlar", "ek_kovaryat_secimi")
kucuk_yaz <- function(n, deger) if (is.na(n) || n < 20) "<20" else paste0(deger, if (n <= 50) "†" else "")
kisaltma <- c(AP = "attributable proportion", BCH = "Bolck–Croon–Hagenaars", BIC = "Bayesian information criterion", `EU-27` = "the 27 member states of the European Union",
              GALI = "Global Activity Limitation Indicator", ICC = "intraclass correlation", LPM = "linear probability model",
              NUTS = "Nomenclature of Territorial Units for Statistics", OR = "odds ratio", PD = "prevalence difference", PR = "prevalence ratio",
              MCSE = "Monte Carlo standard error", RERI = "relative excess risk due to interaction", SE = "standard error", df = "degrees of freedom", `WG-SS` = "Washington Group Short Set on Functioning", pp = "percentage points")
kisaltma_notu <- function(metin) {
  metin <- paste(metin, collapse = " ")
  kul <- names(kisaltma)[vapply(names(kisaltma), function(k) grepl(paste0("(^|[^A-Za-z])", k, "([^A-Za-z]|$)"), metin), logical(1))]
  kucuk_metin <- tolower(metin)
  tanimli <- vapply(kul, function(k) {
    a <- tolower(kisaltma[[k]])
    any(vapply(c(paste0(tolower(k), ", ", a), paste0(tolower(k), ", standardized ", a), paste0(a, " (", tolower(k), ")")), grepl, logical(1), x = kucuk_metin, fixed = TRUE))
  }, logical(1))
  kul <- kul[!tanimli]
  if (!length(kul)) return(character(0))
  kul <- kul[order(tolower(kul))]
  paste0("Abbreviations: ", paste(paste0(kul, ", ", kisaltma[kul]), collapse = "; "), ".")
}
kucuk_gizle <- function(tb) {
  m <- tb$m
  bas <- tb$ana
  for (i in seq_len(nrow(m))) {
    if (i %in% tb$ara) {
      bas <- unlist(m[i, ], use.names = FALSE)
      next
    }
    for (j in which(grepl("^((modal|total) )?(events|n)( |$)|( |^)n$", tolower(trimws(bas))))) {
      v <- m[i, j]
      if (is.na(v) || v == "") next
      parca <- strsplit(v, " / ", fixed = TRUE)[[1]]
      sayi_mi <- grepl("^[0-9]+$", parca)
      parca[sayi_mi & suppressWarnings(as.integer(parca)) < 20] <- "<20"
      m[i, j] <- paste(parca, collapse = " / ")
    }
  }
  tb$m <- m
  tb
}
ilk_kucuk <- function(x) paste0(tolower(substr(x, 1, 1)), substring(x, 2))
terim_duzelt <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  ceviri <- c("Cannot afford" = "Unable to afford", "cannot afford" = "unable to afford", "Can afford" = "Able to afford", "can afford" = "able to afford",
              "cannot vs can afford" = "unable vs able to afford", "with disability (WG-SS)" = "with functional difficulty (Washington Group Short Set)",
              "Neighbouring" = "Neighboring", "cannot vs able to afford" = "unable vs able to afford",
              "Affordability of a protein meal x " = "Food affordability × ", "afford a protein meal" = "afford a meal with meat, chicken or fish",
              "marginal of joint item" = "margin of the joint item", "Disability (WG-SS)" = "Functional difficulty (WG-SS)",
              "adds disability and bad self-rated health counts" = "adds counts of adults with functional difficulty and with bad self-rated health",
              "documents the clustering effect only" = "documents the influence of clustering only", "Effect-modification screen" = "Heterogeneity screen",
              "households that unable to afford" = "households unable to afford", "region fixed effects" = "region indicators",
              "Main-effects logistic g-computation (H1 main estimator)" = "Main-effects logistic (main estimator of Hypothesis 1)",
              "Flexible logistic g-computation" = "Flexible logistic", "Linear probability product term" = "Linear probability",
              "The cell with <20 events is not shown separately; Δ uses its model-based value and is exploratory." = "Δ uses the model-based value of the cell with fewer than 20 events and is exploratory.",
              "Cells with <20 events are not shown separately; their model-based values enter the contrasts." = "Model-based values of cells with fewer than 20 events enter the contrasts.",
              "(Hypothesis 1: main-effects logistic g-computation with core and need covariates; Hypothesis 2: flexible logistic g-computation)" = "(main-effects logistic g-computation with core and need covariates)",
              "; for Hypothesis 2 only linearization-based uncertainty is computed for that row and is not shown." = ".",
              "In the two activity-limitation modifier rows the number" = paste0("The activity-limitation modifier rows are exploratory, because several modifier definitions were compared (", tno("ek_E2"), "). In both rows the number"),
              "the second row adds the number of adults with chronic illness (0, 1, 2, ≥3)." = "the second row adds the number of adults with chronic illness (0, 1, 2, ≥3); both rows are comparable with Δ of the Core model of the adjustment ladder (without the need indicator), not with the main estimate.",
              "BLRT, bootstrap likelihood ratio test of K vs K − 1 classes." = "BLRT, bootstrap likelihood ratio test of K vs K − 1 classes with 100 parametric bootstrap samples (smallest attainable p = 0.010, shown at that resolution) and the null distribution simulated without weights; not used for model selection.",
              "95% CI from household-level bootstrap with posterior probabilities held fixed." = "95% CI from household-level bootstrap with posterior probabilities held fixed; the intervals do not include uncertainty in the measurement model.",
              "n, unweighted number of adults; %, weighted column percentage (weight FB030). p, Rao–Scott F-adjusted chi-square test accounting for household clustering." = "p, Rao–Scott F-adjusted chi-square test. In the Adults and Households rows, % is the row percentage by affordability.",
              " | able to afford (from joint item)" = " among those able to afford (from joint item)", " | unable to afford (from joint item)" = " among those unable to afford (from joint item)",
              " x " = " × ", "a meal with meat, chicken or fish every second day" = "a meal with meat, chicken or fish (or vegetarian equivalent) every second day")
  for (k in names(ceviri)) x <- gsub(k, ceviri[[k]], x, fixed = TRUE)
  tam <- hucre_ceviri[x]
  x[!is.na(tam)] <- tam[!is.na(tam)]
  x <- gsub("events ([0-9]|1[0-9]) /", "events <20 /", x)
  x <- gsub("with ([0-9]|1[0-9]) events", "with fewer than 20 events", x)
  x <- gsub("<=", "≤", gsub(">=", "≥", x, fixed = TRUE), fixed = TRUE)
  x <- gsub("\\bvs\\b(?!\\.)", "vs.", x, perl = TRUE)
  x <- gsub("(?<![0-9A-Za-z.])([0-9]+)\\+(?![0-9])", "≥\\1", x, perl = TRUE)
  gsub("(^|[ (\\[,;/])-([0-9.])", "\\1\u2212\\2", x)
}
blok <- function(disp, baslik = NULL, grup_satir = integer(0), girinti = integer(0), kalin = list(), italik = integer(0), yay = list(), ara_yinele = FALSE) {
  disp <- as.data.frame(disp, stringsAsFactors = FALSE, check.names = FALSE)
  list(disp = disp, baslik = baslik, grup_satir = as.integer(grup_satir), girinti = as.integer(girinti), kalin = kalin, italik = as.integer(italik), yay = yay, ara_yinele = ara_yinele)
}
eski_blok <- function(ad, baslik = NULL, satir = NULL) {
  t <- tablo_listesi[[ad]]
  if (is.null(t)) stop("tablo_listesi içinde yok: ", ad)
  d <- t$disp
  gs <- t$grup_satir
  gi <- t$girinti
  kl <- t$kalin
  if (!is.null(satir)) {
    yeni <- match(seq_len(nrow(d)), satir)
    d <- d[satir, , drop = FALSE]
    gs <- yeni[gs][!is.na(yeni[gs])]
    gi <- yeni[gi][!is.na(yeni[gi])]
    kl <- Filter(Negate(is.null), lapply(kl, function(z) if (!is.na(yeni[z[1]])) c(yeni[z[1]], z[2]) else NULL))
  }
  blok(d, baslik, gs, gi, kl)
}
blok_genis <- function(disp, baslik, nc) {
  disp <- as.data.frame(disp, stringsAsFactors = FALSE, check.names = FALSE)
  k <- nc - ncol(disp)
  if (k <= 0) return(blok(disp, baslik))
  ad <- names(disp)
  yeni <- cbind(disp[1], as.data.frame(matrix("", nrow(disp), k), stringsAsFactors = FALSE), disp[-1])
  names(yeni) <- c(ad[1], rep("", k), ad[-1])
  blok(yeni, baslik, yay = list(c(1, k + 1)))
}
tekrar_bosalt <- function(x) {
  x <- as.character(x)
  x[c(FALSE, x[-1] == x[-length(x)])] <- ""
  x
}
tablo_birlestir <- function(bloklar) {
  nc <- max(vapply(bloklar, function(b) ncol(b$disp), integer(1)))
  ana <- names(bloklar[[1]]$disp)
  ana <- c(ana, rep("", nc - length(ana)))
  satir <- list()
  grup <- integer(0)
  ara <- integer(0)
  gir <- integer(0)
  kal <- list()
  ita <- integer(0)
  bir <- list()
  ekle <- function(v) {
    v <- c(as.character(v), rep("", nc - length(v)))
    satir[[length(satir) + 1]] <<- v
    length(satir)
  }
  son <- ana
  for (b in bloklar) {
    if (!is.null(b$baslik)) grup <- c(grup, ekle(b$baslik))
    ad <- c(names(b$disp), rep("", nc - ncol(b$disp)))
    yeni_ara <- integer(0)
    if (!identical(trimws(ad), trimws(son)) || isTRUE(b$ara_yinele)) {
      yeni_ara <- ekle(trimws(ad))
      ara <- c(ara, yeni_ara)
      son <- ad
    }
    n0 <- length(satir)
    for (i in seq_len(nrow(b$disp))) ekle(unlist(b$disp[i, ], use.names = FALSE))
    for (y in b$yay) for (i in c(yeni_ara, n0 + seq_len(nrow(b$disp)))) bir[[length(bir) + 1]] <- c(i, y[1], y[2])
    grup <- c(grup, n0 + b$grup_satir)
    gir <- c(gir, n0 + b$girinti)
    ita <- c(ita, n0 + b$italik)
    kal <- c(kal, lapply(b$kalin, function(z) c(n0 + z[1], z[2])))
  }
  m <- as.data.frame(do.call(rbind, satir), stringsAsFactors = FALSE)
  names(m) <- paste0("s", seq_len(nc))
  list(m = m, ana = ana, grup = grup, ara = ara, gir = gir, kal = kal, ita = ita, bir = bir)
}
genislik_uyari <- character(0)
genislik_dolgu <- character(0)
yazi_gen <- function(x, kalin = FALSE) {
  x <- duz(x[x != ""])
  if (!length(x)) return(0)
  as.numeric(systemfonts::string_width(x, family = tyazi, size = 9, res = 720, weight = if (kalin) "bold" else "normal")) / 720 * 1.06
}
kelime_gen <- function(x, kalin = FALSE) {
  w <- unlist(strsplit(duz(x[x != ""]), " +"))
  w <- w[w != ""]
  if (!length(w)) 0 else max(yazi_gen(w, kalin))
}
ilk_gruplar <- function(tb) {
  m <- tb$m
  n <- nrow(m)
  govde <- setdiff(seq_len(n), c(tb$grup, tb$ara))
  b1 <- unlist(lapply(tb$bir, function(b) if (b[2] == 1) b[1]))
  aday <- govde[!govde %in% b1 & m[[1]][govde] != ""]
  L <- vapply(aday, function(i) {
    k <- 1L
    r <- i + 1L
    while (r <= n && r %in% govde && !r %in% b1 && m[[1]][r] == "") {
      k <- k + 1L
      r <- r + 1L
    }
    k
  }, integer(1))
  data.frame(i = aday, L = L)
}
sutun_genislik <- function(tb, maks, ad = "", pay = 10 / 72, son = FALSE) {
  m <- tb$m
  nc <- ncol(m)
  n <- nrow(m)
  birlesik <- matrix(FALSE, n, nc)
  for (b in tb$bir) birlesik[b[1], b[2]:b[3]] <- TRUE
  grup_tek <- integer(0)
  for (i in tb$grup) {
    dolu <- which(unlist(m[i, -1], use.names = FALSE) != "") + 1L
    j2 <- if (length(dolu)) min(dolu) - 1L else nc
    if (j2 > 1) birlesik[i, seq_len(j2)] <- TRUE else grup_tek <- c(grup_tek, i)
  }
  govde <- setdiff(seq_len(n), c(tb$grup, tb$ara))
  gs <- tb$grup
  ana <- terim_duzelt(tb$ana)
  tam <- kel <- numeric(nc)
  for (j in seq_len(nc)) {
    x <- terim_duzelt(m[[j]][govde][!birlesik[govde, j]])
    gx <- if (j > 1) terim_duzelt(m[[j]][gs][!birlesik[gs, j]]) else character(0)
    g1 <- if (j == 1) terim_duzelt(m[[1]][grup_tek]) else character(0)
    tam[j] <- max(0, yazi_gen(c(x, gx)), yazi_gen(g1, TRUE))
    if (j == 1) {
      ig <- ilk_gruplar(tb)
      t1 <- if (nrow(ig)) yazi_gen(terim_duzelt(m[[1]][ig$i])) + ifelse(ig$i %in% tb$gir, 12 / 72, 0) else 0
      if (nrow(ig)) t1 <- ifelse(ig$L > 1, t1 / ig$L * 1.15, t1)
      tam[j] <- max(0, t1, yazi_gen(g1, TRUE))
    }
    bas <- c(ana[j], terim_duzelt(m[[j]][tb$ara][!birlesik[tb$ara, j]]))
    kel[j] <- max(kelime_gen(bas, TRUE), kelime_gen(c(x, gx)), kelime_gen(g1, TRUE))
  }
  atom <- tam <= 1.45
  atom[1] <- FALSE
  w <- numeric(nc)
  w[atom] <- pmax(tam[atom], kel[atom]) + pay
  mt <- which(!atom)
  enaz <- kel[mt] + pay
  ist <- pmax(tam[mt], kel[mt]) + pay
  kalan <- maks - sum(w[atom])
  if (kalan < sum(enaz)) {
    if (!son) return(structure(numeric(0), dar = TRUE))
    genislik_uyari <<- c(genislik_uyari, paste0(ad, ": sığmıyor (", round(sum(w[atom]) + sum(enaz), 2), " > ", maks, " in)"))
    w[mt] <- enaz
    w <- w * maks / sum(w)
  } else if (sum(ist) <= kalan) {
    w[mt] <- ist
  } else {
    w[mt] <- enaz + (kalan - sum(enaz)) * (ist - enaz) / sum(ist - enaz)
  }
  artan <- maks - sum(w)
  if (artan > 0.01 && length(tb$bir)) {
    ek <- numeric(nc)
    for (b in tb$bir) {
      if (b[2] == 1 || b[3] == b[2]) next
      txt <- terim_duzelt(m[[b[2]]][b[1]])
      if (txt == "") next
      eksik <- yazi_gen(txt) + pay - sum(w[b[2]:b[3]])
      if (eksik > 0) ek[b[2]:b[3]] <- pmax(ek[b[2]:b[3]], eksik / (b[3] - b[2] + 1))
    }
    if (sum(ek) > 0) w <- w + ek * min(1, artan / sum(ek))
    artan <- maks - sum(w)
  }
  if (son && artan > 0.01 && any(atom)) w[atom] <- w[atom] + artan / sum(atom)
  w
}
bos_sutun_at <- function(tb, k) {
  if (length(tb$bir)) return(tb)
  veri <- setdiff(seq_len(nrow(tb$m)), c(tb$ara, tb$grup))
  bos <- which(vapply(tb$m, function(x) all(is.na(x[veri]) | x[veri] == ""), logical(1)))
  bos <- bos[bos > 1]
  if (!length(bos)) return(tb)
  message(k, ": boş sütun çıkarıldı: ", paste(trimws(tb$ana[bos]), collapse = ", "))
  kalan <- setdiff(seq_len(ncol(tb$m)), bos)
  tb$m <- tb$m[, kalan, drop = FALSE]
  names(tb$m) <- paste0("s", seq_along(kalan))
  tb$ana <- tb$ana[kalan]
  tb$kal <- Filter(Negate(is.null), lapply(tb$kal, function(z) if (z[2] %in% kalan) c(z[1], match(z[2], kalan)) else NULL))
  tb
}
tablo_ft <- function(tb, ust = NULL, notlar = character(0), yatay = FALSE, ad = "") {
  m <- tb$m
  nc <- ncol(m)
  m[] <- lapply(m, terim_duzelt)
  ft <- flextable(m)
  ft <- set_header_labels(ft, values = setNames(as.list(duz(terim_duzelt(tb$ana))), names(m)))
  if (!is.null(ust)) ft <- add_header_row(ft, values = duz(terim_duzelt(ust$degerler)), colwidths = ust$genislik, top = TRUE)
  ft <- border_remove(ft)
  kalin_c <- fp_border(color = "black", width = 1)
  ince <- fp_border(color = "black", width = 0.5)
  ft <- font(ft, fontname = tyazi, part = "all")
  ft <- fontsize(ft, size = 9, part = "all")
  ft <- bold(ft, part = "header")
  ft <- align(ft, align = "center", part = "header")
  ft <- align(ft, j = 1, align = "left", part = "all")
  if (nc > 1) ft <- align(ft, j = 2:nc, align = "center", part = "body")
  ft <- valign(ft, valign = "center", part = "header")
  ft <- padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  if (!is.null(ust)) {
    ft <- merge_h(ft, i = 1, part = "header")
    bas_j <- cumsum(c(1, head(ust$genislik, -1)))
    for (k in which(ust$degerler != "" & ust$genislik > 1)) ft <- hline(ft, i = 1, j = bas_j[k]:(bas_j[k] + ust$genislik[k] - 1), border = ince, part = "header")
    for (k in which(ust$genislik == 1)) ft <- merge_v(ft, j = bas_j[k], part = "header")
  }
  ft <- hline_top(ft, border = kalin_c, part = "header")
  ft <- hline_bottom(ft, border = ince, part = "header")
  ft <- hline_bottom(ft, border = kalin_c, part = "body")
  for (j in seq_len(nc)) for (i in which(grepl(simge_re, m[[j]]))) ft <- compose(ft, i = i, j = j, part = "body", value = do.call(as_paragraph, parcala(m[[j]][i])))
  hi <- nrow_part(ft, "header")
  ana <- terim_duzelt(tb$ana)
  for (j in which(grepl(simge_re, ana))) ft <- compose(ft, i = hi, j = j, part = "header", value = do.call(as_paragraph, parcala(ana[j])))
  if (length(tb$ara)) {
    ft <- bold(ft, i = tb$ara, part = "body")
    ft <- hline(ft, i = tb$ara, border = ince, part = "body")
    ft <- hline(ft, i = tb$ara - 1L, border = ince, part = "body")
  }
  if (length(tb$grup)) {
    for (i in tb$grup) {
      dolu <- which(unlist(m[i, -1], use.names = FALSE) != "") + 1L
      j2 <- if (length(dolu)) min(dolu) - 1L else nc
      if (j2 > 1) ft <- merge_h_range(ft, i = i, j1 = 1, j2 = j2, part = "body")
    }
    ft <- bold(ft, i = tb$grup, j = 1, part = "body")
    ft <- align(ft, i = tb$grup, j = 1, align = "left", part = "body")
  }
  if (length(tb$gir)) ft <- padding(ft, i = tb$gir, j = 1, padding.left = 12, part = "body")
  if (length(tb$ita)) ft <- italic(ft, i = tb$ita, j = 1, part = "body")
  for (kh in tb$kal) ft <- bold(ft, i = kh[1], j = kh[2], part = "body")
  notlar <- terim_duzelt(notlar)
  for (k in seq_along(notlar)) ft <- add_footer_lines(ft, values = duz(notlar[k]))
  for (k in which(grepl(simge_re, notlar))) ft <- compose(ft, i = k, j = 1, part = "footer", value = do.call(as_paragraph, parcala(notlar[k])))
  if (length(notlar)) {
    ft <- fontsize(ft, size = 8, part = "footer")
    ft <- font(ft, fontname = tyazi, part = "footer")
    ft <- padding(ft, padding.top = 0, padding.bottom = 0, part = "footer")
  }
  for (b in tb$bir) {
    ft <- merge_h_range(ft, i = b[1], j1 = b[2], j2 = b[3], part = "body")
    if (b[2] > 1) ft <- align(ft, i = b[1], j = b[2]:b[3], align = "left", part = "body")
  }
  ig <- ilk_gruplar(tb)
  for (r in which(ig$L > 1)) {
    ft <- merge_at(ft, i = ig$i[r]:(ig$i[r] + ig$L[r] - 1L), j = 1, part = "body")
    ft <- valign(ft, i = ig$i[r], j = 1, valign = "top", part = "body")
  }
  maks <- if (yatay) 9.9 else 6.6
  gen <- sutun_genislik(tb, maks, ad)
  if (isTRUE(attr(gen, "dar"))) {
    gen <- sutun_genislik(tb, maks, ad, pay = 4 / 72, son = TRUE)
    ft <- padding(ft, padding.left = 2, padding.right = 2, part = "header")
    ft <- padding(ft, padding.left = 2, padding.right = 2, part = "body")
    if (length(tb$gir)) ft <- padding(ft, i = tb$gir, j = 1, padding.left = 12, part = "body")
    genislik_dolgu <<- c(genislik_dolgu, ad)
  }
  ft <- width(ft, width = gen)
  if (length(c(tb$grup, tb$ara))) ft <- keep_with_next(ft, i = sort(unique(c(tb$grup, tb$ara))), value = TRUE, part = "body")
  ft <- set_table_properties(ft, layout = "fixed", opts_word = list(split = FALSE, repeat_headers = !length(tb$ara)))
  ft
}
tablo_baslik_fpar <- function(no, metin) {
  fpar(ftext(paste0(no, ". "), prop = fp_text(font.family = tyazi, font.size = 9, bold = TRUE)),
       ftext(duz(terim_duzelt(metin)), prop = fp_text(font.family = tyazi, font.size = 9)),
       fp_p = fp_par(keep_with_next = TRUE, padding.bottom = 4))
}
tablo_wb <- createWorkbook()
xl_s <- list(govde = createStyle(fontName = tyazi, fontSize = 9, valign = "center"),
             baslik = createStyle(fontName = tyazi, fontSize = 9, textDecoration = "bold", halign = "center", valign = "center", wrapText = TRUE),
             ust = createStyle(border = "top", borderStyle = "medium"), alt_ince = createStyle(border = "bottom", borderStyle = "thin"),
             alt_kalin = createStyle(border = "bottom", borderStyle = "medium"), not = createStyle(fontName = tyazi, fontSize = 8),
             kalin = createStyle(textDecoration = "bold"), tbaslik = createStyle(fontName = tyazi, fontSize = 10, textDecoration = "bold"))
uretilen_tablolar <- character(0)
tablo_uret <- function(k, metin, bloklar, notlar = character(0), ust = NULL, yatay = FALSE) {
  tb <- kucuk_gizle(tablo_birlestir(bloklar))
  if (is.null(ust)) tb <- bos_sutun_at(tb, k)
  tb$ana <- trimws(tb$ana)
  if (!is.null(ust)) ust$degerler <- trimws(ust$degerler)
  notlar <- gsub("†[^.]*\\.?", "", notlar)
  notlar <- gsub("Cells with n < 20 are not shown\\.?", "", notlar)
  notlar <- trimws(gsub("  +", " ", notlar))
  notlar <- notlar[notlar != ""]
  govde <- terim_duzelt(unlist(tb$m, use.names = FALSE))
  if (!k %in% tasarim_disi && any(grepl("95% CI|bootstrap|Rao–Scott", c(notlar, tb$ana, ust$degerler)))) notlar <- c(notlar, tasarim_not)
  if (any(grepl("†", govde, fixed = TRUE) | grepl("<20", govde, fixed = TRUE))) notlar <- c(notlar, kucuk_not)
  notlar <- c(notlar, kisaltma_notu(terim_duzelt(c(metin, govde, tb$ana, ust$degerler, notlar))))
  ft <- tablo_ft(tb, ust, notlar, yatay, k)
  klasor <- tablo_klasor(k)
  dir.create(klasor, showWarnings = FALSE, recursive = TRUE)
  eski <- list.files(klasor, paste0("^TableS?[0-9]+_", k, "[.](docx|csv)$"), full.names = TRUE)
  eski <- eski[!startsWith(basename(eski), paste0(dosya_adi(k), "."))]
  if (length(eski)) file.remove(eski)
  yol <- file.path(klasor, paste0(dosya_adi(k), ".docx"))
  if (word_var) {
    doc <- read_docx(path = word_sablon)
    doc <- body_set_default_section(doc, prop_section(page_size = page_size(orient = if (yatay) "landscape" else "portrait"), page_margins = page_mar(top = 0.8, bottom = 0.8, left = 0.8, right = 0.8)))
    doc <- body_add_fpar(doc, tablo_baslik_fpar(tno(k), metin))
    doc <- body_add_flextable(doc, ft)
    print(doc, target = yol)
  }
  m <- tb$m
  m[] <- lapply(m, function(x) duz(terim_duzelt(x)))
  ana <- duz(terim_duzelt(tb$ana))
  if (!is.null(ust)) ana <- trimws(ifelse(rep(ust$degerler, ust$genislik) != "" & rep(ust$genislik, ust$genislik) > 1, paste(rep(duz(terim_duzelt(ust$degerler)), ust$genislik), ana), ana))
  dolu <- ana != ""
  ana[dolu] <- make.unique(ana[dolu])
  names(m) <- ana
  csv <- file.path(klasor, paste0(dosya_adi(k), ".csv"))
  fwrite(m, csv, bom = TRUE)
  if (length(notlar)) cat(paste0("\"", gsub("\"", "\"\"", duz(terim_duzelt(notlar))), "\""), file = csv, sep = "\n", append = TRUE)
  sayfa <- substr(dosya_adi(k), 1, 31)
  addWorksheet(tablo_wb, sayfa)
  writeData(tablo_wb, sayfa, paste0(tno(k), ". ", terim_duzelt(metin)), startRow = 1, startCol = 1)
  addStyle(tablo_wb, sayfa, xl_s$tbaslik, rows = 1, cols = 1)
  ana_x <- terim_duzelt(tb$ana)
  if (!is.null(ust)) ana_x <- trimws(ifelse(rep(ust$degerler, ust$genislik) != "" & rep(ust$genislik, ust$genislik) > 1, paste(rep(terim_duzelt(ust$degerler), ust$genislik), ana_x), ana_x))
  writeData(tablo_wb, sayfa, t(ana_x), startRow = 3, startCol = 1, colNames = FALSE)
  addStyle(tablo_wb, sayfa, xl_s$baslik, rows = 3, cols = seq_along(ana), gridExpand = TRUE)
  addStyle(tablo_wb, sayfa, xl_s$ust, rows = 3, cols = seq_along(ana), gridExpand = TRUE, stack = TRUE)
  addStyle(tablo_wb, sayfa, xl_s$alt_ince, rows = 3, cols = seq_along(ana), gridExpand = TRUE, stack = TRUE)
  mx <- tb$m
  mx[] <- lapply(mx, terim_duzelt)
  writeData(tablo_wb, sayfa, mx, startRow = 4, startCol = 1, colNames = FALSE)
  addStyle(tablo_wb, sayfa, xl_s$govde, rows = 3 + seq_len(nrow(m)), cols = seq_along(ana), gridExpand = TRUE, stack = TRUE)
  addStyle(tablo_wb, sayfa, xl_s$alt_kalin, rows = 3 + nrow(m), cols = seq_along(ana), gridExpand = TRUE, stack = TRUE)
  if (length(c(tb$grup, tb$ara))) addStyle(tablo_wb, sayfa, xl_s$kalin, rows = 3 + c(tb$grup, tb$ara), cols = 1, stack = TRUE)
  if (length(notlar)) {
    writeData(tablo_wb, sayfa, terim_duzelt(notlar), startRow = 4 + nrow(m), startCol = 1)
    addStyle(tablo_wb, sayfa, xl_s$not, rows = 3 + nrow(m) + seq_along(notlar), cols = 1, stack = TRUE)
  }
  setColWidths(tablo_wb, sayfa, cols = seq_along(ana), widths = c(48, rep(16, length(ana) - 1)))
  uretilen_tablolar <<- c(uretilen_tablolar, yol)
  invisible(yol)
}

terim_ad <- c(f_gelir = "Equivalized income quintile", f_nyet = "Number of adults", f_cocuk = "Members aged <18 years", f_yasli = "Members aged ≥65 years",
              f_rcins = "Sex of reference person", f_egmax = "Highest education of adults", f_bolge = "Region (NUTS-1)", f_ngali = "Number of adults with activity limitation",
              f_nengel = "Number of adults with functional difficulty (WG-SS)", f_nkotu = "Number of adults with bad self-rated health")
tabakalama_ad <- c("gelir x bolge" = "Income quintile × region", "gelir x egitim (3)" = "Income quintile × education (3 groups)",
                   "gelir x bolge x egitim (3)" = "Income quintile × region × education (3 groups)", "gelir x bolge x egitim (5)" = "Income quintile × region × education (5 groups)")
ortusme_tab <- rbindlist(kaba_ortusme)
ortusme_blok <- function(x, sonuc_ad) data.frame(Outcome = sonuc_ad, Stratification = unname(tabakalama_ad[x$tabakalama]), Strata = nfmt(x$tabaka),
                                                 `Sparse strata` = nfmt(x$seyrek_tabaka), `Weighted share in sparse strata, %` = f1(x$seyrek_nufus_payi), check.names = FALSE)

ort_G <- hane_m[C_hane_gali == 1, .N]
ort_C <- hane_m[C_hane == 1, .N]
ort_GC <- hane_m[C_hane_gali == 1 & C_hane == 1, .N]
ortusme_not <- paste0("The two conditions overlap: of the ", nfmt(ort_G), " households with an adult with activity limitation, ", nfmt(ort_GC), " (", f1(100 * ort_GC / ort_G),
                      "%) also have an adult with chronic illness, and ", nfmt(ort_GC), " of the ", nfmt(ort_C), " households with an adult with chronic illness (", f1(100 * ort_GC / ort_C), "%) have an adult with activity limitation.")
mf <- fread("Results/H1_model_farki_ayristirma.csv")
yon_ad <- c("minimale tek tek ekleme" = "Added one at a time to the minimal model", "nihaiden tek tek cikarma" = "Removed one at a time from the fully adjusted model")
s5_eski <- tablo_listesi$TableS5
if (s5_eski$disp$Item[10] != "2025") stop("TableS5 (eski): 10. satır 2025 alt başlığı değil")
s5_tut <- c(1L, 11L:nrow(s5_eski$disp))
s5_b <- eski_blok("TableS5", satir = s5_tut)
s5_b$disp <- data.frame(Item = s5_b$disp$Item, n = "", Events = "", s5_b$disp[, -1], check.names = FALSE)
s5_b$kalin <- lapply(s5_b$kalin, function(z) c(z[1], z[2] + 2L))
ev5 <- regmatches(s5_b$disp$Item, regexec("[(]events ([0-9]+) / ([0-9]+)[)]", s5_b$disp$Item))
for (i in which(lengths(ev5) == 3)) {
  s5_b$disp[i, 4] <- kucuk_yaz(as.integer(ev5[[i]][2]), s5_b$disp[i, 4])
  s5_b$disp[i, 5] <- kucuk_yaz(as.integer(ev5[[i]][3]), s5_b$disp[i, 5])
  s5_b$disp$Item[i] <- sub(ev5[[i]][1], "", s5_b$disp$Item[i], fixed = TRUE)
  s5_b$disp$Item[i] <- trimws(s5_b$disp$Item[i])
}
s13_uzak <- tablo_listesi$TableS4$disp
ev13 <- suppressWarnings(as.integer(gsub(",", "", s13_uzak[["Modal events"]], fixed = TRUE)))
for (i in which(!is.na(ev13) & s13_uzak[["Estimate (95% CI)"]] != "")) s13_uzak[["Estimate (95% CI)"]][i] <- kucuk_yaz(ev13[i], s13_uzak[["Estimate (95% CI)"]][i])
s14_b <- eski_blok("TableS7")
yan_ad <- c(None = "No bias", "Additive false positives (0.02)" = "Additive bias (false positives 0.02)", "Multiplicative (×1.3)" = "Multiplicative bias (×1.3)")
yb <- s14_b$disp[["Response bias"]]
s14_b$disp[["Response bias"]] <- ifelse(yb %in% names(yan_ad), yan_ad[yb], yb)
ks <- function(a) {
  x <- kesif_sonuc[[a]]
  if (is.null(x)) stop("kesif_sonuc içinde yok: ", a)
  x
}
kv <- function(tb, o, d = 1) {
  x <- tb[olcu == o]
  if (!nrow(x)) return("")
  ga(x$tahmin[1], x$alt[1], x$ust[1], d, bos_deger(o))
}
kv90 <- function(tb, o, d = 2) {
  x <- tb[olcu == o]
  ga(x$tahmin[1], x$alt90[1], x$ust90[1], d)
}
kesif_not <- "Exploratory analysis; no adjustment for multiplicity."
e1_hucre_ad <- c(p00 = "Able to afford, eats fruit and vegetables both daily", p01 = "Able to afford, not both daily", p10 = "Unable to afford, eats fruit and vegetables both daily", p11 = "Unable to afford, not both daily")
e1_kars_ad <- c(K1 = "K1: unable minus able to afford, not both daily, pp", K2 = "K2: not both daily minus both daily, able to afford, pp", K3 = "K3: unable minus able to afford, both daily, pp",
                K4 = "K4: not both daily minus both daily, unable to afford, pp", Etkilesim = "Additive interaction, pp")
e1_kolon <- function(an) {
  tb <- ks(an)
  bcol <- if (an == "E1_hane") "B_hane" else "B"
  h <- kesif_hucre_tum[analiz == an]
  hc <- lapply(names(e1_hucre_ad), function(k) {
    x <- h[A == as.integer(substr(k, 2, 2)) & get(bcol) == as.integer(substr(k, 3, 3))]
    c(nfmt(x$n), nfmt(x$olay), kucuk_yaz(min(x$n, x$olay), kv(tb, k)))
  })
  kr <- lapply(names(e1_kars_ad), function(k) c("", "", kv(tb, k, 2)))
  do.call(rbind, c(hc, kr, list(c("", "", kv90(tb, "K2")))))
}
e1_m <- cbind(c(unname(e1_hucre_ad), unname(e1_kars_ad), "K2, 90% CI"), e1_kolon("E1_ana"), e1_kolon("E1_hane"))
e1_d1 <- setNames(as.data.frame(e1_m, stringsAsFactors = FALSE), c("Group or contrast", "n", "Events", "Standardized % or difference (95% CI)", "n ", "Events ", "Standardized % or difference (95% CI) "))
s9d <- tablo_listesi$TableS9$disp
e1_d6 <- data.table(a = sub(", daily fruit and vegetables$", ", eats fruit and vegetables both daily", s9d$Group), b = s9d$n, c = s9d$Events,
                    d = sub("^<20 events$", "<20", s9d[["Standardized % (95% CI)"]]), e = "", f = "", g = "")
ev9 <- suppressWarnings(as.integer(gsub(",", "", s9d$Events, fixed = TRUE)))
gizli9 <- startsWith(s9d$Events, "<20") | (!is.na(ev9) & ev9 < 20)
s9_tamam <- FALSE
for (grp in c("^(Can|Able to) afford, ", "^(Cannot|Unable to) afford, ")) {
  sat_g <- grepl(grp, s9d$Group)
  if (sum(sat_g & gizli9) == 1L && any(sat_g & !gizli9 & !is.na(ev9))) {
    e1_d6$c[sat_g & !gizli9 & !is.na(ev9)] <- "–"
    s9_tamam <- TRUE
  }
}
setnames(e1_d6, names(e1_d1))
madde_not <- "Fruit includes canned or dried fruit and excludes juice; vegetables or salad exclude potatoes, soup and juice. Meat, chicken or fish does not cover other protein sources such as legumes, eggs or dairy."
iki_gun <- kesif_ek$E0_frek[gida %in% c("meyve_siklik", "sebze_siklik") & k == 5 & !grup %in% c("Income quintile Q2", "Income quintile Q3", "Income quintile Q4", "Income quintile Q5 (highest)") & n_grup >= 20]
gunluk_not <- paste0("Daily denotes at least once a day; consumption twice a day or more was reported by at most ", f1(max(iki_gun$yuzde)), "% of adults in any group (fruit or vegetables, by affordability); results for other frequency thresholds in ", tno("ek_tuketim_duyarlilik"), ".")
e0 <- kesif_sonuc$E0
e0_kisi_t <- e0[bolum == "E0_toplam"]
e0_g <- e0[bolum == "E0_grup"]
e0_t <- e0[bolum == "E0_tuketim"]
e0_ad <- c("Adults, all" = "All adults", "Aged 18–39 years" = "Adults aged 18–39 years", "Aged 40–64 years" = "Adults aged 40–64 years", "Aged ≥65 years" = "Adults aged ≥65 years",
           "Chronic illness" = "Adults with chronic illness", "Activity limitation" = "Adults with activity limitation", "Vulnerability markers: 0" = "Number of vulnerability markers: none",
           "Vulnerability markers: 1" = "Number of vulnerability markers: one", "Vulnerability markers: 2" = "Number of vulnerability markers: two", "Vulnerability markers: 3" = "Number of vulnerability markers: three", "Income quintile Q1 (lowest)" = "Adults in the lowest income fifth")
e0_ad_f <- function(x) ifelse(x %in% names(e0_ad), e0_ad[x], x)
e0_g[, grup := e0_ad_f(grup)]
e0_t[, grup := e0_ad_f(grup)]
e0_tk <- function(gad, v, a) {
  x <- e0_t[grup == gad & sonuc == v & A == a]
  if (!nrow(x) || min(x$n, x$olay) < 20) return("<20")
  paste0(f1(x$yuzde), if (min(x$n, x$olay) <= 50) "†" else "")
}
e0_b2 <- rbindlist(lapply(unname(e0_ad), function(gad) {
  x <- e0_g[grup == gad]
  if (nrow(x) != 1) stop("E0 grubu bulunamadı: ", gad)
  r <- data.table(Group = gad, n = nfmt(x$n), `Persons, millions` = f1(x$temsil_milyon), `% (95% CI)` = ga(x$A1_yuzde, x$A1_alt, x$A1_ust), `Persons, millions ` = f1(x$A1_milyon))
  for (v in h2_y) for (a in 0:1) r[[paste0(v, a)]] <- e0_tk(gad, v, a)
  r
}))
setnames(e0_b2, 6:11, paste0(rep(c("Able", "Unable"), 3), rep(c("", " ", "  "), each = 2)))
e0_k_sec <- c("All persons (FK050)" = "All persons", "Households (HB040)" = "Households (millions of households)")
e0_b1 <- rbindlist(lapply(names(e0_k_sec), function(gad) {
  x <- e0_kisi_t[grup == gad]
  if (nrow(x) != 1 || is.na(x$A1_alt)) stop("Table 1: nüfus satırı ya da aralığı yok: ", gad)
  r <- data.table(Group = e0_k_sec[[gad]], n = nfmt(x$n), a = f1(x$temsil_milyon), b = ga(x$A1_yuzde, x$A1_alt, x$A1_ust), c = f1(x$A1_milyon))
  for (k in 1:6) r[[paste0("x", k)]] <- ""
  r
}))
setnames(e0_b1, names(e0_b2))
e0_bl <- list(blok(e0_b1, "Population"), blok(e0_b2, "Adults aged 18 years and older"))
if (!is.null(e0_eurostat)) {
  eb <- data.table(Group = paste0("Persons aged ≥16 years ", c("without", "with"), " activity limitation"), n = nfmt(e0_eurostat$n), ` ` = "",
                   `Türkiye 2025, % (95% CI)` = ga(e0_eurostat$yuzde, e0_eurostat$alt, e0_eurostat$ust), `EU-27 2025, %` = f1(e0_eurostat$AB27_2025))
  e0_bl[[3]] <- blok(eb, "Comparison with the EU-27 (same definition)")
}
if (!identical(trimws(names(e0_b2))[1:5], c("Group", "n", "Persons, millions", "% (95% CI)", "Persons, millions"))) stop("Table 1: sütun adları beklenenden farklı")

p3 <- function(p) p_bicim3(p)
se_al <- function(x) {
  if ("se_boot" %in% names(x) && !is.na(x$se_boot[1])) return(x$se_boot[1])
  if ("se" %in% names(x) && !is.na(x$se[1])) return(x$se[1])
  NA_real_
}
p_wald <- function(e, se) if (is.na(se) || se <= 0) NA_real_ else 2 * pnorm(-abs(e / se))
st <- function(tb, o, d = 1, p = TRUE, sutun = "olcu") {
  x <- tb[get(sutun) == o]
  if (!nrow(x)) return(list(e = "", se = "", ci = "", p = "", pn = NA_real_, t = NA_real_))
  x <- x[1]
  se <- se_al(x)
  pn <- if (p) p_wald(x$tahmin, se) else NA_real_
  list(e = sayi(x$tahmin, d), se = sayi(se, d + 1L), ci = aralik(x$alt, x$ust, d, bos_deger(o)), p = p3(pn), pn = pn, t = x$tahmin)
}
st_sayi <- function(e, se, alt, ust, d = 1, p = TRUE, bos = 0) {
  pn <- if (p) p_wald(e, se) else NA_real_
  list(e = sayi(e, d), se = sayi(se, d + 1L), ci = aralik(alt, ust, d, bos), p = p3(pn), pn = pn, t = e)
}
pr_ci <- function(tb, o, sutun = "olcu") {
  x <- tb[get(sutun) == o]
  if (!nrow(x)) "" else ga(x$tahmin[1], x$alt[1], x$ust[1], 2, 1)
}
bos_st <- list(e = "", se = "", ci = "", p = "", pn = NA_real_, t = NA_real_)
gizle_st <- function(s, m) {
  if (is.na(m) || m < 20) return(modifyList(s, list(e = "<20", se = "", ci = "")))
  if (m <= 50) s$e <- paste0(s$e, "†")
  s
}
holm_yaz <- function(sl) {
  pn <- vapply(sl, function(s) s$pn, 0)
  h <- rep(NA_real_, length(pn))
  ok <- !is.na(pn)
  h[ok] <- p.adjust(pn[ok], "holm")
  p3(h)
}

SUT_H <- c("Group", "n", "Events", "Crude %", "Standardized %", "Difference, pp", "SE", "95% CI", "p", "PR (95% CI)")
h_hucre <- function(ad, n, olay, ham, s) {
  s <- gizle_st(s, min(n, olay))
  setNames(data.table(ad, nfmt(n), nfmt(olay), f1(ham), s$e, "", s$se, s$ci, "", ""), SUT_H)
}
h_yuzde <- function(ad, s) setNames(data.table(ad, "", "", "", s$e, "", s$se, s$ci, "", ""), SUT_H)
h_fark <- function(ad, s, pr = "") setNames(data.table(ad, "", "", "", "", s$e, s$se, s$ci, s$p, pr), SUT_H)
h_bos <- function(ad) setNames(data.table(ad, "", "", "", "", "", "", "", "", ""), SUT_H)

SUT_G <- c("Group", "n able / unable", "Able to afford, %", "Unable to afford, %", "Difference, pp", "SE", "95% CI", "p", "Holm p", "PR (95% CI)")
g_satir <- function(ad, n0, n1, m0, m1, s0, s1, sd, pr = "", holm = "") {
  setNames(data.table(ad, if (is.na(n0)) "" else paste0(nfmt(n0), " / ", nfmt(n1)), gizle_st(s0, m0)$e, gizle_st(s1, m1)$e, sd$e, sd$se, sd$ci, sd$p, holm, pr), SUT_G)
}
g_fark <- function(ad, sd, holm = "") setNames(data.table(ad, "", "", "", sd$e, sd$se, sd$ci, sd$p, holm, ""), SUT_G)

SUT_O <- c("Measure", "Estimate", "SE", "95% CI", "p")
o_satir <- function(ad, s) setNames(data.table(ad, s$e, s$se, s$ci, s$p), SUT_O)

boot_not2 <- function(B = 4000) paste0("SE, standard deviation of ", tam_sayi(B), " household-level bootstrap replicates; 95% CI, percentile interval; p, two-sided Wald test with the bootstrap SE.")

e0 <- kesif_sonuc$E0
e0_se_t <- fread("Results/kesif_ek2_E0_se.csv")
e0_ad <- c("All persons (FK050)" = "All persons", "Households (HB040)" = "Households", "All adults" = "All adults", "Adults aged 18–39 years" = "Aged 18–39 years",
           "Adults aged 40–64 years" = "Aged 40–64 years", "Adults aged ≥65 years" = "Aged ≥65 years", "Adults with chronic illness" = "With chronic illness",
           "Adults with activity limitation" = "With activity limitation", "Vulnerability markers: 0" = "Number of vulnerability markers: none", "Vulnerability markers: 1" = "Number of vulnerability markers: one",
           "Vulnerability markers: 2" = "Number of vulnerability markers: two", "Vulnerability markers: 3" = "Number of vulnerability markers: three", "Income quintile Q1 (lowest)" = "In the lowest income fifth")
SUT_N <- c("Group", "n", "Represented, millions", "Unable to afford, %", "SE", "95% CI", "Represented in unable households, millions")
n_satir <- function(g) {
  x <- e0[bolum %in% c("E0_toplam", "E0_grup") & grup == g]
  if (nrow(x) != 1) stop("tablo_ornek: E0 grubu yok: ", g)
  se <- e0_se_t[grup == g, A1_se]
  if (length(se) != 1) stop("tablo_ornek: E0 SE yok: ", g)
  setNames(data.table(e0_ad[[g]], nfmt(x$n), f1(x$temsil_milyon), f1(x$A1_yuzde), f2(se), aralik(x$A1_alt, x$A1_ust), f1(x$A1_milyon)), SUT_N)
}
ornek_b1 <- rbindlist(lapply(c("All persons (FK050)", "Households (HB040)"), n_satir))
ornek_b2 <- rbindlist(lapply(names(e0_ad)[-(1:2)], n_satir))
SUT_K <- c("Characteristic", "n", "Weighted %")
kar_blok <- function(tt, vars, toplam_ad, toplam_n) {
  sat <- list(setNames(data.table(toplam_ad, nfmt(toplam_n), "100.0"), SUT_K))
  gs <- integer(0)
  gi <- integer(0)
  for (v in vars) {
    s <- tt[degisken == v & g == "Total"][order(sira)]
    if (!nrow(s)) stop("tablo_ornek: değişken yok: ", v)
    sat[[length(sat) + 1]] <- setNames(data.table(s$degisken_ad[1], "", ""), SUT_K)
    gs <- c(gs, length(sat))
    if (v == "FS030") s[kategori == "Limited", kategori := "Limited, not severely"]
    for (i in seq_len(nrow(s))) {
      sat[[length(sat) + 1]] <- setNames(data.table(s$kategori[i], if (is.na(s$n[i])) "<20" else nfmt(s$n[i]), if (is.na(s$n[i])) "" else paste0(f1(s$pct[i]), if (s$n[i] <= 50) "†" else "")), SUT_K)
      gi <- c(gi, length(sat))
    }
  }
  list(d = rbindlist(sat), gs = gs, gi = gi)
}
t1u <- fread("Results/table1_veri_uzun.csv", encoding = "UTF-8")
ts1u <- fread("Results/tableS1_veri_uzun.csv", encoding = "UTF-8")
kh <- kar_blok(ts1u, c("HB050", "cocuk4", "yasli3", "gelir_dilim5", "C_hane", "gali4", "Y_saglik_yuk"), "All households", nrow(hane_m))
ky <- kar_blok(t1u, c("yas_grup", "FK090", "egitim5", "calisma7", "FS020", "FS030", "FS010", "wg_engellilik"), "All adults", nrow(yetiskin_2025))
if (ornek_b1[Group == "Households", n] != nfmt(nrow(hane_m) + 1L)) stop("tablo_ornek: görüşülen hane sayısı analitik örneklem + 1 değil")
tablo_uret("tablo_ornek", "Analytic samples and vulnerable groups by household food affordability, Türkiye, 2025.",
           list(blok(ornek_b1, "Population"), blok(ornek_b2, "Adults aged ≥18 years by vulnerable group"),
                blok(kh$d, "Households", kh$gs, kh$gi), blok(ky$d, "Adults aged ≥18 years", ky$gs, ky$gi)),
           notlar = c("n, unweighted; represented persons and shares weighted (persons FK050, adults FB030, households HB040). Unable to afford: household unable to afford a meal with meat, chicken or fish (or vegetarian equivalent) every second day (HE090). SE and 95% CI (logit) account for household clustering.",
                      "Vulnerability markers: aged ≥65 years, chronic illness, activity limitation (FS030 = 1 or 2). Income fifth (quintile): equivalized disposable income; quintiles are defined over persons.",
                      paste0("Population rows: all ", nfmt(nrow(hane_m) + 1L), " interviewed households and their members; the household analytic sample (", nfmt(nrow(hane_m)), ") excludes one household without a member aged ≥18 years.")),
           yatay = FALSE)

h1_satirlar <- function(tab, hc, cv, birim) {
  et <- if (cv == "C_hane") c("00" = "Able to afford, no adult with chronic illness", "01" = "Able to afford, adult with chronic illness", "10" = "Unable to afford, no adult with chronic illness", "11" = "Unable to afford, adult with chronic illness") else
    c("00" = "Able to afford, no chronic illness", "01" = "Able to afford, chronic illness", "10" = "Unable to afford, no chronic illness", "11" = "Unable to afford, chronic illness")
  hucre <- rbindlist(lapply(names(et), function(k) {
    x <- hc[A == as.integer(substr(k, 1, 1)) & get(cv) == as.integer(substr(k, 2, 2))]
    h_hucre(et[[k]], x$n, x$olay, x$ham_yuzde, st(tab, paste0("p", k), p = FALSE))
  }))
  ad0 <- if (cv == "C_hane") "no adult with chronic illness" else "no chronic illness"
  ad1 <- if (cv == "C_hane") "adult with chronic illness" else "chronic illness"
  rbind(hucre,
        h_fark(paste0("Unable minus able to afford, ", ad0), st(tab, "PD_C0")),
        h_fark(paste0("Unable minus able to afford, ", ad1), st(tab, "PD_C1")),
        h_yuzde("Expected p_{11} under additivity", st(tab, "beklenti11", p = FALSE)),
        h_fark("Additive interaction Δ", st(tab, "Delta")),
        h_fark(paste0("Unable minus able to afford, all ", birim), st(tab, "PD_A"), pr_ci(tab, "PR_A")))
}
h1_ana_t <- h1_tab[model == h1_ana]
h1y_ana_t <- h1y_tab[model == h1y_ana]
holm_sutun <- function(d) {
  d <- copy(d)
  d[, `Holm p` := ""]
  setcolorder(d, c(1:9, 11, 10))
  d
}
hip_b1 <- holm_sutun(h1_satirlar(h1_ana_t, hucre_h_n, "C_hane", "households"))
hip_b2 <- holm_sutun(h1_satirlar(h1y_ana_t, hucre_y_n, "C_fert", "adults"))
h2_sl <- lapply(h2_y, function(v) st(h2_ana_tab[sonuc == v], "PD"))
h2_holm <- holm_yaz(h2_sl)
hip_b3 <- rbindlist(lapply(seq_along(h2_y), function(i) {
  v <- h2_y[i]
  s <- h2_ana_tab[sonuc == v]
  dv <- h2_veri(v)[, .(n = .N, olay = sum(get(v))), keyby = A]
  if (min(dv$n, dv$olay) < 20) stop("tablo_hipotezler: H2 olay sayısı 20'nin altında: ", v)
  g <- g_satir(ETIKET_H2[[v]], dv[A == 0, n], dv[A == 1, n], min(dv[A == 0, c(n, olay)]), min(dv[A == 1, c(n, olay)]),
               st(s, "p0", p = FALSE), st(s, "p1", p = FALSE), h2_sl[[i]], pr_ci(s, "PR"), h2_holm[i])
  g[, `Events able / unable` := paste0(nfmt(dv[A == 0, olay]), " / ", nfmt(dv[A == 1, olay]))]
  setcolorder(g, c(1, 2, 11, 3:10))
  g
}))
tablo_uret("tablo_hipotezler", "Hypotheses 1 and 2 in households and adults: standardized prevalences, differences and additive interaction.",
           list(blok(hip_b1, paste0("Hypothesis 1, households (n = ", nfmt(nrow(hane_m)), "): heavy medical or medicine burden")),
                blok(hip_b2, paste0("Hypothesis 1, adults (n = ", nfmt(nrow(yetiskin_2025)), "): heavy medical or medicine burden of the household")),
                blok(hip_b3, "Hypothesis 2, adults: low-frequency consumption")),
           notlar = c("Hypothesis 1 outcome: medical care or medicine expenditure in the past 12 months was a heavy burden for the household; in the adult block the household outcome is linked to each adult and the modifier is the adult's own chronic illness. n and events unweighted; crude % weighted.",
                      paste0("Hypothesis 1 (prespecified): standardized prevalences from survey-weighted logistic regression with g-computation (households: weight HB040; adults: weight FB030, household clusters), core covariates plus the need indicator (number of adults with activity limitation; adults: own activity limitation). Δ = p_{11} − p_{10} − p_{01} + p_{00} (first subscript affordability, second chronic illness); expected p_{11} under additivity = p_{10} + p_{01} − p_{00}. Adjustment ladder, RERI and AP in Supplementary ", tno("ek_yuk_merdiven_duyarlilik"), "."),
                      "Hypothesis 2 (prespecified): survey-weighted logistic regression with affordability interacted with every covariate and g-computation over the adult population (weight FB030, household clusters); covariates: age (natural spline), sex, education, equivalized income quintile, region (NUTS-1), household size and number of members aged <18 years.",
                      paste0("SE and 95% CI refer to the percentage in cell rows and to the difference in contrast rows. ", boot_not2(4000), " Holm p: adjustment over the three consumption outcomes."),
                      "Consumption frequency, not amount. Meat outcome excludes vegetarian or vegan adults.", madde_not, gunluk_not),
           ust = NULL, yatay = TRUE)

e5_grup_ad <- list(yas = c(`1` = "Aged 18–39 years", `2` = "Aged 40–64 years", `3` = "Aged ≥65 years"), kronik = c(`0` = "Without chronic illness", `1` = "With chronic illness"),
                   gali = c(`0` = "Without activity limitation", `1` = "With activity limitation"),
                   kirilganlik = c(`0` = "Vulnerability markers: none", `1` = "Vulnerability markers: one", `2` = if (e5_kir_birlesti) "Vulnerability markers: two or three" else "Vulnerability markers: two", `3` = "Vulnerability markers: three"))
e5_dv <- c(yas = "yas3", kronik = "C_fert", gali = "gali", kirilganlik = "kir_E5")
e5_kars_tanim <- list(c("yas", "PD_G3_eksi_G1", "Aged ≥65 minus 18–39 years"), c("yas", "PD_G3_eksi_G2", "Aged ≥65 minus 40–64 years"), c("kronik", "PD_G1_eksi_G0", "With minus without chronic illness"),
                      c("gali", "PD_G1_eksi_G0", "With minus without activity limitation"), c("kirilganlik", "egim_PD_duzey_basina", "Linear trend per additional vulnerability marker"))
tg_bloklar <- lapply(h2_y, function(v) {
  sn <- h2_tab[sonuc == v & model == "nihai"]
  dv <- h2_veri(v)[, .(n = .N, olay = sum(get(v))), keyby = A]
  r <- list(g_satir("All adults, main-effects model", dv[A == 0, n], dv[A == 1, n], min(dv[A == 0, c(n, olay)]), min(dv[A == 1, c(n, olay)]),
                    st(sn, "p0", p = FALSE), st(sn, "p1", p = FALSE), st(sn, "PD"), pr_ci(sn, "PR")))
  for (gad in names(e5_grup_ad)) {
    tb <- ks(paste0("E5_", gad, "_", v))
    h <- kesif_hucre_tum[analiz == paste0("E5_", gad) & sonuc == v]
    for (lv in sort(unique(h[[e5_dv[[gad]]]]))) {
      x0 <- h[A == 0 & get(e5_dv[[gad]]) == lv]
      x1 <- h[A == 1 & get(e5_dv[[gad]]) == lv]
      r[[length(r) + 1]] <- g_satir(e5_grup_ad[[gad]][[as.character(lv)]], x0$n, x1$n, min(x0$n, x0$olay), min(x1$n, x1$olay),
                                    st(tb, paste0("p0_G", lv), p = FALSE), st(tb, paste0("p1_G", lv), p = FALSE), st(tb, paste0("PD_G", lv)), pr_ci(tb, paste0("PR_G", lv)))
    }
  }
  ks_l <- lapply(e5_kars_tanim, function(z) st(ks(paste0("E5_", z[1], "_", v)), z[2]))
  hl <- holm_yaz(ks_l)
  kr <- rbindlist(lapply(seq_along(e5_kars_tanim), function(i) g_fark(e5_kars_tanim[[i]][3], ks_l[[i]], hl[i])))
  blok(rbind(rbindlist(r), g_fark("Difference in the affordability difference between groups", bos_st), kr), ETIKET_H2[[v]], grup_satir = length(r) + 1L, girinti = length(r) + 1L + seq_len(nrow(kr)))
})
tablo_uret("tablo_tuketim_gruplar", "Low-frequency consumption by household food affordability in adults by vulnerable group.",
           tg_bloklar,
           notlar = c(paste0("Exploratory. Main-effects form of the final Hypothesis 2 model with affordability × group, standardized to the adults of each group (weight FB030, household clusters); compare with the main-effects row, because in this form the affordability odds ratio within a group does not vary with the other covariates (the difference in prevalence does) and group contrasts may differ under the flexible form. Separate models for age group, chronic illness, activity limitation and the number of vulnerability markers (aged ≥65 years, chronic illness, activity limitation)", if (e5_kir_birlesti) "; 2 and 3 markers are merged because a cell of the third level had fewer than 20 adults" else "", "."),
                      "Differences between groups: differences of the group-specific standardized prevalence differences; linear trend: least-squares slope of the differences over the marker levels. Adults with three markers are all aged ≥65 years.",
                      "SE, 95% CI and p refer to the difference. SE, standard deviation of 2000 household-level bootstrap replicates; 95% CI, percentile interval; p, two-sided Wald test with the bootstrap SE. Holm p: adjustment over the five between-group contrasts within each outcome.",
                      paste0("Outcome definitions as in ", tno("tablo_hipotezler"), ".")),
           yatay = TRUE)

e6t <- e6_tab
e6h <- e6_hc
e6_duzey_ad <- c("Not limited", "Limited, not severely", "Severely limited")
SUT_S <- c("Activity limitation", "n able / unable", "Events able / unable", "Able, %", "Unable, %", "Difference, pp", "SE", "95% CI", "p", "PR (95% CI)",
           "Difference, pp ", "SE ", "95% CI ", "p ", "PR (95% CI) ")
e6s <- function(o, p = TRUE) {
  x <- e6t[olcu == o]
  st_sayi(x$tahmin, x$se, x$alt, x$ust, d = if (grepl("PR", o)) 2 else 1, p = p, bos = if (grepl("PR", o)) 1 else 0)
}
e6pr <- function(o) {
  x <- e6t[olcu == o]
  ga(x$tahmin, x$alt, x$ust, 2, 1)
}
sid_b1 <- rbindlist(lapply(0:2, function(s) {
  x0 <- e6h[A == 0 & S == s]
  x1 <- e6h[A == 1 & S == s]
  b0 <- gizle_st(e6s(paste0("temel.p0_S", s), FALSE), min(x0$n, x0$olay))
  b1 <- gizle_st(e6s(paste0("temel.p1_S", s), FALSE), min(x1$n, x1$olay))
  db <- e6s(paste0("temel.D", s))
  di <- e6s(paste0("ihtiyac.D", s))
  setNames(data.table(e6_duzey_ad[s + 1], paste0(nfmt(x0$n), " / ", nfmt(x1$n)), paste0(nfmt(x0$olay), " / ", nfmt(x1$olay)), b0$e, b1$e, db$e, db$se, db$ci, db$p, e6pr(paste0("temel.PR", s)),
                      di$e, di$se, di$ci, di$p, e6pr(paste0("ihtiyac.PR", s))), SUT_S)
}))
SUT_S2 <- c("Contrast", "        ", " ", "  ", "   ", "Difference, pp", "SE", "95% CI", "p", "Holm p", "Difference, pp ", "SE ", "95% CI ", "p ", "Holm p ")
kars_ad <- c(D1_D0 = "Limited, not severely minus not limited", D2_D0 = "Severely limited minus not limited", D2_D1 = "Severely limited minus limited, not severely")
sid_b2 <- rbindlist(lapply(names(kars_ad), function(k) {
  b <- e6s(paste0("temel.", k))
  i <- e6s(paste0("ihtiyac.", k))
  setNames(data.table(kars_ad[[k]], "", "", "", "", b$e, b$se, b$ci, b$p, p3(e6t[olcu == paste0("temel.", k), p_holm]), i$e, i$se, i$ci, i$p, p3(e6t[olcu == paste0("ihtiyac.", k), p_holm])), SUT_S2)
}))
e6_ort <- e6[, .(kotu = weighted.mean(f_nkotu != "0", HB040), engel = weighted.mean(f_nengel != "0", HB040)), keyby = S]
SUT_S3 <- c("Joint test", "        ", " ", "  ", "   ", "χ²", "df", "    ", "p", "     ", "χ² ", "df ", "      ", "p ", "       ")
wt <- e6_wald[analiz == "E6_ana_temel"]
wi <- e6_wald[analiz == "E6_ana_ihtiyac"]
sid_b3 <- setNames(data.table("Equal differences at the three levels", "", "", "", "", f2(wt$chi2), as.character(wt$df), "", p3(wt$p), "", f2(wi$chi2), as.character(wi$df), "", p3(wi$p), ""), SUT_S3)
tablo_uret("tablo_siddet", "Heavy medical or medicine burden by food affordability and severity of activity limitation in households with an adult with chronic illness.",
           list(blok(sid_b1), blok(sid_b2, yay = list(c(1, 5))), blok(sid_b3, yay = list(c(1, 5)))),
           notlar = c(paste0("Exploratory; n = ", nfmt(nrow(e6)), " households. Activity limitation: most severe level reported by the adults with chronic illness. Standardized prevalences by g-computation from survey-weighted logistic regression with affordability × activity limitation (weight HB040). Base model: age and sex of the reference person, highest education of adults, income quintile, region, numbers of adults, members aged <18 and ≥65 years and adults with chronic illness. Health-need model: adds the numbers of adults with functional difficulty (WG-SS) and with bad or very bad self-rated health."),
                      paste0("The health-need indicators overlap with the level of activity limitation (weighted share of households with an adult in bad or very bad self-rated health: ", f1(100 * e6_ort[S == 0, kotu]), "% among those not limited, ", f1(100 * e6_ort[S == 2, kotu]), "% among those severely limited); the health-need model answers a different question and is not a test of a separate effect of activity limitation."),
                      paste0(boot_not2(4000), " Joint test: Wald χ² of the two contrasts with the bootstrap covariance. Holm p: adjustment over the three pairwise contrasts within each model. Differences were computed from unrounded values. n and events unweighted.")),
           ust = list(degerler = c("", "", "", "Base model", "Health-need model"), genislik = c(1, 1, 1, 7, 5)), yatay = TRUE)

rs <- fread("Results/kesif_ek2_rao_scott.csv")
rs_ekle <- function(b, uzun, dz) {
  d <- b$disp
  nm <- names(d)
  pj <- which(trimws(nm) == "p")
  F_s <- rep("", nrow(d))
  df_s <- rep("", nrow(d))
  for (i in which(d[[pj]] != "")) {
    v <- unique(uzun[degisken_ad == d[[1]][i], degisken])
    if (length(v) != 1) stop("Rao–Scott: değişken eşleşmedi: ", d[[1]][i])
    x <- rs[degisken == v & duzey == dz]
    if (nrow(x) != 1) stop("Rao–Scott: istatistik yok: ", v)
    d[[pj]][i] <- p3(x$p)
    F_s[i] <- f2(x$F)
    df_s[i] <- paste0(f2(x$df1), "; ", tam_sayi(x$df2))
  }
  d <- cbind(d[, seq_len(pj - 1), drop = FALSE], F = F_s, `df` = df_s, d[, pj, drop = FALSE])
  b$disp <- d
  b
}
t1_eski <- tablo_listesi$Table1
ts1_eski <- tablo_listesi$TableS1
oz_b1 <- rs_ekle(eski_blok("Table1"), t1u, "yetiskin")
oz_b2 <- rs_ekle(eski_blok("TableS1", satir = (ns1 + 2L):nrow(ts1_eski$disp)), t1u, "yetiskin")
oz_b3 <- rs_ekle(eski_blok("TableS1", satir = seq_len(ns1)), ts1u, "hane")
oz_ust <- list(degerler = c("Characteristic", "Total", "Able to afford", "Unable to afford", "Rao–Scott test"), genislik = c(1, 2, 2, 2, 3))
tablo_uret("ek_ozellikler", "Characteristics of adults and households by household food affordability.",
           list(oz_b1, oz_b2, oz_b3),
           notlar = c("n, unweighted; %, weighted column percentage (adults FB030, households HB040). Rao–Scott F-adjusted chi-square test of the characteristic by affordability (df, numerator; denominator); adult tests account for household clustering. Age is age on 31 December of the income reference year (2024).",
                      "Body mass index from self-reported height and weight; 105 implausible values excluded. Medicine expenditure: households with no such expenditure are combined with no burden (fewer than 20 households in each affordability group)."),
           ust = oz_ust, yatay = TRUE)

aday_en <- c(FS020 = "Chronic illness", FS030 = "Activity limitation (GALI)", FB100 = "Marital status", FI010 = "Current activity status", HH020 = "Tenure status", HB050 = "Household type",
             wg_engellilik = "Functional difficulty (WG-SS)", FS010 = "Self-rated health", n_calisan = "Number of employed adults", FB100_reis = "Marital status of the reference person",
             wg_engellilik_sayi = "Number of adults with functional difficulty (WG-SS)", FS010_kotu_sayi = "Number of adults with bad self-rated health",
             `wg_engellilik_sayi + FS010_kotu_sayi` = "Both counts above, added jointly")
if (anyNA(aday_en[aday_tum$Candidate])) stop("ek_kovaryat_secimi: İngilizce adı olmayan aday: ", paste(setdiff(aday_tum$Candidate, names(aday_en)), collapse = ", "))
ky_d <- aday_tum[, .(Model = terim_duzelt(Model), Candidate = paste0(aday_en[Candidate], fifelse(startsWith(Decision, "Girer") | startsWith(Decision, "Birlikte"), "*", "")),
                     `Estimate before` = f2(Before), `Estimate after` = f2(After), `PR before` = f2(PR_before), `PR after` = f2(PR_after), `SE change, %` = f1(SE_change), `Wald p` = p3(Wald_p))]
tablo_uret("ek_kovaryat_secimi", "Covariate selection by the change-in-estimate rule.", list(blok(ky_d)),
           notlar = c("Each candidate was added one at a time to the core (+ need) model. Estimate: standardized prevalence difference in percentage points (Hypothesis 2) or additive interaction Δ (Hypothesis 1); PR, standardized prevalence ratio of affordability. Inclusion rule: change in the difference ≥0.5 pp (Hypothesis 2) or in Δ ≥0.25 pp (Hypothesis 1), or relative change in PR ≥10%; candidates with design-based Wald p < 0.05 could also enter if they reduced the standard error by >5%.",
                      "* Met the inclusion rule; changes are judged on unrounded estimates."), yatay = TRUE)

terim_tek <- function(x) {
  ust <- function(k, sinir) if (as.integer(k) >= sinir) paste0("\u2265", k) else k
  sayac <- list(f_hb = c("Household size", 7), f_cocuk = c("Members aged <18 years", 4), f_yasli = c("Members aged \u226565 years", 2), f_nyet = c("Adults", 5),
                f_ngali = c("Adults with activity limitation", 3), f_nengel = c("Adults with functional difficulty (WG-SS)", 2),
                f_nkotu = c("Adults in bad or very bad health", 2), f_nkron = c("Adults with chronic illness", 3))
  if (x == "(Intercept)") return("Intercept")
  if (x == "A") return("Unable to afford the meal")
  if (x == "C_hane") return("Adult with chronic illness in the household")
  if (x == "reis_yas") return("Age of the reference person, years")
  if (x == "FK070") return("Age, years")
  if (grepl("^yas[0-9]_[0-9]$", x)) return(paste0("Age, spline basis ", sub("^yas[0-9]_", "", x)))
  if (x == "f_S1") return("Most severe limitation: limited, not severely")
  if (x == "f_S2") return("Most severe limitation: severely limited")
  if (grepl("^f_bolge", x)) return(paste0("Region: ", etiket$HB030[[sub("^f_bolge", "", x)]]))
  if (x == "f_cins2") return("Sex: female")
  if (x == "f_rcins2") return("Reference person: female")
  if (grepl("^f_egit[0-9]$", x)) return(paste0("Education: ", etiket$egitim5[[sub("^f_egit", "", x)]]))
  if (grepl("^f_egmax[0-9]$", x)) return(paste0("Highest education in the household: ", etiket$egitim_max[[sub("^f_egmax", "", x)]]))
  if (grepl("^f_gelir[0-9]$", x)) return(paste0("Income quintile: ", etiket$gelir_dilim5[[sub("^f_gelir", "", x)]]))
  for (v in names(sayac)) if (grepl(paste0("^", v, "[0-9]+$"), x)) {
    k <- sub(paste0("^", v), "", x)
    return(paste0(sayac[[v]][1], ": ", ust(k, as.integer(sayac[[v]][2]))))
  }
  stop("terim_etiket: tanımsız terim ", x)
}
terim_etiket <- function(x) vapply(x, function(t) paste(vapply(strsplit(t, ":", fixed = TRUE)[[1]], terim_tek, ""), collapse = " \u00d7 "), "", USE.NAMES = FALSE)
kat <- fread("Results/kesif_ek2_katsayilar.csv")
kat_blok_ad <- c(H1 = "Hypothesis 1, households: main model", H2_et_haftada_az = paste0("Hypothesis 2: ", ETIKET_H2[["et_haftada_az"]], " (flexible model)"),
                 H2_meyve_gunluk_degil = paste0("Hypothesis 2: ", ETIKET_H2[["meyve_gunluk_degil"]], " (flexible model)"), H2_sebze_gunluk_degil = paste0("Hypothesis 2: ", ETIKET_H2[["sebze_gunluk_degil"]], " (flexible model)"),
                 E6_temel = "Severity of activity limitation (exploratory): base model", E6_ihtiyac = "Severity of activity limitation (exploratory): health-need model")
kat_bloklar <- lapply(names(kat_blok_ad), function(m) {
  x <- kat[model == m]
  if (!nrow(x)) stop("katsayı bloğu yok: ", m)
  dg <- pmax(3L, pmin(6L, 1L - floor(log10(x$se))))
  d <- x[, .(Term = terim_etiket(terim), B = mapply(sayi, B, dg), SE = mapply(sayi, se, dg), `95% CI` = mapply(aralik, alt, ust, dg), t = f2(t), p = p3(p))]
  blok(d, paste0(kat_blok_ad[[m]], " (n = ", nfmt(x$n[1]), "; residual df = ", nfmt(x$df[1]), ")"))
})
al_prot <- fread("Results/model_protokolu.csv")[kontrol == "5. Uyum iyiligi"]
al_p <- function(m, on = "") {
  s <- al_prot[model == m & startsWith(sonuc, on), sonuc]
  if (length(s) != 1) stop("Archer-Lemeshow satırı bulunamadı: ", m)
  as.numeric(sub(".*, p = ([0-9.eE-]+);.*", "\\1", s))
}
al_h1 <- al_p("H1 hane")
al_h2 <- sapply(paste0("H2 ", c("et_haftada_az", "meyve_gunluk_degil", "sebze_gunluk_degil")), al_p, on = "nihai_esnek:")
al_not <- paste0("Archer–Lemeshow tests gave p = ", p3(al_h1), " for the household burden model and ", p3(min(al_h2)), " to ", p3(max(al_h2)), " for the consumption models.")
tablo_uret("ek_katsayilar", "Coefficients of the main models (log odds scale).", kat_bloklar,
           notlar = c("Survey-weighted logistic regression (quasibinomial); B, log odds ratio; SE and t from the design-based (linearization) variance with household clusters for adult models; 95% CI = B ± t-quantile × SE with the residual degrees of freedom. Reported estimates in the other tables are standardized prevalences and differences derived from these models with bootstrap intervals.",
                      "Reference categories: able to afford; no adult with chronic illness; income quintile 1; region TR1 (Istanbul); the lowest category of each count; for severity, not limited. Spline terms of age are basis coefficients without separate interpretation. Decimals follow the size of the SE (at least three).", al_not),
           yatay = FALSE)

SUT_D <- c("Outcome", "Analysis", "n", "Events", "Difference, pp", "SE", "95% CI", "p", "PR or OR (95% CI)")
d_satir <- function(sonuc, analiz, n, olay, s, pr = "") setNames(data.table(sonuc, analiz, if (is.na(n)) "" else nfmt(n), if (is.na(olay)) "" else nfmt(olay), s$e, s$se, s$ci, s$p, pr), SUT_D)
mk_ad2 <- c(minimal = "Minimal", cekirdek = "Core", nihai = "Final (main effects)", nihai_esnek = "Flexible (main)")
td_b1 <- rbindlist(lapply(h2_y, function(v) rbindlist(lapply(names(mk_ad2), function(mm) {
  t <- h2_tab[sonuc == v & model == mm]
  d_satir(ETIKET_H2[[v]], paste0(mk_ad2[[mm]], " (", t$npar[1], " parameters)"), NA, NA, st(t, "PD", 2), pr_ci(t, "PR"))
}))))
td_b2 <- rbindlist(lapply(h2_y, function(v) {
  x <- h2_duy[sonuc == v & olcu == "PD"]
  pr <- h2_duy[sonuc == v & olcu == "PR"]
  rbindlist(lapply(unique(x$analiz), function(a) {
    xa <- x[analiz == a]
    se <- se_al(xa)
    if (is.na(se) && "se_if" %in% names(xa)) se <- xa$se_if[1]
    s <- st_sayi(xa$tahmin[1], se, xa$alt[1], xa$ust[1], 2)
    pra <- pr[analiz == a]
    d_satir(ETIKET_H2[[v]], a, NA, NA, s, if (nrow(pra) && !is.na(pra$alt[1])) ga(pra$tahmin[1], pra$alt[1], pra$ust[1], 2, 1) else "")
  }))
}))
sirali_ad <- c(et_tavuk_balik_siklik = "Meat, chicken or fish consumption frequency", meyve_siklik = "Fruit consumption frequency", sebze_siklik = "Vegetables or salad consumption frequency")
or_st <- function(OR, alt, ust) {
  se <- (log(ust) - log(alt)) / (2 * qnorm(0.975))
  list(e = "", se = sayi(se, 3), ci = "", p = p3(p_wald(log(OR), se)), pn = p_wald(log(OR), se))
}
td_b3 <- rbind(ord_tab[, d_satir(sirali_ad[[siklik]], "Proportional odds model", n, NA, or_st(OR, alt, ust), ga(OR, alt, ust, 2, 1)), by = seq_len(nrow(ord_tab))][, -1],
               po_tab[, d_satir(sirali_ad[[ord_y[[sonuc]]]], paste0("Cut-point logistic, ", kesme_ad), NA, olay, or_st(OR, alt, ust), ga(OR, alt, ust, 2, 1)), by = seq_len(nrow(po_tab))][, -1])
td_b3 <- td_b3[order(match(Outcome, sirali_ad[unlist(ord_y[h2_y])]))]
td_b4 <- do.call(rbind, lapply(h2_y, function(v) ortusme_blok(ortusme_tab[model == paste("H2", v)], ETIKET_H2[[v]])))
td_b4[[1]] <- tekrar_bosalt(td_b4[[1]])
tablo_uret("ek_tuketim_duyarlilik", "Low-frequency consumption by food affordability: model comparison and sensitivity analyses.",
           list(blok(td_b1, "Model comparison"), blok(td_b2, "Sensitivity analyses"), blok(td_b3, "Ordinal models and proportional odds check"), blok(td_b4, "Covariate overlap")),
           notlar = c("Difference: standardized prevalence difference (unable minus able to afford); PR, standardized prevalence ratio; OR, odds ratio for a lower consumption-frequency category (SE and p refer to log OR). g-computation over the adult population (weight FB030, household clusters). Minimal: age, sex and income quintile; core: all sociodemographic covariates of the analysis plan; final: core plus the covariates selected by the change-in-estimate rule (none selected); flexible: final model with affordability interacted with every covariate.",
                      "SE, standard deviation of household-level bootstrap replicates (2000; flexible model 4000); 95% CI, percentile interval; p, two-sided Wald test with that SE. The row without household clustering and the ordinal models use linearization SEs; the overlapping-strata row has a point estimate only.",
                      tablo_listesi$TableS14$notlar, "Covariate overlap: strata in which the smallest affordability group has fewer than 20 adults are counted as sparse; the share is weighted (FB030)."),
           yatay = TRUE)

gb_se <- fread("Results/kesif_ek2_H2_gelir_bolge_se.csv")
gb_st <- function(v, tr, o, e, alt, ust) {
  se <- gb_se[sonuc == v & tur == tr & olcu == o, se]
  st_sayi(e, if (length(se)) se else NA_real_, alt, ust, 1)
}
q_ad <- c(T = "All adults", `1` = "Q1 (lowest)", `2` = "Q2", `3` = "Q3", `4` = "Q4", `5` = "Q5 (highest)")
tgb_b1 <- rbindlist(lapply(seq_len(nrow(h2_gelir)), function(i) {
  x <- h2_gelir[i]
  o <- if (x$gelir == "T") "PD" else paste0("PD_Q", x$gelir)
  g_satir(paste0(ETIKET_H2[[x$sonuc]], ": ", q_ad[[x$gelir]]), x$n_A0, x$n_A1, x$n_A0, x$n_A1, list(e = f1(x$p0)), list(e = f1(x$p1)),
          gb_st(x$sonuc, "gelir", o, x$PD, x$PD_alt, x$PD_ust), ga(x$PR, x$PR_alt, x$PR_ust, 2, 1))
}))
tgb_b2 <- rbindlist(lapply(seq_len(nrow(h2_bolge)), function(i) {
  x <- h2_bolge[i]
  g_satir(paste0(ETIKET_H2[[x$sonuc]], ": ", x$bolge_ad), x$n_A0, x$n_A1, x$n_A0, x$n_A1, list(e = "–"), list(e = "–"),
          gb_st(x$sonuc, "bolge", paste0("PD_", x$bolge), x$PD, x$PD_alt, x$PD_ust), ga(x$PR, x$PR_alt, x$PR_ust, 2, 1))
}))
tablo_uret("ek_tuketim_gelir_bolge", "Low-frequency consumption by food affordability within income quintiles and regions.",
           list(blok(tgb_b1, "Equivalized income quintile"), blok(tgb_b2, "Region (NUTS-1), exploratory")),
           notlar = c("Flexible survey-weighted logistic model (affordability interacted with all covariates), standardized to the adults of each quintile or region (weight FB030, household clusters). Region block: group prevalences were not computed in the region models (–).",
                      "SE, standard deviation of household-level bootstrap replicates (quintiles 4000, regions 2000); 95% CI, percentile interval; p, two-sided Wald test with the bootstrap SE. The affordability × region interaction had Wald p < 0.01 for all three outcomes. No adjustment for multiplicity across quintiles or regions."),
           yatay = TRUE)

SUT_M <- c("Model", "Parameters", "Δ, pp", "SE", "95% CI", "p", "RERI (95% CI)", "AP (95% CI)", "PR (95% CI)", "Product-term OR (95% CI)")
mk_ad_h1 <- c(minimal = "Minimal", cekirdek = "Core", cekirdek_ihtiyac = "Core + need (main)", nihai = "Fully adjusted", nihai_esnek = "Flexible, fully adjusted", cekirdek_esnek = "Flexible, core + need")
merd_blok <- function(tab) rbindlist(lapply(intersect(names(mk_ad_h1), unique(tab$model)), function(mm) {
  t <- tab[model == mm]
  s <- st(t, "Delta", 2)
  orr <- t[grepl("^OR_", olcu)]
  setNames(data.table(mk_ad_h1[[mm]], as.character(t$npar[1]), s$e, s$se, s$ci, s$p, pr_ci(t, "RERI"), pr_ci(t, "AP"), pr_ci(t, "PR_A"),
                      if (nrow(orr)) ga(orr$tahmin[1], orr$alt[1], orr$ust[1], 2, 1) else ""), SUT_M)
}))
SUT_SD <- c("Analysis", "n", "Events", "Δ, pp", "SE", "95% CI", "p")
sd_b <- orman[, {
  se <- if (!is.na(se_boot)) se_boot else se_if
  s <- st_sayi(tahmin, se, alt, ust, 2)
  setNames(data.table(paste0(fifelse(grepl("^10", analiz), "Adults: ", "Households: "), aciklama), nfmt(n), nfmt(olay), s$e, s$se, s$ci, s$p), SUT_SD)
}, by = seq_len(nrow(orman))][, -1]
SUT_MF <- c("Direction", "Covariate", "Δ, pp", "SE", "Change in Δ, pp")
mf_b <- setNames(data.table(unname(yon_ad[mf$yon]), unname(terim_ad[mf$terim]), f2(mf$Delta), sayi(mf$se, 3), f2(mf$fark)), SUT_MF)
mf_b[[1]] <- tekrar_bosalt(mf_b[[1]])
s7_ortusme <- ortusme_blok(ortusme_tab[startsWith(model, "H1")], "Households: four affordability × chronic illness cells")
s7_ortusme[[1]] <- tekrar_bosalt(s7_ortusme[[1]])
tablo_uret("ek_yuk_merdiven_duyarlilik", "Hypothesis 1: adjustment ladder, sensitivity analyses and covariate overlap.",
           list(blok(merd_blok(h1_tab), paste0("Adjustment ladder, households (n = ", nfmt(nrow(hane_m)), ")")), blok(merd_blok(h1y_tab), paste0("Adjustment ladder, adults (n = ", nfmt(nrow(yetiskin_2025)), ")")),
                blok_genis(sd_b, "Sensitivity analyses", length(SUT_M)), blok_genis(mf_b, "Decomposition of the difference in Δ between the minimal and fully adjusted models", length(SUT_M)),
                blok_genis(s7_ortusme, "Covariate overlap", length(SUT_M))),
           notlar = c("Δ = p_{11} − p_{10} − p_{01} + p_{00} (first subscript affordability, second chronic illness); RERI = Δ/p_{00}; AP = Δ/p_{11}; PR, prevalence ratio of affordability over all households or adults; the product-term odds ratio is shown for comparison only. Minimal: affordability × chronic illness, age and sex and income quintile; core adds the remaining sociodemographic covariates; core + need adds activity limitation; fully adjusted adds functional difficulty (WG-SS) and bad self-rated health; flexible interacts affordability with every covariate.",
                      "SE, standard deviation of household-level bootstrap replicates (main model 4000, other rows 2000); 95% CI, percentile interval; p, two-sided Wald test with that SE; rows without household clustering use linearization SEs. Decomposition: Δ after adding (or removing) one covariate, with linearization SE. Covariate overlap: strata in which the smallest of the four cells has fewer than 20 households are counted as sparse; the share is weighted (HB040)."),
           yatay = TRUE)

SUT_H2 <- replace(SUT_H, 10, "Ratio (95% CI)")
h2r <- function(dt) setNames(dt, SUT_H2)
mod_et <- function(ad) c(p00 = paste0("Able to afford, ", ad, " absent"), p01 = paste0("Able to afford, ", ad, " present"), p10 = paste0("Unable to afford, ", ad, " absent"), p11 = paste0("Unable to afford, ", ad, " present"))
hucre_blok2 <- function(tb, dat, y, mod, w, ad) {
  h <- dat[!is.na(get(y)), .(n = .N, olay = sum(get(y)), ham = 100 * sum(get(y) * get(w)) / sum(get(w))), keyby = .(A, m = get(mod))]
  et <- mod_et(ad)
  hucre <- rbindlist(lapply(names(et), function(k) {
    x <- h[A == as.integer(substr(k, 2, 2)) & m == as.integer(substr(k, 3, 3))]
    h_hucre(et[[k]], x$n, x$olay, x$ham, st(tb, k, p = FALSE))
  }))
  r <- rbind(hucre,
             if (nrow(tb[olcu == "PD_C0"])) h_fark(paste0("Unable minus able to afford, ", ad, " absent"), st(tb, "PD_C0")),
             if (nrow(tb[olcu == "PD_C1"])) h_fark(paste0("Unable minus able to afford, ", ad, " present"), st(tb, "PD_C1")),
             h_yuzde("Expected p_{11} under additivity", st(tb, "beklenti11", p = FALSE)),
             h_fark("Additive interaction Δ", st(tb, "Delta")),
             h_fark("Unable minus able to afford, all households", st(tb, "PD_A"), pr_ci(tb, "PR_A")),
             h_fark("RERI", bos_st, pr_ci(tb, "RERI")), h_fark("Attributable proportion (AP)", bos_st, pr_ci(tb, "AP")))
  h2r(r)
}
e2_m_ad <- c("no adult with chronic illness or activity limitation", "adult with chronic illness, none with activity limitation", "adult with activity limitation")
tbM <- ks("E2_M")
hM <- e2_m_veri[, .(n = .N, olay = sum(Y_saglik_yuk), ham = 100 * sum(Y_saglik_yuk * HB040) / sum(HB040)), keyby = .(A, M3)]
m3_blok <- h2r(rbindlist(c(
  lapply(0:1, function(a) rbindlist(lapply(0:2, function(m) {
    x <- hM[A == a & M3 == m]
    h_hucre(paste0(if (a == 0) "Able to afford, " else "Unable to afford, ", e2_m_ad[m + 1]), x$n, x$olay, x$ham, st(tbM, paste0("p", a, "_M", m), p = FALSE))
  }))),
  lapply(0:2, function(m) h_fark(paste0("Unable minus able to afford: ", e2_m_ad[m + 1]), st(tbM, paste0("PD_M", m)))),
  list(h_fark("Difference in differences: chronic illness only minus none", st(tbM, "PD_M1_eksi_M0")),
       h_fark("Difference in differences: activity limitation minus none", st(tbM, "PD_M2_eksi_M0")),
       h_fark("Difference in differences: activity limitation minus chronic illness only", st(tbM, "PD_M2_eksi_M1"))))))
e2_D <- ks("E2_D")
e2_blok_D <- h2r(h_fark("Δ with activity limitation minus Δ with chronic illness", st_sayi(e2_D$tahmin, e2_D$se_boot, e2_D$alt, e2_D$ust)))
gali_k <- gali_tab[model == "04d_gali_kronik"]
tablo_uret("ek_E2", "Household heavy burden: further modifiers of the food affordability difference (exploratory).",
           list(blok(m3_blok, paste0("Three-level modifier (n = ", nfmt(nrow(e2_m_veri)), ")")),
                blok(hucre_blok2(ks("E2_C"), hane_m, "Y_saglik_yuk", "C_hane", "HB040", "adult with chronic illness"), "Modifier: adult with chronic illness (core covariates)"),
                blok(hucre_blok2(ks("E2_G"), hane_m, "Y_saglik_yuk", "C_hane_gali", "HB040", "adult with activity limitation"), "Modifier: adult with activity limitation (same covariates)"),
                blok(e2_blok_D, "Difference between the two modifiers (paired)"),
                blok(hucre_blok2(gali_k, hane_m, "Y_saglik_yuk", "C_hane_gali", "HB040", "adult with activity limitation"), "Modifier: adult with activity limitation, additionally adjusted for the number of adults with chronic illness"),
                blok(hucre_blok2(ks("E2_65_Y_saglik_yuk"), hane_m, "Y_saglik_yuk", "E65", "HB040", "member aged ≥65 years"), "Members aged ≥65 years: heavy medical or medicine burden"),
                blok(hucre_blok2(ks("E2_65_Y_ilac_yuk"), hane_m, "Y_ilac_yuk", "E65", "HB040", "member aged ≥65 years"), "Members aged ≥65 years: heavy medicine burden")),
           notlar = c(kesif_not, "Survey-weighted logistic regression with g-computation over all households (weight HB040); core covariates: income quintile, numbers of adults, members aged <18 and ≥65 years, age and sex of the reference person, highest education of adults and region; no need indicator (the three-level modifier contains activity limitation). Models for members aged ≥65 years omit the number of members aged ≥65 years.",
                      paste0("Δ = p_{11} − p_{10} − p_{01} + p_{00} (first subscript affordability, second modifier); RERI = Δ/p_{00}; AP = Δ/p_{11}. ", ortusme_not),
                      "SE and 95% CI refer to the percentage in cell rows and to the difference in contrast rows. SE, standard deviation of 2000 household-level bootstrap replicates; 95% CI, percentile interval; p, two-sided Wald test with the bootstrap SE; differences between estimates are paired within replicates. n and events unweighted; crude % weighted."),
           yatay = TRUE)

e3_blok <- function(yv) {
  tb <- ks(paste0("E3_", yv))
  h <- kesif_hucre_tum[analiz == paste0("E3_", yv)]
  lv <- sort(unique(h$gelir_E3))
  birlesti <- isTRUE(tb$q45_birlesti[1])
  q_ad2 <- function(q) if (birlesti && q == 4) "Q4–Q5" else c("Q1 (lowest)", "Q2", "Q3", "Q4", "Q5 (highest)")[q]
  r <- rbindlist(lapply(lv, function(q) {
    x0 <- h[A == 0 & gelir_E3 == q]
    x1 <- h[A == 1 & gelir_E3 == q]
    g_satir(q_ad2(q), x0$n, x1$n, min(x0$n, x0$olay), min(x1$n, x1$olay), st(tb, paste0("p0_Q", q), p = FALSE), st(tb, paste0("p1_Q", q), p = FALSE), st(tb, paste0("PD_Q", q)), pr_ci(tb, paste0("PR_Q", q)))
  }))
  tum <- g_satir("All households, model with income interaction", h[A == 0, sum(n)], h[A == 1, sum(n)], h[A == 0, min(sum(n), sum(olay))], h[A == 1, min(sum(n), sum(olay))],
                 st(tb, "p0", p = FALSE), st(tb, "p1", p = FALSE), st(tb, "PD"), pr_ci(tb, "PR"))
  egim <- g_fark("Linear trend in the difference per quintile", st(tb, "egim_PD_dilim_basina", 2))
  hom <- setNames(data.table("Homogeneity of the differences across quintiles", "", "", "", paste0("χ² = ", f2(tb$homojenlik_W[1])), paste0("df = ", tb$homojenlik_df[1]), "", p3(tb$homojenlik_p[1]), "", ""), SUT_G)
  rbind(tum, r, egim, hom)
}
s9_satir2 <- function(ad, x, y, cc = NULL, o0 = "pA0", o1 = "pA1", od = "PD_A", or = "PR_A") {
  d <- if (is.null(cc)) hane_m else hane_m[C_hane == cc]
  h <- d[, .(n = .N, olay = sum(get(y))), keyby = A]
  g_satir(ad, h[A == 0, n], h[A == 1, n], min(h[A == 0, c(n, olay)]), min(h[A == 1, c(n, olay)]), st(x, o0, p = FALSE), st(x, o1, p = FALSE), st(x, od), if (is.null(or)) "" else pr_ci(x, or))
}
bil <- duy[grepl("^Outcome component", aciklama)]
bil_y <- c("Outcome component: medical care heavy burden" = "Y_tibbi_yuk", "Outcome component: medicine heavy burden" = "Y_ilac_yuk")
if (!setequal(unique(bil$aciklama), names(bil_y))) stop("ek_E3: bileşen adları beklenenden farklı")
bil_g <- rbindlist(c(list(s9_satir2("Heavy medical or medicine burden, all households", h1_tab[model == h1_ana], "Y_saglik_yuk")),
  lapply(names(bil_y), function(a) {
    x <- bil[aciklama == a]
    y <- bil_y[[a]]
    ad <- sub(" heavy burden$", "", sub("^Outcome component: ", "", a))
    ad <- paste0(toupper(substr(ad, 1, 1)), substring(ad, 2), " heavy burden")
    rbind(s9_satir2(paste0(ad, ", all households"), x, y),
          s9_satir2(paste0(ad, ": no adult with chronic illness"), x, y, 0, "p00", "p10", "PD_C0", NULL),
          s9_satir2(paste0(ad, ": adult with chronic illness"), x, y, 1, "p01", "p11", "PD_C1", NULL),
          g_fark(paste0(ad, ": additive interaction Δ"), st(x, "Delta", 2)))
  })))
tablo_uret("ek_E3", "Household heavy burden by food affordability: burden components and income quintiles.",
           list(blok(bil_g, "Main model of Hypothesis 1 and burden components"),
                blok(e3_blok("Y_saglik_yuk"), "Heavy medical or medicine burden by equivalized income quintile (exploratory)"),
                blok(e3_blok("Y_ilac_yuk"), "Heavy medicine burden by equivalized income quintile (exploratory)")),
           notlar = c("First block: main model of Hypothesis 1 (core and need covariates, weight HB040); each component is analyzed as a separate outcome with the same model. Δ = p_{11} − p_{10} − p_{01} + p_{00} (first subscript affordability, second chronic illness).",
                      paste("Income-quintile blocks:", ilk_kucuk(kesif_not), "Affordability × income quintile with the household main-model covariates, standardized to the households of each quintile (weight HB040). The fourth and fifth quintiles are merged when any quintile has fewer than 20 events among households unable to afford the meal. Homogeneity: Wald χ² of equal differences across quintiles with the bootstrap covariance."),
                      "SE, 95% CI and p refer to the difference. SE, standard deviation of household-level bootstrap replicates (4000 for the heavy medical or medicine burden of the first row, 2000 otherwise); 95% CI, percentile interval; p, two-sided Wald test with the bootstrap SE."),
           yatay = TRUE)

et_json <- fromJSON("Codes/etiketler.json")
e4_sira <- unlist(et_json$e4$sira)
if (!setequal(e4_sira, unname(e4_gosterge))) stop("etiketler.json e4$sira kesif.R e4_gosterge ile aynı değil")
e4_ad <- unlist(et_json$e4[e4_sira])
e4_sonuc_ad <- c(Y_saglik_yuk = "Heavy medical or medicine burden (households)", et_haftada_az = "Meat, chicken or fish less than once a week (adults)",
                 meyve_gunluk_degil = "Fruit less than once a day (adults)", sebze_gunluk_degil = "Vegetables or salad less than once a day (adults)")
SUT_E4 <- c("Indicator", "Prevalence, %", "Difference, pp", "SE", "95% CI", "p", "PR (95% CI)", "Difference, pp ", "SE ", "95% CI ", "p ", "PR (95% CI) ", "Meal item minus indicator, pp (95% CI)")
e4_bloklar <- lapply(names(e4_sonuc_ad), function(yv) {
  km <- ks(paste0("E4_karsilikli_", yv))
  dz <- if (yv == "Y_saglik_yuk") "hane" else "yetiskin"
  r <- rbindlist(lapply(e4_sira, function(gv) {
    tk <- ks(paste0("E4_tek_", yv, "_", gv))
    yy <- kesif_ek$E4_yayginlik[duzey == dz & gosterge == gv]
    s1 <- st(tk, paste0("PD_", gv))
    s2 <- st(km, paste0("PD_", gv))
    setNames(data.table(e4_ad[[gv]], f1(yy$yuzde), s1$e, s1$se, s1$ci, s1$p, pr_ci(tk, paste0("PR_", gv)), s2$e, s2$se, s2$ci, s2$p, pr_ci(km, paste0("PR_", gv)),
                        if (gv == "A") "" else kv(km, paste0("PDfark_A_eksi_", gv))), SUT_E4)
  }))
  w <- kesif_ek$E4_wald[sonuc == yv]
  r <- rbind(r, setNames(data.table("Design-based Wald test of the meal item in the mutually adjusted model", "", "", "", "", "", "", "", "", "", p3(w$wald_p), "", ""), SUT_E4))
  blok(r, e4_sonuc_ad[[yv]], italik = nrow(r))
})
tablo_uret("ek_E4", "Food affordability and six other deprivation indicators: standardized differences (exploratory).",
           e4_bloklar,
           notlar = c(kesif_not, paste0("Each indicator compares households (or adults in households) with and without the deprivation. Single-indicator models include one indicator and the covariates of the corresponding main model; the mutually adjusted model includes all seven indicators. Housing cost overburden: housing costs ≥40% of disposable income. Prevalence: weighted share with the indicator. Definitions in ", tno("ek_tanimlar"), "."),
                      "Meal item minus indicator: difference between the standardized differences of the meal item and of the indicator in the mutually adjusted model. The meal item and the meat outcome share content. Differences between indicators also depend on their prevalence and correlation and are not a formal test of specificity.",
                      "SE, standard deviation of 2000 household-level bootstrap replicates; 95% CI, percentile interval; p, two-sided Wald test with the bootstrap SE."),
           ust = list(degerler = c("", "", "Single-indicator models", "Mutually adjusted model", ""), genislik = c(1, 1, 5, 5, 1)), yatay = TRUE)

e1_hucre_ad <- c(p00 = "Able to afford, eats fruit and vegetables both daily", p01 = "Able to afford, not both daily", p10 = "Unable to afford, eats fruit and vegetables both daily", p11 = "Unable to afford, not both daily")
e1_kars_ad <- c(K1 = "K1: unable minus able to afford, not both daily", K2 = "K2: not both daily minus both daily, able to afford", K3 = "K3: unable minus able to afford, both daily",
                K4 = "K4: not both daily minus both daily, unable to afford", Etkilesim = "Additive interaction")
SUT_E1 <- c("Group", "n", "Events", "Standardized %", "Difference, pp", "SE", "95% CI", "p", "Holm p", "PR (95% CI)")
e1_v3_blok <- function(an) {
  tb <- ks(an)
  bcol <- if (an == "E1_hane") "B_hane" else "B"
  h <- kesif_hucre_tum[analiz == an]
  hc <- rbindlist(lapply(names(e1_hucre_ad), function(k) {
    x <- h[A == as.integer(substr(k, 2, 2)) & get(bcol) == as.integer(substr(k, 3, 3))]
    h_hucre(e1_hucre_ad[[k]], x$n, x$olay, NA_real_, st(tb, k, p = FALSE))
  }))
  hc[["Crude %"]] <- ""
  kr <- rbindlist(lapply(names(e1_kars_ad), function(k) h_fark(e1_kars_ad[[k]], st(tb, k, 2))))
  k2 <- tb[olcu == "K2"]
  r90 <- h_fark("K2, 90% CI", list(e = "", se = "", ci = aralik(k2$alt90, k2$ust90, 2), p = ""))
  r <- h2r(rbind(hc, kr, r90))
  r[, `Crude %` := NULL]
  r[, `Holm p` := ""]
  setcolorder(r, c(1:8, 10, 9))
  setnames(r, SUT_E1)
  r
}
es <- e1_esdeger
de2 <- es[marj == 2, .(analiz, K2, alt90, ust90)]
de2[, sd := (ust90 - alt90) / (2 * qnorm(0.95))]
de2[, `:=`(a2 = K2 - qnorm(0.95) * sd * sqrt(2), u2 = K2 + qnorm(0.95) * sd * sqrt(2))]
de2_icinde <- all(de2$a2 > -2 & de2$u2 < 2)
de2_not <- paste0("The equivalence comparison assumes that the intervals capture the sampling variance (see the note on survey design). With a design effect of 2 (bootstrap standard error × √2, normal approximation), the 90% CI of K2 would be ",
                  aralik(de2[analiz == "E1_ana", a2], de2[analiz == "E1_ana", u2], 2), " pp in adults and ", aralik(de2[analiz == "E1_hane", a2], de2[analiz == "E1_hane", u2], 2), " pp in households, ",
                  if (de2_icinde) "still within the ±2 pp primary margin." else "no longer within the ±2 pp primary margin in every analysis.")
SUT_ES <- c("Equivalence margin for K2", "Adults", "Households")
e1_es <- rbindlist(lapply(c(1, 1.5, 2, 2.5, 3), function(mm) {
  x <- es[marj == mm]
  evet <- function(a) if (x[analiz == a, aralik90_icinde]) "Yes" else "No"
  setNames(data.table(paste0("90% CI of K2 within ±", f1(mm), " pp", if (mm == 2) " (primary margin)" else ""), evet("E1_ana"), evet("E1_hane")), SUT_ES)
}))
e1_es <- rbind(e1_es, setNames(data.table("Smallest margin containing the 90% CI of K2, pp", f2(es[analiz == "E1_ana", en_kucuk_marj_surekli][1]), f2(es[analiz == "E1_hane", en_kucuk_marj_surekli][1])), SUT_ES))
e1b_g_ad <- list(G = c("not limited", "limited"), W = c("no functional difficulty", "functional difficulty"))
e1b_blok <- function(dv, so) {
  so_h <- c(N = "N", Y = "Y_saglik_yuk", J = "J")[[so]]
  tb <- e1n_tab[degistirici == dv & sonuc == so]
  hc <- e1n_hucre[degistirici == dv & sonuc == so_h]
  s_al <- function(o, p = TRUE) {
    x <- tb[olcu_kisa == o]
    st_sayi(x$tahmin, x$se, x$alt, x$ust, if (startsWith(o, "PR")) 2 else 1, p, if (startsWith(o, "PR")) 1 else 0)
  }
  gad <- e1b_g_ad[[dv]]
  r <- list()
  for (g in 0:1) for (a in 0:1) {
    x <- hc[G == g & A == a]
    s <- gizle_st(s_al(paste0("p_G", g, "A", a), FALSE), min(x$n, x$olay))
    r[[length(r) + 1]] <- setNames(data.table(paste0(if (a == 0) "Able" else "Unable", " to afford, ", gad[g + 1]), nfmt(x$n), nfmt(x$olay), s$e, "", s$se, s$ci, "", "", ""), SUT_E1)
  }
  for (g in 0:1) {
    s <- s_al(paste0("D_G", g))
    pr <- tb[olcu_kisa == paste0("PR_G", g)]
    r[[length(r) + 1]] <- setNames(data.table(paste0("Unable minus able to afford, ", gad[g + 1]), "", "", "", s$e, s$se, s$ci, s$p, "", ga(pr$tahmin, pr$alt, pr$ust, 2, 1)), SUT_E1)
  }
  s <- s_al("Delta")
  ph <- tb[olcu_kisa == "Delta", p_holm]
  r[[length(r) + 1]] <- setNames(data.table(paste0("Difference between the two: ", gad[2], " minus ", gad[1]), "", "", "", s$e, s$se, s$ci, s$p, if (length(ph) && !is.na(ph)) p3(ph) else "", ""), SUT_E1)
  rbindlist(r)
}
e1b_bag <- function(dv) {
  tb <- e1n_tab[degistirici == dv]
  s_al <- function(o) {
    x <- tb[olcu == o]
    st_sayi(x$tahmin, x$se, x$alt, x$ust, 2)
  }
  rbind(setNames(data.table("Joint occurrence: difference between the two affordability differences", "", "", "", s_al("J.Delta")$e, s_al("J.Delta")$se, s_al("J.Delta")$ci, s_al("J.Delta")$p, "", ""), SUT_E1),
        setNames(data.table("Independence reference (product of the two component probabilities)", "", "", "", s_al("bag.Delta_q")$e, s_al("bag.Delta_q")$se, s_al("bag.Delta_q")$ci, s_al("bag.Delta_q")$p, "", ""), SUT_E1),
        setNames(data.table("Residual (joint occurrence minus independence reference)", "", "", "", s_al("bag.Delta_r")$e, s_al("bag.Delta_r")$se, s_al("bag.Delta_r")$ci, s_al("bag.Delta_r")$p, "", ""), SUT_E1))
}
s9d <- tablo_listesi$TableS9$disp
e1_d6 <- data.table(a = sub(", daily fruit and vegetables$", ", eats fruit and vegetables both daily", s9d$Group), b = s9d$n, c = s9d$Events, d = sub("^<20 events$", "<20", s9d[["Standardized % (95% CI)"]]))
ev9 <- suppressWarnings(as.integer(gsub(",", "", s9d$Events, fixed = TRUE)))
gizli9 <- startsWith(s9d$Events, "<20") | (!is.na(ev9) & ev9 < 20)
s9_tamam <- FALSE
for (grp in c("^(Can|Able to) afford, ", "^(Cannot|Unable to) afford, ")) {
  sat_g <- grepl(grp, s9d$Group)
  if (sum(sat_g & gizli9) == 1L && any(sat_g & !gizli9 & !is.na(ev9))) {
    e1_d6$c[sat_g & !gizli9 & !is.na(ev9)] <- "–"
    s9_tamam <- TRUE
  }
}
d6_csv <- kesif_hucre_cikti[analiz == "E1_D6_plan_kesifsel"][order(A, B)]
if (nrow(d6_csv) != 4L || !identical(is.na(d6_csv$olay), (gizli9 | e1_d6$c == "–")[1:4])) stop("ek_E1: gizlenen hücreler kesif_hucre_sayilari.csv ile aynı değil")
setnames(e1_d6, c("Group", "n", "Events", "Standardized % (95% CI)"))
tablo_uret("ek_E1", "Unable to afford the meal and not eating fruit and vegetables daily (exploratory).",
           list(blok(e1_v3_blok("E1_ana"), "Heavy medical or medicine burden by affordability and daily fruit and vegetables: adults (main analysis)"),
                blok(e1_v3_blok("E1_hane"), "Heavy medical or medicine burden by affordability and daily fruit and vegetables: households (secondary analysis)"),
                blok(e1_es, "Equivalence comparison for K2"),
                blok(e1b_blok("G", "N"), paste0("Adults with chronic illness (n = ", nfmt(nrow(e1n)), ") by own activity limitation: fruit or vegetables less than daily")),
                blok(e1b_blok("G", "Y"), "Adults with chronic illness by own activity limitation: heavy medical or medicine burden of the household"),
                blok(e1b_bag("G"), "Adults with chronic illness by own activity limitation: joint occurrence of both"),
                blok(e1b_blok("W", "N"), "Sensitivity, functional difficulty (WG-SS) in place of activity limitation: fruit or vegetables less than daily"),
                blok(e1b_blok("W", "Y"), "Sensitivity, functional difficulty (WG-SS): heavy medical or medicine burden of the household"),
                blok(e1b_bag("W"), "Sensitivity, functional difficulty (WG-SS): joint occurrence of both"),
                blok(e1_d6, "Unmet medical need because of cost by food affordability and fruit and vegetable consumption, adults reporting a medical care need")),
           notlar = c("Exploratory analysis; no adjustment for multiplicity in the first two blocks.", paste0("First two blocks. Adults: outcome linked to each adult; B = 1 if the adult does not eat both fruit and vegetables every day; covariates of the adult main model plus the adult's chronic illness (weight FB030, household clusters). Households: B = 1 if no interviewed adult eats both daily; household main model plus chronic illness (weight HB040)", if (e1_hane_dislanan > 0) paste0("; ", nfmt(e1_hane_dislanan), " households without an interviewed adult are excluded.") else "; every household has at least one interviewed adult."),
                      paste0("Standardized prevalences by g-computation over the analytic sample. Equivalence margins of ±1.0, ±1.5, ±2.0 (primary), ±2.5 and ±3.0 pp were compared with the 90% CI of K2, and the table gives the smallest symmetric margin that contains it."),
                      de2_not,
                      paste0("Component blocks: each outcome among the ", nfmt(nrow(e1n)), " adults with chronic illness, affordability × own activity limitation, with age (natural spline), sex, education, income quintile, region, household size and members aged <18 years (weight FB030, household clusters). Holm p: over the two differences between the affordability differences (fruit or vegetables; burden). Joint occurrence: both outcomes present; the independence reference averages the product of the two predicted component probabilities, so it rises when both components rise without any dependence."),
                      "SE and 95% CI refer to the percentage in cell rows and to the difference in contrast rows. SE, standard deviation of household-level bootstrap replicates (first two blocks 2000, component blocks 4000); 95% CI, percentile interval; p, two-sided Wald test with the bootstrap SE. Contrasts of the first two blocks are shown with two decimals because the equivalence margins are compared at that resolution; the joint-occurrence blocks also use two decimals because their residual is small.",
                      paste("Last block:", ilk_kucuk(tablo_listesi$TableS9$notlar[1])), tablo_listesi$TableS9$notlar[2],
                      if (s9_tamam) "– Event count not shown so that a suppressed count cannot be derived from other cells." else character(0), kucuk_not),
           yatay = TRUE)

SUT_SY <- c("Measure", "Estimate", "SE", "95% CI", "p", "Holm p", "χ²", "df")
sy_olcu_ad <- c(D0 = "Difference by affordability, not limited, pp", D1 = "Difference by affordability, limited, not severely, pp", D2 = "Difference by affordability, severely limited, pp",
                D1_D0 = "Limited, not severely minus not limited, pp", D2_D0 = "Severely limited minus not limited, pp", D2_D1 = "Severely limited minus limited, not severely, pp")
sy_blok <- function(tb, wt, onek) {
  r <- rbindlist(lapply(names(sy_olcu_ad), function(k) {
    x <- tb[olcu == paste0(onek, ".", k)]
    if (!nrow(x)) return(NULL)
    s <- st_sayi(x$tahmin, x$se, x$alt, x$ust, 1)
    setNames(data.table(sy_olcu_ad[[k]], s$e, s$se, s$ci, s$p, if ("p_holm" %in% names(x) && !is.na(x$p_holm)) p3(x$p_holm) else "", "", ""), SUT_SY)
  }))
  if (!is.null(wt) && nrow(wt)) r <- rbind(r, setNames(data.table("Joint test of equal differences", "", "", "", p3(wt$p), "", f2(wt$chi2), as.character(wt$df)), SUT_SY))
  r
}
sy_n <- function(an) nfmt(e6_duy_tab[analiz == an, n][1])
e6dw <- e6_duy_wald_tab
d5_dislanan <- nrow(e6) - e6_duy_tab[analiz == "D5_harcama_var", n][1]
d5_iki4_kronik <- hane_m[C_hane == 1 & MODUL1_H_1 == 4 & MODUL1_H_3 == 4, .N]
od <- e6_od_ozet
od_b <- setNames(data.table(c("Income quintile × region strata", "Strata with an empty affordability × activity limitation cell", "Strata with a cell of fewer than 20 households", "Households removed", "Weighted share removed, %"),
                            c(nfmt(od$tabaka), nfmt(od$tabaka_hucre_bos), nfmt(od$tabaka_hucre_20_alti), nfmt(od$hane_cikan), f1(od$agirlikli_pay_cikan)), "", "", "", "", "", ""), SUT_SY)
sy_bloklar <- Filter(Negate(is.null), list(
  blok(sy_blok(e6_duy_tab[analiz == "D1_bilesen"], e6dw[analiz == "D1_bilesen_ilac"], "ilac"), paste0("(1) Heavy medicine burden as the outcome (n = ", sy_n("D1_bilesen"), ")")),
  blok(sy_blok(e6_duy_tab[analiz == "D1_bilesen"], e6dw[analiz == "D1_bilesen_tibbi"], "tibbi"), "(1) Heavy medical care burden as the outcome"),
  blok(sy_blok(e6_duy_tab[analiz == "D1_bilesen"], e6dw[analiz == "D1_bilesen_fark"], "fark"), "(1) Medicine minus medical care component (paired)"),
  blok(sy_blok(e6_duy_tab[analiz == "D2_tam_kayit"], e6dw[analiz == "D2_tam_kayit"], "temel"), paste0("(2) Households in which every adult has an individual questionnaire (n = ", sy_n("D2_tam_kayit"), ")")),
  blok(sy_blok(e6_duy_tab[analiz == "D3_tek_kronik"], e6dw[analiz == "D3_tek_kronik"], "temel"), paste0("(3) Households with one adult with chronic illness (n = ", sy_n("D3_tek_kronik"), ")")),
  blok(sy_blok(e6_duy_tab[analiz == "D4_ortak_destek"], e6dw[analiz == "D4_ortak_destek"], "temel"), paste0("(4) Common support: strata with an empty cell removed (n = ", sy_n("D4_ortak_destek"), ")")),
  blok(od_b, "(4) Common support: strata and households removed"),
  if (d5_dislanan > 0) blok(sy_blok(e6_duy_tab[analiz == "D5_harcama_var"], e6dw[analiz == "D5_harcama_var"], "temel"), paste0("(5) Households reporting medical care or medicine expenditure (n = ", sy_n("D5_harcama_var"), ")")),
  blok(sy_blok(e6_tab, NULL, "fark"), "Base minus health-need model (paired, main bootstrap replicates)")))
SUT_MD <- c("Candidate covariate", "Change in Δ, all households, pp", "Change in Δ, 13 households removed, pp", "Wald p, all", "Wald p, 13 removed")
md_b <- aday13[, setNames(data.table(unname(aday_en[c(n_calisan = "n_calisan", HH020 = "HH020", HB050 = "HB050", FB100_reis = "FB100_reis", wg_engellilik_sayi = "wg_engellilik_sayi", FS010_kotu_sayi = "FS010_kotu_sayi")[aday]]),
                                     f2(Delta_degisim_tum), f2(Delta_degisim), p3(wald_p_tum), p3(wald_p)), SUT_MD)]
SUT_HC <- c("Cell", "n", "Events", "Crude %", "Standardized %, base model", "95% CI, base model", "Standardized %, health-need model", "95% CI, health-need model")
hc_b <- rbindlist(lapply(0:2, function(s) rbindlist(lapply(0:1, function(a) {
  x <- e6h[A == a & S == s]
  m <- min(x$n, x$olay)
  bt <- gizle_st(e6s(paste0("temel.p", a, "_S", s), FALSE), m)
  ih <- gizle_st(e6s(paste0("ihtiyac.p", a, "_S", s), FALSE), m)
  setNames(data.table(paste0(e6_duzey_ad[s + 1], ", ", if (a == 0) "able" else "unable", " to afford"), nfmt(x$n), nfmt(x$olay), if (m < 20) "" else f1(x$ham), bt$e, bt$ci, ih$e, ih$ci), SUT_HC)
}))))
tablo_uret("ek_siddet_duyarlilik", "Severity of activity limitation and heavy burden in households with an adult with chronic illness: cells and sensitivity analyses (exploratory).",
           c(list(blok(hc_b, paste0("Cells of the severity analysis (n = ", nfmt(nrow(e6)), ")"))), sy_bloklar,
             list(blok(md_b, "(6) Marital status of the reference person: covariate screening of Hypothesis 1 without the 13 households with a missing value"))),
           notlar = c("Households with an adult reporting chronic illness; base model of the severity analysis unless stated otherwise; each block changes one element. Differences in percentage points between households unable and able to afford the meal, standardized by g-computation (weight HB040). Cells: n and events unweighted; crude % weighted.",
                      paste0(boot_not2(4000), " Holm p: three pairwise contrasts within each model. Joint test: Wald χ² of the two contrasts with the bootstrap covariance. p and the percentile 95% CI can disagree near p = 0.05."),
                      paste0("Base minus health-need model: the health-need indicators overlap with the level of activity limitation (see the note to ", tno("tablo_siddet"), "); the difference is not the effect of a separate factor."),
                      "Marital status block: change in Δ when the candidate is added to the core (+ need) model of Hypothesis 1 (change-in-estimate screening), with and without the 13 households; the variable enters no other model.",
                      if (d5_dislanan == 0) paste0("Sensitivity (5), excluding households that reported no medical care and no medicine expenditure, removed no household: ", if (d5_iki4_kronik == 0) "no household with an adult reporting chronic illness reported both, so the results equal those of the main analysis." else "the results equal those of the main analysis.") else character(0)),
           yatay = TRUE)

SUT_I <- c("Outcome", "n able / unable", "Events able / unable", "Able to afford, %", "Unable to afford, %", "Difference, pp", "SE", "95% CI", "p", "PR (95% CI)")
i_satir <- function(ad, n0 = NA, n1 = NA, e0 = NA, e1 = NA, s0 = bos_st, s1 = bos_st, sd = bos_st, pr = "") {
  setNames(data.table(ad, if (is.na(n0)) "" else paste0(nfmt(n0), " / ", nfmt(n1)), if (is.na(e0)) "" else paste0(nfmt(e0), " / ", nfmt(e1)), s0$e, s1$e, sd$e, sd$se, sd$ci, sd$p, pr), SUT_I)
}
nd <- neden_l[yil == 2025]
nd_n <- nd[, .(n = sum(N)), keyby = A]
ik_neden <- rbindlist(lapply(c("Cost", "System (distance, waiting time)", "Personal (time, fear, wait-and-see, other)"), function(kk) {
  x0 <- nd[A == 0 & kategori == kk]
  x1 <- nd[A == 1 & kategori == kk]
  s0 <- gizle_st(st_sayi(x0$yuzde, 100 * x0$se, x0$alt, x0$ust, 2, FALSE), x0$N)
  s1 <- gizle_st(st_sayi(x1$yuzde, 100 * x1$se, x1$alt, x1$ust, 2, FALSE), x1$N)
  fk <- x1$yuzde - x0$yuzde
  se <- 100 * sqrt(x0$se^2 + x1$se^2)
  sd <- if (min(x0$N, x1$N) < 20) bos_st else st_sayi(fk, se, fk - qnorm(0.975) * se, fk + qnorm(0.975) * se, 2)
  i_satir(kk, nd_n[A == 0, n], nd_n[A == 1, n], x0$N, x1$N, s0, s1, sd)
}))
ik_st <- function(t, o, d) st(t, o, d, p = !grepl("^p[0-9A]", o) && o != "pA0" && o != "pA1")
ikincil_csv <- fread("Results/ikincil_hucre_sayilari.csv")
ik_tamamlayici <- FALSE
ik_ust <- rbindlist(lapply(list(list("odeme_tibbi_AxC", "Unmet medical need because of cost (adults with a medical care need)"), list("odeme_herhangi_AxC", "Unmet medical or dental need because of cost (adults with a medical or dental care need)")), function(cc) {
  t <- ik(cc[[1]])
  hc <- ikincil_hucre[analiz == cc[[1]]]
  ref_az <- hc[A == 0 & C_fert == 0, olay] < 20
  hn <- hc[, .(n = sum(n), olay = sum(olay)), keyby = A]
  r <- list(i_satir(paste0(cc[[2]], ", all adults"), hn[A == 0, n], hn[A == 1, n], hn[A == 0, olay], hn[A == 1, olay],
                    gizle_st(ik_st(t, "pA0", 2), hn[A == 0, olay]), gizle_st(ik_st(t, "pA1", 2), hn[A == 1, olay]), ik_st(t, "PD_A", 2), pr_ci(t, "PR_A")))
  for (ci in 0:1) {
    v0 <- hc[A == 0 & C_fert == ci]
    v1 <- hc[A == 1 & C_fert == ci]
    sd <- if (ci == 0 && ref_az) bos_st else ik_st(t, paste0("PD_C", ci), 2)
    sat <- i_satir(paste0("Within stratum: ", if (ci == 0) "no chronic illness" else "chronic illness"), v0$n, v1$n, v0$olay, v1$olay,
                   gizle_st(ik_st(t, paste0("p0", ci), 2), v0$olay), gizle_st(ik_st(t, paste0("p1", ci), 2), v1$olay), sd)
    ev <- strsplit(sat[[3]], " / ", fixed = TRUE)[[1]]
    for (a in 0:1) if (hc[A == a & C_fert == ci, olay] >= 20 && hc[A == a & C_fert != ci, olay] < 20) ev[a + 1] <- "–"
    sat[[3]] <- paste(ev, collapse = " / ")
    r[[length(r) + 1]] <- sat
  }
  csv_gizli <- ikincil_csv[analiz == cc[[1]] & is.na(olay), paste(A, C_fert)]
  tab_gizli <- unlist(lapply(0:1, function(ci) {
    ev <- strsplit(r[[ci + 2]][[3]], " / ", fixed = TRUE)[[1]]
    paste(0:1, ci)[startsWith(ev, "<20") | ev == "–" | (grepl("^[0-9,]+$", ev) & suppressWarnings(as.integer(gsub(",", "", ev, fixed = TRUE))) < 20)]
  }))
  if (!setequal(csv_gizli, tab_gizli)) stop("ek_ikincil: gizlenen hücreler ikincil_hucre_sayilari.csv ile aynı değil: ", cc[[1]])
  ik_tamamlayici <<- ik_tamamlayici || any(grepl("–", vapply(r[2:3], function(z) z[[3]], ""), fixed = TRUE))
  r[[length(r) + 1]] <- i_satir("Additive interaction Δ with chronic illness, pp (exploratory)", sd = if (ref_az) bos_st else ik_st(t, "Delta", 2))
  rbindlist(r)
}))
ik_alt <- rbindlist(lapply(list(list("uzman_hic_kronik_A", "No specialist visit in past 12 months, adults with chronic illness"), list("uzman_hic_kronik_A_boslar_hic", "No specialist visit, routing blanks counted as no visit"),
                                list("dis_yuk_A", "Dental expenditure a heavy burden, households"), list("dis_yuk_A_harcama_var", "Dental expenditure a heavy burden, households with dental expenditure"),
                                list("dis_harcama_yok_A", "No dental expenditure in past 12 months, households")), function(cc) {
  t <- ik(cc[[1]])
  r <- i_satir(cc[[2]], s0 = ik_st(t, "p0", 1), s1 = ik_st(t, "p1", 1), sd = ik_st(t, "PD", 1), pr = pr_ci(t, "PR"))
  r[[2]] <- nfmt(t$n[1])
  r[[3]] <- nfmt(t$olay[1])
  r
}))
setnames(ik_alt, 2:3, c("n", "Events"))
s10_evren <- list(odeme_tibbi = yt$ihtiyac_var == 1, odeme_dis = yt$dis_ihtiyac_var == 1, uzman_hic = !is.na(yt$uzman_hic))
ik_yan <- rbindlist(lapply(list(c("odeme_tibbi", "Unmet medical need because of cost"), c("odeme_dis", "Unmet dental need because of cost"), c("uzman_hic", "No specialist visit in past 12 months")), function(z) {
  rbindlist(lapply(c("reis_degil", "reis"), function(r) {
    t <- ik(paste0("yanitlayici_", z[1], "_", r))
    d <- yt[s10_evren[[z[1]]] & hane_reisi == as.integer(r == "reis")]
    h <- d[, .(n = .N, olay = sum(get(z[1]))), keyby = A]
    if (sum(h$n) != t$n[1] || sum(h$olay) != t$olay[1]) stop("ek_ikincil: yanıtlayıcı sayıları tutmuyor: ", z[1], " ", r)
    i_satir(paste0(z[2], ": ", if (r == "reis") "household reference persons" else "other adults (not household reference person)"), h[A == 0, n], h[A == 1, n], h[A == 0, olay], h[A == 1, olay],
            gizle_st(ik_st(t, "p0", 2), min(h[A == 0, c(n, olay)])), gizle_st(ik_st(t, "p1", 2), min(h[A == 1, c(n, olay)])), ik_st(t, "PD", 2), pr_ci(t, "PR"))
  }))
}))
setnames(ik_alt, names(ik_neden))
s5_eski <- tablo_listesi$TableS5
tablo_uret("ek_ikincil", "Secondary outcomes by household food affordability.",
           list(blok(ik_neden, "Main reason for unmet medical need, adults with a medical care need, 2025 (weighted %)"),
                blok(ik_ust, "Unmet need because of cost (standardized %)"),
                blok(ik_alt, "Specialist visits and dental expenditure (standardized %; n and events: all units)"),
                blok(ik_yan, "Household-respondent check (standardized %)")),
           notlar = c(sub("in each survey year", "in 2025", s5_eski$notlar[1], fixed = TRUE),
                      sub("Differences within chronic-illness strata (bold) are", "Differences within chronic-illness strata are", s5_eski$notlar[2], fixed = TRUE),
                      tablo_listesi$TableS10$notlar,
                      "Reasons: difference with linearization SE (household clusters; the two affordability groups are disjoint sets of households) and Wald 95% CI. Other rows: SE, standard deviation of 2000 household-level bootstrap replicates; 95% CI, percentile interval; p, two-sided Wald test with the bootstrap SE; no adjustment for multiplicity (secondary outcomes).",
                      if (ik_tamamlayici) "– Event count not shown so that a suppressed count cannot be derived from the total and the other stratum." else character(0)),
           yatay = TRUE)

s13_uzak <- tablo_listesi$TableS4$disp
lb_uz <- lca_bch[model == lca_ana]
if (nrow(lb_uz) != nrow(s13_uzak)) stop("ek_lca: uzak sonuç satırları eski tabloyla tutmuyor")
ev13 <- suppressWarnings(as.integer(gsub(",", "", s13_uzak[["Modal events"]], fixed = TRUE)))
tahmin13 <- s13_uzak[["Estimate (95% CI)"]]
for (i in which(!is.na(ev13) & tahmin13 != "")) tahmin13[i] <- kucuk_yaz(ev13[i], tahmin13[i])
pb13 <- if ("p_boot" %in% names(lb_uz)) lb_uz$p_boot else rep(NA_real_, nrow(lb_uz))
s13_yeni <- data.frame(Outcome = s13_uzak$Outcome, Adjustment = s13_uzak$Adjustment, Class = s13_uzak$Class, Measure = s13_uzak$Measure,
                       `Modal n` = s13_uzak[["Modal n"]], `Modal events` = s13_uzak[["Modal events"]], `Estimate (95% CI)` = tahmin13,
                       p = fifelse(is.na(pb13), "", p3(pb13)), check.names = FALSE)
s15_uzak_bloklar <- lapply(unique(s13_yeni$Outcome), function(o) {
  d <- s13_yeni[s13_yeni$Outcome == o, -1]
  blok(d, paste0("Distal outcomes by latent class: ", o), ara_yinele = TRUE)
})
s15_uyum <- tablo_listesi$TableS2$disp
s15_uyum[[1]] <- tekrar_bosalt(s15_uyum[[1]])
s15_madde <- tablo_listesi$TableS3$disp
s15_madde[[1]] <- tekrar_bosalt(s15_madde[[1]])
polca_uyum <- fread("Results/log/polca_capraz_kontrol.csv")$modal_uyum_yuzde[1]
polca_not <- paste0("An unweighted poLCA solution assigned ", f1(polca_uyum), "% of adults to the same modal class as the weighted StepMix model.")
tablo_uret("ek_lca", paste0("Latent class analysis: fit, item-response probabilities and distal outcomes (", lca_K, " classes)."),
           c(list(blok(s15_uyum, "Fit statistics"), blok(s15_madde, "Item-response probabilities and weighted class shares")), s15_uzak_bloklar),
           notlar = c(tablo_listesi$TableS2$notlar[1], "Joint affordability × meat indicator: the model used (affordability and meat, chicken or fish frequency combined in one item, plus fruit and vegetables); four separate indicators: comparison model with affordability and meat frequency as separate items.", sub(" Neighbouring solutions (K − 1 and K + 1 classes) are in Results/lca_madde_olasiliklari.csv and the workbook.", "", tablo_listesi$TableS3$notlar, fixed = TRUE), tablo_listesi$TableS4$notlar,
                      "Modal n and events: adults assigned to the class with the highest posterior probability; small-cell marks refer to modal events. Reference class: daily fruit and vegetables.",
                      "Distal-outcome bootstrap (500 replicates) stored only the percentile limits, so no SE is shown; p, two-sided bootstrap p (twice the smaller share of replicates on either side of the null value).", polca_not),
           yatay = TRUE)

s14_b <- eski_blok("TableS7")
yan_ad <- c(None = "No bias", "Additive false positives (0.02)" = "Additive bias (false positives 0.02)", "Multiplicative (×1.3)" = "Multiplicative bias (×1.3)")
yb <- s14_b$disp[["Response bias"]]
s14_b$disp[["Response bias"]] <- ifelse(yb %in% names(yan_ad), yan_ad[yb], yb)
if (nrow(sim_ozet) != nrow(s14_b$disp)) stop("ek_simulasyon: satır sayısı eski tabloyla tutmuyor")
s14_b$disp[["Coverage MCSE"]] <- sayi(sim_ozet$kapsama_mcse, 3)
s14_b$disp[["Rejection MCSE"]] <- sayi(sim_ozet$red_mcse, 3)
s14_b$disp <- s14_b$disp[, c(setdiff(names(s14_b$disp), c("Coverage MCSE", "Rejection rate", "Rejection MCSE", "Product-term rejection")), "Coverage MCSE", "Rejection rate", "Rejection MCSE", "Product-term rejection")]
s14_b$disp <- s14_b$disp[, c(1:match("Coverage", names(s14_b$disp)), match("Coverage MCSE", names(s14_b$disp)), setdiff(seq_along(s14_b$disp), c(1:match("Coverage", names(s14_b$disp)), match("Coverage MCSE", names(s14_b$disp)))))]
tablo_uret("ek_simulasyon", "Plasmode simulation of estimators of the additive interaction Δ.",
           list(s14_b), notlar = c(tablo_listesi$TableS7$notlar,
                                   "MCSE, Monte Carlo standard error. Decision rules differ between the simulation and the result tables: in the simulation a test rejects when |Δ/SE| > 1.96 with the model SE of the row (delta method or clustered sandwich), and bootstrap rows reject when the percentile 95% interval excludes 0; in the result tables p is a Wald test with the bootstrap SE, shown next to the percentile 95% CI, so the two can disagree near p = 0.05."),
           yatay = TRUE)

SUT_BG <- c("Indicator", "Activity limitation", "Türkiye, Eurostat 2025, %", "EU-27, Eurostat 2025, %", "n", "Survey estimate, %", "SE", "95% CI")
eu_gost <- c(meal = "Unable to afford a meal with meat, chicken or fish every second day (hlth_dm030)", medical = "Heavy financial burden of medical care (ilc_hch21)", medicines = "Heavy financial burden of medicines (ilc_hch21)")
eu_duz <- c("0" = "Not limited", "1" = "Limited, not severely", "2" = "Severely limited")
eu_sut <- function(v) if (v %in% names(eu_kars)) fifelse(is.na(eu_kars[[v]]), "–", f1(eu_kars[[v]])) else rep("–", nrow(eu_kars))
eu_b <- setNames(data.table(unname(eu_gost[as.character(eu_kars$gosterge)]), unname(eu_duz[as.character(eu_kars$duzey)]), eu_sut("eurostat_TR_2025"), eu_sut("eurostat_EU27_2025"),
                            nfmt(eu_kars$n), f1(eu_kars$yuzde), f2(eu_kars$se), aralik(eu_kars$alt, eu_kars$ust, 1)), SUT_BG)
eu_b[duplicated(Indicator), Indicator := ""]
tablo_uret("ek_baglam", "Eurostat indicators by level of activity limitation and survey estimates, Türkiye and EU-27, 2025.",
           list(blok(eu_b)),
           notlar = c("Eurostat values as published (tables hlth_dm030 and ilc_hch21, last update 20 October 2026, downloaded 13 December 2026; persons aged ≥16 years, both sexes); they are shown next to the survey estimates and are neither adjusted nor combined across tables. Survey estimates: 2025 microdata, persons aged ≥16 years with an individual questionnaire and a valid activity-limitation answer (FS030), weight FB030, linearization SE and logit 95% CI with household clusters; burden rows exclude persons in households without the expenditure, as in ilc_hch21. Activity limitation levels correspond to Eurostat's none, some and severe. The Eurostat burden indicators refer to persons aged ≥16 years in households with the expenditure, separately for medical care and for medicines; the burden outcome of this study is household-level, combines medical care and medicines and covers all households, including those without the expenditure. Eurostat values and survey estimates may differ because of weighting, imputation and the release used."),
           yatay = TRUE)

SUT_BS <- c("Analysis", "Measure", "Estimate", "95% CI, 1000 replicates", "95% CI, 2000 replicates", "95% CI, 4000 replicates", "SE, 4000 replicates")
bs_sec <- e6_tab[model %in% c("temel", "ihtiyac") & olcu_kisa %in% c("D0", "D1", "D2", "D1_D0", "D2_D0", "D2_D1")]
bs_b <- bs_sec[, setNames(data.table(c(temel = "Severity, base model", ihtiyac = "Severity, health-need model")[model], unname(sy_olcu_ad[olcu_kisa]), f1(tahmin),
                                     aralik(alt1000, ust1000, 1), aralik(alt2000, ust2000, 1), aralik(alt, ust, 1), f2(se)), SUT_BS)]
SUT_IC <- c("Measure", "Estimate", "SE, within-sample replicates", "95% CI, within-sample replicates", "p", "Holm p", "χ²", "df")
ic_b <- function(onek) setnames(sy_blok(e6_ic_tab, e6_ic_wald[analiz == paste0("E6_ic_", onek)], onek), SUT_IC)
SUT_BF <- c("Analysis", "Replicates", "Valid", "Not converged", "Empty model column", "Non-finite", "Iterations, median", "Iterations, max")
bf_ad <- c(E6_ana = "Severity, base and health-need models", E6_ic = paste0("Severity, replicates within the ", nfmt(nrow(e6)), " households"), D1_bilesen = "Sensitivity (1), burden components", D2_tam_kayit = "Sensitivity (2), every adult interviewed",
           D3_tek_kronik = "Sensitivity (3), one adult with chronic illness", D4_ortak_destek = "Sensitivity (4), common support", D5_harcama_var = "Sensitivity (5), households with expenditure",
           E1_bilesen_G = "Components by own activity limitation", E1_bilesen_W = "Components by functional difficulty (WG-SS)")
if (!all(e6_bas_tab$analiz %in% names(bf_ad))) stop("ek_bootstrap_eksik: adı olmayan bootstrap analizi: ", paste(setdiff(e6_bas_tab$analiz, names(bf_ad)), collapse = ", "))
bf_b <- e6_bas_tab[order(match(analiz, names(bf_ad))), setNames(data.table(unname(bf_ad[analiz]), nfmt(B_toplam), nfmt(B_toplam - basarisiz), nfmt(yakinsamadi), nfmt(bos_duzey), nfmt(sonlu_degil), as.character(iter_medyan), as.character(iter_maks)), SUT_BF)]
SUT_EK <- c("Item", "Level", "Missing", "Of", "%")
eks_ad <- c(egitim_max = "Highest education of adults", `uzman_hic (MODUL1_F_3)` = "No specialist visit in past 12 months (MODUL1_F_3)",
            `pratisyen_hic (MODUL1_F_2)` = "No general practitioner visit in past 12 months (MODUL1_F_2)", `dis_hekimi_hic (MODUL1_F_1)` = "No dentist visit in past 12 months (MODUL1_F_1)")
if (!any(grepl("marital status", ek2_kapi[3:6, sayim]))) stop("ek_bootstrap_eksik: medeni durum eksikliği kapı satırlarında yok")
eks <- eks[degisken != "reis_medeni"]
if (!all(eks[eksik > 0, degisken] %in% names(eks_ad))) stop("ek_bootstrap_eksik: İngilizce adı olmayan eksik kalem: ", paste(setdiff(eks[eksik > 0, degisken], names(eks_ad)), collapse = ", "))
ek_k <- rbind(eks[eksik > 0, .(Item = unname(eks_ad[degisken]), Level = fifelse(duzey == "hane", "Households", "Adults"), Missing = nfmt(eksik), Of = nfmt(n), Pct = f2(eksik_yuzde))],
              ek2_kapi[3:6, .(Item = sayim, Level = fifelse(grepl("^Adults", sayim), "Adults", "Households"), Missing = nfmt(bulunan), Of = nfmt(fifelse(grepl("^Adults", sayim), nrow(d25[FK070 >= 18]), nrow(hane_m))), Pct = f2(100 * bulunan / fifelse(grepl("^Adults", sayim), nrow(d25[FK070 >= 18]), nrow(hane_m))))])
setnames(ek_k, SUT_EK)
tablo_uret("ek_bootstrap_eksik", "Bootstrap stability, failed replicates and missing records.",
           list(blok(bs_b, "Stability of the severity estimates across the number of bootstrap replicates"),
                blok(ic_b("temel"), paste0("Uncertainty check, base model: replicates drawn within the ", nfmt(nrow(e6)), " households of the severity analysis")),
                blok(ic_b("ihtiyac"), paste0("Uncertainty check, health-need model: replicates drawn within the ", nfmt(nrow(e6)), " households of the severity analysis")),
                blok(bf_b, "Failed or non-converged replicates"), blok(ek_k, "Missing records")),
           notlar = c(paste0("Replicate weights: household-level Rao–Wu rescaled bootstrap on the ", nfmt(nrow(hane_m) + 1L), " households (seeds 20251025 and 20251027, as in the main analyses); the first 1000 and 2000 replicates are subsets of the 4000. A replicate counts as failed if the model did not converge, a column of the model matrix had a zero weighted total in the replicate (for example, an empty affordability × activity limitation cell) or a prediction was not finite; failed replicates are excluded from SE and percentile limits."),
                      paste0("Uncertainty check: ", nfmt(e6_bas_tab[analiz == "E6_ic", B_toplam]), " replicates drawn only among the ", nfmt(nrow(e6)), " households of the severity analysis (seed 20261213); SE, 95% CI and p in these blocks come from these replicates and are not combined with the main replicates. Holm p: three pairwise contrasts within each model; joint test: Wald χ² with the covariance of these replicates."),
                      "Missing records: items with any missing value in the analytic files, adults aged ≥18 years without an individual questionnaire and the households concerned, households whose chronic-illness status may be unknown (an adult without an individual questionnaire and no reported chronic illness among interviewed adults) and households with missing marital status of the reference person (used only in the covariate screening of Hypothesis 1)."),
           yatay = TRUE)

kesif_tanimlar <- data.table(
  Variable = c("B_hane", "Three-level modifier", "Member aged ≥65 years", "Age group", "Vulnerability markers", "Deprivation indicators", "Making ends meet with difficulty", "Housing cost overburden", "Activity limitation, persons aged ≥16 years",
               "Severity of activity limitation (household)", "Fruit or vegetables less than daily (component analysis)", "Own activity limitation (component analysis)", "Functional difficulty (component analysis)", "Joint occurrence (component analysis)"),
  `Source variables` = c("B of each interviewed adult", "n_kronik, n_gali", "hane_65plus", "FK070", "FK070, chronic illness, FS030", "HE110, HE100, HE080, HE010–HE030", "HE040", "Housing cost and disposable income", "FS030, FK070",
                         "FS030 of each adult with chronic illness", "MODUL1_F_8, MODUL1_F_9", "FS030", "wg_engellilik", "N, MODUL1_H_1, MODUL1_H_3"),
  Coding = c("1 if no interviewed adult eats both fruit and vegetables every day", "0 no adult with chronic illness or activity limitation; 1 adult with chronic illness and none with activity limitation; 2 adult with activity limitation",
             "1 if at least one member aged ≥65 years", "18–39, 40–64, ≥65 years", "Count of: aged ≥65 years, chronic illness, activity limitation (0–3)",
             "1 if unable to keep the home adequately warm (HE110 = 2), unable to face unexpected expenses (HE100 = 2), unable to afford a one-week annual holiday (HE080 = 2), or arrears in the past 12 months (any of HE010–HE030 = 1 or 2)",
             "1 if HE040 = 1 or 2 (with great difficulty or with difficulty)", "1 if housing costs are ≥40% of disposable income; unknown kept as a separate category", "1 if FS030 = 1 or 2",
             "Most severe level among adults with chronic illness: 0 not limited (FS030 = 3), 1 limited but not severely (FS030 = 2), 2 severely limited (FS030 = 1)", "1 if fruit or vegetables less than once a day (identical to B)",
             "1 if FS030 = 1 or 2 (identical to gali)", "1 if disability by the Washington Group Short Set as released in the data", "1 if N = 1 and the household outcome Y = 1"),
  Universe = c("Households with ≥1 interviewed adult", "Households", "Households", "Adults", "Adults", "Households (linked to adults for consumption outcomes)", "Households", "Households", "Persons aged ≥16 years with an individual questionnaire",
               "Households with ≥1 adult with chronic illness", "Adults with chronic illness", "Adults with chronic illness", "Adults with chronic illness", "Adults with chronic illness"),
  `Missing data rule` = c("Households without an interviewed adult excluded", "No missing", "No missing", "No missing", "No missing", "No missing", "No missing", "Unknown as category", "Persons without FS030 excluded",
                          "No missing", "No missing", "No missing", "No missing", "No missing"))
s1_ad <- c(A = "Household food affordability", C_hane = "Adult with chronic illness in the household", C_fert = "Adult's own chronic illness", Y_saglik_yuk = "Heavy medical or medicine burden",
           Y_tibbi_yuk = "Heavy medical care burden", Y_ilac_yuk = "Heavy medicine burden", Y_saglik_yuk_genis = "Heavy or some medical or medicine burden", Y_dis_yuk = "Heavy dental expenditure burden",
           `meyve_siklik, sebze_siklik` = "Fruit and vegetable consumption frequency", et_tavuk_balik_siklik = "Meat, chicken or fish consumption frequency",
           `meyve_gunluk_degil, sebze_gunluk_degil` = "Fruit or vegetables less than daily", et_haftada_az = "Meat, chicken or fish less than weekly", B = "Not eating fruit and vegetables both daily",
           ihtiyac_var = "Medical care need", odeme_tibbi = "Unmet medical need because of cost", odeme_dis = "Unmet dental need because of cost", odeme_herhangi = "Unmet medical or dental need because of cost",
           neden_grubu = "Main reason for unmet medical need", uzman_hic = "No specialist visit", karsilanamayan_tibbi_ihtiyac = "Unmet medical need (Eurostat definition)",
           gelir_dilim5 = "Equivalized income quintile", `egitim5 / egitim_max` = "Education (adult; highest among adults)", calisma7 = "Current activity status",
           `n_yetiskin, n_kronik, n_gali, n_calisan, n_gorusmesiz` = "Household counts of adults", `reis_yas, reis_cinsiyet` = "Age and sex of the reference person")
s1_b <- eski_blok("TableS8")
s1_b$disp <- s1_b$disp[s1_b$disp$Variable != "diyet_skor", , drop = FALSE]
if (anyNA(s1_ad[s1_b$disp$Variable])) stop("Table S1: İngilizce adı olmayan değişken: ", paste(setdiff(s1_b$disp$Variable, names(s1_ad)), collapse = ", "))
s1_b$disp <- data.frame(Description = unname(s1_ad[s1_b$disp$Variable]), `Code name` = s1_b$disp$Variable, s1_b$disp[, -1, drop = FALSE], check.names = FALSE)
kt <- data.frame(Description = kesif_tanimlar$Variable, `Code name` = c("B_hane", "M3", "E65", "yas3", "kir_E5", "g_isinma, g_beklenmedik, g_tatil, g_borc", "g_gecinme", "g_konut", "kisitli", "S", "N", "G", "W", "J"),
                 kesif_tanimlar[, -1], check.names = FALSE)
kt$Description[kt$Description == "B_hane"] <- "No interviewed adult eats fruit and vegetables both daily (household)"
kt$`Source variables` <- sub("hane_65plus", "FK070 (all household members)", kt$`Source variables`, fixed = TRUE)
names(kt) <- names(s1_b$disp)
tablo_uret("ek_tanimlar", "Definitions of analytic variables.", list(s1_b, blok(kt, "Variables of the exploratory analyses")),
           notlar = c("Item wording (ILCS 2025 data documentation, translated): HE090, whether the household is able to afford a meal with meat, chicken or fish (or vegetarian equivalent) every second day; MODUL1_F_8, how often the person eats fruit in a usual week, including canned or dried fruit and excluding juice; MODUL1_F_9, how often the person eats vegetables or salad, excluding potatoes, soup and vegetable juice; MODUL2_F_5, how often the person ate meat, chicken or fish in the past 12 months, with four response categories (every day; every week but not every day; less than once a week; never, vegetarian or vegan). Fruit and vegetable categories: twice a day or more, once a day, 4–6 times a week, 1–3 times a week, less than once a week, never; daily = twice a day or more or once a day (European Health Interview Survey indicator). The meat item has no category corresponding to every second day. Whether individual answers were given by proxy is not identified in the data.",
                      "Code names are those of the analysis code. Auxiliary names: f_kayit, adult with an individual questionnaire; gunluk_meyve and gunluk_sebze, fruit and vegetables at least once a day; hane_reisi, household reference person; kronik_bilinmeyen, chronic-illness status unknown; esdeger_gelir, equivalized disposable income."),
           yatay = TRUE)

r_pk <- c(survey = "Survey-weighted estimation", data.table = "Data management", splines = "Natural splines", car = "Model checks", logistf = "Firth logistic regression", poLCA = "Latent class cross-check",
          future = "Parallel bootstrap", furrr = "Parallel bootstrap", digest = "Cache keys", arrow = "Data storage", readxl = "Data import", jsonlite = "Number file", flextable = "Tables", officer = "Word documents", openxlsx = "Workbook")
py_v <- tryCatch(system2(py, c("-I", "-c", shQuote("import sys, importlib.metadata as m;print('python=' + sys.version.split()[0]);print(chr(10).join(p + '=' + m.version(p) for p in ['numpy','pandas','scipy','matplotlib','stepmix','scikit-learn','pyarrow','pillow','fonttools']))")), stdout = TRUE), error = function(e) character(0))
py_v <- setNames(sub("^[^=]*=", "", py_v), sub("=.*$", "", py_v))
py_amac <- c(python = "Latent class analysis and figures", numpy = "Numerical computing", pandas = "Data handling", scipy = "Statistics", matplotlib = "Figures", stepmix = "Latent class models (three-step BCH)",
             `scikit-learn` = "Required by StepMix", pyarrow = "Data storage", pillow = "Image files", fonttools = "Figure typeface preparation")
ek_yaz <- rbind(data.table(Software = "R", Version = as.character(getRversion()), Use = "Analyses"),
                data.table(Software = names(r_pk), Version = vapply(names(r_pk), function(x) as.character(packageVersion(x)), ""), Use = unname(r_pk)),
                data.table(Software = c("Python", names(py_amac)[-1]), Version = unname(py_v[names(py_amac)]), Use = unname(py_amac)))
ek_yaz[is.na(Version), Version := "–"]
tablo_uret("ek_yazilim", "Software and packages.", list(blok(ek_yaz)), notlar = "Seeds: 20251025, bootstrap replicate weights (2000 replicates); 20251026, replicates with NUTS-2 regions as pseudo-strata; 20251027, the additional 2000 replicates of the 4000-replicate intervals; simulation scenarios 20251101 + 1000 × scenario number (replicate seeds in the code); 20261213, replicates drawn within the households of the severity analysis (uncertainty check).")

ana_t <- uretilen_tablolar[!grepl("Supplementary", uretilen_tablolar)]
ek_t <- uretilen_tablolar[grepl("Supplementary", uretilen_tablolar)]
if (length(ana_t) != 4 || length(ek_t) > 18) stop("Tablo bütçesi tutmuyor: ana ", length(ana_t), ", ek ", length(ek_t))
dir.create("Results/log", showWarnings = FALSE, recursive = TRUE)
wd_kos <- function(ek) {
  out <- suppressWarnings(system2(py_word, c("-I", shQuote(normalizePath("Codes/word_dogal.py")), shQuote(normalizePath(uretilen_tablolar)), "--dil", "en-US", "--arayuz", "tr-TR", ek), stdout = TRUE, stderr = TRUE))
  list(cikti = out, kod = if (is.null(attr(out, "status"))) 0L else attr(out, "status"))
}
if (word_var) {
  wd1 <- wd_kos(character(0))
  wd2 <- wd_kos("--sadece-denetle")
  writeLines(c(wd1$cikti, "", "---- son denetim ----", wd2$cikti), "Results/log/word_dogal_tablolar.txt", useBytes = TRUE)
  unlink(file.path(unique(dirname(uretilen_tablolar)), "_gecici_yedek"), recursive = TRUE)
  tablo_word_hata <- sum(grepl("[HATA]", wd2$cikti, fixed = TRUE, useBytes = TRUE))
  cat("Tablolar:", length(ana_t), "ana,", length(ek_t), "ek; word_dogal HATA:", tablo_word_hata, "\n")
} else {
  cat("Tablolar:", length(ana_t), "ana,", length(ek_t), "ek; yalnız csv (Codes/word_dogal.py yok, docx adımı atlandı)\n")
}
writeLines(c(paste0("Dar dolgu (2 pt): ", if (length(genislik_dolgu)) paste(genislik_dolgu, collapse = ", ") else "yok"),
             paste0("Sığmayan: ", if (length(genislik_uyari)) paste(genislik_uyari, collapse = "; ") else "yok")),
           "Results/log/tablo_genislik.txt", useBytes = TRUE)
cat("Tablo genişliği: dar dolgu", length(genislik_dolgu), "; sığmayan", length(genislik_uyari), "\n")
if (length(genislik_uyari)) warning("Sığmayan tablo: ", paste(genislik_uyari, collapse = "; "))
if (word_var && (wd2$kod != 0 || tablo_word_hata > 0)) warning("word_dogal denetimi HATA bildirdi: Results/log/word_dogal_tablolar.txt")
saveWorkbook(tablo_wb, "Results/tablolar_tumu.xlsx", overwrite = TRUE)
system2(py, c("-I", "Codes/xlsx_simge.py", shQuote("Results/tablolar_tumu.xlsx")))

kk <- function(durum, kalem, eski_anahtar, cikti, yeni_ad) list(durum = durum, kalem = kalem, eski_anahtar = eski_anahtar, cikti = cikti, yeni_ad = yeni_ad)
yazim_kapsami <- list(
  not = "Kapsam kararı; tahmin değişmedi. Eski anahtarlar sayilar.json içinde aynen kalır; numaralar Codes/oge_sirasi.json'dan.",
  tablolar = as.list(unlist(oge$tablolar)), figurler = as.list(unlist(oge$figurler)),
  word_dogal_hata = if (word_var) tablo_word_hata else NA,
  kalemler = list(
    C1 = kk("kapsam_disi", "Yemeği karşılayamamanın 2023–2025 seyri: gelir, bölge, hane tipi, AB", c("agirlikli_yuzde.A_kisi_yil", "agirlikli_yuzde.A_hane_yil", "agirlikli_yuzde.A_kisi_2025_gelir"), "Results/kapsam_disi/baglam_he090_2023_2025.csv", ""),
    C2 = kk("kapsam_disi", "Karşılanmamış tıbbi ihtiyaç nedenleri 2023–2025", "ikincil", "Results/kapsam_disi/karsilanmamis_ihtiyac_nedenleri_2023_2025.csv", "ek_ikincil (yalnız 2025)"),
    C3 = kk("kapsam_disi", "Besin grupları arası karşılaştırma", "H2_gida_karsilastirma", "Results/kapsam_disi/H2_gida_gruplari_karsilastirma.csv", ""),
    C4 = kk("kapsam_disi", "Gizil sınıfların gelir ve bölgeye göre dağılımı, çok terimli model, dört göstergeli model", "LCA", c("Results/kapsam_disi/lca_sinif_paylari_gelir_bolge.csv", "Results/kapsam_disi/lca_multinomial.csv", "Results/kapsam_disi/lca_dort_gosterge_madde_olasiliklari.csv"), ""),
    C5 = kk("kapsam_disi", "Plandaki keşifsel analizin sıralı sürümü (A × diyet skoru)", "ikincil", "Results/kapsam_disi/eski_hipotez_diyet_skoru.csv", ""),
    C6 = kk("kapsam_disi", "Yönlendirme boşlukları, kalibrasyon ve gizil sınıf uyum figürleri", "dogrulama", "Results/model_protokolu.csv", ""),
    C7 = kk("yapilmadi", "Hane içi kadın-erkek karşılaştırması, A × cinsiyet, hane_ici figürü", "", "", ""),
    C8 = kk("yapilmadi", "E1'in et sürümü, gizil sınıf karşıtlıkları için yeni bootstrap", "", "", ""),
    C9 = kk("ek_malzeme", "Gizil sınıf ve simülasyon figürleri ana metinden çıktı", c("LCA", "simulasyon"), "", c("lca_profil", "simulasyon")),
    D1 = kk("daraltildi", "Bütün yetişkinlerde tüketim farkı (H2)", "H2", "", c("tablo_hipotezler", "diyet_kirilgan")),
    D2 = kk("daraltildi", "Gelir dilimi ve bölge içinde tüketim farkları", "H2", "", "ek_tuketim_gelir_bolge"),
    D3 = kk("daraltildi", "Sıralı modeller ve orantılı odds denetimi", "H2", "", "ek_tuketim_duyarlilik"),
    D4 = kk("daraltildi", "H1 düzeltme merdiveni, duyarlılık analizleri, model farkı ayrıştırması, örtüşme", c("H1_hane.modeller", "H1_yetiskin.modeller", "duyarlilik_H1", "ortusme"), "", c("ek_yuk_merdiven_duyarlilik", "merdiven")),
    D5 = kk("daraltildi", "Aktivite kısıtlılığı değiştiricisi", "H1_gali_kesifsel", "", "ek_E2"),
    D6 = kk("daraltildi", "Plandaki keşifsel analiz: A × B ve maliyet nedeniyle karşılanmamış tıbbi ihtiyaç", "ikincil", "", "ek_E1"),
    D7 = kk("daraltildi", "İkincil sonuçlar ve hane yanıtlayıcısı denetimi (yalnız 2025)", "ikincil", "", "ek_ikincil"),
    D8 = kk("daraltildi", "Gizil sınıf analizi", "LCA", "", c("ek_lca", "lca_profil")),
    D9 = kk("daraltildi", "Simülasyon", "simulasyon", "", c("ek_simulasyon", "simulasyon")),
    D10 = kk("daraltildi", "Betimsel özellikler (yetişkin ve hane)", "orneklem", "", "ek_ozellikler"),
    D11 = kk("daraltildi", "Yükün bileşenleri (tıbbi bakım, ilaç)", c("agirlikli_yuzde.Y_tibbi_yuk_hane", "agirlikli_yuzde.Y_ilac_yuk_hane", "duyarlilik_H1"), "", c("ek_E3", "gelir_yuk")),
    K1 = kk("ek2_yeniden_duzen", "Ana metin tabloları: örneklem ve kırılgan gruplar, hipotezler, kırılgan gruplarda tüketim, şiddet", c("H1_hane", "H1_yetiskin", "H2", "kesif"), "", c("tablo_ornek", "tablo_hipotezler", "tablo_tuketim_gruplar", "tablo_siddet")),
    K2 = kk("ek2_yeni", "E6: aktivite kısıtlılığının şiddeti", "kesif_ek2", "Results/kesif_E6_siddet.csv", c("tablo_siddet", "ek_siddet_duyarlilik", "siddet")),
    K3 = kk("ek2_yeni", "E1 bileşenleri ve birlikte görülme", "kesif_ek2", "Results/kesif_E1_bilesenler.csv", "ek_E1"),
    K4 = kk("ek2_yeni", "Eurostat karşılaştırması", "kesif_ek2", "Results/kesif_ek2_eurostat_karsilastirma.csv", c("ek_baglam", "kisitlilik_baglam")),
    K5 = kk("ek2_yeni", "Katsayı tabloları (H1, H2, E6)", "kesif_ek2", "Results/kesif_ek2_katsayilar.csv", "ek_katsayilar"),
    K6 = kk("ek2_yeni", "Bootstrap kararlılığı, başarısız tekrarlar, eksik kayıtlar", "kesif_ek2", "Results/kesif_E6_bootstrap_kayit.csv", "ek_bootstrap_eksik"),
    K7 = kk("ek2_yeniden_duzen", "Akış ve kronik hastalık örtüşmesi", "kesif_ek2", "R_Data ve Python Data/figur_verileri/kesif_ek2_akis.csv", "akis_ortusme")))
