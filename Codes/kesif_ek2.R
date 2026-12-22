ek2_bas <- Sys.time()
ek2_plan_sha <- "4d5829ea6522f8ae18e6327d8ae6ca7446b6deb4b785b91f5207f7fef8936866"
if (file.exists("Results/log/plan_eki2_zaman_kaniti.txt")) {
  ek2_plan_ham <- readBin("analysis_plan.md", "raw", file.size("analysis_plan.md"))
  if (digest::digest(ek2_plan_ham[seq_len(min(length(ek2_plan_ham), 66618L))], algo = "sha256", serialize = FALSE) != ek2_plan_sha)
    stop("analysis_plan.md, ilk 66618 baytı plan eki 2'nin zaman kanıtındaki SHA-256 ile aynı değil; Results/log/plan_eki2_zaman_kaniti.txt güncellenmeden koşu sürmez.")
}
ek2_fv <- file.path(ddir, "figur_verileri")
dir.create("Results/eurostat", showWarnings = FALSE)
ek2_q <- function(x, a) as.numeric(quantile(x, a, na.rm = TRUE, names = FALSE))
ek2_durum_ad <- c(`1` = "yakinsamadi", `2` = "bos_duzey", `4` = "sonlu_degil")

ek2_boot <- function(anahtar, mlist, w, idx, fonk, Mp = list(M_parca, M_parca_ek), fac = fac_hane, maxit = 30L) {
  b0l <- lapply(mlist, function(m) {
    b <- irls(m$X, m$y, w, setNames(numeric(ncol(m$X)), colnames(m$X)))
    if (attr(b, "iter") >= 30L) stop("Tam örneklem modeli yakınsamadı: ", anahtar)
    setNames(as.numeric(b), colnames(m$X))
  })
  musl0 <- setNames(lapply(names(mlist), function(k) senaryo_mu(mlist[[k]], b0l[[k]])$mus), names(mlist))
  nokta <- fonk(musl0, w)
  oz <- digest::digest(list(lapply(mlist, function(m) list(colnames(m$X), nrow(m$X), sum(m$y), names(m$Xd), deparse(m$formul))), round(sum(w), 3), deparse(body(fonk)),
                            vapply(Mp, function(x) attr(x, "ozet"), ""), sum(as.numeric(idx)), round(sum(fac), 6), signif(nokta, 9), maxit))
  f <- file.path(obdir, paste0("boot_ek2_", anahtar, ".rds"))
  if (file.exists(f)) {
    o <- readRDS(f)
    if (identical(o$ozet, oz)) return(o)
    if (Sys.getenv("EK2_ONBELLEK_YENILE") != "1") stop("ek2 önbellek özeti değişti: ", anahtar, ". Tanım, veri ya da çarpanlar değişmiş olabilir; bilerek yeniden hesaplamak için EK2_ONBELLEK_YENILE=1 ile çalıştırın (eski dosya zaman damgalı adla saklanır).")
    eski_ad <- sub("[.]rds$", paste0("_", format(file.mtime(f), "%Y%m%d_%H%M%S"), ".rds"), f)
    if (!file.rename(f, eski_ad)) stop("Eski önbellek saklanamadı: ", f)
    olay_f <- "Results/log/ek2_onbellek_olaylari.csv"
    fwrite(data.table(zaman = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), anahtar = anahtar, eski_dosya = basename(eski_ad)), olay_f, append = file.exists(olay_f))
  }
  parca <- do.call(c, lapply(Mp, unclass))
  t0 <- Sys.time()
  res <- future_map(parca, function(Mc) {
    out <- vector("list", ncol(Mc))
    for (j in seq_len(ncol(Mc))) {
      wb <- w * fac[idx] * Mc[idx, j]
      durum <- 0L
      itm <- 0L
      musl <- vector("list", length(mlist))
      names(musl) <- names(mlist)
      for (k in names(mlist)) {
        m <- mlist[[k]]
        if (any(colSums(abs(m$X) * wb) <= 0)) durum <- bitwOr(durum, 2L)
        b <- irls(m$X, m$y, wb, b0l[[k]], tol = 1e-8, maxit = maxit)
        it <- attr(b, "iter")
        itm <- max(itm, it)
        if (it >= maxit) durum <- bitwOr(durum, 1L)
        if (any(!is.finite(b))) durum <- bitwOr(durum, 4L)
        musl[[k]] <- senaryo_mu(m, as.numeric(b))$mus
      }
      o <- fonk(musl, wb)
      if (any(!is.finite(o))) durum <- bitwOr(durum, 4L)
      out[[j]] <- c(o, iter_max = itm, durum = durum)
    }
    do.call(rbind, out)
  }, .options = furrr_options(seed = NULL, packages = "data.table"))
  B <- do.call(rbind, res)
  o <- list(nokta = nokta, B = B[, names(nokta), drop = FALSE], iter = B[, "iter_max"], durum = as.integer(B[, "durum"]), gecerli = B[, "durum"] == 0,
            n = nrow(mlist[[1]]$X), npar = vapply(mlist, function(m) ncol(m$X), 1L), sure_sn = as.numeric(difftime(Sys.time(), t0, units = "secs")), ozet = oz)
  saveRDS(o, f)
  o
}

ek2_ozet <- function(k, secim = names(k$nokta), analiz = "", tekrar = "ana") {
  B <- k$B[k$gecerli, secim, drop = FALSE]
  Bh <- k$B[, secim, drop = FALSE]
  ilk <- function(nn) {
    gi <- which(k$gecerli)
    gi[gi <= nn]
  }
  se <- apply(B, 2, sd)
  tah <- unname(k$nokta[secim])
  data.table(analiz = analiz, tekrar = tekrar, olcu = secim, tahmin = tah, se = unname(se), alt = apply(B, 2, ek2_q, a = 0.025), ust = apply(B, 2, ek2_q, a = 0.975),
             p = ifelse(grepl("^(PR|p[01]?_|q_)", sub("^[^.]*[.]", "", secim)), NA_real_, 2 * pnorm(-abs(tah / unname(se)))), B_toplam = nrow(k$B), B_gecerli = nrow(B),
             se1000 = apply(Bh[ilk(1000), , drop = FALSE], 2, sd), alt1000 = apply(Bh[ilk(1000), , drop = FALSE], 2, ek2_q, a = 0.025), ust1000 = apply(Bh[ilk(1000), , drop = FALSE], 2, ek2_q, a = 0.975),
             se2000 = apply(Bh[ilk(2000), , drop = FALSE], 2, sd), alt2000 = apply(Bh[ilk(2000), , drop = FALSE], 2, ek2_q, a = 0.025), ust2000 = apply(Bh[ilk(2000), , drop = FALSE], 2, ek2_q, a = 0.975),
             n = k$n)
}
ek2_wald <- function(k, kars, analiz = "", tekrar = "ana") {
  d <- k$nokta[kars]
  V <- cov(k$B[k$gecerli, kars, drop = FALSE])
  W <- drop(t(d) %*% solve(V, d))
  data.table(analiz = analiz, tekrar = tekrar, test = paste(kars, collapse = " = "), chi2 = W, df = length(kars), p = pchisq(W, length(kars), lower.tail = FALSE), B_gecerli = sum(k$gecerli))
}
ek2_basarisiz <- function(k, analiz, tekrar = "ana") {
  d <- k$durum
  data.table(analiz = analiz, tekrar = tekrar, B_toplam = length(d), basarisiz = sum(d != 0), yakinsamadi = sum(bitwAnd(d, 1L) > 0), bos_duzey = sum(bitwAnd(d, 2L) > 0),
             sonlu_degil = sum(bitwAnd(d, 4L) > 0), iter_medyan = median(k$iter), iter_maks = max(k$iter), sure_sn = round(k$sure_sn, 1))
}
ek2_holm <- function(tb, kars) {
  tb[olcu %in% kars, p_holm := p.adjust(p, "holm")]
  tb
}

ek2_kapi <- data.table(
  sayim = c("Households with >=1 adult reporting chronic illness", "Adults with chronic illness in those households", "Adults (18+) without individual record",
            "Households with >=1 adult without individual record", "Households with chronic-illness status possibly unknown", "Households with missing marital status of the reference person"),
  beklenen = c(16362L, 24315L, 103L, 89L, 30L, 13L),
  bulunan = c(hane_m[C_hane == 1, .N], yetiskin_2025[C_fert == 1, .N], d25[FK070 >= 18 & f_kayit == 0, .N], d25[FK070 >= 18 & f_kayit == 0, uniqueN(hane_kimlik)],
              hane_m[kronik_bilinmeyen == 1, .N], hane_m[is.na(reis_medeni), .N]))
ek2_kapi[, durum := fifelse(beklenen == bulunan, "TAMAM", "FARKLI")]
fwrite(ek2_kapi, "Results/log/ek2_kapi_sayimlar.csv")
if (any(ek2_kapi$durum != "TAMAM")) stop("Ek 2 kapı sayımı tutmadı: ", paste(ek2_kapi[durum != "TAMAM", sayim], collapse = "; "))
print(ek2_kapi)
ek2_akis <- data.table(adim = c("analitik_hane", "kronik_hane", "kronik_hane_A0", "kronik_hane_A1", "kronik_disi_hane", "analitik_yetiskin", "kronik_yetiskin", "kronik_yetiskin_A0",
                                "kronik_yetiskin_A1", "kronik_disi_yetiskin", "kronik_bilinmeyen_hane"),
                       n = c(nrow(hane_m), hane_m[C_hane == 1, .N], hane_m[C_hane == 1 & A == 0, .N], hane_m[C_hane == 1 & A == 1, .N], hane_m[C_hane == 0, .N],
                             nrow(yetiskin_2025), yetiskin_2025[C_fert == 1, .N], yetiskin_2025[C_fert == 1 & A == 0, .N], yetiskin_2025[C_fert == 1 & A == 1, .N],
                             yetiskin_2025[C_fert == 0, .N], hane_m[kronik_bilinmeyen == 1, .N]))
stopifnot(yetiskin_2025[C_fert == 1, all(hane_kimlik %in% hane_m[C_hane == 1, hane_kimlik])])
fwrite(ek2_akis, file.path(ek2_fv, "kesif_ek2_akis.csv"))

e6_kisi <- yetiskin_2025[C_fert == 1, .(hane_kimlik, s = 3L - as.integer(FS030))]
stopifnot(all(e6_kisi$s %in% 0:2))
e6_S <- e6_kisi[, .(S = max(s), n_kronik_kisi = .N), by = hane_kimlik]
e6 <- merge(hane_m[C_hane == 1], e6_S, by = "hane_kimlik")
stopifnot(nrow(e6) == hane_m[C_hane == 1, .N], all(e6$n_kronik == e6$n_kronik_kisi))
setorder(e6, hane_kimlik)
e6[, `:=`(f_S = factor(S, levels = 0:2), f_nkron = factor(pmin(n_kronik, 3L)))]
for (v in c("f_gelir", "f_nyet", "f_cocuk", "f_yasli", "f_rcins", "f_egmax", "f_bolge", "f_nengel", "f_nkotu")) set(e6, j = v, value = droplevels(e6[[v]]))
e6_kov <- "reis_yas + f_rcins + f_egmax + f_gelir + f_bolge + f_nyet + f_cocuk + f_yasli + f_nkron"
e6_kov_ihtiyac <- paste(e6_kov, "+ f_nengel + f_nkotu")
e6_sen <- list()
for (a in 0:1) for (s in 0:2) e6_sen[[paste0("a", a, "s", s)]] <- list(A = a, f_S = factor(s, levels = 0:2))
e6_ad <- c("p0_S0", "p1_S0", "p0_S1", "p1_S1", "p0_S2", "p1_S2", "D0", "D1", "D2", "PR0", "PR1", "PR2", "D1_D0", "D2_D0", "D2_D1")
e6_olc <- function(musl, w) {
  o <- numeric(0)
  for (mk in names(musl)) {
    p <- vapply(musl[[mk]], function(mu) sum(w * mu) / sum(w), 0)
    q <- function(a, s) 100 * p[[paste0("a", a, "s", s)]]
    D <- c(q(1, 0) - q(0, 0), q(1, 1) - q(0, 1), q(1, 2) - q(0, 2))
    v <- c(q(0, 0), q(1, 0), q(0, 1), q(1, 1), q(0, 2), q(1, 2), D, q(1, 0) / q(0, 0), q(1, 1) / q(0, 1), q(1, 2) / q(0, 2), D[2] - D[1], D[3] - D[1], D[3] - D[2])
    o <- c(o, setNames(v, paste0(mk, ".", c("p0_S0", "p1_S0", "p0_S1", "p1_S1", "p0_S2", "p1_S2", "D0", "D1", "D2", "PR0", "PR1", "PR2", "D1_D0", "D2_D0", "D2_D1"))))
  }
  if (length(musl) == 2L) {
    nm <- names(musl)
    for (x in c("D0", "D1", "D2", "D1_D0", "D2_D0", "D2_D1")) o[[paste0("fark.", x)]] <- o[[paste0(nm[1], ".", x)]] - o[[paste0(nm[2], ".", x)]]
  }
  o
}
e6_mm <- function(dat, y, kov) mm_kur(as.formula(paste(y, "~ A * f_S +", kov)), dat, e6_sen)
e6_idx <- function(dat) match(dat$hane_kimlik, hane_id)
e6_hucre <- function(dat, y = "Y_saglik_yuk", analiz = "E6") dat[, .(n = .N, olay = sum(get(y)), ham = 100 * sum(get(y) * HB040) / sum(HB040)), keyby = .(A, S)][, `:=`(analiz = analiz, sonuc = y)][]

e6_ana <- ek2_boot("E6_ana", list(temel = e6_mm(e6, "Y_saglik_yuk", e6_kov), ihtiyac = e6_mm(e6, "Y_saglik_yuk", e6_kov_ihtiyac)), e6$HB040, e6_idx(e6), e6_olc)
e6_tab <- ek2_ozet(e6_ana, analiz = "E6_ana")
e6_tab[, `:=`(model = sub("\\..*$", "", olcu), olcu_kisa = sub("^[^.]*\\.", "", olcu))]
for (mk in c("temel", "ihtiyac")) e6_tab <- ek2_holm(e6_tab, paste0(mk, ".", c("D1_D0", "D2_D0", "D2_D1")))
e6_wald <- rbind(ek2_wald(e6_ana, c("temel.D1_D0", "temel.D2_D0"), "E6_ana_temel"), ek2_wald(e6_ana, c("ihtiyac.D1_D0", "ihtiyac.D2_D0"), "E6_ana_ihtiyac"))
e6_hc <- e6_hucre(e6)
e6_bas <- list(ek2_basarisiz(e6_ana, "E6_ana"))

set.seed(20261213)
e6_nic <- nrow(e6)
e6_M_ic <- matrix(0L, e6_nic, 4000L)
for (b in seq_len(4000L)) e6_M_ic[, b] <- tabulate(sample.int(e6_nic, e6_nic - 1L, replace = TRUE), e6_nic)
e6_Mp_ic <- lapply(split(seq_len(4000L), cut(seq_len(4000L), 32, labels = FALSE)), function(cc) e6_M_ic[, cc, drop = FALSE])
attr(e6_Mp_ic, "ozet") <- digest::digest(e6_Mp_ic)
rm(e6_M_ic)
e6_ic <- ek2_boot("E6_ic", list(temel = e6_mm(e6, "Y_saglik_yuk", e6_kov), ihtiyac = e6_mm(e6, "Y_saglik_yuk", e6_kov_ihtiyac)), e6$HB040, seq_len(e6_nic), e6_olc,
                  Mp = list(e6_Mp_ic), fac = rep(e6_nic / (e6_nic - 1), e6_nic))
e6_ic_tab <- ek2_ozet(e6_ic, analiz = "E6_ic", tekrar = "alt_orneklem_ici")
e6_ic_tab[, `:=`(model = sub("\\..*$", "", olcu), olcu_kisa = sub("^[^.]*\\.", "", olcu))]
for (mk in c("temel", "ihtiyac")) e6_ic_tab <- ek2_holm(e6_ic_tab, paste0(mk, ".", c("D1_D0", "D2_D0", "D2_D1")))
e6_ic_wald <- rbind(ek2_wald(e6_ic, c("temel.D1_D0", "temel.D2_D0"), "E6_ic_temel", "alt_orneklem_ici"), ek2_wald(e6_ic, c("ihtiyac.D1_D0", "ihtiyac.D2_D0"), "E6_ic_ihtiyac", "alt_orneklem_ici"))
e6_bas[[length(e6_bas) + 1]] <- ek2_basarisiz(e6_ic, "E6_ic", "alt_orneklem_ici")

e6_duy <- list()
e6_duy_wald <- list()
e6_duy_hucre <- list()
e6_bil <- ek2_boot("E6_bilesen", list(ilac = e6_mm(e6, "Y_ilac_yuk", e6_kov), tibbi = e6_mm(e6, "Y_tibbi_yuk", e6_kov)), e6$HB040, e6_idx(e6), e6_olc)
e6_duy$bilesen <- ek2_ozet(e6_bil, analiz = "D1_bilesen")
e6_duy_wald$bilesen <- rbind(ek2_wald(e6_bil, c("ilac.D1_D0", "ilac.D2_D0"), "D1_bilesen_ilac"), ek2_wald(e6_bil, c("tibbi.D1_D0", "tibbi.D2_D0"), "D1_bilesen_tibbi"),
                             ek2_wald(e6_bil, c("fark.D1_D0", "fark.D2_D0"), "D1_bilesen_fark"))
e6_duy_hucre$ilac <- e6_hucre(e6, "Y_ilac_yuk", "D1_bilesen")
e6_duy_hucre$tibbi <- e6_hucre(e6, "Y_tibbi_yuk", "D1_bilesen")
e6_bas[[length(e6_bas) + 1]] <- ek2_basarisiz(e6_bil, "D1_bilesen")

e6_alt <- list(
  D2_tam_kayit = list(dat = e6[n_gorusmesiz == 0], kov = e6_kov, beklenen = 16303L),
  D3_tek_kronik = list(dat = e6[n_kronik == 1], kov = sub(" \\+ f_nkron", "", e6_kov), beklenen = 9478L),
  D5_harcama_var = list(dat = e6[!(MODUL1_H_1 == 4 & MODUL1_H_3 == 4)], kov = e6_kov, beklenen = NA_integer_))
e6_od <- e6[, .(n = .N), keyby = .(gelir_dilim5, HB030, A, S)]
e6_od_tam <- CJ(gelir_dilim5 = sort(unique(e6$gelir_dilim5)), HB030 = sort(unique(e6$HB030)), A = 0:1, S = 0:2)
e6_od <- merge(e6_od_tam, e6_od, by = c("gelir_dilim5", "HB030", "A", "S"), all.x = TRUE)
e6_od[is.na(n), n := 0L]
e6_od_tabaka <- e6_od[, .(en_kucuk = min(n), bos = sum(n == 0), kucuk20 = sum(n < 20)), keyby = .(gelir_dilim5, HB030)]
e6_od_cik <- e6_od_tabaka[bos > 0, .(gelir_dilim5, HB030)]
e6_od_dat <- e6[!e6_od_cik, on = c("gelir_dilim5", "HB030")]
e6_od_ozet <- data.table(tabaka = nrow(e6_od_tabaka), tabaka_hucre_bos = e6_od_tabaka[bos > 0, .N], tabaka_hucre_20_alti = e6_od_tabaka[kucuk20 > 0, .N],
                         hane_cikan = nrow(e6) - nrow(e6_od_dat), agirlikli_pay_cikan = 100 * (1 - sum(e6_od_dat$HB040) / sum(e6$HB040)))
fwrite(e6_od_tabaka, file.path(ek2_fv, "kesif_E6_ortak_destek_tabaka.csv"))
e6_alt$D4_ortak_destek <- list(dat = e6_od_dat, kov = e6_kov, beklenen = NA_integer_)
for (ad in names(e6_alt)) {
  x <- e6_alt[[ad]]
  dat <- copy(x$dat)
  for (v in c("f_gelir", "f_nyet", "f_cocuk", "f_yasli", "f_rcins", "f_egmax", "f_bolge", "f_nkron")) set(dat, j = v, value = droplevels(dat[[v]]))
  if (!is.na(x$beklenen) && nrow(dat) != x$beklenen) cat("UYARI E6 duyarlılık", ad, ": beklenen", x$beklenen, "bulunan", nrow(dat), "\n")
  k <- ek2_boot(paste0("E6_", ad), list(temel = e6_mm(dat, "Y_saglik_yuk", x$kov)), dat$HB040, e6_idx(dat), e6_olc)
  e6_duy[[ad]] <- ek2_ozet(k, analiz = ad)
  e6_duy_wald[[ad]] <- ek2_wald(k, c("temel.D1_D0", "temel.D2_D0"), ad)
  e6_duy_hucre[[ad]] <- e6_hucre(dat, "Y_saglik_yuk", ad)
  e6_bas[[length(e6_bas) + 1]] <- ek2_basarisiz(k, ad)
}
e6_duy_tab <- rbindlist(e6_duy)
e6_duy_tab[, `:=`(model = sub("\\..*$", "", olcu), olcu_kisa = sub("^[^.]*\\.", "", olcu))]
for (ad in unique(e6_duy_tab$analiz)) for (mk in setdiff(unique(e6_duy_tab[analiz == ad, model]), "fark")) {
  ii <- e6_duy_tab$analiz == ad & e6_duy_tab$olcu %in% paste0(mk, ".", c("D1_D0", "D2_D0", "D2_D1"))
  e6_duy_tab[ii, p_holm := p.adjust(p, "holm")]
}
e6_duy_wald_tab <- rbindlist(e6_duy_wald)
e6_hucre_tum <- rbindlist(c(list(e6_hc), e6_duy_hucre), fill = TRUE)
e6_bas_tab <- rbindlist(e6_bas)

od_isaret <- with(e6_duy_tab[analiz == "D4_ortak_destek"], sign(tahmin[olcu == "temel.D1_D0"]) == sign(e6_tab[olcu == "temel.D1_D0", tahmin]) &&
                                                              sign(tahmin[olcu == "temel.D2_D0"]) == sign(e6_tab[olcu == "temel.D2_D0", tahmin]))
e6_karar <- data.table(ortak_test_p = e6_wald[analiz == "E6_ana_temel", p], ortak_destek_isaret_ayni = od_isaret,
                       ana_metin = e6_wald[analiz == "E6_ana_temel", p] < 0.05 && od_isaret)
e6_karar[, karar := fifelse(ana_metin, "E6 ana metne girer (iki model yan yana)", "E6 ek malzemeye iner")]
print(e6_karar)

e6_cikti <- rbind(e6_tab, fill = TRUE)
e6_cikti[, etiket := "exploratory (addendum 2)"]
fwrite(e6_cikti, "Results/kesif_E6_siddet.csv")
fwrite(e6_wald, "Results/kesif_E6_ortak_test.csv")
fwrite(e6_ic_wald, "Results/kesif_E6_alt_orneklem_ici_ortak_test.csv")
e6_ph <- e6_tab[olcu_kisa %in% c("D1_D0", "D2_D0", "D2_D1"), .(model, olcu = olcu_kisa, tahmin, se, alt, ust, p, p_holm, B_gecerli, n)]
fwrite(e6_ph, "Results/kesif_E6_posthoc.csv")
fwrite(rbind(e6_duy_tab, fill = TRUE), "Results/kesif_E6_duyarlilik.csv")
fwrite(e6_duy_wald_tab, "Results/kesif_E6_duyarlilik_ortak_test.csv")
fwrite(e6_ic_tab, "Results/kesif_E6_alt_orneklem_ici_bootstrap.csv")
fwrite(e6_bas_tab, "Results/kesif_E6_bootstrap_kayit.csv")
fwrite(cbind(e6_od_ozet, etiket = "exploratory (addendum 2)"), "Results/kesif_E6_ortak_destek.csv")
fwrite(e6_karar, "Results/log/kesif_E6_karar.csv")
e6_hucre_cikti <- kucuk_maskele(e6_hucre_tum, c("n", "olay"), "ham", grup = c("analiz", "sonuc", "A"))
fwrite(e6_hucre_cikti, "Results/kesif_E6_hucre_sayilari.csv")
fwrite(e6_hucre_tum, file.path(ek2_fv, "kesif_E6_hucre.csv"))
fwrite(e6_tab[model %in% c("temel", "ihtiyac")], file.path(ek2_fv, "kesif_E6.csv"))

e1n <- yetiskin_2025[C_fert == 1]
e1n[, `:=`(N = as.integer(meyve_gunluk_degil == 1 | sebze_gunluk_degil == 1), G = gali, W = wg_engellilik)]
stopifnot(identical(e1n$N, e1n$B), !anyNA(e1n$W), !anyNA(e1n$G))
e1n[, J := N * Y_saglik_yuk]
setorder(e1n, hane_kimlik, fert_kimlik)
for (v in c("f_cins", "f_egit", "f_gelir", "f_bolge", "f_hb", "f_cocuk")) set(e1n, j = v, value = droplevels(e1n[[v]]))
e1n_kov <- paste(yas_terim[["df4"]], "+", h2_cekirdek)
e1n_olc <- function(musl, w) {
  pr <- function(mu) sum(w * mu) / sum(w)
  o <- numeric(0)
  for (mk in names(musl)) {
    p <- 100 * vapply(musl[[mk]], pr, 0)
    D0 <- p[["g0a1"]] - p[["g0a0"]]
    D1 <- p[["g1a1"]] - p[["g1a0"]]
    o <- c(o, setNames(c(p[["g0a0"]], p[["g0a1"]], p[["g1a0"]], p[["g1a1"]], D0, D1, D1 - D0, p[["g0a1"]] / p[["g0a0"]], p[["g1a1"]] / p[["g1a0"]]),
                       paste0(mk, ".", c("p_G0A0", "p_G0A1", "p_G1A0", "p_G1A1", "D_G0", "D_G1", "Delta", "PR_G0", "PR_G1"))))
  }
  if (all(c("N", "Y", "J") %in% names(musl))) {
    sc <- names(musl$J)
    q <- 100 * vapply(sc, function(s) pr(musl$N[[s]] * musl$Y[[s]]), 0)
    r <- 100 * vapply(sc, function(s) pr(musl$J[[s]]), 0) - q
    o <- c(o, setNames(c(q, r, (q[["g1a1"]] - q[["g1a0"]]) - (q[["g0a1"]] - q[["g0a0"]]), (r[["g1a1"]] - r[["g1a0"]]) - (r[["g0a1"]] - r[["g0a0"]])),
                       c(paste0("bag.q_", sc), paste0("bag.r_", sc), "bag.Delta_q", "bag.Delta_r")))
  }
  o
}
e1n_calis <- function(gv, anahtar) {
  dat <- copy(e1n)
  dat[, Gm := get(gv)]
  sen <- list()
  for (g in 0:1) for (a in 0:1) sen[[paste0("g", g, "a", a)]] <- list(A = a, Gm = g)
  mm <- function(y) mm_kur(as.formula(paste(y, "~ A * Gm +", e1n_kov)), dat, sen)
  k <- ek2_boot(anahtar, list(N = mm("N"), Y = mm("Y_saglik_yuk"), J = mm("J")), dat$FB030, match(dat$hane_kimlik, hane_id), e1n_olc)
  tb <- ek2_ozet(k, analiz = anahtar)
  tb[, `:=`(sonuc = sub("\\..*$", "", olcu), olcu_kisa = sub("^[^.]*\\.", "", olcu), degistirici = gv)]
  tb[olcu %in% c("N.Delta", "Y.Delta"), p_holm := p.adjust(p, "holm")]
  hc <- rbindlist(lapply(c("N", "Y_saglik_yuk", "J"), function(y) dat[, .(n = .N, olay = sum(get(y)), ham = 100 * sum(get(y) * FB030) / sum(FB030)), keyby = .(G = Gm, A)][, `:=`(analiz = anahtar, sonuc = y, degistirici = gv)]))
  list(k = k, tab = tb, hucre = hc)
}
e1n_G <- e1n_calis("G", "E1_bilesen_G")
e1n_W <- e1n_calis("W", "E1_bilesen_W")
e1n_tab <- rbind(e1n_G$tab, e1n_W$tab)
e1n_hucre <- rbind(e1n_G$hucre, e1n_W$hucre)
e6_bas_tab <- rbind(e6_bas_tab, ek2_basarisiz(e1n_G$k, "E1_bilesen_G"), ek2_basarisiz(e1n_W$k, "E1_bilesen_W"))
fwrite(e6_bas_tab, "Results/kesif_E6_bootstrap_kayit.csv")
fwrite(cbind(e1n_tab, etiket = "exploratory (addendum 2)"), "Results/kesif_E1_bilesenler.csv")
fwrite(kucuk_maskele(e1n_hucre, c("n", "olay"), "ham", grup = c("analiz", "sonuc", "G")), "Results/kesif_E1_bilesenler_hucre.csv")
fwrite(e1n_hucre, file.path(ek2_fv, "kesif_E1_bilesenler_hucre.csv"))
fwrite(e1n_tab, file.path(ek2_fv, "kesif_E1_bilesenler.csv"))

med_kullanim <- data.table(asama = c("H1 covariate screening (candidate FB100_reis -> f_rmedeni)", "H1 final model (selected candidates)", "Other models"),
                           kullanildi = c(TRUE, "FB100_reis" %in% h1_secilen, FALSE),
                           not = c("Change-in-estimate screening of six candidates (Results/kovaryat_secimi_H1_hane.csv)", paste("Selected:", if (length(h1_secilen)) paste(h1_secilen, collapse = ", ") else "none"),
                                   "No main, sensitivity or exploratory model uses the reference person's marital status"))
hm13 <- hane_m[!is.na(reis_medeni)]
des13 <- svydesign(ids = ~1, weights = ~HB040, data = hm13)
g13_0 <- gc_hizli(as.formula(paste("Y_saglik_yuk ~", h1_temel)), hm13, "HB040", sen_AC("C_hane"), olcu_AC, katsayi = "A:C_hane", kume = seq_len(nrow(hm13)))
aday13 <- rbindlist(lapply(names(h1_aday), function(a) {
  fa <- as.formula(paste("Y_saglik_yuk ~", h1_temel, "+", h1_aday[[a]]))
  g1 <- gc_hizli(fa, hm13, "HB040", sen_AC("C_hane"), olcu_AC, katsayi = "A:C_hane", kume = seq_len(nrow(hm13)))
  sg <- svyglm(fa, des13, family = quasibinomial())
  data.table(aday = a, Delta_once = g13_0$r$olc[["Delta"]], Delta_sonra = g1$r$olc[["Delta"]], PR_once = g13_0$r$olc[["PR_A"]], PR_sonra = g1$r$olc[["PR_A"]],
             se_once = g13_0$s$se[["Delta"]], se_sonra = g1$s$se[["Delta"]], wald_p = wald_p(sg, h1_aday[[a]]))
}))
aday13[, `:=`(Delta_degisim = Delta_sonra - Delta_once, PR_goreli_degisim = 100 * (PR_sonra - PR_once) / PR_once, se_degisim_yuzde = 100 * (se_sonra - se_once) / se_once)]
aday13[, karar := fcase(abs(Delta_degisim) >= 0.25 | abs(PR_goreli_degisim) >= 10, "Girer (tahmin degisimi)", wald_p < 0.05 & se_degisim_yuzde < -5, "Girer (kesinlik)", default = "Girmez")]
aday13 <- merge(aday13, aday_h1[, .(aday, karar_tum = karar, Delta_degisim_tum = Delta_degisim, wald_p_tum = wald_p)], by = "aday")
aday13[, `:=`(n = nrow(hm13), karar_ayni = karar == karar_tum)]
fwrite(aday13, "Results/kesif_ek2_medeni_durum_aday_taramasi.csv")
fwrite(med_kullanim, "Results/log/kesif_ek2_medeni_durum_kullanim.csv")

f16 <- f25[FK070 >= 16 & FS030 %in% 1:3]
f16[, `:=`(A16 = as.integer(HE090 == 2), duzey = factor(3L - as.integer(FS030), levels = 0:2))]
des16 <- svydesign(ids = ~hane_kimlik, weights = ~FB030, data = f16)
eu16 <- svyby(~A16, ~duzey, des16, svyciprop, method = "logit", vartype = c("se", "ci"))
eu_yerel <- data.table(duzey = as.integer(as.character(eu16$duzey)), n = as.integer(table(f16$duzey)[as.character(eu16$duzey)]),
                       olay = as.integer(f16[, sum(A16), keyby = duzey]$V1), yuzde = 100 * coef(eu16), se = 100 * SE(eu16), alt = 100 * eu16$ci_l, ust = 100 * eu16$ci_u)
eu_yerel[, gosterge := "meal"]
eu_hc <- rbindlist(lapply(c(medical = "MODUL1_H_1", medicines = "MODUL1_H_3"), function(v) {
  x <- f16[get(v) %in% 1:3]
  x[, Hy := as.integer(get(v) == 1)]
  dx <- svydesign(ids = ~hane_kimlik, weights = ~FB030, data = x)
  e <- svyby(~Hy, ~duzey, dx, svyciprop, method = "logit", vartype = c("se", "ci"))
  data.table(duzey = as.integer(as.character(e$duzey)), n = as.integer(table(x$duzey)[as.character(e$duzey)]), olay = as.integer(x[, sum(Hy), keyby = duzey]$V1),
             yuzde = 100 * coef(e), se = 100 * SE(e), alt = 100 * e$ci_l, ust = 100 * e$ci_u)
}), idcol = "gosterge")
eu_yerel <- rbind(eu_yerel, eu_hc, use.names = TRUE)
setcolorder(eu_yerel, c("gosterge", "duzey"))
eu_kod <- c("0" = "NONE", "1" = "SOME", "2" = "SEV")
eu_oku <- function(f) if (file.exists(f)) fread(f, colClasses = list(character = c("time", "geo"))) else NULL
eu_dm <- eu_oku("Results/eurostat/hlth_dm030_TR_EU27.csv")
eu_hch <- eu_oku("Results/eurostat/ilc_hch21_TR_EU27.csv")
eu_yay <- rbind(
  if (!is.null(eu_dm)) eu_dm[age == "Y_GE16" & sex == "T" & unit == "PC" & lev_limit %in% eu_kod, .(gosterge = "meal", lev_limit, geo, time, value, status, updated, downloaded, table = "hlth_dm030")],
  if (!is.null(eu_hch)) eu_hch[age == "Y_GE16" & sex == "T" & unit == "PC" & lev_diff == "HIGH" & hlthcare %in% c("HC_MED", "MG_MEDS") & lev_limit %in% eu_kod,
                               .(gosterge = fifelse(hlthcare == "HC_MED", "medical", "medicines"), lev_limit, geo, time, value, status, updated, downloaded, table = "ilc_hch21")])
if (!is.null(eu_yay) && nrow(eu_yay)) {
  eu_yay[, duzey := as.integer(names(eu_kod)[match(lev_limit, eu_kod)])]
  fwrite(eu_yay, "Results/eurostat/eurostat_secilen_satirlar.csv")
  eu_g <- dcast(eu_yay[time == "2025"], gosterge + duzey ~ geo, value.var = "value")
  setnames(eu_g, c("TR", "EU27_2020"), c("eurostat_TR_2025", "eurostat_EU27_2025"), skip_absent = TRUE)
  eu_kars <- merge(eu_yerel, eu_g, by = c("gosterge", "duzey"), all.x = TRUE)
  eu_kars[, fark_yerel_TR := yuzde - eurostat_TR_2025]
} else eu_kars <- copy(eu_yerel)
eu_kars[, gosterge := factor(gosterge, c("meal", "medical", "medicines"))]
setorder(eu_kars, gosterge, duzey)
fwrite(eu_yerel, "Results/kesif_ek2_eurostat_yerel.csv")
fwrite(eu_kars, "Results/kesif_ek2_eurostat_karsilastirma.csv")
fwrite(eu_kars, file.path(ek2_fv, "kesif_ek2_eurostat.csv"))
if (!is.null(eu_yay) && nrow(eu_yay)) fwrite(eu_yay[time >= "2017"], file.path(ek2_fv, "kesif_ek2_eurostat_seri.csv"))

ek2_katsayi <- function(fo, dat, des, model) {
  sg <- svyglm(as.formula(fo), des, family = quasibinomial())
  s <- summary(sg)$coefficients
  dfr <- sg$df.residual
  data.table(model = model, terim = rownames(s), B = s[, 1], se = s[, 2], alt = s[, 1] - qt(0.975, dfr) * s[, 2], ust = s[, 1] + qt(0.975, dfr) * s[, 2], t = s[, 3], df = dfr, p = s[, 4], n = nrow(dat))
}
des_e6 <- svydesign(ids = ~1, weights = ~HB040, data = e6)
kat <- list(ek2_katsayi(paste("Y_saglik_yuk ~", h1_modeller[[h1_ana]]), hane_m, des_hm, "H1"))
for (v in h2_y) {
  dt <- h2_veri(v)
  kat[[length(kat) + 1]] <- ek2_katsayi(paste(v, "~", h2_modeller[[h2_ana[[v]]]]), dt, svydesign(ids = ~hane_kimlik, weights = ~FB030, data = dt), paste0("H2_", v))
}
kat[[length(kat) + 1]] <- ek2_katsayi(paste("Y_saglik_yuk ~ A * f_S +", e6_kov), e6, des_e6, "E6_temel")
kat[[length(kat) + 1]] <- ek2_katsayi(paste("Y_saglik_yuk ~ A * f_S +", e6_kov_ihtiyac), e6, des_e6, "E6_ihtiyac")
ek2_kat_tab <- rbindlist(kat)
fwrite(ek2_kat_tab, "Results/kesif_ek2_katsayilar.csv")

e0_se <- rbindlist(c(lapply(names(e0_gruplar), function(gad) {
  gi <- eval(e0_gruplar[[gad]], yetiskin_2025)
  pA <- svyciprop(~A, subset(update(des_yet, gi = as.integer(gi)), gi == 1), method = "logit")
  data.table(grup = gad, A1_yuzde_yeni = 100 * as.numeric(coef(pA)), A1_se = 100 * as.numeric(SE(pA)))
}), list(data.table(grup = "All persons (FK050)", A1_yuzde_yeni = 100 * as.numeric(coef(p_kisi_A)), A1_se = 100 * as.numeric(SE(p_kisi_A))),
         {
           ph <- svyciprop(~I(HE090 == 2), svydesign(ids = ~1, weights = ~HB040, data = hane_2025), method = "logit")
           data.table(grup = "Households (HB040)", A1_yuzde_yeni = 100 * as.numeric(coef(ph)), A1_se = 100 * as.numeric(SE(ph)))
         })))
e0_se <- merge(e0_se, kesif_sonuc$E0[bolum %in% c("E0_grup", "E0_toplam"), .(grup, A1_yuzde)], by = "grup")
if (e0_se[, any(abs(A1_yuzde - A1_yuzde_yeni) > 1e-9)]) stop("E0 yeniden hesabı sürüm 3 ile tutmuyor")
fwrite(e0_se[, .(grup, A1_yuzde, A1_se)], "Results/kesif_ek2_E0_se.csv")

h2_gb_se <- rbindlist(lapply(h2_y, function(v) {
  Bg <- h2_boot[[paste0(v, "_esnek")]]
  dt <- h2_veri(v)
  ix <- idx_y[!is.na(yetiskin_2025[[v]])]
  g <- gc_hizli(as.formula(paste(v, "~", h2_modeller[["nihai_esnek"]])), dt, "FB030", sen_A, olcu_A_bolge, grup = dt$HB030)
  Bb <- boot_gc(paste0("h2_", v, "_bolge"), g$m, g$w, ix, olcu_A_bolge, g$r$b, grup = dt$HB030)
  kb <- h2_bolge[sonuc == v]
  if (any(abs(kb$PD_alt - vapply(kb$bolge, function(b) unname(quantile(Bb[, paste0("PD_", b)], 0.025)), 0)) > 1e-10)) stop("H2 bölge bootstrap'ı sürüm 3 ile tutmuyor: ", v)
  rbind(data.table(sonuc = v, tur = "gelir", olcu = colnames(Bg), se = apply(Bg, 2, sd, na.rm = TRUE)),
        data.table(sonuc = v, tur = "bolge", olcu = colnames(Bb), se = apply(Bb, 2, sd, na.rm = TRUE)))
}))
fwrite(h2_gb_se, "Results/kesif_ek2_H2_gelir_bolge_se.csv")

rs_istatistik <- function(dat, des, v, grup = "A") {
  dd2 <- des[!is.na(des$variables[[v]]), ]
  dd2$variables$.vv <- factor(dd2$variables[[v]])
  dd2$variables$.gg <- factor(dd2$variables[[grup]])
  t <- tryCatch(svychisq(~.vv + .gg, dd2, statistic = "F"), error = function(e) NULL)
  if (is.null(t)) return(data.table(degisken = v, F = NA_real_, df1 = NA_real_, df2 = NA_real_, p = NA_real_))
  data.table(degisken = v, F = unname(t$statistic), df1 = unname(t$parameter[1]), df2 = unname(t$parameter[2]), p = t$p.value)
}
rs_tab <- rbind(rbindlist(lapply(t1_v, function(v) rs_istatistik(yetiskin_2025, des_y, v)))[, duzey := "yetiskin"],
                rbindlist(lapply(ts1_v, function(v) rs_istatistik(hane_m, des_h, v)))[, duzey := "hane"])
rs_eski <- unique(rbind(t1[g == "Total", .(degisken, duzey = "yetiskin", p_eski = p)], ts1[g == "Total", .(degisken, duzey = "hane", p_eski = p)]))
rs_tab <- merge(rs_tab, rs_eski, by = c("degisken", "duzey"), all.x = TRUE)
if (rs_tab[!is.na(p_eski), any(abs(p - p_eski) > 1e-12 * pmax(1, p_eski))]) stop("Rao–Scott yeniden hesabı sürüm 3 p değerleriyle tutmuyor")
fwrite(rs_tab, "Results/kesif_ek2_rao_scott.csv")

ek2_j <- function(tb, secim) lapply(split(tb[olcu %in% secim], by = "olcu", keep.by = FALSE), function(x) list(tahmin = round(x$tahmin, 4), se = round(x$se, 4), alt = round(x$alt, 4), ust = round(x$ust, 4), p = signif(x$p, 4), p_holm = if ("p_holm" %in% names(x)) signif(x$p_holm, 4) else NULL))
kesif_ek2_sayilar <- list(
  etiket = "exploratory (analysis_plan.md, Addendum 2, December 2026)",
  plan_eki = list(sha256 = ek2_plan_sha, zaman = "2026-12-13 18:42:36 +0300"),
  bootstrap = list(B = 4000, tohum = c(20251025, 20251027), cerceve_hane = length(hane_id), ic_tohum = 20261213, yontem = "Rao-Wu-Yue-Beaumont, n-1 households with replacement; SE = SD of replicates; percentile CI; Wald p with bootstrap SE"),
  kapi = ek2_kapi[, .(sayim, beklenen, bulunan, durum)],
  E6 = list(n = nrow(e6), hucre = e6_hc[, .(A, S, n, olay, ham = round(ham, 3))],
            temel = ek2_j(e6_tab, grep("^temel\\.", e6_tab$olcu, value = TRUE)), ihtiyac = ek2_j(e6_tab, grep("^ihtiyac\\.", e6_tab$olcu, value = TRUE)),
            model_farki = ek2_j(e6_tab, grep("^fark\\.", e6_tab$olcu, value = TRUE)),
            ortak_test = e6_wald[, .(analiz, chi2 = round(chi2, 4), df, p = signif(p, 4))], ic_bootstrap_ortak_test = e6_ic_wald[, .(analiz, chi2 = round(chi2, 4), df, p = signif(p, 4))],
            duyarlilik_ortak_test = e6_duy_wald_tab[, .(analiz, test, chi2 = round(chi2, 4), df, p = signif(p, 4))],
            ortak_destek = e6_od_ozet, bootstrap_kayit = e6_bas_tab, karar = e6_karar),
  E1_bilesen = list(n = nrow(e1n), G = ek2_j(e1n_tab[degistirici == "G"], e1n_tab[degistirici == "G", olcu]), W = ek2_j(e1n_tab[degistirici == "W"], e1n_tab[degistirici == "W", olcu]),
                    W_sayisi = e1n[W == 1, .N], G_sayisi = e1n[G == 1, .N]),
  medeni_durum = list(medeni_eksik = hane_m[is.na(reis_medeni), .N], karar_degisti = aday13[karar_ayni == FALSE, aday]),
  eurostat = eu_kars[, lapply(.SD, function(z) if (is.numeric(z)) round(z, 3) else as.character(z))],
  sure_dk = round(as.numeric(difftime(Sys.time(), ek2_bas, units = "mins")), 2))
cat("kesif ek2 bitti (dk):", kesif_ek2_sayilar$sure_dk, "\n")
