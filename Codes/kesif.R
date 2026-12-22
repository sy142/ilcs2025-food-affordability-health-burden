kesif_bas <- Sys.time()
kesif_fv <- file.path(ddir, "figur_verileri")
kq <- function(x, a) as.numeric(quantile(x, a, na.rm = TRUE, names = FALSE))

kb <- function(anahtar, formul, dat, w, sen, olcu, grup = NULL, kume = dat$hane_kimlik) {
  fo <- as.formula(formul)
  iz <- substr(digest::digest(list(formul, nrow(dat), round(sum(dat[[w]]), 3), names(sen), deparse(body(olcu)), if (is.null(grup)) NULL else as.vector(table(grup)))), 1, 8)
  g <- gc_hizli(fo, dat, w, sen, olcu, grup = grup, kume = kume)
  ix <- match(dat$hane_kimlik, hane_id)
  stopifnot(!anyNA(ix))
  Bm <- boot_gc(paste0("kesif_", anahtar, "_", iz), g$m, g$w, ix, olcu, g$r$b, grup = grup)
  list(r = g$r$olc, B = Bm, se_if = g$s$se, n = nrow(dat), olay = sum(dat[[all.vars(fo)[1]]]), npar = ncol(g$m$X), sure = attr(Bm, "sure_sn"))
}

kb_tab <- function(k, analiz, secim = names(k$r)) {
  B <- k$B[, secim, drop = FALSE]
  data.table(analiz = analiz, olcu = secim, tahmin = unname(k$r[secim]), alt = apply(B, 2, kq, a = 0.025), ust = apply(B, 2, kq, a = 0.975),
             alt90 = apply(B, 2, kq, a = 0.05), ust90 = apply(B, 2, kq, a = 0.95), se_boot = apply(B, 2, sd, na.rm = TRUE), se_if = unname(k$se_if[secim]),
             B = nrow(B), n = k$n, olay = k$olay, npar = k$npar)
}

kb_fark <- function(analiz, olcu_ad, e, b, n = NA_integer_) {
  data.table(analiz = analiz, olcu = olcu_ad, tahmin = e, alt = kq(b, 0.025), ust = kq(b, 0.975), alt90 = kq(b, 0.05), ust90 = kq(b, 0.95), se_boot = sd(b, na.rm = TRUE), B = sum(!is.na(b)), n = n)
}

hucre_say <- function(dat, y, by, analiz) {
  h <- dat[!is.na(get(y)), .(n = .N, olay = sum(get(y))), keyby = by]
  h[, `:=`(analiz = analiz, sonuc = y, kucuk = kucuk_hucre(pmin(n, olay)))]
  h[]
}

olcu_A_grup <- function(lv, onek = "G") {
  force(lv)
  force(onek)
  function(p) {
    o <- olcu_A(p)
    for (q in lv) {
      p0 <- unname(p[paste0("A0|", q)])
      p1 <- unname(p[paste0("A1|", q)])
      o <- c(o, setNames(c(100 * p0, 100 * p1, 100 * (p1 - p0), p1 / p0), paste0(c("p0_", "p1_", "PD_", "PR_"), onek, q)))
    }
    o
  }
}

egim <- function(x, s) {
  s0 <- s - mean(s)
  if (is.matrix(x)) drop(x %*% s0) / sum(s0^2) else sum(s0 * x) / sum(s0^2)
}

homojenlik <- function(est, B) {
  k <- length(est)
  Cm <- cbind(-1, diag(k - 1))
  d <- Cm %*% est
  V <- Cm %*% cov(B, use = "complete.obs") %*% t(Cm)
  W <- drop(t(d) %*% solve(V, d))
  c(W = W, df = k - 1, p = pchisq(W, k - 1, lower.tail = FALSE))
}

kesif_sonuc <- list()
kesif_hucre <- list()
kesif_ek <- list()

sen4 <- function(cv) sen_AC(cv)[1:4]
olcu_E1 <- function(p) {
  q <- function(s) 100 * unname(p[paste0(s, "|T")])
  c(p00 = q("s00"), p01 = q("s01"), p10 = q("s10"), p11 = q("s11"), K1 = q("s11") - q("s01"), K2 = q("s01") - q("s00"), K3 = q("s10") - q("s00"), K4 = q("s11") - q("s10"),
    Etkilesim = q("s11") - q("s10") - q("s01") + q("s00"))
}
e1_kov <- paste(h1y_ana_kov, "+ C_fert")
e1_ana <- kb("E1_ana", paste("Y_saglik_yuk ~ A * B +", e1_kov), yetiskin_2025, "FB030", sen4("B"), olcu_E1)
kesif_sonuc$E1_ana <- kb_tab(e1_ana, "E1_ana")
kesif_hucre$E1_ana <- hucre_say(yetiskin_2025, "Y_saglik_yuk", c("A", "B"), "E1_ana")

e1_bh <- yetiskin_2025[, .(B_hane = as.integer(all(B == 1)), n_gorusulen = .N), by = hane_kimlik]
e1_hane_veri <- merge(hane_m, e1_bh, by = "hane_kimlik", all.x = TRUE)
e1_hane_dislanan <- e1_hane_veri[is.na(B_hane), .N]
e1_hane_veri <- e1_hane_veri[!is.na(B_hane)]
setorder(e1_hane_veri, hane_kimlik)
e1_hane <- kb("E1_hane", paste("Y_saglik_yuk ~ A * B_hane +", h1_ana_kov, "+ C_hane"), e1_hane_veri, "HB040", sen4("B_hane"), olcu_E1, kume = seq_len(nrow(e1_hane_veri)))
kesif_sonuc$E1_hane <- kb_tab(e1_hane, "E1_hane")
kesif_hucre$E1_hane <- hucre_say(e1_hane_veri, "Y_saglik_yuk", c("A", "B_hane"), "E1_hane")

e1_esdeger <- rbindlist(lapply(c("E1_ana", "E1_hane"), function(a) {
  k2 <- kesif_sonuc[[a]][olcu == "K2"]
  e <- data.table(analiz = a, marj = c(1, 1.5, 2, 2.5, 3), birincil = c(FALSE, FALSE, TRUE, FALSE, FALSE), K2 = k2$tahmin, alt90 = k2$alt90, ust90 = k2$ust90, alt95 = k2$alt, ust95 = k2$ust)
  e[, aralik90_icinde := alt90 > -marj & ust90 < marj]
  e[, en_kucuk_marj_surekli := max(abs(c(k2$alt90, k2$ust90)))]
  e[, en_kucuk_marj_izgara := if (any(aralik90_icinde)) min(marj[aralik90_icinde]) else NA_real_]
  e
}))
fwrite(cbind(e1_esdeger, etiket = "exploratory"), "Results/kesif_E1_esdegerlik.csv")
e1_d6 <- ikincil_cikti[analiz == "eski_hipotez_AxB", .(analiz = "E1_D6_plan_kesifsel", olcu, tahmin, alt, ust, n, olay)]
kesif_hucre$E1_D6 <- ikincil_hucre[analiz == "eski_hipotez_AxB"][, `:=`(analiz = "E1_D6_plan_kesifsel", sonuc = "odeme_tibbi", kucuk = kucuk_hucre(pmin(n, olay)))]

e2_C <- kb("E2_C", paste("Y_saglik_yuk ~ A * C_hane +", h1_kov_gali), hane_m, "HB040", sen_AC("C_hane"), olcu_AC, kume = seq_len(nrow(hane_m)))
e2_G <- kb("E2_G", paste("Y_saglik_yuk ~ A * C_hane_gali +", h1_kov_gali), hane_m, "HB040", sen_AC("C_hane_gali"), olcu_AC, kume = seq_len(nrow(hane_m)))
e2_olc <- c("p00", "p01", "p10", "p11", "beklenti11", "Delta", "RERI", "AP", "PD_C0", "PD_C1", "PD_A", "PR_A")
kesif_sonuc$E2_C <- kb_tab(e2_C, "E2_C_kronik", e2_olc)
kesif_sonuc$E2_G <- kb_tab(e2_G, "E2_G_gali", e2_olc)
kesif_sonuc$E2_D <- kb_fark("E2_D", "Delta_G_eksi_Delta_C", e2_G$r[["Delta"]] - e2_C$r[["Delta"]], e2_G$B[, "Delta"] - e2_C$B[, "Delta"], nrow(hane_m))
kesif_hucre$E2_C <- hucre_say(hane_m, "Y_saglik_yuk", c("A", "C_hane"), "E2_C_kronik")
kesif_hucre$E2_G <- hucre_say(hane_m, "Y_saglik_yuk", c("A", "C_hane_gali"), "E2_G_gali")

e2_m_veri <- copy(hane_m)
e2_m_veri[, M3 := fcase(n_gali >= 1, 2L, n_kronik >= 1, 1L, default = 0L)]
e2_m_veri[, f_ckat := factor(M3, levels = 0:2)]
e2_gali_kroniksiz <- e2_m_veri[n_gali >= 1 & n_kronik == 0, .N]
olcu_M3 <- function(p) {
  q <- function(a, m) 100 * unname(p[paste0("a", a, "c", m, "|T")])
  pd <- vapply(0:2, function(m) q(1, m) - q(0, m), 0)
  c(olcu_ckat(p), p0_M0 = q(0, 0), p1_M0 = q(1, 0), p0_M1 = q(0, 1), p1_M1 = q(1, 1), p0_M2 = q(0, 2), p1_M2 = q(1, 2),
    PD_M0 = pd[1], PD_M1 = pd[2], PD_M2 = pd[3], PD_M1_eksi_M0 = pd[2] - pd[1], PD_M2_eksi_M0 = pd[3] - pd[1], PD_M2_eksi_M1 = pd[3] - pd[2])
}
e2_M <- kb("E2_M3", paste("Y_saglik_yuk ~ A * f_ckat +", h1_kov_gali), e2_m_veri, "HB040", sen_ckat, olcu_M3, kume = seq_len(nrow(e2_m_veri)))
kesif_sonuc$E2_M <- kb_tab(e2_M, "E2_M3")
e2_m_beklenti <- data.table(M3 = 1:2, gozlenen_p1 = vapply(1:2, function(m) e2_M$r[[paste0("p1_M", m)]], 0),
                            beklenti_p1 = vapply(1:2, function(m) e2_M$r[[paste0("p1_M", m)]] - e2_M$r[[paste0("Delta_", m, "v0")]], 0))
fwrite(e2_m_beklenti, file.path(kesif_fv, "kesif_E2_M3_beklenti.csv"))
kesif_hucre$E2_M <- hucre_say(e2_m_veri, "Y_saglik_yuk", c("A", "M3"), "E2_M3")

hane_m[, E65 := as.integer(hane_65plus >= 1)]
e2_kov65 <- gsub(" \\+ f_yasli", "", h1_kov_gali)
stopifnot(!grepl("f_yasli", e2_kov65))
for (yv in c("Y_saglik_yuk", "Y_ilac_yuk")) {
  k65 <- kb(paste0("E2_65_", yv), paste(yv, "~ A * E65 +", e2_kov65), hane_m, "HB040", sen_AC("E65"), olcu_AC, kume = seq_len(nrow(hane_m)))
  kesif_sonuc[[paste0("E2_65_", yv)]] <- kb_tab(k65, paste0("E2_65_", yv), e2_olc)
  kesif_hucre[[paste0("E2_65_", yv)]] <- hucre_say(hane_m, yv, c("A", "E65"), paste0("E2_65_", yv))
}

e3_karar <- list()
e3_kov <- gsub("f_gelir \\+ ", "", h1_ana_kov)
stopifnot(!grepl("f_gelir", e3_kov))
for (yv in c("Y_saglik_yuk", "Y_ilac_yuk")) {
  hc <- hane_m[A == 1, .(n_A1_Y1 = sum(get(yv))), keyby = gelir_dilim5]
  birlestir <- any(hc$n_A1_Y1 < 20)
  dt <- copy(hane_m)
  dt[, gelir_E3 := if (birlestir) pmin(as.integer(gelir_dilim5), 4L) else as.integer(gelir_dilim5)]
  dt[, f_gelirE3 := factor(gelir_E3)]
  lv <- sort(unique(dt$gelir_E3))
  oo <- if (birlestir) olcu_A_grup(lv, "Q") else olcu_A_gelir
  k3 <- kb(paste0("E3_", yv), paste(yv, "~ A * f_gelirE3 + C_hane +", e3_kov), dt, "HB040", sen_A, oo, grup = dt$gelir_E3, kume = seq_len(nrow(dt)))
  tb <- kb_tab(k3, paste0("E3_", yv))
  pd_ad <- paste0("PD_Q", lv)
  hm <- homojenlik(k3$r[pd_ad], k3$B[, pd_ad])
  tb <- rbind(tb, kb_fark(paste0("E3_", yv), "egim_PD_dilim_basina", egim(k3$r[pd_ad], lv), egim(k3$B[, pd_ad], lv), nrow(dt)), fill = TRUE)
  tb[, `:=`(sonuc = yv, homojenlik_W = hm[["W"]], homojenlik_df = hm[["df"]], homojenlik_p = hm[["p"]], q45_birlesti = birlestir)]
  kesif_sonuc[[paste0("E3_", yv)]] <- tb
  kesif_hucre[[paste0("E3_", yv)]] <- hucre_say(dt, yv, c("A", "gelir_E3"), paste0("E3_", yv))
  e3_karar[[yv]] <- data.table(sonuc = yv, gelir_dilim5 = hc$gelir_dilim5, n_A1_Y1 = hc$n_A1_Y1, q45_birlesti = birlestir)
}
fwrite(rbindlist(e3_karar), "Results/log/kesif_E3_hucre_karari.csv")

e4_gosterge <- c(A = "A", isinma = "g_isinma", beklenmedik = "g_beklenmedik", tatil = "g_tatil", borc = "g_borc", gecinme = "g_gecinme", konut = "g_konut")
e4_hazirla <- function(dat) {
  dat[, `:=`(g_isinma = as.integer(msy_isinma), g_beklenmedik = as.integer(msy_beklenmedik_harcama), g_tatil = as.integer(msy_tatil), g_borc = as.integer(msy_borc_odeme),
             g_gecinme = as.integer(HE040 %in% 1:2), g_konut = factor(fifelse(is.na(konut_maliyet_asiri_yuk), 9L, as.integer(konut_maliyet_asiri_yuk)), levels = c(0, 1, 9)))]
  invisible(dat)
}
hane_m <- e4_hazirla(hane_m)
yetiskin_2025 <- e4_hazirla(yetiskin_2025)
e4_deger <- function(gv, x) if (gv == "g_konut") factor(x, levels = c(0, 1, 9)) else x
e4_sen <- function(gler) {
  s <- list()
  for (gv in gler) for (x in 0:1) s[[paste0(gv, "_", x)]] <- setNames(list(e4_deger(gv, x)), gv)
  s
}
olcu_E4 <- function(gler) {
  force(gler)
  function(p) {
    o <- numeric(0)
    for (gv in gler) {
      p0 <- unname(p[paste0(gv, "_0|T")])
      p1 <- unname(p[paste0(gv, "_1|T")])
      o <- c(o, setNames(c(100 * p0, 100 * p1, 100 * (p1 - p0), p1 / p0), paste0(c("p0_", "p1_", "PD_", "PR_"), gv)))
    }
    if ("A" %in% gler && length(gler) > 1) for (gv in setdiff(gler, "A")) o <- c(o, setNames(o[["PD_A"]] - o[[paste0("PD_", gv)]], paste0("PDfark_A_eksi_", gv)))
    o
  }
}
kov_h2 <- sub("^A \\+ ", "", h2_son)
stopifnot(!grepl("(^| )A( |$)", kov_h2))
e4_hedef <- list(Y_saglik_yuk = list(dat = hane_m, w = "HB040", kov = paste("C_hane +", h1_ana_kov), hane = TRUE))
for (v in h2_y) e4_hedef[[v]] <- list(dat = h2_veri(v), w = "FB030", kov = kov_h2, hane = FALSE)
e4_wald <- list()
for (yv in names(e4_hedef)) {
  hd <- e4_hedef[[yv]]
  dat <- hd$dat
  km <- if (hd$hane) seq_len(nrow(dat)) else dat$hane_kimlik
  for (gv in e4_gosterge) {
    k4 <- kb(paste0("E4_tek_", yv, "_", gv), paste(yv, "~", gv, "+", hd$kov), dat, hd$w, e4_sen(gv), olcu_E4(gv), kume = km)
    kesif_sonuc[[paste0("E4_tek_", yv, "_", gv)]] <- kb_tab(k4, "E4_tek")[, `:=`(sonuc = yv, gosterge = gv)]
  }
  fo_k <- paste(yv, "~", paste(e4_gosterge, collapse = " + "), "+", hd$kov)
  k4m <- kb(paste0("E4_karsilikli_", yv), fo_k, dat, hd$w, e4_sen(e4_gosterge), olcu_E4(e4_gosterge), kume = km)
  kesif_sonuc[[paste0("E4_karsilikli_", yv)]] <- kb_tab(k4m, "E4_karsilikli")[, `:=`(sonuc = yv, gosterge = sub("^(p0_|p1_|PD_|PR_|PDfark_A_eksi_)", "", olcu))]
  des4 <- if (hd$hane) svydesign(ids = ~1, weights = ~HB040, data = dat) else svydesign(ids = ~hane_kimlik, weights = ~FB030, data = dat)
  sg4 <- svyglm(as.formula(fo_k), des4, family = quasibinomial())
  e4_wald[[yv]] <- data.table(sonuc = yv, terim = "A", wald_p = wald_p(sg4, "A"), wald_p_konut = wald_p(sg4, "g_konut"), n = nrow(dat))
}
kesif_ek$E4_wald <- rbindlist(e4_wald)
e4_yay <- rbindlist(lapply(c("hane", "yetiskin"), function(dz) {
  dat <- if (dz == "hane") hane_m else yetiskin_2025
  des <- if (dz == "hane") des_h else svydesign(ids = ~hane_kimlik, weights = ~FB030, data = yetiskin_2025)
  ww <- if (dz == "hane") "HB040" else "FB030"
  rbindlist(lapply(e4_gosterge, function(gv) {
    x1 <- if (gv == "g_konut") as.integer(dat$g_konut == "1") else dat[[gv]]
    des <- update(des, x1 = x1)
    ci <- confint(svyciprop(~x1, des, method = "logit"))
    a0 <- dat$A == 0
    data.table(duzey = dz, gosterge = gv, n = nrow(dat), n_1 = sum(x1), n_bilinmeyen = if (gv == "g_konut") sum(dat$g_konut == "9") else 0L,
               yuzde = 100 * weighted.mean(x1, dat[[ww]]), alt = 100 * ci[1], ust = 100 * ci[2],
               yuzde_A0 = 100 * weighted.mean(x1[a0], dat[[ww]][a0]), yuzde_A1 = 100 * weighted.mean(x1[!a0], dat[[ww]][!a0]),
               A1_payi_gosterge1 = 100 * dat[x1 == 1, weighted.mean(A, get(ww))], A1_payi_gosterge0 = 100 * dat[x1 == 0, weighted.mean(A, get(ww))])
  }))
}))
kesif_ek$E4_yayginlik <- e4_yay

yetiskin_2025[, `:=`(yas3 = fcase(FK070 < 40, 1L, FK070 < 65, 2L, default = 3L), kir_sayi = as.integer(FK070 >= 65) + C_fert + gali)]
yetiskin_2025[, f_yas3 := factor(yas3)]
e5_gruplar <- list(yas = list(degisken = "yas3", terim = "f_yas3", farklar = list(c(3, 1), c(3, 2))),
                   kronik = list(degisken = "C_fert", terim = "C_fert", farklar = list(c(1, 0))),
                   gali = list(degisken = "gali", terim = "gali", farklar = list(c(1, 0))))
kir_hc <- rbindlist(lapply(h2_y, function(v) h2_veri(v)[kir_sayi == 3, .N, keyby = A][, sonuc := v]))
e5_kir_birlesti <- any(kir_hc$N < 20) || nrow(kir_hc) < 2 * length(h2_y)
yetiskin_2025[, kir_E5 := if (e5_kir_birlesti) pmin(kir_sayi, 2L) else kir_sayi]
yetiskin_2025[, f_kirE5 := factor(kir_E5)]
e5_gruplar$kirilganlik <- list(degisken = "kir_E5", terim = "f_kirE5", farklar = list(), egim = TRUE)
fwrite(kir_hc[, .(sonuc, A, n_duzey3 = N, birlesti = e5_kir_birlesti)], "Results/log/kesif_E5_hucre_karari.csv")
for (gad in names(e5_gruplar)) {
  gg <- e5_gruplar[[gad]]
  for (v in h2_y) {
    dt <- h2_veri(v)
    lv <- sort(unique(dt[[gg$degisken]]))
    k5 <- kb(paste0("E5_", gad, "_", v), paste(v, "~ A *", gg$terim, "+", kov_h2), dt, "FB030", sen_A, olcu_A_grup(lv, "G"), grup = dt[[gg$degisken]])
    tb <- kb_tab(k5, paste0("E5_", gad))
    for (fk in gg$farklar) {
      a1 <- paste0("PD_G", fk[1])
      a0 <- paste0("PD_G", fk[2])
      tb <- rbind(tb, kb_fark(paste0("E5_", gad), paste0("PD_G", fk[1], "_eksi_G", fk[2]), k5$r[[a1]] - k5$r[[a0]], k5$B[, a1] - k5$B[, a0], nrow(dt)), fill = TRUE)
    }
    if (isTRUE(gg$egim)) {
      pd_ad <- paste0("PD_G", lv)
      tb <- rbind(tb, kb_fark(paste0("E5_", gad), "egim_PD_duzey_basina", egim(k5$r[pd_ad], lv), egim(k5$B[, pd_ad], lv), nrow(dt)), fill = TRUE)
    }
    tb[, `:=`(sonuc = v, grup = gad)]
    kesif_sonuc[[paste0("E5_", gad, "_", v)]] <- tb
    kesif_hucre[[paste0("E5_", gad, "_", v)]] <- hucre_say(dt, v, c("A", gg$degisken), paste0("E5_", gad))
  }
}

des_yet <- svydesign(ids = ~hane_kimlik, weights = ~FB030, data = yetiskin_2025)
e0_gruplar <- list(
  "All adults" = quote(rep(TRUE, nrow(yetiskin_2025))),
  "Adults aged 18–39 years" = quote(yas3 == 1), "Adults aged 40–64 years" = quote(yas3 == 2), "Adults aged ≥65 years" = quote(yas3 == 3),
  "Adults with chronic illness" = quote(C_fert == 1), "Adults with activity limitation" = quote(gali == 1),
  "Vulnerability markers: 0" = quote(kir_sayi == 0), "Vulnerability markers: 1" = quote(kir_sayi == 1), "Vulnerability markers: 2" = quote(kir_sayi == 2), "Vulnerability markers: 3" = quote(kir_sayi == 3),
  "Income quintile Q1 (lowest)" = quote(gelir_dilim5 == 1), "Income quintile Q2" = quote(gelir_dilim5 == 2), "Income quintile Q3" = quote(gelir_dilim5 == 3), "Income quintile Q4" = quote(gelir_dilim5 == 4), "Income quintile Q5 (highest)" = quote(gelir_dilim5 == 5))
e0_satir <- list()
e0_frek <- list()
for (gad in names(e0_gruplar)) {
  gi <- eval(e0_gruplar[[gad]], yetiskin_2025)
  des_g <- update(des_yet, gi = as.integer(gi))
  tot <- svytotal(~gi, des_g)
  if (all(gi)) {
    pay_t <- c(100, NA, NA)
  } else {
    pay <- svyciprop(~gi, des_g, method = "logit")
    pay_t <- c(100 * as.numeric(coef(pay)), 100 * confint(pay)[1], 100 * confint(pay)[2])
  }
  sub_g <- subset(des_g, gi == 1)
  pA <- svyciprop(~A, sub_g, method = "logit")
  totA <- svytotal(~A, sub_g)
  e0_satir[[length(e0_satir) + 1]] <- data.table(bolum = "E0_grup", grup = gad, n = sum(gi), n_A1 = sum(gi & yetiskin_2025$A == 1),
    temsil_milyon = as.numeric(coef(tot)) / 1e6, temsil_alt = confint(tot)[1] / 1e6, temsil_ust = confint(tot)[2] / 1e6,
    pay_yuzde = pay_t[1], pay_alt = pay_t[2], pay_ust = pay_t[3],
    A1_yuzde = 100 * as.numeric(coef(pA)), A1_alt = 100 * confint(pA)[1], A1_ust = 100 * confint(pA)[2],
    A1_milyon = as.numeric(coef(totA)) / 1e6, A1_milyon_alt = confint(totA)[1] / 1e6, A1_milyon_ust = confint(totA)[2] / 1e6)
  for (v in h2_y) for (a in 0:1) {
    ss <- gi & yetiskin_2025$A == a & !is.na(yetiskin_2025[[v]])
    if (sum(ss) < 20) {
      e0_satir[[length(e0_satir) + 1]] <- data.table(bolum = "E0_tuketim", grup = gad, sonuc = v, A = a, n = sum(ss), olay = sum(yetiskin_2025[[v]][ss]))
      next
    }
    des_s <- update(des_g, e0_yv = fifelse(ss, yetiskin_2025[[v]], 0L), e0_ss = as.integer(ss))
    pv <- svyciprop(~e0_yv, subset(des_s, e0_ss == 1), method = "logit")
    e0_satir[[length(e0_satir) + 1]] <- data.table(bolum = "E0_tuketim", grup = gad, sonuc = v, A = a, n = sum(ss), olay = sum(yetiskin_2025[[v]][ss]),
      yuzde = 100 * as.numeric(coef(pv)), alt = 100 * confint(pv)[1], ust = 100 * confint(pv)[2])
  }
  for (v in c("meyve_siklik", "sebze_siklik", "et_tavuk_balik_siklik")) for (a in 0:1) {
    ss <- gi & yetiskin_2025$A == a & !is.na(yetiskin_2025[[v]])
    x <- yetiskin_2025[ss, .(n = .N, w = sum(FB030)), keyby = .(k = get(v))]
    x[, `:=`(grup = gad, gida = v, A = a, n_grup = sum(ss), yuzde = 100 * w / sum(w), kategori = unname(etiket[[v]][as.character(k)]))]
    x[, kucuk := kucuk_hucre(n)]
    e0_frek[[length(e0_frek) + 1]] <- x[, .(grup, gida, A, k, kategori, n, n_grup, yuzde, kucuk)]
  }
}
kesif_ek$E0_frek <- rbindlist(e0_frek)
e0_frek_fig <- copy(kesif_ek$E0_frek)[!(gida == "et_tavuk_balik_siklik" & k == 0)]
e0_frek_fig[gida != "et_tavuk_balik_siklik", k := fcase(k <= 1L, 1L, k <= 3L, 2L, default = 3L)]
e0_frek_fig <- e0_frek_fig[, .(n = sum(n), yuzde = sum(yuzde)), keyby = .(grup, gida, A, k)]
e0_frek_fig[, `:=`(n_grup = sum(n), yuzde = 100 * yuzde / sum(yuzde)), by = .(grup, gida, A)]
e0_frek_fig[, kucuk := kucuk_hucre(n)]
e0_kisi <- data.table(bolum = "E0_toplam", grup = c("All persons (FK050)", "Persons aged 18 or older (FK050)", "Persons aged 65 or older (FK050)", "Persons aged 15 or older with individual questionnaire (FB030)", "Adult analytic sample (FB030)", "Households (HB040)", "Household analytic sample (HB040)"),
  n = c(nrow(d25), d25[FK070 >= 18, .N], d25[FK070 >= 65, .N], nrow(f25), nrow(yetiskin_2025), nrow(hane_2025), nrow(hane_m)),
  temsil_milyon = c(d25[, sum(FK050)], d25[FK070 >= 18, sum(FK050)], d25[FK070 >= 65, sum(FK050)], f25[, sum(FB030)], yetiskin_2025[, sum(FB030)], hane_2025[, sum(HB040)], hane_m[, sum(HB040)]) / 1e6,
  A1_yuzde = c(100 * d25[, weighted.mean(HE090 == 2, FK050)], 100 * d25[FK070 >= 18, weighted.mean(HE090 == 2, FK050)], 100 * d25[FK070 >= 65, weighted.mean(HE090 == 2, FK050)], 100 * f25[, weighted.mean(HE090 == 2, FB030)],
               100 * yetiskin_2025[, weighted.mean(A, FB030)], 100 * hane_2025[, weighted.mean(HE090 == 2, HB040)], 100 * hane_m[, weighted.mean(A, HB040)]))
e0_kisi[, A1_milyon := temsil_milyon * A1_yuzde / 100]
e0_ci_kisi <- confint(svyciprop(~I(HE090 == 2), svydesign(ids = ~hane_kimlik, weights = ~FK050, data = d25), method = "logit"))
e0_ci_hane <- confint(svyciprop(~I(HE090 == 2), svydesign(ids = ~1, weights = ~HB040, data = hane_2025), method = "logit"))
e0_kisi[grup == "All persons (FK050)", `:=`(A1_alt = 100 * e0_ci_kisi[1], A1_ust = 100 * e0_ci_kisi[2])]
e0_kisi[grup == "Households (HB040)", `:=`(A1_alt = 100 * e0_ci_hane[1], A1_ust = 100 * e0_ci_hane[2])]
e0_dogrulama <- data.table(
  kontrol = c("FK050 toplami (2025, milyon)", "ADNKS 31.12.2024 nufusu (milyon)", "Fark (%)", "HB040 toplami (2025, milyon hane)", "ADNKS 2024 hanehalki sayisi (milyon)", "ADNKS 2025 hanehalki sayisi (milyon)", "Ortalama hanehalki buyuklugu (FK050 / HB040)", "ADNKS 2024 ortalama hanehalki buyuklugu"),
  deger = c(d25[, sum(FK050)] / 1e6, 85.664944, 100 * (d25[, sum(FK050)] / 1e6 - 85.664944) / 85.664944, hane_2025[, sum(HB040)] / 1e6, 26.599261, 26.977795, d25[, sum(FK050)] / hane_2025[, sum(HB040)], 3.11))
fwrite(e0_dogrulama, "Results/log/kesif_E0_agirlik_denetimi.csv")

des_kisi <- svydesign(ids = ~hane_kimlik, weights = ~FK050, data = d25)
p_kisi_A <- svyciprop(~I(HE090 == 2), des_kisi, method = "logit")

f16 <- f25[FK070 >= 16]
e0_eurostat_not <- c(n_16_17 = f16[FK070 < 18, .N], fs030_eksik = f16[is.na(FS030) | !FS030 %in% 1:3, .N], fs030_eksik_16_17 = f16[FK070 < 18 & (is.na(FS030) | !FS030 %in% 1:3), .N])
e0_eurostat <- NULL
if (e0_eurostat_not[["fs030_eksik_16_17"]] == 0) {
  f16 <- f16[FS030 %in% 1:3]
  f16[, `:=`(kisitli = as.integer(FS030 %in% 1:2), A16 = as.integer(HE090 == 2))]
  des16 <- svydesign(ids = ~hane_kimlik, weights = ~FB030, data = f16)
  e16 <- svyby(~A16, ~kisitli, des16, svyciprop, method = "logit", vartype = "ci")
  dm030 <- fread("Results/eurostat/hlth_dm030_TR_EU27.csv")
  ab27_al <- function(d) {
    v <- dm030[geo == "EU27_2020" & time == 2025 & age == "Y_GE16" & sex == "T" & unit == "PC" & lev_limit == d, value]
    if (length(v) != 1 || is.na(v)) stop("hlth_dm030: AB-27 2025 değeri tek değil: ", d)
    v
  }
  e0_eurostat <- data.table(grup = c("Without activity limitation", "With activity limitation"), kisitli = e16$kisitli, n = as.integer(table(f16$kisitli)[as.character(e16$kisitli)]),
                            yuzde = 100 * coef(e16), alt = 100 * e16$ci_l, ust = 100 * e16$ci_u, AB27_2025 = vapply(c("0" = "NONE", "1" = "SM_SEV")[as.character(e16$kisitli)], ab27_al, 0, USE.NAMES = FALSE))
  fwrite(e0_eurostat, "Results/kesif_E0_eurostat_karsilastirma.csv")
}
kesif_sonuc$E0 <- rbindlist(c(list(e0_kisi), e0_satir), fill = TRUE)

kesif_tum <- rbindlist(kesif_sonuc[names(kesif_sonuc) != "E0"], fill = TRUE)
kesif_tum[, etiket := "exploratory"]
kesif_hucre_tum <- rbindlist(kesif_hucre, fill = TRUE)
# tamamlayıcı gizleme A satırı içinde; sayilar.json da maskeli sayımları alır
kesif_hucre_cikti <- kucuk_maskele(kesif_hucre_tum, c("n", "olay"), grup = c("analiz", "sonuc", "A"))
fwrite(cbind(kesif_hucre_cikti, etiket = "exploratory"), "Results/kesif_hucre_sayilari.csv")
fwrite(kesif_hucre_tum, file.path(kesif_fv, "kesif_hucre_sayilari.csv"))

e1_cikti <- rbind(kesif_tum[grepl("^E1", analiz)], e1_d6[, etiket := "exploratory (planned; not re-run)"], fill = TRUE)
fwrite(e1_cikti, "Results/kesif_E1_yiyememek_yememek.csv")
fwrite(e1_cikti, file.path(kesif_fv, "kesif_E1.csv"))
e2_cikti <- kesif_tum[grepl("^E2", analiz)]
fwrite(e2_cikti, "Results/kesif_E2_degistirici.csv")
fwrite(e2_cikti, file.path(kesif_fv, "kesif_E2.csv"))
e3_cikti <- kesif_tum[grepl("^E3", analiz)]
fwrite(e3_cikti, "Results/kesif_E3_gelir_yuk.csv")
fwrite(e3_cikti, file.path(kesif_fv, "kesif_E3.csv"))
e4_cikti <- kesif_tum[grepl("^E4", analiz)]
fwrite(e4_cikti, "Results/kesif_E4_yoksunluk_gostergeleri.csv")
fwrite(e4_cikti, file.path(kesif_fv, "kesif_E4.csv"))
fwrite(cbind(copy(kesif_ek$E4_yayginlik)[n_bilinmeyen > 0 & n_bilinmeyen < 20, n_bilinmeyen := NA], etiket = "exploratory"), "Results/kesif_E4_yayginlik.csv")
fwrite(cbind(kesif_ek$E4_wald, etiket = "exploratory"), "Results/kesif_E4_wald.csv")
e5_cikti <- kesif_tum[grepl("^E5", analiz)]
fwrite(e5_cikti, "Results/kesif_E5_kirilgan_gruplar.csv")
fwrite(e5_cikti, file.path(kesif_fv, "kesif_E5.csv"))
fwrite(kesif_sonuc$E0, "Results/kesif_E0_nufus_ortusme.csv")
fwrite(kesif_sonuc$E0, file.path(kesif_fv, "kesif_E0.csv"))
# hücre düzeyinde ağırlıksız sayım yayımlanmaz: bölümler bütün yetişkinleri kapsadığı için sütun toplamlarından türetilebiliyordu
fwrite(kucuk_maskele(kesif_ek$E0_frek, "n", "yuzde", c("grup", "gida", "A"))[, n := NULL], "Results/kesif_E0_tuketim_sikligi.csv")
fwrite(kesif_ek$E0_frek, file.path(kesif_fv, "kesif_E0_tuketim_sikligi.csv"))
fwrite(e0_frek_fig, file.path(kesif_fv, "kesif_E0_tuketim_sikligi_figur.csv"))
if (!is.null(e0_eurostat)) fwrite(e0_eurostat, file.path(kesif_fv, "kesif_E0_eurostat.csv"))

kj <- function(tb) lapply(split(tb, by = "olcu", keep.by = FALSE), function(x) list(tahmin = round(x$tahmin[1], 4), alt = round(x$alt[1], 4), ust = round(x$ust[1], 4)))
kesif_sayilar <- list(
  etiket = "exploratory",
  not = "Sonuc sonrasi, kesifsel (analysis_plan.md eki, Aralik 2026). Bootstrap: M_boot ilk 2000 sutun, tohum 20251025; farklar eslestirilmis; percentil araliklar.",
  E0 = list(gruplar = kesif_sonuc$E0[bolum != "E0_tuketim", .(bolum, grup, n, temsil_milyon = round(temsil_milyon, 3), pay_yuzde = round(pay_yuzde, 3), A1_yuzde = round(A1_yuzde, 3), A1_alt = round(A1_alt, 3), A1_ust = round(A1_ust, 3), A1_milyon = round(A1_milyon, 3))],
            tuketim = kesif_sonuc$E0[bolum == "E0_tuketim", .(grup, sonuc, A, n, olay, yuzde = round(yuzde, 3), alt = round(alt, 3), ust = round(ust, 3))],
            agirlik_denetimi = e0_dogrulama[, .(kontrol, deger = round(deger, 4))],
            eurostat = if (is.null(e0_eurostat)) list(hesaplanmadi = TRUE, not = as.list(e0_eurostat_not)) else e0_eurostat[, .(grup, n, yuzde = round(yuzde, 3), alt = round(alt, 3), ust = round(ust, 3), AB27_2025)]),
  E1 = list(ana = kj(kesif_sonuc$E1_ana), hane = kj(kesif_sonuc$E1_hane), hane_dislanan = e1_hane_dislanan,
            esdegerlik = e1_esdeger[, .(analiz, marj, birincil, aralik90_icinde)], K2_90 = e1_esdeger[marj == 2, .(analiz, alt90 = round(alt90, 4), ust90 = round(ust90, 4), en_kucuk_marj = round(en_kucuk_marj_surekli, 4))],
            hucre = kesif_hucre_cikti[analiz %in% c("E1_ana", "E1_hane", "E1_D6_plan_kesifsel"), .(analiz, A, B = fcoalesce(as.integer(B), as.integer(B_hane)), n, olay)]),
  E2 = list(C = kj(kesif_sonuc$E2_C), G = kj(kesif_sonuc$E2_G), D = kj(kesif_sonuc$E2_D), M3 = kj(kesif_sonuc$E2_M), gali_kroniksiz_hane = e2_gali_kroniksiz,
            yasli_yuk = kj(kesif_sonuc$E2_65_Y_saglik_yuk), yasli_ilac = kj(kesif_sonuc$E2_65_Y_ilac_yuk)),
  E3 = lapply(c(Y_saglik_yuk = "E3_Y_saglik_yuk", Y_ilac_yuk = "E3_Y_ilac_yuk"), function(a) c(kj(kesif_sonuc[[a]]), list(homojenlik_W = round(kesif_sonuc[[a]]$homojenlik_W[1], 4), homojenlik_p = round(kesif_sonuc[[a]]$homojenlik_p[1], 4), q45_birlesti = kesif_sonuc[[a]]$q45_birlesti[1]))),
  E4 = list(tek = lapply(split(rbindlist(kesif_sonuc[grepl("^E4_tek", names(kesif_sonuc))]), by = c("sonuc", "gosterge")), function(x) kj(x[grepl("^(PD|PR)_", olcu)])),
            karsilikli = lapply(split(rbindlist(kesif_sonuc[grepl("^E4_karsilikli", names(kesif_sonuc))])[grepl("^(PD|PR|PDfark)", olcu)], by = "sonuc"), function(x) kj(x)),
            wald = kesif_ek$E4_wald),
  E5 = lapply(split(rbindlist(kesif_sonuc[grepl("^E5_", names(kesif_sonuc))], fill = TRUE), by = c("grup", "sonuc")), function(x) kj(x)),
  E5_kirilganlik_2_3_birlesti = e5_kir_birlesti,
  sure_dk = round(as.numeric(difftime(Sys.time(), kesif_bas, units = "mins")), 2))
cat("kesif bolumu bitti (dk):", kesif_sayilar$sure_dk, "\n")
