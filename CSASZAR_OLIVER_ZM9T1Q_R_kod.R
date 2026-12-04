# ==============================================================================
#  A pontosság ára: A videóbíró (VAR) hatása a játékidőre és a mérkőzés mint
#  termék minőségére - nemzetközi trendek és a magyar NB I elemzése
#
#  Szakdolgozat, R-melléklet
#  Császár Olivér (Neptun-kód: ZM9T1Q)
#  Budapesti Corvinus Egyetem, Gazdálkodási és menedzsment, 2026
#  Konzulens: Ágoston Kolos Csaba
# ==============================================================================
#
#  A kód a dolgozat 4. fejezetének számításait, táblázatait és ábráit állítja
#  elő, az alfejezetek sorrendjében (4.1-4.5). A bemenő adatok az adatok
#  mappában vannak, a táblázatok az eredmenyek, az ábrák az abrak mappába
#  kerülnek. R 4.3.3-mal ellenőrizve.
#
#  GMI-használat. A kód megírásában a Claude (Anthropic) generatív MI
#  segített, főleg a kódolás közbeni elakadásoknál. Nagyobb szerepe a 4.3
#  különbségek különbsége modelljénél és eseményvizsgálatánál, valamint a 4.4
#  láncszámításánál volt (lásd a dolgozat végén a GMI-táblázatot, G1-G6).
#  A kódot magam futtattam, és az eredményeket a dolgozat számaival egyeztettem.


# ==============================================================================
#  ELŐKÉSZÜLET
# ==============================================================================

# ---- Csomagok (a hiányzókat egyszer telepíti) -------------------------------
csomagok <- c("readr", "ggplot2", "car", "lmtest", "writexl", "scales", "readxl",
              "rstudioapi")
hianyzo  <- csomagok[!csomagok %in% rownames(installed.packages())]
if (length(hianyzo) > 0) install.packages(hianyzo)

library(readr)     # CSV beolvasása
library(ggplot2)   # ábrák
library(car)       # leveneTest(), hccm(), linearHypothesis()
library(lmtest)    # coeftest(), bptest()
library(writexl)   # táblázatok mentése Excelbe
library(scales)    # tengelyfeliratok formázása
library(readxl)    # Excel-táblák visszaolvasása (4.5)

# ---- Munkakönyvtár ------------------------------------------------------------
# RStudióban a kód saját mappáját állítja be munkakönyvtárnak (ahol az adatok
# mappa is van), így a letöltött mappa bárhol lehet a gépen.
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  kod_utvonal <- rstudioapi::getSourceEditorContext()$path
  if (nzchar(kod_utvonal)) setwd(dirname(kod_utvonal))
}
# Ha nem RStudióból fut, itt kézzel is megadható a mappa:
# setwd("C:/.../VAR_szakdolgozat")
if (!dir.exists("adatok")) {
  stop("Nem találom az 'adatok' mappát. A munkakönyvtár legyen a kód mappája ",
       "(RStudióban: Session > Set Working Directory > To Source File Location).")
}
dir.create("eredmenyek", showWarnings = FALSE)
dir.create("abrak", showWarnings = FALSE)

# ---- Közös ábrastílus -----------------------------------------------------------
# Egységes betű, színek és méret a dolgozat összes R-ben készült ábrájához.
szin_sotet   <- "#1F3B5C"   # sötétkék
szin_kozep   <- "#7F9BB8"   # szürkéskék
szin_vilagos <- "#DCE3EB"   # világos szürkéskék
szin_hatter  <- "#F1F4F8"   # nagyon világos (kiemelő sáv)
szin_szurke  <- "#595959"   # feliratok, segédvonalak

betu <- if (.Platform$OS.type == "windows") "serif" else "Liberation Serif"

szam_hu <- function(tizedes = 0.1) {
  label_number(accuracy = tizedes, decimal.mark = ",", big.mark = " ")
}

tema_szakdoga <- function(meret = 10) {
  theme_classic(base_size = meret, base_family = betu) +
    theme(
      axis.line          = element_line(colour = szin_szurke, linewidth = 0.4),
      axis.ticks         = element_line(colour = szin_szurke, linewidth = 0.4),
      axis.text          = element_text(colour = "black"),
      panel.grid.major.y = element_line(colour = szin_vilagos, linewidth = 0.3),
      legend.position    = "bottom",
      legend.title       = element_blank(),
      legend.key.size    = unit(0.4, "cm"),
      strip.background   = element_blank(),
      strip.text         = element_text(face = "bold", size = meret - 0.5),
      plot.margin        = margin(4, 8, 4, 4)
    )
}
theme_set(tema_szakdoga())

# Minden ábra 14 cm széles, 300 dpi-s PNG (ekkora a dolgozatban).
abra_mentes <- function(abra, fajlnev, magassag_cm = 8) {
  if (.Platform$OS.type == "windows") {
    ggsave(file.path("abrak", fajlnev), plot = abra,
           width = 14, height = magassag_cm, units = "cm", dpi = 300, bg = "white")
  } else {
    ggsave(file.path("abrak", fajlnev), plot = abra,
           width = 14, height = magassag_cm, units = "cm", dpi = 300, bg = "white",
           type = "cairo")
  }
}
# ==============================================================================
#  4.1  NEMZETKÖZI IDŐDINAMIKA (K1, K2 - H1, H2)
#  A 2018-as és a 2022-es VB tiszta játékideje StatsBomb-eseményadatokból,
#  az NB I jelzett hosszabbítása és a Premier League összevetése.
# ==============================================================================

# ---- 1. A VB-események beolvasása --------------------------------------------
beolvas <- function(fajl) {
  read_delim(fajl, delim = ";", locale = locale(encoding = "UTF-8"),
             col_types = cols(.default = col_character()))
}
esem <- as.data.frame(rbind(beolvas("adatok/sb_vb2018_esemenyek.csv.gz"),
                            beolvas("adatok/sb_vb2022_esemenyek.csv.gz")))

esem$period            <- as.numeric(esem$period)
esem$index             <- as.numeric(esem$index)
esem$idotartam         <- as.numeric(esem$idotartam)
esem$birtoklas_sorszam <- as.numeric(esem$birtoklas_sorszam)
esem$idotartam[is.na(esem$idotartam)] <- 0   # ha nincs megadva hossz: 0 mp

esem <- esem[esem$period %in% c(1, 2), ]
table(esem$torna)   # események száma tornánként

# ---- 2. Az időbélyegek átváltása másodpercre ---------------------------------
mp_ba <- function(x) {
  darabok <- do.call(rbind, strsplit(x, ":"))   # három oszlop: óra, perc, mp
  as.numeric(darabok[, 1]) * 3600 + as.numeric(darabok[, 2]) * 60 +
    as.numeric(darabok[, 3])
}
esem$t   <- mp_ba(esem$timestamp)   # az esemény kezdete (mp a félidő kezdetétől)
esem$veg <- esem$t + esem$idotartam   # az esemény vége (mp)
esem <- esem[order(esem$match_id, esem$period, esem$index), ]   # időrend

# ---- 3. Bruttó mérkőzésidő és tényleges hosszabbítás -------------------------
felido <- aggregate(t ~ match_id + period, data = esem[esem$tipus == "Half End", ],
                    FUN = max)
felido$hossz_perc <- felido$t / 60 - 45   # tényleges hosszabbítás (perc)
hossz1 <- setNames(felido[felido$period == 1, c("match_id", "hossz_perc")],
                   c("match_id", "hosszabbitas_1f"))
hossz2 <- setNames(felido[felido$period == 2, c("match_id", "hossz_perc")],
                   c("match_id", "hosszabbitas_2f"))
brutto <- aggregate(t ~ match_id, data = felido, FUN = sum)
names(brutto)[2] <- "brutto_mp"
brutto <- merge(merge(brutto, hossz1), hossz2)

# ---- 4. A holtidő meghatározása (3.4 alfejezet) ------------------------------
# Holtidő az 5 mp-nél hosszabb eseménymentes szünet, kivéve, ha a kapus a
# kezében tartja a labdát. A hosszabbításra eső részt külön is számoljuk.
KUSZOB <- 5

nem_jatek <- c("Starting XI", "Half Start", "Half End", "Substitution",
               "Injury Stoppage", "Player Off", "Player On", "Tactical Shift",
               "Bad Behaviour", "Camera On", "Camera off", "Referee Ball-Drop")
p <- esem[!(esem$tipus %in% nem_jatek), ]
p$kulcs <- paste(p$match_id, p$period)   # egy mérkőzés egy félideje

p$halmozott_veg <- ave(p$veg, p$kulcs, FUN = cummax)
p$elozo_veg     <- ave(p$halmozott_veg, p$kulcs, FUN = function(v) c(NA, head(v, -1)))
p$szunet        <- pmax(p$t - p$elozo_veg, 0)   # eseménymentes szünet (mp)

p$uj_birtoklas <- ave(p$birtoklas_sorszam, p$kulcs,
                      FUN = function(v) c(1, as.numeric(v[-1] != head(v, -1)))) == 1
pontrugas <- c("From Throw In", "From Corner", "From Free Kick",
               "From Goal Kick", "From Kick Off")
p$ujrainditas <- p$uj_birtoklas & (p$jatekhelyzet %in% pontrugas)

p$kapus_kezben <- p$tipus == "Goal Keeper" &
  ((p$kapus_tipus %in% c("Shot Saved", "Collected", "Smother", "Save", "Penalty Saved") &
      p$kapus_kimenet %in% c("Success", "Collected Twice", "Won")) |
     (p$kapus_tipus %in% "Keeper Sweeper" & p$kapus_kimenet %in% "Claim"))
p$kapus_kezben[is.na(p$kapus_kezben)] <- FALSE
p$elozo_kapus_kezben <- ave(as.numeric(p$kapus_kezben), p$kulcs,
                            FUN = function(v) c(0, head(v, -1))) == 1

p$szunet_rendes <- pmax(0, pmin(p$t, 2700) - p$elozo_veg)   # 2700 mp előtti rész
p$szunet_rendes[is.na(p$szunet_rendes)] <- 0
p$szunet_rendes <- pmin(p$szunet_rendes, p$szunet)

# ---- 5. Mérkőzésjellemzők a 8. pont regressziójához --------------------------
esem$gol  <- (esem$loves_kimenet %in% "Goal") | (esem$tipus %in% "Own Goal For")
esem$szab <- esem$tipus %in% "Foul Committed"
esem$lap  <- !is.na(esem$szabalytalansag_lap) | !is.na(esem$magatartas_lap)
esem$csere <- esem$tipus %in% "Substitution"
jellemzok <- aggregate(cbind(gol, szab, lap, csere) ~ match_id + torna, data = esem, FUN = sum)

# ---- 6. Tiszta játékidő mérkőzésenként ---------------------------------------
ept_szamol <- function(kuszob) {
  halott <- p$szunet > kuszob & !(p$elozo_kapus_kezben & !p$ujrainditas)
  halott[is.na(halott)] <- FALSE   # a félidő első eseménye előtt
  seged <- data.frame(match_id    = p$match_id,
                      holtido_mp  = p$szunet * halott,
                      holt_rendes = p$szunet_rendes * halott,
                      megszakitas = as.numeric(halott))
  holt <- aggregate(cbind(holtido_mp, holt_rendes, megszakitas) ~ match_id,
                    data = seged, FUN = sum)
  m <- merge(merge(brutto, holt), jellemzok)
  m$brutto_perc   <- m$brutto_mp / 60
  m$holtido_perc  <- m$holtido_mp / 60
  m$ept_perc      <- (m$brutto_mp - m$holtido_mp) / 60
  m$ept_szazalek  <- m$ept_perc / m$brutto_perc * 100
  m$ept_rendes_perc <- (2 * 2700 - m$holt_rendes) / 60
  m$ept_hossz_perc  <- m$ept_perc - m$ept_rendes_perc
  m$hosszabbitas_ossz <- m$hosszabbitas_1f + m$hosszabbitas_2f
  m$megszakitas_hossz_mp <- m$holtido_mp / m$megszakitas   # átlagos megszakítás
  m
}

meccs <- ept_szamol(KUSZOB)
nrow(meccs)   # 128 mérkőzés kell legyen
meccs$torna <- factor(meccs$torna, levels = c("VB 2018", "VB 2022"))

write.csv2(meccs, "eredmenyek/4_1_ept_merkozesenkent.csv", row.names = FALSE)

aggregate(cbind(gol, szab, lap, csere) ~ torna, data = meccs, FUN = mean)

# ---- 7. Leíró statisztika és kétmintás próbák (4.1. táblázat) ----------------
# Levene-próba, majd t- vagy Welch-próba, ellenőrzésként Mann-Whitney-próba.
# Levene-próba (azonos-e a két torna szórása)
# Kétmintás t-próba (azonos szórásnál)
# Welch-próba (eltérő szórásnál)
# Mann-Whitney-próba (ellenőrzésként)
valtozok <- c(brutto_perc       = "Bruttó mérkőzésidő (perc)",
              hosszabbitas_1f   = "Tényleges hosszabbítás, 1. félidő (perc)",
              hosszabbitas_2f   = "Tényleges hosszabbítás, 2. félidő (perc)",
              ept_perc          = "Tiszta játékidő (perc)",
              ept_rendes_perc   = "  ebből a rendes játékidőben (perc)",
              ept_hossz_perc    = "  ebből a hosszabbításban (perc)",
              ept_szazalek      = "Tiszta játékidő aránya (%)",
              megszakitas       = "Megszakítások száma",
              megszakitas_hossz_mp = "Egy megszakítás átlagos hossza (mp)",
              csere             = "Cserék száma")

tabla <- NULL
for (v in names(valtozok)) {
  x18 <- meccs[[v]][meccs$torna == "VB 2018"]
  x22 <- meccs[[v]][meccs$torna == "VB 2022"]
  lev <- leveneTest(meccs[[v]] ~ meccs$torna)   # H0: azonos szórás
  egyenlo <- lev$`Pr(>F)`[1] >= 0.05
  tp <- t.test(meccs[[v]] ~ meccs$torna, var.equal = egyenlo)
  mw <- wilcox.test(meccs[[v]] ~ meccs$torna, exact = FALSE)
  tabla <- rbind(tabla, data.frame(
    valtozo = valtozok[v],
    atlag_2018 = mean(x18), szoras_2018 = sd(x18),
    atlag_2022 = mean(x22), szoras_2022 = sd(x22),
    kulonbseg  = mean(x22) - mean(x18),
    levene_p   = lev$`Pr(>F)`[1],
    proba      = ifelse(egyenlo, "t-próba", "Welch-próba"),
    t_p        = tp$p.value,
    mann_whitney_p = mw$p.value))
}
rownames(tabla) <- NULL
print(tabla, digits = 3)
write_xlsx(tabla, "eredmenyek/4_1_tabla_vb2018_vb2022.xlsx")

# ---- 7/b. A próbák kézzel számolva, a tiszta játékidő arányán ----------------
y  <- meccs$ept_szazalek
x1 <- y[meccs$torna == "VB 2018"]; n1 <- length(x1)   # 64
x2 <- y[meccs$torna == "VB 2022"]; n2 <- length(x2)   # 64

z <- abs(y - ave(y, meccs$torna, FUN = median))
lev_kezi <- anova(lm(z ~ meccs$torna))
c(F_kezi = lev_kezi$`F value`[1], p_kezi = lev_kezi$`Pr(>F)`[1])
leveneTest(y ~ meccs$torna)   # ugyanaz az F és p

sp2 <- ((n1 - 1) * var(x1) + (n2 - 1) * var(x2)) / (n1 + n2 - 2)
t_kezi <- (mean(x2) - mean(x1)) / sqrt(sp2 * (1/n1 + 1/n2))
c(t = t_kezi, df = n1 + n2 - 2, p = 2 * (1 - pt(abs(t_kezi), n1 + n2 - 2)))
t.test(y ~ meccs$torna, var.equal = TRUE)   # t előjele fordított: 2018 - 2022
summary(lm(ept_szazalek ~ torna, data = meccs))$coefficients

se_w  <- sqrt(var(x1)/n1 + var(x2)/n2)
t_w   <- (mean(x2) - mean(x1)) / se_w
df_w  <- se_w^4 / ((var(x1)/n1)^2/(n1 - 1) + (var(x2)/n2)^2/(n2 - 1))
c(t = t_w, df = df_w, p = 2 * (1 - pt(abs(t_w), df_w)))
t.test(y ~ meccs$torna, var.equal = FALSE)

r  <- rank(y)   # közös rangsor (1...128)
R1 <- sum(r[meccs$torna == "VB 2018"])   # a 2018-as rangok összege
W  <- R1 - n1 * (n1 + 1) / 2   # hány párban nagyobb a 2018-as
W
wilcox.test(y ~ meccs$torna, exact = FALSE)$statistic   # ugyanaz a W
1 - W / (n1 * n2)

# ---- 8. Regresszió a mérkőzésjellemzők kiszűrésére ---------------------------
m1 <- lm(ept_perc ~ torna + gol + szab + lap, data = meccs)
m2 <- lm(ept_perc ~ torna + gol + szab + lap + csere, data = meccs)
summary(m1)
summary(m2)

white_teszt <- function(m) {
  d <- m$model
  d$e2 <- m$residuals^2
  if ("csere" %in% names(d)) {
    seged <- lm(e2 ~ torna + gol + szab + lap + csere +
                  I(gol^2) + I(szab^2) + I(lap^2) + I(csere^2), data = d)
  } else {
    seged <- lm(e2 ~ torna + gol + szab + lap + I(gol^2) + I(szab^2) + I(lap^2), data = d)
  }
  R2 <- summary(seged)$r.squared
  df <- length(coef(seged)) - 1
  c(LM = nrow(d) * R2, df = df, p = 1 - pchisq(nrow(d) * R2, df))
}
white_teszt(m1)
white_teszt(m2)
bptest(m1, studentize = TRUE)   # Koenker-féle BP-teszt, H0: homoszkedaszticitás
bptest(m2, studentize = TRUE)
coeftest(m1, vcov = hccm(m1))
coeftest(m2, vcov = hccm(m2))
vif(m2)   # multikollinearitás: 2 alatt alacsony

regr <- rbind(
  data.frame(modell = "kontrollok csere nélkül", valtozo = rownames(coeftest(m1, vcov = hccm(m1))),
             unclass(coeftest(m1, vcov = hccm(m1)))[, c(1, 2, 4)]),
  data.frame(modell = "kontrollok cserével", valtozo = rownames(coeftest(m2, vcov = hccm(m2))),
             unclass(coeftest(m2, vcov = hccm(m2)))[, c(1, 2, 4)]))
names(regr)[3:5] <- c("beta", "robusztus_se", "p")
rownames(regr) <- NULL
write_xlsx(regr, "eredmenyek/4_1_regresszio_ept.xlsx")

# ---- 9. Érzékenységvizsgálat más holtidő-küszöbökkel -------------------------
erzekenyseg <- NULL
for (k in c(3, 4, 5, 6, 8, 10)) {
  m <- ept_szamol(k)
  atl <- aggregate(cbind(ept_perc, ept_szazalek, megszakitas) ~ torna, data = m, FUN = mean)
  erzekenyseg <- rbind(erzekenyseg, data.frame(
    kuszob_mp = k,
    ept_2018 = atl$ept_perc[1], ept_2022 = atl$ept_perc[2],
    szazalek_2018 = atl$ept_szazalek[1], szazalek_2022 = atl$ept_szazalek[2],
    megszakitas_2018 = atl$megszakitas[1], megszakitas_2022 = atl$megszakitas[2]))
}
erzekenyseg$kulonbseg_perc <- erzekenyseg$ept_2022 - erzekenyseg$ept_2018
erzekenyseg$kulonbseg_szp  <- erzekenyseg$szazalek_2022 - erzekenyseg$szazalek_2018
round(erzekenyseg, 2)
write_xlsx(round(erzekenyseg, 2), "eredmenyek/4_1_erzekenyseg_kuszob.xlsx")

# ---- 10. A kamerakiesések szerepe 2018-ban -----------------------------------
kamera <- esem[esem$tipus %in% c("Camera off", "Camera On"), c("match_id", "period", "t", "tipus")]
halott5 <- p$szunet > KUSZOB & !(p$elozo_kapus_kezben & !p$ujrainditas)
halott5[is.na(halott5)] <- FALSE
hsz <- p[halott5, c("match_id", "period", "elozo_veg", "t")]   # holtidő-szakaszok
atfedes_mp <- 0
for (kk in unique(paste(kamera$match_id, kamera$period))) {
  k <- kamera[paste(kamera$match_id, kamera$period) == kk, ]
  h <- hsz[paste(hsz$match_id, hsz$period) == kk, ]
  ki <- NA
  for (i in seq_len(nrow(k))) {
    if (k$tipus[i] == "Camera off") {
      ki <- k$t[i]
    } else if (!is.na(ki)) {   # "Camera On": vége a kiesett szakasznak
      be <- k$t[i]
      atfedes_mp <- atfedes_mp + sum(pmax(0, pmin(h$t, be) - pmax(h$elozo_veg, ki)))
      ki <- NA
    }
  }
}
kamera_perc <- atfedes_mp / 64 / 60   # perc / mérkőzés (2018)
kamera_perc
ept_also_kulonbseg <- tabla$kulonbseg[tabla$valtozo == "Tiszta játékidő (perc)"] - kamera_perc
ept_also_kulonbseg
atl18 <- colMeans(meccs[meccs$torna == "VB 2018", c("ept_perc", "brutto_perc")])
atl22 <- colMeans(meccs[meccs$torna == "VB 2022", c("ept_perc", "brutto_perc")])
szp_also <- atl22["ept_perc"] / atl22["brutto_perc"] * 100 -
  (atl18["ept_perc"] + kamera_perc) / atl18["brutto_perc"] * 100
szp_also

# ---- 11. 4.1. ábra -----------------------------------------------------------
hosszu <- rbind(
  data.frame(torna = meccs$torna, mutato = "Bruttó mérkőzésidő (perc)", ertek = meccs$brutto_perc),
  data.frame(torna = meccs$torna, mutato = "Tiszta játékidő (perc)",    ertek = meccs$ept_perc),
  data.frame(torna = meccs$torna, mutato = "Tiszta játékidő aránya (%)", ertek = meccs$ept_szazalek))
hosszu$mutato <- factor(hosszu$mutato, levels = c("Bruttó mérkőzésidő (perc)",
                                                  "Tiszta játékidő (perc)",
                                                  "Tiszta játékidő aránya (%)"))
set.seed(2026)
abra_41 <- ggplot(hosszu, aes(x = torna, y = ertek, fill = torna)) +
  geom_boxplot(width = 0.55, outlier.shape = NA, colour = szin_szurke, linewidth = 0.35) +
  geom_jitter(width = 0.12, size = 0.6, alpha = 0.5, colour = "black") +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2,
               fill = "white", colour = "black") +
  facet_wrap(~ mutato, scales = "free_y") +
  scale_fill_manual(values = c("VB 2018" = szin_kozep, "VB 2022" = szin_sotet)) +
  scale_y_continuous(labels = szam_hu(1), breaks = seq(0, 120, 5)) +
  labs(x = NULL, y = NULL) +
  theme(legend.position = "none")
if (interactive()) print(abra_41)   # RStudióban megjeleníti
abra_mentes(abra_41, "abra_4-1_vb2018_vb2022_jatekido.png", magassag_cm = 7.5)

# ---- 12. Az NB I jelzett hosszabbítása idényenként (MLSZ JB) -----------------
jb <- read.csv2("adatok/mlsz_jb_idenyadatok_nbi.csv")
nb <- jb[!is.na(jb$hosszabbitas_1f_perc), c("ideny", "hosszabbitas_1f_perc", "hosszabbitas_2f_perc")]
nb$ossz   <- nb$hosszabbitas_1f_perc + nb$hosszabbitas_2f_perc
nb$var    <- nb$ideny >= "2021/22"   # VAR-os idény (szövegként is jól rendez)
nb$pontos <- nb$ideny >= "2023/24"   # pontos hosszabbítás-számítás
nb
sor <- function(i) nb[nb$ideny == i, ]

# ---- 12/a. A VAR bevezetése (2020/21 és 2021/22) -----------------------------
v0 <- sor("2020/21"); v1 <- sor("2021/22")
var_hatas <- data.frame(
  felido   = c("1. félidő", "2. félidő", "összesen"),
  elotte   = c(v0$hosszabbitas_1f_perc, v0$hosszabbitas_2f_perc, v0$ossz),
  utana    = c(v1$hosszabbitas_1f_perc, v1$hosszabbitas_2f_perc, v1$ossz))
var_hatas$valtozas_perc     <- var_hatas$utana - var_hatas$elotte
var_hatas$valtozas_szazalek <- (var_hatas$utana / var_hatas$elotte - 1) * 100
var_hatas

# ---- 12/b. A pontos hosszabbítás-számítás a VAR-os idényeken belül -----------
nbv  <- nb[nb$var, ]   # 2021/22-2025/26
alap <- sor("2022/23")   # a szabály előtti idény
nb$valt_ossz_perc <- nb$ossz - alap$ossz   # változás 2022/23-hoz
nb$valt_ossz_szaz <- (nb$ossz / alap$ossz - 1) * 100
nb$valt_1f_szaz   <- (nb$hosszabbitas_1f_perc / alap$hosszabbitas_1f_perc - 1) * 100
nb$valt_2f_szaz   <- (nb$hosszabbitas_2f_perc / alap$hosszabbitas_2f_perc - 1) * 100
elotte <- colMeans(nbv[!nbv$pontos, c("hosszabbitas_1f_perc", "hosszabbitas_2f_perc", "ossz")])
utana  <- colMeans(nbv[nbv$pontos,  c("hosszabbitas_1f_perc", "hosszabbitas_2f_perc", "ossz")])
rbind(elotte, utana, kulonbseg = utana - elotte)
nb$masodik_arany <- nb$hosszabbitas_2f_perc / nb$ossz * 100
data.frame(ideny = nb$ideny, round(nb[, c("ossz", "valt_ossz_perc", "valt_ossz_szaz",
                                          "valt_1f_szaz", "valt_2f_szaz", "masodik_arany")], 2))

# ---- 12/c. A két lépcső együtt, 2020/21-től 2025/26-ig (4.2. ábra) -----------
c(teljes_novekedes = sor("2025/26")$ossz - v0$ossz,
  szazalek = (sor("2025/26")$ossz / v0$ossz - 1) * 100)
write_xlsx(nb, "eredmenyek/4_1_nbi_jelzett_hosszabbitas.xlsx")

nb_hosszu <- rbind(
  data.frame(ideny = nb$ideny, felido = "1. félidő", perc = nb$hosszabbitas_1f_perc),
  data.frame(ideny = nb$ideny, felido = "2. félidő", perc = nb$hosszabbitas_2f_perc))
nb_hosszu$felido <- factor(nb_hosszu$felido, levels = c("2. félidő", "1. félidő"))
abra_42 <- ggplot(nb_hosszu, aes(x = ideny, y = perc, fill = felido)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = format(round(perc, 2), nsmall = 2, decimal.mark = ",")),
            position = position_stack(vjust = 0.5), family = betu, size = 2.8,
            colour = ifelse(nb_hosszu$felido == "2. félidő", "white", "black")) +
  geom_text(data = nb, aes(x = ideny, y = ossz, label = format(round(ossz, 2), nsmall = 2, decimal.mark = ",")),
            inherit.aes = FALSE, vjust = -0.5, family = betu, size = 3.1, fontface = "bold") +
  geom_vline(xintercept = c(1.5, 3.5), linetype = "dashed", colour = szin_szurke, linewidth = 0.4) +
  annotate("text", x = 1.55, y = 8.9, hjust = 0, family = betu, size = 2.8,
           label = "VAR", colour = szin_szurke) +
  annotate("text", x = 3.55, y = 8.9, hjust = 0, family = betu, size = 2.8,
           label = "pontos hosszabbítás-számítás", colour = szin_szurke) +
  scale_fill_manual(values = c("1. félidő" = szin_kozep, "2. félidő" = szin_sotet),
                    breaks = c("1. félidő", "2. félidő")) +
  scale_y_continuous(labels = szam_hu(1), limits = c(0, 9.3), expand = c(0, 0),
                     breaks = seq(0, 8, 2)) +
  labs(x = NULL, y = "Jelzett hosszabbítás (perc/mérkőzés)")
if (interactive()) print(abra_42)
abra_mentes(abra_42, "abra_4-2_nbi_jelzett_hosszabbitas.png", magassag_cm = 7.5)

# ---- 13. Összevetés a Premier League tiszta játékidejével (Segar, 2025) ------
pl <- data.frame(ideny = c("2021/22", "2022/23", "2023/24", "2024/25", "2025/26*"),
                 ept_perc = c(54 + 45/60, 54 + 49/60, 58 + 11/60, 56 + 59/60, 55 + 0/60))
pl$valt_2022_23_hoz <- pl$ept_perc - pl$ept_perc[2]
pl   # * 2025/26: az első hét forduló átlaga
(pl$ept_perc[4] - pl$ept_perc[2]) / (pl$ept_perc[3] - pl$ept_perc[2]) * 100   # PL
(sor("2024/25")$ossz - sor("2022/23")$ossz) /
  (sor("2023/24")$ossz - sor("2022/23")$ossz) * 100   # NB I

aggregate(cbind(hosszabbitas_1f, hosszabbitas_2f, hosszabbitas_ossz) ~ torna, data = meccs, FUN = mean)

# ==============================================================================
#  4.2  A VAR MŰKÖDÉSE AZ NB I-BEN
#  Az MLSZ Játékvezetői Bizottságának idényszintű adatai, 2020/21-2025/26.
# ==============================================================================

# ---- 14. A VAR működési mutatói idényenként (4.2. táblázat) ------------------
jb <- read.csv2("adatok/mlsz_jb_idenyadatok_nbi.csv")
str(jb)

var_kor <- jb[!is.na(jb$check_db), ]

MECCS <- 198

all(var_kor$ofr_db + var_kor$kozvetlen_db == var_kor$beavatkozas_db)

var_kor$check_meccs <- var_kor$check_db / MECCS   # ellenőrzés / mérkőzés
var_kor$beav_meccs  <- var_kor$beavatkozas_db / MECCS   # beavatkozás / mérkőzés
var_kor$ofr_meccs   <- var_kor$ofr_db / MECCS   # OFR / mérkőzés
var_kor$beav_szazalek <- var_kor$beavatkozas_db / var_kor$check_db * 100
var_kor$check_per_beav <- var_kor$check_db / var_kor$beavatkozas_db
var_kor$ofr_szazalek <- var_kor$ofr_db / var_kor$beavatkozas_db * 100
data.frame(ideny = var_kor$ideny,
           round(var_kor[, c("check_meccs", "beav_meccs", "beav_szazalek",
                             "check_per_beav", "ofr_szazalek")], 2))

ossz <- colSums(var_kor[, c("check_db", "beavatkozas_db", "ofr_db", "kozvetlen_db",
                            "sulyos_hiba_db")])
ossz
ossz_meccs <- MECCS * nrow(var_kor)   # 5 * 198 = 990
c(check_meccs   = ossz[["check_db"]] / ossz_meccs,
  beav_meccs    = ossz[["beavatkozas_db"]] / ossz_meccs,
  beav_szazalek = ossz[["beavatkozas_db"]] / ossz[["check_db"]] * 100,
  ofr_szazalek  = ossz[["ofr_db"]] / ossz[["beavatkozas_db"]] * 100)

(var_kor$check_db[5] / var_kor$check_db[1] - 1) * 100   # ellenőrzések
(var_kor$kozvetlen_db[5] / var_kor$kozvetlen_db[1] - 1) * 100   # közvetlen korrekciók

var_kor$t <- 1:nrow(var_kor)
trend <- lm(check_db ~ t, data = var_kor)
summary(trend)

tabla42 <- data.frame(
  mutato = c("Ellenőrzések (check) száma", "  mérkőzésenként",
             "VAR-beavatkozások száma", "  ebből pályaszéli visszanézés (OFR)",
             "  ebből közvetlen VAR-korrekció", "Beavatkozás mérkőzésenként",
             "Beavatkozás az ellenőrzések %-ában", "OFR aránya a beavatkozásokon belül (%)",
             "Súlyos játékvezetői hibák száma"))
for (i in seq_len(nrow(jb))) {
  sor <- jb[i, ]
  tabla42[[sor$ideny]] <- c(sor$check_db, sor$check_db / MECCS,
                            sor$beavatkozas_db, sor$ofr_db, sor$kozvetlen_db,
                            sor$beavatkozas_db / MECCS,
                            sor$beavatkozas_db / sor$check_db * 100,
                            sor$ofr_db / sor$beavatkozas_db * 100,
                            sor$sulyos_hiba_db)
}
tabla42[["VAR-korszak összesen / átlag"]] <- c(
  ossz[["check_db"]], ossz[["check_db"]] / ossz_meccs,
  ossz[["beavatkozas_db"]], ossz[["ofr_db"]], ossz[["kozvetlen_db"]],
  ossz[["beavatkozas_db"]] / ossz_meccs,
  ossz[["beavatkozas_db"]] / ossz[["check_db"]] * 100,
  ossz[["ofr_db"]] / ossz[["beavatkozas_db"]] * 100,
  mean(var_kor$sulyos_hiba_db))   # súlyos hiba: idényátlag
tabla42
write_xlsx(tabla42, "eredmenyek/4_2_tabla_var_mukodes_nbi.xlsx")

c(nbi = 329 / 990, spitz = 795 / 2195)

# ---- 15. Változott-e a beavatkozási arány? -----------------------------------

# ---- 15/a. Arány konfidencia-intervallummal (binomiális próba) ---------------
ki_tabla <- NULL
for (i in seq_len(nrow(var_kor))) {
  b1 <- binom.test(var_kor$beavatkozas_db[i], var_kor$check_db[i])   # k, n
  b2 <- binom.test(var_kor$ofr_db[i], var_kor$beavatkozas_db[i])   # OFR-arány
  ki_tabla <- rbind(ki_tabla, data.frame(
    ideny = var_kor$ideny[i],
    beav_szazalek = b1$estimate * 100,
    beav_also = b1$conf.int[1] * 100, beav_felso = b1$conf.int[2] * 100,
    ofr_szazalek = b2$estimate * 100,
    ofr_also = b2$conf.int[1] * 100, ofr_felso = b2$conf.int[2] * 100))
}
rownames(ki_tabla) <- NULL
data.frame(ideny = ki_tabla$ideny, round(ki_tabla[, -1], 2))

# ---- 15/b. Azonos-e az arány az öt idényben (khi-négyzet-próba) --------------
kont_beav <- cbind(beavatkozas = var_kor$beavatkozas_db,   # O, 1. oszlop
                   nincs_beav  = var_kor$check_db - var_kor$beavatkozas_db)   # O, 2. oszlop
rownames(kont_beav) <- var_kor$ideny
kont_beav
khi_beav <- chisq.test(kont_beav)   # nincs Yates-korrekció, mert a tábla > 2x2
khi_beav   # X-squared = próbafüggvény, df = 4, p-value
khi_beav$expected   # a várt értékek (E) - mind jóval 5 felett

O <- kont_beav
E <- outer(rowSums(O), colSums(O)) / sum(O)   # sorösszeg * oszlopösszeg / N
X2 <- sum((O - E)^2 / E)
c(X2 = X2, df = 4, p = 1 - pchisq(X2, 4))
sqrt(X2 / (sum(O) * (min(dim(O)) - 1)))

kont_ofr <- cbind(ofr = var_kor$ofr_db, kozvetlen = var_kor$kozvetlen_db)
rownames(kont_ofr) <- var_kor$ideny
khi_ofr <- chisq.test(kont_ofr)
khi_ofr
khi_ofr$expected
c(elso_ketto  = sum(var_kor$ofr_db[1:2]) / sum(var_kor$beavatkozas_db[1:2]) * 100,
  utolso_harom = sum(var_kor$ofr_db[3:5]) / sum(var_kor$beavatkozas_db[3:5]) * 100)

# ---- 15/c. A két időszak OFR-aránya (2 x 2-es tábla) -------------------------
kont_ofr2 <- rbind(elso_ketto   = colSums(kont_ofr[1:2, ]),
                   utolso_harom = colSums(kont_ofr[3:5, ]))
kont_ofr2   # 85/52 és 148/44
khi_ofr2 <- chisq.test(kont_ofr2)
khi_ofr2   # p kb. 0,005 -> H0-t elvetjük
chisq.test(kont_ofr2, correct = FALSE)$p.value   # korrekció nélkül kb. 0,003

# ---- 16. A súlyos játékvezetői hibák csökkenése ------------------------------
hiba <- jb[, c("ideny", "sulyos_hiba_db")]
ALAP <- hiba$sulyos_hiba_db[hiba$ideny == "2020/21"]   # 60: az utolsó VAR nélküli idény
hiba$csokkenes_db <- ALAP - hiba$sulyos_hiba_db   # hány hibával kevesebb
hiba$csokkenes_szazalek <- (1 - hiba$sulyos_hiba_db / ALAP) * 100
hiba$meccsenkent <- hiba$sulyos_hiba_db / MECCS   # hiba / mérkőzés
hiba
mean(var_kor$sulyos_hiba_db)   # VAR-korszak idényátlaga
ALAP - mean(var_kor$sulyos_hiba_db)   # átlagosan ennyivel kevesebb

# ---- 16/a. Lehet-e véletlen a csökkenés (binomiális próba) -------------------
binom.test(60, 60 + 10, p = 0.5)

osszes_hiba <- ALAP + sum(var_kor$sulyos_hiba_db)   # 60 + 69 = 129
b_kor <- binom.test(ALAP, osszes_hiba, p = 1/6)
b_kor
arany <- function(s) ((1 - s) / 5) / s
csokk <- (1 - arany(c(becsles = b_kor$estimate[[1]],
                      also = b_kor$conf.int[1], felso = b_kor$conf.int[2]))) * 100
round(csokk, 1)   # becsült csökkenés (%) és a 95%-os KI két határa

# ---- 17. Az ellenőrzések időtartama 2025/26-ban ------------------------------
idok <- read.csv2("adatok/mlsz_jb_ellenorzesi_idok_2025-26.csv",
                  encoding = "UTF-8")
idok
idok$ofr_per_check <- idok$ofr_mp / idok$ellenorzes_mp
idok
cut(idok$ofr_mp, breaks = c(0, 150, 165, Inf),
    labels = c("tűréshatár alatt", "tűréshatáron belül", "tűréshatár felett"))

# ---- 17/a. Ellenőrzési idők a VAR első évében (2021/22) ----------------------
idok21 <- read.csv2("adatok/mlsz_jb_ellenorzesi_idok_2021-22.csv",
                    encoding = "UTF-8")
ofr21 <- read.csv2("adatok/mlsz_jb_ofr_idok_2021-22.csv", encoding = "UTF-8")
ofr21
ofr21_atlag <- sum(ofr21$db * ofr21$atlag_mp) / sum(ofr21$db)
c(ofr_db = sum(ofr21$db), sulyozott_atlag_mp = ofr21_atlag)   # 52 db, kb. 140,6 mp
osszevet <- merge(idok21, idok[, c("dontes_tipus", "ellenorzes_mp")],
                  by = "dontes_tipus", suffixes = c("_2021_22", "_2025_26"), sort = FALSE)
osszevet$valtozas_mp <- osszevet$ellenorzes_mp_2025_26 - osszevet$ellenorzes_mp_2021_22
osszevet$valtozas_szazalek <- (osszevet$ellenorzes_mp_2025_26 /
                                 osszevet$ellenorzes_mp_2021_22 - 1) * 100
osszevet
ofr_osszevet <- data.frame(
  tipus  = c("Büntető", "Piros lap", "Összes döntés"),
  m21_22 = c(146, 134, ofr21_atlag),
  m25_26 = idok$ofr_mp[match(c("Büntető", "Piros lap", "Összes döntés"), idok$dontes_tipus)])
ofr_osszevet$valtozas_szazalek <- (ofr_osszevet$m25_26 / ofr_osszevet$m21_22 - 1) * 100
ofr_osszevet

# ---- 17/c. Összetételhatás az OFR-átlagban -----------------------------------
ofr_osszevet$valtozas_mp <- ofr_osszevet$m25_26 - ofr_osszevet$m21_22
ofr_osszevet[, c("tipus", "m21_22", "m25_26", "valtozas_mp")]   # +6,3 és +5,0 mp
suly21 <- c(piros = 13, gol = 9, buntet = 30)
m25    <- c(piros = 139.0, gol = 169.9, buntet = 152.3)
sum(suly21 * m25) / sum(suly21)   # kb. 152,0 mp: az összetétel alig számít,

ofr_mp_meccs   <- 52 * 153.3 / MECCS
check_mp_meccs <- 3337 * 31.9 / MECCS
ofr_mp_meccs21   <- sum(ofr21$db * ofr21$atlag_mp) / MECCS
check_mp_meccs21 <- 3986 * 28.2 / MECCS
rbind("2021/22" = c(ofr_mp_meccs = ofr_mp_meccs21, check_perc_meccs = check_mp_meccs21 / 60),
      "2025/26" = c(ofr_mp_meccs = ofr_mp_meccs,   check_perc_meccs = check_mp_meccs / 60))

# ---- 17/b. Az első év további mutatói ----------------------------------------
elso_ev <- read.csv2("adatok/mlsz_jb_elso_ev_2021-22.csv", encoding = "UTF-8")
elso_ev
c(beav_nelkuli_meccs_2021_22 = 65.7,   # %, a bizottság szerint
  beav_nelkuli_meccs_1000 = 71.2)   # %, az első 1000 mérkőzésen (Bacsinszki, 2026)
(54 / 40 - 1) * 100   # gyenge (8 alatti) osztályzatok: +35%

# ---- 18. 4.3. ábra -----------------------------------------------------------
oszlop <- rbind(
  data.frame(ideny = var_kor$ideny, tipus = "Pályaszéli visszanézés (OFR)",
             db = var_kor$ofr_db),
  data.frame(ideny = var_kor$ideny, tipus = "Közvetlen VAR-korrekció",
             db = var_kor$kozvetlen_db))
oszlop$tipus <- factor(oszlop$tipus, levels = c("Közvetlen VAR-korrekció",
                                                "Pályaszéli visszanézés (OFR)"))
oszlop$ideny <- factor(oszlop$ideny, levels = jb$ideny)   # 2020/21 is a tengelyen
hiba$ideny_f <- factor(hiba$ideny, levels = jb$ideny)
beav_ossz <- data.frame(ideny = factor(var_kor$ideny, levels = jb$ideny),
                        db = var_kor$beavatkozas_db)

abra_43 <- ggplot() +
  geom_col(data = oszlop, aes(x = ideny, y = db, fill = tipus), width = 0.6) +
  geom_text(data = beav_ossz, aes(x = ideny, y = db, label = db), vjust = -0.4,
            family = betu, size = 3, colour = szin_sotet) +
  geom_line(data = hiba, aes(x = ideny_f, y = sulyos_hiba_db, group = 1,
                             colour = "Súlyos játékvezetői hiba"), linewidth = 0.7) +
  geom_point(data = hiba, aes(x = ideny_f, y = sulyos_hiba_db,
                              colour = "Súlyos játékvezetői hiba"),
             shape = 21, fill = "white", size = 2.2, stroke = 0.9) +
  geom_text(data = hiba, aes(x = ideny_f, y = sulyos_hiba_db, label = sulyos_hiba_db),
            vjust = 1.9, family = betu, size = 3, fontface = "bold") +
  geom_vline(xintercept = 1.5, linetype = "dashed", colour = szin_szurke, linewidth = 0.4) +
  annotate("text", x = 1.55, y = 92, label = "VAR bevezetése", hjust = 0,
           family = betu, size = 3, colour = szin_szurke) +
  scale_fill_manual(values = c("Pályaszéli visszanézés (OFR)" = szin_sotet,
                               "Közvetlen VAR-korrekció" = szin_kozep),
                    breaks = c("Pályaszéli visszanézés (OFR)", "Közvetlen VAR-korrekció")) +
  scale_colour_manual(values = c("Súlyos játékvezetői hiba" = "black")) +
  scale_x_discrete(limits = jb$ideny) +
  scale_y_continuous(limits = c(0, 97), expand = c(0, 0), breaks = seq(0, 90, 15)) +
  labs(x = NULL, y = "Darab / idény") +
  guides(fill = guide_legend(order = 1), colour = guide_legend(order = 2))
if (interactive()) print(abra_43)
abra_mentes(abra_43, "abra_4-3_nbi_beavatkozasok_sulyos_hibak.png", magassag_cm = 7.5)

# ---- 19. 4.4. ábra -----------------------------------------------------------
tipusok <- c("Gól", "Büntető", "Piros lap", "Személyazonosság", "Összes döntés")
cimkek  <- c("Gól", "Büntető", "Piros lap", "Személy-\nazonosság", "Összes\ndöntés")
idok44 <- rbind(
  data.frame(panel = "Ellenőrzés (check)", ideny = "2021/22", tipus = idok21$dontes_tipus, mp = idok21$ellenorzes_mp),
  data.frame(panel = "Ellenőrzés (check)", ideny = "2025/26", tipus = idok$dontes_tipus,   mp = idok$ellenorzes_mp),
  data.frame(panel = "Pályaszéli visszanézés (OFR)", ideny = "2021/22",
             tipus = c("Gól", "Büntető", "Piros lap", "Összes döntés"),
             mp = c(NA, 146, 134, round(ofr21_atlag, 1))),
  data.frame(panel = "Pályaszéli visszanézés (OFR)", ideny = "2025/26",
             tipus = c("Gól", "Büntető", "Piros lap", "Összes döntés"),
             mp = idok$ofr_mp[match(c("Gól", "Büntető", "Piros lap", "Összes döntés"), idok$dontes_tipus)]))
idok44$tipus <- factor(idok44$tipus, levels = tipusok, labels = cimkek)
idok44$cimke   <- ifelse(is.na(idok44$mp), "", format(idok44$mp, nsmall = 1, decimal.mark = ","))
idok44$cimke_y <- ifelse(is.na(idok44$mp), 0, idok44$mp)
sav <- data.frame(panel = "Pályaszéli visszanézés (OFR)", ymin = 150, ymax = 165)
abra_44 <- ggplot(idok44, aes(x = tipus, y = mp, fill = ideny)) +
  scale_x_discrete() +
  geom_rect(data = sav, aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax),
            inherit.aes = FALSE, fill = szin_vilagos) +
  geom_text(data = data.frame(panel = "Pályaszéli visszanézés (OFR)"),
            aes(x = 4.45, y = 186, label = "szürke sáv: nézői tűréshatár (2:30-2:45)"),
            inherit.aes = FALSE, hjust = 1, family = betu, size = 2.5, colour = szin_szurke) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7, na.rm = TRUE) +
  geom_text(aes(y = cimke_y, label = cimke, group = ideny),
            position = position_dodge(width = 0.75), vjust = -0.4, family = betu, size = 2.4) +
  facet_wrap(~ panel, scales = "free", nrow = 1) +
  scale_fill_manual(values = c("2021/22" = szin_kozep, "2025/26" = szin_sotet)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = NULL, y = "Átlagos időtartam (másodperc)") +
  theme(axis.text.x = element_text(size = 7.5))
if (interactive()) print(abra_44)
abra_mentes(abra_44, "abra_4-4_nbi_ellenorzesi_idok_2021-22_2025-26.png", magassag_cm = 8)

# ==============================================================================
#  4.3  AZ NB I ÉS AZ NB II ÖSSZEVETÉSE (K3 - H3)
#  Különbségek különbsége (DiD), kezelt csoport a VAR-os NB I, kontrollcsoport
#  a VAR nélküli NB II, 2017/18-2025/26.
#  GMI által generált tartalom, a modellek felírása és R-kódja
#  (dolgozat, GMI-táblázat, G4).
# ==============================================================================

# ---- 20. A mérkőzésadatbázis beolvasása és tisztítása (3.2 alfejezet) --------
nb <- as.data.frame(read_delim("adatok/mlsz_nb1_nb2_2017-2026.csv", delim = ";",
                               locale = locale(encoding = "UTF-8"),
                               show_col_types = FALSE))
nrow(nb)   # 4724 sor
table(nb$szezon, nb$liga)   # sorok idényenként és ligánként

# ---- 20/a. Kettős sorok összevonása ------------------------------------------
kulcs <- paste(nb$szezon, nb$liga, nb$fordulo, nb$hazai, nb$vendeg)
kettos <- nb[kulcs %in% kulcs[duplicated(kulcs)],
             c("szezon", "liga", "datum", "hazai", "vendeg", "hazai_gol", "vendeg_gol",
               "sarga_hazai", "sarga_vendeg", "utolso_esemeny_perc")]
kettos   # 8 sor = 4 mérkőzés

nb$torolni <- FALSE   # jelölő oszlop: mely sorokat kell törölni
osszeg_oszlop <- c("sarga_hazai", "sarga_vendeg", "piros_hazai", "piros_vendeg",
                   "csere_hazai", "csere_vendeg", "sarga_90_utan", "csere_90_utan")
for (k in unique(kulcs[duplicated(kulcs)])) {
  sorok <- which(kulcs == k)
  teljes <- sorok[!is.na(nb$hazai_gol[sorok])]   # a végeredményt tartalmazó sor
  resz   <- sorok[is.na(nb$hazai_gol[sorok])]   # a másik (üres vagy félbeszakadt) sor
  nb[teljes, osszeg_oszlop] <- nb[teljes, osszeg_oszlop] + nb[resz, osszeg_oszlop]
  nb$torolni[resz] <- TRUE
}
nb <- nb[!nb$torolni, ]   # a "rész" sorok törlése
nb$torolni <- NULL
nrow(nb)   # 4720 mérkőzés
table(nb$liga, nb$szezon >= "2021/22")   # NB I: 792 + 990, NB II: 1392 + 1546

# ---- 20/b. Zöld asztalon eldöntött mérkőzések kizárása -----------------------
zold <- (nb$szezon == "2020/21" & is.na(nb$golok_percei) & nb$hazai_gol == 3 &
           nb$vendeg_gol == 0 & is.na(nb$utolso_esemeny_perc)) |
        (nb$szezon == "2022/23" & nb$hazai == "BUDAFOKI MTE" &
           nb$vendeg == "HR-RENT KOZÁRMISLENY")
nb$zold_asztal <- zold
nb[nb$zold_asztal, c("szezon", "liga", "hazai", "vendeg", "hazai_gol", "vendeg_gol")]
sum(nb$zold_asztal)   # 5 kell legyen (1 NB I, 4 NB II)

# ---- 21. A változók létrehozása (3.2. táblázat) ------------------------------
nb$sarga   <- nb$sarga_hazai + nb$sarga_vendeg   # sárga lapok
nb$piros   <- nb$piros_hazai + nb$piros_vendeg   # piros lapok
nb$gol     <- nb$hazai_gol + nb$vendeg_gol   # gólok
nb$gol90   <- nb$gol_90_utan   # a 90. perc után szerzett gólok
nb$golkul  <- nb$hazai_gol - nb$vendeg_gol   # hazai gólkülönbség
nb$hazai_pont <- ifelse(nb$hazai_gol > nb$vendeg_gol, 3,
                        ifelse(nb$hazai_gol == nb$vendeg_gol, 1, 0))
nb$csere <- nb$csere_hazai + nb$csere_vendeg   # cserék száma
nb$covid <- as.numeric(nb$szezon %in% c("2019/20", "2020/21"))   # COVID-idény
nb$NBI  <- as.numeric(nb$liga == "NB I")   # kezelt csoport
nb$Utan <- as.numeric(nb$szezon >= "2021/22")   # VAR utáni időszak
nb$VAR <- nb$NBI * nb$Utan   # kezelés = interakció
table(nb$VAR, nb$var_jelen)   # csak az átló lehet kitöltve

fo <- nb[!nb$zold_asztal, ]
nrow(fo)   # 4715 mérkőzés

kimenetek <- c(sarga = "Sárga lap", piros = "Piros lap", gol = "Gól",
               gol90 = "90. perc utáni gól", hazai_pont = "Hazai pont",
               golkul = "Hazai gólkülönbség")

# ---- 22. Leíró statisztika ---------------------------------------------------
# 22/a. Idényátlagok ligánként
idenyatlag <- aggregate(cbind(sarga, piros, gol, gol90, hazai_pont, golkul, csere) ~
                          szezon + liga, data = fo, FUN = mean)
idenyatlag[order(idenyatlag$liga, idenyatlag$szezon), ]

# ---- 22/b. 4.3. táblázat -----------------------------------------------------
fo$csoport <- paste(fo$liga, ifelse(fo$Utan == 1, "VAR után", "VAR előtt"))
csoportok <- c("NB I VAR előtt", "NB I VAR után", "NB II VAR előtt", "NB II VAR után")
tabla43 <- NULL
for (v in c(names(kimenetek), "csere")) {
  atl <- tapply(fo[[v]], fo$csoport, mean)[csoportok]   # csoportátlagok
  sz  <- tapply(fo[[v]], fo$csoport, sd)[csoportok]   # csoportszórások
  nyers_did <- (atl[2] - atl[1]) - (atl[4] - atl[3])
  tabla43 <- rbind(tabla43, data.frame(
    valtozo = ifelse(v == "csere", "Cserék száma", kimenetek[v]),
    nbi_elotte = atl[1], nbi_elotte_sd = sz[1],
    nbi_utan   = atl[2], nbi_utan_sd   = sz[2],
    nbii_elotte = atl[3], nbii_elotte_sd = sz[3],
    nbii_utan   = atl[4], nbii_utan_sd   = sz[4],
    nyers_did = nyers_did))
}
rownames(tabla43) <- NULL
tabla43[, -1] <- round(tabla43[, -1], 3)
tabla43
table(fo$csoport)   # mérkőzésszám a négy csoportban
write_xlsx(tabla43, "eredmenyek/4_3_tabla_leiro.xlsx")

# ---- 23. DiD-regresszió (3.4 alfejezet, (1) egyenlet) ------------------------
did_modell <- function(y, adat, kontroll = "+ csere + covid") {
  lm(as.formula(paste(y, "~ NBI * Utan", kontroll)), data = adat)
}
m_sarga <- did_modell("sarga", fo)
summary(m_sarga)

# ---- 24. Heteroszkedaszticitás és robusztus (HC3) standard hibák -------------
white_kezi <- function(m) {
  X <- model.matrix(m)[, -1, drop = FALSE]   # magyarázók, konstans nélkül
  nem_dummy <- apply(X, 2, function(x) length(unique(x)) > 2)
  Z <- cbind(X, X[, nem_dummy, drop = FALSE]^2)   # + a négyzetek
  e2 <- residuals(m)^2
  R2 <- summary(lm(e2 ~ Z))$r.squared
  n <- length(e2); df <- ncol(Z)
  c(LM = n * R2, df = df, p = 1 - pchisq(n * R2, df))
}
white_kezi(m_sarga)
bptest(m_sarga, studentize = TRUE)
coeftest(m_sarga, vcov = hccm(m_sarga))

b3_kinyer <- function(m, nev = "NBI:Utan") {
  ct <- coeftest(m, vcov = hccm(m))
  c(beta = ct[nev, 1], se = ct[nev, 2], p = ct[nev, 4],
    also = ct[nev, 1] - qnorm(0.975) * ct[nev, 2],   # 95%-os KI alsó határ
    felso = ct[nev, 1] + qnorm(0.975) * ct[nev, 2])   # és felső határ
}

did_eredmeny <- NULL
for (v in names(kimenetek)) {
  m <- did_modell(v, fo)
  b <- b3_kinyer(m)
  alap_atlag <- mean(fo[[v]][fo$NBI == 1 & fo$Utan == 0])
  did_eredmeny <- rbind(did_eredmeny, data.frame(
    valtozo = kimenetek[v], t(b),
    nbi_elotte_atlag = alap_atlag,
    hatas_szazalek = b[["beta"]] / alap_atlag * 100,
    white_p = white_kezi(m)[["p"]],
    bp_p = bptest(m, studentize = TRUE)$p.value,
    R2 = summary(m)$r.squared))
}
rownames(did_eredmeny) <- NULL
data.frame(valtozo = did_eredmeny$valtozo, round(did_eredmeny[, -1], 4))

# ---- 25. Eseményvizsgálat ((2) egyenlet) és Wald-teszt a párhuzamos trendekre ----
fo$szezon_f <- relevel(factor(fo$szezon), ref = "2020/21")
elotte_idenyek <- c("2017/18", "2018/19", "2019/20")
esem_eredmeny <- NULL
wald_eredmeny <- NULL
for (v in names(kimenetek)) {
  m <- lm(as.formula(paste(v, "~ NBI * szezon_f + csere")), data = fo)
  ct <- coeftest(m, vcov = hccm(m))
  sorok <- grep("^NBI:szezon_f", rownames(ct))   # a delta_k együtthatók
  esem_eredmeny <- rbind(esem_eredmeny, data.frame(
    row.names = NULL,   # sorneveket nem kérünk
    valtozo = kimenetek[v],
    szezon = sub("NBI:szezon_f", "", rownames(ct)[sorok]),
    delta = ct[sorok, 1], se = ct[sorok, 2], p = ct[sorok, 4]))
  hipotezis <- paste0("NBI:szezon_f", elotte_idenyek, " = 0")
  w <- linearHypothesis(m, hipotezis, vcov. = hccm(m))
  f2 <- fo[fo$szezon != "2017/18", ]
  f2$szezon_f <- relevel(factor(f2$szezon), ref = "2020/21")
  m2 <- lm(as.formula(paste(v, "~ NBI * szezon_f + csere")), data = f2)
  w2 <- linearHypothesis(m2, paste0("NBI:szezon_f", c("2018/19", "2019/20"), " = 0"),
                         vcov. = hccm(m2))
  wald_eredmeny <- rbind(wald_eredmeny, data.frame(
    valtozo = kimenetek[v], F = w$F[2], df1 = abs(w$Df[2]), p = w$`Pr(>F)`[2],
    p_2017_18_nelkul = w2$`Pr(>F)`[2]))
}
esem_eredmeny <- rbind(esem_eredmeny,
                       data.frame(valtozo = kimenetek, szezon = "2020/21",
                                  delta = 0, se = 0, p = NA))
esem_eredmeny$also  <- esem_eredmeny$delta - qnorm(0.975) * esem_eredmeny$se
esem_eredmeny$felso <- esem_eredmeny$delta + qnorm(0.975) * esem_eredmeny$se
esem_eredmeny <- esem_eredmeny[order(esem_eredmeny$valtozo, esem_eredmeny$szezon), ]
rownames(esem_eredmeny) <- NULL
data.frame(esem_eredmeny[, 1:2], round(esem_eredmeny[, 3:7], 3))
wald_eredmeny
write_xlsx(esem_eredmeny, "eredmenyek/4_3_esemenyvizsgalat.xlsx")
write_xlsx(wald_eredmeny, "eredmenyek/4_3_wald_parhuzamos_trend.xlsx")

# ---- 26. Placebovizsgálat ----------------------------------------------------
elotte <- fo[fo$Utan == 0, ]
elotte$Utan <- as.numeric(elotte$szezon >= "2018/19")   # hamis "VAR után"
placebo_eredmeny <- NULL
for (v in names(kimenetek)) {
  m <- did_modell(v, elotte)
  placebo_eredmeny <- rbind(placebo_eredmeny,
                            data.frame(valtozo = kimenetek[v], t(b3_kinyer(m))))
}
rownames(placebo_eredmeny) <- NULL
data.frame(valtozo = placebo_eredmeny$valtozo, round(placebo_eredmeny[, -1], 4))

elotte2 <- fo[fo$Utan == 0 & fo$szezon != "2017/18", ]
elotte2$Utan <- as.numeric(elotte2$szezon >= "2020/21")   # hamis "VAR után"
placebo2_eredmeny <- NULL
for (v in names(kimenetek)) {
  m <- did_modell(v, elotte2)
  placebo2_eredmeny <- rbind(placebo2_eredmeny,
                             data.frame(valtozo = kimenetek[v], t(b3_kinyer(m))))
}
rownames(placebo2_eredmeny) <- NULL
data.frame(valtozo = placebo2_eredmeny$valtozo, round(placebo2_eredmeny[, -1], 4))

# ---- 27. Robusztussági próbák (4.4. táblázat) --------------------------------
nb$szezon_f <- relevel(factor(nb$szezon), ref = "2020/21")
specifikaciok <- list(
  "A) Alapmodell" = function(v) did_modell(v, fo),
  "B) Idény-dummyk" = function(v) lm(as.formula(paste(v, "~ NBI + szezon_f + NBI:Utan + csere")), data = fo),
  "C) COVID-idények nélkül" = function(v) did_modell(v, fo[fo$covid == 0, ], kontroll = "+ csere"),
  "D) Zöld asztalos mérkőzésekkel" = function(v) did_modell(v, nb),
  "E) A 2017/18-as idény nélkül" = function(v) did_modell(v, fo[fo$szezon != "2017/18", ]),
  "F) Ligánkénti lineáris trenddel" = function(v) did_modell(v, fo, kontroll = "+ csere + covid + t + NBI:t"),
  "G) 2024/25 és 2025/26 nélkül" = function(v) did_modell(v, fo[fo$szezon <= "2023/24", ]))
fo$t <- as.numeric(substr(fo$szezon, 1, 4)) - 2016   # 2017/18 = 1, ..., 2025/26 = 9
robusztus <- NULL
for (s in names(specifikaciok)) {
  for (v in names(kimenetek)) {
    b <- b3_kinyer(specifikaciok[[s]](v))
    robusztus <- rbind(robusztus, data.frame(specifikacio = s, valtozo = kimenetek[v], t(b)))
  }
}
robusztus <- rbind(robusztus,
                   data.frame(specifikacio = "Placebo I (bevezetés: 2018/19)", placebo_eredmeny),
                   data.frame(specifikacio = "Placebo II (bevezetés: 2020/21, 2017/18 nélkül)", placebo2_eredmeny))
rownames(robusztus) <- NULL
data.frame(robusztus[, 1:2], round(robusztus[, 3:7], 4))
write_xlsx(robusztus, "eredmenyek/4_3_did_becslesek_robusztussag.xlsx")
write_xlsx(did_eredmeny, "eredmenyek/4_3_did_alapmodell.xlsx")

csillag <- function(p) ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.1, "*", "")))
robusztus$cella <- paste0(format(round(robusztus$beta, 3), nsmall = 3, decimal.mark = ","),
                          csillag(robusztus$p), " (",
                          format(round(robusztus$se, 3), nsmall = 3, decimal.mark = ","), ")")
tabla44 <- reshape(robusztus[, c("specifikacio", "valtozo", "cella")],
                   idvar = "specifikacio", timevar = "valtozo", direction = "wide")
names(tabla44) <- sub("cella.", "", names(tabla44))
tabla44
write_xlsx(tabla44, "eredmenyek/4_3_tabla44_szoveges.xlsx")

nbi_fo <- fo[fo$liga == "NB I", ]
rbind(sarga_ossz = tapply(nbi_fo$sarga, nbi_fo$szezon, sum),
      piros_ossz = tapply(nbi_fo$piros, nbi_fo$szezon, sum),
      gol_ossz   = tapply(nbi_fo$gol, nbi_fo$szezon, sum))

# ---- 27/b. További ellenőrzések a sárga lapos hatásra ------------------------
s43 <- tabla43[tabla43$valtozo == "Sárga lap", ]
c(nbi_valtozas  = s43$nbi_utan - s43$nbi_elotte,   # kb. -0,25
  nbii_valtozas = s43$nbii_utan - s43$nbii_elotte,   # kb. +0,28
  nyers_did     = s43$nyers_did,   # kb. -0,53
  nbii_resz_szazalek = (s43$nbii_utan - s43$nbii_elotte) / -s43$nyers_did * 100)   # kb. 53%

sarga_ideny <- with(idenyatlag, tapply(sarga, list(szezon, liga), mean))
kul_ideny <- sarga_ideny[, "NB I"] - sarga_ideny[, "NB II"]
round(kul_ideny, 2)

idenyatlag$NBI  <- as.numeric(idenyatlag$liga == "NB I")
idenyatlag$Utan <- as.numeric(idenyatlag$szezon >= "2021/22")
m_ideny <- lm(sarga ~ NBI * Utan, data = idenyatlag)
summary(m_ideny)$coefficients["NBI:Utan", ]   # béta_3 kb. -0,55, p kb. 0,01
confint(m_ideny)["NBI:Utan", ]

ablak <- fo[fo$szezon >= "2018/19" & fo$szezon <= "2022/23", ]
m_ablak <- did_modell("sarga", ablak)
round(coeftest(m_ablak, vcov = hccm(m_ablak))["NBI:Utan", ], 4)   # kb. -0,17, p kb. 0,3

# ---- 28. 4.5. ábra -----------------------------------------------------------
abra45_adat <- rbind(
  data.frame(idenyatlag[, c("szezon", "liga")], mutato = "Sárga lap / mérkőzés", ertek = idenyatlag$sarga),
  data.frame(idenyatlag[, c("szezon", "liga")], mutato = "Gól / mérkőzés", ertek = idenyatlag$gol),
  data.frame(idenyatlag[, c("szezon", "liga")], mutato = "Hazai pont / mérkőzés", ertek = idenyatlag$hazai_pont),
  data.frame(idenyatlag[, c("szezon", "liga")], mutato = "90. perc utáni gól / mérkőzés", ertek = idenyatlag$gol90))
abra45_adat$mutato <- factor(abra45_adat$mutato, levels = unique(abra45_adat$mutato))
abra45_adat$ideny <- factor(substr(abra45_adat$szezon, 3, 7))
abra_45 <- ggplot(abra45_adat, aes(x = ideny, y = ertek, colour = liga, shape = liga, group = liga)) +
  scale_x_discrete() +
  geom_vline(xintercept = 4.5, linetype = "dashed", colour = szin_szurke, linewidth = 0.4) +
  geom_vline(xintercept = 6.5, linetype = "dotted", colour = szin_szurke, linewidth = 0.4) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.6, fill = "white") +
  facet_wrap(~ mutato, scales = "free_y", ncol = 2) +
  scale_colour_manual(values = c("NB I" = szin_sotet, "NB II" = szin_kozep)) +
  scale_shape_manual(values = c("NB I" = 16, "NB II" = 21)) +
  scale_y_continuous(labels = szam_hu(0.01)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7.5))
if (interactive()) print(abra_45)
abra_mentes(abra_45, "abra_4-5_nbi_nbii_idenyatlagok.png", magassag_cm = 11)

# ---- 29. 4.6. ábra -----------------------------------------------------------
abra46_adat <- esem_eredmeny[esem_eredmeny$valtozo %in% c("Sárga lap", "Gól", "Hazai pont", "90. perc utáni gól"), ]
abra46_adat$valtozo <- factor(abra46_adat$valtozo, levels = c("Sárga lap", "Gól", "Hazai pont", "90. perc utáni gól"))
abra46_adat$ideny <- factor(substr(abra46_adat$szezon, 3, 7))
abra46_adat$idoszak <- ifelse(abra46_adat$szezon >= "2021/22", "VAR után", "VAR előtt")
abra_46 <- ggplot(abra46_adat, aes(x = ideny, y = delta, colour = idoszak)) +
  scale_x_discrete() +
  geom_hline(yintercept = 0, colour = szin_szurke, linewidth = 0.4) +
  geom_vline(xintercept = 4.5, linetype = "dashed", colour = szin_szurke, linewidth = 0.4) +
  geom_errorbar(aes(ymin = also, ymax = felso), width = 0.25, linewidth = 0.5) +
  geom_point(size = 1.8) +
  facet_wrap(~ valtozo, scales = "free_y", ncol = 2) +
  scale_colour_manual(values = c("VAR előtt" = szin_kozep, "VAR után" = szin_sotet)) +
  scale_y_continuous(labels = szam_hu(0.01)) +
  labs(x = NULL, y = "Az NB I többlete az NB II-höz képest\n(a 2020/21-es különbséghez viszonyítva)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7.5),
        axis.title.y = element_text(size = 8.5))
if (interactive()) print(abra_46)
abra_mentes(abra_46, "abra_4-6_esemenyvizsgalat.png", magassag_cm = 11)

# ==============================================================================
#  4.4  GAZDASÁGI ÉRTÉKELÉS (K4)
#  A haszon láncszerűen számolva (elkerült hibák, gólegyenérték, pontok,
#  kiesési valószínűség, a bennmaradás értéke), majd összevetés a költséggel.
#  GMI által generált tartalom, a lánc felépítése, a súlyozás és a szimuláció
#  R-kódja (dolgozat, GMI-táblázat, G5).
# ==============================================================================

MECCS <- 198

# ---- 30. Adatok beolvasása (MLSZ JB, saját adatbázis, a VAR költsége) --------
jb    <- read.csv2("adatok/mlsz_jb_idenyadatok_nbi.csv", encoding = "UTF-8")
idok  <- read.csv2("adatok/mlsz_jb_ellenorzesi_idok_2025-26.csv", encoding = "UTF-8")
jb
idok

nb <- as.data.frame(read_delim("adatok/mlsz_nb1_nb2_2017-2026.csv", delim = ";",
                               locale = locale(encoding = "UTF-8"),
                               show_col_types = FALSE))
nb1 <- nb[nb$liga == "NB I" & !is.na(nb$hazai_gol), ]
nrow(nb1)   # 1782 = 9 idény x 198 mérkőzés
table(nb1$szezon)   # minden idényben 198

koltseg <- read.csv2("adatok/mlsz_var_koltseg.csv", encoding = "UTF-8")
koltseg$koltseg_mFt <- koltseg$koltseg_Ft / 1e6   # millió Ft-ban
koltseg
KOLTSEG_TENY <- koltseg$koltseg_mFt[koltseg$tipus == "tény"]
names(KOLTSEG_TENY) <- koltseg$ideny[koltseg$tipus == "tény"]
sum(KOLTSEG_TENY)   # 1587,864 millió Ft (öt idény)
KOLTSEG <- c(pesszimista = max(KOLTSEG_TENY), alap = mean(KOLTSEG_TENY),
             optimista = min(KOLTSEG_TENY))
KOLTSEG   # 380; 317,6; 260 millió Ft

# ---- 31. Az időköltség -------------------------------------------------------
hossz <- jb$hosszabbitas_1f_perc + jb$hosszabbitas_2f_perc
names(hossz) <- jb$ideny
hossz_var <- unname(hossz["2021/22"] - hossz["2020/21"])
hossz_var   # 1,63 perc/mérkőzés
ofr_db  <- jb$ofr_db[jb$ideny == "2025/26"]   # 52 db
ofr_mp  <- idok$ofr_mp[idok$dontes_tipus == "Összes döntés"]   # 153,3 mp
ofr_perc_meccs <- ofr_db * ofr_mp / 60 / MECCS
ofr_perc_meccs   # kb. 0,67 perc = 40 mp/mérkőzés
check_db <- jb$check_db[jb$ideny == "2025/26"]   # 3337 db
check_mp <- idok$ellenorzes_mp[idok$dontes_tipus == "Összes döntés"]   # 31,9 mp
check_perc_meccs <- check_db * check_mp / 60 / MECCS
check_perc_meccs   # kb. 9,0 perc/mérkőzés

idokoltseg <- data.frame(
  mutato = c("Jelzett hosszabbítás többlete (VAR első idénye)",
             "Pályaszéli visszanézések (a játék áll)",
             "Összes ellenőrzés (nagyrészt a játék közben)"),
  perc_merkozes = c(hossz_var, ofr_perc_meccs, check_perc_meccs))
idokoltseg$ora_ideny <- idokoltseg$perc_merkozes * MECCS / 60   # idényenként, órában
idokoltseg

NEZO <- 3539
nezo_ideny <- NEZO * MECCS   # kb. 700 ezer néző/idény
nezo_perc_ofr <- nezo_ideny * ofr_perc_meccs   # a nézők összes VAR-várakozása (néző-perc)
c(nezo_ideny = nezo_ideny, nezo_perc_ofr = nezo_perc_ofr,
  nezo_ora_ofr = nezo_perc_ofr / 60)

# ---- 32. Az elkerült súlyos hibák száma --------------------------------------
ALAP    <- jb$sulyos_hiba_db[jb$ideny == "2020/21"]   # 60
var_kor <- jb[jb$ideny >= "2021/22", ]
elkerult_alap <- ALAP - mean(var_kor$sulyos_hiba_db)
elkerult_alap   # 46,2 hiba/idény

b_kor <- binom.test(ALAP, ALAP + sum(var_kor$sulyos_hiba_db), p = 1/6)
arany <- function(s) ((1 - s) / 5) / s
csokk_ki <- sort(1 - arany(b_kor$conf.int))   # a csökkenés 95%-os KI-je (arány)
round(csokk_ki * 100, 1)   # kb. 67-84%
elkerult <- c(pesszimista = ALAP * csokk_ki[1],   # kb. 40 hiba
              alap        = elkerult_alap,   # 46,2 hiba
              optimista   = ALAP * csokk_ki[2])   # kb. 50 hiba
round(elkerult, 1)

# ---- 33. Egy hiba gólegyenértéke ---------------------------------------------
tipus <- data.frame(
  tipus = c("Büntető", "Gól (jellemzően les)", "Piros lap",
            "Támadásfelépítés szabálytalansága (APP)", "Személyazonosság"),
  arany = c(0.41, 0.33, 0.16, 0.09, 0.01))
sum(tipus$arany)   # 1 (ellenőrzés)

BUNTETO <- c(pesszimista = 0.65, alap = 0.73, optimista = 0.80)
LAMBDA <- mean(c(nb1$hazai_gol, nb1$vendeg_gol))
LAMBDA   # kb. 1,42 gól/csapat/mérkőzés
piros_golertek <- function(hatralevo) {
  LAMBDA * hatralevo * ((1 - exp(-0.64)) + (exp(0.81) - 1))
}
PIROS <- c(pesszimista = piros_golertek(1/6),
           alap        = piros_golertek(1/3),
           optimista   = piros_golertek(1/2))
round(PIROS, 2)   # kb. 0,41 / 0,81 / 1,22 gól

golegyenertek <- function(buntet, piros) {
  sum(tipus$arany * c(buntet, 1, piros, 1, 0))
}
G <- c(pesszimista = golegyenertek(BUNTETO["pesszimista"], PIROS["pesszimista"]),
       alap        = golegyenertek(BUNTETO["alap"],        PIROS["alap"]),
       optimista   = golegyenertek(BUNTETO["optimista"],   PIROS["optimista"]))
round(G, 3)   # kb. 0,75 / 0,84 / 0,94

# ---- 34. Egy gól elmozdulásának hatása az eredményre és a pontokra -----------
d <- nb1$hazai_gol - nb1$vendeg_gol   # gólkülönbség hazai szemszögből
round(prop.table(table(pmin(pmax(d, -3), 3))), 3)   # -3 = "legalább 3-mal kikapott"
p_dontetlen <- mean(d == 0)   # kb. 25%
p_egygolos  <- mean(abs(d) == 1)   # kb. 39% (hazai VAGY vendég nyert 1-gyel)
p_valtozas    <- p_egygolos / 2 + p_dontetlen   # ennyi eséllyel változik az eredmény
pont_karosult <- 2 * p_egygolos / 2 + 1 * p_dontetlen   # a károsult várható pontvesztesége
pont_nyertes  <- 1 * p_egygolos / 2 + 2 * p_dontetlen   # a "nyertes" várható pontnyeresége
round(c(p_valtozas = p_valtozas, pont_karosult = pont_karosult,
        pont_nyertes = pont_nyertes), 3)   # kb. 0,45 / 0,64 / 0,70

pont <- function(lott, kapott) ifelse(lott > kapott, 3, ifelse(lott == kapott, 1, 0))
veszt_hazai_plusz  <- pont(nb1$vendeg_gol, nb1$hazai_gol) - pont(nb1$vendeg_gol, nb1$hazai_gol + 1)
veszt_vendeg_plusz <- pont(nb1$hazai_gol, nb1$vendeg_gol) - pont(nb1$hazai_gol, nb1$vendeg_gol + 1)
mean(c(veszt_hazai_plusz, veszt_vendeg_plusz))   # = pont_karosult

pont_ideny <- tapply(c(veszt_hazai_plusz, veszt_vendeg_plusz),
                     rep(nb1$szezon, 2), mean)
round(pont_ideny, 3)
PONTV <- c(pesszimista = min(pont_ideny), alap = pont_karosult,
           optimista = max(pont_ideny))
round(PONTV, 3)

# ---- 35. Mennyit ér egy pont? Kiesés és pontszám -----------------------------
# 35/a. A végső tabellák (9 idény, 12 csapat)
csapat_meccs <- rbind(
  data.frame(szezon = nb1$szezon, csapat = nb1$hazai,  lott = nb1$hazai_gol,  kapott = nb1$vendeg_gol),
  data.frame(szezon = nb1$szezon, csapat = nb1$vendeg, lott = nb1$vendeg_gol, kapott = nb1$hazai_gol))
csapat_meccs$pont <- pont(csapat_meccs$lott, csapat_meccs$kapott)
tabella <- aggregate(cbind(pont, lott, kapott) ~ szezon + csapat, data = csapat_meccs, FUN = sum)
tabella$gk <- tabella$lott - tabella$kapott
tabella <- tabella[order(tabella$szezon, -tabella$pont, -tabella$gk, -tabella$lott), ]
tabella$helyezes <- ave(tabella$pont, tabella$szezon, FUN = seq_along)
tabella$kieso <- as.integer(tabella$helyezes >= 11)
nrow(tabella); table(tabella$szezon)   # 108 sor, idényenként 12
aggregate(pont ~ kieso, data = tabella, FUN = mean)   # kiesők és bennmaradók átlagpontja

# ---- 35/b. Lineáris valószínűségi modell -------------------------------------
lpm <- lm(kieso ~ pont, data = tabella)
summary(lpm)
lpm_rob <- coeftest(lpm, vcov = hccm(lpm))
lpm_rob
BETA <- -coef(lpm)[["pont"]]   # előjelváltás: pontVESZTÉS -> kiesés NŐ
se_rob <- lpm_rob["pont", "Std. Error"]
t_krit <- qt(0.975, df = lpm$df.residual)
BETA_KI <- c(also = BETA - t_krit * se_rob, felso = BETA + t_krit * se_rob)
round(c(BETA = BETA, BETA_KI), 4)   # kb. 0,017 (0,012-0,022) / pont

# ---- 35/c. Ellenőrzés logit modellel -----------------------------------------
logit <- glm(kieso ~ pont,   # ugyanaz a modell, mint az LPM
             family = binomial(link = "logit"),   # 0/1 y, logisztikus kapcsolófüggvény
             data = tabella)
summary(logit)   # a "pont" sor z- és p-értéke
xb  <- predict(logit, type = "link")   # b0 + b1 x pont minden csapatra
AME <- mean(dlogis(xb)) * coef(logit)[["pont"]]   # átlagos marginális hatás
round(c(AME_logit = -AME, BETA_lpm = BETA), 4)   # kb. 0,027 vs. 0,017

# ---- 35/d. 4.7. ábra ---------------------------------------------------------
racs <- data.frame(pont = seq(min(tabella$pont), max(tabella$pont), length.out = 200))
racs$lpm   <- predict(lpm, newdata = racs)
racs$logit <- predict(logit, newdata = racs, type = "response")
racs_hosszu <- rbind(data.frame(pont = racs$pont, p = racs$lpm,   modell = "Lineáris valószínűségi modell"),
                     data.frame(pont = racs$pont, p = racs$logit, modell = "Logit (ellenőrzés)"))
set.seed(2026)   # a szétszórás (jitter) reprodukálható legyen
abra_47 <- ggplot(tabella, aes(x = pont, y = kieso)) +
  geom_jitter(width = 0, height = 0.03, colour = szin_kozep, size = 1.4, alpha = 0.8) +
  geom_line(data = racs_hosszu, aes(x = pont, y = p, linetype = modell),
            colour = szin_sotet, linewidth = 0.7) +
  scale_linetype_manual(values = c("Lineáris valószínűségi modell" = "solid",
                                   "Logit (ellenőrzés)" = "dashed")) +
  scale_y_continuous(breaks = seq(0, 1, 0.25), labels = szam_hu(0.01)) +
  coord_cartesian(ylim = c(-0.1, 1.1)) +
  labs(x = "Pontszám az idény végén",
       y = "Kiesőhelyen végzett (1) / bennmaradt (0),\nilletve a kiesés becsült valószínűsége")
if (interactive()) print(abra_47)
abra_mentes(abra_47, "abra_4-7_kieses_pontszam.png", magassag_cm = 8)

# ---- 36. A haszon három forgatókönyvben (4.5. táblázat) ----------------------
TAGSAG <- c(pesszimista = 400, alap = 650, optimista = 900)   # millió Ft

haszon_fv <- function(N, G, P, B, V) N * G * P * B * V
BETA_SZ <- c(pesszimista = BETA_KI[["also"]], alap = BETA, optimista = BETA_KI[["felso"]])

forgatokonyv <- data.frame(
  forgatokonyv = c("pesszimista", "alap", "optimista"),
  elkerult_hiba = elkerult, golegyenertek = G, pontveszteseg_gol = PONTV,
  kieses_pont = BETA_SZ, tagsag_mFt = TAGSAG, row.names = NULL)
forgatokonyv$elmozdult_gol   <- forgatokonyv$elkerult_hiba * forgatokonyv$golegyenertek
forgatokonyv$elvett_pont     <- forgatokonyv$elmozdult_gol * forgatokonyv$pontveszteseg_gol
forgatokonyv$kieses_egyenert <- forgatokonyv$elvett_pont * forgatokonyv$kieses_pont
forgatokonyv$haszon_mFt <- with(forgatokonyv,
  haszon_fv(elkerult_hiba, golegyenertek, pontveszteseg_gol, kieses_pont, tagsag_mFt))
forgatokonyv

60 * G[["alap"]] * PONTV[["alap"]] * BETA   # kb. 0,56 kiesés/idény
mean(var_kor$sulyos_hiba_db) * G[["alap"]] * PONTV[["alap"]] * BETA   # kb. 0,13

tabla45 <- data.frame(
  Mutato = c("Elkerült súlyos hibák (db/idény)", "Egy hiba gólegyenértéke (gól)",
             "  ebből: büntető értékesítése (%)", "  ebből: piros lap gólértéke (gól)",
             "A károsult pontvesztesége gólonként (pont)",
             "A kiesés valószínűsége pontonként (%-pont)",
             "Az élvonalbeli tagság értéke (millió Ft)",
             "Tévesen elmozduló gólok (db/idény)", "Tévesen elvett pontok (pont/idény)",
             "Kiesés-egyenérték (kiesés/idény)", "Elkerült téves átrendeződés értéke (millió Ft/idény)",
             "A VAR költsége (millió Ft/idény)", "Haszon/költség arány"),
  rbind(elkerult, G, BUNTETO * 100, PIROS, PONTV, BETA_SZ * 100, TAGSAG,
        forgatokonyv$elmozdult_gol, forgatokonyv$elvett_pont,
        forgatokonyv$kieses_egyenert, forgatokonyv$haszon_mFt,
        KOLTSEG, forgatokonyv$haszon_mFt / KOLTSEG), row.names = NULL)
tabla45[, 2:4] <- round(tabla45[, 2:4], 3)
tabla45
write_xlsx(tabla45, "eredmenyek/4_4_tabla45_forgatokonyvek.xlsx")

# ---- 37. Megtérülési küszöb és viszonyítás -----------------------------------
kuszob <- forgatokonyv$haszon_mFt
names(kuszob) <- forgatokonyv$forgatokonyv
round(kuszob)   # millió Ft/idény
spfl <- 1.2 * c(also = 450, felso = 500)   # millió Ft/idény
spfl   # kb. 540-600 millió Ft
round(kuszob / mean(spfl) * 100)   # a haszon a skót költség hány %-a
kuszob_nezoperc <- kuszob * 1e6 / nezo_perc_ofr   # Ft/néző-perc
round(kuszob_nezoperc)
kuszob_nezo_meccs <- kuszob * 1e6 / nezo_ideny   # Ft/néző/mérkőzés
round(kuszob_nezo_meccs)
TAGSAG[["alap"]] / kuszob[["alap"]]   # kb. 2,3 év várható haszna

kuszob_tabla <- data.frame(forgatokonyv = names(kuszob), haszon_kuszob_mFt = kuszob,
                           spfl_arany_szazalek = kuszob / mean(spfl) * 100,
                           Ft_nezo_merkozes = kuszob_nezo_meccs,
                           Ft_nezoperc_ofr = kuszob_nezoperc, row.names = NULL)
write_xlsx(list(idokoltseg = idokoltseg, kuszob = kuszob_tabla),
           "eredmenyek/4_4_idokoltseg_kuszob.xlsx")

# ---- 37/e. Összevetés a VAR tényleges költségével ----------------------------
osszevetes <- data.frame(forgatokonyv = names(KOLTSEG), haszon_mFt = kuszob,
                         koltseg_mFt = KOLTSEG, arany = kuszob / KOLTSEG,
                         netto_mFt = kuszob - KOLTSEG, row.names = NULL)
osszevetes
arany_ideny <- data.frame(ideny = names(KOLTSEG_TENY), koltseg_mFt = KOLTSEG_TENY,
                          arany_alap = kuszob[["alap"]] / KOLTSEG_TENY, row.names = NULL)
arany_ideny
hiba_ar    <- KOLTSEG[["alap"]] / elkerult[["alap"]]   # kb. 6,9
hiba_ertek <- kuszob[["alap"]]  / elkerult[["alap"]]   # kb. 6,0
c(hiba_ara = hiba_ar, hiba_erteke = hiba_ertek)
MECCS_VAR_5IDENY <- 1050
c(Ft_merkozes  = sum(KOLTSEG_TENY) * 1e6 / MECCS_VAR_5IDENY,   # kb. 1,5 millió Ft
  Ft_klub_ideny = KOLTSEG[["alap"]] * 1e6 / 12)   # kb. 26,5 millió Ft
KOLTSEG[["alap"]] / 12 / TAGSAG[["alap"]] * 100   # kb. 4%
KOLTSEG[["alap"]] / spfl * 100   # kb. 53-59%

# ---- 38. Érzékenységvizsgálat (4.8. ábra) ------------------------------------
alap <- list(N = elkerult[["alap"]], buntet = BUNTETO[["alap"]], piros = PIROS[["alap"]],
             P = PONTV[["alap"]], B = BETA, V = TAGSAG[["alap"]])
haszon_lista <- function(x) haszon_fv(x$N, golegyenertek(x$buntet, x$piros), x$P, x$B, x$V)
haszon_lista(alap)   # = az alap forgatókönyv haszna

parameterek <- list(
  list(nev = "Elkerült súlyos hibák (40,2-50,4 db)",    kulcs = "N",      ertek = elkerult),
  list(nev = "Büntető értékesítése (65-80%)",            kulcs = "buntet", ertek = BUNTETO),
  list(nev = "Piros lap gólértéke (0,41-1,22 gól)",      kulcs = "piros",  ertek = PIROS),
  list(nev = "Pontveszteség gólonként (idényenként)",    kulcs = "P",      ertek = PONTV),
  list(nev = "Kiesés valószínűsége pontonként (95% KI)", kulcs = "B",      ertek = BETA_SZ),
  list(nev = "Az élvonalbeli tagság értéke (400-900 M Ft)", kulcs = "V",   ertek = TAGSAG))
tornado <- do.call(rbind, lapply(parameterek, function(p) {
  also <- alap; also[[p$kulcs]] <- p$ertek[["pesszimista"]]
  felso <- alap; felso[[p$kulcs]] <- p$ertek[["optimista"]]
  data.frame(parameter = p$nev, also = haszon_lista(also), felso = haszon_lista(felso))
}))
tornado$sav <- tornado$felso - tornado$also
tornado <- tornado[order(tornado$sav), ]   # a legszélesebb kerül felülre
tornado$parameter <- factor(tornado$parameter, levels = tornado$parameter)
tornado
write_xlsx(tornado, "eredmenyek/4_4_erzekenyseg.xlsx")

HASZON_ALAP <- haszon_lista(alap)
abra_48 <- ggplot(tornado) +
  scale_y_discrete() +
  annotate("rect", xmin = spfl[["also"]], xmax = spfl[["felso"]], ymin = -Inf, ymax = Inf,
           fill = szin_vilagos) +
  annotate("text", x = mean(spfl), y = 3.5, label = "skót élvonal\nVAR-költsége\n(SPFL, 2022)",
           family = betu, size = 2.6, colour = szin_szurke) +
  annotate("rect", xmin = KOLTSEG[["optimista"]], xmax = KOLTSEG[["pesszimista"]],
           ymin = -Inf, ymax = Inf, fill = "#C0392B", alpha = 0.12) +
  geom_vline(xintercept = KOLTSEG[["alap"]], colour = "#C0392B", linetype = "dashed",
             linewidth = 0.5) +
  geom_segment(aes(x = also, xend = felso, y = parameter, yend = parameter),
               linewidth = 5, colour = szin_kozep) +
  geom_vline(xintercept = HASZON_ALAP, colour = szin_sotet, linewidth = 0.6) +
  geom_label(aes(x = also, y = parameter, label = format(round(also), big.mark = " ")),
             hjust = 1.15, family = betu, size = 2.8, fill = "white",
             label.size = 0, label.padding = unit(0.08, "lines")) +
  geom_label(aes(x = felso, y = parameter, label = format(round(felso), big.mark = " ")),
             hjust = -0.15, family = betu, size = 2.8, fill = "white",
             label.size = 0, label.padding = unit(0.08, "lines")) +
  scale_x_continuous(labels = szam_hu(1), limits = c(0, 650),
                     breaks = seq(0, 600, 100)) +
  labs(x = "A VAR becsült haszna (millió Ft/idény)", y = NULL) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = szin_vilagos, linewidth = 0.3))
if (interactive()) print(abra_48)
abra_mentes(abra_48, "abra_4-8_erzekenyseg_tornado.png", magassag_cm = 7.5)

# ---- 38/b. Más viszonyítási alap a VAR előtti hibaszámra ---------------------
N_also  <- 31 - 7
N_felso <- mean(var_kor$beavatkozas_db) * 0.98
alt_alap <- c(also = N_also, alap = elkerult[["alap"]], felso = N_felso)
round(alt_alap, 1)
round(sapply(alt_alap, function(N) haszon_fv(N, G[["alap"]], PONTV[["alap"]], BETA, TAGSAG[["alap"]])))

# ---- 38/c. Időköltség a tévénézőkkel együtt ----------------------------------
TV <- c(0, 20000, 50000, 100000)
ofr_perc_meccs_b <- nezo_perc_ofr / nezo_ideny   # = 0,67 perc/mérkőzés
kuszob_tv <- kuszob[["alap"]] * 1e6 / ((NEZO + TV) * MECCS * ofr_perc_meccs_b)
data.frame(tevenezo = TV, Ft_nezoperc = round(kuszob_tv))

# ---- 38/d. Ellenőrző szimuláció a téves kiesésekre ---------------------------
set.seed(20261117)
REP <- 2000   # ismétlések száma idényenként és hibaszintenként
gol_esely <- c(BUNTETO[["alap"]], 1, min(PIROS[["alap"]], 1), 1, 0)   # típusonként: mekkora eséllyel lesz gól

kiesok <- function(h, a, hg, vg) {
  hp <- 3 * (hg > vg) + (hg == vg); ap <- 3 * (vg > hg) + (hg == vg)
  pont_cs <- rowsum(c(hp, ap), c(h, a))[, 1]
  gk_cs   <- rowsum(c(hg - vg, vg - hg), c(h, a))[, 1]
  lott_cs <- rowsum(c(hg, vg), c(h, a))[, 1]
  sorrend <- order(-pont_cs, -gk_cs, -lott_cs)
  names(pont_cs)[sorrend[11:12]]   # a 11. és a 12. hely
}
szimulal <- function(N) {
  teves <- NULL   # tévesen kiesők száma ismétlésenként
  for (sz in unique(nb1$szezon)) {
    d <- nb1[nb1$szezon == sz, ]
    k0 <- kiesok(d$hazai, d$vendeg, d$hazai_gol, d$vendeg_gol)   # a tényleges kiesők
    for (r in 1:REP) {
      hg <- d$hazai_gol; vg <- d$vendeg_gol
      n <- rpois(1, N)   # ennyi hiba ebben az idényben
      if (n > 0) {
        m   <- sample(nrow(d), n, replace = TRUE)   # melyik mérkőzésen
        tip <- sample(1:5, n, replace = TRUE, prob = tipus$arany)   # milyen típusú
        gol <- runif(n) < gol_esely[tip]   # elmozdít-e gólt
        hazai_nyer <- runif(n) < 0.5   # melyik csapat a kedvezményezett
        for (i in which(gol)) {
          if (hazai_nyer[i]) hg[m[i]] <- hg[m[i]] + 1 else vg[m[i]] <- vg[m[i]] + 1
        }
      }
      k1 <- kiesok(d$hazai, d$vendeg, hg, vg)
      teves <- c(teves, sum(!(k1 %in% k0)))   # hány kieső "cserélődött ki"
    }
  }
  mean(teves)   # átlagosan ennyi téves kiesés/idény
}
szim <- c(var_nelkul = szimulal(ALAP), var_mellett = szimulal(mean(var_kor$sulyos_hiba_db)))
szim   # kb. 0,36 és kb. 0,15 téves kiesés/idény
szim_kulonbseg <- szim[["var_nelkul"]] - szim[["var_mellett"]]
c(elkerult_teves_kieses = szim_kulonbseg,   # kb. 0,2
  ertek_mFt = szim_kulonbseg * TAGSAG[["alap"]],   # kb. 130-140 millió Ft
  lancszamitas_kieses = forgatokonyv$kieses_egyenert[2])
write_xlsx(list(alternativ_alap = data.frame(alap = names(alt_alap), elkerult_hiba = alt_alap,
                  haszon_mFt = sapply(alt_alap, function(N) haszon_fv(N, G[["alap"]], PONTV[["alap"]], BETA, TAGSAG[["alap"]]))),
                tevenezo = data.frame(tevenezo = TV, Ft_nezoperc = kuszob_tv),
                szimulacio = data.frame(mutato = c("téves kiesés/idény VAR nélkül (60 hiba)",
                                                   "téves kiesés/idény VAR mellett (13,8 hiba)",
                                                   "elkerült téves kiesés/idény", "érték (millió Ft/idény)"),
                                        ertek = c(szim, szim_kulonbseg, szim_kulonbseg * TAGSAG[["alap"]]))),
           "eredmenyek/4_4_kiegeszito_ellenorzesek.xlsx")

# ---- 38/e. A szimuláció összevetése a költséggel -----------------------------
szim_ertek <- szim_kulonbseg * TAGSAG[["alap"]]
c(szimulacio_mFt = szim_ertek, arany = szim_ertek / KOLTSEG[["alap"]])   # kb. 137; 0,43
write_xlsx(list(forgatokonyvek = osszevetes, idenyenkent = arany_ideny,
                szimulacio = data.frame(haszon_mFt = szim_ertek, koltseg_mFt = KOLTSEG[["alap"]],
                                        arany = szim_ertek / KOLTSEG[["alap"]]),
                egyeb = data.frame(mutato = c("egy elkerült hiba ára (M Ft)", "egy elkerült hiba értéke (M Ft)",
                                              "költség mérkőzésenként (M Ft)", "költség klubonként (M Ft/idény)",
                                              "klubonkénti díj a tagság értékének %-ában",
                                              "a skót költség %-a (450 Ft/£)", "a skót költség %-a (500 Ft/£)"),
                                   ertek = c(hiba_ar, hiba_ertek, sum(KOLTSEG_TENY) / MECCS_VAR_5IDENY,
                                             KOLTSEG[["alap"]] / 12, KOLTSEG[["alap"]] / 12 / TAGSAG[["alap"]] * 100,
                                             KOLTSEG[["alap"]] / spfl * 100)),
                koltseg_adat = koltseg),
           "eredmenyek/4_4_koltseg_osszevetes.xlsx")

# ==============================================================================
#  4.5  A HIPOTÉZISEK ÉRTÉKELÉSE (4.6. táblázat)
#  A korábbi pontok eredménytábláiból.
# ==============================================================================

EREDM <- "eredmenyek"
beolvas <- function(fajl) as.data.frame(read_excel(file.path(EREDM, fajl)))

# ---- 39. A korábbi eredmények beolvasása -------------------------------------
vb    <- beolvas("4_1_tabla_vb2018_vb2022.xlsx")
nbi_h <- beolvas("4_1_nbi_jelzett_hosszabbitas.xlsx")
var_m <- beolvas("4_2_tabla_var_mukodes_nbi.xlsx")
did   <- beolvas("4_3_did_becslesek_robusztussag.xlsx")
haszon <- beolvas("4_4_tabla45_forgatokonyvek.xlsx")

# ---- 40. Bizonyítékok hipotézisenként és a 4.6. táblázat ---------------------
santos <- c(also = 1.13, felso = 2.17)   # Santos (2025): a tiszta játékidő arányának
h1_nbi <- nbi_h$ossz[nbi_h$ideny == "2021/22"] - nbi_h$ossz[nbi_h$ideny == "2020/21"]
h1_nbi   # +1,63 perc/mérkőzés

sor <- function(nev) vb[vb$valtozo == nev, ]
h2_vb <- rbind(sor("Bruttó mérkőzésidő (perc)"), sor("Tiszta játékidő (perc)"),
               sor("Tiszta játékidő aránya (%)"))[, c("valtozo", "kulonbseg", "proba", "t_p", "mann_whitney_p")]
h2_vb
pl_elotte <- 54 + 49/60; pl_elso <- 58 + 11/60; pl_2526 <- 55 + 0/60   # perc
c(elso_idenyes_tobblet = pl_elso - pl_elotte,
  megmaradt_2025_26_szazalek = (pl_2526 - pl_elotte) / (pl_elso - pl_elotte) * 100)
elotte <- mean(nbi_h$ossz[nbi_h$ideny %in% c("2021/22", "2022/23")])
utana  <- mean(nbi_h$ossz[nbi_h$ideny %in% c("2023/24", "2024/25", "2025/26")])
c(elotte = elotte, utana = utana, kulonbseg = utana - elotte)   # 5,92 -> 7,10 (+1,18)

valodi <- did[!grepl("Placebo", did$specifikacio), ]
sarga  <- valodi[valodi$valtozo == "Sárga lap", c("specifikacio", "beta", "p")]
sarga
c(szignifikans = sum(sarga$p < 0.05), osszes = nrow(sarga))   # 6 a 7-ből
range(sarga$beta[sarga$p < 0.05])   # -0,74 ... -0,43
did[did$valtozo == "Gól" & grepl("Placebo II", did$specifikacio), c("beta", "p")]
did[did$specifikacio == "A) Alapmodell" & did$valtozo %in% c("Hazai pont", "Hazai gólkülönbség"),
    c("valtozo", "beta", "p")]

haszon[haszon$Mutato == "Elkerült téves átrendeződés értéke (millió Ft/idény)", ]
haszon[haszon$Mutato %in% c("A VAR költsége (millió Ft/idény)", "Haszon/költség arány"), ]
var_m[var_m$mutato == "Súlyos játékvezetői hibák száma", ]

tabla46 <- data.frame(
  Hipotezis = c("H1", "H2", "H3", "K4"),
  Ertekeles = c("részben alátámasztott (NB I: saját adat; arány: csak irodalom)",
                "részben alátámasztott (1. rész: saját adat; tartósság: csak PL)",
                "részben alátámasztott (sárga lap: oka bizonytalan)",
                "megválaszolva (nincs hipotézis); a kiesési csatornán nem térül meg"),
  Fo_szam = c(sprintf("irodalom: -%.2f...-%.2f %%-pont; NB I hosszabbítás +%.2f perc",
                      santos["also"], santos["felso"], h1_nbi),
              sprintf("VB: bruttó +%.1f, tiszta +%.1f perc, arány +%.1f %%-pont; PL: visszarendeződés",
                      h2_vb$kulonbseg[1], h2_vb$kulonbseg[2], h2_vb$kulonbseg[3]),
              sprintf("sárga lap: %d/%d specifikációban szignifikáns (%.2f...%.2f)",
                      sum(sarga$p < 0.05), nrow(sarga), min(sarga$beta), max(sarga$beta[sarga$p < 0.05])),
              sprintf("elkerült téves átrendeződés: %.0f (%.0f-%.0f) millió Ft/idény; költség: átl. %.0f (%.0f-%.0f) millió Ft/idény",
                      haszon$alap[11], haszon$pesszimista[11], haszon$optimista[11],
                      haszon$alap[12], haszon$optimista[12], haszon$pesszimista[12])))
tabla46
write_xlsx(tabla46, file.path(EREDM, "4_5_tabla46_hipotezisek.xlsx"))

sessionInfo()
