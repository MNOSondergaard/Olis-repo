# OLA 3 - Opgave 1

library(dkstat)


#### Opgave 1.1 – Kombinationsalgoritme i R ####
#Lav alle kombinationer af de 12 spørgsmål i forbrugerundersøgelsen af DST. I skal bruge data fra 1.
#kvartal 2000 til og med 3. kvartal 2025.

#KONKLUSION: 11 spørgsmål giver 2^11 - 1 = 2.047 kombinationer. F11 er taget ud, fordi DST stoppede den i april 2025.
#Vi bruger de nyeste data, så perioden går til og med det seneste hele kvartal i stedet for 2025K3

#Forbrugertilliden (FORV1) kommer månedligt, så den skal laves om til kvartaler
forv_meta <- dst_meta(table = "FORV1", lang = "da")

#Vi henter alle indikatorer og alle måneder
FTIALLEINDI <- dst_get_data(
  table = "FORV1",
  query = list(INDIKATOR = "*", Tid = "*"),
  meta_data = forv_meta,
  lang = "da"
)

#Seneste hele kvartal er den seneste måned, der er marts, juni, september eller december
kvartal_slut <- max(FTIALLEINDI$TID[format(FTIALLEINDI$TID, "%m") %in% c("03", "06", "09", "12")])
kvartal_slut

#F1 er den samlede indikator, og F11 stopper i april 2025, så de tager vi ud
#Vi tager kun måneder fra 2000 og frem og kun hele kvartaler
FTIALLEINDI_11_spg <- FTIALLEINDI[!grepl("^F11|^F1 ", FTIALLEINDI$INDIKATOR), ]
FTIALLEINDI_11_spg <- FTIALLEINDI_11_spg[FTIALLEINDI_11_spg$TID >= as.Date("2000-01-01") &
                                          FTIALLEINDI_11_spg$TID <= kvartal_slut, ]

#Vi laver måneder om til kvartaler
#Første måned i hvert kvartal bruges til navnet, fx 2000K1
maaneder <- sort(unique(FTIALLEINDI_11_spg$TID))
foerste_maaned <- maaneder[seq(1, length(maaneder), by = 3)]

df_kvartal <- data.frame(kvartal = paste0(format(foerste_maaned, "%Y"), "K",
                                          (as.numeric(format(foerste_maaned, "%m")) - 1) %/% 3 + 1))

#Hvert spørgsmål får sin egen kolonne. Gennemsnittet af tre måneder giver kvartalet
for (i in unique(FTIALLEINDI_11_spg$INDIKATOR)) {
  df_spm <- FTIALLEINDI_11_spg[FTIALLEINDI_11_spg$INDIKATOR == i, ]
  df_spm <- df_spm[order(df_spm$TID), ]
  df_kvartal[[i]] <- colMeans(matrix(df_spm$value, nrow = 3))
}

#Kortere navne: "F2 Familiens økonomiske ..." bliver til "F2"
names(df_kvartal) <- c("kvartal", sub(" .*", "", names(df_kvartal)[-1]))

#Rækkefølgen her bestemmer navnene på kombinationerne (fx F4.F9.F7.F10.F12.F13)
col_names <- c("F2", "F3", "F4", "F5", "F9", "F6", "F7", "F8", "F10", "F12", "F13")
df_kvartal <- df_kvartal[, c("kvartal", col_names)]
dim(df_kvartal)
tail(df_kvartal$kvartal, 1)

#F6 og F8 vendes, så en høj værdi altid er godt for forbruget
#F7 vendes ikke
df_kvartal$F6 <- df_kvartal$F6 * -1
df_kvartal$F8 <- df_kvartal$F8 * -1

#Alle kombinationer af de 11 spørgsmål: 2^11 - 1 = 2047
kombi_index <- unlist(lapply(1:11, function(k) combn(11, k, simplify = FALSE)), recursive = FALSE)
length(kombi_index)

X_kvartal <- as.matrix(df_kvartal[, col_names])

#Hver kombination er gennemsnittet af de spørgsmål, der er med i den
samlet_indikator_df_combi <- as.data.frame(
  sapply(kombi_index, function(idx) rowMeans(X_kvartal[, idx, drop = FALSE]))
)

#Navnet viser hvilke spørgsmål der er med, fx F4.F9.F7.F10.F12.F13
names(samlet_indikator_df_combi) <- sapply(kombi_index, function(idx) paste(col_names[idx], collapse = "."))
dim(samlet_indikator_df_combi)


#### Opgave 1.2 – R2 og forbrugertillidsindikatorer ####
#Hvad er R2for den indikatorer, der bedst forklarer variationen i den kvartalsvise årlige realvækst i
#husholdningernes forbrugsudgift? Diskutér om denne indikator er bedre end DI’s
#forbrugertillidsindikator. (Hint: se jeres besvarelse af opgave 2 i 2. OLA i flow 1 og opstil en tabel,
#der sammenligner de to indikatorer1)

#KONKLUSION: Vinderen er F4.F9.F7.F10.F12.F13 med R² = 0,503. DI-FTI (F2.F4.F9.F10) har R² = 0,372,
#så vores indikator forklarer ca. 13 procentpoint mere af variationen i forbruget

#Y er årlig realvækst i husholdningernes forbrugsudgift
nkh1_meta <- dst_meta(table = "NKH1", lang = "da")
df_forbrug <- dst_get_data(table = "NKH1",
                           TRANSAKT = "P.31 Husholdningernes forbrugsudgifter",
                           PRISENHED = "2020-priser, kædede værdier",
                           SÆSON = "Sæsonkorrigeret",
                           Tid = "*", meta_data = nkh1_meta, lang = "da")
df_forbrug <- df_forbrug[order(df_forbrug$TID), ]

#Forbruget laves om til en tidsserie. Væksten er i forhold til samme kvartal året før
ts_forbrug <- ts(df_forbrug$value, start = c(1990, 1), frequency = 4)
vaekst <- (exp(diff(log(as.numeric(ts_forbrug)), lag = 4)) - 1) * 100
ts_realvaekst <- window(ts(vaekst, start = c(1991, 1), frequency = 4), start = c(2000, 1))

df_vaekst_kvartal <- data.frame(kvartal = as.numeric(time(ts_realvaekst)),
                                realvaekst = as.numeric(ts_realvaekst))

#Y og X skal have lige mange kvartaler. Vi bruger de kvartaler, hvor begge findes
n_y <- min(nrow(df_vaekst_kvartal), nrow(df_kvartal))
df_vaekst_kvartal <- df_vaekst_kvartal[1:n_y, ]
y <- df_vaekst_kvartal$realvaekst
n_y

samlet_indikator_forbrug <- cbind(df_vaekst_kvartal, samlet_indikator_df_combi[1:n_y, ])
kombinationer <- names(samlet_indikator_df_combi)

#En regression pr. kombination: væksten forklaret af kombinationens gennemsnit
modeller <- lapply(kombinationer, function(k) lm(y ~ samlet_indikator_forbrug[[k]]))

df_r2 <- data.frame(kombination = kombinationer,
                    r2     = sapply(modeller, function(m) summary(m)$r.squared),
                    adj_r2 = sapply(modeller, function(m) summary(m)$adj.r.squared),
                    RSS    = sapply(modeller, function(m) sum(resid(m)^2)))

#Top 10 efter R²
head(df_r2[order(-df_r2$r2), ], 10)

#Vores bedste indikator og DI-FTI
bedste <- df_r2[which.max(df_r2$r2), ]
di     <- df_r2[df_r2$kombination == "F2.F4.F9.F10", ]
vinder <- bedste$kombination
vinder

x_vores <- samlet_indikator_forbrug[[vinder]]
x_di    <- samlet_indikator_forbrug[["F2.F4.F9.F10"]]

df_sammenligning <- data.frame(
  indikator   = c("Vores bedste", "DI-FTI"),
  kombination = c(bedste$kombination, di$kombination),
  r2          = c(bedste$r2, di$r2),
  RSS         = c(bedste$RSS, di$RSS),
  korrelation = c(cor(x_vores, y), cor(x_di, y))
)
df_sammenligning

#Med én forklarende variabel er R² lig korrelationen i anden
df_sammenligning$korrelation^2

#Figur 1: faktisk vækst og de to indikatorers gæt
#KONKLUSION: Indikatorerne følger faldene i 2009 og 2022-23, men rammer ikke toppene i 2005 og 2021
kvartal <- df_vaekst_kvartal$kvartal

par(mar = c(4.5, 4.5, 4.5, 1))
plot(kvartal, y, type = "l", lwd = 2.5, col = "grey60",
     xlab = "År", ylab = "Årlig realvækst, pct.",
     main = "Indikatorerne følger faldene i 2009 og 2022-23,\nmen rammer ikke toppene i 2005 og 2021",
     cex.main = 0.95)
abline(h = 0, lty = 3)
lines(kvartal, fitted(lm(y ~ x_vores)), col = "red", lwd = 2)
lines(kvartal, fitted(lm(y ~ x_di)), col = "blue", lwd = 2)
legend("topleft", legend = c("Faktisk vækst", "Vores bedste indikator", "DI-FTI"),
       col = c("grey60", "red", "blue"), lty = 1, lwd = c(2.5, 2, 2), cex = 0.8, bty = "n")

#DI's periode: 2000K1-2016K2 er de første 66 kvartaler
p <- 1:66
c(R2_vores  = summary(lm(y[p] ~ x_vores[p]))$r.squared,
  R2_di     = summary(lm(y[p] ~ x_di[p]))$r.squared,
  cor_vores = cor(x_vores[p], y[p]),
  cor_di    = cor(x_di[p], y[p]))

#R² i to delperioder: DI's periode og alt efter
r2_periode <- function(r) round(c(vores = summary(lm(y[r] ~ x_vores[r]))$r.squared,
                                  di    = summary(lm(y[r] ~ x_di[r]))$r.squared), 2)
rbind(`2000K1-2016K2` = r2_periode(1:66),
      `2016K3 og frem` = r2_periode(67:n_y))


#### Opgave 1.3 – Spørgsmål i indikatoren ####
#Hvilke spørgsmål indgår i den indikator, som er bedst til at forklarer variationen i forbruget? Giver
#kombinationen af spørgsmål analytisk mening? I bedes overveje alternative indikatorer fra jeres
#oversigt.

#KONKLUSION: Vinderen har fire mikrospørgsmål (F9, F10, F12 og F13) og to makro (F4 og F7), så den er mikro-tung.
#Det giver mening: familiens egne planer og økonomi siger mere om forbruget end synet på Danmarks økonomi

mikro <- c("F2", "F3", "F9", "F10", "F12", "F13")
makro <- c("F4", "F5", "F6", "F7", "F8")

#Vi tæller hvor mange mikro- og makrospørgsmål hver kombination har
spm_liste <- strsplit(df_r2$kombination, ".", fixed = TRUE)
df_r2$antal_mikro <- sapply(spm_liste, function(x) sum(x %in% mikro))
df_r2$antal_makro <- sapply(spm_liste, function(x) sum(x %in% makro))
df_r2$antal       <- sapply(spm_liste, length)

#Gitter: den højeste R² for hver kombination af antal mikro (rækker) og makro (kolonner)
gitter <- matrix(NA, nrow = 7, ncol = 6,
                 dimnames = list(paste0("mikro", 0:6), paste0("makro", 0:5)))
for (a in 0:6) {
  for (b in 0:5) {
    d <- df_r2[df_r2$antal_mikro == a & df_r2$antal_makro == b, ]
    if (nrow(d) > 0) gitter[a + 1, b + 1] <- max(d$r2)
  }
}
round(gitter, 3)

#Hver kombination får en gruppe ud fra sammensætningen
df_r2$gruppe <- ifelse(df_r2$antal_makro == 0, "ren mikro",
                ifelse(df_r2$antal_mikro == 0, "ren makro",
                ifelse(df_r2$antal_mikro > df_r2$antal_makro, "mikro-tung",
                ifelse(df_r2$antal_mikro < df_r2$antal_makro, "makro-tung", "ligelig"))))

#Den bedste kombination i hver gruppe, og hvor mange der var at vælge imellem
bedste_pr_gruppe <- do.call(rbind, lapply(split(df_r2, df_r2$gruppe), function(d) {
  r <- d[which.max(d$r2), c("kombination", "antal_mikro", "antal_makro", "r2", "RSS")]
  r$antal_kombi <- nrow(d)
  r
}))
bedste_pr_gruppe

#RMSE: typisk fejl i procentpoint, regnet ud fra RSS
df_r2$RMSE <- sqrt(df_r2$RSS / n_y)


bedste_pr_gruppe$RMSE <- df_r2$RMSE[match(bedste_pr_gruppe$kombination, df_r2$kombination)]

#DI-FTI med som reference: 3 mikro (F2, F9, F10) og 1 makro (F4)
di_raekke <- df_r2[df_r2$kombination == "F2.F4.F9.F10", ]
df_rmse <- rbind(
  bedste_pr_gruppe[, c("kombination", "antal_mikro", "antal_makro", "r2", "RSS", "RMSE")],
  data.frame(kombination = "F2.F4.F9.F10", antal_mikro = 3, antal_makro = 1,
             r2 = di_raekke$r2, RSS = di_raekke$RSS, RMSE = di_raekke$RMSE,
             row.names = "DI-FTI")
)
df_rmse

#Hvor meget væksten svinger i sig selv
sd(y)

#Støjtest: hvad sker der med adj. R², når ét spørgsmål fjernes?
X <- df_kvartal[1:n_y, col_names]

#Korrelation mellem hvert spørgsmål og væksten
round(cor(X, y), 2)

#For hvert spørgsmål i en kombination fjerner vi det og ser på adj. R²
#Negativ ændring = spørgsmålet bidrager. Tæt på nul eller positiv = ingen gevinst
stoejtest <- function(kombination) {
  spm <- strsplit(kombination, ".", fixed = TRUE)[[1]]
  if (length(spm) < 2) return(NA)
  adj_alle <- summary(lm(y ~ rowMeans(X[, spm, drop = FALSE])))$adj.r.squared
  sapply(spm, function(q) {
    rest <- setdiff(spm, q)
    summary(lm(y ~ rowMeans(X[, rest, drop = FALSE])))$adj.r.squared - adj_alle
  })
}

stoej_resultat <- lapply(c(bedste_pr_gruppe$kombination, "F2.F4.F9.F10"), stoejtest)
names(stoej_resultat) <- c(bedste_pr_gruppe$kombination, "F2.F4.F9.F10")
lapply(stoej_resultat, round, 4)

#Multipel regression: hvert spørgsmål får sin egen vægt. Det er ikke det samme som gennemsnittet
multi_resultat <- lapply(c(bedste_pr_gruppe$kombination, "F2.F4.F9.F10"), function(k) {
  spm <- strsplit(k, ".", fixed = TRUE)[[1]]
  if (length(spm) < 2) return(NA)
  d <- data.frame(y = y, X[, spm, drop = FALSE])
  round(summary(lm(y ~ ., data = d))$coefficients, 3)
})
names(multi_resultat) <- c(bedste_pr_gruppe$kombination, "F2.F4.F9.F10")
multi_resultat

#Korrelationer mellem vinderens spørgsmål
vinder_spm <- strsplit(vinder, ".", fixed = TRUE)[[1]]
round(cor(X[, vinder_spm]), 2)

#Bedste kombination for hvert antal spørgsmål (1 til 11)
bedste_pr_antal <- do.call(rbind, lapply(1:11, function(k) {
  d <- df_r2[df_r2$antal == k, ]
  d[which.max(d$r2), c("kombination", "antal", "r2", "RSS")]
}))
bedste_pr_antal

#De tre bedste uden F7
uden_F7 <- df_r2[!grepl("F7", df_r2$kombination), ]
head(uden_F7[order(-uden_F7$r2), c("kombination", "antal", "r2")], 3)

#Enkeltspørgsmålene
df_r2[df_r2$antal == 1, c("kombination", "r2")]

#Figur 2: seks paneler med gruppevinderne og DI-FTI
#KONKLUSION: Ren mikro og DI-FTI undervurderer faldet i 2009 mest, og ingen af indikatorerne rammer toppen i 2021
raekkefolge <- c("mikro-tung", "ligelig", "makro-tung", "ren mikro", "ren makro")
kombi  <- c(bedste_pr_gruppe[raekkefolge, "kombination"], "F2.F4.F9.F10")
titler <- c(raekkefolge, "DI-FTI")
farver <- c("blue", "red", "orange", "purple", "darkgreen", "grey30")

par(mfrow = c(3, 2), mar = c(3, 3.5, 3, 1), oma = c(2, 1.5, 4, 0))

#cex skal stå efter mfrow, ellers bliver teksten for lille
par(cex = 1)

for (i in 1:6) {
  x    <- samlet_indikator_forbrug[[kombi[i]]]
  fit  <- lm(y ~ x)
  r2_i <- format(round(summary(fit)$r.squared, 2), nsmall = 2, decimal.mark = ",")

  plot(kvartal, y, type = "l", lwd = 2.5, col = "grey70",
       ylim = range(y), xlab = "", ylab = "",
       main = paste0(titler[i], " (R² = ", r2_i, ")"), cex.main = 1, cex.axis = 0.9)
  abline(h = 0, lty = 3)
  lines(kvartal, fitted(fit), col = farver[i], lwd = 2)
}

mtext("Ren mikro og DI-FTI undervurderer faldet i 2009 mest,\nog ingen af indikatorerne rammer toppen i 2021",
      side = 3, outer = TRUE, line = 1, font = 2, cex = 1)
mtext("År", side = 1, outer = TRUE, line = 0.5, cex = 0.9)
mtext("Årlig realvækst, pct.", side = 2, outer = TRUE, line = 0, cex = 0.9)

#Nulstiller plotvinduet, så næste plot ikke også bliver delt i seks
par(mfrow = c(1, 1))

#Hvor rammer indikatorerne forkert? Kvartalsnavne først, fx 2021.25 bliver til 2021K2
kv_navn <- paste0(floor(kvartal), "K", round((kvartal - floor(kvartal)) * 4) + 1)

res_vores <- resid(lm(y ~ x_vores))
res_di    <- resid(lm(y ~ x_di))
res_f10   <- resid(lm(y ~ samlet_indikator_forbrug[["F10"]]))

df_afvigelse <- data.frame(kvartal = kv_navn,
                           faktisk = round(y, 1),
                           gaet_vores = round(fitted(lm(y ~ x_vores)), 1),
                           res_vores = round(res_vores, 1),
                           gaet_di = round(fitted(lm(y ~ x_di)), 1),
                           res_di = round(res_di, 1))

#De 10 kvartaler hvor vores bedste og DI misser mest
head(df_afvigelse[order(-abs(df_afvigelse$res_vores)), ], 10)
head(df_afvigelse[order(-abs(df_afvigelse$res_di)), ], 10)

#Kriserne: finanskrisen (række 36-38 er 2008K4-2009K2) og energikrisen (række 90-94 er 2022K2-2023K2)
r_krise <- c(36:38, 90:94)
data.frame(kvartal   = kv_navn[r_krise],
           faktisk   = round(y[r_krise], 1),
           res_f10   = round(res_f10[r_krise], 1),
           res_vores = round(res_vores[r_krise], 1),
           res_di    = round(res_di[r_krise], 1))

#Typisk fejl i krisevinduerne
rmse_vindue <- function(r) c(f10   = sqrt(mean(res_f10[r]^2)),
                             vores = sqrt(mean(res_vores[r]^2)),
                             di    = sqrt(mean(res_di[r]^2)))
round(rbind(finanskrise = rmse_vindue(35:40),
            energikrise = rmse_vindue(90:94)), 2)

#Opsving efter en nedgang
#foer_neg er TRUE, hvis forrige kvartal var negativt. d_y er ændringen fra forrige kvartal
foer_neg <- c(FALSE, y[-length(y)] < 0)
d_y      <- c(NA, diff(y))
opsving  <- foer_neg & !is.na(d_y) & d_y > 0
fortsat  <- foer_neg & !is.na(d_y) & d_y <= 0

data.frame(kvartal   = kv_navn[opsving],
           faktisk   = round(y[opsving], 1),
           res_vores = round(res_vores[opsving], 1),
           res_di    = round(res_di[opsving], 1),
           res_f10   = round(res_f10[opsving], 1))

#Gennemsnit og median i de tre grupper
gns <- function(g) c(n = sum(g), vores = mean(res_vores[g]), di = mean(res_di[g]), f10 = mean(res_f10[g]))
med <- function(g) c(vores = median(res_vores[g]), di = median(res_di[g]), f10 = median(res_f10[g]))
round(rbind(opsving = gns(opsving), fortsat_nedgang = gns(fortsat), oevrige = gns(!foer_neg)), 2)
round(rbind(opsving = med(opsving), fortsat_nedgang = med(fortsat), oevrige = med(!foer_neg)), 2)

#De kvartaler hvor nedgangen fortsætter
data.frame(kvartal   = kv_navn[fortsat],
           faktisk   = round(y[fortsat], 1),
           res_vores = round(res_vores[fortsat], 1),
           res_di    = round(res_di[fortsat], 1),
           res_f10   = round(res_f10[fortsat], 1))


#### Opgave 1.4 – Forudsigelser med afsæt i jeres indikatorer ####
#Forudsig udviklingen i husholdningernes forbrugsudgift i 3. og 4. kvartal 2025. (Hint: brug jeres
#svar i opgave 2 fra OLA 2 sammen med jeres svar fra de forrige opgaver. Vær opmærksom på, om
#tallene fra forbrugerundersøgelsen for oktober er udgivet og I har den første måned i 4. kvartal)

#Vi bruger de nyeste data i stedet for 2025: vi tester metoden på det seneste kvartal med kendt vækst
#og forudsiger det næste kvartal ud fra de måneder, der er udgivet

#Seneste udgivne måned i forbrugerundersøgelsen
max(FTIALLEINDI$TID)

#Data til modellerne: én række pr. kvartal med kendt vækst
df_model <- data.frame(y = y, x_vores = x_vores, x_di = x_di)

#KONKLUSION: Testen på 2026K3 gav 1,18 % med vores indikator og -0,25 % med DI-FTI. Den faktiske vækst var 1,81 %.
#For 2026K4 (oktober og november) forudsiger vores indikator 0,76 % og DI-FTI -0,76 %.
#Prediktionsintervallerne er brede, fra ca. -3 % til +4,6 %, så ingen af dem kan sige meget om ét kvartal
lm_vores <- lm(y ~ x_vores, data = df_model)
lm_di    <- lm(y ~ x_di, data = df_model)

#Test: vi træner uden det seneste kvartal og forudsiger det, så vi kan sammenligne med facit
traen <- 1:(n_y - 1)
lm_vores_test <- lm(y ~ x_vores, data = df_model[traen, ])
lm_di_test    <- lm(y ~ x_di, data = df_model[traen, ])

data.frame(kvartal   = kv_navn[n_y],
           facit     = round(y[n_y], 2),
           gaet_vores = round(predict(lm_vores_test, newdata = df_model[n_y, ]), 2),
           gaet_di   = round(predict(lm_di_test, newdata = df_model[n_y, ]), 2))

#Månedlige værdier: gennemsnit af spørgsmålene i hver måned. F6 og F8 vendes som i 1.1
maanedlig <- function(koder) {
  d <- FTIALLEINDI[sub(" .*", "", FTIALLEINDI$INDIKATOR) %in% koder, ]
  d$value <- ifelse(sub(" .*", "", d$INDIKATOR) %in% c("F6", "F8"), -d$value, d$value)
  tapply(d$value, d$TID, mean)
}
m_vores <- maanedlig(vinder_spm)
m_di    <- maanedlig(c("F2", "F4", "F9", "F10"))
tail(round(m_vores, 1), 3)

#Kvartalet for hver måned, fx 2026-10-01 bliver til 2026.75
md_dato    <- as.Date(names(m_vores))
md_kvartal <- as.numeric(format(md_dato, "%Y")) + (as.numeric(format(md_dato, "%m")) - 1) %/% 3 / 4

#Næste kvartal er det første uden kendt vækst
naeste_kvartal <- kvartal[n_y] + 0.25
naeste_tekst   <- paste0(floor(naeste_kvartal), "K", round((naeste_kvartal - floor(naeste_kvartal)) * 4) + 1)
naeste_tekst

#Hvor mange måneder af det næste kvartal er udgivet?
antal_md <- sum(md_kvartal == naeste_kvartal)
antal_md

#Kan de første måneder stå for hele kvartalet? Vi tester på de tidligere kvartaler
lav_kvartaler <- function(m) {
  m <- m[names(m) >= "2000-01-01"]
  m <- m[1:(3 * floor(length(m) / 3))]
  matrix(m, nrow = 3)
}
mat_v <- lav_kvartaler(m_vores)
mat_d <- lav_kvartaler(m_di)

kv_v <- colMeans(mat_v)
kv_d <- colMeans(mat_d)

#Korrelation mellem første måned og hele kvartalet, og mellem de to første måneder og hele kvartalet
c(cor_vores_1md = cor(mat_v[1, ], kv_v), cor_di_1md = cor(mat_d[1, ], kv_d))
c(cor_vores_2md = cor(colMeans(mat_v[1:2, ]), kv_v), cor_di_2md = cor(colMeans(mat_d[1:2, ]), kv_d))

#Tilliden i næste kvartal: gennemsnit af de udgivne måneder. Er ingen udgivet, bruges seneste måned
if (antal_md > 0) {
  x0_vores <- mean(m_vores[md_kvartal == naeste_kvartal])
  x0_di    <- mean(m_di[md_kvartal == naeste_kvartal])
} else {
  x0_vores <- as.numeric(tail(m_vores, 1))
  x0_di    <- as.numeric(tail(m_di, 1))
}

#Forudsigelse med 95 pct. prediktionsinterval
predict(lm_vores, newdata = data.frame(x_vores = x0_vores), interval = "prediction")
predict(lm_di,    newdata = data.frame(x_di = x0_di),       interval = "prediction")

#Følsomhed: hvad sker der hvis tilliden flytter sig ét typisk kvartalsskift?
sd_vores <- sd(diff(x_vores))
sd_di    <- sd(diff(x_di))

scenarie <- function(model, navn, x0, s) {
  nydata <- setNames(data.frame(c(x0 - s, x0, x0 + s)), navn)
  round(predict(model, newdata = nydata), 2)
}

data.frame(
  scenarie = c("Lavere tillid (-1 sd)", "Uændret", "Højere tillid (+1 sd)"),
  vores = scenarie(lm_vores, "x_vores", x0_vores, sd_vores),
  di    = scenarie(lm_di,    "x_di",    x0_di,    sd_di)
)


#### Opgave 1.5 – Sammenlign med en mikroøkonomisk indikator ####
#Find den bedste indikator, der alene består af mikroøkonomiske spørgsmål i
#forbrugertillidsundersøgelsen og sammenlign indikatoren med jeres tidligere svar i opgave 1.

#KONKLUSION: Den bedste rene mikroindikator er F10 alene med R² = 0,439. Den slår DI-FTI (0,372), men ikke vores bedste (0,503)

#Kun kombinationer hvor alle spørgsmål er mikro. Med 6 mikrospørgsmål er der 2^6 - 1 = 63
er_mikro <- sapply(spm_liste, function(x) all(x %in% mikro))
sum(er_mikro)

df_mikro     <- df_r2[er_mikro, ]
bedste_mikro <- df_mikro[which.max(df_mikro$r2), ]
bedste_mikro

#Bedste mikroindikator for hvert antal spørgsmål
bedste_mikro_pr_antal <- do.call(rbind, lapply(1:6, function(k) {
  d <- df_mikro[df_mikro$antal == k, ]
  d[which.max(d$r2), c("kombination", "antal", "r2", "RSS")]
}))
bedste_mikro_pr_antal

#Vores bedste, DI-FTI og bedste mikro i samme tabel
x_mikro <- samlet_indikator_forbrug[[bedste_mikro$kombination]]

df_15 <- data.frame(
  indikator   = c("Vores bedste", "DI-FTI", "Bedste mikro"),
  kombination = c(bedste$kombination, di$kombination, bedste_mikro$kombination),
  r2          = c(bedste$r2, di$r2, bedste_mikro$r2),
  RSS         = c(bedste$RSS, di$RSS, bedste_mikro$RSS),
  korrelation = c(cor(x_vores, y), cor(x_di, y), cor(x_mikro, y))
)
df_15

#Skal ligge tæt på r2
df_15$korrelation^2

#Gemmer data til opgave 2 og 4
saveRDS(df_kvartal, "Portefølje/OLA3/df_kvartal.rds")
saveRDS(df_vaekst_kvartal, "Portefølje/OLA3/df_vaekst_kvartal.rds")
saveRDS(samlet_indikator_df_combi, "Portefølje/OLA3/samlet_indikator_df_combi.rds")
