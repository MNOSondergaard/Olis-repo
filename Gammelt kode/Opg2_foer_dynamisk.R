# OLA 2 - Opgave 2

library(dkstat)
library(tidyr)
library(ggplot2)

#### Opgave 2.1 – Opdatering af DI's forbrugertillidsindikator ####
#for at beregne den årlige realvækst henter vi husholdningernes forbrug fra NKH1
nkh1_meta <- dst_meta(table = "NKH1", lang = "da")

df_forbrug <- dst_get_data(
  table = "NKH1",
  TRANSAKT = "P.31 Husholdningernes forbrugsudgifter",
  PRISENHED = "2020-priser, kædede værdier",
  SÆSON = "Sæsonkorrigeret",
  Tid = "*",
  meta_data = nkh1_meta,
  lang = "da"
)

df_forbrug <- df_forbrug[order(df_forbrug$TID), ]
head(df_forbrug, 1)  #starter 1990K1
tail(df_forbrug, 1)  #slutter 2026K2

#derefter laver vi forbruget om til en tidsserie og regner væksten i forhold til samme kvartal året før
ts_forbrug <- ts(df_forbrug$value, start = c(1990, 1), frequency = 4)
vaekst <- (exp(diff(log(as.numeric(ts_forbrug)), lag = 4)) - 1) * 100
ts_realvaekst <- ts(vaekst, start = c(1991, 1), frequency = 4)

#nu kan vi starte i 2000K1, ligesom DI
ts_realvaekst_fra2000 <- window(ts_realvaekst, start = c(2000, 1))
end(ts_realvaekst_fra2000)  #seneste kvartal med vækst: 2026K2

#for at finde spørgsmålene bag indikatorerne henter vi forbrugertilliden fra FORV1
forv1_meta <- dst_meta(table = "FORV1", lang = "da")
forv1_meta[[3]]$INDIKATOR  #spørgsmålene F1 til F13

#derefter henter vi de seks spørgsmål, som DI-FTI og DST FTI bygger på
forv1_query <- list(
  INDIKATOR = c(
    "Familiens økonomiske situation i dag, sammenlignet med for et år siden",
    "Familiens økonomiske  situation om et år, sammenlignet med i dag",
    "Danmarks økonomiske situation i dag, sammenlignet med for et år siden",
    "Danmarks økonomiske situation om et år, sammenlignet med i dag",
    "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",
    "Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
  ),
  Tid = "*"
)

df_tillid_raa <- dst_get_data(
  table = "FORV1",
  query = forv1_query,
  meta_data = forv1_meta,
  lang = "da"
)

#pivot_wider fra tidyr sætter hvert spørgsmål i sin egen kolonne
df_tillid_raa <- df_tillid_raa[order(df_tillid_raa$TID), ]
df_tillid_bred <- pivot_wider(df_tillid_raa, names_from = INDIKATOR, values_from = value)
df_tillid_bred <- df_tillid_bred[df_tillid_bred$TID >= as.Date("2000-01-01"), ]

#derefter laver vi månedstallene om til kvartalsgennemsnit
ts_tillid_md <- ts(as.matrix(df_tillid_bred[, -1]), start = c(2000, 1), frequency = 12)
ts_tillid_kvartal <- aggregate(ts_tillid_md, nfrequency = 4) / 3

end(ts_tillid_kvartal)  #seneste hele kvartal med forbrugertillid: 2026K3
ncol(ts_tillid_kvartal)  #skal være 6

#for at lave de to indikatorer vælger vi spørgsmålene ud fra deres kode (mellemrummet gør, at "F1 " ikke fanger "F10 ")
kol <- colnames(ts_tillid_kvartal)
di_kol <- startsWith(kol, "F2 ") | startsWith(kol, "F4 ") | startsWith(kol, "F9 ") | startsWith(kol, "F10 ")
dst_kol <- startsWith(kol, "F2 ") | startsWith(kol, "F3 ") | startsWith(kol, "F4 ") | startsWith(kol, "F5 ") | startsWith(kol, "F9 ")

sum(di_kol)  #skal være 4
sum(dst_kol)  #skal være 5

df_fti_kvartal <- data.frame(
  kvartal = round(as.numeric(time(ts_tillid_kvartal)), 2),
  di_fti = rowMeans(ts_tillid_kvartal[, di_kol]),
  dst_fti = rowMeans(ts_tillid_kvartal[, dst_kol])
)

df_vaekst_kvartal <- data.frame(
  kvartal = round(as.numeric(time(ts_realvaekst_fra2000)), 2),
  realvaekst = as.numeric(ts_realvaekst_fra2000)
)

#nu kan vi merge tillid (x) og vækst (y), så hver række er ét kvartal (2000.00 = 2000K1, 2000.25 = 2000K2 osv.)
df_fti_vaekst <- merge(df_fti_kvartal, df_vaekst_kvartal, by = "kvartal")

head(df_fti_vaekst, 3)
tail(df_fti_vaekst, 3)  #106 kvartaler, 2000K1 til 2026K2

seneste <- tail(df_fti_vaekst$kvartal, 1)
seneste_tekst <- paste0(floor(seneste), "K", round((seneste - floor(seneste)) * 4) + 1)
seneste_tekst  #2026K2

#derefter laver vi to simple lineære regressioner, én for hver indikator
lm_di <- lm(realvaekst ~ di_fti, data = df_fti_vaekst)
lm_dst <- lm(realvaekst ~ dst_fti, data = df_fti_vaekst)

summary(lm_di)
summary(lm_dst)

#for at sammenligne med DI's tabel laver vi en funktion, der regner R2 og korrelation på et udsnit af data
baum_tabel <- function(test) {
  data.frame(
    Maal = c("Forklaringsgrad (R2)", "Korrelation"),
    DI_FTI = round(c(summary(lm(realvaekst ~ di_fti, data = test))$r.squared,
                     cor(test$di_fti, test$realvaekst)), 2),
    FTI = round(c(summary(lm(realvaekst ~ dst_fti, data = test))$r.squared,
                  cor(test$dst_fti, test$realvaekst)), 2)
  )
}

#DI's egne tal for 2000K1-2016K2
df_baum_original <- data.frame(
  Maal = c("Forklaringsgrad (R2)", "Korrelation"),
  DI_FTI = c(0.54, 0.73),
  FTI = c(0.42, 0.65)
)

#nu kan vi regne vores tal på DI's periode, på perioden til og med 2023K4 og på alle data
df_r2_kor_baum_periode <- baum_tabel(df_fti_vaekst[df_fti_vaekst$kvartal <= 2016.25, ])
df_r2_kor_til2023 <- baum_tabel(df_fti_vaekst[df_fti_vaekst$kvartal <= 2023.75, ])
df_r2_kor_alle_kvartaler <- baum_tabel(df_fti_vaekst)

nrow(df_fti_vaekst[df_fti_vaekst$kvartal <= 2016.25, ])  #skal være 66
nrow(df_fti_vaekst[df_fti_vaekst$kvartal <= 2023.75, ])  #skal være 96

df_baum_original
df_r2_kor_baum_periode
df_r2_kor_til2023
df_r2_kor_alle_kvartaler

#for at se, hvad der trækker forklaringsgraden ned, regner vi R2 og korrelation på fire delperioder
r2_kor_udsnit <- function(test, navn) {
  data.frame(
    Udsnit = navn,
    Kvartaler = nrow(test),
    R2_DI = round(summary(lm(realvaekst ~ di_fti, data = test))$r.squared, 2),
    R2_DST = round(summary(lm(realvaekst ~ dst_fti, data = test))$r.squared, 2),
    Kor_DI = round(cor(test$di_fti, test$realvaekst), 2),
    Kor_DST = round(cor(test$dst_fti, test$realvaekst), 2)
  )
}

df_alle <- df_fti_vaekst
df_foer_corona <- df_fti_vaekst[df_fti_vaekst$kvartal <= 2019.75, ]
df_uden_krise <- df_fti_vaekst[df_fti_vaekst$kvartal < 2020 | df_fti_vaekst$kvartal > 2022.75, ]
df_efter_krise <- df_fti_vaekst[df_fti_vaekst$kvartal >= 2023, ]

df_r2_kor_udsnit <- rbind(
  r2_kor_udsnit(df_alle, paste0("Alle data, 2000K1-", seneste_tekst)),
  r2_kor_udsnit(df_foer_corona, "Før Corona, 2000K1-2019K4"),
  r2_kor_udsnit(df_uden_krise, "Uden 2020K1-2022K4"),
  r2_kor_udsnit(df_efter_krise, "Kun 2023K1 og frem")
)
df_r2_kor_udsnit

nrow(df_alle) - nrow(df_uden_krise)  #skal være 12 kvartaler

#til sidst laver vi plottet: søjler er årlig realvækst (højre akse), linjer er de to indikatorer (venstre akse)
skala <- 4  #højre akse er venstre akse delt med 4

ggplot(df_fti_vaekst, aes(x = kvartal)) +
  geom_bar(aes(y = realvaekst * skala), stat = "identity", fill = "hotpink") +
  geom_line(aes(y = dst_fti, color = "DST FTI"), linewidth = 0.8, linetype = "14", lineend = "round") +
  geom_line(aes(y = di_fti, color = "DI-FTI"), linewidth = 0.8) +
  geom_vline(xintercept = 2016.25, linetype = "dotted") +
  scale_x_continuous(expand = c(0, 0), breaks = seq(2000, 2026, by = 1)) +
  scale_y_continuous(name = "Nettotal", sec.axis = sec_axis(~ . / skala, name = "Pct.")) +
  scale_color_manual(values = c("DI-FTI" = "blue", "DST FTI" = "black")) +
  labs(x = "Årstal", color = NULL,
       title = "DI-FTI følger privatforbruget bedre end DST FTI",
       subtitle = paste0("Tillidsindikatorer og årlig realvækst, 2000K1-", seneste_tekst, ". Søjler: årlig realvækst i pct. Prikket linje er 2016K2"),
       caption = paste0("Forklaringsgrad (R2): DI-FTI ", round(summary(lm_di)$r.squared, 2),
                        ", DST FTI ", round(summary(lm_dst)$r.squared, 2),
                        ".\nKilde: Danmarks Statistik (FORV1, NKH1) og egne beregninger")) +
  theme_bw() +
  theme(legend.position = "top",
        panel.background = element_rect(fill = "lightgrey"),
        legend.key = element_rect(fill = "lightgrey"),
        legend.text = element_text(size = 20),
        legend.key.width = unit(2, "cm"),
        axis.title.y = element_text(angle = 0),
        axis.title.y.right = element_text(angle = 0),
        plot.title = element_text(size = 20),
        plot.subtitle = element_text(size = 15),
        plot.caption = element_text(size = 10),
        axis.title = element_text(size = 15),
        axis.text = element_text(size = 8))


#### Opgave 2.2 – Forudsigelser af forbruget ####
#vi forudsiger 2026K3, fordi forbruget for kvartalet endnu ikke er offentliggjort
#tilliden for 2026K3 findes, men væksten gør ikke, så vi henter tilliden fra df_fti_kvartal
df_x_2026k3 <- df_fti_kvartal[df_fti_kvartal$kvartal == 2026.5, ]
df_x_2026k3

#derefter bruger vi predict(), som sætter tilliden ind i hver model
pred_di_2026 <- predict(lm_di, newdata = df_x_2026k3)
pred_dst_2026 <- predict(lm_dst, newdata = df_x_2026k3)
pred_di_2026  #-0,24
pred_dst_2026  #-0,73

#kontrol: skæring + hældning * x skal give samme tal
coef(lm_di)[1] + coef(lm_di)[2] * df_x_2026k3$di_fti
coef(lm_dst)[1] + coef(lm_dst)[2] * df_x_2026k3$dst_fti

#nu kan vi se usikkerheden med et 95 pct. prediktionsinterval
predict(lm_di, newdata = df_x_2026k3, interval = "prediction")
predict(lm_dst, newdata = df_x_2026k3, interval = "prediction")

#for at kontrollere metoden estimerer vi modellerne kun på data til 2023K2 og forudsiger 2023K3, hvor facit findes
df_til_2023 <- df_fti_vaekst[df_fti_vaekst$kvartal <= 2023.25, ]
nrow(df_til_2023)  #skal være 94

model_di_2023 <- lm(realvaekst ~ di_fti, data = df_til_2023)
model_dst_2023 <- lm(realvaekst ~ dst_fti, data = df_til_2023)

df_x_2023k3 <- df_fti_vaekst[df_fti_vaekst$kvartal == 2023.5, ]
pred_di_2023 <- predict(model_di_2023, newdata = df_x_2023k3)
pred_dst_2023 <- predict(model_dst_2023, newdata = df_x_2023k3)
facit_2023 <- df_x_2023k3$realvaekst

df_forudsagt_vs_facit <- data.frame(
  Model = c("DI-FTI", "DST FTI"),
  Forudsagt = round(c(pred_di_2023, pred_dst_2023), 2),
  Facit = round(facit_2023, 2),
  Afvigelse = round(c(pred_di_2023, pred_dst_2023) - facit_2023, 2)
)
df_forudsagt_vs_facit


#### Opgave 2.3 – Salg resten af året ####
#for at vurdere forudsigelsen ser vi først på væksten de seneste kvartaler
df_fti_vaekst[df_fti_vaekst$kvartal >= 2025.75, c("kvartal", "realvaekst")]

#derefter ser vi, om modellen de seneste kvartaler har gættet for lavt eller for højt (afvigelse = faktisk minus gæt)
seneste_kvartaler <- df_fti_vaekst$kvartal >= 2025.5
df_seneste_gaet <- data.frame(
  kvartal = df_fti_vaekst$kvartal[seneste_kvartaler],
  faktisk = round(df_fti_vaekst$realvaekst[seneste_kvartaler], 2),
  gaet_di = round(fitted(lm_di)[seneste_kvartaler], 2),
  afvigelse_di = round(resid(lm_di)[seneste_kvartaler], 2)
)
df_seneste_gaet

mean(resid(lm_di)[seneste_kvartaler])  #3,43: modellen gætter for lavt de seneste kvartaler
mean(resid(lm_di)[df_fti_vaekst$realvaekst < 0])  #-1,86: i kvartaler med faldende forbrug gætter den for højt


#### Opgave 2.4 – Prognoser fra DI og Nationalbanken ####
#DI og Nationalbanken forventer begge en vækst i privatforbruget på 1,8 pct. i 2026
di_2026 <- 1.8  #DI, prognose maj 2026
nb_2026 <- 1.8  #Nationalbanken, prognose 23.09.2026

#for at få et tal for hele 2026 bruger vi væksten i 1. og 2. kvartal og vores forudsigelse for 3. kvartal
vaekst_k1_2026 <- df_fti_vaekst$realvaekst[df_fti_vaekst$kvartal == 2026]
vaekst_k2_2026 <- df_fti_vaekst$realvaekst[df_fti_vaekst$kvartal == 2026.25]
vaekst_k3_2026 <- as.numeric(pred_di_2026)

#4. kvartal er et scenarie og ikke en forudsigelse: tilliden holder sig, så væksten er den samme som i 3. kvartal
vaekst_k4_scenarie <- vaekst_k3_2026

#årsvæksten er cirka gennemsnittet af de fire kvartalers årlige vækst
aarsvaekst_scenarie <- mean(c(vaekst_k1_2026, vaekst_k2_2026, vaekst_k3_2026, vaekst_k4_scenarie))

#nu kan vi regne ud, hvad 4. kvartal skal være for at året ender på DI's tal
vaekst_k4_krav <- 4 * di_2026 - (vaekst_k1_2026 + vaekst_k2_2026 + vaekst_k3_2026)

df_k4_scenarie_vs_krav <- data.frame(
  Kvartal = c("2026K1", "2026K2", "2026K3 (forudsigelse)", "2026K4 (scenarie)", "2026K4 (krav for at nå 1,8)"),
  Vaekst = round(c(vaekst_k1_2026, vaekst_k2_2026, vaekst_k3_2026, vaekst_k4_scenarie, vaekst_k4_krav), 2)
)
df_k4_scenarie_vs_krav

df_aarsvaekst_di_nb_model <- data.frame(
  Kilde = c("DI (maj 2026)", "Nationalbanken (23.09.2026)", "Vores model"),
  Aarsvaekst = c(di_2026, nb_2026, round(aarsvaekst_scenarie, 2))
)
df_aarsvaekst_di_nb_model

di_2026 - aarsvaekst_scenarie  #vores model ligger 0,48 procentpoint under DI og Nationalbanken

#Gemmer data til opgave 3 og 4
saveRDS(df_fti_kvartal, "Portefølje/OLA2/df_fti_kvartal.rds")
saveRDS(df_fti_vaekst, "Portefølje/OLA2/df_fti_vaekst.rds")
