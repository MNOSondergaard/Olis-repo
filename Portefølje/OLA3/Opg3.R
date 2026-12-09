# OLA 3 - Opgave 3

library(dkstat)
library(tidyverse)


#### Opgave 3.1 – Forudsigelse ####
#Lav en Machine Learning model, der med afsæt i DST’s forbrugertillidsindikator, kan forudsige om
#julehandlen i 2025 er større end i 2024.

#Vi bruger de nyeste data, så modellen gætter på i år mod sidste år i stedet for 2025 mod 2024

#Julehandel pr. år: 4. kvartal (oktober) for de otte julegrupper i NKHC021
forbrug_meta <- dst_meta(table = "NKHC021", lang = "da")

forbrug_faste <- dst_get_data(
  table = "NKHC021",
  query = list(FORMAAAL = "*",
               PRISENHED = "2020-priser, kædede værdier",
               SÆSON = "Ikke sæsonkorrigeret",
               Tid = "*"),
  meta_data = forbrug_meta,
  lang = "da"
)

#Fra lang til bred: én kolonne pr. forbrugsgruppe
df_forbrug_bred <- data.frame(TID = forbrug_faste$TID[forbrug_faste$FORMAAAL == forbrug_faste$FORMAAAL[1]])
for (f in unique(forbrug_faste$FORMAAAL)) {
  df_forbrug_bred[[f]] <- forbrug_faste$value[forbrug_faste$FORMAAAL == f]
}

#Fra 1999, så vi har et år før 2000 og kan regne vækst for 2000
df_forbrug_bred <- df_forbrug_bred[df_forbrug_bred$TID >= as.Date("1999-01-01"), ]
df_K4 <- df_forbrug_bred[format(df_forbrug_bred$TID, "%m") == "10", ]

#De otte julegrupper ud fra deres kode
julegoder <- names(df_forbrug_bred)[substr(names(df_forbrug_bred), 1, 3) %in%
                                      c("CPA", "CPB", "CPC", "CPF", "CPJ", "CPK", "CPM", "CPO")]

#De otte grupper lægges sammen til ét tal pr. år
df_K4$julehandel <- rowSums(df_K4[, julegoder])

#Vækst i forhold til året før
df_K4$vækst   <- c(NA, diff(log(df_K4$julehandel)) * 100)
df_K4$retning <- ifelse(df_K4$vækst >= 0, "OP", "NED")
df_K4$År      <- as.numeric(format(df_K4$TID, "%Y"))

#Forbrugertillid. Kun K3 (juli til september) bruges, fordi den kendes før julen
forv_meta <- dst_meta(table = "FORV1", lang = "da")
forv_F1 <- dst_get_data(
  table = "FORV1",
  query = list(INDIKATOR = "Forbrugertillidsindikatoren", Tid = "*"),
  meta_data = forv_meta,
  lang = "da"
)

forv_F1 <- forv_F1[forv_F1$TID >= as.Date("2000-01-01"), ]
forv_F1$År      <- as.numeric(format(forv_F1$TID, "%Y"))
forv_F1$kvartal <- (as.numeric(format(forv_F1$TID, "%m")) - 1) %/% 3 + 1

#Gennemsnit af de tre måneder i hvert kvartal
df_forv_kvartal <- aggregate(value ~ År + kvartal, data = forv_F1, FUN = mean)
df_forv_K3      <- df_forv_kvartal[df_forv_kvartal$kvartal == 3, ]

#Model: retning forklaret af tilliden i K3
df_model <- merge(df_K4[, c("År", "julehandel", "vækst", "retning")],
                  df_forv_K3[, c("År", "value")],
                  by = "År")
names(df_model)[names(df_model) == "value"] <- "tillid"
df_model <- df_model[df_model$År >= 2000, ]

#Året vi gætter på er året efter det seneste år med kendt julehandel
år_ny     <- max(df_model$År) + 1
tillid_ny <- df_forv_K3$value[df_forv_K3$År == år_ny]
år_ny
tillid_ny

#KONKLUSION: Modellen gætter NED for julehandlen i 2026. Sandsynligheden for OP er kun 36 %, fordi tilliden i K3 var -13,8
#Logistisk regression: sandsynligheden for OP ud fra tilliden
glm_julehandel <- glm(as.factor(retning) ~ tillid, data = df_model, family = "binomial")
summary(glm_julehandel)

#Gættet for i år. Over 0,5 gætter vi OP
p_ny_aar <- predict(glm_julehandel, newdata = data.frame(tillid = tillid_ny), type = "response")
p_ny_aar
ifelse(p_ny_aar > 0.5, "OP", "NED")

#KONKLUSION: Den lineære model forudsiger, at julehandlen falder 1,9 % i 2026
#Samme X, men Y er væksten i procent, så vi også får et bud på hvor meget
lm_julehandel <- lm(vækst ~ tillid, data = df_model)
summary(lm_julehandel)
predict(lm_julehandel, newdata = data.frame(tillid = tillid_ny))

#Tal til rapporten
table(df_model$retning)
mean(df_model$retning == "OP")
df_model$År[df_model$retning == "NED"]
mean(df_model$tillid)

#KONKLUSION: Julen kan ses i de 8 grupper: K4 er højest i 4 ud af 5 år, men 2022 er undtagelsen, hvor K2 slår K4
#Vi tjekker, om K4 stikker af i de sidste 5 hele år
df_julehandel_kvartal <- forbrug_faste %>%
  filter(substr(FORMAAAL, 1, 3) %in% c("CPA", "CPB", "CPC", "CPF", "CPJ", "CPK", "CPM", "CPO")) %>%
  rename(kvartal = TID, mio_kr = value) %>%
  group_by(kvartal) %>%
  summarise(julehandel = sum(mio_kr)) %>%
  filter(kvartal >= as.Date("2021-01-01"), kvartal <= as.Date("2025-12-01")) %>%
  mutate(K4 = if_else(quarter(kvartal) == 4, "K4", "K1-K3"),
         kvartal_tekst = paste0(year(kvartal), " K", quarter(kvartal)))

#20 rækker, 4 pr. år
df_julehandel_kvartal

ggplot(df_julehandel_kvartal, aes(x = julehandel / 1000, y = kvartal_tekst, fill = K4)) +
  geom_col() +
  scale_fill_manual(values = c("K1-K3" = "grey40", "K4" = "#E6007E")) +
  labs(
    title = "K4 er højest i 4 ud af 5 år",
    x = "Mia. kr. (2020-priser)", y = NULL, fill = NULL,
    caption = "Julen kan ses i de 8 grupper, men 2022 er undtagelsen, hvor K2 slår K4.\nKilde: Danmarks Statistik, NKHC021 (ikke sæsonkorrigeret)"
  ) +
  theme_classic()

#KONKLUSION: Når tilliden styrtdykker, som i 2008 og 2022, falder julehandlen. Men i 2025 steg den trods lav tillid
#scale_factor gør, at væksten (højre akse) og tilliden (venstre akse) fylder lige meget i grafen
scale_factor <- max(abs(df_model$tillid)) / max(abs(df_model$vækst))

ggplot(df_model, aes(x = År)) +
  geom_col(aes(y = vækst * scale_factor, fill = retning)) +
  geom_line(aes(y = tillid), linewidth = 1) +
  geom_hline(yintercept = 0, color = "grey40") +
  scale_x_continuous(breaks = min(df_model$År):max(df_model$År),
                     expand = expansion(add = 0.5)) +
  scale_y_continuous(
    name = "Forbrugertillid, gns. juli-september",
    sec.axis = sec_axis(~ . / scale_factor, name = "Vækst i julehandlen, %")
  ) +
  scale_fill_manual(values = c("OP" = "#6AA84F", "NED" = "#E06666")) +
  labs(
    title = paste0("Forbrugertillid og julehandel, 2000-", max(df_model$År)),
    subtitle = "Sort linje = forbrugertillid (venstre akse), søjler = vækst i julehandlen (højre akse)",
    x = NULL, fill = "Julehandel",
    caption = "Når tilliden styrtdykker, som i 2008 og 2022, falder julehandlen. Men i 2025 steg den trods lav tillid.\nKilde: Danmarks Statistik, FORV1 og NKHC021"
  ) +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 90, vjust = 0.5))


#### Opgave 3.2 – Validering af model ####
#Lav en vurdering af validiteten af jeres model fra opgave 3.1.

#KONKLUSION: Modellen gætter rigtigt i 73 % af årene. Det er præcis det samme som baseline, der altid gætter OP (19 af 26 år).
#Den fanger kun 1 af 7 NED-år, og i 2025 gættede den NED, selvom julehandlen steg
#Baseline er at gætte OP hvert år. Slår modellen ikke den, er den ikke meget værd

#Leave-one-out: tag ét år ud ad gangen, træn på resten, og gæt året vi tog ud
df_model$p_uden_aaret <- NA
for (i in 1:nrow(df_model)) {
  glm_uden_i <- glm(as.factor(retning) ~ tillid, data = df_model[-i, ], family = "binomial")
  df_model$p_uden_aaret[i] <- predict(glm_uden_i, newdata = df_model[i, ], type = "response")
}

#Over 0,5 gætter vi OP
forudsagt <- ifelse(df_model$p_uden_aaret > 0.5, "OP", "NED")

konfusion <- table(forudsagt = factor(forudsagt, levels = c("OP", "NED")),
                   faktisk   = factor(df_model$retning, levels = c("OP", "NED")))
addmargins(konfusion)

TP <- konfusion["OP", "OP"]
TN <- konfusion["NED", "NED"]
FP <- konfusion["OP", "NED"]
FN <- konfusion["NED", "OP"]

#Andel rigtige gæt, sensitivitet (fanger OP-årene) og specificitet (fanger NED-årene)
(TP + TN) / sum(konfusion)
TP / (TP + FN)
TN / (TN + FP)

#Baseline: altid gæt på det hyppigste
max(table(df_model$retning)) / nrow(df_model)

#Det seneste år og nogle af de interessante år
df_model[df_model$År == max(df_model$År), c("År", "retning", "p_uden_aaret")]
df_model[df_model$År %in% c(2005, 2020, 2022, 2025), c("År", "tillid", "retning")]
