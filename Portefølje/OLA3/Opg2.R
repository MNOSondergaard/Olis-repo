# OLA 3 - Opgave 2

library(pls)
library(ggplot2)

#Indlæser data fra opgave 1
df_kvartal <- readRDS("Portefølje/OLA3/df_kvartal.rds")
df_vaekst_kvartal <- readRDS("Portefølje/OLA3/df_vaekst_kvartal.rds")

col_names <- c("F2", "F3", "F4", "F5", "F9", "F6", "F7", "F8", "F10", "F12", "F13")
y <- df_vaekst_kvartal$realvaekst
n_y <- length(y)


#### Opgave 2.1 – PCA regression ####
#Lav en PCA regression på jeres data fra opgave 1, hvor Y er jeres årlige realvækst i
#husholdningernes forbrugsudgift og X er alle de 12 spørgsmål fra DST’s
#forbrugerforventningsundersøgelsen.

#X er de 11 spørgsmål fra opgave 1. Y er realvæksten
df_pcr <- data.frame(realvaekst = y, df_kvartal[1:n_y, col_names])
dim(df_pcr)

#KONKLUSION: Spørgsmålene hænger så tæt sammen, at en almindelig regression giver mærkelige fortegn
#Først en almindelig regression på alle 11 spørgsmål. Det er her problemet viser sig
#R² er høj, men mange spørgsmål er ikke signifikante, og nogle har mærkelige fortegn
summary(lm(realvaekst ~ ., data = df_pcr))

#Korrelationer mellem spørgsmålene: mange er tæt på 1
kor <- cor(df_pcr[, -1])
kor[upper.tri(kor, diag = TRUE)] <- NA
par_idx <- which(!is.na(kor), arr.ind = TRUE)
kor_par <- data.frame(spm1 = rownames(kor)[par_idx[, 1]],
                      spm2 = colnames(kor)[par_idx[, 2]],
                      r    = round(kor[par_idx], 2))
head(kor_par[order(-abs(kor_par$r)), ], 10)

#PCA kun på X. scale. = TRUE, så store tal ikke vinder bare fordi de er store
pca_model <- prcomp(df_pcr[, -1], scale. = TRUE)
summary(pca_model)

#KONKLUSION: PCA samler spørgsmålene i komponenter: to komponenter forklarer ca. 73 % af X, og cross validation vælger to komponenter
#PCR. Cross validation vælger antal komponenter
#set.seed så CV giver det samme resultat hver gang
set.seed(1)
pcr_model <- pcr(realvaekst ~ ., data = df_pcr, scale = TRUE, validation = "CV")
summary(pcr_model)
validationplot(pcr_model, val.type = "RMSEP")

#Vægte for hvert spørgsmål på de to første komponenter
round(pca_model$rotation[, 1:2], 2)

#PC1-vægte: kvadreret loading, så summen er 1
vaegt_PC1 <- pcr_model$loadings[, 1]^2
sum(vaegt_PC1)
sort(vaegt_PC1, decreasing = TRUE)


#### Opgave 2.2 – De vigtigste indikatorer ####
#Hvilke 3 spørgsmål i forbrugerforventningsundersøgelsen har de højeste vægte? Diskutér om
#spørgsmålene giver analytisk mening.

#Standardiserede regressionsvægte fra PCR med to komponenter
df_vaegte <- data.frame(
  spoergsmaal = names(coef(pcr_model, ncomp = 2)[, 1, 1]),
  vaegt = as.numeric(coef(pcr_model, ncomp = 2)[, 1, 1])
)

#Sorteret så den største står øverst
df_vaegte <- df_vaegte[order(df_vaegte$vaegt), ]
df_vaegte$spoergsmaal <- factor(df_vaegte$spoergsmaal, levels = df_vaegte$spoergsmaal)

#de tre tungeste med deres vægt
tail(df_vaegte, 3)

#KONKLUSION: F13 (0,497), F7 (0,495) og F12 (0,422) vejer tungest i regressionen med to komponenter.
#F6 vejer 0, og F3 og F5 trækker en smule ned
ggplot(df_vaegte, aes(x = vaegt, y = spoergsmaal)) +
  geom_col(fill = "#FF4FA3") +
  geom_text(aes(label = format(round(vaegt, 2), decimal.mark = ","),
                hjust = 1.2,
                colour = vaegt > 0)) +
  scale_colour_manual(values = c("TRUE" = "white", "FALSE" = "black"), guide = "none") +
  labs(title = "Hvilke spørgsmål vejer mest i regressionen?",
       x = "Vægt (standardiseret regressionskoefficient)", y = NULL,
       caption = paste(paste(rev(tail(as.character(df_vaegte$spoergsmaal), 3)), collapse = ", "),
                       "vejer tungest. Kilde: Danmarks Statistik, FORV1")) +
  theme_classic()


#### Opgave 2.3 – Forudsig forbruget ####
#Med afsæt i jeres vægte fra opgave 2.1 skal I beregne den årlige realvækst i husholdningernes
#forbrugsudgift for 3. kvartal 2025. Hvad er årsagen til I ikke helt tror på jeres beregnede årlige
#realvækst i husholdningernes forbrugsudgift for 3. kvartal 2025? Hvad skyldes det underlige
#resultat?

#KONKLUSION: Modellen giver 0,04 % for 2025K3, men den faktiske vækst var 2,35 %. Trænet kun til 2025K2 giver den -0,64 %.
#Fejlen på 2,3 procentpoint er større end modellens typiske fejl (2,07 i cross validation med to komponenter)
#Fejlen er større end modellens typiske fejl, fordi tilliden var lav, mens forbruget voksede

#2025K3 er række 103 (2000K1 er række 1). Modellen har set det kvartal
x_2025K3 <- df_kvartal[103, col_names]

#Skal vise 2025K3
df_kvartal[103, 1]

#Modellens bud og det faktiske tal
predict(pcr_model, newdata = x_2025K3, ncomp = 2)
df_pcr$realvaekst[103]

#Ægte prognose: træn kun til og med 2025K2 (række 102)
pcr_til_2025K2 <- pcr(realvaekst ~ ., data = df_pcr[1:102, ], scale = TRUE)
predict(pcr_til_2025K2, newdata = x_2025K3, ncomp = 2)

#Er buddet mærkeligt? Vi sammenligner med normal vækst og fejlen
mean(df_pcr$realvaekst)
bud <- as.numeric(predict(pcr_model, newdata = x_2025K3, ncomp = 2))

#Fejlen. Sammenlign med RMSEP fra cross validation
df_pcr$realvaekst[103] - bud
round(rbind(x_2025K3, gennemsnit = colMeans(df_pcr[, -1])), 1)

#Modellens vægte omregnet til vækst pr. nettotalpoint, og et regnestykke i hånden
koef      <- as.vector(coef(pcr_model, ncomp = 2))
gns_x     <- colMeans(df_pcr[, -1])
sd_x      <- apply(df_pcr[, -1], 2, sd)
vaegte_DI <- koef / sd_x
names(vaegte_DI) <- col_names
round(sort(vaegte_DI, decreasing = TRUE), 3)

#det samme som modellens bud
bud_manuelt <- mean(df_pcr$realvaekst) + sum(koef * (as.numeric(x_2025K3) - gns_x) / sd_x)
bud_manuelt

#Hvem trækker prognosen ned og op? Negative tal trækker ned
bidrag <- vaegte_DI * (as.numeric(x_2025K3) - gns_x)
round(sort(bidrag), 2)
mean(df_pcr$realvaekst) + sum(bidrag)


#### Opgave 2.4 – Forudsigelser fra DI ####
#Hvad forventede DI den årlige realvækst i husholdningernes forbrugsudgift er i 2016? (se artiklen:
#”Forbruget fortsætter fremgangen i 2016”) Hvad endte den årlige realvækst i husholdningernes
#forbrugsudgift med reelt at være?

#KONKLUSION: DI forventede en realvækst på lidt over 2 % i 2016. Den faktiske vækst blev 3,32 % i gennemsnit over de fire kvartaler,
#så forbruget voksede mere, end DI regnede med

#Gennemsnittet af de fire kvartaler i 2016 (række 65-68)
mean(df_pcr$realvaekst[65:68])
