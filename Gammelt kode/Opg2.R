# OLA 1 - Opgave 2

library(ggplot2)
library(corrplot)

#Indlæser det rensede datasæt fra opgave 1
df_boligsiden <- readRDS("Portefølje/OLA1/df_boligsiden.rds")


#Opgave 2.1 – Beskrivende statistik
#Lav beskrivende statistik for data på boliger til salg via boligsiden.dk fra opgave 1. Vær opmærksom på,
#hvilke variable I mener kan betragtes som x’er og y i en række af simpel lineære regressioner.

#Kolonnerne er tekst som "3.195.000 kr.", så de skal laves om til tal
#gsub("[^0-9]", "", x) sletter alt der ikke er et ciffer, og as.numeric gør resten til et tal
til_tal <- function(x) {
  as.numeric(gsub("[^0-9]", "", x))
}

df_boligsiden$pris_num <- til_tal(df_boligsiden$pris)
df_boligsiden$kvm_num <- til_tal(df_boligsiden$størrelse)
df_boligsiden$grund_num <- til_tal(df_boligsiden$grund)
df_boligsiden$vaer_num <- til_tal(df_boligsiden$værelser)
df_boligsiden$alder_num <- til_tal(df_boligsiden$opført)
df_boligsiden$ejerudg_num <- til_tal(df_boligsiden$mdudg)
df_boligsiden$liggetid_num <- til_tal(df_boligsiden$liggetid)

#Pris pr. m² er vores y. Afrundet til hele kroner
df_boligsiden$pris_pr_kvm <- round(df_boligsiden$pris_num / df_boligsiden$kvm_num, 0)

#KONKLUSION: Pris og pris pr. m² er højreskæve. Gennemsnittet ligger langt over medianen,
#fordi få meget dyre boliger trækker op. Enkelte værdier ligner fejl
#Pris: median 2.295.000 kr., gennemsnit 3.290.531 kr., max 51.000.000 kr.
#Pris pr. m²: median 15.250 kr., gennemsnit 21.016 kr., fra 825 kr. til 242.944 kr.
#Boligareal: median 150 m², fra 10 m² til 558 m². 10 m² er næppe et hus
#Grund: median 820 m², max 93.706 m²
#Værelser: median 5, fra 1 til 17
#Byggeår: median 1964, min 1200. 1200 er nok en tastefejl
#Ejerudgift: median 2.349 kr. pr. md., max 25.383 kr.
#Liggetid: median 11 dage, max 20 dage
summary(df_boligsiden[, c(
  "pris_num",
  "pris_pr_kvm",
  "kvm_num",
  "grund_num",
  "vaer_num",
  "alder_num",
  "ejerudg_num",
  "liggetid_num"
)])

#KONKLUSION: 10,6% af boligerne koster over 40.000 kr. pr. m²
mean(df_boligsiden$pris_pr_kvm > 40000, na.rm = TRUE) * 100
#[1] 10.56189

#De ekstreme værdier dominerer plots og regressioner
#Vi afgrænser derfor til boliger mellem 5.000 kr. og 40.000 kr. pr. m²
df_boligsiden_sub <- df_boligsiden[
  !is.na(df_boligsiden$pris_pr_kvm) &
    df_boligsiden$pris_pr_kvm >= 5000 &
    df_boligsiden$pris_pr_kvm < 40000,
]

#KONKLUSION: INDSÆT antal boliger før og efter, og hvor mange procent der ryger ud
nrow(df_boligsiden)
nrow(df_boligsiden_sub)

#KONKLUSION: Halvdelen af boligerne koster mellem ca. 9.800 kr. og 21.700 kr. pr. m²,
#og medianen er ca. 14.700 kr. Fordelingen er stadig højreskæv: medianen ligger tættere
#på bunden af boksen, og den øverste whisker er lang. Prikkerne ved 40.000 kr. er outliers
#Tjek de præcise tal med quantile() herunder
quantile(df_boligsiden_sub$pris_pr_kvm)

#scales::label_number sætter punktum som tusindtalsskilletegn og " kr." bag tallene
ggplot(df_boligsiden_sub, aes(x = "", y = pris_pr_kvm)) +
  geom_boxplot() +
  scale_y_continuous(
    labels = scales::label_number(big.mark = ".", decimal.mark = ",", suffix = " kr.")
  ) +
  labs(
    title = "Pris pr. m² efter afgrænsning",
    x = NULL,
    y = "Pris pr. m²"
  ) +
  theme_minimal()

#y: pris_pr_kvm, den vi vil forklare
#x'er: kvm_num (boligareal), grund_num (grundareal), vaer_num (værelser),
#alder_num (byggeår), ejerudg_num (ejerudgift pr. md.), liggetid_num (dage til salg)


#Opgave 2.2 - Korrelation
#Hvad er korrelationen mellem m2 og prisen for boliger lagt på boligsiden.dk? Giv en forklaring på begrebet
#korrelation.

#KONKLUSION: INDSÆT r og hvad det betyder
#complete.obs springer rækker med NA over
cor(
  df_boligsiden$kvm_num,
  df_boligsiden$pris_num,
  use = "complete.obs"
)

#Korrelationen r måler styrke og retning af den lineære sammenhæng mellem to variable
#1 = perfekt positiv, 0 = ingen lineær sammenhæng, -1 = perfekt negativ
#r i anden (r²) er forklaringsgraden: hvor stor en andel af variationen i prisen størrelsen forklarer


#Opgave 2.3 – Simple regressioner
#Lav minimum 5 simple regressioner mellem pris pr. m2 og 5 andre variable i csv-filen fra opgave 1. Giv en
#forklaring på, hvilken af de fem modeller, der bedst forklarer pris pr. m2. Derudover skal I understøtte jeres 5
#modeller med et bud på om, der er sammenhæng (korrelation) mellem jeres 5 udvalgte variable (hint: lav en korrelationsmatrix).

#KONKLUSION: Ejerudgiften forklarer pris pr. m² bedst, med 10,8% af variationen.
#Byggeår forklarer 3,6%. Boligareal, grund og værelser forklarer næsten intet
lm_kvm <- lm(pris_pr_kvm ~ kvm_num, data = df_boligsiden_sub)
lm_grund <- lm(pris_pr_kvm ~ grund_num, data = df_boligsiden_sub)
lm_vaer <- lm(pris_pr_kvm ~ vaer_num, data = df_boligsiden_sub)
lm_alder <- lm(pris_pr_kvm ~ alder_num, data = df_boligsiden_sub)
lm_ejerudg <- lm(pris_pr_kvm ~ ejerudg_num, data = df_boligsiden_sub)

summary(lm_kvm)
#R² 0,003, p = 0,0113. Signifikant, men forklarer næsten intet
summary(lm_grund)
#R² 0,0002, p = 0,504. Ikke signifikant
summary(lm_vaer)
#R² 0,0003, p = 0,475. Ikke signifikant
summary(lm_alder)
#R² 0,036, p < 2e-16. Signifikant, forklarer 3,6%
summary(lm_ejerudg)
#R² 0,108, p < 2e-16. Signifikant, forklarer 10,8%

#KONKLUSION: Ingen af x'erne hænger stærkt sammen med pris pr. m². Stærkest er ejerudgift (0,33)
#og byggeår (0,19). Blandt x'erne hænger boligareal og værelser stærkt sammen (0,71),
#så de måler næsten det samme: store boliger har flere værelser
df_kor <- df_boligsiden_sub[, c(
  "pris_pr_kvm",
  "kvm_num",
  "grund_num",
  "vaer_num",
  "alder_num",
  "ejerudg_num"
)]

kor_matrix <- cor(df_kor, use = "complete.obs")
kor_matrix

#type upper viser kun den øverste halvdel, så hvert tal kun står én gang
corrplot(
  kor_matrix,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45
)


#Opgave 2.4 – Korrelation og lineær regression
#Forklar den teoretiske sammenhæng mellem korrelation og simple lineær regression.

#KONKLUSION: I simpel lineær regression er R² lig med korrelationen i anden
#Korrelation siger hvor tæt og i hvilken retning x og y følges ad
#Simpel lineær regression siger hvor meget y ændrer sig, når x stiger med 1
#Eksempel: r mellem ejerudgift og pris pr. m² er 0,33, og 0,33² = 0,108 = R² i lm_ejerudg
#Ejerudgiften forklarer altså 10,8% af variationen i pris pr. m², de sidste 89,2% skyldes andre faktorer

