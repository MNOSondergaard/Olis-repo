# OLA 1 - Opgave 4

library(tidyr)

#set.seed låser tilfældigheden, så scorerne er de samme hver gang
set.seed(1)


#Opgave 4.1 – Månedlige observationer
#Lav en 36 x 3 dataframe med kolonnenavne ”Klasse”,”Uge”,”Score”. Første kolonne skal fyldes med
#A,B,C,D så der startes med 9 A’er, derpå 9 B’er osv. Anden kolonne skal fyldes med tallene 1 til 9, der
#gentages for hvert bogstav. Sidste kolonne skal fyldes med observationer. Det er op til jer, hvilke værdier I
#vil putte i framen. (hint: benyt R-funktionen seq())

#KONKLUSION: En dataframe med 36 rækker og 3 kolonner: 9 uger for hver af klasserne A, B, C og D

#each = 9 gentager hvert bogstav 9 gange, times = 4 gentager 1 til 9 fire gange
#Score er tilfældige karakterer fra 7-trinsskalaen
df_uger <- data.frame(
  Klasse = rep(LETTERS[1:4], each = 9),
  Uge = rep(seq(1, 9), times = 4),
  Score = sample(c(0, 2, 4, 7, 10, 12), size = 36, replace = TRUE)
)

dim(df_uger)
head(df_uger, 10)


#Opgave 4.2 – Kvartalsvise observationer
#I skal lave en ny dataframe, der er 9x3 og bygger på den dataframe I lavede opgave 5.1. I skal tage
#udgangspunkt i framen fra opgave 5.1 og loope igennem. I loopet skal I hver tredje gang lave en dataframe
#1x3 dataframe med samme navne som i 5.1. (Hint: brug modulo-operatoren til at ramme hver tredje).
#Indholdet skal være som følger: 1 element og 2 element henter I fra 5.1-framen. Det sidste element skal være
#gennemsnittet af de forrige tre observationer.

#KONKLUSION: Hver 3. uge bliver til én række med gennemsnittet af de tre uger.
#36 rækker bliver til 12, altså 3 "kvartaler" for hver af de 4 klasser

#Tom dataframe med de samme kolonnenavne, som loopet fylder op
df_kvartal <- data.frame(Klasse = character(), Uge = numeric(), Score = numeric())

#%% er modulo og giver resten ved division. i %% 3 == 0 rammer række 3, 6, 9 osv.
#Gennemsnittet tages af rækken selv og de to rækker før, altså (i - 2):i
for (i in 1:nrow(df_uger)) {
  if (i %% 3 == 0) {
    ny_raekke <- data.frame(
      Klasse = df_uger$Klasse[i],
      Uge = df_uger$Uge[i],
      Score = mean(df_uger$Score[(i - 2):i])
    )
    df_kvartal <- rbind(df_kvartal, ny_raekke)
  }
}

df_kvartal


#Opgave 4.3 - Pivot
#I skal nu konvertere denne nye dataframe til en ny dataframe som har følgende navne på kolonnerne:
#”Uge”,”A”,”B”,”C”,”D” og rækkerne indeholder de gennemsnit som I har beregnet. (Hint: Brug funktionen
#pivot-wider fra pakken tidyr).

#KONKLUSION: Fra lang til bred: én række pr. uge (3, 6, 9) og én kolonne pr. klasse med gennemsnittene

#names_from tager de nye kolonnenavne fra Klasse, values_from tager tallene fra Score
#Uge er ikke nævnt, så den bliver stående som første kolonne
df_bred <- pivot_wider(df_kvartal, names_from = Klasse, values_from = Score)

df_bred
