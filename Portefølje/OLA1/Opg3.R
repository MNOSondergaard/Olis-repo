# OLA 1 - Opgave 3
library(ggplot2)

#set.seed låser tilfældigheden, så vi får de samme tal hver gang vi kører scriptet
set.seed(1)


#Opgave 3.1
#Lav et script (en funktion) i R-studio, der kan slå med 25.000 terninger. Hvor mange 5’ere har jeres terning
#slået? Hvad er sandsynligheden, givet jeres resultatet med de 25.000 terninger, for, at jeres script slår en
#5’er?

#KONKLUSION: Vi slog INDSÆT 5'ere ud af 25.000, altså en sandsynlighed på INDSÆT
#Det ligger tæt på den teoretiske 1/6 = 0,1667, som ville give ca. 4.167 5'ere

#sample trækker tilfældigt fra 1:6. replace = TRUE lægger tallet tilbage i krukken efter hvert kast
kast_terninger <- function(antal) {
  sample(1:6, size = antal, replace = TRUE)
}

kast <- kast_terninger(25000)

antal_femmere <- sum(kast == 5)
antal_femmere

sandsynlighed_5 <- antal_femmere / length(kast)
sandsynlighed_5


#Opgave 3.2
#Lav et script (en funktion) i R-studio, der kan slå med 6 terninger og vise summen. Slå nu 10.000 gange med
#de 6 terninger og lav et barplot af jeres resultat. (hint: barplot kræver fx pakken ”ggplot2”). Forklar om jeres
#resultat giver mening i forhold til jeres funktion (hint: I bruger sample funktionen).

#KONKLUSION: Summen ligger mellem 6 og 36 og topper omkring 21, med form som en klokke
#Det giver mening: sample giver hver side samme chance, så gennemsnittet pr. terning er 3,5,
#og 6 × 3,5 = 21. Der er mange flere kombinationer der giver en sum omkring 21 end der giver 6 eller 36.
#6 kræver at alle seks terninger viser 1, og det sker sjældent
kast6 <- function() {
  sum(sample(1:6, size = 6, replace = TRUE))
}

mange_kast <- replicate(10000, kast6())

ggplot(data.frame(sum = mange_kast), aes(x = sum)) +
  geom_bar(fill = "lightgreen") +
  scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  labs(
    title = "Summen af 6 terninger",
    subtitle = "10.000 kast",
    x = "Sum af 6 terninger",
    y = "Antal kast"
  ) +
  theme_minimal()


#Opgave 3.3
#Brug jeres script fra 3.2 og slå nu 1.000.000 gange med de 6 terninger. Lav igen et barplot og sammenlign
#med jeres plot fra 3.2.

#KONKLUSION: Med 1.000.000 kast er fordelingen meget mere jævn og symmetrisk omkring 21 end med 10.000.
#Jo flere kast, jo tættere kommer vi på den teoretiske fordeling (store tals lov)
#Y-aksen er 100 gange højere, fordi der er 100 gange flere kast. Det er formen vi sammenligner
#Tager et par sekunder at køre
storkast <- replicate(1000000, kast6())

ggplot(data.frame(sum = storkast), aes(x = sum)) +
  geom_bar(fill = "darkorange") +
  scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  labs(
    title = "Summen af 6 terninger",
    subtitle = "1.000.000 kast",
    x = "Sum af 6 terninger",
    y = "Antal kast"
  ) +
  theme_minimal()


#Opgave 3.4
#Lav et script i R-studio, der viser en tilfældigt opstillet række af tallene 1, 2, 3, 5, 6. Lav en matrix med to
#kolonner og fem rækker, hvor den første kolonne skal være tallene 2 til 6 og den anden kolonne skal være
#jeres tilfældige række af tallene 1, 2, 3, 5, 6. (hint: Google funktionen cbind(), der sætter lige lange kolonner
#sammen i en matrix).

#KONKLUSION: cbind sætter de to lige lange kolonner sammen til en matrix med 5 rækker og 2 kolonner

#replace = FALSE så hvert tal kun bruges én gang, altså en tilfældig rækkefølge
tilfaeldig_raekke <- sample(c(1, 2, 3, 5, 6), replace = FALSE)
tilfaeldig_raekke

matrix1 <- cbind(kolonne = 2:6, tilfaeldig_raekke)
matrix1

saveRDS(matrix1, "Portefølje/OLA1/matrix1.rds")
