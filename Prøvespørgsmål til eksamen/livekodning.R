#spørgsmål 01 og 04


library(dkstat)
#pakken vi bruger, danmarks statistik egen pakke

tabeller <- dst_get_tables()
#vi skal se hvilke tabeller danmarks statistik har, det gør man ved dst_get_tables()

tabeller
#Kigger hvad har vi
nrow(tabeller)
#Hvor mange rækker
dst_search("forbruger")
#vi kan søge efter lige præcis hvad vi vil finde med dst_search()
#vi fandt noget der hed forbrugerforventningernetto eller sådan noget, det er det vi skal bruge
forbrugertillid <- dst_meta("FORV1")
#man udhender med dst_meta og så navnet eller ID'et i gåseøjne så R forstår at det er tegn vi leder
#efter og ikke tal eller et argument vi er ved at skrive eller noget andet

forbrugertillid$variables
#Her der kigger vi på hvad der er i det vi har hentet
FORV1 <- dst_get_data("FORV1",
  query = 
    list(
    INDIKATOR = "*",
    Tid = "*"
)
)
#Så er det sku den svære del. vi Vil gerne lave en bestilling,
#Først skal vi bruge funktionen dst_get_data på vores datasæt som er FORV1
#bestillingen det er selve queryen, men det skal vi have gemt i en liste, så vi skal også bruge list()
#så putter vi vores variable ind som vi fandt ved $variables, og vi tager alle, derefter filtrer vi

sum(FORV1$TID >= as.POSIXct("1999-01-01"))

str(FORV1)

#subforv1 <- as.POSIXct.Date(FORV1$TID, "UTC-8")

altefterlort <- FORV1$TID>= as.POSIXct("1999-01-01")
#her bygger vi en logisk vektor, vi siger alt der større eller lig med 1991-01-01 skal vi have med
#og da det er sat op som en dato i datsættet skal vi bruge as.POSIXct

subforv1 <- FORV1[altefterlort , ]
#her der laver vi så et subset, på selve datsættet, hvor vi bruger vores logiske vektor
#og vi siger alle rækker som opfylder disse krav skal med i subsettet, og alle kolonner


length(forbrugertillid$values$Tid$id)

forbrugertillid$values$Tid$id[292:294]

dim(subforv1)

forbrugertillid$values$Tid$id

str(FORV1)

summary(subforv1)

unique(subforv1)

table(subforv1)



#prøve at lave om til piwot wider

library(tidyverse)

forv1bred <- pivot_wider(subforv1, names_from = "INDIKATOR", values_from = "value")

?pivot_wider

dim(forv1bred)


#Spørgsmål 5 Hvordan vælger du rækker fra en bestemt kategori og periode i R? Hvordan
#beholder du kun de kolonner, du skal bruge, og tjekker dit udsnit? (vigtig)

forv1bred2 <- pivot_wider(subforv1, names_from = "INDIKATOR", values_from = "value")

#subset(forv1bred2, forv1bred2$`F2 Familiens økonomiske situation i dag, sammenlignet med for et år siden`[253:335, 2])

efter_2020 <- FORV1$TID >= as.POSIXct("2020-01-01")

sum(efter_2020)

subsetforv1 <- FORV1[c(FORV1$TID, FORV1$INDIKATOR^"F2")]

unique(FORV1$INDIKATOR)

erF2 <- startsWith(FORV1$INDIKATOR,"F2 ")

sum(erF2)

?subset

begge <- efter_2020 & erF2

sum(begge)

head(begge)

tail(begge)

dataframef2 <- FORV1[erF2 & efter_2020, c("TID", "value") ]

dim(dataframef2)
summary(dataframef2)
head(dataframef2)
tail(dataframef2)
