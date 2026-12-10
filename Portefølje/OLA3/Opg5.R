
# OLA 3 - Opgave 5

library(httr)
library(jsonlite)
library(dplyr)
library(ggplot2)
#lubridate til at lave DMI's UTC-tid om til dansk tid
library(lubridate)


#### Opgave 5.1 – Dokumentationen ####
#I min video henter jeg dokumentationen fra et sted - confluence - som DMI ikke bruger mere. I skal
#finde og dokumentere hvor man nu kan finde de informationer I ser i videoen. Altså f.eks. skærmdump
#samt url for den tabel, hvor man ser alle stations id’er. Det er vigtigt at I får så mange dumps med
#som muligt, hvor I starter med API Gallery og slutter med baseurl til metObs.

#Ingen kode her. Skærmdumps og url'er står i rapporten
#Vi tester bare, at baseurl til metObs virker: vindstyrke i Århus Syd 19. november 2022
baseurl <- "https://opendataapi.dmi.dk/v2/metObs/collections/observation/items?"
res <- GET(paste0(baseurl, "stationId=06074&datetime=2022-11-19T00:00:00Z/2022-11-20T00:00:00Z&parameterId=wind_speed_past1h"))

#200 betyder OK
res$status_code
resdf <- fromJSON(httr::content(res, as = "text", encoding = "UTF-8"))
resdf$numberReturned


#### Opgave 5.2 – En graf med mangler ####
#Her er en graf over vindobservationer fra to stationer - Århus og Anholt - fra stormen i november ´22.
#Hvilken retning kom vinden fra? Hvordan ville I illustrere retningen på grafen? Lav samme graf
#(gerne meget bedre) for stormen, der i oktober 2023 hærgede Danmark.

#KONKLUSION: I november 2022 kom vinden næsten kun fra øst: 126 af 169 timer i Århus og 140 af 169 på Anholt.
#Retningen vises med pile på grafen: pilen peger dér, hvor vinden blæser hen

windforceparam <- "wind_speed_past1h"
windirparam    <- "wind_dir_past1h"

#Århus Syd og Anholt Havn (november 2022, grafen fra opgaven)
sid       <- "06074"
sidanholt <- "06079"

#Gedser og Kegnæs Fyr (Babet, oktober 2023). Babet ramte hårdest i det sydlige Danmark
sid_gedser  <- "06149"
sid_kegnaes <- "06119"

#Henter én parameter for én station og laver tidspunkterne om til tid
getdatafromdmi <- function(param, station, frd, tod) {
  varurl <- paste0("parameterId=", param, "&stationId=", station, "&datetime=", frd, "/", tod, "&limit=10000")
  res <- GET(paste0(baseurl, varurl))
  resdf <- fromJSON(httr::content(res, as = "text", encoding = "UTF-8"))
  obsdf <- resdf$features$properties
  windspeeddf <- obsdf[, c("observed", "value")]
  windspeeddf <- arrange(windspeeddf, observed)
  windspeeddf$observed <- as.POSIXct(windspeeddf$observed, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  #DMI giver tiden i UTC. Vi viser den i dansk tid
  windspeeddf$observed <- with_tz(windspeeddf$observed, "Europe/Copenhagen")
  return(windspeeddf)
}

#Styrke og retning for én station i en periode, samlet i én tabel
#stopifnot stopper, hvis antallet af målinger ikke passer
hent_vind <- function(station, fd, td) {
  styrke  <- getdatafromdmi(windforceparam, station, fd, td)
  retning <- getdatafromdmi(windirparam, station, fd, td)
  stopifnot(nrow(styrke) == nrow(retning))
  data.frame(observed = styrke$observed, force = styrke$value, dir = retning$value)
}

#Stormen i november 2022
totalwind       <- hent_vind(sid, "2022-11-14T00:00:00Z", "2022-11-21T00:00:00Z")
totalwindanholt <- hent_vind(sidanholt, "2022-11-14T00:00:00Z", "2022-11-21T00:00:00Z")

#Hvor kraftigt blæste det, og hvornår?
max(totalwind$force, na.rm = TRUE)
totalwind$observed[which.max(totalwind$force)]
max(totalwindanholt$force, na.rm = TRUE)
totalwindanholt$observed[which.max(totalwindanholt$force)]

#KONKLUSION: Anholt blæste mest med 12,6 m/s den 19. november kl. 20. Århus Syd toppede med 8,2 m/s den 16. november kl. 12 (dansk tid).
#12,6 m/s er hård vind, ikke storm efter DMI's skala
#Grafen fra opgaven: rød er Århus, blå er Anholt
ggplot(totalwind, aes(x = observed, y = force)) +
  geom_line(color = "red") +
  geom_line(data = totalwindanholt, aes(x = observed, y = force), color = "blue") +
  theme_classic()

#Hvilken retning kom vinden fra? dir er den retning vinden kommer FRA
#Fire sektorer: N, Ø, S, V. Vi lægger 45 grader til, så N går fra 315 til 45
#hos DMI betyder 0 vindstille og 360 nord, så 0 tælles ikke med
retning_navne <- c("N", "Ø", "S", "V")
sektor <- function(d) {
  d[d == 0] <- NA
  cut((d + 45) %% 360, breaks = c(0, 90, 180, 270, 360), labels = retning_navne, right = FALSE)
}
table(sektor(totalwind$dir))
table(sektor(totalwindanholt$dir))

#Stormen Babet, oktober 2023: Gedser og Kegnæs Fyr, 20.-23. oktober (UTC)
babet_gedser  <- hent_vind(sid_gedser,  "2023-10-20T00:00:00Z", "2023-10-23T00:00:00Z")
babet_kegnaes <- hent_vind(sid_kegnaes, "2023-10-20T00:00:00Z", "2023-10-23T00:00:00Z")

#Antal timer pr. station
nrow(babet_gedser)
nrow(babet_kegnaes)

table(sektor(babet_gedser$dir))
table(sektor(babet_kegnaes$dir))

#Hvor kraftig var stormen, og hvornår toppede den?
max(babet_gedser$force, na.rm = TRUE)
babet_gedser$observed[which.max(babet_gedser$force)]
max(babet_kegnaes$force, na.rm = TRUE)
babet_kegnaes$observed[which.max(babet_kegnaes$force)]

#Graf med styrke og retning. Pilene peger dér hvor vinden blæser hen
babet_gedser$station  <- "Gedser"
babet_kegnaes$station <- "Kegnæs Fyr"
begge <- rbind(babet_gedser, babet_kegnaes)

#En pil for hver 3. time, for hver station for sig
pile <- begge %>%
  group_by(station) %>%
  filter(row_number() %% 3 == 1) %>%
  ungroup()

#KONKLUSION: Babet toppede 20. oktober 2023 med 26,8 m/s ved Kegnæs Fyr kl. 19 og 18,9 m/s i Gedser kl. 20 (timemiddel, dansk tid).
#Vinden kom mest fra øst: 40 af 73 timer i Gedser og 41 af 73 ved Kegnæs. Ellers mest fra syd (25 og 26 timer), så pilene peger for det meste mod vest.
#DMI's eget højeste tal på Kegnæs er 28,3 m/s, men det er en 10-minutters middelvind, så det er højere end timemidlet
ggplot(begge, aes(x = observed, y = force, color = station)) +
  geom_line() +
  geom_text(data = pile, aes(angle = -90 - dir), label = "→", size = 9, show.legend = FALSE) +
  scale_color_manual(values = c("Gedser" = "blue", "Kegnæs Fyr" = "red")) +
  labs(title = "Stormen Babet, oktober 2023",
       x = "Tid (dansk tid)", y = "Vindhastighed (m/s)", color = "Station") +
  theme_classic()


#### Opgave 5.3 – Eksempler på anvendelse? ####
#Kan I finde links til steder, hvor virksomheder eller personer har brugt DMI’s API? Forklar business
#casen i jeres eksempler på anvendelse af API’et.

#Ingen kode her. Eksemplerne og links står i rapporten