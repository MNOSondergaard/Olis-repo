# OLA 5 - Opgave 2

library(readr)
library(dplyr)
library(ggplot2)


#### Opgave 2.1 – Opstille en cloud-arkitektur til systematisk indsamling af data fra bilbasen ####
#I skal implementere en arkitektur på en EC2-instans på AWS som kan opsamle data fra Bilbasen. Instansen
#skal være Ubuntu. Den skal bestykkes med en MySQL-database og R. I skal derpå hente data fra to
#forskellige lukkede søgninger efter eget valg og gemme dem i databasen som I allerede har sat op fra OLA4.
#Det er nu meget vigtigt at I inkluderer logning og at jeres script kan køre helt automatisk – det vil sige at det
#skal kunne eksekveres via linux cron og resultatet gemmes i en egnet datastruktur i MySQL. I skal have
#registreret data fra mindst 2 kørsler med et døgns mellemrum.
#I skal dokumentere jeres setup med skærmdumps fra AWS-konsollen (bl.a. jeres inbound rules), crontab,
#ER-diagram samt select’s fra databasen, hvor man kan se på timestamps, at der er tale om data fra mindst to
#forskellige kørsler. I skal som sædvanlig vedlægge jeres R-kode samt logfil på github. I skal forsøge at
#godgøre at jeres observationer eksisterer i virkeligheden.

#KONKLUSION: Scraperen kører via cron på vores Ubuntu-server på AWS og gemmer i bilbasen-databasen fra OLA4.
#Søgning 1 er Mercedes A-Klasse og søgning 2 er Mercedes CLA-Klasse, begge kontantpris fra forhandlere.
#Kørsel 1 var d. 3/12 kl. 12:20: 152 + 329 biler. Kørsel 2 var d. 4/12 kl. 09:00: 152 + 331 biler,
#med 5 nye, 7 ændrede priser og 6 solgte biler. Det står i bilbasen.log og i tabellen koersel
#Filerne til serveren:
#scrape_cron.R er scraperen, som cron kører
#bilbasenscript.sql udvider databasen fra OLA4 med søgning, tidsstempel og tabellen koersel
#bilbasen.log er logfilen fra de to kørsler

#SÅDAN VIRKER DET, KORT
#Scrape: Bilbasen bygger siden med JavaScript, så read_html alene ser ikke bilerne.
#chromote åbner derfor en Chrome uden skærm, venter 5-8 sek og giver os den færdige html.
#rvest finder så hver bil-kasse (article) og trækker carid, model, pris, år, km, sted og forhandler ud.
#carid er tallet i slutningen af linket, og det er nøglen der binder biler og pris sammen.
#Databasen: en ny bil kommer i biler. En ny pris kommer som en ny række i pris med dato,
#så prishistorikken bliver bevaret. En bil der forsvinder fra søgningen, markeres som solgt,
#men kun hvis vi fik mindst 90 % af bilerne med, ellers ville en halv kørsel "sælge" biler ved en fejl.
#Hver kørsel skriver én række pr. søgning i tabellen koersel, så man kan se hvornår den har kørt.
#Cron: cron er Linux' vækkeur. Linjen i crontab
#0 9 * * * cd ~/bilbasen && Rscript scrape_cron.R >> ~/logs/bilbasen.log 2>&1
#betyder minut 0, time 9, hver dag, hver måned, hver ugedag. Outputtet og fejl (2>&1) havner i bilbasen.log
#Login til databasen ligger i ~/.Renviron på serveren og aldrig i koden eller på GitHub

#priser.csv er hentet ud af databasen på serveren med denne SELECT:
#SELECT b.carid, b.soegning, p.pris, p.prisid
#FROM pris p JOIN biler b ON b.carid = p.carid
#WHERE b.soegning IS NOT NULL
#hent_nyt = FALSE bruger den gemte priser.csv, så scriptet kan køres uden adgang til serveren
#sæt den til TRUE for at hente de seneste cron-kørsler direkte fra MySQL på AWS
#det kræver en SSH-tunnel i Mac Terminal: ssh -i <nøgle.pem> -N -L 3307:127.0.0.1:3306 ubuntu@13.62.102.246
hent_nyt <- FALSE

if (hent_nyt) {
  library(DBI)
  library(RMariaDB)
  con <- dbConnect(MariaDB(),
                   dbname = "bilbasen",
                   host = "127.0.0.1",
                   port = 3307,
                   user = Sys.getenv("BILBASEN_DB_USER"),
                   password = Sys.getenv("BILBASEN_DB_PASS"))
  df_ny <- dbGetQuery(con, "SELECT b.carid, b.soegning, p.pris, p.prisid
                            FROM pris p JOIN biler b ON b.carid = p.carid
                            WHERE b.soegning IS NOT NULL")
  write_csv(df_ny, "Portefølje/OLA5/priser.csv")
  #hvornår cron har kørt, så man kan se at data er friske
  print(dbGetQuery(con, "SELECT * FROM koersel"))
  dbDisconnect(con)
}

df_priser <- read_csv("Portefølje/OLA5/priser.csv")

#der kommer kun en ny række i pris, når prisen ændrer sig
#så biler med mere end én række har fået en ny pris
df_aendring <- df_priser %>%
  group_by(carid, soegning) %>%
  arrange(prisid, .by_group = TRUE) %>%
  filter(n() > 1) %>%
  summarise(første = first(pris),
            seneste = last(pris),
            .groups = "drop") %>%
  mutate(aendring_pct = (seneste - første) / første * 100,
         retning = ifelse(aendring_pct < 0, "faldet", "steget"),
         model = ifelse(soegning == "soegning_1", "A-Klasse", "CLA-Klasse"))

#tallene til teksten
count(df_aendring, retning)
n_faldet <- sum(df_aendring$retning == "faldet")

#de mest almindelige prisændringer i kr.
df_aendring %>%
  mutate(forskel_kr = seneste - første) %>%
  count(forskel_kr, sort = TRUE) %>%
  head(10)

#KONKLUSION: 147 af de 150 biler med ny pris er faldet i pris siden OLA4, og kun 3 er steget.
#Det mest almindelige er et fald på 10.000 kr. (56 biler), derefter 15.000 kr. (39) og 5.000 kr. (22)
df_aendring %>%
  count(model, retning) %>%
  ggplot(aes(x = model, y = n, fill = retning)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = n), position = position_dodge(width = 0.9), vjust = -0.4) +
  scale_fill_manual(values = c(faldet = "green", steget = "red")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = paste(n_faldet, "af", nrow(df_aendring), "biler er faldet i pris siden OLA4"),
       x = "",
       y = "Antal biler",
       fill = "",
       caption = "Kilde: egne data fra Bilbasen, 17. nov. til 4. dec.") +
  theme_classic()
