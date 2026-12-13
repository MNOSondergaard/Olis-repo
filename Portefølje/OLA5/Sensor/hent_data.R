# ============================================================
# hent_data.R - sensor (OLA5 opgave 1)
# Henter persontællerens data fra databasen via API'et.
# Kør i RStudio på din egen Mac. Kør linje for linje med cmd + enter.
# ============================================================

library(jsonlite)    # fromJSON: JSON -> data frame
library(tidyverse)   # dplyr, ggplot2 osv.
library(lubridate)   # tid og datoer


# ---- 1. Hvor er serveren, og hvad er nøglen? -------------------
server <- Sys.getenv("SENSOR_SERVER")    # fx http://<server-ip>:8000, ligger i .Renviron
noegle <- Sys.getenv("SENSOR_API_KEY")   # samme som API_KEY i sketchen og SENSOR_API_KEY på serveren


# ---- 2. Hent data ----------------------------------------------
# Vi skruer en URL sammen og beder om de seneste 1000 timer (Caspers testdata er fra 2. dec).
# Prøv at åbne URL'en i browseren: så ser du den rå JSON.
url_passager <- paste0(server, "/passages?timer=1000&key=", noegle)
url_maalinger <- paste0(server, "/measurements?timer=1000&key=", noegle)

passager_raa  <- fromJSON(url_passager)  %>% as_tibble()
maalinger_raa <- fromJSON(url_maalinger) %>% as_tibble()

glimpse(passager_raa)   # se hvilke kolonner vi har fået


# ---- 3. Gør tiden læsbar ---------------------------------------
# measured_at er millisekunder siden 1970. /1000 = sekunder -> dansk tid.
passager <- passager_raa %>%
  mutate(tid = as_datetime(measured_at / 1000, tz = "Europe/Copenhagen"),
         retning = case_when(direction ==  1 ~ "ind",
                             direction == -1 ~ "ud",
                             TRUE            ~ "ukendt"))

maalinger <- maalinger_raa %>%
  mutate(tid = as_datetime(measured_at / 1000, tz = "Europe/Copenhagen"))


# ---- 4. Kun testen ----------------------------------------------
# Ret tiderne til den test, du vil kigge på.
start <- ymd_hm("2026-12-02 12:00", tz = "Europe/Copenhagen")
slut  <- ymd_hm("2026-12-02 12:45", tz = "Europe/Copenhagen")

test <- passager %>%
  filter(tid >= start, tid <= slut, location != "test")


# ---- 5. Første tal ----------------------------------------------
test %>% count(person)               # personer (1) og ikke-personer (0)

test %>%
  filter(person == 1) %>%
  count(retning)                     # ind, ud og ukendt


# ---- 6. Første plot: personer pr. 5 minutter --------------------
test %>%
  filter(person == 1) %>%
  mutate(interval = floor_date(tid, "5 minutes")) %>%
  count(interval, retning) %>%
  ggplot(aes(x = interval, y = n, fill = retning)) +
  geom_col() +
  labs(title = "Personer ved hovedindgangen pr. 5 min",
       x = "Tid", y = "Antal personer", fill = "Retning")
