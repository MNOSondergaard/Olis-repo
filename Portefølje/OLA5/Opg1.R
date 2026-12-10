# opgave1_plot.R - OLA5 opgave 1.1 #
# henter testen fra databasen via API'et og laver grafen til opgaven
# kør linje for linje med cmd + enter

library(jsonlite)    # fromJSON: JSON til dataframe
library(tidyverse)   # dplyr og ggplot2
library(lubridate)   # tid og datoer
library(plumber)     # 

# server og nøgle #
server <- "http://13.62.102.246:8000"
noegle <- Sys.getenv("SENSOR_API_KEY")   # ligger i .Renviron


# hent data #
# testen er fra i går, så vi henter de seneste 48 timer
url_passager  <- paste0(server, "/passages?timer=48&key=", noegle)
url_maalinger <- paste0(server, "/measurements?timer=48&key=", noegle)

df_passager_raa  <- fromJSON(url_passager)  %>% as_tibble()
df_maalinger_raa <- fromJSON(url_maalinger) %>% as_tibble()


# gør tiden læsbar #
# measured_at er millisekunder siden 1970, /1000 giver sekunder
df_passager <- df_passager_raa %>%
  mutate(tid = as_datetime(measured_at / 1000, tz = "Europe/Copenhagen"),
         retning = case_when(direction ==  1 ~ "ind",
                             direction == -1 ~ "ud",
                             TRUE            ~ "ukendt"))

df_maalinger <- df_maalinger_raa %>%
  mutate(tid = as_datetime(measured_at / 1000, tz = "Europe/Copenhagen"))


# kun testen kl. 15:30-16:15 #
start <- ymd_hm("2026-12-02 15:30", tz = "Europe/Copenhagen")
slut  <- ymd_hm("2026-12-02 16:15", tz = "Europe/Copenhagen")

df_maal <- df_maalinger %>%
  filter(tid >= start, tid <= slut, !is.na(distance_cm))   # kun målinger med ekko

df_test <- df_passager %>%
  filter(tid >= start, tid <= slut, location != "test")

df_pers <- df_test %>%
  filter(person == 1)


# tjek tallene #
nrow(df_test)               # skal give 59 passager
nrow(df_pers)               # skal give 26 personer
df_pers %>% count(retning)  # 11 ind, 9 ud, 6 ukendt
nrow(df_maal)               # skal give 262 målinger med afstand


# graf til 1.1 #
ggplot() +
  geom_point(data = df_maal, aes(x = tid, y = distance_cm),
             color = "black", size = 2) +
  geom_vline(data = df_pers, aes(xintercept = tid, color = retning),
             alpha = 1) +
  scale_color_manual(values = c(ind = "green", ud = "red", ukendt = "pink")) +
  labs(title = "Sensoren fangede 26 af 37 personer i indgangen på EK Lyngby",
       subtitle = "Sorte punkter er målinger. Stregerne er personer, farvet efter retning",
       x = "Tid d. 2. december", y = "Afstand (cm)", color = "Retning",
       caption = "Kilde: egne målinger med HC-SR04, gemt i MySQL på AWS") +
  theme_classic()

ggsave("OLA5/graf_1_1.png", width = 10, height = 5, dpi = 300)

