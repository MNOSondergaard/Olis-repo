# OLA 4 - Opgave 1


#### Opgave 1.1 – Hente data fra Bilbasen ####
#Bilerne som I henter i opgave 1.1 skal bruges i opgave 2 når de skal gemmes i en database.
#I skal hente udvalgte biler fra bilbasen.dk. Hent så mange som muligt i en ”lukket” serie. I kan f.eks
#vælge VW, benzin. Når I henter data, skal I ud over de oplagte data også huske at gemme linket så
#man kan hente flere data på hver bil. I skal også hente information om forhandleren men bestemmer
#selv hvor meget og hvor detaljeret. Og I skal også finde bilens id som er gemt i html-koden.

#KONKLUSION: Vi har hentet alle Mercedes til kontantpris fra forhandlere på Bilbasen: 2.854 biler fordelt på 96 sider (18/11).
#Vi bruger den gemte kørsel fra 17/11, så tallene kan genskabes. Efter rensning er der 2.821 biler tilbage.
#Forhandleren kendes på logoet, og 667 annoncer har mail og 952 telefonnummer i salgsteksten
#OBS: scrapingen åbner Chrome og tager ca. 10 minutter. Rensningen nederst kan køres alene ud fra den gemte kørsel

#vi tager kun personbiler, Mercedes, kontantpris, forhandlere og køb (ikke leasing)

#scrape_igen = FALSE springer de lange scrapes over og bruger de gemte kørsler i stedet
#sæt den til TRUE for at hente nye data. Det åbner Chrome og tager ca. 10 minutter pr. side
scrape_igen <- FALSE

# ---------- Pakker ----------
#chromote styrer en rigtig Chrome, fordi Bilbasen bygger siden med JavaScript
library(chromote)
#rvest læser html'en
library(rvest)
#dplyr til bind_rows, distinct og mutate
library(dplyr)
#stringr til regulære udtryk
library(stringr)

# ---------- URL ----------
#pricetype=Retail giver kun kontantpris, så engros/CVR og biler uden afgift ryger ud
#sellertypes=dealer giver kun forhandlere og ingen private
#fanen "Køb" er valgt fra start, så leasing er ikke med
baseurl <- "https://www.bilbasen.dk/brugt/bil/mercedes?pricetype=Retail&sellertypes=dealer"

if (scrape_igen) {
  # ---------- Start browser ----------
  #åbner browseren
  a <- ChromoteSession$new()
  #viser browseren, så vi kan se hvad der sker
  a$view()
  #skal sige "ChromoteSession" "R6", ellers kan vi ikke scrape
  class(a)
}

# ---------- Funktion 1: hent én bil ----------
#vi bruger data-e2e hvor det findes. Bilbasen bruger dem selv til test, så de skifter ikke navn
#ellers starten af klassenavnet med [class^=...], fordi endelsen (fx __6B3kE) kan skifte

hent_bil <- function(kasse) {
  
  #linket står i href og ikke i teksten
  link <- kasse %>%
    html_element("a[data-e2e='search-result-link']") %>%
    html_attr("href")
  
  #carid er det sidste tal i linket. \\d+ er et eller flere cifre, og $ betyder at de skal stå til sidst
  carid <- str_extract(link, "\\d+$")
  
  #modellen, fx "Mercedes EQB250", står i data-e2e-value
  model <- kasse %>%
    html_element("h3[data-e2e='listing-make-model']") %>%
    html_attr("data-e2e-value")
  
  #variant er hele titlen minus modellen, fx "Progressive 5d"
  #fixed() læser model som almindelig tekst, så + og ( ikke bliver til regex
  variant <- kasse %>%
    html_element("[data-e2e='search-result-make-model']") %>%
    html_text2() %>%
    str_remove(fixed(model)) %>%
    str_trim()
  
  #pris: vi fjerner alt der ikke er et tal, så "394.900 kr." bliver 394900. ^ inde i [ ] betyder "ikke"
  #uden for [ ] betyder ^ starten af teksten
  pris <- kasse %>%
    html_element("[data-e2e='search-result-price']") %>%
    html_text2() %>%
    str_remove_all("[^0-9]") %>%
    as.numeric()
  
  #egenskaber: [1] er årgang og [2] er km. de bliver lavet til tal i rensningen
  #[class^='Listing_properties'] betyder at class starter med Listing_properties
  #her betyder ^ altså "starter med"
  egenskaber <- kasse %>%
    html_elements("[class^='Listing_properties'] div") %>%
    html_text2()
  
  #alle detaljer (gear, brændstof, km/l, rækkevidde) samles i én tekst
  #rækkefølgen er forskellig for el og benzin, så vi deler dem op senere
  detaljer <- kasse %>%
    html_elements("[class^='ListingDetails_listItem']") %>%
    html_text2() %>%
    paste(collapse = " | ")
  
  #salgsteksten. her skriver forhandleren tit navn, adresse og telefon
  beskrivelse <- kasse %>%
    html_element("[class^='Listing_description']") %>%
    html_text2()
  
  #by og område
  sted <- kasse %>%
    html_element("[class^='Listing_location']") %>%
    html_text2()
  
  #logoet står to gange på siden, og html_element tager kun det første
  #samme logo betyder samme forhandler, så vi bruger det som forhandler-id
  forhandlerlogo <- kasse %>%
    html_element("img[alt='Forhandlerlogo']") %>%
    html_attr("src")
  
  #én række pr. bil. mangler et felt, bliver det NA, så kolonnerne ikke bliver forskudt
  data.frame(
    carid          = carid,
    link           = link,
    model          = model,
    variant        = variant,
    pris           = pris,
    årgang         = egenskaber[1],
    km             = egenskaber[2],
    detaljer       = detaljer,
    beskrivelse    = beskrivelse,
    sted           = sted,
    forhandlerlogo = forhandlerlogo,
    #datoen skal bruges i opgave 2
    scrapedate     = Sys.Date()
  )
}


# ---------- Funktion 2: hent én side (ca. 30 biler) ----------
hent_side <- function(side_nr) {
  a$go_to(paste0(baseurl, "&page=", side_nr))
  
  #tilfældig pause på 5-8 sek, så JavaScript kan nå at loade, og vi ikke spammer Bilbasen
  Sys.sleep(sample(5:8, 1))
  
  #henter hele siden, når JavaScript er færdig, og giver den til rvest
  html <- a$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  kasser <- read_html(html) %>%
    #hver bil ligger i en <article>
    html_elements("article")
  
  #skriver i konsollen hvor langt vi er
  cat("Side", side_nr, ":", length(kasser), "biler\n")
  
  #er siden tom, er noget gået galt, så vi laver en fejl med vilje, som tryCatch fanger
  if (length(kasser) == 0) stop(paste("ingen biler på side", side_nr))
  
  #kører hent_bil på alle 30 biler
  lapply(kasser, hent_bil) %>%
    #samler de 30 rækker i én data frame
    bind_rows()
}


# ---------- Selve scrapingen. Kører kun, hvis scrape_igen er TRUE ----------
if (scrape_igen) {
  # ---------- Test: én side før vi kører det hele ----------
  test <- hent_side(1)
  #ca. 30
  nrow(test)
  #NA pr. kolonne, skal være 0 eller tæt på
  colSums(is.na(test))
  head(test)
  
  
  # ---------- Hvor mange sider er der? ----------
  #læser "Viser: 2.854 biler til salg" og regner antal sider ud, 30 biler pr. side
  a$go_to(baseurl)
  Sys.sleep(5)
  side_tekst <- read_html(a$Runtime$evaluate("document.documentElement.outerHTML")$result$value) %>%
    html_text2()
  
  antal_biler <- side_tekst %>%
    str_extract("Viser:\\s*[0-9.]+") %>%
    str_remove_all("[^0-9]") %>%
    as.numeric()
  
  #ceiling runder op, så den sidste halve side kommer med
  antal_sider <- ceiling(antal_biler / 30)
  antal_biler
  #2.854 biler giver 96 sider (18/11)
  antal_sider
  
  
  # ---------- Scrape alle sider ----------
  #her gemmer vi hver side
  liste_sider <- list()
  #her skriver vi sider der fejler
  fejlede     <- c()
  
  for (i in 1:antal_sider) {
    #tryCatch prøver at hente siden. går det galt, skriver den fejlen i konsollen
    #og giver fejlen tilbage i stedet for at stoppe loopet
    resultat <- tryCatch(
      hent_side(i),
      error = function(e) {
        cat("Fejl på side", i, ":", conditionMessage(e), "\n")
        e
      }
    )
    
    #inherits tjekker om det er en fejl. er det en fejl, skriver vi sidenummeret ned
    #er det data, gemmer vi siden
    if (inherits(resultat, "error")) {
      fejlede <- c(fejlede, i)
    } else {
      liste_sider[[i]] <- resultat
    }
    
    #backup efter hver side
    saveRDS(liste_sider, "Portefølje/OLA4/bilbasen_midlertidig.rds")
  }
  
  #sider der skal køres igen. er den tom, gik alt godt
  fejlede
  
  #kører de fejlede sider igen (springes over hvis der ingen er)
  for (i in fejlede) {
    #giver fejlen tilbage i stedet for at stoppe
    resultat <- tryCatch(hent_side(i), error = function(e) e)
    if (!inherits(resultat, "error")) liste_sider[[i]] <- resultat
  }
  
  
  # ---------- Saml og fjern dubletter ----------
  #nye annoncer skubber biler ned på næste side, så samme bil kan komme med to gange
  df_mercedes <- bind_rows(liste_sider) %>%
    distinct(carid, .keep_all = TRUE)
  
  #skal passe med antal_biler
  nrow(df_mercedes)
  #NA pr. kolonne
  colSums(is.na(df_mercedes))
}


# ---------- Rensning af scrapet fra 17/11 ----------
#et scrape giver lidt andre biler hver dag. derfor bruger 1.2 og opgave 2 den gemte kørsel fra 17/11,
#så vi kan få de samme tal igen
df_mercedes_OLA <- readRDS("Portefølje/OLA4/df_mercedes_OLA_v2.rds")

#samme bil kan stå på to sider, så vi beholder kun én række pr. carid
df_mercedes_OLA <- distinct(df_mercedes_OLA, carid, .keep_all = TRUE)

# ---------- Forhandlerinfo og pris til opgave 2 ----------
#beskrivelsen er salgsteksten. nogle forhandlere skriver mail og telefon i den, og dem henter vi med regulære udtryk
#regulært udtryk for mail = alt uden mellemrum før og efter @
email <- str_extract(df_mercedes_OLA$beskrivelse, "\\S+@\\S+")

#telefon: \\b = her starter eller slutter et tal
#[2-9] = første ciffer er fra 2-9, \\d = næste ciffer er fra 0-9
#mellemrum + ? = mellemrummet må være der 0 eller 1 gang
#\\d{2} = to cifre. det gentages tre gange, så det i alt er 8 cifre
#\\b til sidst = tallet er slut, så vi ikke tager et stykke af et længere tal
telefon <- str_extract(df_mercedes_OLA$beskrivelse, "(\\+45 ?)?\\b[2-9]\\d ?\\d{2} ?\\d{2} ?\\d{2}\\b")

#fjerner +45 og mellemrum, så alle numre står som 8 cifre
telefon <- str_remove_all(telefon, "\\+45|\\s")

#NA hvor forhandleren ikke oplyser det
df_mercedes_OLA$email <- email
df_mercedes_OLA$telefon <- telefon
rm(email, telefon)

#667 mails og 952 numre udfyldt
colSums(is.na(df_mercedes_OLA))

#henter tallet (cifre og punktummer), fjerner tusindtalspunktummer og gør det til tal
df_mercedes_OLA <- df_mercedes_OLA %>%
  mutate(pris_kr = pris %>%
           str_extract("[\\d.]+") %>%
           str_remove_all("\\.") %>%
           as.numeric())

#gemmer den scrapede kørsel med forhandlerinfo og pris til opgave 2
saveRDS(df_mercedes_OLA, "Portefølje/OLA4/df_mercedes_OLA_forhandler.rds")

# ---------- 1. lav kolonnerne ----------
df_mercedes_renset <- df_mercedes_OLA %>%
  #fjerner 1 dublet
  distinct(carid, .keep_all = TRUE) %>%
  mutate(
    #"334.900 kr." bliver til 334900
    pris      = as.numeric(str_remove_all(pris, "[^0-9]")),
    #tallet før / er måneden (^ betyder starten)
    måned     = as.numeric(str_extract(årgang, "^\\d+")),
    #fire cifre til sidst er året ($ betyder slutningen)
    år        = as.numeric(str_extract(årgang, "\\d{4}$")),
    #"69.000 km" bliver til 69000
    km        = as.numeric(str_remove_all(km, "[^0-9]")),
    #brændstof er sidste del af detaljer, fx "Diesel"
    brændstof = str_trim(str_extract(detaljer, "[^|]+$")),
    #nye biler uden 1. registrering
    ny_uregistreret = årgang == "-"
  )

# ---------- 2. tjek ----------
#2.836
nrow(df_mercedes_renset)
#3 NA i måned og år, det er de nye biler
colSums(is.na(df_mercedes_renset[, c("pris", "måned", "år", "km")]))
#El, Benzin, Diesel og Plug-in
count(df_mercedes_renset, brændstof)
#3
sum(df_mercedes_renset$ny_uregistreret)
summary(df_mercedes_renset$år)
summary(df_mercedes_renset$km)
summary(df_mercedes_renset$pris)

#outliers, som vi har tjekket på Bilbasen
df_mercedes_renset %>% filter(is.na(år)) %>% select(model, årgang, km, pris, link)
#nye biler fra 2026 uden 1. registrering, så NA er rigtigt

df_mercedes_renset %>% arrange(pris) %>% select(model, årgang, km, pris, link) %>% head(5)
#den billigste (9.800 kr.) er et mekanikertilbud. resten er gamle dieselbiler med høj km, og de er ægte

df_mercedes_renset %>% arrange(desc(pris)) %>% select(model, årgang, km, pris, link) %>% head(5)
#AMG GT 63 og GT C, prisen passer, de er ægte

df_mercedes_renset %>% arrange(desc(km)) %>% select(model, årgang, km, pris, link) %>% head(5)
#gamle E-klasser (typisk taxaer) og 1 Sprinter, lave priser, de er ægte

df_mercedes_renset %>% arrange(år) %>% select(model, årgang, km, pris, link) %>% head(5)
#veteranbiler (190 SL fra 1956-61) med samlerpriser. de er ægte, men kommer ikke med i 1.2

# ---------- 3. fjern ----------
df_mercedes_renset <- df_mercedes_renset %>%
  #mekanikertilbuddet til 9.800 kr.
  filter(carid != "5736777")

#2.835
nrow(df_mercedes_renset)

#erhvervskøretøjer. samme filter som på de tyske data i 1.2
erhverv <- "sprinter|vito|citan|kasten|actros|arocs|atego|antos|axor|unimog|econic|kran|kipper|lkw|sattel"

df_mercedes_renset %>%
  filter(str_detect(paste(model, variant), regex(erhverv, ignore_case = TRUE))) %>%
  #14 varebiler (Sprinter, Vito, Citan m.fl.)
  select(model, variant, pris)

df_mercedes_renset <- df_mercedes_renset %>%
  #mekanikertilbuddet til 9.800 kr.
  filter(carid != "5736777",
         #og erhvervskøretøjerne
         !str_detect(paste(model, variant), regex(erhverv, ignore_case = TRUE)))

#2.821
nrow(df_mercedes_renset)

# ---------- 4. gem ----------
saveRDS(df_mercedes_renset, "Portefølje/OLA4/df_mercedes_renset.rds")


#### Opgave 1.2 – Hente biler fra Tyskland ####
#Det påstås, at det er billigere at hente biler fra Tyskland til Danmark da prisen bliver lavere, selv når
#afgiften er betalt. For at undersøge den hypotese skal I hente så mange biler som muligt fra
#www.autoscout24.de af samme mærke som I har hentet fra Bilbasen.

#KONKLUSION: Elbiler er typisk billigere at hente i Tyskland, benzinbiler er ikke.
#Med 45 % afgift er den tyske bil billigst på danske plader i 37 % af benzin-grupperne og 48 % af diesel-grupperne.
#Resultatet afhænger af afgiften: ved 35 % / 45 % / 55 % er benzin billigst i DE i 45 % / 37 % / 22 % af grupperne,
#og diesel i 60 % / 48 % / 16 %

#bygger på vores scrape fra Bilbasen, men rettet så hele prisskalaen kommer med,
#og så udvalget passer med Bilbasen (brugte biler og kun forhandlere)

# ---------- Pakker ----------
#chromote styrer en rigtig Chrome, fordi autoscout24 bygger siden med JavaScript
library(chromote)
#rvest læser html'en
library(rvest)
#dplyr til bind_rows, distinct, filter og mutate
library(dplyr)
#stringr til tekst
library(stringr)
#tryCatch er indbygget i R, så den skal ikke have en pakke

# ---------- URL ----------
#cy=D giver biler i Tyskland
#atype=C giver personbiler
#ustate=U giver kun brugte biler (vores første version havde N%2CU, som også tog nye med)
#custtype=D giver kun forhandlere som på Bilbasen. vi filtrerer også på sælgertype bagefter for en sikkerheds skyld
#damaged_listing tager skadede biler ud
#sort=age&desc=1 giver de nyeste annoncer først. det er neutralt i forhold til pris, så vi ikke kun får
#de billigste i hvert interval (vores første version med sort=price gav lige præcis det problem)
baseurl <- "https://www.autoscout24.com/lst/mercedes-benz?cy=D&atype=C&ustate=U&custtype=D&damaged_listing=exclude&ocs_listing=include&powertype=kw&sort=age&desc=1"


# ---------- Funktion 1: hent én tysk bil ----------
#autoscout24 lægger næsten alt som data-attributter direkte på <article>,
#så vi kan læse rene værdier uden at rense tekst
hent_tysk_bil <- function(kasse) {
  attrs <- html_attrs(kasse)
  
  #henter en attribut. findes den ikke, bliver den NA, så kolonnerne ikke bliver forskudt
  hent <- function(navn) if (navn %in% names(attrs)) attrs[[navn]] else NA
  
  titel <- kasse %>% html_element("h2") %>% html_text2()
  
  #linket står ikke i html'en, fordi siden åbnes med JavaScript. derfor bygger vi det ud fra guid
  #testet 19/11: /offers/<guid> åbner bilens side
  link <- paste0("https://www.autoscout24.com/offers/", hent("data-guid"))
  
  #forhandlerens side på autoscout24 bruger vi som forhandler-id
  forhandler_link <- kasse %>%
    html_element("a[href*='/dealerinfo/']") %>%
    html_attr("href")
  
  forhandler <- kasse %>%
    html_element("[data-testid='dealer-company-name']") %>%
    html_text2()
  
  forhandler_adresse <- kasse %>%
    html_element("[data-testid='dealer-address']") %>%
    html_text2()
  
  data.frame(
    #autoscouts id på bilen (ligesom carid)
    guid               = hent("data-guid"),
    link               = link,
    #bruges til at smide reklamer for andre mærker ud
    make               = hent("data-make"),
    #fx "e 220"
    model              = hent("data-model"),
    titel              = titel,
    #pris i euro som rent tal
    pris_eur           = as.numeric(hent("data-price")),
    km                 = as.numeric(hent("data-mileage")),
    #fx "10-2018" eller "new"
    første_reg         = hent("data-first-registration"),
    #fx "d" for diesel (oversættes bagefter)
    brændstof_kode     = hent("data-fuel-type"),
    #d er forhandler og p er privat
    sælgertype         = hent("data-seller-type"),
    postnr             = hent("data-listing-zip-code"),
    forhandler         = forhandler,
    forhandler_adresse = forhandler_adresse,
    #forhandler-id
    forhandler_link    = forhandler_link,
    scrapedate         = Sys.Date()
  )
}


# ---------- Funktion 2: hent én side (ca. 20 biler) ----------
hent_tysk_side <- function(url, side_nr) {
  #Page$navigate venter ikke på alle reklamerne. go_to kunne hænge på autoscout24
  a$Page$navigate(paste0(url, "&page=", side_nr))
  #pause, så JavaScript kan nå at loade, og vi ikke spammer siden
  Sys.sleep(sample(5:8, 1))
  
  html <- a$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  kasser <- read_html(html) %>% html_elements("article")
  
  cat("  side", side_nr, ":", length(kasser), "biler\n")
  
  #en tom side betyder at intervallet er tømt. det er ikke en fejl, så vi giver NULL og loopet går videre
  if (length(kasser) == 0) return(NULL)
  
  lapply(kasser, hent_tysk_bil) %>% bind_rows()
}


# ---------- Funktion 3: hent ét prisinterval (flere sider) ----------
hent_interval <- function(fra, til, max_sider) {
  #ny browser pr. interval, så Chrome ikke løber tør for hukommelse
  a <<- ChromoteSession$new()
  url <- paste0(baseurl, "&pricefrom=", fra, "&priceto=", til)
  cat("interval", fra, "-", til, "€\n")
  
  liste <- list()
  for (side in 1:max_sider) {
    #tryCatch prøver at hente siden. går det galt, skriver den fejlen i konsollen
    #og giver fejlen tilbage (ikke NULL, for NULL betyder at intervallet er tømt)
    df_side <- tryCatch(
      hent_tysk_side(url, side),
      error = function(e) {
        cat("  Fejl:", conditionMessage(e), "\n")
        e
      }
    )
    
    if (inherits(df_side, "error")) {
      #<<- gemmer uden for funktionen
      fejlede <<- c(fejlede, paste0(url, "&page=", side))
      #browseren er måske gået ned, så vi starter en ny
      a <<- ChromoteSession$new()
      Sys.sleep(5)
      next
    }
    
    #tom side betyder ikke flere biler i intervallet
    if (is.null(df_side)) break
    liste[[side]] <- df_side
  }
  
  a$close()
  bind_rows(liste)
}


# ---------- Smalle prisintervaller, så hele prisskalaen kommer med ----------
#vores første version: 7 brede intervaller x 25 sider, sorteret efter pris
#det gav kun de ca. 500 billigste i hvert interval (fx intet mellem 52.500 og 150.000 €)
#nu: intervaller på 5.000 € x 5 sider (ca. 100 biler), så vi dækker jævnt fra 1.000 til over 150.000 €
#sidste interval er åbent opad (dyre AMG'er)
grænser <- c(seq(1000, 150000, by = 5000), 9999999)
df_intervaller <- data.frame(
  fra = head(grænser, -1),
  til = tail(grænser, -1)
)
#ca. 30 intervaller
nrow(df_intervaller)

#5 sider x 20 biler giver ca. 100 biler pr. interval
SIDER_PR_INTERVAL <- 5


# ---------- Selve scrapingen. Kører kun, hvis scrape_igen er TRUE ----------
if (scrape_igen) {
  # ---------- Test: ét interval og én side før vi kører det hele ----------
  fejlede <- c()
  test <- hent_interval(30000, 35000, max_sider = 1)
  #ca. 20
  nrow(test)
  #0 eller få NA (19/11: 0 NA, 20 biler, kun "d")
  colSums(is.na(test))
  #skal kun give "d", hvis custtype=D virker
  table(test$sælgertype)
  head(test)
  
  
  # ---------- Kør alle intervaller ----------
  liste_tysk <- list()
  fejlede    <- c()
  
  for (i in 1:nrow(df_intervaller)) {
    liste_tysk[[i]] <- hent_interval(df_intervaller$fra[i], df_intervaller$til[i],
                                     max_sider = SIDER_PR_INTERVAL)
    #backup efter hvert interval
    saveRDS(liste_tysk, paste0("Portefølje/OLA4/tyskland_backup_", Sys.Date(), ".rds"))
  }
  
  #antal biler pr. interval. ca. 100, færre i de dyre
  sapply(liste_tysk, nrow)
  #sider der fejlede. 0 betyder at alt gik godt
  length(fejlede)
  
  #kører de fejlede sider igen (springes over hvis der ingen er)
  a <- ChromoteSession$new()
  liste_rest <- list()
  for (link in fejlede) {
    url  <- str_remove(link, "&page=\\d+$")
    side <- as.numeric(str_extract(link, "\\d+$"))
    #giver fejlen tilbage i stedet for at stoppe
    df_side <- tryCatch(hent_tysk_side(url, side), error = function(e) e)
    if (!inherits(df_side, "error") && !is.null(df_side)) liste_rest[[link]] <- df_side
  }
  liste_tysk <- c(liste_tysk, liste_rest)
}

# ---------- Den gemte tyske kørsel fra 19/11 ----------
#ligesom på Bilbasen bruger vi den gemte kørsel, så tallene kan genskabes
#backup-filen er rådata: én data frame pr. prisinterval (30 i alt)
if (!scrape_igen) {
  liste_tysk <- readRDS("Portefølje/OLA4/tyskland_backup_2026-11-19.rds")
}
#30 intervaller
length(liste_tysk)

# ---------- Saml og ryd op ----------
df_tyskland <- bind_rows(liste_tysk) %>%
  #samme bil kan dukke op to gange, når biler rykker sider
  distinct(guid, .keep_all = TRUE) %>%
  filter(
    #smider reklamer for andre mærker ud
    make == "mercedes-benz",
    #kun forhandlere (som Bilbasen)
    sælgertype == "d",
    #under 1.000 € er pladsholderpriser
    pris_eur > 1000,
    #kun brugte biler
    første_reg != "new"
  )

nrow(df_tyskland)

#brændstofkoderne laves om til de samme navne som på Bilbasen
#tjek koderne med count(df_tyskland, brændstof_kode) og et par stikprøver på siden,
#før vi stoler på oversættelsen
count(df_tyskland, brændstof_kode)

df_tyskland <- df_tyskland %>%
  mutate(
    brændstof = case_when(
      brændstof_kode == "b" ~ "Benzin",
      brændstof_kode == "d" ~ "Diesel",
      brændstof_kode == "e" ~ "El",
      #el/benzin og el/diesel (plug-in og mild hybrid)
      brændstof_kode %in% c("2", "3") ~ "Hybrid",
      #LPG, brint osv.
      TRUE ~ "Andet"
    ),
    #"10-2018" giver 10
    måned = as.numeric(str_extract(første_reg, "^\\d{2}")),
    #"10-2018" giver 2018
    år    = as.numeric(str_extract(første_reg, "\\d{4}$")),
    
    #momsreglen ved import: under 6.000 km eller under 6 mdr. siden 1. reg. tæller som "ny", og så skal der dansk moms på (25 %)
    alder_mdr = (as.numeric(format(scrapedate, "%Y")) - år) * 12 +
      (as.numeric(format(scrapedate, "%m")) - måned),
    ny_moms   = km < 6000 | alder_mdr < 6
  )

count(df_tyskland, brændstof)
sum(df_tyskland$ny_moms, na.rm = TRUE)
colSums(is.na(df_tyskland))
summary(df_tyskland$pris_eur)


#2.837 biler efter saml og ryd op
nrow(df_tyskland)

# ---------- Outlier-tjek ----------

df_tyskland %>% arrange(desc(pris_eur)) %>% select(model, titel, år, km, pris_eur, link) %>% head(5)
df_tyskland %>% arrange(pris_eur)       %>% select(model, titel, år, km, pris_eur, link) %>% head(5)
df_tyskland %>% arrange(år)             %>% select(model, titel, år, km, pris_eur, link) %>% head(5)
df_tyskland %>% arrange(desc(km))       %>% select(model, titel, år, km, pris_eur, link) %>% head(5)

#Vi har nogle biler der har "pladsholder-priser" da de først er tilgængelige i maj-måned 2027.
#Det er antaget at det er pladsholder-priser da bilernes pris ikke matcher markedsprisen

#forudannoncer ("available fra 2027") med pladsholderpris på 500.000 €, tjekket på siden
#se dem først
df_tyskland %>% filter(pris_eur == 500000) %>% select(model, titel, år, km, pris_eur)

df_tyskland <- df_tyskland %>%
  filter(pris_eur != 500000)

nrow(df_tyskland)

#nu tjekker vi for varebiler

#varebiler, der er kommet med selvom atype=C kun skulle give personbiler
df_tyskland %>% filter(model == "unknown") %>% count(titel) %>% head(10)
df_tyskland %>% filter(str_detect(titel, regex("sprinter|vito|citan|kasten", ignore_case = TRUE))) %>% nrow()

#Der er kommet varebiler og lastbiler med, vi antager at forhandleren har sat den forkerte kategori, dem fjerner vi

#erhvervskøretøjer (varebiler og lastbiler), der er kommet med selvom atype=C
erhverv <- "sprinter|vito|citan|kasten|actros|arocs|atego|antos|axor|unimog|econic|kran|kipper|lkw|sattel"

df_tyskland %>%
  filter(str_detect(titel, regex(erhverv, ignore_case = TRUE))) %>%
  #ser hvilke der bliver ramt, før vi fjerner dem
  count(model, sort = TRUE)

df_tyskland <- df_tyskland %>%
  #! betyder ikke
  filter(!str_detect(titel, regex(erhverv, ignore_case = TRUE)))

nrow(df_tyskland)

#står der stadig erhvervskøretøjer blandt de modeller der er tilbage?
df_tyskland %>% count(model, sort = TRUE) %>% as_tibble() %>% print(n = Inf)

#samme filter på de danske data, så begge lande behandles ens
df_mercedes_renset <- readRDS("Portefølje/OLA4/df_mercedes_renset.rds")
df_mercedes_renset %>%
  filter(str_detect(paste(model, variant), regex(erhverv, ignore_case = TRUE))) %>%
  select(model, variant, pris)

df_mercedes_renset <- df_mercedes_renset %>%
  filter(!str_detect(paste(model, variant), regex(erhverv, ignore_case = TRUE)))
saveRDS(df_mercedes_renset, "Portefølje/OLA4/df_mercedes_renset.rds")

#gemmer det færdige tyske datasæt, efter alt er fjernet
saveRDS(df_tyskland, "Portefølje/OLA4/df_tyskland_v2.rds")

#2.623
nrow(df_tyskland)


#Nu går vi til at teste hypotesen,
# ---------- Er tyske biler billigere? ----------
#først gør vi de to datasæt sammenlignelige
library(dplyr)
library(stringr)

df_dk <- readRDS("Portefølje/OLA4/df_mercedes_renset.rds")
df_de <- readRDS("Portefølje/OLA4/df_tyskland_v2.rds")

#2.821
nrow(df_dk)
#2.623
nrow(df_de)

#fast kurs, kronen er bundet til euroen
eur_dkk <- 7.46

# ---------- fælles afgrænsning ----------
#kun biler fra 2010 og frem, fordi veteranbiler har samlerpriser og egne afgiftsregler
#kun El, Benzin og Diesel. hybrid kan ikke sammenlignes, fordi autoscout blander mild hybrid ind
dk <- df_dk %>%
  filter(!is.na(år), år >= 2010,
         brændstof %in% c("El", "Benzin", "Diesel")) %>%
  mutate(land = "DK",
         #"Mercedes E220 d" bliver til "e220 d"
         model_kort = str_to_lower(str_remove(model, "^Mercedes ")),
         #"e220 d" bliver til "e220d"
         model_kort = str_remove_all(model_kort, " "),
         pris_dkk = pris) %>%
  select(land, model_kort, år, km, brændstof, pris_dkk)

de <- df_de %>%
  filter(år >= 2010,
         brændstof %in% c("El", "Benzin", "Diesel")) %>%
  mutate(land = "DE",
         #"e 220" bliver til "e220" (samme format som DK)
         model_kort = str_remove_all(model, " "),
         #tysk pris i kr., uden afgift
         pris_dkk = pris_eur * eur_dkk) %>%
  select(land, model_kort, år, km, brændstof, pris_dkk, ny_moms)

nrow(dk)
nrow(de)
count(dk, brændstof)
count(de, brændstof)

#hvor mange modeller findes i begge lande?
length(intersect(dk$model_kort, de$model_kort))


# ---------- ensret modelnavne ----------
#Bilbasen skriver "e220d" og "eqe350+", autoscout24 skriver "e220" og "eqe350"
dk <- dk %>%
  #fjerner +
  mutate(model_kort = str_remove_all(model_kort, "\\+"),
         model_kort = if_else(brændstof == "Diesel",
                              #fjerner diesel-d til sidst
                              str_remove(model_kort, "d$"),
                              model_kort))

de <- de %>%
  mutate(model_kort = str_remove_all(model_kort, "\\+"))

#hvor mange modeller og tyske biler kan matches nu?
#antal fælles modeller
length(intersect(dk$model_kort, de$model_kort))
#andel tyske biler med en dansk model at sammenligne med
mean(de$model_kort %in% dk$model_kort)

#de mest almindelige tyske modeller uden dansk match. er der flere navneforskelle?
de %>% filter(!model_kort %in% dk$model_kort) %>% count(model_kort, sort = TRUE) %>% head(15)
dk %>% count(model_kort, sort = TRUE) %>% head(15)


#AMG-navne (sidste navneforskel)
de <- de %>% mutate(model_kort = str_remove(model_kort, "amg$"))
dk <- dk %>% mutate(model_kort = if_else(str_detect(model_kort, "^amggt"), "amggt", model_kort))

#median pr. model, årgang og brændstof i hvert land
dk_grp <- dk %>%
  group_by(model_kort, år, brændstof) %>%
  summarise(dk_median = median(pris_dkk), dk_antal = n(), .groups = "drop")

de_grp <- de %>%
  group_by(model_kort, år, brændstof) %>%
  summarise(de_median = median(pris_dkk), de_antal = n(),
            andel_ny_moms = mean(ny_moms), .groups = "drop")

#kun grupper der findes i begge lande (inner_join beholder de fælles rækker)
sammen <- inner_join(dk_grp, de_grp, by = c("model_kort", "år", "brændstof"))

#antal sammenlignelige grupper
nrow(sammen)
#antal biler, der indgår
sum(sammen$dk_antal); sum(sammen$de_antal)
sammen %>% arrange(desc(dk_antal + de_antal)) %>% head(15)


# ---------- Hvorfor 45 % afgift på benzin og diesel ----------
#hvor stor en del af prisen afgiften er for en benzin- eller dieselbil (2026-skalaen fra FDM)
#25 % op til 76.400 kr., 85 % op til 237.400 kr., 150 % af resten
#bundfradrag og CO2-tillæg er ikke med
afgift_skala <- function(v) {
  0.25 * pmin(v, 76400) +
    0.85 * pmax(0, pmin(v, 237400) - 76400) +
    1.50 * pmax(0, v - 237400)
}

#bilens værdi uden afgift
værdi  <- c(150000, 200000, 250000, 300000, 400000)
afgift <- afgift_skala(værdi)
data.frame(værdi, afgift, pris = værdi + afgift,
           andel_af_pris = round(afgift / (værdi + afgift) * 100, 1))
#ud fra tabellen vælger vi 45 %


# ---------- Hvad koster den tyske bil på danske plader? ----------
#vi lægger afgift, moms og omkostninger oven i den tyske pris
#og sammenligner med den danske pris (begge biler på danske plader)

#afgift på benzin og diesel er 45 % af den danske pris (skalaen giver typisk 35-50 %)
afgift_fossil <- 0.45
#transport, eksportplader og syn (vores eget skøn)
omkostninger  <- 5000

resultat <- sammen %>%
  mutate(
    #1. afgift: regnes af den danske pris, det er reglen for brugte importbiler
    #el: 0 kr. under den afgiftsfri grænse på 419.300 kr. (2026)
    #over grænsen er satsen 60 % af bilens værdi uden afgift. prisen på Bilbasen er med afgift,
    #så det svarer til 37,5 % af den del af prisen, der ligger over grænsen (0,6 / 1,6 = 0,375)
    #benzin og diesel: 45 % af den danske pris (skøn ud fra afgiftsskalaen)
    afgift = if_else(brændstof == "El",
                     #el: 37,5 % af prisen over grænsen
                     0.375 * pmax(0, dk_median - 419300),
                     #benzin og diesel: 45 % af prisen
                     afgift_fossil * dk_median),
    
    #2. moms: "nye" tyske biler (under 6.000 km eller 6 mdr.) skal have dansk moms i stedet for tysk, det er ca. 5 % ekstra
    moms = de_median * andel_ny_moms * 0.05,
    
    #3. den tyske bil på danske plader er tysk pris plus moms, afgift og omkostninger
    de_dk_plader = de_median + moms + afgift + omkostninger,
    
    #4. forskel: er den positiv, er det billigere at hente bilen i Tyskland
    forskel = dk_median - de_dk_plader
  )

#opsummering pr. brændstof
resultat %>%
  group_by(brændstof) %>%
  summarise(grupper           = n(),
            andel_billigst_de = mean(forskel > 0),
            median_forskel    = median(forskel))

#følsomhed: sæt afgift_fossil til 0.35 og 0.55 og kør blokken igen
#resultat: benzin billigst i DE 45 % / 37 % / 22 %, diesel 60 % / 48 % / 16 %

saveRDS(resultat, "Portefølje/OLA4/resultat_opgave_1_2.rds")



library(ggplot2)
library(dplyr)

resultat <- readRDS("Portefølje/OLA4/resultat_opgave_1_2.rds")

#typisk forskel pr. brændstof (3 rækker)
graf_data <- resultat %>%
  group_by(brændstof) %>%
  summarise(forskel = median(forskel))

#KONKLUSION: Elbiler er typisk billigere at hente i Tyskland, benzinbiler er ikke.
#søjlediagram
graf_1_2 <- ggplot(graf_data, aes(x = factor(brændstof, levels = c("El", "Diesel", "Benzin")),
                                  y = forskel, fill = forskel > 0)) +
  geom_col() +
  geom_text(aes(label = paste0(scales::number(forskel, accuracy = 1, big.mark = ".", decimal.mark = ","), " kr."),
                vjust = ifelse(forskel > 0, -0.5, 1.5)),
            #tallene over søjlerne
            size = 5) +
  geom_hline(yintercept = 0) +
  labs(title = "Elbiler er typisk billigere at hente i Tyskland - benzinbiler er ikke",
       subtitle = "Diesel giver typisk ingen gevinst, og benzinbiler er typisk 30.000 kr. dyrere",
       caption = "Kilde: bilbasen.dk (17/11-2026), autoscout24.de (19/11-2026) og egne beregninger.\nBesparelse efter afgift, moms og 5.000 kr. i omkostninger",
       x = NULL, y = "Besparelse ved import (kr.)") +
  scale_fill_manual(values = c("TRUE" = "darkgreen", "FALSE" = "darkred"), guide = "none") +
  scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",", suffix = " kr."),
                     breaks = seq(-50000, 50000, by = 25000),
                     limits = c(-50000, 60000)) +
  theme_minimal() +
  #overskriften
  theme(plot.title   = element_text(size = 18, face = "bold"),
        #tallene på y-aksen og teksten på x-aksen
        axis.text    = element_text(size = 13),
        #teksten på y-aksen
        axis.title.y = element_text(size = 14))

print(graf_1_2)

#### Beskrivende statistik – de danske data ####
#hvordan ser de danske biler ud? vi bruger det rensede datasæt (2.821 biler)
df_dk <- readRDS("Portefølje/OLA4/df_mercedes_renset.rds")

#pris, årgang og km for alle biler
summary(df_dk[, c("pris", "år", "km")])

#pr. brændstof: antal, andel og kvartiler for prisen, samt median for årgang og km
beskrivende <- df_dk %>%
  group_by(brændstof) %>%
  summarise(antal       = n(),
            andel_pct   = round(n() / nrow(df_dk) * 100, 1),
            pris_q1     = quantile(pris, 0.25),
            pris_median = median(pris),
            pris_q3     = quantile(pris, 0.75),
            år_median   = median(år, na.rm = TRUE),
            km_median   = median(km, na.rm = TRUE)) %>%
  arrange(desc(antal))
beskrivende

#boksplot af prisen pr. brændstof. y-aksen stopper ved 1 mio. kr., så de få dyre biler ikke klemmer resten
graf_besk <- ggplot(df_dk, aes(x = reorder(brændstof, pris, FUN = median), y = pris)) +
  geom_boxplot(fill = "grey85", outlier.alpha = 0.3) +
  coord_cartesian(ylim = c(0, 1000000)) +
  scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",", suffix = " kr.")) +
  labs(title = "Elbilerne er de dyreste og nyeste brugte Mercedes på Bilbasen",
       subtitle = "Pris pr. brændstof for 2.821 brugte Mercedes. 59 % af dem er elbiler",
       caption = "Kilde: bilbasen.dk (17/11-2026) og egne beregninger",
       x = NULL, y = "Pris") +
  theme_minimal() +
  theme(plot.title    = element_text(size = 18, face = "bold"),
        plot.subtitle = element_text(size = 14),
        plot.caption  = element_text(size = 13, hjust = 1, colour = "grey40"),
        axis.text     = element_text(size = 13),
        axis.title.y  = element_text(size = 14))

print(graf_besk)









#### Opgave 1.3 – Power og Elgiganten ####
#I skal undersøge Powers kampagneforside - https://www.power.dk/kampagne/aktuelt/ - mhp at
#vurdere om I vil kunne webscrape sidens udvalgte tilbud. Åbner man siden i dag fredag ser man
#seks grupper med 4 til 6 tilbud i hver.

#KONKLUSION: Ja, men ikke med almindelig rvest. Tilbuddene står ikke i den rå HTML, de bygges med JavaScript.
#Med Chrome kan vi hente dem, men tilbud bag pilene i karrusellerne kommer ikke med.
#Powers eget API (fundet i DevTools) giver alle 34 tilbud på én gang, så det er den bedste vej

library(rvest)
library(stringr)
library(dplyr)
library(chromote)
library(jsonlite)

# ---------- 1. må vi? robots.txt ----------
#robots.txt er sidens egne regler for scrapere. Disallow betyder "her må I ikke komme"
robots <- readLines("https://www.power.dk/robots.txt", warn = FALSE)
#hvor mange linjer har filen?
length(robots)

#viser kun de linjer vi skal bruge: hvem reglerne gælder for, og om /kampagne eller hele siden er spærret
robots[str_detect(robots, regex("user-agent|disallow.*kampagne|^disallow: /$", ignore_case = TRUE))]

#viser alle 28 linjer
robots


# ---------- 2. står tilbuddene i den rå HTML? ----------
#read_html henter siden uden browser, så JavaScript bliver ikke kørt
page_rå <- read_html("https://www.power.dk/kampagne/aktuelt/")
tekst_rå <- html_text2(page_rå)

#antal tegn synlig tekst. er tallet lille, er siden tom
nchar(tekst_rå)

#fx "2.999 kr." eller "2.999,-"
pris_mønster <- "\\d[\\d.]*\\s?(kr\\.?|,-)"
#antal priser i den rå HTML
str_count(tekst_rå, pris_mønster)


# ---------- 3. og efter JavaScript? samme metode som Bilbasen ----------
a <- ChromoteSession$new()
a$Page$navigate("https://www.power.dk/kampagne/aktuelt/")
#giver JavaScript tid til at hente tilbuddene
Sys.sleep(8)

html_js <- a$Runtime$evaluate("document.documentElement.outerHTML")$result$value
page_js <- read_html(html_js)

#antal tilbudskort efter JavaScript (i den rå HTML var der 0)
page_js %>% html_elements("article.product-item") %>% length()


# ---------- 4. hent felterne fra hvert tilbud (HTML) ----------
#hvert tilbud er et <article class="product-item">, prisen ligger i <data class="main-price" value="...">
hent_tilbud <- function(kort) {
  link <- kort %>% html_element(".product-item-title-container a") %>% html_attr("href")
  
  data.frame(
    #tallet efter "p-" i linket
    produkt_id    = str_extract(link, "(?<=p-)\\d+"),
    navn          = kort %>% html_element(".product-item-title-container a") %>% html_text2(),
    link          = paste0("https://www.power.dk", link),
    pris          = kort %>% html_element("data.main-price") %>% html_attr("value") %>% as.numeric(),
    besparelse    = kort %>% html_element(".savings-label") %>% html_text2(),
    førpris_tekst = kort %>% html_element("pwr-product-previous-price-disclaimer") %>% html_text2(),
    lager         = kort %>% html_element("pwr-product-stock-label[type='webshort']") %>% html_text2()
  )
}

#siden bygger kun de tilbud man kan se, og fjerner dem igen når man scroller forbi
#så vi scroller fra top til bund i skridt på 800 pixels og samler kortene undervejs
sidehøjde <- a$Runtime$evaluate("document.body.scrollHeight")$result$value
liste_tilbud <- list()

for (position in seq(0, sidehøjde, by = 800)) {
  #går til positionen
  a$Runtime$evaluate(paste0("window.scrollTo(0, ", position, ")"))
  #venter på at tilbuddene bliver bygget
  Sys.sleep(2)
  
  kort <- read_html(a$Runtime$evaluate("document.documentElement.outerHTML")$result$value) %>%
    #hvert tilbud er et <article class="product-item">
    html_elements("article.product-item")
  
  #skriver i konsollen ved hvert skridt
  cat("position", position, ":", length(kort), "kort\n")
  if (length(kort) > 0) liste_tilbud[[length(liste_tilbud) + 1]] <- lapply(kort, hent_tilbud) %>% bind_rows()
}

df_power <- bind_rows(liste_tilbud) %>%
  #fjerner dubletter på produkt-id
  distinct(produkt_id, .keep_all = TRUE)

#antal forskellige tilbud
nrow(df_power)
head(df_power)

#tilbud bag pilene i karrusellerne kommer ikke med, fx Gorenje-vaskemaskinen fra "Udvalgte tilbud"
df_power %>% filter(str_detect(navn, "Gorenje")) %>% select(navn, pris)


# ---------- 5. hent tilbuddene direkte fra Powers API ----------
#fundet i Chrome DevTools under Network, Fetch/XHR og filter: products. siden henter tilbuddene fra /api/v2/products
api_url <- "https://www.power.dk/api/v2/products?ids=2165908%2C2323626%2C2560639%2C3199486%2C3275702%2C4008995%2C4123359%2C4125280%2C4126596%2C4148875%2C4157177%2C4157294%2C4161440%2C4193715%2C4204328%2C4206178%2C4206198%2C4231859%2C4238275%2C4251464%2C4252867%2C4253039%2C4266300%2C4266301%2C4266317%2C4268029%2C4313164%2C4317058%2C4317069%2C4317071%2C4318138%2C4523413%2C4526586%2C4528037&allowWebStatus8=false"

api_data <- fromJSON(api_url)

#hvilken type data får vi? (data.frame eller list)
class(api_data)
#hvilke felter er der?
names(api_data)
#antal tilbud. skal give 34, for der er 34 id'er i URL'en
nrow(api_data)

#uden en aktiv kampagne findes der ingen førpris. Så laver vi kolonnen tom, så resten af koden stadig kører
if (!"previousPrice" %in% names(api_data)) {
  api_data$previousPrice <- NA
}

df_power_api <- api_data %>%
  select(productId, title, manufacturerName, categoryName,
         price, previousPrice, url, webStockTextShort) %>%
  #hvor meget man sparer i kr.
  mutate(besparelse = previousPrice - price,
         link = paste0("https://www.power.dk", url))

head(df_power_api)


# ---------- 6. Tjek: HTML-scraping mod API ----------
#er Gorenje-vaskemaskinen med nu? (den manglede i HTML-scrapingen)
df_power_api %>% filter(str_detect(title, "Gorenje")) %>% select(title, price, previousPrice)

#er alle tilbud fra HTML-scrapingen også i API'et?
sum(df_power$produkt_id %in% df_power_api$productId)

saveRDS(df_power_api, "Portefølje/OLA4/df_power_api.rds")