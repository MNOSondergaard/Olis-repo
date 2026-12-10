# OLA 2 - Opgave 1

library(dkstat)
library(ggplot2)

#### Opgave 1.1 – Det første skridt ####
#for at finde en tabel med indbyggertal i byer søger vi i DST's tabeller
df_søg <- dst_search(string = "Befolkning", field = "text")
df_søg[df_søg$id == "BY3", ]  #BY3 viser befolkningen i byområder

#derefter henter vi tabellens beskrivelse og ser, hvilke variable vi kan vælge på
by3_meta <- dst_meta(table = "BY3", lang = "da")
by3_meta$variables

#nu kan vi hente alle byer for 2026
df_byer_folketal <- dst_get_data(
  table = "BY3",
  BYER = "*",
  Tid = "2026",
  FOLKARTAET = "Folketal",
  meta_data = by3_meta,
  lang = "da"
)

sum(df_byer_folketal$value)  #samlet folketal før rensning: 6025603

#rækker med 0 indbyggere, "Uden fast bopæl" og "Landdistrikter" er ikke byer, så de fjernes
df_byer_renset <- df_byer_folketal[df_byer_folketal$value != 0, ]
df_byer_renset <- df_byer_renset[!grepl("Uden fast bopæl", df_byer_renset$BYER), ]
df_byer_renset <- df_byer_renset[!grepl("Landdistrikter", df_byer_renset$BYER), ]

nrow(df_byer_renset)  #rækker tilbage: 1419 (før 1821)
sum(df_byer_renset$value)  #folketal efter rensning: 5342281
sum(df_byer_folketal$value) - sum(df_byer_renset$value)  #antal fjernede indbyggere: 683322
sum(df_byer_renset$value) / sum(df_byer_folketal$value)  #andel der er tilbage: ca. 0,887


#### Opgave 1.2 – Kategori-variabel ####
#før vi kan lave kategorien skal bynavnene renses, så hver by står én gang og kan matches med boligdata
rens_by <- function(x) {
  x <- tolower(x)
  x <- ifelse(grepl("hovedstad", x), "københavn", x)  #hovedstadsområdet samles under København
  x <- gsub("\\s*\\(.*?\\)", "", x)  #fjerner parenteser, fx "(del af flere kommuner)"
  x <- gsub("[0-9]", "", x)  #fjerner tallene foran bynavnet
  x <- gsub("æ", "ae", x)
  x <- gsub("ø", "oe", x)
  x <- gsub("å", "aa", x)
  x <- gsub("é", "e", x)
  x <- gsub("-", " ", x)
  trimws(x)
}

df_byer_renset$by <- rens_by(df_byer_renset$BYER)
head(df_byer_renset[, c("BYER", "by")])

#derefter tjekker vi byer, der står flere gange, fordi de ligger i flere kommuner
dubletter <- df_byer_renset$by[duplicated(df_byer_renset$by)]
df_byer_renset[df_byer_renset$by %in% dubletter, c("BYER", "value")]

#nu kan vi lægge delene sammen, så hver by står én gang
df_byer_bycat <- aggregate(value ~ by, data = df_byer_renset, FUN = sum)
names(df_byer_bycat) <- c("by", "folketal")
sum(duplicated(df_byer_bycat$by))  #skal være 0
sum(df_byer_bycat$folketal) == sum(df_byer_renset$value)  #skal være TRUE

#og nu kan vi lave kategorien ud fra folketal
df_byer_bycat$bycat <- ifelse(df_byer_bycat$folketal < 1000, "landsby",
                              ifelse(df_byer_bycat$folketal < 5000, "lille by",
                                     ifelse(df_byer_bycat$folketal < 20000, "almindelig by",
                                            ifelse(df_byer_bycat$folketal < 100000, "større by",
                                                   "storby"))))

table(df_byer_bycat$bycat)  #antal byer i hver kategori

#### Opgave 1.3 – Merge de to dataframes ####
#opgaven beder om bolig-datasættet fra OLA 1, så vi bruger det rensede datasæt, som OLA1/Opg1.R gemmer
#der er allerede fjernet boliger uden pris, adresse eller liggetid
df_bolig_renset <- readRDS("Portefølje/OLA1/df_boligsiden.rds")
df_bolig_renset <- na.omit(df_bolig_renset)
nrow(df_bolig_renset)  #INDSÆT antal boliger (før 2367)

#tre boliger har postnummer og by byttet om, så byen står som et tal. Dem finder vi med grepl
byttet <- grepl("^[0-9]+$", df_bolig_renset$by)
df_bolig_renset[byttet, c("vej", "postnr", "by")]

#postnummeret flyttes over, og byen slås op ud fra postnummeret
postnr_byttet <- as.numeric(df_bolig_renset$by[byttet])
df_bolig_renset$postnr[byttet] <- postnr_byttet
df_bolig_renset$by[byttet] <- c("moeldrup", "kibaek", "hilleroed")[match(postnr_byttet, c(9632, 6933, 3400))]

#tal-kolonnerne er tekst som "3.195.000 kr." og "2 dag", så vi fjerner alt andet end cifre og laver dem om til tal
tal_kolonner <- c("pris", "opført", "kvmpris", "størrelse", "mdudg", "grund", "værelser", "postnr", "vejnr", "liggetid")
for (kol in tal_kolonner) {
  df_bolig_renset[[kol]] <- as.numeric(gsub("[^0-9]", "", df_bolig_renset[[kol]]))
}

#alder regnes ud fra opførelsesåret
df_bolig_renset$alder <- ifelse(df_bolig_renset$opført > 0, 2026 - df_bolig_renset$opført, NA)

#for at inddele boligerne i regioner bruger vi en funktion på postnummer
find_region <- function(postnr) {
  if (postnr >= 1000 & postnr <= 2999) {
    retval <- "hovedstaden"
  } else if (postnr >= 3000 & postnr <= 3699) {
    retval <- "sjælland"
  } else if (postnr >= 3700 & postnr <= 3790) {
    retval <- "bornholm"
  } else if (postnr >= 4000 & postnr <= 4999) {
    retval <- "sydsjælland"
  } else if (postnr >= 5000 & postnr <= 6999) {
    retval <- "syddanmark"
  } else if (postnr >= 7000 & postnr <= 7999) {
    retval <- "midtjylland"
  } else if (postnr >= 8000 & postnr <= 8999) {
    retval <- "aarhus omegn"
  } else if (postnr >= 9000 & postnr <= 9990) {
    retval <- "nordjylland"
  } else {
    retval <- NA
  }
  return(retval)
}

df_bolig_renset$region <- NA
for (i in 1:nrow(df_bolig_renset)) {
  df_bolig_renset$region[i] <- find_region(df_bolig_renset$postnr[i])
}

#derefter renser vi bynavnene med samme funktion som DST-data og fjerner postdistrikt-bogstaver som "c" i "aarhus c"
df_bolig_renset$by <- rens_by(df_bolig_renset$by)
df_bolig_renset$by <- sub(" (c|k|v|n|s|m|sv|nv|oe|soe|noe)$", "", df_bolig_renset$by)

#kommunerne som DST lægger under Hovedstadsområdet, fx "Gentofte"
hovedstad_navne <- df_byer_renset$BYER[grepl("Hovedstadsområdet", df_byer_renset$BYER)]
hovedstad_navne <- sub(" \\(.*", "", hovedstad_navne)
hovedstad_navne <- sub("^[0-9]+ [0-9-]+ ", "", hovedstad_navne)
hovedstad_navne <- rens_by(hovedstad_navne)

#boliger i de kommuner hører til København i DST's opgørelse
df_bolig_renset$by[df_bolig_renset$by %in% hovedstad_navne] <- "koebenhavn"

#nu kan vi merge på "by": boligdata til venstre, bycat og folketal til højre
df_bolig_bycat <- merge(
  df_bolig_renset[, c("by", "pris", "kvmpris", "region")],
  df_byer_bycat[, c("by", "bycat", "folketal")],
  by = "by",
  all.x = TRUE
)

nrow(df_bolig_renset) == nrow(df_bolig_bycat)  #skal være TRUE
sum(is.na(df_bolig_bycat$bycat))  #boliger uden match i DST: INDSÆT (før 414)
head(sort(table(df_bolig_bycat$by[is.na(df_bolig_bycat$bycat)]), decreasing = TRUE), 50)

#til sidst fjerner vi boliger uden bycat
df_bolig_bycat <- df_bolig_bycat[!is.na(df_bolig_bycat$bycat), ]
nrow(df_bolig_bycat)  #boliger tilbage: INDSÆT (før 1953)

#den merge'ede dataframe, som opgaven beder om
head(df_bolig_bycat, 10)


#### Opgave 1.4 – Plot ####
#KONKLUSION: INDSÆT hvilken bykategori der har den højeste og laveste pris pr. m² og forskellen i procent
#for at lave plottet beregner vi først gennemsnitlig kvm-pris og antal boliger pr. bykategori
df_kvmpris_bycat <- aggregate(kvmpris ~ bycat, data = df_bolig_bycat, FUN = mean)
df_antal_bycat <- aggregate(kvmpris ~ bycat, data = df_bolig_bycat, FUN = length)
df_kvmpris_bycat$antal <- df_antal_bycat$kvmpris


unique(df_kvmpris_bycat$bycat)

#derefter sætter vi kategorierne i størrelsesorden
df_kvmpris_bycat$bycat <- factor(df_kvmpris_bycat$bycat,
                                 levels = c("landsby", "lille by", "almindelig by", "større by", "storby"))


df_kvmpris_bycat


#kategorierne med højest og lavest pris bruges i plottets tekst
højeste <- df_kvmpris_bycat$bycat[df_kvmpris_bycat$kvmpris == max(df_kvmpris_bycat$kvmpris)]
laveste <- df_kvmpris_bycat$bycat[df_kvmpris_bycat$kvmpris == min(df_kvmpris_bycat$kvmpris)]
forskel_pct <- round((max(df_kvmpris_bycat$kvmpris) / min(df_kvmpris_bycat$kvmpris) - 1) * 100)

ggplot(df_kvmpris_bycat, aes(x = bycat, y = kvmpris)) +
  geom_bar(stat = "identity", fill = "pink", width = 0.7) +
  geom_text(aes(label = paste0(format(round(kvmpris), big.mark = ".", decimal.mark = ","), " kr.\n(n = ", antal, ")")), vjust = -0.3, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)),
                     labels = scales::label_number(big.mark = ".", decimal.mark = ",", suffix = " kr.")) +
  labs(title = paste0("Højeste gennemsnitspris pr. m² er i ", højeste, " på ",
                     format(round(max(df_kvmpris_bycat$kvmpris)), big.mark = ".", decimal.mark = ","), " kr."),
       subtitle = paste0(højeste, " har den højeste pris pr. m² (", format(round(max(df_kvmpris_bycat$kvmpris)), big.mark = ".", decimal.mark = ","),
                         " kr.), ", forskel_pct, " % over laveste, ", laveste, " (", format(round(min(df_kvmpris_bycat$kvmpris)), big.mark = ".", decimal.mark = ","),
                         " kr.)"),
       x = "Bykategori",
       y = "Kr. pr. m²",
       caption = "Inddeling: landsby under 1.000, lille by under 5.000, almindelig by under 20.000, større by under 100.000, storby 100.000 og op.\nKilde: Boligsiden, Danmarks Statistik og egne beregninger") +
  theme_bw()

