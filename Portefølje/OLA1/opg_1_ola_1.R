#==============================================================================
#OLA 1: Opgave 1 - Data Science Modellen
#=============================================================================
#### --- Opgave 1.1: Find data --- ####
#Step 1: Indlæse data med readxl pakke
boligsiden_rå <- read.csv("Portefølje/OLA1/boligsiden.csv", colClasses = "character")


#Step 2: Ordne data
"Rå datasæt"
boligsiden_rå <- boligsiden_rå[-1, ] # Bedre måde at gøre det på?
boligsiden_rå[boligsiden_rå == "NA"] <- NA

#Renset datasæt
boligsiden_ren <- boligsiden_rå
boligsiden_ren <- na.omit(boligsiden_ren) # Fjerner 184 rækker
nrow(boligsiden_rå) - nrow(boligsiden_ren)

#Step 3: Finde boliger
#Tjekke om de er i datasættet
boligsiden_ren[boligsiden_ren$vej == "tousvej", ]
boligsiden_ren[boligsiden_ren$vej == "egevej" & boligsiden_ren$vejnr == 20, ]

#Finde rækken - gemme dem i en samlet vector
bolig1 <- which(boligsiden_ren$vej == "tousvej")
bolig2 <- which(boligsiden_ren$vej == "egevej" & boligsiden_ren$vejnr == 20)

bolig_rækker <- c(bolig1, bolig2)



#### --- Opgave 1.2: Vælg --- ####
#Udvælg to tilfældige rækker med sample
b1 <- 1
b2 <- 2

udvalgte_boliger <- boligsiden_ren[c(b1, b2), ]
udvalgte_boliger

#Lave to vectore med de to adresser
adresse1 <- paste(udvalgte_boliger[b1, "vej"], udvalgte_boliger[b1, "vejnr"],
                  udvalgte_boliger[b1, "postnr"], udvalgte_boliger[b1, "by"], sep = " ")
adresse2 <- paste(udvalgte_boliger[b2, "vej"], udvalgte_boliger[b2, "vejnr"],
                  udvalgte_boliger[b2, "postnr"], udvalgte_boliger[b2, "by"], sep = " ")



#### --- Opgave 1.3: Beskriv variabler --- ####
#Samle rækker med NA værdier i dataframe
boligsiden_na <- boligsiden_rå[!complete.cases(boligsiden_rå), ]



