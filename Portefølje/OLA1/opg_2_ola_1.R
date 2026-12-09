# =============================================================================
# OLA 1: Opgave 2 - 
# =============================================================================

# Aktivere brugte pakker
library(skimr) # Skimme datasæt - skim()
library(ggplot2) # Grafer
library(scales)
library(utils)

# Rense data
#Indhente data fra opgave 1
source("Portefølje/OLA1/opg_1_ola_1.R")

# Subsette ren datasæt
boligsiden_renSub <- boligsiden_ren

# Rette forkerte postnr.
v0 <- which(boligsiden_renSub$postnr == "0")
v1 <- which(boligsiden_renSub$postnr == "1")

boligsiden_renSub$postnr[c(v0, v1)] <- boligsiden_renSub$by[c(v0, v1)]

# Rette forkerte byer
boligsiden_renSub$by[c(v0, v1)] <- c("moeldrup", "kibaek", "hilleroed")

# Region funktion
find_region <- function(postnr) {
  retval = 0
  if(postnr >= 1000 & postnr <= 2999){
    retval = "hovedstaden"
  } else if (postnr >= 3000 & postnr <= 3699) {
    retval = "nordsjælland"
  } else if (postnr >= 3700 & postnr <= 3790) {
    retval = "bornholm"
  } else if (postnr >= 4000 & postnr <= 4999) {
    retval = "sydsjælland"
  } else if (postnr >= 5000 & postnr <= 6999) {
    retval = "syddanmark"
  } else if (postnr >= 7000 & postnr <= 7999) {
    retval = "midtjylland"
  } else if (postnr >= 8000 & postnr <= 8999) {
    retval = "aarhus omegn"
  } else if (postnr >= 9000 & postnr <= 9990) {
    retval = "nordjylland"
  } else {
    retval = "NA"
  }
  return(retval)
} # Finde kilde argumentation for opdeling af regioner

# Ny kolonne med region
boligsiden_renSub$region <- sapply(boligsiden_renSub$postnr, find_region)

# Alder funktion
alderBr <- function(opført) {
  retval = 0
  if (opført > 0) {
    retval = 2026 - opført
  } else {
    retval = "NA"
  }
  return(retval)
}

# Lave alder kolonne
boligsiden_renSub$alder <- sapply(as.numeric(boligsiden_renSub$opført), alderBr)

# Lave en kolonne med storby, bla bla?


# Lave tal i datasæt, til numeriske værdier
skim(boligsiden_renSub) # Se hvilke rækker der har hvilken klasse

# Fjerne bogstaver fra numeriske værdier
boligsiden_renSub$pris <- as.numeric(gsub("[^0-9]", "", boligsiden_renSub$pris))


boligsiden_renSub$liggetid <- as.numeric(gsub("[^0-9]", "", boligsiden_renSub$liggetid))

# Fjerne punktum fra numeriske værdier - R tror det er komma
boligsiden_renSub$mdudg <- as.numeric(gsub("[^0-9]", "", boligsiden_renSub$mdudg))
boligsiden_renSub$kvmpris <- as.numeric(gsub("[^0-9]", "", boligsiden_renSub$kvmpris))
boligsiden_renSub$grund <- as.numeric(gsub("[^0-9]", "", boligsiden_renSub$grund))

# Lave tal til numeriske værdier m. lapply
num_kol <- c("pris", "postnr", "kvmpris", "mdudg", "grund", "liggetid")
boligsiden_renSub[num_kol] <- lapply(boligsiden_renSub[num_kol], as.numeric)


#Lave resterende tal til numeriske værdier
boligsiden_renSub$størrelse <- as.numeric(boligsiden_renSub$størrelse)
boligsiden_renSub$værelser <- as.numeric(boligsiden_renSub$værelser)
boligsiden_renSub$opført <- as.numeric(boligsiden_renSub$opført)

# Tjek om pris passer med kvm-pris × størrelse
mean(abs(boligsiden_renSub$pris / boligsiden_renSub$størrelse - boligsiden_renSub$kvmpris) /
       boligsiden_renSub$kvmpris < 0.05)


# Outliers 
summary(boligsiden_renSub) # Se kvartilerne på de forskellige variable

boligsiden_u_ol <- boligsiden_renSub[c(boligsiden_renSub$pris <= 10000000 &
                                         boligsiden_renSub$størrelse <= 300 &
                                         boligsiden_renSub$grund <= 2000 &
                                         boligsiden_renSub$alder <= 100 &
                                         boligsiden_renSub$mdudg <= 10000), ]

# Beskrivende statistik efter outliers er fjernet
summary(boligsiden_u_ol[, c("pris", "kvmpris", "størrelse", "mdudg", "alder", "liggetid")])


#### --- Opgave 2.1: Beskrivende statistik --- ####

# 1: Hvordan påvirker postnummer, prisen på boligerne?
ggplot(boligsiden_u_ol, aes(y = pris, x = postnr)) +
  geom_point(alpha = 0.5, color = "pink3") +
  geom_smooth(method = "lm", color = "hotpink4", fill = "grey") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 15),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic")) +
  labs(x = "Postnummer",
       y = "Prisen på boligen",
       title = "Priser på boliger er højest i hovedstadsområdet",
       subtitle = "Linjen falder med postnummeret, men boligerne omkring Aarhus (8000-8999) bryder mønstret",
       caption = "Kilde: Boligsiden data & Egne beregninger") +
  scale_y_continuous(limits = c(0, 10000000),
                     breaks = seq(0, 10000000, by = 1000000),
                     labels = label_number(big.mark = ".", decimal.mark = ",",
                                           suffix = " kr."))

# 2: Hvordan påvirker alder, prisen på boligerne?
ggplot(boligsiden_u_ol, aes(y = pris, x = alder)) +
  geom_point(alpha = 0.5, color = "pink3") +
  geom_smooth(method = "lm", color = "hotpink4", fill = "grey") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 15),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic")) +
  labs(x = "Boligens alder",
       y = "Prisen på boligen",
       title = "Prisen på boliger er højest på nyere boliger",
       subtitle = "Boligernes pris falder gradvis, jo ældre boligen bliver",
       caption = "Kilde: Boligsiden data & Egne beregninger") +
  scale_y_continuous(limits = c(0, 10000000),
                     breaks = seq(0, 10000000, by = 1000000),
                     labels = label_number(big.mark = ".", decimal.mark = ",",
                                           suffix = " kr."))

# 3: Hvordan påvirker prisen, ejerudgiften på boligerne? --> Kan den overhovedet bruges?
ggplot(boligsiden_u_ol, aes(x = pris, y = mdudg)) +
  geom_point(alpha = 0.5, color = "pink3") +
  geom_smooth(method = "lm", color = "hotpink4", fill = "grey") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 15),
        axis.text.x = element_text(size = 12, angle = 45),
        axis.title.x = element_text(size = 15, vjust = 6),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic")) +
  labs(x = "Boligens pris",
       y = "Månedlig ejerudgift",
       title = "Ejerudgiften er højest, på boliger med de højeste priser",
       subtitle = "Boligens ejerudgift stiger i takt med, at boligens pris stiger",
       caption = "Kilde: Boligsiden data & Egne beregninger") +
  scale_x_continuous(limits = c(0, 10000000),
                     breaks = seq(0, 10000000, by = 1000000),
                     labels = label_number(big.mark = ".", decimal.mark = ",",
                                           suffix = " kr.")) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",",
                                           suffix = " kr."))

# 4: Hvordan påvirker postnummer, ejerudgiften på boligerne?
ggplot(boligsiden_u_ol, aes(x = postnr, y = mdudg)) +
  geom_point(alpha = 0.5, color = "pink3") +
  geom_smooth(method = "lm", color = "hotpink4", fill = "grey") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 15),
        axis.text.x = element_text(size = 12, angle = 45),
        axis.title.x = element_text(size = 15, vjust = 6),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic")) +
  labs(x = "Postnummer",
       y = "Månedlig ejerudgift",
       title = "Månedlig ejerudgift på boliger er højest i hovedstadsområdet",
       subtitle = "Ejerudgiften pris falder gradvis, jo længere boligerne ligger fra hovedstadsområdet",
       caption = "Kilde: Boligsiden data & Egne beregninger") +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",",
                                           suffix = " kr."))



#### --- Opgave 2.2: Korrelation  --- ####
kor_pris_m2 <- cor(boligsiden_u_ol$pris, boligsiden_u_ol$størrelse) # 0.29
kor_pris_m2



#### --- Opgave 2.3: Simple regressioner --- ####

# 5 lm modeller med x´er til kvm pris

# 1: Hvordan påvirker regioner, kvm prisen?
postnr_lm <- lm(kvmpris ~ postnr, boligsiden_u_ol)
summary(postnr_lm)

# 2: Hvordan påvirker alder, kvm prisen?
alder_lm <- lm(kvmpris ~ alder, boligsiden_u_ol)
summary(alder_lm)

# 3: Hvordan påvirker ejerudgiften, kvm prisen?
mdudg_lm <- lm(kvmpris ~ mdudg, boligsiden_u_ol)
summary(mdudg_lm)

# 4: Hvordan påvirker størrelse, kvm prisen?
størrelse_lm <- lm(kvmpris ~ størrelse, boligsiden_u_ol)
summary(størrelse_lm)

# 5: Hvordan påvirker liggetid, kvm prisen?
liggetid_lm <- lm(kvmpris ~ liggetid, boligsiden_u_ol)
summary(liggetid_lm)

# Lave korrelationsmatrix

round(cor(boligsiden_u_ol[, c("alder", "mdudg", "størrelse", "liggetid", "postnr")]), 2)











