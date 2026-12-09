#Opgave 1.1 – find data
#importerer data, og herefter tjekker med dim, head, names og str for at finde ud af hvordan vores data ser ud
#alt læses som tekst, ellers bliver "12.600" til 12,6
boligsiden <- read.csv("Portefølje/OLA1/boligsiden.csv", colClasses = "character")
dim(boligsiden)
names(boligsiden)
str(boligsiden)
head(boligsiden)
summary(boligsiden)
#Vi skal finde de to huse i filen

tousvej <- boligsiden[
  grepl("tousvej", boligsiden$vej, ignore.case = TRUE) &
    boligsiden$vejnr == 106 &
    boligsiden$postnr == 8230,
]
tousvej
#Vi fandt boligen vha. grepl. Søg "tousvej" i vejkolonne 106 i vejnr 8230 i postnr ignorer store/små bogstav
#       pris       vej      vejnr  postnr  by    kvmpris      størrelse mdudg grund værelser liggetid opført
#71 3.195.000 kr. tousvej   106   8230   aabyhoej  41.595       120.    3.219   883      5    1 dag   1938


#Vi finder 2. hus.
egevej <- boligsiden[
  grepl("egevej", boligsiden$vej, ignore.case = TRUE) &
    boligsiden$vejnr == 20 &
    boligsiden$postnr == 7100,
]

egevej
#Vi bruger samme funktion
           #pris    vej      vejnr postnr by kvmpris  størrelse  mdudg grund   værelser liggetid opført
#2202 4.795.000 kr. egevej    20   7100 vejle  24.922    170     3.692   737        6   18 dag    2021



#Opgave 1.2 - Vælg
#Udvælg 2 ejendomme fra csv-filen og find dem på boligsiden.dk.

#vi renser lige datasættet for ikke gyldige boliger
boligsiden_clean <- boligsiden[
  !is.na(boligsiden$liggetid),  #fjerner NA i liggetid (nok fjernet fra siden)
]
df_boligsiden <- boligsiden_clean[
  !is.na(boligsiden_clean$pris) & #fjerner huse uden pris eller adresse
    !is.na(boligsiden_clean$vej),
]
nrow(df_boligsiden)
sample(1:nrow(df_boligsiden), size=2)  #Viser os antal rækker i "df_boligsiden df"

#Finder 2 random df_boligsiden
df_boligsiden[c("434", "1353"), ] #tager 434 og 1353 ved at bruge c 

#pris           vej vejnr postnr          by kvmpris størrelse mdudg grund værelser liggetid opført
# HUS 1: 434  2.095.000 kr.      mosekrogen     4   7830  vinderup   7.500       101 1.282   700        4    2 dag   1964
# HUS 2: 1353 3.595.000 kr. bakkestjernevej     1   3390 hundested  19.807       190 2.515   768        6   11 dag   2006


#Opgave 1.3 – Beskriv variabler
#Forklar NA-værdierne i csv-filen ud fra, hvad I har observeret i opgave 1.1 og 1.2. Derudover gør rede for
#variable I mener mangler i csv-filen sammenlignet med boligsiden.dk. (Hint: Hvordan vil I unikt identificere en bolig til salg via boligsiden?)

#vi bruger ColSums som er en funktion til at finde alle kolonner med NA værdier og hvor mange der er
colSums(is.na(boligsiden))
#pris       vej     vejnr    postnr        by   kvmpris størrelse     mdudg     grund  værelser  liggetid opført
#2         173       173       173       173         5         5         5         5         5        14    5

#Der er 173 NA værdier for vej, vejnr, postnr og by. 
#vi tror det er de samme 173 rækker hvor værdierne mangler, men det kan vi lige tjekke

#her summerer vi alle NA i vej vejnr postnr og by
sum(is.na(boligsiden$vej) & is.na(boligsiden$vejnr) & is.na(boligsiden$postnr) & is.na(boligsiden$by))
#[1] 173 er summen

#Altså skal vej vejnr postnr og by sige TRUE samtidig for at vi får 1 værdi i sum hvilket beviser alle 173 er for de samme huse


#Vi vil gerne vide om de andre NA værdier hører sammen med de 173 på vej osv..
sum(is.na(boligsiden$vej) & is.na(boligsiden$vejnr) & is.na(boligsiden$postnr) & is.na(boligsiden$by) &
      (is.na(boligsiden$pris) & is.na(boligsiden$kvmpris) & is.na(boligsiden$størrelse) & is.na(boligsiden$mdudg) &
       (is.na(boligsiden$grund) & is.na(boligsiden$værelser) & is.na(boligsiden$liggetid) & is.na(boligsiden$opført)
        )
       )
    )
#[1] 2 Det var ikke alle der var NA på samme linje. Det er der vi går fra 2552obs til 2367 obs når vi har clearet NA værdier ud.
sum(is.na(df_boligsiden)) #tjekker om der er flere NA værdier for en sikkerhedsskyld
sum(is.na(boligsiden))
#[1] 0 Der er ingen

#Variable der mangler, samt hvordan man unikt kan id'e boliger til salg via boligsiden

#CSV har kun få variabler ift. boligsiden. Fx. har boligsiden m²-pris, vægtet areal, antal toiletter og bade, prisudvikling, offentlig ejendomsvurdering
#Seneste salgspris, unik URL til boligen på boligsiden.dk (slug) "mosekrogen-4-7830-vinderup"
#På rækkerne hvor der mangler observationer er det meget svært at finde den konkrete bolig.
#Hvis man ud fra dette datasæt skulle prøve at finde en bolig er de væsentligste sluggen så vej, vejnr, postnr og by.

#Observationsdato, salgsdato eller prisændring mangler. Boligoplysninger som pris og liggetid ændrer sig løbende. 
#På Nordre Strandvej 25 en af boligerne på forsiden kan man fx. se flere prisændringer gennem perioden. 
#Uden en dato ved man ikke præcist, hvornår værdierne i CSV-filen var gældende og hvis man så leder efter de specifikke værdier kan det blive umuligt at finde.

#Vi ville vurdere at den mest pålidelige måde at identificere en bolig til salg på boligsiden er via sluggen


#Opgave 1.4 – Research goal
#Med udgangspunkt i Data Science Modellen skal I gøre rede for de skridt, der er blevet taget for at nå frem
#til csv-filen. I skal komme med et bud på et “research goal” som kunne have optimeret processen med at
#fremskaffe data fra boligsiden.


#Ift.Data Science-modellen fra "Introducing data science". 
#1.Fastsættelse af et overordnet mål om at indsamle boligdata. (Fx. ejendomsmægler vil prissætte huse pbga. pris og kvm sammenhæng.)
#1 fortsat: Som ejmægler har jeg brug for at vurdere huse korrekt så jeg holder mig relevant og konkurrencedygtig i markedet. 
#1 i Research goal skal det også defineres bedre, hvilke data vi skal have med. Lige nu kunne der være langt flere data for at gøre datasættet mere givende og præcist

#2. Eksterne data hentet fra Boligsiden vha. webscraping eller lign. 
#2 Dette step handler om at finde data der er relevant ift. vores research goal
#2 Boligsiden.dk fremragende kilde som udbudskilde på markedet. Svag ift det faktiske salgsniveau og til statitisk på det faktiske salg af bolige.
#2 som mægler er det godt til at se hvordan udbuddet prissættes i øjeblikket. 
#2 Data struktureres og gemmes i den CSV-fil med variable såsom pris, areal, antal værelser.

#3 vi har jo så lavet data preperation. Her manglede værdier og variable som vej vejnr postnr og by.
#Disse skulle væk for at dataen var analyserbar. Ellers har vi 173 værdier der kunne ligge som outliers eller
#gøre at vores modeller ikke kunne køre datasættet. 


#4 og 5 & 6 er nok det vi skal i Opgave 2

#Research goal for optimering af fremskaffelse af data fra boligsiden:
#“Vi skal indsamle strukturerede og specifikke identificerbare data om aktive villaer på Boligsiden med målet om at analysere, hvilke boligfaktorer der bedst forklarer pris pr. m². 
#Denne proces skal automatiseres så data opdateres i csv fil når det opdateres på boligsiden.dk”
#Ville have gjort det tydeligere, hvilke variable der skulle indsamles, og at alle boliger burde have en unik identifikator og en observationsdato. 
#Det ku gøre processen mere systematisk og bedre tilpasset den efterfølgende analyse.



#Gemmer det rensede datasæt så opgave 2 kan bruge det
saveRDS(df_boligsiden, "Portefølje/OLA1/df_boligsiden.rds")

