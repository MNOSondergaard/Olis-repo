# OLA 3 - Opgave 4

#Indlæser data fra opgave 1
df_vaekst_kvartal <- readRDS("Portefølje/OLA3/df_vaekst_kvartal.rds")
samlet_indikator_df_combi <- readRDS("Portefølje/OLA3/samlet_indikator_df_combi.rds")

y <- df_vaekst_kvartal$realvaekst
n_y <- length(y)
samlet_indikator_forbrug <- cbind(df_vaekst_kvartal, samlet_indikator_df_combi[1:n_y, ])
kombinationer <- names(samlet_indikator_df_combi)


#### Opgave 4.1 – Test af model fra opgave 1 ####
#Undersøg stabiliteten af jeres fundne indikator fra opgave 1. Giv en grundig forklaring på
#opsætning til at undersøge stabiliteten.

#KONKLUSION: Ja. F4.F9.F7.F10.F12.F13 er også den mest stabile og ligger nr. 1 med en gennemsnitlig adj. R² på 0,493 over alle udsnit.
#DI-FTI ligger på 0,414
#Vi tester alle 2.047 kombinationer i 84 forskellige udsnit af data og tager gennemsnittet af adj. R²

#Vores bedste fra opgave 1: den med højest R² på alle kvartaler
r2_alle <- sapply(kombinationer, function(k) summary(lm(y ~ samlet_indikator_forbrug[[k]]))$r.squared)
vinder <- kombinationer[which.max(r2_alle)]
vinder

#Adj. R² for alle 2047 kombinationer i de kvartaler der er med i et vindue
adj_r2_vindue <- function(raekker) {
  sapply(kombinationer, function(k) {
    summary(lm(y[raekker] ~ samlet_indikator_forbrug[[k]][raekker]))$adj.r.squared
  })
}

#Fire slags vinduer: 24 + 24 + 24 + 12 = 84 kørsler
#Fjern de første i kvartaler, fjern de sidste i kvartaler, et rullende vindue og fjern k fra begge ender
vinduer_1 <- lapply(1:24, function(i) (i + 1):n_y)
vinduer_2 <- lapply(1:24, function(i) 1:(n_y - i))
vinduer_3 <- lapply(1:24, function(i) i:(i + n_y - 25))
vinduer_4 <- lapply(1:12, function(k) (k + 1):(n_y - k))

#Tager et par minutter: 84 vinduer gange 2047 regressioner
adj_loop <- lapply(list(vinduer_1, vinduer_2, vinduer_3, vinduer_4),
                   function(v) t(sapply(v, adj_r2_vindue)))

#Gennemsnit pr. loop, og så gennemsnittet af de fire loop
gns_pr_loop <- sapply(adj_loop, colMeans)
samlet_gns  <- rowMeans(gns_pr_loop)

#Den mest stabile, top 10, placeringen af vores bedste og DI-FTI
names(which.max(samlet_gns))
sort(samlet_gns, decreasing = TRUE)[1:10]
rank(-samlet_gns)[[vinder]]
samlet_gns[["F2.F4.F9.F10"]]
