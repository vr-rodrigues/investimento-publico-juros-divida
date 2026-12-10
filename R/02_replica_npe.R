# Réplica da NPE 093 com a base do RPF 2026/1. Compara os 14 cenários das Tabelas 1 a 3 da nota (2030)
# e as trajetórias anuais dos Cenários 1 e 2 (Figuras 2 a 6, lidas dos gráficos por digitalização).
# Rode da pasta npe093: Rscript R/02_replica_npe.R
source("R/npe_model.R")
d <- read.csv("outputs/base_rpf_2026_1.csv")

# Tabelas 1 a 3 da NPE 093 (resultados em 2030)
pub <- read.table(header = TRUE, text = "
cen  cap   m   eps lambda divida cresc primario despesa
RPF  NA    NA  NA  NA     87.44  2.64  1.26     18.36
C1   0.03  2.4 1.00 0.7   87.30  2.85  1.03     18.55
C2   0.04  2.4 1.00 0.7   86.97  3.28  0.61     18.90
C3   0.03  1.0 1.00 0.7   87.89  2.73  0.97     18.64
C4   0.03  1.5 1.00 0.7   87.68  2.77  0.99     18.61
C5   0.03  2.0 1.00 0.7   87.47  2.82  1.01     18.57
C6   0.04  1.0 1.00 0.7   88.63  2.91  0.41     19.16
C7   0.04  1.5 1.00 0.7   88.03  3.04  0.49     19.07
C8   0.04  2.0 1.00 0.7   87.44  3.18  0.56     18.97
C9   0.03  2.4 1.25 0.7   87.23  2.85  1.06     18.55
C10  0.04  2.4 1.25 0.7   86.78  3.28  0.69     18.90
C11  0.03  2.4 1.00 0.5   87.38  2.85  1.00     18.55
C12  0.03  2.4 1.00 0.9   87.22  2.85  1.07     18.55
C13  0.04  2.4 1.00 0.5   87.19  3.28  0.52     18.90
C14  0.04  2.4 1.00 0.9   86.75  3.28  0.70     18.90")

# Figuras 2 a 6: espaço fiscal (R$ bi de 2025, rótulos do gráfico) e pontos lidos dos gráficos (±0,01 a 0,02)
fig <- read.table(header = TRUE, text = "
cen ano espaco cresc despesa primario divida
RPF 2027 NA     2.542 18.950  0.044  85.931
RPF 2028 NA     2.584 18.742  0.617  87.289
RPF 2029 NA     2.569 18.499  0.928  87.855
C1  2027 11.44  2.754 18.998 -0.008  85.836
C1  2028 23.51  2.799 18.840  0.511  87.119
C1  2029 36.23  2.784 18.644  0.763  87.679
C1  2030 49.64  2.856 18.551  1.035  87.308
C2  2027 27.22  3.042 19.061 -0.094  85.660
C2  2028 63.49  3.219 18.995  0.308  86.780
C2  2029 102.08 3.210 18.898  0.452  87.283
C2  2030 143.12 3.285 18.900  0.610  86.969")

run_pub <- function(B, rev, rate) {
  do.call(rbind, lapply(seq_len(nrow(pub)), function(k) {
    q <- pub[k, ]
    s <- if (q$cen == "RPF") npe_sim(B, m = 0, cap = 0.025, alpha = 0.7, rev = rev, rate = rate)
         else npe_sim(B, m = q$m, cap = q$cap, eps = q$eps, lambda = q$lambda, rev = rev, rate = rate)
    s30 <- s[s$ano == 2030, ]
    data.frame(cen = q$cen, divida = 100 * s30$b, cresc = 100 * s30$g, primario = 100 * s30$p, despesa = 100 * s30$x)
  }))
}

# Convenções candidatas: base da receita (IPCA ou deflator), taxa implícita (anexo ou juros/dívida), arredondamento
conv <- expand.grid(rev = c("ipca", "defl"), rate = c("impl", "jd"), round = c(TRUE, FALSE), stringsAsFactors = FALSE)
score <- do.call(rbind, lapply(seq_len(nrow(conv)), function(k) {
  B <- base_npe(d, round_deflators = conv$round[k])
  r <- run_pub(B, conv$rev[k], conv$rate[k])
  err <- as.matrix(r[, -1]) - as.matrix(pub[, c("divida", "cresc", "primario", "despesa")])
  data.frame(conv[k, ], max_abs = max(abs(err)), rmse = sqrt(mean(err^2)),
             n_fora_arred = sum(abs(err) > 0.0051))
}))
print(score[order(score$rmse), ], digits = 3)

best <- score[which.min(score$rmse), ]
B <- base_npe(d, round_deflators = best$round)
rep <- run_pub(B, best$rev, best$rate)
cmp <- merge(pub[, c("cen", "divida", "cresc", "primario", "despesa")], rep, by = "cen", suffixes = c("_nota", "_replica"), sort = FALSE)
for (v in c("divida", "cresc", "primario", "despesa")) cmp[[paste0(v, "_dif")]] <- cmp[[paste0(v, "_replica")]] - cmp[[paste0(v, "_nota")]]
write.csv(cmp, "outputs/replica_conferencia.csv", row.names = FALSE)
print(cmp[, c("cen", grep("_dif$", names(cmp), value = TRUE))], digits = 2)

# Trajetórias anuais contra os gráficos
paths <- rbind(
  cbind(cen = "RPF", npe_sim(B, m = 0, cap = 0.025, alpha = 0.7, rev = best$rev, rate = best$rate)),
  cbind(cen = "C1", npe_sim(B, m = 2.4, cap = 0.03, rev = best$rev, rate = best$rate)),
  cbind(cen = "C2", npe_sim(B, m = 2.4, cap = 0.04, rev = best$rev, rate = best$rate)))
pp <- merge(fig, paths, by = c("cen", "ano"))
pp <- within(pp, { d_espaco <- dG - espaco; d_cresc <- 100 * g - cresc; d_despesa <- 100 * x - despesa
                   d_primario <- 100 * p - primario; d_divida <- 100 * b - divida })
print(pp[, c("cen", "ano", "d_espaco", "d_cresc", "d_despesa", "d_primario", "d_divida")], digits = 2)
write.csv(pp, "outputs/replica_trajetorias.csv", row.names = FALSE)
saveRDS(list(conv = best, B = B), "outputs/replica_convencao.rds")
