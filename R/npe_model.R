# Modelo da NPE 093 (Brenck, Klein e Stumm, Made/USP, dez. 2026), reconstruído a partir do texto (seção 2)
# e da base do RPF 2026/1. Convenções que o texto não fixa foram escolhidas pela que reproduz os números
# publicados (ver R/02_replica_npe.R e outputs/replica_conferencia.csv):
#   - PIB, despesa e dívida em R$ de 2025 pelo deflator do PIB arredondado a uma casa (como no PDF do RPF);
#   - espaço fiscal e receita em R$ de 2025 pelo IPCA arredondado (o limite do RFS é corrigido pelo IPCA);
#   - taxa da DBGG: juros nominais do ano sobre a dívida do ano anterior (rate = "jd"), deflacionados pelo deflator;
#     a taxa implícita do anexo (rate = "impl") fica como alternativa e reproduz pior (outputs/replica_convencao.rds).

base_npe <- function(d, years = 2026:2030, round_deflators = TRUE) {
  d <- d[d$ano %in% c(2025, years), ]
  defl <- if (round_deflators) round(d$deflator, 1) else d$deflator
  ipca <- if (round_deflators) round(d$ipca, 1) else d$ipca
  # índices de preço com base 2025 = 1
  P <- cumprod(c(1, 1 + defl[-1] / 100)); Pi <- cumprod(c(1, 1 + ipca[-1] / 100))
  data.frame(ano = d$ano, Y = d$pib_nom / P, g = c(NA, d$pib_nom[-1] / d$pib_nom[-nrow(d)] / (1 + defl[-1] / 100) - 1),
             T_ipca = d$receita_liq / Pi, T_defl = d$receita_liq / P,
             S = d$desp_limite / Pi, p = d$primario_pib / 100, x = d$despesa_pib / 100, b = d$dbgg_pib / 100,
             i_impl = d$taxa_impl_dbgg / 100, i_jd = c(NA, d$juros_dbgg[-1] / d$dbgg[-nrow(d)]),
             defl = defl / 100, ipca = ipca / 100, rla = d$rla_real / 100, selic = d$selic_media)
}

# m: multiplicador; cap: teto real do gasto; alpha: fração do crescimento da receita; eps: elasticidade da receita;
# lambda: parcela da receita extra que melhora o primário; rev: "ipca" ou "defl" para a base da receita;
# rate: "jd" (juros / dívida do ano anterior, a convenção da réplica) ou "impl" (taxa do anexo).
# A despesa x soma só o gasto extra, como na NPE; a parte (1 - lambda) da receita extra, que vai para gastos
# vinculados, entra no primário, mas não nessa coluna.
npe_sim <- function(B, m = 2.4, cap = 0.03, alpha = 0.9, eps = 1, lambda = 0.7, rev = "ipca", rate = "jd",
                    alpha0 = 0.7, cap0 = 0.025, floor0 = 0.006) {
  n <- nrow(B); Tb <- if (rev == "ipca") B$T_ipca else B$T_defl
  r <- (1 + (if (rate == "impl") B$i_impl else B$i_jd)) / (1 + B$defl) - 1
  t0 <- which(B$ano == 2026)
  Ss <- Sb <- dG <- dY <- dT <- Ys <- gs <- ps <- xs <- bs <- gam <- rep(NA_real_, n)
  Ss[t0] <- Sb[t0] <- B$S[t0]; dG[t0] <- dY[t0] <- dT[t0] <- 0; Ys[t0] <- B$Y[t0]
  ps[t0] <- B$p[t0]; xs[t0] <- B$x[t0]; bs[t0] <- B$b[t0]
  for (t in (t0 + 1):n) {
    # crescimento da receita que entra no limite de t: o do RPF mais o ganho simulado em t-1
    boost <- if (t - 1 > t0) (Tb[t - 1] + dT[t - 1]) / (Tb[t - 2] + dT[t - 2]) - Tb[t - 1] / Tb[t - 2] else 0
    gam[t] <- min(max(alpha * (B$rla[t] + boost), floor0), cap)
    Ss[t] <- Ss[t - 1] * (1 + gam[t]); Sb[t] <- Sb[t - 1] * (1 + min(max(alpha0 * B$rla[t], floor0), cap0))
    dG[t] <- Ss[t] - Sb[t]
    dY[t] <- m * dG[t]; Ys[t] <- B$Y[t] + dY[t]; gs[t] <- Ys[t] / Ys[t - 1] - 1
    dT[t] <- eps * dY[t] / B$Y[t] * Tb[t]
    ps[t] <- (B$p[t] * B$Y[t] + lambda * dT[t] - dG[t]) / Ys[t]
    xs[t] <- (B$x[t] * B$Y[t] + dG[t]) / Ys[t]
    gap <- B$b[t] - (B$b[t - 1] * (1 + r[t]) / (1 + B$g[t]) - B$p[t])
    bs[t] <- bs[t - 1] * (1 + r[t]) / (1 + gs[t]) - ps[t] + gap
  }
  data.frame(ano = B$ano, dG = dG, dG_pib = dG / Ys, gamma = gam, g = gs, p = ps, x = xs, b = bs)[B$ano >= 2026, ]
}
