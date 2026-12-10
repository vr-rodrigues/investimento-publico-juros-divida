# Calibra o bloco macro anual do modelo novo.
# 1) Regra de juros anual equivalente às regras trimestrais do BCB (RI jun/2024, Tabela 1) e do modelo
#    reestimado para 2016-2026 na nota sobre anúncios fiscais (data/coeficientes_mss_2016_2026.csv).
# 2) Inclinação da Phillips (kappa) e sensibilidade do hiato ao juro real (sigma) escolhidas para que o
#    modelo anual reproduza duas respostas do modelo agregado do BCB (RI jun/2024, p. 103-104):
#    choque de 1% no hiato (persistência trimestral 0,85) eleva o IPCA em 4 trimestres em 0,49 p.p.;
#    Selic 1 p.p. maior por quatro trimestres reduz o IPCA em 4 trimestres em até 0,27 p.p.
# Rode da pasta npe093: Rscript R/03_calibra.R
source("R/novo_model.R")

# ---- 1. regra anual equivalente
annual_rule <- function(a1, a2, phi, Q = 40) {
  iq <- numeric(Q + 2)
  for (q in 3:(Q + 2)) iq[q] <- a1 * iq[q - 1] + a2 * iq[q - 2] + (1 - a1 - a2) * phi
  A <- colMeans(matrix(iq[-(1:2)], 4))
  fit <- optimize(function(rho) { a <- numeric(5); prev <- 0
    for (t in 1:5) { a[t] <- rho * prev + (1 - rho) * phi; prev <- a[t] }; sum((a - A[1:5])^2) }, c(0, 0.99))
  list(rho = fit$minimum, A = A[1:5])
}
rule_bcb <- annual_rule(1.48, -0.58, 2.03)
lc <- read.csv("data/coeficientes_mss_2016_2026.csv")   # medianas a posteriori do modelo de Minella e Souza-Sobrinho (2013) reestimado para 2016-2026 (ver README.md)
rho_letter <- lc$median[lc$parameter == "rho_sum"]; phi_letter <- lc$median[lc$parameter == "phi_lr"]
rule_user <- annual_rule(rho_letter, 0, phi_letter)
cat(sprintf("Regra BCB: suavização anual %.3f, phi 2,03; médias anuais %s\n", rule_bcb$rho, paste(round(rule_bcb$A, 2), collapse = " ")))
cat(sprintf("Regra 2016-2026: suavização anual %.3f, phi %.2f; médias anuais %s\n", rule_user$rho, phi_letter, paste(round(rule_user$A, 2), collapse = " ")))

# ---- 2. bloco macro sem a parte fiscal, para respostas a choques
macro_irf <- function(P, Tn = 8, h_shock = rep(0, Tn), i_fix = rep(NA, Tn)) {
  h <- x <- pp <- i <- r <- q <- pe <- numeric(Tn + 1)
  for (t in 2:(Tn + 1)) {
    pi_t <- pp[t - 1]; i_t <- i[t - 1]
    for (it in 1:500) {
      pe_t <- P$a_e * pi_t
      i_new <- if (!is.na(i_fix[t - 1])) i_fix[t - 1] else P$rho_i * i[t - 1] + (1 - P$rho_i) * P$phi * pe_t
      r_t <- i_new - pe_t
      h_t <- P$rho_h * h[t - 1] - P$sigma * (P$omega * r_t + (1 - P$omega) * r[t - 1]) + h_shock[t - 1]
      q_t <- -P$delta_q * i_new
      pi_new <- P$a_pi * pp[t - 1] + P$kappa * h_t + P$kappa_q * (q_t - q[t - 1])
      if (abs(pi_new - pi_t) + abs(i_new - i_t) < 1e-12) break
      pi_t <- 0.5 * pi_t + 0.5 * pi_new; i_t <- 0.5 * i_t + 0.5 * i_new
    }
    pp[t] <- pi_new; i[t] <- i_new; r[t] <- r_t; h[t] <- h_t; q[t] <- q_t; pe[t] <- pe_t
  }
  data.frame(t = 1:Tn, h = h[-1], pi = pp[-1], i = i[-1], q = q[-1])
}

# parâmetros fixados antes da calibração (fonte entre parênteses)
fixos <- list(
  rho_h = 0.85^4,      # persistência trimestral do hiato no BCB (beta1 = 0,85), anualizada
  omega = 0.5,         # metade do efeito do juro real no mesmo ano, metade no seguinte (defasagem de 1 a 2 trimestres)
  a_e = 0.52,          # expectativa Focus: (phi2 + phi3) / (1 - phi1) = (0,11 + 0,021) / 0,25 no BCB
  a_pi = 0.30,         # inércia anual da inflação (suposição; BCB trimestral 0,24 livres e 0,38 IPCA)
  kappa_q = 0.096,     # depreciação permanente de 10% eleva o IPCA em 0,96 p.p. (BCB, p. 104)
  delta_q = 1.90,      # câmbio e diferencial de juros na paridade descoberta (BCB, Tabela 1, delta)
  rho_i = rule_bcb$rho, phi = 2.03)

# shock de hiato: média anual de um choque trimestral de 1% com persistência 0,85
hq <- 0.85^(0:39); h_ann <- colMeans(matrix(hq, 4)); h_innov <- c(h_ann[1], rep(0, 7))
# no modelo anual o choque entra uma vez e decai com rho_h; a média do 2º ano confere: h_ann[2]/h_ann[1] = 0,85^4
obj <- function(par) {
  P <- modifyList(fixos, list(kappa = par[1], sigma = par[2]))
  a <- macro_irf(P, h_shock = h_innov)
  b <- macro_irf(P, i_fix = c(1, rep(NA, 7)))
  (max(a$pi) - 0.49)^2 + (min(b$pi) + 0.27)^2
}
cal <- optim(c(0.5, 0.3), obj, method = "L-BFGS-B", lower = c(0.01, 0.0), upper = c(2, 2))
kappa_bcb <- cal$par[1]; sigma_bcb <- cal$par[2]
Pb <- modifyList(fixos, list(kappa = kappa_bcb, sigma = sigma_bcb))
a <- macro_irf(Pb, h_shock = h_innov); b <- macro_irf(Pb, i_fix = c(1, rep(NA, 7)))
cat(sprintf("kappa anual %.3f, sigma anual %.3f (erro quadrático %.2e)\n", kappa_bcb, sigma_bcb, cal$value))
cat("Choque de hiato: IPCA", round(a$pi, 3), "\n Selic", round(a$i, 3), "\n")
cat("Choque de Selic: IPCA", round(b$pi, 3), "\n hiato", round(b$h, 3), "\n")

# Phillips do modelo 2016-2026: mesma escala, inclinação 0,004 contra 0,120 do BCB (coeficiente trimestral do hiato)
pi_y <- lc$median[lc$parameter == "pi_y"]
kappa_user <- kappa_bcb * pi_y / 0.120
cal_out <- data.frame(
  parametro = c("rho_i_bcb", "phi_bcb", "rho_i_user", "phi_user", "kappa_bcb", "sigma_bcb", "kappa_user",
                names(fixos)[!names(fixos) %in% c("rho_i", "phi")]),
  valor = c(rule_bcb$rho, 2.03, rule_user$rho, phi_letter, kappa_bcb, sigma_bcb, kappa_user,
            unlist(fixos[!names(fixos) %in% c("rho_i", "phi")])))
write.csv(cal_out, "outputs/calibracao_macro.csv", row.names = FALSE)
irf_out <- rbind(cbind(choque = "hiato_1pc", a), cbind(choque = "selic_1pp_4tri", b))
write.csv(irf_out, "outputs/calibracao_respostas.csv", row.names = FALSE)
print(cal_out, digits = 3)
