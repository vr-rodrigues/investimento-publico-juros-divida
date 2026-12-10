# Modelo novo: a conta da NPE 093 com juros, inflação e prêmio de risco endógenos, capital público e
# hiato do produto. Anual, em desvios da trajetória do RPF 2026/1. Com os parâmetros da nota
# (par_npe()) ele devolve exatamente a conta da nota (ver R/04_cenarios.R, conferência de aninhamento).
#
# Equações (t = 2027, ..., 2036; desvios em p.p. ou %, exceto onde indicado):
#   espaço fiscal   gamma_t = min(max(alpha * (RLA_t + ganho de receita em t-1), piso), teto);  e_t = dG_t / Y_t
#   capital público k_t = [(1 - delta) k_{t-1} + eta e_{t-1}] / (1 + g^RPF_t)  (em % do PIB de referência de t);  z_t = theta k_t
#   juro real       r_t = i_t - pe_t,  pe_t = a_e pi_t          (expectativa de inflação 12 meses à frente)
#   condições fin.  h_t = rho_h h_{t-1} - sigma (omega r_t + (1 - omega) r_{t-1}) - sigma_s s_t
#   hiato           x_t = mu (e_t - E_t) + h_t;   PIB  y_t = x_t + z_t   (E_t: erosão do limite, em % do PIB; ero_dem = 0 desliga o efeito na demanda)
#   câmbio          q_t = -delta_q i_t + chi s_t                (nível, %; + = depreciação)
#   Phillips        pi_t = a_pi pi_{t-1} + kappa x_t + kappa_q (q_t - q_{t-1})
#   regra de juros  i_t = rho_i i_{t-1} + (1 - rho_i) phi pe_t
#   prêmio          s_t = rho_s s_{t-1} + (1 - rho_s) [psi_b (b_{t-1} - b^RPF_{t-1}) - psi_d (p_{t-1} - p^RPF_{t-1})]
#   taxa da dívida  j_t = j^RPF_t + w_S i_t + w_P pi_t + w_F f_t + w_R u_t
#                   f_t = (1 - nu_F) f_{t-1} + nu_F (i_t + s_t)    (prefixados, recompostos ao rolar)
#                   u_t = (1 - nu_R) u_{t-1} + nu_R (r_t + s_t)    (cupom real dos títulos atrelados ao IPCA)
#   primário        receita real extra dT = eps y_t T_t; perda real do limite por inflação E_t = (pi_t + pi_{t-1})/2 S_t
#                   (o limite de t é corrigido pelo IPCA até junho de t-1; o gasto se distribui ao longo de t)
#   dívida          b_t = b_{t-1} (1 + j_t) / ((1 + defl_t + pass_d pi_t)(1 + g_t)) - p_t + gap_t  (pass_d: repasse do IPCA ao deflator)
source("R/npe_model.R")

par_npe <- function(m = 2.4, cap = 0.03) list(
  cap = cap, alpha = 0.9, eps = 1, lambda = 0.7, alpha0 = 0.7, cap0 = 0.025, floor0 = 0.006,
  mu = m, rho_h = 0, sigma = 0, omega = 0.5, sigma_s = 0,
  a_e = 0, a_pi = 0, kappa = 0, kappa_q = 0, delta_q = 0, chi = 0,
  rule = FALSE, rho_i = 0, phi = 0,
  rho_s = 0, psi_b = 0, psi_d = 0,
  w_S = 0, w_P = 0, w_F = 0, w_R = 0, nu_F = 0, nu_R = 0,
  erosion = FALSE, theta = 0, eta = 1, delta = 0, pass_d = 1, ero_dem = 1)

novo_sim <- function(B, P, last = 2030) {
  B <- B[B$ano <= last, ]
  n <- nrow(B); t0 <- which(B$ano == 2026); Tb <- B$T_ipca
  v <- function() rep(0, n)
  Ss <- Sb <- dG <- e <- k <- z <- h <- x <- y <- pe <- r <- q <- pp <- i <- s <- f <- u <- dj <- dT <- er <- v()
  gs <- ps <- xs <- bs <- gam <- Ys <- rep(NA_real_, n)
  Ss[t0] <- Sb[t0] <- B$S[t0]; Ys[t0] <- B$Y[t0]; ps[t0] <- B$p[t0]; xs[t0] <- B$x[t0]; bs[t0] <- B$b[t0]
  for (t in (t0 + 1):n) {
    boost <- if (t - 1 > t0) (Tb[t - 1] + dT[t - 1]) / (Tb[t - 2] + dT[t - 2]) - Tb[t - 1] / Tb[t - 2] else 0
    gam[t] <- min(max(P$alpha * (B$rla[t] + boost), P$floor0), P$cap)
    Ss[t] <- Ss[t - 1] * (1 + gam[t]); Sb[t] <- Sb[t - 1] * (1 + min(max(P$alpha0 * B$rla[t], P$floor0), P$cap0))
    dG[t] <- Ss[t] - Sb[t]; e[t] <- 100 * dG[t] / B$Y[t]
    k[t] <- ((1 - P$delta) * k[t - 1] + P$eta * e[t - 1]) / (1 + B$g[t]); z[t] <- P$theta * k[t]
    s[t] <- P$rho_s * s[t - 1] + (1 - P$rho_s) * 100 * (P$psi_b * (bs[t - 1] - B$b[t - 1]) - P$psi_d * (ps[t - 1] - B$p[t - 1]))
    # bloco simultâneo do ano t (resolvido por iteração de ponto fixo)
    pi_t <- pp[t - 1]; i_t <- i[t - 1]
    for (it in 1:500) {
      pe_t <- P$a_e * pi_t
      blk <- function(i_new) {
        r_t <- i_new - pe_t
        h_t <- P$rho_h * h[t - 1] - P$sigma * (P$omega * r_t + (1 - P$omega) * r[t - 1]) - P$sigma_s * s[t]
        ero_t <- if (P$erosion) P$ero_dem * 0.5 * (pi_t + pp[t - 1]) * Ss[t] / B$Y[t] else 0  # % do PIB
        x_t <- P$mu * (e[t] - ero_t) + h_t
        q_t <- -P$delta_q * i_new + P$chi * s[t]
        list(r_t = r_t, h_t = h_t, x_t = x_t, q_t = q_t,
             pi = P$a_pi * pp[t - 1] + P$kappa * x_t + P$kappa_q * (q_t - q[t - 1]))
      }
      i_new <- if (P$rule) P$rho_i * i[t - 1] + (1 - P$rho_i) * P$phi * pe_t else 0
      bb <- blk(i_new); r_t <- bb$r_t; h_t <- bb$h_t; x_t <- bb$x_t; q_t <- bb$q_t; pi_new <- bb$pi
      if (abs(pi_new - pi_t) + abs(i_new - i_t) < 1e-12) break
      pi_t <- 0.5 * pi_t + 0.5 * pi_new; i_t <- 0.5 * i_t + 0.5 * i_new
    }
    pp[t] <- pi_new; i[t] <- i_new; pe[t] <- pe_t; r[t] <- r_t; h[t] <- h_t; x[t] <- x_t; q[t] <- q_t
    y[t] <- x[t] + z[t]
    Ys[t] <- B$Y[t] * (1 + y[t] / 100); gs[t] <- (1 + B$g[t]) * (1 + y[t] / 100) / (1 + y[t - 1] / 100) - 1
    dT[t] <- P$eps * y[t] / 100 * Tb[t]
    er[t] <- if (P$erosion) 0.5 * (pp[t] + pp[t - 1]) / 100 * Ss[t] else 0
    ps[t] <- (B$p[t] * B$Y[t] + P$lambda * dT[t] - dG[t] + er[t]) / Ys[t]
    xs[t] <- (B$x[t] * B$Y[t] + dG[t] - er[t]) / Ys[t]
    f[t] <- (1 - P$nu_F) * f[t - 1] + P$nu_F * (i[t] + s[t])
    u[t] <- (1 - P$nu_R) * u[t - 1] + P$nu_R * (r[t] + s[t])
    dj[t] <- P$w_S * i[t] + P$w_P * pp[t] + P$w_F * f[t] + P$w_R * u[t]
    j_b <- B$i_jd[t]; defl_b <- B$defl[t]
    gap <- B$b[t] - (B$b[t - 1] * (1 + j_b) / ((1 + defl_b) * (1 + B$g[t])) - B$p[t])
    bs[t] <- bs[t - 1] * (1 + j_b + dj[t] / 100) / ((1 + defl_b + P$pass_d * pp[t] / 100) * (1 + gs[t])) - ps[t] + gap
  }
  out <- data.frame(ano = B$ano, gamma = gam, dG = dG, e = e, k = k, z = z, x = x, y = y, pi = pp, pe = pe, i = i, r = r,
                    q = q, s = s, dj = dj, erosao = 100 * er / Ys, g = gs, p = ps, desp = xs, b = bs,
                    selic = B$selic + i, ipca = 100 * B$ipca + pp)
  out[out$ano >= 2026, ]
}

# multiplicador efetivo: PIB extra acumulado / gasto extra acumulado (2027 até o ano indicado)
mult_efetivo <- function(o, B, ate = 2030) {
  k <- o$ano >= 2027 & o$ano <= ate
  sum(o$y[k] / 100 * B$Y[match(o$ano[k], B$ano)]) / sum(o$dG[k])
}
