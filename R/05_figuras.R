# Figuras da análise da NPE 093, no estilo da nota sobre anúncios fiscais (scripts/133). Números lidos dos
# arquivos de outputs/, nunca digitados.
#   fig_trajetorias.png: teto de 4%, 2026-2036 — dívida/PIB, crescimento do PIB, Selic e IPCA (desvios do RPF);
#   fig_multiplicador.png: diferença da dívida/PIB para o RPF contra o multiplicador de demanda, por inclinação da Phillips.
# Rode da pasta npe093: Rscript R/05_figuras.R
dir.create("nota/figures", recursive = TRUE, showWarnings = FALSE)
p <- read.csv("outputs/cenarios_trajetorias.csv"); gr <- read.csv("outputs/grade_mu_kappa.csv")
cal <- read.csv("outputs/calibracao_macro.csv"); cv <- setNames(cal$valor, cal$parametro)
ink <- "#0b0b0b"; ink2 <- "#52514e"; rule <- "#e4e3df"; gray <- "#8c8b86"
col <- c(A = "#f47230", B = "#00b894", G = "#257de0")       # paleta validada (scripts/validate_palette.js, light, all pairs)
lty <- c(A = 1, B = 4, G = 1); lwd <- c(A = 2, B = 2, G = 2.6)
nome <- c(RPF = "Tesouro (RPF 2026/1)", A = "Conta da nota (A)",
          B = "Modelo novo, multiplicador 2,4 (B)", G = "Modelo novo, pleno emprego (G)")
num <- function(x, d = 1) paste0(if (round(x, d) < 0) "−" else "", formatC(abs(x), format = "f", digits = d, decimal.mark = ","))

panel <- function(var, ylab, title, f = identity, dev = FALSE, cap = 0.04, cns = c("A", "B", "G")) {
  sub <- function(cn) { s <- p[p$cenario == cn & (if (cn == "RPF") TRUE else p$teto == cap), ]; s[order(s$ano), ] }
  r <- sub("RPF"); ys <- lapply(cns, function(cn) { s <- sub(cn); f(s[[var]]) })
  names(ys) <- cns
  yr <- range(c(unlist(ys), if (!dev) f(r[[var]]) else 0), na.rm = TRUE); yr <- yr + c(-1, 1) * 0.06 * diff(yr)
  plot(NA, xlim = c(2026, 2036.2), ylim = yr, axes = FALSE, xlab = "", ylab = "")
  abline(h = pretty(yr), col = rule, lwd = 0.8)
  rect(2030.5, yr[1] - 1, 2036.5, yr[2] + 1, col = grDevices::adjustcolor("#f5f4ef", 0.9), border = NA)
  abline(h = pretty(yr), col = rule, lwd = 0.8)
  text(2033.5, yr[2], "depois do horizonte da nota", cex = 0.62, col = ink2, adj = c(0.5, 1))
  if (dev) abline(h = 0, col = gray, lwd = 1.4, lty = 2) else lines(r$ano, f(r[[var]]), col = gray, lwd = 1.6, lty = 2)
  for (cn in cns) { s <- sub(cn); lines(s$ano, ys[[cn]], col = col[[cn]], lwd = lwd[[cn]], lty = lty[[cn]])
    points(2036, tail(ys[[cn]], 1), pch = 21, bg = col[[cn]], col = "white", cex = 1.1) }
  axis(1, at = seq(2026, 2036, 2), col = NA, col.ticks = rule, col.axis = ink2, cex.axis = 0.8)
  # casas decimais pelo passo entre as marcas (passo de 0,5 pede uma casa, mesmo com faixa larga)
  axis(2, at = pretty(yr), labels = sapply(pretty(yr), num, d = if (all(abs(pretty(yr) - round(pretty(yr))) < 1e-9)) 0 else 1),
       las = 1, col = NA, col.ticks = NA, col.axis = ink2, cex.axis = 0.8)
  mtext(title, side = 3, adj = 0, line = 0.6, cex = 0.78, font = 2, col = ink)
  mtext(ylab, side = 3, adj = 0, line = -0.35, cex = 0.62, col = ink2)
}

png("nota/figures/fig_trajetorias.png", width = 2400, height = 1750, res = 300)
layout(matrix(c(1, 2, 3, 4, 5, 5), 3, byrow = TRUE), heights = c(1, 1, 0.22))
par(mar = c(2.2, 3, 2.6, 0.8), family = "sans")
panel("b", "% do PIB", "A. Dívida bruta do governo geral", f = function(v) 100 * v)
panel("g", "% ao ano", "B. Crescimento real do PIB", f = function(v) 100 * v)
panel("i", "p.p. acima do RPF", "C. Selic (média do ano)", dev = TRUE)
panel("pi", "p.p. acima do RPF", "D. IPCA", dev = TRUE)
par(mar = c(0, 0, 0, 0)); plot.new()
legend("center", horiz = TRUE, bty = "n", cex = 0.78, text.col = ink, seg.len = 2.6, x.intersp = 0.6,
       legend = nome[c("RPF", "A", "B", "G")], col = c(gray, col), lty = c(2, lty), lwd = c(1.6, lwd))
dev.off()

# ---- nota curta: só a conta da nota e o modelo novo com pleno emprego, dívida e crescimento
nome2 <- c(RPF = "Regra atual (projeção do Tesouro)", A = "Conta da nota", G = "Modelo novo, pleno emprego")
png("nota/figures/fig_divida.png", width = 2400, height = 1020, res = 300)
layout(matrix(c(1, 2, 3, 3), 2, byrow = TRUE), heights = c(1, 0.14))
par(mar = c(2.2, 3, 2.6, 0.8), family = "sans")
panel("b", "% do PIB", "A. Dívida bruta do governo geral", f = function(v) 100 * v, cns = c("A", "G"))
panel("g", "% ao ano", "B. Crescimento real do PIB", f = function(v) 100 * v, cns = c("A", "G"))
par(mar = c(0, 0, 0, 0)); plot.new()
legend("center", horiz = TRUE, bty = "n", cex = 0.78, text.col = ink, seg.len = 2.6, x.intersp = 0.6,
       text.width = NA,   # cada item com a largura do próprio rótulo (sem isso, todos ganham a do mais longo)
       legend = nome2, col = c(gray, col[c("A", "G")]), lty = c(2, lty[c("A", "G")]), lwd = c(1.6, lwd[c("A", "G")]))
dev.off()

# ---- nota curta: a nota publicada contra o modelo novo com os parâmetros dela (Cenário 2, teto de 4%), 2026-2030
colN <- "#00b894"   # terceira cor da paleta validada (a do cenário B, fora das figuras da nota curta)
nt <- read.csv("outputs/aninhamento_trajetorias.csv"); nt <- nt[nt$cen == "C2", ]
pb <- read.csv("outputs/replica_trajetorias.csv"); pb <- pb[pb$cen == "C2" & pb$ano < 2030, ]   # 2027-2029: lidos dos gráficos da nota
rc <- read.csv("outputs/replica_conferencia.csv"); rc <- rc[rc$cen == "C2", ]                    # 2030: tabelas da nota
pub <- data.frame(ano = c(pb$ano, 2030), divida = c(pb$divida, rc$divida_nota), cresc = c(pb$cresc, rc$cresc_nota))
panel_n <- function(var, ylab, title) {
  m <- nt[!is.na(nt[[var]]), ]
  yr <- range(c(m[[var]], pub[[var]])); yr <- yr + c(-1, 1) * 0.08 * diff(yr)
  plot(NA, xlim = c(2025.8, 2030.2), ylim = yr, axes = FALSE, xlab = "", ylab = "")
  abline(h = pretty(yr), col = rule, lwd = 0.8)
  lines(m$ano, m[[var]], col = colN, lwd = 2.4)
  points(pub$ano, pub[[var]], pch = 21, bg = "white", col = ink, cex = 1.35, lwd = 1.3)
  axis(1, at = 2026:2030, col = NA, col.ticks = rule, col.axis = ink2, cex.axis = 0.8)
  stp <- diff(pretty(yr))[1]   # casas decimais pelo passo: 1 -> 0, 0,5 -> 1, 0,05 -> 2
  axis(2, at = pretty(yr), labels = sapply(pretty(yr), num, d = max(0, -floor(log10(stp) + 1e-9))),
       las = 1, col = NA, col.ticks = NA, col.axis = ink2, cex.axis = 0.8)
  mtext(title, side = 3, adj = 0, line = 0.6, cex = 0.78, font = 2, col = ink)
  mtext(ylab, side = 3, adj = 0, line = -0.35, cex = 0.62, col = ink2)
}
png("nota/figures/fig_aninhamento.png", width = 2400, height = 900, res = 300)
layout(matrix(c(1, 2, 3, 3), 2, byrow = TRUE), heights = c(1, 0.16))
par(mar = c(2.2, 3, 2.6, 0.8), family = "sans")
panel_n("divida", "% do PIB", "A. Dívida bruta do governo geral")
panel_n("cresc", "% ao ano", "B. Crescimento real do PIB")
par(mar = c(0, 0, 0, 0)); plot.new()
legend("center", horiz = TRUE, bty = "n", cex = 0.78, text.col = ink, seg.len = 2.6, x.intersp = 0.6, text.width = NA,
       legend = c("Modelo novo com os parâmetros da nota", "Publicado na nota"), col = c(colN, ink),
       lty = c(1, NA), lwd = c(2.4, NA), pch = c(NA, 21), pt.bg = c(NA, "white"), pt.cex = 1.35, pt.lwd = 1.3)
dev.off()

# ---- figura 2: dívida contra multiplicador
km <- sort(unique(gr$kmult[gr$modelo == "novo"]))
seqc <- c("#9cc3ef", "#5c9ee6", "#257de0", "#164f8f")   # rampa sequencial de um só tom (inclinação da Phillips)
klab <- c(sprintf("Phillips de 2016–2026 (inclinação %s)", num(cv[["kappa_user"]], 3)),
          sprintf("Metade da inclinação do BCB (%s)", num(0.5 * cv[["kappa_bcb"]], 2)),
          sprintf("Inclinação do BCB (%s)", num(cv[["kappa_bcb"]], 2)), sprintf("1,5 vez a inclinação do BCB (%s)", num(1.5 * cv[["kappa_bcb"]], 2)))
png("nota/figures/fig_multiplicador.png", width = 2400, height = 1150, res = 300)
layout(matrix(c(1, 2, 3, 3), 2, byrow = TRUE), heights = c(1, 0.34))
par(mar = c(3.2, 3.2, 2.6, 0.8), family = "sans")
for (ano in c(2030, 2036)) {
  v <- paste0("d_divida_", ano); g4 <- gr[gr$teto == 0.04, ]
  yr <- range(g4[[v]]); plot(NA, xlim = c(0, 3), ylim = yr, axes = FALSE, xlab = "", ylab = "")
  abline(h = pretty(yr), col = rule, lwd = 0.8); abline(h = 0, col = gray, lwd = 1.4, lty = 2)
  abline(v = c(0.6, 2.4), col = rule, lwd = 1.2, lty = 3)
  text(c(0.6, 2.4), yr[1], c("pleno emprego (0,6)", "nota (2,4)"), cex = 0.62, col = ink2, pos = 4, offset = 0.2)
  nn <- g4[g4$modelo == "nota", ]; lines(nn$mu, nn[[v]], col = col[["A"]], lwd = 2)
  for (k in seq_along(km)) { s <- g4[g4$modelo == "novo" & abs(g4$kmult - km[k]) < 1e-9, ]; lines(s$mu, s[[v]], col = seqc[k], lwd = 2) }
  axis(1, at = seq(0, 3, 0.5), labels = sapply(seq(0, 3, 0.5), num, d = 1), col = NA, col.ticks = rule, col.axis = ink2, cex.axis = 0.8)
  axis(2, at = pretty(yr), labels = sapply(pretty(yr), num, d = 0), las = 1, col = NA, col.axis = ink2, cex.axis = 0.8)
  mtext("multiplicador de demanda", side = 1, line = 2, cex = 0.66, col = ink2)
  mtext(sprintf("%s. Dívida em %d", if (ano == 2030) "A" else "B", ano), side = 3, adj = 0, line = 0.6, cex = 0.78, font = 2, col = ink)
  mtext("p.p. do PIB acima do RPF", side = 3, adj = 0, line = -0.35, cex = 0.62, col = ink2)
}
par(mar = c(0, 0, 0, 0)); plot.new()
legend("center", ncol = 2, bty = "n", cex = 0.74, text.col = ink, seg.len = 2.2, x.intersp = 0.6,
       legend = c("Conta da nota (juros e inflação fixos)", klab), col = c(col[["A"]], seqc), lwd = 2)
dev.off()
cat("figuras gravadas\n")
