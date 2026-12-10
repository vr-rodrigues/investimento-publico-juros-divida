# Gera as tabelas (LaTeX, estilo Minella e Souza-Sobrinho 2013) e as macros de números usadas no texto da nota
# de análise (nota/numeros.tex). Todo número do texto sai daqui; nada é digitado à mão.
# Rode da pasta npe093: Rscript R/06_tabelas.R
dir.create("nota/tabelas", recursive = TRUE, showWarnings = FALSE)
f <- function(x, d = 2, plus = FALSE) {
  s <- formatC(abs(x), format = "f", digits = d, decimal.mark = ",")
  paste0(if (round(x, d) < 0) "$-$" else if (plus && round(x, d) > 0) "+" else "", s)
}
fp <- function(x, d = 2) f(x, d, plus = TRUE)
rep <- read.csv("outputs/replica_conferencia.csv"); tr <- read.csv("outputs/replica_trajetorias.csv")
tab <- read.csv("outputs/cenarios_2030.csv"); be <- read.csv("outputs/multiplicador_neutro.csv")
cal <- read.csv("outputs/calibracao_macro.csv"); cv <- setNames(cal$valor, cal$parametro)
comp <- read.csv("data/composicao_divida.csv"); w <- setNames(comp$valor, comp$parametro)
px <- read.csv("data/parametros_extras.csv"); px <- setNames(px$valor, px$parametro)
gr <- read.csv("outputs/grade_mu_kappa.csv"); base <- read.csv("outputs/base_rpf_2026_1.csv")
paths <- read.csv("outputs/cenarios_trajetorias.csv")
rpd <- read.csv("outputs/sensibilidade_repasse.csv"); dfl <- read.csv("outputs/replica_deflator_pib.csv")
dag <- read.csv("outputs/decomposicao_A_G.csv")
# frases da nota sobre a Figura 4: o multiplicador sozinho põe mais que a diferença inteira; a Selic devolve só parte da inflação
dk <- function(k) dag$d_2036[dag$passo == k]
stopifnot(dk("multiplicador") > dk("modelo_novo") - dk("nota"), dk("inflacao") < 0, dk("juros") > 0, dk("juros") < -dk("inflacao"),
          abs(sum(dag$d_2036[!dag$passo %in% c("nota", "modelo_novo")]) - (dk("modelo_novo") - dk("nota"))) < 1e-9,
          abs(dk("nota") - tab$d_divida_2036[tab$cenario == "A" & tab$teto == 0.04]) < 1e-9,   # mesma rodada de R/04 que os cenários
          abs(dk("modelo_novo") - tab$d_divida_2036[tab$cenario == "G" & tab$teto == 0.04]) < 1e-9,
          abs(dag$d_2030[dag$passo == "nota"] - tab$d_divida[tab$cenario == "A" & tab$teto == 0.04]) < 1e-9,
          abs(dag$d_2030[dag$passo == "modelo_novo"] - tab$d_divida[tab$cenario == "G" & tab$teto == 0.04]) < 1e-9)
source("R/npe_model.R"); Bn <- base_npe(base)
# receita líquida / PIB efetiva na conta da nota (receita pelo IPCA, PIB pelo deflator), 2030
tau30 <- with(Bn, T_ipca[ano == 2030] / Y[ano == 2030])

# ---- Tabela A1: réplica das Tabelas 1 a 3 da nota
pub_par <- read.table(header = TRUE, text = "
cen cap m eps lambda
RPF NA NA NA NA
C1 3 2.4 1.00 0.7
C2 4 2.4 1.00 0.7
C3 3 1.0 1.00 0.7
C4 3 1.5 1.00 0.7
C5 3 2.0 1.00 0.7
C6 4 1.0 1.00 0.7
C7 4 1.5 1.00 0.7
C8 4 2.0 1.00 0.7
C9 3 2.4 1.25 0.7
C10 4 2.4 1.25 0.7
C11 3 2.4 1.00 0.5
C12 3 2.4 1.00 0.9
C13 4 2.4 1.00 0.5
C14 4 2.4 1.00 0.9")
r <- merge(pub_par, rep, by = "cen", sort = FALSE)
r <- r[match(pub_par$cen, r$cen), ]
lin <- sapply(seq_len(nrow(r)), function(k) { q <- r[k, ]
  nm <- if (q$cen == "RPF") "RPF" else paste("Cenário", sub("C", "", q$cen))
  par <- if (q$cen == "RPF") "\\multicolumn{4}{c}{---}" else
    paste(paste0(q$cap, "\\%"), f(q$m, 1), f(q$eps, 2), f(q$lambda, 1), sep = " & ")
  paste(nm, par, f(q$divida_nota), f(q$divida_replica), f(q$cresc_nota), f(q$cresc_replica),
        f(q$primario_nota), f(q$primario_replica), f(q$despesa_nota), f(q$despesa_replica), sep = " & ") })
tex <- c("\\begin{tabular}{@{}lcccc*{8}{c}@{}}", "\\toprule",
  " & \\multicolumn{4}{c}{Parâmetros} & \\multicolumn{2}{c}{Dívida bruta} & \\multicolumn{2}{c}{Crescimento} & \\multicolumn{2}{c}{Primário} & \\multicolumn{2}{c}{Despesa} \\\\",
  "\\cmidrule(lr){2-5}\\cmidrule(lr){6-7}\\cmidrule(lr){8-9}\\cmidrule(lr){10-11}\\cmidrule(lr){12-13}",
  " & Teto & $m$ & $\\varepsilon$ & $\\lambda$ & Nota & Réplica & Nota & Réplica & Nota & Réplica & Nota & Réplica \\\\", "\\midrule",
  paste0(lin, " \\\\"), "\\bottomrule", "\\end{tabular}")
writeLines(tex, "nota/tabelas/tab_replica.tex")

# ---- Tabela 2: resultados do modelo novo
lab <- c(A = "Conta da nota (multiplicador 2,4)",
         B = "A com juros e inflação endógenos (calibração BCB)",
         C = "A com juros e inflação endógenos (2016--2026)",
         D = sprintf("A com multiplicador %s", f(px[["mu_pleno"]], 1)),
         E = "D com juros e inflação endógenos (calibração BCB)",
         F = "E com prêmio de risco",
         G = "F com capital público")
rows <- function(cap) {
  s <- tab[abs(tab$teto - cap) < 1e-9, ]
  sapply(c("A", "B", "C", "D", "E", "F", "G"), function(cn) { q <- s[s$cenario == cn, ]
    paste(paste0(cn, ". ", lab[[cn]]), fp(q$d_divida), fp(q$d_cresc), fp(q$d_primario), fp(q$selic_media), fp(q$ipca_2030),
          f(q$mult), fp(q$d_divida_2036, 1), if (is.na(q$ano_divida_acima)) "---" else q$ano_divida_acima, sep = " & ") })
}
tex <- c("\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{5.2cm}*{8}{c}@{}}", "\\toprule",
  " & \\multicolumn{3}{c}{Em 2030, diferença para o RPF} & \\multicolumn{2}{c}{Juros e inflação} & \\multicolumn{3}{c}{Efeito ao longo do tempo} \\\\",
  "\\cmidrule(lr){2-4}\\cmidrule(lr){5-6}\\cmidrule(lr){7-9}",
  " & Dívida & Cresc. & Primário & Selic & IPCA & Mult. & Dívida & Dívida \\\\",
  " & (p.p. PIB) & (p.p.) & (p.p. PIB) & 2027--30 & 2030 & efetivo & 2036 & acima \\\\", "\\midrule",
  "\\multicolumn{9}{@{}l}{\\emph{Teto de 4\\% (Cenário 2 da nota)}} \\\\", paste0(rows(0.04), " \\\\"),
  "\\addlinespace", "\\multicolumn{9}{@{}l}{\\emph{Teto de 3\\% (Cenário 1 da nota)}} \\\\", paste0(rows(0.03), " \\\\"),
  "\\bottomrule", "\\end{tabular}")
writeLines(tex, "nota/tabelas/tab_resultados.tex")
# versão da nota curta: só o teto de 4% (o de 3% fica na tabela completa e no texto)
writeLines(c(tex[1:6], paste0(rows(0.04), " \\\\"), "\\bottomrule", "\\end{tabular}"), "nota/tabelas/tab_resultados_4.tex")
# versão de 4 páginas: só a dívida, dois tetos, quatro cenários (A, D, E, G); o ano em que a dívida passa a do RPF
# é o mesmo nos dois tetos (conferido abaixo)
g0 <- function(cn, cap, v) tab[[v]][tab$cenario == cn & abs(tab$teto - cap) < 1e-9]
labc <- c(A = "Conta da nota (multiplicador 2,4)", D = "Multiplicador 0,6",
          E = "Multiplicador 0,6, com juros e inflação endógenos", G = "Mais prêmio de risco e capital público")
rc <- sapply(names(labc), function(cn) {
  a3 <- g0(cn, 0.03, "ano_divida_acima"); a4 <- g0(cn, 0.04, "ano_divida_acima"); stopifnot(identical(a3, a4))
  paste(labc[[cn]], fp(g0(cn, 0.03, "d_divida")), fp(g0(cn, 0.03, "d_divida_2036"), 1),
        fp(g0(cn, 0.04, "d_divida")), fp(g0(cn, 0.04, "d_divida_2036"), 1), a4, sep = " & ") })
writeLines(c("\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{7.6cm}*{5}{c}@{}}", "\\toprule",
  " & \\multicolumn{2}{c}{Teto de 3\\%} & \\multicolumn{2}{c}{Teto de 4\\%} & Passa a do \\\\",
  "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
  " & 2030 & 2036 & 2030 & 2036 & Tesouro em \\\\", "\\midrule", paste0(rc, " \\\\"), "\\bottomrule", "\\end{tabular}"),
  "nota/tabelas/tab_divida.tex")

# ---- Tabela 3: multiplicador que deixa a dívida igual à do RPF
kl <- function(km) if (is.na(km)) "Conta da nota (juros e inflação do RPF)" else if (km < 0.1)
  sprintf("Modelo novo, Phillips de 2016--2026 (%s)", f(cv[["kappa_user"]], 3)) else
  sprintf("Modelo novo, %s (%s)", c("0.5" = "metade da inclinação do BCB", "1" = "inclinação do BCB", "1.5" = "1,5 vez a inclinação do BCB")[[as.character(km)]], f(km * cv[["kappa_bcb"]], 2))
ks <- c(NA, sort(unique(be$kappa_mult[!is.na(be$kappa_mult)])))
selk <- function(km) if (is.na(km)) is.na(be$kappa_mult) else (!is.na(be$kappa_mult) & abs(be$kappa_mult - km) < 1e-9)
lin <- sapply(ks, function(km) {
  g <- function(cap, ano) { v <- be$mu_neutro[selk(km) & be$teto == cap & be$ano == ano]; f(v, 1) }
  # IPCA de cada ano na trajetória com o multiplicador que empata a dívida naquele ano
  ip <- paste(fp(be$ipca_2030[selk(km) & be$teto == 0.04 & be$ano == 2030]), fp(be$ipca_2036[selk(km) & be$teto == 0.04 & be$ano == 2036]), sep = " & ")
  paste(kl(km), g(0.03, 2030), g(0.03, 2036), g(0.04, 2030), g(0.04, 2036), ip, sep = " & ") })
tex <- c("\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{6.3cm}cccccc@{}}", "\\toprule",
  " & \\multicolumn{2}{c}{Teto de 3\\%} & \\multicolumn{4}{c}{Teto de 4\\%} \\\\", "\\cmidrule(lr){2-3}\\cmidrule(lr){4-7}",
  " & \\multicolumn{2}{c}{Multiplicador} & \\multicolumn{2}{c}{Multiplicador} & \\multicolumn{2}{c}{IPCA, p.p. acima do RPF} \\\\",
  "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}",
  " & 2030 & 2036 & 2030 & 2036 & 2030 & 2036 \\\\", "\\midrule", paste0(lin, " \\\\"), "\\bottomrule", "\\end{tabular}")
writeLines(tex, "nota/tabelas/tab_neutro.tex")

# ---- Tabela A2: calibração
cal_rows <- c(
  sprintf("Multiplicador de demanda, nota & $\\mu$ & 2,4 & Sanches et al.\\ (2024), acumulado em um ano \\\\"),
  sprintf("Multiplicador de demanda, pleno emprego & $\\mu$ & %s & Faixa de 0,2 a 0,8: Ramey e Zubairy (2018); Orair e Siqueira (2018); Abiad et al.\\ (2016) \\\\", f(px[["mu_pleno"]], 1)),
  sprintf("Persistência das condições financeiras & $\\rho_h$ & %s & BCB (2024), $\\beta_1 = 0{,}85$ trimestral, anualizado \\\\", f(cv[["rho_h"]])),
  sprintf("Resposta do hiato ao juro real & $\\sigma$ & %s & Calibrado: Selic 1 p.p. maior por 4 trimestres tira 0,27 p.p. do IPCA (BCB, 2024) \\\\", f(cv[["sigma_bcb"]])),
  sprintf("Inclinação da Phillips, BCB & $\\kappa$ & %s & Calibrado: choque de 1\\%% no hiato soma 0,49 p.p. ao IPCA (BCB, 2024) \\\\", f(cv[["kappa_bcb"]])),
  sprintf("Inclinação da Phillips, 2016--2026 & $\\kappa$ & %s & $\\kappa_{BCB}\\times 0{,}004/0{,}120$ (coeficientes trimestrais do hiato) \\\\", f(cv[["kappa_user"]], 3)),
  sprintf("Inércia da inflação & $a_\\pi$ & %s & Suposição (BCB trimestral: 0,24 livres; 0,38 IPCA) \\\\", f(cv[["a_pi"]])),
  sprintf("Peso da inflação corrente na expectativa & $a_e$ & %s & BCB (2024): $(\\phi_2+\\phi_3)/(1-\\phi_1)$ \\\\", f(cv[["a_e"]])),
  sprintf("Repasse do câmbio & $\\kappa_q$ & %s & BCB (2024): depreciação de 10\\%% soma 0,96 p.p. ao IPCA \\\\", f(cv[["kappa_q"]], 3)),
  sprintf("Câmbio e diferencial de juros & $\\delta_q$ & %s & BCB (2024), paridade descoberta \\\\", f(cv[["delta_q"]])),
  sprintf("Regra do BCB: suavização anual; resposta & $\\rho_i$; $\\phi$ & %s; %s & BCB (2024): $\\theta_1=1{,}48$, $\\theta_2=-0{,}58$, $\\theta_3=2{,}03$ \\\\", f(cv[["rho_i_bcb"]]), f(cv[["phi_bcb"]])),
  sprintf("Regra 2016--2026: suavização anual; resposta & $\\rho_i$; $\\phi$ & %s; %s & Modelo reestimado para 2016--2026 (medianas) \\\\", f(cv[["rho_i_user"]]), f(cv[["phi_user"]])),
  sprintf("DBGG que paga Selic; índice de preços; prefixada & $w_S$; $w_P$; $w_F$ & %s; %s; %s & BCB, estatísticas fiscais, out./2026 \\\\", f(w[["w_S"]]), f(w[["w_P"]]), f(w[["w_F"]])),
  sprintf("Fração rolada por ano: prefixados; atrelados & $\\nu_F$; $\\nu_R$ & %s; %s & Tesouro, RMD out./2026 \\\\", f(w[["nu_F"]]), f(w[["nu_R"]])),
  sprintf("Prêmio: resposta à dívida; ao déficit; persistência & $\\psi_b$; $\\psi_d$; $\\rho_s$ & %s; %s; %s & Baldacci e Kumar (2010): 5 pb por p.p. de dívida e 17 pb por p.p. de déficit; $\\rho_s$ suposição \\\\", f(px[["psi_b"]]), f(px[["psi_d"]]), f(px[["rho_s"]])),
  sprintf("Capital público: produto marginal; eficiência; depreciação & $\\theta$; $\\eta$; $\\delta$ & %s; %s; %s & $\\theta = 0{,}122/0{,}82$: Bom e Ligthart (2014) e FMI (ICSD); $\\eta = 1 - 0{,}27$: FMI (2015); $\\delta$ suposição \\\\", f(px[["theta"]], 3), f(px[["eta"]]), f(px[["delta"]])))
tex <- c("\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{4.8cm}lc>{\\raggedright\\arraybackslash}p{6.3cm}@{}}", "\\toprule", "Parâmetro & Símbolo & Valor & Fonte \\\\", "\\midrule",
         cal_rows, "\\bottomrule", "\\end{tabular}")
writeLines(tex, "nota/tabelas/tab_calibracao.tex")

# ---- Tabela A3: sensibilidade do cenário G (teto de 4%)
sn <- read.csv("outputs/sensibilidade_G.csv")
slab <- c(G = "Cenário G, como na Tabela 1",
  mu03 = "Multiplicador de demanda 0,3", mu081 = "Multiplicador de demanda 0,81", mu12 = "Multiplicador de demanda 1,2",
  eta1 = "Todo o gasto extra vira capital ($\\eta = 1$)", semcap = "Sem efeito do capital público ($\\theta = 0$)",
  psi2 = "Prêmio duas vezes mais sensível", ae1 = "Expectativa acompanha toda a inflação corrente ($a_e = 1$)",
  phi4 = "Banco Central mais duro ($\\phi = 4$)", kmeio = "Phillips com metade da inclinação do BCB",
  kuser = "Phillips e regra de 2016--2026", semero = "Sem a correção do gasto pelo IPCA defasado",
  pass05 = "Metade do desvio do IPCA repassada ao deflator do PIB")
srow <- sapply(seq_len(nrow(sn)), function(k) with(sn[k, ], paste(slab[[variante]], fp(d_divida), fp(d_divida_2036, 1),
  fp(ipca_2030), fp(selic_media), f(100 * premio_2036, 0), fp(pib_2036, 1), if (is.na(ano_divida_acima)) "---" else ano_divida_acima, sep = " & ")))
tex <- c("\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{6.6cm}*{7}{c}@{}}", "\\toprule",
  " & \\multicolumn{2}{c}{Dívida (p.p. PIB)} & IPCA & Selic & Prêmio & PIB & Dívida \\\\", "\\cmidrule(lr){2-3}",
  " & 2030 & 2036 & 2030 & 2027--30 & 2036 (pb) & 2036 (\\%) & acima \\\\", "\\midrule",
  paste0(srow[1], " \\\\"), "\\addlinespace", paste0(srow[-1], " \\\\"), "\\bottomrule", "\\end{tabular}")
writeLines(tex, "nota/tabelas/tab_sensibilidade.tex")

# ---- macros de números para o texto
dc <- read.csv("outputs/decomposicao_D_E.csv")
g <- function(cn, cap, v) tab[[v]][tab$cenario == cn & abs(tab$teto - cap) < 1e-9]
pa <- function(cn, cap, ano, v) paths[[v]][paths$cenario == cn & abs(paths$teto - cap) < 1e-9 & paths$ano == ano]
rpf <- function(ano, v) paths[[v]][paths$cenario == "RPF" & paths$ano == ano]
mx <- max(abs(unlist(rep[, grep("_dif$", names(rep))])))
mac <- list(
  RepMax = f(mx, 3), RepNfora = sum(abs(unlist(rep[, grep("_dif$", names(rep))])) > 0.005 + 1e-9), RepCells = 4 * nrow(rep),
  NotaDiv36Q = fp(g("A", 0.04, "d_divida_2036"), 1), NotaDiv36T = fp(g("A", 0.03, "d_divida_2036"), 1),
  NotaAcimaQ = g("A", 0.04, "ano_divida_acima"), NotaAcimaT = g("A", 0.03, "ano_divida_acima"),
  NotaPIB30Q = f(g("A", 0.04, "pib_2030"), 1), NotaPIB36Q = f(g("A", 0.04, "pib_2036"), 1),
  NotaE30Q = f(pa("A", 0.04, 2030, "e")), NotaE36Q = f(pa("A", 0.04, 2036, "e")),
  BDivQ = fp(g("B", 0.04, "d_divida")), BIpcaQ = fp(g("B", 0.04, "ipca_2030"), 1), BIpca36Q = fp(g("B", 0.04, "ipca_2036"), 1),
  BSelicQ = fp(g("B", 0.04, "selic_2030"), 1), BHiatoQ = f(g("B", 0.04, "hiato_2030"), 1), BDiv36Q = fp(g("B", 0.04, "d_divida_2036"), 1),
  CDivQ = fp(g("C", 0.04, "d_divida")), CIpcaQ = fp(g("C", 0.04, "ipca_2030")), CSelicQ = fp(g("C", 0.04, "selic_media")),
  DDivQ = fp(g("D", 0.04, "d_divida")), DDiv36Q = fp(g("D", 0.04, "d_divida_2036"), 1), DCrescQ = fp(g("D", 0.04, "d_cresc")),
  EDivQ = fp(g("E", 0.04, "d_divida")), EDiv36Q = fp(g("E", 0.04, "d_divida_2036"), 1), EIpcaQ = fp(g("E", 0.04, "ipca_2030")),
  ESelicQ = fp(g("E", 0.04, "selic_media")), ESelic30Q = fp(g("E", 0.04, "selic_2030")), EMultQ = f(g("E", 0.04, "mult")),
  FDivQ = fp(g("F", 0.04, "d_divida")), FDiv36Q = fp(g("F", 0.04, "d_divida_2036"), 1),
  GDivQ = fp(g("G", 0.04, "d_divida")), GDiv36Q = fp(g("G", 0.04, "d_divida_2036"), 1), GCrescQ = fp(g("G", 0.04, "d_cresc")),
  GMultQ = f(g("G", 0.04, "mult")), GMult36Q = f(g("G", 0.04, "mult_2036")), GPrimQ = fp(g("G", 0.04, "d_primario")),
  GDivT = fp(g("G", 0.03, "d_divida")), GDiv36T = fp(g("G", 0.03, "d_divida_2036"), 1),
  ADivQ = fp(g("A", 0.04, "d_divida")), ADivT = fp(g("A", 0.03, "d_divida")),
  NeutroNota30 = f(be$mu_neutro[be$modelo == "nota" & be$teto == 0.04 & be$ano == 2030], 1),
  NeutroNota36 = f(be$mu_neutro[be$modelo == "nota" & be$teto == 0.04 & be$ano == 2036], 1),
  NeutroBCB36 = f(be$mu_neutro[be$modelo == "novo" & selk(1) & be$teto == 0.04 & be$ano == 2036], 1),
  NeutroBCB30 = f(be$mu_neutro[be$modelo == "novo" & selk(1) & be$teto == 0.04 & be$ano == 2030], 1),
  KappaBCB = f(cv[["kappa_bcb"]]), SigmaBCB = f(cv[["sigma_bcb"]]), KappaUser = f(cv[["kappa_user"]], 3),
  MuPleno = f(px[["mu_pleno"]], 1), WS = f(100 * w[["w_S"]], 0), WP = f(100 * w[["w_P"]], 0), WF = f(100 * w[["w_F"]], 0),
  Autofin = f(1 / (0.7 * 1 * tau30), 1),
  TauRL = f(100 * tau30, 1), TauNom = f(base$receita_liq_pib[base$ano == 2030], 1),
  Rla27 = f(base$rla_real[base$ano == 2027], 1), Rla28 = f(base$rla_real[base$ano == 2028], 1),
  FPremioQ = f(100 * pa("F", 0.04, 2036, "s"), 0), GPremioQ = f(100 * pa("G", 0.04, 2036, "s"), 0),
  GPib36Q = fp(g("G", 0.04, "pib_2036"), 1), EPib36Q = fp(g("E", 0.04, "pib_2036"), 1),
  GPib30Q = fp(g("G", 0.04, "pib_2030"), 1), EPib30Q = fp(g("E", 0.04, "pib_2030"), 1), APib30Q = fp(g("A", 0.04, "pib_2030"), 1),
  BIpca36QQ = fp(g("B", 0.04, "ipca_2036"), 1), CDiv36Q = fp(g("C", 0.04, "d_divida_2036"), 1),
  ESelic36Q = fp(g("E", 0.04, "selic_2036"), 2), EIpca36Q = fp(g("E", 0.04, "ipca_2036"), 2),
  BSelic36Q = fp(g("B", 0.04, "selic_2036"), 1),
  ADiv36Q = fp(g("A", 0.04, "d_divida_2036"), 1), DDivT = fp(g("D", 0.03, "d_divida")), DDiv36T = fp(g("D", 0.03, "d_divida_2036"), 1),
  EDivT = fp(g("E", 0.03, "d_divida")), EDiv36T = fp(g("E", 0.03, "d_divida_2036"), 1),
  ADiv36T = fp(g("A", 0.03, "d_divida_2036"), 1), BDivT = fp(g("B", 0.03, "d_divida")), BDiv36T = fp(g("B", 0.03, "d_divida_2036"), 1),
  SMu081Div36 = fp(sn$d_divida_2036[sn$variante == "mu081"], 1), SMu03Div36 = fp(sn$d_divida_2036[sn$variante == "mu03"], 1),
  SMu12Div36 = fp(sn$d_divida_2036[sn$variante == "mu12"], 1), SMu12Acima = sn$ano_divida_acima[sn$variante == "mu12"],
  SMu12Div = fp(sn$d_divida[sn$variante == "mu12"]),
  SEtaDiv36 = fp(sn$d_divida_2036[sn$variante == "eta1"], 1), SSemcapDiv36 = fp(sn$d_divida_2036[sn$variante == "semcap"], 1),
  SAeDiv36 = fp(sn$d_divida_2036[sn$variante == "ae1"], 1), SPhiDiv36 = fp(sn$d_divida_2036[sn$variante == "phi4"], 1),
  SKuserDiv36 = fp(sn$d_divida_2036[sn$variante == "kuser"], 1), SPsiDiv36 = fp(sn$d_divida_2036[sn$variante == "psi2"], 1),
  SPsiPremio = f(100 * sn$premio_2036[sn$variante == "psi2"], 0), SSemeroDiv36 = fp(sn$d_divida_2036[sn$variante == "semero"], 1),
  Theta = f(px[["theta"]], 2), Eta = f(px[["eta"]], 2),
  NeutroUser30 = f(be$mu_neutro[selk(min(be$kappa_mult, na.rm = TRUE)) & be$teto == 0.04 & be$ano == 2030], 1),
  NeutroUser36 = f(be$mu_neutro[selk(min(be$kappa_mult, na.rm = TRUE)) & be$teto == 0.04 & be$ano == 2036], 1),
  NeutroBCBIpca30 = fp(be$ipca_2030[selk(1) & be$teto == 0.04 & be$ano == 2030], 1),
  NeutroBCBIpca36 = fp(be$ipca_2036[selk(1) & be$teto == 0.04 & be$ano == 2036], 1),
  DecInfl30 = f(dc$d_divida[dc$passo == "D"] - dc$d_divida[dc$passo == "inflacao"]),
  DecEro30 = f(dc$d_divida[dc$passo == "inflacao"] - dc$d_divida[dc$passo == "erosao"]),
  DecRegra30 = f(dc$d_divida[dc$passo == "E"] - dc$d_divida[dc$passo == "erosao"]),
  DecInfl36 = f(dc$d_divida_2036[dc$passo == "D"] - dc$d_divida_2036[dc$passo == "inflacao"], 1),
  DecEro36 = f(dc$d_divida_2036[dc$passo == "inflacao"] - dc$d_divida_2036[dc$passo == "erosao"], 1),
  DecRegra36 = f(dc$d_divida_2036[dc$passo == "E"] - dc$d_divida_2036[dc$passo == "erosao"], 1),
  DecIpca30 = fp(dc$ipca_2030[dc$passo == "inflacao"]),
  Rec1 = f(2.4 * tau30), Prim1 = f(0.7 * 2.4 * tau30),
  Def1 = f(1 - 0.7 * 2.4 * tau30),
  NotaGam27Q = f(100 * pa("A", 0.04, 2027, "gamma")), NotaE27Q = f(pa("A", 0.04, 2027, "e")),
  NotaMinAno = { s <- paths[paths$cenario == "A" & abs(paths$teto - 0.04) < 1e-9 & paths$ano >= 2030, ]; s$ano[which.min(s$b)] },
  NotaB36Q = f(100 * pa("A", 0.04, 2036, "b"), 1), RPFB36 = f(100 * rpf(2036, "b"), 1), RPFB29 = f(100 * rpf(2029, "b"), 1),
  RevGap = f(100 * (Bn$T_ipca / Bn$T_defl - 1)[Bn$ano == 2030], 0),
  AninhaMax = { v <- max(read.csv("outputs/aninhamento.csv")$max_dif); ex <- floor(log10(v)); sprintf("$%d \\times 10^{%d}$", round(v / 10^ex), ex) },
  CapGanho36 = f(sn$d_divida_2036[sn$variante == "semcap"] - sn$d_divida_2036[sn$variante == "G"], 1),
  PremioAdd36 = f(g("F", 0.04, "d_divida_2036") - g("E", 0.04, "d_divida_2036"), 1),
  FPib36Q = fp(g("F", 0.04, "pib_2036"), 1), BAcimaQ = g("B", 0.04, "ano_divida_acima"), BMultQ = f(g("B", 0.04, "mult")),
  BIpca36Q2 = fp(g("B", 0.04, "ipca_2036"), 1),
  BPassDiv36 = fp(rpd$d_divida_2036[rpd$cenario == "B" & rpd$pass_d == 0.5 & rpd$ero_dem == 1], 1),
  BEroDiv36 = fp(rpd$d_divida_2036[rpd$cenario == "B" & rpd$pass_d == 1 & rpd$ero_dem == 0], 1),
  BMaxDiv36 = fp(max(rpd$d_divida_2036[rpd$cenario == "B"]), 1), BMinDiv36 = fp(min(rpd$d_divida_2036[rpd$cenario == "B"]), 1),  # faixa de B em 2036
  GPassDiv36 = fp(rpd$d_divida_2036[rpd$cenario == "G" & rpd$pass_d == 0.5 & rpd$ero_dem == 1], 1),
  DeflDiv30 = fp(dfl$d_divida[dfl$teto == 0.04]), DeflDiv36 = fp(dfl$d_divida_2036[dfl$teto == 0.04], 1),
  DeflAcima = dfl$ano_divida_acima[dfl$teto == 0.04], DeflDiv36T = fp(dfl$d_divida_2036[dfl$teto == 0.03], 1),
  EMult36Q = f(g("E", 0.04, "mult_2036")),
  GIpca36Q = fp(g("G", 0.04, "ipca_2036"), 1), GSelic36Q = fp(g("G", 0.04, "selic_2036"), 1),
  GIpca30Q = fp(g("G", 0.04, "ipca_2030"), 1),
  # Figura 4: da conta da nota ao modelo completo, uma hipótese de cada vez (teto de 4%, 2036)
  DagMult36 = fp(dag$d_2036[dag$passo == "multiplicador"], 1), DagInfl36 = fp(dag$d_2036[dag$passo == "inflacao"], 1),
  DagSelic36 = fp(dag$d_2036[dag$passo == "juros"], 1))
mv <- sapply(mac, as.character)
sg <- grepl("^(\\+|\\$-\\$)", mv)  # versões sem sinal, para o texto corrido (\N<nome>Abs)
stopifnot(!anyDuplicated(c(names(mv), paste0(names(mv)[sg], "Abs"))))  # um nome definido duas vezes faria a última definição valer no LaTeX
# no texto: \N{GDiv36Q}; nomes com dígitos pedem \csname. Número indefinido sai em negrito e gera aviso.
writeLines(c("% Gerado por R/06_tabelas.R. Não edite à mão.",
             "\\providecommand{\\N}[1]{\\ifcsname num-#1\\endcsname\\csname num-#1\\endcsname\\else\\textbf{??#1??}\\PackageWarning{numeros}{Numero indefinido: #1}\\fi}",
             sprintf("\\expandafter\\def\\csname num-%s\\endcsname{%s}", names(mv), mv),
             sprintf("\\expandafter\\def\\csname num-%sAbs\\endcsname{%s}", names(mv)[sg], sub("^(\\+|\\$-\\$)", "", mv[sg]))), "nota/numeros.tex")
cat("tabelas e macros gravadas;", length(mac), "macros\n")
