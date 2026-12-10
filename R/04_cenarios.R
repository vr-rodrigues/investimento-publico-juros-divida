# Cenários do modelo novo: (A) conferência de que ele reproduz a nota com os parâmetros dela; (B) passos que
# trocam um bloco de cada vez; (C) grade de sensibilidade e multiplicador que deixa a dívida igual à do RPF.
# Resultados em 2030, como nas tabelas da nota, e trajetórias até 2036 (fim do horizonte do RPF 2026/1).
# Rode da pasta npe093: Rscript R/04_cenarios.R
source("R/novo_model.R")
d <- read.csv("outputs/base_rpf_2026_1.csv")
cal <- read.csv("outputs/calibracao_macro.csv"); cv <- setNames(cal$valor, cal$parametro)
comp <- read.csv("data/composicao_divida.csv"); w <- setNames(comp$valor, comp$parametro)
par_extra <- read.csv("data/parametros_extras.csv"); px <- setNames(par_extra$valor, par_extra$parametro)
B30 <- base_npe(d, years = 2026:2030); B36 <- base_npe(d, years = 2026:2036)
mk <- function(...) Reduce(modifyList, list(...))  # listas posteriores sobrescrevem as anteriores
run <- function(spec, cap, B = B36) novo_sim(B, modifyList(par_npe(cap = cap), spec), last = max(B$ano))

# ---- A. aninhamento: com os parâmetros da nota o modelo novo devolve a conta da nota
chk <- do.call(rbind, lapply(list(c(2.4, 0.03), c(2.4, 0.04), c(1.0, 0.04)), function(a) {
  o1 <- npe_sim(B30, m = a[1], cap = a[2], rev = "ipca", rate = "jd")
  o2 <- novo_sim(B30, par_npe(m = a[1], cap = a[2]))
  data.frame(m = a[1], cap = a[2], max_dif = max(abs(c(o1$b - o2$b, o1$p - o2$p, o1$g - o2$g, o1$x - o2$desp)), na.rm = TRUE))
}))
print(chk); stopifnot(all(chk$max_dif < 1e-12))
write.csv(chk, "outputs/aninhamento.csv", row.names = FALSE)
# trajetórias do modelo novo com os parâmetros da nota (Cenários 1 e 2 dela), para a figura que compara com o publicado
nest_path <- do.call(rbind, lapply(list(c(0.03, 1), c(0.04, 2)), function(a) {
  o <- novo_sim(B30, par_npe(m = 2.4, cap = a[1]))
  data.frame(cen = paste0("C", a[2]), ano = o$ano, divida = 100 * o$b, cresc = 100 * o$g) }))
write.csv(nest_path, "outputs/aninhamento_trajetorias.csv", row.names = FALSE)

# ---- B. blocos do modelo novo
macro_bcb <- list(rho_h = cv[["rho_h"]], sigma = cv[["sigma_bcb"]], omega = cv[["omega"]], a_e = cv[["a_e"]],
                  a_pi = cv[["a_pi"]], kappa = cv[["kappa_bcb"]], kappa_q = cv[["kappa_q"]], delta_q = cv[["delta_q"]],
                  rule = TRUE, rho_i = cv[["rho_i_bcb"]], phi = cv[["phi_bcb"]])
user <- list(kappa = cv[["kappa_user"]], rho_i = cv[["rho_i_user"]], phi = cv[["phi_user"]])
divida <- list(w_S = w[["w_S"]], w_P = w[["w_P"]], w_F = w[["w_F"]], w_R = w[["w_R"]], nu_F = w[["nu_F"]], nu_R = w[["nu_R"]],
               erosion = TRUE)
pleno <- list(mu = px[["mu_pleno"]])
premio <- list(rho_s = px[["rho_s"]], psi_b = px[["psi_b"]], psi_d = px[["psi_d"]], chi = px[["chi"]], sigma_s = px[["sigma_s_rel"]] * cv[["sigma_bcb"]])
capital <- list(theta = px[["theta"]], eta = px[["eta"]], delta = px[["delta"]])

specs <- list(
  "A" = list(),
  "B" = mk(macro_bcb, divida),
  "C" = mk(macro_bcb, divida, user),
  "D" = pleno,
  "E" = mk(macro_bcb, divida, pleno),
  "F" = mk(macro_bcb, divida, pleno, premio),
  "G" = mk(macro_bcb, divida, pleno, premio, capital))
rotulo <- c(A = "Nota (réplica): multiplicador 2,4; juros e inflação do RPF",
            B = "Juros e inflação endógenos (BCB), multiplicador 2,4",
            C = "Juros e inflação endógenos (modelo 2016-2026), multiplicador 2,4",
            D = "Pleno emprego: multiplicador menor; juros e inflação do RPF",
            E = "Pleno emprego com juros e inflação endógenos (BCB)",
            F = "E com prêmio de risco",
            G = "F com capital público")
rpf <- novo_sim(B36, modifyList(par_npe(m = 0, cap = 0.025), list(alpha = 0.7)), last = 2036)
rb <- function(ano) rpf$b[rpf$ano == ano]

tab <- do.call(rbind, lapply(c(0.03, 0.04), function(cap) do.call(rbind, lapply(names(specs), function(nm) {
  o <- run(specs[[nm]], cap); o30 <- o[o$ano == 2030, ]; k <- o$ano %in% 2027:2030
  acima <- o$ano[o$ano >= 2027 & o$b > rpf$b[match(o$ano, rpf$ano)] + 1e-9]
  data.frame(cenario = nm, rotulo = rotulo[[nm]], teto = cap,
             divida = 100 * o30$b, cresc = 100 * o30$g, primario = 100 * o30$p, despesa = 100 * o30$desp,
             selic_media = mean(o$i[k]), selic_2030 = o30$i, ipca_2030 = o30$pi, hiato_2030 = o30$x, pib_2030 = o30$y,
             mult = mult_efetivo(o, B36, 2030), mult_2036 = mult_efetivo(o, B36, 2036),
             d_divida_2036 = 100 * (o$b[o$ano == 2036] - rb(2036)), pib_2036 = o$y[o$ano == 2036],
             ipca_2036 = o$pi[o$ano == 2036], selic_2036 = o$i[o$ano == 2036],
             ano_divida_acima = if (length(acima)) min(acima) else NA)
}))))
r30 <- rpf[rpf$ano == 2030, ]
tab$d_divida <- tab$divida - 100 * r30$b; tab$d_cresc <- tab$cresc - 100 * r30$g
tab$d_primario <- tab$primario - 100 * r30$p; tab$d_despesa <- tab$despesa - 100 * r30$desp
write.csv(tab, "outputs/cenarios_2030.csv", row.names = FALSE)
print(tab[, c("cenario", "teto", "divida", "d_divida", "cresc", "primario", "despesa", "selic_media", "ipca_2030",
              "mult", "d_divida_2036", "ano_divida_acima")], digits = 3)

# sensibilidade do cenário G (teto de 4%): uma hipótese trocada por vez
sens_specs <- list(
  "G" = list(),
  "mu03" = list(mu = 0.3), "mu081" = list(mu = 0.81), "mu12" = list(mu = 1.2),
  "eta1" = list(eta = 1), "semcap" = list(theta = 0),
  "psi2" = list(psi_b = 2 * px[["psi_b"]], psi_d = 2 * px[["psi_d"]]),
  "ae1" = list(a_e = 1), "phi4" = list(phi = 4),
  "kmeio" = list(kappa = 0.5 * cv[["kappa_bcb"]]), "kuser" = list(kappa = cv[["kappa_user"]], rho_i = cv[["rho_i_user"]], phi = cv[["phi_user"]]),
  "semero" = list(erosion = FALSE), "pass05" = list(pass_d = 0.5))
sens <- do.call(rbind, lapply(names(sens_specs), function(nm) {
  o <- run(mk(specs[["G"]], sens_specs[[nm]]), 0.04); o30 <- o[o$ano == 2030, ]
  acima <- o$ano[o$ano >= 2027 & o$b > rpf$b[match(o$ano, rpf$ano)] + 1e-9]
  data.frame(variante = nm, d_divida = 100 * (o30$b - rb(2030)), d_divida_2036 = 100 * (o$b[o$ano == 2036] - rb(2036)),
             ipca_2030 = o30$pi, selic_media = mean(o$i[o$ano %in% 2027:2030]), premio_2036 = o$s[o$ano == 2036],
             pib_2036 = o$y[o$ano == 2036], ano_divida_acima = if (length(acima)) min(acima) else NA)
}))
print(sens, digits = 3)
write.csv(sens, "outputs/sensibilidade_G.csv", row.names = FALSE)

# decomposição de D para E (teto de 4%): inflação sem reação do BCB, depois a correção do gasto, depois a regra
dec_specs <- list(
  "D" = pleno,
  "inflacao" = mk(macro_bcb, divida, pleno, list(rule = FALSE, delta_q = 0, erosion = FALSE)),
  "erosao" = mk(macro_bcb, divida, pleno, list(rule = FALSE, delta_q = 0)),
  "E" = specs[["E"]])
dec <- do.call(rbind, lapply(names(dec_specs), function(nm) { o <- run(dec_specs[[nm]], 0.04)
  data.frame(passo = nm, d_divida = 100 * (o$b[o$ano == 2030] - rb(2030)), d_divida_2036 = 100 * (o$b[o$ano == 2036] - rb(2036)),
             ipca_2030 = o$pi[o$ano == 2030], selic_2030 = o$i[o$ano == 2030]) }))
print(dec, digits = 3)
write.csv(dec, "outputs/decomposicao_D_E.csv", row.names = FALSE)

# decomposição de A (conta da nota) para G (modelo completo), teto de 4%: uma hipótese de cada vez, na ordem da Tabela 1
# (multiplicador; inflação com a Selic parada; reação da Selic e do câmbio; prêmio; capital). O bloco da dívida (composição e
# erosão) fica ligado em todos os passos: sem inflação, juros e prêmio, ele não muda nada. Para ver o peso da ordem, as mesmas
# contas em todas as 60 ordens que põem a inflação antes da reação da Selic (a regra só reage à inflação esperada; sem ela, a barra da Selic é zero).
dec_fat <- list(multiplicador = pleno,
                inflacao = macro_bcb[c("rho_h", "sigma", "omega", "a_e", "a_pi", "kappa", "kappa_q")],
                juros = macro_bcb[c("rule", "rho_i", "phi", "delta_q")], premio = premio, capital = capital)
stopifnot(setequal(c(names(dec_fat$inflacao), names(dec_fat$juros)), names(macro_bcb)),
          !length(intersect(names(dec_fat$inflacao), names(dec_fat$juros))))   # partição: cada parâmetro num passo só
nf <- names(dec_fat)
dsub <- unlist(lapply(0:length(nf), function(k) combn(nf, k, simplify = FALSE)), recursive = FALSE)
dkey <- sapply(dsub, function(s) paste(sort(s), collapse = "+"))
dval <- lapply(dsub, function(s) { o <- run(do.call(mk, c(list(divida), dec_fat[s])), 0.04)
  c(100 * (o$b[o$ano == 2030] - rb(2030)), 100 * (o$b[o$ano == 2036] - rb(2036))) })
dv <- function(s) dval[[match(paste(sort(s), collapse = "+"), dkey)]]
passos <- function(ord) { S <- character(); prev <- dv(S); r <- matrix(NA, length(nf), 2, dimnames = list(nf, NULL))
  for (k in ord) { S <- c(S, k); cur <- dv(S); r[k, ] <- cur - prev; prev <- cur }; r }
tg <- function(cn, v) tab[tab$cenario == cn & tab$teto == 0.04, v]
nat <- passos(nf)
# os pontos intermediários da ordem da Tabela 1 são os cenários D, E, F e G
cum <- sweep(apply(nat, 2, cumsum), 2, dv(character()), "+")
stopifnot(abs(dv(character()) - c(tg("A", "d_divida"), tg("A", "d_divida_2036"))) < 1e-9,
          abs(cum["multiplicador", ] - c(tg("D", "d_divida"), tg("D", "d_divida_2036"))) < 1e-9,
          abs(cum["juros", ] - c(tg("E", "d_divida"), tg("E", "d_divida_2036"))) < 1e-9,
          abs(cum["premio", ] - c(tg("F", "d_divida"), tg("F", "d_divida_2036"))) < 1e-9,
          abs(cum["capital", ] - c(tg("G", "d_divida"), tg("G", "d_divida_2036"))) < 1e-9)
perm <- function(x) if (length(x) <= 1) list(x) else do.call(c, lapply(seq_along(x), function(i) lapply(perm(x[-i]), function(p) c(x[i], p))))
ords <- Filter(function(o) which(o == "inflacao") < which(o == "juros"), perm(nf)); stopifnot(length(ords) == 60L)
todas <- lapply(ords, passos)
rng <- function(j, f) sapply(nf, function(k) f(sapply(todas, function(r) r[k, j])))
dag <- data.frame(passo = c("nota", nf, "modelo_novo"),
                  d_2030 = c(tg("A", "d_divida"), nat[, 1], tg("G", "d_divida")),
                  d_2036 = c(tg("A", "d_divida_2036"), nat[, 2], tg("G", "d_divida_2036")),
                  min_2030 = c(NA, rng(1, min), NA), max_2030 = c(NA, rng(1, max), NA),
                  min_2036 = c(NA, rng(2, min), NA), max_2036 = c(NA, rng(2, max), NA))
# o texto diz que, em outra ordem, só o prêmio pode mudar de sinal
fixo <- c(multiplicador = 1, inflacao = -1, juros = 1, capital = -1)
stopifnot(all(sapply(names(fixo), function(k) all(sign(c(rng(1, min)[[k]], rng(1, max)[[k]], rng(2, min)[[k]], rng(2, max)[[k]])) == fixo[[k]]))),
          all(sapply(todas, function(r) all(r["inflacao", ] + r["juros", ] < 0))),   # e que a Selic devolve só parte do que a inflação tira
          rng(1, min)[["premio"]] < 0, rng(1, max)[["premio"]] > 0, rng(2, min)[["premio"]] < 0, rng(2, max)[["premio"]] > 0)  # o prêmio muda de sinal
# "o efeito da inflação e o da Selic crescem com o multiplicador": os mesmos passos, com prêmio e capital iguais, com multiplicador 2,4 e 0,6
for (outros in list(character(), "premio", "capital", c("premio", "capital"))) {
  com <- function(s) dv(c(outros, s))
  infl06 <- com(c("multiplicador", "inflacao")) - com("multiplicador"); infl24 <- com("inflacao") - com(character())
  sel06 <- com(c("multiplicador", "inflacao", "juros")) - com(c("multiplicador", "inflacao")); sel24 <- com(c("inflacao", "juros")) - com("inflacao")
  stopifnot(all(abs(infl24) > abs(infl06)), all(abs(sel24) > abs(sel06)))
}
print(dag, digits = 3)
write.csv(dag, "outputs/decomposicao_A_G.csv", row.names = FALSE)

# repasse do desvio do IPCA ao deflator do PIB (1 no caso central) e erosão sem efeito na demanda (ero_dem = 0), cenários B e G
rep_d <- do.call(rbind, lapply(c("B", "G"), function(nm) do.call(rbind, lapply(list(c(1, 1), c(0.5, 1), c(0, 1), c(1, 0)), function(v) {
  pd <- v[1]; ed <- v[2]; o <- run(mk(specs[[nm]], list(pass_d = pd, ero_dem = ed)), 0.04)
  acima <- o$ano[o$ano >= 2027 & o$b > rpf$b[match(o$ano, rpf$ano)] + 1e-9]
  data.frame(cenario = nm, pass_d = pd, ero_dem = ed, d_divida = 100 * (o$b[o$ano == 2030] - rb(2030)),
             d_divida_2036 = 100 * (o$b[o$ano == 2036] - rb(2036)), ano_divida_acima = if (length(acima)) min(acima) else NA) }))))
print(rep_d, digits = 3)
write.csv(rep_d, "outputs/sensibilidade_repasse.csv", row.names = FALSE)

# conta da nota com o deflator do PIB declarado por ela também na receita e na despesa sujeita ao limite
Bd <- B36; Pd <- cumprod(c(1, 1 + round(d$deflator[d$ano %in% 2026:2036], 1) / 100))
Bd$T_ipca <- Bd$T_defl; Bd$S <- d$desp_limite[d$ano %in% 2025:2036] / Pd
dfl <- do.call(rbind, lapply(c(0.03, 0.04), function(cap) {
  o <- run(list(), cap, B = Bd); acima <- o$ano[o$ano >= 2027 & o$b > rpf$b[match(o$ano, rpf$ano)] + 1e-9]
  data.frame(teto = cap, d_divida = 100 * (o$b[o$ano == 2030] - rb(2030)), d_divida_2036 = 100 * (o$b[o$ano == 2036] - rb(2036)),
             ano_divida_acima = if (length(acima)) min(acima) else NA) }))
print(dfl, digits = 3)
write.csv(dfl, "outputs/replica_deflator_pib.csv", row.names = FALSE)

paths <- do.call(rbind, lapply(c(0.03, 0.04), function(cap) do.call(rbind, lapply(names(specs), function(nm)
  cbind(cenario = nm, teto = cap, run(specs[[nm]], cap))))))
paths <- rbind(paths, cbind(cenario = "RPF", teto = NA, rpf))
write.csv(paths, "outputs/cenarios_trajetorias.csv", row.names = FALSE)

# ---- C. grade: multiplicador de demanda x inclinação da Phillips (regra do BCB, dívida endógena)
kgrid <- c(cv[["kappa_user"]] / cv[["kappa_bcb"]], 0.5, 1, 1.5)
grid <- expand.grid(mu = seq(0, 3, by = 0.1), kmult = kgrid, teto = c(0.03, 0.04))
for (g in seq_len(nrow(grid))) {
  o <- run(mk(macro_bcb, divida, list(mu = grid$mu[g], kappa = grid$kmult[g] * cv[["kappa_bcb"]])), grid$teto[g])
  grid$d_divida_2030[g] <- 100 * (o$b[o$ano == 2030] - rb(2030))
  grid$d_divida_2036[g] <- 100 * (o$b[o$ano == 2036] - rb(2036))
  grid$ipca_2030[g] <- o$pi[o$ano == 2030]; grid$selic_media[g] <- mean(o$i[o$ano %in% 2027:2030])
}
# a mesma grade na conta da nota (juros e inflação do RPF)
gn <- expand.grid(mu = seq(0, 3, by = 0.1), teto = c(0.03, 0.04))
for (g in seq_len(nrow(gn))) {
  o <- run(list(mu = gn$mu[g]), gn$teto[g])
  gn$d_divida_2030[g] <- 100 * (o$b[o$ano == 2030] - rb(2030)); gn$d_divida_2036[g] <- 100 * (o$b[o$ano == 2036] - rb(2036))
}
grid <- rbind(cbind(modelo = "novo", grid), cbind(modelo = "nota", kmult = NA, gn[, c("mu", "teto")],
              gn[, c("d_divida_2030", "d_divida_2036")], ipca_2030 = 0, selic_media = 0)[, c("modelo", names(grid))])
write.csv(grid, "outputs/grade_mu_kappa.csv", row.names = FALSE)

# multiplicador de demanda que deixa a dívida igual à do RPF, por inclinação, teto e ano
neutro <- function(spec_fun, cap, ano) {
  f <- function(mu) { o <- run(spec_fun(mu), cap); o$b[o$ano == ano] - rb(ano) }
  tryCatch(uniroot(f, c(0, 15), tol = 1e-8)$root, error = function(e) NA)
}
ipca_em <- function(spec_fun, cap, mu) { o <- run(spec_fun(mu), cap); c(ipca_2030 = o$pi[o$ano == 2030], ipca_2036 = o$pi[o$ano == 2036]) }
be <- do.call(rbind, lapply(c(0.03, 0.04), function(cap) do.call(rbind, lapply(c(2030, 2036), function(ano) rbind(
  data.frame(modelo = "nota", kappa_mult = NA, teto = cap, ano = ano, mu_neutro = neutro(function(mu) list(mu = mu), cap, ano)),
  do.call(rbind, lapply(kgrid, function(km) data.frame(modelo = "novo", kappa_mult = km, teto = cap, ano = ano,
    mu_neutro = neutro(function(mu) mk(macro_bcb, divida, list(mu = mu, kappa = km * cv[["kappa_bcb"]])), cap, ano)))))))))
be$ipca_2030 <- NA; be$ipca_2036 <- NA
for (k in seq_len(nrow(be))) if (be$modelo[k] == "novo" && !is.na(be$mu_neutro[k])) {
  km <- be$kappa_mult[k]; v <- ipca_em(function(mu) mk(macro_bcb, divida, list(mu = mu, kappa = km * cv[["kappa_bcb"]])), be$teto[k], be$mu_neutro[k])
  be$ipca_2030[k] <- v[["ipca_2030"]]; be$ipca_2036[k] <- v[["ipca_2036"]] } else if (be$modelo[k] == "nota") { be$ipca_2030[k] <- 0; be$ipca_2036[k] <- 0 }
print(be, digits = 3)
write.csv(be, "outputs/multiplicador_neutro.csv", row.names = FALSE)
