# Lê o Anexo Estatístico do RPF 2026/1 (Tesouro Nacional, Cenário de Referência) e grava a base anual
# usada na réplica da NPE 093 (Made/USP) e no modelo novo.
# Fonte: https://www.tesourotransparente.gov.br/publicacoes/relatorio-de-projecoes-fiscais/2026/20
# Anexo: https://thot-arquivos.tesouro.gov.br/publicacao-anexo/28557 (lido em 09/12/2026)
# A variação real da RLA usada no limite vem da Tabela 12 do PDF (p. 31), que não está no anexo.
# Rode da pasta npe093: Rscript R/01_dados_rpf.R
suppressPackageStartupMessages(library(openxlsx))
f <- "data/raw/RPF_2026_1_anexo_estatistico.xlsx"
t1 <- read.xlsx(f, sheet = "Tabela 1", colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE)
t2 <- read.xlsx(f, sheet = "Tabela 2", colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE)
t3 <- read.xlsx(f, sheet = "Tabela 3", colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE)

pick <- function(tab, label) {
  hdr <- as.integer(unlist(tab[3, -1]))
  r <- which(startsWith(trimws(tab[[1]]), label))
  if (length(r) != 1) stop("linha não encontrada ou ambígua: ", label)
  v <- as.numeric(unlist(tab[r, -1])); names(v) <- hdr; v
}
years <- 2025:2036
sel <- function(v) unname(v[as.character(years)])
d <- data.frame(
  ano = years,
  receita_liq = sel(pick(t1, "3. RECEITA LÍQUIDA")),
  despesa = sel(pick(t1, "4. DESPESA PRIMÁRIA TOTAL")),
  primario = sel(pick(t1, "5. RESULTADO PRIMÁRIO GOVERNO CENTRAL")),
  juros_dbgg = sel(pick(t1, "10. JUROS DA DÍVIDA BRUTA")),
  dbgg = sel(pick(t1, "13. DÍVIDA BRUTA DO GOVERNO GERAL")),
  desp_limite = sel(pick(t1, "Despesas sujeitas ao Limite")),
  limite = sel(pick(t1, "LIMITE DE GASTOS")),
  taxa_impl_dbgg = sel(pick(t1, "Dívida bruta do governo geral (% a.a.)")),
  receita_liq_pib = sel(pick(t2, "3. RECEITA LÍQUIDA")),
  despesa_pib = sel(pick(t2, "4. DESPESA PRIMÁRIA TOTAL")),
  primario_pib = sel(pick(t2, "5. RESULTADO PRIMÁRIO GOVERNO CENTRAL")),
  dbgg_pib = sel(pick(t2, "13. DÍVIDA BRUTA DO GOVERNO GERAL")),
  pib_nom = sel(pick(t3, "PIB (R$ bilhões)")),
  pib_real_cresc = sel(pick(t3, "Crescimento real do PIB")),
  deflator = sel(pick(t3, "Deflator do PIB")),
  ipca = sel(pick(t3, "IPCA acumulado")),
  selic_media = sel(pick(t3, "Taxa Selic média")),
  selic_fim = sel(pick(t3, "Selic - final de período"))
)
# Tabela 12 do PDF (p. 31): variação real da RLA (t-1) aplicada ao limite do ano da coluna
d$rla_real <- c(NA, 6.4, 4.1, 7.6, 5.9, 5.4, 5.3, 4.9, 4.2, 2.6, 1.6, 2.0)
d$limite_real_cresc <- c(NA, 2.5, 2.5, 2.5, 2.5, 2.5, 2.5, 2.5, 2.5, 1.8, 1.1, 1.4)
dir.create("outputs", showWarnings = FALSE)
write.csv(d, "outputs/base_rpf_2026_1.csv", row.names = FALSE)
print(d[d$ano <= 2030, c("ano", "pib_real_cresc", "deflator", "ipca", "primario_pib", "dbgg_pib", "despesa_pib", "taxa_impl_dbgg", "selic_media")], digits = 4)
