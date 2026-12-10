# Investimento público, juros e dívida

Código e dados da nota *Investimento público, juros e dívida: a conta da NPE 93 com juros, inflação e pleno emprego* (dezembro de 2026).

A Nota de Política Econômica nº 93 do Made/USP (Brenck, Klein e Stumm, 2026) conclui que uma regra fiscal mais folgada, com todo o espaço extra em investimento, deixa a dívida bruta de 2030 abaixo da projetada pelo Tesouro. Aqui, reproduzo essa conta e a coloco num modelo anual, de 2027 a 2036, em que a inflação, a Selic, o prêmio de risco e o capital público reagem ao gasto. Com os parâmetros da NPE 93, o modelo devolve a conta dela.

## A nota

`nota/main.pdf` é a nota, com as equações do modelo, os resultados e as referências.

## O que tem aqui

- `R/`: o código. A conta da NPE 93 está em `R/npe_model.R`, e o modelo novo, em `R/novo_model.R`. Os scripts numerados rodam as etapas, na ordem.
- `data/`: os dados de entrada, com a fonte de cada um (ver abaixo).
- `outputs/`: os resultados de cada etapa, para quem quiser conferir sem rodar o código.

## Reprodução

Requisitos: R (rodei com a versão 4.5.2) e o pacote `openxlsx`.

Na pasta raiz do repositório:

```
Rscript R/01_dados_rpf.R     # lê o anexo do RPF 2026/1 e grava outputs/base_rpf_2026_1.csv
Rscript R/02_replica_npe.R   # reproduz as Tabelas 1 a 3 da NPE 93 (outputs/replica_*)
Rscript R/03_calibra.R       # calibra a inflação e a Selic (outputs/calibracao_*.csv)
Rscript R/04_cenarios.R      # aninhamento, cenários, grade do multiplicador, sensibilidade e decomposição (outputs/)
Rscript R/05_figuras.R       # figuras da nota (nota/figures/)
Rscript R/06_tabelas.R       # tabela e números citados na nota (nota/tabelas/, nota/numeros.tex)
```

Os scripts 04 a 06 conferem as próprias contas e param se alguma não fechar: por exemplo, se o modelo novo com os parâmetros da NPE 93 deixar de devolver a conta dela, ou se os passos da decomposição não somarem a diferença entre os dois cenários.

Onde está cada resultado da nota:

| Na nota | Resultado | Script |
|---|---|---|
| Tabela 1 (dívida contra a projeção do Tesouro) | `outputs/cenarios_2030.csv` | 04, tabela pelo 06 |
| Figura 2 (a conta da NPE 93 dentro do modelo novo) | `outputs/aninhamento_trajetorias.csv`, `outputs/replica_*.csv` | 02 e 04, figura pelo 05 |
| Figura 3 (dívida e crescimento até 2036) | `outputs/cenarios_trajetorias.csv` | 04, figura pelo 05 |
| Figura 4 (peso de cada hipótese) | `outputs/decomposicao_A_G.csv` | 04, figura pelo 05 |
| Multiplicador que iguala a dívida de 2036 à do Tesouro | `outputs/multiplicador_neutro.csv` | 04 |
| Variantes de sensibilidade | `outputs/sensibilidade_G.csv`, `outputs/sensibilidade_repasse.csv` | 04 |

A Figura 1, o mapa do modelo, foi desenhada direto na nota. O `R/05_figuras.R` também grava duas figuras que não entraram na versão final (`fig_trajetorias.png` e `fig_multiplicador.png`).

## Dados e proveniência

- `data/raw/RPF_2026_1_anexo_estatistico.xlsx`: anexo estatístico do Relatório de Projeções Fiscais do 1º semestre de 2026 (Tesouro Nacional), cenário de referência, sem alteração. Relatório: https://www.tesourotransparente.gov.br/publicacoes/relatorio-de-projecoes-fiscais/2026/20. Duas séries da Tabela 12 do relatório (p. 31), que não estão no anexo, foram digitadas em `R/01_dados_rpf.R`: a variação real da receita líquida ajustada aplicada ao limite e o crescimento real do limite.
- Números publicados da NPE 93: digitados em `R/02_replica_npe.R`, das tabelas da nota; os de 2027 a 2029 foram lidos dos gráficos, com precisão de 0,01 a 0,02 ponto. O PDF da NPE 93 não está no repositório; a nota está em https://madeusp.com.br/publicacoes/artigos/alteracoes-nos-parametros-do-regime-fiscal-sustentavel-efeitos-do-aumento-do-investimento-publico-no-crescimento-e-na-divida-publica/.
- `data/composicao_divida.csv`: composição da dívida bruta por indexador (Banco Central, Estatísticas fiscais de novembro de 2026) e vencimentos em 12 meses (Tesouro Nacional, Relatório Mensal da Dívida de outubro de 2026). A fonte está em cada linha.
- `data/parametros_extras.csv`: multiplicador, prêmio de risco e capital público, com a fonte ou a suposição em cada linha.
- `data/coeficientes_mss_2016_2026.csv`: medianas e intervalos de 90% a posteriori de três parâmetros (`pi_y`, `phi_lr`, `rho_sum`) do modelo de Minella e Souza-Sobrinho (2013) que reestimei para 2016–2026 na nota *Quanto um anúncio fiscal move a Selic? Prêmio de risco e câmbio no Brasil, 2016–2026* (Rangel, 2026). São resultados de estimação, não dados brutos, e entram só nas variantes com a curva de Phillips e a regra de juros de 2016–2026.

## Uso de IA

Usei IA (Codex e Claude) na programação, na conferência e na edição. O desenho do modelo, a interpretação e eventuais erros são meus.

## Licença

O código está sob a licença MIT (arquivo `LICENSE`). Os dados vêm de fontes públicas e seguem os termos de cada uma.
