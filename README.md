# Investimento público, juros e dívida

Código e dados da nota *Investimento público, juros e dívida: a conta da NPE 93 com juros, inflação e pleno emprego* (dezembro de 2026) e do texto que escrevi sobre ela para a comunidade Econometria Fácil.

A Nota de Política Econômica nº 93 do Made/USP (Brenck, Klein e Stumm, 2026) conclui que uma regra fiscal mais folgada, com todo o espaço extra em investimento, deixa a dívida bruta de 2030 abaixo da projetada pelo Tesouro. Aqui, reproduzo essa conta e a coloco num modelo anual, de 2027 a 2036, em que a inflação, a Selic, o prêmio de risco e o capital público reagem ao gasto. Com os parâmetros da NPE 93, o modelo devolve a conta dela.

## Nota e texto

- `nota/main.pdf`: a nota, com as equações do modelo e a fonte em `nota/main.tex` (compile com XeLaTeX).
- `comunidade/texto_comunidade.md`: o texto para a comunidade, com as figuras da nota em `comunidade/figuras/`.

## Reprodução

Requisitos: R (rodei com a versão 4.5.2) e o pacote `openxlsx`. Para compilar a nota, uma distribuição LaTeX com XeLaTeX e `latexmk`. Opcionais: XeLaTeX com a classe `standalone` e Poppler (`pdftoppm`), para a imagem da Figura 1 usada no texto; pandoc e o pacote `zip`, para as versões HTML e ZIP do texto, que só são geradas se estiverem instalados.

Na pasta raiz do repositório:

```
Rscript R/01_dados_rpf.R     # lê o anexo do RPF 2026/1 e grava outputs/base_rpf_2026_1.csv
Rscript R/02_replica_npe.R   # reproduz as Tabelas 1 a 3 da NPE 93 (outputs/replica_*)
Rscript R/03_calibra.R       # calibra a inflação e a Selic (outputs/calibracao_*.csv)
Rscript R/04_cenarios.R      # aninhamento, cenários, grade do multiplicador, sensibilidade e decomposição da Figura 4 (outputs/)
Rscript R/05_figuras.R       # figuras da nota (nota/figures/)
Rscript R/06_tabelas.R       # tabelas e números da nota (nota/tabelas/, nota/numeros.tex)
Rscript R/07_mapa.R          # opcional: Figura 1 da nota em imagem (comunidade/figuras/)
Rscript R/08_comunidade.R    # texto para a comunidade, com as figuras (comunidade/)
cd nota && latexmk -xelatex main.tex
```

A conta da NPE 93 está em `R/npe_model.R`, e o modelo novo, em `R/novo_model.R`. Os números do texto da nota vêm de `nota/numeros.tex` e da tabela em `nota/tabelas/`, gerados por `R/06_tabelas.R`; os do texto para a comunidade são preenchidos por `R/08_comunidade.R`, que para se algum número faltar ou se uma frase deixar de valer.

## Dados e proveniência

- `data/raw/RPF_2026_1_anexo_estatistico.xlsx`: anexo estatístico do Relatório de Projeções Fiscais do 1º semestre de 2026 (Tesouro Nacional), cenário de referência, sem alteração. Relatório: https://www.tesourotransparente.gov.br/publicacoes/relatorio-de-projecoes-fiscais/2026/20. Duas séries da Tabela 12 do relatório (p. 31), que não estão no anexo, foram digitadas em `R/01_dados_rpf.R`: a variação real da receita líquida ajustada aplicada ao limite e o crescimento real do limite.
- Números publicados da NPE 93: digitados em `R/02_replica_npe.R`, das tabelas da nota; os de 2027 a 2029 foram lidos dos gráficos, com precisão de 0,01 a 0,02 ponto. O PDF da NPE 93 não está no repositório.
- `data/composicao_divida.csv`: composição da dívida bruta por indexador (Banco Central, Estatísticas fiscais de novembro de 2026) e vencimentos em 12 meses (Tesouro Nacional, Relatório Mensal da Dívida de outubro de 2026). A fonte está em cada linha.
- `data/parametros_extras.csv`: multiplicador, prêmio de risco e capital público, com a fonte ou a suposição em cada linha.
- `data/coeficientes_mss_2016_2026.csv`: medianas e intervalos de 90% a posteriori de três parâmetros (`pi_y`, `phi_lr`, `rho_sum`) do modelo de Minella e Souza-Sobrinho (2013) que reestimei para 2016–2026 na nota *Quanto um anúncio fiscal move a Selic? Prêmio de risco e câmbio no Brasil, 2016–2026* (Rangel, 2026). São resultados de estimação, não dados brutos, e entram só nas variantes com a curva de Phillips e a regra de juros de 2016–2026.

A pasta `outputs/` traz os resultados de cada etapa, para quem quiser conferir sem rodar o código.

## Uso de IA

Usei IA (Codex e Claude) na programação, na conferência e na edição. O desenho do modelo, a interpretação e eventuais erros são meus.

## Licença

O código está sob a licença MIT (arquivo `LICENSE`). Os dados vêm de fontes públicas e seguem os termos de cada uma.
