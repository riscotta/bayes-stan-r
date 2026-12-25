# Bayes, R e Stan — estudos aplicados

[![R CI](https://github.com/riscotta/bayes-stan-r/actions/workflows/ci.yml/badge.svg)](https://github.com/riscotta/bayes-stan-r/actions/workflows/ci.yml)
[![Licença MIT](https://img.shields.io/badge/c%C3%B3digo-MIT-blue)](LICENSE)

Portfólio de Ricardo Scotta sobre inferência e modelagem estatística em **R e Stan**. Cada estudo documenta sua pergunta, o modelo, as verificações e o que se pode concluir com a evidência disponível.

**[Catálogo dos 34 estudos](scripts/STUDY_CATALOG_T08_2.md)** · [Índice de scripts e comandos](scripts/README.md) · [Relatórios e evidências](reports/README.md)

O catálogo atual reúne 22 estudos aplicados e 12 laboratórios de modelos (33 unidades no corte histórico e um estudo posterior), com a [classificação por pasta](scripts/STUDY_TAXONOMY_T02_1.md) e os identificadores históricos.

**Registro posterior (22/12/2026):** [pi-bayesian — dígitos de π](scripts/pi-bayesian/README.md). O catálogo histórico de 33 unidades é preservado; cobertura atual 34 (12 laboratórios, 22 aplicados). No corte de 25/12/2026, E00–E09 encerradas nos escopos científicos e E10 consolidação final, com [parecer QA](reports/pi-bayesian/QA-E10-20261225.md) e [CI 51859663731](https://github.com/riscotta/bayes-stan-r/actions/runs/51859663731) (3/3 SUCCESS no SHA `cb6b57fbdeb6da6b47b3dedbe6b7417a5f70458f`); [relatório científico](reports/pi-bayesian/relatorio_cientifico.md), execução E07 e auditoria N2 E08 documentadas. Sem homologação editorial independente, reprodução integral, merge ou publicação final.

## Cinco estudos para começar

- [Baseball — modelo hierárquico](scripts/hierarchical/README.md). Como estimar o desempenho de jogadores com poucas observações? O laboratório ilustra o compartilhamento parcial de informação entre liga, posição e jogador.
- [Mortalidade de 0–74 anos em São Paulo](scripts/mortalidade_sp_0_74/README.md). Como a composição da população afeta a comparação da mortalidade ao longo do tempo? O estudo compara taxas brutas e padronizadas por idade e sexo.
- [Raça declarada e escore F5 em cães](scripts/caes_raca_f5/README.md). Quanto a raça declarada acrescenta à previsão do escore F5? O estudo compara modelos em partições internas da mesma coorte.
- [IOM Missing Migrants Project](scripts/missing_migrants/README.md). Como variam os registros de mortes e desaparecimentos por rota e mês? O estudo usa um modelo hierárquico de contagem binomial negativa.
- [PNAD Contínua — Estudo I](scripts/pnadc_estudo_i/README.md). Uma queda na desocupação vem acompanhada de melhora nas demais dimensões do mercado de trabalho? O estudo compara indicadores agregados em duas janelas.

Os [exemplos interpretados](scripts/STUDY_EXAMPLES_T08_5.md) e os [relatórios](reports/README.md) dão acesso aos resultados históricos e às suas ressalvas.

## Como executar

Clone o repositório e execute os comandos a partir da raiz, sem chamar `setwd()`. Cada pasta em `scripts/` documenta o comando, os insumos e o modo de execução do estudo.

```bash
git clone https://github.com/riscotta/bayes-stan-r.git
cd bayes-stan-r
Rscript -e "if (!requireNamespace('renv', quietly = TRUE)) install.packages('renv'); renv::restore(prompt = FALSE)"
```

Verifique as condições de uso dos insumos antes de executar um estudo. O exemplo de toque terapêutico requer o insumo indicado no índice de scripts.

O [ambiente de referência](config/environment.yml) usa R 4.5.1, `cmdstanr` 0.9.0, `rstan` 2.32.7 e CmdStan 2.40.0. O `renv.lock` registra os pacotes R. Para estudos que usam `cmdstanr`, instale o CmdStan separadamente.

```bash
Rscript scripts/_setup/install_cmdstan.R
```

A [documentação de instalação](scripts/_setup/README.md) descreve a alternativa ao `renv` com `Rscript scripts/_setup/install_deps.R`. Com os requisitos do estudo atendidos, o comando do laboratório e o da suíte de testes são independentes.

```bash
# Executar o laboratório com o insumo autorizado
Rscript scripts/therapeutic_touch/therapeutic_touch.R

# Executar a suíte do repositório
Rscript tests/run_tests.R
```

As saídas regeneráveis ficam em `outputs/<estudo>/<tipo>/`.

## O que é reproduzível

A auditoria de agregados (N2) confere resultados congelados dentro de um recorte. Alguns estudos oferecem `--run_stan=1` para nova amostragem, com requisitos próprios de dados e ambiente. Reprodução desde a fonte e reexecução inferencial exigem evidência específica (N3/N4). A [matriz T06.2](reports/t06_2/README.md) e o [guia de execução](reports/t06_3/README.md) registram o alcance de cada verificação. O [piloto T06.6 de Cães F5](reports/t06_6/README.md) registra 30/30 cotejos de agregados naquele recorte.

A [CI](.github/workflows/ci.yml) verifica sintaxe, contratos, auditorias delimitadas e a suíte `testthat`. Validade científica, diagnósticos como `R-hat` e capacidade de generalização dependem da evidência de cada estudo. Veja a [cobertura dos testes](tests/README.md) e o [controle mestre](reports/encerramento_global/CONTROLE_MESTRE_SUCESSOR_2026-11-27.md).

## Dados, licença e citação

O código e a documentação autoral usam [MIT](LICENSE). A reutilização de dados de terceiros depende dos termos da fonte e da cópia utilizada. Consulte a [proveniência](data/DATA_PROVENANCE.md) e a [decisão documental da issue #14](data/DATA_PROVENANCE_DECISIONS.md). Direitos e privacidade seguem como condições para nova divulgação dos materiais afetados.

Para citar o repositório e o estudo utilizado, veja [CITATION.cff](CITATION.cff). Para propor mudanças, consulte o [guia de contribuição](CONTRIBUTING.md) e o [histórico](CHANGELOG.md).
