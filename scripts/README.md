# Scripts

Aqui ficam os scripts “executáveis” do repositório.

**Regra geral:** rode a partir do **root** do repo (sem `setwd()`):

```bash
Rscript scripts/<pasta>/<script>.R
```

## Setup (uma vez por máquina)

- Instalar dependências R:

```bash
Rscript scripts/_setup/install_deps.R
```

- Se você pretende rodar o exemplo **INHALER** usando `brms::inhaler`, ou usar testes/relatórios, prefira:

```bash
Rscript scripts/_setup/install_deps.R --all
```

- Instalar CmdStan (necessário para `cmdstanr`):

```bash
Rscript scripts/_setup/install_cmdstan.R
```

## Classificação editorial (T02.1)

O [inventário por pasta](STUDY_TAXONOMY_T02_1.md) classifica os 33 tópicos do corte histórico como **Laboratório de modelos** (12) ou **Estudo aplicado** (21), preservando os identificadores históricos. A cobertura atual é de 34 estudos (22 aplicados, 12 laboratórios), incluindo pi-bayesian. A pasta `_setup/` é infraestrutura (N/A). **O QA editorial da T02.1 foi aprovado em 03/11/2026 (PR #23), mas a classificação não atesta validade científica, privacidade, permissão de redistribuição, execução de MCMC ou completude E00–E10.**

## Contrato mínimo de metadados (T02.2)

O [modelo preenchível de oito campos](STUDY_METADATA_CONTRACT_T02_2.md) define pergunta, objeto, dados, método, estado, resultados, limites e responsável, com marcadores para informações ainda não verificadas. O contrato documental teve QA técnico no ciclo T02.2; **não** significa preenchimento ou validação retrospectiva das 33 pastas. A incorporação normativa e o piloto estão documentados na seção T02.7 deste índice.

## Catálogo documental dos estudos (T08.2)

O [catálogo de 34 estudos (33 unidades históricas e pi-bayesian)](STUDY_CATALOG_T08_2.md) reúne metadados de navegação, fontes, cortes temporais, estados de evidência independentes e condições de acesso. A reconstrução editorial foi revisada e integrada no [PR #69](https://github.com/riscotta/bayes-stan-r/pull/69); **não** atesta reexecução, validade científica ou direitos de redistribuição de terceiros. A [decisão da issue #14](../data/DATA_PROVENANCE_DECISIONS.md) encerrou a frente documental em 26/11/2026, sem homologação geral de licença nem autorização de release integral.

## Sumários e roteiros de leitura (T08.4)

Os [sumários e roteiros E00–E10](STUDY_SUMMARIES_T08_4.md) orientam a leitura de oito estudos aplicados com síntese histórica e evidência versionada.

## Exemplos interpretados (T08.5)

Os [exemplos interpretados](STUDY_EXAMPLES_T08_5.md) mostram como ler resultados históricos no contexto de cada estudo.

## Versões e evidências (T08.6)

O [guia de versões e evidências](STUDY_EVIDENCE_T08_6.md) identifica a origem dos resultados, as execuções verificadas e as rotas de síntese offline dos oito estudos.

## Revisão editorial da Etapa 08 (T08.7)

O [registro da revisão editorial](../reports/t08_7/README.md) documenta a cobertura, os ajustes e os limites do aceite da Etapa 08.

## Modelo de planejamento E00 (T02.3)

O [modelo editável de E00](STUDY_E00_TEMPLATE_T02_3.md) registra hipóteses concorrentes, critérios de escolha e revisão, decisões fecháveis, riscos, dependências, evidências e pendências justificadas. É **um formulário não preenchido**, não uma reconstrução histórica nem QA de estudo. Consulte os [oito metadados mínimos](STUDY_METADATA_CONTRACT_T02_2.md); o piloto e a formalização em `CONTRIBUTING.md` constam da seção T02.7.

## Matriz E06 → E07 (T02.4)

A [matriz editável de rastreabilidade matemática–código](STUDY_E06_E07_MATRIX_T02_4.md) define os campos e critérios para confrontar equações, dados, parâmetros, priors, likelihood, transformações e generated quantities entre E06 e Stan/R em E07. O formulário **não está preenchido para nenhum estudo** e não comprova equivalência ou execução; a aplicação e a revisão independente por estudo continuam exigidas; o piloto editorial T02.7 tem escopo próprio.

## Matriz E08 → E09 (T02.5)

A [matriz editável de rastreabilidade entre evidências E08 e afirmações E09](STUDY_E08_E09_MATRIX_T02_5.md) exige fonte, diagnóstico, sensibilidade, limite de validade, hipótese e localizador por afirmação. É **um contrato vazio**, não auditoria de resultados científicos nem autorização de dados; a aplicação ao piloto e a formalização normativa estão documentadas na seção T02.7.

## Estados por etapa E00–E10 (T02.6)

O [contrato documental de cinco estados por etapa](STUDY_STAGE_STATUS_T02_6.md) define `APROVADO`, `RESSALVA`, `PENDENTE`, `NAO_APLICAVEL` e `INDISPONIVEL_NO_HISTORICO`, com evidência mínima, transições e modelo vazio E00–E10. **Nenhum estudo foi avaliado ou aprovado por esse formulário**; adoção normativa e piloto estão documentados na seção T02.7. Estados locais de matrizes e caixas Exec./QA do Plano não são convertidos automaticamente.

## Aplicação normativa e piloto (T02.7)

O [CONTRIBUTING](../CONTRIBUTING.md) formaliza a aplicação proporcional dos contratos T02.1–T02.6 às novas contribuições, com rastreabilidade, QA por etapa e tratamento honesto do histórico. O [piloto editorial de mortalidade SP 0–74](STUDY_PILOT_T02_7_MORTALIDADE_SP.md) aplica os oito campos e demonstra E00, E06→E07, E08→E09 e onze estados **sem reestimar, homologar dados ou concluir QA científico**. O estado do QA documental T02.7 deve ser conferido no parecer registrado no [PR #29](https://github.com/riscotta/bayes-stan-r/pull/29); isso não substitui o QA científico das etapas E00–E10.

## Documentação científica e estados atuais (Etapa 10)

O [inventário T10.1](../reports/t10_1/README.md) distingue templates, registros históricos e documentos específicos. Consulte a [reconciliação T10.2](../reports/t10_2/README.md), o [índice dos 33 adendos T10.3](../reports/t10_3/README.md) e a [identificação dos modelos T10.4](../reports/t10_4/README.md). As 33 entradas históricas abaixo apontam tanto ao README local preservado quanto ao adendo correspondente. Um adendo não prova reexecução ou QA científico por etapa.

## Exemplos disponíveis

### 1) Therapeutic Touch

- Pasta: `scripts/therapeutic_touch/`
- Documentação: [README do estudo](therapeutic_touch/README.md) · [Adendo científico T10.3](../reports/t10_3/therapeutic_touch.md)
- Entrada: `scripts/therapeutic_touch/therapeutic_touch.R`
- Dados: `data/raw/TherapeuticTouchData.csv`
- Saídas (quando rodado via `Rscript`):
  - `outputs/therapeutic_touch/figures/therapeutic_touch_plots.pdf`
  - `outputs/therapeutic_touch/tables/therapeutic_touch_report.txt`

### 2) Hierárquico (Baseball: 3 níveis)

- Pasta: `scripts/hierarchical/`
- Documentação: [README do estudo](hierarchical/README.md) · [Adendo científico T10.3](../reports/t10_3/hierarchical.md)
- Entrada: `scripts/hierarchical/baseball_batting_by_position_3level_cmdstanr.R`
- Dados: `data/raw/BattingAverage.csv`
- Observação: *console-only* (não grava arquivos por padrão)

### 3) Mortalidade (Poisson hierárquico com offset)

- Pasta: `scripts/mortality/`
- Documentação: [README do estudo](mortality/README.md) · [Adendo científico T10.3](../reports/t10_3/mortality.md)
- Entrada: `scripts/mortality/mortality_poisson_offset_cmdstanr_v2.R`
- Dados: `data/raw/mortality/Dados_Mortalidade.xlsx` *(ou ajuste via `--excel_path=...`)*
- Observação: *console-only* (não grava arquivos por padrão)

### 4) ISUS / SIA — Monte Carlo robusto (cluster bootstrap por CNES)

- Pasta: `scripts/isus_sia/`
- Documentação: [README do estudo](isus_sia/README.md) · [Adendo científico T10.3](../reports/t10_3/isus_sia.md)
- Entrada: `scripts/isus_sia/mc_isus_sia.R`
- Dados: `data/raw/isus_sia/ISUS_SIA_PARS.zip` *(contém `ISUS_SIA_PARS.csv`)*
- Observação: *console-only* (não grava arquivos por design)

### 5) SAheart (regressão logística Bayesiana)

- Pasta: `scripts/saheart/`
- Documentação: [README do estudo](saheart/README.md) · [Adendo científico T10.3](../reports/t10_3/saheart.md)
- Entrada: `scripts/saheart/saheart_logistic_cmdstanr.R`
- Dados (opcional): `data/raw/SAheart.data` *(se não existir, o script tenta baixar automaticamente)*
- Observação: *console-only* (não grava arquivos por padrão)

### 6) Deck — Quantas partidas para chegar em r vitórias?

- Pasta: `scripts/deck_15wins/`
- Documentação: [README do estudo](deck_15wins/README.md) · [Adendo científico T10.3](../reports/t10_3/deck_15wins.md)
- Entrada: `scripts/deck_15wins/deck_15wins_negbin_beta_cmdstanr.R`
- Dados: (simulados no próprio script)
- Observação: *console-only* (não grava arquivos por padrão)

### 7) Hidrômetro — degradação/erro de medição (hierárquico)

- Pasta: `scripts/hidrometro_degradacao/`
- Documentação: [README do estudo](hidrometro_degradacao/README.md) · [Adendo científico T10.3](../reports/t10_3/hidrometro_degradacao.md)
- Entrada: `scripts/hidrometro_degradacao/hidrometro_degradacao_cmdstanr.R`
- Dados: (simulados no próprio script)
- Observação: *console-only* por padrão; opcionalmente salva PDF/TXT em `outputs/` via `--save_plots=1` e `--save_report=1`

### 8) Média vs Ruído (μ) — “o ruído se cancela” com N

- Pasta: `scripts/media_ruido_mu/`
- Documentação: [README do estudo](media_ruido_mu/README.md) · [Adendo científico T10.3](../reports/t10_3/media_ruido_mu.md)
- Entrada: `scripts/media_ruido_mu/media_ruido_mu_cmdstanr.R`
- Dados: (simulados no próprio script)
- Saídas (quando rodado via `Rscript`):
  - `outputs/media_ruido_mu/figures/media_ruido_mu_plots.pdf`
  - `outputs/media_ruido_mu/tables/media_ruido_mu_sim_summary.csv`
  - `outputs/media_ruido_mu/tables/media_ruido_mu_posterior_summary.csv`

### 9) Coortes de Aposentadoria (Brasil) — 30 anos (retornos reais)

- Pasta: `scripts/coortes_aposentadoria/`
- Documentação: [README do estudo](coortes_aposentadoria/README.md) · [Adendo científico T10.3](../reports/t10_3/coortes_aposentadoria.md)
- Entrada: `scripts/coortes_aposentadoria/coortes_aposentadoria_console_only_v2.R`
- Dados: (baixados automaticamente via Yahoo Finance + BCB/SGS)
- Observação: *console-only* (não grava arquivos por design)

### 10) Kidney — survival (lognormal com censura à direita)

- Pasta: `scripts/kidney_survival/`
- Documentação: [README do estudo](kidney_survival/README.md) · [Adendo científico T10.3](../reports/t10_3/kidney_survival.md)
- Entrada: `scripts/kidney_survival/kidney_lognormal_survival_cmdstanr.R`
- Dados: `survival::kidney` (embutido no pacote)
- Observação: *console-only* (não grava arquivos por padrão; usa `tempdir()`)

### 11) INHALER — ordinal crossover (cutpoints via softplus)

- Pasta: `scripts/inhaler_ordinal/`
- Documentação: [README do estudo](inhaler_ordinal/README.md) · [Adendo científico T10.3](../reports/t10_3/inhaler_ordinal.md)
- Entrada: `scripts/inhaler_ordinal/inhaler_ordinal_softplus_cmdstanr.R`
- Dados:
  - `brms::inhaler` (embutido no pacote **brms**) **ou**
  - `data/raw/inhaler.csv` (opcional, via `--data_path=...`)
- Saídas (padrão):
  - `outputs/inhaler_ordinal/figures/inhaler_ordinal_plots.pdf`
  - `outputs/inhaler_ordinal/tables/inhaler_ordinal_report.txt`

### 12) RS Seguro — séries mensais e perfil da vítima

- Pasta: `scripts/rs_seguro/`
- Documentação: [README do estudo](rs_seguro/README.md) · [Adendo científico T10.3](../reports/t10_3/rs_seguro.md)
- Entradas principais:
  - `scripts/rs_seguro/rs_seguro_m1_dual_layer_cmdstanr.R`
  - `scripts/rs_seguro/rs_seguro_m2_macrocrime_conditional_cmdstanr.R`
- Dados:
  - `data/raw/rs_seguro/rs_month_macrocrime.csv`
  - `data/raw/rs_seguro/rs_month_macrocrime_profile_v1_1vict.csv`
  - `data/raw/rs_seguro/rs_month_crime.csv` *(opcional / não versionado no repo atual; exigido apenas se `--analysis_layer=crime` no M1)*
- Saídas (quando rodado via `Rscript`):
  - `outputs/rs_seguro/tables/*.csv`
  - `outputs/rs_seguro/figures/*.pdf`

### 13) DETER mensal por bioma-UF

- Pasta: `scripts/deter_mensal_bioma_uf/`
- Documentação: [README do estudo](deter_mensal_bioma_uf/README.md) · [Adendo científico T10.3](../reports/t10_3/deter_mensal_bioma_uf.md)
- Entrada: `scripts/deter_mensal_bioma_uf/deter_mensal_bioma_uf_cmdstanr.R`
- Dados: `data/raw/deter_mensal_bioma_uf.csv` *(opcional / não versionado no repo atual)*
- Observação: imprime relatório no console; opcionalmente salva PDF/TXT em `outputs/` via `--save_plots=1` e `--save_report=1`

### 14) IPCA / SIDRA 1419 -> Stan

- Pasta: `scripts/ipca_sidra_1419/`
- Documentação: [README do estudo](ipca_sidra_1419/README.md) · [Adendo científico T10.3](../reports/t10_3/ipca_sidra_1419.md)
- Entrada: `scripts/ipca_sidra_1419/ipca_sidra_1419_cmdstanr.R`
- Dados: consulta online ao SIDRA/IBGE *(tabelas 1737 e 7060)*
- Saídas opcionais:
  - `outputs/ipca_sidra_1419/tables/ipca_sidra_1419_report.txt`
  - `outputs/ipca_sidra_1419/tables/*.csv`

### 15) Censo Escolar 2021-2025 -> tempo integral na rede pública

- Pasta: `scripts/censo_escolar_tempo_integral/`
- Documentação: [README do estudo](censo_escolar_tempo_integral/README.md) · [Adendo científico T10.3](../reports/t10_3/censo_escolar_tempo_integral.md)
- Entrada: `scripts/censo_escolar_tempo_integral/censo_escolar_tempo_integral_cmdstanr.R`
- Dados: downloads oficiais do INEP com cache local em `data/raw/censo_escolar/` *(ignorado no git)*
- Saídas opcionais:
  - `outputs/censo_escolar_tempo_integral/tables/censo_escolar_tempo_integral_report.txt`
  - `outputs/censo_escolar_tempo_integral/tables/*.csv`

### 16) SAT — seleção Bayesiana de variáveis

- Pasta: `scripts/sat_model_selection/`
- Documentação: [README do estudo](sat_model_selection/README.md) · [Adendo científico T10.3](../reports/t10_3/sat_model_selection.md)
- Entrada: `scripts/sat_model_selection/sat_stan_model_selection_rstan.R`
- Dados: consulta online ao Rdatasets (`mosaicData::SAT`)
- Observação: *console-only* (não grava arquivos por padrão); usa **rstan** + **bridgesampling**

### 17) FruitFlies — replicação AFT log-normal

- Pasta: `scripts/fruitflies_aft/`
- Documentação: [README do estudo](fruitflies_aft/README.md) · [Adendo científico T10.3](../reports/t10_3/fruitflies_aft.md)
- Entrada: `scripts/fruitflies_aft/fruitflies_aft_lognormal_cmdstanr.R`
- Dados: `Stat2Data::FruitFlies`
- Saídas opcionais:
  - `outputs/fruitflies_aft/figures/fruitflies_aft_plots.pdf`
  - `outputs/fruitflies_aft/tables/fruitflies_aft_report.txt`

### 18) PNAD Contínua — desocupação

- Pasta: `scripts/pnadc_desocupacao/`
- Documentação: [README do estudo](pnadc_desocupacao/README.md) · [Adendo científico T10.3](../reports/t10_3/pnadc_desocupacao.md)
- Entrada: `scripts/pnadc_desocupacao/pnadc_desocupacao_rstan.R`
- Dados:
  - `data/raw/pnadc_desocupacao/pnadc_mensal_taxa_desocupacao_6381.csv`
  - `data/raw/pnadc_desocupacao/pnadc_trimestral_taxa_desocupacao_por_sexo_4093.csv`
  - `data/raw/pnadc_desocupacao/pnadc_mensal_taxa_desocupacao_jan_2026.csv` *(opcional / checagem)*
- Observação: *console-only* (não grava arquivos por padrão); usa **rstan**

### 19) PMS / Serviços em janeiro de 2026

- Pasta: `scripts/pms_servicos/`
- Documentação: [README do estudo](pms_servicos/README.md) · [Adendo científico T10.3](../reports/t10_3/pms_servicos.md)
- Entrada: `scripts/pms_servicos/pms_servicos_rstan.R`
- Dados:
  - `data/raw/pms_servicos/pms_base_analitica_stan.csv`
- Observação: *console-only* (não grava arquivos por padrão); usa **rstan**

### 20) Retratações científicas globais — tempo até retratação

- Pasta: `scripts/retractions_time_to_retraction/`
- Documentação: [README do estudo](retractions_time_to_retraction/README.md) · [Adendo científico T10.3](../reports/t10_3/retractions_time_to_retraction.md)
- Entrada: `scripts/retractions_time_to_retraction/retractions_time_to_retraction_cmdstanr.R`
- Dados: `data/raw/retractions_time_to_retraction/global_scientific_retractions_1927_2026.csv` *(externo / não versionado; ver documentação local)*
- Saídas padrão:
  - `outputs/retractions_time_to_retraction/tables/*.csv`
  - `outputs/retractions_time_to_retraction/tables/retractions_time_to_retraction_report.txt`
  - `outputs/retractions_time_to_retraction/figures/*.png`

### 21) Retratações científicas globais — tendência temporal

- Pasta: `scripts/retractions_trend/`
- Documentação: [README do estudo](retractions_trend/README.md) · [Adendo científico T10.3](../reports/t10_3/retractions_trend.md)
- Entrada: `scripts/retractions_trend/retractions_trend_rstan.R`
- Dados: `data/raw/retractions_time_to_retraction/global_scientific_retractions_1927_2026.csv` *(externo / não versionado; ver documentação local)*
- Observação: *console-only* (não grava arquivos do estudo por padrão); usa **rstan**

### 22) Retratações científicas globais — composição dos motivos

- Pasta: `scripts/retractions_reason_composition/`
- Documentação: [README do estudo](retractions_reason_composition/README.md) · [Adendo científico T10.3](../reports/t10_3/retractions_reason_composition.md)
- Entrada: `scripts/retractions_reason_composition/retractions_reason_composition_rstan.R`
- Dados: `data/raw/retractions_time_to_retraction/global_scientific_retractions_1927_2026.csv` *(externo / não versionado; ver documentação local)*
- Observação: *console-only* (não grava artefatos do estudo por padrão); usa **rstan**

### 23) Consumer Shopping Trends — modelo Beta Bayesiano

- Pasta: `scripts/consumer_shopping_trends_beta/`
- Documentação: [README do estudo](consumer_shopping_trends_beta/README.md) · [Adendo científico T10.3](../reports/t10_3/consumer_shopping_trends_beta.md)
- Entrada: `scripts/consumer_shopping_trends_beta/consumer_shopping_trends_beta_rstan.R`
- Dados: `data/raw/consumer_shopping_trends/Consumer_Shopping_Trends_2026 (6).csv` *(externo / não versionado; ver documentação local)*
- Saídas padrão:
  - `outputs/consumer_shopping_trends_beta/tables/*.csv`
  - `outputs/consumer_shopping_trends_beta/tables/*.txt`
  - `outputs/consumer_shopping_trends_beta/figures/*.png`
  - `outputs/consumer_shopping_trends_beta/models/*.rds`
- Observação: usa **rstan**; o modelo Stan é compilado em memória e não grava arquivo `.stan`

### 24) Importações anuais por país — World Bank + Stan

- Pasta: `scripts/importacoes_world_bank/`
- Documentação: [README do estudo](importacoes_world_bank/README.md) · [Adendo científico T10.3](../reports/t10_3/importacoes_world_bank.md)
- Entrada: `scripts/importacoes_world_bank/Script.R`
- Modelo Stan: `scripts/importacoes_world_bank/modelo_principal_hierarquico_student_t.stan`
- Dados: `data/raw/importacoes_world_bank/world_bank_Import_Usd_enriched.csv`
- Saídas padrão:
  - `outputs/importacoes_world_bank/tables/**/*.csv`
  - `outputs/importacoes_world_bank/figures/**/*.png`
  - `outputs/importacoes_world_bank/cmdstan_csv/*.csv`
- Observação: usa **cmdstanr**; não salva objetos `.rds` por padrão. A auditoria MCMC é feita por CSVs do CmdStan, tabelas de diagnóstico, logs e configurações exportadas.

### 25) Mega-Sena — distribuição das dezenas por fatores nominais e temporais

- Pasta: `scripts/mega_sena_dezenas/`
- Documentação: [README do estudo](mega_sena_dezenas/README.md) · [Adendo científico T10.3](../reports/t10_3/mega_sena_dezenas.md)
- Entrada: `scripts/mega_sena_dezenas/mega_sena_dezenas_cmdstanr.R`
- Modelos Stan:
  - `scripts/mega_sena_dezenas/modelo_loglinear_multinomial_fator.stan`
  - `scripts/mega_sena_dezenas/modelo_multinomial_global.stan`
- Dados e artefatos auditáveis: `data/raw/mega_sena_dezenas/`
- Saídas padrão:
  - `outputs/mega_sena_dezenas/tables/*.csv`
  - `outputs/mega_sena_dezenas/figures/*.png`
  - `outputs/mega_sena_dezenas/logs/*.txt`
- Observação: por padrão o script recompõe a entrega final a partir dos artefatos auditáveis versionados; use `--run_stan=1` para reexecutar a amostragem com **cmdstanr**.

### 26) Exercises Dataset — dificuldade, cobertura e modelagem ordinal

- Pasta: `scripts/exercises_dataset/`
- Documentação: [README do estudo](exercises_dataset/README.md) · [Adendo científico T10.3](../reports/t10_3/exercises_dataset.md)
- Entrada: `scripts/exercises_dataset/exercises_dataset_cmdstanr.R`
- Modelos Stan:
  - `scripts/exercises_dataset/modelo_ordinal_dificuldade_sem_equipamento.stan`
  - `scripts/exercises_dataset/modelo_ordinal_dificuldade_com_equipamento_diagnostico.stan`
  - `scripts/exercises_dataset/modelo_softmax_dificuldade_sensibilidade.stan`
- Dados: `data/raw/exercises_dataset/final_exercise_dataset.csv`
- Saídas padrão:
  - `outputs/exercises_dataset/tables/*.csv`
  - `outputs/exercises_dataset/logs/*.txt` ou `*.log`
  - `outputs/exercises_dataset/data_stan/*.json`
  - `outputs/exercises_dataset/cmdstan_csv/*.csv`, apenas quando `--run_stan=1`
- Observação: por padrão o script prepara a base, recompõe tabelas descritivas e gera os dados Stan sem reamostrar; use `--run_stan=1` para reexecutar a amostragem com **cmdstanr**.

### 27) Sherlock Holmes — frequências de termos/personagens

- Pasta: `scripts/sherlock_holmes_terms/`
- Documentação: [README do estudo](sherlock_holmes_terms/README.md) · [Adendo científico T10.3](../reports/t10_3/sherlock_holmes_terms.md)
- Entrada: `scripts/sherlock_holmes_terms/sherlock_holmes_terms_cmdstanr.R`
- Modelo Stan: `scripts/sherlock_holmes_terms/modelo_operacional_poisson_lognormal_e07.stan`
- Dados e artefatos auditáveis: `data/raw/sherlock_holmes_terms/`
- Saídas padrão:
  - `outputs/sherlock_holmes_terms/tables/*.csv`
  - `outputs/sherlock_holmes_terms/figures/*.png`
  - `outputs/sherlock_holmes_terms/logs/*.csv`
  - `outputs/sherlock_holmes_terms/cmdstan_csv/*.csv`, apenas quando `--run_stan=1`
  - `outputs/sherlock_holmes_terms/models/*.rds`, quando o ajuste Stan é executado
- Observação: por padrão o script recompõe auditorias, tabelas finais e figuras a partir dos artefatos auditáveis versionados; use `--run_stan=1` para reexecutar a amostragem com **cmdstanr**.

### 28) IOM Missing Migrants Project — mortos e desaparecidos por rota-mês

- Pasta: `scripts/missing_migrants/`
- Documentação: [README do estudo](missing_migrants/README.md) · [Adendo científico T10.3](../reports/t10_3/missing_migrants.md)
- Entrada: `scripts/missing_migrants/missing_migrants_cmdstanr.R`
- Modelo Stan: `scripts/missing_migrants/modelo_nb_hierarquico_rota_mes_estavel.stan`
- Dados e artefatos auditáveis: `data/raw/missing_migrants/`
- Saídas padrão:
  - `outputs/missing_migrants/tables/*.csv`
  - `outputs/missing_migrants/figures/*.png`
  - `outputs/missing_migrants/logs/*.log`
  - `outputs/missing_migrants/data_stan/*.csv` e `*.json`
  - `outputs/missing_migrants/cmdstan_csv/*.csv`, apenas quando `--run_stan=1`
- Observação: por padrão o script recria a base mínima, gera dados Stan e recompõe resultados finais a partir dos artefatos auditáveis versionados; use `--run_stan=1` para reexecutar a amostragem com **cmdstanr**.

### 29) Sobrevivência cadastral de estabelecimentos em Porto Alegre

- Pasta: `scripts/sobrevivencia_cadastral_poa/`
- Documentação: [README do estudo](sobrevivencia_cadastral_poa/README.md) · [Adendo científico T10.3](../reports/t10_3/sobrevivencia_cadastral_poa.md)
- Entrada: `scripts/sobrevivencia_cadastral_poa/sobrevivencia_cadastral_poa_cmdstanr.R`
- Modelos Stan:
  - `scripts/sobrevivencia_cadastral_poa/modelo_M0_rw2_centrado_qr.stan`
  - `scripts/sobrevivencia_cadastral_poa/modelo_M1_rw2_centrado_qr.stan`
- Dados agregados e resultados auditáveis: `data/raw/sobrevivencia_cadastral_poa/`
- Saídas padrão:
  - `outputs/sobrevivencia_cadastral_poa/tables/`
  - `outputs/sobrevivencia_cadastral_poa/figures/`
  - `outputs/sobrevivencia_cadastral_poa/logs/`
  - `outputs/sobrevivencia_cadastral_poa/models/`, apenas quando `--run_stan=1`
- Observação: a execução padrão recompõe tabelas e figuras sem reamostrar. Use `--run_stan=1` para reexecutar M0 e M1 com **cmdstanr**. A base individual com CNPJ e endereço não é versionada.

### 30) UNODC Prisons and Prisoners — held_rate e prisão sem sentença

- Pasta: `scripts/prisons_prisoners_unodc/`
- Documentação: [README do estudo](prisons_prisoners_unodc/README.md) · [Adendo científico T10.3](../reports/t10_3/prisons_prisoners_unodc.md)
- Entrada: `scripts/prisons_prisoners_unodc/prisons_prisoners_unodc_cmdstanr.R`
- Modelos Stan:
  - `scripts/prisons_prisoners_unodc/modelo_M1_held_rate_hurdle_REV5.stan`
  - `scripts/prisons_prisoners_unodc/modelo_M2_unsentenced_total.stan`
  - `scripts/prisons_prisoners_unodc/modelo_M3_unsentenced_sex.stan`
- Dados: `data/raw/prisons_prisoners_unodc/model_inputs/`
- Resultados auditados: `data/raw/prisons_prisoners_unodc/resultados_auditados/`
- Saídas:
  - `outputs/prisons_prisoners_unodc/tables/`
  - `outputs/prisons_prisoners_unodc/logs/`
  - `outputs/prisons_prisoners_unodc/cmdstan_csv/`, apenas quando `--run_stan=1`
- Observação: por padrão o script recompõe a síntese final sem reamostrar; use `--run_stan=1` para reexecutar M1 REV5, M2 REV4.1 e M3 REV4.1 com **cmdstanr**.

### 31) Estudo dos Cães — raça declarada e previsão do F5

- Pasta: `scripts/caes_raca_f5/`
- Documentação: [README do estudo](caes_raca_f5/README.md) · [Adendo científico T10.3](../reports/t10_3/caes_raca_f5.md)
- Entrada: `scripts/caes_raca_f5/caes_raca_f5_cmdstanr.R`
- Modelos Stan: `scripts/caes_raca_f5/original/E08_MP_Entregaveis/` (M1/M2 históricos; skew-normal E08_MP)
- Resultados auditados: `data/raw/caes_raca_f5/resultados_auditados/`
- Base E04 individual: **externa / não versionada**
- Saídas regeneráveis: `outputs/caes_raca_f5/tables/` e `outputs/caes_raca_f5/logs/`
- Execução padrão verifica métricas auditadas sem Stan; `--run_stan=1` reamostra com os códigos originais e a base local íntegra. Calibração condicional e generalização externa **não validadas**.

### 32) Mortalidade de 0–74 anos — São Paulo (2006–2023)

- Pasta: `scripts/mortalidade_sp_0_74/`
- Documentação: [README do estudo](mortalidade_sp_0_74/README.md) · [Adendo científico T10.3](../reports/t10_3/mortalidade_sp_0_74.md)
- Entrada padrão: `scripts/mortalidade_sp_0_74/mortalidade_sp_0_74.R`
- Recálculo condicionado: `scripts/mortalidade_sp_0_74/E09_analise_completa.R`
- Resultados agregados auditados: `data/raw/mortalidade_sp_0_74/resultados_auditados/`
- Saídas: `outputs/mortalidade_sp_0_74/tables/` e `outputs/mortalidade_sp_0_74/figures/`
- Relatório: `reports/mortalidade_sp_0_74/relatorio_cientifico.md`
- Observação: execução padrão reconstitui gráficos e síntese de dados agregados congelados; recálculo dos indicadores requer a base E04 e resultados da E07/E08 fornecidos localmente. Compatibilidade territorial histórica pendente; inferência descritiva, não causal. Ajuste em R (Poisson/NB2), sem Stan neste estudo.


### 33) PNAD Contínua — Estudo I multidimensional (2026-09)

- Pasta: `scripts/pnadc_estudo_i/`
- Documentação: [README do estudo](pnadc_estudo_i/README.md) · [Adendo científico T10.3](../reports/t10_3/pnadc_estudo_i.md)
- Entrada: `python scripts/pnadc_estudo_i/auditar_e10.py` (somente auditoria de síntese congelada)
- Fontes originais E04–E09: `scripts/pnadc_estudo_i/estudo_I/` (15 arquivos, SHA Git 15/15 iguais aos do pacote local); modelos Stan em `estudo_I/e07/stan/`
- Tabela auditável: `data/raw/pnadc_estudo_i/resultados_auditados/`
- Nota: `reports/pnadc_estudo_i/nota_cientifica.md`
- Limites: os fontes foram preservados, mas a execução pública não reproduz E04–E09 nem MCMC; os scripts requerem insumos externos.

### 34) pi-bayesian — dígitos de π

Registro posterior ao corte dos 33 READMEs históricos: `scripts/pi-bayesian/` — [README](pi-bayesian/README.md). Estudo aplicado; corte inicial 22/12/2026 sem ajuste empírico. Atualização 25/12/2026: [relatório E10](../reports/pi-bayesian/relatorio_cientifico.md) · [T02.6](../reports/pi-bayesian/estados_e00_e10.md) · [executor R](pi-bayesian/e07_executor.R) · [resumo observado](../reports/pi-bayesian/e07-summary.rds). E00–E09 encerradas nos respectivos escopos científicos, E10 consolidação final com [parecer QA](../reports/pi-bayesian/QA-E10-20261225.md) incorporado e [CI 51859663731](https://github.com/riscotta/bayes-stan-r/actions/runs/51859663731) (3/3 SUCCESS no SHA `cb6b57fbdeb6da6b47b3dedbe6b7417a5f70458f`), sem homologação independente ou reprodução integral.

## Convenções

- **1 pasta = 1 tema/exemplo** (com `README.md` curto)
- preferir nomes descritivos (e, se houver pipeline, prefixos `01_`, `02_`...)
- artefatos regeneráveis vão em `outputs/`

## Escopo da evidência disponível — T06.7 (16/11/2026)

Os **33 READMEs históricos de estudo** são pontos de entrada para comandos e resultados históricos, não atestados de execução de cada script na presente revisão. Consulte os [cinco estados independentes T06.2](../reports/t06_2/README.md), os [modos T06.3](../reports/t06_3/README.md) e as [dependências externas T06.5](../reports/t06_5/README.md). Existência de código, arquivo, sintaxe ou comando `--run_stan=1` não é execução de Stan/MCMC.

A CI pública verifica contratos, sintaxe e auditorias delimitadas; **não executa os modelos de todos os 33 estudos**. A exceção adicional observada após a matriz T06.2 é o piloto [T06.6 Cães F5](../reports/t06_6/README.md): 30/30 comparações de quatro agregados por R sem Stan, em CI; apenas N2. PNAD E09 e mortalidade SP já tinham auditorias N2 específicas. Nenhuma das três evidências demonstra N3/N4, validação científica geral ou direitos dos dados. No corte de 16/11/2026, as issues #14, #15 e #16 estavam abertas. Em 26/11/2026, a [#14 foi fechada no escopo documental](../data/DATA_PROVENANCE_DECISIONS.md), e as issues [#15](https://github.com/riscotta/bayes-stan-r/issues/15) e [#16](https://github.com/riscotta/bayes-stan-r/issues/16) seguiam abertas.

