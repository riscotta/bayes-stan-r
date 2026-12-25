# T07.1 — Inventário de caminhos legados, escritas e chamadas de shell

**Tarefa literal:** “Enumerar scripts que usam caminhos legados, diretórios locais, gravações implícitas ou comandos de shell.”

**Base inspecionada:** `main` em `4716ef3eadebe1a5ad8d8ec2e7802ecceb6a7902` (16/11/2026). **Estado:** execução documental em branch, **QA anterior REPROVADO** no SHA `3930a3afddb5c9fc83997999cc04f09c4a412212` (review #5926425633); correção E07 reencaminhada para **novo QA independente no SHA corretivo**. Escopo da Etapa 07: integrar scripts históricos sem alterar os originais. **Nenhuma rotina inferencial ou dado institucional foi executado** nesta tarefa; não há novos wrappers.

## Suplemento posterior — 25/12/2026

A árvore atual contém 61 scripts: os 59 do corte original e os dois R de `pi-bayesian` (executor e teste). O inventário CSV acrescenta ambos, com leitura/escrita, sem alterar as 59 linhas históricas. Totais atuais: 52 leitura, 53 escrita; demais categorias permanecem iguais. A cobertura exata continua obrigatória, inclusive para novos arquivos. O teste verifica 61/61; o relato abaixo descreve o corte original.

## Cobertura e classificação

O [inventário CSV](inventario_scripts_T07_1.csv) enumera **59/59 scripts executáveis** em `scripts/` com extensões `.R`, `.py` ou `.ps1`, sem excluir os dois PowerShell históricos. Os indícios são **categorias não exclusivas** extraídas por leitura estática e triagem manual:

| Categoria | Scripts | O que efetivamente indica |
|---|---:|---|
| `LEITURA` | 50 | Chamada ou passagem de caminho de leitura, fonte, importação ou teste de existência; não necessariamente arquivo ausente |
| `ESCRITA` | 51 | Diretório, arquivo, saída de modelo ou exportação potencialmente gravável; não implica sobrescrita comprovada |
| `SHELL` | 5 | Chamada explícita `system2()`/`Start-Process`/PowerShell para Rscript; não conta processos internos de bibliotecas |
| `AMBIENTE` | 13 | Instalação condicional de pacotes, inicialização `renv` ou CmdStan/toolchain; pode baixar/gravar fora de `outputs/` |
| `LEGADO` | 9 | Caminhos de entrada/saída históricos que merecem migração/isolamento; não implicam falha atual |
| `ABSOLUTO` | 1 | Uso literal de um caminho absoluto dependente do ambiente |
| `SEM_SINAL_REGEX` | 2 | Não houve correspondência relevante na triagem lexical; **não significa ausência de efeitos** |

As categorias se sobrepõem e não podem ser somadas para inferir o número de scripts afetados. Os números são **triagem estática com falso positivo e falso negativo possíveis**, e não resultados de execução. A coluna `linha_exemplo` localiza um trecho concreto; quando há várias categorias, não necessariamente comprova todas elas na mesma linha. O CSV apresenta um registro por script, inclusive os sem correspondência lexical.

**Escopo excluído da contagem:** código Stan `.stan` (não controla os caminhos de sistema da mesma forma), testes fora de `scripts/`, arquivos de configuração, workflows e arquivos de dados/documentação. Isso não afirma inexistência de riscos nesses arquivos. Em particular, `scripts/_setup/install_cmdstan.R` agora tem `ESCRITA,AMBIENTE` pela chamada a `cmdstanr::install_cmdstan` (linha 39), e `init_renv.R`/`install_deps.R` podem alterar a biblioteca e o lockfile. Os dois registros `SEM_SINAL_REGEX` restantes são `dependencies.R` (declarações de pacotes) e `coortes_aposentadoria_console_only_v2.R` (cálculos/console), sem garantia de ausência de efeitos indiretos.

## Casos prioritários com evidência de código

| Script / localização | Evidência e implicação | Prioridade de inspeção |
|---|---|---|
| `scripts/isus_sia/mc_isus_sia.R:94–98` | Fallback literal `/mnt/data/ISUS_SIA_PARS.csv` ou `.zip`; depende da montagem local, e fonte está sujeita ao gate institucional | **Alta**, portabilidade e dado potencialmente restrito |
| `scripts/pnadc_estudo_i/estudo_I/e04/construir_base_e04.py:19–21` | Entrada `dados/04_series_csv/...` e `SAIDA` sob `e04/saida`; criação automática e posterior gravação fora de `outputs/<estudo>/<tipo>/` | **Alta**, entrada local e gravação histórica |
| `scripts/pnadc_estudo_i/estudo_I/e05/explorar_e05.py:19–24` | Consome `e04/saida` e produz `e05/saida`; encadeamento por caminhos históricos | **Alta**, dependência entre etapas |
| `scripts/pnadc_estudo_i/estudo_I/e08/diagnostico_e081.py:8,45` | Lê base E04 local e cria pasta E08 histórica | **Alta**, preservação e não sobrescrita |
| `scripts/pnadc_estudo_i/estudo_I/e09/consolidar_e09.py:5–7,46` | Exporta `contrastes_e09_consolidado.csv` dentro do próprio diretório `e09` | **Alta**, escrita na árvore histórica |
| `scripts/caes_raca_f5/original/E08_MP_Entregaveis/02_codigo/EXECUTAR_E08_MP.ps1:11–22` | Cria `07_retornos/...` e aciona `Start-Process` para Rscript; o runner pode produzir arquivos e ZIPs | **Alta**, execução e artefatos fora da convenção |
| `scripts/caes_raca_f5/original/E08_MP_Entregaveis/02_codigo/executar_E08_MP.R:16–18` | Usa `07_retornos` e `04_dados_imutaveis` relativos à estrutura original; cria diretório de saída | **Alta**, custódia e pré-condições |
| `scripts/pnadc_estudo_i/estudo_I/e07/R/reprocessar_resumos_e07.R:8,21,27` | `source` de `funcoes_e07.R` e duas chamadas a `gravar_csv` (`write.table` no helper:37–39); recria `resumo_theta.csv` em cada `dir_fit` e `resumo_marginais.csv` na pasta da execução; pode substituir arquivos pré-existentes | **Alta**, escrita histórica indireta e risco condicional de sobrescrita |
| `scripts/pnadc_estudo_i/estudo_I/e07/run.ps1:9,56` | Descobre Rscript.exe no Windows, respeita `RSCRIPT_EXE` e executa `& $Rscript` com modos preflight/smoke/completo/resumo | **Média/alta**, dependência de PowerShell/R |
| `scripts/mortalidade_sp_0_74/reproduzir_E10.R:18` | Emprega `system2` ao delegar a Rscript; modo `completo` depende de entrada E04 local e não é auditoria N2 | **Média/alta**, executar somente após gate |
| `scripts/censo_escolar_tempo_integral/censo_escolar_tempo_integral_cmdstanr.R:138,241–302,347` | `install.packages` condicional, cache/download, `unlink(destfile)` sob `force_download` e `system2`; fonte externa ainda não homologada | **Alta**, rede, instalação e substituição de cache |
| `scripts/caes_raca_f5/caes_raca_f5_cmdstanr.R:75` | `system2(file.path(R.home("bin"),"Rscript"), ...)` executa subprocesso sob `--run_stan=1`, anteriormente não marcado como `SHELL` | **Alta**, subprocesso condicional |
| `scripts/_setup/init_renv.R:49,67,93` | `install.packages`, `renv::scaffold` e `renv::lockfile_write` podem alterar biblioteca, estrutura local e `renv.lock` | **Alta**, ambiente e lockfile |
| `scripts/_setup/install_deps.R:34–36,61` | `pak::pkg_install` ou `install.packages` usam repositórios externos e alteram biblioteca de pacotes | **Alta**, instalação e rede |
| `scripts/_setup/install_cmdstan.R:37–39` | `check_cmdstan_toolchain(fix=TRUE)` e `install_cmdstan` podem alterar toolchain e instalar/compilar CmdStan | **Alta**, ambiente de compilação |
| `scripts/_setup/check_external_links.py:82–84` | `open(GITHUB_STEP_SUMMARY, "a")` anexa relatório quando a variável estiver definida; HTTP GET/HEAD | **Média**, saída fora de `outputs/` |
| `scripts/deck_15wins/deck_15wins_negbin_beta_cmdstanr.R:275`, `scripts/hierarchical/baseball_batting_by_position_3level_cmdstanr.R:255` e `scripts/saheart/saheart_logistic_cmdstanr.R:269` | `write_stan_file` grava arquivos Stan, inclusive temporários, sem `write.csv` ou `dir.create` | **Média**, escrita implícita |
| `scripts/missing_migrants/missing_migrants_cmdstanr.R:168`, `scripts/mortalidade_sp_0_74/mortalidade_sp_0_74.R:41`, `scripts/sherlock_holmes_terms/sherlock_holmes_terms_cmdstanr.R:159`, `scripts/sobrevivencia_cadastral_poa/sobrevivencia_cadastral_poa_cmdstanr.R:66` | `file.copy(..., overwrite=TRUE)` pode substituir um destino **se essa rota for executada**; nenhuma substituição foi observada | **Alta**, risco condicional de sobrescrita |

**Rota de escrita indireta E07 (triagem estática):** o modo `resumo` de `scripts/pnadc_estudo_i/estudo_I/e07/run.ps1` invoca `reprocessar_resumos_e07.R`. O script carrega `R/funcoes_e07.R` (linha 8) e chama `gravar_csv` nas linhas 21 e 27; `gravar_csv` delega a `write.table` (helper, linhas 37–39). As saídas são `resumo_theta.csv` dentro de cada `dir_fit` com cadeias aproveitáveis e `resumo_marginais.csv` sob a pasta de execução. Como a função escreve em um caminho de arquivo sem verificação de preservação prévia, existe risco **condicional** de substituição. Não se afirmou nem se observou sobrescrita efetiva. `ajustar_marginais_e07.R` chama o mesmo helper, mas já tinha `ESCRITA`; `funcoes_e07.R` e `preflight_e07.R` também estavam marcados por escrita de teste/saída. Esta verificação de `source`→`gravar_csv`→`write.table` é deliberadamente restrita à cadeia E07, não um analisador completo de chamadas R.

**Resumo da CI:** `scripts/_setup/report_scientific_gates.R` já tinha `ESCRITA`; a nota do inventário agora identifica expressamente a chamada `cat(..., file = summary_path, append = TRUE)` condicionada à variável de ambiente `GITHUB_STEP_SUMMARY`, que pode gravar fora de `outputs/`.

**Contraponto:** vários scripts direcionam suas saídas a `outputs/<estudo>/<tipo>/` (por exemplo, wrapper Cães F5, importações e relatórios), mas essa convenção no código **não certifica isolamento de todas as escritas internas**. `LEGADO` é um marcador de migração, não um diagnóstico de defeito inferencial.

## Falso positivo, falso negativo e prioridade

A string `"saida"` usada como **valor de dado** no script Sherlock não é um caminho legado; não recebe a classificação `LEGADO`. Documentação inicial, comentários e textos de ajuda podem conter palavras como `source`, `output` e `Rscript` sem que sejam ações executáveis. Fora da cadeia E07 inspecionada explicitamente, a leitura estática não resolve de forma geral funções indiretas, `do.call`, funções auxiliares, parametrização, `here::here`, aliases, callbacks, caminhos construídos dinamicamente, escritas internas de bibliotecas nem condições de execução. Por isso `SEM_SINAL_REGEX` **não é sinônimo de seguro**, e `ESCRITA` **não é sinônimo de sobrescrita existente**. `AMBIENTE` identifica instalações presentes em condições de código, não instalações realizadas. Há também instalações condicionais em Censo Escolar, Consumer Shopping, DETER, IPCA, Média/Ruído, PMS, PNADC Desocupação, RS Seguro M1/M2 e Therapeutic Touch. Chamadas `cmdstan_model` e `$sample` podem originar processos internos fora da categoria `SHELL`, reservada a invocações explícitas nos scripts. Limpezas com `unlink` e alterações de cache são potenciais e não foram acionadas nesta triagem.

Antes de reexecutar qualquer script histórico, identificar explicitamente caminho de **entrada**, origem/licença/vintage/hash dos insumos quando exigidos, ambiente, permissões, diretório e consequências de **escrita**, preservação de arquivos originais, modo operacional T06.3 e critério de comparação T06.4. Respeitar `outputs/README.md`. A próxima tarefa **T07.2** deverá formalizar a imutabilidade dos originais com manifesto de hash; T07.3 tratará wrappers em diretório separado.

## Verificação reprodutível

Da raiz do checkout da branch:

```bash
python -m unittest discover -s tests/python -p 'test_inventario_t07_1.py' -v
```

O teste garante (i) cobertura exata dos 59 scripts dentro do escopo, (ii) caminhos únicos e categorias válidas, (iii) referência a linhas existentes e não vazias/não comentadas sob `strict_lines=True`, (iv) varredura inversa de **todos** os arquivos para `SHELL`, chamadas de instalação `AMBIENTE`, `write_stan_file`, caminho `/mnt/data` e aviso de `overwrite=TRUE`, além de contrato estático **delimitado à cadeia E07** `source`→`gravar_csv`→`write.table`, inclusive quando a tag faltar, (v) falso positivo de `saida` e (vi) mutações adversariais de omissão. Essa verificação de linhas é lexical mínima, não comprova o significado semântico da operação, e o reconhecimento por regex não é exaustivo. **Não executa nenhum dos scripts de pesquisa**, não baixa dados, não testa equivalência numérica, não produz N3/N4 e não certifica validade estatística. A CI no SHA final e a revisão por outro chat são gates posteriores.

## Dependências e travas

Reconciliar com [manifesto T06.1](../t06_1/manifesto_estudos_T06_1.json), [modos T06.3](../t06_3/README.md), [inventário T06.5](../t06_5/README.md) e [convenção de outputs](../../outputs/README.md). A [issue #14 P0](https://github.com/riscotta/bayes-stan-r/issues/14) de direitos, custódia e dados, mais as issues [#15](https://github.com/riscotta/bayes-stan-r/issues/15) e [#16](https://github.com/riscotta/bayes-stan-r/issues/16), permanecem abertas. Nenhuma permissão institucional ou direito de redistribuição é inferido da existência dos arquivos. `N3/N4` não foram atestados.

**Reteste de QA:** a revisão independente #5926425633 [REPROVADO](https://github.com/riscotta/bayes-stan-r/pull/58#pullrequestreview-5926425633) não valida o SHA corretivo. Nenhum resultado da CI nova nem parecer favorável é antecipado neste README.

**Estado de encerramento desta tarefa:** até parecer técnico-científico independente favorável no SHA exato, checks verdes e squash autorizado, marcar somente **T07.1 Exec. ☒ / QA ☐ / Etapa 07 ☐**. Não iniciar T07.2 automaticamente no mesmo ciclo.
