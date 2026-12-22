# Estado vigente — 18/12/2026
E00 V8: PENDENTE (contrato aprovado pelo usuário, QA independente ausente; revisão bibliográfica dirigida, originalidade candidata). E01 V8: PENDENTE (demonstração analítica conferida, QA independente ausente). E02 V8: BLOQUEADA pela regra permanente aprovada. E03–E10 não iniciadas. C APRESENTADO; S PREPARADO; X NÃO INICIADO para ciência empírica.
Estados editoriais T02.6: E00 PENDENTE; E01 PENDENTE (proveniência/licença, não investigadas nesta etapa); E02 PENDENTE; E03 PENDENTE; E04 PENDENTE; E05 PENDENTE; E06 PENDENTE; E07 PENDENTE; E08 PENDENTE; E09 PENDENTE; E10 PENDENTE.
## Próxima ação única
Obter parecer independente identificável sobre HEAD do PR para E00 e E01 V8; revisar contribuição candidata e demonstração. Não iniciar E02 antes do encerramento formal das anteriores. Não inventar revisor. Fonte/licença/recursos são escopo E02 V8, não lacuna a ocultar sob E01 editorial.
## Pendências
QA: responsável independente ainda não identificado; condição parecer favorável datado e SHA exato; impacto bloqueia aprovação. Originalidade: revisão dirigida não prova ausência de precedente; revisar matriz de precedentes antes do aceite, ampliar busca antes da submissão. E02 futura: fonte, licença, hash, confronto independente, recursos/custo e proveniência CSV/MD. Antes E06: calibrar priors, magnitudes, multiplicidade sem observar teste final. Nenhum merge, gasto, aquisição ou ajuste autorizado nesta regularização. Histórico: proposta inicial; E00 elaborada; usuário aprovou contrato e operações; E01 apresentada; usuário aprovou gate permanente; revisão atual mantém PENDENTE.


## Atualização após parecer recebido
E00 PENDENTE: correções QA-01–09 propostas/documentadas; requer revisão focalizada da nova versão, especialmente política de validação e originalidade candidata. E01 PENDENTE formalmente: parecer RESSALVA didática, núcleo matemático APROVADO; QA-10–12 explicitados, aceite da delimitação e revisão focalizada pendentes. QA-13: independência de contexto, não humana; proveniência editorial pendente. E02 bloqueada. Simplificação solicitada pelo responsável: manter três registros e PR único, concentrar QA em questões materiais, sem aprovações administrativas redundantes. Não presumir aprovação das alterações substantivas.

## Estado vigente sucessor — 18/12/2026
E00 V8 ENCERRADA no fluxo científico por decisão do responsável após parecer e autoverificação focalizada. E01 V8 ENCERRADA para finalidade didática, núcleo matemático aprovado pelo parecer anterior; ressalva aceita no escopo didático. E02 V8 LIBERADA, NÃO INICIADA; próxima ação: verificar fontes, direitos, mecanismo de observação, integridade preliminar, recursos e custo zero, viabilidade por seis eixos antes de aquisição onerosa ou ajuste. E03–E10 não iniciadas. Estados editoriais T02.6 permanecem PENDENTE para E00–E10: ausência de parecer independente favorável no SHA final, proveniência ainda não verificada e demais etapas não executadas. PR #93 sem merge. Originalidade candidata, ampliar literatura antes da submissão. Não solicitar novamente autorizações já concedidas. C APRESENTADO; S PREPARADO; X NÃO INICIADO para investigação empírica.


## E02 — Evidência operacional de 2026-12-22

EXE: workflow `pi-bayesian-e02.yml`, commit `fd095b0447d183d18f1ddee4eb027785836ab36a`, run [51106041727](https://github.com/riscotta/bayes-stan-r/actions/runs/51106041727), job 157813585745, sucesso. R 4.5.1 em Ubuntu 24.04.5; stanc3 2.40.0 com SHA-256 conferido. Angio.net e PILookup: 1.000.000 dígitos decimais idênticos após normalização; hashes brutos respectivamente `b50ea720602439dcb8a56265b75fadfa4d0a0fbd46d9705693dde14b8a053fb0` e `dd382ef6a0c1e8d920fb72f482d74826251ab97709520bc24f913cd8eb5fc839`. Runs 51104883275 e 51105477282 falharam por limite padrão de substring em R, corrigido com endpoint explícito e teste sintético de regressão. E02 permanece aberta: licença, proveniência independente, escala 10^7, execução CmdStan completa e revisão pendentes. Nenhuma métrica científica calculada; E00/E01 preservadas; sem merge ou processamento oneroso.


## E02 — Ampliação de cobertura e verificação independente (2026-12-22)

EXE: run [51106725218](https://github.com/riscotta/bayes-stan-r/actions/runs/51106725218), commit `9a88625897d9bf8dfa83ed880c5767ed0bed6db4`, sucesso. Fonte https://files.pilookup.com/pi/10000000.txt: SHA-256 `46059c61a4de67d6c916fa958168789da324a03ee8a85c30e9ca292c3712eb25`; comprimento decimal 10^7, prefixo de 10^6 idêntico às duas fontes anteriores. Não demonstra exatidão independente dos demais dígitos. Runs 51108670636, 51109554031, 51110115876, 51110877336 e 51112539170: falhas de dependência ou representação MPFR; instalação Rmpfr e formatação curta confirmadas; última representação longa limitada a 1000001 caracteres. Nova abordagem por floor(10^N*pi), conversão bigz e duas margens de precisão, commit `eed1c1749008d540edb99e88632f5ef337a3ae5b`, run 51113175362 em andamento na consulta. Decisão operacional provisória: não redistribuir arquivos brutos sem licença explícita; manter aquisição e hashes. E02 aberta; CmdStan completo, proveniência e revisão pendentes. E00/E01 preservadas; nenhuma inferência empírica ou merge.


## E02 — Validação independente integral aprovada (2026-12-22)

EXE: run [51114171264](https://github.com/riscotta/bayes-stan-r/actions/runs/51114171264), commit `b5ed5a7a8bdf26618c07b3911dbad2cb8c37513f`, sucesso. Rmpfr 1.1-3; cálculo de floor(10^N*pi) com margens de 40 e 80 dígitos, coerção S4 para bigz; concordância exata entre ambos os cálculos e os 10^7 dígitos da fonte externa. Run 51113175362 falhou na coerção gmp::as.bigz, corrigida por methods::as. Evidência computacional, não prova formal de exatidão. Alternativa de aquisição por cálculo próprio demonstrada; licença de redistribuição externa não confirmada, arquivos brutos não redistribuídos. E02 aberta: execução CmdStan completa e revisão final pendentes. Sem inferência empírica ou merge.


## E02 — CmdStan operacional (2026-12-22)

EXE: run [51115075246](https://github.com/riscotta/bayes-stan-r/actions/runs/51115075246), commit `76bf74b5b985094d69873302ea007aaf5b32ef7e`, sucesso integral. CmdStan 2.40.0 com hash verificado, compilação e amostragem de modelo normal padrão sem dados, 50 warmup e 50 draws finitos verificados em R 4.5.1, Ubuntu 24.04.5. Aviso esperado de adaptação curta; não demonstra convergência nem escalabilidade dos modelos científicos. Runner padrão público, teste limitado a 10 minutos. E02 permanece aberta para parecer de viabilidade por família de modelos, proveniência e revisão final. E00/E01 preservadas; sem merge ou inferência empírica.


## E02 — Parecer de viabilidade por eixo (2026-12-22)

| Eixo | Classificação | Fundamento e condição |
|---|---|---|
| Frequências | VIÁVEL | Prefixos 10^4–10^7 verificados; contagens suficientes para M00/M01. |
| Dependência | VIÁVEL para primeira ordem; CONDICIONAL para ordens maiores | Transições observáveis; linhas raras e dimensão 9*10^k limitam identificação prática. |
| Estruturas | CONDICIONAL | Fases, regimes, defasagens e contextos exigem especificação, controles e identificação em E06; não demonstrados por smoke test. |
| Evidência | VIÁVEL para primeira rodada conjugada; CONDICIONAL para demais | Priors próprias e contexto comum; cálculo marginal analítico em R para M00/M01/M02-P/M02; métodos adicionais sujeitos a validação. |
| Predição | VIÁVEL para primeira rodada; CONDICIONAL para demais | Protocolo cronológico congelado e sem consulta ao alvo; não equivale a previsão de dígitos desconhecidos matematicamente. |
| Detectabilidade | CONDICIONAL | Calibração sintética e precisão Monte Carlo dependem de orçamento e benchmarks; não executadas. |
| Normalidade infinita, causalidade, ausência universal de estrutura | NÃO IDENTIFICÁVEL | Prefixo finito não determina tais propriedades. |
| Replicação 10^8 | NÃO COMPROVADO | Fora da cobertura testada; exige novo portão de custo e integridade. |

Proveniência: unidade é dígito decimal após o separador, posição 1 a N, zero par; sequência determinística, sem desenho amostral, junções ou pesos. Fonte externa e hashes registrados acima; licença de redistribuição não confirmada. Adotar geração própria Rmpfr 1.1-3 como fonte operacional preferencial, validada no run 51114171264; não redistribuir brutos externos. Fixação de dependências e geração da base analítica em E04. Escalas aninhadas não independentes. Acesso e integridade demonstrados; nenhuma inferência empírica.

Recursos: runner público padrão ubuntu-24.04, R 4.5.1, CmdStan 2.40.0, testes limitados a dez minutos; memória/disco efetivos ainda não medidos. Primeira rodada admite processamento linear em N e armazenamento de contagens de dimensão fixa (10, 20, 100 células); modelos ampliados e replicações requerem benchmark sintético antes de custo. Nenhum processamento oneroso autorizado. Parecer do executor, não revisão independente. E02 ainda aberta para inspeção de recursos e revisão conforme política aprovada.


## E02 — Recursos efetivamente inspecionados (2026-12-22)
EXE: run [51142357781](https://github.com/riscotta/bayes-stan-r/actions/runs/51142357781), commit `80929aab088d22f76856ec30aff722661d4320e8`, sucesso. 4 CPUs lógicas; RAM total 16760315904 bytes, disponível 15875579904 bytes; disco disponível 91104268288 bytes; swap 3221221376 bytes. Limites cgroup não retornados. Medição pontual, não garantia. Primeira rodada conjugada compatível analiticamente; sem benchmark de modelos complexos. Pendências: revisão independente das decisões críticas, limites de retenção/armazenamento e duração do serviço; não usar artefatos temporários como registro único. E02 aberta, sem merge.


## E02 — Revisão crítica do executor e limites do serviço (2026-12-22)
DOC: https://docs.github.com/en/actions/reference/limits (6h/job, 35 dias/workflow); https://docs.github.com/en/actions/concepts/billing-and-usage (runner padrão público gratuito); https://docs.github.com/en/repositories/managing-your-repositorys-settings-and-features/enabling-features-for-your-repository/managing-github-actions-settings-for-a-repository (retenção padrão 90 dias, público 1–90); armazenamento sujeito a franquia, sem upload de artefatos volumosos. Configuração específica de retenção e saldo de armazenamento não verificados; estratégia não depende deles. Revisão crítica própria: hashes não provam exatidão, concordância MPFR em duas precisões não é prova formal, prefixos não independentes, smoke test não prova convergência, agregação suficiente apenas sob verossimilhança correspondente, previsão condicionada ao histórico sem consulta ao alvo, modelos ampliados e 10^8 condicionados a novo gate. Parecer técnico favorável à primeira rodada 10^4–10^7, sem inferência empírica. Revisão independente de decisão crítica ainda não obtida; não declarar encerramento formal nem iniciar E03. Sem merge.
