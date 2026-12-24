# pi-bayesian — contrato científico vigente (24/12/2026)

**ESTADO VIGENTE:** E00/E01 científicas encerradas em 18/12/2026; E02 científica encerrada em 22/12/2026 após revisão crítica em contexto separado; E03 científica encerrada em 22/12 no escopo de integridade estrutural e posicional, com execução R verificada (DIARIO_EVIDENCIAS.md); E04 científica encerrada em 22/12/2026 no escopo de construção e auditoria estrutural da base, E05 encerrada cientificamente somente na exploração restrita 1–6000; E06 não iniciada. Esta consolidação não altera pergunta, estimandos, modelos, escalas, priors candidatas ou protocolo aprovados. Estados editoriais T02.6 permanecem PENDENTE (ver ESTADO_ATUAL.md); não há aprovação editorial ou merge. Ciência empírica ainda não executada.

## Matriz viva de identificabilidade após E02

Base da revisão: HEAD `8aca6f248984448bdaaacfdca93be044f7003bfd`; evidências no DIARIO_EVIDENCIAS.md. Observação: posição decimal após a vírgula, 1..N; valor inteiro 0..9; zero par; sequência determinística. Geração matemática própria em R/MPFR preferencial; fontes externas apenas para comparação, sem redistribuição. Escalas 10^4, 10^5, 10^6, 10^7; 10^8 não comprovada. Não há amostra probabilística, pesos, junções ou população infinita identificada.

| Eixo | Pergunta/estimando e critério | Viabilidade E02 | Estado S empírico | Evidência, dependência e próxima ação |
|---|---|---|---|---|
| Frequências | theta_j - 0,1; proporções do prefixo e incerteza condicional sob M01 | VIÁVEL | PREPARADO | N dígitos completos; E03 estrutura/denominadores e E04 agregação verificados; E05 exploração restrita verificada |
| Dependência | Delta_j, Delta_P, transições de identidade e informação mútua com pesos fixos observados; M02-P/M02 | VIÁVEL para primeira ordem como método, CONDICIONAL à cobertura de cada linha/contexto e adequação; ordens maiores condicionais | PREPARADO | N-1 pares observáveis; presença e quantidades por contexto verificadas somente em 1–6000; E03 integridade e E04 agregação verificadas; demais escalas e inferência não avaliadas |
| Estruturas | Contrastes por fase/bloco/regime/contexto | CONDICIONAL | PREPARADO | Não inferir de tabelas agregadas de primeira ordem; E06 identificação, controles e custo por família |
| Evidência | log BF de sequência ordenada condicional ao contexto inicial comum, com priors próprias | VIÁVEL analiticamente para M00/M01/M02-P/M02, condicionada à especificação e cobertura; outras famílias condicionais | PREPARADO | Demonstração de suficiência no diário; E06 congelar priors e comparações por simulação sintética; não substituir por likelihood multinomial de tabelas |
| Predição | média da diferença de log-score em bits por dígito frente a M00/M01; identidade e paridade separadas | VIÁVEL sob protocolo pré-congelado, CONDICIONAL à cobertura/adequação; famílias ampliadas condicionais | PREPARADO | Sequência e posições disponíveis; manter ordem e fronteiras; E03 validar índices sem expor alvos; E06 congelar protocolo |
| Detectabilidade | P_G(decidir/falso alarme/inconclusão) por gerador, escala e efeito; precisão Monte Carlo | CONDICIONAL | PREPARADO | Réplicas e custo ainda não executados; E06 desenho e benchmark sintético; não confundir pi com replicações independentes |

Normalidade infinita, ausência universal de estrutura e causalidade: NÃO IDENTIFICÁVEL em prefixo finito. Replicação 10^8: NÃO COMPROVADO, novo gate antes de aquisição/geração e ajuste. Não autorizar processamento oneroso. O encerramento de viabilidade não congela uma especificação posterior nem resolve identificação prática, adequação ou detectabilidade; a etapa própria tratará cada condicionante.

## E05 — Exploração controlada (22/12/2026)

**Escopo observado:** posições 1–6000, inteiramente fora da união dos testes finais aninhados (8001–10000, 80001–100000, 800001–1000000, 8000001–10000000). Regenerado somente o prefixo 10^4 para conferir SHA E03 `7406a2be66766f832c8d1e1b66491ef7b2f366b0393d21c4684181044b507ab5` antes de transformar; apenas posições 1–6000 foram exploradas, sem usar validação/teste final. Partições 60/20/20 e modelos M00/M01/M02-P/M02 preservados. 

**Execução real R:** [.github/workflows/pi-bayesian-e05.yml](../../.github/workflows/pi-bayesian-e05.yml), SHA `6fda33e239b9ec785f5c5795b10f05ec9d0ad617`, [run 51165000061](https://github.com/riscotta/bayes-stan-r/actions/runs/51165000061), job 158019835833 SUCCESS, R 4.5.1, Rmpfr 1.1-3, gmp 0.7-5.1, Ubuntu 24.04. SHA E03 PASS, exclusão dos testes PASS, invariantes de agregação PASS. [CI geral 51165018820](https://github.com/riscotta/bayes-stan-r/actions/runs/51165018820) SUCCESS, três jobs. Nenhum ajuste ou MCMC executado.

**Marginais brutas** 0..9 (N=6000): `557,626,594,572,613,622,619,606,582,609`. **Denominadores condicionais por dígito anterior** 0..9 (N-1=5999): `556,626,594,572,613,622,619,606,582,609`; zero contextos de identidade vazios neste recorte. Paridade anterior par=2964, ímpar=3035. Tabela anterior→próximo (par/ímpar): `[[1460,1504],[1505,1530]]`. Contraste **descritivo** P(próximo par|anterior par)-P(próximo par|anterior ímpar) = 1460/2964-1505/3035 ≈ -0,0033; não é estimativa posterior de efeito ou ganho preditivo.

**Contagens condicionais 10×10**, linha = dígito anterior 0..9; colunas = dígitos seguintes 0..9:
```text
0: 42,61,45,58,57,51,64,52,48,78
1: 57,61,56,68,76,57,65,58,58,70
2: 61,73,57,53,52,65,64,60,63,46
3: 64,63,52,51,61,61,51,59,60,50
4: 49,63,58,51,64,64,67,70,64,63
5: 51,64,70,56,68,51,62,66,61,73
6: 69,54,70,58,62,75,58,62,56,55
7: 50,68,65,61,54,59,52,74,65,58
8: 57,60,61,51,55,73,71,47,46,61
9: 57,58,60,65,64,66,65,58,61,55
```
**Cinco blocos cronológicos** de 1200 posições; contagem por dígito 0..9:
```text
1: 112,137,123,122,107,124,108,114,124,129
2: 101,103,128,93,136,129,135,115,125,135
3: 110,146,106,105,119,135,120,117,116,126
4: 124,127,123,115,123,118,131,118,110,111
5: 110,113,114,137,128,116,125,142,107,108
```
Todos os somatórios reconstituem os denominadores; diferenças entre blocos são apenas **heterogeneidade descritiva**, não diagnóstico de regime ou periodicidade. Cobertura empírica não garante identificabilidade prática ou precisão dos efeitos. Frequência bruta não constitui amostra aleatória de um π infinito. Não há BF, posterior, log-score, ajuste, calibração, avaliação final, inferência de normalidade infinita ou predição verificada.

**Encerramento local:** E05 S CONCLUÍDO NO ESCOPO (somente 1–6000), X VERIFICADO, C APRESENTADO sem domínio demonstrado nesta etapa. O restante dos prefixos de 10^4–10^7 não foi explorado; não se alega E05 completa de toda a escala. Revisão focalizada do cálculo, sem revisão humana independente; T02.6 PENDENTE. **Próxima ação E06:** congelar priors, likelihoods normalizadas, alternativas, plano preditivo e critérios exclusivamente com teoria e dados sintéticos, sem adaptar-se aos resultados exploratórios reais.

**Adendo V9 (24/12/2026):** recuperação educativa e revisão de evidências E05 solicitadas pelo responsável; mantido o encerramento descritivo e as decisões científicas. Sem recalibrar a partir de π, repetir geração válida ou avançar E06. A exposição reconstrói distinções entre marginais, condicionais, identificação por contexto, agregação e predição; C APRESENTADO, não demonstrado. Ver ESTADO_ATUAL e DIARIO_EVIDENCIAS.

## E03 — integridade operacional verificada

Preservado o contrato: sequência decimal determinística em bytes ASCII 48..57, posição j=1..N após retirar exclusivamente parte inteira 3, sem separador ou newline; zero par, repetição de valor preservada. Partições cronológicas aprovadas 60/20/20, N-1 alvos de primeira ordem (j=2..N); predecessor j−1 nas fronteiras, condicionado ao histórico autorizado, protocolos congelado/online separados. Verificação mecânica não identifica linhas, frequências, efeitos, predição ou normalidade. Hashes canônicos dos quatro prefixos em ESTADO_ATUAL.md e DIARIO_EVIDENCIAS.md, run 51153890859. E04 deverá conferir hashes antes das transformações; nenhum estimando/modelo/prior alterado.

## Condução educacional e base E04 — 22/12/2026

Decisão posterior do responsável: recuperar ensino E00–E03, manter registros oficiais padronizados e avançar sem prova de aprendizagem como portão burocrático. Aprendizagem integrada à investigação: pergunta/informação, matemática, implementação R/Stan, resultado observado, interpretação/limites. C separado de S/X. A confirmação de que transições são informação demonstra apenas esse conceito; não inferir domínio de contraste, detectabilidade ou decisão. Sem alterar escopo, modelos, priors candidatas, estimandos, partições, critérios ou estados editoriais.

E04: para um alvo j>=2, a informação autorizada do predecessor é d[j−1], também nas fronteiras; a partição é a do alvo. Preservar a sequência ordenada e as contagens por bloco. Para p(i,j) da primeira ordem homogênea, L(D|theta,d1)=produto(i,j) theta[i,j]^n[i,j]; matriz de contagens suficiente para essa likelihood condicional, não para avaliar qualquer dependência não estacionária/ordem maior ou evolução online. M02-P agrega linhas de identidade por paridade anterior, M01 agrega todas as linhas, M00 fixa 0,1. Para comparação de evidência, todos avaliam a mesma sequência d2:N e não se introduz fator multinomial de contagem de arranjos. Para descrição marginal de todo o prefixo, usar N, distinguindo-o dos N−1 alvos comparáveis. Jaynes cap. 8 §§8.1–8.2 (suficiência e fatoração), Stan User's Guide 2.40 §30.9 (agregação eficiente de log-likelihood); nenhuma inferência sobre π. Encerramento E04 em 22/12/2026: base, totais, tipos e exemplo sintético verificados; nenhum estimando ou critério alterado. E05 deve preservar isolamento global dos testes e calibração exclusivamente sintética; exploração descritiva não é seleção nem calibração e não constitui resposta inferencial.

## Histórico do contrato e decisões aprovadas (preservado; estados históricos não prevalecem sobre o início vigente)

# pi-bayesian — contrato científico aprovado em 18/12/2026
DOCUMENTACAO_ATUAL; estudo aplicado (proposta editorial). Responsável pelas decisões: usuário Scotta, aprovação explícita na conversa de 18/12/2026. Revisor independente ainda não identificado.
## Pergunta
Entre diferentes modelos probabilísticos concorrentes, quais apresentam maior evidência e capacidade preditiva para explicar o comportamento dos dígitos de π, considerando diferentes escalas, dependências, periodicidades e estruturas de informação?
Título: Além da aparente aleatoriedade: uma investigação bayesiana de estruturas, dependências e previsibilidade nos dígitos de π.
Objeto: prefixos decimais após a vírgula, ordenados, determinísticos; probabilidade epistemológica condicionada ao histórico autorizado, sem consulta/cálculo do alvo. Dados: fonte, versão, licença e integridade pendentes de E02 V8. Método: R/Stan, evidência marginal, previsão cronológica, controles. Estado: E00/E01 pendentes de QA. Resultados: nenhum resultado empírico. Limites: não provar normalidade infinita, causalidade ou ausência universal de estrutura.
## Eixos e estimandos
Frequências: vetor categórico e contraste com 0,1 (N dígitos). Dependência: transições condicionais, contrastes de paridade, informação mútua em bits com pesos empíricos; N-1 transições ou N-k contextos. Estruturas: contrastes por fase, bloco, regime e contexto, denominadores correspondentes. Evidência: log BF sobre mesma sequência ordenada e mesmo contexto inicial, priors próprias. Predição: ganho médio de log-score em bits/dígito frente a M00 e M01. Detectabilidade: probabilidade de cruzar regra de decisão por tamanho, efeito e modelo simulado, falso alarme e inconclusão, incerteza Monte Carlo.
## Hipóteses
M00 IID uniforme (0 parâmetros); M01 IID categórica (9); M02-P duas linhas condicionadas à paridade anterior, zero par (18); M02 Markov 1 (90); M03 Markov 2 (900); M04 ordens maiores; M05 defasagens; M06 periodicidade; M07 posição decimal; M08 regimes; M09 heterogeneidade local; M10 estados latentes; M11 dependências não lineares; BCT memória variável candidato. Primeira rodada M00/M01/M02-P/M02; demais condicionados a ganho e viabilidade. Famílias sobrepostas, índices de modelo distintos, não exaustivos. Contraste Delta_j=theta_par,j-theta_impar,j; Delta_P soma nos cinco pares. Contextos ausentes não identificam linhas; regimes iguais e estados equivalentes não distinguíveis; permutação de rótulos HMM. Frequências empíricas descrevem prefixo, não população infinita.
## Decisões
D00-01 FECHADA: pergunta, objeto, estimandos, base 10, posição inicial, primeira família; critério coerência com pergunta; aprovação explícita 18/12/2026.
D00-02 FECHADA: escalas candidatas 10^4,10^5,10^6,10^7, 10^8 para replicação condicionada a E02; divisão cronológica 60/20/20, congelado e online separados; prefixos aninhados não independentes; aprovação explícita mesma data.
D00-03 FECHADA: BF >=10 favorece numerador, <=0,1 denominador, restante inconclusivo; convenção sujeita a calibração; log-score contra M00/M01; sem limiar universal de relevância; NAO_DECIDIR se cobertura, sensibilidade, identificação ou adequação insuficientes; divergência BF/predição reportada, sem vencedor arbitrário. Aprovação explícita mesma data. Priors Dirichlet simétricas a=1,50 para replicação, .5,10 sensibilidade candidatas; calibração de priors por linha, pesos de modelos, multiplicidade e simulações antes de teste final, sem antecipar aprovação de especificações futuras.
D00-04 FECHADA: branch study/pi-bayesian, commits e PR sem merge, verificações remotas custo adicional zero, sem processamento oneroso; autorização explícita 18/12/2026. Gate permanente aprovado: execução, verificação científica/matemática, computacional se aplicável, QA independente, evidências, decisões, três registros, versionamento e ausência de pendência impeditiva antes de avançar.
## Controle e riscos
Controle simétrico P(mesma paridade)=.5+delta, inicial uniforme, escolha uniforme entre cinco dígitos da paridade. Marginais 0,1, Delta_P=2delta; ganho ideal (.5+delta)log2(1+2delta)+(.5-delta)log2(1-2delta) ~2delta^2/ln(2). Controles IID uniforme, enviesado, Markov, periodicidade, regimes, Champernowne. Calibrar detecção, falso alarme e não decisão do procedimento completo. Não confundir evidência marginal com adequação; log BF é soma de log razões preditivas no mesmo protocolo, não evidência independente. Riscos: prior, multiplicidade, vazamento entre escalas, contextos raros, direitos e integridade, custo; fonte/licença/hash e recursos em E02 V8; originalidade candidata, revisão dirigida não sistemática.
## Integração
Três registros em scripts/pi-bayesian; outputs regeneráveis por tipo; R a partir da raiz, sem setwd; Stan quando pertinente, conjugação exata em R. T02.3/T02.6 aplicados com distinção entre E01 V8 (aprendizagem) e E01 editorial (proveniência, prevista em E02 V8). Sem aquisição ou ajuste antes do gate. Revisão independente necessária no SHA final; não confundir aprovação do usuário com QA.


## Revisão focalizada QA-01–09 (18/12/2026)
Motivação registrada no pacote inicial, 31/10/2026: “Vamos avaliar a hipótese de saber se o dígito anterior é par ajuda a prever o seguinte.” A pergunta ampliada acima é distinta. Destinatário: responsável pela pesquisa e leitores científicos; decisão: quais modelos merecem investigação e quais resultados sustentam ganho preditivo restrito.
| Alvo/estimando | Modelos e informação | Implicação discriminante e limite |
|---|---|---|
| Frequência de identidade, theta_j-0,1 | M00/M01, sem contexto | desvios marginais; não identifica dependência |
| Identidade seguinte, Delta_j | M02-P/M01, paridade anterior | diferenças entre linhas; requer ambos contextos; não implica ganho binário |
| Paridade seguinte, Delta_P | agregação M02-P/M01 | soma dos cinco Delta_j; pode ser zero com Delta_j não nulos |
| Dependência por identidade, theta_ij | M02/M02-P, identidade anterior | diferenças dentro da mesma paridade; linhas raras limitam precisão |
| Dependência ampliada | M03–M11/BCT, histórico autorizado | diferenças por contexto, fase ou regime; identificação específica antes de ajuste; não presumida |
| Evidência e previsão | pares acima, mesmo alvo e contexto | log BF e ganho de log-score; não equivalem a adequação ou relevância |
| Detectabilidade | controles sintéticos e procedimento completo | frequência de decisões corretas, falsas e inconclusivas; restrita ao gerador e escala |
Para identidade, score log2 p(d); para paridade, log2 soma das probabilidades dos cinco dígitos da classe observada. Baselines uniformes 1/10 e 1/2, respectivamente; M01 agregada para comparação binária. Contraexemplo: linhas com p(0),p(2)=(.15,.05) e (.05,.15), demais .1, têm Delta_P=0 mas Delta_j não nulos.
Informação mútua padronizada: para cada draw das linhas theta, pesos fixos w_g=n_g/(N-1) do prefixo declarado, m_j=sum_g w_g theta_gj, I=sum_gj w_g theta_gj log2(theta_gj/m_j). Posterior induzida condicional aos pesos observados, não estimativa estacionária nem incerteza sobre pesos; versão plug-in descritiva separada.
Comparação primeira ordem: todos os modelos avaliam d2:N condicionado a d1, sem coeficiente multinomial; ordens maiores usam contexto inicial comum de comprimento máximo K em cada comparação, inclusive baselines.
Política global proposta para sanar vazamento: preservar 60/20/20 por escala somente como avaliação descritiva de protocolo pré-congelado; seleção/calibração exclusivamente sintética ou em bloco de desenvolvimento que não intersecte nenhum teste final. Congelar todas as famílias, priors, métricas, escalas e regras antes de revelar qualquer teste final; executar escalas sem realimentação de resultados; treino de escala maior pode incluir teste menor apenas como atualização mecânica pré-especificada, nunca para seleção; se exigir isolamento estrito, excluir união dos testes de todo desenvolvimento e reportar protocolo distinto. Resultados aninhados não independentes. Qualquer revisão após revelação exige novo bloco não utilizado ou rótulo exploratório. Esta precisão do desenho requer aceite focalizado, não aprovação presumida.
Detectabilidade: para cada gerador G, N, efeito delta e comparação A/B, D=P_G(log BF_A/B>=ln10); R=P_G(log BF_A/B<=-ln10); U=1-D-R. Sob B, D é falso alarme; sob A, R é decisão errada. Para controles com outros geradores, reportar frequências sem chamar automaticamente poder. Estimar por proporções de replicações independentes, erro padrão sqrt(p_hat(1-p_hat)/Rsim), intervalo binomial inclusive extremos. Controle simétrico delta em (-.5,.5), incluir zero, sinais e magnitudes em grade pré-fixada por ganho ideal; outros controles calibrados por magnitude própria, inclusive identidade com paridade nula. Número de replicações definido por precisão Monte Carlo e orçamento antes de executar; registrar seed, regra conjunta entre escalas/modelos, falso alarme global de qualquer declaração e inconclusão. Não impor poder de 80%. Nenhuma simulação nesta etapa.

## Decisão final de encerramento científico — 18/12/2026
O responsável aprovou explicitamente a política de validação e a simplificação da revisão. D00-02: seleção e calibração exclusivamente com controles sintéticos; congelar famílias, priors, métricas, escalas e regras antes da avaliação empírica; manter avaliação cronológica 60/20/20 por escala sem realimentação de resultados para seleção; inclusão de teste menor no treino maior somente como operação mecânica pré-especificada; resultados aninhados dependentes; mudanças após revelação são exploratórias ou exigem novo teste. Revisão independente nas decisões críticas; correções de parecer podem ser verificadas pelo executor, com limitação registrada. E00 e E01 científicas encerradas pelo responsável, E01 exclusivamente didática. Não equivale a parecer independente favorável sobre HEAD final nem altera estados editoriais T02.6. E02 científica autorizada para próxima conversa, sem merge, sem custo adicional e sem processamento oneroso.
