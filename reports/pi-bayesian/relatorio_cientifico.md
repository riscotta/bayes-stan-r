# Dígitos de π: evidência bayesiana e previsão de primeira ordem

**Ricardo Scotta — 25/12/2026.** Relatório científico E10, primeira rodada, base editorial `3d1bf93b426bbdbdf47a952ec33899a6f9f1b3fb`. Resultados observados E07–E08 e conclusão E09 aprovada no escopo. Não é prova de normalidade; não é nova inferência. [Contrato](../../scripts/pi-bayesian/CONTRATO.md) · [Diário](../../scripts/pi-bayesian/DIARIO_EVIDENCIAS.md) · [Estado](../../scripts/pi-bayesian/ESTADO_ATUAL.md).

## 1. Pergunta, dados e estimandos

A frequência próxima de 10% por dígito é compatível com uniformidade, mas não identifica independência. Investigamos se a distribuição do próximo dígito muda com a paridade ou identidade do anterior, se a mudança recebe evidência marginal e se melhora previsão cronológica. π é determinístico; a incerteza é epistemológica, condicional a modelos da sequência (Jaynes, *Probability Theory: The Logic of Science*). Não há amostra aleatória de constantes.

Os dados são decimais após o separador, sem o 3 inicial, gerados em R/MPFR com precisão de guarda e verificação dos quatro hashes canônicos E03. Angio e PiLookup serviram para confronto anterior; direitos de redistribuição externa não homologados, nenhum bruto incluído. Ver [proveniência](../../data/DATA_PROVENANCE.md) e [workflow empírico](../../.github/workflows/pi-bayesian-e07-empirical.yml).

| N | Treino (posições) | Validação | Teste |
|---:|---:|---:|---:|
| 10.000 | 6.000 | 2.000 | 2.000 |
| 100.000 | 60.000 | 20.000 | 20.000 |
| 1.000.000 | 600.000 | 200.000 | 200.000 |
| 10.000.000 | 6.000.000 | 2.000.000 | 2.000.000 |

Exploração E05 restrita às posições 1–6000, excluída a união dos testes: frequências dos dígitos 0–9 = 557, 626, 594, 572, 613, 622, 619, 606, 582, 609. Entre 5999 transições, anterior par: 1460 próximos pares e 1504 ímpares; anterior ímpar: 1505 pares e 1530 ímpares. A diferença descritiva foi cerca de −0,0033. Isso motiva distinguir o alvo identidade do alvo paridade, sem escolher prior/modelo com testes. No estudo final as escalas são prefixos aninhados; o treino maior pode conter o teste menor, mas não houve seleção nem feedback entre escalas. A avaliação usa posições em ordem, condicionada ao primeiro dígito observado; para treino são 0,6N−1 transições, para validação/teste 0,2N cada (fronteira atribuída ao alvo).

## 2. Modelos e cálculo bayesiano

Defina x_t ∈ {0,…,9}, g(x) como contexto, n_gj como contagem ordenada das transições para j e n_g = Σ_j n_gj. Zero é par.

| Modelo | Contexto g | Parâmetros livres |
|---|---|---:|
| M00 | nenhum; P(x_t=j)=0,1 | 0 |
| M01 | único, probabilidades livres | 9 |
| M02-P | paridade anterior | 18 |
| M02 | identidade anterior | 90 |

Cada linha livre tem prior Dirichlet(a,…,a), independente das demais; a ∈ {0,5; 1; 10; 50}, quatro análises co-primárias. Likelihood condicional ao primeiro dígito: L(θ)=∏_g∏_j θ_gj^{n_gj}; **sem coeficiente multinomial**, pois a observação é a sequência. A posterior é Dirichlet(n_g0+a,…,n_g9+a); média preditiva (n_gj+a)/(n_g+10a). A marginal de θ_gj é Beta(n_gj+a,n_g−n_gj+9a); para paridade, Beta(n_g,par+5a,n_g,ímpar+5a).

A evidência exata por linha é Γ(10a)/Γ(n_g+10a) ∏_j Γ(n_gj+a)/Γ(a). M00 tem log-evidência −(N−1) log(10). BF compara evidências integrais, não máximos de likelihood: acomoda ajuste e volume prévio. Probabilidade posterior de modelo exigiria probabilidades prévias de modelos, não adotadas como resposta primária.

Previsão congelada usa médias posteriores no início do bloco; online atualiza apenas alvos já revelados no protocolo predeterminado. Score é média de log₂ da probabilidade do alvo realizado. Para a identidade online, telescopagem da evidência; para paridade, marginal Beta em cada contexto, usando cinco categorias somadas por classe. Reportar diferenças em bits/alvo, não porcentagem de acerto. O verdadeiro código R em [e07_executor.R](../../scripts/pi-bayesian/e07_executor.R) implementa:

```r
loge <- function(z,a) sum(lgamma(10*a)-lgamma(rowSums(z)+10*a)+rowSums(lgamma(z+a)-lgamma(a)))
ev <- function(z,a) c(-sum(z)*log(10),vapply(rows(z),loge,numeric(1),a=a))
pm <- function(z,a) (z+a)/(rowSums(z)+10*a)
```

`cts` constrói a matriz 10×10 de transições; `rows` agrega por contexto; `scores` e `block_scores` calculam scores e dez blocos ponderados por número de alvos; `scale_compute` fixa fronteiras, calcula e armazena resumos. `theta_draws` normaliza gammas independentes para os contrastes e MI; duas amostras de 10.000 draws por célula, sementes determinísticas de escala/modelo/prior/recorte no executor. Sem cadeia MCMC: R-hat, ESS de cadeia e divergências não se aplicam. Stan User's Guide 2.40 é referência técnica para modelagem, checagem preditiva e identificação; a conjugação torna Stan desnecessário no ajuste científico (smoke de infraestrutura não é ajuste de π).

## 3. Protocolo congelado, calibração e diagnóstico

[D06-02](https://github.com/riscotta/bayes-stan-r/commit/c9ae4d1d94797cc57fb0ca06d591cc3283b043e7): forte BF+ se BF≥10 em todas as quatro priors, forte BF− se BF≤0,1 em todas, com margem numérica de 10⁻⁶ no log no executor. Declaração confirmatória requer BF+, cobertura e adequação dos dois modelos em todas as priors e ganho de identidade positivo nos dois protocolos de teste em todas as priors. Ganho de paridade é descritivo. Cobertura exige contagem de linha maior que 10a no treino e treino+validação. PPC usa 399 trajetórias, oito discrepâncias, janela de 2000 alvos de validação, p bilateral corrigido (limiar 0,05/8).

Calibração independente E06: seis geradores nulos fixos, 80 trajetórias de 10⁷ por gerador, quatro escalas aninhadas por trajetória. Dois iid (uniforme: qualquer BF+ robusto em seis pares; enviesado: três pares de dependência); quatro M02-P (três simétricos, um assimétrico: BF+ M02/M02-P). Todos 0/80 eventos falsos, limite superior do IC binomial exato bilateral de 95% = 4,506404% por gerador, abaixo de 5%; não simultâneo, não universal e não probabilidade posterior de erro. O evento confirmatório é subconjunto do BF+ calibrado. Os controles positivos fortes +0,05 e identidade podem passar BF e ganho e ser vetados pela adequação dos dois modelos. Não há garantia de poder mínimo; inconclusão não é ausência de efeito.

## 4. Resultados observados

Frequências no prefixo de 10⁷ para 0–9: 999440, 999333, 1000306, 999964, 1001093, 1000466, 999337, 1000207, 999814, 1000040. A posterior de θ₀ sob M01, a=1, no treino máximo tem média 0,099912683, ICred95% [0,099672858; 0,100152762], P(θ₀>0,1)=0,237801. Isso não é uma probabilidade de M00.

| N | ln BF M01/M00 | ln BF M02-P/M00 | ln BF M02/M00 |
|---:|---:|---:|---:|
| 10⁴ | −27,244365 | −49,103155 | −181,40125 |
| 10⁵ | −40,217742 | −70,366231 | −268,75814 |
| 10⁶ | −49,852806 | −92,934319 | −378,15043 |
| 10⁷ | −61,57961 | −112,99768 | −481,64634 |

Valores a=1, ilustrativos, logaritmos naturais (ln BF), usando o prefixo completo, incluindo o teste, para a comparação retrospectiva pré-especificada; não são ajustes preditivos do teste nem seleção de modelo/prior após teste. Nos 24 pares-escala, as quatro priors favorecem fortemente o denominador (modelos ordenados por complexidade), com cobertura e adequação aprovadas; zero conjunções confirmatórias.

No prefixo completo máximo, M02-P a=1: Δ_P = P(par|anterior par) − P(par|anterior ímpar), média 0,000599981, ICred95% [−0,000019079; 0,001232422], P(Δ_P>0)=0,9708. Condicional ao modelo, não P(M02-P|dados). Informação mútua (média posterior em bits, a=1, prefixo completo de cada escala, pesos empíricos de contexto):

| N | M02-P | M02 |
|---:|---:|---:|
| 10⁴ | 0,001198713 | 0,009982356 |
| 10⁵ | 0,000149055 | 0,001277517 |
| 10⁶ | 0,0000112053 | 0,000118349 |
| 10⁷ | 0,00000141591 | 0,000012046 |

MI positiva sob prior contínua não prova dependência: também reflete incerteza e flexibilidade; pesos fixos. No teste de 2 milhões de alvos, M02-P/M01 passou os componentes de ganho em todas as priors. Para a=1:

| Protocolo | Identidade (bits/alvo) | Paridade (bits/alvo) |
|---|---:|---:|
| Congelado | 1,159000943×10⁻⁶ | 6,872724416×10⁻⁷ |
| Online | 1,213705215×10⁻⁶ | 7,388405746×10⁻⁷ |

Ganho de identidade negativo na validação em ambos protocolos; log BF M02-P/M01 no máximo ~−51,4181. Portanto há ganho final local, não declaração confirmatória conjunta. Nenhum flag PPC na janela; MCSE máximo 0,003535534 frente a 0,005, verificações de quantis aprovadas; agregação e diferenças de scores/evidência coerentes a 10⁻⁸. O PPC limitado não valida toda a sequência.

## 5. Resposta e limites

M00 recebe evidência relativa na família especificada para os prefixos finitos; nenhuma estrutura de primeira ordem satisfaz o critério conjunto. A conclusão não implica normalidade de π, inexistência de dependências, mecanismo aleatório nem impossibilidade de previsão por outras estruturas. Periodicidade, ordens superiores, regimes, posição e variáveis latentes não foram executados; exigiriam protocolo novo e teste não utilizado ou classificação exploratória. Não transformar o teste já observado em treino para hipóteses confirmatórias. A resposta ampla é parcial; a primeira rodada foi encerrada com aprovação do responsável.

## 6. Reprodução e evidência

- [Execução E07 51850012490](https://github.com/riscotta/bayes-stan-r/actions/runs/51850012490), commit b5943b4b64e0111a1978dce94df1c98a7e27b9d3, job 160300372533: R 4.5.1, Rmpfr 1.1-3, gmp 0.7-5.1, Ubuntu 24.04; quatro hashes PASS, tempo científico 79,349 s abaixo de 120 s. A entrada exata é o bloco R `Verify canonical input and execute sealed protocol` do YAML E07, precedido pela instalação de versões; `closed(x,out,cap=...)` grava resumos atomicamente, não brutos/draws. Nova execução integral não autorizada nesta etapa.
- [Diagnóstico E08 51853016339](https://github.com/riscotta/bayes-stan-r/actions/runs/51853016339), commit c379a798999ef9c23d8c3b3f0a4f44117b1ada16, job 160310061153: leitura R do RDS e checagens, sem nova inferência. Rotas e tolerâncias estão no [YAML E08](../../.github/workflows/pi-bayesian-e08-summary.yml).
- [Resumo RDS](e07-summary.rds), 957133 bytes, SHA256 `8bd33827606793f4b9d0836ddb9671ffde56daf74936f8eb11c9625f0d41e3c2`. Conferido novamente na E10; somente agregados. A partir da raiz, com R 4.5.1:

```bash
sha256sum -c - <<'EOF'
8bd33827606793f4b9d0836ddb9671ffde56daf74936f8eb11c9625f0d41e3c2  reports/pi-bayesian/e07-summary.rds
EOF
Rscript -e 'x <- readRDS("reports/pi-bayesian/e07-summary.rds"); print(x$results[[4]]$marginal_N); print(x$results[[4]]$log_evidence)'
```

A [fonte Quarto](relatorio_cientifico.qmd) inclui este relatório e extrai tabelas do resumo persistido (não reestima). Renderização opcional com Quarto/R a partir da raiz: `quarto render reports/pi-bayesian/relatorio_cientifico.qmd`; a fonte é entregue, renderização não observada na E10. N1 integridade documental; N2/reconstituição de síntese verificada em E08, auditoria de integridade E10. E07 tem execução única observada, não uma repetição integral N3/N4 certificada. E08 não reexecutou dados, inferência nem PPC. A CI geral valida integração, não ciência. [Parecer QA-E10-20261225](QA-E10-20261225.md) favorável com ajustes editoriais incorporados, sem certificação independente. [T02.6](estados_e00_e10.md) distingue as aprovações científicas da homologação editorial independente. Post e artigo separados: [post](post_linkedin.md), [artigo](artigo_linkedin.md); somente preparados, não publicados.
