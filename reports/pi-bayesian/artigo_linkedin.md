# O que dez milhões de dígitos de π ensinam sobre evidência bayesiana

Se cada dígito aparece aproximadamente 10% das vezes, estamos diante de um processo independente? Não necessariamente. Frequências descrevem uma distribuição marginal; a ordem dos elementos pode carregar uma estrutura que a contagem isolada apaga.

Foi essa diferença que motivou o estudo de π. Os decimais são determinísticos, não uma amostra aleatória de constantes. No sentido epistemológico de Jaynes, a probabilidade expressa nossa incerteza sob modelos explícitos da sequência, não uma aleatoriedade física atribuída a π.

## Dos dados aos modelos

Gerei os decimais em R com MPFR, verifiquei os hashes de prefixos de 10 mil, 100 mil, um milhão e dez milhões e preservei a ordem. Fontes externas serviram de confronto, sem redistribuição de arquivos brutos. A exploração inicial usou apenas 6000 posições: 1460 de 2964 transições com anterior par tiveram próximo dígito par; para anterior ímpar, 1505 de 3035. As duas frequências próximas não resolvem a questão.

Comparei quatro hipóteses: M00, uniforme independente; M01, probabilidades livres sem contexto; M02-P, condicionada à paridade anterior; M02, condicionada ao dígito anterior. São, respectivamente, zero, nove, dezoito e noventa parâmetros livres.

Com n_gj transições do contexto g para o dígito j, cada linha recebe uma prior Dirichlet simétrica de parâmetro a. A likelihood ordenada é o produto de θ_gj elevado a n_gj. A posterior continua Dirichlet, somando a às contagens; a previsão do próximo dígito é (n_gj+a)/(n_g+10a). Em R, foi literalmente calculada pela função:

```r
pm <- function(z,a) (z+a)/(rowSums(z)+10*a)
```

A integração analítica da likelihood com a prior fornece a evidência marginal. Não precisei de MCMC; para contrastes e informação mútua, usei draws diretos da posterior por normalização de gammas. Stan User's Guide foi referência técnica, não um ajuste Stan empírico. A comparação foi repetida nas quatro priors congeladas a=0,5, 1, 10 e 50, não escolhidas a posteriori.

## O que os resultados dizem

No prefixo de dez milhões, o zero aparece 999.440 vezes e o quatro 1.001.093 vezes. Sob M01, com a=1, a probabilidade do zero estimada no treino tem média posterior 0,0999127; intervalo de credibilidade de 95% [0,0996729; 0,1001528].

Já sob M02-P, no prefixo completo, o contraste posterior entre a chance de um próximo par dado anterior par e dado anterior ímpar tem média 0,0006000, intervalo de credibilidade de 95% [−0,0000191; 0,0012324] e probabilidade posterior de sinal positivo de 97,08%. É tentador dizer que temos 97% de probabilidade de dependência. Mas essa probabilidade é condicionada ao modelo que admite o contraste. Não é a probabilidade posterior de que esse modelo seja verdadeiro.

A evidência responde a outra pergunta. Na maior escala e a=1, os logaritmos naturais dos fatores de Bayes frente ao uniforme são −61,58 para M01, −113,00 para M02-P e −481,65 para M02. Em todos os 24 pares-escala, as quatro priors favorecem o denominador, menos flexível em cada comparação. Essa comparação da evidência usa todo o prefixo, inclusive o teste, de forma retrospectiva e pré-especificada. A flexibilidade tem custo na evidência marginal.

## Prever não é o mesmo que explicar

Reservei treino, validação e teste cronológicos de 60%, 20% e 20%. Os prefixos são aninhados, não replicações independentes: o treino de uma escala maior pode incluir o teste de uma menor. O protocolo foi congelado antes dos testes, sem seleção por resultados ou realimentação entre escalas. No teste máximo de dois milhões de alvos, M02-P versus M01 ganhou no score logarítmico da identidade do próximo dígito cerca de 1,16×10⁻⁶ bit por alvo no protocolo congelado e 1,21×10⁻⁶ no online, para a=1. Ganho de identidade foi negativo na validação em ambos. Um pequeno ganho observado não implica uma explicação universal, nem é taxa de acerto.

A regra confirmatória exigia evidência marginal robusta, cobertura, adequação e ganho de identidade em ambos os protocolos e todas as priors. Nos seis geradores nulos sintéticos fixados, houve zero falsos alarmes BF+ robustos em 80 trajetórias independentes por gerador (480 no total); o evento de falso alarme foi definido por gerador e família de comparações. O limite superior do intervalo binomial bilateral de 95% foi de 4,51% por gerador: não é simultâneo nem garantia universal. Nenhuma comparação empírica satisfez a conjunção completa. O PPC de 399 trajetórias e oito discrepâncias não apontou flags na janela de 2000 alvos de validação, sem validar toda a sequência.

## A resposta permanece delimitada

Para os prefixos e modelos de primeira ordem investigados, o modelo uniforme recebeu a evidência relativa. A conclusão não é que π seja normal, que todos os dígitos sejam independentes, nem que estruturas de periodicidade, ordem superior ou regimes estejam ausentes. Essas alternativas não foram testadas nesta rodada. Detectabilidade também não é garantida; controles fortes puderam ser vetados pela adequação mesmo com evidência e ganho favoráveis.

A implementação em R foi executada em R 4.5.1, Rmpfr 1.1-3 e gmp 0.7-5.1; o protocolo completo demorou 79,349 segundos no runner registrado. A auditoria posterior verificou o resumo persistido sem refazer a inferência. [Código e registros](https://github.com/riscotta/bayes-stan-r/pull/93) contêm a fonte, os hashes, a formulação, as regras e o relatório; a reprodução integral independente e a homologação editorial permanecem distintas da execução observada.

O aprendizado mais importante não está em provar que um número irracional é aleatório. Está em reconhecer os limites de uma pergunta estatística: uma posterior condicional, um fator de Bayes e um score preditivo são objetos diferentes. Quando esses objetos dão indicações diferentes, o papel da análise é explicitar a diferença, não escolher retrospectivamente a história mais interessante.
