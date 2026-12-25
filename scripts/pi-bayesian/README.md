# pi-bayesian — dígitos de π

**Classe:** Estudo aplicado (registro posterior ao corte histórico de 33 unidades).

- **Pergunta:** quais estruturas probabilísticas de primeira ordem recebem evidência e melhoram a previsão nos prefixos decimais finitos de π? [Contrato científico](CONTRATO.md).
- **Objeto:** dígitos decimais ordenados, zero par, quatro prefixos aninhados 10^4–10^7; estimandos de frequência, contraste condicional, informação mútua, BF e ganho preditivo.
- **Dados:** geração matemática própria em R/MPFR; `pi_bayesian_generated`, `pi_bayesian_angio` e `pi_bayesian_pilookup` no [inventário de proveniência](../../data/DATA_PROVENANCE.csv). Nenhum bruto versionado; fontes externas para confronto, direitos de redistribuição não homologados.
- **Método:** M00/M01/M02-P/M02, Dirichlet simétrica a=.5,1,10,50, evidência marginal exata, previsão cronológica e calibração sintética. R conjugado e draws diretos; Stan apenas referência técnica e smoke de infraestrutura.
- **Estado:** E00–E09 encerradas nos respectivos escopos científicos (E05 somente 1–6000; E06 congelada D06-02); E10 consolidação final com [parecer QA](../../reports/pi-bayesian/QA-E10-20261225.md) e ajustes incorporados; integração documental validada pela [CI 51859663731](https://github.com/riscotta/bayes-stan-r/actions/runs/51859663731) (3/3 SUCCESS no SHA `cb6b57fbdeb6da6b47b3dedbe6b7417a5f70458f`); sem nova ciência. Merge autorizado condicionalmente; gate de revisão distinta ainda não comprovado. [Estado vigente](ESTADO_ATUAL.md) e [T02.6 por etapa](../../reports/pi-bayesian/estados_e00_e10.md), sem promoção editorial independente.
- **Resultados:** 24/24 pares-escala favorecem o modelo menos complexo em todas as priors; zero conjunções confirmatórias. Pequeno ganho local M02-P/M01 na maior escala; não evidência confirmatória de dependência. [Relatório](../../reports/pi-bayesian/relatorio_cientifico.md), [resumo RDS](../../reports/pi-bayesian/e07-summary.rds), [diário](DIARIO_EVIDENCIAS.md).
- **Limites:** resposta parcial, prefixos dependentes, nenhuma conclusão sobre normalidade infinita, estruturas de ordem superior ou independência universal. N2 auditado; execução E07 única observada, não reprodução integral N3/N4; sem merge/publicação/gasto adicional autorizado.
- **Responsável:** Ricardo Scotta. Parecer focal em contexto separado favorável com ajustes incorporados; homologação independente T02.6 permanece pendente.

## Reprodução

A partir da raiz, com R 4.5.1, leitura do resumo sem novos cálculos científicos:

```bash
sha256sum reports/pi-bayesian/e07-summary.rds
Rscript -e 'x <- readRDS("reports/pi-bayesian/e07-summary.rds"); print(x$results[[4]]$marginal_N); print(x$results[[4]]$log_evidence)'
```

SHA256 esperado: `8bd33827606793f4b9d0836ddb9671ffde56daf74936f8eb11c9625f0d41e3c2`. [E08 resumo](../../.github/workflows/pi-bayesian-e08-summary.yml) e [run 51853016339](https://github.com/riscotta/bayes-stan-r/actions/runs/51853016339): integridade, checagens diagnósticas, tolerância 10⁻⁸ e MCSE ≤ .005; nenhuma reestimação. [E07 execução](../../.github/workflows/pi-bayesian-e07-empirical.yml) e [run 51850012490](https://github.com/riscotta/bayes-stan-r/actions/runs/51850012490): geração e verificação dos quatro hashes, R 4.5.1, Rmpfr 1.1-3, gmp 0.7-5.1, 79.349 s; saída RDS somente agregada. O comando integral é o bloco R literal no workflow, com dependências e teto de 120 s, não repetir sem autorização. [Executor](e07_executor.R), [teste sintético](e07_test.R), entrada de teste `Rscript scripts/pi-bayesian/e07_test.R` (inclui benchmark máximo, não necessário para ler resumo). Sementes determinadas pelo protocolo no executor. [E07 check](../../.github/workflows/pi-bayesian-e07-check.yml); [E06 QA](../../.github/workflows/pi-bayesian-e06-qa.yml). E02 [preflight](../../.github/workflows/pi-bayesian-e02.yml), [Stan](../../.github/workflows/pi-bayesian-e02-stan.yml), [recursos](../../.github/workflows/pi-bayesian-e02-resources.yml); [E03](../../.github/workflows/pi-bayesian-e03.yml), [E04](../../.github/workflows/pi-bayesian-e04.yml), [E05](../../.github/workflows/pi-bayesian-e05.yml). As verificações históricas não equivalem à repetição integral.

## Comunicação

[Relatório científico](../../reports/pi-bayesian/relatorio_cientifico.md) · [fonte Quarto](../../reports/pi-bayesian/relatorio_cientifico.qmd) · [post](../../reports/pi-bayesian/post_linkedin.md) · [artigo](../../reports/pi-bayesian/artigo_linkedin.md). Textos preparados, publicação externa não autorizada.
