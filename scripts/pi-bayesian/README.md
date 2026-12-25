# pi-bayesian — dígitos de π

**Classe:** Estudo aplicado (registro editorial posterior ao corte de 12/11/2026).

- **Pergunta:** quais estruturas probabilísticas de primeira ordem, se houver, recebem evidência e melhoram a previsão nos prefixos decimais finitos de π? Ver pergunta e estimandos aprovados no [contrato científico](CONTRATO.md).
- **Objeto:** dígitos decimais ordenados, zero par; prefixos 10^4–10^7, sem inferência sobre normalidade infinita.
- **Dados:** geração matemática própria em R/MPFR; `pi_bayesian_generated`, `pi_bayesian_angio` e `pi_bayesian_pilookup` no [inventário de proveniência](../../data/DATA_PROVENANCE.csv). Escopo data/raw/pi-bayesian/; nenhum bruto versionado; fontes externas somente para confronto, direitos de redistribuição não homologados.
- **Método:** M00/M01/M02-P/M02; evidência marginal, previsão cronológica e calibração sintética; R e Stan. Nenhum ajuste empírico declarado. Workflows E02 de preflight, smoke Stan e recursos: [preflight](../../.github/workflows/pi-bayesian-e02.yml), [Stan](../../.github/workflows/pi-bayesian-e02-stan.yml), [recursos](../../.github/workflows/pi-bayesian-e02-resources.yml).
- **Estado:** acompanhar [estado vigente](ESTADO_ATUAL.md); E00–E02 científicas encerradas no escopo em 22/12/2026, E03 integridade científica encerrada no escopo, E04 científica encerrada no escopo de construção estrutural verificada em 22/12/2026; E05 encerrada cientificamente apenas no recorte 1–6000; E06 congelada e encerrada no escopo revisado (D06-02); E07 aberta para implementação/verificação do executor; sem resultado empírico ainda. T02.6 editorial distinto.
- **Resultados:** viabilidade operacional E02 demonstrada; evidências e limites no [diário](DIARIO_EVIDENCIAS.md). E03: integridade canônica/posicional de quatro prefixos verificada pelo [workflow E03](../../.github/workflows/pi-bayesian-e03.yml), sem revelar valores ou estatísticas do alvo. E04: [workflow de base analítica](../../.github/workflows/pi-bayesian-e04.yml) verificou construção efêmera e agregação, sem ajuste empírico. E05: [exploração restrita](../../.github/workflows/pi-bayesian-e05.yml) 1–6000 verificada no [run 51165000061](https://github.com/riscotta/bayes-stan-r/actions/runs/51165000061), sem testes finais. Nenhum resultado inferencial, N3/N4 ou licença homologada.
- **Limites:** dependência entre prefixos, cobertura condicional de contextos, custo e escala restritos; 10^8 e demais modelos condicionais. Sem merge, gasto adicional ou execução onerosa não autorizada.
- **Responsável:** Ricardo Scotta. Revisão editorial independente ainda pendente.

[Workflow E06-QA](../../.github/workflows/pi-bayesian-e06-qa.yml): validação focal sintética pré-registrada de nulos condicionais e testes adversariais; resultado a consultar no diário. Não é análise empírica.

## Reprodução e continuidade

Não há execução empírica autorizada antes da verificação do executor. O teste sintético E07 é `Rscript scripts/pi-bayesian/e07_test.R` (R 4.5.1, sem π); o [workflow E07](../../.github/workflows/pi-bayesian-e07-check.yml) executa controles focais e um benchmark representativo de 10^7, não recalibração. Seeds e critérios dos controles e do protocolo prospectivo estão pré-fixados no contrato. Os workflows E02 são testes de viabilidade e o E03 é auditoria de integridade com código R independente de download de dígitos; o E04 constrói a base analítica em memória e verifica invariantes; o E05 explora apenas 1–6000; nenhum é reprodução integral do estudo. Consultar o contrato e o estado atual antes de qualquer execução; não disparar os testes de viabilidade novamente sem necessidade. O registro T06.1 é inventário N1, não homologação editorial integral ou de dados.

E07: o [executor conjugado](e07_executor.R) usa as regras congeladas da E06, sem Stan científico adicional. Verificação e estimativa de custo devem anteceder qualquer avaliação empírica; saídas agregadas somente após conclusão de todas as escalas.
