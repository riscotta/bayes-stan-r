# π: frequência uniforme não é independência

Dez milhões de dígitos de π. A frequência de cada um está muito próxima de 10%. Mas isso não basta para dizer que o próximo dígito independe do anterior.

Comparei quatro modelos bayesianos: uniforme, distribuição livre de dígitos, distribuição condicionada à paridade anterior e distribuição condicionada à identidade anterior. O protocolo foi congelado antes dos testes cronológicos e aplicado em quatro prefixos e quatro priors.

Na maior escala, com a=1, o modelo condicionado à paridade anterior obteve um pequeno ganho local em relação ao modelo de frequências livres: cerca de 0,00000116 bit por alvo na previsão da identidade do próximo dígito, no protocolo congelado. Entretanto, a evidência marginal favoreceu os modelos mais simples, e nenhuma comparação satisfez o critério confirmatório conjunto.

O resultado não prova que π seja normal nem que não exista uma estrutura de ordem superior. Mostra algo mais específico: neste recorte, nos modelos investigados e com as regras adotadas, o ganho observado não sustenta uma afirmação confirmatória de dependência.

Uma lição de inferência bayesiana: posterior de um efeito, evidência entre modelos e desempenho preditivo são perguntas diferentes. Confundi-las é transformar uma observação interessante em conclusão que os dados não autorizam.

Código R, protocolo e relatório: https://github.com/riscotta/bayes-stan-r/tree/main/scripts/pi-bayesian (estudo integrado ao repositório; ressalvas científicas e editoriais preservadas).
