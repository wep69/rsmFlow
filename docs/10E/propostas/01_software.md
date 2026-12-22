# Artigo 1. Desenvolvimento e validação do rsmFlow

**Título proposto em inglês:** rsmFlow: a design-aware R workflow for response surface analysis and experimental decision support in agricultural sciences

**Natureza:** artigo de software e metodologia aplicada. **Periódicos potenciais:** Journal of Statistical Software ou Journal of Open Source Software, condicionados à adequação editorial e à revisão das normas vigentes.

## Justificativa e questão científica

A análise de superfícies de resposta demanda decisões conectadas sobre delineamento, especificação do modelo, diagnóstico, predição, região experimental e otimização. O pacote rsm constitui uma referência consolidada para métodos clássicos em R (Lenth, 2009). A contribuição a demonstrar no rsmFlow é a integração rastreável desses passos com seleção hierárquica, blocos fixos, decisão multirresposta, incerteza e saídas de publicação. A novidade comparativa ainda precisa ser estabelecida por revisão sistemática dos recursos disponíveis; a integração, por si só, não prova superioridade.

## Objetivos e hipóteses

Objetivo geral: documentar a arquitetura, a correção numérica e a aplicabilidade da API. Objetivos específicos: comparar os resultados clássicos com referências independentes; verificar invariância à codificação e à ordenação das observações; avaliar contratos de entrada e saída, falhas de estimabilidade, reprodutibilidade e portabilidade; demonstrar o fluxo em uma aplicação agronômica com dados simulados e, se obtidos com autorização, dados reais.

Hipóteses de validação: sob os mesmos modelos, regiões, pesos e parametrizações, coeficientes transformados, predições e extremos devem concordar com referências numéricas dentro de tolerâncias declaradas. O pacote deve detectar condições não estimáveis em vez de retornar resultados aparentemente válidos. Não se propõe testar superioridade por contagem de funcionalidades.

## Métodos e critérios de avaliação

- Comparação de referência: `stats::lm`, `rsm`, cálculo matricial independente da variância de predição e otimização enumerativa de faces para quadráticas em caixas. Comparar resultados apenas quando as convenções de codificação, blocos, erro puro e domínio forem equivalentes.
- Casos de teste: CCD e Box-Behnken, dois e três fatores, superfícies de máximo, mínimo, sela e estacionário externo; modelos com interação, repetições, blocos fixos, perda de ensaios e deficiência de posto. Delineamentos e API preditiva de quatro fatores serão identificados separadamente.
- Desfechos: diferença absoluta e relativa, taxa de falha, estabilidade da decisão, disponibilidade de intervalos, tempo e memória. Tolerância numérica inicial de 1e-7 para quantidades em escala comparável, com critério relativo para escalas maiores e justificativa por problema. Não usar tolerância para mascarar diferenças conceituais.
- Validação de software: instalação limpa, testes testthat, R CMD check --as-cran, exemplos, 12 vinhetas, exportadores e Shiny, em Windows e, quando disponível, Linux. Registrar versões, warnings e arquivos de sessão. A documentação e interface devem indicar explicitamente restrições e dependências opcionais.

## Estrutura e entregáveis do manuscrito

Introdução e comparação de escopo; formulação e contratos estatísticos; arquitetura; validação numérica e computacional; estudo de caso; limitações e disponibilidade. Tabela 1: matriz de funcionalidades e diferenças de definição. Tabela 2: casos de referência e erros numéricos. Figura 1: arquitetura do fluxo. Figura 2: contornos com pontos observados e região viável. Figura 3: exemplo multirresposta com incerteza marginal. Anexar código, dados licenciados, ambiente e logs.

## Evidência existente e condições de submissão

O snapshot 10D contém 116 exportações, 177 testes preparados e 12 fontes de vinhetas. As auditorias anteriores são estáticas ou independentes em Python; não comprovam a instalação nem a execução do pacote R. O artigo deve incorporar resultados reais dos testes, comparações externas, revisão da documentação e registro de limitações. Não atribuir autoria nem ordem de autores antes de confirmar contribuições, aprovação e responsabilidades.

## Referência essencial

Lenth, R. V. (2009). Response-Surface Methods in R, Using rsm. Journal of Statistical Software, 32(7), 1–17. https://doi.org/10.18637/jss.v032.i07
