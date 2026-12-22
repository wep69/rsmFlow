# Artigo 2. Predição com número limitado de ensaios

**Título proposto em inglês:** Classical response surfaces and regularized metamodels under limited experimental budgets: a paired predictive assessment

**Natureza:** estudo metodológico de simulação e reanálise. **Periódicos potenciais:** Quality and Reliability Engineering International ou Journal of Applied Statistics; seleção final após revisão de escopo e normas.

## Justificativa e questão científica

A regressão quadrática tem interpretação agronômica direta, mas pode apresentar estimabilidade limitada ou viés de aproximação. Aftab, Ahmad e Nawaz (2026) motivam a investigação de delineamentos e redes penalizadas em amostras pequenas. A questão é sob quais geometrias, níveis de ruído e orçamentos a regularização melhora a predição fora das condições de treinamento, e quando a vantagem é insuficiente para compensar a perda de interpretabilidade. A reanálise existente é alternativa à metodologia do artigo, não reprodução integral.

## Hipóteses e desenho ADEMP

A hipótese H1 é que a regularização reduz falhas de estimabilidade e, em situações específicas, o erro preditivo. H2: sob superfície quadrática corretamente especificada e boa informação experimental, a RSM clássica pode ser competitiva. H3: a seleção hierárquica beneficia superfícies esparsas mais do que superfícies fortemente não quadráticas. H4: desempenho preditivo e qualidade de decisão não são equivalentes. As hipóteses são direcionais condicionais, não afirmações de resultados.

Objetivos e estimandos: erro de predição da média verdadeira, erro externo sobre observações, taxa de predição disponível, perda de decisão e custo computacional. Geradores: aproveitar os 160 cenários planejados em 09A/09B; acrescentar comparações com orçamento de ensaios igualado, interações, superfícies quárticas e oscilatórias, erros de variância constante ou variável e perda de ensaios. Blocos e quatro fatores exigem protocolos específicos para métodos que ainda não os suportam. Regiões de treino e teste devem ser declaradas.

Métodos: quadrático completo, seleção hierárquica por F parcial, AIC, AICc, BIC e PRESS, ridge, LASSO polinomial e ANN-L1. Fixar grades de hiperparâmetros e orçamentos de otimização antes do estudo. A validação cruzada aninhada (Varma e Simon, 2006) deve agrupar repetições da mesma condição experimental, com as mesmas partições externas em todos os métodos e pré-processamento estimado apenas no treino. Avaliar também uma malha independente da média verdadeira simulada. Registrar convergência, falhas, sementes e predições individuais. Escolher o número de conjuntos independentes a partir da precisão Monte Carlo de diferenças pareadas, após piloto, conforme Morris, White e Crowther (2019).

## Análise e apresentação

RMSE e MAE por cenário, diferença pareada de RMSE e erro Monte Carlo calculados entre conjuntos independentes, frequência de falhas e cobertura de predição. Reportar métricas em suporte comum separadamente das métricas com cobertura integral. Não tratar folds ou observações como réplicas independentes do desempenho. Para métodos com predição disponível em todos os pontos, estudar perda de decisão apenas depois de implementar e testar um otimizador de metamodelos sob domínio idêntico. Não comparar o melhor valor ajustado de métodos em regiões diferentes.

Tabela 1: cenários ADEMP e orçamento. Tabela 2: métricas com denominadores e falhas. Figura 1: diferenças pareadas com incerteza Monte Carlo. Figura 2: mapas de erro por geometria e tamanho amostral. Figura 3: curvas de desempenho e custo. Figura 4: comparação das decisões (condicionada ao otimizador validado). Anexo: partições, predições, sementes e tuning.

## Evidência existente e pendências

O piloto independente 09B em Python contém 800 conjuntos simulados, 4.800 resultados e dez conjuntos por cenário. Em superfície esparsa, RMSE médio do quadrático completo foi 0,1548 e do AICc 0,1281; isso é exploratório. Na 09C, 128 observações foram reanalisadas em quatro delineamentos; houve cinco falhas externas de OLS, seis ajustes ANN no limite de iteração e 454 de 512 predições válidas entre métodos. As predições individuais não foram preservadas, logo o RMSE não pôde ser recalculado na auditoria 09E. Reexecutar e guardar o nível de observação, comparar no suporte comum e não redistribuir o apêndice do artigo sem permissão. O pacote R ainda não foi executado.

## Referências essenciais

Aftab, M., Ahmad, T., & Nawaz, T. (2026). Novel Response Surface Designs and LASSO-Regularized Neural Network Models for Robust Optimization With Limited Data. Quality and Reliability Engineering International, 42, 4240–4256. https://doi.org/10.1002/qre.70325

Varma, S., & Simon, R. (2006). Bias in error estimation when using cross-validation for model selection. BMC Bioinformatics, 7, 91. https://doi.org/10.1186/1471-2105-7-91

Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation studies to evaluate statistical methods. Statistics in Medicine. https://doi.org/10.1002/sim.8086
