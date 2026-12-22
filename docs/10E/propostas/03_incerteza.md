# Artigo 3. Incerteza e estabilidade dos ótimos

**Título proposto em inglês:** Bootstrap uncertainty and stability of constrained technical, economic and multiple-response optima in agricultural experiments

**Natureza:** investigação metodológica de inferência e decisão. **Periódicos potenciais:** Biometrics ou Journal of Agricultural, Biological and Environmental Statistics, sujeitos à contribuição efetivamente demonstrada.

## Justificativa e questão científica

A distribuição amostral da localização do ótimo pode ser não regular quando a Hessiana é quase singular, o ótimo está na fronteira ou existem múltiplos maximizadores. Intervalos marginais percentis não são conjuntos simultâneos para o vetor de fatores. Wan et al. (2016) fornecem uma referência para investigar conjuntos de confiança de níveis ótimos. A questão é como a geometria, a variância residual, a escolha do modelo, a dependência entre respostas e os preços modificam cobertura, disponibilidade e qualidade da decisão.

## Objetivos e hipóteses

Avaliar a cobertura e a largura de intervalos para as coordenadas e os valores dos ótimos; identificar situações em que a distribuição se concentra na fronteira; investigar métodos alternativos para erros heterocedásticos e soluções não únicas; estudar sensibilidade econômica e decisões multirresposta preservando a dependência observada. H1: intervalos percentis podem apresentar cobertura inadequada em fronteiras, baixa curvatura e heterocedasticidade. H2: reseleção pode alterar a distribuição amostral, sem garantia de corrigir cobertura. H3: reamostragem conjunta pode preservar relações entre respostas que seriam perdidas com reamostragem separada; isso não assegura cobertura conjunta nominal.

## Métodos (protocolo ADEMP)

Aims e estimands: máximo técnico da média, máximo de receita líquida sob preços especificados, coordenadas únicas ou conjunto de maximizadores, valor ótimo e perda de decisão. Para múltiplas respostas, declarar pesos, transformações e restrições; para preço fixo, manter unidades monetárias consistentes. Diferenciar confiança sobre a média de predição de uma observação futura.

Data-generating mechanisms: utilizar os 32 cenários da 09D como base, expandindo para curvatura próxima de zero, empates, fronteiras, selas e respostas correlacionadas. Incluir homocedasticidade e heterocedasticidade, delineamentos com diferentes orçamentos e blocos quando a reamostragem respeitar a unidade experimental. Fixar regiões e obter a verdade por solução analítica, enumeração de faces ou verificação independente; não usar uma solução pontual arbitrária como verdade quando há empate.

Methods: residual, paramétrico e pares, modelo completo, fórmula selecionada fixa e reseleção em cada réplica. Investigar wild bootstrap, conjuntos de confiança para ótimos e métodos simultâneos como extensões a implementar e validar, não recursos já certificados. Usar BCa apenas nas condições sustentadas pelo método e pela estimabilidade do jackknife; não pressupor validade na fronteira. Para respostas correlacionadas, reamostrar vetores/resíduos por unidade, não nutrientes ou respostas isoladamente. Não utilizar bootstrap IID em presença de dependência não modelada.

Performance: cobertura condicional entre intervalos disponíveis e sucesso incondicional sobre todas as simulações, largura, viés, RMSE, frequência de fronteira, indisponibilidade, perda de decisão e custo. Avaliar cobertura marginal e simultânea separadamente. Definir antes da execução margens aceitáveis por estimando e cenários; relatar erro Monte Carlo. Pela aproximação binomial, 2.000 conjuntos independentes dão erro Monte Carlo de aproximadamente 0,00487 sob cobertura 0,95; usar piloto e precisão para ajustar M. Começar com 1.999 réplicas por conjunto para avaliação confirmatória e analisar sensibilidade a B; B não substitui M (Morris et al., 2019).

## Resultados planejados e evidência existente

Tabela 1: geradores e geometria verdadeira. Tabela 2: cobertura, disponibilidade e largura por cenário e estimando. Figura 1: cobertura e erro Monte Carlo com linha nominal. Figura 2: distribuição das coordenadas e massa na fronteira. Figura 3: sensibilidade de ótimos econômicos aos preços. Figura 4: regiões ou conjuntos de confiança multirresposta após validação. Anexar dados simulados, código e falhas.

O piloto 09D em Python avaliou 1.280 conjuntos, 509.440 réplicas e 17.920 registros de intervalos, somente para o quadrático completo e bootstrap residual/paramétrico. A auditoria 09E identificou 330 de 448 combinações com cobertura inferior a 95%; a proporção não constitui teste formal de subcobertura, e o piloto tem apenas 40 conjuntos por cenário. Nenhuma superioridade inferencial está demonstrada. A reseleção, pares, métodos conjuntos e alternativas inferenciais ainda requerem avaliação em R e estudos confirmatórios.

## Referências essenciais

Wan, F., Liu, W., Bretz, F., & Han, Y. (2016). Confidence sets for optimal factor levels of a response surface. Biometrics, 72(4), 1285–1293. https://doi.org/10.1111/biom.12500

Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation studies to evaluate statistical methods. Statistics in Medicine. https://doi.org/10.1002/sim.8086
