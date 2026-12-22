# rsmFlow 0.3.0.9001: fase 02A

## Escopo e decisões
Base: rsmFlow 0.3.0.9000, snapshot do turno anterior. O núcleo novo permanece limitado a 2–3 fatores, OLS gaussiano sem pesos e blocos fixos aditivos. A API legada permanece em coordenadas de análise. `coding="auto"` codifica a partir dos limites em unidades de entrada (ou dos dados completos); em múltiplas respostas usa uma única codificação derivada da região comum. A alternativa é fornecer `list(center=...,scale=...)`. Custos na otimização permanecem em unidades de análise; para custos originais, ajuste em unidades naturais ou transforme os custos e interprete as coordenadas decodificadas. O intercepto econômico pode mudar por uma constante. Não há conversão implícita de coordenadas para otimização.

## Alterações
- `R/polynomial_contracts.R`: três novas funções públicas: `rsm_predict_original`, `rsm_polynomial_coefficients`, `rsm_polynomial_anova`. Transformação afim de coeficientes e covariância, incluindo termos induzidos e contrastes de blocos; ANOVA sequencial e parcial.
- `R/polynomial_workflow.R`: integração da codificação, dos limites originais, da ANOVA por componentes, da validação de nomes, e captura de erros por resposta.
- `R/design.R`: validação de centro/escala, alinhamento por nomes, bloqueio de dupla codificação, remoção do atributo na decodificação.
- `R/fit.R`: identidade exata das condições experimentais e decomposição residual por modelo de médias de células e blocos fixos, com verificação de aninhamento e registro de graus de liberdade, mesmo quando não há teste F válido. A disponibilidade da decomposição e do teste são distintas. A definição de erro puro depende de independência, homocedasticidade e aditividade de blocos; a referência pode incluir interação bloco × tratamento.
- `R/canonical.R`: identificação dos termos por expressões, sem remover espaços de nomes de fatores.
- `R/utils.R`: modelos com codificações incompatíveis não podem ser combinados no domínio comum.
- `man/`, `NAMESPACE`, `DESCRIPTION`, `NEWS.md`: atualização manual e comentários roxygen para as APIs adicionadas. Regeneração roxygen2 ainda não executada.
- `tests/testthat/test-polynomial-contracts.R`: seis novos casos de teste, não executados.
- `vignettes/08-agronomic-polynomial-workflow.Rmd`: novo exemplo de codificação e ANOVA; não renderizado.

## Contratos científicos
ANOVA sequencial: blocos, primeira ordem, interações de dois fatores, quadrático puro, resíduo e total corrigido. A ordem importa em delineamentos não ortogonais. Testes parciais comparam o modelo ajustado com a exclusão do componente; podem violar hierarquia e não são regras de seleção. A inferência permanece condicional ao modelo selecionado. Coeficientes em unidades naturais podem perder precisão em regiões muito deslocadas; predições devem preferir o ajuste codificado. Identidade exata de níveis não agrega valores próximos: harmonize nominalmente e documente a harmonização antes do ajuste.

## Artigo complementar e auditoria independente
Aftab, M.; Ahmad, T.; Nawaz, T. (2026). Novel Response Surface Designs and LASSO-Regularized Neural Network Models for Robust Optimization With Limited Data. Quality and Reliability Engineering International, 42, 4240–4256. https://doi.org/10.1002/qre.70325. Fonte: PDF disponibilizado pelo usuário. Não redistribuímos o PDF nem os dados originais.

Reajuste independente OLS quadrático completo (15 parâmetros) com os 32 ensaios de cada apêndice, páginas PDF 14–17, sem seleção, pesos ou blocos. Nas páginas 14, 15 e 17 foram usados os níveis codificados impressos; na página 16, transformação afim dos níveis naturais impressos, centro (7,2,70,50) e escala (2,1,20,20). Nenhum valor foi alterado ou substituído. `aftab_2026_OLS_audit.csv` contém os resultados, com MSE por n e por graus de liberdade. Os quatro R² não coincidem com a Tabela 6; não se conhece a causa. O MSE 0,01130175 da página 14 coincide numericamente com o valor 0,0113 apresentado na Tabela 6 para outro delineamento; isso não prova troca de rótulos. A Tabela 3 indica zero GL de erro puro em S4+½S4+S1, mas o apêndice p.17 contém oito condições repetidas. P.14 informa pontos axiais ±1, enquanto o delineamento esférico teórico para quatro fatores tem raio 2 em codificação fatorial ±1. A região e as escalas precisam ser reconciliadas para comparar métricas de informação. P.16 fornece níveis naturais arredondados e não confirma todos os níveis teóricos; não corrigimos o apêndice. Os resultados não serão usados como oráculos definitivos até esclarecimento.

Os sete delineamentos de quatro fatores, E/ID/N, FDS/VDG de diferenças e rede neural L1 serão tratados em fases de delineamento e metamodelagem. A rede de quatro entradas, três neurônios e uma saída tem 15 pesos e, com vieses usuais, 19 parâmetros. Comparações devem separar réplicas por condições experimentais, usar partições comuns e ajuste de penalidade interno. Não há reprodução da ANN do artigo nesta fase. A Tabela 6 não é uma comparação externa pareada inequivocamente documentada. Os gráficos nas páginas 7–9 motivam avaliação em regiões comuns, sem transferir rankings de um domínio para outro.

## Verificação e reprodução
- `scripts/benchmarks/audit_aftab_2026.py`: extração local com pdftotext e cálculo OLS via NumPy/SciPy; os quatro casos foram executados.
- `scripts/benchmarks/validate_phase02a_math.py`: transformação de base, coeficientes, covariância, predição e ANOVA para k=2 e k=3; executado independentemente do R. JSON com erros absolutos em `math_validation.json`.
- `static_validation.json`: inventário e checagem lexical limitada de delimitadores/strings. Não é parse do R.
- R/Rscript ausentes; instalação, testthat, roxygen2, renderização das vinhetas e R CMD check não executados. Validação local: no diretório raiz do código-fonte, `Rscript --vanilla scripts/VALIDATE_MODERNIZATION.R`. Verificar logs, NOTES e testes. Não promover à versão 1.0.0.

## Próxima fase 02B
Completar diagnóstico e estabilidade: VIF por termo/blocos, condicionamento da matriz, pontos de alta alavancagem, PRESS por observação e validação cruzada agrupada por condições, teste de erro puro em desenhos com estruturas de erro diferentes e verificações numéricas contra rsm. Garantir invariância em unidades originais e codificadas. Depois avançar para seleção hierárquica multi-resposta e incerteza.
