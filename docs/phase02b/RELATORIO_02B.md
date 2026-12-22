# rsmFlow 0.3.0.9002 | Fase 02B

Base: snapshot cumulativo 0.3.0.9001, fase 02A. Objetivo: diagnóstico OLS e predição fora das condições de treinamento. O pacote não foi instalado nem executado em R neste ambiente.

## Alterações

- `R/polynomial_diagnostics.R`: três funções exportadas; VIF/GVIF via SVD, números e índices de condição, proporções de variância, resíduos studentizados, Cook, DFFITS, DFBETAS, PRESS, cobertura e diagnósticos por bloco. Validação cruzada com grupos de condições exatas, fórmula fixa ou reseleção dentro dos treinos, seed restaurada, falhas auditáveis.
- `R/polynomial_workflow.R`: integração dos diagnósticos com `rsm_fit_statistics()`; `R/fit.R`: compartilhamento da chave exata das condições experimentais.
- `man/polynomial_diagnostics.Rd`, `man/polynomial_workflow.Rd`, `NAMESPACE`: documentação e API. `DESCRIPTION`: car em Suggests, apenas referência de teste.
- `tests/testthat/test-polynomial-diagnostics.R`: nove casos de teste, inclusive stats, car e rsm, casos de falha e invariância afim para modelo completo.
- `vignettes/08-agronomic-polynomial-workflow.Rmd`: exemplo atualizado.
- `scripts/benchmarks/validate_phase02b_math.py`: verificação independente com NumPy e statsmodels (16 cenários); `static_phase02b.py`: auditoria lexical/estrutural, não parser R.

## Decisões e limitações

1. Escopo das novas funções: OLS gaussiano não ponderado, intercepto, posto completo, graus de liberdade residuais positivos. Outros motores permanecem na API histórica. GVIF por componente depende da base polinomial; translação pode alterar os subespaços. Não se exige invariância do VIF sob translação.
2. Flags de influência são heurísticas, não testes formais nem regras de exclusão. PRESS fica NA se a alavancagem inviabiliza a deleção. R² predito pode ser negativo. Diagnósticos por bloco são descritivos.
3. CV usa condições exatas, inclusive entre blocos, salvo grupo indicado pelo usuário. A codificação é fixa como metadado do delineamento, não reestimada por fold. Fórmula selecionada no conjunto completo exige `selection="reselect"` para avaliação do procedimento. Validação de novos blocos fixos não é identificável; falha explicitamente. Métricas primárias NA com cobertura incompleta; métricas parciais apenas descritivas. A função genérica histórica `rsm_cv()` não foi alterada e pode usar bloco de referência; para OLS polinomial utilize a nova função.
4. Não foi executado R, testthat, car, rsm, roxygen2, build, check ou renderização. O snapshot não é pacote binário nem resultado de R CMD build. A simulação em Python valida as identidades matemáticas, não a implementação R. Não há certificação de release. A documentação HTML histórica não foi atualizada.
5. Aftab et al. (2026), DOI 10.1002/qre.70325, permanece registrado para fases de delineamentos e metamodelos; não se implementou ANN L1 ou extensão de quatro fatores nesta subfase.

## Verificação local

Na raiz extraída, com R e dependências instalados, execute `Rscript --vanilla scripts/VALIDATE_MODERNIZATION.R`. Para verificação direcionada, use `testthat::test_local(filter = "polynomial-diagnostics")` na raiz do código-fonte; instalar car e rsm para executar os testes opcionais. Conferir todos os warnings, notes, resultados e eventuais skips. O script Python pode ser reproduzido com `python scripts/benchmarks/validate_phase02b_math.py resultado.json` (numpy, statsmodels). Consulte os JSON de evidências.

## Referências consultadas

- R stats, Regression Deletion Diagnostics: https://stat.ethz.ch/R-manual/R-devel/library/stats/help/rstudent%2B2eglm.html
- car, Variance Inflation Factors: https://cran.r-project.org/web/packages/car/refman/car.html
- rsm, Response-surface model components: https://rvlenth.github.io/rsm/reference/FO.html
- Lenth (2009), https://doi.org/10.18637/jss.v032.i07

## Próxima subfase 02C

Consolidar o núcleo polinomial e o contrato de seleção, revisar casos degenerados e consistência entre API antiga e nova, acrescentar exemplos de referência e auditoria de regressão, preparar o gate de fechamento da fase 02 antes da seleção multi-resposta avançada.
