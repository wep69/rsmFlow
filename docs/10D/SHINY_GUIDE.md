# rsmFlow 0.99.0.9003: interface Shiny / Shiny interface

Development snapshot. Runtime and browser validation pending. / Versão de desenvolvimento, sem certificação de execução ou de navegador.

## Instalação e execução / Installation and launch

Após instalar o pacote-fonte / After installing the source package:

```r
install.packages(c("shiny", "ggplot2", "plotly", "officer", "flextable", "openxlsx", "testthat"))
library(rsmFlow)
run_rsm_app()
# Separate preserved legacy interface (GLM, nonlinear, Tier 3):
run_rsm_app(legacy = TRUE)
```

O servidor escuta apenas em 127.0.0.1. Não foi preparado para implantação pública, autenticação ou múltiplos usuários simultâneos. / The launcher binds to localhost only; it is not configured for public hosting, authentication or multiuser concurrency.

## Percurso / Workflow

| Aba / Tab | Objetivo / Purpose |
|---|---|
| Dados / Data | Importar CSV (vírgula, ponto e vírgula ou tabulação), decimal explícito; conferir nomes, tipos e ausências. Exemplo sintético, não recomendação agronômica. / Import and inspect CSV or synthetic example. |
| Delineamento / Design | CCD e Box-Behnken em coordenadas codificadas, ordem aleatorizada, critérios de precisão. CCD circunscrito é avaliado na esfera de raio sqrt(k); demais na caixa. / Coded designs, randomized run order and precision criteria. |
| Ajuste / Fit | RSM 2–3 fatores, 1–4 respostas, bloco fixo opcional, codificação, seleção hierárquica e amostra comum. Metamodelos 2–4 fatores, uma resposta, sem bloco. / Polynomial and regularized predictive workflows. |
| Otimização / Optimization | Escolher resposta e nível de bloco; extremos técnicos e econômicos na caixa, custos por unidade original. / Box extrema and economic scenario. |
| Multirresposta / Multiresponse | Maximizar ou minimizar com limites explícitos; pesos iguais, Pareto amostral e desejabilidade. / Sampled search, equal weights. |
| Incerteza / Uncertainty | Bootstrap individual marginal, fórmula fixa, 20–499 réplicas; indicar método e confiança. / Fixed-formula marginal bootstrap. |
| Figuras / Figures | Contornos, cortes, superfície, volume, isosuperfície; figuras interativas usam caixa completa. / Static contours/slices and interactive box visualizations. |
| Exportação / Export | Tabelas brutas CSV e formatadas DOCX/XLSX/TEX; figuras PDF/PNG/TIFF; registro do ajuste e sessão sem dados. / Tables, static graphics and fit/session record. |
| Ajuda / Help | Limitações, avisos de ajuste e sessão. / Limitations and diagnostics. |

Interface em português, rótulos de figuras e tabelas em português ou inglês. O inglês integral da interface, exportação estática 3D, bootstrap conjunto, restrições avançadas, análise de sensibilidade e integração dos motores legados permanecem fora da nova interface; a API original continua disponível. / Portuguese interface with bilingual outputs; advanced functions remain available via R API. The legacy interface is preserved separately.

## Validação / Validation

Execute `Rscript scripts/VALIDATE_SHINY_10D.R validation/shiny10d` na raiz do snapshot, após instalar a versão correspondente. O script verifica parse, recursos instalados e sete casos de teste. `testServer()` não substitui teste no navegador. / Run the script from the source root after installation; browser tests remain separate.

### Checklist manual no Windows 11 / Windows 11 browser checklist

1. Abrir a interface local e conferir navegação, teclado, contraste, tamanho de tela e ausência de erros no console. / Check layout and console.
2. Importar CSV com vírgula e ponto e vírgula, decimal alternativo, nomes duplicados e dados incompletos; confirmar mensagens. / Verify CSV and errors.
3. Ajustar exemplo simulado, duas e três dimensões, bloco explícito, mudar dados e opções e confirmar invalidação dos resultados. / Fit and check stale-result guardrails.
4. Executar CV, extremos, Pareto, bootstrap; comparar resultados com chamadas diretas à API usando os mesmos argumentos. / Compare against direct API calls.
5. Testar downloads CSV, DOCX, XLSX, TEX, PDF, PNG, TIFF; abrir arquivos e confirmar conteúdo, notas, unidades e precisão. / Open and inspect downloads.
6. Conferir plotly, volume e isosuperfície, inclusive rótulos de região; verificar dependências opcionais ausentes. / Validate interactive graphics and missing packages.
7. Abrir interface legada; testar GLM e motor não linear quando disponíveis. / Smoke-test legacy engines.

Restrições de uso: 10 MiB, até 5000 linhas e 100 colunas, até quatro respostas; processamento síncrono. Não há promessa de cobertura nominal, ótimo global em casco convexo ou inferência pós-seleção. Não utilizar em produção sem validação local e avaliação de segurança. / Synchronous development app; no claim of nominal coverage or global hull optimum.

Referências técnicas / Technical references: Posit Shiny [testServer](https://shiny.posit.co/r/reference/shiny/latest/testserver.html), [downloadHandler](https://shiny.posit.co/r/reference/shiny/latest/downloadhandler.html).
