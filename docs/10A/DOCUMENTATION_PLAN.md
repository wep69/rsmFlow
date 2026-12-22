# Arquitetura documental / Documentation architecture
Versão / Version: 0.99.0.9000. Plano de desenvolvimento, não documentação validada. Development plan, not validated documentation.

## Estrutura e escopo / Structure and scope

Preservar as nove fontes atuais e preparar três novos capítulos em 10B. O capítulo 00 é introdutório; cada função exportada possui um único capítulo responsável pela explicação principal (ver `api_coverage.csv`). Menções em outros capítulos são permitidas.
Keep nine existing sources and author three additional chapters in 10B. Chapter 00 is an overview; each exported function has one primary owner. Cross-references are allowed.

| Capítulo / Chapter | Situação / Status | Conteúdo e critério de aceitação |
|---|---|---|
| `00-foundations-to-advanced` | Revisar / revise | Introdução integrada (Integrated introduction). Fluxo completo; introduzir conceitos sem duplicar capítulos. RSM clássica; rota de leitura; diferenças entre APIs. |
| `01-design-audit-and-augmentation` | Revisar / revise | Delineamentos e precisão (Design and prediction precision). CCD, BBD, subconjuntos, critérios D/A/E/G/I/ID/N, FDS/VDG/DFDS/DVDG. Comparação na mesma região, orçamento, posto e perda de ensaios; Aftab teórico versus apêndice. |
| `02-classical-rsm-geometry-diagnostics` | Revisar / revise | Modelos polinomiais e geometria (Polynomial models and geometry). Hierarquia, ANOVA, resíduos, análise canônica e ridge. Escalas, falta de ajuste, blocos fixos, autovalores repetidos e pontos não únicos. |
| `03-glm-and-nonlinear-surfaces` | Revisar / revise | GLM e superfícies não lineares (GLM and nonlinear surfaces). Famílias de resposta, modelos biológicos e inicialização. Distinguir escopo legado de dois fatores, convergência e dependências opcionais. |
| `04-optimization-uncertainty-economics` | Revisar / revise | Otimização, economia e incerteza (Optimization, economics and uncertainty). Ótimos restritos, lucro, sensibilidade e bootstrap individual. Preços em unidades originais, baseline, BCa limitado e cobertura inferior à nominal. |
| `05-multiresponse-and-tier3` | Revisar / revise | Múltiplas respostas e modelos flexíveis (Multiple responses and flexible models). Desejabilidade, Pareto, restrições e modelos flexíveis legados. Distinguir Pareto amostral de solução contínua; sem certificado de ótimo global. |
| `06-visualization-shiny-and-teaching` | Revisar / revise | Visualização e ensino (Visualization and teaching). Contornos, cortes, superfícies e Shiny. 2D estático; 3D interativo; casco convexo, caixa e observações; paridade Shiny pendente. |
| `07-validation-reproducibility-and-method-selection` | Revisar / revise | Validação e reprodutibilidade (Validation and reproducibility). ADEMP, critérios de validação, comparação de motores. Resultados Python independentes não equivalem a testes R; evidências e gates. |
| `08-agronomic-polynomial-workflow` | Revisar / revise | Aplicação agronômica polinomial (Agronomic polynomial workflow). Caso simulado completo de fertilização, seleção e diagnóstico. Exemplo autocontido com semente, escalas originais e codificadas; não confundir com dados reais. |
| `09-joint-response-decisions` | Planejado / planned | Decisão conjunta e bootstrap (Joint response decisions and bootstrap). Contratos, CV sincronizada, dependência e bootstrap conjunto. Amostras comuns, falhas, restrições, sensibilidade e intervalos marginais. |
| `10-publication-outputs` | Planejado / planned | Figuras e tabelas para publicação (Publication figures and tables). Arquitetura gráfica, relatórios e exportação científica. PT/EN, escalas, precisão, Word/Excel/LaTeX, PDF/PNG/TIFF, exportação 3D pendente. |
| `11-regularized-benchmarks` | Planejado / planned | Metamodelos regularizados e benchmarks (Regularized metamodels and benchmarks). OLS, Ridge, LASSO e ANN-L1; validação aninhada e benchmark de cobertura. Aftab: quatro fatores apenas na API preditiva; evitar vazamento e alegações de superioridade. |

## Contrato editorial / Editorial contract

- Cada capítulo: objetivos, pressupostos, dados e unidades, exemplo com semente, diagnóstico, interpretação, limitações, referências e `sessionInfo()` ao validar.
- Each chapter: objectives, assumptions, data and units, seeded example, diagnostics, interpretation, limitations, references and recorded session information.
- Diferenciar observações reais, dados de exemplo do pacote e dados simulados; não incluir saídas inventadas. Model selection is exploratory. Report failed folds and bootstrap replicates, marginal intervals and coverage limitations.
- Dependências opcionais: usar `requireNamespace()` e indicar o que não foi executado; não esconder falhas em trechos obrigatórios. Evitar downloads, instalação de pacotes e Shiny ativo durante a renderização.
- Figuras com unidades, escala comum quando pertinente, símbolos e paletas acessíveis; tabelas com dados numéricos preservados. PDF/PNG/TIFF para gráficos 2D, HTML interativo para 3D; verificar formatos efetivamente gerados.
- Não substituir os Rd agrupados e o NAMESPACE manual por roxygen2 sem comparar aliases, registros S3, argumentos e exemplos. Regeneração em cópia de trabalho apenas.
- Historical HTML is archived as version 0.2.0; do not present it as a current render. Generate current HTML/PDF only after source and runtime checks.

## Gates de documentação / Documentation gates

| Gate | Critério | Estado 10A |
|---|---|---|
| D01 | Todas as exportações com implementação, alias e capítulo responsável | Conferido estaticamente |
| D02 | Fontes Rmd com metadados e bibliografia verificáveis | Inventário estático; revisão em 10B |
| D03 | Exemplos e vinhetas executáveis em biblioteca limpa | Pendente |
| D04 | Renderização e inspeção HTML/PDF; links, figuras e tabelas | Pendente |
| D05 | Exportações editáveis e paridade Shiny | Pendente |
| D06 | R CMD build/check, sem erros ou warnings; revisão dos NOTES | Pendente |

## Entregas subsequentes / Subsequent deliverables

10B: revisão das nove fontes, autoria dos três novos capítulos e testes; 10C: materiais didáticos bilíngues e manuais; 10D: Shiny; 10E: consolidação dos formatos e propostas de artigos.

A cobertura bootstrap inferior à nominal e a inferência pós-seleção são limitações científicas abertas, independentemente da qualidade editorial. Lower-than-nominal bootstrap coverage and post-selection inference remain open scientific issues.

Referência prioritária para os capítulos 01 e 11: Aftab, Ahmad e Nawaz (2026), DOI 10.1002/qre.70325, metadados conferidos no artigo fornecido. Incluir citações efetivas na fase 10B.
