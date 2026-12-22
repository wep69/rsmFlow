# rsmFlow 0.99.1.9001 | Validação local no Windows 11

## 1. Objetivo e segurança

Este kit executa a etapa diagnóstica 11B. Não promove a versão para 1.0.0 e não altera algoritmos, tolerâncias, testes ou a instalação habitual de pacotes. Cada execução cria uma pasta independente em `%LOCALAPPDATA%\rsmFlow-validation`, com cópia do fonte, biblioteca isolada e evidências. O snapshot original tem SHA-256 conferido antes da extração. Preserve-o e não edite o arquivo compactado. A biblioteca isolada usa também a biblioteca da instalação de R (.Library), que contém pacotes base/recomendados e pode conter outros pacotes previamente instalados nesse local; suas versões e caminhos são registrados, não congelados.

## 2. Preparação

- Instale R >= 4.2.0 (preferencialmente uma versão corrente compatível com os pacotes sugeridos): https://cran.r-project.org/bin/windows/base/.
- Instale Rtools correspondente à série do seu R, conforme https://cran.r-project.org/bin/windows/Rtools/. Não escolha a versão de Rtools por tentativa. Não é preciso executar o kit como administrador.
- Instale Pandoc (https://pandoc.org/installing.html) ou utilize o fornecido pelo RStudio. Se não for localizado automaticamente, passe `-PandocDir` apontando para a pasta de `pandoc.exe`.
- Instale uma distribuição LaTeX com XeLaTeX e pdfLaTeX, por exemplo MiKTeX ou TinyTeX, e os pacotes LaTeX exigidos pelas vinhetas. Use `-LatexDir` se a pasta dos executáveis não estiver no PATH. Não desative a geração de vinhetas para contornar uma falha.
- Tenha conexão à internet para obter dependências CRAN e espaço suficiente para biblioteca, fontes, renderizações e check. A disponibilidade de pacotes depende da sua versão do R; os erros serão registrados.

## 3. Execução

Extraia o ZIP do kit em uma pasta local (evite OneDrive e caminhos muito longos). Mantenha o TAR.GZ, o arquivo `SOURCE_SHA256.txt`, o launcher PS1 e `REVISAO_MANUAL.csv` juntos. Leia o PS1 antes de executá-lo. Dê duplo clique em `INICIAR_VALIDACAO.cmd` ou abra PowerShell na pasta extraída:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\VALIDAR_WINDOWS11.ps1
```

O parâmetro `Bypass` vale apenas para o processo iniciado, sem alteração permanente da política do Windows. Se o R não for identificado, informe o caminho efetivo:

```powershell
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\VALIDAR_WINDOWS11.ps1 -RscriptPath "C:\Program Files\R\R-X.Y.Z\bin\Rscript.exe"
```

Substitua `R-X.Y.Z` pela pasta realmente instalada. Por padrão o kit solicita a instalação dos pacotes necessários, incluindo Suggests, pkgbuild e roxygen2, na biblioteca nova. `-SkipDependencyInstall` apenas diagnostica a disponibilidade sem instalar; em uma biblioteca nova é esperado que faltem dependências. `-AppendixCsv` é opcional para uma cópia local autorizada dos dados do artigo (ver `scripts/benchmarks/PROTOCOL_09E.md`). Não redistribuímos os dados do artigo.

Acompanhe `evidence/gates.csv` e `evidence/logs` na pasta indicada pelo launcher. O processamento é sequencial, sem pular falhas para declarar sucesso. Gates dependentes de uma etapa que falhou são bloqueados; diagnósticos independentes continuam quando possível. O script encerra com 2 se houver falha de gate, 3 quando não há falhas detectadas mas ainda há revisões e pendências, ou 4 se houver falha do launcher/orquestrador. Nenhum desses códigos significa versão estável aprovada.

## 4. Resultados e próximos passos

Mantenha `reports.zip` e `reports.sha256.txt` na pasta da execução, somente no PC local. Se houver falha anterior à criação da pasta de execução (por exemplo, hash incorreto ou Rscript ausente), não haverá ZIP; corrija o pré-requisito e execute novamente. O ZIP contém logs, gate CSV, versões, resultados por teste, artefatos dos validadores e o índice SHA-256 dos arquivos de evidência. Não compartilhe os arquivos automaticamente: podem conter caminhos locais, nomes de usuário ou conteúdo de dados que você tenha fornecido. A biblioteca e o snapshot original não são incluídos no ZIP; o tarball de build e os resultados de check podem estar incluídos. Se a compactação falhar, preserve os logs e compacte o diretório de evidências manualmente, no PC local.

Abra `REVISAO_MANUAL.csv` para completar as inspeções. Para executar Shiny no R interativo da mesma versão, use a pasta de biblioteca indicada em `launcher.txt`:

```r
.libPaths(c("CAMINHO/DA/EXECUCAO/library", .Library))
library(rsmFlow)
packageVersion("rsmFlow")
run_rsm_app()
# Em outra sessão, ou após encerrar o primeiro aplicativo:
run_rsm_app(legacy = TRUE)
```

Faça os testes de navegação, mudança de parâmetros e downloads. Abra os arquivos Word/Excel, figuras e PDFs; compile os exemplos LaTeX exportados; registre resultados, avisos e decisões. A auditoria de roxygen2 gera arquivos em cópia descartável, não substitui a documentação original. O estudo de integração da fase 09 usa B=20, não um estudo de cobertura confirmatório. Cobertura inferior à nominal, convergência ANN, ótimos não regulares e inferência pós-seleção continuam questões científicas independentes.

## 5. Critérios para as correções na 11B e promoção na 11C

Utilize cópia versionada, com justificativa, diff, testes afetados e nova bateria completa. Não apague testes, ignore falhas, reduza tolerâncias ou suprima avisos para obter aprovação. O critério de `R CMD check --as-cran` é zero ERROR e WARNING, com NOTES explicitamente analisadas (o validador automático marca qualquer NOTE como REVIEW). Os 177 casos de teste preparados são a referência mínima do inventário; skips e warnings não recebem PASS. Uma versão estável exige build e instalação do tarball exato, revisão documental, gráfica, Shiny, reprodutibilidade e delimitação explícita de funcionalidades ainda experimentais ou não validadas. Publicação de artigos não é requisito técnico para instalar o pacote. A promoção para 1.0.0 não é automática nesta fase.

## Referências técnicas

- R Core Team. Writing R Extensions. https://cran.r-project.org/doc/manuals/r-release/R-exts.html
- CRAN. Rtools for Windows. https://cran.r-project.org/bin/windows/Rtools/
- testthat. Run all tests in a directory. https://testthat.r-lib.org/reference/test_dir.html

## 6. Correções locais controladas (11B)

A ferramenta opcional `corrigir_local.py` requer Python 3.10 ou posterior no Windows (biblioteca padrão, sem pacotes adicionais). A validação R continua independente de Python. Não há geração automática de correções: o revisor local examina a causa, edita uma cópia, inspeciona o diff e fornece arquivos substitutos. O programa não executa conteúdo das substituições nem publica nada.

Na pasta do kit, execute:

```powershell
py -3 .\corrigir_local.py diagnosticar "C:\caminho\reports.zip" --saida .\diagnostico.json
```

A inspeção verifica a identidade do snapshot, o índice completo, os hashes e os estados dos gates, sem extrair nem executar o ZIP. Arquivos anteriores a esta versão não podem ser usados como evidência para corrigir este snapshot. Se a execução parou antes de criar o índice, trate o pré-requisito e repita a validação; não fabrique evidências.

Para cada problema, localize o log correspondente. Corrija primeiro problemas de R, Rtools, dependências, Pandoc e LaTeX, sem modificar o código. Para problemas de implementação, extraia uma cópia do fonte em uma pasta de trabalho separada e edite o arquivo em outra cópia; compare o original e o corrigido com `git diff --no-index` (opcional, requer Git) ou editor de sua preferência. Calcule o SHA-256 dos dois arquivos com `Get-FileHash -Algorithm SHA256`. Copie `PLANO_CORRECAO_EXEMPLO.json` para `plano.json`, preencha hashes e justificativa, informe o gate FAIL ou REVIEW real e identifique um teste de regressão. O exemplo não é uma correção válida. Os caminhos são relativos à raiz do pacote e à pasta do plano, respectivamente.

```powershell
py -3 .\corrigir_local.py aplicar "C:\caminho\reports.zip" .\plano.json .\kit-ajuste-001 --confirmar APLICAR_LOCALMENTE
```

A ferramenta só substitui arquivos existentes em `R/`, `man/` ou no conjunto permitido de arquivos das interfaces Shiny. Não remove arquivos, não modifica testes, tolerâncias declaradas nos testes, scripts de validação, DESCRIPTION ou NAMESPACE, e não altera gates. Mudanças semânticas em código R (inclusive possível enfraquecimento de checagens) exigem revisão humana: o controle de caminhos não é uma prova de correção. Mudanças estruturais, novas dependências e testes adicionais precisam de edição manual controlada, novo snapshot e auditoria independente. Não altere testes existentes para ocultar defeitos.

O novo kit tem hash distinto, `REPAIR_JOURNAL.json`, nova pasta e a mesma versão de desenvolvimento 0.99.1.9001. Execute `INICIAR_VALIDACAO.cmd` dentro do novo kit. Nenhum gate anterior é reaproveitado. Preserve cada geração do kit e suas evidências. O plano registra o teste de regressão a executar; não o cria nem o executa automaticamente. Execute também os testes de regressão adicionais localmente, mantendo seus logs.

## 7. Liberação e publicação exclusivamente locais

Não há publicação, upload, credenciais, `git push`, submissão CRAN ou promoção automática neste kit. A instalação de dependências pode usar a internet, mas não envia as evidências do projeto. A etapa 11C deverá preparar o mecanismo de promoção local para 1.0.0, exigir a revisão científica e a aprovação dos gates e repetir os testes no tarball final de versão 1.0.0. A publicação será uma ação explícita do responsável no próprio PC, independente da publicação dos artigos. Até lá, o candidato não é estável.
