# rsmFlow 0.99.1.9002 | Validação local no Windows 11

## 1. Objetivo e segurança

Este kit executa a etapa diagnóstica 11C. Não promove a versão para 1.0.0 durante a execução diagnóstica e não altera algoritmos, tolerâncias, testes ou a instalação habitual de pacotes. Cada execução cria uma pasta independente em `%LOCALAPPDATA%\rsmFlow-validation`, com cópia do fonte, biblioteca isolada e evidências. O snapshot original tem SHA-256 conferido antes da extração. Preserve-o e não edite o arquivo compactado. A biblioteca isolada usa também a biblioteca da instalação de R (.Library), que contém pacotes base/recomendados e pode conter outros pacotes previamente instalados nesse local; suas versões e caminhos são registrados, não congelados.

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

Utilize cópia versionada, com justificativa, diff, testes afetados e nova bateria completa. Não apague testes, ignore falhas, reduza tolerâncias ou suprima avisos para obter aprovação. O critério de `R CMD check --as-cran` é zero ERROR e WARNING, com NOTES explicitamente analisadas (o validador automático marca qualquer NOTE como REVIEW). Os 177 casos de teste preparados são a referência mínima do inventário; skips e warnings não recebem PASS. Uma versão estável exige build e instalação do tarball exato, revisão documental, gráfica, Shiny, reprodutibilidade e delimitação explícita de funcionalidades ainda experimentais ou não validadas. Publicação de artigos não é requisito técnico para instalar o pacote. A promoção para 1.0.0 exige a segunda passagem descrita na seção 7.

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

O novo kit tem hash distinto, `REPAIR_JOURNAL.json`, nova pasta e a mesma versão de desenvolvimento 0.99.1.9002. Execute `INICIAR_VALIDACAO.cmd` dentro do novo kit. Nenhum gate anterior é reaproveitado. Preserve cada geração do kit e suas evidências. O plano registra o teste de regressão a executar; não o cria nem o executa automaticamente. Execute também os testes de regressão adicionais localmente, mantendo seus logs.

## 7. Promoção condicional e publicação exclusivamente locais (11C)

O kit de desenvolvimento tem versão 0.99.1.9002. A infraestrutura não certifica o pacote. Execute a validação, corrija os erros de ambiente e de código e repita os testes no PC. Nenhuma execução anterior é reutilizada para um snapshot diferente. Use Python 3.10+ (`py -3 --version`).

### Primeira passagem: desenvolvimento

Após execução normal do validador, localize o `reports.zip` da execução. Não edite o ZIP nem o índice de evidências. Abra PowerShell na pasta do kit que corresponde ao relatório. Gere a revisão vinculada aos hashes:

```powershell
py -3 .\liberar_local.py revisao "C:\caminho\reports.zip" .\revisao_dev.json
```

Substitua o caminho pelo real. O JSON começa com PENDING. Preencha nome do revisor e data ISO `AAAA-MM-DD`; para cada item, registre evidência concreta (caminho, arquivo, resultado) e justificativa. Marque PASS somente após inspeção. Não altere IDs, títulos dos itens, hashes ou estágio. As duas confirmações booleanas devem ser `true` somente quando o escopo científico e a ausência de publicação automática forem aceitos. Em G21, confirme o estudo ADEMP ou revise e documente as restrições explícitas no pacote (`inst/LIMITATIONS.md`), sem declarar cobertura nominal garantida. Execute as receitas e testes de regressão adicionais, mantendo seus logs locais. Em G08, justifique cada NOTE; ERROR e WARNING bloqueiam. Os demais avisos automáticos fora dos gates explicitamente revisáveis exigem correção e nova execução.

Somente quando os gates automáticos e revisões estiverem completos:

```powershell
py -3 .\liberar_local.py candidato "C:\caminho\reports.zip" .\revisao_dev.json .\kit-candidato-1.0.0 --confirmar GERAR_CANDIDATO_LOCAL
```

A pasta deve ser nova. Isso modifica a versão no DESCRIPTION e nos metadados previstos, não o núcleo científico. Cria um snapshot candidato **não aprovado** com registro de origem. Não o publique, mesmo tendo Version 1.0.0.

### Segunda passagem: candidato 1.0.0

Abra a nova pasta e execute `INICIAR_VALIDACAO.cmd` novamente, com as mesmas opções de ambiente se necessário. O runner repete os gates do pacote e, se o build e instalação do tarball estiverem aprovados, tenta gerar o ZIP binário via `R CMD INSTALL --build`, instalar em biblioteca distinta e executar o smoke test nessa instalação. Os resultados ficam em `binary_status.csv` e logs. O diagnóstico continua retornando 3 se não houver falha automática; isso **não** libera a versão. A falha binária bloqueia a liberação mesmo se o retorno do diagnóstico for 3.

Gere a revisão específica do novo relatório, complete todas as verificações novamente, incluindo G23, e execute:

```powershell
py -3 .\liberar_local.py revisao "C:\caminho\novo\reports.zip" .\revisao_final.json
py -3 .\liberar_local.py liberar "C:\caminho\novo\reports.zip" .\revisao_final.json .\release-1.0.0 --confirmar LIBERAR_ARTEFATOS_LOCALMENTE
```

A liberação copia os arquivos exatos do relatório indexado, não reconstrói o pacote após o check. Exige G01-G18 PASS, admitindo REVIEW documentada apenas em G08/G12/G13/G18; G19-G22 requerem aprovação explícita e G23 requer a revisão final e a instalação do binário. Qualquer gate ausente, FAIL, status incompatível, hash divergente ou item incompleto bloqueia. O registro final é declaração local do revisor, não assinatura nem certificado independente. Se o candidato falhar, não o modifique diretamente: volte ao desenvolvimento, corrija ambiente ou código em cópia rastreável, repita a primeira passagem e gere outro candidato. Em falha exclusiva da versão final, reproduza o problema ou documente a correção estrutural controlada no desenvolvimento e revalide; não invente um gate FAIL para usar o auxiliar de substituições.

A pasta final contém somente os artefatos liberados, hashes, registro de aprovação e guia. Preserve localmente os dois relatórios completos e as evidências de revisão. Nenhum arquivo é enviado pelo kit. A publicação, se desejada, é uma ação manual do mantenedor conforme `PUBLICACAO_LOCAL.md`. GitHub, R-universe e CRAN são serviços externos; seus processos de verificação próprios não são executados pelo kit. Os artigos não condicionam a versão estável.
