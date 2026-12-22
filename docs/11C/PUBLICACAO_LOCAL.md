# Publicação sob responsabilidade do mantenedor | rsmFlow

Execute estas ações exclusivamente no PC local, depois da etapa `liberar` e da revisão dos arquivos efetivos. O kit não executa upload, não usa tokens e não cria repositórios ou tags remotas. `FINAL_LOCAL_APPROVAL.json` registra aprovação local declarada pelo revisor; não é certificado externo nem assinatura criptográfica. Não publique esse JSON ou `reports.zip` sem revisar dados pessoais, caminhos locais e conteúdo de terceiros.

## 1. Arquivos de distribuição

Na pasta de liberação estarão `rsmFlow_1.0.0.tar.gz` (resultado de R CMD build), `rsmFlow_1.0.0.zip` (binário Windows gerado e reinstalado localmente), `SHA256SUMS.txt` e o registro local da decisão. O snapshot de desenvolvimento e o snapshot candidato não substituem o tarball de R CMD build. Verifique os hashes com `Get-FileHash -Algorithm SHA256`, comparando os dois valores. O ZIP binário destina-se à série/arquitetura R usada no PC; não é garantia de compatibilidade com outras versões, Linux ou macOS.

Para instalação local em biblioteca escolhida pelo mantenedor (ajuste caminhos):

```r
install.packages('C:/release/rsmFlow_1.0.0.zip', repos = NULL, type = 'win.binary')
library(rsmFlow)
packageVersion('rsmFlow')
```

## 2. GitHub

Verifique autoria, licença, nome do pacote, disponibilidade do nome e direitos sobre dados e documentação antes de publicar. Use o código-fonte do candidato efetivamente validado (não arquivos de uma execução com resultados privados). Revise a árvore, o diff, `.gitignore`, dados de terceiros, credenciais e a correspondência com o tarball aprovado. Não inclua bibliotecas locais, relatórios privados, arquivos de usuário ou resultados do artigo sem autorização. Se houver alteração no pacote distribuído, gere novo candidato e repita a validação.

Crie ou utilize o repositório correto na sua conta. Faça o commit do fonte revisado pelo Git local, crie a tag anotada `v1.0.0` associada ao commit correto e, somente após revisar o destino, envie o commit e a tag. No navegador local, abra Releases, selecione a tag, adicione notas de versão e anexe os dois artefatos e `SHA256SUMS.txt`. Revise em rascunho antes de publicar. Não sobrescreva uma tag existente nem use `git push --force`. Consulte https://docs.github.com/en/repositories/releasing-projects-on-github/managing-releases-in-a-repository .

## 3. R-universe

Opcional. Configure seu universo a partir da documentação https://docs.r-universe.dev/publish/set-up.html . O registro de pacotes é mantido em um repositório `<conta>.r-universe.dev` com `packages.json`; indique a URL real do repositório de fonte e uma referência de versão estável, conforme instruções oficiais. Não use valores fictícios. O serviço realiza builds externos próprios; não equivale ao binário local e não está sob controle do validador. Se a restrição for ausência absoluta de execução externa, não habilite R-universe. Confira a versão publicada, dependências e resultados do serviço na página do seu universo.

## 4. CRAN

Opcional e sujeito à avaliação externa. Leia https://cran.r-project.org/web/packages/policies.html e https://cran.r-project.org/web/packages/submission_checklist.html . A submissão oficial é https://cran.r-project.org/submit.html . Use apenas o tarball criado pelo R CMD build e exatamente conferido. Revise DESCRIPTION, nomes/autoria/contato, licença, notas do check, exemplos, tempos de execução, testes, direitos de redistribuição e comentários ao CRAN. Não declare resultados em plataformas que não testou. O check local Windows não substitui os testes externos do CRAN; a aprovação é decisão dos mantenedores do CRAN. Se não desejar validação externa, não submeta ao CRAN. A publicação dos artigos científicos não é requisito do kit.

## 5. Registro local

Registre data, repositório, commit, tag, hashes, responsável, versão de R e resultado das verificações externas (se optar por elas). Preserve os dois reports.zip, respectivos hashes, revisões e diário de correções somente no PC. Uma alteração de conteúdo após aprovação exige nova validação e, após publicação, nova versão apropriada.
