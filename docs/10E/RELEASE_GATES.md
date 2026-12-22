# Matriz de prontidão e validação | rsmFlow 0.99.0.9004

A versão é um snapshot de desenvolvimento. O pacote-fonte ainda não é um artefato produzido por R CMD build. Os gates abaixo distinguem completude editorial, execução computacional e confirmação científica. O sucesso dos gates de software não implica automaticamente validade de todos os intervalos ou aprovação de manuscritos.

| Gate | Evidência exigida | Estado em 10E |
|---|---|---|
| Integridade | SHA-256 do snapshot, inventário e comparação com 10D | Conferência nesta fase |
| API | Mapeamento exportações, definições, aliases Rd e vinhetas | Auditoria estática |
| Instalação e dependências | Instalação limpa; R e Rtools compatíveis; teste de todos os Suggests | Pendente |
| Núcleo R | Parse real, exemplos, 177 testes preparados, comparação com referências | Pendente |
| Documentação | 12 vinhetas HTML/PDF executadas em R, receitas revisadas, inspeção visual | Pendente; HTML de leitura estático disponível |
| Gráficos e exportadores | AUDIT_PHASE08.R, abertura de Word/Excel/PDF, LaTeX compilado, Plotly | Pendente em R; exportação 3D estática não implementada |
| Shiny | VALIDATE_SHINY_10D.R, testes reativos, navegador e downloads, ambas interfaces | Pendente |
| Reprodutibilidade | AUDIT_PHASE09.R, sementes, PSOCK Windows, logs e registros individuais | Pendente em R |
| Predição | Validação cruzada aninhada, suporte comum, otimização dos metamodelos | Parcial; evidência piloto independente |
| Inferência | Avaliar cobertura por cenário, reseleção, alternativas e regiões não regulares | Aberto; cobertura abaixo da nominal em vários cenários |
| R CMD check | Build, instalação e check --as-cran; revisar todos os ERROR/WARNING/NOTE | Pendente |
| Publicações | Resultados confirmatórios e autoria, referências e licenças | Propostas, não manuscritos com resultados finais |

## Critérios para a fase 11

Executar em ambiente Windows 11 com R >= 4.2.0, versões registradas e biblioteca isolada. Preservar o snapshot original e realizar correções em cópia versionada. Não apagar testes, relaxar tolerâncias ou suprimir avisos para obter aprovação artificial. Cada correção deverá incluir justificativa, diff e reexecução dos testes afetados e dos testes de regressão. Somente promover a versão estável quando os gates obrigatórios de software forem aprovados e as limitações científicas estiverem corretamente documentadas, com bloqueio ou identificação experimental das funcionalidades não validadas. A publicação dos artigos não é condição de instalação; alegações científicas exigem evidência própria.

## Evidências de origem

`docs/10A`, `docs/10B`, `docs/10C`, `docs/10D`, `scripts/benchmarks/PROTOCOL_09E.md`; os arquivos externos de evidência da fase 09 e 10 acompanham a entrega consolidada. As versões anteriores dos relatórios se referem apenas a seus respectivos snapshots.
