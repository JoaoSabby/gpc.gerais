# gpc.gerais

Pacote R com as funções compartilhadas pelos projetos GPC (`ingestion`,
`predictive_factory` e demais) e a biblioteca de scripts SQL usada por elas.

## Conteúdo

| Pasta | O que tem |
| :--- | :--- |
| `R/` | Uma função por arquivo, com o nome da função. Todas são exportadas. |
| `inst/templates/` | Scripts SQL (Oracle e DuckDB), prontos ou com placeholders `{{tag_*}}`. |
| `inst/scripts/` | Scripts R auxiliares lidos por funções do pacote. |
| `inst/cpp/` | Fontes C++ usadas por funções legadas. |
| `DESCRIPTION` | Nome, versão e dependências. |
| `NEWS.md` | O que mudou em cada versão. |

Os scripts SQL seguem o padrão de nome
`<software>_<comando>_<especificação>.<extensão>.template`, em snake_case, com nomes
próprios de objetos do banco em SNAKE_CASE_UPPER. Cada um abre com um cabeçalho roxy2
(um bloco `/* ... */` com `#'` em todas as linhas), que `TemplateRead()` remove antes
do uso. Valores variáveis entram por bind variable; os placeholders `{{tag_*}}` ficam
para nomes de objetos e trechos de SQL.

## Usar nos projetos

O `_Setup.R` de cada projeto troca o `source()` das pastas `gpc.gerais` e
`gpc.templates` por:

```r
library(gpc.gerais)
```

Os templates são lidos de dentro do pacote instalado:

```r
TemplateRead("oracle_query_table_size.sql")
```

As pastas locais `gpc.gerais/` e `gpc.templates/` dos projetos deixam de existir.
Cada projeto registra a versão que usa (`packageVersion("gpc.gerais")`).

## Alterar e compilar no servidor (sem internet e sem git)

1. Edite os arquivos em `R/` ou `inst/templates/` na pasta do código-fonte do pacote.
2. Em uma sessão R, carregue o pacote (ou, na primeira instalação, o arquivo da função):

   ```r
   library(gpc.gerais)
   # primeira instalacao:
   # source("<pasta do codigo-fonte>/gpc.gerais/R/BuildPackage.R")
   ```

3. Compile e instale com uma chamada, informando a nova versão:

   ```r
   BuildPackage(
     sourcePath = "<pasta do codigo-fonte>/gpc.gerais",
     buildPath = "<pasta onde o .tar.gz sera gravado>",
     newVersion = "0.1.1"
   )
   ```

   A função grava a versão no `DESCRIPTION`, roda `R CMD build`, instala o `.tar.gz`
   com `R CMD INSTALL` na primeira biblioteca de `.libPaths()` (ou em `libraryPath`) e
   confere se a versão instalada é a nova. A versão precisa ser maior que a atual.
4. Reinicie as sessões R que usam o pacote.
5. Registre a mudança no `NEWS.md`.

Sem `newVersion`, a função recompila e reinstala a versão atual.

Versões: `MAJOR.MINOR.PATCH`. PATCH para correção, MINOR para função ou template novo,
MAJOR para mudança que quebra chamadas existentes (nome, argumento ou retorno).

## Levar as mudanças para o GitHub

Fora do ambiente do cliente, copie a pasta alterada para o clone de
`JoaoSabby/gpc.gerais`, faça o commit e crie a tag da versão (`v0.1.1`). Fora do
servidor, a instalação pode ser feita direto do GitHub:

```r
pak::pak("JoaoSabby/gpc.gerais@v0.1.1")
```

## Dependências

`Imports` lista os pacotes usados pelas funções em uso nos dois projetos e precisa
estar instalada antes de `R CMD INSTALL`. `Suggests` reúne os pacotes das funções
legadas; eles só são exigidos quando essas funções são chamadas. As funções chamam os
pacotes por `pacote::funcao`, como recomenda *Writing R Extensions*.
