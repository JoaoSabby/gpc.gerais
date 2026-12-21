#' @title Ler um Template SQL do pacote gpc.gerais
#'
#' @usage
#' TemplateRead(fileTemplate)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Lê o arquivo `<fileTemplate>.template` da pasta `templates` instalada com o pacote
#' (`inst/templates` no código-fonte) e devolve o conteúdo como uma única cadeia de
#' caracteres, sem o cabeçalho de documentação. Assim todos os projetos usam a mesma
#' versão dos templates, a da versão instalada do pacote.
#'
#' @details
#' Os templates seguem o padrão de documentação roxy2: o arquivo começa com um
#' comentário de bloco `/* ... */` cujas linhas internas iniciam por `#'`. Esse
#' cabeçalho é removido na leitura por dois motivos:
#'
#' @author
#' {{< include /authors/authors.qmd >}}
#'     interpretada como placeholder por `TemplateRender()`.
#' 1. A documentação não precisa ser enviada ao banco de dados.
#'
#' Apenas o primeiro comentário de bloco é removido, e somente quando a primeira
#' linha interna começa por `#'`. Comentários técnicos do template, como a lista
#' de placeholders, são preservados.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   TemplateRead --> readLines
#'   TemplateRead --> sub
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(TemplateRead, code = FALSE),
#'   "TemplateRead_fluxo")`
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(TemplateRead, code = FALSE), "TemplateRead")`
#'
#' @param fileTemplate Vetor de caracteres de comprimento 1 com o nome do
#'   arquivo sem a extensão `.template` (ex.: `"oracle_query_execution_plan.sql"`).
#'
#' @returns Vetor de caracteres de comprimento 1 com o conteúdo do template, sem o
#'   cabeçalho de documentação, com as linhas unidas por `"\n"`.
#'
#' @examples
#' \dontrun{
#' TemplateRead("oracle_create_table_inmemory_from_query.sql")
#' }
#'
#' @seealso \code{\link{TemplateRender}}, \code{\link{DbExecuteTemplate}}
#'
#' @references
#' R Core Team. The R Base Package: readLines.
#' \url{https://stat.ethz.ch/R-manual/R-devel/library/base/html/readLines.html}
#'
#' @importFrom glue glue
#'
#' @export
TemplateRead <- function(fileTemplate){

  # Caminho absoluto do template na pasta templates do pacote instalado; vazio se nao existe
  templatefileTemplate <- system.file(
    "templates",
    paste0(fileTemplate, ".template"),
    package = "gpc.gerais"
  )

  # Interrompe se o template nao existe no pacote
  if(templatefileTemplate == ""){
    stop(paste0("Template nao encontrado no pacote gpc.gerais: ", fileTemplate, ".template"))
  }

  # Leitura integral do arquivo, preservando a codificacao UTF-8
  templateLines <- readLines(con = templatefileTemplate, warn = FALSE, encoding = "UTF-8")

  # Consolidacao das linhas em uma unica cadeia de caracteres
  templateContent <- paste0(templateLines, collapse = "\n")

  # Remocao do cabecalho de documentacao roxy2
  # O cabecalho e o primeiro comentario de bloco cuja primeira linha interna
  # comeca por #'; ele contem a linha de include do Quarto, que seria lida
  # como placeholder, e nao precisa ser enviado ao banco
  templateContent <- sub(
    pattern = "(?s)^\\s*/\\*\\s*\\n#'.*?\\n\\*/\\s*\\n",
    replacement = "",
    x = templateContent,
    perl = TRUE
  )

  # Retorna o conteudo do template
  return(templateContent)
}
####
## Fim
#
