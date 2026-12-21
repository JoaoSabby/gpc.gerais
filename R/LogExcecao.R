#' @title Registrar Mensagem no Log de Exceções do Projeto
#'
#' @usage
#' LogExcecao(...)
#'
#' @description
#' Concatena os argumentos e grava a mensagem como nova linha do arquivo
#' `LogExcecao_AAAAMMDD.log`, na pasta de log do projeto em execução.
#'
#' @details
#' A pasta é formada por `GPC_PATH_LOG` seguido do caminho do diretório de trabalho a
#' partir do 22º caractere (o trecho que identifica o projeto). A gravação usa
#' \code{\link[data.table]{fwrite}} com `append = TRUE`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(LogExcecao, code = FALSE),
#'   "LogExcecao_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(LogExcecao, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "LogExcecao_dependencias")`
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(LogExcecao, code = FALSE), "LogExcecao")`
#'
#' @param ... Partes da mensagem, concatenadas sem separador.
#'
#' @returns `NULL`, invisível. A função é chamada pelo efeito colateral.
#'
#' @seealso \code{\link{Log}}, \code{\link{Msg}}
#'
#' @references
#' Barrett, T. et al. data.table: Extension of data.frame. fwrite.
#' \url{https://rdatatable.gitlab.io/data.table/reference/fwrite.html}
#'
#' @author
#' {{< include /authors/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' LogExcecao("Falha ao conectar: ", "ORA-12541")
#' }
#'
#' @importFrom data.table fwrite
#' @importFrom stringr str_c str_remove_all str_sub
#' @importFrom tibble as_tibble
#' @export
LogExcecao <- function(...){
  
  argumentos <- list(...)
  
  # Monta mensagem
  mensagem <- stringr::str_c(unlist(argumentos), collapse = "")
  
  projeto <- getwd() |> stringr::str_sub(22)
  
  # Grava log
  data.table::fwrite(
    x = tibble::as_tibble(mensagem),
    file = file.path(
      ReadEnvironmentVariable("GPC_PATH_LOG"),
      projeto,
      stringr::str_c("LogExcecao_", stringr::str_remove_all(Sys.Date(), "-"), ".log")
    ),
    append = TRUE,
    col.names = FALSE
  )
  
  # Funcao sem retorno
  invisible()
  
}
####
## Fim
#
