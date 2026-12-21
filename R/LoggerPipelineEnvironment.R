#' @title Registrar no Log do Pipeline o Ambiente de Execução
#'
#' @usage
#' LoggerPipelineEnvironment()
#'
#' @description
#' Grava no log do pipeline um registro \code{INFO} com o ambiente de execução lido por
#' \code{\link{SessionInfo}}, identificado pela função do nó que pediu o registro
#' (\code{OPERATION}).
#'
#' @details
#' Fora de um pipeline \code{targets} em execução, nada é gravado e a função devolve
#' `FALSE`. Dentro dele, a \code{OPERATION} é o nome da função que chamou
#' \code{LoggerPipelineEnvironment()}, e cada campo da lista devolvida por
#' \code{\link{SessionInfo}} vira um campo do registro JSON configurado por
#' \code{\link{LoggerPipelineStart}}.
#'
#' Uma falha na gravação emite aviso por \code{cli_warn()} e o processo segue; um erro
#' na leitura do ambiente (por exemplo, na consulta ao Oracle) interrompe a função.
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(LoggerPipelineEnvironment, code = FALSE), "LoggerPipelineEnvironment")`
#'
#' @return `invisible(TRUE)` após gravar o registro; `FALSE` fora de um pipeline em
#'   execução.
#'
#' @seealso \code{\link{SessionInfo}}, \code{\link{LoggerPipelineStart}},
#'   \code{\link{LoggerPipelineBlock}}, \code{\link[logger]{log_info}}
#'
#' @references
#' Daróczi, G. logger: A Lightweight, Modern and Flexible Logging Utility.
#' \url{https://daroczig.github.io/logger/}
#'
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of Open
#' Source Software, 6(57), 2959. \url{https://docs.ropensci.org/targets/}
#'
#' @author
#' {{< include /authors/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' LoggerPipelineEnvironment()
#' }
#'
#' @export
LoggerPipelineEnvironment <- function(){

  ## Registra somente dentro de um pipeline em execucao, onde o logger esta configurado
  if(!targets::tar_active()){
    return(FALSE)
  }

  ## Le o ambiente de execucao

  # Funcao do no que pediu o registro
  operationName <- deparse1(sys.call(-1L)[[1L]])

  # Lancamento do R, sessao e versao dos bancos
  sessionEnvironment <- SessionInfo()

  ## Grava o registro do ambiente; uma falha na gravacao avisa e o processo segue
  tryCatch(
    expr = rlang::exec(
      logger::log_info,
      OPERATION = operationName,
      !!!sessionEnvironment
    ),
    error = function(loggerError){
      cli::cli_warn("Falha ao gravar o registro do ambiente no log: {conditionMessage(loggerError)}")
    }
  )

  # Retorna ao concluir o registro
  return(invisible(TRUE))
}
####
## Fim
#
