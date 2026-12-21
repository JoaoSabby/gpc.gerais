#' @title Ler uma Variável de Ambiente Obrigatória
#'
#' @usage
#' ReadEnvironmentVariable(variableName)
#'
#' @description
#' Lê o valor de uma variável de ambiente obrigatória do pacote, definida no
#' `.Renviron`, e interrompe com mensagem clara quando ela não está definida ou está
#' vazia.
#'
#' @details
#' Substitui a leitura do objeto global `parSys` pelas variáveis de ambiente
#' `GPC_<CLASSE>_<OBJETO>`, que valem igualmente na sessão principal e nos workers do
#' \pkg{crew}, pois o R as lê do `.Renviron` ao iniciar cada processo. A ausência da
#' variável não tem valor padrão escondido: a função para e informa o nome da variável
#' que falta.
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(ReadEnvironmentVariable, code = FALSE), "ReadEnvironmentVariable")`
#'
#' @param variableName Texto escalar com o nome da variável de ambiente, por exemplo
#'   `"GPC_ORACLE_DB_USER"`.
#'
#' @return Texto escalar com o valor da variável.
#'
#' @seealso \code{\link[base]{Sys.getenv}}, \code{\link{ConexaoDB}},
#'   \code{\link{DuckdbConnection}}, \code{\link{Backup}}
#'
#' @references
#' R Core Team. Startup: Initialization at Start of an R Session.
#' \url{https://stat.ethz.ch/R-manual/R-devel/library/base/html/Startup.html}
#'
#' @author
#' {{< include /authors/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' oracleUser <- ReadEnvironmentVariable("GPC_ORACLE_DB_USER")
#' }
#'
#' @export
ReadEnvironmentVariable <- function(variableName){

  ## Le o valor da variavel de ambiente
  variableValue <- Sys.getenv(variableName)

  ## Variavel ausente ou vazia interrompe com o nome da variavel
  if(!nzchar(variableValue)){
    cli::cli_abort(
      "A variável de ambiente {variableName} não está definida no .Renviron.",
      call = rlang::caller_env()
    )
  }

  # Retorna o valor da variavel
  return(variableValue)
}
####
## Fim
#
