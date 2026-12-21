#' @title Ler o Ambiente de Execução da Sessão R
#'
#' @usage
#' SessionInfo()
#'
#' @description
#' Reúne em uma lista nomeada as informações do ambiente em que a sessão R executa:
#' comando de lançamento, alocador de memória, versão do \code{numactl}, versão do R,
#' bibliotecas de álgebra linear, sistema operacional e versões do Oracle, do DuckDB e,
#' quando em uso, do Valkey.
#'
#' @details
#' A função lê cada informação de uma fonte própria:
#'
#' | Campo | Fonte |
#' |---|---|
#' | `R_LAUNCH_CMD` | variável de ambiente `R_LAUNCH_CMD`, gravada pelo wrapper de inicialização |
#' | `MIMALLOC_VERSION` | pasta da versão no caminho real de `LD_PRELOAD` (`mimalloc/<versão>/`) |
#' | `NUMACTL_VERSION` | `rpm -q numactl`, quando `rpm` e `numactl` existem no sistema |
#' | `R_VERSION`, `BLAS`, `LAPACK`, `RUNNING` | \code{utils::sessionInfo()} |
#' | `ORACLE_VERSION` | coluna `VERSION_FULL` de `SYS.PRODUCT_COMPONENT_VERSION` |
#' | `DUCKDB_VERSION` | template `duckdb_query_duckdb_version.sql` |
#' | `VALKEY_VERSION` | comando `INFO server`, só quando `R_DB_KEY_VALUE` vale `valkey` |
#'
#' Campo sem fonte disponível fica `NA`. A leitura do Oracle e do DuckDB não grava
#' registro no log do pipeline (`logger = FALSE`).
#'
#' ::: {.callout-note}
#' A função abre as conexões com o Oracle e com o DuckDB quando ainda não existem, pois
#' consulta a versão de cada banco.
#' :::
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(SessionInfo, code = FALSE), "SessionInfo")`
#'
#' @return Lista nomeada com os campos `R_LAUNCH_CMD`, `MIMALLOC_VERSION`,
#'   `NUMACTL_VERSION`, `R_VERSION`, `BLAS`, `LAPACK`, `RUNNING`, `ORACLE_VERSION`,
#'   `DUCKDB_VERSION` e `VALKEY_VERSION`, cada um com um texto ou `NA`.
#'
#' @seealso \code{\link{LoggerPipelineEnvironment}}, \code{\link{Db}},
#'   \code{\link{DuckdbGetQueryTemplate}}, \code{\link{ValkeyConnection}},
#'   \code{\link[utils]{sessionInfo}}
#'
#' @references
#' R Core Team. sessionInfo: Collect Information About the Current R Session.
#' \url{https://stat.ethz.ch/R-manual/R-devel/library/utils/html/sessionInfo.html}
#'
#' Oracle Database Reference. PRODUCT_COMPONENT_VERSION.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/23/refrn/PRODUCT_COMPONENT_VERSION.html}
#'
#' Valkey Documentation. INFO.
#' \url{https://valkey.io/commands/info/}
#'
#' @author
#' {{< include /authors/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' sessionEnvironment <- SessionInfo()
#' sessionEnvironment$ORACLE_VERSION
#' }
#'
#' @export
SessionInfo <- function(){

  ## Le o lancamento do R: comando, alocador de memoria e afinidade de CPU

  # Comando que lancou o R, gravado pelo wrapper de inicializacao
  launchCommand <- Sys.getenv("R_LAUNCH_CMD")

  # Caminho real do alocador pre-carregado; o link latest esconde a versao
  preloadPath <- normalizePath(Sys.getenv("LD_PRELOAD"), mustWork = FALSE)

  # Versao do mimalloc tirada da pasta /opt/hpc/mimalloc/<versao>
  mimallocVersion <- stringr::str_match(preloadPath, "mimalloc/([^/]+)/")[, 2L]

  # Versao do pacote numactl do sistema; sem rpm ou sem numactl, fica NA
  numactlVersion <- NA_character_

  # numactl instalado e rpm disponivel para a consulta
  isNumactlPackage <- nzchar(Sys.which("rpm")) && nzchar(Sys.which("numactl"))

  # Consulta o rpm quando o numactl existe
  if(isNumactlPackage){
    numactlVersion <- system2(
      command = "rpm",
      args = c("-q", "--qf", "%{VERSION}-%{RELEASE}", "numactl"),
      stdout = TRUE
    )
  }

  ## Le a sessao do R: versao, bibliotecas de algebra linear e sistema
  rSession <- utils::sessionInfo()

  ## Le a versao dos bancos de dados

  # Versao completa do Oracle
  oracleVersion <- Db(
    tableName = "PRODUCT_COMPONENT_VERSION",
    schemaName = "SYS",
    exibirTabela = FALSE
  ) |>
    dplyr::filter(stringr::str_like(PRODUCT, "Oracle Database%")) |>
    DbPull(
      columnName = "VERSION_FULL",
      logger = FALSE
    )

  # Versao do DuckDB
  duckdbVersion <- DuckdbGetQueryTemplate(
    fileTemplate = "duckdb_query_duckdb_version.sql",
    logger = FALSE
  )

  # Versao do Valkey, so quando ele guarda a configuracao
  valkeyVersion <- NA_character_

  # Valkey em uso como armazenamento da configuracao
  isValkeyStore <- (Sys.getenv("R_DB_KEY_VALUE") == "valkey")

  # Le a secao server do INFO do Valkey
  if(isValkeyStore){
    valkeyVersion <- stringr::str_match(
      ValkeyConnection()$INFO("server"),
      "valkey_version:([^\r\n]+)"
    )[, 2L]
  }

  ## Monta o ambiente de execucao
  sessionEnvironment <- list(
    R_LAUNCH_CMD = launchCommand,
    MIMALLOC_VERSION = mimallocVersion,
    NUMACTL_VERSION = numactlVersion,
    R_VERSION = rSession$R.version$version.string,
    BLAS = rSession$BLAS,
    LAPACK = rSession$LAPACK,
    RUNNING = rSession$running,
    ORACLE_VERSION = dplyr::first(oracleVersion),
    DUCKDB_VERSION = duckdbVersion$DUCKDB_VERSION,
    VALKEY_VERSION = valkeyVersion
  )

  # Retorna o ambiente de execucao
  return(sessionEnvironment)
}
####
## Fim
#
