#' @title Obter a Conexão com o Oracle Database
#'
#' @usage
#' ConexaoDB()
#'
#' @description
#' Retorna a conexão global `conexaoDB` com o Oracle Database ou cria uma nova conexão,
#' quando não existe conexão Oracle no ambiente global.
#'
#' @details
#' A conexão existente (objeto `conexaoDB` do ambiente global) é reutilizada quando é
#' da classe `OraConnection`. Caso contrário, as conexões abertas são encerradas por
#' \code{\link{DbDisconnectAll}} e uma nova conexão é criada com
#' \code{\link[ROracle]{Oracle}}, usando as variáveis de ambiente `GPC_ORACLE_DB_USER`,
#' `GPC_ORACLE_DB_PASS` e o banco de `GPC_ORACLE_DB_NAME` (alias TNS) ou, sem ele, de
#' `GPC_ORACLE_DB_HOST`:`GPC_ORACLE_DB_PORT`/`GPC_ORACLE_DB_SERV` (easy connect), lidas por
#' \code{\link{ReadEnvironmentVariable}}, com leitura e escrita em lotes de 250.000
#' linhas. Antes de
#' conectar, `ORA_SDTZ` é fixada em `UTC`, para que a sessão Oracle use o mesmo fuso do
#' R (`TZ = "UTC"`, fixado por \code{\link{Library}}).
#'
#' Fora do RStudio (execução em lote), a sessão recebe o perfil padrão de leitura, pela
#' procedure `CONFIG_SESSION_OLAP_READ` (template
#' `oracle_create_procedure_CONFIG_SESSION_OLAP_READ.sql`), que precisa existir no schema.
#'
#' A função não testa se a conexão reutilizada continua válida; essa recuperação é
#' feita por \code{\link{Db}}, que descarta a conexão e tenta novamente em caso de erro.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(ConexaoDB, code = FALSE),
#'   "ConexaoDB_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ConexaoDB, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "ConexaoDB_dependencias")`
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(ConexaoDB, code = FALSE), "ConexaoDB")`
#'
#' @returns Objeto `OraConnection`, também atribuído a `conexaoDB` no ambiente global.
#'
#' @seealso \code{\link{Db}}, \code{\link{DbDisconnectAll}}, \code{\link[DBI]{dbConnect}}
#'
#' @references
#' Mukhin, D.; James, D. A.; Luciani, J. ROracle: OCI Based Oracle Database Interface.
#' \url{https://cran.r-project.org/package=ROracle}
#'
#' @author
#' {{< include /authors/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' DBI::dbGetQuery(ConexaoDB(), "SELECT 1 FROM DUAL")
#' }
#'
#' @importFrom DBI dbConnect dbGetQuery
#' @importFrom glue glue
#' @importFrom ROracle Oracle
#' @importFrom rstudioapi isAvailable
#' @export
ConexaoDB <- function(){

  # Conexao Oracle guardada na sessao global; NULL quando ainda nao existe
  conexaoDB <- get0("conexaoDB", envir = globalenv())
  
  # Retorna a conexao existente quando ja e uma conexao Oracle valida no ambiente global
  if(!is.null(conexaoDB) && ((as.character(class(conexaoDB))) == 'OraConnection')){
    # Retorna conexao
    return(conexaoDB)
  }
  
  # Se possui conexao aberta em outro banco de dados ou nao reconhecida
  if(!is.null(conexaoDB)){
    # Desconecta do banco
    try(DbDisconnectAll(), silent = TRUE)
  }
  
  # Banco Oracle: alias TNS em GPC_ORACLE_DB_NAME ou, sem ele, host:porta/servico (easy connect)
  oracleDsn <- Sys.getenv("GPC_ORACLE_DB_NAME")
  if(!nzchar(oracleDsn)){
    oracleDsn <- stringr::str_c(
      ReadEnvironmentVariable("GPC_ORACLE_DB_HOST"), ":",
      ReadEnvironmentVariable("GPC_ORACLE_DB_PORT"), "/",
      ReadEnvironmentVariable("GPC_ORACLE_DB_SERV")
    )
  }

  # Fixa o fuso da sessao Oracle em UTC, lido pelo OCI na abertura da sessao
  Sys.setenv(ORA_SDTZ = "UTC")

  # Cria conexao com banco de dados
  conexaoDB <- tryCatch(
    expr = DBI::dbConnect(
      drv = ROracle::Oracle(
        unicode_as_utf8 = FALSE,
        sparse = FALSE,
        ora.attributes = FALSE,
        ora.objects = FALSE,
        interruptible = FALSE
      ),
      dbname = oracleDsn,
      username = ReadEnvironmentVariable("GPC_ORACLE_DB_USER"),
      password = ReadEnvironmentVariable("GPC_ORACLE_DB_PASS"),
      prefetch = TRUE,
      bulk_read = 250000L,
      bulk_write = 250000L,
      stmt_cache = 1000L,
      external_credentials = FALSE, 
      sysdba = FALSE
    ),
    error = function(erro){
      stop(glue::glue("
        ERRO FATAL ao criar a conexão com Oracle database
        ---------------
        {erro$message}"
      ), call. = TRUE)
    }
  )
  
  # Guarda a conexao na sessao global, reaproveitada nas chamadas seguintes
  assign("conexaoDB", value = conexaoDB, envir = globalenv())

  # Perfil padrao da sessao: leitura OLAP (o de gravacao vai no bloco do oraduck_execute)
  configSessionOLAP <- "BEGIN CONFIG_SESSION_OLAP_READ; END;"
  
  # Se NAO esta no console do RStudio
  if(!rstudioapi::isAvailable()){  
      
    # Configuracoes de otimizacao da sessao
    tryCatch(
      expr = DBI::dbGetQuery(
        conn = conexaoDB, 
        statement = configSessionOLAP
      ),
      error = function(erro) {
        stop(glue::glue("
          ERRO FATAL ao configurar a conexão com Oracle database
          ---------------
          {erro$message}"
        ), call. = TRUE)
      }
    )
  }    
  
  # Retorna conexao com banco de dados
  return(conexaoDB)
}
####
## Fim
#

