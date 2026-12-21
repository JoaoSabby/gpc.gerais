#' @title Executar o Backup Diário na Inicialização
#'
#' @usage
#' BackupSetup()
#'
#' @description
#' Executa \code{\link{Backup}} quando o arquivo de backup do dia ainda não existe.
#'
#' @details
#' O arquivo verificado é `<GPC_PATH_BACKUP>/Backup_AAAAMMDD.zip`. Assim, a
#' chamada na inicialização do projeto gera no máximo um backup por dia.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(BackupSetup, code = FALSE),
#'   "BackupSetup_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BackupSetup, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "BackupSetup_dependencias")`
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(BackupSetup, code = FALSE), "BackupSetup")`
#'
#' @returns `NULL`, invisível. A função é chamada pelo efeito colateral.
#'
#' @seealso \code{\link{Backup}}, \code{\link{Recovery}}
#'
#' @references
#' Nenhuma referência verificável identificada.
#'
#' @author
#' {{< include /authors/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' BackupSetup()
#' }
#'
#' @importFrom crayon blue
#' @importFrom stringr str_c str_remove_all
#' @export
BackupSetup <- function(){
  
  # Se nao fez o backup do dia
  if(!file.exists(file.path(ReadEnvironmentVariable("GPC_PATH_BACKUP"), stringr::str_c("Backup_", stringr::str_remove_all(Sys.Date(), "-"), ".zip")))){
    # Mensagem de inicio do backup
    Msg(crayon::blue("Processando backup no setup..."), tipo = "print")
    # Faz backup
    Backup()
  }
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
