#' Libera permissoes do sistema operacional
#'
#' @return
#' @export
#'
#' @examples
LiberarPermissoes <- function(){
  
  usuario_atual <- Sys.info()[["user"]]
  
  # Executa chmod apenas se o usuário não for bdq999, pois é este quem define as permissões das pasta banri e ufrgs
  if (usuario_atual != "bdq999"){
    
    # Libera permissões
    system(stringr::str_c("chmod -Rf 775 ", parSys$DirProjetos))
    system(stringr::str_c("chmod -Rf 777 ", parSys$DirDados))
    system(stringr::str_c("chmod -Rf 777 ", parSys$DirLog))
    system(stringr::str_c("chmod -Rf 777 ", parSys$DirBackupProjetos))
  }
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
