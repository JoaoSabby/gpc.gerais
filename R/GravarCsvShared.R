#' Grava arquivo csv para compartilhamento
#'
#' @param dados 
#' @param arquivo 
#'
#' @return
#' @export
#'
#' @examples
GravarCsvShared <- function(dados, arquivo){
 
  #### Valida parametros ####
  if(missing("dados")){
    ErroParametroNaoInformado("dados")
  }
  if(missing("arquivo")){
    ErroParametroNaoInformado("arquivo")
  }
  
  # Arquivo destino
  arquivo <- stringr::str_c(parSys$DirProjetos, "Shared/", arquivo, ".csv")
  
  # Salva arquivo
  data.table::fwrite(
    file = arquivo,
    x = dados, 
    sep = ";",
    dec = ",",
    row.names = FALSE,
    col.names = TRUE,
    append = FALSE
  )
  
  # Mensagem
  cat("\n" %+% crayon::yellow("Arquivo salvo em: ") %+% crayon::cyan(arquivo), "\n")

  # Funcao sem retorno
  invisible() 
}
####
## Fim
#
