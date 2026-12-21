#' Busca menor data da data de referencia
#'
#' @param tabela 
#'
#' @return
#' @export
#'
#' @examples
DbDataMin <- function(tabela = "HISTORICO_CLIENTE", amostra = FALSE){
  
  # Se esta processando amostra
  if(amostra){
    FuncaoDb <- Adb
  } else {
    FuncaoDb <- Db
  }
  
  # Coleta a data minima da tabela
  dbDataMin <- FuncaoDb(tabela) |> 
    dplyr::summarise(DbDataMin = min(DATA_REFERENCIA, na.rm = TRUE)) |> 
    collect() |> 
    dplyr::pull(DbDataMin) |> 
    lubridate::ymd()
  
  # Retorno da funcao
  return(dbDataMin) 
}
####
## Fim
#
