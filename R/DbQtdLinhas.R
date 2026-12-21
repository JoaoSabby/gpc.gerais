#' Quantidade de registros de uma tabela
#'
#' @param tabela 
#'
#' @return
#' @export
#'
#' @examples
DbQtdLinhas <- function(tabela){
  
  # Retorna a tabela
  qtdLinhas <- Db(tabela) |> 
    dplyr::summarise(MAX(GPC_ID)) |> 
    collect() |> 
    dplyr::pull()
  
  # Retorno da funcao
  return(qtdLinhas)
}
####
## Fim
#
