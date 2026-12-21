#' Title
#'
#' @param dados 
#' @param linha 
#'
#' @return
#' @export
#'
#' @examples
RowToColNames <- function(dados, linha = 1L){
 
  # Extrai linha e seta como nome das colunas
  dados %<>% 
    stats::setNames(
      nm = dados |> 
        dplyr::slice(linha) |> 
        t() |> 
        tibble::as_tibble() |> 
        dplyr::pull()
    ) |> 
    dplyr::slice(-linha)

  # Retorno da funcao
  return(dados) 
} 
####
## Fim
#
  
