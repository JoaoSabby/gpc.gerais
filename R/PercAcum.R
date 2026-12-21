#' Adiciona colunas de percentual e percentual acumulado
#'
#' @param dados 
#' @param coluna 
#'
#' @return
#' @export
#'
#' @examples
PercAcum <- function(dados){
  
  dados %<>% 
    dplyr::mutate(
      Perc = (n / sum(n) * 100L),
      PercAcum = cumsum(Perc)
    )
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
