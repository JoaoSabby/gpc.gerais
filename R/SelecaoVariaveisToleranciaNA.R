#' Selecao das variaveis que atendem a fracao de tolerancia de NA
#'
#' @param dados 
#' @param fracaoToleranciaNA 
#'
#' @return
#' @export
#'
#' @examples
SelecaoVariaveisToleranciaNA <- function(dados, percToleranciaNA = 10){
 
  # Extrai variaveis que atendam a tolerancia de NA's
  variaveis <- dados |> 
    CountNA() |> 
    dplyr::filter(
      (PercNA <= percToleranciaNA)
    ) |> 
    dplyr::pull(Variavel)
  
  # Retorno da funcao
  return(variaveis) 
}
####
## Fim
#
