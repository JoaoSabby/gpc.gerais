#' Extrair sub amostra de clientes
#'
#' @param dados 
#' @param perc 
#'
#' @return
#' @export
#'
#' @examples
ExtrairSubAmostraCli <- function(dados, qtdClientes = 200){
  
  # Extrair sub amostra de clientes
  dados %<>% 
    dplyr::semi_join(
      dados |> 
        dplyr::distinct(Cli) |> 
        dplyr::sample_n(qtdClientes),
      by = "Cli"
    )
  
  # Retorno da funcao
  return(dados) 
}
####
## Fim
#
