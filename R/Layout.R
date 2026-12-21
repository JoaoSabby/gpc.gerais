#' Exibe layout de uma tabela
#'
#' @return
#' @export
#'
#' @examples
Layout <- function(tabela){
  
  #### Valida parametros ####
  if(missing("tabela")){
    ErroParametroNaoInformado("tabela")
  }
  
  #### Processamento ####
  
  tabela <- stringr::str_c(
    "big",
    tabela |> 
      tolower() |> 
      stringr::str_remove_all("big") 
  )
  
  # Extrai layout da tabela
  dados <- metadadosDatabase$Layouts |> 
    dplyr::filter(Tabela == tabela) |> 
    dplyr::select(-Tabela)
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
