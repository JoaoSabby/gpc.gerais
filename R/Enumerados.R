#' Extrai enumerados de uma tabela/campo
#'
#' @param tabelas 
#' @param campos 
#'
#' @return
#' @export
#'
#' @examples
Enumerados <- function(tabelas, campos){
  
  #### Valida parametros ####
  if(missing("tabelas")){
    ErroParametroNaoInformado("tabelas")
  }
  if(missing("campos")){
    ErroParametroNaoInformado("campos")
  }
  
  #### Processamento ####
  
  tabela <- stringr::str_c(
    "big",
    tabelas |> 
      tolower() |> 
      stringr::str_remove_all("big") 
  )

  campo <- toupper(campos)
  
  # Carrega metadados
  enumerados <- metadadosDatabase$Campos |> 
    dplyr::filter(
      Tabela %in% tabela,
      stringr::str_detect(Campo, campos)
    ) |> 
    dplyr::select(Tabela, Campo, Enumerados) |> 
    dplyr::arrange(Tabela, Campo) |> 
    tidyr::unnest() 
  
  # Retorno da funcao
  return(enumerados)
}
####
## Fim
#
