#' Carrega cache Feather
#'
#' @param arquivoCache 
#'
#' @return
#' @export
#'
#' @examples
CarregarCacheFeather <- function(arquivoCache){
  
  #### Valida parametros ####
  if(missing("arquivoCache")){
    ErroParametroNaoInformado("arquivoCache")
  }
  
  #### Processamento ####
  dados <- arrow::read_feather(
    path = arquivoCache
  ) |> 
    tibble::as_tibble()
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
