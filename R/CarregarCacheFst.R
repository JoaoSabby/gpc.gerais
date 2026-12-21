#' Carrega cache fst
#'
#' @param arquivoCache 
#'
#' @return
#' @export
#'
#' @examples
CarregarCacheFst <- function(arquivoCache){
  
  #### Valida parametros ####
  if(missing("arquivoCache")){
    ErroParametroNaoInformado("arquivoCache")
  }
  
  #### Processamento ####
  dados <- fst::read_fst(
    path = arquivoCache,
    as.data.table = FALSE
  ) |> 
    tibble::as_tibble()
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
