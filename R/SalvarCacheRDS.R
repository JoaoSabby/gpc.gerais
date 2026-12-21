#' Salvar cache RDS
#'
#' @param dados 
#' @param arquivoRDS 
#'
#' @return
#' @export
#'
#' @examples
SalvarCacheRDS <- function(dados, arquivoRDS){
  
  # Deleta arquivo
  file.remove(arquivoRDS)
  
  # Salva Cache
  Msg(crayon::red("Salvando cache dos dados (RDS)..."))
  saveRDS(
    object = dados,
    file = arquivoRDS
  )
  Msg(crayon::green("Cache dos dados salvo"))
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
