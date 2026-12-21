#' Salvar cache Rdata
#'
#' @param ... 
#'
#' @return
#' @export
#'
#' @examples
SalvarCacheRdata <- function(dados, arquivoRdata){
  
  # Deleta arquivo
  file.remove(arquivoRdata)
  
  # Salva Cache
  Msg(crayon::red("Salvando cache dos dados (Rdata)..."))
  save(
    dados,
    file = arquivoRdata
  )
  Msg(crayon::green("Cache dos dados salvo"))
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
