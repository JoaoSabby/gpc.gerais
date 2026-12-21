#' Salvar cache fst
#'
#' @param dados 
#' @param arquivoFst 
#'
#' @return
#' @export
#'
#' @examples
SalvarCacheFst <- function(dados, arquivoFst){
  
  # Deleta arquivo
  file.remove(arquivoFst)
  
  # Salva Cache
  Msg(crayon::red("Salvando cache dos dados (fst)..."))
  fst::write_fst(
    x = dados |> 
      as.data.frame(),
    path = arquivoFst
  )
  Msg(crayon::green("Cache dos dados salvo"))
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
