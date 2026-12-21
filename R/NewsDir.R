#' Novos arquivos de dados
#'
#' @return
#' @export
#'
#' @examples
NewsDir <- function(caminho = parSys$DirSaidaExratores){
  
  # Novos arquivos
  arquivos <- dir(
    path = caminho,
    pattern = ".*\\.txt$",
    ignore.case = TRUE,
    full.names = TRUE
  ) |> 
    file.info() |> 
    tibble::rownames_to_column() |> 
    tibble::as_tibble() |> 
    dplyr::select(rowname, size, mtime) |> 
    dplyr::rename(
      Arquivo = rowname,
      GB = size,
      Data = mtime
    ) |> 
    dplyr::mutate(GB = (GB / 1024^3)) |> 
    dplyr::arrange(dplyr::desc(Data))
  
  # Retorno da funcao
  return(arquivos)
}
####
## Fim
#
