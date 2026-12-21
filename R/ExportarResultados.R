#' Exporta resultados para zip no Shared
#'
#' @return
#' @export
#'
#' @examples
ExportarResultados <- function(projeto){
  
  # Se estiver em sub pasta
  if(stringr::str_detect(projeto, "/")){
    nomeProjeto <- stringr::str_extract(
      string = projeto,
      pattern = "/.*"
    ) |> 
      stringr::str_remove("/")
  } else {
    nomeProjeto <- projeto
  }
  
  destino <- stringr::str_c(
    parSys$DirProjetos,
    "Shared/",
    nomeProjeto,
    "/PROJGCUF.",
    nomeProjeto,
    ".zip"
  )
  
  origem <- dir(
    path = stringr::str_c(
      parSys$DirProjetos,
      projeto,
      "/Resultados/"
    ),
    pattern = ".*\\.",
    ignore.case = TRUE,
    full.names = TRUE,
    recursive = FALSE
  )
  
  # Elimina arquivo destino
  file.remove(destino)
  
  # Gera exportacao
  zip::zip(
    zipfile = destino,
    files = origem
  )
  
  Msg("Resultados compactados em: ", crayon::bold(crayon::yellow(crayon::underline(destino))))
  
  # Sem retorno
  invisible()
}
####
## Fim
#
