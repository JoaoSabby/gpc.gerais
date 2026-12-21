#' Carrega trace do usuario
#'
#' @return
#' @export
#'
#' @examples
CarregarTrace <- function(usuario = Sys.info()["user"]){
  
  # Carrega trace do usuario
  
  projeto <- getwd() |> stringr::str_sub(22)
  
  dadosTrace <- data.table::fread(
    file = stringr::str_c(parSys$DirLog, projeto, "/TraceFunction_", usuario, ".log"),
    sep = ";"
  ) |> 
    tibble::as_tibble() |> 
    dplyr::transmute(
      Seq = dplyr::row_number(),
      Script = V1,
      Trace = V2,
      DataHora = lubridate::ymd_hms(V3),
      MemoriaMB = (V4 / 1024^2)
    ) 
  
  # Retorno da funcao
  return(dadosTrace)
}
####
## Fim
#
