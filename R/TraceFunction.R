#' Registra entrada na funcao
#'
#' @param nomeFuncao 
#'
#' @return
#' @export
#'
#' @examples
TraceFunction <- function(nomeFuncao, trace, usuario = Sys.info()["user"]){
  
  projeto <- getwd() |> stringr::str_sub(22)
  
  # Grava trace
  readr::write_lines(
    x = stringr::str_c(nomeFuncao, ";", trace, ";", Sys.time(), ";", lobstr::mem_used()),
    path = stringr::str_c(parSys$DirLog, projeto, "/TraceFunction_", usuario, ".log"),
    append = TRUE
  )

  # Funcao sem retorno
  invisible()
}
####
## Fim
#
