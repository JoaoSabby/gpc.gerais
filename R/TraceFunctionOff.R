#' Destativa o trace de funcoes
#'
#' @return
#' @export
#'
#' @examples
TraceFunctionOff <- function(usuario = Sys.info()["user"]){
  
  # Mensagem de TraceFunction ligado
  Msg(crayon::bold(crayon::yellow("TraceFunction: ")), crayon::bold(crayon::red("OFF")))
  
  projeto <- getwd() |> stringr::str_sub(22)
  
  file.remove(
    stringr::str_c(parSys$DirLog, projeto, "/TraceFunction_", usuario, ".log")
  )
  
  # Cria com default nao ativo
  traceAtivo <<- FALSE
  
  # Funcao sem retorno
  invisible() 
}
####
## Fim
#
