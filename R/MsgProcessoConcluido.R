#' Mensagem padrao de processo concluido
#'
#' @return
#' @export
#'
#' @examples
MsgProcessoConcluido <- function(){
  
  # Exibe mensagem de processo concluido
  Msg(crayon::bgBlack(crayon::bold(crayon::cyan("Processo concluido!"))))
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
