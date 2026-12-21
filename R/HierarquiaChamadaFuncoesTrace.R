#' Hirarquia de chamada de funcoes do trace
#'
#' @return
#' @export
#'
#' @examples
HierarquiaChamadaFuncoesTrace <- function(){
  
  # Carrega dados de trace
  dadosTrace <- CarregarTrace()
  
  # Inicializa identacao
  identacao <- -1L
  
  resultado <- tibble::tibble(
    Linha = character()
  )
  
  # Exibe hierarquia
  for(linha in 1:nrow(dadosTrace)){
    
    if(dadosTrace$Trace[linha] == "Entrou"){
      
      identacao <- identacao + 1L
      
      resultado %<>% 
        dplyr::bind_rows(
          tibble::tibble(
            Linha = stringr::str_c(
              stringr::str_c(
                rep(
                  x = " ",
                  times = identacao
                ),
                collapse = ""
              ),  
              dadosTrace$Script[linha]
            )
          )
        )
      
    } else {
      identacao <- identacao - 1L
    }
  }
  
  # Retorna trace
  return(resultado)
}
####
## Fim
#
