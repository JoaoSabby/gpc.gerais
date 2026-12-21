#' Quantil 75
#'
#' @param valores 
#'
#' @return
#' @export
#'
#' @examples
Quantil_75 <- function(valores){
  
  # Quantil 25
  resultado <- stats::quantile(valores, probs = 0.75)
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#
