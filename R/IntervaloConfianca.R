#' Calcula intervalo de confianca
#'
#' @param valores 
#'
#' @return
#' @export
#'
#' @examples
IntervaloConfianca <- function(valores){

  # Remove NAs
  valores <- stats::na.omit(valores)
  
  # Quantidade elementos
  n <- length(valores)
  
  # Calculo do intervalo de confianca
  ic <- c(
    IC_Ini = mean(valores) - (stats::qnorm(0.975) * (stats::sd(valores) / sqrt(n))),
    IC_Fim = mean(valores) + (stats::qnorm(0.975) * (stats::sd(valores) / sqrt(n)))
  ) 
  
  # Retorno da funcao
  return(ic)
}
####
## Fim
#
