#' Percentual de variacao
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
PercVariacao <- function(vetor){
  
  # Calcula percentual de variacao
  percVariacao <- stats::sd(vetor) / mean(vetor) * 100L
  
  # Retorno da funcao
  return(percVariacao)
}
####
## Fim
#
