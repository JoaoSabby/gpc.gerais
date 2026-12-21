#' Cria histograma
#'
#' @param vetor 
#' @param main 
#' @param xlab 
#' @param ylab 
#'
#' @return
#' @export
#'
#' @examples
Histograma <- function(vetor, main, xlab, ylab){
  
  # Cria grafico
  grafico <- ggplot2::qplot(
    vetor,
    geom = "histogram",
    binwidth = 0.5,
    main = main,
    ylab = ylab,
    xlab = xlab,
    fill = I("blue")
  )
  
  # Exibe grafico
  print(grafico)
  
  # Retorno da funcao
  return(grafico)
}
####
## Fim
#
