#' Predicao modelo tidymodel Regression
#'
#' @param modelo 
#' @param dadosTeste 
#'
#' @return
#' @export
#'
#' @examples
PredictTidymodelRegression <- function(modelo, dadosTeste){
  
  # Predicao modelo XGBoost Regression
  predicao <- stats::predict(
    modelo,
    dadosTeste
  )$.pred
  
  # Retorno da funcao
  return(predicao)  
}
####
## Fim
#
