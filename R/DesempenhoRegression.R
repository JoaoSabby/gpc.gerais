#' Desempenho modelo Regression 
#'
#' @param gabarito 
#' @param predicao 
#'
#' @return
#' @export
#'
#' @examples
DesempenhoRegression <- function(gabarito, predicao){
  
  # Metricas
  Metricas <- yardstick::metric_set(
    rmse,
    mae,
    mase,
    msd
  )
  
  # Desempenho
  desempenho <- tibble::tibble(
    Gabarito = gabarito,
    Predicao = predicao
  ) |> 
    Metricas(
      Gabarito,
      Predicao
    ) |> 
    dplyr::transmute(
      Metric = .metric,
      Value = .estimate
    ) |> 
    tibble::add_row(
      Metric = "medae",
      Value = stats::median(abs(gabarito - predicao))
    ) |> 
    dplyr::mutate(
      Metric = dplyr::case_when(
        (Metric == "rmse")  ~ "Root mean squared error",
        (Metric == "mae")   ~ "Mean absolute error",
        (Metric == "medae") ~ "Median absolute error",
        (Metric == "mase")  ~ "Mean absolute scaled error",
        (Metric == "msd")   ~ "Mean signed deviation"
      )
    )

  # Retorno da funcao
  return(desempenho)
}
####
## Fim
#
