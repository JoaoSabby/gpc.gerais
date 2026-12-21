#' Calcula a frequencia de colunas discretas
#'
#' @param dbQuery 
#' @param colunasDisc 
#'
#' @returns
#' @export
#'
#' @examples
DbSummaryFrequency <- function(dbQuery, colunasDisc){
  
  frequencyData <- colunasDisc |>
    purrr::map(\(columnName){
      dbQuery |>
        dplyr::count(.data[[columnName]], name = "QTD") |>
        dplyr::transmute(
          COLUMN_NAME = !!columnName,
          CATEGORY = as.character(.data[[columnName]]),
          QTD
        )
    }) |>
    purrr::reduce(union_all) |>
    dplyr::arrange(COLUMN_NAME, CATEGORY)
  
    return(frequencyData)
}
####
## Fim
#
