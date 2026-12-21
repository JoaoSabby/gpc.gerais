#' Contabiliza quantidade de NA's por variavel
#'
#' @param dados 
#'
#' @return
#' @export
#'
#' @examples
CountNA <- function(dados){

  # Tabela com percentual de NA's por variavel
  dadosCountNA <- apply(
    X = dados,
    MARGIN = 2L,
    FUN = function(coluna){
      ((1 - (length(stats::na.omit(coluna)) / length(coluna))) * 100L)
    }
  ) |> 
    t() |> 
    t() |> 
    as.data.frame() |> 
    tibble::rownames_to_column() |> 
    tibble::as_tibble() |> 
    dplyr::rename(
      Variavel = rowname,
      PercNA = V1
    ) |> 
    dplyr::arrange(dplyr::desc(PercNA))

  # Retorno da funcao
  return(dadosCountNA)
}
####
## Fim
#
