#' Retorna o valor da primeira linha do grupo baseado na ordenacao
#'
#' @param colName Symbol. Nome da coluna alvo (sem aspas).
#' @param colOrdem Symbol. Coluna de ordenacao temporal (Padrao: Data).
#' @return Objeto SQL para execucao no banco.
#' @examples
#' # Busca o saldo inicial correspondente a menor DataReferencia
#' tabela |> summarise(inicial = DbFirst(Saldo, DataReferencia))
#' @export
DbFirst <- function(colName, colOrdem = Data) {
  
  # NSE: Captura os argumentos como expressoes e converte para texto
  colNameStr <- rlang::as_label(rlang::enquo(colName))
  colOrdemStr <- rlang::as_label(rlang::enquo(colOrdem))
  
  # Similar ao DbLast, mas foca no inicio do periodo (FIRST). O MIN e usado apenas para 
  # desempatar duplicidades exatas, garantindo determinismo na execucao.
  querySQL <- glue::glue("MIN({colNameStr}) KEEP (DENSE_RANK FIRST ORDER BY {colOrdemStr})")
  
  # Converte a string para classe SQL para impedir que o dbplyr escape o comando como texto literal
  querySQL <- dplyr::sql(querySQL)
  
  # Retorno da funcao
  return(querySQL)
}
####
## Fim
#
