#' Preenche valores nulos com o ultimo valor valido na serie temporal
#'
#' @param colName Symbol. Coluna com lacunas a preencher (sem aspas).
#' @param colOrdem Symbol. Coluna de tempo (Padrao: Data).
#' @param colParticao Symbol. Coluna de agrupamento do cliente (Padrao: Cli).
#' @return Objeto SQL para execucao no banco.
#' @examples
#' # Preenche os dias sem saldo com o ultimo saldo conhecido do cliente
#' tabela |> mutate(saldo_ok = DbFillLast(Saldo, Data, Cli))
#' @export
DbFillLast <- function(colName, colOrdem = Data, colParticao = Cli) {
  
  # NSE: Captura todos os argumentos como strings
  colNameStr <- rlang::as_label(rlang::enquo(colName))
  colOrdemStr <- rlang::as_label(rlang::enquo(colOrdem))
  colParticaoStr <- rlang::as_label(rlang::enquo(colParticao))
  
  # Implementa a logica LOCF (Last Observation Carried Forward) usando IGNORE NULLS.
  # A janela UNBOUNDED PRECEDING garante que o Oracle olhe para todo o historico passado para encontrar um valor valido.
  querySQL <- glue::glue(
    "LAST_VALUE({colNameStr} IGNORE NULLS) OVER (PARTITION BY {colParticaoStr} ORDER BY {colOrdemStr} ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)"
  )
  
  # Converte a string para classe SQL para impedir que o dbplyr escape o comando como texto literal
  querySQL <- dplyr::sql(querySQL)
  
  # Retorno da funcao
  return(querySQL)
}
####
## Fim
#
