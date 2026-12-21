#' Concatena valores de texto em uma unica string com separador
#'
#' @param colName Coluna de texto a concatenar (sem aspas).
#' @param separador Caractere separador (Padrao: ", ").
#' @param colOrdem (Opcional) Coluna para ordenar a lista.
#' @return Objeto SQL para execucao no banco.
#' @examples
#' # Cria uma lista de produtos comprados separados por virgula
#' tabela |> summarise(lista = DbStrAgg(NomeProduto, ", "))
#' @export
DbStrAgg <- function(colName, separador = ", ", colOrdem) {
  
  # NSE: Captura a coluna principal
  colNameStr <- rlang::as_label(rlang::enquo(colName))
  
  # Verifica se colOrdem foi fornecida. Se nao (quo_is_null), usa a propria colName
  quoOrdem <- rlang::enquo(colOrdem)
  ordemFinalStr <- if(rlang::quo_is_null(quoOrdem)) colNameStr else rlang::as_label(quoOrdem)
  
  # O LISTAGG realiza a concatenacao no servidor. A clausula ON OVERFLOW TRUNCATE (Oracle 12c+) 
  # e vital para evitar falhas de execucao caso a string resultante exceda 4000 bytes.
  querySQL <- glue::glue(
    "LISTAGG({colNameStr}, '{separador}') WITHIN GROUP (ORDER BY {ordemFinalStr}) ON OVERFLOW TRUNCATE '...' WITH COUNT"
  )
  
  # Converte a string para classe SQL para impedir que o dbplyr escape o comando como texto literal
  querySQL <- dplyr::sql(querySQL)
  
  # Retorno da funcao
  return(querySQL)
}
####
## Fim
#
