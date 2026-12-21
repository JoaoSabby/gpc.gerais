#' Busca chaves estrangeiras 
#'
#' @param filterRemoveTables 
#'
#' @returns
#' @export
#'
#' @examples
DbTableConstraintForeignKey <- function(filterRemoveTables){
  
  # Busca script de consulta
  scriptConstraintForeKey <- TemplateRead("oracle_query_foreign_keys.sql")
  
  # Executa query
  result <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = scriptConstraintForeKey
  ) |> 
    tibble::as_tibble() |>
    collect() |> 
    dplyr::transmute(
      TABLE_NAME = factor(TABLE_NAME),
      COLUMN_NAMES = factor(COLUMN_NAMES),
      REFERENCED_TABLE = factor(REFERENCED_TABLE),
      REFERENCED_COLUMN = factor(REFERENCED_COLUMN),
      CASCADE_RULE = factor(CASCADE_RULE),
      ENABLE_FLAG = as.logical(ENABLE_FLAG),
      VALIDATE_FLAG = as.logical(VALIDATE_FLAG)
    )
  print(result, n = 100)
  
  # Retorna tabela com todas as constrains
  return(result)
}
####
## Fim
# 
