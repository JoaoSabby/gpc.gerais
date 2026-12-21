#' Consulta particoes
#'
#' @param tableName Nome da tabela
#'
#' @returns Consulta de particoes
#' @export
#'
#' @examples
DbQueryPartitionDATA_REFERENCIA <- function(tableName = "HISTORICO_CLIENTE"){
  
  # Padrao maiusculo
  tableName <- toupper(tableName)
  
  # Busca particoes
  particoes <- DbQueryPartition(
    tableName = tableName
  )
    
  # Adiciona a maior DATA_REFERENCIA por particao
  dados <- particoes |> 
    dplyr::mutate(
      DATA_REFERENCIA = purrr::map(
        .x = PARTITION_NAME,
        .f = function(partition_name){
          DBI::dbGetQuery(
            conn = ConexaoDB(),
            statement = glue::glue("SELECT MAX(DATA_REFERENCIA) DATA_REFERENCIA FROM {tableName} PARTITION ({partition_name})")
          ) |> 
            dplyr::pull(DATA_REFERENCIA) |> 
            lubridate::ymd()
        }
      ) |> 
        unlist() |> 
        as.Date()
    ) |> 
    dplyr::select(DATA_REFERENCIA, PARTITION_POSITION, PARTITION_NAME)
  
  # Retorna consulta de particoes
  return(dados)
}
####
## Fim
# 

