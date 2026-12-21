#' Consulta de tabelas com particao range interval
#'
#' @returns
#' @export
#'
#' @examples
DbQueryPartitionRangeInterval <- function(){
  
  # Bloco PL/SQL consolidado para orquestrar as diretivas de coleta mecanica
  cli::cli_progress_step("Monta sql")
  instrucaoColeta <- TemplateRead(
    fileTemplate = "query_partition_range_interval.sql"
  )
  cat((crayon::italic(crayon::silver(crayon::bold(instrucaoColeta)))), sep = "\n")
  
  # Submete o pacote de instrucoes para processamento no servidor do banco de dados
  cli::cli_progress_step("Inicio do processamento do sql")
  dados <- DBI::dbGetQuery(
    conn      = ConexaoDB(),
    statement = instrucaoColeta
  ) |> 
    tibble::as_tibble()
  cli::cli_progress_step("Processament concluído")
  cli::cli_progress_done()
  
  # Retorna status ok
  return(dados)
}
####
## Fim
# 
