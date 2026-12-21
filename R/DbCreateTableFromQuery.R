#' Cria tabela a partir de uma query
#'
#' @param query 
#' @param nomeTabela 
#' @param camposIndice 
#'
#' @return
#' @export
#'
#' @examples
DbCreateTableFromQuery <- function(query, nomeTabela, camposIndice){
  
  # Marca o momento do inicio do processo
  iniTime <- Sys.time()
  
  # Cria tabela
  try(
    expr = DBI::dbSendQuery(
      conn = ConexaoDB(),
      statement = stringr::str_c(
        "DROP TABLE ", nomeTabela
      )
    ),
    silent = TRUE
  )  
  
  # Se possui codigo de cliente nas colunas
  if("SEQUENCIA_CLIENTE" %in% colnames(query)){
    orderBy <- "ORDER BY SEQUENCIA_CLIENTE"
  } else {
    orderBy <- ""
  }
  
  # Cria tabela
  DBI::dbExecute(
    conn = ConexaoDB(),
    statement = glue::glue(
      'CREATE TABLE {nomeTabela} NOLOGGING AS ({sql_render(query)}) {orderBy}'
    )
  )
  
  # Se possui indices
  if(!missing(camposIndice)){
    
    # Se possui indices
    if(length(camposIndice) > 0){
      
      # Cria indices
      DbCreateIndex(
        nomeTabela = nomeTabela, 
        camposIndice = camposIndice
      )
    }
  }
  
  # Tempo total
  totTime <- Sys.time() - iniTime
  
  # Tempo do processamento
  Msg(crayon::silver(glue::glue("Tempo total de processamento {round(as.numeric(Sys.time() - iniTime), 2)} {attr(totTime, 'units')}")))
  
  # Retorna sucesso
  return(invisible(TRUE))
}
####
## Fim
#
