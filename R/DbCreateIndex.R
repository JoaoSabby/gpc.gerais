#' Cria indice em tabelas
#'
#' @param nomeTabela 
#'
#' @return
#' @export
#'
#' @examples
DbCreateIndex <- function(nomeTabela, camposIndice){
  
  
  Msg("Criando indice com os campos ", stringr::str_c(camposIndice, collapse = ", "), " na tabela ", nomeTabela)
  
  # Cria indice
  try(
    expr = dplyr::db_create_index(
      con = ConexaoDB(),
      table = nomeTabela,
      columns = camposIndice,
      name = stringr::str_c(
        "INDEX_", nomeTabela
      ),
      unique = FALSE
    ),
    silent = TRUE
  )
  
  # Comita criacao da tabelas
  DBI::dbCommit(
    conn = ConexaoDB()
  )
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
