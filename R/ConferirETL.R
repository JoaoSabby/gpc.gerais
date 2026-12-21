#' Confere a importacao com csv
#'
#' @param tableName 
#'
#' @returns
#' @export
#'
#' @examples
ConferirETL <- function(tableName = NA_character_){
  
  # Busca no dicionario
  tabela <- metadadosDatabase$NomesTabelas |> 
    dplyr::filter(
      Nome == tableName
    ) |> 
    dplyr::pull(Tabela)
  
  # Se nao encontrou
  if(length(tabela) == 0){
    stop("Tabela inexistente")
  }

  # Tabela com txt's de origem
  txtOrigem <- tibble::tibble(
    txt = list.files(
      path = "/soft/bdq/backup/csv",
      pattern = glue::glue("^{tabela}_[0-9]{{8}}\\.txt$"),
      full.names = TRUE,
      all.files = TRUE,
      recursive = TRUE,
      include.dirs = TRUE,
      ignore.case = TRUE
    )  
  )|> 
    dplyr::mutate(
      n_rows_origem = ContarLinhasCsv(txt),
      data = DataNoPrimeiroDia(lubridate::ymd(stringr::str_extract(basename(txt), "[0-9]{8}")))
    ) |> 
    dplyr::select(data, n_rows_origem, txt) |> 
    dplyr::arrange(txt) |> 
    dplyr::distinct(data, .keep_all = TRUE) |> 
    dplyr::arrange(data)

  
  # Tabela com csv's otimizados
  csvOtimizado <- tibble::tibble(
    csv = list.files(
      path = "/soft/bdq/data/ufrgs/gpc.etl.oracle/Dados",
      pattern = glue::glue("^{tabela}_{tableName}_[0-9]{{8}}\\.csv$"),
      full.names = TRUE,
      all.files = TRUE,
      recursive = TRUE,
      include.dirs = TRUE,
      ignore.case = TRUE
    )
  ) |> 
    dplyr::mutate(
      n_rows_otimizado = ContarLinhasCsv(csv),
      data = DataNoPrimeiroDia(lubridate::ymd(stringr::str_extract(csv, "[0-9]{8}.*$")))
    ) |> 
    dplyr::select(data, n_rows_otimizado, csv) |> 
    dplyr::arrange(csv) |> 
    dplyr::distinct(data, .keep_all = TRUE) |> 
    dplyr::arrange(data)
  
  # Busca quantidade de linhas
  dbTable <- Db("LOAD_REGISTRY") |> 
    dplyr::filter(
      !is.na(DATA_REFERENCIA),
      NOME_TABELA == tableName
    ) |> 
    dplyr::select(
      data = DATA_REFERENCIA,
      n_rows_oracle = QUANTIDADE_REGISTROS
    ) |>
    dplyr::arrange(data) |> 
    collect() |> 
    dplyr::left_join(
      DbQueryPartitionDATA_REFERENCIA(tableName) |>
        dplyr::filter(
          !is.na(DATA_REFERENCIA)
        ) |> 
        dplyr::transmute(
          data = DATA_REFERENCIA, 
          partition = PARTITION_NAME
        ) |> 
        dplyr::arrange(data) |> 
        collect(),
      by = "data"
    ) |> 
    dplyr::arrange(data)
  
  # Junta
  dados <- txtOrigem |> 
    dplyr::full_join(
      csvOtimizado,
      by = "data"
    ) |>
    dplyr::full_join(
      dbTable ,
      by = "data"
    ) |> 
    dplyr::transmute(
      table_name = tableName,
      data,
      partition,
      n_rows_origem = bit64::as.integer64(n_rows_origem), # Remove cabecalho
      n_rows_otimizado = bit64::as.integer64(n_rows_otimizado - 1L),  # Remove cabecalho 
      diff_otimizado_origem = bit64::as.integer64(n_rows_otimizado - n_rows_origem),
      n_rows_oracle = bit64::as.integer64(dplyr::coalesce(n_rows_oracle, 0L)),
      diff_oracle_otimizado = bit64::as.integer64(n_rows_oracle - n_rows_otimizado),
      txt_origem = txt,
      csv_otimizado = csv 
    ) |> 
    tidyr::nest(
      files = c(txt_origem, csv_otimizado)
    ) |> 
    dplyr::arrange(data)
  
  # Retorna tabela com quantidade de linhas
  return(dados) 
}
####
## Fim
# 
