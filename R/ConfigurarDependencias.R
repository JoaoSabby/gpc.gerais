#' Tratar preferencias nos conflitos de funcoes entre pacotes
#'
#' Agrupa e define a prioridade de resolucao de conflitos de pacotes
#' para garantir a estabilidade do ecossistema de dados e modelagem
#'
#' @returns Configura a precedencia 
#' @export
ConfigurarDependencias <- function(){
  
  # Pacote de tratamento de conflitos
  library(conflicted, quietly = TRUE)
  
  # Algoritmos Especificos
  conflicted::conflict_prefer_all("xgboost", quiet = TRUE)
  
  # Pacotes Nativos do R
  conflicted::conflict_prefer_all("stats", quiet = TRUE)
  conflicted::conflict_prefer_all("utils", quiet = TRUE)
  conflicted::conflict_prefer_all("graphics", quiet = TRUE)
  conflicted::conflict_prefer_all("grDevices", quiet = TRUE)  
  
  # Infraestrutura e Utilidades
  conflicted::conflict_prefer_all("rlang", quiet = TRUE)
  conflicted::conflict_prefer_all("compiler", quiet = TRUE)
  conflicted::conflict_prefer_all("parallel", quiet = TRUE)
  conflicted::conflict_prefer_all("glue", quiet = TRUE)
  conflicted::conflict_prefer_all("crayon", quiet = TRUE)
  conflicted::conflict_prefer_all("cli", quiet = TRUE)
  conflicted::conflict_prefer("tic", "tictoc", quiet = TRUE)
  
  # Processamento Paralelo
  conflicted::conflict_prefer_all("parallel", quiet = TRUE)
  conflicted::conflict_prefer_all("future", quiet = TRUE)
  conflicted::conflict_prefer_all("furrr", quiet = TRUE)
  conflicted::conflict_prefer_all("crew", quiet = TRUE)
  
  # Strings e Datas
  conflicted::conflict_prefer_all("stringi", quiet = TRUE)
  conflicted::conflict_prefer_all("stringr", quiet = TRUE)
  conflicted::conflict_prefer_all("forcats", quiet = TRUE)
  conflicted::conflict_prefer_all("lubridate", quiet = TRUE)
  
  # Banco de Dados e Leitura de Arquivos
  # conflict_prefer_all("vroom", quiet = TRUE)
  conflicted::conflict_prefer_all("qs2", quiet = TRUE)
  conflicted::conflict_prefer_all("yaml", quiet = TRUE)
  # conflict_prefer_all("arrow", quiet = TRUE)
  
  # Big Data e Traducoes SQL
  # conflict_prefer_all("duckdb", quiet = TRUE)
  # conflict_prefer_all("duckplyr", quiet = TRUE)
  # conflict_prefer_all("data.table", quiet = TRUE)
  # conflict_prefer_all("dtplyr", quiet = TRUE)
  conflicted::conflict_prefer_all("DBI", quiet = TRUE)
  conflicted::conflict_prefer_all("dbplyr", quiet = TRUE)
  conflicted::conflict_prefer_all("ROracle", quiet = TRUE)
  
  # Manipulacao de Dados Core Tidyverse
  conflicted::conflict_prefer_all("purrr", quiet = TRUE)
  conflicted::conflict_prefer_all("magrittr", quiet = TRUE)
  conflicted::conflict_prefer_all("tibble", quiet = TRUE)
  conflicted::conflict_prefer_all("tidyr", quiet = TRUE)
  conflicted::conflict_prefer_all("dplyr", quiet = TRUE)
    
  # Machine Learning Tidymodels
  
  conflicted::conflict_prefer_all("recipes", quiet = TRUE)
  conflicted::conflict_prefer_all("themis", quiet = TRUE)
  conflicted::conflict_prefer_all("workflows", quiet = TRUE)
  conflicted::conflict_prefer_all("workflowsets", quiet = TRUE)
  conflicted::conflict_prefer_all("rsample", quiet = TRUE)
  conflicted::conflict_prefer_all("parsnip", quiet = TRUE)
  conflicted::conflict_prefer_all("dials", quiet = TRUE)
  conflicted::conflict_prefer_all("tune", quiet = TRUE)
  conflicted::conflict_prefer_all("yardstick", quiet = TRUE)
  
  # Orquestracao e Grafos
  conflicted::conflict_prefer_all("targets", quiet = TRUE)
  conflicted::conflict_prefer_all("tarchetypes", quiet = TRUE)
  conflicted::conflict_prefer_all("visNetwork", quiet = TRUE)
  
  # MLOps e Deploy
  conflicted::conflict_prefer_all("butcher", quiet = TRUE)
  conflicted::conflict_prefer_all("vetiver", quiet = TRUE)
  conflicted::conflict_prefer_all("pins", quiet = TRUE)
  
  # Ajustes especificos
  suppressMessages(duckplyr::methods_restore())
  conflicted::conflict_prefer("step", "stats", quiet = TRUE)
  
  # Mensagem de sucesso
  cli::cli_alert_success("Preferências de funções e pacotes definidas para evitar conflitos")
  
  # Retorno invisivel de sucesso
  return(invisible(TRUE))
}
####
## Fim
#
