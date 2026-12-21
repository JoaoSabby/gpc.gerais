#' Carregar dados de arquivoCsv texto para SQL
#'
#' @param tabela 
#' @param qtdLinhas 
#'
#' @return
#' @export
#'
#' @examples
CarregarDadosCsvToSql <- function(tabela, qtdLinhas = Inf){
  
  #### Valida parametros ####
  if(missing("tabela")){
    ErroParametroNaoInformado("tabela")
  }
  
  # Arquivo csv
  arquivoCsv <- stringr::str_c(parSys$DirDados, "gpc.setup.etl/Dados/CsvToSql/", tabela, ".csv")
  
  # Mensagem de processamento
  cat("\n" %+% "Carregando arquivo: " %+% crayon::cyan(arquivoCsv)  %+% "\n")
  
  # Buscar dados do arquivoCsv csv
  dados <- data.table::fread(
    file = arquivoCsv,
    sep = ";",
    dec = ".",
    data.table = FALSE,
    header = TRUE,
    encoding = "UTF-8",
    stringsAsFactors = TRUE,
    blank.lines.skip = TRUE,
    strip.white = TRUE,
    showProgress = TRUE,
    nThread = QtdCores(),
    verbose = FALSE,
    na.strings = c("", '""', "''", '"', "'"),
    nrows = qtdLinhas
  ) 
  
  # Formato tibble
  dados <- tibble::as_tibble(dados)
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
