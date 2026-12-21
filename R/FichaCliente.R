#' Exibe dados do cliente
#'
#' @param cliente 
#'
#' @return
#' @export
#'
#' @examples
FichaCliente <- function(cliente, dataReferencia = "2019-03-01"){
  
  # Objeto para armazenar resultados
  fichaCliente <- list()
  
  # Busca dados do cliente
  fichaCliente$Dados <- Db("vdy") |> 
    dplyr::select(SEQUENCIA_CLIENTE, SEXO, DATA_NASC_FUND) |> 
    dplyr::filter(SEQUENCIA_CLIENTE == cliente) |> 
    dplyr::left_join(
      Db("ve6") |> 
        dplyr::select(
          SEQUENCIA_CLIENTE, 
          DATA_REFERENCIA,
          COD_ATIVIDADE_EMPREGO, 
          VALOR_RENDIMENTO,
          COD_RENDA_COMPROVADA,
          DATA_ADMISSAO,
          DATA_DEMISSAO
        ) |> 
        dplyr::filter(
          SEQUENCIA_CLIENTE == cliente,
          DATA_REFERENCIA == dataReferencia
        ),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    dplyr::left_join(
      Db("ve8") |> 
        dplyr::select(COD_ATIVIDADE_EMPREGO, DESC_ATIVIDADE_EMPREGO),
      by = "COD_ATIVIDADE_EMPREGO"
    ) |> 
    dplyr::left_join(
      Db("ve9") |> 
        dplyr::select(COD_RENDA_COMPROVADA, DESC_RENDA_COMPROVADA),
      by = "COD_RENDA_COMPROVADA"
    ) |> 
    dplyr::distinct_all() |> 
    collect() |>  
    dplyr::mutate(
      IDADE = Idade(DATA_NASC_FUND),
      TEMPO_EMPREGO = Idade(DATA_ADMISSAO),
      DEMITIDO = ifelse(
        test = is.na(DATA_DEMISSAO),
        yes = "N",
        no = "S"
      )
    ) |> 
    dplyr::select(SEQUENCIA_CLIENTE, SEXO, IDADE, TEMPO_EMPREGO, DEMITIDO, VALOR_RENDIMENTO, DESC_ATIVIDADE_EMPREGO, DESC_RENDA_COMPROVADA)  
  
  # Dados do endividamento
  fichaCliente$Endividamento <- Endividamento(
    cliente = cliente, 
    dataReferencia = dataReferencia |> 
      lubridate::ymd() %m-% 
      months(1)
  )
  
  # Retorno da funcao
  return(fichaCliente)
}
####
## Fim
#
