#' Busca endividamento de um cliente
#'
#' @param cliente 
#'
#' @return
#' @export
#'
#' @examples
Endividamento <- function(cliente = 5561824, dataReferencia = "2019-02-01"){
  
  rendaAnual <- Db("ve6") |> 
    dplyr::filter(
      SEQUENCIA_CLIENTE == cliente
    ) |> 
    dplyr::filter(
      DATA_REFERENCIA == max(DATA_REFERENCIA),
      is.na(DATA_DEMISSAO)
    ) |> 
    dplyr::select(-GPC_ID) |> 
    dplyr::distinct_all() |> 
    dplyr::pull(VALOR_RENDIMENTO) |> 
    sum() * 12
  
  # Trata renda anual
  if(length(rendaAnual) == 0){
    rendaAnual <- NA
  }
  
  # Busca dados do endividamento
  endividamento <- Db("vel") |> 
    dplyr::select(
      DATA_REFERENCIA,
      SEQUENCIA_CLIENTE,
      COD_MODALIDADE,
      VLR_VENCIDO,
      VLR_VINCENDO,
      VLR_LIMITE,
      VLR_BAIXADO
    ) |> 
    dplyr::filter(
      SEQUENCIA_CLIENTE == cliente,
      DATA_REFERENCIA == dataReferencia
    ) |> 
    dplyr::select(VLR_VENCIDO, VLR_VINCENDO, VLR_LIMITE, VLR_BAIXADO) |> 
    dplyr::summarise_all(sum) |> 
    collect() |> 
    dplyr::mutate(
      ENDIVIDAMENTO = VLR_VENCIDO + VLR_VINCENDO,
      RENDA_ANUAL = rendaAnual,
      NIVEL_ENDIV = ENDIVIDAMENTO / rendaAnual
    )
  
  # Se cliente nao possui endividamento
  if(nrow(endividamento) == 0){
    endividamento <- "Cliente sem endividamento"
  }
  
  # Retorno da funcao
  return(endividamento)
}
####
## Fim
#
