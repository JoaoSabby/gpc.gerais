#' Busca dados por canais
#'
#' @param cliente 
#' @param dataReferencia 
#'
#' @return
#' @export
#'
#' @examples
Canais <- function(cliente, dataReferencia = "2019-03-01"){
  
  canal <- list()
  
  canal$FreqCanal <- Db("vfp") |> 
    dplyr::filter(
      SEQUENCIA_CLIENTE == cliente,
      DATA_REFERENCIA == dataReferencia
    ) |> 
    dplyr::group_by(COD_CANAL) |> 
    dplyr::summarise(
      FREQUENCIA = dplyr::n(),
      VALOR_TOTAL = sum(VALOR)
    ) |> 
    dplyr::left_join(
      Db("vfh"),
      by = "COD_CANAL"
    ) |> 
    dplyr::select(COD_CANAL, DESC_CANAL, FREQUENCIA, VALOR_TOTAL) |> 
    collect()
  
  freqDigital <- canal$FreqCanal |> 
    dplyr::filter(COD_CANAL == 2) |> 
    dplyr::pull(FREQUENCIA)
  
  if(length(freqDigital) == 0){
    freqDigital <- 0
  }
  
  sumFreq <- sum(canal$FreqCanal$FREQUENCIA)
  
  if(sumFreq == 0){
    canal$FreqDigital <- NA
  } else {
    canal$FreqDigital <- freqDigital / sum(canal$FreqCanal$FREQUENCIA)
  }
  
  # Retorno da funcao
  return(canal)
}
####
## Fim
#
