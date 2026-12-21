#' Carregar coordenadas geograficas por CEP
#'
#' @return
#' @export
#'
#' @examples
CarregarCEP_GeoCode <- function(){
  
  # Carrega coordenadas geograficas por CEP
  dados <- data.table::fread(
    file = stringr::str_c(
      Sys.getenv("DirDados"), "gpc.gerais/Dados/CEP_GeoCode.csv"
    ),
    sep = "|"
  ) |> 
    tibble::as_tibble() |> 
    dplyr::transmute(
      CEP = cep,
      Latitude = as.double(latitude),
      Longitude = as.double(longitude)
    )
  
  # Retorno da funcao
  return(dados) 
}
####
## Fim
#
