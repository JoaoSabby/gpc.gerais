#' Cria amostra estratificada
#'
#' @param dados 
#'
#' @return
#' @export
#'
#' @examples
CriarAmostraEstratificada <- function(dados, campoChave = "Cli", fracao = 0.05){
  
  # Amostra estratificada
  dados %<>% 
    dplyr::semi_join(
      dados |> 
        dplyr::distinct(!!!rlang::syms(campoChave)) |> 
        dplyr::sample_frac(fracao)
    ) 
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
