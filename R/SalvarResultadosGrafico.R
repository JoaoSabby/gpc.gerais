#' Salvar grafico nos resultados
#'
#' @param grafico 
#' @param arquivo 
#'
#' @return
#' @export
#'
#' @examples
SalvarResultadosGrafico <- function(grafico, arquivo){
  
  # Arquivo grafico
  arquivoGrafico <- stringr::str_c(
    "Resultados/[", stringr::str_remove_all(Sys.Date(), "-"), "]_",
    arquivo,
    ".jpeg"
  )
  
  # Salvar grafico
  ggplot2::ggsave(
    filename = arquivoGrafico,
    device = "jpeg",
    plot = grafico,
    width = 20,
    height = 10
  )
  
  # Grafico salvo 
  Msg("Salvo em: ", crayon::bold(crayon::white(arquivoGrafico)))
  
  # Funcao sem retorno
  invisible() 
}
####
## Fim
#
