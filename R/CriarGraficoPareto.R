#' Criar grafico pareto com a saida CountPercAcum
#'
#' @param dadosCountPercAcum 
#'
#' @return
#' @export
#'
#' @examples
CriarGraficoPareto <- function(dadosCountPercAcum){
  
  # Coluna referencia
  coluna <- colnames(dadosCountPercAcum)[1]
  
  # Criar grafico
  grafico <- tabela |> 
    dplyr::rename(
      Categoria := !!rlang::sym(coluna)
    ) |> 
    dplyr::mutate(
      Categoria = Categoria |> 
        forcats::fct_reorder(
          .x = dplyr::desc(Perc)
        )
    ) |> 
    ggplot2::ggplot() +
    ggplot2::geom_bar(
      ggplot2::aes(
        x = Categoria,
        y = Perc,
        fill = Categoria
      ),
      stat = "identity"
    ) +
    ggplot2::geom_line(
      ggplot2::aes(
        x = Categoria,
        y = PercAcum,
        group = ""
      )
    ) +
    ggplot2::geom_point(
      ggplot2::aes(
        x = Categoria,
        y = PercAcum
      )
    ) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(
        angle = 90,
        hjust = 1
      ),
      legend.position = "none"
    ) +
    ggplot2::xlab(
      label = coluna
    ) +
    ggplot2::ylab(
      label = "Percentual / Acumulado"
    )
  
  # Retorn da funcao
  return(grafico)
}
####
## Fim
#
