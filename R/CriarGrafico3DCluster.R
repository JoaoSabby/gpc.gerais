#' Cria grafico 3d de um cluster
#'
#' @param cluster 
#' @param sampleSize 
#'
#' @return
#' @export
#'
#' @examples
CriarGrafico3DCluster <- function(cluster, sampleSize = 0.001, tabelaLegenda = NULL){
  
  # Pacote grafico 3D
  library(plotly)
  
  # Gerar pca dos dados
  pca <- stats::princomp(
    x = cluster$data,
    scores = TRUE,
    cor = TRUE
  )
  
  # Organiza dados
  if(is.null(tabelaLegenda)){
    dados <- cbind(pca$scores[, 1:3], cluster$clustering) |> 
      tibble::as_tibble() |> 
      dplyr::rename(Cluster = V4) |> 
      dplyr::mutate(Cluster = factor(Cluster, ordered = TRUE)) |> 
      dplyr::sample_frac(sampleSize) |> 
      dplyr::select(Cluster, dplyr::everything()) 
  } else {
    dados <- cbind(pca$scores[, 1:3], cluster$clustering) |> 
      tibble::as_tibble() |> 
      dplyr::rename(Cluster = V4) |> 
      dplyr::sample_frac(sampleSize) |> 
      dplyr::left_join(
        tabelaLegenda |> 
          dplyr::select(CLUSTER, LEGENDA),
        by = c("Cluster" = "CLUSTER")
      ) |> 
      dplyr::select(-Cluster) |> 
      dplyr::rename(Cluster = LEGENDA) |> 
      dplyr::select(Cluster, dplyr::everything()) 
  }
  
  # Gera grafico 3d
  grafico <- plotly::plot_ly(
    data = dados,
    x = ~Comp.1,
    y = ~Comp.2,
    z = ~Comp.3,
    color = ~Cluster,
    marker = list(
      size = 3
    ),
    colors = c(
      "#00C200",
      "#FD0100",
      "#095434",
      "#0000FE",
      "#00FFFF",
      "#FE00FC",
      "#FDFF00",
      "#BEBEBE",
      "#000000"
    ) 
  ) |> 
    plotly::add_markers() |> 
    graphics::layout(
      scene = list(
        xaxis = list(title = "Componente 1"),
        yaxis = list(title = "Componente 2"),
        zaxis = list(title = "Componente 3")
      )
    )
  
  # Retorno da funcao
  return(grafico)
}
####
## Fim
#
