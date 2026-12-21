#' Cria cluster k-medoids
#'
#' @param dados 
#' @param sampSize 
#' @param samples 
#' @param k 
#'
#' @return
#' @export
#'
#' @examples
CriarClusterMedoids <- function(dados, labels, sampSize = 0.001, samples = 50, qtdClusters = 8){
  
  # Pacotes
  library(cluster)
  library(factoextra, quietly = TRUE)
  
  # Matriz dos dados para cluster 
  matrizCluster <- dados |> 
    as.matrix()
  
  # Cluster k-medoids
  cluster <- cluster::clara(
    x = matrizCluster,
    k = qtdClusters,
    samples = samples,
    pamLike = TRUE,
    sampsize = nrow(matrizCluster) * sampSize
  )
  
  # Resultados
  cluster$medoids %<>% 
    tibble::as_tibble() |> 
    dplyr::mutate(
      CLUSTER = dplyr::row_number(),
      PERC = cluster$clusinfo[,1] / sum(cluster$clusinfo[,1]) * 100
    ) |> 
    dplyr::select(CLUSTER, PERC, dplyr::everything()) |> 
    dplyr::arrange(PERC)

  # Labels dos dados
  row.names(cluster$data) <- labels
  
  # Retorno da funcao
  return(cluster)
}
####
## Fim
#
