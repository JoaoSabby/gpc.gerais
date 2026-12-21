#' Gera modelo Logistic Group Method of Data Handing (GMDH) Type Neural Network 
#'
#' @param yClass Vetor com variavel dependente (classe)
#' @param xTrain Dados para treino
#'
#' @return modelo
#' @export
#'
#' @examples
LogisticGMDH_Caret <- function(dadosTreino, alpha){
  
  # Logistic Group Method of Data Handing Type Neural Network 
  pacman::p_load(GMDH2)
  
  # Ajusta classe
  dadosTreino %<>% 
    dplyr::mutate(
      Classe = factor(
        x = Classe,
        levels = c(
          "Sim", "Nao"
        )
      )
    )
  
  # Dados treino e validacao
  dadosTrainValid <- rsample::initial_split(
    data = dadosTreino,
    prop = 0.90,
    strata = "Classe"
  )
  
  # Dados de treino
  dadosTrain <- dadosTrainValid |> 
    rsample::training()
  
  # Dados de validacao
  dadosValid <- dadosTrainValid |> 
    rsample::testing()
  
  # Cria modelo
  modelo <- try(
    expr = GMDH::GMDH(
      x.train = dadosTrain |> 
        dplyr::select(-Classe) |> 
        as.matrix(),
      y.train = dadosTrain$Classe,
      x.valid = dadosValid |> 
        dplyr::select(-Classe) |> 
        as.matrix(),
      y.valid = dadosValid$Classe,
      verbose = FALSE,
      alpha = alpha,
      maxlayers = 100L,
      maxneurons = 100L
    ),
    silent = TRUE
  )
  
  # Retorno da funcao
  return(modelo) 
}
####
## Fim
#
