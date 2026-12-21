#' Criar Modelo tidymodel XGBoost Regression
#'
#' @param dados Dados para modelagem
#' @param formula Formula do modelo
#' @param hiperparametros Hiperparamentros
#'
#' @return Modelo preditivo
#' @export
#'
#' @examples
CriarModeloTidymodelXGBoostRegression <- function(dados, formula, hiperparametros = NA){
  
  # Mensagem
  MsgTime("Inicio criacao modelo tidymodel XGBoost Regression...")
  library(tidymodels)
  
  # Monta workflow
  modelWorkflow <- workflows::workflow() |> 
    workflows::add_recipe(
      recipe = recipes::recipe(
        formula = formula,
        data = dados
      ) |> 
        recipes::step_corr(
          threshold = 0.9,
          use = "pairwise.complete.obs",
          method = "pearson"
        )
    ) |> 
    workflows::add_model(
      spec = parsnip::boost_tree(
        mode = "regression",
        trees = tune::tune(),
        min_n = tune::tune(),
        tree_depth = tune::tune(),
        learn_rate = tune::tune(),
        loss_reduction = tune::tune()
      ) |> 
        parsnip::set_engine(
          engine = "xgboost",
          objective = "reg:squarederror",
          eval_metric = "rmse",
          nthread = QtdCores()
        )
    )
  
  # Se nao passou hiperparametros
  if(is.na(hiperparametros)){
    
    # Otimizacao hiperparametros
    hiperparametros <- modelWorkflow |> 
      tune::tune_bayes(
        resamples = rsample::vfold_cv(
          data = dados,
          v = 5L
        ),
        initial = modelWorkflow |> 
          dials::parameters() |> 
          nrow() * 2L,
        iter = 5L,
        param_info = modelWorkflow |> 
          dials::parameters(),
        metrics = yardstick::metric_set(
          rmse
        ),
        control = tune::control_bayes(
          verbose = TRUE,
          parallel_over = "everything"
        )
      ) |> 
      tune::select_best("rmse")
  }
  
  # Cria modelo final
  modelo <- modelWorkflow |> 
    workflows::finalize_workflow(
      parameters = hiperparametros 
    ) |> 
    generics::fit(
      data = dados
    )
  
  # Hiperparametros
  modelo$Hiperparametros <- hiperparametros
  
  MsgTime("Fim criacao modelo tidymodel XGBoost Regression")
  
  # Retorno da funcao
  return(modelo)
}
####
## Fim
#
