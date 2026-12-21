#' Title
#'
#' @param dependente 
#' @param independentes 
#' @param dados 
#'
#' @return
#' @export
#'
#' @examples
GerarRegressoesSubConjuntos <- function(dependente, independentes, dados){
  
  #### Valida parametros ####
  if(missing("dependente")){
    ErroParametroNaoInformado("dependente")
  }
  if(missing("independentes")){
    ErroParametroNaoInformado("independentes")
  }
  if(missing("dados")){
    ErroParametroNaoInformado("dados")
  }
  
  #### Processamento ####
  subConjuntosIndependentes <- GerarSubConjuntos(
    conjuntoCompleto = independentes
  )
  
  # Gerar modelos
  modelos <- lapply(
    X = subConjuntosIndependentes,
    FUN = function(subConjuntoIndependentes){
      
      # Apuracao da formula do modelo
      formula <- stats::as.formula(stringr::str_c(dependente, " ~ ", subConjuntoIndependentes))
      
      # Cria modelo de dados
      modelo <- stats::glm(
        formula = formula,
        family = stats::gaussian(link = "identity"),
        data = dados
      )
      
      # Apura modelo
      list(
        Modelo = modelo,
        R2 = 1 - (modelo$deviance / modelo$null.deviance),
        AIC = stats::AIC(modelo)
      ) 
    }
  )

  # Retorno da funcao
  return(modelos)
}
####
## Fim
#
