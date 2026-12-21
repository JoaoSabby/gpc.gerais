#' Exibe atribuicoes
#'
#' @return
#' @export
#'
#' @examples
ExibirAtribuicoesCampos <- function(dados){
  
  # Tabela de atribuicoes
  tabAtribuicoes <- tibble::tibble()
  
  # Processa campos
  for(campo in colnames(dados)){
    
    # Extrai atributos
    atributos <- dados |> 
      dplyr::pull(!!campo) |> 
      attributes()
    
    # Se estiver nulo
    if(is.null(atributos)){
      tabAtribuicoes %<>% 
        dplyr::bind_rows(
          tibble::tibble(
            Campo = campo,
            Atributos = "TratamentoNA",
            Valor = "Nulo"
          )
        ) |> 
        dplyr::bind_rows(
          tibble::tibble(
            Campo = campo,
            Atributos = "TratamentoNA",
            Valor = "Nulo"
          )
        )
      next()
    }
    
    # Se possui atributo de Tratamento NA
    if(any(names(atributos) == "TratamentoNA")){
      tabAtribuicoes %<>% 
        dplyr::bind_rows(
          tibble::tibble(
            Campo = campo,
            Atributos = "TratamentoNA",
            Valor = as.character(atributos$TratamentoNA)
          )
        ) 
    } else {
      tabAtribuicoes %<>% 
        dplyr::bind_rows(
          tibble::tibble(
            Campo = campo,
            Atributos = "TratamentoNA",
            Valor = "Nao Definido"
          )
        )  
    }
    
    # Se possui atributo de Sumarizacao
    if(any(names(atributos) == "Sumarizacao")){
      
      tabAtribuicoes %<>% 
        dplyr::bind_rows(
          tibble::tibble(
            Campo = campo,
            Atributos = "Sumarizacao",
            Valor = if(is.function(atributos$Sumarizacao)){
              "function"
            } else {
              atributos$Sumarizacao
            }
          )
        )
    } else {
      tabAtribuicoes %<>% 
        dplyr::bind_rows(
          tibble::tibble(
            Campo = campo,
            Atributos = "Sumarizacao",
            Valor = "Nao Definido"
          )
        )  
    }
  }
  
  # Ordena
  tabAtribuicoes %<>% 
    dplyr::arrange(Campo, Atributos)
  
  # Retorno da funcao
  return(tabAtribuicoes)
}
####
## Fim
#
