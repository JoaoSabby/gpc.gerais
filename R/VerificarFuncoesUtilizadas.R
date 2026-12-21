#' Verifica funcoes que estao sendo utilizadas
#'
#' @param projeto 
#'
#' @return
#' @export
#'
#' @examples
VerificarFuncoesUtilizadas <- function(projeto){
  
  # Lista de funcoes do projeto
  funcoes <- dir(
    path = stringr::str_c(parSys$DirProjetos, projeto, "/Funcoes"),
    pattern = "\\.R$"
  ) |> 
    stringr::str_remove("\\.R$")
  
  # Scripts
  arquivosScripts <- dir(
    path = stringr::str_c(parSys$DirProjetos, projeto),
    pattern = "\\.R$",
    full.names = TRUE,
    recursive = TRUE
  ) 
  
  # Resultados
  resultado <- tibble::tibble(
    ArquivoScript = character(),
    Funcao = character(),
    Utiliza = logical()
  )
  
  # Busca arquivos de scripts do projeto
  for(arquivoScript in arquivosScripts){
    
    script <- readr::read_file(
      file = arquivoScript
    ) 
    
    # Busca uso das funcoes
    for(funcao in funcoes){
      
      resultado %<>% 
        tibble::add_row(
          ArquivoScript = arquivoScript,
          Funcao = funcao,
          Utiliza = script |> 
            stringr::str_detect(
              pattern = funcao
            )
        )
    }
  }
  
  # Remove funcoes chamadas em Backup e Sandbox
  resultado %<>% 
    dplyr::filter(
      !stringr::str_detect(
        string = ArquivoScript,
        pattern = "Backup|SandBox"
      )
    )
  
  # Sumariza frequencia de uso das funcoes
  resultado %<>% 
    dplyr::group_by(Funcao) |> 
    dplyr::summarise(
      FrequenciaUso = sum(Utiliza)
    ) |> 
    dplyr::ungroup() |> 
    dplyr::mutate(
      FrequenciaUso = (FrequenciaUso - 1L) |> 
        as.integer()
    ) |> 
    dplyr::arrange(FrequenciaUso, Funcao)
  
  # Retorno da funcao
  return(resultado) 
}
####
## Fim
#
