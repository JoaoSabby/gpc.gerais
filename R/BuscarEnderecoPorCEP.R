#' Busca endereco por CEP
#'
#' @param cep 
#'
#' @return
#' @export
#'
#' @examples
BuscarEnderecoPorCEP <- function(ceps = NA){
  
  # Se ja carregou o objeto
  if(!exists("enderecosPorCEP")){
    
    # Carrega dados
    enderecosPorCEP <<- utils::read.delim(
      file = stringr::str_c(Sys.getenv("DirDados"), "gpc.gerais/Dados/CEP_Endereco.csv"),
      header = FALSE,
      sep = "\t"
    ) |> 
      tibble::as_tibble() |> 
      tidyr::separate(
        col = V2,
        into = c("Cidade", "UF"),
        sep = "\\/"
      ) |> 
      dplyr::transmute(
        CEP = V1 |> 
          as.integer(),
        Cidade = Cidade  |> 
          PadronizarCharacter(encodingToUTF8 = FALSE) |> 
          factor(),
        UF = UF |> 
          stringr::str_sub(
            start = 1L,
            end = 2L
          ) |> 
          factor()
      ) |> 
      dplyr::distinct(CEP, .keep_all = TRUE) |> 
      dplyr::arrange(CEP)
  }
  
  # Busca cidade/uf pelo CEP
  enderecos <- tibble::tibble(
    CEP = ceps
  ) |> 
    dplyr::inner_join(
      enderecosPorCEP,
      by = "CEP"
    ) |> 
    dplyr::distinct(CEP, .keep_all = TRUE) 
  
  # Retorno da funcao
  return(enderecos) 
}
####
## Fim
#
