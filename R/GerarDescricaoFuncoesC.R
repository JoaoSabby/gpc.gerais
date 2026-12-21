#' Gerar descricao das funcoes C
#'
#' @param projeto 
#'
#' @return
#' @export
#'
#' @examples
GerarDescricaoFuncoesC <- function(projeto){
  
  # Funcoes em C do projeto
  funcoesC <- dir(
    path = stringr::str_c(
      parSys$DirProjetos,
      projeto,
      "/Funcoes"
    ),  
    pattern = ".*\\.cpp$",
    full.names = TRUE
  )
  
  # Retorno sem funcoes C
  if(length(funcoesC) == 0){
    return(tibble::tibble())
  }
  
  # Gerar descricao das funcoes C
  resultado <- tibble::tibble(
    Projeto = projeto,
    Arquivo = dir(
      path = stringr::str_c(
        parSys$DirProjetos,
        projeto,
        "/Funcoes"
      ),  
      pattern = ".*\\.cpp$",
      full.names = TRUE
    ),
    Funcao = stringr::str_extract(
      string = Arquivo,
      pattern = "Funcoes/.*"
    ) |> 
      stringr::str_remove_all("Funcoes/|\\.cpp") 
  ) |> 
    split(.$Funcao) |> 
    lapply(
      FUN = function(funcao){
        
        print(funcao$Arquivo)
        
        dados <- utils::read.csv2(
          file = funcao$Arquivo,
          sep = "#",
          header = FALSE
        ) |> 
          tibble::as_tibble()
        
        tibble::tibble(
          Projeto = projeto,
          Arquivo = funcao$Arquivo,
          Funcao = funcao$Funcao,
          Descricao = "Descricao",
          Texto = dados |> 
            dplyr::slice(1) |> 
            dplyr::pull(V1) |> 
            stringr::str_remove_all("//' ")
        ) |> 
          dplyr::bind_rows(
            dados |> 
              dplyr::filter(
                stringr::str_detect(
                  string = V1,
                  pattern = "@param"
                )
              ) |> 
              dplyr::transmute(
                Projeto = projeto,
                Arquivo = funcao$Arquivo,
                Funcao = funcao$Funcao,
                Descricao = "Parametro",
                Texto = stringr::str_remove(
                  string = V1,
                  pattern = "//' @param "
                ) |> 
                  stringr::str_squish()
              )
          ) |> 
          dplyr::bind_rows(
            dados |> 
              dplyr::filter(
                stringr::str_detect(
                  string = V1,
                  pattern = "@return"
                )
              ) |> 
              dplyr::transmute(
                Projeto = projeto,
                Arquivo = funcao$Arquivo,
                Funcao = funcao$Funcao,
                Descricao = "Retorno",
                Texto = stringr::str_remove(
                  string = V1,
                  pattern = "//' @return "
                ) |> 
                  stringr::str_squish()
              )
          )
      }
    ) |> 
    dplyr::bind_rows() |> 
    dplyr::group_by(Projeto, Arquivo, Funcao, Descricao) |> 
    dplyr::mutate(
      Seq = ifelse(
        test = stringr::str_detect(Descricao, "Parametro|Retorno"),
        yes = as.character(dplyr::row_number()),
        no = ""
      )
    ) |> 
    dplyr::group_by(Projeto, Arquivo, Funcao) |> 
    dplyr::mutate(
      Descricao = stringr::str_c(Descricao, Seq),
      Seq = NULL
    ) |> 
    dplyr::ungroup() |> 
    tidyr::pivot_wider(
      names_from = Descricao,
      values_from = Texto
    ) |> 
    tidyr::unnest() |> 
    dplyr::filter(
      !stringr::str_detect(
        string = Descricao,
        pattern = "examples"
      )
    ) |> 
    dplyr::mutate(
      Linguagem = "C"
    ) |> 
    dplyr::select(Linguagem, dplyr::everything())
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#
