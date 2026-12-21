#' Gerar descricao das funcoes R
#'
#' @param projeto Nome da pasta do projeto  
#'
#' @return Lista com descricoes das funcoes em R
#' @export
#'
#' @examples
GerarDescricaoFuncoes <- function(projeto){
  
  # Relacao de funcoes
  dados <- tibble::tibble(
    Projeto = projeto,
    Arquivo = dir(
      path = stringr::str_c(
        parSys$DirProjetos,
        projeto,
        "/Funcoes"
      ),  
      pattern = ".*\\.R$",
      full.names = TRUE
    ),
    Funcao = stringr::str_extract(
      string = Arquivo,
      pattern = "Funcoes/.*"
    ) |> 
      stringr::str_remove_all("Funcoes/|\\.R") 
  ) |> 
    split(.$Funcao) |> 
    lapply(
      FUN = function(funcao){
        print(funcao$Arquivo)
        
        funcao |> 
          dplyr::left_join(
            utils::read.csv2(
              file = funcao$Arquivo,
              sep = "#",
              header = FALSE
            ) |> 
              tibble::as_tibble() |> 
              dplyr::transmute(
                Texto = V2 |> 
                  stringr::str_squish() |> 
                  dplyr::na_if("")
              ) |> 
              dplyr::filter(
                !is.na(Texto),
                (nchar(Texto) > 3),
                stringr::str_detect(
                  string = Texto,
                  pattern = "^'.*"
                ),
                !stringr::str_detect(
                  string = Texto,
                  pattern = "@export|@exemples"
                )
              ) |> 
              dplyr::transmute(
                Funcao = funcao$Funcao,
                Descricao = dplyr::case_when(
                  stringr::str_detect(Texto, "param")  ~ "Parametro",
                  stringr::str_detect(Texto, "return") ~ "Retorno",
                  TRUE                        ~ "Descricao"
                ) |> 
                  stringr::str_squish() |> 
                  dplyr::na_if(""),
                Texto = Texto |> 
                  stringr::str_remove_all(
                    pattern = "@param|@return|' "
                  ) |> 
                  stringr::str_squish() |> 
                  dplyr::na_if("")
              ),
            by = "Funcao"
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
      Linguagem = "R"
    ) |> 
    dplyr::select(Linguagem, dplyr::everything()) |> 
    dplyr::bind_rows(
      GerarDescricaoFuncoesC(
        projeto = projeto
      )
    ) |> 
    dplyr::rename(
      Retorno = Retorno1
    ) |> 
    dplyr::select(Linguagem, Projeto, Arquivo, Funcao, Descricao, Retorno, dplyr::everything())
  
  # Destino do resultado
  arquivoResultado <- file.path(parSys$DirProjetos, "/Shared/", projeto, glue::glue("/DescricaoFuncoes_{projeto}.xlsx")) 
  
  # Cria pasta destino
  dir.create(
    path = dirname(arquivoResultado),
    recursive = TRUE, 
    showWarnings = FALSE
  )
  
  # Grava resultado
  openxlsx::write.xlsx(
    x = dados,
    file = arquivoResultado
  )

  # Informa onde foram salvas as funcoes
  cli::cli_alert_success(
    "A descricao das funções geradas:\n
    Caminho
    {.path {str_c('Shared/', projeto, '/')}}\n
    {symbol$file}
    Arquivo Excel
    {.path {basename(arquivoResultado)}}\n\n"
  )
  
  # Retorno da funcao
  return(invisible(dados))
}
#### 
## Fim
#

