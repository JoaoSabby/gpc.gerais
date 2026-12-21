#' @title Consultar os Metadados de uma Tabela
#'
#' @usage
#' Tabela(tabela)
#'
#' @description
#' Retorna o nome físico, os metadados da tabela e o dicionário de campos de uma
#' tabela cadastrada em `metadadosDatabase`.
#'
#' @details
#' O nome é padronizado como nome lógico em minúsculas com o prefixo `big` (ex.:
#' `"CONTA"` ou `"bigconta"` resultam em `"bigconta"`). Quando não há correspondência
#' pelo nome lógico, o argumento é tratado como nome físico, e a busca é refeita a
#' partir do nome lógico associado; nesse caso, `NomeTabela` contém o nome lógico.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Tabela, code = FALSE),
#'   "Tabela_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Tabela, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Tabela_dependencias")`
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(Tabela, code = FALSE), "Tabela")`
#'
#' @param tabela Caractere com o nome lógico ou físico da tabela.
#'
#' @returns Lista com:
#' - `NomeTabela`: nome físico (ou lógico, na busca pelo nome físico);
#' - `Tabela`: tibble com os metadados da tabela;
#' - `Campos`: tibble com o dicionário de campos.
#'
#' @seealso \code{\link{Db}}
#'
#' @references
#' Nenhuma referência verificável identificada.
#'
#' @author
#' {{< include /authors/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' Tabela("CONTA")$Campos
#' }
#'
#' @importFrom dplyr arrange filter pull select
#' @importFrom magrittr %<>%
#' @importFrom stringr str_c str_remove str_remove_all
#' @export
Tabela <- function(tabela){
  
  #### Valida parametros ####
  if(missing("tabela")){
    ErroParametroNaoInformado("tabela")
  }
  
  # Metadados do banco guardados na sessao global
  metadadosDatabase <- get0("metadadosDatabase", envir = globalenv())

  #### Processamento ####

  # Padroniza o nome logico com o prefixo big
  tabela <- stringr::str_c(
    "big",
    tabela |> 
      tolower() |> 
      stringr::str_remove_all("big") 
  )

  # Extrai dados da tabela
  dados <- list(
    NomeTabela = metadadosDatabase$NomesTabelas |> 
      dplyr::filter(Tabela %in% tabela) |> 
      dplyr::select(Nome) |> 
      dplyr::pull(),
    Tabela = metadadosDatabase$Tabelas |> 
      dplyr::filter(Tabela %in% tabela) |> 
      dplyr::arrange(Tabela),
    Campos = metadadosDatabase$Campos |> 
      dplyr::filter(Tabela %in% tabela) |> 
      dplyr::arrange(Tabela)
  ) 
  
  # Sem correspondencia pelo nome logico: busca pelo nome fisico
  if(identical(dados$NomeTabela, character(0))){
    
    tabela %<>% 
      stringr::str_remove("big") |> 
      toupper()
    
    nomeTabela <- metadadosDatabase$NomesTabelas |> 
      dplyr::filter(Nome %in% tabela) |> 
      dplyr::select(Tabela) |> 
      dplyr::pull()
    
    dados <- list(
      NomeTabela = nomeTabela,
      Tabela = metadadosDatabase$Tabelas |> 
        dplyr::filter(Tabela %in% nomeTabela) |> 
        dplyr::arrange(Tabela),
      Campos = metadadosDatabase$Campos |> 
        dplyr::filter(Tabela %in% nomeTabela) |> 
        dplyr::arrange(Tabela)
    ) 
  }
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
