#' Busca enderecos pela tabela dos Correios
#'
#' @return
#' @export
#'
#' @examples
CarregarEnderecos <- function(){
  
  # Arquivo cache
  arquivoCache <- ArquivoCache(
    projeto = "gpc.gerais",
    arquivo = "Enderecos",
    amostra = FALSE
  )
  
  # Se possui cache
  if(file.exists(arquivoCache)){
    
    enderecos <- CarregarCache(
      arquivoCache = arquivoCache
    )
    
    return(enderecos)
  }
  
  # Busca enderecos
  enderecos <- readr::read_delim(
    file = stringr::str_c(Sys.getenv("DirDados"), "gpc.gerais/Dados/ceps.txt"),
    delim = "\t",
    col_names = c("CEP", "Cidade", "Bairro", "Endereco"),
    show_col_types = FALSE
  ) |> 
    tidyr::separate(
      col = Cidade,
      into = c("Cidade", "UF"),
      sep = "/"
    ) |> 
    dplyr::mutate(
      CEP = as.integer(CEP),
      Endereco = Endereco |> 
        PadronizarCharacter(encodingToUTF8 = FALSE),
      Cidade = Cidade |> 
        PadronizarCharacter(encodingToUTF8 = FALSE) |> 
        factor(),
      Bairro = Bairro |> 
        PadronizarCharacter(encodingToUTF8 = FALSE) |> 
        factor(),
      UF = UF |> 
        PadronizarCharacter(encodingToUTF8 = FALSE) |> 
        factor()
    ) |> 
    dplyr::arrange(CEP)
  
  # Salvar cache
  SalvarCache(
    dados = enderecos,
    arquivoCache = arquivoCache
  )
  
  # Retorno da funcao
  return(enderecos)
}
####
## Fim
#
