#' Carrega cache Feather
#'
#' @param arquivoCache 
#'
#' @return
#' @export
#'
#' @examples
CarregarCache <- function(arquivoCache, showMessage = TRUE){
  
  #### Valida parametros ####
  if(missing("arquivoCache")){
    ErroParametroNaoInformado("arquivoCache")
  }
  
  #### Processamento ####
  
  # Exibe mensagem
  if(showMessage){
    Msg(crayon::silver("Carregando arquivo cache: "), crayon::silver(arquivoCache))
  }

  # Arquivo QS
  arquivoCacheQS <- stringr::str_replace(
    string = arquivoCache, 
    pattern = "\\.[^.]+$", 
    replacement = "\\.qs"
  )
  
  # Se nao existe arquivo de cache
  if(file.exists(arquivoCacheQS)){
    # Assume o padrao qs
    arquivoCache <- arquivoCacheQS
  }
  
  # Se nao existe arquivo de cache
  if(!file.exists(arquivoCache)){
    
    # Exibe mensagem
    if(showMessage){
      Msg(crayon::bold(crayon::red("Arquivo de cache não encontrado!")))
    }  
    
    # Retorno de objeto
    return(tibble::tibble())
  }
  
  # Tempo inicial
  ini <- Sys.time()

  # Se for Lightning Fast Serialization of Data Frames
  if(stringr::str_detect(arquivoCache, "\\.fst$")){
    dados <- CarregarCacheFst(
      arquivoCache = arquivoCache
    )
    # R Bindings to the Feather
  } else if(stringr::str_detect(arquivoCache, "\\.feather$|\\.Feather$")){
    dados <- CarregarCacheFeather(
      arquivoCache = arquivoCache
    )
    # Rdata
  } else if(stringr::str_detect(arquivoCache, "\\.Rdata$")){
    dados <- CarregarCacheRdata(
      arquivoCache = arquivoCache
    )
    # RDS
  } else if(stringr::str_detect(arquivoCache, "\\.RDS$")){
    dados <- CarregarCacheRDS(
      arquivoRDS = arquivoCache
    )
    # qs
  } else if(stringr::str_detect(arquivoCache, "\\.qs$")){
    dados <- CarregarCacheQS(
      arquivoQS = arquivoCache
    )
  } else {
    stop("Tipo de arquivo de cache nao identificado!")
  }
  
  # Grava os dados na nova versao 
  if(!stringr::str_detect(arquivoCache, "\\.qs$")){
    
    # Converte para formato qs
    arquivoCache <- stringr::str_replace(
      string = arquivoCache, 
      pattern = "\\.[^.]+$", 
      replacement = "\\.qs"
    )
    
    # Salva no formato novo
    SalvarCacheQS(
      dados = dados,
      arquivoQS = arquivoCache
    )
  }
  
  # Libera memoria SO
  LiberarMemoriaSO()

  # Tempo decorrido para carga
  tempoDecorrido <- Sys.time() - ini
  
  # Unidade do tempo decorrido
  unidadeTempo <- attributes(tempoDecorrido)$units
  
  # Exibe mensagem
  if(showMessage){
    Msg(
      crayon::silver("Arquivo cache carregado: "), crayon::silver(arquivoCache), 
      crayon::silver(" [Tempo: "), crayon::silver(round(tempoDecorrido, 2)), " ", crayon::silver(unidadeTempo), crayon::silver("]")
    )
  }
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
