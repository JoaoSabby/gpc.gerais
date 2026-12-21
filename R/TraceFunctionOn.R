#' Trace de funcoes ligado
#'
#' @return
#' @export
#'
#' @examples
TraceFunctionOn <- function(usuario = Sys.info()["user"]){
  
  # Funcoes e objetos em memoria
  objetos <- .GlobalEnv
  projeto <- basename(getwd())
  
  # Funcoes gerais
  funcoesGerais <- dir(
    path = stringr::str_c(parSys$DirProjetos, "gpc.gerais/Funcoes"),
    pattern = ".*\\.R$",
    include.dirs = FALSE,
    full.names = FALSE
  ) |> 
    stringr::str_remove_all("\\.R$")
  
  # Remove funcoes   
  objetos <- objetos[!objetos %in% funcoesGerais]
  
  # Processa funcoes
  for(objeto in objetos){
    
    # Busca funcao
    funcao <- get(objeto)
    
    # Se nao for funcao
    if(!is.function(funcao)){
      next()
    }
    
    # Ajustes dos tokens de funcao
    tokens <- funcao |> 
      body() |> 
      as.character() 
    
    if(any(stringr::str_detect(tokens, "TraceFunction"))){
      break()
    }
    
    # Insere chamadas de trace
    tokensNovaFuncao <- stringr::str_replace(
      string = tokens,
      pattern = "^\\{",
      replacement = stringr::str_c(
        "TraceFunction(nomeFuncao = '", objeto, "', trace = 'Entrou')"
      )
    ) |> 
      stringr::str_replace_all(
        pattern = "return",
        replacement = stringr::str_c(
          "TraceFunction(nomeFuncao = '", objeto, "', trace = 'Saiu')\n",
          "return"
        )
      ) |> 
      stringr::str_replace_all(
        pattern = "invisible",
        replacement = stringr::str_c(
          "TraceFunction(nomeFuncao = '", objeto, "', trace = 'Saiu')\n",
          "invisible"
        )
      )
      
    tokensNovaFuncao <- stringr::str_c(
        tokensNovaFuncao, 
        collapse = "\n"
      )
    
    # Aplica novo escopo de funcao
    body(funcao) <- as.call(c(as.name("{"), parse(text = tokensNovaFuncao)))
    
    # Atualiza funcao
    assign(
      x = objeto,
      value = compiler::cmpfun(funcao),
      envir = globalenv()
    )
  }
  
  # Se trace nao estava ativo
  if(!traceAtivo){

    # Elimina log de trace
    file.remove(
      stringr::str_c(parSys$DirLog, projeto, "/TraceFunction_", usuario, ".log")
    )
    
    # Indica que esta executando trace
    traceAtivo <<- TRUE
    
    # Indica Inicio principal
    TraceFunction(
      nomeFuncao = "_Main",
      trace = "Entrou"
    )
  } 
  
  projeto <- basename(getwd())
  
  # Mensagem de TraceFunction ligado
  Msg(crayon::bold(crayon::yellow("TraceFunction: ")), crayon::bold(crayon::green("ON")), "\n", crayon::yellow(stringr::str_c(parSys$DirLog, projeto)), crayon::yellow("/TraceFunction.log"))
  
  # Funcao sem retorno
  invisible()  
}
####
## Fim
#
