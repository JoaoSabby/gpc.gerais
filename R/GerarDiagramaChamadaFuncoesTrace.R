#' Gera grafico de chamadas de funcoes
#'
#' @return
#' @export
#'
#' @examples
GerarDiagramaChamadaFuncoesTrace <- function(){
  
  pacman::p_load(DiagrammeR)
  
  dados <- HierarquiaChamadaFuncoesTrace()
  
  dados %<>% 
    as_tibble |> 
    tibble::rowid_to_column(var = "SequenciaExecucao") |> 
    dplyr::rename(
      Chamada = Linha
    ) |> 
    dplyr::mutate(
      Nivel = stringr::str_count(Chamada, " ")
    ) 
  
  texto <- dados |>
    GerarDadosDiagramaChamadaFuncoesTrace() 
  
  entradaDiagrama <- "digraph trace_funcoes {\n node [shape = box,\n fontname = Helvetica]\n"
  entradaDiagrama %<>% 
    stringr::str_c(texto, "}") 
  
  return(DiagrammeR::grViz(entradaDiagrama))
}
