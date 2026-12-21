#' Converte matrix para matriz markoviana
#'
#' @param transitionMatrix 
#' @param name 
#' @param states 
#'
#' @return
#' @export
#'
#' @examples
as.MarkovChain <- function(transitionMatrix, states){
  
  # Markov chain
  pacman::p_load(markovchain)
  
  Msg("states: ", crayon::yellow(states))
  
  # Matriz markoviana
  markovChain <- methods::new(
    Class = "markovchain",
    transitionMatrix = transitionMatrix,
    name = "MarkovChain", 
    states = as.character(states)
  )
  
  # Retorno da funcao
  return(markovChain)
}
####
## Fim
#
