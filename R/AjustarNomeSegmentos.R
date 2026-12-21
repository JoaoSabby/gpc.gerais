#' Ajusta nomes dos segmentos
#'
#' @param dados 
#' @param campoSegmentos 
#'
#' @return
#' @export
#'
#' @examples
AjustarNomeSegmentos <- function(dados, campoSegmentos){
  
  # Ajusta nomes dos segmentos
  dados %<>% 
    dplyr::rename(
      Segmentos := !!rlang::sym(campoSegmentos)
    ) |> 
    dplyr::mutate(
      Segmentos = Segmentos |> 
        as.character(),
      Segmentos = dplyr::case_when(
        Segmentos == "GC - Tomador Superior" ~ "AFI Tomador Superior",
        Segmentos == "GC - Tomador"          ~ "AFI Tomador",
        Segmentos == "GC - Ambos"            ~ "AFI Ambos",
        Segmentos == "GC - Investidor"       ~ "AFI Investidor",
        Segmentos == "GC - Neutro"           ~ "AFI Neutro",
        Segmentos == "ON - Tomador Superior" ~ "PER Tomador Superior",
        Segmentos == "ON - Tomador"          ~ "PER Tomador",
        Segmentos == "ON - Ambos"            ~ "PER Ambos",
        Segmentos == "ON - Investidor"       ~ "PER Investidor",
        Segmentos == "ON - Neutro"           ~ "PER Neutro",
        Segmentos == "PL - Tomador Superior" ~ "VAR Tomador Superior",
        Segmentos == "PL - Tomador"          ~ "VAR Tomador",
        Segmentos == "PL - Ambos"            ~ "VAR Ambos",
        Segmentos == "PL - Investidor"       ~ "VAR Investidor",
        Segmentos == "PL - Neutro"           ~ "VAR Neutro",
        Segmentos == "Inativo"               ~ "Inativo",
        TRUE                                 ~ Segmentos
      ) |> 
        factor(
          levels = LabelsSegmentos(),
          ordered = FALSE
        )
    ) |> 
    dplyr::rename(
      !!rlang::sym(campoSegmentos) := Segmentos
    )
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
