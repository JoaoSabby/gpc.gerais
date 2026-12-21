#' @title Sumarização Estatística de Variáveis Contínuas no Oracle via dbplyr
#'
#' @description
#' Monta e aplica uma lista de expressões de agregação estatística para variáveis
#' contínuas em uma consulta remota do dbplyr. Executa o pushdown computacional
#' no Oracle e retorna um novo objeto lazy sem realizar a coleta dos dados.
#'
#' @usage
#' DbSummaryContinuos(dbQuery, colunas)
#'
#' @param dbQuery Objeto de consulta lazy gerado pelo dbplyr.
#' @param colunas Vetor de caracteres contendo os nomes das colunas numéricas.
#'
#' @return Objeto dbplyr com as agregações configuradas no summarise.
#'
#' @export
DbSummaryContinuos <- function(dbQuery, colunas){

  # Garante unicidade dos atributos analisados para evitar processamento duplicado
  colunasAlvo <- unique(colunas)

  # Recupera o bloco de metricas universais de volumetria e integridade
  expressoesBase <- DbSummaryCommon(colunasAlvo)

  # Constrói as expressões analíticas exclusivas para variáveis contínuas
  expressoesContinuas <- purrr::map(colunasAlvo, function(col){
	
    list(
      MEDIA           = rlang::expr(mean(!!rlang::sym(col), na.rm = TRUE)),
      DESVIO_AMOSTRAL = rlang::expr(stats::sd(!!rlang::sym(col), na.rm = TRUE)),
      DESVIO_POPULACAO = rlang::expr(STDDEV_POP(!!rlang::sym(col))),
      SOMA_QUADRADOS  = rlang::expr(SUM(POWER(!!rlang::sym(col), 2))),
      MEDIA_CUBOS     = rlang::expr(AVG(POWER(!!rlang::sym(col), 3))),
      MEDIA_QUARTA    = rlang::expr(AVG(POWER(!!rlang::sym(col), 4))),
      P00             = rlang::expr(min(!!rlang::sym(col), na.rm = TRUE)),
      P01             = dplyr::sql(glue::glue("PERCENTILE_CONT(0.01) WITHIN GROUP (ORDER BY \"{col}\")")),
      P05             = dplyr::sql(glue::glue("PERCENTILE_CONT(0.05) WITHIN GROUP (ORDER BY \"{col}\")")),
      P10             = dplyr::sql(glue::glue("PERCENTILE_CONT(0.10) WITHIN GROUP (ORDER BY \"{col}\")")),
      P25             = dplyr::sql(glue::glue("PERCENTILE_CONT(0.25) WITHIN GROUP (ORDER BY \"{col}\")")),
      P50             = dplyr::sql(glue::glue("PERCENTILE_CONT(0.50) WITHIN GROUP (ORDER BY \"{col}\")")),
      P75             = dplyr::sql(glue::glue("PERCENTILE_CONT(0.75) WITHIN GROUP (ORDER BY \"{col}\")")),
      P90             = dplyr::sql(glue::glue("PERCENTILE_CONT(0.90) WITHIN GROUP (ORDER BY \"{col}\")")),
      P95             = dplyr::sql(glue::glue("PERCENTILE_CONT(0.95) WITHIN GROUP (ORDER BY \"{col}\")")),
      P99             = dplyr::sql(glue::glue("PERCENTILE_CONT(0.99) WITHIN GROUP (ORDER BY \"{col}\")")),
      P100            = rlang::expr(max(!!rlang::sym(col), na.rm = TRUE))
    ) |>
      purrr::set_names(function(fn) { glue::glue("{toupper(col)}_{fn}") })
  }) |> 
    purrr::list_flatten()

  # Unifica o catálogo de métricas gerais e específicas
  todasExpressoes <- c(expressoesBase, expressoesContinuas)
  nomesIdentificados <- names(todasExpressoes)

  # Desduplica as projeções para garantir integridade do SQL final
  expressoesConsolidadas <- todasExpressoes[!duplicated(nomesIdentificados) & nomesIdentificados != ""]

  # Aplica o summarise lazy mantendo a consulta no banco
  summaryQuery <- dbQuery |>
    dplyr::summarise(!!!expressoesConsolidadas)
		
  # Retorno da funcao
	return(summaryQuery)
}
####
## Fim
# 
