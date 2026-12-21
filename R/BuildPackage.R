#' @title Compilar, Gerar e Instalar um Pacote R a partir da Pasta-Fonte
#'
#' @usage
#' BuildPackage(sourcePath, buildPath, libraryPath = .libPaths()[1], newVersion = NULL)
#'
#' @description
#' Faz em uma única chamada todo o ciclo de publicação de um pacote R mantido em pasta
#' local, como o `gpc.gerais`: atualiza a versão no `DESCRIPTION` (opcional), gera o
#' arquivo `<pacote>_<versão>.tar.gz` com `R CMD build`, instala esse arquivo com
#' `R CMD INSTALL` e confere que a versão instalada é a versão gerada. Não usa internet
#' nem git, o que permite a manutenção no servidor do cliente.
#'
#' @details
#' A função existe para que a manutenção das funções compartilhadas siga sempre o mesmo
#' caminho: editar o arquivo em `R/` ou o template em `inst/templates/`, chamar
#' `BuildPackage()` com uma versão nova e reiniciar a sessão R dos projetos.
#'
#' ::: {.callout-note}
#' **Versão:** toda alteração deve gerar uma versão nova (por exemplo, de `0.1.0` para
#' `0.1.1`). Duas instalações diferentes com o mesmo número de versão impedem saber qual
#' código cada projeto usou. Por isso `newVersion` precisa ser maior que a versão atual.
#' :::
#'
#' @section Fluxo Lógico:
#' 1. Valida que `sourcePath` contém um `DESCRIPTION` e que `buildPath` e `libraryPath`
#'     existem.
#' 1. Quando `newVersion` é informada, confere que ela é maior que a atual e grava a
#'     linha `Version:` do `DESCRIPTION`.
#' 1. Executa `R CMD build` dentro de `buildPath`, onde o `.tar.gz` é gravado.
#' 1. Executa `R CMD INSTALL` do `.tar.gz` na biblioteca `libraryPath`.
#' 1. Lê a versão instalada e interrompe se ela difere da versão gerada.
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(BuildPackage, code = FALSE), "BuildPackage")`
#'
#' @param sourcePath Caractere de comprimento 1 com a pasta-fonte do pacote, a que contém
#'   o `DESCRIPTION`, o `NAMESPACE`, a pasta `R/` e a pasta `inst/`.
#' @param buildPath Caractere de comprimento 1 com a pasta, já existente, onde o arquivo
#'   `.tar.gz` é gravado. Deve ficar fora de `sourcePath`.
#' @param libraryPath Caractere de comprimento 1 com a biblioteca R de destino da
#'   instalação (padrão: a primeira de `.libPaths()`). No servidor, a biblioteca comum a
#'   todos os projetos.
#' @param newVersion Caractere de comprimento 1 com a nova versão no formato
#'   `maior.menor.correção` (ex.: `"0.1.1"`), ou `NULL` (padrão) para manter a versão do
#'   `DESCRIPTION`.
#'
#' @return Retorna invisivelmente `TRUE` depois de gerar, instalar e conferir o pacote.
#'   Interrompe com erro se qualquer etapa falhar.
#'
#' @seealso \code{\link[utils]{packageVersion}}, \code{\link[base]{system2}}
#'
#' @references
#' R Core Team. Writing R Extensions: Checking and building packages.
#' \url{https://cran.r-project.org/doc/manuals/r-release/R-exts.html#Checking-and-building-packages}
#'
#' R Core Team. R Installation and Administration: Installing packages.
#' \url{https://cran.r-project.org/doc/manuals/r-release/R-admin.html#Installing-packages}
#'
#' @author
#' {{< include /authors/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' # Primeira instalacao, antes de o pacote existir na biblioteca
#' source("/soft/bdq/link/ufrgs/gpc.gerais/R/BuildPackage.R")
#' BuildPackage(
#'   sourcePath = "/soft/bdq/link/ufrgs/gpc.gerais",
#'   buildPath = "/soft/bdq/link/ufrgs/gpc.gerais.build"
#' )
#'
#' # Manutencao: depois de editar uma funcao, gera e instala a versao seguinte
#' gpc.gerais::BuildPackage(
#'   sourcePath = "/soft/bdq/link/ufrgs/gpc.gerais",
#'   buildPath = "/soft/bdq/link/ufrgs/gpc.gerais.build",
#'   newVersion = "0.1.1"
#' )
#' }
#'
#' @export
BuildPackage <- function(sourcePath, buildPath, libraryPath = .libPaths()[1], newVersion = NULL){

  ## Valida as pastas informadas

  # Caminho do DESCRIPTION da pasta-fonte
  descriptionPath <- file.path(sourcePath, "DESCRIPTION")

  # Interrompe se a pasta-fonte nao tem DESCRIPTION
  if(!file.exists(descriptionPath)){
    cli::cli_abort(
      "A pasta {.path {sourcePath}} não contém o arquivo DESCRIPTION.",
      call = rlang::caller_env()
    )
  }

  # Interrompe se a pasta de geracao nao existe
  if(!dir.exists(buildPath)){
    cli::cli_abort(
      "A pasta de geração {.path {buildPath}} não existe.",
      call = rlang::caller_env()
    )
  }

  # Interrompe se a biblioteca de destino nao existe
  if(!dir.exists(libraryPath)){
    cli::cli_abort(
      "A biblioteca {.path {libraryPath}} não existe.",
      call = rlang::caller_env()
    )
  }

  ## Atualiza a versao do DESCRIPTION

  # Le o nome e a versao atuais do pacote
  descriptionFields <- read.dcf(descriptionPath, fields = c("Package", "Version"))
  packageName <- descriptionFields[1, "Package"]
  packageVersionText <- descriptionFields[1, "Version"]

  # Grava a nova versao quando informada
  if(!is.null(newVersion)){

    # A nova versao precisa ser maior que a atual
    isNewerVersion <- package_version(newVersion) > package_version(packageVersionText)

    # Interrompe se a versao nao avanca
    if(!isNewerVersion){
      cli::cli_abort(
        "A nova versão {newVersion} precisa ser maior que a atual {packageVersionText}.",
        call = rlang::caller_env()
      )
    }

    # Substitui somente a linha Version do DESCRIPTION
    descriptionLines <- readLines(descriptionPath, encoding = "UTF-8")
    descriptionLines <- stringi::stri_replace_first_regex(
      str = descriptionLines,
      pattern = "^Version:.*$",
      replacement = paste0("Version: ", newVersion)
    )
    writeLines(descriptionLines, descriptionPath, useBytes = TRUE)

    # A versao gerada passa a ser a nova
    packageVersionText <- newVersion
  }

  ## Gera o arquivo tar.gz com R CMD build

  # Executavel R da mesma instalacao da sessao corrente
  rExecutable <- file.path(R.home("bin"), "R")

  # Gera o pacote dentro da pasta de geracao, restaurando a pasta de trabalho ao final
  previousPath <- setwd(buildPath)
  on.exit(setwd(previousPath), add = TRUE)
  buildOutput <- system2(
    command = rExecutable,
    args = c("CMD", "build", shQuote(normalizePath(sourcePath))),
    stdout = TRUE,
    stderr = TRUE
  )

  # Interrompe se o R CMD build falhou
  buildStatus <- attr(buildOutput, "status")
  if(!is.null(buildStatus)){
    buildLog <- paste(buildOutput, collapse = "\n")
    cli::cli_abort(
      "O R CMD build falhou: {buildLog}",
      call = rlang::caller_env()
    )
  }

  ## Instala o pacote com R CMD INSTALL

  # Caminho do arquivo gerado
  tarballName <- paste0(packageName, "_", packageVersionText, ".tar.gz")
  tarballPath <- file.path(normalizePath(buildPath), tarballName)

  # Instala o arquivo na biblioteca de destino
  installOutput <- system2(
    command = rExecutable,
    args = c(
      "CMD",
      "INSTALL",
      paste0("--library=", shQuote(normalizePath(libraryPath))),
      shQuote(tarballPath)
    ),
    stdout = TRUE,
    stderr = TRUE
  )

  # Interrompe se o R CMD INSTALL falhou
  installStatus <- attr(installOutput, "status")
  if(!is.null(installStatus)){
    installLog <- paste(installOutput, collapse = "\n")
    cli::cli_abort(
      "O R CMD INSTALL falhou: {installLog}",
      call = rlang::caller_env()
    )
  }

  ## Confere a versao instalada

  # Versao lida da biblioteca de destino
  installedVersion <- as.character(utils::packageVersion(packageName, lib.loc = libraryPath))

  # Interrompe se a versao instalada difere da gerada
  if(installedVersion != packageVersionText){
    cli::cli_abort(
      "A versão instalada {installedVersion} difere da versão gerada {packageVersionText}.",
      call = rlang::caller_env()
    )
  }

  # Informa o pacote instalado
  cli::cli_alert_success("{packageName} {installedVersion} instalado em {.path {libraryPath}}.")

  # Retorna sucesso apos gerar, instalar e conferir o pacote
  return(invisible(TRUE))
}
####
## Fim
#
