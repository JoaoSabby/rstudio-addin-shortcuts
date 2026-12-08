#' @title Funções de Posição dos Atalhos
#'
#' @name RunShortcutSlots
#'
#' @aliases RunShortcut01 RunShortcut02 RunShortcut03 RunShortcut04 RunShortcut05
#'   RunShortcut06 RunShortcut07 RunShortcut08 RunShortcut09 RunShortcut10
#'   RunShortcut11 RunShortcut12 RunShortcut13 RunShortcut14 RunShortcut15
#'   RunShortcut16 RunShortcut17 RunShortcut18 RunShortcut19 RunShortcut20
#'   RunShortcut21 RunShortcut22 RunShortcut23 RunShortcut24 RunShortcut25
#'   RunShortcut26 RunShortcut27 RunShortcut28 RunShortcut29 RunShortcut30
#'
#' @usage
#' RunShortcut01()
#'
#' @description
#' Funções sem argumentos `RunShortcut01()` a `RunShortcut30()`, uma para cada posição
#' de atalho. Cada função executa o atalho da posição correspondente no arquivo YAML.
#'
#' @details
#' O menu Addins do RStudio exige, para cada item, uma função sem argumentos declarada
#' no arquivo `addins.dcf` do pacote. Como os atalhos são definidos pelo usuário no
#' arquivo YAML, o pacote disponibiliza `n_shortcut_slot` (30) funções de posição, e
#' [UpdateShortcutsAddin()] associa cada registro do YAML à função da sua posição.
#'
#' As funções são criadas no carregamento do código do pacote, de forma vetorizada,
#' como fechamentos que chamam `RunShortcut(slot)` com a posição fixada.
#'
#' @section Funções Chamadas:
#' - [RunShortcut()]: execução do comando do atalho.
#'
#' @returns Retorna invisivelmente o valor da última expressão do comando do atalho.
#'
#' @seealso [RunShortcut()], [UpdateShortcutsAddin()]
#'
#' @references
#' RStudio Addins. \url{https://rstudio.github.io/rstudioaddins/}
#'
#' @examples
#' \dontrun{
#' RunShortcut01()
#' }
#'
#' @rawNamespace exportPattern("^RunShortcut[0-9]{2}$")
NULL

# Caminho do arquivo YAML de atalhos do usuario
path_shortcut_yaml <- "~/rstudio-addin-shortcuts.yaml"

# Quantidade maxima de atalhos registraveis no menu Addins
n_shortcut_slot <- 30L

# Cria as funcoes RunShortcut01 a RunShortcut30 no namespace do pacote,
# cada uma com a posicao do atalho fixada no proprio fechamento
invisible(lapply(seq_len(n_shortcut_slot), function(slot) {
  assign(sprintf("RunShortcut%02d", slot), function() RunShortcut(slot), envir = topenv())
}))
