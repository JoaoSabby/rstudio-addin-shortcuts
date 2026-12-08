#' @title Formatar Combinações de Teclas no Padrão do RStudio
#'
#' @usage
#' FormatShortcutKeys(shortcut)
#'
#' @description
#' Converte combinações de teclas escritas livremente no YAML (por exemplo,
#' `"shift + ctrl + k"`) para o formato aceito pelo arquivo de associação de teclas do
#' RStudio (por exemplo, `"Shift+Ctrl+K"`).
#'
#' @details
#' Cada combinação é separada no caractere `+`; os espaços de cada tecla são removidos e
#' cada tecla passa a ter a primeira letra maiúscula e as demais minúsculas (`ctrl` vira
#' `Ctrl`, `k` vira `K`, `f5` vira `F5`). As teclas são reunidas novamente com `+`, sem
#' espaços. Os nomes de tecla aceitos pelo RStudio incluem `Ctrl`, `Alt`, `Shift`,
#' `Meta`, letras, dígitos e `F1` a `F12`.
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(FormatShortcutKeys, code = FALSE), "FormatShortcutKeys")`
#'
#' @param shortcut Vetor de textos com as combinações de teclas.
#'
#' @returns Vetor de textos do mesmo comprimento de `shortcut`, com as combinações no
#'   formato do RStudio.
#'
#' @seealso [UpdateShortcutsAddin()]
#'
#' @references
#' Customizing Keyboard Shortcuts in the RStudio IDE.
#' \url{https://support.posit.co/hc/en-us/articles/206382178}
#'
#' @examples
#' \dontrun{
#' FormatShortcutKeys(c("shift + ctrl + k", "ctrl+alt+f5"))
#' }
#'
#' @keywords internal
FormatShortcutKeys <- function(shortcut) {
  # Separa as teclas, normaliza a caixa de cada uma e reune com '+'
  vapply(strsplit(shortcut, "+", fixed = TRUE), function(keys) {
    keys <- trimws(keys)
    paste0(toupper(substring(keys, 1L, 1L)), tolower(substring(keys, 2L)), collapse = "+")
  }, character(1))
}
