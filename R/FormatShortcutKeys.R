#' @title Formatar Combinações de Teclas no Padrão do RStudio
#'
#' @usage
#' FormatShortcutKeys(shortcut)
#'
#' @description
#' Converte combinações de teclas escritas livremente no YAML (por exemplo,
#' `"shift + ctrl + k"`) para a forma canônica aceita pelo arquivo de associação de
#' teclas do RStudio (por exemplo, `"Ctrl+Shift+K"`).
#'
#' @details
#' Cada combinação passa por três transformações:
#'
#' 1. **Separação:** o texto é dividido no caractere `+` e os espaços de cada tecla são
#'    removidos.
#' 2. **Caixa:** cada tecla passa a ter a primeira letra maiúscula e as demais
#'    minúsculas (`ctrl` vira `Ctrl`, `k` vira `K`, `f5` vira `F5`).
#' 3. **Ordem:** os modificadores são ordenados na sequência fixa `Ctrl`, `Alt`,
#'    `Shift`, `Meta`, `Cmd`; as demais teclas vêm depois, na ordem original.
#'
#' A ordem fixa torna a forma canônica única para cada combinação física de teclas:
#' `"shift + ctrl + k"` e `"ctrl+shift+k"` resultam ambos em `"Ctrl+Shift+K"`. Por isso,
#' a função serve também para comparar combinações e detectar repetições.
#'
#' Os nomes de tecla aceitos pelo RStudio incluem `Ctrl`, `Alt`, `Shift`, `Meta`,
#' `Cmd`, letras, dígitos e `F1` a `F12`. A função não valida os nomes das teclas.
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(FormatShortcutKeys, code = FALSE), "FormatShortcutKeys")`
#'
#' @param shortcut Vetor de textos com as combinações de teclas, com as teclas separadas
#'   por `+`. Vetor vazio produz vetor vazio.
#'
#' @returns Vetor de textos do mesmo comprimento de `shortcut`, com as combinações na
#'   forma canônica do RStudio.
#'
#' @seealso [UpdateShortcutsAddin()], [UpsertShortcut()], [ReadShortcutsYAML()]
#'
#' @references
#' Customizing Keyboard Shortcuts in the RStudio IDE.
#' \url{https://support.posit.co/hc/en-us/articles/206382178}
#'
#' @examples
#' \dontrun{
#' FormatShortcutKeys(c("shift + ctrl + k", "ctrl+alt+f5"))
#' # "Ctrl+Shift+K" "Ctrl+Alt+F5"
#' }
#'
#' @keywords internal
FormatShortcutKeys <- function(shortcut) {
  # Ordem fixa dos modificadores na forma canonica
  modifier_order <- c("Ctrl", "Alt", "Shift", "Meta", "Cmd")

  # Separa as teclas, normaliza a caixa, ordena os modificadores e reune com '+';
  # teclas que nao sao modificadores ficam ao final, na ordem original
  vapply(strsplit(shortcut, "+", fixed = TRUE), function(keys) {
    keys <- trimws(keys)
    keys <- paste0(toupper(substring(keys, 1L, 1L)), tolower(substring(keys, 2L)))
    keys <- keys[order(match(keys, modifier_order, nomatch = length(modifier_order) + 1L))]
    paste(keys, collapse = "+")
  }, character(1))
}
