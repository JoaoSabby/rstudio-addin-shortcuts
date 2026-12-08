#' @title Executar o Comando de um Atalho
#'
#' @usage
#' RunShortcut(slot)
#'
#' @description
#' Executa, no ambiente global, o comando R do atalho que ocupa a posição `slot` no
#' arquivo de atalhos `~/rstudio-addin-shortcuts.yaml`.
#'
#' @details
#' O arquivo YAML é lido a cada execução; por isso, a alteração apenas do campo
#' `command` de um atalho vale imediatamente. A inclusão, a remoção, a reordenação de
#' registros ou a alteração de `name` e `shortcut` exigem nova execução de
#' [UpdateShortcutsAddin()].
#'
#' O texto de `command` pode conter uma ou mais expressões R (separadas por `;` ou por
#' quebra de linha); todas são avaliadas em sequência no ambiente global.
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(RunShortcut, code = FALSE), "RunShortcut")`
#'
#' @section Funções Chamadas:
#' - [ReadShortcutsYAML()]: leitura e validação dos atalhos.
#' - [cli::cli_abort()]: interrupção com mensagem de erro.
#'
#' @param slot Inteiro de comprimento 1 com a posição do atalho no arquivo YAML
#'   (1 para o primeiro registro).
#'
#' @returns Retorna invisivelmente o valor da última expressão de `command`.
#'
#' @seealso [ReadShortcutsYAML()], [UpdateShortcutsAddin()], [RunShortcutSlots]
#'
#' @references
#' RStudio Addins. \url{https://rstudio.github.io/rstudioaddins/}
#'
#' @examples
#' \dontrun{
#' RunShortcut(1L)
#' }
#'
#' @importFrom cli cli_abort
#' @importFrom rlang caller_env
#' @export
RunShortcut <- function(slot) {
  # Le os atalhos vigentes no arquivo YAML
  shortcuts <- ReadShortcutsYAML()

  # Valida a posicao solicitada
  if (!is.numeric(slot) || length(slot) != 1L || is.na(slot) ||
      slot < 1L || slot > nrow(shortcuts) || slot != round(slot)) {
    cli::cli_abort(
      c(
        "Atalho {slot} inexistente em {.file {path_shortcut_yaml}}.",
        "i" = "Executar {.fn UpdateShortcutsAddin} apos alterar o arquivo de atalhos."
      ),
      call = rlang::caller_env()
    )
  }

  # Avalia o comando do atalho no ambiente global
  invisible(eval(parse(text = shortcuts$command[slot]), envir = globalenv()))
}
