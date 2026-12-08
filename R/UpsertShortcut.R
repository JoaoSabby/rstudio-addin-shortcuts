#' @title Incluir ou Atualizar um Atalho
#'
#' @usage
#' UpsertShortcut(name, shortcut, functionAction)
#'
#' @description
#' Inclui um atalho no arquivo `~/rstudio-addin-shortcuts.yaml` ou, se já existir um
#' atalho com o mesmo `name`, substitui sua combinação de teclas e seu comando. Em
#' seguida, atualiza o menu Addins e as teclas de atalho com [UpdateShortcutsAddin()].
#'
#' @details
#' O argumento `functionAction` não é avaliado: a expressão escrita na chamada é
#' capturada com [rlang::enexpr()], convertida em texto com [base::deparse()] e
#' gravada no campo `command` do YAML. O comando é executado somente quando o atalho é
#' acionado. Para gravar mais de uma expressão, usar chaves:
#' `functionAction = { rm(list = ls()); gc() }`. Um texto entre aspas é gravado como
#' constante e, portanto, não executa nada.
#'
#' O atalho é identificado pelo `name`:
#'
#' | Situação | Resultado |
#' |---|---|
#' | `name` inexistente no YAML | Novo registro ao final do arquivo |
#' | `name` existente no YAML | Registro substituído, na mesma posição |
#' | `shortcut` já usado por outro `name` | Erro, sem alteração no arquivo |
#' | Limite de `n_shortcut_slot` (30) atalhos atingido | Erro, sem alteração no arquivo |
#'
#' A comparação de combinações de teclas usa a forma canônica de
#' [FormatShortcutKeys()], que independe da caixa, dos espaços e da ordem dos
#' modificadores: `"shift + ctrl + k"`, `"ctrl+shift+k"` e `"Ctrl+Shift+K"` são a
#' mesma combinação.
#'
#' ::: {.callout-note}
#' **Reescrita do YAML:** o arquivo é regravado a partir dos registros lidos;
#' comentários escritos manualmente no YAML não são preservados. O YAML é gravado antes
#' da atualização do menu; se [UpdateShortcutsAddin()] falhar (por exemplo, sem
#' permissão de escrita no `addins.dcf`), o atalho permanece gravado no YAML e basta
#' executar a atualização novamente após a correção.
#' :::
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(UpsertShortcut, code = FALSE), "UpsertShortcut")`
#'
#' @section Funções Chamadas:
#' - [rlang::enexpr()]: captura da expressão de `functionAction` sem avaliação.
#' - [ReadShortcutsYAML()]: leitura e validação dos atalhos existentes.
#' - [FormatShortcutKeys()]: comparação das combinações de teclas.
#' - [yaml::write_yaml()]: gravação do arquivo de atalhos.
#' - [UpdateShortcutsAddin()]: atualização do menu Addins e das teclas de atalho.
#'
#' @param name Texto de comprimento 1 com o nome exibido no menu Addins; identifica o
#'   atalho. Espaços nas extremidades são removidos.
#' @param shortcut Texto de comprimento 1 com a combinação de teclas, com as teclas
#'   separadas por `+` (por exemplo, `"shift + ctrl + k"`). Espaços nas extremidades
#'   são removidos.
#' @param functionAction Expressão R executada pelo atalho, escrita diretamente na
#'   chamada, sem aspas.
#'
#' @returns Retorna invisivelmente o `data.frame` de atalhos registrados, conforme
#'   [UpdateShortcutsAddin()].
#'
#' @seealso [UpdateShortcutsAddin()], [ReadShortcutsYAML()], [RunShortcut()]
#'
#' @references
#' Wickham, H. (2019). Advanced R, 2. ed., capítulo Quasiquotation. Chapman &
#' Hall/CRC. \url{https://adv-r.hadley.nz/quasiquotation.html}
#'
#' Documentação do pacote rlang: defusing R expressions.
#' \url{https://rlang.r-lib.org/reference/topic-defuse.html}
#'
#' @examples
#' \dontrun{
#' UpsertShortcut(
#'   name = "Pasta de funções gerais",
#'   shortcut = "shift + ctrl + k",
#'   functionAction = rstudioapi::filesPaneNavigate(
#'     "/soft/bdq/link/ufrgs/gpc.gerais/Funcoes"
#'   )
#' )
#' }
#'
#' @importFrom rlang enexpr caller_env
#' @importFrom yaml write_yaml
#' @importFrom cli cli_abort
#' @export
UpsertShortcut <- function(name, shortcut, functionAction) {
  # Valida nome e combinacao de teclas como textos nao vazios de comprimento 1
  is_text <- vapply(list(name, shortcut), function(value) {
    is.character(value) && length(value) == 1L && !is.na(value) && nzchar(trimws(value))
  }, logical(1))
  if (!all(is_text)) {
    cli::cli_abort(
      "{.arg name} e {.arg shortcut} devem ser textos nao vazios de comprimento 1.",
      call = rlang::caller_env()
    )
  }
  if (missing(functionAction)) {
    cli::cli_abort(
      "{.arg functionAction} deve ser informado.",
      call = rlang::caller_env()
    )
  }
  name <- trimws(name)
  shortcut <- trimws(shortcut)

  # Captura a expressao sem avalia-la e converte em texto para o campo command
  command <- paste(
    deparse(rlang::enexpr(functionAction), width.cutoff = 500L),
    collapse = "\n"
  )

  # Le os atalhos existentes; arquivo ausente equivale a nenhum atalho
  shortcuts <- if (file.exists(path_shortcut_yaml)) {
    ReadShortcutsYAML()
  } else {
    data.frame(name = character(), shortcut = character(), command = character())
  }

  # Impede que a mesma combinacao de teclas (na forma canonica) pertenca a outro atalho
  is_conflict <- FormatShortcutKeys(shortcuts$shortcut) == FormatShortcutKeys(shortcut) &
    shortcuts$name != name
  if (any(is_conflict)) {
    cli::cli_abort(
      "A combinacao {.val {shortcut}} ja pertence a {.val {shortcuts$name[is_conflict]}}.",
      call = rlang::caller_env()
    )
  }

  # Define a posicao: a do registro de mesmo nome ou a seguinte a ultima
  slot <- match(name, shortcuts$name, nomatch = nrow(shortcuts) + 1L)
  if (slot > n_shortcut_slot) {
    cli::cli_abort(
      "Limite de {n_shortcut_slot} atalhos atingido.",
      call = rlang::caller_env()
    )
  }

  # Substitui o registro de mesmo nome ou acrescenta um novo ao final
  shortcuts[slot, ] <- list(name, shortcut, command)

  # Regrava o arquivo YAML como lista de registros, na ordem das posicoes
  records <- Map(
    function(name, shortcut, command) {
      list(name = name, shortcut = shortcut, command = command)
    },
    shortcuts$name, shortcuts$shortcut, shortcuts$command,
    USE.NAMES = FALSE
  )
  yaml::write_yaml(records, path_shortcut_yaml, fileEncoding = "UTF-8")

  # Atualiza o menu Addins e as teclas de atalho
  UpdateShortcutsAddin()
}
