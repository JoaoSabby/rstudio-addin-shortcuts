#' @title Ler os Atalhos Declarados no Arquivo YAML
#'
#' @usage
#' ReadShortcutsYAML()
#'
#' @description
#' Lê o arquivo de atalhos `~/rstudio-addin-shortcuts.yaml`, valida cada registro e
#' devolve os atalhos em um `data.frame`, na mesma ordem em que aparecem no arquivo.
#'
#' @details
#' Cada registro do arquivo deve conter os campos `name`, `shortcut` e `command`,
#' todos textos não vazios. O arquivo pode conter um único registro (mapa YAML) ou uma
#' lista de registros (itens iniciados por `-`):
#'
#' ```yaml
#' - name: Pasta de funções gerais
#'   shortcut: shift + ctrl + k
#'   command: rstudioapi::filesPaneNavigate("/soft/bdq/link/ufrgs/gpc.gerais/Funcoes")
#' - name: Limpar console
#'   shortcut: ctrl + alt + l
#'   command: cat("\014")
#' ```
#'
#' A ordem dos registros define a posição de cada atalho: o primeiro registro é
#' executado por `RunShortcut01()`, o segundo por `RunShortcut02()` e assim por diante.
#' O arquivo é lido com codificação UTF-8, e os espaços nas extremidades de `name` e
#' `shortcut` são removidos.
#'
#' A função interrompe a execução com erro nas seguintes situações:
#'
#' | Situação | Motivo |
#' |---|---|
#' | Arquivo inexistente ou sem registros | Não há atalhos a registrar |
#' | Registro sem `name`, `shortcut` ou `command` | Atalho incompleto |
#' | `name` repetido | O nome identifica o atalho em [UpsertShortcut()] |
#' | `shortcut` repetido | Dois atalhos disputariam a mesma combinação de teclas |
#'
#' A repetição de `shortcut` é verificada na forma canônica de [FormatShortcutKeys()];
#' assim, `"shift + ctrl + k"` e `"ctrl+shift+k"` são a mesma combinação.
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(ReadShortcutsYAML, code = FALSE), "ReadShortcutsYAML")`
#'
#' @section Funções Chamadas:
#' - [yaml::read_yaml()]: leitura do arquivo YAML.
#' - [FormatShortcutKeys()]: forma canônica das combinações de teclas.
#' - [cli::cli_abort()]: interrupção com mensagem de erro.
#'
#' @returns Um `data.frame` com uma linha por atalho e as colunas de texto `name`,
#'   `shortcut` e `command`. A coluna `shortcut` mantém o texto escrito no YAML.
#'
#' @seealso [UpdateShortcutsAddin()], [UpsertShortcut()], [RunShortcut()]
#'
#' @references
#' YAML Ain't Markup Language, versão 1.2.2. \url{https://yaml.org/spec/1.2.2/}
#'
#' Documentação do pacote yaml. \url{https://cran.r-project.org/package=yaml}
#'
#' @examples
#' \dontrun{
#' ReadShortcutsYAML()
#' }
#'
#' @importFrom yaml read_yaml
#' @importFrom cli cli_abort
#' @importFrom rlang caller_env
#' @export
ReadShortcutsYAML <- function() {
  # Verifica a existencia do arquivo de atalhos
  if (!file.exists(path_shortcut_yaml)) {
    cli::cli_abort(
      "Arquivo de atalhos {.file {path_shortcut_yaml}} nao encontrado.",
      call = rlang::caller_env()
    )
  }

  # Le o arquivo em UTF-8; um registro unico (mapa YAML) passa a ser uma lista
  # de um registro
  entries <- yaml::read_yaml(path_shortcut_yaml, fileEncoding = "UTF-8")
  if (!is.null(names(entries))) {
    entries <- list(entries)
  }
  if (length(entries) == 0L) {
    cli::cli_abort(
      "Arquivo de atalhos {.file {path_shortcut_yaml}} sem registros.",
      call = rlang::caller_env()
    )
  }

  # Verifica se cada registro possui name, shortcut e command como textos nao vazios
  fields <- c("name", "shortcut", "command")
  is_valid <- vapply(entries, function(entry) {
    is.list(entry) && all(vapply(fields, function(field) {
      value <- entry[[field]]
      is.character(value) && length(value) == 1L && !is.na(value) && nzchar(trimws(value))
    }, logical(1)))
  }, logical(1))
  if (!all(is_valid)) {
    rows_invalid <- paste(which(!is_valid), collapse = ", ")
    cli::cli_abort(
      c(
        "Registro(s) {rows_invalid} de {.file {path_shortcut_yaml}} invalido(s).",
        "i" = "Cada registro deve conter {.field name}, {.field shortcut} e {.field command}."
      ),
      call = rlang::caller_env()
    )
  }

  # Monta o data.frame de atalhos na ordem do arquivo
  shortcuts <- data.frame(
    name = vapply(entries, function(entry) trimws(entry$name), character(1)),
    shortcut = vapply(entries, function(entry) trimws(entry$shortcut), character(1)),
    command = vapply(entries, function(entry) entry$command, character(1)),
    stringsAsFactors = FALSE
  )

  # Impede nome repetido e combinacao de teclas repetida (na forma canonica)
  is_duplicated <- duplicated(shortcuts$name) |
    duplicated(FormatShortcutKeys(shortcuts$shortcut))
  if (any(is_duplicated)) {
    rows_duplicated <- paste(which(is_duplicated), collapse = ", ")
    cli::cli_abort(
      c(
        "Registro(s) {rows_duplicated} de {.file {path_shortcut_yaml}} repetido(s).",
        "i" = "Cada {.field name} e cada {.field shortcut} devem aparecer uma unica vez."
      ),
      call = rlang::caller_env()
    )
  }

  # Devolve os atalhos validados
  shortcuts
}
