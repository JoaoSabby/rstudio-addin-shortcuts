#' @title Ler os Atalhos Declarados no Arquivo YAML
#'
#' @usage
#' ReadShortcutsYAML(path = "~/rstudio-addin-shortcuts.yaml")
#'
#' @description
#' Lê o arquivo YAML de atalhos, valida cada registro e devolve os atalhos em um
#' `data.frame`, na mesma ordem em que aparecem no arquivo.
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
#'
#' A função interrompe a execução com erro quando o arquivo não existe, está vazio ou
#' contém registro sem algum dos três campos obrigatórios.
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(ReadShortcutsYAML, code = FALSE), "ReadShortcutsYAML")`
#'
#' @section Funções Chamadas:
#' - [yaml::read_yaml()]: leitura do arquivo YAML.
#' - [cli::cli_abort()]: interrupção com mensagem de erro.
#'
#' @param path Texto de comprimento 1 com o caminho do arquivo YAML de atalhos
#'   (padrão: `"~/rstudio-addin-shortcuts.yaml"`).
#'
#' @returns Um `data.frame` com uma linha por atalho e as colunas de texto `name`,
#'   `shortcut` e `command`.
#'
#' @seealso [UpdateShortcutsAddin()], [RunShortcut()]
#'
#' @references
#' YAML Ain't Markup Language, versão 1.2. \url{https://yaml.org/spec/1.2.2/}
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
ReadShortcutsYAML <- function(path = "~/rstudio-addin-shortcuts.yaml") {
  # Valida o caminho informado e a existencia do arquivo
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    cli::cli_abort("{.arg path} deve ser um texto de comprimento 1.", call = rlang::caller_env())
  }
  if (!file.exists(path)) {
    cli::cli_abort("Arquivo de atalhos {.file {path}} nao encontrado.", call = rlang::caller_env())
  }

  # Le o arquivo em UTF-8; um registro unico (mapa YAML) passa a ser uma lista
  # de um registro
  entries <- yaml::read_yaml(path, fileEncoding = "UTF-8")
  if (!is.null(names(entries))) {
    entries <- list(entries)
  }
  if (length(entries) == 0L) {
    cli::cli_abort("Arquivo de atalhos {.file {path}} sem registros.", call = rlang::caller_env())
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
    cli::cli_abort(
      c(
        "Registro(s) {which(!is_valid)} de {.file {path}} invalido(s).",
        "i" = "Cada registro deve conter os campos {.field name}, {.field shortcut} e {.field command}."
      ),
      call = rlang::caller_env()
    )
  }

  # Monta o data.frame de atalhos na ordem do arquivo
  data.frame(
    name = vapply(entries, function(entry) trimws(entry$name), character(1)),
    shortcut = vapply(entries, function(entry) trimws(entry$shortcut), character(1)),
    command = vapply(entries, function(entry) entry$command, character(1)),
    stringsAsFactors = FALSE
  )
}
