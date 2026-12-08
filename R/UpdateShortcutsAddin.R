#' @title Atualizar o Menu Addins e as Teclas de Atalho a partir do YAML
#'
#' @usage
#' UpdateShortcutsAddin(path = "~/rstudio-addin-shortcuts.yaml")
#'
#' @description
#' Lê o arquivo YAML de atalhos, reescreve o arquivo `addins.dcf` do pacote instalado
#' para que cada atalho apareça no menu Addins como `nome [ atalho ]` e grava a
#' associação das combinações de teclas no arquivo `keybindings/addins.json` do RStudio.
#'
#' @details
#' A função executa três etapas:
#'
#' 1. Lê e valida os atalhos com [ReadShortcutsYAML()].
#' 2. Reescreve `rstudio/addins.dcf` na pasta de instalação do pacote. O primeiro item
#'    é sempre o próprio addin **Atualizar atalhos**; em seguida, um item por atalho,
#'    com nome `nome [ atalho ]` e vínculo com a função de posição `RunShortcutNN()`.
#' 3. Atualiza `keybindings/addins.json` na pasta de configuração do RStudio
#'    (`RSTUDIO_CONFIG_HOME`, ou `XDG_CONFIG_HOME/rstudio`, ou `~/.config/rstudio`).
#'    As associações anteriores deste pacote são substituídas; as de outros pacotes são
#'    preservadas.
#'
#' ::: {.callout-important}
#' **Ativação:** o RStudio lê o menu Addins e as teclas de atalho na inicialização da
#' interface. Após a atualização, reiniciar a sessão R e recarregar a página do RStudio
#' Server no navegador.
#' :::
#'
#' ::: {.callout-warning}
#' **Permissão de escrita:** o arquivo `addins.dcf` fica na biblioteca em que o pacote
#' está instalado. A função exige permissão de escrita nesse arquivo. Em biblioteca
#' compartilhada, o menu Addins passa a refletir o YAML do último usuário que executou
#' a atualização.
#' :::
#'
#' O limite é de `n_shortcut_slot` (30) atalhos, um para cada função de posição.
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(UpdateShortcutsAddin, code = FALSE), "UpdateShortcutsAddin")`
#'
#' @section Funções Chamadas:
#' - [ReadShortcutsYAML()]: leitura e validação dos atalhos.
#' - [FormatShortcutKeys()]: conversão das combinações de teclas para o padrão do
#'   RStudio.
#' - [jsonlite::read_json()] e [jsonlite::write_json()]: leitura e gravação das
#'   associações de teclas.
#' - [cli::cli_abort()] e [cli::cli_alert_success()]: mensagens ao usuário.
#'
#' @param path Texto de comprimento 1 com o caminho do arquivo YAML de atalhos
#'   (padrão: `"~/rstudio-addin-shortcuts.yaml"`).
#'
#' @returns Retorna invisivelmente o `data.frame` de atalhos registrados, com as
#'   colunas `name`, `shortcut`, `command` e `binding`.
#'
#' @seealso [ReadShortcutsYAML()], [RunShortcut()], [RunShortcutSlots]
#'
#' @references
#' RStudio Addins. \url{https://rstudio.github.io/rstudioaddins/}
#'
#' Customizing Keyboard Shortcuts in the RStudio IDE.
#' \url{https://support.posit.co/hc/en-us/articles/206382178}
#'
#' @examples
#' \dontrun{
#' UpdateShortcutsAddin()
#' }
#'
#' @importFrom cli cli_abort cli_alert_success cli_alert_info
#' @importFrom jsonlite read_json write_json
#' @importFrom rlang caller_env %||%
#' @export
UpdateShortcutsAddin <- function(path = "~/rstudio-addin-shortcuts.yaml") {
  # Le e valida os atalhos do arquivo YAML
  shortcuts <- ReadShortcutsYAML(path)
  if (nrow(shortcuts) > n_shortcut_slot) {
    cli::cli_abort(
      "O arquivo {.file {path}} possui {nrow(shortcuts)} atalhos; o limite e {n_shortcut_slot}.",
      call = rlang::caller_env()
    )
  }
  shortcuts$binding <- sprintf("RunShortcut%02d", seq_len(nrow(shortcuts)))

  # Localiza o addins.dcf do pacote instalado e verifica a permissao de escrita
  path_dcf <- system.file("rstudio", "addins.dcf", package = "rstudio.addin.shortcuts", mustWork = TRUE)
  if (file.access(path_dcf, mode = 2L) != 0L) {
    cli::cli_abort("Sem permissao de escrita em {.file {path_dcf}}.", call = rlang::caller_env())
  }

  # Reescreve o addins.dcf: addin de atualizacao seguido de um item por atalho
  addins <- data.frame(
    Name = c("Atualizar atalhos", sprintf("%s [ %s ]", shortcuts$name, shortcuts$shortcut)),
    Description = c(
      "Le o arquivo ~/rstudio-addin-shortcuts.yaml e registra os atalhos no menu Addins.",
      shortcuts$command
    ),
    Binding = c("UpdateShortcutsAddin", shortcuts$binding),
    Interactive = "false",
    stringsAsFactors = FALSE
  )
  write.dcf(addins, file = path_dcf)

  # Define o arquivo de associacao de teclas dos addins na configuracao do RStudio
  dir_config <- Sys.getenv(
    "RSTUDIO_CONFIG_HOME",
    file.path(Sys.getenv("XDG_CONFIG_HOME", "~/.config"), "rstudio")
  )
  path_json <- file.path(dir_config, "keybindings", "addins.json")
  dir.create(dirname(path_json), recursive = TRUE, showWarnings = FALSE)

  # Le as associacoes existentes e descarta as anteriores deste pacote
  keys <- if (file.exists(path_json)) jsonlite::read_json(path_json) else list()
  keys <- keys[!startsWith(names(keys) %||% character(), "rstudio.addin.shortcuts::")]

  # Acrescenta as associacoes atuais e grava o arquivo como objeto JSON
  keys[paste0("rstudio.addin.shortcuts::", shortcuts$binding)] <-
    as.list(FormatShortcutKeys(shortcuts$shortcut))
  jsonlite::write_json(keys, path_json, auto_unbox = TRUE, pretty = TRUE)

  # Informa o resultado e a forma de ativacao
  cli::cli_alert_success("{nrow(shortcuts)} atalho(s) registrado(s) a partir de {.file {path}}.")
  cli::cli_alert_info("Reiniciar a sessao R e recarregar a pagina do RStudio para ativar.")
  invisible(shortcuts)
}
