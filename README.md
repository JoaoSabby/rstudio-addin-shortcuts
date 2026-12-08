# rstudio.addin.shortcuts

Addin do RStudio que registra teclas de atalho declaradas no arquivo
`~/rstudio-addin-shortcuts.yaml`. Cada atalho aparece no menu **Addins** como
`nome [ atalho ]` e é executado pela combinação de teclas informada.

## Instalação

```r
remotes::install_github("JoaoSabby/rstudio-addin-shortcuts")
```

## Arquivo de atalhos

Cada registro tem `name`, `shortcut` e `command`. Vários atalhos são escritos como
itens de lista (iniciados por `-`):

```yaml
- name: Pasta de funções gerais
  shortcut: shift + ctrl + k
  command: rstudioapi::filesPaneNavigate("/soft/bdq/link/ufrgs/gpc.gerais/Funcoes")
- name: Limpar console
  shortcut: ctrl + alt + l
  command: cat("\014")
```

- `shortcut`: teclas separadas por `+` (`ctrl`, `alt`, `shift`, `meta`, letras,
  dígitos, `f1` a `f12`). A ordem e a caixa não importam: `shift + ctrl + k`
  e `Ctrl+Shift+K` são a mesma combinação.
- `name` e `shortcut` não podem se repetir no arquivo.
- `command`: uma ou mais expressões R, avaliadas no ambiente global.
- Limite de 30 atalhos.

## Uso

1. Criar ou editar `~/rstudio-addin-shortcuts.yaml`.
2. Executar o addin **Atualizar atalhos** (ou `rstudio.addin.shortcuts::UpdateShortcutsAddin()`).
3. Reiniciar a sessão R e recarregar a página do RStudio.

Alterar somente o `command` de um atalho dispensa os passos 2 e 3, pois o arquivo é
lido a cada execução.

Os passos 1 e 2 também podem ser feitos por uma chamada a `UpsertShortcut()`, que
inclui o atalho ou, se o `name` já existir, substitui sua combinação de teclas e seu
comando. A expressão de `functionAction` é gravada no YAML sem ser executada:

```r
rstudio.addin.shortcuts::UpsertShortcut(
  name = "Pasta de funções gerais",
  shortcut = "shift + ctrl + k",
  functionAction = rstudioapi::filesPaneNavigate("/soft/bdq/link/ufrgs/gpc.gerais/Funcoes")
)
```

Depois, reiniciar a sessão R e recarregar a página do RStudio.

```mermaid
flowchart LR
  U[UpsertShortcut] --> A
  U --> B
  A[~/rstudio-addin-shortcuts.yaml] --> B[UpdateShortcutsAddin]
  B --> C[addins.dcf do pacote<br/>menu Addins]
  B --> D[keybindings/addins.json<br/>teclas de atalho]
  E[Tecla de atalho] --> F[RunShortcutNN]
  F --> G[RunShortcut]
  G --> A
  G --> H[eval do command]
```

## Observação

O menu Addins é gravado no `addins.dcf` da pasta de instalação do pacote; é preciso
permissão de escrita nela. Em biblioteca compartilhada, o menu reflete o YAML do
último usuário que executou a atualização.
