---
name: capturar-manuais-playwright
description: >-
  Executa os roteiros em docs/FLUXO_USUARIO_LEITOR.md e
  docs/FLUXO_USUARIO_GERENCIA_SUPERINTENDENCIA.md usando o servidor Playwright MCP
  (@playwright/mcp) para capturar todas as telas (FOTO-L01..L15 e FOTO-G01..G16)
  e inserir as imagens diretamente nos respectivos documentos Markdown.
---

# Captura Automatizada dos Manuais com Playwright MCP

Esta skill conecta o servidor MCP `playwright` (`@playwright/mcp@latest`, configurado
via `agy mcp add playwright`) aos dois roteiros ilustrados do **Radar da Inovação**:

1. [docs/FLUXO_USUARIO_LEITOR.md](../../../docs/FLUXO_USUARIO_LEITOR.md) — **15 capturas** (`FOTO-L01` a `FOTO-L15`) salvas em `docs/img/leitor/`
2. [docs/FLUXO_USUARIO_GERENCIA_SUPERINTENDENCIA.md](../../../docs/FLUXO_USUARIO_GERENCIA_SUPERINTENDENCIA.md) — **16 capturas** (`FOTO-G01` a `FOTO-G16`) salvas em `docs/img/gerencia/`

---

## Pré-requisitos Antes de Começar

Solicite ou confirme com o usuário (caso ainda não tenha sido informado):
- **URL da aplicação** (ex.: `http://127.0.0.1:3838` ou URL publicada no Posit Connect).
- **Credenciais de teste para perfil `leitor`** (para `FOTO-L01`..`FOTO-L15`, ou permissão para usar tela de cadastro/e-mail de teste).
- **Credenciais de teste para perfil `diretoria` ou `superintendencia`** (para `FOTO-G01`..`FOTO-G16`).
- Se deseja **mascarar o e-mail** exibido em `.user-header-email` antes das capturas.

Confirme também que as ferramentas `mcp_playwright_*` (ou equivalente injetado pelo servidor `playwright`) estão ativas nesta sessão (`browser_navigate`, `browser_snapshot`, `browser_click`, `browser_type`, `browser_evaluate`, `browser_wait_for`, `browser_take_screenshot`, `browser_close`).

---

## Regras de Execução no Radar da Inovação (Shiny + Bootstrap 5)

1. **Parâmetros obrigatórios de captura (`browser_take_screenshot`):**
   - Sempre passe `filename` relativo à raiz do workspace:
     - Perfil Leitor: `docs/img/leitor/FOTO-L01.png` ... `docs/img/leitor/FOTO-L15.png`
     - Perfil Gerência/Superintendência: `docs/img/gerencia/FOTO-G01.png` ... `docs/img/gerencia/FOTO-G16.png`
   - Sempre passe `scale: "css"`.
   - Não omita `filename`, para que o Playwright MCP não grave imagens genéricas em `.playwright-mcp/`.

2. **Estabilização antes de cada foto:**
   - Após `browser_navigate` ou login, aguarde `#auth_overlay_root` ficar oculto (`body.authenticated` aplicado) e `#header_status` exibir o selo do perfil esperado (`Leitor`, `Diretoria` ou `Superintendência`).
   - Antes de capturar qualquer tabela (`#results_table`, `#digital_results_table`, `#sertao_results_table`, `#funders_table`, `#saved_searches_table`, `#logs_table`, `#user_access_logs_table`), use `browser_wait_for` ou `browser_evaluate` para garantir que nenhum elemento possua a classe `.recalculating` e que `table.dataTable tbody tr` já esteja renderizado.

3. **Campos `selectizeInput` na barra lateral:**
   - Os seletores `#filter_campus`, `#filter_funder`, `#filter_status` e `#filter_type` são encapsulados por Selectize.js.
   - Interaja clicando no `.selectize-input` adjacente (via `browser_snapshot` / `browser_click`) ou definindo o valor via `browser_evaluate` com `$('#filter_status')[0].selectize.setValue(['aberto'])`.

4. **Cuidados de segurança em ações destrutivas ou demoradas:**
   - **`FOTO-L15` e `FOTO-G16` (Alterar Senha):** abra o modal `#btn_header_change_password`, capture a tela e clique em **`Cancelar`** (`#btn_modal_cancel_recovery`) para não alterar a senha da conta de teste.
   - **`FOTO-G12` e `FOTO-G13` (`Atualizar base`):** capture o modal de configuração (`FOTO-G12`). Só dispare `Executar coleta` (`FOTO-G13`) se autorizado e preferencialmente selecionando 1 fonte rápida com `Usar IA para enriquecimento` desmarcado caso não deseje aguardar toda a fila.
   - **Privacidade:** se o usuário pedir para ocultar e-mails reais, execute via `browser_evaluate`:
     ```js
     document.querySelectorAll('.user-header-email').forEach(el => {
       el.textContent = 'usuario.exemplo@fieb.org.br';
     });
     ```

---

## Inserção Automática das Fotos nos Documentos

Em [docs/FLUXO_USUARIO_LEITOR.md](../../../docs/FLUXO_USUARIO_LEITOR.md) e [docs/FLUXO_USUARIO_GERENCIA_SUPERINTENDENCIA.md](../../../docs/FLUXO_USUARIO_GERENCIA_SUPERINTENDENCIA.md), cada etapa fotográfica possui uma âncora HTML dedicada no formato:

```html
<!-- PLAYWRIGHT_MCP_FOTO: FOTO-L01 | arquivo: img/leitor/FOTO-L01.png -->
```

Após capturar a imagem em `docs/img/leitor/FOTO-L01.png` (ou `docs/img/gerencia/FOTO-G01.png`) e confirmar que o arquivo PNG foi gravado com tamanho válido:

1. Edite o documento correspondente substituindo a linha de âncora pela referência de imagem Markdown (ou mantendo a legenda descritiva da etapa):

```markdown
![FOTO-L01 — Tela de Login Inicial](img/leitor/FOTO-L01.png)
```

2. Como os arquivos Markdown ficam em `docs/`, os caminhos relativos `img/leitor/FOTO-Lxx.png` e `img/gerencia/FOTO-Gxx.png` resolvem diretamente para `docs/img/...`.
3. Ao finalizar todas as capturas de um documento, revise se restou alguma âncora `<!-- PLAYWRIGHT_MCP_FOTO: ... -->` pendente e encerre a sessão com `browser_close`.
