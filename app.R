# Configura biblioteca local para contornar problemas de permissões de escrita globais
local_libs <- file.path(getwd(), "R_libs")
if (!dir.exists(local_libs)) dir.create(local_libs, showWarnings = FALSE)
.libPaths(c(local_libs, .libPaths()))

required_packages <- c(
  "shiny", "bslib", "DT", "dplyr", "tidyr", "purrr", "stringr", "stringi", "lubridate",
  "ggplot2", "plotly", "DBI", "RSQLite", "jsonlite", "digest", "htmltools",
  "rvest", "xml2", "httr", "httr2", "tibble", "tools", "readr", "writexl", "janitor",
  "glue", "progress", "pdftools", "polite", "callr", "shinycssloaders",
  "base64enc"
)

# RPostgres só é exigido quando há banco em nuvem configurado (DATABASE_URL);
# no ambiente local sem a variável, o app segue no SQLite sem depender de libpq.
if (nzchar(Sys.getenv("DATABASE_URL"))) {
  required_packages <- c(required_packages, "RPostgres")
}

install_missing_packages <- function(pkgs) {
  if (length(pkgs) == 0) return(invisible(TRUE))

  repos <- getOption("repos")
  if (is.null(repos) || identical(unname(repos[["CRAN"]]), "@CRAN@") || is.na(repos[["CRAN"]])) {
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  }

  message("Instalando pacotes ausentes em R_libs: ", paste(pkgs, collapse = ", "))

  for (pkg in pkgs) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      tryCatch(
        install.packages(pkg, dependencies = TRUE, lib = local_libs),
        error = function(e) {
          message(sprintf("Falha ao instalar o pacote '%s': %s", pkg, e$message))
        }
      )
    }
  }

  invisible(TRUE)
}

is_posit_connect <- nzchar(Sys.getenv("CONNECT_SERVER")) || nzchar(Sys.getenv("CONNECT_API_KEY"))
if (!is_posit_connect) {
  missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages) > 0) {
    install_missing_packages(missing_packages)
  }
}


missing_after_install <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_after_install) > 0) {
  stop(
    sprintf(
      paste0(
        "Não foi possível carregar/instalar todos os pacotes necessários. ",
        "Instale manualmente e tente novamente: %s"
      ),
      paste(missing_after_install, collapse = ", ")
    ),
    call. = FALSE
  )
}

# Carregamento explícito de cada pacote exigido.
# Não usar apenas lapply(required_packages, library, character.only = TRUE):
# a descoberta de dependências do rsconnect/renv (que gera o manifest.json
# usado pelo Posit Connect Cloud) não detecta pacotes carregados só por
# nome dinâmico. Foi isso que deixou DT, tidyr, ggplot2, plotly, readr,
# writexl, janitor, progress, pdftools e shinycssloaders fora do
# manifest.json e derrubou o deploy com "pacotes necessários" ausentes.
# Ao adicionar um pacote em required_packages, adicione também o
# library() correspondente aqui e regenere o manifest.json
# (rsconnect::writeManifest()) antes de publicar.
library(janitor)
library(polite)
library(shiny)
library(bslib)
library(DT)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(stringi)
library(lubridate)
library(ggplot2)
library(plotly)
library(DBI)
library(RSQLite)
library(jsonlite)
library(digest)
library(htmltools)
library(rvest)
library(xml2)
library(httr)
library(httr2)
library(tibble)
library(tools)
library(readr)
library(writexl)
library(glue)
library(progress)
library(pdftools)
library(callr)
library(shinycssloaders)
library(base64enc)
if ("RPostgres" %in% required_packages) {
  library(RPostgres)
}
# callr::r_bg() é usado para execução em background (sem future)
.GlobalEnv$.global_scraping_active <- FALSE

get_app_dir <- function() {
  ofiles <- character(0)
  for (i in rev(seq_len(sys.nframe()))) {
    fr <- sys.frame(i)
    if (exists("ofile", envir = fr, inherits = FALSE)) {
      candidate <- get("ofile", envir = fr, inherits = FALSE)
      if (is.character(candidate) && length(candidate) == 1 && nzchar(candidate)) {
        ofiles <- c(ofiles, candidate)
      }
    }
  }
  if (length(ofiles) > 0) {
    return(dirname(normalizePath(ofiles[[1]], winslash = "/", mustWork = FALSE)))
  }
  if (file.exists(file.path(getwd(), "app.R"))) {
    return(normalizePath(getwd(), winslash = "/", mustWork = FALSE))
  }
  normalizePath(getwd(), winslash = "/", mustWork = FALSE)
}

app_dir <- get_app_dir()
app_file <- function(...) file.path(app_dir, ...)

if (!exists("ensure_dir", mode = "function")) {
  ensure_dir <- function(path) {
    if (is.null(path) || !nzchar(path)) return(invisible(FALSE))
    if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
    invisible(dir.exists(path))
  }
}

safe_source <- function(path) {
  full_path <- app_file(path)
  out <- try(source(full_path, local = parent.frame(), encoding = "UTF-8"), silent = TRUE)
  if (inherits(out, "try-error")) {
    warning(sprintf("Não foi possível carregar %s. O app seguirá com fallbacks quando possível.", full_path), call. = FALSE)
  }
  invisible(out)
}

# Fonte única de verdade dos módulos exigidos pelo pipeline de coleta.
# O job background (callr::r_bg) DEVE carregar exatamente esta lista —
# omitir módulos aqui faz coletores quebrarem com "could not find function"
# (ex.: status_today de helpers_status.R), mascarado como "Resultado vazio".
COLLECTOR_HELPER_FILES <- c(
  "R/helpers_utils.R",
  "R/helpers_db.R",
  "R/helpers_status.R",
  "R/helpers_validation.R",
  "R/helpers_schedule.R",
  "R/helpers_text.R",
  "R/helpers_ai.R",
  "R/helpers_collect.R",
  "R/helpers_sources_br.R",
  "R/helpers_sources_br_federal.R",
  "R/helpers_sanitize.R"
)

safe_source("R/helpers_utils.R")
safe_source("R/helpers_db.R")
safe_source("R/helpers_text.R")
safe_source("R/helpers_status.R")
safe_source("R/helpers_ai.R")
safe_source("R/helpers_recommend.R")
safe_source("R/helpers_validation.R")
safe_source("R/helpers_schedule.R")
safe_source("R/helpers_collect.R")
safe_source("R/helpers_sources_br.R")
safe_source("R/helpers_sources_br_federal.R")
safe_source("R/helpers_sanitize.R")
safe_source("R/helpers_export.R")
safe_source("R/helpers_auth.R")
safe_source("R/helpers_reports.R")
safe_source("R/helpers_ui_v12.R")
safe_source("R/helpers_report.R")
safe_source("R/helpers_auto_scheduler.R")
safe_source("R/helpers_docx.R")

# Registra a pasta logos como recurso estático do Shiny
shiny::addResourcePath("logos", app_file("logos"))

db_path <- app_file("funding_intelligence.sqlite")
export_dir <- app_file("data_exports")
log_path <- app_file("logs", "funding_collection.log")
ensure_dir(export_dir)
ensure_dir(dirname(log_path))

# Inicializa o banco: PostgreSQL via DATABASE_URL (nuvem) ou SQLite local
try(init_database(db_path), silent = TRUE)
conn <- tryCatch(
  conectar_banco(db_path),
  error = function(e) {
    message("[DB] Falha ao conectar: ", conditionMessage(e))
    NULL
  }
)
onStop(function() {
  if (!is.null(conn) && DBI::dbIsValid(conn)) DBI::dbDisconnect(conn)
})

# Inicializa o daemon interno de coleta semanal autônoma (executa no Posit Connect)
tryCatch({
  init_auto_scheduler_daemon(check_interval_sec = 600)
}, error = function(e) {
  message("[Agendador] Falha ao iniciar daemon: ", e$message)
})

# Rodar testes automaticamente no startup (se configurado)
if (identical(Sys.getenv("RUN_STARTUP_TESTS"), "true") && requireNamespace("testthat", quietly = TRUE)) {
  tryCatch({
    test_dir <- file.path(getwd(), "tests", "testthat")
    if (dir.exists(test_dir)) {
      test_results <- testthat::test_dir(test_dir, reporter = "summary")
      n_failed <- sum(vapply(test_results, function(r) r$failed, integer(1)) > 0)
      if (n_failed > 0) {
        warning(sprintf("Startup tests: %d teste(s) falhou(s)", n_failed))
      } else {
        message("Startup tests: todos os testes passaram")
      }
    }
  }, error = function(e) {
    message(sprintf("Startup tests: erro ao executar testes - %s", e$message))
  })
}

build_v12_sidebar <- function() {
  curr_year <- as.integer(format(Sys.Date(), "%Y"))
  max_year <- max(2027L, curr_year + 1L)
  year_vals <- as.character(seq(2020L, max_year))
  year_choices <- c("Ano" = "todos", stats::setNames(year_vals, year_vals))
  month_choices <- c(
    "Mês" = "todos",
    "Janeiro" = "1", "Fevereiro" = "2", "Março" = "3", "Abril" = "4",
    "Maio" = "5", "Junho" = "6", "Julho" = "7", "Agosto" = "8",
    "Setembro" = "9", "Outubro" = "10", "Novembro" = "11", "Dezembro" = "12"
  )
  eco_choices <- c("Todo o ecossistema" = "", stats::setNames(ECO_ORDER, vapply(ECO_ORDER, unit_display_name, character(1))))
  cat_pesq_choices <- c(
    "Todas" = "",
    "Financiamento de atividades acadêmicas",
    "Colaboração internacional em projetos de pesquisa",
    "Contratação de serviço"
  )

  tags$aside(
    class = "side",
    tags$div(
      class = "sh",
      tags$h4(tags$i(class = "fa-solid fa-sliders"), "Filtros"),
      tags$button(type = "button", class = "cl", id = "colF", title = "Recolher filtros", "\u2039")
    ),
    tags$label(`for` = "filter_campus", "Ecossistema SENAI CIMATEC"),
    selectInput("filter_campus", NULL, choices = eco_choices, selected = "", selectize = FALSE),
    tags$label(`for` = "filter_funder", "Instituição financiadora"),
    selectInput("filter_funder", NULL, choices = c("Todas as instituições" = ""), selected = "", selectize = FALSE),
    tags$label(`for` = "filter_status", "Situação da oportunidade"),
    selectInput(
      "filter_status",
      NULL,
      choices = c(
        "Todas as situações" = "",
        "Aberto" = "aberto",
        "Encerrado" = "encerrado",
        "Desconhecido" = "desconhecido"
      ),
      selected = "aberto",
      selectize = FALSE
    ),
    tags$label(`for` = "filter_type", "Categoria da oportunidade"),
    selectInput("filter_type", NULL, choices = c("Todas as categorias" = ""), selected = "", selectize = FALSE),
    tags$label(
      `for` = "filter_cat_pesq",
      "Categoria de pesquisa ",
      actionLink("v12_goto_cat_tip", "i", class = "help hs", title = "Ver ou criar categorias em Administração · Categorias", `data-t` = "Ver ou criar categorias em Administração · Categorias")
    ),
    selectInput("filter_cat_pesq", NULL, choices = cat_pesq_choices, selected = "", selectize = FALSE),
    tags$label("Período"),
    tags$div(
      class = "two",
      selectInput("filter_period_month", NULL, choices = month_choices, selected = "todos", selectize = FALSE),
      selectInput("filter_period_year", NULL, choices = year_choices, selected = "todos", selectize = FALSE)
    ),
    tags$div(
      class = "btns",
      actionButton("btn_clear_filters", "Limpar filtros", class = "b", icon = icon("rotate-left"))
    )
  )
}

build_v12_sub_op_buttons <- function() {
  unit_btns <- lapply(ECO_ORDER, function(u) {
    tone <- UNIT_META[[u]]$tone
    tags$button(
      type = "button",
      `data-v12-sub` = paste0("c:", u),
      `data-v12-parent` = "op",
      `data-v12-unit` = u,
      style = sprintf("--tone:%s;--tone-bg:%s1f", tone, tone),
      tags$span(class = "tn"),
      HTML(unit_icon_html(u)),
      unit_display_name(u, for_subtab = TRUE)
    )
  })
  c(
    list(
      tags$button(
        type = "button",
        class = "on",
        `data-v12-sub` = "op",
        `data-v12-parent` = "op",
        tags$i(class = "fa-solid fa-layer-group", style = "color:#0b2a5b"),
        "Todas"
      )
    ),
    unit_btns
  )
}

ui <- bslib::page_fluid(
  title = "RADAR DA INOVAÇÃO · Plataforma piloto de prospecção de oportunidades de financiamento de atividades acadêmicas e de colaboração internacional em projetos de pesquisa para o ecossistema SENAI CIMATEC.",
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#0047B6", secondary = "#0b2a5b"),
  padding = 0,
  tags$head(
    tags$meta(charset = "utf-8"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1.0"),
    tags$meta(`http-equiv` = "Cache-Control", content = "no-cache, no-store, must-revalidate"),
    tags$meta(`http-equiv` = "Pragma", content = "no-cache"),
    tags$meta(`http-equiv` = "Expires", content = "0"),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=Montserrat:wght@700;800&display=swap"),
    tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.5.1/css/all.min.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = paste0("styles.css?v=", as.integer(Sys.time()))),
    tags$link(rel = "stylesheet", type = "text/css", href = paste0("radar_ui.css?v=", as.integer(Sys.time()))),
    tags$script(src = paste0("auth.js?v=", as.integer(Sys.time()))),
    tags$script(src = paste0("radar_ui.js?v=", as.integer(Sys.time())))
  ),

  render_login_overlay(),

  tags$div(
    id = "app_shell_root",
    class = "is-vg",

    # Cabeçalho único fixo
    tags$header(
      class = "top",
      tags$div(
        class = "brand",
        tags$img(class = "lgc", src = "unit_logos/senai_cimatec.webp", alt = "SENAI CIMATEC"),
        tags$span(class = "vbar"),
        tags$span(class = "nei", "Núcleo de", tags$br(), "Economia Industrial"),
        tags$span(class = "vbar"),
        tags$img(class = "lgr", src = "radar_inovacao_logo.svg", alt = "Radar da Inovação")
      ),
      tags$div(
        class = "tl",
        id = "tl",
        tags$button(type = "button", class = "on", `data-v12-main` = "vg", `data-v12-default-sub` = "vg", tags$i(class = "fa-solid fa-compass"), "Visão Geral"),
        tags$button(type = "button", `data-v12-main` = "op", `data-v12-default-sub` = "op", tags$i(class = "fa-solid fa-list"), "Oportunidades"),
        tags$button(type = "button", `data-v12-main` = "fin", `data-v12-default-sub` = "fin", tags$i(class = "fa-solid fa-building-columns"), "Financiadores"),
        tags$button(type = "button", `data-v12-main` = "adm", `data-v12-default-sub` = "bs", tags$i(class = "fa-solid fa-sliders"), "Administração")
      ),
      tags$div(
        class = "tr",
        uiOutput("v12_user_badge_ui"),
        tags$button(type = "button", class = "hl2", id = "bHelp", tags$span(class = "q", "?"), "Ajuda"),
        actionButton("btn_header_logout", "Sair", class = "out-btn")
      ),
      tags$div(
        class = "helpm",
        id = "helpm",
        tags$h4("Como usar o Radar da Inovação"),
        tags$ul(
          tags$li(tags$b("Só as abertas vêm ligadas."), " Para ver encerradas ou sem data, mude Situação nos filtros laterais."),
          tags$li(tags$b("Busca rápida"), " aceita termos simples ou OR / AND, ex.: ", tags$code("(aeroespacial OR satélite) AND bolsa"), "."),
          tags$li(tags$b("Sub-abas do CIMATEC:"), " clique em um campus ou unidade para ver aderência e eixos específicos."),
          tags$li(tags$b("Clique no prazo próximo"), " ou em ", tags$b("Consultar"), " para abrir o edital sem perder os filtros."),
          tags$li(tags$b("Acompanhar ★"), " marca oportunidades de interesse e agrupa no botão Acompanhadas.")
        ),
        tags$div(
          style = "display:flex;justify-content:flex-end;gap:8px",
          downloadButton("btn_download_user_manual", label = tagList(icon("download"), " Baixar manual do usuário"), class = "b sm")
        )
      )
    ),

    # Área principal (sidebar lateral + conteúdo)
    tags$div(
      class = "wrap nos",
      id = "wrap",
      build_v12_sidebar(),

      tags$main(
        class = "cnt",

        # Bloco de busca (visível em Oportunidades)
        tags$div(
          class = "box",
          id = "sbox",
          style = "display:none",
          tags$div(
            class = "srow",
            tags$div(
              tags$label(
                `for` = "search_query",
                "Buscar oportunidades",
                tags$span(class = "help", `data-t` = "Dicas: use termos simples, aspas para expressão exata, ou operadores OR e AND. Ex.: (hidrogênio OR amônia) AND edital.", "?")
              ),
              tags$div(
                class = "qrow",
                textInput("search_query", NULL, value = "", placeholder = "Ex.: (aeroespacial OR satélite) OR (hidrogênio verde OR bolsa de pesquisa OR doutorado)"),
                actionButton("btn_search", "Buscar", class = "b p", icon = icon("magnifying-glass")),
                actionButton("btn_clear_search", "Limpar busca", class = "b", icon = icon("eraser"))
              )
            ),
            tags$div(
              tags$label(`for` = "region_filter", "Abrangência geográfica"),
              selectInput(
                "region_filter",
                NULL,
                choices = c(
                  "Todas" = "",
                  "Bahia · Brasil" = "BA",
                  "Brasil" = "BR",
                  "Internacional" = "INT"
                ),
                selected = "",
                selectize = FALSE
              )
            )
          ),
          tags$div(
            class = "btns",
            tags$button(type = "button", class = "b openf", id = "openF", tags$i(class = "fa-solid fa-sliders"), "Filtros"),
            tags$button(type = "button", class = "b", id = "bAdv", tags$i(class = "fa-solid fa-sliders"), "Filtros avançados"),
            actionButton("btn_save_search", "Salvar busca", class = "b", icon = icon("bookmark")),
            uiOutput("v12_track_btn_ui", inline = TRUE)
          ),
          tags$div(
            class = "adv",
            id = "adv_box",
            tags$div(class = "hd", "Filtros avançados"),
            tags$div(
              style = "font-size:12px;color:#6b7280;margin-bottom:8px",
              "Na mesma linha os termos são combinados com OU. Entre linhas, escolha E ou OU."
            ),
            tags$div(id = "arows"),
            tags$button(type = "button", class = "b sm", id = "addAdvRow", style = "margin-top:4px", tags$i(class = "fa-solid fa-plus"), "Adicionar critério"),
            tags$div(
              class = "ao2",
              tags$div(
                tags$label(`for` = "aPrazo", "Prazo de inscrição"),
                tags$select(
                  id = "aPrazo",
                  tags$option(value = "", "Qualquer prazo"),
                  tags$option(value = "15", "Nos próximos 15 dias"),
                  tags$option(value = "30", "Nos próximos 30 dias"),
                  tags$option(value = "60", "Nos próximos 60 dias"),
                  tags$option(value = "per", "Escolher período")
                )
              ),
              tags$div(
                class = "per",
                id = "aPer",
                tags$div(tags$label(`for` = "aDe", "De"), tags$input(id = "aDe", type = "date")),
                tags$div(tags$label(`for` = "aAte", "Até"), tags$input(id = "aAte", type = "date"))
              )
            ),
            tags$div(
              class = "btns",
              tags$button(type = "button", class = "b p sm", id = "advApply", "Aplicar filtros"),
              tags$button(type = "button", class = "b sm", id = "advClear", "Limpar")
            )
          )
        ),

        # 5 KPIs Oportunidades
        tags$div(class = "cards", id = "kpis", style = "display:none", uiOutput("v12_op_kpis_ui")),

        # 5 KPIs Financiadores
        tags$div(class = "cards", id = "kpisF", style = "display:none", uiOutput("v12_fin_kpis_ui")),

        # Abas e Painéis
        tags$div(
          class = "tabs",
          tags$div(class = "sub", id = "sub-op", build_v12_sub_op_buttons()),
          tags$div(
            class = "sub",
            id = "sub-adm",
            tags$button(type = "button", class = "on", `data-v12-sub` = "bs", `data-v12-parent` = "adm", tags$i(class = "fa-solid fa-bookmark"), "Buscas salvas"),
            tags$button(type = "button", `data-v12-sub` = "crit", `data-v12-parent` = "adm", tags$i(class = "fa-solid fa-gauge-high"), "Critérios de aderência"),
            tags$button(type = "button", `data-v12-sub` = "cat", `data-v12-parent` = "adm", tags$i(class = "fa-solid fa-tags"), "Categorias"),
            tags$button(type = "button", `data-v12-sub` = "pwd", `data-v12-parent` = "adm", tags$i(class = "fa-solid fa-key"), "Alterar senha"),
            tags$button(type = "button", `data-v12-sub` = "col", `data-v12-parent` = "adm", `data-rbac` = "dir", style = "display:none", tags$i(class = "fa-solid fa-arrows-rotate"), "Coleta & Fontes Monitoradas"),
            tags$button(type = "button", `data-v12-sub` = "log", `data-v12-parent` = "adm", `data-rbac` = "dir", style = "display:none", tags$i(class = "fa-solid fa-shield-halved"), "Logs & Auditoria"),
            tags$button(type = "button", `data-v12-sub` = "dev", `data-v12-parent` = "adm", `data-rbac` = "dev", style = "display:none", tags$i(class = "fa-solid fa-user-shield"), "Painel do Desenvolvedor")
          ),

          # Painel Visão Geral
          tags$div(
            class = "pane on",
            id = "p-vg",
            shinycssloaders::withSpinner(uiOutput("v12_hero_ui"), type = 6, color = "#0047B6", proxy.height = "260px"),
            uiOutput("v12_ticker_ui"),
            tags$div(
              class = "cs vgr",
              tags$div(
                class = "hd2",
                tags$div(
                  tags$div(class = "eb2", "PANORAMA VISUAL · CHAMADAS ABERTAS"),
                  tags$h3("RADAR DE ", tags$span("OPORTUNIDADES"), " DO ECOSSISTEMA SENAI CIMATEC")
                )
              ),
              tags$p(
                class = "nar",
                "Cada ponto no radar é uma chamada aberta aderente a um campus ou unidade: quanto mais perto do centro, mais próximo o prazo limite. Passe o mouse sobre um ponto para ver os detalhes ou clique na unidade para explorar seus editais."
              ),
              tags$div(
                class = "g2c",
                tags$div(
                  class = "cc",
                  tags$div(
                    class = "rhd",
                    tags$h4("Radar de oportunidades"),
                    tags$div(
                      class = "rsel",
                      tags$i(class = "fa-solid fa-clock"),
                      selectInput(
                        "v12_radar_band_sel",
                        NULL,
                        choices = c(
                          "Todos os prazos" = "",
                          "Urgente · menos de 15 dias" = "u",
                          "Próximo · 15 a 45 dias" = "m",
                          "Planejável · mais de 45 dias" = "l"
                        ),
                        selected = "",
                        selectize = FALSE
                      )
                    ),
                    actionLink("v12_radar_clear", "Limpar filtros", class = "rclr")
                  ),
                  tags$div(class = "sb", "Distância do centro: prazo limite · cor: urgência · forma: abrangência · anéis em 14, 30 e 60 dias"),
                  tags$div(
                    class = "radw",
                    id = "radw",
                    tags$div(class = "rin", id = "rin", shinycssloaders::withSpinner(uiOutput("v12_radar_svg_ui"), type = 6, color = "#0047B6", proxy.height = "360px")),
                    tags$div(class = "rtip", id = "rtip")
                  ),
                  tags$div(
                    class = "rleg",
                    tags$span(class = "lgp", `data-rp` = "u", tags$i(class = "d", style = "background:#ff9f43"), "Urgente (< 15 d)"),
                    tags$span(class = "lgp", `data-rp` = "m", tags$i(class = "d", style = "background:#2aa8f2"), "Próximo (15 a 45 d)"),
                    tags$span(class = "lgp", `data-rp` = "l", tags$i(class = "d", style = "background:#3ecf8e"), "Planejável (> 45 d)"),
                    tags$span(class = "lgp", `data-ra` = "BA", "▲ Bahia"),
                    tags$span(class = "lgp", `data-ra` = "BR", "● Brasil"),
                    tags$span(class = "lgp", `data-ra` = "INT", "■ Internacional")
                  ),
                  tags$div(
                    class = "note",
                    style = "text-align:center;margin-top:6px",
                    "Passe o mouse sobre os pontos para ver detalhes ou na legenda para filtrar; clique para abrir a chamada. O filtro de prazo acima coordena com a lista ao lado."
                  )
                ),
                tags$div(
                  class = "cc",
                  tags$h4(
                    tags$span("Chamadas abertas"),
                    actionLink("v12_chamadas_ver_todas", "Ver todas →")
                  ),
                  tags$div(class = "sb", "Clique para abrir detalhes · ordenadas pelo prazo mais próximo"),
                  tags$div(id = "dest", shinycssloaders::withSpinner(uiOutput("v12_chamadas_ui"), type = 6, color = "#0047B6", proxy.height = "360px")),
                  tags$div(class = "note", "Exclui contratações de serviço e chamadas com restrição de elegibilidade ao CIMATEC.")
                )
              )
            ),
            tags$div(
              class = "bol0",
              tags$div(class = "bolh", tags$i(class = "fa-solid fa-newspaper"), "BOLETINS & RELATÓRIOS INSTITUCIONAIS"),
              tags$div(
                class = "bolw",
                tags$div(
                  class = "bolt",
                  tags$button(type = "button", id = "bt_sem", `data-bt-toggle` = "sem", tags$i(class = "fa-solid fa-file-lines"), "Boletim Semanal (Segunda-feira)"),
                  tags$button(type = "button", id = "bt_men", `data-bt-toggle` = "men", tags$i(class = "fa-solid fa-chart-column"), "Revisão Mensal (Dia 1º do Mês)")
                ),
                tags$div(
                  class = "bpanel",
                  id = "bp-sem",
                  tags$div(
                    class = "bin",
                    tags$div(
                      class = "binh",
                      tags$div(
                        tags$h5("Boletim Semanal de Oportunidades (Últimos 7 dias)"),
                        tags$div(class = "sd", "Editais e chamadas identificadas ou atualizadas desde a segunda-feira anterior.")
                      ),
                      tags$div(
                        class = "no-print",
                        style = "display:flex;gap:6px;flex-wrap:wrap",
                        actionButton("btn_generate_weekly", "Atualizar Boletim", class = "bb1", icon = icon("rotate")),
                        downloadButton("btn_dl_weekly_html", "Baixar HTML", class = "bb2"),
                        downloadButton("btn_dl_weekly_md", "Baixar Markdown", class = "bb3")
                      )
                    ),
                    uiOutput("weekly_bulletin_preview_ui")
                  )
                ),
                tags$div(
                  class = "bpanel",
                  id = "bp-men",
                  tags$div(
                    class = "bin",
                    tags$div(
                      class = "binh",
                      tags$div(
                        tags$h5("Revisão Mensal de Oportunidades (Dia 1º do Mês)"),
                        tags$div(class = "sd", "Consolidado das chamadas abertas com prazo no mês e aderentes por unidade.")
                      ),
                      tags$div(
                        class = "no-print",
                        style = "display:flex;gap:6px;flex-wrap:wrap",
                        actionButton("btn_generate_monthly", "Atualizar Boletim", class = "bb1", icon = icon("rotate")),
                        downloadButton("btn_dl_monthly_html", "Baixar HTML", class = "bb2"),
                        downloadButton("btn_dl_monthly_md", "Baixar Markdown", class = "bb3")
                      )
                    ),
                    uiOutput("monthly_review_preview_ui")
                  )
                )
              )
            )
          ),

          # Painel Oportunidades -> Todas
          tags$div(
            class = "pane",
            id = "p-op",
            tags$div(
              class = "dt-top",
              style = "display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:10px;margin:6px 0 12px",
              tags$div(
                style = "display:flex;gap:6px;align-items:center;flex-wrap:wrap",
                tags$span(style = "font-weight:700;color:#4b5563;font-size:11.5px;text-transform:uppercase", "Exportar"),
                actionButton("v12_exp_op_csv", "CSV", class = "b sm", icon = icon("file-csv")),
                actionButton("v12_exp_op_pdf", "PDF", class = "b sm", icon = icon("file-pdf")),
                actionButton("v12_exp_op_doc", "Word", class = "b sm", icon = icon("file-word"))
              ),
              tags$span(class = "leg", "Prazo próximo (< 15 dias) · Aderência: Baixa (<30%) · Média (30-54%) · Alta (55-74%) · Muito alta (>=75%) · Luzes: laranja <15d, azul 15-45d, verde >45d, cinza sem prazo")
            ),
            shinycssloaders::withSpinner(DTOutput("results_table"), type = 6, color = "#0047B6")
          ),

          # Painel Unidade do Ecossistema (dinâmico por unidade selecionada)
          tags$div(
            class = "pane",
            id = "p-campus",
            uiOutput("v12_unit_banner_ui"),
            tags$div(
              style = "display:grid;grid-template-columns:1fr 1fr;gap:12px;margin-top:14px",
              tags$div(
                tags$label(`for` = "v12_unit_eixo", class = "fl", uiOutput("v12_unit_eixo_label_ui", inline = TRUE)),
                tags$input(id = "v12_unit_eixo", class = "inp form-control", list = "cEixoDL", placeholder = "Todos os eixos (digite ou escolha)"),
                uiOutput("v12_unit_eixo_dl_ui")
              ),
              tags$div(
                tags$label(`for` = "v12_unit_level", class = "fl", "Nível de Aderência"),
                selectInput(
                  "v12_unit_level",
                  NULL,
                  choices = c(
                    "Média ou superior" = "ms",
                    "Todos os níveis" = "",
                    "Muito alta" = "Muito alta",
                    "Alta" = "Alta",
                    "Média" = "Média",
                    "Baixa" = "Baixa"
                  ),
                  selected = "ms",
                  selectize = FALSE
                )
              )
            ),
            tags$div(
              style = "display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:10px;margin:16px 0 8px",
              tags$h3(style = "margin:0;color:#0b2a5b;font-size:16px;font-weight:700", uiOutput("v12_unit_table_title_ui", inline = TRUE)),
              tags$div(
                style = "display:flex;gap:6px;align-items:center",
                tags$span(style = "font-weight:700;color:#4b5563;font-size:11.5px;text-transform:uppercase", "Exportar"),
                actionButton("v12_exp_unit_csv", "CSV", class = "b sm", icon = icon("file-csv")),
                actionButton("v12_exp_unit_pdf", "PDF", class = "b sm", icon = icon("file-pdf")),
                actionButton("v12_exp_unit_doc", "Word", class = "b sm", icon = icon("file-word"))
              )
            ),
            shinycssloaders::withSpinner(DTOutput("v12_unit_table"), type = 6, color = "#0047B6"),
            uiOutput("v12_unit_empty_note_ui")
          ),

          # Painel Financiadores
          tags$div(
            class = "pane",
            id = "p-fin",
            tags$div(
              class = "ctitle",
              tags$div(
                tags$h2(tags$i(class = "fa-solid fa-building-columns"), "Financiadores"),
                tags$p("Panorama por instituição nas chamadas abertas")
              )
            ),
            uiOutput("v12_fin_bar_ui"),
            shinycssloaders::withSpinner(uiOutput("v12_fin_content_ui"), type = 6, color = "#0047B6", proxy.height = "220px"),
            tags$div(class = "note", "Chamadas em que o financiador não lista o CIMATEC entre os proponentes aceitos aparecem fora do total de elegíveis; contratações de serviço permanecem nos totais por instituição.")
          ),

          # Administração -> Buscas salvas
          tags$div(
            class = "pane",
            id = "p-bs",
            tags$div(
              class = "ctitle",
              style = "margin-bottom:14px",
              tags$div(
                tags$h2(tags$i(class = "fa-solid fa-bookmark"), "Buscas salvas"),
                tags$p("Consultas de aderência monitoradas pelo ecossistema e buscas salvas na plataforma.")
              )
            ),
            DTOutput("saved_searches_table")
          ),

          # Administração -> Critérios de aderência
          tags$div(
            class = "pane",
            id = "p-crit",
            tags$div(
              class = "ctitle",
              style = "margin-bottom:12px",
              tags$div(
                tags$h2(tags$i(class = "fa-solid fa-gauge-high"), "Critérios de aderência"),
                tags$p("Como a plataforma calcula os percentuais (0 a 100%) e distribui os editais pelas unidades do SENAI CIMATEC.")
              )
            ),
            tags$div(
              class = "crit",
              tags$div(style = "background:#f3f4f6", tags$b("Baixa (< 30%)"), "Sem termos de aderência suficientes para priorização imediata."),
              tags$div(style = "background:#eef3fc", tags$b("Média (30% a 54%)"), "Aderência temática parcial ou institucional compatível."),
              tags$div(style = "background:#dde7f8", tags$b("Alta (55% a 74%)"), "Forte alinhamento com eixos estratégicos e atuação das unidades."),
              tags$div(style = "background:#0b2a5b;color:#fff", tags$b("Muito alta (≥ 75%)"), "Alinhamento máximo de tema, modalidade e elegibilidade.")
            ),
            DTOutput("v12_criteria_table")
          ),

          # Administração -> Categorias
          tags$div(
            class = "pane",
            id = "p-cat",
            tags$div(
              class = "ctitle",
              style = "margin-bottom:14px",
              tags$div(
                tags$h2(tags$i(class = "fa-solid fa-tags"), "Categorias"),
                tags$p("Crie novas categorias de oportunidade ou pesquisa para aparecerem imediatamente nos filtros laterais.")
              )
            ),
            tags$div(
              style = "display:grid;grid-template-columns:1fr 1fr;gap:16px",
              tags$div(
                class = "panel",
                style = "border:1px solid #e6e8ec;border-radius:10px;padding:16px",
                tags$h4(style = "margin:0 0 10px;color:#0b2a5b;font-weight:700", "Categorias de oportunidade"),
                tags$div(
                  class = "addc",
                  textInput("v12_new_cat_op", NULL, placeholder = "Ex.: Subvenção econômica direta"),
                  actionButton("v12_btn_add_cat_op", "Adicionar", class = "b p", icon = icon("plus"))
                ),
                uiOutput("v12_cat_op_chips_ui")
              ),
              tags$div(
                class = "panel",
                style = "border:1px solid #e6e8ec;border-radius:10px;padding:16px",
                tags$h4(style = "margin:0 0 10px;color:#0b2a5b;font-weight:700", "Categorias de pesquisa"),
                tags$div(
                  class = "addc",
                  textInput("v12_new_cat_pesq", NULL, placeholder = "Ex.: Pesquisa clínica / validação"),
                  actionButton("v12_btn_add_cat_pesq", "Adicionar", class = "b p", icon = icon("plus"))
                ),
                uiOutput("v12_cat_pesq_chips_ui")
              )
            )
          ),

          # Administração -> Alterar senha
          tags$div(
            class = "pane",
            id = "p-pwd",
            tags$div(
              class = "ctitle",
              style = "margin-bottom:14px",
              tags$div(
                tags$h2(tags$i(class = "fa-solid fa-key"), "Alterar senha"),
                tags$p("Atualize sua senha de acesso autenticada no Supabase.")
              )
            ),
            tags$div(
              style = "max-width:440px;background:#fff;border:1px solid #e6e8ec;border-radius:10px;padding:20px",
              passwordInput("adm_pwd_new", "Nova senha", placeholder = "Mínimo de 6 caracteres"),
              tags$div(style = "margin-top:12px", passwordInput("adm_pwd_confirm", "Confirmar nova senha", placeholder = "Repita a nova senha")),
              tags$div(style = "margin-top:14px", actionButton("btn_adm_change_pwd", "Atualizar senha", class = "b p", icon = icon("check"))),
              uiOutput("v12_adm_pwd_feedback")
            )
          ),

          # Administração -> Coleta & Fontes Monitoradas (Diretoria / Desenvolvedor)
          tags$div(
            class = "pane",
            id = "p-col",
            tags$div(
              style = "display:flex;justify-content:space-between;align-items:center;gap:1rem;flex-wrap:wrap;margin-bottom:14px",
              tags$div(
                tags$h5(style = "margin:0;color:#0b2a5b;font-weight:700", "Monitoramento e Coleta das Fontes Oficiais"),
                tags$p(style = "margin:4px 0 0;color:#6b7280;font-size:12.5px", "Dispare coletas sob demanda, acompanhe o status das fontes monitoradas e consulte os endpoints cadastrados.")
              ),
              uiOutput("btn_collect_container")
            ),
            bslib::layout_columns(
              col_widths = c(4, 4, 4),
              bslib::card(uiOutput("collection_status_ui")),
              bslib::card(uiOutput("source_counter_ui")),
              bslib::card(uiOutput("export_status_ui"))
            ),
            tags$div(
              style = "margin-top:14px",
              tags$h6(style = "color:#0b2a5b;font-weight:700;margin-bottom:8px", "Fontes Monitoradas na Plataforma"),
              DTOutput("admin_sources_table")
            )
          ),

          # Administração -> Logs & Auditoria (Diretoria / Desenvolvedor)
          tags$div(
            class = "pane",
            id = "p-log",
            bslib::navset_card_pill(
              id = "logs_subtabs",
              bslib::nav_panel("Coletores & Scraping", tags$div(style = "padding:0.75rem 0", DTOutput("logs_table"))),
              bslib::nav_panel("Auditoria de Acessos", tags$div(style = "padding:0.75rem 0", DTOutput("user_access_logs_table")))
            )
          ),

          # Administração -> Painel do Desenvolvedor (Exclusivo Desenvolvedor)
          tags$div(
            class = "pane",
            id = "p-dev",
            bslib::card(
              style = "background:linear-gradient(135deg,#004691 0%,#0f172a 100%);color:white;padding:20px;border-radius:8px;margin-bottom:15px",
              tags$div(
                style = "display:flex;justify-content:space-between;align-items:center;gap:1rem;flex-wrap:wrap",
                tags$div(
                  tags$h3(style = "margin:0;font-weight:700;color:#ffffff", tags$i(class = "fa fa-user-shield", style = "margin-right:8px"), "Painel do Desenvolvedor"),
                  tags$p(style = "margin:5px 0 0;opacity:0.9;font-size:0.95rem", "Área exclusiva do perfil Desenvolvedor para controlar os níveis de acesso no Supabase e acompanhar alterações.")
                ),
                tags$span(class = "badge bg-warning text-dark", style = "font-size:0.85rem;padding:6px 12px;font-weight:700", tags$i(class = "fa fa-lock", style = "margin-right:5px"), "Exclusivo Desenvolvedor")
              )
            ),
            bslib::navset_card_pill(
              id = "dev_subtabs",
              bslib::nav_panel(
                "Controle de Acessos",
                value = "dev_controle_acessos",
                tags$div(
                  style = "padding:0.5rem 0",
                  uiOutput("dev_summary_cards_ui"),
                  tags$div(
                    class = "dev-toolbar",
                    tags$div(class = "dev-toolbar-search", textInput("dev_search_user", NULL, placeholder = "Buscar usuário por e-mail...")),
                    tags$div(
                      class = "dev-toolbar-filter",
                      selectInput("dev_filter_role", NULL, choices = c("Todos os níveis" = "todos", "Desenvolvedor" = "desenvolvedor", "Diretoria" = "diretoria", "Superintendência" = "superintendencia", "Leitor / Pesquisador" = "leitor"), selected = "todos")
                    ),
                    actionButton("btn_dev_refresh_users", "Atualizar usuários", class = "btn-outline-primary", icon = icon("arrows-rotate"))
                  ),
                  uiOutput("dev_panel_status_ui"),
                  tags$div(id = "dev_users_table_container", class = "dev-table-wrapper", uiOutput("dev_users_table_ui"))
                )
              ),
              bslib::nav_panel(
                "Auditoria de Permissões",
                value = "dev_auditoria_permissoes",
                tags$div(
                  style = "min-height:360px;padding:0.5rem 0",
                  tags$div(
                    style = "display:flex;justify-content:space-between;align-items:center;gap:1rem;margin-bottom:0.85rem;flex-wrap:wrap",
                    tags$p(style = "color:#64748b;font-size:0.85rem;margin:0", "Registro imutável no Supabase das alterações de cargo realizadas pelo Painel do Desenvolvedor."),
                    actionButton("btn_dev_refresh_audit", "Atualizar auditoria", class = "btn-outline-primary btn-sm", icon = icon("arrows-rotate"))
                  ),
                  DTOutput("dev_audit_logs_table")
                )
              ),
              bslib::nav_panel(
                "Fallback Local (SQLite)",
                value = "dev_fallback_local",
                tags$div(
                  style = "min-height:360px;padding:0.5rem 0",
                  bslib::layout_columns(
                    col_widths = c(4, 8),
                    bslib::card(
                      tags$h6(style = "color:#004691;font-weight:700;margin-bottom:0.5rem", tags$i(class = "fa fa-database"), " Atribuição Local / Emergência"),
                      tags$p(style = "font-size:0.8rem;color:#64748b;margin-bottom:0.75rem", "Fallback local em SQLite caso o Supabase não esteja conectado."),
                      textInput("perm_user_email", "E-mail institucional", placeholder = "exemplo@fieb.org.br"),
                      selectInput("perm_user_role", "Nível de acesso atribuído", choices = c("Diretoria" = "diretoria", "Superintendência" = "superintendencia", "Desenvolvedor" = "desenvolvedor", "Leitor / Pesquisador" = "leitor"), selected = "leitor"),
                      actionButton("btn_save_permission", "Salvar Permissão Local", class = "btn-sm btn-secondary w-100", icon = icon("check"))
                    ),
                    bslib::card(
                      tags$h6(style = "color:#004691;font-weight:700;margin-bottom:0.75rem", tags$i(class = "fa fa-list"), " Permissões Locais Configuradas"),
                      DTOutput("user_permissions_table")
                    )
                  )
                )
              ),
              bslib::nav_panel(
                "Gerenciar Editais",
                value = "dev_gerenciar_editais",
                tags$div(
                  style = "min-height:380px;padding:0.5rem 0",
                  tags$div(
                    style = "display:flex;justify-content:space-between;align-items:center;gap:1rem;margin-bottom:1rem;flex-wrap:wrap;background:#f8fafc;border:1px solid #e2e8f0;border-radius:8px;padding:12px 16px",
                    tags$div(
                      tags$h6(style = "margin:0;color:#0b2a5b;font-weight:700", tags$i(class = "fa-solid fa-pen-to-square"), " Cadastro, Edição e Exclusão de Editais"),
                      tags$p(style = "margin:4px 0 0;color:#64748b;font-size:0.85rem", "Adicione editais manualmente, edite informações cadastradas ou remova registros. Na criação/edição, a aderência aos núcleos é calculada automaticamente pelos critérios do sistema.")
                    ),
                    actionButton("btn_dev_open_add_edital", "Adicionar Edital Manual", class = "b p", icon = icon("plus"))
                  ),
                  shinycssloaders::withSpinner(DTOutput("dev_editais_table"), type = 6, color = "#0047B6")
                )
              )
            )
          )
        )
      )
    ),

    # Rodapé no padrão CIMATEC Connect
    tags$footer(
      class = "ft",
      tags$div(
        class = "fti",
        tags$div(
          class = "ftc",
          tags$div(class = "fth", "RADAR DA INOVAÇÃO"),
          tags$p("Plataforma piloto de prospecção de oportunidades de financiamento de atividades acadêmicas e de colaboração internacional em projetos de pesquisa para o ecossistema SENAI CIMATEC."),
          tags$div(
            class = "fso",
            tags$a(`aria-label` = "Instagram SENAI CIMATEC", href = "https://www.instagram.com/senaicimatec/", target = "_blank", rel = "noopener", tags$i(class = "fa-brands fa-instagram")),
            tags$a(`aria-label` = "YouTube SENAI CIMATEC", href = "https://www.youtube.com/user/SenaiCimatec", target = "_blank", rel = "noopener", tags$i(class = "fa-brands fa-youtube")),
            tags$a(`aria-label` = "LinkedIn SENAI CIMATEC", href = "https://www.linkedin.com/school/senaicimatec/", target = "_blank", rel = "noopener", tags$i(class = "fa-brands fa-linkedin-in"))
          )
        ),
        tags$div(
          class = "ftc",
          tags$div(class = "ftk", "INSTITUCIONAL"),
          tags$a(class = "ftl", `data-inst-msg` = "1", "Sobre o Radar"),
          tags$a(class = "ftl", `data-inst-msg` = "1", "Contato"),
          tags$a(class = "ftl", `data-inst-msg` = "1", "Fontes Monitoradas"),
          tags$a(class = "ftl", `data-manual-dl` = "1", "Glossário de termos")
        ),
        tags$div(
          class = "ftc",
          tags$div(class = "ftk", "REALIZAÇÃO & CURADORIA"),
          tags$b("Superintendência de Planejamento e Novos Negócios"),
          tags$span("André Souza Oliveira"),
          tags$b(style = "margin-top:10px", "NEI · Núcleo de Economia Industrial"),
          tags$span("Responsável técnica: Mabel Diz Marques Mota"),
          tags$span("Curadoria: Mabel Diz Marques Mota, Felipe Dourado Figueiroa, Yuri Conrado Dantas e Raphael de Oliveira Silva"),
          tags$span(style = "margin-top:8px", "Salvador, Bahia")
        )
      ),
      tags$div(
        class = "ftb",
        tags$span(sprintf("© %s SENAI CIMATEC · Núcleo de Economia Industrial (NEI) · Todos os direitos reservados", format(Sys.Date(), "%Y"))),
        tags$div(
          style = "display:flex;gap:18px;flex-wrap:wrap",
          tags$a(class = "ftl u", `data-inst-msg` = "1", "Política de Privacidade"),
          tags$a(class = "ftl u", `data-inst-msg` = "1", "Termos de Uso")
        )
      )
    )
  ),

  # Gaveta lateral de detalhes + indicador de loading + toast
  tags$div(class = "shade", id = "shade"),
  tags$aside(
    class = "drawer",
    id = "drawer",
    tags$button(type = "button", class = "x", id = "dx", title = "Fechar", "\u00d7"),
    shinycssloaders::withSpinner(uiOutput("v12_drawer_ui"), type = 6, color = "#0047B6", proxy.height = "200px")
  ),
  tags$div(
    class = "radar-loading-pill",
    id = "radar_loading_pill",
    tags$span(class = "radar-spin"),
    tags$span("Carregando dados...")
  ),
  tags$div(class = "rtoast", id = "radar_toast")
)

server <- function(input, output, session) {
  # Wrapper resiliente para showNotification que garante uso de session e previne "attempt to apply non-function"
  showNotification <- function(ui, action = NULL, duration = 5, closeButton = TRUE, id = NULL, 
                               type = c("default", "message", "warning", "error")) {
    type <- match.arg(type)
    if (is.null(session) || isTRUE(session$isClosed()) || !is.function(session$sendNotification)) {
      message(sprintf("[Notificação %s] %s", type, paste(as.character(ui), collapse = " ")))
      return(invisible(id))
    }
    tryCatch(
      shiny::showNotification(ui = ui, action = action, duration = duration, closeButton = closeButton, id = id, type = type, session = session),
      error = function(e) {
        message(sprintf("[Notificação %s] %s", type, paste(as.character(ui), collapse = " ")))
        invisible(id)
      }
    )
  }

  # Referência local de sessão para rastreamento de processos Callr
  bg_proc_ref <- NULL

  # Cleanup automático ao fechar a sessão do navegador
  session$onSessionEnded(function() {
    if (!is.null(bg_proc_ref) && bg_proc_ref$is_alive()) {
      message(sprintf("[callr] Sessão encerrada. Matando processo background ativo (PID: %d)", bg_proc_ref$get_pid()))
      try(bg_proc_ref$kill(), silent = TRUE)
    }
    # Libera o semáforo global se fomos nós que iniciamos a coleta
    if (isTRUE(isolate(rv$collecting))) {
      .GlobalEnv$.global_scraping_active <- FALSE
    }
  })

  rv <- reactiveValues(
    opportunities = tibble::tibble(),
    sources = tibble::tibble(),
    saved_searches = tibble::tibble(),
    tracked = tibble::tibble(),
    history = tibble::tibble(),
    profile = tibble::tibble(),
    collaborators = tibble::tibble(),
    logs = tibble::tibble(),
    user_access_logs = tibble::tibble(),
    user_categories = tibble::tibble(),
    current_query = "",
    advanced_filters = list(),
    v12_adv_payload = NULL,
    v12_main = "vg",
    v12_sub = "vg",
    v12_unit = "Mar",
    v12_return_vg = FALSE,
    v12_track_only = FALSE,
    v12_radar_band = "",
    v12_radar_abr = "",
    v12_fin_view = "b",
    v12_fin_group = "",
    v12_bol_open = "",
    v12_drawer_id = NULL,
    v12_pwd_feedback = NULL,
    last_collect_summary = list(msg = "Base pronta.", n = 0L, exports = NULL),
    selected_tracked_id = NULL,
    collecting = FALSE,
    drive_status = "idle",
    user = NULL,
    access_token = NULL,
    refresh_token = NULL,
    is_dev_diretoria = FALSE,
    is_developer = FALSE,
    login_error = NULL,
    signup_success = NULL,
    pending_recovery_token = NULL,
    modal_reset_error = NULL,
    reset_modal_open = FALSE,
    recovery_dismissed = FALSE
  )

  # Cache da assinatura de interesses por sessão (MH-01/BUG-04): lista e modal
  # consomem a MESMA assinatura, gerando scores sempre consistentes.
  interest_sig <- reactiveVal(NULL)

  navigate_v12 <- function(main = "vg", sub = main, unit = NULL, from_vg = FALSE, scroll_top = TRUE) {
    rv$v12_main <- main
    rv$v12_sub <- sub
    if (!is.null(unit) && nzchar(unit)) {
      rv$v12_unit <- unit
      session$sendCustomMessage("radar_reset_unit_eixo", list())
    }
    rv$v12_return_vg <- isTRUE(from_vg)
    pane <- if (main == "vg") {
      "p-vg"
    } else if (main == "fin") {
      "p-fin"
    } else if (main == "op") {
      if (grepl("^c:", sub)) "p-campus" else "p-op"
    } else if (main == "adm") {
      if (sub %in% c("bs", "crit", "cat", "pwd", "col", "log", "dev")) paste0("p-", sub) else "p-bs"
    } else {
      "p-vg"
    }
    session$sendCustomMessage("radar_set_view", list(main = main, sub = sub, pane = pane, scrollTop = isTRUE(scroll_top)))
  }

  refresh_data <- function(notify = FALSE) {
    if (is.null(conn) || !DBI::dbIsValid(conn)) {
      conn <<- tryCatch(conectar_banco(db_path), error = function(e) NULL)
    }
    if (!is.null(conn)) ensure_auth_db_table(conn)
    data <- tryCatch(
      {
        if (is.null(conn)) stop("Conexão com o banco indisponível.", call. = FALSE)
        read_app_data(conn)
      },
      error = function(e) {
        if (isTRUE(notify)) showNotification(paste("Falha ao carregar a base:", e$message), type = "error", duration = 8)
        fallback_app_data()
      }
    )
    opps_df <- tibble::as_tibble(data$opportunities)
    if (nrow(opps_df) > 0L) {
      if (!"search_text" %in% names(opps_df)) {
        opps_df$search_text <- build_search_text(opps_df)
      }
      opps_df <- tryCatch(ensure_nucleus_levels(opps_df), error = function(e) opps_df)
      opps_df$campus <- tryCatch(derive_campus_from_levels(opps_df), error = function(e) opps_df$campus %||% NA_character_)
    }
    opps_df <- tryCatch(normalize_tipo_oportunidade_df(opps_df), error = function(e) opps_df)
    opps_df <- tryCatch(normalize_humboldt_records_pt(opps_df), error = function(e) opps_df)
    opps_df <- tryCatch(enrich_v12_opportunities_df(opps_df), error = function(e) opps_df)
    if (nrow(opps_df) > 0L) {
      opps_df$search_text <- build_search_text(opps_df)
    }
    rv$opportunities <- opps_df
    rv$sources <- tibble::as_tibble(data$sources)
    rv$saved_searches <- tibble::as_tibble(data$saved_searches)
    rv$tracked <- tibble::as_tibble(data$tracked)
    rv$history <- tibble::as_tibble(data$history)
    rv$profile <- tibble::as_tibble(data$profile)
    rv$collaborators <- tibble::as_tibble(data$collaborators)
    rv$logs <- tibble::as_tibble(data$logs)
    rv$user_access_logs <- tibble::as_tibble(data$user_access_logs %||% tibble::tibble())
    rv$user_categories <- tibble::as_tibble(data$user_categories %||% tibble::tibble())
    invisible(TRUE)
  }

  refresh_data()

  # Observador de controle de sub-abas operacionais (RBAC)
  observe({
    tryCatch({
      session$sendCustomMessage("radar_set_rbac", list(
        is_dev_diretoria = isTRUE(rv$is_dev_diretoria),
        is_developer = isTRUE(rv$is_developer)
      ))
    }, error = function(e) message("[UI] erro rbac: ", conditionMessage(e)))
  })

  # Evento de autenticação no Supabase (Login)
  observeEvent(input$btn_login_submit, {
    btn_data <- input$btn_login_submit
    email <- trimws(as.character(if (is.list(btn_data) && !is.null(btn_data$email)) btn_data$email else input$login_email %||% ""))
    pwd <- as.character(if (is.list(btn_data) && !is.null(btn_data$password)) btn_data$password else input$login_password %||% "")

    if (!nzchar(email) || !nzchar(pwd)) {
      rv$login_error <- "Por favor, preencha seu e-mail institucional e senha."
      session$sendCustomMessage("login_failed", list(message = rv$login_error))
      return()
    }

    shiny::withProgress(message = "Autenticando no Supabase...", {
      auth_res <- supabase_authenticate(email, pwd, conn = conn)
    })

    if (isTRUE(auth_res$success)) {
      rv$user <- auth_res$user
      rv$access_token <- auth_res$access_token
      rv$refresh_token <- auth_res$refresh_token
      rv$is_dev_diretoria <- isTRUE(auth_res$is_dev)
      rv$is_developer <- isTRUE(auth_res$is_developer) || role_is_developer(rv$user$cargo)
      rv$login_error <- NULL
      rv$signup_success <- NULL

      # Salva a sessão no localStorage do navegador para persistir após F5
      user_payload <- list(
        id = as.character(rv$user$id %||% ""),
        email = as.character(rv$user$email %||% ""),
        cargo = as.character(rv$user$cargo %||% "leitor"),
        role = as.character(rv$user$role %||% "authenticated")
      )
      session$sendCustomMessage("save_auth_session", list(
        access_token = rv$access_token,
        refresh_token = rv$refresh_token,
        user = user_payload
      ))

      # Revela a interface do Radar para o usuário autenticado
      session$sendCustomMessage("set_auth_state", TRUE)

      # Registra login de auditoria no SQLite
      log_user_access(
        conn, 
        rv$user, 
        action = "LOGIN", 
        details = sprintf("Login autenticado como %s", get_user_role_label(rv$user, rv$is_dev_diretoria, conn = conn))
      )

      showNotification(sprintf("Bem-vindo(a), %s!", rv$user$email %||% "Usuário"), type = "message")
      navigate_v12("vg", "vg", scroll_top = TRUE)
    } else {
      rv$login_error <- auth_res$message
      session$sendCustomMessage("login_failed", list(message = auth_res$message))
      try(showNotification(auth_res$message, type = "error", duration = 6), silent = TRUE)
    }
  })

  # Evento de cadastro de novo usuário no Supabase (Criar Conta)
  observeEvent(input$btn_signup_submit, {
    btn_data <- input$btn_signup_submit
    email <- trimws(as.character(if (is.list(btn_data) && !is.null(btn_data$email)) btn_data$email else input$signup_email %||% ""))
    pwd <- as.character(if (is.list(btn_data) && !is.null(btn_data$password)) btn_data$password else input$signup_password %||% "")
    pwd_conf <- as.character(if (is.list(btn_data) && !is.null(btn_data$password_confirm)) btn_data$password_confirm else input$signup_password_confirm %||% "")

    if (!nzchar(email) || !nzchar(pwd)) {
      rv$login_error <- "Por favor, preencha o e-mail institucional e defina uma senha."
      rv$signup_success <- NULL
      session$sendCustomMessage("signup_failed", list(message = rv$login_error))
      return()
    }

    if (!identical(pwd, pwd_conf)) {
      rv$login_error <- "As senhas digitadas não coincidem. Por favor, verifique."
      rv$signup_success <- NULL
      session$sendCustomMessage("signup_failed", list(message = rv$login_error))
      return()
    }

    if (nchar(pwd) < 6) {
      rv$login_error <- "A senha deve conter no mínimo 6 caracteres."
      rv$signup_success <- NULL
      session$sendCustomMessage("signup_failed", list(message = rv$login_error))
      return()
    }

    shiny::withProgress(message = "Cadastrando usuário no Supabase...", {
      signup_res <- supabase_sign_up(email, pwd)
    })

    if (isTRUE(signup_res$success)) {
      rv$login_error <- NULL
      
      # Registra evento de auditoria no SQLite
      log_user_access(
        conn, 
        signup_res$user %||% list(email = email), 
        action = "CADASTRO", 
        details = "Novo usuário registrado na plataforma via Supabase Auth"
      )

      if (isTRUE(signup_res$auto_login) && !is.null(signup_res$access_token)) {
        rv$user <- signup_res$user
        rv$access_token <- signup_res$access_token
        rv$refresh_token <- signup_res$refresh_token
        rv$user$cargo <- supabase_resolve_role(rv$user, access_token = rv$access_token, conn = conn)
        rv$is_dev_diretoria <- role_has_full_access(rv$user$cargo)
        rv$is_developer <- role_is_developer(rv$user$cargo)
        rv$signup_success <- NULL

        user_payload <- list(
          id = as.character(rv$user$id %||% ""),
          email = as.character(rv$user$email %||% ""),
          cargo = as.character(rv$user$cargo %||% "leitor"),
          role = as.character(rv$user$role %||% "authenticated")
        )
        session$sendCustomMessage("save_auth_session", list(
          access_token = rv$access_token,
          refresh_token = rv$refresh_token,
          user = user_payload
        ))
        session$sendCustomMessage("set_auth_state", TRUE)
        showNotification(sprintf("Conta criada com sucesso! Bem-vindo(a), %s!", email), type = "message")
        navigate_v12("vg", "vg", scroll_top = TRUE)
      } else {
        rv$signup_success <- signup_res$message
        session$sendCustomMessage("signup_success", list(message = signup_res$message))
        showNotification(signup_res$message, type = "message", duration = 8)
      }
    } else {
      rv$login_error <- signup_res$message
      rv$signup_success <- NULL
      session$sendCustomMessage("signup_failed", list(message = signup_res$message))
      try(showNotification(signup_res$message, type = "error", duration = 6), silent = TRUE)
    }
  })

  # Evento de solicitação de recuperação de senha (Esqueci a Senha)
  observeEvent(input$btn_recovery_submit, {
    rv$recovery_dismissed <- FALSE
    btn_data <- input$btn_recovery_submit
    email <- trimws(as.character(if (is.list(btn_data) && !is.null(btn_data$email)) btn_data$email else input$recovery_email %||% ""))

    if (!nzchar(email)) {
      session$sendCustomMessage("recovery_failed", list(message = "Por favor, preencha seu e-mail institucional."))
      return()
    }

    redirect_url <- if (is.list(btn_data) && !is.null(btn_data$redirect_to) && nzchar(btn_data$redirect_to) && !grepl("connect\\.posit\\.cloud/neicimatec/content/", btn_data$redirect_to)) {
      as.character(btn_data$redirect_to)
    } else {
      Sys.getenv("APP_URL", "https://neicimatec-radar-da-inovacao.share.connect.posit.cloud/")
    }

    shiny::withProgress(message = "Enviando link de recuperação...", {
      rec_res <- supabase_request_password_reset(email, redirect_to = if (nzchar(redirect_url)) redirect_url else NULL)
    })

    if (isTRUE(rec_res$success)) {
      rv$login_error <- NULL
      # Resposta imediata para a UI (sem esperar operações adicionais de banco/rede)
      session$sendCustomMessage("recovery_success", list(message = rec_res$message))
      showNotification("Link de recuperação enviado com sucesso! Verifique sua caixa de entrada.", type = "message", duration = 8)

      try(log_user_access(
        conn,
        list(email = email, cargo = "usuario"),
        action = "RECUPERAR_SENHA",
        details = "Solicitação de link de recuperação de senha enviada"
      ), silent = TRUE)
    } else {
      session$sendCustomMessage("recovery_failed", list(message = rec_res$message))
      try(showNotification(rec_res$message, type = "error", duration = 6), silent = TRUE)
    }
  })

  # Renderiza mensagens de erro dinamicamente dentro do modal de redefinição de senha (sem recriar o modal)
  output$modal_reset_password_error_ui <- renderUI({
    err <- rv$modal_reset_error
    if (!is.null(err) && nzchar(err)) {
      htmltools::tags$div(
        class = "alert alert-danger",
        style = "margin-bottom: 15px; padding: 10px 14px; font-size: 0.9rem; border-radius: 6px; display: flex; align-items: center; gap: 8px; border-left: 4px solid #dc2626;",
        htmltools::tags$i(class = "fa fa-circle-exclamation", style = "font-size: 1.1rem; color: #dc2626; flex-shrink: 0;"),
        htmltools::tags$span(err)
      )
    } else {
      NULL
    }
  })

  # Failsafe do Servidor: Detecta link de recuperação diretamente pela URL (hash ou search)
  observe({
    if (!is.null(rv$user) || isTRUE(rv$reset_modal_open) || isTRUE(rv$recovery_dismissed)) return()
    
    hash_val <- session$clientData$url_hash %||% ""
    search_val <- session$clientData$url_search %||% ""
    full_query <- paste0(hash_val, "&", search_val)
    
    var_is_rec <- grepl("type=recovery", full_query, ignore.case = TRUE) ||
                  grepl("recovery=true", full_query, ignore.case = TRUE) ||
                  (grepl("token_hash=", full_query, ignore.case = TRUE) && grepl("type=recovery", full_query, ignore.case = TRUE))

    if (var_is_rec) {
      
      tok <- ""
      m_tok <- regmatches(full_query, regexec("access_token=([^&]+)", full_query))[[1]]
      if (length(m_tok) >= 2) tok <- utils::URLdecode(m_tok[2])
      
      if (!nzchar(tok)) {
        m_hash <- regmatches(full_query, regexec("token_hash=([^&]+)", full_query))[[1]]
        if (length(m_hash) >= 2) tok <- utils::URLdecode(m_hash[2])
      }
      if (!nzchar(tok)) {
        m_code <- regmatches(full_query, regexec("[?&#]code=([^&]+)", full_query))[[1]]
        if (length(m_code) >= 2) tok <- utils::URLdecode(m_code[2])
      }
      if (!nzchar(tok)) {
        m_token <- regmatches(full_query, regexec("[?&#]token=([^&]+)", full_query))[[1]]
        if (length(m_token) >= 2) tok <- utils::URLdecode(m_token[2])
      }
      
      if (nzchar(tok)) {
        rv$pending_recovery_token <- tok
        rv$reset_modal_open <- TRUE
        rv$modal_reset_error <- NULL
        if (!is.null(rv$user)) {
          show_reset_password_modal(session, access_token = tok, is_logged_in = TRUE)
        }
        session$sendCustomMessage("reset_modal_opened", list(token = tok))
      }
    }
  })

  # Evento para abrir o modal dedicado de criar/redefinir senha (disparado pelo link de recuperação)
  observeEvent(input$trigger_reset_password_modal, {
    if (isTRUE(rv$recovery_dismissed)) return()
    tok_data <- input$trigger_reset_password_modal
    tok <- as.character(if (is.list(tok_data)) tok_data$access_token else tok_data %||% "")
    if (nzchar(tok)) {
      rv$pending_recovery_token <- tok
    }
    rv$modal_reset_error <- NULL
    if (!isTRUE(rv$reset_modal_open) && !is.null(rv$user)) {
      rv$reset_modal_open <- TRUE
      show_reset_password_modal(session, access_token = rv$pending_recovery_token %||% rv$access_token %||% "", is_logged_in = TRUE)
    }
    session$sendCustomMessage("reset_modal_opened", list(token = rv$pending_recovery_token %||% ""))
  })

  output$btn_download_user_manual <- downloadHandler(
    filename = function() {
      if (isTRUE(rv$is_dev_diretoria)) {
        "Manual do Usuário - Gerência e Superintendência.docx"
      } else {
        "Manual do Usuário - Leitor.docx"
      }
    },
    content = function(file) {
      fname <- if (isTRUE(rv$is_dev_diretoria)) {
        "Manual do Usuário - Gerência e Superintendência.docx"
      } else {
        "Manual do Usuário - Leitor.docx"
      }
      src_path <- app_file("docs", fname)
      if (!file.exists(src_path)) {
        stop("Manual do Usuário não encontrado em docs/.", call. = FALSE)
      }
      file.copy(src_path, file, overwrite = TRUE)
    }
  )

  # Evento para abrir o modal a partir do botão 'Alterar Senha' no cabeçalho
  observeEvent(input$btn_header_change_password, {
    rv$recovery_dismissed <- FALSE
    if (!isTRUE(rv$reset_modal_open)) {
      rv$modal_reset_error <- NULL
      rv$reset_modal_open <- TRUE
      show_reset_password_modal(session, access_token = rv$access_token %||% "", is_logged_in = TRUE)
    }
  })

  # Processamento centralizado para salvar nova senha do modal
  handle_modal_reset_submit <- function(pwd, pwd_conf, token_override = NULL) {
    token <- as.character(if (!is.null(token_override) && nzchar(token_override)) token_override else (rv$pending_recovery_token %||% rv$access_token %||% ""))

    if (!nzchar(pwd) || !nzchar(pwd_conf)) {
      rv$modal_reset_error <- "Por favor, preencha ambos os campos de senha."
      session$sendCustomMessage("modal_reset_error_focus", list())
      return()
    }
    if (nchar(pwd) < 6) {
      rv$modal_reset_error <- "A nova senha deve conter no mínimo 6 caracteres."
      session$sendCustomMessage("modal_reset_error_focus", list())
      return()
    }
    if (!identical(pwd, pwd_conf)) {
      rv$modal_reset_error <- "As senhas digitadas não coincidem. Digite novamente."
      session$sendCustomMessage("modal_reset_error_focus", list())
      return()
    }
    if (!nzchar(token)) {
      rv$modal_reset_error <- "Token de recuperação ausente ou expirado. Por favor, solicite um novo link."
      session$sendCustomMessage("modal_reset_error_focus", list())
      return()
    }

    shiny::withProgress(message = "Atualizando senha no Supabase...", {
      update_res <- supabase_update_password(token, pwd)
    })

    if (isTRUE(update_res$success)) {
      rv$modal_reset_error <- NULL
      rv$reset_modal_open <- FALSE
      rv$recovery_dismissed <- TRUE
      rv$pending_recovery_token <- NULL
      shiny::removeModal()
      shiny::updateQueryString("?", mode = "replace")
      showNotification("Sua senha foi atualizada com sucesso no Supabase! Você já pode utilizá-la.", type = "message", duration = 8)
      session$sendCustomMessage("reset_password_success", list(message = "Senha atualizada com sucesso! Você já pode entrar com sua nova senha."))
    } else {
      rv$modal_reset_error <- update_res$message
      session$sendCustomMessage("modal_reset_error_focus", list())
    }
  }

  # Submissão via evento customizado do modal (envio direto via JS)
  observeEvent(input$btn_modal_submit_new_password_custom, {
    data <- input$btn_modal_submit_new_password_custom
    p1 <- trimws(as.character(data$password %||% ""))
    p2 <- trimws(as.character(data$confirm %||% ""))
    tok <- trimws(as.character(data$token %||% ""))
    handle_modal_reset_submit(p1, p2, token_override = tok)
  })

  # Submissão padrão do formulário do modal dedicado de nova senha
  observeEvent(input$btn_modal_submit_new_password, {
    pwd <- trimws(as.character(input$modal_reset_password_new %||% ""))
    pwd_conf <- trimws(as.character(input$modal_reset_password_confirm %||% ""))
    handle_modal_reset_submit(pwd, pwd_conf)
  })

  # Cancelar recuperação e voltar para login a pedido do usuário
  observeEvent(input$btn_modal_cancel_recovery, {
    # Só permite cancelamento se o usuário estiver autenticado (modal do cabeçalho)
    if (is.null(rv$user)) return()
    rv$reset_modal_open <- FALSE
    rv$modal_reset_error <- NULL
    shiny::removeModal()
  })

  # Evento disparado quando o modal é fechado pelo usuário (clique fora / backdrop ou ESC)
  observeEvent(input$reset_modal_closed, {
    if (is.null(rv$user)) return()
    rv$reset_modal_open <- FALSE
    rv$modal_reset_error <- NULL
  })

  # Evento de redefinição de senha com token de recuperação (via formulário embutido)
  observeEvent(input$btn_reset_password_submit, {
    btn_data <- input$btn_reset_password_submit
    pwd <- as.character(if (is.list(btn_data) && !is.null(btn_data$password)) btn_data$password else input$reset_password_new %||% "")
    access_token <- as.character(if (is.list(btn_data) && !is.null(btn_data$access_token)) btn_data$access_token else rv$pending_recovery_token %||% "")

    if (!nzchar(pwd)) {
      session$sendCustomMessage("reset_password_failed", list(message = "Por favor, defina uma nova senha."))
      return()
    }

    if (nchar(pwd) < 6) {
      session$sendCustomMessage("reset_password_failed", list(message = "A senha deve conter no mínimo 6 caracteres."))
      return()
    }

    if (!nzchar(access_token)) {
      session$sendCustomMessage("reset_password_failed", list(message = "Token de recuperação ausente ou expirado. Por favor, solicite um novo link."))
      return()
    }

    shiny::withProgress(message = "Atualizando senha no Supabase...", {
      update_res <- supabase_update_password(access_token, pwd)
    })

    if (isTRUE(update_res$success)) {
      rv$login_error <- NULL
      rv$pending_recovery_token <- NULL
      rv$reset_modal_open <- FALSE
      rv$recovery_dismissed <- TRUE
      shiny::removeModal()
      shiny::updateQueryString("?", mode = "replace")
      # Tenta obter dados do usuário para registrar auditoria
      user_res <- supabase_get_user(access_token)
      user_info <- if (isTRUE(user_res$success)) user_res$user else list(email = "recuperado")

      log_user_access(
        conn,
        user_info,
        action = "RECUPERAR_SENHA",
        details = "Senha redefinida com sucesso via link de recuperação"
      )

      session$sendCustomMessage("reset_password_success", list(
        message = "Sua senha foi redefinida com sucesso! Você já pode entrar utilizando suas novas credenciais."
      ))
      showNotification("Senha redefinida com sucesso! Entre com sua nova senha.", type = "message", duration = 8)
    } else {
      session$sendCustomMessage("reset_password_failed", list(message = update_res$message))
      try(showNotification(update_res$message, type = "error", duration = 6), silent = TRUE)
    }
  })

  # Restauração automática de sessão persistente ao atualizar a página (F5)
  observeEvent(input$restore_auth_session, {
    req(input$restore_auth_session)
    # Se houver recuperação de senha em andamento, encerra estado de restauração para liberar o modal
    if (!is.null(rv$pending_recovery_token) || isTRUE(rv$reset_modal_open)) {
      session$sendCustomMessage("restore_auth_failed", list())
      return()
    }

    session_data <- input$restore_auth_session
    if (!is.list(session_data)) {
      session$sendCustomMessage("restore_auth_failed", list())
      return()
    }
    
    access_tok <- session_data$access_token
    refresh_tok <- session_data$refresh_token
    user_email <- session_data$user$email %||% ""
    has_tokens <- (nzchar(as.character(access_tok %||% "")) || nzchar(as.character(refresh_tok %||% "")))
    has_user <- nzchar(as.character(user_email))
    
    if (!has_tokens && !has_user) {
      session$sendCustomMessage("clear_auth_session", list())
      session$sendCustomMessage("restore_auth_failed", list())
      return()
    }
    
    if (!is.null(isolate(rv$user))) {
      session$sendCustomMessage("set_auth_state", TRUE)
      return()
    }
    
    restored <- tryCatch({
      supabase_restore_session(session_data, conn = conn)
    }, error = function(e) list(success = FALSE, is_invalid = FALSE))
    
    if (isTRUE(restored$success)) {
      rv$user <- restored$user
      rv$access_token <- restored$access_token
      rv$refresh_token <- restored$refresh_token
      rv$is_dev_diretoria <- isTRUE(restored$is_dev)
      rv$is_developer <- isTRUE(restored$is_developer) || role_is_developer(rv$user$cargo)
      rv$login_error <- NULL
      rv$signup_success <- NULL
      
      message(sprintf("[AUTH] Sessão restaurada com sucesso para %s (is_dev: %s)", rv$user$email %||% "N/A", rv$is_dev_diretoria))
      
      # Se os tokens foram renovados via refresh_token, atualiza no localStorage
      if (isTRUE(restored$updated)) {
        user_payload <- list(
          id = as.character(rv$user$id %||% ""),
          email = as.character(rv$user$email %||% ""),
          cargo = as.character(rv$user$cargo %||% "leitor"),
          role = as.character(rv$user$role %||% "authenticated")
        )
        session$sendCustomMessage("save_auth_session", list(
          access_token = rv$access_token,
          refresh_token = rv$refresh_token,
          user = user_payload
        ))
      }
      
      session$sendCustomMessage("set_auth_state", TRUE)
      navigate_v12("vg", "vg", scroll_top = TRUE)
      log_user_access(
        conn, 
        rv$user, 
        action = "SESSAO_RESTAURADA", 
        details = "Sessão persistente restaurada automaticamente no navegador"
      )
    } else if (isTRUE(restored$is_invalid)) {
      session$sendCustomMessage("clear_auth_session", list())
      session$sendCustomMessage("restore_auth_failed", list())
    } else {
      session$sendCustomMessage("restore_auth_failed", list())
    }
  }, priority = 100, ignoreInit = TRUE)

  # Evento de logout
  observeEvent(input$btn_header_logout, {
    if (!is.null(rv$user)) {
      log_user_access(conn, rv$user, action = "LOGOUT", details = "Sessão encerrada pelo usuário")
      try(supabase_sign_out(rv$access_token), silent = TRUE)
    }
    rv$user <- NULL
    rv$access_token <- NULL
    rv$refresh_token <- NULL
    rv$is_dev_diretoria <- FALSE
    rv$is_developer <- FALSE
    dev_users_state(list(users = normalize_supabase_profiles_df(NULL), rpc_available = TRUE, source = "init", message = NULL))
    dev_panel_notice(NULL)
    rv$login_error <- NULL
    rv$signup_success <- NULL
    session$sendCustomMessage("clear_auth_session", list())
    session$sendCustomMessage("set_auth_state", FALSE)
    updateTextInput(session, "login_email", value = "")
    updateTextInput(session, "login_password", value = "")
    updateTextInput(session, "signup_email", value = "")
    updateTextInput(session, "signup_password", value = "")
    updateTextInput(session, "signup_password_confirm", value = "")
    showNotification("Você encerrou sua sessão com sucesso.", type = "message")
  })

  # Reactive values para rastreamento de progresso de coleta
  progress_rv <- reactiveValues(
    step = 0,
    total = 1,
    percentage = 0,
    detail = "Iniciando...",
    phase = "Scraping",
    logs = "",
    status = "idle"
  )

  # Leitor reativo de status/logs da coleta em segundo plano (polling a cada 1.5s)
  observe({
    req(progress_rv$status %in% c("running", "done", "error", "warning"))
    
    # Polling contínuo enquanto status == running
    if (progress_rv$status == "running") {
      invalidateLater(1500, session)
    }
    
    status_file <- app_file("logs", "collection_status.json")
    log_file <- app_file("logs", "collection_modal_log.txt")
    
    # Ler arquivo de status JSON
    if (file.exists(status_file)) {
      status_data <- tryCatch(jsonlite::fromJSON(status_file, simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(status_data)) {
        progress_rv$step <- status_data$step %||% 0
        progress_rv$total <- status_data$total %||% 1
        progress_rv$percentage <- status_data$percentage %||% 0
        progress_rv$detail <- status_data$detail %||% ""
        progress_rv$phase <- status_data$phase %||% "Scraping"
        if (identical(status_data$status, "done")) {
          progress_rv$status <- "done"
        } else if (identical(status_data$status, "warning")) {
          progress_rv$status <- "warning"
        } else if (identical(status_data$status, "error")) {
          progress_rv$status <- "error"
        }
      }
    }
    
    # Ler arquivo de log de texto
    if (file.exists(log_file)) {
      log_lines <- tryCatch(readLines(log_file, warn = FALSE), error = function(e) character())
      progress_rv$logs <- paste(log_lines, collapse = "\n")
      session$sendCustomMessage("scroll-logs", list())
    }
    
    # Detectar quando o processo background terminou
    proc <- rv$bg_process
    if (!is.null(proc) && !proc$is_alive()) {
      .GlobalEnv$.global_scraping_active <- FALSE
      result <- tryCatch(proc$get_result(), error = function(e) e)
      rv$bg_process <- NULL
      
      if (inherits(result, "error") || inherits(result, "simpleError")) {
        # Falha na coleta
        removeNotification("bg_collect_notif")
        rv$collecting <- FALSE
        updateActionButton(session, "btn_collect_official", label = "Atualizar base")
        progress_rv$status <- "error"
        progress_rv$detail <- paste("Erro na coleta:", conditionMessage(result))
        log_progress(paste("Erro fatal:", conditionMessage(result)), "Erro")
        showNotification(paste("Falha na coleta em segundo plano:", conditionMessage(result)), type = "error", duration = 10)
      } else {
        # Coleta finalizada (sucesso ou warning quando 0 inseridos)
        removeNotification("bg_collect_notif")
        rv$collecting <- FALSE
        updateActionButton(session, "btn_collect_official", label = "Atualizar base")
        if (identical(result$inserted_now %||% 0L, 0L)) {
          progress_rv$status <- "warning"
          progress_rv$detail <- "Coleta finalizada — nenhum registro novo. Verifique filtros/ano ou logs."
        } else {
          progress_rv$status <- "done"
          progress_rv$detail <- "Coleta concluída! Gravando no banco de dados..."
        }
        progress_rv$percentage <- 100
        
        # Os dados já foram gravados diretamente no banco pelo processo filho
        progress_rv$detail <- "Base atualizada no banco de dados!"
        rv$last_collect_summary <- result
        refresh_data(notify = TRUE)
        
        base_msg <- sprintf(
          "Coleta concluida. %s registros inseridos/atualizados nesta rodada; %s registros totais na base; %s fonte(s) processadas.",
          result$inserted_now %||% 0L,
          result$n_records %||% 0L,
          result$sources_processed %||% 0L
        )
        showNotification(base_msg, type = "message", duration = 10)
        
        if (length(result$export_warnings %||% character()) > 0) {
          showNotification(paste(result$export_warnings, collapse = " | "), type = "warning", duration = 12)
        }
        
        check_and_alert_failures(rv$bg_start_time)
      }
    }
  })

  # Renderizadores dinâmicos para o modal de progresso
  output$progress_detail_text <- renderText(progress_rv$detail)
  
  output$progress_bar_ui <- renderUI({
    pct <- progress_rv$percentage
    color_class <- if (progress_rv$phase == "IA") "bg-info" else "bg-primary"
    if (progress_rv$status == "done") color_class <- "bg-success"
    if (progress_rv$status == "warning") color_class <- "bg-warning"
    if (progress_rv$status == "error") color_class <- "bg-danger"
    
    tags$div(
      class = sprintf("progress-bar progress-bar-striped progress-bar-animated %s", color_class),
      style = sprintf("width: %d%%; font-weight: bold; color: white; height: 25px; line-height: 25px; transition: width 0.3s ease;", pct),
      sprintf("%d%%", pct)
    )
  })
  
  output$progress_phase_badge <- renderUI({
    phase <- progress_rv$phase
    badge_style <- "background-color: #004691; color: white; padding: 4px 8px; border-radius: 4px; font-weight: bold; font-size: 0.85rem;"
    if (phase == "IA") {
      badge_style <- "background-color: #0ea5e9; color: white; padding: 4px 8px; border-radius: 4px; font-weight: bold; font-size: 0.85rem;"
    } else if (phase == "Concluído") {
      badge_style <- "background-color: #22c55e; color: white; padding: 4px 8px; border-radius: 4px; font-weight: bold; font-size: 0.85rem;"
    } else if (phase == "Atenção") {
      badge_style <- "background-color: #eab308; color: #422006; padding: 4px 8px; border-radius: 4px; font-weight: bold; font-size: 0.85rem;"
    }
    tags$span(style = badge_style, sprintf("Fase Atual: %s", phase))
  })
  
  output$modal_log_text <- renderText(progress_rv$logs)
  
  output$progress_modal_footer <- renderUI({
    if (progress_rv$status == "done") {
      tagList(
        tags$div(
          style = "display: flex; gap: 10px; align-items: center;",
          tags$span(style = "font-weight: 600; color: #22c55e;", "Coleta concluída!"),
          downloadButton("btn_modal_export_xlsx", "Baixar XLSX", class = "btn-sm btn-success"),
          downloadButton("btn_modal_export_csv", "Baixar CSV", class = "btn-sm btn-primary"),
          actionButton("btn_close_progress_modal", "Concluir", class = "btn-outline-secondary")
        )
      )
    } else if (progress_rv$status == "warning") {
      tagList(
        tags$div(
          style = "display: flex; gap: 10px; align-items: center; flex-wrap: wrap;",
          tags$span(style = "font-weight: 600; color: #a16207; background:#fef9c3; padding:4px 8px; border-radius:4px;", "Coleta finalizada — nenhum registro novo nesta rodada."),
          downloadButton("btn_modal_export_xlsx", "Baixar XLSX", class = "btn-sm btn-success"),
          downloadButton("btn_modal_export_csv", "Baixar CSV", class = "btn-sm btn-primary"),
          actionButton("btn_close_progress_modal", "Concluir", class = "btn-outline-secondary")
        )
      )
    } else if (progress_rv$status == "error") {
      actionButton("btn_close_progress_modal", "Fechar", class = "btn-danger")
    } else {
      tagList(
        actionButton("btn_minimize_progress_modal", "Minimizar (Rodar em 2º Plano)", class = "btn-outline-secondary"),
        modalButton("Fechar")
      )
    }
  })

  show_progress_modal <- function() {
    showModal(modalDialog(
      title = span(style = "font-weight: bold; color: #004691; display: flex; align-items: center; gap: 8px;", 
                   "🔄 Atualização da Base de Dados"),
      easyClose = TRUE,
      size = "l",
      tags$div(
        class = "progress-container",
        style = "margin-bottom: 20px; border-bottom: 1px solid #e2e8f0; padding-bottom: 15px;",
        tags$h5(style = "color: #0f172a; margin-bottom: 12px; font-weight: 500;", textOutput("progress_detail_text")),
        tags$div(
          class = "progress",
          style = "height: 25px; margin-bottom: 12px; background-color: #f1f5f9; border-radius: 6px; overflow: hidden;",
          uiOutput("progress_bar_ui")
        ),
        uiOutput("progress_phase_badge")
      ),
      tags$div(
        style = "margin-top: 15px;",
        tags$h6(style = "color: #475569; font-weight: 600; margin-bottom: 8px;", "Log de Execução em Tempo Real:"),
        tags$pre(
          style = "height: 250px; overflow-y: auto; background-color: #0f172a; color: #38bdf8; border: 1px solid #1e293b; border-radius: 6px; padding: 12px; font-family: 'Courier New', monospace; font-size: 0.85rem; white-space: pre-wrap; margin-bottom: 0;",
          textOutput("modal_log_text")
        )
      ),
      footer = uiOutput("progress_modal_footer")
    ))
  }

  observeEvent(input$btn_close_progress_modal, {
    removeModal()
    progress_rv$status <- "idle"
  })
  
  observeEvent(input$btn_minimize_progress_modal, {
    removeModal()
    showNotification("Coleta continua em execução em segundo plano.", type = "message")
  })

  # Export handlers for modal after collection
  output$btn_modal_export_xlsx <- downloadHandler(
    filename = function() {
      generate_export_filename("relatorio_nei", "xlsx")
    },
    content = function(file) {
      data <- filtered_results()
      export_data <- prepare_export_data(data)
      writexl::write_xlsx(export_data, file)
    }
  )

  output$btn_modal_export_csv <- downloadHandler(
    filename = function() {
      generate_export_filename("relatorio_nei", "csv")
    },
    content = function(file) {
      data <- filtered_results()
      export_data <- prepare_export_data(data)
      write.csv(export_data, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  # Validação de API Key no startup do Shiny (somente após login, diferida para não travar a UI)
  observe({
    req(rv$user)
    tryCatch({
      key_ok <- validate_ai_config()
      if (!key_ok) {
        showNotification(
          "Aviso de IA Desativada: Nenhuma chave de API de IA (Gemini, OpenAI, Nvidia, Anthropic, Groq, OpenRouter, DeepSeek, Bluesminds) foi configurada. O enriquecimento e auditoria de editais com IA estarão desativados. Consulte o README.md para obter instruções de configuração.",
          type = "warning",
          duration = 5,
          id = "ai_missing_warning"
        )
      } else {
        ai_session <- session
        later::later(function() {
          if (!is.null(ai_session) && isTRUE(ai_session$isClosed())) return()
          ai_health <- tryCatch(ai_healthcheck(timeout_sec = 3), error = function(e) list(ok = FALSE, error = e$message))
          if (!isTRUE(ai_health$ok)) {
            showNotification(
              paste("Aviso: IA indisponível —", ai_health$error, ". Enriquecimento desativado."),
              type = "warning", duration = 8, id = "ai_health_warning"
            )
          } else {
            message(sprintf("IA saudável: %s (%s)", ai_health$provider, ai_health$model))
          }
        }, 0.5)
      }
    }, error = function(e) message("[UI] erro validate_ai_config: ", conditionMessage(e)))
  })

  # Função para exibir modal de alerta de falha de conexão/bloqueio
  show_failed_sources_modal <- function(failed_sids) {
    if (length(failed_sids) == 0) return()
    
    failed_info <- rv$sources |> dplyr::filter(id_fonte %in% failed_sids)
    if (nrow(failed_info) == 0) return()
    
    showModal(modalDialog(
      title = span(style = "color: #dc2626; font-weight: bold;", "⚠️ Alerta de Bloqueio / Falha na Coleta"),
      easyClose = TRUE,
      size = "m",
      p("A coleta automática das seguintes agências encontrou problemas técnicos (como CAPTCHAs ou bloqueios de IP):"),
      tags$ul(
        lapply(seq_len(nrow(failed_info)), function(i) {
          tags$li(
            style = "margin-bottom: 8px;",
            tags$strong(failed_info$sigla[[i]]), " — ", failed_info$nome_fonte[[i]], " ",
            tags$a(href = failed_info$url_oportunidades[[i]], target = "_blank", class = "btn btn-sm btn-outline-primary", "Busca Manual ↗")
          )
        })
      ),
      p(style = "font-style: italic; color: #64748b; margin-top: 15px;",
        "Orientação: Recomendamos abrir os links acima para verificar e coletar manualmente as oportunidades nesses portais."),
      footer = modalButton("Fechar")
    ))
  }

  check_and_alert_failures <- function(since_time) {
    req(conn)
    query <- "SELECT DISTINCT fonte FROM logs_coleta WHERE status_execucao IN ('erro', 'parcial') AND data_execucao >= ?"
    failed_sids <- tryCatch({
      db_qry(conn, query, params = list(as.character(since_time)))$fonte
    }, error = function(e) character())
    
    if (length(failed_sids) > 0) {
      show_failed_sources_modal(failed_sids)
    }
  }

  observe({
    req(rv$user)
    opps <- tryCatch(filtered_results(), error = function(e) {
      message("[UI] erro em filtered_results (selected_funder): ", conditionMessage(e))
      tibble::tibble()
    })
    funder_choices <- if (nrow(opps) > 0 && "entidade" %in% names(opps)) sort(unique(opps$entidade)) else character()
    try(updateSelectInput(session, "selected_funder", choices = funder_choices, selected = if (length(funder_choices) > 0) funder_choices[[1]] else ""), silent = TRUE)
  })

  build_filters_json <- function() {
    jsonlite::toJSON(
      list(
        query = rv$current_query,
        advanced = rv$advanced_filters
      ),
      auto_unbox = TRUE,
      null = "null"
    )
  }

  execute_search <- function(query_text, save_history = TRUE) {
    query_text <- stringr::str_squish(query_text %||% "")
    if (nzchar(query_text)) {
      parsed <- tryCatch(parse_boolean_query(query_text), error = function(e) e)
      if (inherits(parsed, "error")) {
        showNotification(parsed$message, type = "error", duration = 8)
        return(invisible(FALSE))
      }
    }
    
    # Atualiza a base de dados na UI para sincronismo
    refresh_data()
    
    rv$current_query <- query_text
    interest_sig(tryCatch(collect_interest_signature(conn, query_text), error = function(e) NULL))
    if (save_history && !is.null(conn)) save_search_record(conn, rv$current_query, build_filters_json())
    invisible(TRUE)
  }

  observeEvent(input$btn_search, {
    req(rv$user)
    execute_search(input$search_query)
    log_user_access(conn, rv$user, action = "BUSCA", details = sprintf("Consulta: '%s'", input$search_query %||% ""))
    if (!identical(rv$v12_main, "op")) navigate_v12("op", "op", scroll_top = TRUE)
  })

  observeEvent(input$btn_clear_search, {
    req(rv$user)
    updateTextInput(session, "search_query", value = "")
    updateSelectInput(session, "region_filter", selected = "")
    rv$advanced_filters <- list()
    rv$v12_adv_payload <- NULL
    rv$v12_track_only <- FALSE
    session$sendCustomMessage("radar_reset_adv_rows", list())
    session$sendCustomMessage("radar_close_adv", list())
    execute_search("", save_history = FALSE)
  })

  observeEvent(input$v12_adv_payload, {
    req(rv$user)
    rv$v12_adv_payload <- input$v12_adv_payload
    if (!identical(rv$v12_main, "op")) navigate_v12("op", "op", scroll_top = FALSE)
  })

  observeEvent(input$btn_save_search, {
    current_campus <- if (nzchar(input$filter_campus %||% "")) input$filter_campus else "Park"
    showModal(modalDialog(
      title = "Salvar busca atual",
      textInput("save_search_name", "Nome da busca", value = paste0("Busca ", format(Sys.time(), "%d/%m %H:%M"))),
      selectInput("save_search_campus", "Unidade do Ecossistema associada", choices = ECO_ORDER, selected = current_campus),
      checkboxInput("save_search_alert", "Preparar alerta semanal", value = TRUE),
      footer = tagList(modalButton("Cancelar"), actionButton("confirm_save_search", "Salvar", class = "btn-primary"))
    ))
  })

  observeEvent(input$confirm_save_search, {
    req(conn)
    payload <- jsonlite::toJSON(
      list(adv = rv$v12_adv_payload, campus = input$filter_campus %||% "", fin = input$filter_funder %||% "", abr = input$region_filter %||% ""),
      auto_unbox = TRUE, null = "null"
    )
    save_named_search(
      conn,
      input$save_search_name %||% "Busca sem nome",
      input$search_query %||% "",
      payload,
      as.integer(isTRUE(input$save_search_alert)),
      campus = input$save_search_campus %||% "Todos"
    )
    removeModal()
    refresh_data()
    session$sendCustomMessage("radar_toast", list(message = "Busca salva em Administração · Buscas salvas"))
  })

  # Navegação e interações v12
  observeEvent(input$v12_nav, {
    req(rv$user)
    p <- input$v12_nav
    req(is.list(p) && nzchar(p$main %||% ""))
    unit <- if (nzchar(p$unit %||% "")) p$unit else NULL
    sub <- if (nzchar(p$sub %||% "")) p$sub else p$main
    navigate_v12(p$main, sub, unit = unit, from_vg = FALSE, scroll_top = TRUE)
  })

  observeEvent(input$btn_hero_explore, {
    req(rv$user)
    navigate_v12("op", "op", scroll_top = TRUE)
  })

  observeEvent(input$v12_chamadas_ver_todas, {
    req(rv$user)
    navigate_v12("op", "op", scroll_top = TRUE)
  })

  observeEvent(input$v12_goto_cat_tip, {
    req(rv$user)
    navigate_v12("adm", "cat", scroll_top = TRUE)
  })

  observeEvent(input$v12_radar_unit_jump, {
    req(rv$user)
    u <- input$v12_radar_unit_jump$unit %||% ""
    req(u %in% ECO_ORDER)
    from_vg <- identical(rv$v12_main, "vg")
    navigate_v12("op", paste0("c:", u), unit = u, from_vg = from_vg, scroll_top = TRUE)
  })

  observeEvent(input$v12_back_vg, {
    req(rv$user)
    navigate_v12("vg", "vg", from_vg = FALSE, scroll_top = TRUE)
  })

  observeEvent(input$v12_radar_band_sel, {
    rv$v12_radar_band <- as.character(input$v12_radar_band_sel %||% "")
  })

  observeEvent(input$v12_radar_band_toggle, {
    b <- as.character(input$v12_radar_band_toggle$band %||% "")
    new_val <- if (identical(rv$v12_radar_band, b)) "" else b
    rv$v12_radar_band <- new_val
    updateSelectInput(session, "v12_radar_band_sel", selected = new_val)
  })

  observeEvent(input$v12_radar_abr_toggle, {
    a <- as.character(input$v12_radar_abr_toggle$abr %||% "")
    rv$v12_radar_abr <- if (identical(rv$v12_radar_abr, a)) "" else a
  })

  observeEvent(input$v12_radar_clear, {
    rv$v12_radar_band <- ""
    rv$v12_radar_abr <- ""
    updateSelectInput(session, "v12_radar_band_sel", selected = "")
  })

  observeEvent(input$v12_btn_track_toggle, {
    req(rv$user)
    rv$v12_track_only <- !isTRUE(rv$v12_track_only)
    if (isTRUE(rv$v12_track_only) && identical(input$filter_status %||% "", "aberto")) {
      updateSelectInput(session, "filter_status", selected = "")
    }
    if (!identical(rv$v12_main, "op")) navigate_v12("op", "op", scroll_top = TRUE)
  })

  observeEvent(input$v12_open_detail, {
    req(rv$user)
    id <- as.character(input$v12_open_detail$id %||% "")
    req(nzchar(id))
    rv$v12_drawer_id <- id
    rv$selected_tracked_id <- id
    session$sendCustomMessage("radar_open_drawer", list())
  })

  observeEvent(input$v12_toggle_star, {
    req(rv$user)
    req(conn)
    id <- as.character(input$v12_toggle_star$id %||% "")
    req(nzchar(id))
    tracked_ids <- if (nrow(rv$tracked) > 0 && "id_oportunidade" %in% names(rv$tracked)) as.character(rv$tracked$id_oportunidade) else character()
    if (id %in% tracked_ids) {
      delete_tracked_opportunity(conn, id)
      session$sendCustomMessage("radar_toast", list(message = "Deixou de acompanhar"))
    } else {
      track_opportunity(conn, id, status_usuario = "acompanhando", observacoes = "")
      session$sendCustomMessage("radar_toast", list(message = "Oportunidade acompanhada"))
    }
    rv$tracked <- tibble::as_tibble(db_qry(conn, "SELECT * FROM editais_rastreados"))
  })

  observeEvent(input$btn_collect_official, {
    req(rv$user)
    if (!isTRUE(rv$is_dev_diretoria)) {
      showNotification("Acesso negado: apenas Diretoria, Superintendência e Desenvolvedores podem atualizar a base.", type = "error")
      return()
    }
    if (isTRUE(rv$collecting)) {
      show_progress_modal()
      return()
    }
    available_sources <- rv$sources
    available_sources <- available_sources[region_matches(available_sources$pais, input$region_filter), , drop = FALSE]
    
    choices <- stats::setNames(available_sources$id_fonte, paste0(available_sources$sigla, " — ", available_sources$nome_fonte))
    default_sel <- available_sources$id_fonte
    
    showModal(modalDialog(
      title = "Atualizar base a partir das fontes oficiais",
      easyClose = TRUE,
      size = "l",
      p("A coleta parte diretamente das URLs oficiais cadastradas, percorre paginação quando detectada e enriquece os metadados via IA quando a IA estiver configurada."),
      selectizeInput("collect_sources", "Fontes a coletar", choices = choices, selected = default_sel, multiple = TRUE),
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        numericInput("collect_max_pages", "Máx. páginas por fonte", value = 10, min = 1, max = 50),
        numericInput("collect_max_records", "Máx. registros por fonte", value = 60, min = 1, max = 500),
        checkboxInput("collect_use_ai", "Usar IA para enriquecimento", value = ai_available())
      ),
      checkboxInput("collect_export", "Salvar CSV, RDS e XLSX ao final", value = TRUE),
      checkboxInput("collect_reset_db", "Zerar oportunidades antes de coletar (preencher do zero)", value = FALSE),
      footer = tagList(modalButton("Cancelar"), actionButton("confirm_collect_official", "Executar coleta", class = "btn-success"))
    ))
  })

  observeEvent(input$confirm_collect_official, {
    req(rv$user)
    if (!isTRUE(rv$is_dev_diretoria)) {
      showNotification("Acesso negado: apenas Diretoria, Superintendência e Desenvolvedores podem atualizar a base.", type = "error")
      return()
    }
    if (is.null(conn)) {
      showNotification("Erro: Conexão com o banco de dados indisponível.", type = "error")
      return()
    }
    removeModal()

    log_user_access(conn, rv$user, action = "ATUALIZAR_BASE", details = sprintf("Coleta iniciada para %d fontes", length(input$collect_sources)))

    if (isTRUE(rv$collecting) || isTRUE(.GlobalEnv$.global_scraping_active)) {
      showNotification("A coleta de dados já está em andamento em segundo plano por outro processo.", type = "warning")
      return()
    }

    # Inicializa as variáveis de progresso e exibe o modal
    progress_rv$step <- 0
    progress_rv$total <- length(input$collect_sources)
    progress_rv$percentage <- 0
    progress_rv$detail <- "Iniciando processamento das fontes..."
    progress_rv$phase <- "Scraping"
    progress_rv$logs <- "Inicializando...\n"
    progress_rv$status <- "running"
    
    show_progress_modal()

    # Limpa arquivos de logs anteriores para evitar mostrar lixo
    status_file <- app_file("logs", "collection_status.json")
    log_file <- app_file("logs", "collection_modal_log.txt")
    try({
      if (file.exists(status_file)) file.remove(status_file)
      if (file.exists(log_file)) file.remove(log_file)
    }, silent = TRUE)

    rv$collecting <- TRUE
    .GlobalEnv$.global_scraping_active <- TRUE
    rv$bg_start_time <- Sys.time()
    updateActionButton(session, "btn_collect_official", label = "Coletando...")
    showNotification("Coleta iniciada. Acompanhe pelo modal de progresso.", type = "message", id = "bg_collect_notif", duration = 8)

    # Parametros para o processo filho (passados explicitamente como args)
    bg_args <- list(
      app_dir_bg      = app_dir,
      source_ids_bg   = input$collect_sources,
      max_pages_bg    = input$collect_max_pages,
      max_records_bg  = input$collect_max_records,
      use_ai_bg       = isTRUE(input$collect_use_ai),
      export_dir_bg   = export_dir,
      log_path_bg     = log_path,
      do_export_bg    = isTRUE(input$collect_export),
      reset_db_bg     = isTRUE(input$collect_reset_db),
      db_path_bg      = db_path,
      helper_files_bg = COLLECTOR_HELPER_FILES,
      status_file_bg  = normalizePath(status_file, winslash = "/", mustWork = FALSE),
      log_file_bg     = normalizePath(log_file, winslash = "/", mustWork = FALSE),
      database_url_bg = if (exists(".pg_remote_unavailable") && isTRUE(.pg_remote_unavailable)) "" else Sys.getenv("DATABASE_URL"),
      ai_env_vars     = list(
        BLUESMINDS_API_KEY= Sys.getenv("BLUESMINDS_API_KEY"),
        GEMINI_API_KEY    = Sys.getenv("GEMINI_API_KEY"),
        OPENAI_API_KEY    = Sys.getenv("OPENAI_API_KEY"),
        NVIDIA_API_KEY    = Sys.getenv("NVIDIA_API_KEY"),
        ANTHROPIC_API_KEY = Sys.getenv("ANTHROPIC_API_KEY"),
        GROQ_API_KEY      = Sys.getenv("GROQ_API_KEY"),
        OPENROUTER_API_KEY= Sys.getenv("OPENROUTER_API_KEY"),
        DEEPSEEK_API_KEY  = Sys.getenv("DEEPSEEK_API_KEY"),
        AI_PROVIDER       = Sys.getenv("AI_PROVIDER"),
        AI_MODEL          = Sys.getenv("AI_MODEL"),
        AI_API_KEY        = Sys.getenv("AI_API_KEY"),
        AI_API_URL        = Sys.getenv("AI_API_URL"),
        EU_API_PROXY_URL  = Sys.getenv("EU_API_PROXY_URL")
      )
    )

    message(sprintf("[callr] Lançando processo background. Parent PID: %d", Sys.getpid()))

    # Executa a coleta em um processo R completamente separado via callr::r_bg()
    rv$bg_process <- callr::r_bg(
      func = function(app_dir_bg, source_ids_bg, max_pages_bg, max_records_bg,
                      use_ai_bg, export_dir_bg, log_path_bg, do_export_bg,
                      db_path_bg, helper_files_bg, status_file_bg, log_file_bg,
                      database_url_bg, ai_env_vars, reset_db_bg = FALSE) {
        
        # Configura biblioteca local no processo filho
        local_libs_bg <- file.path(app_dir_bg, "R_libs")
        if (dir.exists(local_libs_bg)) {
          .libPaths(c(local_libs_bg, .libPaths()))
        }

        # Carrega pacotes essenciais
        for (pkg in c("DBI", "RSQLite", "jsonlite", "digest", "dplyr", "purrr",
                      "stringr", "httr2", "rvest", "xml2", "lubridate", "tibble",
                      "readr", "writexl")) {
          library(pkg, character.only = TRUE)
        }

        # Configura variáveis de ambiente de IA
        for (name in names(ai_env_vars)) {
          val <- ai_env_vars[[name]]
          if (nzchar(val)) {
            args <- list(val)
            names(args) <- name
            do.call(Sys.setenv, args)
          }
        }

        # Propaga DATABASE_URL para o processo filho (garantia explícita do
        # contrato com o callr, mesmo que o ambiente do processo pai mude)
        if (nzchar(database_url_bg)) {
          Sys.setenv(DATABASE_URL = database_url_bg)
        }

        # Carrega os helpers do app — lista única de módulos do pipeline de coleta
        # (inclui helpers_status.R: coletores dependem de status_today via helpers de datas)
        for (helper_file_bg in helper_files_bg) {
          helper_path_bg <- file.path(app_dir_bg, helper_file_bg)
          if (!file.exists(helper_path_bg)) {
            stop(sprintf("Helper do pipeline de coleta ausente no bg-job: %s", helper_path_bg), call. = FALSE)
          }
          source(helper_path_bg, local = TRUE, encoding = "UTF-8")
        }

        # Conexão própria do processo filho: Postgres (DATABASE_URL) ou SQLite local
        bg_conn <- conectar_banco(db_path_bg)
        on.exit(DBI::dbDisconnect(bg_conn), add = TRUE)

        if (isTRUE(reset_db_bg)) {
          n_del <- reset_opportunities_db(bg_conn)
          message(sprintf("[callr] Base zerada para reconstrucao (%d registro(s) removido(s)).", as.integer(n_del %||% 0L)))
        }

        collect_all_sources(
          conn               = bg_conn,
          source_ids         = source_ids_bg,
          max_pages          = max_pages_bg,
          max_records_per_source = max_records_bg,
          use_ai             = use_ai_bg,
          export_dir         = export_dir_bg,
          log_path           = log_path_bg,
          do_export          = do_export_bg,
          progress_cb        = NULL,
          status_file        = status_file_bg,
          modal_log_file     = log_file_bg
        )
      },
      args = bg_args,
      stdout = file.path(app_dir, "logs", "collection_stdout.log"),
      stderr = file.path(app_dir, "logs", "collection_stderr.log"),
      supervise = TRUE
    )
    bg_proc_ref <<- rv$bg_process
  })

  # Deriva status operacional e campi canônicos uma única vez quando a base é carregada/atualizada
  opportunities_prepared <- reactive({
    req(rv$user)
    df <- rv$opportunities
    if (nrow(df) == 0) return(df)
    df$derived_status <- derive_status_df(df)
    eco_list <- row_eco_units(df)
    df$eco_units_col <- I(eco_list)
    df$campi_display <- vapply(eco_list, function(v) paste(v, collapse = ", "), character(1))
    df
  })

  base_results <- reactive({
    req(rv$user)
    df <- opportunities_prepared()
    if (nrow(df) == 0) return(df)
    query <- rv$current_query
    if (nzchar(query)) {
      df <- tryCatch(apply_boolean_search(df, query, text_cols = c("titulo", "subtitulo", "descricao_resumida", "descricao_completa", "palavras_chave", "area_tematica", "elegibilidade")), error = function(e) df)
    }
    df <- tryCatch(compute_adherence_score(df, conn, query, signature = interest_sig()), error = function(e) {
      message("[UI] erro compute_adherence_score: ", conditionMessage(e))
      if (!"score_aderencia" %in% names(df)) df$score_aderencia <- 0
      df
    })
    df
  })

  # Base de oportunidades abertas + elegíveis (usada pelo Radar v12 e Hero)
  v12_open_eligible_base <- reactive({
    df <- base_results()
    if (is.null(df) || nrow(df) == 0L) return(tibble::tibble())
    keep <- df$derived_status %in% c("aberto", "encerrando") &
      isTRUE_vec(df$elegivel) &
      !isTRUE_vec(df$tipo_contratacao_servico)
    df[keep, , drop = FALSE]
  })

  isTRUE_vec <- function(x) {
    !is.na(x) & as.logical(x)
  }

  apply_sidebar_filters <- function(df, include_campus = TRUE) {
    if (nrow(df) == 0L) return(df)
    if (!"derived_status" %in% names(df) || length(df$derived_status) != nrow(df)) {
      df$derived_status <- derive_status_df(df)
    }

    # Abrangência geográfica por nível (Bahia, Brasil inclui Bahia, Internacional)
    abr_sel <- as.character(input$region_filter %||% "")
    if (nzchar(abr_sel) && !identical(abr_sel, "Todas")) {
      if (identical(abr_sel, "BA")) {
        df <- df[df$abrangencia_nivel == "Bahia", , drop = FALSE]
      } else if (identical(abr_sel, "BR")) {
        df <- df[df$abrangencia_nivel %in% c("Bahia", "Brasil"), , drop = FALSE]
      } else if (identical(abr_sel, "INT")) {
        df <- df[df$abrangencia_nivel == "Internacional", , drop = FALSE]
      }
    }

    # Unidade / Campus do Ecossistema
    if (isTRUE(include_campus)) {
      sel_eco <- as.character(input$filter_campus %||% "")
      sel_eco <- sel_eco[nzchar(sel_eco) & sel_eco != "Todos"]
      if (length(sel_eco) > 0L && "eco_units_col" %in% names(df)) {
        keep_eco <- vapply(df$eco_units_col, function(u) any(sel_eco %in% u), logical(1))
        df <- df[keep_eco, , drop = FALSE]
      }
    }

    # Instituição financiadora (padronizada + fallback legado)
    sel_fin <- as.character(input$filter_funder %||% "")
    sel_fin <- sel_fin[nzchar(sel_fin)]
    if (length(sel_fin) > 0L && nrow(df) > 0L) {
      df <- df[df$entidade_std %in% sel_fin | df$entidade %in% sel_fin, , drop = FALSE]
    }

    # Situação da oportunidade
    sel_stat <- as.character(input$filter_status %||% "")
    sel_stat <- sel_stat[nzchar(sel_stat)]
    if (length(sel_stat) > 0L && nrow(df) > 0L) {
      sel_s <- tolower(gsub(" ", "_", sel_stat))
      targets <- character()
      if ("aberto" %in% sel_s) targets <- c(targets, "aberto", "encerrando")
      if ("desconhecido" %in% sel_s) targets <- c(targets, "desconhecido")
      if ("encerrado" %in% sel_s) targets <- c(targets, "encerrado")
      if ("em_breve" %in% sel_s) targets <- c(targets, "em_breve")
      df <- df[df$derived_status %in% unique(c(targets, sel_s)), , drop = FALSE]
    }

    # Categoria da oportunidade
    sel_type <- as.character(input$filter_type %||% "")
    sel_type <- sel_type[nzchar(sel_type)]
    if (length(sel_type) > 0L && nrow(df) > 0L) {
      df <- df[df$tipo_oportunidade %in% sel_type, , drop = FALSE]
    }

    # Categoria de pesquisa
    sel_cp <- as.character(input$filter_cat_pesq %||% "")
    if (nzchar(sel_cp) && nrow(df) > 0L) {
      df <- df[df$categoria_pesquisa == sel_cp, , drop = FALSE]
    }

    # Filtro de Acompanhadas (Estrela)
    if (isTRUE(rv$v12_track_only) && nrow(df) > 0L) {
      tr_ids <- if (nrow(rv$tracked) > 0 && "id_oportunidade" %in% names(rv$tracked)) as.character(rv$tracked$id_oportunidade) else character()
      df <- df[df$id_registro %in% tr_ids, , drop = FALSE]
    }

    # Período lateral (Mês / Ano)
    sel_month <- as.character(input$filter_period_month %||% "todos")
    sel_year <- as.character(input$filter_period_year %||% "todos")
    if (nrow(df) > 0L && ((nzchar(sel_month) && !identical(sel_month, "todos")) || (nzchar(sel_year) && !identical(sel_year, "todos")))) {
      dl_dates <- parse_date_safe(df$data_limite)
      keep_p <- !is.na(dl_dates)
      if (!identical(sel_year, "todos")) keep_p <- keep_p & (format(dl_dates, "%Y") == sel_year)
      if (!identical(sel_month, "todos")) {
        dl_m <- suppressWarnings(as.character(as.integer(format(dl_dates, "%m"))))
        keep_p <- keep_p & !is.na(dl_m) & (dl_m == sel_month)
      }
      df <- df[keep_p, , drop = FALSE]
    }

    # Filtros avançados v12 (linhas E/OU + prazo)
    adv <- rv$v12_adv_payload
    if (!is.null(adv) && nrow(df) > 0L) {
      rows_list <- adv$rows
      if (is.list(rows_list) && length(rows_list) > 0L) {
        comb_result <- NULL
        for (rw in rows_list) {
          terms <- tolower(normalize_text(trimws(unlist(rw$v %||% list()))))
          terms <- terms[nzchar(terms)]
          if (length(terms) == 0L) next
          fld <- as.character(rw$f %||% "Palavras-chave e temas")
          hay <- switch(fld,
            "Título" = df$titulo,
            "Instituição financiadora" = paste(df$entidade_std, df$entidade),
            "Tipo de oportunidade" = df$tipo_oportunidade,
            "País ou abrangência" = df$abrangencia_display,
            "Campus" = df$campi_display,
            paste(df$titulo, df$objeto_display, df$campi_display, df$palavras_chave, df$area_tematica)
          )
          hay_norm <- tolower(normalize_text(as.character(hay %||% "")))
          row_match <- Reduce(`|`, lapply(terms, function(tm) grepl(tm, hay_norm, fixed = TRUE)))
          comb_result <- if (is.null(comb_result)) row_match else if (identical(rw$op, "OU")) (comb_result | row_match) else (comb_result & row_match)
        }
        if (!is.null(comb_result)) df <- df[comb_result, , drop = FALSE]
      }
      pz <- as.character(adv$prazo %||% "")
      if (nzchar(pz) && nrow(df) > 0L) {
        if (identical(pz, "per")) {
          d_de <- parse_date_safe(adv$de %||% "")
          d_ate <- parse_date_safe(adv$ate %||% "")
          d_dl <- parse_date_safe(df$data_limite)
          ok <- !is.na(d_dl)
          if (!is.na(d_de)) ok <- ok & (d_dl >= d_de)
          if (!is.na(d_ate)) ok <- ok & (d_dl <= d_ate)
          df <- df[ok, , drop = FALSE]
        } else {
          n_dias <- suppressWarnings(as.integer(pz))
          if (!is.na(n_dias)) {
            dias_v <- deadline_days_remaining(df$data_limite)
            df <- df[!is.na(dias_v) & dias_v >= 0L & dias_v <= n_dias, , drop = FALSE]
          }
        }
      }
    }

    if (nrow(df) == 0L) return(df)
    has_query <- nzchar(trimws(rv$current_query %||% ""))
    if (has_query) {
      dplyr::arrange(df, status_sort_rank(derived_status), dplyr::desc(score_aderencia), date_sort_key_ymd(data_limite))
    } else {
      dplyr::arrange(df, status_sort_rank(derived_status), date_sort_key_ymd(data_limite), dplyr::desc(score_aderencia))
    }
  }

  sidebar_filtered_results <- reactive({
    if (is.null(rv$user)) return(tibble::tibble())
    df <- base_results()
    if (nrow(df) == 0) return(df)
    apply_sidebar_filters(df, include_campus = FALSE)
  })

  filtered_results <- reactive({
    if (is.null(rv$user)) return(tibble::tibble())
    df <- base_results()
    if (nrow(df) == 0) return(df)
    apply_sidebar_filters(df, include_campus = TRUE)
  })

  # Atualiza opções dos filtros laterais incluindo categorias customizadas
  observe({
    opps <- rv$opportunities
    req(nrow(opps) > 0)
    custom <- rv$user_categories
    extra_op <- if (nrow(custom) > 0) custom$nome[custom$tipo == "oportunidade"] else character()
    extra_pesq <- if (nrow(custom) > 0) custom$nome[custom$tipo == "pesquisa"] else character()

    funder_vals <- sort(unique(opps$entidade_std[nzchar(opps$entidade_std)]))
    funder_choices <- c("Todas as instituições" = "", stats::setNames(funder_vals, funder_vals))
    updateSelectInput(session, "filter_funder", choices = funder_choices, selected = isolate(input$filter_funder %||% ""))

    present_types <- unique(opps$tipo_oportunidade[!is.na(opps$tipo_oportunidade) & opps$tipo_oportunidade != ""])
    all_types <- sort(unique(c(intersect(TIPOS_OPORTUNIDADE, present_types), present_types, extra_op)))
    type_choices <- c("Todas as categorias" = "", stats::setNames(all_types, all_types))
    updateSelectInput(session, "filter_type", choices = type_choices, selected = isolate(input$filter_type %||% ""))

    base_pesq <- c(
      "Financiamento de atividades acadêmicas",
      "Colaboração internacional em projetos de pesquisa",
      "Contratação de serviço"
    )
    all_pesq <- unique(c(base_pesq, extra_pesq))
    pesq_choices <- c("Todas" = "", stats::setNames(all_pesq, all_pesq))
    updateSelectInput(session, "filter_cat_pesq", choices = pesq_choices, selected = isolate(input$filter_cat_pesq %||% ""))
  })

  # Restaurar filtros laterais: retorna sempre ao padrão Situação = Aberto
  observeEvent(input$btn_clear_filters, {
    updateSelectInput(session, "filter_campus", selected = "")
    updateSelectInput(session, "filter_funder", selected = "")
    updateSelectInput(session, "filter_status", selected = "aberto")
    updateSelectInput(session, "filter_type", selected = "")
    updateSelectInput(session, "filter_cat_pesq", selected = "")
    updateSelectInput(session, "filter_period_month", selected = "todos")
    updateSelectInput(session, "filter_period_year", selected = "todos")
    session$sendCustomMessage("radar_toast", list(message = "Filtros restaurados: só oportunidades abertas"))
  })

  # ==============================================================================
  # ==============================================================================
  # GERAÇÃO DE RELATÓRIO DE EDITAIS ABERTOS POR ADERÊNCIA E CAMPUS
  # ==============================================================================
  rv$report_generated_data <- NULL

  open_adherence_report_modal <- function() {
    sel_default <- if (length(input$filter_campus) > 0 && !"Todos" %in% input$filter_campus) {
      input$filter_campus[[1]]
    } else {
      ""
    }
    rv$report_generated_data <- NULL

    showModal(modalDialog(
      title = tags$div(
        style = "display: flex; align-items: center; gap: 10px;",
        tags$i(class = "fa fa-file-invoice text-primary", style = "font-size: 1.5rem;"),
        tags$span(style = "font-weight: 700; color: #004691;", "Gerador de Relatório de Editais Abertos")
      ),
      size = "l",
      easyClose = TRUE,
      tags$div(
        style = "margin-bottom: 1.25rem;",
        tags$p(
          style = "font-size: 0.95rem; color: #475569; margin-bottom: 1rem; line-height: 1.4;",
          "Gera um relatório formatado com ",
          tags$strong("até 3 oportunidades abertas de maior aderência"),
          " para a unidade selecionada do Ecossistema SENAI CIMATEC."
        ),
        tags$div(
          style = "background: #f8fafc; border: 1px solid #e2e8f0; border-radius: 8px; padding: 1.25rem; margin-bottom: 1rem;",
          selectInput(
            "report_campus_select",
            label = tags$span(
              style = "font-weight: 700; color: #1e293b; display: block; margin-bottom: 0.5rem;",
              tags$i(class = "fa fa-university text-primary me-1"), " Selecione o Ecossistema / Campus CIMATEC (Obrigatório):"
            ),
            choices = c(
              "Selecione uma unidade..." = "",
              "🚀 Aeroespacial" = "Aeroespacial",
              "🌾 Sertão" = "Sertão",
              "🌊 Mar (Naval & Offshore)" = "Mar",
              "💻 Digital (TI & IA)" = "Digital",
              "🏢 Sede e Park (Manufatura)" = "Sede e Park",
              "💡 Startups & Inovação" = "Startups",
              "🎓 Universidade" = "Universidade"
            ),
            selected = sel_default,
            selectize = FALSE, width = "100%"
          )
        ),
        actionButton(
          "btn_do_generate_report",
          " Gerar Relatório de Editais Abertos",
          class = "btn-primary w-100",
          icon = icon("wand-magic-sparkles"),
          style = "font-weight: 700; padding: 0.75rem; border-radius: 6px; box-shadow: 0 2px 4px rgba(0,70,145,0.2);"
        )
      ),
      uiOutput("report_content_container"),
      footer = tagList(
        modalButton("Fechar")
      )
    ))
  }

  observeEvent(input$btn_open_report_modal, {
    req(isTRUE(input$btn_open_report_modal > 0))
    open_adherence_report_modal()
  }, ignoreInit = TRUE)

  observeEvent(input$btn_overview_open_report, {
    req(isTRUE(input$btn_overview_open_report > 0))
    open_adherence_report_modal()
  }, ignoreInit = TRUE)

  observeEvent(input$btn_goto_oportunidades, {
    req(rv$user)
    navigate_v12("op", "op", scroll_top = TRUE)
  }, ignoreInit = TRUE)

  observeEvent(input$btn_do_generate_report, {
    # Usa base_results() (ou recalcula com a conexão real conn) para que o score_aderencia
    # seja exatamente o mesmo exibido na tabela principal "Resultados & Editais"
    opps <- tryCatch(base_results(), error = function(e) NULL)
    if (is.null(opps) || nrow(opps) == 0L) {
      opps <- rv$opportunities
      req(nrow(opps) > 0)
      opps <- tryCatch(
        compute_adherence_score(opps, conn, rv$current_query %||% "", signature = interest_sig()),
        error = function(e) {
          if (!"score_aderencia" %in% names(opps)) opps$score_aderencia <- 0
          opps
        }
      )
    }

    sel_campus <- trimws(input$report_campus_select %||% "")

    # Exige obrigatoriamente que o Campus seja escolhido
    if (!nzchar(sel_campus)) {
      showNotification(
        "Por favor, selecione obrigatoriamente um Campus CIMATEC para gerar o relatório.",
        type = "warning",
        duration = 5
      )
      return()
    }

    # 1. Filtra oportunidades do campus selecionado com a mesma regra da tabela principal
    matches_campus <- campus_match_mask(opps, sel_campus)
    if (!sel_campus %in% names(CAMPUS_SEARCH_QUERIES)) {
      comb_text <- paste(opps$campus %||% "", opps$titulo %||% "", opps$descricao_resumida %||% "", opps$area_tematica %||% "", opps$palavras_chave %||% "")
      matches_campus <- matches_campus | grepl(sel_campus, comb_text, ignore.case = TRUE)
    }

    df_filtered <- opps[matches_campus, , drop = FALSE]
    if (nrow(df_filtered) == 0L) {
      df_filtered <- opps
    }

    # 2. Gera o relatório com até 3 oportunidades abertas de maior aderência real
    rep_result <- generate_adherence_report(df_filtered, max_items = 3L)
    rep_result$campus_name <- sel_campus
    rv$report_generated_data <- rep_result
  })

  output$report_content_container <- renderUI({
    rep_data <- rv$report_generated_data
    if (is.null(rep_data)) return(NULL)

    if (rep_data$count == 0L) {
      return(tags$div(
        class = "alert alert-warning mt-3",
        tags$i(class = "fa fa-exclamation-triangle me-2"),
        tags$strong("Atenção: "),
        "Nenhum edital com status 'Aberto' foi encontrado para o Campus ",
        tags$strong(rep_data$campus_name %||% "selecionado"),
        " no momento da geração do relatório."
      ))
    }

    tags$div(
      style = "margin-top: 1.5rem;",
      tags$div(
        style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 0.75rem; flex-wrap: wrap; gap: 0.5rem;",
        tags$div(
          tags$span(class = "badge bg-success", style = "font-size: 0.85rem; padding: 0.4rem 0.6rem;",
                    sprintf("%d edital(is) aberto(s) com maior aderência", rep_data$count)),
          tags$span(class = "text-muted ms-2", style = "font-size: 0.85rem;",
                    sprintf("Campus %s | %s", rep_data$campus_name, format(Sys.time(), "%d/%m/%Y às %H:%M")))
        ),
        tags$div(
          style = "display: flex; gap: 0.5rem;",
          tags$button(
            id = "btn_copy_report",
            class = "btn btn-sm btn-outline-primary",
            onclick = "copyReportToClipboard()",
            tags$i(class = "fa fa-copy me-1"), "Copiar Texto"
          ),
          downloadButton("btn_download_report_pdf", "Baixar PDF (Oficial)", class = "btn btn-sm btn-primary", icon = icon("file-pdf")),
          downloadButton("btn_download_report_docx", "Baixar DOCX", class = "btn btn-sm btn-outline-primary", icon = icon("file-word")),
          downloadButton("btn_download_report_txt", "Baixar TXT", class = "btn btn-sm btn-outline-secondary"),
          downloadButton("btn_download_report_md", "Baixar MD", class = "btn btn-sm btn-outline-secondary")
        )
      ),
      tags$textarea(
        id = "report_raw_text_area",
        style = "position: absolute; left: -9999px; top: -9999px; opacity: 0;",
        rep_data$text
      ),
      tags$div(
        style = "background: #ffffff; border: 1px solid #cbd5e1; border-radius: 8px; padding: 1.25rem; max-height: 480px; overflow-y: auto; font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif;",
        lapply(rep_data$items, function(it) {
          link_target <- if (nzchar(it$link_url) && !identical(it$link_url, "#")) {
            tags$a(href = it$link_url, target = "_blank", it$link_label, tags$i(class = "fa fa-external-link-alt ms-1", style = "font-size: 0.75rem;"))
          } else {
            tags$span(it$link_label)
          }

          tags$div(
            style = "border-bottom: 1px dashed #e2e8f0; padding-bottom: 1.25rem; margin-bottom: 1.25rem;",
            if (!is.null(it$score) && it$score > 0) {
              tags$div(
                style = "display: flex; justify-content: flex-end; margin-bottom: 0.5rem;",
                tags$span(class = "badge bg-primary", sprintf("Aderência: %d%%", it$score))
              )
            },
            tags$p(style = "margin-bottom: 0.5rem;", tags$strong("Edital: "), tags$span(style = "font-weight: 400; color: #1e293b;", it$edital)),
            tags$p(style = "margin-bottom: 0.5rem;", tags$strong("Tipo de oportunidade: "), tags$span(style = "font-weight: 400;", it$tipo)),
            tags$p(style = "margin-bottom: 0.5rem;", tags$strong("País de origem: "), tags$span(style = "font-weight: 400;", it$pais)),
            tags$p(style = "margin-bottom: 0.5rem;", tags$strong("Prazo limite de submissão: "), tags$span(style = "color: #047857; font-weight: 400;", it$prazo)),
            tags$p(style = "margin-bottom: 0.5rem;", tags$strong("Área temática: "), tags$span(style = "font-weight: 400;", it$area)),
            tags$p(style = "margin-bottom: 0.5rem; text-align: justify; line-height: 1.5;", tags$strong("Resumo: "), tags$span(style = "font-weight: 400;", it$resumo)),
            tags$p(style = "margin-bottom: 0.5rem;", tags$strong("Orçamento estimado: "), tags$span(style = "color: #b45309; font-weight: 400;", it$orcamento)),
            tags$p(style = "margin-bottom: 0;", tags$strong("Link de acesso: "), link_target)
          )
        })
      )
    )
  })

  output$btn_download_report_txt <- downloadHandler(
    filename = function() {
      sprintf("relatorio_editais_%s.txt", format(Sys.time(), "%Y%m%d_%H%M%S"))
    },
    content = function(file) {
      txt <- rv$report_generated_data$text %||% "Relatório vazio."
      writeLines(txt, file, useBytes = TRUE)
    }
  )

  output$btn_download_report_md <- downloadHandler(
    filename = function() {
      sprintf("relatorio_editais_%s.md", format(Sys.time(), "%Y%m%d_%H%M%S"))
    },
    content = function(file) {
      md <- rv$report_generated_data$markdown %||% "Relatório vazio."
      writeLines(md, file, useBytes = TRUE)
    }
  )

  output$btn_download_report_pdf <- downloadHandler(
    filename = function() {
      campus_slug <- gsub("[^a-zA-Z0-9]+", "_", tolower(rv$report_generated_data$campus_name %||% "cimatec"))
      sprintf("relatorio_editais_%s_%s.pdf", campus_slug, format(Sys.time(), "%Y%m%d_%H%M%S"))
    },
    content = function(file) {
      req(rv$report_generated_data)
      ok <- tryCatch(generate_pdf_report(rv$report_generated_data, file), error = function(e) {
        message("[RELATORIO] Falha PDF: ", conditionMessage(e)); FALSE
      })
      if (!isTRUE(ok) || !file.exists(file)) {
        showNotification("Não foi possível gerar o arquivo PDF. Tente o formato TXT/MD ou contate o suporte.", type = "error", duration = 8)
        stop("Falha ao gerar relatório PDF")
      }
    },
    contentType = "application/pdf"
  )

  output$btn_download_report_docx <- downloadHandler(
    filename = function() {
      campus_slug <- gsub("[^a-zA-Z0-9]+", "_", tolower(rv$report_generated_data$campus_name %||% "cimatec"))
      sprintf("relatorio_editais_%s_%s.docx", campus_slug, format(Sys.time(), "%Y%m%d_%H%M%S"))
    },
    content = function(file) {
      req(rv$report_generated_data)
      ok <- tryCatch(generate_docx_report(rv$report_generated_data, file), error = function(e) {
        message("[RELATORIO] Falha DOCX: ", conditionMessage(e)); FALSE
      })
      if (!isTRUE(ok) || !file.exists(file)) {
        showNotification("Não foi possível gerar o arquivo DOCX. Tente o formato TXT/MD ou contate o suporte.", type = "error", duration = 8)
        stop("Falha ao gerar relatório DOCX")
      }
    }
  )


  # Badge de usuário no cabeçalho único
  output$v12_user_badge_ui <- renderUI({
    req(rv$user)
    em <- as.character(rv$user$email %||% "usuario@fieb.org.br")
    role_lbl <- get_user_role_label(rv$user, rv$is_dev_diretoria, conn = conn)
    tags$span(
      class = "ubox",
      tags$i(class = "fa-solid fa-user"),
      tags$span(class = "u", em),
      tags$span(class = "r", role_lbl)
    )
  })
  outputOptions(output, "v12_user_badge_ui", suspendWhenHidden = FALSE)

  output$v12_track_btn_ui <- renderUI({
    req(rv$user)
    n_tr <- if (nrow(rv$tracked) > 0 && "id_oportunidade" %in% names(rv$tracked)) {
      sum(rv$tracked$id_oportunidade %in% rv$opportunities$id_registro)
    } else 0L
    actionButton(
      "v12_btn_track_toggle",
      sprintf("★ Acompanhadas (%s)", format_br_number(n_tr)),
      class = if (isTRUE(rv$v12_track_only)) "b on" else "b"
    )
  })
  outputOptions(output, "v12_track_btn_ui", suspendWhenHidden = FALSE)

  # Botão Atualizar Base (exclusivo para desenvolvedores / diretoria)
  output$btn_collect_container <- renderUI({
    if (isTRUE(rv$is_dev_diretoria)) {
      actionButton("btn_collect_official", "Atualizar base", class = "b p", icon = icon("sync"))
    } else {
      NULL
    }
  })

  output$collection_status_ui <- renderUI({
    req(rv$user)
    summary <- rv$last_collect_summary
    msg <- summary$msg %||% "Base pronta."
    inserted <- summary$inserted_now %||% NULL
    total <- summary$n_records %||% NULL
    detail <- if (!is.null(inserted) && !is.null(total)) {
      sprintf("%s | %s novos nesta rodada | %s totais na base", msg, inserted, total)
    } else {
      msg
    }
    tags$div(class = "mini-kpi", h5("Coleta"), p(detail))
  })
  output$source_counter_ui <- renderUI({
    req(rv$user)
    tags$div(class = "mini-kpi", h5("Fontes"), p(sprintf("%s fontes configuradas", nrow(rv$sources))))
  })
  output$export_status_ui <- renderUI({
    req(rv$user)
    exp <- rv$last_collect_summary$exports
    warn <- rv$last_collect_summary$export_warnings %||% character()
    msg <- if (is.null(exp) || length(exp) == 0) "Ainda sem exportações na sessão" else paste(basename(exp), collapse = " | ")
    tags$div(class = "mini-kpi", h5("Exportação"), p(msg), if (length(warn) > 0) tags$small(style = "color:#a15c00; display:block;", paste(warn, collapse = " | ")))
  })

  # Helper para timestamp mais recente da base (Visão Geral & Rodapés)
  v12_last_update_str <- reactive({
    dates_logs <- if (nrow(rv$logs) > 0 && "data_execucao" %in% names(rv$logs)) parse_datetime_safe(rv$logs$data_execucao) else as.POSIXct(character())
    dates_opps <- if (nrow(rv$opportunities) > 0 && "data_hora_coleta" %in% names(rv$opportunities)) parse_datetime_safe(rv$opportunities$data_hora_coleta) else as.POSIXct(character())
    all_dates <- c(dates_logs, dates_opps)
    all_dates <- all_dates[!is.na(all_dates)]
    if (length(all_dates) == 0) return(format(Sys.time(), "%d/%m/%Y, às %H:%M"))
    latest <- max(all_dates, na.rm = TRUE)
    if (!is.finite(as.numeric(latest))) return(format(Sys.time(), "%d/%m/%Y, às %H:%M"))
    format(latest, "%d/%m/%Y, às %H:%M")
  })

  # ─── SERVIDOR: Aba Visão Geral (Hero + Ticker + Radar + Chamadas) ─────────
  output$v12_hero_ui <- renderUI({
    req(rv$user)
    df <- opportunities_prepared()
    ab <- if (nrow(df) > 0L) df[df$derived_status %in% c("aberto", "encerrando"), , drop = FALSE] else df
    n_ab <- nrow(ab)
    urg <- if (nrow(ab) > 0L) sum(!is.na(deadline_days_remaining(ab$data_limite)) & deadline_days_remaining(ab$data_limite) <= 14L & deadline_days_remaining(ab$data_limite) >= 0L) else 0L
    n_src <- if (nrow(rv$sources) > 0L) nrow(rv$sources) else length(unique(df$entidade_std))
    vals <- suppressWarnings(as.numeric(ab$valor_num %||% NA_real_))
    vals <- vals[!is.na(vals) & is.finite(vals) & vals > 0]
    val_html <- if (length(vals) > 0L) {
      tags$div(class = "n", style = "font-size:28px;line-height:40px", format_valor_display(sum(vals)))
    } else {
      tags$div(class = "n na", "Não informado")
    }
    tags$section(
      class = "hero",
      tags$div(
        tags$div(class = "eb", "INTELIGÊNCIA EM FOMENTO · NEI · SENAI CIMATEC"),
        tags$h2("RADAR DA INOVAÇÃO"),
        tags$div(class = "hsub", "Plataforma piloto de prospecção de oportunidades de financiamento de atividades acadêmicas e de colaboração internacional em projetos de pesquisa para o ecossistema SENAI CIMATEC."),
        tags$div(class = "upd", sprintf("Base atualizada em %s.", v12_last_update_str())),
        actionButton("btn_hero_explore", "EXPLORAR OPORTUNIDADES →", class = "cta")
      ),
      tags$div(
        class = "hk",
        tags$div(
          tags$div(class = "n", format_br_number(n_ab)),
          tags$div(class = "l", "Oportunidades abertas"),
          tags$div(class = "s", "Com prazo ativo para submissão")
        ),
        tags$div(
          class = "w",
          tags$div(class = "n", format_br_number(urg)),
          tags$div(class = "l", "Vencem em 14 dias"),
          tags$div(class = "s", "Chamadas com prazo imediato")
        ),
        tags$div(
          tags$div(class = "n", format_br_number(n_src)),
          tags$div(class = "l", "Agências monitoradas"),
          tags$div(class = "s", "Fundações, governo federal e internacionais")
        ),
        tags$div(
          val_html,
          tags$div(class = "l", "Valor disponível"),
          tags$div(class = "s", if (length(vals) > 0L) "Soma dos editais com valor informado" else "Campo a coletar")
        )
      )
    )
  })
  outputOptions(output, "v12_hero_ui", suspendWhenHidden = FALSE)

  output$v12_ticker_ui <- renderUI({
    req(rv$user)
    df <- v12_open_eligible_base()
    if (nrow(df) == 0L) {
      inner <- tags$span("Nenhuma chamada aberta elegível no momento")
    } else {
      dias_v <- deadline_days_remaining(df$data_limite)
      ord <- order(ifelse(is.na(dias_v), 99999L, dias_v))
      df_s <- df[ord, , drop = FALSE]
      spans <- lapply(seq_len(min(nrow(df_s), 40L)), function(i) {
        r <- df_s[i, ]
        dl_s <- format_date_ddmmyyyy(r$data_limite[[1L]])
        dl_short <- if (!identical(dl_s, "Não informado") && nchar(dl_s) >= 5L) substr(dl_s, 1L, 5L) else "a definir"
        tit_cut <- stringr::str_trunc(r$titulo[[1L]], 78L)
        tags$span(
          `data-open-id` = r$id_registro[[1L]],
          sprintf("%s · %s", r$entidade_std[[1L]], tit_cut),
          tags$em(paste0("até ", dl_short))
        )
      })
      inner <- c(spans, spans)
    }
    tags$div(
      class = "tick",
      tags$div(class = "lb", "ABERTAS"),
      tags$div(class = "vp", tags$div(class = "tr2", inner))
    )
  })
  outputOptions(output, "v12_ticker_ui", suspendWhenHidden = FALSE)

  output$v12_radar_svg_ui <- renderUI({
    req(rv$user)
    df <- v12_open_eligible_base()
    HTML(build_svg_radar_html(df, df$eco_units_col, vf_band = rv$v12_radar_band %||% "", vf_abr = rv$v12_radar_abr %||% ""))
  })
  outputOptions(output, "v12_radar_svg_ui", suspendWhenHidden = FALSE)

  output$v12_chamadas_ui <- renderUI({
    req(rv$user)
    df <- v12_open_eligible_base()
    HTML(build_chamadas_abertas_html(df, vf_band = rv$v12_radar_band %||% "", vf_abr = rv$v12_radar_abr %||% ""))
  })
  outputOptions(output, "v12_chamadas_ui", suspendWhenHidden = FALSE)

  # 5 KPIs da aba Oportunidades
  output$v12_op_kpis_ui <- renderUI({
    req(rv$user)
    df <- filtered_results()
    n_tot <- nrow(rv$opportunities)
    n_filt <- nrow(df)
    n_ab <- if (n_filt > 0L) sum(df$derived_status %in% c("aberto", "encerrando")) else 0L
    n_urg <- if (n_filt > 0L) sum(df$derived_status %in% c("aberto", "encerrando") & !is.na(deadline_days_remaining(df$data_limite)) & deadline_days_remaining(df$data_limite) <= 14L & deadline_days_remaining(df$data_limite) >= 0L) else 0L
    n_fins <- if (n_filt > 0L) length(unique(df$entidade_std)) else 0L
    vals <- if (n_filt > 0L) suppressWarnings(as.numeric(df$valor_num)) else numeric()
    vals <- vals[!is.na(vals) & is.finite(vals) & vals > 0]
    val_el <- if (length(vals) > 0L) tags$div(class = "v", style = "font-size:17px", format_valor_display(sum(vals))) else tags$div(class = "v na", "Não informado")
    tagList(
      tags$div(class = "kc", tags$span(class = "ic", tags$i(class = "fa-solid fa-folder-open")), tags$div(tags$div(class = "t", "Oportunidades mapeadas"), tags$div(class = "v", format_br_number(n_filt)), tags$div(class = "s", sprintf("de %s na base", format_br_number(n_tot))))),
      tags$div(class = "kc", tags$span(class = "ic", tags$i(class = "fa-solid fa-lock-open")), tags$div(tags$div(class = "t", "Editais abertos agora"), tags$div(class = "v", format_br_number(n_ab)), tags$div(class = "s", "com prazo ativo"))),
      tags$div(class = "kc w", tags$span(class = "ic", tags$i(class = "fa-solid fa-clock")), tags$div(tags$div(class = "t", "Prazos próximos (14 dias)"), tags$div(class = "v", format_br_number(n_urg)), tags$div(class = "s", "requerem ação rápida"))),
      tags$div(class = "kc", tags$span(class = "ic", tags$i(class = "fa-solid fa-sack-dollar")), tags$div(tags$div(class = "t", "Valor total em fomento"), val_el, tags$div(class = "s", if (length(vals) > 0L) "soma filtrada" else "campo a coletar"))),
      tags$div(class = "kc", tags$span(class = "ic", tags$i(class = "fa-solid fa-building-columns")), tags$div(tags$div(class = "t", "Instituições envolvidas"), tags$div(class = "v", format_br_number(n_fins)), tags$div(class = "s", "fontes de fomento")))
    )
  })
  outputOptions(output, "v12_op_kpis_ui", suspendWhenHidden = FALSE)

  # Helpers compartilhados de formatação de células v12
  v12_star_cell_html <- function(ids) {
    tr_ids <- if (nrow(rv$tracked) > 0 && "id_oportunidade" %in% names(rv$tracked)) as.character(rv$tracked$id_oportunidade) else character()
    vapply(as.character(ids), function(id) {
      on <- id %in% tr_ids
      sprintf('<button type="button" class="star %s" data-star-id="%s" title="%s">★</button>',
              if (on) "on" else "", htmltools::htmlEscape(id, attribute = TRUE),
              if (on) "Deixar de acompanhar" else "Acompanhar")
    }, character(1))
  }

  v12_ader_cell_html <- function(scores, fallback_lvl = NULL) {
    vapply(seq_along(scores), function(i) {
      sc <- suppressWarnings(as.numeric(scores[[i]]))
      lvl_raw <- if (!is.null(fallback_lvl) && length(fallback_lvl) >= i) fallback_lvl[[i]] else NA_character_
      niv <- v12_adherence_level(sc, lvl_raw)
      tg_c <- switch(niv, "Muito alta" = "ma", "Alta" = "a", "Média" = "m", "b")
      col <- switch(niv, "Muito alta" = "#0b2a5b", "Alta" = "#0b2a5b", "Média" = "#2f5fb3", "#9ca3af")
      if (!is.na(sc) && is.finite(sc)) {
        sprintf('<div class="abar"><b>%.0f%%</b><div class="t"><i style="width:%.0f%%;background:%s"></i></div><span class="tg %s">%s</span></div>',
                sc, pmin(100, pmax(0, sc)), col, tg_c, toupper(niv))
      } else {
        sprintf('<span class="tg %s">%s</span>', tg_c, toupper(niv))
      }
    }, character(1))
  }

  v12_prazo_cell_html <- function(dates, statuses) {
    d_vec <- deadline_days_remaining(dates)
    vapply(seq_along(dates), function(i) {
      lz <- deadline_light_html(dates[[i]], statuses[[i]])
      p_str <- format_date_ddmmyyyy(dates[[i]])
      d <- d_vec[[i]]
      if (identical(p_str, "Não informado")) {
        paste0(lz, '<span class="na">Não informado</span>')
      } else if (!is.na(d) && d >= 0L && d < 15L && statuses[[i]] %in% c("aberto", "encerrando")) {
        d_tag <- if (d == 0L) "hoje" else if (d == 1L) "1 dia" else sprintf("%d dias", d)
        sprintf('<span style="white-space:nowrap">%s%s</span> <span class="tg pz">%s</span>', lz, p_str, d_tag)
      } else {
        sprintf('<span style="white-space:nowrap">%s%s</span>', lz, p_str)
      }
    }, character(1))
  }

  v12_sit_cell_html <- function(statuses) {
    vapply(statuses, function(s) {
      lbl <- status_display_label(s)
      cls <- if (s %in% c("aberto", "encerrando")) "ab" else if (s == "encerrado") "en" else "n"
      sprintf('<span class="tg %s">%s</span>', cls, lbl)
    }, character(1))
  }

  v12_cons_cell_html <- function(ids) {
    vapply(as.character(ids), function(id) {
      sprintf('<button type="button" class="cons" data-open-id="%s">Consultar</button>', htmltools::htmlEscape(id, attribute = TRUE))
    }, character(1))
  }

  # ─── SERVIDOR: Tabela de Fontes Monitoradas (Administração) ────────────────
  output$admin_sources_table <- renderDT({
    req(rv$user)
    req(isTRUE(rv$is_dev_diretoria))
    src <- rv$sources
    if (nrow(src) == 0L) {
      shown <- tibble::tibble(Sigla = character(), `Instituição financiadora` = character(), `Abrangência` = character(), Método = character(), `Periodicidade` = character(), Portal = character())
    } else {
      shown <- src |>
        dplyr::transmute(
          Sigla = sigla,
          `Instituição financiadora` = nome_fonte,
          `Abrangência` = pais,
          Método = metodo_coleta,
          Periodicidade = periodicidade_atualizacao,
          Portal = vapply(url_oportunidades, link_html, character(1), label = "Acessar")
        )
    }
    DT::datatable(shown, escape = FALSE, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE, language = list(emptyTable = "Nenhuma fonte monitorada.")))
  }, server = FALSE)

  output$results_table <- renderDT({
    req(rv$user)
    df <- filtered_results()
    if (nrow(df) == 0L) {
      shown <- tibble::tibble(
        ` ` = character(),
        Oportunidade = character(),
        Tipo = character(),
        Abrangência = character(),
        `Prazo de inscrição` = character(),
        Valor = character(),
        `Campi aderentes` = character(),
        Aderência = character(),
        Situação = character(),
        Consultar = character()
      )
    } else {
      shown <- tibble::tibble(
        ` ` = v12_star_cell_html(df$id_registro),
        Oportunidade = sprintf(
          '<b>%s</b><span class="sub2">%s%s</span>',
          htmltools::htmlEscape(df$titulo),
          htmltools::htmlEscape(df$entidade_std),
          ifelse(!isTRUE_vec(df$elegivel), ' · <span style="color:#991b1b">não elegível</span>', '')
        ),
        Tipo = htmltools::htmlEscape(ifelse(nzchar(df$tipo_oportunidade %||% ""), df$tipo_oportunidade, "Não informado")),
        Abrangência = htmltools::htmlEscape(df$abrangencia_display),
        `Prazo de inscrição` = v12_prazo_cell_html(df$data_limite, df$derived_status),
        Valor = ifelse(df$valor_display == "Não informado", '<span class="na">Não informado</span>', htmltools::htmlEscape(df$valor_display)),
        `Campi aderentes` = ifelse(nzchar(df$campi_display), htmltools::htmlEscape(df$campi_display), '<span class="na">A classificar</span>'),
        Aderência = v12_ader_cell_html(df$score_aderencia),
        Situação = v12_sit_cell_html(df$derived_status),
        Consultar = v12_cons_cell_html(df$id_registro)
      )
    }
    DT::datatable(
      shown,
      escape = FALSE,
      rownames = FALSE,
      selection = "none",
      class = "dt display",
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        autoWidth = FALSE,
        language = list(
          emptyTable = "Nenhum registro encontrado com os filtros atuais",
          search = "Pesquisar:",
          lengthMenu = "Mostrar _MENU_ registros",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
          paginate = list(previous = "Anterior", `next` = "Próximo")
        ),
        columnDefs = list(
          list(targets = 0, width = "28px", orderable = FALSE, searchable = FALSE),
          list(targets = 9, orderable = FALSE, searchable = FALSE),
          dt_prazo_column_def(4),
          dt_adherence_column_def(7),
          dt_status_column_def(8)
        )
      )
    )
  }, server = FALSE)
  outputOptions(output, "results_table", suspendWhenHidden = FALSE)

  # Exportação client-side v12 (CSV, PDF paisagem, Word) respeitando filtros ativos
  v12_send_table_export <- function(kind, fmt) {
    req(rv$user)
    log_user_access(conn, rv$user, action = "EXPORTAR", details = sprintf("Exportação v12 (%s) em %s", kind, toupper(fmt)))
    upd_rod <- sprintf("Fonte: Radar da Inovação, NEI/SENAI CIMATEC. Base atualizada em %s.", v12_last_update_str())
    if (identical(kind, "op")) {
      df <- filtered_results()
      headers <- c("Oportunidade", "Instituição", "Tipo", "Abrangência", "Prazo de inscrição", "Valor", "Campi aderentes", "Aderência", "Situação")
      rows <- lapply(seq_len(nrow(df)), function(i) {
        c(
          as.character(df$titulo[[i]]),
          as.character(df$entidade_std[[i]]),
          as.character(df$tipo_oportunidade[[i]] %||% "Não informado"),
          as.character(df$abrangencia_display[[i]]),
          format_date_ddmmyyyy(df$data_limite[[i]]),
          as.character(df$valor_display[[i]]),
          as.character(df$campi_display[[i]]),
          sprintf("%.0f%% (%s)", df$score_aderencia[[i]], v12_adherence_level(df$score_aderencia[[i]])),
          status_display_label(df$derived_status[[i]])
        )
      })
      tit <- "Oportunidades · Radar da Inovação"
      fname <- "radar-oportunidades"
    } else {
      u <- rv$v12_unit %||% "Mar"
      df <- v12_unit_filtered_results()
      headers <- c("Oportunidade", "Instituição financiadora", "Aderência", "Objeto de financiamento", "Valor", "Data-limite", "Situação")
      rows <- lapply(seq_len(nrow(df)), function(i) {
        c(
          as.character(df$titulo[[i]]),
          as.character(df$entidade_std[[i]]),
          sprintf("%.0f%% (%s)", df$score_aderencia[[i]], v12_adherence_level(df$score_aderencia[[i]])),
          as.character(df$objeto_display[[i]]),
          as.character(df$valor_display[[i]]),
          format_date_ddmmyyyy(df$data_limite[[i]]),
          status_display_label(df$derived_status[[i]])
        )
      })
      tit <- sprintf("%s · Radar da Inovação", unit_display_name(u))
      fname <- paste0("radar-", gsub("[^a-z0-9]+", "-", tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", unit_display_name(u)))))
    }
    session$sendCustomMessage("radar_export_payload", list(
      format = fmt,
      filename = fname,
      title = tit,
      subtitle = sprintf("%d oportunidades com os filtros aplicados. Exportado em %s.", nrow(df), format(Sys.Date(), "%d/%m/%Y")),
      footer = upd_rod,
      headers = headers,
      rows = rows
    ))
  }

  observeEvent(input$v12_exp_op_csv, { v12_send_table_export("op", "csv") })
  observeEvent(input$v12_exp_op_pdf, { v12_send_table_export("op", "pdf") })
  observeEvent(input$v12_exp_op_doc, { v12_send_table_export("op", "doc") })
  observeEvent(input$v12_exp_unit_csv, { v12_send_table_export("unit", "csv") })
  observeEvent(input$v12_exp_unit_pdf, { v12_send_table_export("unit", "pdf") })
  observeEvent(input$v12_exp_unit_doc, { v12_send_table_export("unit", "doc") })


  # Modal de detalhes — função única usada por clique, deep-link e retry (MH-04)
  show_opportunity_modal <- function(id) {
    req(id)
    opp <- rv$opportunities |> dplyr::filter(id_registro == id)
    if (nrow(opp) == 0) return()

    # Score derivado da MESMA assinatura usada na lista (MH-01/BUG-04)
    opp_scored <- tryCatch(
      compute_adherence_score(opp, conn, rv$current_query, signature = interest_sig()),
      error = function(e) opp
    )
    dynamic_score <- if ("score_aderencia" %in% names(opp_scored)) opp_scored$score_aderencia[[1]] %||% 0 else 0

    # Status derivado em render (BUG-01/11)
    derived_status <- derive_status_df(opp)[[1]]

    # Proveniência de enriquecimento (blindada para bancos pré-migração)
    enrich_status <- tryCatch(opp$enrichment_status[[1]] %||% NA_character_, error = function(e) NA_character_)
    enrich_model <- tryCatch(opp$enrichment_model[[1]] %||% NA_character_, error = function(e) NA_character_)
    enrich_at <- tryCatch(opp$enrichment_at[[1]] %||% NA_character_, error = function(e) NA_character_)
    enrich_error <- tryCatch(opp$enrichment_error[[1]] %||% NA_character_, error = function(e) NA_character_)

    # Qualidade de dados (MH-02)
    quality_score <- compute_data_quality_score(
      list(
        titulo = if ("titulo" %in% names(opp)) opp$titulo[[1]] else NA,
        data_limite = if ("data_limite" %in% names(opp)) opp$data_limite[[1]] else NA,
        data_publicacao = if ("data_publicacao" %in% names(opp)) opp$data_publicacao[[1]] else NA
      )
    )

    # Termos casados entre assinatura e registro (BUG-04)
    matched_terms <- tryCatch(
      {
        matched_keywords(
          interest_sig(),
          paste(opp$titulo[[1]], opp$subtitulo[[1]] %||% "", opp$palavras_chave[[1]] %||% "", opp$descricao_resumida[[1]] %||% "", collapse = " "),
          keywords_extra = extract_query_terms(rv$current_query)
        )
      },
      error = function(e) character()
    )

    # Avaliação de Aderência dos 6 Núcleos Estratégicos & Campi
    naval_eval <- list(
      aderencia_naval_nivel = tryCatch(opp$aderencia_naval_nivel[[1]] %||% NA_character_, error = function(e) NA_character_),
      aderencia_naval_justificativa = tryCatch(opp$aderencia_naval_justificativa[[1]] %||% NA_character_, error = function(e) NA_character_),
      ideia_projeto_consorcio = tryCatch(opp$ideia_projeto_consorcio[[1]] %||% NA_character_, error = function(e) NA_character_)
    )
    if (is.na(naval_eval$aderencia_naval_nivel) || !nzchar(naval_eval$aderencia_naval_nivel %||% "") ||
        grepl(ADHERENCE_HEURISTIC_PATTERN, naval_eval$aderencia_naval_justificativa %||% "")) {
      naval_eval <- evaluate_naval_offshore_adherence(
        titulo = opp$titulo[[1]], descricao = opp$descricao_resumida[[1]],
        texto_bruto = opp$texto_bruto[[1]], entidade = opp$entidade[[1]], use_ai = FALSE
      )
    }

    startups_eval <- list(
      aderencia_startups_nivel = tryCatch(opp$aderencia_startups_nivel[[1]] %||% NA_character_, error = function(e) NA_character_),
      aderencia_startups_justificativa = tryCatch(opp$aderencia_startups_justificativa[[1]] %||% NA_character_, error = function(e) NA_character_),
      ideia_projeto_startups = tryCatch(opp$ideia_projeto_startups[[1]] %||% NA_character_, error = function(e) NA_character_)
    )
    if (is.na(startups_eval$aderencia_startups_nivel) || !nzchar(startups_eval$aderencia_startups_nivel %||% "") ||
        grepl(ADHERENCE_HEURISTIC_PATTERN, startups_eval$aderencia_startups_justificativa %||% "")) {
      startups_eval <- evaluate_startups_adherence(
        titulo = opp$titulo[[1]], descricao = opp$descricao_resumida[[1]],
        texto_bruto = opp$texto_bruto[[1]], entidade = opp$entidade[[1]], use_ai = FALSE
      )
    }

    sertao_eval <- list(
      aderencia_sertao_nivel = tryCatch(opp$aderencia_sertao_nivel[[1]] %||% NA_character_, error = function(e) NA_character_),
      aderencia_sertao_justificativa = tryCatch(opp$aderencia_sertao_justificativa[[1]] %||% NA_character_, error = function(e) NA_character_),
      ideia_projeto_sertao = tryCatch(opp$ideia_projeto_sertao[[1]] %||% NA_character_, error = function(e) NA_character_)
    )
    if (is.na(sertao_eval$aderencia_sertao_nivel) || !nzchar(sertao_eval$aderencia_sertao_nivel %||% "") ||
        grepl(ADHERENCE_HEURISTIC_PATTERN, sertao_eval$aderencia_sertao_justificativa %||% "")) {
      sertao_eval <- evaluate_sertao_adherence(
        titulo = opp$titulo[[1]], descricao = opp$descricao_resumida[[1]],
        texto_bruto = opp$texto_bruto[[1]], entidade = opp$entidade[[1]], use_ai = FALSE
      )
    }

    aero_eval <- list(
      aderencia_aero_nivel = tryCatch(opp$aderencia_aero_nivel[[1]] %||% NA_character_, error = function(e) NA_character_),
      aderencia_aero_justificativa = tryCatch(opp$aderencia_aero_justificativa[[1]] %||% NA_character_, error = function(e) NA_character_),
      ideia_projeto_aero = tryCatch(opp$ideia_projeto_aero[[1]] %||% NA_character_, error = function(e) NA_character_)
    )
    if (is.na(aero_eval$aderencia_aero_nivel) || !nzchar(aero_eval$aderencia_aero_nivel %||% "") ||
        grepl(ADHERENCE_HEURISTIC_PATTERN, aero_eval$aderencia_aero_justificativa %||% "")) {
      aero_eval <- evaluate_aero_adherence(
        titulo = opp$titulo[[1]], descricao = opp$descricao_resumida[[1]],
        texto_bruto = opp$texto_bruto[[1]], entidade = opp$entidade[[1]], use_ai = FALSE
      )
    }

    digital_eval <- list(
      aderencia_digital_nivel = tryCatch(opp$aderencia_digital_nivel[[1]] %||% NA_character_, error = function(e) NA_character_),
      aderencia_digital_justificativa = tryCatch(opp$aderencia_digital_justificativa[[1]] %||% NA_character_, error = function(e) NA_character_),
      ideia_projeto_digital = tryCatch(opp$ideia_projeto_digital[[1]] %||% NA_character_, error = function(e) NA_character_)
    )
    if (is.na(digital_eval$aderencia_digital_nivel) || !nzchar(digital_eval$aderencia_digital_nivel %||% "") ||
        grepl(ADHERENCE_HEURISTIC_PATTERN, digital_eval$aderencia_digital_justificativa %||% "")) {
      digital_eval <- evaluate_digital_adherence(
        titulo = opp$titulo[[1]], descricao = opp$descricao_resumida[[1]],
        texto_bruto = opp$texto_bruto[[1]], entidade = opp$entidade[[1]], use_ai = FALSE
      )
    }

    park_eval <- list(
      aderencia_park_nivel = tryCatch(opp$aderencia_park_nivel[[1]] %||% NA_character_, error = function(e) NA_character_),
      aderencia_park_justificativa = tryCatch(opp$aderencia_park_justificativa[[1]] %||% NA_character_, error = function(e) NA_character_),
      ideia_projeto_park = tryCatch(opp$ideia_projeto_park[[1]] %||% NA_character_, error = function(e) NA_character_)
    )
    if (is.na(park_eval$aderencia_park_nivel) || !nzchar(park_eval$aderencia_park_nivel %||% "") ||
        grepl(ADHERENCE_HEURISTIC_PATTERN, park_eval$aderencia_park_justificativa %||% "")) {
      park_eval <- evaluate_park_adherence(
        titulo = opp$titulo[[1]], descricao = opp$descricao_resumida[[1]],
        texto_bruto = opp$texto_bruto[[1]], entidade = opp$entidade[[1]], use_ai = FALSE
      )
    }

    # Exibir Modal Dialog com detalhes estruturados
    showModal(modalDialog(
      title = tags$div(
        style = "display: flex; justify-content: space-between; align-items: center; width: 100%;",
        tags$h3(style = "margin: 0; color: #004691; font-weight: 800; font-size: 1.4rem; white-space: normal; line-height: 1.3; text-align: left;", opp$titulo[[1]]),
        tags$button(
          type = "button",
          class = "btn-close",
          `data-bs-dismiss` = "modal",
          `aria-label` = "Close",
          style = "margin-left: 15px;"
        )
      ),
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Fechar"),
      
      # Modal Body
      tags$div(
        style = "padding: 15px 0; font-family: 'Inter', sans-serif;",

        # Banner de proveniência de enriquecimento (BUG-02/08, MH-04)
        if (!is.na(enrich_status) && enrich_status == "falha") {
          tags$div(
            class = "alert alert-warning",
            style = "margin-bottom: 20px;",
            tags$strong("Enriquecimento IA falhou"),
            tags$p("Exibindo dados extraídos heuristicamente.", style = "margin: 4px 0;"),
            tags$small(sprintf("Erro: %s", enrich_error %||% "IA indisponível")),
            tags$div(
              style = "margin-top: 8px;",
              actionButton("btn_retry_enrichment", "Tentar novamente", class = "btn-sm btn-outline-warning")
            )
          )
        } else if (!is.na(enrich_status) && nzchar(enrich_status)) {
          tags$div(
            class = "alert alert-success",
            style = "margin-bottom: 20px; padding: 10px 14px;",
            tags$strong("Enriquecido por IA"),
            tags$small(sprintf(" Modelo: %s | %s", enrich_model %||% "-", enrich_at %||% "-"))
          )
        },
        
        # Financiador e Subtítulo
        tags$div(
          style = "margin-bottom: 25px; border-left: 4px solid #e30613; padding-left: 15px;",
          tags$span(style = "font-size: 0.85rem; text-transform: uppercase; font-weight: 700; color: #e30613; letter-spacing: 0.5px;", "Entidade Financiadora"),
          tags$h4(style = "margin: 2px 0 0 0; color: #0f172a; font-weight: 700; font-size: 1.2rem;", opp$entidade[[1]]),
          if (!is.na(opp$subtitulo[[1]]) && nzchar(opp$subtitulo[[1]])) {
            tags$div(style = "font-style: italic; margin-top: 5px; font-size: 0.95rem; color: #475569;", opp$subtitulo[[1]])
          }
        ),

        # 2-Column Responsive Layout
        tags$div(
          class = "row",
          # Coluna Esquerda (7 colunas)
          tags$div(
            class = "col-md-7", style = "margin-bottom: 20px;",
            # Score de Aderência e Palavras-chave
            tags$div(
              style = "margin-bottom: 25px; background: #eff6ff; border: 1px solid #bfdbfe; border-radius: 8px; padding: 15px;",
              tags$h5(style = "color: #1e40af; font-weight: 700; margin-bottom: 12px; font-size: 1rem; text-transform: uppercase; letter-spacing: 0.5px;", "Aderência ao CIMATEC"),
              tags$div(
                style = "margin-bottom: 10px;",
                tags$strong("Aderência geral ao Ecossistema SENAI CIMATEC:"),
                tags$div(style = "font-size: 0.78rem; color: #475569; margin: 2px 0 6px 0;", "O detalhamento por unidade/núcleo estratégico encontra-se no quadro abaixo."),
                HTML(score_bar_html(dynamic_score))
              ),
              if (nzchar(quality_badge_html(quality_score))) {
                tags$div(
                  style = "margin-bottom: 10px;",
                  HTML(quality_badge_html(quality_score))
                )
              },
              if (length(matched_terms) > 0L) {
                tags$div(
                  style = "margin-bottom: 10px;",
                  tags$strong("Termos casados:"),
                  tags$div(
                    style = "margin-top: 8px; display: flex; flex-wrap: wrap; gap: 6px;",
                    HTML(paste0(
                      vapply(matched_terms, function(mt) {
                        sprintf("<span class='status-badge badge-soft-open' style='text-transform: none; font-size: 0.7rem;'>%s</span>", htmltools::htmlEscape(mt))
                      }, character(1)),
                      collapse = ""
                    ))
                  )
                )
              },
              tags$div(
                style = "margin-bottom: 10px;",
                tags$strong("Palavras-chave Identificadas:"),
                tags$div(
                  style = "margin-top: 8px; display: flex; flex-wrap: wrap; gap: 6px;",
                  HTML(paste0(
                    vapply(safe_split(opp$palavras_chave[[1]]), function(kw) {
                      sprintf("<span class='status-badge badge-soft-info' style='text-transform: none; font-size: 0.7rem;'>%s</span>", htmltools::htmlEscape(kw))
                    }, character(1)),
                    collapse = ""
                  ))
                )
              )
            ),
            # Avaliação de Aderência por Núcleo Estratégico (Naval, Sertão, Aeroespacial, Digital, Park e Startups)
            tags$div(
              style = "margin-bottom: 25px;",
              tags$h5(style = "color: #0f172a; font-weight: 700; font-size: 1rem; text-transform: uppercase; letter-spacing: 0.5px; margin-bottom: 12px; display: flex; align-items: center; gap: 8px;",
                      tags$i(class = "fa fa-layer-group", style = "color: #004691;"), "Aderência por Núcleo Estratégico & Campi"),
              tagList(lapply(list(
                list(name = "Startups & Inovação Aberta", icon = "fa fa-lightbulb", level = startups_eval$aderencia_startups_nivel, score = startups_eval$aderencia_startups_score %||% tryCatch(opp$aderencia_startups_score[[1]], error = function(e) NULL), justif = startups_eval$aderencia_startups_justificativa, ideia = startups_eval$ideia_projeto_startups, color = "#7c3aed", bg = "#faf5ff", border = "#e9d5ff"),
                list(name = "Naval & Offshore", icon = "fa fa-anchor", level = naval_eval$aderencia_naval_nivel, score = naval_eval$aderencia_naval_score %||% tryCatch(opp$aderencia_naval_score[[1]], error = function(e) NULL), justif = naval_eval$aderencia_naval_justificativa, ideia = naval_eval$ideia_projeto_consorcio, color = "#004691", bg = "#eff6ff", border = "#bfdbfe"),
                list(name = "Sertão & Agro", icon = "fa fa-leaf", level = sertao_eval$aderencia_sertao_nivel, score = sertao_eval$aderencia_sertao_score %||% tryCatch(opp$aderencia_sertao_score[[1]], error = function(e) NULL), justif = sertao_eval$aderencia_sertao_justificativa, ideia = sertao_eval$ideia_projeto_sertao, color = "#15803d", bg = "#f0fdf4", border = "#bbf7d0"),
                list(name = "Aeroespacial & Defesa", icon = "fa fa-rocket", level = aero_eval$aderencia_aero_nivel, score = aero_eval$aderencia_aero_score %||% tryCatch(opp$aderencia_aero_score[[1]], error = function(e) NULL), justif = aero_eval$aderencia_aero_justificativa, ideia = aero_eval$ideia_projeto_aero, color = "#0284c7", bg = "#f0f9ff", border = "#bae6fd"),
                list(name = "Digital & IA", icon = "fa fa-laptop-code", level = digital_eval$aderencia_digital_nivel, score = digital_eval$aderencia_digital_score %||% tryCatch(opp$aderencia_digital_score[[1]], error = function(e) NULL), justif = digital_eval$aderencia_digital_justificativa, ideia = digital_eval$ideia_projeto_digital, color = "#4f46e5", bg = "#eef2ff", border = "#c7d2fe"),
                list(name = "Park & Manufatura", icon = "fa fa-industry", level = park_eval$aderencia_park_nivel, score = park_eval$aderencia_park_score %||% tryCatch(opp$aderencia_park_score[[1]], error = function(e) NULL), justif = park_eval$aderencia_park_justificativa, ideia = park_eval$ideia_projeto_park, color = "#d97706", bg = "#fffbeb", border = "#fde68a")
              ), function(nuc) {
                lvl <- nuc$level %||% "Baixa"
                b_col <- if (identical(lvl, "Muito alta")) "#15803d"
                         else if (identical(lvl, "Alta")) "#16a34a"
                         else if (identical(lvl, "Média")) "#d97706"
                         else "#64748b"
                tags$div(
                  style = sprintf("margin-bottom: 12px; background: %s; border: 1px solid %s; border-radius: 8px; padding: 12px 14px;", nuc$bg, nuc$border),
                  tags$div(
                    style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 6px;",
                    tags$div(
                      style = sprintf("color: %s; font-weight: 700; font-size: 0.95rem; display: flex; align-items: center; gap: 6px;", nuc$color),
                      tags$i(class = nuc$icon), nuc$name
                    ),
                    tags$span(
                      style = sprintf("background: %s; color: white; padding: 3px 8px; border-radius: 12px; font-weight: bold; font-size: 0.75rem;", b_col),
                      if (!is.null(nuc$score) && length(nuc$score) && !is.na(nuc$score)) sprintf("Aderência: %s · %d/100", lvl, as.integer(round(as.numeric(nuc$score)))) else paste("Aderência:", lvl)
                    )
                  ),
                  if (nzchar(nuc$justif %||% "")) tags$p(style = sprintf("color: %s; font-size: 0.88rem; line-height: 1.45; margin: 4px 0;", nuc$color), nuc$justif),
                  if (!is.null(nuc$ideia) && !is.na(nuc$ideia) && nzchar(nuc$ideia)) {
                    tags$div(
                      style = sprintf("background: #ffffff; border-left: 3px solid %s; padding: 8px 10px; border-radius: 4px; font-size: 0.84rem; color: #0f172a; margin-top: 6px;", nuc$color),
                      tags$strong("💡 Ideia de Projeto / Consórcio: "), nuc$ideia
                    )
                  }
                )
              }))
            ),
            # Objeto de Financiamento (Resumo da IA)
            tags$div(
              style = "margin-bottom: 25px; background: #ffffff; border: 1px solid #e2e8f0; border-radius: 8px; padding: 20px; box-shadow: 0 1px 3px rgba(0,0,0,0.02);",
              tags$h5(style = "color: #004691; border-bottom: 1px solid #e2e8f0; padding-bottom: 8px; font-weight: 700; font-size: 1.1rem; text-transform: uppercase; letter-spacing: 0.5px;", "Objeto de Financiamento"),
              tags$div(
                style = "font-size: 0.95rem; line-height: 1.7; color: #1e293b; white-space: pre-wrap; text-align: justify;",
                {
                  resumo <- opp$descricao_resumida[[1]]
                  if (is.null(resumo) || is.na(resumo) || !nzchar(trimws(resumo)) || identical(resumo, "Resumo não disponível.")) {
                    "Resumo não disponível. Acesse o portal de origem para mais detalhes."
                  } else {
                    resumo
                  }
                }
              )
            ),
            # Links de Referência
            tags$div(
              style = "margin-bottom: 25px;",
              tags$h5(style = "color: #004691; border-bottom: 1px solid #e2e8f0; padding-bottom: 8px; font-weight: 700; font-size: 1.1rem; text-transform: uppercase; letter-spacing: 0.5px;", "Documentos e Links Oficiais"),
              tags$div(
                style = "margin-top: 10px; display: flex; flex-direction: column; gap: 8px; font-size: 0.95rem;",
                if (!is.na(opp$link_origem[[1]]) && nzchar(opp$link_origem[[1]])) {
                  tags$div(tags$strong("Portal da Oportunidade: "), tags$a(href = opp$link_origem[[1]], target = "_blank", style = "color: #004691; font-weight: 600;", "Acessar Portal de Origem ↗"))
                },
                if (!is.na(opp$link_detalhe[[1]]) && nzchar(opp$link_detalhe[[1]])) {
                  tags$div(tags$strong("Página de Detalhes: "), tags$a(href = opp$link_detalhe[[1]], target = "_blank", style = "color: #004691; font-weight: 600;", "Acessar Edital Completo ↗"))
                },
                if (!is.na(opp$link_documento_pdf[[1]]) && nzchar(opp$link_documento_pdf[[1]])) {
                  tags$div(tags$strong("Documento de Diretrizes (PDF): "), tags$a(href = opp$link_documento_pdf[[1]], target = "_blank", style = "color: #e30613; font-weight: 600;", "Baixar Edital em PDF 📥"))
                }
              )
            )
          ),
          
          # Coluna Direita (5 colunas)
          tags$div(
            class = "col-md-5", style = "margin-bottom: 20px;",
            # Destaque de Elegibilidade (Vermelho/Laranja claro)
            tags$div(
              style = "margin-bottom: 20px; background: #fff7ed; border: 1px solid #fed7aa; border-radius: 8px; padding: 20px; box-shadow: 0 1px 3px rgba(0,0,0,0.02);",
              tags$h5(style = "color: #c2410c; margin-top: 0; margin-bottom: 12px; font-weight: 700; font-size: 1rem; text-transform: uppercase; letter-spacing: 0.5px; display: flex; align-items: center; gap: 6px;", 
                       tags$i(class = "fa fa-user-shield"), "Elegibilidade"),
              tags$div(
                style = "font-size: 0.95rem; font-weight: 700; color: #7c2d12; line-height: 1.5; white-space: pre-wrap;",
                opp$elegibilidade[[1]] %||% "Não especificada."
              )
            ),
            # Ficha Técnica Rápida
            tags$div(
              style = "background-color: #f8fafc; border: 1px solid #e2e8f0; border-radius: 8px; padding: 20px;",
              tags$h5(style = "color: #475569; border-bottom: 1px solid #e2e8f0; padding-bottom: 8px; font-weight: 700; font-size: 1rem; text-transform: uppercase; letter-spacing: 0.5px; margin-bottom: 15px; margin-top: 0;", "Ficha Rápida"),
              tags$div(
                style = "display: flex; flex-direction: column; gap: 15px;",
                tags$div(
                  tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "Ecossistema SENAI CIMATEC"),
                  tags$div(style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;", HTML(campus_badge_html(opp$campus[[1]] %||% "Geral / Multicampi")))
                ),
                tags$div(
                  tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "Situação"),
                  tags$div(style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;", HTML(badge_status_html(derived_status)))
                ),
                tags$div(
                  tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "Data-limite"),
                  tags$div(style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;", format_date_br(opp$data_limite[[1]]))
                ),
                tags$div(
                  tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "Área Temática"),
                  tags$div(style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;", opp$area_tematica[[1]] %||% "-")
                ),
                tags$div(
                  tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "Categoria da Oportunidade"),
                  tags$div(style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;", opp$tipo_oportunidade[[1]] %||% "-")
                ),
                if (!is.na(opp$modalidade[[1]]) && nzchar(opp$modalidade[[1]])) {
                  tags$div(
                    tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "Modalidade de Fomento"),
                    tags$div(style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;", opp$modalidade[[1]])
                  )
                },
                if (!is.na(opp$publico_alvo[[1]]) && nzchar(opp$publico_alvo[[1]])) {
                  tags$div(
                    tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "Público-Alvo"),
                    tags$div(style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;", opp$publico_alvo[[1]])
                  )
                },
                if (!is.na(opp$nivel_academico[[1]]) && nzchar(opp$nivel_academico[[1]])) {
                  tags$div(
                    tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "Nível Acadêmico"),
                    tags$div(style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;", opp$nivel_academico[[1]])
                  )
                },
                if (!is.na(opp$data_abertura[[1]]) && nzchar(opp$data_abertura[[1]])) {
                  tags$div(
                    tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "Data de Abertura"),
                    tags$div(style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;", format_date_br(opp$data_abertura[[1]]))
                  )
                },
                if (!is.na(opp$data_encerramento[[1]]) && nzchar(opp$data_encerramento[[1]])) {
                  tags$div(
                    tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "Data de Encerramento"),
                    tags$div(style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;", format_date_br(opp$data_encerramento[[1]]))
                  )
                },
                tags$div(
                  tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "País de Origem"),
                  tags$div(style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;", opp$pais_origem[[1]] %||% "-")
                ),
                tags$div(
                  tags$div(style = "font-size: 0.8rem; color: #64748b; font-weight: 600; text-transform: uppercase;", "Orçamento Estimado"),
                  tags$div(
                    style = "font-size: 0.95rem; font-weight: 700; color: #0f172a;",
                    if (!is.na(opp$valor_financiado[[1]])) {
                      paste(opp$moeda[[1]] %||% "", format(opp$valor_financiado[[1]], big.mark = ".", decimal.mark = ","))
                    } else {
                      "Ver documentação oficial"
                    }
                  )
                )
              )
            )
          )
        ),
        
        # Texto Bruto Coletado (Auditoria) - Colapsável
        tags$div(
          style = "margin-top: 25px; margin-bottom: 10px;",
          tags$h5(
            style = "color: #64748b; border-bottom: 1px solid #e2e8f0; padding-bottom: 8px; font-weight: 700; font-size: 1rem; text-transform: uppercase; letter-spacing: 0.5px; display: flex; justify-content: space-between; align-items: center;",
            "Conteúdo Bruto (Auditoria)",
            tags$button(
              id = "toggle_raw_text_btn",
              class = "btn btn-sm btn-outline-secondary",
              style = "padding: 2px 8px; font-size: 0.75rem;",
              onclick = "var x = document.getElementById('modal_raw_text_div'); if(x.style.display === 'none'){x.style.display = 'block'; this.innerText = 'Ocultar Texto';}else{x.style.display = 'none'; this.innerText = 'Mostrar Texto';}",
              "Mostrar Texto"
            )
          ),
          tags$div(
            id = "modal_raw_text_div",
            style = "display: none; max-height: 200px; overflow-y: auto; background-color: #f8fafc; border: 1px solid #e2e8f0; border-radius: 6px; padding: 12px; font-family: monospace; font-size: 0.8rem; white-space: pre-wrap; color: #475569; margin-top: 10px;",
            opp$texto_bruto[[1]] %||% "Nenhum texto bruto disponível para este edital."
          )
        )
      )
    ))
  }

  # Gaveta lateral de detalhes v12 (Drawer)
  output$v12_drawer_ui <- renderUI({
    req(rv$user)
    id <- rv$v12_drawer_id
    if (is.null(id) || !nzchar(id)) return(NULL)
    df_all <- base_results()
    row <- df_all[df_all$id_registro == id, , drop = FALSE]
    if (nrow(row) == 0L) return(tags$p("Oportunidade não encontrada."))
    units_vec <- if ("eco_units_col" %in% names(row) && length(row$eco_units_col) > 0L) row$eco_units_col[[1L]] else character()
    tr_ids <- if (nrow(rv$tracked) > 0 && "id_oportunidade" %in% names(rv$tracked)) as.character(rv$tracked$id_oportunidade) else character()
    HTML(build_detail_drawer_html(row, units_vec, is_tracked = id %in% tr_ids))
  })
  outputOptions(output, "v12_drawer_ui", suspendWhenHidden = FALSE)

  observeEvent(input$row_view, {
    req(input$row_view$id)
    rv$selected_tracked_id <- input$row_view$id
    rv$v12_drawer_id <- input$row_view$id
    session$sendCustomMessage("radar_open_drawer", list())
  })

  # Retry de enriquecimento do modal (E2E-06)
  observeEvent(input$btn_retry_enrichment, {
    req(rv$selected_tracked_id)
    view_id <- rv$selected_tracked_id
    opp <- tryCatch(rv$opportunities |> dplyr::filter(id_registro == view_id), error = function(e) tibble::tibble())
    if (nrow(opp) == 0) return()
    updated <- tryCatch(
      {
        withProgress(message = "Reenriquecendo com IA...", value = 0.8, {
          enrich_record_with_ai(opp, log_path = log_path)
        })
      },
      error = function(e) opp
    )
    if (nrow(updated) > 0L && !is.null(conn)) {
      try(upsert_opportunities(conn, updated), silent = TRUE)
    }
    refresh_data()
    showNotification(sprintf("Enriquecimento atualizado (status: %s).", updated$enrichment_status[[1]] %||% "?"), type = "message")
  })

  # Deep-link por ?id=<id_registro> (MH-04/E2E-05)
  observeEvent(session$clientData$url_search, {
    qs <- session$clientData$url_search
    req(nzchar(qs))
    m <- regmatches(qs, regexec("[?&]id=([^&#]+)", qs))[[1]]
    if (length(m) == 2L && !isTRUE(rv$deep_link_opened)) {
      rv$deep_link_opened <- TRUE
      id_dec <- utils::URLdecode(m[2])
      if (id_dec %in% rv$opportunities$id_registro) {
        rv$selected_tracked_id <- id_dec
        rv$v12_drawer_id <- id_dec
        session$sendCustomMessage("radar_open_drawer", list())
      } else {
        showNotification("Oportunidade do deep-link não encontrada na base.", type = "warning", duration = 6)
      }
    }
  })

  # ─── SERVIDOR: Painel Dinâmico das 7 Unidades do Ecossistema ─────────────
  v12_unit_filtered_results <- reactive({
    req(rv$user)
    u <- rv$v12_unit %||% "Mar"
    df <- sidebar_filtered_results()
    if (nrow(df) == 0L) return(df)
    if ("eco_units_col" %in% names(df)) {
      keep_u <- vapply(df$eco_units_col, function(v) u %in% v, logical(1))
      df <- df[keep_u, , drop = FALSE]
    }
    if (nrow(df) == 0L) return(df)

    # Filtro por Eixo temático (campo editável com sugestões + regex por eixo)
    eixo_txt <- trimws(as.character(input$v12_unit_eixo %||% ""))
    if (nzchar(eixo_txt) && !identical(tolower(eixo_txt), "todos os eixos")) {
      meta_eixos <- UNIT_META[[u]]$eixos
      comb <- tolower(normalize_text(paste(df$titulo, df$objeto_display, df$area_tematica, df$palavras_chave)))
      if (eixo_txt %in% names(meta_eixos)) {
        rx <- meta_eixos[[eixo_txt]]
        df <- df[grepl(rx, comb, perl = TRUE), , drop = FALSE]
      } else {
        eq_norm <- tolower(normalize_text(eixo_txt))
        df <- df[grepl(eq_norm, comb, fixed = TRUE), , drop = FALSE]
      }
    }
    if (nrow(df) == 0L) return(df)

    # Filtro por Nível de aderência (Média ou superior por padrão)
    lvl_sel <- as.character(input$v12_unit_level %||% "ms")
    df$v12_niv <- v12_adherence_level(df$score_aderencia)
    if (identical(lvl_sel, "ms")) {
      df <- df[df$v12_niv %in% c("Média", "Alta", "Muito alta"), , drop = FALSE]
    } else if (nzchar(lvl_sel)) {
      df <- df[df$v12_niv == lvl_sel, , drop = FALSE]
    }
    if (nrow(df) == 0L) return(df)

    dplyr::arrange(df, dplyr::desc(score_aderencia), status_sort_rank(derived_status), date_sort_key_ymd(data_limite))
  })

  output$v12_unit_banner_ui <- renderUI({
    req(rv$user)
    u <- rv$v12_unit %||% "Mar"
    m <- UNIT_META[[u]]
    logo_el <- if (!is.null(m$logo) && nzchar(m$logo)) {
      tags$div(class = "lgbox", tags$img(src = m$logo, alt = m$full))
    } else {
      tags$h2(HTML(unit_icon_html(u)), m$full)
    }
    back_btn <- if (isTRUE(rv$v12_return_vg)) {
      actionButton("v12_back_vg", "← Voltar à Visão Geral", class = "b bk")
    } else NULL
    tags$div(
      class = "cban",
      style = sprintf("--tone:%s", m$tone %||% "#1476FF"),
      logo_el,
      back_btn
    )
  })
  outputOptions(output, "v12_unit_banner_ui", suspendWhenHidden = FALSE)

  output$v12_unit_eixo_label_ui <- renderText({
    u <- rv$v12_unit %||% "Mar"
    UNIT_META[[u]]$eixo_label %||% "Eixo temático"
  })

  output$v12_unit_eixo_dl_ui <- renderUI({
    u <- rv$v12_unit %||% "Mar"
    eixos <- sort(names(UNIT_META[[u]]$eixos))
    tags$datalist(
      id = "cEixoDL",
      tags$option(value = "Todos os eixos"),
      lapply(eixos, function(e) tags$option(value = e))
    )
  })

  output$v12_unit_table_title_ui <- renderText({
    u <- rv$v12_unit %||% "Mar"
    UNIT_META[[u]]$table_title %||% "Oportunidades da Unidade"
  })

  output$v12_unit_table <- renderDT({
    req(rv$user)
    df <- v12_unit_filtered_results()
    if (nrow(df) == 0L) {
      shown <- tibble::tibble(
        ` ` = character(),
        Oportunidade = character(),
        `Instituição financiadora` = character(),
        `Aderência ao CIMATEC` = character(),
        `Objeto de financiamento` = character(),
        Valor = character(),
        `Data-limite` = character(),
        `Consultar oportunidade` = character()
      )
    } else {
      obj_cell <- vapply(seq_len(nrow(df)), function(i) {
        txt <- df$objeto_display[[i]] %||% ""
        if (nzchar(txt)) {
          sprintf('<span style="display:block;max-width:420px">%s</span>', htmltools::htmlEscape(stringr::str_trunc(txt, 170L)))
        } else {
          '<span class="tg n">Texto não extraído da fonte · revisar</span>'
        }
      }, character(1))
      shown <- tibble::tibble(
        ` ` = v12_star_cell_html(df$id_registro),
        Oportunidade = sprintf(
          '<b>%s</b><span class="sub2">%s · %s</span>',
          htmltools::htmlEscape(df$titulo),
          htmltools::htmlEscape(ifelse(nzchar(df$tipo_oportunidade %||% ""), df$tipo_oportunidade, "Não informado")),
          htmltools::htmlEscape(df$abrangencia_display)
        ),
        `Instituição financiadora` = htmltools::htmlEscape(df$entidade_std),
        `Aderência ao CIMATEC` = v12_ader_cell_html(df$score_aderencia),
        `Objeto de financiamento` = obj_cell,
        Valor = ifelse(df$valor_display == "Não informado", '<span class="na">Não informado</span>', htmltools::htmlEscape(df$valor_display)),
        `Data-limite` = v12_prazo_cell_html(df$data_limite, df$derived_status),
        `Consultar oportunidade` = v12_cons_cell_html(df$id_registro)
      )
    }
    DT::datatable(
      shown,
      escape = FALSE,
      rownames = FALSE,
      selection = "none",
      class = "dt display",
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        autoWidth = FALSE,
        language = list(
          emptyTable = "Nenhuma oportunidade encontrada para esta unidade com os filtros atuais.",
          search = "Pesquisar:",
          lengthMenu = "Mostrar _MENU_ registros",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
          paginate = list(previous = "Anterior", `next` = "Próximo")
        ),
        columnDefs = list(
          list(targets = 0, width = "28px", orderable = FALSE, searchable = FALSE),
          list(targets = 7, orderable = FALSE, searchable = FALSE),
          dt_adherence_column_def(3),
          dt_prazo_column_def(6)
        )
      )
    )
  }, server = FALSE)
  outputOptions(output, "v12_unit_table", suspendWhenHidden = FALSE)

  output$v12_unit_empty_note_ui <- renderUI({
    req(rv$user)
    df <- v12_unit_filtered_results()
    if (nrow(df) > 0L) return(NULL)
    tags$div(class = "note", "Nenhuma oportunidade encontrada para esta unidade com os filtros atuais.")
  })

  # ─── SERVIDOR: Aba Núcleo Naval & Offshore ──────────────────────────────
  naval_filtered_results <- reactive({
    req(rv$user)
    df <- sidebar_filtered_results()
    if (nrow(df) == 0) return(df)
    
    # Garantir avaliação naval em todos os registros
    if (!"aderencia_naval_nivel" %in% names(df)) df$aderencia_naval_nivel <- NA_character_
    if (!"aderencia_naval_score" %in% names(df)) df$aderencia_naval_score <- NA_real_
    if (!"aderencia_naval_justificativa" %in% names(df)) df$aderencia_naval_justificativa <- NA_character_
    if (!"ideia_projeto_consorcio" %in% names(df)) df$ideia_projeto_consorcio <- NA_character_

    for (i in seq_len(nrow(df))) {
      if (is.na(df$aderencia_naval_nivel[[i]]) || !nzchar(df$aderencia_naval_nivel[[i]] %||% "") ||
          (grepl(ADHERENCE_HEURISTIC_PATTERN, df$aderencia_naval_justificativa[[i]] %||% "") &&
           is.na(suppressWarnings(as.numeric(df[["aderencia_naval_score"]][[i]] %||% NA))))) {
        eval_res <- evaluate_naval_offshore_adherence(
          titulo = df$titulo[[i]],
          descricao = df$descricao_resumida[[i]],
          texto_bruto = df$texto_bruto[[i]],
          entidade = df$entidade[[i]],
          use_ai = FALSE
        )
        df$aderencia_naval_nivel[[i]] <- eval_res$aderencia_naval_nivel %||% "Baixa"
        df$aderencia_naval_justificativa[[i]] <- eval_res$aderencia_naval_justificativa %||% ""
        df$ideia_projeto_consorcio[[i]] <- eval_res$ideia_projeto_consorcio %||% NA_character_
      }
    }
    
    # Filtro por nível de aderência
    if (identical(input$naval_level_tab_filter %||% "Média ou superior", "Média ou superior")) {
      df <- df |> dplyr::filter(aderencia_naval_nivel %in% CAMPUS_MIN_LEVEL)
    } else if (!identical(input$naval_level_tab_filter, "Todos os Níveis")) {
      df <- df |> dplyr::filter(aderencia_naval_nivel == input$naval_level_tab_filter)
    }
    
    # Filtro por eixo temático
    if (!is.null(input$naval_theme_filter) && input$naval_theme_filter != "Todos os Eixos") {
      theme_query <- tolower(normalize_text(input$naval_theme_filter))
      df <- df |> dplyr::filter(vapply(seq_len(dplyr::n()), function(i) {
        comb <- tolower(normalize_text(paste(df$titulo[[i]], df$descricao_resumida[[i]], df$aderencia_naval_justificativa[[i]])))
        grepl(theme_query, comb, fixed = TRUE)
      }, logical(1)))
    }
    
    df |> dplyr::mutate(
      naval_rank = dplyr::case_when(
        aderencia_naval_nivel == "Muito alta" ~ 1,
        aderencia_naval_nivel == "Alta" ~ 2,
        aderencia_naval_nivel == "Média" ~ 3,
        TRUE ~ 4
      )
    ) |> dplyr::arrange(naval_rank, dplyr::desc(suppressWarnings(as.numeric(.data[["aderencia_naval_score"]] %||% NA))), status_sort_rank(derived_status), date_sort_key_ymd(data_limite))
  })

  render_campus_results_dt <- function(df, level_col, empty_msg, empty_table_msg) {
    if (nrow(df) == 0L) {
      return(DT::datatable(tibble::tibble(Mensagem = empty_msg), options = list(dom = "t")))
    }
    shown <- df |>
      dplyr::mutate(
        `Data-limite` = format_deadline_cell_html(data_limite, derived_status),
        `Instituição financiadora` = as.factor(entidade),
        Oportunidade = stringr::str_trunc(titulo, 70),
        `Aderência ao CIMATEC` = .data[[level_col]],
        `Objeto de Financiamento` = objeto_financiamento_curto(descricao_resumida),
        `Consultar oportunidade` = vapply(id_registro, make_actions_html, character(1))
      ) |>
      dplyr::transmute(
        ID = id_registro,
        Oportunidade,
        `Instituição financiadora`,
        `Aderência ao CIMATEC`,
        `Objeto de Financiamento`,
        `Data-limite`,
        `Consultar oportunidade`
      )
    DT::datatable(
      shown,
      escape = FALSE,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        language = list(emptyTable = empty_table_msg),
        columnDefs = list(
          list(targets = 0, visible = FALSE),
          list(
            targets = 3,
            render = DT::JS("
              function(data, type, row, meta) {
                var level = (data || 'Baixa').toLowerCase();
                if (type === 'sort' || type === 'type') {
                  if (level === 'muito alta') return '1_muito_alta';
                  if (level === 'alta') return '2_alta';
                  if (level === 'média' || level === 'media') return '3_media';
                  return '4_baixa';
                }
                if (type === 'display') {
                  var cls = 'badge-soft-neutral';
                  if (level === 'muito alta') cls = 'badge-soft-open';
                  else if (level === 'alta') cls = 'badge-soft-info';
                  else if (level === 'média' || level === 'media') cls = 'badge-soft-warning';
                  return \"<span class='status-badge \" + cls + \"'>\" + data + \"</span>\";
                }
                return data;
              }
            ")
          ),
          dt_prazo_column_def(5),
          list(targets = c(0, 6), searchable = FALSE, orderable = FALSE)
        )
      )
    )
  }

  output$naval_results_table <- renderDT({
    req(rv$user)
    render_campus_results_dt(
      naval_filtered_results(),
      level_col = "aderencia_naval_nivel",
      empty_msg = "Nenhuma oportunidade cadastrada para os filtros navais selecionados.",
      empty_table_msg = "Nenhuma oportunidade naval encontrada."
    )
  }, server = FALSE)

  # --- TAB CIMATEC SERTÃO ---
  sertao_filtered_results <- reactive({
    req(rv$user)
    df <- sidebar_filtered_results()
    if (nrow(df) == 0) return(df)
    
    if (!"aderencia_sertao_nivel" %in% names(df)) df$aderencia_sertao_nivel <- NA_character_
    
    if (!"aderencia_sertao_score" %in% names(df)) df$aderencia_sertao_score <- NA_real_
    if (!"aderencia_sertao_justificativa" %in% names(df)) df$aderencia_sertao_justificativa <- NA_character_
    if (!"ideia_projeto_sertao" %in% names(df)) df$ideia_projeto_sertao <- NA_character_

    for (i in seq_len(nrow(df))) {
      if (is.na(df$aderencia_sertao_nivel[[i]]) || !nzchar(df$aderencia_sertao_nivel[[i]] %||% "") ||
          (grepl(ADHERENCE_HEURISTIC_PATTERN, df$aderencia_sertao_justificativa[[i]] %||% "") &&
           is.na(suppressWarnings(as.numeric(df[["aderencia_sertao_score"]][[i]] %||% NA))))) {
        eval_res <- evaluate_sertao_adherence(
          titulo = df$titulo[[i]],
          descricao = df$descricao_resumida[[i]],
          texto_bruto = df$texto_bruto[[i]],
          entidade = df$entidade[[i]],
          use_ai = FALSE
        )
        df$aderencia_sertao_nivel[[i]] <- eval_res$aderencia_sertao_nivel %||% "Baixa"
        df$aderencia_sertao_justificativa[[i]] <- eval_res$aderencia_sertao_justificativa %||% ""
        df$ideia_projeto_sertao[[i]] <- eval_res$ideia_projeto_sertao %||% NA_character_
      }
    }
    
    if (identical(input$sertao_level_tab_filter %||% "Média ou superior", "Média ou superior")) {
      df <- df |> dplyr::filter(aderencia_sertao_nivel %in% CAMPUS_MIN_LEVEL)
    } else if (!identical(input$sertao_level_tab_filter, "Todos os Níveis")) {
      df <- df |> dplyr::filter(aderencia_sertao_nivel == input$sertao_level_tab_filter)
    }
    
    if (!is.null(input$sertao_theme_filter) && input$sertao_theme_filter != "Todos os Eixos") {
      theme_query <- tolower(normalize_text(input$sertao_theme_filter))
      df <- df |> dplyr::filter(vapply(seq_len(dplyr::n()), function(i) {
        comb <- tolower(normalize_text(paste(df$titulo[[i]], df$descricao_resumida[[i]], df$aderencia_sertao_justificativa[[i]])))
        grepl(theme_query, comb, fixed = TRUE)
      }, logical(1)))
    }
    
    df |> dplyr::mutate(
      sertao_rank = dplyr::case_when(
        aderencia_sertao_nivel == "Muito alta" ~ 1,
        aderencia_sertao_nivel == "Alta" ~ 2,
        aderencia_sertao_nivel == "Média" ~ 3,
        TRUE ~ 4
      )
    ) |> dplyr::arrange(sertao_rank, dplyr::desc(suppressWarnings(as.numeric(.data[["aderencia_sertao_score"]] %||% NA))), status_sort_rank(derived_status), date_sort_key_ymd(data_limite))
  })

  output$sertao_results_table <- renderDT({
    req(rv$user)
    render_campus_results_dt(
      sertao_filtered_results(),
      level_col = "aderencia_sertao_nivel",
      empty_msg = "Nenhuma oportunidade encontrada para os filtros do CIMATEC Sertão.",
      empty_table_msg = "Nenhuma oportunidade encontrada para o CIMATEC Sertão."
    )
  }, server = FALSE)

  # --- TAB CIMATEC AEROESPACIAL ---
  aero_filtered_results <- reactive({
    req(rv$user)
    df <- sidebar_filtered_results()
    if (nrow(df) == 0) return(df)
    
    if (!"aderencia_aero_nivel" %in% names(df)) df$aderencia_aero_nivel <- NA_character_
    
    if (!"aderencia_aero_score" %in% names(df)) df$aderencia_aero_score <- NA_real_
    if (!"aderencia_aero_justificativa" %in% names(df)) df$aderencia_aero_justificativa <- NA_character_
    if (!"ideia_projeto_aero" %in% names(df)) df$ideia_projeto_aero <- NA_character_

    for (i in seq_len(nrow(df))) {
      if (is.na(df$aderencia_aero_nivel[[i]]) || !nzchar(df$aderencia_aero_nivel[[i]] %||% "") ||
          (grepl(ADHERENCE_HEURISTIC_PATTERN, df$aderencia_aero_justificativa[[i]] %||% "") &&
           is.na(suppressWarnings(as.numeric(df[["aderencia_aero_score"]][[i]] %||% NA))))) {
        eval_res <- evaluate_aero_adherence(
          titulo = df$titulo[[i]],
          descricao = df$descricao_resumida[[i]],
          texto_bruto = df$texto_bruto[[i]],
          entidade = df$entidade[[i]],
          use_ai = FALSE
        )
        df$aderencia_aero_nivel[[i]] <- eval_res$aderencia_aero_nivel %||% "Baixa"
        df$aderencia_aero_justificativa[[i]] <- eval_res$aderencia_aero_justificativa %||% ""
        df$ideia_projeto_aero[[i]] <- eval_res$ideia_projeto_aero %||% NA_character_
      }
    }
    
    if (identical(input$aero_level_tab_filter %||% "Média ou superior", "Média ou superior")) {
      df <- df |> dplyr::filter(aderencia_aero_nivel %in% CAMPUS_MIN_LEVEL)
    } else if (!identical(input$aero_level_tab_filter, "Todos os Níveis")) {
      df <- df |> dplyr::filter(aderencia_aero_nivel == input$aero_level_tab_filter)
    }
    
    if (!is.null(input$aero_theme_filter) && input$aero_theme_filter != "Todos os Eixos") {
      theme_query <- tolower(normalize_text(input$aero_theme_filter))
      df <- df |> dplyr::filter(vapply(seq_len(dplyr::n()), function(i) {
        comb <- tolower(normalize_text(paste(df$titulo[[i]], df$descricao_resumida[[i]], df$aderencia_aero_justificativa[[i]])))
        grepl(theme_query, comb, fixed = TRUE)
      }, logical(1)))
    }
    
    df |> dplyr::mutate(
      aero_rank = dplyr::case_when(
        aderencia_aero_nivel == "Muito alta" ~ 1,
        aderencia_aero_nivel == "Alta" ~ 2,
        aderencia_aero_nivel == "Média" ~ 3,
        TRUE ~ 4
      )
    ) |> dplyr::arrange(aero_rank, dplyr::desc(suppressWarnings(as.numeric(.data[["aderencia_aero_score"]] %||% NA))), status_sort_rank(derived_status), date_sort_key_ymd(data_limite))
  })

  output$aero_results_table <- renderDT({
    req(rv$user)
    render_campus_results_dt(
      aero_filtered_results(),
      level_col = "aderencia_aero_nivel",
      empty_msg = "Nenhuma oportunidade encontrada para os filtros do CIMATEC Aeroespacial.",
      empty_table_msg = "Nenhuma oportunidade encontrada para o CIMATEC Aeroespacial."
    )
  }, server = FALSE)

  # --- TAB CIMATEC DIGITAL ---
  digital_filtered_results <- reactive({
    req(rv$user)
    df <- sidebar_filtered_results()
    if (nrow(df) == 0) return(df)
    
    if (!"aderencia_digital_nivel" %in% names(df)) df$aderencia_digital_nivel <- NA_character_
    
    if (!"aderencia_digital_score" %in% names(df)) df$aderencia_digital_score <- NA_real_
    if (!"aderencia_digital_justificativa" %in% names(df)) df$aderencia_digital_justificativa <- NA_character_
    if (!"ideia_projeto_digital" %in% names(df)) df$ideia_projeto_digital <- NA_character_

    for (i in seq_len(nrow(df))) {
      if (is.na(df$aderencia_digital_nivel[[i]]) || !nzchar(df$aderencia_digital_nivel[[i]] %||% "") ||
          (grepl(ADHERENCE_HEURISTIC_PATTERN, df$aderencia_digital_justificativa[[i]] %||% "") &&
           is.na(suppressWarnings(as.numeric(df[["aderencia_digital_score"]][[i]] %||% NA))))) {
        eval_res <- evaluate_digital_adherence(
          titulo = df$titulo[[i]],
          descricao = df$descricao_resumida[[i]],
          texto_bruto = df$texto_bruto[[i]],
          entidade = df$entidade[[i]],
          use_ai = FALSE
        )
        df$aderencia_digital_nivel[[i]] <- eval_res$aderencia_digital_nivel %||% "Baixa"
        df$aderencia_digital_justificativa[[i]] <- eval_res$aderencia_digital_justificativa %||% ""
        df$ideia_projeto_digital[[i]] <- eval_res$ideia_projeto_digital %||% NA_character_
      }
    }
    
    if (identical(input$digital_level_tab_filter %||% "Média ou superior", "Média ou superior")) {
      df <- df |> dplyr::filter(aderencia_digital_nivel %in% CAMPUS_MIN_LEVEL)
    } else if (!identical(input$digital_level_tab_filter, "Todos os Níveis")) {
      df <- df |> dplyr::filter(aderencia_digital_nivel == input$digital_level_tab_filter)
    }
    
    if (!is.null(input$digital_theme_filter) && input$digital_theme_filter != "Todos os Eixos") {
      theme_query <- tolower(normalize_text(input$digital_theme_filter))
      df <- df |> dplyr::filter(vapply(seq_len(dplyr::n()), function(i) {
        comb <- tolower(normalize_text(paste(df$titulo[[i]], df$descricao_resumida[[i]], df$aderencia_digital_justificativa[[i]])))
        grepl(theme_query, comb, fixed = TRUE)
      }, logical(1)))
    }
    
    df |> dplyr::mutate(
      digital_rank = dplyr::case_when(
        aderencia_digital_nivel == "Muito alta" ~ 1,
        aderencia_digital_nivel == "Alta" ~ 2,
        aderencia_digital_nivel == "Média" ~ 3,
        TRUE ~ 4
      )
    ) |> dplyr::arrange(digital_rank, dplyr::desc(suppressWarnings(as.numeric(.data[["aderencia_digital_score"]] %||% NA))), status_sort_rank(derived_status), date_sort_key_ymd(data_limite))
  })

  output$digital_results_table <- renderDT({
    req(rv$user)
    render_campus_results_dt(
      digital_filtered_results(),
      level_col = "aderencia_digital_nivel",
      empty_msg = "Nenhuma oportunidade encontrada para os filtros do CIMATEC Digital.",
      empty_table_msg = "Nenhuma oportunidade encontrada para o CIMATEC Digital."
    )
  }, server = FALSE)

  # --- TAB CIMATEC PARK & SEDE ---
  park_filtered_results <- reactive({
    req(rv$user)
    df <- sidebar_filtered_results()
    if (nrow(df) == 0) return(df)
    
    if (!"aderencia_park_nivel" %in% names(df)) df$aderencia_park_nivel <- NA_character_
    
    if (!"aderencia_park_score" %in% names(df)) df$aderencia_park_score <- NA_real_
    if (!"aderencia_park_justificativa" %in% names(df)) df$aderencia_park_justificativa <- NA_character_
    if (!"ideia_projeto_park" %in% names(df)) df$ideia_projeto_park <- NA_character_

    for (i in seq_len(nrow(df))) {
      if (is.na(df$aderencia_park_nivel[[i]]) || !nzchar(df$aderencia_park_nivel[[i]] %||% "") ||
          (grepl(ADHERENCE_HEURISTIC_PATTERN, df$aderencia_park_justificativa[[i]] %||% "") &&
           is.na(suppressWarnings(as.numeric(df[["aderencia_park_score"]][[i]] %||% NA))))) {
        eval_res <- evaluate_park_adherence(
          titulo = df$titulo[[i]],
          descricao = df$descricao_resumida[[i]],
          texto_bruto = df$texto_bruto[[i]],
          entidade = df$entidade[[i]],
          use_ai = FALSE
        )
        df$aderencia_park_nivel[[i]] <- eval_res$aderencia_park_nivel %||% "Baixa"
        df$aderencia_park_justificativa[[i]] <- eval_res$aderencia_park_justificativa %||% ""
        df$ideia_projeto_park[[i]] <- eval_res$ideia_projeto_park %||% NA_character_
      }
    }
    
    if (identical(input$park_level_tab_filter %||% "Média ou superior", "Média ou superior")) {
      df <- df |> dplyr::filter(aderencia_park_nivel %in% CAMPUS_MIN_LEVEL)
    } else if (!identical(input$park_level_tab_filter, "Todos os Níveis")) {
      df <- df |> dplyr::filter(aderencia_park_nivel == input$park_level_tab_filter)
    }
    
    if (!is.null(input$park_theme_filter) && input$park_theme_filter != "Todos os Eixos") {
      theme_query <- tolower(normalize_text(input$park_theme_filter))
      df <- df |> dplyr::filter(vapply(seq_len(dplyr::n()), function(i) {
        comb <- tolower(normalize_text(paste(df$titulo[[i]], df$descricao_resumida[[i]], df$aderencia_park_justificativa[[i]])))
        grepl(theme_query, comb, fixed = TRUE)
      }, logical(1)))
    }
    
    df |> dplyr::mutate(
      park_rank = dplyr::case_when(
        aderencia_park_nivel == "Muito alta" ~ 1,
        aderencia_park_nivel == "Alta" ~ 2,
        aderencia_park_nivel == "Média" ~ 3,
        TRUE ~ 4
      )
    ) |> dplyr::arrange(park_rank, dplyr::desc(suppressWarnings(as.numeric(.data[["aderencia_park_score"]] %||% NA))), status_sort_rank(derived_status), date_sort_key_ymd(data_limite))
  })

  output$park_results_table <- renderDT({
    req(rv$user)
    render_campus_results_dt(
      park_filtered_results(),
      level_col = "aderencia_park_nivel",
      empty_msg = "Nenhuma oportunidade encontrada para os filtros do CIMATEC Park & Sede.",
      empty_table_msg = "Nenhuma oportunidade encontrada para o CIMATEC Park & Sede."
    )
  }, server = FALSE)

  # --- TAB CIMATEC STARTUPS & INOVAÇÃO ABERTA ---
  startups_filtered_results <- reactive({
    req(rv$user)
    df <- sidebar_filtered_results()
    if (nrow(df) == 0) return(df)
    
    if (!"aderencia_startups_nivel" %in% names(df)) df$aderencia_startups_nivel <- NA_character_
    
    if (!"aderencia_startups_score" %in% names(df)) df$aderencia_startups_score <- NA_real_
    if (!"aderencia_startups_justificativa" %in% names(df)) df$aderencia_startups_justificativa <- NA_character_
    if (!"ideia_projeto_startups" %in% names(df)) df$ideia_projeto_startups <- NA_character_

    for (i in seq_len(nrow(df))) {
      if (is.na(df$aderencia_startups_nivel[[i]]) || !nzchar(df$aderencia_startups_nivel[[i]] %||% "") ||
          (grepl(ADHERENCE_HEURISTIC_PATTERN, df$aderencia_startups_justificativa[[i]] %||% "") &&
           is.na(suppressWarnings(as.numeric(df[["aderencia_startups_score"]][[i]] %||% NA))))) {
        eval_res <- evaluate_startups_adherence(
          titulo = df$titulo[[i]],
          descricao = df$descricao_resumida[[i]],
          texto_bruto = df$texto_bruto[[i]],
          entidade = df$entidade[[i]],
          use_ai = FALSE
        )
        df$aderencia_startups_nivel[[i]] <- eval_res$aderencia_startups_nivel %||% "Baixa"
        df$aderencia_startups_justificativa[[i]] <- eval_res$aderencia_startups_justificativa %||% ""
        df$ideia_projeto_startups[[i]] <- eval_res$ideia_projeto_startups %||% NA_character_
      }
    }
    
    if (identical(input$startups_level_tab_filter %||% "Média ou superior", "Média ou superior")) {
      df <- df |> dplyr::filter(aderencia_startups_nivel %in% CAMPUS_MIN_LEVEL)
    } else if (!identical(input$startups_level_tab_filter, "Todos os Níveis")) {
      df <- df |> dplyr::filter(aderencia_startups_nivel == input$startups_level_tab_filter)
    }
    
    if (!is.null(input$startups_theme_filter) && input$startups_theme_filter != "Todos os Eixos") {
      theme_query <- tolower(normalize_text(input$startups_theme_filter))
      df <- df |> dplyr::filter(vapply(seq_len(dplyr::n()), function(i) {
        comb <- tolower(normalize_text(paste(df$titulo[[i]], df$descricao_resumida[[i]], df$aderencia_startups_justificativa[[i]])))
        grepl(theme_query, comb, fixed = TRUE)
      }, logical(1)))
    }
    
    df |> dplyr::mutate(
      startups_rank = dplyr::case_when(
        aderencia_startups_nivel == "Muito alta" ~ 1,
        aderencia_startups_nivel == "Alta" ~ 2,
        aderencia_startups_nivel == "Média" ~ 3,
        TRUE ~ 4
      )
    ) |> dplyr::arrange(startups_rank, dplyr::desc(suppressWarnings(as.numeric(.data[["aderencia_startups_score"]] %||% NA))), status_sort_rank(derived_status), date_sort_key_ymd(data_limite))
  })

  output$startups_results_table <- renderDT({
    req(rv$user)
    render_campus_results_dt(
      startups_filtered_results(),
      level_col = "aderencia_startups_nivel",
      empty_msg = "Nenhuma oportunidade encontrada para os filtros de Startups & Inovação.",
      empty_table_msg = "Nenhuma oportunidade encontrada para Startups & Inovação."
    )
  }, server = FALSE)

  # ─── SERVIDOR: Boletins v12, Financiadores v12 & Administração v12 ────────
  weekly_bulletin_data <- reactiveVal(NULL)
  monthly_review_data <- reactiveVal(NULL)

  observeEvent(input$v12_bol_toggle, {
    tipo <- as.character(input$v12_bol_toggle$tipo %||% "")
    req(tipo %in% c("sem", "men"))
    rv$v12_bol_open <- if (identical(rv$v12_bol_open, tipo)) "" else tipo
    session$sendCustomMessage("radar_toast", list(message = NULL))
    shiny::insertUI(
      selector = "body", where = "beforeEnd", immediate = TRUE,
      ui = tags$script(HTML(sprintf(
        "var b1=document.getElementById('bt_sem'),b2=document.getElementById('bt_men'),p1=document.getElementById('bp-sem'),p2=document.getElementById('bp-men');if(b1)b1.classList.toggle('on','%s'==='sem');if(b2)b2.classList.toggle('on','%s'==='men');if(p1)p1.classList.toggle('on','%s'==='sem');if(p2)p2.classList.toggle('on','%s'==='men');",
        rv$v12_bol_open, rv$v12_bol_open, rv$v12_bol_open, rv$v12_bol_open
      )))
    )
  })

  get_or_build_v12_bulletin <- function(tipo) {
    cached <- if (identical(tipo, "sem")) weekly_bulletin_data() else monthly_review_data()
    if (!is.null(cached)) return(cached)
    opps_in <- tryCatch(opportunities_prepared(), error = function(e) NULL)
    generate_v12_bulletin(conn, tipo = tipo, opps_pre = opps_in)
  }

  observeEvent(input$btn_generate_weekly, {
    opps_in <- tryCatch(opportunities_prepared(), error = function(e) NULL)
    res <- tryCatch(generate_v12_bulletin(conn, tipo = "sem", opps_pre = opps_in), error = function(e) NULL)
    if (!is.null(res)) {
      weekly_bulletin_data(res)
      session$sendCustomMessage("radar_toast", list(message = "Boletim atualizado"))
    }
  })

  observeEvent(input$btn_generate_monthly, {
    opps_in <- tryCatch(opportunities_prepared(), error = function(e) NULL)
    res <- tryCatch(generate_v12_bulletin(conn, tipo = "men", opps_pre = opps_in), error = function(e) NULL)
    if (!is.null(res)) {
      monthly_review_data(res)
      session$sendCustomMessage("radar_toast", list(message = "Revisão mensal atualizada"))
    }
  })

  output$weekly_bulletin_preview_ui <- renderUI({
    res <- weekly_bulletin_data()
    if (is.null(res)) return(tags$p(class = "ph", "Clique em 'Atualizar Boletim' para visualizar."))
    HTML(res$html)
  })
  outputOptions(output, "weekly_bulletin_preview_ui", suspendWhenHidden = FALSE)

  output$monthly_review_preview_ui <- renderUI({
    res <- monthly_review_data()
    if (is.null(res)) return(tags$p(class = "ph", "Clique em 'Atualizar Boletim' para visualizar."))
    HTML(res$html)
  })
  outputOptions(output, "monthly_review_preview_ui", suspendWhenHidden = FALSE)

  output$btn_dl_weekly_html <- downloadHandler(
    filename = function() "boletim-semanal.html",
    content = function(file) {
      res <- get_or_build_v12_bulletin("sem")
      writeLines(res$html_doc %||% res$html %||% "<p>Sem dados.</p>", file, useBytes = TRUE)
    }
  )

  output$btn_dl_weekly_md <- downloadHandler(
    filename = function() "boletim-semanal.md",
    content = function(file) {
      res <- get_or_build_v12_bulletin("sem")
      writeLines(res$markdown %||% "Sem dados.", file, useBytes = TRUE)
    }
  )

  output$btn_dl_monthly_html <- downloadHandler(
    filename = function() "boletim-mensal.html",
    content = function(file) {
      res <- get_or_build_v12_bulletin("men")
      writeLines(res$html_doc %||% res$html %||% "<p>Sem dados.</p>", file, useBytes = TRUE)
    }
  )

  output$btn_dl_monthly_md <- downloadHandler(
    filename = function() "boletim-mensal.md",
    content = function(file) {
      res <- get_or_build_v12_bulletin("men")
      writeLines(res$markdown %||% "Sem dados.", file, useBytes = TRUE)
    }
  )

  # Financiadores (ignora filtros de Oportunidades; usa todas as chamadas abertas)
  v12_fin_summary <- reactive({
    req(rv$user)
    df <- opportunities_prepared()
    if (nrow(df) == 0L) return(list())
    ab <- df[df$derived_status %in% c("aberto", "encerrando"), , drop = FALSE]
    if (nrow(ab) == 0L) return(list())
    fins <- unique(ab$entidade_std[nzchar(ab$entidade_std)])
    res <- lapply(fins, function(fn) {
      g <- ab[ab$entidade_std == fn, , drop = FALSE]
      elig_mask <- isTRUE_vec(g$elegivel) & !isTRUE_vec(g$tipo_contratacao_servico)
      pais <- names(sort(table(g$pais_origem), decreasing = TRUE))[1] %||% "Brasil"
      tp <- infer_funder_type(fn, pais)
      grp <- funder_group_from_type(tp)
      dl <- parse_date_safe(g$data_limite)
      prox_idx <- if (any(!is.na(dl))) which.min(dl) else NA_integer_
      elig_dl <- ifelse(elig_mask, dl, as.Date(NA))
      prox_e_idx <- if (any(!is.na(elig_dl))) which.min(elig_dl) else NA_integer_
      camp <- unique(unlist(g$eco_units_col))
      abr <- paste(unique(g$abrangencia_display), collapse = ", ")
      vals <- suppressWarnings(as.numeric(g$valor_num))
      vals <- vals[!is.na(vals) & is.finite(vals) & vals > 0]
      list(
        f = fn, tp = tp, grp = grp$group, color = grp$color, bg = grp$bg,
        n = nrow(g), ne = sum(elig_mask),
        camp = camp, abr = abr,
        val_txt = if (length(vals) > 0L) format_valor_display(sum(vals)) else "Não informado",
        prox_row = if (!is.na(prox_idx)) g[prox_idx, , drop = FALSE] else NULL,
        prox_e_row = if (!is.na(prox_e_idx)) g[prox_e_idx, , drop = FALSE] else NULL,
        logo = funder_logo_path(fn)
      )
    })
    res[order(-vapply(res, `[[`, integer(1), "ne"), -vapply(res, `[[`, integer(1), "n"), vapply(res, `[[`, character(1), "f"))]
  })

  observeEvent(input$v12_fin_group_toggle, {
    g <- as.character(input$v12_fin_group_toggle$grp %||% "")
    rv$v12_fin_group <- if (identical(rv$v12_fin_group, g) || !nzchar(g)) "" else g
  })

  observeEvent(input$v12_fin_view, {
    v <- as.character(input$v12_fin_view$view %||% "b")
    if (v %in% c("b", "l")) rv$v12_fin_view <- v
  })

  observeEvent(input$v12_fin_jump, {
    req(rv$user)
    fn <- as.character(input$v12_fin_jump$fin %||% "")
    req(nzchar(fn))
    updateSelectInput(session, "filter_funder", selected = fn)
    navigate_v12("op", "op", scroll_top = TRUE)
  })

  output$v12_fin_kpis_ui <- renderUI({
    req(rv$user)
    R <- v12_fin_summary()
    n_tot_src <- max(nrow(rv$sources), length(R))
    ok_cnt <- sum(vapply(R, function(x) x$ne > 0L, logical(1)))
    gc <- function(gn) sum(vapply(R, function(x) identical(x$grp, gn), logical(1)))
    nx_list <- Filter(function(x) !is.null(x$prox_e_row), R)
    nx <- if (length(nx_list) > 0L) {
      dls <- vapply(nx_list, function(x) as.numeric(parse_date_safe(x$prox_e_row$data_limite[[1]])), numeric(1))
      nx_list[[which.min(dls)]]
    } else NULL
    n_fed <- gc("Governo federal")
    n_est <- gc("Fundações estaduais")
    n_int <- gc("Internacionais")
    n_emp <- gc("Empresas e Sistema S")
    tagList(
      tags$div(class = "kc", tags$span(class = "ic", tags$i(class = "fa-solid fa-building-columns")), tags$div(tags$div(class = "t", "Instituições com oportunidades"), tags$div(class = "v", format_br_number(length(R))), tags$div(class = "s", sprintf("de %s fontes monitoradas", format_br_number(n_tot_src))))),
      tags$div(class = "kc", tags$span(class = "ic", tags$i(class = "fa-solid fa-circle-check")), tags$div(tags$div(class = "t", "Com chamada elegível"), tags$div(class = "v", format_br_number(ok_cnt)), tags$div(class = "s", "abertas ao CIMATEC"))),
      tags$div(class = "kc", tags$span(class = "ic", tags$i(class = "fa-solid fa-landmark")), tags$div(tags$div(class = "t", "Governo federal"), tags$div(class = "v", format_br_number(n_fed)), tags$div(class = "s", sprintf("%s %s", format_br_number(n_est), if (n_est == 1L) "fundação estadual" else "fundações estaduais")))),
      tags$div(class = "kc", tags$span(class = "ic", tags$i(class = "fa-solid fa-earth-americas")), tags$div(tags$div(class = "t", "Internacionais"), tags$div(class = "v", format_br_number(n_int)), tags$div(class = "s", sprintf("%s entre empresas e Sistema S", format_br_number(n_emp))))),
      tags$div(class = "kc w", tags$span(class = "ic", tags$i(class = "fa-solid fa-clock")), tags$div(tags$div(class = "t", "Próximo prazo"), tags$div(class = "v", style = "font-size:17px", if (!is.null(nx)) format_date_ddmmyyyy(nx$prox_e_row$data_limite[[1]]) else "Não informado"), tags$div(class = "s", if (!is.null(nx)) paste0(nx$f, " · chamada elegível") else "sem prazo próximo")))
    )
  })
  outputOptions(output, "v12_fin_kpis_ui", suspendWhenHidden = FALSE)

  output$v12_fin_bar_ui <- renderUI({
    req(rv$user)
    R <- v12_fin_summary()
    fg <- rv$v12_fin_group %||% ""
    fv <- rv$v12_fin_view %||% "b"
    chips <- lapply(names(FUNDER_GROUPS), function(gn) {
      g <- FUNDER_GROUPS[[gn]]
      cnt <- sum(vapply(R, function(x) identical(x$grp, gn), logical(1)))
      tags$span(
        class = if (identical(fg, gn)) "fch on" else "fch",
        `data-fg-toggle` = gn,
        style = sprintf("--c:%s", g$color),
        sprintf("%s (%s)", gn, format_br_number(cnt))
      )
    })
    tags$div(
      class = "fbar",
      tags$div(
        class = "fleg",
        chips,
        if (nzchar(fg)) tags$button(type = "button", class = "b sm", `data-fg-toggle` = "", "Limpar filtro")
      ),
      tags$div(
        class = "vt",
        tags$button(type = "button", class = if (fv == "b") "on" else "", `data-fv-toggle` = "b", tags$i(class = "fa-solid fa-grip"), "Blocos"),
        tags$button(type = "button", class = if (fv == "l") "on" else "", `data-fv-toggle` = "l", tags$i(class = "fa-solid fa-table-list"), "Lista")
      )
    )
  })
  outputOptions(output, "v12_fin_bar_ui", suspendWhenHidden = FALSE)

  output$v12_fin_content_ui <- renderUI({
    req(rv$user)
    fv <- rv$v12_fin_view %||% "b"
    if (identical(fv, "l")) {
      return(DTOutput("funders_table"))
    }
    R <- v12_fin_summary()
    fg <- rv$v12_fin_group %||% ""
    RV <- if (nzchar(fg)) Filter(function(x) identical(x$grp, fg), R) else R
    cards <- lapply(RV, function(x) {
      abbr <- gsub("\\s*\\(EUA\\)", "", gsub(" e ", "/", x$f))
      logo_inner <- if (!is.null(x$logo)) {
        tags$img(src = x$logo, alt = x$f)
      } else {
        tags$span(style = sprintf("font-size:%spx;white-space:nowrap;letter-spacing:-.2px;padding:2px", if (nchar(abbr) > 5L) "10" else "12"), abbr)
      }
      prox_str <- if (!is.null(x$prox_row)) format_date_ddmmyyyy(x$prox_row$data_limite[[1]]) else "Não informado"
      val_cls <- if (identical(x$val_txt, "Não informado")) "na" else ""
      tags$div(
        class = "fc",
        style = sprintf("--c:%s;--cb:%s", x$color, x$bg),
        tags$div(
          class = "hd",
          tags$div(class = "logo", logo_inner),
          tags$div(tags$div(class = "nm", x$f), tags$div(class = "tp", x$tp))
        ),
        tags$div(
          class = "nums",
          tags$div(tags$b(format_br_number(x$ne)), tags$span(if (x$n > x$ne) sprintf("elegíveis de %s", format_br_number(x$n)) else "elegíveis")),
          tags$div(tags$b(class = val_cls, x$val_txt), tags$span("valor")),
          tags$div(tags$b(style = "font-size:13px;padding-top:3px", prox_str), tags$span("próximo prazo"))
        ),
        tags$div(class = "note", style = "margin:0 0 10px", if (length(x$camp) > 0L) paste("Campi:", paste(x$camp, collapse = ", ")) else "Campi a classificar"),
        tags$button(type = "button", class = "b sm", `data-fin-jump` = x$f, "Ver oportunidades →")
      )
    })
    tags$div(class = "fgrid", cards)
  })
  outputOptions(output, "v12_fin_content_ui", suspendWhenHidden = FALSE)

  output$funders_table <- renderDT({
    req(rv$user)
    R <- v12_fin_summary()
    fg <- rv$v12_fin_group %||% ""
    RV <- if (nzchar(fg)) Filter(function(x) identical(x$grp, fg), R) else R
    if (length(RV) == 0L) {
      shown <- tibble::tibble(
        `Instituição financiadora` = character(), Tipo = character(), Abrangência = character(),
        Oportunidades = integer(), Elegíveis = integer(), Valor = character(),
        `Próxima data-limite` = character(), Campi = character(), Consultar = character()
      )
    } else {
      shown <- tibble::tibble(
        `Instituição financiadora` = sprintf("<b>%s</b>", vapply(RV, function(x) htmltools::htmlEscape(x$f), character(1))),
        Tipo = vapply(RV, function(x) sprintf('<span style="display:inline-block;width:8px;height:8px;border-radius:50%%;background:%s;margin-right:6px"></span>%s', x$color, htmltools::htmlEscape(x$tp)), character(1)),
        Abrangência = vapply(RV, function(x) htmltools::htmlEscape(x$abr), character(1)),
        Oportunidades = vapply(RV, `[[`, integer(1), "n"),
        Elegíveis = vapply(RV, `[[`, integer(1), "ne"),
        Valor = vapply(RV, function(x) if (identical(x$val_txt, "Não informado")) '<span class="na">Não informado</span>' else htmltools::htmlEscape(x$val_txt), character(1)),
        `Próxima data-limite` = vapply(RV, function(x) {
          if (is.null(x$prox_row)) return("Não informado")
          v12_prazo_cell_html(x$prox_row$data_limite[[1]], x$prox_row$derived_status[[1]])
        }, character(1)),
        Campi = vapply(RV, function(x) {
          if (length(x$camp) == 0L) '<span class="na">A classificar</span>' else paste(vapply(x$camp, unit_icon_html, character(1)), collapse = " ")
        }, character(1)),
        Consultar = vapply(RV, function(x) sprintf('<button type="button" class="cons" data-fin-jump="%s">Ver oportunidades</button>', htmltools::htmlEscape(x$f, attribute = TRUE)), character(1))
      )
    }
    DT::datatable(
      shown, escape = FALSE, rownames = FALSE, selection = "none", class = "dt display",
      options = list(
        pageLength = 15, scrollX = TRUE,
        language = list(emptyTable = "Nenhum financiador encontrado.", search = "Pesquisar:", lengthMenu = "Mostrar _MENU_ registros", info = "Mostrando _START_ a _END_ de _TOTAL_ registros", paginate = list(previous = "Anterior", `next` = "Próximo")),
        columnDefs = list(dt_prazo_column_def(6), list(targets = c(7, 8), orderable = FALSE))
      )
    )
  }, server = FALSE)

  infer_saved_search_campus_vec <- function(df) {
    if (is.null(df) || nrow(df) == 0L) return(character())
    if ("campus" %in% names(df)) return(as.character(df$campus))
    vapply(as.character(df$nome_busca %||% ""), function(nm) {
      nl <- tolower(normalize_text(nm))
      if (grepl("universidade", nl)) "Universidade"
      else if (grepl("senai cimatec|amplo|park|sede", nl)) "Park"
      else if (grepl("mar|naval", nl)) "Mar"
      else if (grepl("sertao", nl)) "Sertão"
      else if (grepl("aeroespacial", nl)) "Aeroespacial"
      else if (grepl("digital|quantic", nl)) "Digital"
      else if (grepl("startup", nl)) "Startups"
      else "Todos"
    }, character(1))
  }

  output$saved_searches_table <- renderDT({
    req(rv$user)
    df <- rv$saved_searches
    if (nrow(df) == 0L) {
      shown <- tibble::tibble(
        ID = integer(), Nome = character(), Ecossistema = character(),
        Consulta = character(), Alerta = character(), `Criada em` = character(), Aplicar = character()
      )
    } else {
      c_vec <- infer_saved_search_campus_vec(df)
      shown <- tibble::tibble(
        ID = df$id,
        Nome = htmltools::htmlEscape(df$nome_busca),
        Ecossistema = htmltools::htmlEscape(vapply(c_vec, function(x) if (x %in% ECO_ORDER) unit_display_name(x) else x, character(1))),
        Consulta = sprintf('<div class="mono" title="%s">%s</div>', htmltools::htmlEscape(df$query_text, attribute = TRUE), htmltools::htmlEscape(df$query_text)),
        Alerta = dplyr::if_else(as.integer(df$alerta_ativo) == 1L, "Sim", "Não", missing = "Não"),
        `Criada em` = format_datetime_br_local(df$created_at),
        Aplicar = sprintf('<button type="button" class="cons" data-run-bs="%s">Aplicar</button>', df$id)
      )
    }
    DT::datatable(
      shown, escape = FALSE, rownames = FALSE, selection = "none", class = "dt display",
      options = list(pageLength = 10, scrollX = TRUE, columnDefs = list(list(orderable = FALSE, targets = c(3, 6))),
                     language = list(emptyTable = "Nenhuma busca salva encontrada.", search = "Pesquisar:", lengthMenu = "Mostrar _MENU_ registros", info = "Mostrando _START_ a _END_ de _TOTAL_ registros", paginate = list(previous = "Anterior", `next` = "Próximo")))
    )
  }, server = FALSE)

  observeEvent(input$run_saved_search_id, {
    id_to_run <- as.integer(input$run_saved_search_id)
    req(!is.na(id_to_run))
    row <- rv$saved_searches |> dplyr::filter(id == id_to_run)
    if (nrow(row) > 0L) {
      updateTextInput(session, "search_query", value = row$query_text[[1]])
      execute_search(row$query_text[[1]], save_history = FALSE)
      if (!is.null(conn)) mark_saved_search_run(conn, row$id[[1]])
      navigate_v12("op", "op", scroll_top = TRUE)
      session$sendCustomMessage("radar_toast", list(message = sprintf("Busca '%s' aplicada", row$nome_busca[[1]])))
    }
  })

  output$v12_criteria_table <- renderDT({
    req(rv$user)
    rows <- lapply(ECO_ORDER, function(u) {
      q <- if (exists("CAMPUS_SEARCH_QUERIES") && u %in% names(CAMPUS_SEARCH_QUERIES)) {
        CAMPUS_SEARCH_QUERIES[[u]]
      } else {
        paste(unlist(UNIT_META[[u]]$eixos), collapse = " | ")
      }
      tibble::tibble(
        Campus = sprintf("<b>%s</b>", htmltools::htmlEscape(unit_display_name(u))),
        `Busca salva associada` = htmltools::htmlEscape(UNIT_META[[u]]$full),
        `Termos que definem a aderência` = sprintf('<div class="mono" title="%s">%s</div>', htmltools::htmlEscape(q, attribute = TRUE), htmltools::htmlEscape(q)),
        Abrir = sprintf('<button type="button" class="cons" data-radar-unit="%s">Explorar</button>', htmltools::htmlEscape(u, attribute = TRUE))
      )
    })
    DT::datatable(
      dplyr::bind_rows(rows), escape = FALSE, rownames = FALSE, selection = "none", class = "dt display",
      options = list(pageLength = 10, dom = "t", columnDefs = list(list(orderable = FALSE, targets = c(2, 3))))
    )
  }, server = FALSE)

  # Categorias customizadas (Administração -> Categorias)
  observeEvent(input$v12_btn_add_cat_op, {
    req(rv$user, conn)
    nm <- trimws(as.character(input$v12_new_cat_op %||% ""))
    if (!nzchar(nm)) return()
    opps <- rv$opportunities
    present <- unique(opps$tipo_oportunidade[!is.na(opps$tipo_oportunidade) & nzchar(opps$tipo_oportunidade)])
    if (tolower(nm) %in% tolower(present)) {
      session$sendCustomMessage("radar_toast", list(message = "Essa categoria já existe na plataforma"))
      return()
    }
    ok <- add_user_category(conn, tipo = "oportunidade", nome = nm, criado_por = rv$user$email %||% "")
    updateTextInput(session, "v12_new_cat_op", value = "")
    rv$user_categories <- get_user_categories(conn)
    msg <- if (isTRUE(ok)) "Categoria incluída no filtro lateral" else "Essa categoria já foi adicionada"
    session$sendCustomMessage("radar_toast", list(message = msg))
  })

  observeEvent(input$v12_btn_add_cat_pesq, {
    req(rv$user, conn)
    nm <- trimws(as.character(input$v12_new_cat_pesq %||% ""))
    if (!nzchar(nm)) return()
    base_v <- c("Financiamento de atividades acadêmicas", "Colaboração internacional em projetos de pesquisa", "Contratação de serviço")
    if (tolower(nm) %in% tolower(base_v)) {
      session$sendCustomMessage("radar_toast", list(message = "Essa categoria já existe na plataforma"))
      return()
    }
    ok <- add_user_category(conn, tipo = "pesquisa", nome = nm, criado_por = rv$user$email %||% "")
    updateTextInput(session, "v12_new_cat_pesq", value = "")
    rv$user_categories <- get_user_categories(conn)
    msg <- if (isTRUE(ok)) "Categoria incluída no filtro lateral" else "Essa categoria já foi adicionada"
    session$sendCustomMessage("radar_toast", list(message = msg))
  })

  observeEvent(input$v12_del_cat, {
    req(rv$user, conn)
    p <- input$v12_del_cat
    tipo <- trimws(as.character(p$tipo %||% ""))
    nome <- trimws(as.character(p$nome %||% ""))
    req(nzchar(tipo), nzchar(nome))
    delete_user_category(conn, tipo = tipo, nome = nome)
    rv$user_categories <- get_user_categories(conn)
    if (identical(tipo, "oportunidade") && identical(tolower(input$filter_type %||% ""), tolower(nome))) {
      updateSelectInput(session, "filter_type", selected = "")
    }
    if (identical(tipo, "pesquisa") && identical(tolower(input$filter_cat_pesq %||% ""), tolower(nome))) {
      updateSelectInput(session, "filter_cat_pesq", selected = "")
    }
    session$sendCustomMessage("radar_toast", list(message = sprintf("Categoria '%s' removida", nome)))
  })

  render_cat_chips_block <- function(base_vals, custom_vals, tipo_key) {
    base_clean <- base_vals[!tolower(base_vals) %in% tolower(custom_vals)]
    base_tags <- lapply(base_clean, function(v) tags$span(v))
    custom_tags <- lapply(custom_vals, function(v) {
      tags$span(
        class = "nw",
        v,
        tags$button(
          type = "button",
          class = "cat-del",
          `data-del-cat-tipo` = tipo_key,
          `data-del-cat-nome` = v,
          title = sprintf("Remover '%s'", v),
          "\u00d7"
        )
      )
    })
    tagList(
      tags$div(class = "chips", base_tags, custom_tags),
      if (length(custom_vals) > 0L) {
        tags$div(class = "note", "Categorias em verde foram adicionadas manualmente; clique em × para remover.")
      }
    )
  }

  output$v12_cat_op_chips_ui <- renderUI({
    req(rv$user)
    opps <- rv$opportunities
    custom <- rv$user_categories
    extra <- if (nrow(custom) > 0) unique(custom$nome[custom$tipo == "oportunidade"]) else character()
    present <- sort(unique(opps$tipo_oportunidade[!is.na(opps$tipo_oportunidade) & nzchar(opps$tipo_oportunidade)]))
    render_cat_chips_block(present, extra, "oportunidade")
  })

  output$v12_cat_pesq_chips_ui <- renderUI({
    req(rv$user)
    custom <- rv$user_categories
    extra <- if (nrow(custom) > 0) unique(custom$nome[custom$tipo == "pesquisa"]) else character()
    base_v <- c(
      "Financiamento de atividades acadêmicas",
      "Colaboração internacional em projetos de pesquisa",
      "Contratação de serviço"
    )
    render_cat_chips_block(base_v, extra, "pesquisa")
  })

  # Alterar senha integrado (Administração -> Alterar senha)
  observeEvent(input$btn_adm_change_pwd, {
    req(rv$user)
    p1 <- trimws(as.character(input$adm_pwd_new %||% ""))
    p2 <- trimws(as.character(input$adm_pwd_confirm %||% ""))
    if (!nzchar(p1) || !nzchar(p2)) {
      rv$v12_pwd_feedback <- list(type = "err", msg = "Preencha ambos os campos de senha.")
      return()
    }
    if (nchar(p1) < 6L) {
      rv$v12_pwd_feedback <- list(type = "err", msg = "A nova senha deve conter no mínimo 6 caracteres.")
      return()
    }
    if (!identical(p1, p2)) {
      rv$v12_pwd_feedback <- list(type = "err", msg = "As senhas digitadas não coincidem.")
      return()
    }
    tok <- as.character(rv$access_token %||% "")
    if (!nzchar(tok)) {
      rv$v12_pwd_feedback <- list(type = "err", msg = "Sessão sem token ativo. Faça login novamente.")
      return()
    }
    res <- withProgress(message = "Atualizando senha no Supabase...", {
      supabase_update_password(tok, p1)
    })
    if (isTRUE(res$success)) {
      updateTextInput(session, "adm_pwd_new", value = "")
      updateTextInput(session, "adm_pwd_confirm", value = "")
      rv$v12_pwd_feedback <- list(type = "ok", msg = "Senha atualizada com sucesso no Supabase.")
      log_user_access(conn, rv$user, action = "ALTERAR_SENHA", details = "Senha atualizada via Administração")
      session$sendCustomMessage("radar_toast", list(message = "Senha atualizada com sucesso"))
    } else {
      rv$v12_pwd_feedback <- list(type = "err", msg = res$message %||% "Falha ao atualizar senha.")
    }
  })

  output$v12_adm_pwd_feedback <- renderUI({
    fb <- rv$v12_pwd_feedback
    if (is.null(fb)) return(NULL)
    cls <- if (identical(fb$type, "ok")) "alert alert-success" else "alert alert-danger"
    tags$div(class = cls, style = "margin-top:12px;padding:8px 12px;font-size:12.5px", fb$msg)
  })


  output$recommended_table <- renderDT({
    df <- recommend_opportunities(conn, filtered_results(), rv$current_query, top_n = 15, signature = interest_sig())
    if (nrow(df) == 0) {
      shown <- tibble::tibble(Título = character(), Financiador = factor(), Score = numeric(), Prazo = character(), Tipo = factor(), Link = character(), Visualizar = character())
    } else {
      shown <- df |>
        dplyr::mutate(
          Link = vapply(dplyr::coalesce(link_detalhe, link_origem), link_html, character(1), label = "Abrir"),
          Visualizar = vapply(id_registro, make_view_button, character(1)),
          Financiador = as.factor(entidade),
          Tipo = as.factor(tools::toTitleCase(tolower(dplyr::coalesce(tipo_oportunidade, "não especificado"))))
        ) |>
        dplyr::transmute(Título = titulo, Financiador, Score = score_aderencia, Prazo = format_date_br(data_limite), Tipo, Link, Visualizar)
    }
    DT::datatable(
      shown, 
      escape = FALSE, 
      rownames = FALSE,
      filter = "top", 
      options = list(
        pageLength = 10, 
        scrollX = TRUE, 
        language = list(emptyTable = "Nenhuma recomendação disponível."),
        columnDefs = list(
          dt_prazo_column_def(3),
          list(targets = c(0, 2, 3, 5, 6), searchable = FALSE)
        )
      )
    )
  }, server = FALSE)

  output$profile_summary <- renderUI({
    tags$div(
      h5("Usuário"),
      p(tags$strong("Instituição: "), "SENAI CIMATEC"),
      p(tags$strong("Palavras-chave: "), "quântica; tecnologia quântica; comunicação quântica; sensores quânticos; computação quântica"),
      p(tags$strong("Áreas: "), "Tecnologias Quânticas; Comunicação Quântica; Sensores Quânticos; Computação Quântica")
    )
  })

  output$collaborators_table <- renderDT({
    df <- find_potential_collaborators(conn, rv$current_query, top_n = 15)
    if (nrow(df) == 0) {
      shown <- tibble::tibble(
        Nome = character(),
        Instituição = character(),
        País = character(),
        Área = character(),
        `Palavras-chave` = character(),
        Similarity = character(),
        Email = character()
      )
    } else {
      if ("similarity" %in% names(df)) df$similarity <- sprintf("%.2f", round(as.numeric(df$similarity), 2))
      shown <- df |>
        dplyr::transmute(
          Nome = nome,
          Instituição = instituicao,
          País = pais,
          Área = area,
          `Palavras-chave` = palavras_chave,
          Similarity = similarity,
          Email = email
        )
    }
    DT::datatable(shown, options = list(pageLength = 10, scrollX = TRUE, language = list(emptyTable = "Nenhum colaborador potencial encontrado.")))
  }, server = FALSE)

  output$logs_table <- renderDT({
    req(rv$user)
    req(isTRUE(rv$is_dev_diretoria))
    DT::datatable(rv$logs |> dplyr::arrange(dplyr::desc(parse_datetime_safe(data_execucao))), options = list(pageLength = 15, scrollX = TRUE, language = list(emptyTable = "Nenhum log registrado.")))
  }, server = FALSE)

  output$user_access_logs_table <- renderDT({
    req(rv$user)
    req(isTRUE(rv$is_dev_diretoria))
    logs_df <- get_user_access_logs(conn, limit = 500)
    if (nrow(logs_df) == 0) {
      shown <- tibble::tibble(
        `Data/Hora` = character(),
        `E-mail` = character(),
        Perfil = character(),
        Ação = character(),
        Detalhes = character()
      )
    } else {
      shown <- logs_df |>
        dplyr::transmute(
          `Data/Hora` = timestamp,
          `E-mail` = email,
          Perfil = vapply(role, role_display_name, character(1)),
          Ação = action,
          Detalhes = details
        )
    }
    DT::datatable(
      shown, 
      options = list(pageLength = 15, scrollX = TRUE, language = list(emptyTable = "Nenhum registro de acesso encontrado.")), 
      rownames = FALSE
    )
  }, server = FALSE)

  # ─── Painel do Desenvolvedor (controle de acessos no Supabase) ──────────────
  perm_trigger <- reactiveVal(Sys.time())
  dev_table_render_tick <- reactiveVal(0L)
  dev_audit_refresh_nonce <- reactiveVal(0L)
  dev_users_state <- reactiveVal(list(
    users = normalize_supabase_profiles_df(NULL),
    rpc_available = TRUE,
    source = "init",
    message = NULL
  ))
  dev_panel_notice <- reactiveVal(NULL)

  format_datetime_br_local <- function(x) {
    dt <- parse_datetime_safe(x)
    vapply(seq_along(dt), function(i) {
      if (is.na(dt[[i]])) return("—")
      local_dt <- tryCatch(lubridate::with_tz(dt[[i]], tzone = "America/Bahia"), error = function(e) dt[[i]])
      format(local_dt, "%d/%m/%Y %H:%M")
    }, character(1))
  }

  with_fresh_access_token <- function(fn) {
    res <- fn(rv$access_token)
    if (identical(res$status_code, 401L) && nzchar(as.character(rv$refresh_token %||% ""))) {
      ref <- tryCatch(supabase_refresh_session(rv$refresh_token), error = function(e) list(success = FALSE))
      if (isTRUE(ref$success) && nzchar(as.character(ref$access_token %||% ""))) {
        rv$access_token <- ref$access_token
        rv$refresh_token <- ref$refresh_token %||% rv$refresh_token
        user_payload <- list(
          id = as.character(rv$user$id %||% ""),
          email = as.character(rv$user$email %||% ""),
          cargo = as.character(rv$user$cargo %||% "leitor"),
          role = as.character(rv$user$role %||% "authenticated")
        )
        session$sendCustomMessage("save_auth_session", list(
          access_token = rv$access_token,
          refresh_token = rv$refresh_token,
          user = user_payload
        ))
        res <- fn(rv$access_token)
      }
    }
    res
  }

  load_dev_users <- function(notify_success = FALSE) {
    if (!isTRUE(rv$is_developer) || is.null(rv$user)) return(invisible(NULL))
    res <- tryCatch(
      with_fresh_access_token(function(tok) supabase_dev_list_users(access_token = tok)),
      error = function(e) list(
        success = FALSE,
        users = normalize_supabase_profiles_df(NULL),
        rpc_available = FALSE,
        source = "error",
        message = conditionMessage(e)
      )
    )
    dev_users_state(res)
    dev_table_render_tick(dev_table_render_tick() + 1L)
    if (isTRUE(notify_success) && isTRUE(res$success)) {
      showNotification("Lista de usuários atualizada com sucesso.", type = "message")
    } else if (!isTRUE(res$success) && nzchar(res$message %||% "")) {
      showNotification(res$message, type = "error", duration = 6)
    }
    invisible(res)
  }

  observeEvent(rv$is_developer, {
    if (isTRUE(rv$is_developer)) {
      dev_panel_notice(NULL)
      load_dev_users()
      dev_audit_refresh_nonce(dev_audit_refresh_nonce() + 1L)
    }
  }, ignoreInit = TRUE)

  observeEvent(list(input$main_tabs, input$admin_subtabs), {
    if (identical(input$main_tabs, "administracao") &&
        identical(input$admin_subtabs, "painel_desenvolvedor") &&
        isTRUE(rv$is_developer)) {
      load_dev_users()
      dev_audit_refresh_nonce(dev_audit_refresh_nonce() + 1L)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$btn_dev_refresh_users, {
    req(rv$user)
    if (!isTRUE(rv$is_developer)) return()
    dev_panel_notice(NULL)
    load_dev_users(notify_success = TRUE)
  })

  observeEvent(input$btn_dev_refresh_audit, {
    req(rv$user)
    if (!isTRUE(rv$is_developer)) return()
    dev_audit_refresh_nonce(dev_audit_refresh_nonce() + 1L)
    showNotification("Auditoria de permissões atualizada.", type = "message")
  })

  observeEvent(input$dev_change_user_role, {
    req(rv$user)
    if (!isTRUE(rv$is_developer)) {
      showNotification("Acesso restrito ao perfil Desenvolvedor.", type = "error")
      return()
    }

    payload <- input$dev_change_user_role
    target_id <- trimws(as.character(payload$user_id %||% ""))
    new_cargo <- canonical_role(payload$cargo %||% "")
    self_id <- trimws(as.character(rv$user$id %||% ""))

    if (!nzchar(target_id) || !nzchar(new_cargo)) {
      dev_table_render_tick(dev_table_render_tick() + 1L)
      return()
    }

    if (nzchar(self_id) && identical(target_id, self_id) && !identical(new_cargo, "desenvolvedor")) {
      msg <- "Você não pode remover seu próprio acesso de desenvolvedor."
      dev_panel_notice(list(type = "warning", text = msg))
      showNotification(msg, type = "warning", duration = 6)
      dev_table_render_tick(dev_table_render_tick() + 1L)
      return()
    }

    users_df <- dev_users_state()$users
    idx <- which(users_df$id == target_id)
    target_email <- if (length(idx) > 0) users_df$email[[idx[[1]]]] else target_id

    res <- with_fresh_access_token(function(tok) {
      supabase_dev_update_user_role(access_token = tok, target_user_id = target_id, new_cargo = new_cargo)
    })

    if (isTRUE(res$success)) {
      role_lbl <- switch(
        res$cargo,
        desenvolvedor = "Desenvolvedor",
        diretoria = "Diretoria",
        superintendencia = "Superintendência",
        leitor = "Leitor / Pesquisador",
        role_display_name(res$cargo)
      )
      log_user_access(
        conn,
        rv$user,
        action = "ALTERAR_PERMISSAO_SUPABASE",
        details = sprintf("Alterou '%s' (%s) para '%s'", target_email, target_id, res$cargo)
      )
      msg <- sprintf("Nível de acesso de %s atualizado para %s.", target_email, role_lbl)
      dev_panel_notice(list(type = "success", text = msg))
      showNotification(msg, type = "message")
      load_dev_users()
      dev_audit_refresh_nonce(dev_audit_refresh_nonce() + 1L)
    } else {
      err_txt <- res$message %||% "Não foi possível atualizar o nível de acesso."
      dev_panel_notice(list(type = "danger", text = err_txt))
      showNotification(err_txt, type = "error", duration = 8)
      dev_table_render_tick(dev_table_render_tick() + 1L)
    }
  })

  output$dev_summary_cards_ui <- renderUI({
    req(rv$user)
    req(isTRUE(rv$is_developer))
    df <- dev_users_state()$users
    cargos <- vapply(df$cargo, canonical_role, character(1))
    total <- nrow(df)
    n_dev <- sum(cargos == "desenvolvedor")
    n_dir_sup <- sum(cargos %in% c("diretoria", "superintendencia"))
    n_leitor <- sum(cargos == "leitor" | !nzchar(cargos))

    tags$div(
      class = "dev-summary-grid",
      tags$div(class = "dev-summary-card", tags$strong(total), tags$span("Usuários cadastrados")),
      tags$div(class = "dev-summary-card", tags$strong(n_dev), tags$span("Desenvolvedores")),
      tags$div(class = "dev-summary-card", tags$strong(n_dir_sup), tags$span("Diretoria / Superintendência")),
      tags$div(class = "dev-summary-card", tags$strong(n_leitor), tags$span("Leitores / Pesquisadores"))
    )
  })

  output$dev_panel_status_ui <- renderUI({
    req(rv$user)
    req(isTRUE(rv$is_developer))
    state <- dev_users_state()
    notice <- dev_panel_notice()

    alerts <- list()
    if (!isTRUE(state$success) && nzchar(state$message %||% "")) {
      alerts <- c(alerts, list(tags$div(
        class = "alert alert-danger py-2 px-3 mb-2",
        style = "font-size: 0.85rem;",
        tags$i(class = "fa fa-circle-exclamation", style = "margin-right: 6px;"),
        state$message
      )))
    } else if (!isTRUE(state$rpc_available) && nzchar(state$message %||% "")) {
      alerts <- c(alerts, list(tags$div(
        class = "alert alert-warning py-2 px-3 mb-2",
        style = "font-size: 0.85rem;",
        tags$i(class = "fa fa-triangle-exclamation", style = "margin-right: 6px;"),
        state$message
      )))
    }

    if (!is.null(notice) && nzchar(notice$text %||% "")) {
      cls <- switch(notice$type %||% "info",
                    success = "alert alert-success py-2 px-3 mb-2",
                    warning = "alert alert-warning py-2 px-3 mb-2",
                    danger = "alert alert-danger py-2 px-3 mb-2",
                    "alert alert-info py-2 px-3 mb-2")
      ico <- switch(notice$type %||% "info",
                    success = "fa fa-circle-check",
                    warning = "fa fa-triangle-exclamation",
                    danger = "fa fa-circle-exclamation",
                    "fa fa-circle-info")
      alerts <- c(alerts, list(tags$div(
        class = cls,
        style = "font-size: 0.85rem;",
        tags$i(class = ico, style = "margin-right: 6px;"),
        notice$text
      )))
    }

    if (length(alerts) == 0) return(NULL)
    tagList(alerts)
  })

  output$dev_users_table_ui <- renderUI({
    req(rv$user)
    req(isTRUE(rv$is_developer))
    dev_table_render_tick()

    df <- dev_users_state()$users
    if (!is.data.frame(df) || nrow(df) == 0) {
      return(tags$div(
        style = "padding: 2rem; text-align: center; color: #64748b; font-size: 0.9rem;",
        "Nenhum usuário encontrado no Supabase."
      ))
    }

    search_term <- tolower(trimws(input$dev_search_user %||% ""))
    filter_role <- input$dev_filter_role %||% "todos"

    df$canonical <- vapply(df$cargo, function(cg) {
      r <- canonical_role(cg)
      if (nzchar(r)) r else "leitor"
    }, character(1))

    if (nzchar(search_term)) {
      df <- df[grepl(search_term, tolower(df$email %||% ""), fixed = TRUE), , drop = FALSE]
    }
    if (!identical(filter_role, "todos")) {
      df <- df[df$canonical == filter_role, , drop = FALSE]
    }

    if (nrow(df) == 0) {
      return(tags$div(
        style = "padding: 2rem; text-align: center; color: #64748b; font-size: 0.9rem;",
        "Nenhum usuário corresponde aos filtros aplicados."
      ))
    }

    self_id <- trimws(as.character(rv$user$id %||% ""))
    self_email <- tolower(trimws(as.character(rv$user$email %||% "")))
    cad_fmt <- format_datetime_br_local(df$criado_em)
    ult_fmt <- format_datetime_br_local(df$ultimo_acesso_em)

    role_options <- list(
      list(value = "leitor", label = "Leitor / Pesquisador"),
      list(value = "diretoria", label = "Diretoria"),
      list(value = "superintendencia", label = "Superintendência"),
      list(value = "desenvolvedor", label = "Desenvolvedor")
    )

    rows <- lapply(seq_len(nrow(df)), function(i) {
      uid <- as.character(df$id[[i]] %||% "")
      uemail <- as.character(df$email[[i]] %||% "")
      ucargo <- df$canonical[[i]]
      is_self <- (nzchar(self_id) && identical(uid, self_id)) ||
        (nzchar(self_email) && identical(tolower(trimws(uemail)), self_email))

      badge_label <- switch(
        ucargo,
        desenvolvedor = "Desenvolvedor",
        diretoria = "Diretoria",
        superintendencia = "Superintendência",
        leitor = "Leitor / Pesquisador",
        "Leitor / Pesquisador"
      )
      scope_desc <- switch(
        ucargo,
        desenvolvedor = "Acesso total + Painel do Desenvolvedor",
        diretoria = "Acesso total (sem Painel Dev)",
        superintendencia = "Acesso total (sem Painel Dev)",
        leitor = "Visualização e busca de editais",
        "Visualização e busca de editais"
      )

      opt_tags <- lapply(role_options, function(opt) {
        if (identical(opt$value, ucargo)) {
          tags$option(value = opt$value, selected = "selected", opt$label)
        } else {
          tags$option(value = opt$value, opt$label)
        }
      })

      select_attrs <- list(
        class = "form-select form-select-sm dev-role-select",
        `data-user-id` = uid,
        `data-current-role` = ucargo,
        `aria-label` = paste("Nível de acesso de", uemail)
      )
      if (is_self || !nzchar(uid)) {
        select_attrs$disabled <- "disabled"
        select_attrs$title <- if (is_self) {
          "Você não pode alterar seu próprio acesso de desenvolvedor"
        } else {
          "Usuário sem ID válido no Supabase"
        }
      }

      tags$tr(
        tags$td(
          tags$div(
            class = "dev-user-email",
            uemail,
            if (is_self) tags$span(class = "dev-badge-self", "Você")
          ),
          tags$div(style = "font-size: 0.72rem; color: #94a3b8;", uid)
        ),
        tags$td(
          tags$div(style = "font-size: 0.78rem; color: #334155;", paste("Cad.:", cad_fmt[[i]])),
          tags$div(style = "font-size: 0.75rem; color: #64748b;", paste("Últ.:", ult_fmt[[i]]))
        ),
        tags$td(
          tags$span(class = sprintf("dev-role-badge role-%s", ucargo), badge_label),
          tags$div(style = "font-size: 0.74rem; color: #64748b; margin-top: 4px;", scope_desc)
        ),
        tags$td(
          do.call(tags$select, c(select_attrs, opt_tags)),
          tags$span(class = "dev-row-feedback", `aria-live` = "polite")
        )
      )
    })

    tags$table(
      class = "table table-hover align-middle dev-users-table",
      tags$thead(
        tags$tr(
          tags$th("Usuário"),
          tags$th("Datas"),
          tags$th("Perfil & Escopo"),
          tags$th("Nível de acesso")
        )
      ),
      tags$tbody(rows)
    )
  })

  output$dev_audit_logs_table <- renderDT({
    req(rv$user)
    req(isTRUE(rv$is_developer))
    dev_audit_refresh_nonce()

    audit_df <- tryCatch(
      supabase_dev_list_audit_logs(access_token = rv$access_token, limit = 100),
      error = function(e) tibble::tibble()
    )

    if (!is.data.frame(audit_df) || nrow(audit_df) == 0) {
      shown <- tibble::tibble(
        `Data/Hora` = character(),
        `Alterado por` = character(),
        `Usuário alvo` = character(),
        `Cargo anterior` = character(),
        `Cargo novo` = character()
      )
    } else {
      shown <- audit_df |>
        dplyr::transmute(
          `Data/Hora` = format_datetime_br_local(criado_em),
          `Alterado por` = dplyr::coalesce(as.character(ator_email), "—"),
          `Usuário alvo` = dplyr::coalesce(as.character(alvo_email), "—"),
          `Cargo anterior` = ifelse(
            is.na(cargo_anterior) | !nzchar(trimws(as.character(cargo_anterior))),
            "—",
            vapply(cargo_anterior, role_display_name, character(1))
          ),
          `Cargo novo` = vapply(cargo_novo, role_display_name, character(1))
        )
    }

    DT::datatable(
      shown,
      rownames = FALSE,
      options = list(
        pageLength = 12,
        scrollX = TRUE,
        language = list(emptyTable = "Nenhuma alteração de permissão registrada no Supabase.")
      )
    )
  }, server = FALSE)

  output$user_permissions_table <- renderDT({
    req(rv$user)
    req(isTRUE(rv$is_developer))
    perm_trigger()
    
    # Fallback local em SQLite (tabela user_permissions)
    df <- get_user_permissions(conn)
    if (nrow(df) == 0) {
      shown <- tibble::tibble(
        `E-mail` = character(),
        `Nível` = character(),
        `Atualizado em` = character(),
        `Ação` = character()
      )
    } else {
      shown <- df |>
        dplyr::mutate(
          `Ação` = vapply(email, function(em) {
            sprintf(
              "<button type='button' class='btn btn-sm btn-outline-danger btn-remove-local-perm' style='padding: 2px 8px; font-size: 0.72rem;' data-perm-email='%s'><i class='fa fa-trash'></i> Remover</button>",
              htmltools::htmlEscape(em, attribute = TRUE)
            )
          }, character(1))
        ) |>
        dplyr::transmute(
          `E-mail` = email,
          `Nível` = vapply(role, role_display_name, character(1)),
          `Atualizado em` = updated_at,
          `Ação`
        )
    }
    DT::datatable(
      shown, 
      escape = FALSE, 
      rownames = FALSE, 
      options = list(pageLength = 8, scrollX = TRUE, language = list(emptyTable = "Nenhuma permissão local configurada."))
    )
  }, server = FALSE)

  observeEvent(input$btn_save_permission, {
    req(rv$user)
    if (!isTRUE(rv$is_developer)) return()
    em <- trimws(input$perm_user_email %||% "")
    role <- input$perm_user_role %||% "leitor"
    if (!nzchar(em)) {
      showNotification("Por favor, informe o e-mail do usuário.", type = "warning")
      return()
    }
    set_user_permission(conn, em, role)
    log_user_access(conn, rv$user, action = "ALTERAR_PERMISSAO", details = sprintf("Definiu '%s' como '%s' (local)", em, role))
    showNotification(sprintf("Permissão local de '%s' atualizada para '%s' com sucesso.", em, role), type = "message")
    updateTextInput(session, "perm_user_email", value = "")
    perm_trigger(Sys.time())
  })

  observeEvent(input$btn_remove_perm_email, {
    req(rv$user)
    if (!isTRUE(rv$is_developer)) return()
    em <- input$btn_remove_perm_email
    req(em)
    remove_user_permission(conn, em)
    log_user_access(conn, rv$user, action = "REMOVER_PERMISSAO", details = sprintf("Removeu permissão local de '%s'", em))
    showNotification(sprintf("Permissão local de '%s' removida.", em), type = "message")
    perm_trigger(Sys.time())
  })

  # ─── Painel do Desenvolvedor: CRUD manual de editais com aderência automática ─
  dev_editing_edital_id <- reactiveVal(NULL)
  dev_deleting_edital_id <- reactiveVal(NULL)
  dev_ed_form_err <- reactiveVal(NULL)

  output$dev_ed_form_error_ui <- renderUI({
    err <- dev_ed_form_err()
    if (is.null(err) || !nzchar(err)) return(NULL)
    tags$div(class = "alert alert-danger", style = "margin-bottom:12px;padding:8px 12px;font-size:12.5px", err)
  })

  output$dev_editais_table <- renderDT({
    req(rv$user)
    req(isTRUE(rv$is_developer))
    df <- opportunities_prepared()
    if (nrow(df) == 0L) {
      shown <- tibble::tibble(
        Título = character(), Financiador = character(), Origem = character(),
        `Data-limite` = character(), Situação = character(), `Campi aderentes` = character(), Ações = character()
      )
    } else {
      shown <- tibble::tibble(
        Título = htmltools::htmlEscape(stringr::str_trunc(df$titulo, 85L)),
        Financiador = htmltools::htmlEscape(df$entidade_std),
        Origem = ifelse(grepl("manual", tolower(paste(df$metodo_coleta %||% "", df$validacao_motivo %||% ""))), '<span class="tg a">Manual</span>', '<span class="tg n">Coleta</span>'),
        `Data-limite` = format_date_ddmmyyyy(df$data_limite),
        Situação = v12_sit_cell_html(df$derived_status),
        `Campi aderentes` = ifelse(nzchar(df$campi_display), htmltools::htmlEscape(df$campi_display), '<span class="na">A classificar</span>'),
        Ações = sprintf(
          '<div style="display:flex;gap:6px"><button type="button" class="b sm" data-dev-edit-edital="%s"><i class="fa-solid fa-pen"></i> Editar</button><button type="button" class="b sm" style="color:#b91c1c;border-color:#fecaca" data-dev-del-edital="%s"><i class="fa-solid fa-trash"></i> Excluir</button></div>',
          htmltools::htmlEscape(df$id_registro, attribute = TRUE),
          htmltools::htmlEscape(df$id_registro, attribute = TRUE)
        )
      )
    }
    DT::datatable(
      shown, escape = FALSE, rownames = FALSE, selection = "none", class = "dt display",
      options = list(
        pageLength = 12, scrollX = TRUE,
        columnDefs = list(list(orderable = FALSE, targets = 6)),
        language = list(
          emptyTable = "Nenhum edital cadastrado.",
          search = "Pesquisar:", lengthMenu = "Mostrar _MENU_ registros",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
          paginate = list(previous = "Anterior", `next` = "Próximo")
        )
      )
    )
  }, server = FALSE)

  open_dev_edital_modal <- function(row = NULL) {
    dev_ed_form_err(NULL)
    is_edit <- !is.null(row) && nrow(row) > 0L
    dev_editing_edital_id(if (is_edit) as.character(row$id_registro[[1L]]) else NULL)
    val <- function(col, def = "") {
      if (!is_edit || !col %in% names(row)) return(def)
      v <- row[[col]][[1L]]
      if (is.null(v) || is.na(v)) def else as.character(v)
    }
    dl_val <- if (is_edit && !is.na(parse_date_safe(val("data_limite")))) format(parse_date_safe(val("data_limite")), "%Y-%m-%d") else ""
    fluxo_val <- is_edit && isTRUE(suppressWarnings(as.integer(val("fluxo_continuo", "0"))) == 1L)
    valor_num_str <- if (is_edit && !is.na(suppressWarnings(as.numeric(val("valor_financiado", ""))))) val("valor_financiado", "") else ""
    tipo_base <- unique(c(TIPOS_OPORTUNIDADE, val("tipo_oportunidade", "")))
    tipo_base <- tipo_base[nzchar(tipo_base)]
    tipo_choices <- c("Selecione..." = "", stats::setNames(tipo_base, tipo_base))
    tipo_sel <- if (is_edit) val("tipo_oportunidade", "") else ""
    status_choices <- c("Selecione..." = "", "Aberto" = "aberto", "Em breve" = "em_breve", "Desconhecido" = "desconhecido", "Encerrado" = "encerrado")
    status_sel <- if (is_edit) tolower(val("status", "")) else ""

    dl_input <- textInput("dev_ed_data_limite", "Data-limite (AAAA-MM-DD) *", value = dl_val, placeholder = "Ex.: 2027-03-31", width = "100%")
    if (isTRUE(fluxo_val)) {
      dl_input <- htmltools::tagQuery(dl_input)$find("input")$addAttrs(disabled = "disabled")$allTags()
    }

    showModal(modalDialog(
      title = tags$div(
        style = "color:#0b2a5b;font-weight:700",
        tags$i(class = if (is_edit) "fa-solid fa-pen-to-square" else "fa-solid fa-plus-circle", style = "margin-right:8px"),
        if (is_edit) "Editar Edital / Oportunidade" else "Adicionar Novo Edital Manualmente"
      ),
      size = "l",
      easyClose = TRUE,
      uiOutput("dev_ed_form_error_ui"),
      tags$p(style = "margin:0 0 10px;font-size:12px;color:#475569", "Campos marcados com * são obrigatórios (informe Data-limite ou marque Fluxo contínuo)."),
      tags$div(
        style = "display:grid;grid-template-columns:1fr 1fr;gap:12px",
        tags$div(style = "grid-column:1/3", textInput("dev_ed_titulo", "Título do edital *", value = val("titulo"), width = "100%")),
        textInput("dev_ed_entidade", "Instituição financiadora *", value = val("entidade"), placeholder = "Ex.: FINEP, CNPq, FAPESB", width = "100%"),
        selectInput("dev_ed_tipo", "Tipo de oportunidade *", choices = tipo_choices, selected = tipo_sel, width = "100%"),
        selectInput("dev_ed_status", "Situação inicial *", choices = status_choices, selected = status_sel, width = "100%"),
        textInput("dev_ed_pais", "País de origem *", value = if (is_edit) val("pais_origem") else "", placeholder = "Ex.: Brasil, Estados Unidos", width = "100%"),
        textInput("dev_ed_localidade", "Localidade / Abrangência *", value = if (is_edit) val("localidade") else "", placeholder = "Ex.: Nacional, Bahia, Internacional", width = "100%"),
        tags$div(
          dl_input,
          tags$div(
            style = "margin-top:6px;display:flex;align-items:center;gap:6px",
            checkboxInput("dev_ed_fluxo", "Fluxo contínuo * (desabilita data-limite)", value = fluxo_val)
          )
        ),
        tags$div(
          textInput("dev_ed_valor", "Valor disponível (numérico)", value = valor_num_str, placeholder = "Ex.: 1500000", width = "100%"),
          textInput("dev_ed_moeda", "Moeda", value = val("moeda", "BRL"), width = "100%")
        ),
        tags$div(style = "grid-column:1/3", textInput("dev_ed_link", "Link oficial do edital / chamada *", value = dplyr::coalesce(val("link_detalhe"), val("link_origem")), placeholder = "https://...", width = "100%")),
        tags$div(style = "grid-column:1/3", textInput("dev_ed_elegibilidade", "Elegibilidade / Público-alvo", value = val("elegibilidade"), placeholder = "Ex.: ICTs, Universidades, Empresas, Startups...", width = "100%")),
        textInput("dev_ed_area", "Área temática", value = val("area_tematica"), width = "100%"),
        textInput("dev_ed_kw", "Palavras-chave", value = val("palavras_chave"), placeholder = "Ex.: energia offshore, IA, manufatura", width = "100%"),
        tags$div(style = "grid-column:1/3", textAreaInput("dev_ed_descricao", "Objeto de financiamento / Descrição resumida", value = val("descricao_resumida"), rows = 3, width = "100%")),
        tags$div(
          style = "grid-column:1/3;background:#eff6ff;border:1px solid #bfdbfe;border-radius:8px;padding:10px 14px",
          checkboxInput("dev_ed_auto_adherence", "Executar avaliação automática de aderência pelos critérios do SENAI CIMATEC ao salvar", value = TRUE, width = "100%")
        )
      ),
      footer = tagList(
        modalButton("Cancelar"),
        actionButton("btn_dev_save_edital", if (is_edit) "Salvar alterações e avaliar aderência" else "Salvar edital e avaliar aderência", class = "b p", icon = icon("check"))
      )
    ))
    session$sendCustomMessage("radar_sync_dev_fluxo", list())
  }

  observeEvent(input$btn_dev_open_add_edital, {
    req(rv$user)
    if (!isTRUE(rv$is_developer)) return()
    open_dev_edital_modal(NULL)
  })

  observeEvent(input$dev_edit_edital_id, {
    req(rv$user)
    if (!isTRUE(rv$is_developer)) return()
    id <- trimws(as.character(input$dev_edit_edital_id$id %||% ""))
    req(nzchar(id))
    row <- rv$opportunities |> dplyr::filter(id_registro == id)
    if (nrow(row) > 0L) open_dev_edital_modal(row[1L, , drop = FALSE])
  })

  observeEvent(input$btn_dev_save_edital, {
    req(rv$user, conn)
    if (!isTRUE(rv$is_developer)) return()
    tit <- trimws(as.character(input$dev_ed_titulo %||% ""))
    ent <- trimws(as.character(input$dev_ed_entidade %||% ""))
    tipo_op <- trimws(as.character(input$dev_ed_tipo %||% ""))
    st_val <- trimws(as.character(input$dev_ed_status %||% ""))
    pais <- trimws(as.character(input$dev_ed_pais %||% ""))
    loc <- trimws(as.character(input$dev_ed_localidade %||% ""))
    lnk <- trimws(as.character(input$dev_ed_link %||% ""))
    is_fluxo <- isTRUE(input$dev_ed_fluxo)
    dl_raw <- if (is_fluxo) "" else trimws(as.character(input$dev_ed_data_limite %||% ""))
    dl_parsed <- if (!is_fluxo && nzchar(dl_raw)) parse_date_safe(dl_raw) else as.Date(NA)

    missing <- character()
    if (!nzchar(tit)) missing <- c(missing, "Título do edital")
    if (!nzchar(ent)) missing <- c(missing, "Instituição financiadora")
    if (!nzchar(tipo_op)) missing <- c(missing, "Tipo de oportunidade")
    if (!nzchar(st_val)) missing <- c(missing, "Situação inicial")
    if (!nzchar(pais)) missing <- c(missing, "País de origem")
    if (!nzchar(loc)) missing <- c(missing, "Localidade / Abrangência")
    if (!is_fluxo && !nzchar(dl_raw)) missing <- c(missing, "Data-limite (ou marque Fluxo contínuo)")
    if (!nzchar(lnk)) missing <- c(missing, "Link oficial do edital")

    if (length(missing) > 0L) {
      msg <- paste0("Preencha os campos obrigatórios: ", paste(missing, collapse = ", "), ".")
      dev_ed_form_err(msg)
      showNotification(msg, type = "warning", duration = 6)
      return()
    }
    if (!is_fluxo && is.na(dl_parsed)) {
      msg <- "Data-limite inválida. Use o formato AAAA-MM-DD (ex.: 2027-03-31) ou marque Fluxo contínuo."
      dev_ed_form_err(msg)
      showNotification(msg, type = "warning", duration = 6)
      return()
    }
    if (!grepl("^https?://", lnk, ignore.case = TRUE)) {
      msg <- "Link oficial inválido. Informe uma URL iniciando com http:// ou https://."
      dev_ed_form_err(msg)
      showNotification(msg, type = "warning", duration = 6)
      return()
    }
    dev_ed_form_err(NULL)

    edit_id <- dev_editing_edital_id()
    is_edit <- !is.null(edit_id) && nzchar(edit_id)
    val_num <- suppressWarnings(as.numeric(gsub(",", ".", gsub("[^0-9.,]", "", as.character(input$dev_ed_valor %||% "")))))
    elg <- trimws(as.character(input$dev_ed_elegibilidade %||% ""))
    desc <- trimws(as.character(input$dev_ed_descricao %||% ""))
    area <- trimws(as.character(input$dev_ed_area %||% ""))
    kw <- trimws(as.character(input$dev_ed_kw %||% ""))
    moeda <- trimws(as.character(input$dev_ed_moeda %||% "BRL"))

    base_row <- if (is_edit) {
      r_old <- rv$opportunities |> dplyr::filter(id_registro == edit_id)
      if (nrow(r_old) > 0L) r_old[1L, , drop = FALSE] else tibble::tibble(id_registro = edit_id)
    } else {
      h <- digest::digest(paste(ent, normalize_text(tit), lnk, Sys.time(), sep = "||"), algo = "md5")
      tibble::tibble(
        id_registro = paste0("manual_", substr(h, 1L, 16L)),
        hash_deduplicacao = h,
        fonte_oficial = "manual_dev",
        metodo_coleta = "manual"
      )
    }

    base_row$titulo <- tit
    base_row$entidade <- ent
    base_row$tipo_oportunidade <- tipo_op
    base_row$status <- st_val
    base_row$pais_origem <- pais
    base_row$localidade <- loc
    base_row$fluxo_continuo <- if (is_fluxo) 1L else 0L
    base_row$data_limite <- if (!is_fluxo && !is.na(dl_parsed)) format(dl_parsed, "%Y-%m-%d") else NA_character_
    base_row$valor_financiado <- if (!is.na(val_num) && is.finite(val_num)) val_num else NA_real_
    base_row$moeda <- if (nzchar(moeda)) moeda else "BRL"
    base_row$link_detalhe <- lnk
    base_row$link_origem <- lnk
    base_row$elegibilidade <- if (nzchar(elg)) elg else NA_character_
    base_row$area_tematica <- if (nzchar(area)) area else NA_character_
    base_row$palavras_chave <- if (nzchar(kw)) kw else NA_character_
    base_row$descricao_resumida <- if (nzchar(desc)) desc else NA_character_
    if (!is_edit || is.na(base_row$texto_bruto %||% NA_character_) || !nzchar(base_row$texto_bruto %||% "")) {
      base_row$texto_bruto <- paste(c(tit, area, kw, elg, desc)[nzchar(c(tit, area, kw, elg, desc))], collapse = " | ")
    }
    base_row$validacao_status <- "valido"
    base_row$validacao_motivo <- "manual:desenvolvedor"
    base_row$validacao_em <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    base_row$data_hora_coleta <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

    clear_cols <- character()
    if (is.na(base_row$data_limite)) clear_cols <- c(clear_cols, "data_limite")
    if (is.na(base_row$valor_financiado)) clear_cols <- c(clear_cols, "valor_financiado")
    if (is.na(base_row$link_detalhe)) clear_cols <- c(clear_cols, "link_detalhe")
    if (is.na(base_row$elegibilidade)) clear_cols <- c(clear_cols, "elegibilidade")
    if (is.na(base_row$descricao_resumida)) clear_cols <- c(clear_cols, "descricao_resumida")
    clear_list <- if (length(clear_cols) > 0L && is_edit) stats::setNames(list(clear_cols), edit_id) else NULL

    if (isTRUE(input$dev_ed_auto_adherence)) {
      for (nuc in names(.nucleus_evaluators())) {
        base_row[[paste0("aderencia_", nuc, "_nivel")]] <- NA_character_
        base_row[[paste0("aderencia_", nuc, "_justificativa")]] <- NA_character_
        base_row[[paste0("aderencia_", nuc, "_score")]] <- NA_real_
      }
      base_row <- ensure_nucleus_levels(base_row)
      base_row$campus <- derive_campus_from_levels(base_row)
    }

    withProgress(message = "Salvando edital e calculando aderência...", {
      upsert_opportunities(conn, base_row, clear_fields = clear_list)
    })
    removeModal()
    refresh_data()
    log_user_access(conn, rv$user, action = if (is_edit) "EDITAR_EDITAL" else "ADICIONAR_EDITAL", details = sprintf("%s (%s)", tit, base_row$id_registro[[1L]]))
    camp_msg <- base_row$campus[[1L]] %||% "A classificar"
    session$sendCustomMessage("radar_toast", list(message = sprintf("Edital salvo! Aderência automática: %s", camp_msg)))
  })

  observeEvent(input$dev_del_edital_id, {
    req(rv$user)
    if (!isTRUE(rv$is_developer)) return()
    id <- trimws(as.character(input$dev_del_edital_id$id %||% ""))
    req(nzchar(id))
    row <- rv$opportunities |> dplyr::filter(id_registro == id)
    if (nrow(row) == 0L) return()
    dev_deleting_edital_id(id)
    showModal(modalDialog(
      title = tags$div(style = "color:#b91c1c;font-weight:700", tags$i(class = "fa-solid fa-triangle-exclamation"), " Confirmar Exclusão de Edital"),
      p("Deseja realmente excluir permanentemente este edital da base de dados?"),
      tags$div(style = "background:#fef2f2;border:1px solid #fecaca;border-radius:8px;padding:10px 12px;font-weight:600;color:#991b1b", row$titulo[[1L]]),
      footer = tagList(
        modalButton("Cancelar"),
        actionButton("btn_dev_confirm_del_edital", "Excluir definitivamente", class = "btn btn-danger", icon = icon("trash"))
      )
    ))
  })

  observeEvent(input$btn_dev_confirm_del_edital, {
    req(rv$user, conn)
    if (!isTRUE(rv$is_developer)) return()
    id <- dev_deleting_edital_id()
    req(nzchar(id))
    delete_opportunity_by_id(conn, id)
    removeModal()
    refresh_data()
    log_user_access(conn, rv$user, action = "EXCLUIR_EDITAL", details = sprintf("Excluiu edital %s", id))
    session$sendCustomMessage("radar_toast", list(message = "Edital excluído da base"))
  })

  # Otimização de performance: suspende saídas pesadas em abas ocultas até serem ativadas pelo usuário
  try({
    outputOptions(output, "admin_sources_table", suspendWhenHidden = TRUE)
    outputOptions(output, "dev_summary_cards_ui", suspendWhenHidden = TRUE)
    outputOptions(output, "dev_panel_status_ui", suspendWhenHidden = TRUE)
    outputOptions(output, "dev_users_table_ui", suspendWhenHidden = TRUE)
    outputOptions(output, "dev_audit_logs_table", suspendWhenHidden = TRUE)
    outputOptions(output, "dev_editais_table", suspendWhenHidden = TRUE)
    outputOptions(output, "user_permissions_table", suspendWhenHidden = TRUE)
    outputOptions(output, "user_access_logs_table", suspendWhenHidden = TRUE)
    outputOptions(output, "logs_table", suspendWhenHidden = TRUE)
    outputOptions(output, "saved_searches_table", suspendWhenHidden = TRUE)
    outputOptions(output, "funders_table", suspendWhenHidden = TRUE)
    outputOptions(output, "v12_criteria_table", suspendWhenHidden = TRUE)
  }, silent = TRUE)
}

shiny::shinyApp(ui, server)
