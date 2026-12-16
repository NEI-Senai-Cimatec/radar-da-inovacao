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

build_sidebar <- function() {
  curr_year <- as.integer(format(Sys.Date(), "%Y"))
  max_year <- max(2027L, curr_year + 1L)
  year_vals <- as.character(seq(2020L, max_year))
  year_choices <- c("Todos" = "todos", stats::setNames(year_vals, year_vals))
  month_choices <- c(
    "Todos os meses" = "todos",
    "Janeiro" = "1", "Fevereiro" = "2", "Março" = "3", "Abril" = "4",
    "Maio" = "5", "Junho" = "6", "Julho" = "7", "Agosto" = "8",
    "Setembro" = "9", "Outubro" = "10", "Novembro" = "11", "Dezembro" = "12"
  )

  bslib::sidebar(
    title = tags$div(
      style = "display: flex; align-items: center; gap: 8px; font-weight: 700; color: #004691;",
      tags$i(class = "fa fa-filter"), "Filtros"
    ),
    open = "desktop",
    width = 320,
    selectizeInput(
      "filter_campus",
      label = tags$span(tags$i(class = "fa fa-map-marked-alt"), " Ecossistema SENAI CIMATEC"),
      choices = c(
        "🚀 Aeroespacial" = "Aeroespacial",
        "🌾 Sertão" = "Sertão",
        "🌊 Mar" = "Mar",
        "💻 Digital" = "Digital",
        "<img src='logos/logo.png' height='14px' style='vertical-align: middle; margin-right: 4px;'> Sede e Park" = "Sede e Park",
        "💡 Startups" = "Startups",
        "🎓 Universidade" = "Universidade"
      ),
      multiple = TRUE,
      options = list(
        placeholder = "Todo o ecossistema",
        render = I("{
          option: function(item, escape) {
            return '<div>' + item.label + '</div>';
          },
          item: function(item, escape) {
            return '<div>' + item.label + '</div>';
          }
        }")
      )
    ),
    selectizeInput(
      "filter_funder",
      label = tags$span(tags$i(class = "fa fa-university"), " Instituição financiadora"),
      choices = NULL,
      multiple = TRUE,
      options = list(placeholder = "Todas as instituições")
    ),
    selectizeInput(
      "filter_status",
      label = tags$span(tags$i(class = "fa fa-info-circle"), " Situação da oportunidade"),
      choices = c(
        "Abertos" = "aberto",
        "Em breve" = "em_breve",
        "Desconhecidos" = "desconhecido",
        "Encerrados" = "encerrado"
      ),
      multiple = TRUE,
      options = list(placeholder = "Todas as situações")
    ),
    selectizeInput(
      "filter_type",
      label = tags$span(tags$i(class = "fa fa-tags"), " Categoria da oportunidade"),
      choices = NULL,
      multiple = TRUE,
      options = list(placeholder = "Todas as categorias")
    ),
    tags$div(
      class = "sidebar-period-group",
      tags$label(
        class = "control-label",
        tags$span(tags$i(class = "fa fa-calendar-alt"), " Período (Data-limite)")
      ),
      tags$div(
        style = "display: grid; grid-template-columns: 1.65fr 1fr; gap: 0.45rem;",
        selectInput("filter_period_month", label = NULL, choices = month_choices, selected = "todos", selectize = FALSE),
        selectInput("filter_period_year", label = NULL, choices = year_choices, selected = "todos", selectize = FALSE)
      )
    ),
    tags$hr(style = "margin: 1rem 0; border-color: #cbd5e1;"),
    actionButton(
      "btn_clear_filters",
      "Limpar Filtros",
      class = "btn-outline-secondary w-100",
      icon = icon("redo")
    )
  )
}

ui <- bslib::page_sidebar(
  fillable = FALSE,
  window_title = "RADAR DA INOVAÇÃO — SENAI CIMATEC",
  title = tags$div(
    class = "app-header",
    tags$div(
      style = "display: flex; align-items: center; gap: 1.5rem;",
      tags$div(
        class = "logo-container",
        tags$img(src = "senai_cimatec.jpg", height = "36px", alt = "SENAI CIMATEC")
      ),
      tags$div(
        class = "app-title-main",
        h2("RADAR DA INOVAÇÃO"),
        p("Plataforma de Inteligência em Fomento à Ciência, Tecnologia, Inovação e Negócios do Ecossistema SENAI CIMATEC")
      )
    ),
    uiOutput("header_status")
  ),
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#004691", secondary = "#0f172a"),
  sidebar = build_sidebar(),
  tags$head(
    tags$meta(charset = "utf-8"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1.0"),
    tags$meta(`http-equiv` = "Cache-Control", content = "no-cache, no-store, must-revalidate"),
    tags$meta(`http-equiv` = "Pragma", content = "no-cache"),
    tags$meta(`http-equiv` = "Expires", content = "0"),
    tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.5.1/css/all.min.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = paste0("styles.css?v=", as.integer(Sys.time()))),
    tags$script(src = paste0("auth.js?v=", as.integer(Sys.time())))
  ),

  render_login_overlay(),

  bslib::card(
    class = "search-card",
    bslib::layout_columns(
      col_widths = c(8, 4),
      textInput(
        "search_query",
        label = tags$span(
          "Buscar oportunidades ",
          tags$span(
            style = "cursor: pointer; color: #004691; margin-left: 4px;",
            onclick = "Shiny.setInputValue('click_search_help', Math.random(), {priority: 'event'})",
            tags$i(class = "fa fa-question-circle")
          )
        ),
        value = "",
        placeholder = "Ex.: (aeroespacial OR satélite) OR (hidrogênio verde OR bolsa de pesquisa OR doutorado)"
      ),
      selectInput("region_filter", "Abrangência geográfica", choices = REGION_CHOICES, selected = "Todas")
    ),
    tags$div(
      class = "search-actions",
      actionButton("btn_search", "Buscar", class = "btn-primary", icon = icon("search")),
      actionButton("btn_clear_search", "Limpar busca", class = "btn-outline-secondary", icon = icon("eraser")),
      actionButton("btn_advanced", "Filtros avançados", class = "btn-outline-primary", icon = icon("sliders-h")),
      actionButton("btn_save_search", "Salvar busca", class = "btn-outline-secondary", icon = icon("bookmark"))
    )
  ),

  bslib::layout_column_wrap(
    width = 1 / 4,
    bslib::value_box(
      title = "Oportunidades mapeadas",
      value = textOutput("total_editais"),
      showcase = tags$i(class = "fa fa-folder-open", style = "font-size: 1.5rem; color: #004691; opacity: 0.75;"),
      class = "kpi-card-modern"
    ),
    bslib::value_box(
      title = "Fontes monitoradas",
      value = textOutput("total_fontes"),
      showcase = tags$i(class = "fa fa-building-columns", style = "font-size: 1.5rem; color: #004691; opacity: 0.75;"),
      class = "kpi-card-modern"
    ),
    bslib::value_box(
      title = "Prazos próximos (14 dias)",
      value = textOutput("total_urgentes"),
      showcase = tags$i(class = "fa fa-clock", style = "font-size: 1.5rem; color: #d97706; opacity: 0.85;"),
      class = "kpi-card-modern kpi-card-urgent"
    ),
    bslib::value_box(
      title = "Última atualização",
      value = textOutput("ultima_coleta"),
      showcase = tags$i(class = "fa fa-arrows-rotate", style = "font-size: 1.5rem; color: #004691; opacity: 0.75;"),
      class = "kpi-card-modern"
    )
  ),

  bslib::navset_card_tab(
    id = "main_tabs",
    bslib::nav_panel(
      title = tags$span(tags$i(class = "fa fa-compass"), " Visão Geral"),
      value = "visao_geral",
      bslib::card(
        class = "overview-banner",
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center; gap: 1rem; flex-wrap: wrap;",
          tags$div(
            h3(style = "margin: 0; font-weight: 800; color: #ffffff; font-size: 1.25rem;",
               "Visão Geral de Inteligência em Fomento"),
            p(style = "margin: 4px 0 0 0; opacity: 0.9; font-size: 0.9rem;",
              "Panorama consolidado de oportunidades abertas, distribuição pelos núcleos do Ecossistema SENAI CIMATEC e chamadas com prazo próximo.")
          ),
          actionButton("btn_goto_oportunidades", "Explorar todas as oportunidades", class = "btn btn-light btn-sm", icon = icon("arrow-right"))
        )
      ),
      bslib::layout_columns(
        col_widths = c(7, 5),
        bslib::card(
          tags$h6(style = "color: #004691; font-weight: 700; margin-bottom: 0.75rem;", "Distribuição pelo Ecossistema SENAI CIMATEC"),
          plotlyOutput("overview_campus_plot", height = 270)
        ),
        bslib::card(
          tags$h6(style = "color: #004691; font-weight: 700; margin-bottom: 0.75rem;", "Situação das Oportunidades Filtradas"),
          plotlyOutput("overview_status_plot", height = 270)
        )
      ),
      bslib::card(
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center; gap: 1rem; margin-bottom: 0.75rem; flex-wrap: wrap;",
          tags$h6(style = "margin: 0; color: #004691; font-weight: 700;",
                  tags$i(class = "fa fa-bolt text-warning me-1"),
                  "Destaques Prioritários (Prazos Próximos e Maior Aderência)"),
          actionButton("btn_overview_open_report", "Gerar Relatório de Aderência", class = "btn-sm btn-outline-primary", icon = icon("file-lines"))
        ),
        uiOutput("overview_highlights_ui")
      ),
      bslib::card(
        tags$h6(style = "color: #004691; font-weight: 700; margin-bottom: 0.75rem;",
                tags$i(class = "fa fa-newspaper me-1"), "Boletins & Relatórios Institucionais"),
        bslib::navset_card_pill(
          id = "reports_subtabs",
          bslib::nav_panel(
            "📰 Boletim Semanal (Segunda-feira)",
            bslib::card(
              tags$div(
                style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 15px;",
                tags$div(
                  h5(style = "margin: 0; color: #004691; font-weight: 700;", "Boletim Semanal de Oportunidades (Últimos 7 dias)"),
                  p(style = "margin: 2px 0 0 0; color: #64748b; font-size: 0.85rem;", "Editais e chamadas identificadas ou atualizadas desde a segunda-feira anterior.")
                ),
                tags$div(
                  style = "display: flex; gap: 8px;",
                  actionButton("btn_generate_weekly", "Atualizar Boletim", class = "btn-primary btn-sm", icon = icon("sync")),
                  downloadButton("btn_dl_weekly_html", "Baixar HTML", class = "btn-outline-success btn-sm"),
                  downloadButton("btn_dl_weekly_md", "Baixar Markdown", class = "btn-outline-secondary btn-sm")
                )
              ),
              uiOutput("weekly_bulletin_preview_ui")
            )
          ),
          bslib::nav_panel(
            "📊 Revisão Mensal (Dia 1º do Mês)",
            bslib::card(
              tags$div(
                style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 15px;",
                tags$div(
                  h5(style = "margin: 0; color: #004691; font-weight: 700;", "Revisão Mensal de Oportunidades"),
                  p(style = "margin: 2px 0 0 0; color: #64748b; font-size: 0.85rem;", "Balanço integral do mês-calendário anterior e destaques abertos no mês corrente.")
                ),
                tags$div(
                  style = "display: flex; gap: 8px;",
                  actionButton("btn_generate_monthly", "Atualizar Revisão Mensal", class = "btn-primary btn-sm", icon = icon("sync")),
                  downloadButton("btn_dl_monthly_html", "Baixar HTML", class = "btn-outline-success btn-sm"),
                  downloadButton("btn_dl_monthly_md", "Baixar Markdown", class = "btn-outline-secondary btn-sm")
                )
              ),
              uiOutput("monthly_review_preview_ui")
            )
          )
        )
      )
    ),
    bslib::nav_panel(
      title = tags$span(tags$i(class = "fa fa-list-check"), " Oportunidades"),
      value = "oportunidades",
      bslib::card(
        tags$div(
          class = "opportunities-toolbar",
          tags$div(
            style = "display: flex; align-items: center; gap: 10px;",
            tags$strong(style = "font-size: 0.8rem; color: #475569; text-transform: uppercase;", "Exportar:"),
            downloadButton("btn_export_xlsx", "XLSX", class = "btn-sm btn-outline-success", style = "font-size: 0.75rem;"),
            downloadButton("btn_export_csv", "CSV", class = "btn-sm btn-outline-primary", style = "font-size: 0.75rem;"),
            actionButton("btn_open_report_modal", "Gerar Relatório", class = "btn-sm btn-outline-info", icon = icon("file-lines"), style = "font-size: 0.75rem; font-weight: 600;")
          ),
          tags$div(
            class = "opportunities-legend",
            tags$span(class = "deadline-urgent-pill", tags$i(class = "fa fa-clock"), "Prazo próximo (≤ 14 dias)"),
            tags$span("· Aderência: Baixa (<30%) · Média (30–54%) · Alta (≥55%)")
          )
        ),
        shinycssloaders::withSpinner(DTOutput("results_table"), type = 6, color = "#004691")
      )
    ),
    bslib::nav_panel(
      title = tags$span(tags$i(class = "fa fa-anchor"), " CIMATEC Mar"),
      value = "nucleo_naval",
      bslib::card(
        style = "background: linear-gradient(135deg, #004691 0%, #0f172a 100%); color: white; padding: 20px; border-radius: 8px; margin-bottom: 15px;",
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center;",
          tags$div(
            h3(style = "margin: 0; font-weight: 700; color: #ffffff;", "⚓ CIMATEC Mar"),
            p(style = "margin: 5px 0 0 0; opacity: 0.9; font-size: 0.95rem;", "Monitoramento especializado de oportunidades de fomento para os 7 Eixos Estratégicos Marítimos.")
          ),
          tags$div(
            style = "text-align: right;",
            tags$span(class = "badge bg-success", style = "font-size: 0.9rem; padding: 6px 12px;", "Aderência Ativa")
          )
        )
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        selectInput("naval_theme_filter", "Eixo Temático Naval/Offshore",
                    choices = c("Todos os Eixos", "ROV / AUV / USV", "Engenharia Naval e Oceânica", "Energia Marítima & Offshore", "Portos & Logística Marítima", "Inteligência Artificial Marítima", "Defesa & Marinha do Brasil", "Infraestrutura de Ensaio"),
                    selected = "Todos os Eixos"),
        selectInput("naval_level_tab_filter", "Filtrar por Nível de Aderência",
                    choices = c("Média ou superior", "Muito alta", "Alta", "Média", "Baixa", "Todos os Níveis"),
                    selected = "Média ou superior")
      ),
      bslib::card(
        tags$h5(style = "color: #004691; font-weight: 700; margin-bottom: 15px;", "Oportunidades do Setor Marítimo"),
        shinycssloaders::withSpinner(DTOutput("naval_results_table"), type = 6, color = "#004691")
      )
    ),
    bslib::nav_panel(
      title = tags$span(tags$i(class = "fa fa-leaf"), " CIMATEC Sertão"),
      value = "cimatec_sertao",
      bslib::card(
        style = "background: linear-gradient(135deg, #15803d 0%, #064e3b 100%); color: white; padding: 20px; border-radius: 8px; margin-bottom: 15px;",
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center;",
          tags$div(
            h3(style = "margin: 0; font-weight: 700; color: #ffffff;", "🌾 CIMATEC Sertão"),
            p(style = "margin: 5px 0 0 0; opacity: 0.9; font-size: 0.95rem;", "Monitoramento especializado de oportunidades de fomento para Agro, Recursos Hídricos, Convivência com o Semiárido e Energias Renováveis.")
          ),
          tags$div(
            style = "text-align: right;",
            tags$span(class = "badge bg-success", style = "font-size: 0.9rem; padding: 6px 12px;", "Aderência Ativa")
          )
        )
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        selectInput("sertao_theme_filter", "Eixo Temático Sertão & Agrotech",
                    choices = c("Todos os Eixos", "Agricultura de Precisão & Agrotech", "Recursos Hídricos, Irrigação & Dessalinização", "Energias Renováveis no Semiárido", "Bioeconomia da Caatinga & Biotecnologia", "Pecuária Conectada & Sanidade Animal", "Convivência com o Semiárido & Clima", "Agroindústria & Cadeias Produtivas Regionais"),
                    selected = "Todos os Eixos"),
        selectInput("sertao_level_tab_filter", "Filtrar por Nível de Aderência",
                    choices = c("Média ou superior", "Muito alta", "Alta", "Média", "Baixa", "Todos os Níveis"),
                    selected = "Média ou superior")
      ),
      bslib::card(
        tags$h5(style = "color: #15803d; font-weight: 700; margin-bottom: 15px;", "Oportunidades do Núcleo Sertão & Agro"),
        shinycssloaders::withSpinner(DTOutput("sertao_results_table"), type = 6, color = "#15803d")
      )
    ),
    bslib::nav_panel(
      title = tags$span(tags$i(class = "fa fa-rocket"), " CIMATEC Aeroespacial"),
      value = "cimatec_aeroespacial",
      bslib::card(
        style = "background: linear-gradient(135deg, #0284c7 0%, #0f172a 100%); color: white; padding: 20px; border-radius: 8px; margin-bottom: 15px;",
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center;",
          tags$div(
            h3(style = "margin: 0; font-weight: 700; color: #ffffff;", "🚀 CIMATEC Aeroespacial"),
            p(style = "margin: 5px 0 0 0; opacity: 0.9; font-size: 0.95rem;", "Monitoramento especializado de oportunidades de fomento para VANTs/Drones, Tecnologias Espaciais, Satélites e Defesa Nacional.")
          ),
          tags$div(
            style = "text-align: right;",
            tags$span(class = "badge bg-success", style = "font-size: 0.9rem; padding: 6px 12px;", "Aderência Ativa")
          )
        )
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        selectInput("aero_theme_filter", "Eixo Temático Aeroespacial & Defesa",
                    choices = c("Todos os Eixos", "VANTs, Drones & Sistemas Não-Tripulados", "Satélites, Cargas Úteis & Aplicações Espaciais", "Propulsão Aeroespacial & Lançadores", "Aviônica, Sensores, Radares & Guerra Eletrônica", "eVTOL & Mobilidade Aérea Avançada", "Materiais Compostos & Estruturas Aeronáuticas", "Defesa Nacional & Forças Armadas"),
                    selected = "Todos os Eixos"),
        selectInput("aero_level_tab_filter", "Filtrar por Nível de Aderência",
                    choices = c("Média ou superior", "Muito alta", "Alta", "Média", "Baixa", "Todos os Níveis"),
                    selected = "Média ou superior")
      ),
      bslib::card(
        tags$h5(style = "color: #0284c7; font-weight: 700; margin-bottom: 15px;", "Oportunidades do Núcleo Aeroespacial & Defesa"),
        shinycssloaders::withSpinner(DTOutput("aero_results_table"), type = 6, color = "#0284c7")
      )
    ),
    bslib::nav_panel(
      title = tags$span(tags$i(class = "fa fa-laptop-code"), " CIMATEC Digital"),
      value = "cimatec_digital",
      bslib::card(
        style = "background: linear-gradient(135deg, #4f46e5 0%, #1e1b4b 100%); color: white; padding: 20px; border-radius: 8px; margin-bottom: 15px;",
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center;",
          tags$div(
            h3(style = "margin: 0; font-weight: 700; color: #ffffff;", "💻 CIMATEC Digital"),
            p(style = "margin: 5px 0 0 0; opacity: 0.9; font-size: 0.95rem;", "Monitoramento especializado de oportunidades de fomento para Inteligência Artificial, Cibersegurança, HPC, Quântica e Tecnologias Digitais.")
          ),
          tags$div(
            style = "text-align: right;",
            tags$span(class = "badge bg-success", style = "font-size: 0.9rem; padding: 6px 12px;", "Aderência Ativa")
          )
        )
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        selectInput("digital_theme_filter", "Eixo Temático Digital & IA",
                    choices = c("Todos os Eixos", "Inteligência Artificial & Machine Learning", "Cibersegurança & Defesa Cibernética", "Computação de Alto Desempenho (HPC)", "Tecnologias Quânticas & Sensores Quânticos", "Internet das Coisas (IoT) & Redes 5G/6G", "Gêmeos Digitais & Cidades Inteligentes", "Engenharia de Software Crítico & Dados"),
                    selected = "Todos os Eixos"),
        selectInput("digital_level_tab_filter", "Filtrar por Nível de Aderência",
                    choices = c("Média ou superior", "Muito alta", "Alta", "Média", "Baixa", "Todos os Níveis"),
                    selected = "Média ou superior")
      ),
      bslib::card(
        tags$h5(style = "color: #4f46e5; font-weight: 700; margin-bottom: 15px;", "Oportunidades do Núcleo Digital & IA"),
        shinycssloaders::withSpinner(DTOutput("digital_results_table"), type = 6, color = "#4f46e5")
      )
    ),
    bslib::nav_panel(
      title = tags$span(tags$i(class = "fa fa-industry"), " CIMATEC Park"),
      value = "cimatec_park",
      bslib::card(
        style = "background: linear-gradient(135deg, #d97706 0%, #451a03 100%); color: white; padding: 20px; border-radius: 8px; margin-bottom: 15px;",
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center;",
          tags$div(
            h3(style = "margin: 0; font-weight: 700; color: #ffffff;", "🏭 CIMATEC Park"),
            p(style = "margin: 5px 0 0 0; opacity: 0.9; font-size: 0.95rem;", "Monitoramento especializado de oportunidades de fomento para Manufatura Avançada, Materiais, Eletromobilidade, Química e Indústria 4.0.")
          ),
          tags$div(
            style = "text-align: right;",
            tags$span(class = "badge bg-success", style = "font-size: 0.9rem; padding: 6px 12px;", "Aderência Ativa")
          )
        )
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        selectInput("park_theme_filter", "Eixo Temático Manufatura & Park",
                    choices = c("Todos os Eixos", "Manufatura Avançada & Robótica Industrial", "Materiais Avançados & Nanotecnologia", "Eletromobilidade, Baterias & Automotivo", "Química Verde, Petroquímica & Biocombustíveis", "Saúde 4.0 & Dispositivos Médicos", "Mineração Sustentável & Metalurgia", "Eficiência Energética Industrial"),
                    selected = "Todos os Eixos"),
        selectInput("park_level_tab_filter", "Filtrar por Nível de Aderência",
                    choices = c("Média ou superior", "Muito alta", "Alta", "Média", "Baixa", "Todos os Níveis"),
                    selected = "Média ou superior")
      ),
      bslib::card(
        tags$h5(style = "color: #d97706; font-weight: 700; margin-bottom: 15px;", "Oportunidades do Núcleo Park & Manufatura"),
        shinycssloaders::withSpinner(DTOutput("park_results_table"), type = 6, color = "#d97706")
      )
    ),
    bslib::nav_panel(
      title = tags$span(tags$i(class = "fa fa-lightbulb"), " Startups"),
      value = "cimatec_startups",
      bslib::card(
        style = "background: linear-gradient(135deg, #7c3aed 0%, #3b0764 100%); color: white; padding: 20px; border-radius: 8px; margin-bottom: 15px;",
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center;",
          tags$div(
            h3(style = "margin: 0; font-weight: 700; color: #ffffff;", "💡 Startups"),
            p(style = "margin: 5px 0 0 0; opacity: 0.9; font-size: 0.95rem;", "Monitoramento especializado de oportunidades de fomento para Startups, Deep Techs, MPEs, Inovação Aberta e Venture Capital.")
          ),
          tags$div(
            style = "text-align: right;",
            tags$span(class = "badge bg-success", style = "font-size: 0.9rem; padding: 6px 12px;", "Aderência Ativa")
          )
        )
      ),
      bslib::layout_columns(
        col_widths = c(6, 6),
        selectInput("startups_theme_filter", "Eixo Temático Startups & Inovação Aberta",
                    choices = c("Todos os Eixos", "Startups de Base Tecnológica & Deep Techs", "Aceleração, Incubação & Escalonamento", "Inovação Aberta & Desafios Corporativos", "Venture Capital & Investimento Anjo", "MPEs Inovadoras & Spin-offs", "Prototipagem Ágil & Validação de Mercado (PoC/MVP)", "Internacionalização de Startups"),
                    selected = "Todos os Eixos"),
        selectInput("startups_level_tab_filter", "Filtrar por Nível de Aderência",
                    choices = c("Média ou superior", "Muito alta", "Alta", "Média", "Baixa", "Todos os Níveis"),
                    selected = "Média ou superior")
      ),
      bslib::card(
        tags$h5(style = "color: #7c3aed; font-weight: 700; margin-bottom: 15px;", "Oportunidades para Startups"),
        shinycssloaders::withSpinner(DTOutput("startups_results_table"), type = 6, color = "#7c3aed")
      )
    ),
    bslib::nav_panel(
      title = tags$span(tags$i(class = "fa fa-chart-pie"), " Financiadores"),
      value = "por_financiador",
      bslib::layout_columns(
        col_widths = c(7, 5),
        bslib::card(plotlyOutput("funders_plot", height = 360)),
        bslib::card(
          selectInput("selected_funder", "Instituição financiadora", choices = NULL),
          uiOutput("funder_profile")
        )
      ),
      DTOutput("funders_table")
    ),
    bslib::nav_panel(
      title = tags$span(tags$i(class = "fa fa-search"), " Buscas Salvas"),
      value = "buscas_salvas",
      tags$div(
        style = "min-height: 480px; padding: 0.75rem 0; clear: both;",
        tags$div(
          style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 1.25rem;",
          tags$h5(style = "margin: 0; color: #004691; font-weight: 700;", "Buscas Salvas do Ecossistema SENAI CIMATEC"),
          actionButton("btn_run_all_saved_searches", "Executar todas as buscas salvas", class = "btn-primary", icon = icon("play"))
        ),
        DTOutput("saved_searches_table")
      )
    ),
    bslib::nav_panel(
      title = tags$span(tags$i(class = "fa fa-sliders"), " Administração"),
      value = "administracao",
      bslib::navset_card_pill(
        id = "admin_subtabs",
        bslib::nav_panel(
          title = tags$span(tags$i(class = "fa fa-sync"), " Coleta & Fontes Monitoradas"),
          value = "admin_coleta_fontes",
          tags$div(
            style = "padding: 0.5rem 0;",
            bslib::card(
              tags$div(
                style = "display: flex; justify-content: space-between; align-items: center; gap: 1rem; flex-wrap: wrap;",
                tags$div(
                  h5(style = "margin: 0; color: #004691; font-weight: 700;", "Monitoramento e Coleta das Fontes Oficiais"),
                  p(style = "margin: 4px 0 0 0; color: #64748b; font-size: 0.85rem;", "Dispare coletas sob demanda, acompanhe o status das fontes monitoradas e consulte os endpoints cadastrados.")
                ),
                uiOutput("btn_collect_container")
              )
            ),
            bslib::layout_columns(
              col_widths = c(4, 4, 4),
              bslib::card(uiOutput("collection_status_ui")),
              bslib::card(uiOutput("source_counter_ui")),
              bslib::card(uiOutput("export_status_ui"))
            ),
            bslib::card(
              tags$h6(style = "color: #004691; font-weight: 700; margin-bottom: 0.75rem;", "Fontes Monitoradas na Plataforma"),
              DTOutput("admin_sources_table")
            )
          )
        ),
        bslib::nav_panel(
          title = tags$span(tags$i(class = "fa fa-shield-halved"), " Logs & Auditoria"),
          value = "admin_logs_auditoria",
          bslib::navset_card_pill(
            id = "logs_subtabs",
            bslib::nav_panel(
              "Coletores & Scraping",
              tags$div(
                style = "min-height: 420px; padding: 0.75rem 0; clear: both;",
                DTOutput("logs_table")
              )
            ),
            bslib::nav_panel(
              "Auditoria de Acessos",
              tags$div(
                style = "min-height: 420px; padding: 0.75rem 0; clear: both;",
                tags$p(style = "color: #64748b; font-size: 0.85rem; margin-bottom: 0.75rem;",
                       "Controle e rastreabilidade de acessos: histórico de quem visualiza a plataforma, realiza buscas, abre editais e exporta dados."),
                DTOutput("user_access_logs_table")
              )
            )
          )
        ),
        bslib::nav_panel(
          title = tags$span(tags$i(class = "fa fa-user-shield"), " Painel do Desenvolvedor"),
          value = "painel_desenvolvedor",
          bslib::card(
            style = "background: linear-gradient(135deg, #004691 0%, #0f172a 100%); color: white; padding: 20px; border-radius: 8px; margin-bottom: 15px;",
            tags$div(
              style = "display: flex; justify-content: space-between; align-items: center; gap: 1rem; flex-wrap: wrap;",
              tags$div(
                h3(style = "margin: 0; font-weight: 700; color: #ffffff;",
                   tags$i(class = "fa fa-user-shield", style = "margin-right: 8px;"), "Painel do Desenvolvedor"),
                p(style = "margin: 5px 0 0 0; opacity: 0.9; font-size: 0.95rem;",
                  "Área exclusiva do perfil Desenvolvedor para controlar os níveis de acesso dos demais usuários no Supabase e acompanhar alterações.")
              ),
              tags$div(
                style = "text-align: right;",
                tags$span(class = "badge bg-warning text-dark", style = "font-size: 0.85rem; padding: 6px 12px; font-weight: 700;",
                          tags$i(class = "fa fa-lock", style = "margin-right: 5px;"), "Exclusivo Desenvolvedor")
              )
            )
          ),
          bslib::navset_card_pill(
            id = "dev_subtabs",
            bslib::nav_panel(
              "Controle de Acessos",
              value = "dev_controle_acessos",
              tags$div(
                style = "padding: 0.5rem 0;",
                uiOutput("dev_summary_cards_ui"),
                tags$div(
                  class = "dev-toolbar",
                  tags$div(
                    class = "dev-toolbar-search",
                    textInput("dev_search_user", NULL, placeholder = "Buscar usuário por e-mail...")
                  ),
                  tags$div(
                    class = "dev-toolbar-filter",
                    selectInput(
                      "dev_filter_role",
                      NULL,
                      choices = c(
                        "Todos os níveis" = "todos",
                        "Desenvolvedor" = "desenvolvedor",
                        "Diretoria" = "diretoria",
                        "Superintendência" = "superintendencia",
                        "Leitor / Pesquisador" = "leitor"
                      ),
                      selected = "todos"
                    )
                  ),
                  actionButton("btn_dev_refresh_users", "Atualizar usuários", class = "btn-outline-primary", icon = icon("arrows-rotate"))
                ),
                uiOutput("dev_panel_status_ui"),
                tags$div(
                  id = "dev_users_table_container",
                  class = "dev-table-wrapper",
                  uiOutput("dev_users_table_ui")
                )
              )
            ),
            bslib::nav_panel(
              "Auditoria de Permissões",
              value = "dev_auditoria_permissoes",
              tags$div(
                style = "min-height: 360px; padding: 0.5rem 0;",
                tags$div(
                  style = "display: flex; justify-content: space-between; align-items: center; gap: 1rem; margin-bottom: 0.85rem; flex-wrap: wrap;",
                  tags$p(style = "color: #64748b; font-size: 0.85rem; margin: 0;",
                         "Registro imutável no Supabase das alterações de cargo realizadas pelo Painel do Desenvolvedor."),
                  actionButton("btn_dev_refresh_audit", "Atualizar auditoria", class = "btn-outline-primary btn-sm", icon = icon("arrows-rotate"))
                ),
                DTOutput("dev_audit_logs_table")
              )
            ),
            bslib::nav_panel(
              "Fallback Local (SQLite)",
              value = "dev_fallback_local",
              tags$div(
                style = "min-height: 360px; padding: 0.5rem 0;",
                bslib::layout_columns(
                  col_widths = c(4, 8),
                  bslib::card(
                    tags$h6(style = "color: #004691; font-weight: 700; margin-bottom: 0.5rem;",
                            tags$i(class = "fa fa-database"), " Atribuição Local / Emergência"),
                    tags$p(style = "font-size: 0.8rem; color: #64748b; margin-bottom: 0.75rem;",
                           "Fallback local em SQLite caso o Supabase não esteja conectado."),
                    textInput("perm_user_email", "E-mail institucional", placeholder = "exemplo@fieb.org.br"),
                    selectInput("perm_user_role", "Nível de acesso atribuído",
                                choices = c("Diretoria" = "diretoria", "Superintendência" = "superintendencia", "Desenvolvedor" = "desenvolvedor", "Leitor / Pesquisador" = "leitor"),
                                selected = "leitor"),
                    actionButton("btn_save_permission", "Salvar Permissão Local", class = "btn-sm btn-secondary w-100", icon = icon("check"))
                  ),
                  bslib::card(
                    tags$h6(style = "color: #004691; font-weight: 700; margin-bottom: 0.75rem;",
                            tags$i(class = "fa fa-list"), " Permissões Locais Configuradas"),
                    DTOutput("user_permissions_table")
                  )
                )
              )
            )
          )
        )
      )
    )
  ),
  
  tags$footer(
    class = "app-footer-centered",
    tags$div(
      class = "footer-top-centered",
      tags$p(
        tags$i(class = "fa-solid fa-person-chalkboard", style = "color: #004691;"), " SENAI CIMATEC – Educação, Ciência, Tecnologia, Inovação e Negócios para Indústria e a Sociedade"
      )
    ),
    tags$div(
      class = "footer-bottom-centered",
      tags$p(
        tags$i(class = "fa-solid fa-building", style = "color: #004691;"), " Superintendência de Planejamento e Novos Negócios"
      ),
      tags$p(
        "André Souza Oliveira"
      ),
      tags$p(
        tags$i(class = "fa-solid fa-magnifying-glass-chart", style = "color: #004691;"), " NEI - Núcleo de Economia Industrial"
      ),
      tags$p(
        "Responsável técnico: Mabel Diz Marques Mota"
      ),
      tags$p(
        "Curador: Mabel Diz Marques Mota, Raphael de Oliveira Silva, Yuri Conrado Dantas, Felipe Dourado Figueiroa"
      ),
      tags$p(
        sprintf("© %s Núcleo de Economia Industrial – SENAI CIMATEC. Transformando conhecimento econômico em vantagem competitiva.", format(Sys.Date(), "%Y"))
      ),
      tags$p(
        tags$i(class = "fa fa-map-marker-alt", style = "color: #004691;"), "Salvador, Bahia"
      )
    )
  )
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
    current_query = "",
    advanced_filters = list(),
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
      # Campus derivado dos níveis de aderência dos núcleos (fonte única de verdade):
      # recalcula a cada carga, então campus gravado por versões antigas das regras não
      # contradiz mais as abas. Campus = núcleos com aderência "Média" ou superior.
      opps_df <- tryCatch(ensure_nucleus_levels(opps_df), error = function(e) opps_df)
      opps_df$campus <- tryCatch(derive_campus_from_levels(opps_df), error = function(e) opps_df$campus %||% NA_character_)
    }
    # Tipologia padronizada (Bolsas, Fomento à pesquisa, Fomento a eventos, ...)
    opps_df <- tryCatch(normalize_tipo_oportunidade_df(opps_df), error = function(e) opps_df)
    # Garantir que os resumos da Alexander von Humboldt Foundation estejam traduzidos em pt-BR
    opps_df <- tryCatch(normalize_humboldt_records_pt(opps_df), error = function(e) opps_df)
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
    invisible(TRUE)
  }

  refresh_data()

  # Observador de controle de abas (RBAC):
  # Abas 'Buscas Salvas' e 'Administração' são exclusivas de Diretoria, Superintendência e Desenvolvedores.
  # Sub-aba 'Painel do Desenvolvedor' dentro de 'Administração' é exclusiva do perfil 'desenvolvedor'.
  observe({
    tryCatch({
      if (!isTRUE(rv$is_dev_diretoria)) {
        bslib::nav_hide(id = "main_tabs", target = "buscas_salvas")
        bslib::nav_hide(id = "main_tabs", target = "administracao")
      } else {
        bslib::nav_show(id = "main_tabs", target = "buscas_salvas")
        bslib::nav_show(id = "main_tabs", target = "administracao")
      }

      if (!isTRUE(rv$is_developer)) {
        bslib::nav_hide(id = "admin_subtabs", target = "painel_desenvolvedor")
      } else {
        bslib::nav_show(id = "admin_subtabs", target = "painel_desenvolvedor")
      }
    }, error = function(e) message("[UI] erro nav_hide/show: ", conditionMessage(e)))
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
      bslib::nav_select(id = "main_tabs", selected = "visao_geral", session = session)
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
        bslib::nav_select(id = "main_tabs", selected = "visao_geral", session = session)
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
      bslib::nav_select(id = "main_tabs", selected = "visao_geral", session = session)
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
          duration = NULL,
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
  })

  # Limpar busca: apaga o texto digitado, os filtros da busca avançada e a região,
  # e volta a lista completa (não grava no histórico de buscas).
  observeEvent(input$btn_clear_search, {
    req(rv$user)
    updateTextInput(session, "search_query", value = "")
    updateSelectInput(session, "region_filter", selected = "Todas")
    rv$advanced_filters <- list()
    execute_search("", save_history = FALSE)
  })

  observeEvent(input$btn_advanced, {
    opps <- rv$opportunities
    showModal(modalDialog(
      title = "Filtros avançados",
      easyClose = TRUE,
      size = "l",
      bslib::layout_columns(
        col_widths = c(6, 6),
        textInput("adv_required_terms", "Termos obrigatórios", value = rv$advanced_filters$required_terms %||% ""),
        textInput("adv_optional_terms", "Termos opcionais", value = rv$advanced_filters$optional_terms %||% ""),
        textInput("adv_exclude_terms", "Termos a excluir", value = rv$advanced_filters$exclude_terms %||% ""),
        textInput("adv_exact_phrase", "Frase exata", value = rv$advanced_filters$exact_phrase %||% ""),
        selectizeInput("adv_country", "País/região", choices = sort(unique(opps$pais_origem)), multiple = TRUE, selected = rv$advanced_filters$pais %||% character(0)),
        selectizeInput("adv_type", "Categoria da oportunidade", choices = intersect(TIPOS_OPORTUNIDADE, unique(opps$tipo_oportunidade)), multiple = TRUE, selected = rv$advanced_filters$tipo %||% character(0)),
        selectizeInput("adv_funder", "Instituição financiadora", choices = sort(unique(opps$entidade)), multiple = TRUE, selected = rv$advanced_filters$financiador %||% character(0)),
        textInput("adv_eligibility", "Elegibilidade institucional", value = rv$advanced_filters$elegibilidade %||% ""),
        textInput("adv_maturity", "Nível de maturidade da pesquisa", value = rv$advanced_filters$maturidade %||% ""),
        dateRangeInput("adv_deadline", "Prazo de submissão", start = Sys.Date() - 365, end = Sys.Date() + 365)
      ),
      footer = tagList(modalButton("Cancelar"), actionButton("btn_apply_advanced", "Aplicar", class = "btn-primary"))
    ))
  })

  observeEvent(input$btn_apply_advanced, {
    query_built <- build_advanced_query(
      required_terms = input$adv_required_terms,
      optional_terms = input$adv_optional_terms,
      exclude_terms = input$adv_exclude_terms,
      exact_phrase = input$adv_exact_phrase
    )

    rv$advanced_filters <- list(
      required_terms = input$adv_required_terms,
      optional_terms = input$adv_optional_terms,
      exclude_terms = input$adv_exclude_terms,
      exact_phrase = input$adv_exact_phrase,
      pais = input$adv_country,
      tipo = input$adv_type,
      financiador = input$adv_funder,
      elegibilidade = input$adv_eligibility,
      maturidade = input$adv_maturity,
      deadline_range = input$adv_deadline
    )

    updateTextInput(session, "search_query", value = query_built)
    removeModal()
    execute_search(query_built)
  })

  observeEvent(input$btn_save_search, {
    current_campus <- if (length(input$filter_campus) > 0) input$filter_campus[[1]] else "Sede e Park"
    showModal(modalDialog(
      title = "Salvar busca atual",
      textInput("save_search_name", "Nome da busca", value = paste0("Busca ", format(Sys.time(), "%d/%m %H:%M"))),
      selectInput("save_search_campus", "Unidade do Ecossistema associada", choices = c("Aeroespacial", "Sertão", "Mar", "Digital", "Sede e Park", "Startups", "Universidade"), selected = current_campus),
      checkboxInput("save_search_alert", "Preparar alerta semanal", value = TRUE),
      footer = tagList(modalButton("Cancelar"), actionButton("confirm_save_search", "Salvar", class = "btn-primary"))
    ))
  })

  observeEvent(input$confirm_save_search, {
    req(conn)
    payload <- jsonlite::toJSON(rv$advanced_filters, auto_unbox = TRUE, null = "null")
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
    showNotification("Busca salva com sucesso.", type = "message")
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

  # Deriva status operacional uma única vez quando a base é carregada/atualizada
  opportunities_prepared <- reactive({
    req(rv$user)
    df <- rv$opportunities
    if (nrow(df) == 0) return(df)
    df$derived_status <- derive_status_df(df)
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
    df <- tryCatch(apply_structured_filters(df, rv$advanced_filters), error = function(e) {
      message("[UI] erro apply_structured_filters: ", conditionMessage(e)); df
    })
    tryCatch(compute_adherence_score(df, conn, query, signature = interest_sig()), error = function(e) {
      message("[UI] erro compute_adherence_score: ", conditionMessage(e))
      if (!"score_aderencia" %in% names(df)) df$score_aderencia <- 0
      df
    })
  })

  # Resultados com TODOS os filtros do sidebar, exceto o filtro de Campi.
  # Usado pelas abas temáticas (Mar, Sertão, Aeroespacial, Digital, Park, Startups)
  # para que "Status do Edital", "Financiador", "Tipo" e "Região" também valham nelas.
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

  apply_sidebar_filters <- function(df, include_campus = TRUE) {
    
    # Status derivado em renderização (BUG-01): calcula apenas se ainda não derivado em opportunities_prepared()
    if (!"derived_status" %in% names(df) || length(df$derived_status) != nrow(df)) {
      df$derived_status <- derive_status_df(df)
    }

    # Filtro regional: Brasileiras / Europeias / Demais regiões / Todas
    df <- df[region_matches(df$pais_origem, input$region_filter), , drop = FALSE]

    # Filtros Rápidos do Sidebar
    if (isTRUE(include_campus) && length(input$filter_campus) > 0 && !"Todos" %in% input$filter_campus) {
      sel_campi <- input$filter_campus
      mask <- campus_match_mask(df, sel_campi)
      # Campi sem lista oficial de palavras-chave (Sede e Park, Startups): mantém a busca textual pelo nome
      sem_query <- setdiff(sel_campi, names(CAMPUS_SEARCH_QUERIES))
      if (length(sem_query)) {
        comb_text <- paste(df$campus %||% "", df$titulo %||% "", df$descricao_resumida %||% "", df$area_tematica %||% "", df$palavras_chave %||% "")
        for (sc in sem_query) mask <- mask | grepl(sc, comb_text, ignore.case = TRUE)
      }
      df <- df[mask, , drop = FALSE]
    }
    if (length(input$filter_funder) > 0) {
      df <- df |> dplyr::filter(entidade %in% input$filter_funder)
    }
    if (length(input$filter_status) > 0) {
      sel_status <- tolower(gsub(" ", "_", input$filter_status))
      target_statuses <- character()
      if ("aberto" %in% sel_status) target_statuses <- c(target_statuses, "aberto", "encerrando")
      if ("desconhecido" %in% sel_status) target_statuses <- c(target_statuses, "desconhecido")
      if ("encerrado" %in% sel_status) target_statuses <- c(target_statuses, "encerrado")
      if ("em_breve" %in% sel_status) target_statuses <- c(target_statuses, "em_breve")
      target_statuses <- unique(c(target_statuses, sel_status))
      df <- df |> dplyr::filter(derived_status %in% target_statuses)
    }
    if (length(input$filter_type) > 0) {
      df <- df |> dplyr::filter(tipo_oportunidade %in% input$filter_type)
    }

    # Filtro de Período (Mês / Ano a partir de 2020 sobre Data-limite)
    sel_month <- as.character(input$filter_period_month %||% "todos")
    sel_year <- as.character(input$filter_period_year %||% "todos")
    if ((nzchar(sel_month) && !identical(sel_month, "todos")) ||
        (nzchar(sel_year) && !identical(sel_year, "todos"))) {
      dl_dates <- parse_date_safe(df$data_limite)
      keep_period <- !is.na(dl_dates)
      if (!identical(sel_year, "todos")) {
        keep_period <- keep_period & (format(dl_dates, "%Y") == sel_year)
      }
      if (!identical(sel_month, "todos")) {
        dl_m <- suppressWarnings(as.character(as.integer(format(dl_dates, "%m"))))
        keep_period <- keep_period & !is.na(dl_m) & (dl_m == sel_month)
      }
      df <- df[keep_period, , drop = FALSE]
    }

    has_query <- nzchar(trimws(rv$current_query %||% ""))
    if (has_query) {
      dplyr::arrange(df, status_sort_rank(derived_status), dplyr::desc(score_aderencia), date_sort_key_ymd(data_limite))
    } else {
      dplyr::arrange(df, status_sort_rank(derived_status), date_sort_key_ymd(data_limite), dplyr::desc(score_aderencia))
    }
  }

  # Atualizador dinâmico de escolhas dos filtros no sidebar (blindado contra loops de reatividade)
  observeEvent(rv$opportunities, {
    opps <- rv$opportunities
    req(nrow(opps) > 0)
    
    # Ecossistema SENAI CIMATEC
    campus_choices <- c(
      "🚀 Aeroespacial" = "Aeroespacial",
      "🌾 Sertão" = "Sertão",
      "🌊 Mar" = "Mar",
      "💻 Digital" = "Digital",
      "<img src='logos/logo.png' height='14px' style='vertical-align: middle; margin-right: 4px;'> Sede e Park" = "Sede e Park",
      "💡 Startups" = "Startups",
      "🎓 Universidade" = "Universidade"
    )
    updateSelectizeInput(session, "filter_campus", choices = campus_choices, selected = isolate(input$filter_campus))

    # Instituição financiadora
    funder_choices <- sort(unique(opps$entidade))
    updateSelectizeInput(session, "filter_funder", choices = funder_choices, selected = isolate(input$filter_funder))
    
    # Situação da oportunidade
    status_display <- c(
      "Abertos" = "aberto",
      "Em breve" = "em_breve",
      "Desconhecidos" = "desconhecido",
      "Encerrados" = "encerrado"
    )
    updateSelectizeInput(session, "filter_status", choices = status_display, selected = isolate(input$filter_status))
    
    # Categoria da oportunidade
    present_types <- unique(opps$tipo_oportunidade[!is.na(opps$tipo_oportunidade) & opps$tipo_oportunidade != ""])
    type_choices <- c(intersect(TIPOS_OPORTUNIDADE, present_types), sort(setdiff(present_types, TIPOS_OPORTUNIDADE)))
    updateSelectizeInput(session, "filter_type", choices = type_choices, selected = isolate(input$filter_type))
  }, ignoreNULL = TRUE)

  # Evento para limpar todos os filtros rápidos do sidebar
  observeEvent(input$btn_clear_filters, {
    updateSelectizeInput(session, "filter_campus", selected = character(0))
    updateSelectizeInput(session, "filter_status", selected = character(0))
    updateSelectizeInput(session, "filter_funder", selected = character(0))
    updateSelectizeInput(session, "filter_type", selected = character(0))
    updateSelectInput(session, "filter_period_month", selected = "todos")
    updateSelectInput(session, "filter_period_year", selected = "todos")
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
    bslib::nav_select(id = "main_tabs", selected = "oportunidades", session = session)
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


  # Renderizador de status persistente no header da aplicação (inclui autenticação e perfil)
  output$header_status <- renderUI({
    req(rv$user)
    render_header_user_bar(
      user = rv$user,
      is_dev = rv$is_dev_diretoria,
      drive_status = rv$drive_status,
      scraping_status = progress_rv$status
    )
  })
  outputOptions(output, "header_status", suspendWhenHidden = FALSE)

  # Botão Atualizar Base (exclusivo para desenvolvedores / diretoria)
  output$btn_collect_container <- renderUI({
    if (isTRUE(rv$is_dev_diretoria)) {
      actionButton("btn_collect_official", "Atualizar base", class = "btn-success", icon = icon("sync"))
    } else {
      NULL
    }
  })

  # Clique no status do header abre o modal se houver coleta rodando
  observeEvent(input$click_header_status, {
    if (progress_rv$status == "running" || progress_rv$status == "done" || progress_rv$status == "error") {
      show_progress_modal()
    } else {
      showNotification("A base está atualizada e conectada ao banco de dados.", type = "message")
    }
  })

  # Exibe modal informativo de sintaxe de busca
  observeEvent(input$click_search_help, {
    showModal(modalDialog(
      title = span(style = "font-weight: bold; color: #004691; display: flex; align-items: center; gap: 6px;", 
                   tags$i(class = "fa fa-lightbulb text-warning"), "Guia de Busca Booleana"),
      easyClose = TRUE,
      p("A barra de busca suporta termos e expressões complexas utilizando operadores booleanos:"),
      tags$ul(
        tags$li(tags$strong("AND:"), " Ambos os termos devem estar presentes. Ex: ", tags$code("saúde AND tecnologia")),
        tags$li(tags$strong("OR:"), " Pelo menos um dos termos deve estar presente. Ex: ", tags$code("computação OR eletrônica")),
        tags$li(tags$strong("NOT:"), " Exclui termos indesejados. Ex: ", tags$code("inovação NOT veterinária")),
        tags$li(tags$strong("Aspas (\" \"):"), " Busca exata. Ex: ", tags$code("\"inteligência artificial\"")),
        tags$li(tags$strong("Parênteses (( )):"), " Organiza a prioridade. Ex: ", tags$code("(sensores OR robótica) AND saúde"))
      ),
      p(style = "color: #64748b; font-size: 0.85rem; margin-top: 10px;", "Aviso: Operadores lógicos (AND, OR, NOT) devem ser escritos em maiúsculo."),
      footer = modalButton("Entendi")
    ))
  })

  output$total_editais <- renderText({
    if (is.null(rv$user)) return("—")
    as.character(nrow(filtered_results()))
  })
  output$total_fontes <- renderText({
    if (is.null(rv$user)) return("—")
    df <- filtered_results()
    if (nrow(df) == 0 || !"entidade" %in% names(df)) "0" else as.character(dplyr::n_distinct(df$entidade))
  })
  output$total_urgentes <- renderText({
    if (is.null(rv$user)) return("—")
    df <- filtered_results()
    if (nrow(df) == 0 || !"data_limite" %in% names(df)) "0" else as.character(count_urgent_status(df$data_limite, df$data_abertura, df$texto_bruto))
  })
  output$ultima_coleta <- renderText({
    if (is.null(rv$user)) return("—")
    dates_logs <- if (nrow(rv$logs) > 0 && "data_execucao" %in% names(rv$logs)) parse_datetime_safe(rv$logs$data_execucao) else as.POSIXct(character())
    dates_opps <- if (nrow(rv$opportunities) > 0 && "data_hora_coleta" %in% names(rv$opportunities)) parse_datetime_safe(rv$opportunities$data_hora_coleta) else as.POSIXct(character())
    all_dates <- c(dates_logs, dates_opps)
    all_dates <- all_dates[!is.na(all_dates)]
    if (length(all_dates) == 0) return("-")
    latest <- max(all_dates, na.rm = TRUE)
    if (!is.finite(as.numeric(latest))) return("-")
    format(latest, "%d/%m/%Y %H:%M")
  })

  output$collection_status_ui <- renderUI({
    req(rv$user)
    summary <- rv$last_collect_summary
    msg <- summary$msg %||% "Base pronta."
    inserted <- summary$inserted_now %||% NULL
    total <- summary$n_records %||% NULL
    detail <- if (!is.null(inserted) && !is.null(total)) {
      sprintf("%s — %s novos nesta rodada | %s totais na base", msg, inserted, total)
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

  # ─── SERVIDOR: Aba Visão Geral ─────────────────────────────────────────────
  output$overview_campus_plot <- renderPlotly({
    req(rv$user)
    df <- sidebar_filtered_results()
    units <- c("Aeroespacial", "Sertão", "Mar", "Digital", "Sede e Park", "Startups", "Universidade")
    search_txt_pre <- if (nrow(df) > 0L) build_search_text(df, text_cols = c("titulo", "subtitulo", "descricao_resumida", "palavras_chave", "area_tematica")) else character()
    counts <- vapply(units, function(u) {
      if (nrow(df) == 0L) return(0L)
      sum(campus_match_mask(df, u, search_txt = search_txt_pre), na.rm = TRUE)
    }, integer(1))
    plot_df <- tibble::tibble(
      Unidade = factor(units, levels = rev(units)),
      Oportunidades = counts
    )
    p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = Unidade, y = Oportunidades)) +
      ggplot2::geom_col(fill = "#004691", width = 0.65) +
      ggplot2::coord_flip() +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::labs(x = NULL, y = "Oportunidades")
    plotly::ggplotly(p) |> plotly::layout(margin = list(l = 10, r = 15, t = 10, b = 30))
  })

  output$overview_status_plot <- renderPlotly({
    req(rv$user)
    df <- filtered_results()
    if (nrow(df) == 0L) {
      plot_df <- tibble::tibble(Situacao = "Sem registros", N = 0L)
    } else {
      plot_df <- df |>
        dplyr::mutate(Situacao = status_display_label(derived_status)) |>
        dplyr::count(Situacao, sort = TRUE, name = "N")
    }
    p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = reorder(Situacao, N), y = N)) +
      ggplot2::geom_col(fill = "#2563eb", width = 0.6) +
      ggplot2::coord_flip() +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::labs(x = NULL, y = "Quantidade")
    plotly::ggplotly(p) |> plotly::layout(margin = list(l = 10, r = 15, t = 10, b = 30))
  })

  output$overview_highlights_ui <- renderUI({
    req(rv$user)
    df <- filtered_results()
    if (nrow(df) == 0L) {
      return(tags$p(style = "color: #64748b; margin: 0;", "Nenhuma oportunidade encontrada para os filtros atuais."))
    }
    open_df <- df |> dplyr::filter(derived_status %in% c("aberto", "encerrando"))
    if (nrow(open_df) == 0L) open_df <- df
    open_df <- open_df |>
      dplyr::arrange(
        dplyr::desc(derived_status == "encerrando"),
        dplyr::desc(score_aderencia),
        date_sort_key_ymd(data_limite)
      ) |>
      dplyr::slice_head(n = 6L)

    items_ui <- lapply(seq_len(nrow(open_df)), function(i) {
      r <- open_df[i, ]
      is_urg <- identical(r$derived_status[[1L]], "encerrando")
      sc <- round(pmax(pmin(suppressWarnings(as.numeric(r$score_aderencia[[1L]] %||% 0)), 100), 0))
      band <- adherence_band_info(sc)
      dl_txt <- format_date_br(r$data_limite[[1L]])
      tags$div(
        class = paste("overview-highlight-item", if (is_urg) "is-urgent" else ""),
        tags$div(
          style = "min-width: 0; flex: 1;",
          tags$div(style = "font-weight: 700; color: #0f172a; font-size: 0.92rem;", stringr::str_trunc(r$titulo[[1L]], 110)),
          tags$div(
            style = "font-size: 0.8rem; color: #475569; margin-top: 3px; display: flex; flex-wrap: wrap; gap: 10px; align-items: center;",
            tags$span(tags$strong("Instituição: "), r$entidade[[1L]]),
            tags$span(tags$strong("Data-limite: "), dl_txt),
            tags$span(class = paste("status-badge adherence-level-pill", band$badge_cls[[1L]]),
                      sprintf("Aderência %s%% (%s)", sc, band$level[[1L]])),
            if (is_urg) tags$span(class = "deadline-urgent-pill", tags$i(class = "fa fa-clock"), "Prazo próximo")
          )
        ),
        tags$div(
          style = "flex-shrink: 0;",
          HTML(make_actions_html(r$id_registro[[1L]]))
        )
      )
    })
    tags$div(class = "overview-highlight-list", items_ui)
  })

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
    adh_col <- "Aderência ao CIMATEC <i class='fa fa-info-circle text-info' title='0% a 100%: combinação temática e institucional com o Ecossistema SENAI CIMATEC. Faixas: Baixa (<30%), Média (30%–54%), Alta (>=55%).'></i>"
    if (nrow(df) == 0) {
      shown <- tibble::tibble(
        ID = character(),
        Oportunidade = character(),
        `Instituição financiadora` = factor(),
        Aderência = character(),
        `Data-limite` = character(),
        Situação = factor(),
        `Consultar oportunidade` = character()
      )
      names(shown)[4] <- adh_col
    } else {
      shown <- df |>
        dplyr::mutate(
          Aderência_html = vapply(score_aderencia, score_bar_html, character(1)),
          `Data-limite` = format_deadline_cell_html(data_limite, derived_status),
          Situação = factor(
            status_display_label(derived_status),
            levels = c("Aberto", "Encerrando", "Em breve", "Desconhecido", "Encerrado", "Em julgamento", "Suspenso", "Cancelado")
          ),
          `Instituição financiadora` = as.factor(entidade),
          Oportunidade = stringr::str_trunc(titulo, 90),
          `Consultar oportunidade` = vapply(id_registro, make_actions_html, character(1))
        ) |>
        dplyr::transmute(
          ID = id_registro,
          Oportunidade,
          `Instituição financiadora`,
          Aderência = Aderência_html,
          `Data-limite`,
          Situação,
          `Consultar oportunidade`
        )
      names(shown)[4] <- adh_col
    }
    # Larguras fixas: a tabela mantém a mesma aparência com qualquer filtro
    DT::datatable(
      shown,
      escape = FALSE,
      rownames = FALSE,
      filter = "none",
      class = "display compact results-table-fixed",
      width = "100%",
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        autoWidth = FALSE,
        searching = FALSE,
        language = list(emptyTable = "Nenhuma oportunidade encontrada."),
        columnDefs = list(
          list(targets = 0, visible = FALSE),
          list(targets = 1, width = "38%"),
          list(targets = 2, width = "15%"),
          list(targets = 3, width = "15%"),
          list(targets = 4, width = "11%", className = "dt-nowrap"),
          list(targets = 5, width = "11%", className = "dt-actions"),
          list(targets = 6, width = "10%", className = "dt-actions"),
          dt_adherence_column_def(3),
          dt_prazo_column_def(4),
          dt_status_column_def(5),
          list(targets = c(0, 6), searchable = FALSE, orderable = FALSE)
        )
      )
    )
  }, server = FALSE)

  # Export handlers for results table
  output$btn_export_xlsx <- downloadHandler(
    filename = function() {
      generate_export_filename("relatorio_nei", "xlsx")
    },
    content = function(file) {
      req(rv$user)
      log_user_access(conn, rv$user, action = "EXPORTAR", details = "Exportação de dados em XLSX")
      data <- filtered_results()
      export_data <- prepare_export_data(data)
      writexl::write_xlsx(export_data, file)
    }
  )

  output$btn_export_csv <- downloadHandler(
    filename = function() {
      generate_export_filename("relatorio_nei", "csv")
    },
    content = function(file) {
      req(rv$user)
      log_user_access(conn, rv$user, action = "EXPORTAR", details = "Exportação de dados em CSV")
      data <- filtered_results()
      export_data <- prepare_export_data(data)
      write.csv(export_data, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )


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

  observeEvent(input$row_view, {
    req(input$row_view$id)
    rv$selected_tracked_id <- input$row_view$id
    show_opportunity_modal(input$row_view$id)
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
    showNotification(sprintf("Enriquecimento atualizado (status: %s). Reabra o modal para ver o banner.", updated$enrichment_status[[1]] %||% "?"), type = "message")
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
        show_opportunity_modal(id_dec)
      } else {
        showNotification("Oportunidade do deep-link não encontrada na base.", type = "warning", duration = 6)
      }
    }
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

  # ─── SERVIDOR: Aba Boletins & Relatórios ──────────────────────────────────
  weekly_bulletin_data <- reactiveVal(NULL)
  monthly_review_data <- reactiveVal(NULL)

  observeEvent(input$btn_generate_weekly, {
    withProgress(message = "Gerando Boletim Semanal...", value = 0.5, {
      res <- tryCatch(generate_weekly_bulletin(conn), error = function(e) {
        showNotification(paste("Erro ao gerar boletim:", e$message), type = "error", duration = 10)
        NULL
      })
      if (!is.null(res)) {
        weekly_bulletin_data(res)
        showNotification("Boletim Semanal atualizado com sucesso!", type = "message")
      }
    })
  })

  observeEvent(input$btn_generate_monthly, {
    withProgress(message = "Gerando Revisão Mensal...", value = 0.5, {
      res <- tryCatch(generate_monthly_review(conn), error = function(e) {
        showNotification(paste("Erro ao gerar revisão mensal:", e$message), type = "error", duration = 10)
        NULL
      })
      if (!is.null(res)) {
        monthly_review_data(res)
        showNotification("Revisão Mensal atualizada com sucesso!", type = "message")
      }
    })
  })

  output$weekly_bulletin_preview_ui <- renderUI({
    res <- weekly_bulletin_data()
    if (is.null(res)) return(tags$p("Clique em 'Atualizar Boletim' para visualizar."))
    HTML(res$html)
  })

  output$monthly_review_preview_ui <- renderUI({
    res <- monthly_review_data()
    if (is.null(res)) return(tags$p("Clique em 'Atualizar Revisão Mensal' para visualizar."))
    HTML(res$html)
  })

  output$btn_dl_weekly_html <- downloadHandler(
    filename = function() sprintf("boletim_semanal_%s.html", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      res <- weekly_bulletin_data()
      writeLines(res$html %||% "<p>Sem dados.</p>", file, useBytes = TRUE)
    }
  )

  output$btn_dl_weekly_md <- downloadHandler(
    filename = function() sprintf("boletim_semanal_%s.md", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      res <- weekly_bulletin_data()
      writeLines(res$markdown %||% "Sem dados.", file, useBytes = TRUE)
    }
  )

  output$btn_dl_monthly_html <- downloadHandler(
    filename = function() sprintf("revisao_mensal_%s.html", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      res <- monthly_review_data()
      writeLines(res$html %||% "<p>Sem dados.</p>", file, useBytes = TRUE)
    }
  )

  output$btn_dl_monthly_md <- downloadHandler(
    filename = function() sprintf("revisao_mensal_%s.md", format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      res <- monthly_review_data()
      writeLines(res$markdown %||% "Sem dados.", file, useBytes = TRUE)
    }
  )

  output$funders_plot <- renderPlotly({
    req(rv$user)
    df <- filtered_results() |>
      dplyr::count(entidade, sort = TRUE) |>
      dplyr::slice_head(n = 15)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = reorder(entidade, n), y = n)) +
      ggplot2::geom_col() +
      ggplot2::coord_flip() +
      ggplot2::labs(x = NULL, y = "Editais", title = "Top financiadores")
    plotly::ggplotly(p)
  })

  output$funders_table <- renderDT({
    req(rv$user)
    df <- filtered_results() |>
      dplyr::count(entidade, pais_origem, tipo_oportunidade, sort = TRUE, name = "n_editais")
    DT::datatable(df, options = list(pageLength = 10, scrollX = TRUE, language = list(emptyTable = "Nenhum dado disponível.")))
  }, server = FALSE)

  output$funder_profile <- renderUI({
    req(input$selected_funder)
    info <- rv$sources |> dplyr::filter(sigla == input$selected_funder | nome_fonte == input$selected_funder | id_fonte == input$selected_funder)
    if (nrow(info) == 0) {
      stats <- filtered_results() |> dplyr::filter(entidade == input$selected_funder)
      if (nrow(stats) == 0) return(tags$p("Sem informações adicionais."))
      return(tags$div(h5(input$selected_funder), p(sprintf("%s oportunidade(s) na base filtrada.", nrow(stats)))))
    }
    tags$div(
      h5(info$nome_fonte[[1]]),
      p(sprintf("País: %s", info$pais[[1]])),
      p(sprintf("Categoria: %s", info$categoria[[1]])),
      p(sprintf("Método de coleta: %s", info$metodo_coleta[[1]])),
      HTML(link_html(info$url_oportunidades[[1]], "Página oficial"))
    )
  })

  output$themes_plot <- renderPlotly({
    req(rv$user)
    df <- simple_keyword_frequency(filtered_results(), top_n = 20)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = reorder(term, n), y = n)) +
      ggplot2::geom_col() +
      ggplot2::coord_flip() +
      ggplot2::labs(x = NULL, y = "Frequência", title = "Principais termos")
    plotly::ggplotly(p)
  })

  output$theme_funder_plot <- renderPlotly({
    req(rv$user)
    df <- filtered_results() |>
      dplyr::count(area_tematica, entidade, sort = TRUE) |>
      dplyr::slice_head(n = 20)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = entidade, y = n, text = area_tematica)) +
      ggplot2::geom_col() +
      ggplot2::coord_flip() +
      ggplot2::labs(x = NULL, y = "Registros", title = "Temas por financiador")
    plotly::ggplotly(p, tooltip = c("x", "y", "text"))
  })

  output$keywords_table <- renderDT({
    req(rv$user)
    DT::datatable(simple_keyword_frequency(filtered_results(), top_n = 50), options = list(pageLength = 10))
  })

  infer_saved_search_campus_vec <- function(df) {
    if (is.null(df) || nrow(df) == 0L) return(character())
    if ("campus" %in% names(df)) return(as.character(df$campus))
    vapply(as.character(df$nome_busca %||% ""), function(nm) {
      nl <- tolower(normalize_text(nm))
      if (grepl("universidade", nl)) "Universidade"
      else if (grepl("senai cimatec|amplo|park|sede", nl)) "Sede e Park"
      else if (grepl("mar|naval", nl)) "Mar"
      else if (grepl("sertao", nl)) "Sertão"
      else if (grepl("aeroespacial", nl)) "Aeroespacial"
      else if (grepl("digital|quantic", nl)) "Digital"
      else if (grepl("startup", nl)) "Startups"
      else "Todos"
    }, character(1))
  }

  filtered_saved_searches <- reactive({
    df <- rv$saved_searches
    if (nrow(df) == 0) return(df)
    sel_campi <- input$filter_campus
    if (length(sel_campi) == 0) {
      return(df)
    }
    c_tags <- infer_saved_search_campus_vec(df)
    df[vapply(seq_len(nrow(df)), function(i) {
      any(vapply(sel_campi, function(sc) grepl(sc, c_tags[[i]], ignore.case = TRUE), logical(1)))
    }, logical(1)), , drop = FALSE]
  })

  observeEvent(input$query_copied_notify, {
    showNotification("Consulta copiada para a área de transferência!", type = "message", duration = 3)
  })

  output$saved_searches_table <- renderDT({
    req(rv$user)
    req(isTRUE(rv$is_dev_diretoria))
    df <- filtered_saved_searches()
    if (nrow(df) == 0) {
      shown <- tibble::tibble(
        ID = integer(),
        Nome = character(),
        Ecossistema = character(),
        Consulta = character(),
        Alerta = character(),
        `Criada em` = character(),
        `Última execução` = character()
      )
    } else {
      campus_vec <- infer_saved_search_campus_vec(df)
      shown <- df |>
        dplyr::mutate(
          Ecossistema = vapply(campus_vec %||% "Todos", campus_badge_html, character(1)),
          Consulta = vapply(query_text, function(q) {
            q_esc <- htmltools::htmlEscape(q)
            sprintf(
              '<div style="display: flex; align-items: center; gap: 8px;">
                <div style="max-height: 55px; width: 440px; min-width: 220px; overflow-y: auto; font-size: 0.78rem; font-family: monospace; white-space: pre-wrap; word-break: break-word; background: #f8f9fa; padding: 4px 8px; border-radius: 4px; border: 1px solid #dee2e6; flex-grow: 1;">
                  %s
                </div>
                <button type="button" class="btn btn-sm btn-outline-secondary" style="padding: 2px 8px; font-size: 0.75rem; white-space: nowrap; height: 30px;" onclick="navigator.clipboard.writeText(this.getAttribute(\'data-query\')); Shiny.setInputValue(\'query_copied_notify\', Math.random());" data-query="%s" title="Copiar consulta">
                  <i class="fa-regular fa-copy"></i> Copiar
                </button>
              </div>',
              q_esc,
              q_esc
            )
          }, character(1))
        ) |>
        dplyr::transmute(
          ID = id,
          Nome = nome_busca,
          Ecossistema,
          Consulta,
          Alerta = dplyr::if_else(as.integer(alerta_ativo) == 1L, "Sim", "Não", missing = "Não"),
          `Criada em` = created_at,
          `Última execução` = last_run_at
        )
    }
    DT::datatable(
      shown,
      escape = FALSE,
      options = list(
        pageLength = 10,
        autoWidth = FALSE,
        columnDefs = list(
          list(orderable = FALSE, targets = 3)
        ),
        language = list(emptyTable = "Nenhuma busca salva encontrada para a seleção atual.")
      ),
      selection = "none"
    )
  }, server = FALSE)

  observeEvent(input$run_saved_search_id, {
    id_to_run <- as.integer(input$run_saved_search_id)
    req(!is.na(id_to_run))
    row <- rv$saved_searches |> dplyr::filter(id == id_to_run)
    if (nrow(row) > 0) {
      updateTextInput(session, "search_query", value = row$query_text[[1]])
      execute_search(row$query_text[[1]], save_history = FALSE)
      if (!is.null(conn)) mark_saved_search_run(conn, row$id[[1]])
      now_str <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      idx_match <- which(rv$saved_searches$id == id_to_run)
      if (length(idx_match) > 0) {
        rv$saved_searches$last_run_at[idx_match] <- now_str
      }
      bslib::nav_select(id = "main_tabs", selected = "oportunidades", session = session)
      showNotification(paste0("Busca '", row$nome_busca[[1]], "' executada com sucesso!"), type = "message", duration = 4)
    }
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

  # Otimização de performance: suspende saídas pesadas em abas ocultas até serem ativadas pelo usuário
  try({
    outputOptions(output, "overview_campus_plot", suspendWhenHidden = TRUE)
    outputOptions(output, "overview_status_plot", suspendWhenHidden = TRUE)
    outputOptions(output, "overview_highlights_ui", suspendWhenHidden = TRUE)
    outputOptions(output, "admin_sources_table", suspendWhenHidden = TRUE)
    outputOptions(output, "dev_summary_cards_ui", suspendWhenHidden = TRUE)
    outputOptions(output, "dev_panel_status_ui", suspendWhenHidden = TRUE)
    outputOptions(output, "dev_users_table_ui", suspendWhenHidden = TRUE)
    outputOptions(output, "dev_audit_logs_table", suspendWhenHidden = TRUE)
    outputOptions(output, "user_permissions_table", suspendWhenHidden = TRUE)
    outputOptions(output, "user_access_logs_table", suspendWhenHidden = TRUE)
    outputOptions(output, "logs_table", suspendWhenHidden = TRUE)
    outputOptions(output, "saved_searches_table", suspendWhenHidden = TRUE)
    outputOptions(output, "funders_plot", suspendWhenHidden = TRUE)
    outputOptions(output, "funders_table", suspendWhenHidden = TRUE)
    outputOptions(output, "themes_plot", suspendWhenHidden = TRUE)
    outputOptions(output, "theme_funder_plot", suspendWhenHidden = TRUE)
    outputOptions(output, "keywords_table", suspendWhenHidden = TRUE)
    outputOptions(output, "naval_results_table", suspendWhenHidden = TRUE)
    outputOptions(output, "sertao_results_table", suspendWhenHidden = TRUE)
    outputOptions(output, "aero_results_table", suspendWhenHidden = TRUE)
    outputOptions(output, "digital_results_table", suspendWhenHidden = TRUE)
    outputOptions(output, "park_results_table", suspendWhenHidden = TRUE)
    outputOptions(output, "startups_results_table", suspendWhenHidden = TRUE)
    outputOptions(output, "recommended_table", suspendWhenHidden = TRUE)
    outputOptions(output, "collaborators_table", suspendWhenHidden = TRUE)
  }, silent = TRUE)
}

shiny::shinyApp(ui, server)
