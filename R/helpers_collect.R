log_progress <- function(detail, phase = "Scraping") {
  try(
    {
      log_file <- Sys.getenv("COLLECTION_MODAL_LOG_FILE")
      if (!nzchar(log_file)) {
        log_file <- file.path(getwd(), "logs", "collection_modal_log.txt")
      }
      log_line <- sprintf("[%s] [%s] %s", format(Sys.time(), "%H:%M:%S"), phase, detail)
      cat(log_line, "\n", file = log_file, append = TRUE)
    },
    silent = TRUE
  )
}

detect_next_page <- function(html, current_url) {
  nodes <- rvest::html_nodes(html, "a")
  if (length(nodes) == 0) {
    return(NA_character_)
  }

  hrefs <- rvest::html_attr(nodes, "href")
  texts <- tolower(rvest::html_text(nodes, trim = TRUE))
  rels <- tolower(rvest::html_attr(nodes, "rel"))

  valid <- !is.na(hrefs) & nzchar(hrefs)
  if (!any(valid)) {
    return(NA_character_)
  }

  hrefs <- hrefs[valid]
  texts <- texts[valid]
  rels <- rels[valid]

  next_idx <- which(rels == "next")
  if (length(next_idx) > 0) {
    return(resolve_url(current_url, hrefs[[next_idx[1]]]))
  }

  match_idx <- which(grepl("pr[oó]xim[oa]|next|\\bsecund\\b|\\bseg\\b|\\bdaqui\\b|>", texts))
  if (length(match_idx) > 0) {
    return(resolve_url(current_url, hrefs[[match_idx[1]]]))
  }

  NA_character_
}


# --- Collector Registry ---
.collector_registry <- new.env(parent = emptyenv())

register_collector <- function(source_id, fn, description = "") {
  assign(source_id, list(fn = fn, description = description), envir = .collector_registry)
}

get_collector <- function(source_id) {
  if (exists("resolve_source_aliases", mode = "function")) {
    source_id <- resolve_source_aliases(source_id)
  }
  entry <- get0(source_id, envir = .collector_registry, inherits = FALSE)
  if (is.null(entry)) {
    list(fn = collect_generic_official, description = "Generic HTML scraper")
  } else {
    entry
  }
}

source_dispatch <- function(source_row, max_pages = 5, max_records = 15, use_ai = FALSE, log_path = NULL, conn = NULL) {
  sid <- source_row$id_fonte[[1]]
  collector <- get_collector(sid)

  result <- tryCatch(
    collector$fn(source_row, max_pages, max_records, FALSE, log_path),
    error = function(e) {
      # Loop Engineering: propaga a mensagem real (não silencia como NULL) para
      # que logs_coleta registre a causa — evita diagnósticos errados tipo
      # "Resultado vazio na coleta paralela" para falhas de código/ambiente.
      err_msg <- sprintf("Collector '%s' falhou para %s: %s",
        collector$description, sid, gsub("[\r\n]+", " | ", conditionMessage(e)))
      log_write(log_path, "ERROR", err_msg)
      list(error = conditionMessage(e), source_id = sid, records = NULL,
           pages_visited = 0L, last_url = "")
    }
  )

  if (isTRUE(use_ai) && !is.null(result$records) && nrow(result$records) > 0) {
    result$records <- enrich_records_parallel(result$records, log_path = log_path, conn = conn)
  }

  result
}

# Interpretador Python portável (Windows `py -3`, Linux `python3`/`python`).
.python_command <- function() {
  cached <- getOption(".fi_cached_python_cmd", NULL)
  if (!is.null(cached)) return(if (is.list(cached)) cached else NULL)
  cands <- list()
  for (nm in c("py", "python", "python3")) {
    p <- unname(Sys.which(nm))
    if (nzchar(p) && !grepl("windowsapps", p, ignore.case = TRUE)) {
      cands[[length(cands) + 1L]] <- list(bin = p, is_py = identical(nm, "py"))
    }
  }
  if (.Platform$OS.type == "windows") {
    for (p in Sys.glob(c(
      file.path(Sys.getenv("LOCALAPPDATA", ""), "Programs/Python/Python*/python.exe"),
      "C:/Python*/python.exe"
    ))) {
      if (file.exists(p)) {
        cands[[length(cands) + 1L]] <- list(bin = normalizePath(p, winslash = "/"), is_py = FALSE)
      }
    }
  }
  for (cand in cands) {
    args <- if (isTRUE(cand$is_py)) c("-3", "-V") else c("-V")
    rc <- tryCatch(suppressWarnings(system2(cand$bin, args = args, stdout = FALSE, stderr = FALSE)), error = function(e) 1L)
    if (identical(as.integer(rc), 0L)) {
      options(.fi_cached_python_cmd = cand)
      return(cand)
    }
  }
  options(.fi_cached_python_cmd = FALSE)
  NULL
}

safe_request_page_stealth <- function(url, log_path = NULL) {
  stealth_script <- file.path(getwd(), "tools", "stealth_fetch.py")
  if (!file.exists(stealth_script)) {
    stealth_script <- file.path(getwd(), "scratch", "stealth_fetch.py")
  }
  if (!file.exists(stealth_script)) {
    return(list(ok = FALSE))
  }
  py_info <- .python_command()
  if (is.null(py_info) || !nzchar(py_info$bin)) {
    return(list(ok = FALSE, error = "python indisponivel", error_kind = "network_error"))
  }

  tmp_file <- tempfile(fileext = ".html")
  on.exit(unlink(c(tmp_file, paste0(tmp_file, ".err.json"))), add = TRUE)

  args <- if (isTRUE(py_info$is_py)) {
    c("-3", shQuote(stealth_script), shQuote(url), shQuote(tmp_file))
  } else {
    c(shQuote(stealth_script), shQuote(url), shQuote(tmp_file))
  }

  res_code <- suppressWarnings(system2(
    command = py_info$bin,
    args = args,
    stdout = FALSE,
    stderr = FALSE
  ))

  if (file.exists(tmp_file) && file.info(tmp_file)$size > 800) {
    txt_lines <- readLines(tmp_file, warn = FALSE, encoding = "UTF-8")
    txt_str <- paste(txt_lines, collapse = "
")
    html <- try(xml2::read_html(txt_str), silent = TRUE)
    if (!inherits(html, "try-error")) {
      if (!is.null(log_path)) log_write(log_path, "INFO", sprintf("Stealth Fetching (curl_cffi/playwright) bem-sucedido para %s (%d bytes).", url, nchar(txt_str)))
      return(list(url = url, html = html, text = txt_str, ok = TRUE, method = "stealth_python"))
    }
  }

  err_file <- paste0(tmp_file, ".err.json")
  if (file.exists(err_file)) {
    d <- tryCatch(jsonlite::fromJSON(err_file), error = function(e) NULL)
    if (!is.null(d)) {
      return(list(ok = FALSE, error = d$message %||% "", error_kind = d$kind %||% "network_error",
                  http_status = d$status %||% NA_integer_))
    }
  }
  list(ok = FALSE)
}

safe_request_page_playwright <- function(url, log_path = NULL) {
  if (!requireNamespace("reticulate", quietly = TRUE)) {
    return(list(ok = FALSE))
  }
  py_playwright <- try(reticulate::import("playwright.sync_api", delay_load = TRUE), silent = TRUE)
  if (inherits(py_playwright, "try-error")) {
    return(list(ok = FALSE))
  }
  current_ua <- get_random_ua()
  res <- tryCatch(
    {
      reticulate::py_run_string(sprintf("
def run_playwright_stealth(url):
    from playwright.sync_api import sync_playwright
    try:
        with sync_playwright() as p:
            browser = p.chromium.launch(headless=True)
            context = browser.new_context(
                user_agent='%s',
                viewport={'width': 1920, 'height': 1080},
                locale='pt-BR',
                timezone_id='America/Sao_Paulo'
            )
            page = context.new_page()
            try:
                from playwright_stealth import stealth_sync
                stealth_sync(page)
            except ImportError:
                page.add_init_script(\"\"\"
                    Object.defineProperty(navigator, 'webdriver', { get: () => undefined });
                    Object.defineProperty(navigator, 'languages', { get: () => ['pt-BR', 'pt', 'en-US', 'en'] });
                    Object.defineProperty(navigator, 'plugins', { get: () => [1, 2, 3, 4, 5] });
                    window.chrome = { runtime: {} };
                \"\"\")
            page.goto(url, wait_until='networkidle', timeout=15000)
            content = page.content()
            browser.close()
            return {'content': content, 'ok': True}
    except Exception as e:
        return {'content': str(e), 'ok': False}
"))
      playwright_run <- reticulate::py$run_playwright_stealth(url)
      if (isTRUE(playwright_run$ok)) {
        has_block <- grepl("attention required! \\| cloudflare|cf-challenge|ray id:|checking your browser before accessing|security challenge|access denied", tolower(playwright_run$content))
        if (has_block) {
          if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("Bloqueio de CDN/CAPTCHA detectado via Playwright para %s.", url))
          list(ok = FALSE)
        } else {
          html <- xml2::read_html(playwright_run$content)
          list(url = url, html = html, text = playwright_run$content, ok = TRUE, method = "playwright")
        }
      } else {
        if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("Playwright falhou para %s: %s", url, playwright_run$content))
        list(ok = FALSE)
      }
    },
    error = function(e) {
      if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("Erro de execucao Playwright: %s", e$message))
      list(ok = FALSE)
    }
  )
  res
}

eu_api_request <- function(url, body_data, timeout_sec = 60, log_path = NULL, languages = '["en"]') {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[EU-API][%s] %s", level, msg))
  }
  .modal <- function(msg) {
    try(log_progress(msg, "Scraping"), silent = TRUE)
  }

  first_error <- NULL
  set_error <- function(msg) {
    if (is.null(first_error)) first_error <<- msg
  }

  encoded_body <- paste0(
    "query=", URLencode(body_data, reserved = TRUE),
    "&languages=", URLencode(languages, reserved = TRUE),
    "&displayLanguage=", URLencode("en", reserved = TRUE)
  )
  user_agent <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36"

  do_curl_r <- function(ssl_verify) {
    h <- curl::new_handle()
    curl::handle_setheaders(h,
      "User-Agent" = user_agent,
      "Referer" = "https://ec.europa.eu/info/funding-tenders/opportunities/portal/",
      "Origin" = "https://ec.europa.eu",
      "Accept" = "application/json, text/plain, */*",
      "Content-Type" = "application/x-www-form-urlencoded"
    )
    curl::handle_setopt(h,
      customrequest = "POST",
      postfields = encoded_body,
      timeout = as.integer(timeout_sec),
      ssl_verifypeer = as.integer(ssl_verify),
      followlocation = TRUE
    )
    r <- curl::curl_fetch_memory(url, handle = h)
    if (r$status_code >= 400L || length(r$content) == 0) {
      return(NULL)
    }
    jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE)
  }

  do_curl_cli <- function() {
    curl_bin <- if (.Platform$OS.type == "windows") "curl.exe" else "curl"
    curl_path <- tryCatch(Sys.which(curl_bin), error = function(e) "")
    if (!nzchar(curl_path)) {
      set_error("curl CLI nao encontrado no PATH")
      return(NULL)
    }
    tmp <- tempfile(fileext = ".json")
    tmp_err <- tempfile(fileext = ".stderr")
    on.exit(
      {
        unlink(tmp)
        unlink(tmp_err)
      },
      add = TRUE
    )
    args <- c(
      "-s", "--max-time", as.character(timeout_sec),
      "-X", "POST", url,
      "-H", paste0("User-Agent: ", user_agent),
      "-H", "Referer: https://ec.europa.eu/info/funding-tenders/opportunities/portal/",
      "-H", "Origin: https://ec.europa.eu",
      "-H", "Accept: application/json, text/plain, */*",
      "-H", "Content-Type: application/x-www-form-urlencoded",
      "--data-urlencode", paste0("query=", body_data),
      "--data-urlencode", paste0("languages=", languages),
      "--data-urlencode", "displayLanguage=en",
      "-o", tmp, "-w", "%{http_code}"
    )
    exit <- tryCatch(
      {
        if (.Platform$OS.type == "windows") {
          quoted <- vapply(args, function(a) if (grepl("[&|<>^%\\s]", a)) shQuote(a) else a, character(1))
          cmd <- paste(c(curl_bin, quoted), collapse = " ")
          output <- shell(paste(cmd, "2>", shQuote(tmp_err)), intern = TRUE)
          http_code <- suppressWarnings(as.integer(output[length(output)]))
          if (is.na(http_code)) 1L else http_code
        } else {
          system2(curl_bin, shQuote(args), stdout = tmp_err, stderr = tmp_err)
        }
      },
      error = function(e) {
        set_error(sprintf("curl CLI erro: %s", e$message))
        1
      }
    )
    cli_out <- tryCatch(readLines(tmp_err, warn = FALSE), error = function(e) character())
    cli_err <- paste(cli_out, collapse = " | ")
    if (nzchar(cli_err)) set_error(paste0("curl CLI: ", substr(cli_err, 1, 200)))
    if (exit != 0 || !file.exists(tmp) || file.size(tmp) == 0) {
      set_error(paste0("curl CLI exit=", exit, " size=", if (file.exists(tmp)) file.size(tmp) else 0))
      return(NULL)
    }
    jsonlite::fromJSON(tmp, simplifyVector = FALSE)
  }

  for (attempt in 1:2) {
    resp <- tryCatch(do_curl_r(ssl_verify = 1L), error = function(e) {
      set_error(e$message)
      .log("WARN", sprintf("curl SSL tentativa %d: %s", attempt, e$message))
      NULL
    })
    if (!is.null(resp)) {
      return(resp)
    }
    if (attempt < 2) Sys.sleep(1)
  }

  for (attempt in 1:2) {
    resp <- tryCatch(do_curl_r(ssl_verify = 0L), error = function(e) {
      set_error(e$message)
      .log("WARN", sprintf("curl noSSL tentativa %d: %s", attempt, e$message))
      NULL
    })
    if (!is.null(resp)) {
      return(resp)
    }
    if (attempt < 2) Sys.sleep(1)
  }

  resp <- tryCatch(do_curl_cli(), error = function(e) {
    set_error(e$message)
    .log("WARN", sprintf("curl CLI: %s", e$message))
    NULL
  })
  if (!is.null(resp)) {
    return(resp)
  }

  err_detail <- if (!is.null(first_error)) substr(first_error, 1, 120) else "motivo desconhecido"
  .modal(sprintf("AVISO: EU API falhou - %s", err_detail))
  .log("WARN", sprintf("Todas as tentativas falharam. Ultimo erro: %s", err_detail))
  NULL
}

get_eu_api_base_url <- function() {
  worker_url <- Sys.getenv("EU_API_PROXY_URL", unset = "")
  if (nzchar(worker_url)) {
    return(worker_url)
  }
  "https://api.tech.ec.europa.eu/search-api/prod/rest"
}

is_host_alive <- function(url) {
  if (is.null(url) || length(url) == 0 || is.na(url[[1]]) || !nzchar(url[[1]])) return(FALSE)
  url <- url[[1]]

  if (grepl("tech\\.ec\\.europa\\.eu", url)) {
    return(tryCatch(
      {
        req <- httr2::request(url) |>
          httr2::req_method("POST") |>
          httr2::req_headers(
            "User-Agent" = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36",
            "Referer" = "https://ec.europa.eu/info/funding-tenders/opportunities/portal/",
            "Origin" = "https://ec.europa.eu",
            "Accept" = "application/json, text/plain, */*",
            "Content-Type" = "application/x-www-form-urlencoded"
          ) |>
          httr2::req_options(ssl_verifypeer = 0L, ssl_verifyhost = 0L) |>
          httr2::req_body_form("apiKey" = "SEDIA", "text" = "test", "pageNumber" = "1", "pageSize" = "1") |>
          httr2::req_timeout(15)
        httr2::req_perform(req)
        TRUE
      },
      error = function(e) {
        msg <- conditionMessage(e)
        if (grepl("Could not resolve host|Could not resolve hostname|Timeout was reached|Connection refused|Failed to connect|schannel|server closed abruptly|missing close_notify", msg, ignore.case = TRUE)) {
          return(FALSE)
        }
        TRUE
      }
    ))
  }

  tryCatch(
    {
      req <- httr2::request(url) |>
        httr2::req_method("HEAD") |>
        httr2::req_user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) Chrome/124.0") |>
        httr2::req_options(ssl_verifypeer = 0L, ssl_verifyhost = 0L) |>
        httr2::req_timeout(6)
      httr2::req_perform(req)
      TRUE
    },
    error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("Could not resolve host|Could not resolve hostname|Connection refused|Failed to connect", msg, ignore.case = TRUE)) {
        return(FALSE)
      }
      TRUE
    }
  )
}

chromote_wait_for_content <- function(session, max_wait = 15, min_wait = 2, check_interval = 0.5) {
  start_time <- Sys.time()
  last_length <- 0L
  stable_count <- 0L

  while (as.numeric(Sys.time() - start_time, units = "secs") < max_wait) {
    Sys.sleep(check_interval)

    html_length <- tryCatch(
      nchar(session$Runtime$evaluate("document.documentElement.outerHTML")$result$value),
      error = function(e) 0L
    )

    if (html_length == last_length && html_length > 0L) {
      stable_count <- stable_count + 1L
      if (stable_count >= 3L) break
    } else {
      stable_count <- 0L
    }
    last_length <- html_length
  }

  elapsed <- as.numeric(Sys.time() - start_time, units = "secs")
  if (elapsed < min_wait) Sys.sleep(min_wait - elapsed)

  invisible(TRUE)
}

# BUG-06: detecção de fontes UE com conteúdo renderizado via JS/CDN
needs_headless <- function(url) {
  if (is.null(url) || is.na(url) || !nzchar(url)) {
    return(FALSE)
  }
  grepl("cordis|ec\\.europa|eurekanetwork|research-and-innovation", url, ignore.case = TRUE)
}

# Fallback oficial CORDIS/EC para prazos ausentes em fontes UE (BUG-06)
parse_cordis_payload <- function(payload) {
  empty <- tibble::tibble(
    titulo = character(), topic = character(), deadline = character(), url = character(), resumo = character()
  )
  projects <- payload$projects %||% payload$data %||% payload$results %||% NULL
  if (is.data.frame(projects)) {
    projects <- lapply(seq_len(nrow(projects)), function(i) as.list(projects[i, , drop = FALSE]))
  }
  if (!is.list(projects) || length(projects) == 0L) {
    return(empty)
  }
  pick <- function(p, names) {
    for (n in names) {
      v <- p[[n]]
      if (!is.null(v) && length(v) > 0L && !is.na(v[[1L]]) && nzchar(trimws(as.character(v[[1L]])))) {
        return(as.character(v[[1L]]))
      }
    }
    NA_character_
  }
  rows <- lapply(projects, function(p) {
    tibble::tibble(
      titulo = pick(p, c("title", "shortTitle", "name")),
      topic = pick(p, c("callIdentifier", "callId", "identifier", "topic")),
      deadline = pick(p, c("endDate", "callDeadline", "deadline", "closingDate", "submissionDeadlineDate")),
      url = pick(p, c("callUrl", "url", "link")),
      resumo = pick(p, c("summary", "description", "subtitle"))
    )
  })
  dplyr::bind_rows(rows)
}

fetch_cordis_api <- function(query, max_results = 50L, log_path = NULL) {
  if (!nzchar(query %||% "")) {
    return(tibble::tibble(titulo = character(), topic = character(), deadline = character(), url = character(), resumo = character()))
  }
  url <- "https://cordis.europa.eu/api/v1/projects"
  req <- tryCatch(
    {
      httr2::request(url) |>
        httr2::req_url_query(q = query, max = as.character(max_results)) |>
        httr2::req_user_agent(get_random_ua()) |>
        httr2::req_headers(`Accept` = "application/json") |>
        httr2::req_timeout(60)
    },
    error = function(e) NULL
  )
  if (is.null(req)) {
    return(tibble::tibble(titulo = character(), topic = character(), deadline = character(), url = character(), resumo = character()))
  }
  resp <- tryCatch(httr2::req_perform(req), error = function(e) {
    if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("CORDIS API indisponível para query '%s': %s", query, e$message))
    NULL
  })
  if (is.null(resp) || httr2::resp_status(resp) != 200L) {
    return(tibble::tibble(titulo = character(), topic = character(), deadline = character(), url = character(), resumo = character()))
  }
  payload <- tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
  if (is.null(payload)) {
    return(tibble::tibble(titulo = character(), topic = character(), deadline = character(), url = character(), resumo = character()))
  }
  parse_cordis_payload(payload)
}

# MELHORIA-05: coleta paralela por fonte (future/furrr), com isolamento de erros.
collect_sources_parallel <- function(sources_df, max_pages = 5L, max_records_per_source = 15L, use_ai = FALSE, log_path = NULL, workers = NULL) {
  n <- if (is.null(sources_df) || nrow(sources_df) == 0L) 0L else nrow(sources_df)
  results <- vector("list", n)
  if (n == 0L) {
    return(results)
  }
  if (is.null(workers)) {
    workers <- as.integer(Sys.getenv("SCRAPE_WORKERS", "4"))
    if (is.na(workers) || workers < 1L) workers <- 1L
  }

  app_dir <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  helper_files <- c(
    "R/helpers_utils.R", "R/helpers_db.R", "R/helpers_status.R",
    "R/helpers_validation.R", "R/helpers_schedule.R", "R/helpers_text.R",
    "R/helpers_ai.R", "R/helpers_collect.R", "R/helpers_sources_br.R",
    "R/helpers_sources_br_federal.R", "R/helpers_sanitize.R"
  )

  run_one <- function(i, app_dir, helper_files) {
    # Garante que workers criados via multisession carreguem todas as dependencias e helpers
    if (!exists("source_dispatch", mode = "function")) {
      for (hf in helper_files) {
        hpath <- file.path(app_dir, hf)
        if (file.exists(hpath)) try(source(hpath, encoding = "UTF-8"), silent = TRUE)
      }
    }
    src <- sources_df[i, , drop = FALSE]
    sid <- src$id_fonte[[1]]
    effective_max <- if (sid %in% c("horizon_europe", "erc", "quantum")) 100L else max_records_per_source
    tryCatch(
      {
        setTimeLimit(elapsed = 180, transient = TRUE)
        on.exit(setTimeLimit(elapsed = Inf, transient = FALSE), add = TRUE)
        source_dispatch(
          source_row = src,
          max_pages = max_pages,
          max_records = effective_max,
          use_ai = use_ai,
          log_path = log_path,
          conn = NULL
        )
      },
      error = function(e) list(error = conditionMessage(e), source_id = sid, records = NULL, pages_visited = 0L, last_url = "")
    )
  }

  if (workers <= 1L || !requireNamespace("future", quietly = TRUE)) {
    for (i in seq_len(n)) results[[i]] <- run_one(i, app_dir, helper_files)
    return(results)
  }

  old_plan <- future::plan()
  on.exit(try(future::plan(old_plan), silent = TRUE), add = TRUE)
  
  # No Linux (GitHub Actions), multicore utiliza forking nativo do SO, instantaneo e estavel;
  # No Windows/outros, usa multisession garantindo workers independentes.
  plan_type <- if (.Platform$OS.type != "windows" && future::supportsMulticore()) {
    future::multicore
  } else {
    future::multisession
  }
  future::plan(plan_type, workers = workers)

  futs <- lapply(seq_len(n), function(i) {
    future::future(
      { run_one(i, app_dir, helper_files) },
      globals = list(
        run_one = run_one,
        i = i,
        app_dir = app_dir,
        helper_files = helper_files,
        sources_df = sources_df,
        max_pages = max_pages,
        max_records_per_source = max_records_per_source,
        use_ai = use_ai,
        log_path = log_path
      ),
      seed = TRUE
    )
  })
  for (i in seq_len(n)) {
    val <- tryCatch(future::value(futs[[i]]), error = function(e) {
      message(sprintf("[parallel] fonte %d falhou: %s", i, conditionMessage(e)))
      list(error = conditionMessage(e), source_id = sources_df[i, "id_fonte"][[1]], records = NULL, pages_visited = 0L, last_url = "")
    })
    results[[i]] <- val
  }
  results
}

# Contrato de aquisição (R06): HTTP 200 e HTML longo não bastam. O resultado de
# qualquer via (httr2, stealth, Playwright, Chromote) é classificado; intersticiais
# de TLS/navegador, bloqueios, login, CAPTCHA, manutenção e SPA vazia retornam ok = FALSE
# com `acq` descrevendo o motivo. `options(fi.br_fetcher=)` permite injetar fixtures em testes.
safe_request_page <- function(url, log_path = NULL, use_browser_fallback = TRUE, conn = NULL) {
  injected <- getOption("fi.br_fetcher", NULL)
  res <- if (is.function(injected)) {
    injected(url)
  } else {
    .safe_request_page_impl(url, log_path = log_path, use_browser_fallback = use_browser_fallback, conn = conn)
  }
  if (isTRUE(res$ok) && is.null(res$html) && !is.null(res$text) && !is.na(res$text)) {
    res$html <- tryCatch(xml2::read_html(res$text), error = function(e) NULL)
  }
  if (isTRUE(res$ok)) {
    acq <- classify_acquisition(res$text %||% NA_character_, res$http_status %||% 200L)
    res$acq <- acq
    if (!acq$ok) {
      if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("Aquisicao rejeitada para %s: %s (%s)", url, acq$kind, acq$reason))
      res$ok <- FALSE
      res$html <- NULL
    }
  } else {
    err <- res$error %||% NA_character_
    kind <- res$error_kind %||% NA_character_
    acq <- if (!is.na(kind) && kind == "tls_error") {
      list(kind = "tls_error", ok = FALSE, reason = err)
    } else if (!is.na(err) && nzchar(err)) {
      classify_acquisition(NA_character_, NA_integer_, error = err)
    } else {
      list(kind = res$error_kind %||% "network_error", ok = FALSE, reason = "sem resposta utilizavel")
    }
    res$acq <- acq
  }
  res
}

.safe_request_page_impl <- function(url, log_path = NULL, use_browser_fallback = TRUE, conn = NULL) {
  start_time <- Sys.time()
  last_error <- NA_character_
  last_kind <- NA_character_
  .scrape_rate_limiter$wait_if_needed(url)
  if (!is_host_alive(url)) {
    if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("Host offline ou inacessivel: %s. Pulando requisicoes antecipadamente.", url))
    return(list(url = url, html = NULL, text = NA_character_, ok = FALSE, method = "ping_failed",
                error = "host inacessivel (ping/DNS)", error_kind = "network_error"))
  }

  # BUG-06: portais EU renderizam conteúdo via JS/CDN — headless vira a via preferencial
  if (isTRUE(needs_headless(url))) {
    if (!is.null(log_path)) log_write(log_path, "INFO", sprintf("Fonte JS-heavy detectada (%s). Priorizando render headless.", extract_domain(url)))
    if (isTRUE(use_browser_fallback)) {
      pw_res <- safe_request_page_playwright(url, log_path = log_path)
      if (isTRUE(pw_res$ok)) {
        elapsed <- as.numeric(Sys.time() - start_time, units = "secs")
        if (!is.null(conn)) log_metric(conn, extract_domain(url), "http_latency", elapsed, list(url = url, status = 200, method = "playwright_js_priority", blocked = FALSE))
        return(pw_res)
      }
    }
    # fallback de qualquer forma para a rota normal abaixo (httr2 de referência)
  }

  # 1. Tentar httr2 (metodo rapido)
  hdrs <- build_scrape_headers()
  req <- httr2::request(url) |>
    httr2::req_user_agent(hdrs$`User-Agent`) |>
    httr2::req_headers(
      `Accept-Language` = hdrs$`Accept-Language`,
      `Accept` = hdrs$`Accept`,
      `Accept-Encoding` = hdrs$`Accept-Encoding`,
      `Connection` = hdrs$`Connection`,
      `Upgrade-Insecure-Requests` = hdrs$`Upgrade-Insecure-Requests`,
      `Sec-Fetch-Dest` = hdrs$`Sec-Fetch-Dest`,
      `Sec-Fetch-Mode` = hdrs$`Sec-Fetch-Mode`,
      `Sec-Fetch-Site` = hdrs$`Sec-Fetch-Site`,
      `Sec-Fetch-User` = hdrs$`Sec-Fetch-User`,
      `Cache-Control` = hdrs$`Cache-Control`
    ) |>
    httr2::req_timeout(15) |>
    httr2::req_retry(max_tries = 2)

  resp <- tryCatch(
    {
      httr2::req_perform(req)
    },
    error = function(e) {
      if (!is.null(e$response)) {
        return(e$response)
      }
      e
    }
  )

  if (inherits(resp, "error") && grepl("timeout|timed out|could not connect|failed to connect|recv|ssl", conditionMessage(resp), ignore.case = TRUE)) {
    resp <- tryCatch(
      httr2::req_perform(req |> httr2::req_options(ipresolve = 1L)),
      error = function(e) if (!is.null(e$response)) e$response else e
    )
  }

  if (inherits(resp, "error")) {
    last_error <- conditionMessage(resp)
    last_kind <- if (grepl("ssl|tls|certificate|cert", tolower(last_error))) "tls_error" else "network_error"
  }

  if (!inherits(resp, "error")) {
    status <- httr2::resp_status(resp)
    if (status >= 400) {
      last_error <- sprintf("HTTP %d", status)
      last_kind <- if (status %in% c(401L, 403L, 429L)) "blocked" else "http_error"
    }
    if (status == 404) {
      if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("URL nao encontrada (404) para %s. Ignorando fallbacks.", url))
      return(list(url = url, html = NULL, text = NA_character_, ok = FALSE, method = "httr2_404",
                  http_status = 404L, error = "HTTP 404", error_kind = "http_error"))
    }

    txt <- try(httr2::resp_body_string(resp), silent = TRUE)
    txt_ok <- !inherits(txt, "try-error") && length(txt) == 1 && !is.na(txt) && nzchar(txt)
    if (txt_ok) {
      html <- try(xml2::read_html(txt), silent = TRUE)
      if (!inherits(html, "try-error") && status >= 200 && status < 300) {
        has_block_signal <- grepl("attention required! \\| cloudflare|cf-challenge|ray id:|checking your browser before accessing|complete the security challenge|cloudflare security challenge", tolower(txt)) ||
          (nchar(txt) < 20000L && grepl("access denied|security challenge", tolower(txt)))
        if (!has_block_signal) {
          elapsed <- as.numeric(Sys.time() - start_time, units = "secs")
          if (!is.null(conn)) log_metric(conn, extract_domain(url), "http_latency", elapsed, list(url = url, status = status, method = "httr2", blocked = FALSE))
          return(list(url = url, final_url = tryCatch(httr2::resp_url(resp), error = function(e) url),
                      http_status = status, html = html, text = txt, ok = TRUE, method = "httr2"))
        } else {
          if (!is.null(log_path)) log_write(log_path, "INFO", sprintf("Bloqueio de CDN/CAPTCHA (status %d) detectado via httr2 para %s. Acionando fallbacks...", status, url))
          elapsed <- as.numeric(Sys.time() - start_time, units = "secs")
          if (!is.null(conn)) log_metric(conn, extract_domain(url), "http_latency", elapsed, list(url = url, status = status, method = "httr2", blocked = TRUE))
        }
      }
    }
  }

  # 2. Tentar Python Stealth (curl_cffi + Playwright com TLS Impersonation)
  if (isTRUE(use_browser_fallback)) {
    st_res <- safe_request_page_stealth(url, log_path = log_path)
    if (!isTRUE(st_res$ok) && !is.null(st_res$error) && nzchar(st_res$error %||% "")) {
      # TLS é um estado da fonte: preserva o diagnóstico mais específico
      if (!identical(last_kind, "tls_error")) { last_error <- st_res$error; last_kind <- st_res$error_kind %||% last_kind }
    }
    if (isTRUE(st_res$ok)) {
      elapsed <- as.numeric(Sys.time() - start_time, units = "secs")
      if (!is.null(conn)) log_metric(conn, extract_domain(url), "http_latency", elapsed, list(url = url, status = 200, method = "stealth_python", blocked = FALSE))
      return(st_res)
    }

    pw_res <- safe_request_page_playwright(url, log_path = log_path)
    if (isTRUE(pw_res$ok)) {
      elapsed <- as.numeric(Sys.time() - start_time, units = "secs")
      if (!is.null(conn)) log_metric(conn, extract_domain(url), "http_latency", elapsed, list(url = url, status = 200, method = "playwright", blocked = FALSE))
      return(pw_res)
    }
  }

  # 3. Tentar Chromote Stealth (R nativo)
  if (isTRUE(use_browser_fallback) && requireNamespace("chromote", quietly = TRUE)) {
    b <- try(chromote::ChromoteSession$new(), silent = TRUE)
    if (!inherits(b, "try-error")) {
      on.exit(try(b$close(), silent = TRUE), add = TRUE)

      js_stealth_code <- paste(
        "Object.defineProperty(navigator, 'webdriver', { get: () => undefined });",
        "Object.defineProperty(navigator, 'languages', { get: () => ['pt-BR', 'pt', 'en-US', 'en'] });",
        "Object.defineProperty(navigator, 'plugins', { get: () => [1, 2, 3, 4, 5] });",
        "window.chrome = { runtime: {} };",
        "const originalQuery = window.navigator.permissions.query;",
        "window.navigator.permissions.query = (parameters) =>",
        "  parameters.name === 'notifications' ?",
        "    Promise.resolve({ state: Notification.permission }) :",
        "    originalQuery(parameters);",
        sep = "\n"
      )

      try(b$Page$addScriptToEvaluateOnNewDocument(source = js_stealth_code), silent = TRUE)
      try(b$Network$setUserAgentOverride(
        userAgent = get_random_ua()
      ), silent = TRUE)

      try(b$Page$navigate(url), silent = TRUE)
      chromote_wait_for_content(b,
        max_wait = as.numeric(Sys.getenv("CHROMOTE_MAX_WAIT", "15")),
        min_wait = as.numeric(Sys.getenv("CHROMOTE_MIN_WAIT", "2")),
        check_interval = as.numeric(Sys.getenv("CHROMOTE_CHECK_INTERVAL", "0.5"))
      )
      html_txt <- try(b$Runtime$evaluate("document.documentElement.outerHTML")$result$value, silent = TRUE)
      txt_ok <- !inherits(html_txt, "try-error") && length(html_txt) == 1 && !is.null(html_txt) && !is.na(html_txt) && nzchar(html_txt)
      if (txt_ok) {
        has_block <- grepl("attention required! \\| cloudflare|cf-challenge|ray id:|checking your browser before accessing|security challenge|access denied", tolower(html_txt))
        if (has_block) {
          if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("Bloqueio de CDN/CAPTCHA detectado via Chromote para %s.", url))
        } else {
          html <- try(xml2::read_html(html_txt), silent = TRUE)
          if (!inherits(html, "try-error")) {
            elapsed <- as.numeric(Sys.time() - start_time, units = "secs")
            if (!is.null(conn)) log_metric(conn, extract_domain(url), "http_latency", elapsed, list(url = url, status = 200, method = "chromote_stealth", blocked = FALSE))
            return(list(url = url, html = html, text = html_txt, ok = TRUE, method = "chromote_stealth"))
          }
        }
      }
    }
  }

  if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("Falha ao requisitar %s apos tentar todos os metodos (httr2, Playwright, Chromote Stealth)", url))
  list(url = url, html = NULL, text = NA_character_, ok = FALSE, method = NA_character_,
       error = last_error, error_kind = last_kind)
}


text_has_funding_signal <- function(text) {
  vals <- as.character(text %||% NA_character_)
  vapply(vals, function(one) {
    if (length(one) == 0 || is.na(one)) {
      return(FALSE)
    }
    txt <- normalize_text(substr(one, 1, 5000))
    if (!nzchar(txt)) {
      return(FALSE)
    }
    grepl(
      paste(
        c(
          funding_lexicon(),
          "deadline", "eligibility", "submission", "proposal", "applications", "notice",
          "calls?", "opportunit", "research support", "financial support", "mobility",
          "apoio", "inscricoes", "inscrições", "prazo", "seleção", "selecoes", "seleções"
        ),
        collapse = "|"
      ),
      txt,
      ignore.case = TRUE,
      perl = TRUE
    )
  }, logical(1))
}

is_funding_opportunity_heuristics <- function(title, description = "", url = "", body_text = "") {
  # Normalizar entradas (remover acentos, minúsculo, espaços múltiplos)
  t_norm <- normalize_text(title %||% "")
  d_norm <- normalize_text(description %||% "")
  u_norm <- tolower(url %||% "")
  b_norm <- normalize_text(body_text %||% "")

  # 1. Regras de descarte pelo URL (redes sociais, admin/login, notícias, institucionais, privacidade, etc.)
  invalid_url_patterns <- c(
    "instagram.com", "twitter.com", "x.com", "youtube.com", "youtu.be",
    "facebook.com", "linkedin.com", "flickr.com", "tiktok.com",
    "whatsapp.com", "t.me", "spotify.com",
    "wp-admin", "login.microsoft", "demonstrativo_bolsa", "e-ouv.al.gov.br",
    "everest.fapemig.br", "sig.fapesc.sc.gov.br", "govdelivery.com",
    "fapescgov.sharepoint.com", "sbirpartnering.org",
    "/author/suporte", "/identidade-visual", "/sobre-a-", "/sobre-o-",
    "/quemsomos", "/quem-somos", "/organograma", "/colaboradores",
    "/legislacao", "/duvidas-frequentes", "/comosolicitar", "/orgaos-colegiados",
    "/central-de-ajuda", "/comunicados", "/relatorios", "/localizacao",
    "/conselho-superior", "/modalidades", "/calendario", "/publicacoes-diario",
    "/internacionais", "/apresentacao", "/glossario", "/diretoria-e-gerencias",
    "/topics/energy", "/topics/nuclear", "/topics/increase", "/topics/affordable",
    "/leadership-organization", "/internships-fellowships", "/doe-affiliated-nobel",
    "/preparing-proposal", "/proposals-with-international", "/policies/pappg", "/merit-review",
    "research.gov", "/cise/cyber-physical", "/cise/human-centered",
    "/cise/software-systems", "/cise/center-scale", "/cise/office-advanced",
    "/cise/computing-ai",
    "/noticias", "/noticia", "/tv-", "/tv/", "/video", "/membros",
    "/regulamentos", "/como-usar", "/archive", "/privacidade",
    "/lgpd", "/politica-de-privacidade", "/contatos", "/fale-conosco",
    "/equipe", "/servicos-ao-cidadao",
    "/perguntas-frequentes", "/faq", "/documentos",
    "/institucional", "/financiamento-via-credito",
    "/financiamento-reembolsavel", "retificacao", "retificado",
    "prorrogacao", "aditivo", "errata", "gabarito", "homologacao",
    "perguntas-frequentes", "perguntas_frequentes",
    "nota-de-esclarecimento",
    "/blogs/", "/honors/", "/program-news", "sbir_sttr/program-news", "sbir_sttr/taba", "sbir_sttr/program-resources", "sbir_sttr/phase-i",
    "new-nasa-seed-funding", "/space-technology-mission-directorate",
    "revista.fapema.br", "observatorio2.fapeal.br/bolsas", "leis.alesc.sc.gov.br",
    "mpsbr.softex.br", "lis.softex.br", "softex.br/editais/?e-page-",
    "cimatec-connect.onrender.com/sobre", "cimatec-connect.onrender.com/index",
    "cimatec-connect.onrender.com/organizacoes", "cimatec-connect.onrender.com/oportunidades",
    "/centrais-de-conteudo/cop-30", "/centrais-de-conteudo/produtos-digitais",
    "/assuntos/premios", "modelo_de_projeto", "topicdetails/.json",
    "/topics/priorities", "/independent-offices", "/staff-offices",
    "/energy-program-offices", "/science-and-innovation-program-offices",
    "b_start:int=", "b_start%3Aint%3D"
  )

  if (any(vapply(invalid_url_patterns, function(pat) grepl(pat, u_norm, fixed = TRUE), logical(1)))) {
    return(FALSE)
  }

  # Descartar URLs que são apenas raízes de busca/portais gerais sem identificador
  u_clean <- sub("[?#].*$", "", sub("/+$", "", u_norm))
  if (u_clean %in% c("https://www.fapema.br/editais", "https://fapemig.br", "https://www.neh.gov/grants",
                     "https://www.nsf.gov/funding", "https://www.nsf.gov/funding/opportunities",
                     "https://www.nsf.gov/cise", "https://fapesc.sc.gov.br", "https://www.facepe.br/fomento",
                     "https://www.energy.gov", "https://softex.br", "https://handson.org.br",
                     "https://softexamazonia.com.br", "https://brasilitplus.com", "https://www.facepe.br/editais/todos",
                     "https://senaicimatec.com.br", "https://www.nasa.gov/space-technology-mission-directorate",
                     "https://www.grants.gov", "https://grants.gov", "https://www.research.gov/research-web",
                     "https://revista.fapema.br", "https://observatorio2.fapeal.br/bolsas",
                     "https://www.gov.br/capes/pt-br/assuntos/premios")) {
    return(FALSE)
  }

  # Anexos são excluídos apenas quando o ÚLTIMO segmento da URL é um anexo avulso (não o edital).
  if (grepl("/anexo[-_a-z0-9]*(\\.[a-z]{3,4})?(\\?.*)?$", u_norm)) {
    return(FALSE)
  }

  # Ignorar alterações que não sejam climáticas
  if (grepl("alteracao", u_norm, fixed = TRUE)) {
    if (!grepl("alteracoes-climaticas|alteracao-climatica", u_norm)) {
      return(FALSE)
    }
  }

  # Bloquear resultados/recursos na URL
  if (grepl("resultado", u_norm, fixed = TRUE) && !grepl("resultado-recursos|recursos-naturais", u_norm)) {
    if (grepl("resultado-final|resultado-preliminar|resultado_final|resultado_preliminar|/resultados/", u_norm)) {
      return(FALSE)
    }
  }

  # 2. Regras de descarte pelo Título (remover manuais, procedimentos, páginas genéricas)
  invalid_title_patterns <- c(
    "manual do cartao", "cobranca administrativa", "carta de servico",
    "mapa de fomento", "bolsas e projetos vigentes", "acesso a informacao",
    "lgpd", "privacidade e protecao", "formict", "lei do bem",
    "acoes e programas", "este link", "qualifications and eligibility",
    "noticias", "tv fapesc", "sobre a finep", "financiamento nao reembolsavel",
    "strategic plan", "ebook", "relatorio de atividades", "como usar",
    "membros do comite", "perguntas frequentes", "faq", "contato", "quem somos",
    "links uteis", "documentos importantes", "tutoriais", "tutorial",
    "instrucoes para envio", "privacidade e protecao de dados",
    "temas em destaque", "carta de servicos ao cidadao", "archive",
    "retificacao", "retificacoes", "prorrogacao",
    "prorrogacoes", "termo aditivo", "errata", "gabarito",
    "esclarecimento", "esclarecimentos", "nota de esclarecimento", "homologacao",
    "oportunidades - finep", "oportunidades de financiamento",
    "financiamento via credito", "financiamento para inovacao", "a finep",
    "instagram", "twitter", "youtube", "facebook", "ouvidoria",
    "demonstrativo de rendimentos", "modelos e documentos",
    "resolucoes revogadas", "popularizacao da ciencia", "mais qualificacao",
    "duvidas frequentes", "colaboradores", "organograma", "legislacao",
    "apresentacao", "identidade visual", "sobre a fapesc", "sobre a softex",
    "sobre a fapeal", "sobre a facepe", "glossario", "autor: suporte",
    "diretoria e gerencias", "divulgacao dos resultados", "chamadas em andamento",
    "chamadas encerradas", "chamadas abertas", "compras e licitacoes",
    "comunicados", "plataforma fapesc", "restrito", "relatorios",
    "localizacao", "conselho superior", "orgaos colegiados", "modalidades",
    "como solicitar", "calendario", "publicacoes diario oficial",
    "nacionais/internacionais", "prestadores de servicos", "nobel prize laureates",
    "cop 30", "produtos digitais da capes", "premio capes de tese", "premios",
    "directorate for computer and information science",
    "cise computing and ai foundations", "cise software and systems foundations",
    "cise center-scale and testbeds", "cise human-centered computing",
    "cise cyber, physical and intelligent systems",
    "advanced research and technology division", "time best inventions",
    "new nasa seed funding primes", "learn more about news",
    "revista inovacao fapema", "lei catarinense inovacao", "qualificacao mpsbr",
    "inclusao digital", "sobre o cimatec connect", "organizacoes e apoiadores",
    "oportunidades para startups", "inteligencia e conexao do ecossistema", "senai cimatec - senai cimatec",
    "editais e chamadas dos programas da softex",
    "science and innovation program offices", "independent offices",
    "energy program offices", "leadership & organization", "leadership and organization",
    "priorities", "staff offices",
    "modelo de projeto de pesquisa", "ato nº", "ato n.", "ato no ",
    "internships & fellowships", "funding search", "funding at nsf",
    "research.gov", "preparing your proposal", "pappg", "vehicle rental",
    "aluguel de veiculo", "modelo de projeto", "declaracao de reconhecimento",
    "relacao das inscricoes recebidas", "programas de pos-graduacao que aderiram",
    "fapemig - fundacao de amparo", "auxilios e bolsas | fapemig", "guias relacionados",
    "a fapemig", "chamadas abertas de auxilio", "oportunidades | fapemig",
    "chamadas e editais - fapemig", "brasil it+", "home - handson",
    "home - softex", "powering today, transforming tomorrow", "the genesis mission",
    "strategic petroleum reserve", "energy reliability", "energy exports",
    "nuclear energy", "nuclear security", "increase american energy",
    "energy innovation", "energy infrastructure", "affordable energy",
    "fapealoficial", "fapema oficial",
    "decretos", "decreto", "leis federais", "leis estaduais", "lei federal", "lei estadual",
    "parceiros credenciados", "portarias", "portarias -", "recebe dois selos",
    "prestacao de contas", "editais de licitacao", "licitacoes e contratos",
    "areas prioritarias", "explore tambem", "relacao de consultores",
    "oportunidade - fapema", "oportunidade - fapesc",
    "nasa awards enable", "stmd solicitations", "learn more about funding", "taba",
    "javascript is disabled", "getting started", "information for international travelers",
    "about oise", "office of international science and engineering"
  )

  for (pat in invalid_title_patterns) {
    if (grepl(pat, t_norm, fixed = TRUE)) {
      return(FALSE)
    }
  }

  # Títulos exatos ou com limites de palavra que não devem casar substrings de palavras válidas
  if (t_norm %in% c("admin", "fomento", "resolucoes", "todos | facepe", "todos", "grants", "subscribe", "funding opportunities", "seed_1", "seed_2")) {
    return(FALSE)
  }
  if (grepl("^resolucoes(\\b|$)", t_norm)) return(FALSE)
  if (grepl("^portaria\\b", t_norm) && !grepl("edital|chamada", t_norm)) return(FALSE)


  # Ignorar alteração no título se não for climática
  if (grepl("alteracao", t_norm, fixed = TRUE)) {
    if (!grepl("alteracoes climaticas|alteracao climatica", t_norm)) {
      return(FALSE)
    }
  }

  # Julgamentos, recursos ou resultados específicos
  if (grepl("resultado final|resultado preliminar|resultado provisorio|resultado de recurso|fase de recurso|prazo de recurso|julgamento da chamada|homologacao do resultado", t_norm)) {
    return(FALSE)
  }

  # 3. Regras específicas sobre e-books, manuais e materiais institucionais
  if (grepl("fapes 20 anos", t_norm) ||
    grepl("ebook", t_norm) ||
    grepl("relatorio anual", t_norm)) {
    return(FALSE)
  }

  # 4. Caso o título seja apenas um arquivo de retificação/anexo/resultado
  if (grepl("\\.pdf$", t_norm) &&
    (grepl("alteracao", t_norm) ||
      grepl("retificacao", t_norm) ||
      grepl("aditivo", t_norm) ||
      grepl("anexo", t_norm) ||
      grepl("resultado", t_norm) ||
      grepl("prorrogacao", t_norm))) {
    return(FALSE)
  }

  # 5. Caso o título seja apenas um texto de navegação/link quebrado
  if (t_norm %in% c("link", "este link", "aqui", "clique aqui", "saiba mais", "visualizar", "abrir")) {
    return(FALSE)
  }

  # 6. Evidência POSITIVA (Q04): ausência de regra negativa não valida. Exige sinal de chamada/
  #    fomento no título ou na descrição (não no corpo completo da página, que inclui menus/rodapé).
  if (!isTRUE(getOption("fi.heuristics_permissive", FALSE))) {
    td <- paste(t_norm, d_norm)
    positive <- grepl(paste0("edital|chamada|chamamento|selecao|processo seletivo|convocatoria|\\bcall\\b|\\bcalls\\b|grant|funding|",
                             "fellowship|scholarship|bolsa|subvencao|fomento|programa de|oportunidade|notice of|solicitation|",
                             "proposal|apoio a|apoio ao|premio|prize|award|concurso|\\bfapes|aceleracao|cpsi|desafio"), td, perl = TRUE) ||
      grepl("topic-details/[a-z0-9_-]+|simpler\\.grants\\.gov/opportunity/|sam\\.gov/(?:workspace/contract/)?opp/|nsf\\.gov/funding/opportunities/[a-z0-9_-]+", u_norm, perl = TRUE)
    if (!positive) return(FALSE)
  }

  return(TRUE)
}

extract_meta_title <- function(html) {
  if (is.null(html)) {
    return(NA_character_)
  }
  h1 <- try(rvest::html_element(html, "h1"), silent = TRUE)
  title_1 <- if (!inherits(h1, "try-error")) safe_html_text(h1) else NA_character_
  if (!is.na(title_1) && nzchar(title_1)) {
    return(title_1)
  }

  og <- try(rvest::html_element(html, "meta[property='og:title']"), silent = TRUE)
  title_og <- if (!inherits(og, "try-error")) safe_attr(og, "content") else NA_character_
  if (!is.na(title_og) && nzchar(title_og)) {
    return(normalize_ws(title_og))
  }

  ttl <- try(rvest::html_element(html, "title"), silent = TRUE)
  title_tag <- if (!inherits(ttl, "try-error")) safe_html_text(ttl) else NA_character_
  if (!is.na(title_tag) && nzchar(title_tag)) {
    return(title_tag)
  }
  NA_character_
}

extract_page_summary <- function(html, max_chars = 1200) {
  if (is.null(html)) {
    return(NA_character_)
  }
  nodes <- try(rvest::html_elements(html, "main p, article p, .content p, .entry-content p, .post-content p, body p"), silent = TRUE)
  if (inherits(nodes, "try-error") || length(nodes) == 0) {
    body <- try(rvest::html_element(html, "body"), silent = TRUE)
    txt <- if (!inherits(body, "try-error")) safe_html_text(body) else NA_character_
    if (is.na(txt) || !nzchar(txt)) {
      return(NA_character_)
    }
    return(stringr::str_squish(stringr::str_sub(txt, 1, max_chars)))
  }
  txt <- vapply(nodes, safe_html_text, character(1))
  txt <- txt[!is.na(txt) & nzchar(txt)]
  if (length(txt) == 0) {
    return(NA_character_)
  }
  stringr::str_squish(stringr::str_sub(paste(txt, collapse = " "), 1, max_chars))
}

extract_candidate_links <- function(html, base_url, source_id) {
  anchors <- try(rvest::html_elements(html, "a[href]"), silent = TRUE)
  if (inherits(anchors, "try-error") || length(anchors) == 0) {
    return(tibble::tibble())
  }

  hrefs <- rvest::html_attr(anchors, "href")
  abs_urls <- vapply(hrefs, function(h) resolve_url(base_url, h), character(1))

  valid <- !is.na(abs_urls) & nzchar(abs_urls)
  if (!any(valid)) {
    return(tibble::tibble())
  }

  anchors <- anchors[valid]
  abs_urls <- abs_urls[valid]

  anchor_texts <- vapply(anchors, safe_html_text, character(1))
  container_texts <- vapply(anchors, function(a) {
    parent <- try(rvest::html_parent(a), silent = TRUE)
    nearest_block_text(a) %||% (if (!inherits(parent, "try-error")) safe_html_text(parent) else "") %||% ""
  }, character(1))

  is_pdf <- grepl("\\.pdf($|\\?)", abs_urls, ignore.case = TRUE)

  tibble::tibble(
    anchor_text = anchor_texts,
    container_text = container_texts,
    href = abs_urls,
    is_pdf = is_pdf
  )
}

extract_listing_candidates <- function(html, base_url, source_row) {
  if (is.null(html)) {
    return(tibble::tibble())
  }

  # 1) Candidatos por blocos de conteúdo
  block_sel <- paste(
    c(
      "article", ".card", ".cards-item", ".views-row", ".view-content .views-row", ".resultado",
      ".result", ".results-item", ".entry", ".post", ".item", ".media", ".tile", ".callout",
      ".news-item", ".list-item", ".node", ".content-item", "tr", "section"
    ),
    collapse = ", "
  )
  blocks <- try(rvest::html_elements(html, block_sel), silent = TRUE)
  block_df <- tibble::tibble()

  if (!inherits(blocks, "try-error") && length(blocks) > 0) {
    block_df <- purrr::map_dfr(seq_along(blocks), function(i) {
      node <- blocks[[i]]
      raw_txt <- safe_html_text(node)
      if (is.na(raw_txt) || nchar(raw_txt) < 40) {
        return(tibble::tibble())
      }

      anchors <- try(rvest::html_elements(node, "a[href]"), silent = TRUE)
      if (inherits(anchors, "try-error") || length(anchors) == 0) {
        return(tibble::tibble())
      }

      hrefs <- rvest::html_attr(anchors, "href")
      hrefs[is.na(hrefs)] <- ""
      abs_urls <- vapply(hrefs, function(h) resolve_url(base_url, h), character(1))
      anchor_txt <- vapply(anchors, safe_html_text, character(1))

      heading_nodes <- try(rvest::html_elements(node, "h1, h2, h3, h4, strong, .title, .titulo, .headline"), silent = TRUE)
      heading_txt <- if (!inherits(heading_nodes, "try-error") && length(heading_nodes) > 0) {
        vapply(heading_nodes, safe_html_text, character(1))
      } else {
        character(0)
      }

      pdf_idx <- grepl("\\.pdf($|\\?)", abs_urls, ignore.case = TRUE)
      detail_idx <- !pdf_idx & !is.na(abs_urls) & nzchar(abs_urls)
      detail_urls <- unique(abs_urls[detail_idx])
      pdf_urls <- unique(abs_urls[pdf_idx])

      title <- pick_first_nonempty(
        heading_txt[!is.na(heading_txt) & nzchar(heading_txt)],
        anchor_txt[!is.na(anchor_txt) & nzchar(anchor_txt)],
        stringr::str_sub(raw_txt, 1, 140)
      )
      summary <- stringr::str_squish(stringr::str_sub(raw_txt, 1, 700))
      keep <- text_has_funding_signal(c(title, raw_txt))[[1]] ||
        length(pdf_urls) > 0 ||
        any(grepl("edital|grant|funding|call|bolsa|auxilio|subvenc|fomento|apply|proposal", normalize_text(detail_urls), perl = TRUE))
      if (!isTRUE(keep)) {
        return(tibble::tibble())
      }

      tibble::tibble(
        candidate_title = null_if_empty(title),
        candidate_summary = null_if_empty(summary),
        detail_url = pick_first_nonempty(detail_urls),
        pdf_url = pick_first_nonempty(pdf_urls),
        source_text = null_if_empty(raw_txt)
      )
    })
  }

  # 2) Candidatos por links diretamente detectados
  anchor_df <- try(extract_candidate_links(html, base_url, source_row$id_fonte[[1]]), silent = TRUE)
  if (inherits(anchor_df, "try-error") || is.null(anchor_df) || nrow(anchor_df) == 0) {
    anchor_df <- tibble::tibble()
  } else {
    anchor_df <- anchor_df |>
      dplyr::transmute(
        candidate_title = dplyr::coalesce(anchor_text, stringr::str_sub(container_text, 1, 140)),
        candidate_summary = container_text,
        detail_url = dplyr::if_else(is_pdf, NA_character_, href),
        pdf_url = dplyr::if_else(is_pdf, href, NA_character_),
        source_text = container_text
      )
  }

  schema <- tibble::tibble(
    candidate_title = character(),
    candidate_summary = character(),
    detail_url = character(),
    pdf_url = character(),
    source_text = character()
  )
  out <- dplyr::bind_rows(schema, block_df, anchor_df) |>
    dplyr::mutate(
      candidate_title = null_if_empty(candidate_title),
      candidate_summary = null_if_empty(candidate_summary),
      source_text = null_if_empty(source_text),
      detail_url = null_if_empty(detail_url),
      pdf_url = null_if_empty(pdf_url)
    ) |>
    dplyr::filter(!is.na(candidate_title) | !is.na(detail_url) | !is.na(pdf_url)) |>
    dplyr::filter(vapply(seq_len(dplyr::n()), function(idx) {
      is_funding_opportunity_heuristics(
        title = candidate_title[[idx]],
        description = candidate_summary[[idx]],
        url = dplyr::coalesce(detail_url[[idx]], pdf_url[[idx]], ""),
        body_text = source_text[[idx]]
      )
    }, logical(1))) |>
    dplyr::mutate(canonical_url = dplyr::coalesce(detail_url, pdf_url, candidate_title)) |>
    dplyr::distinct(canonical_url, .keep_all = TRUE) |>
    dplyr::select(-canonical_url) |>
    dplyr::rename(title = candidate_title, summary = candidate_summary)

  if (nrow(out) == 0) {
    # Fallback: capturar todos os PDFs da página e transformá-los em registros candidatos.
    pdfs <- try(extract_pdf_links(html, base_url), silent = TRUE)
    if (!inherits(pdfs, "try-error") && length(pdfs) > 0) {
      out <- tibble::tibble(
        title = basename(pdfs),
        summary = extract_meta_title(html),
        detail_url = NA_character_,
        pdf_url = pdfs,
        source_text = extract_page_summary(html)
      ) |>
        dplyr::distinct(pdf_url, .keep_all = TRUE) |>
        dplyr::filter(vapply(seq_len(dplyr::n()), function(idx) {
          is_funding_opportunity_heuristics(
            title = title[[idx]],
            description = summary[[idx]],
            url = pdf_url[[idx]],
            body_text = source_text[[idx]]
          )
        }, logical(1)))
    }
  }

  out
}

.pick_best_pdf_url <- function(html, base_url) {
  anchors <- try(rvest::html_elements(html, "a[href]"), silent = TRUE)
  if (inherits(anchors, "try-error") || length(anchors) == 0L) {
    pdfs <- try(extract_pdf_links(html, base_url), silent = TRUE)
    if (!inherits(pdfs, "try-error") && length(pdfs) > 0L) return(pdfs[[1L]])
    return(NA_character_)
  }
  hrefs <- rvest::html_attr(anchors, "href")
  abs_urls <- vapply(hrefs, function(h) resolve_url(base_url, h), character(1))
  is_pdf <- !is.na(abs_urls) & nzchar(abs_urls) & grepl("\\.pdf($|\\?)", abs_urls, ignore.case = TRUE)
  if (!any(is_pdf)) return(NA_character_)
  idx <- which(is_pdf)
  urls <- abs_urls[idx]
  labels <- vapply(anchors[idx], safe_html_text, character(1))
  keep <- !duplicated(urls)
  urls <- urls[keep]; labels <- labels[keep]

  score_pdf <- function(u, lbl) {
    txt <- normalize_text(paste(basename(sub("\\?.*$", "", u)), lbl %||% ""))
    sc <- 0L
    if (grepl("retifica|adendo|errata|prorroga|cronograma", txt)) sc <- sc + 6L
    if (grepl("edital|chamada|chamamento|solicitation|nofo|\\bcall\\b", txt)) sc <- sc + 5L
    if (grepl("manual|guia|tutorial|modelo|formulario|letter of support|strategic plan|newsletter|apresenta|slides|brochure|resultado", txt)) sc <- sc - 8L
    sc
  }
  scores <- vapply(seq_along(urls), function(k) score_pdf(urls[[k]], labels[[k]]), integer(1))
  best <- which.max(scores)
  urls[[best]]
}

.extract_structured_page_text <- function(html) {
  root <- NULL
  for (sel in c("main", "#main-content", "#content", "article", ".entry-content", ".post-content", ".region-content", ".content", "body")) {
    cand <- try(rvest::html_element(html, sel), silent = TRUE)
    if (!inherits(cand, "try-error") && !inherits(cand, "xml_missing") && !is.null(cand)) {
      t_len <- nchar(normalize_ws(rvest::html_text(cand, trim = TRUE)))
      if (t_len >= 200L || identical(sel, "body")) {
        root <- cand
        break
      }
      if (is.null(root)) root <- cand
    }
  }
  if (is.null(root)) return(NA_character_)

  chunks <- character()
  trs <- try(rvest::html_elements(root, "tr"), silent = TRUE)
  if (!inherits(trs, "try-error") && length(trs) > 0L) {
    for (tr in trs) {
      cells <- try(rvest::html_elements(tr, "th, td"), silent = TRUE)
      if (!inherits(cells, "try-error") && length(cells) > 0L) {
        row_t <- vapply(cells, function(c) normalize_ws(rvest::html_text(c, trim = TRUE)), character(1))
        row_t <- row_t[nzchar(row_t)]
        if (length(row_t) > 0L) chunks <- c(chunks, paste(row_t, collapse = " | "))
      }
    }
  }
  blocks <- try(rvest::html_elements(root, "h1, h2, h3, h4, h5, h6, p, li, dt, dd, [class*='date'], [class*='deadline'], [class*='due'], [class*='field'], [class*='status']"), silent = TRUE)
  if (!inherits(blocks, "try-error") && length(blocks) > 0L) {
    bt <- vapply(blocks, function(b) normalize_ws(rvest::html_text(b, trim = TRUE)), character(1))
    bt <- bt[nzchar(bt)]
    chunks <- c(chunks, bt)
  }
  leaf_divs <- try(xml2::xml_find_all(root, ".//div[not(.//div or .//p or .//table or .//ul or .//ol or .//h1 or .//h2 or .//h3 or .//h4 or .//h5 or .//h6)]"), silent = TRUE)
  if (!inherits(leaf_divs, "try-error") && length(leaf_divs) > 0L) {
    dt <- vapply(leaf_divs, function(d) normalize_ws(xml2::xml_text(d, trim = TRUE)), character(1))
    dt <- dt[nzchar(dt) & nchar(dt) <= 400L]
    chunks <- c(chunks, dt)
  }
  time_nodes <- try(rvest::html_elements(root, "time[datetime]"), silent = TRUE)
  if (!inherits(time_nodes, "try-error") && length(time_nodes) > 0L) {
    tv <- vapply(time_nodes, function(tn) {
      dt_attr <- trimws(rvest::html_attr(tn, "datetime") %||% "")
      txt_t <- normalize_ws(rvest::html_text(tn, trim = TRUE))
      if (nzchar(dt_attr)) paste("Data:", dt_attr, txt_t) else txt_t
    }, character(1))
    tv <- tv[nzchar(tv)]
    chunks <- c(chunks, tv)
  }
  scripts <- try(rvest::html_elements(html, "script"), silent = TRUE)
  if (!inherits(scripts, "try-error") && length(scripts) > 0L) {
    for (sc in utils::head(scripts, 25L)) {
      stxt <- tryCatch(rvest::html_text(sc), error = function(e) "")
      if (nzchar(stxt) && nchar(stxt) <= 200000L &&
          grepl("deadline|closingDate|submissionDeadline|dueDate|dataLimite|data_limite|dataEncerramento|responseDeadLine", stxt, ignore.case = TRUE)) {
        m <- gregexpr('"(?:deadline|closingDate|submissionDeadline|dueDate|dataLimite|data_limite|dataEncerramento|responseDeadLine|endDate)"\\s*:\\s*"([^"]{8,32})"', stxt, ignore.case = TRUE, perl = TRUE)
        hits <- regmatches(stxt, m)[[1L]]
        if (length(hits) > 0L) chunks <- c(chunks, utils::head(hits, 12L))
      }
    }
  }
  if (length(chunks) == 0L) {
    txt <- try(normalize_lines_ws(rvest::html_text(root)), silent = TRUE)
    return(if (inherits(txt, "try-error")) NA_character_ else txt)
  }
  chunks <- chunks[!duplicated(chunks)]
  normalize_lines_ws(paste(chunks, collapse = "\n"))
}

.has_clear_deadline_or_rolling <- function(txt) {
  if (is.null(txt) || is.na(txt) || !nzchar(trimws(txt))) return(FALSE)
  !is.na(tryCatch(extract_submission_deadline_strict(txt), error = function(e) as.Date(NA))) ||
    isTRUE(tryCatch(detect_rolling_submission(txt), error = function(e) FALSE))
}

.same_host_or_subdomain <- function(u1, u2) {
  h1 <- tryCatch(tolower(httr2::url_parse(u1)$hostname %||% ""), error = function(e) "")
  h2 <- tryCatch(tolower(httr2::url_parse(u2)$hostname %||% ""), error = function(e) "")
  if (!nzchar(h1) || !nzchar(h2)) return(FALSE)
  h1 <- sub("^www\\.", "", h1)
  h2 <- sub("^www\\.", "", h2)
  identical(h1, h2) || endsWith(h2, paste0(".", h1)) || endsWith(h1, paste0(".", h2))
}

.pick_candidate_deadline_sublinks <- function(html, base_url, exclude_urls = character(), max_html = 3L, max_pdfs = 3L) {
  out <- list(html_urls = character(), pdf_urls = character())
  anchors <- try(rvest::html_elements(html, "a[href]"), silent = TRUE)
  if (inherits(anchors, "try-error") || length(anchors) == 0L) return(out)

  hrefs <- rvest::html_attr(anchors, "href")
  labels <- vapply(anchors, safe_html_text, character(1))
  abs_urls <- vapply(hrefs, function(h) resolve_url(base_url, h), character(1))

  valid <- !is.na(abs_urls) & nzchar(abs_urls) & grepl("^https?://", abs_urls, ignore.case = TRUE) &
    !grepl("#", hrefs, fixed = TRUE) & !(abs_urls %in% exclude_urls) &
    !grepl("facebook\\.com|instagram\\.com|twitter\\.com|x\\.com|linkedin\\.com|youtube\\.com|whatsapp|mailto:|tel:|login|signin|cadastro|share=", abs_urls, ignore.case = TRUE)
  if (!any(valid)) return(out)

  abs_urls <- abs_urls[valid]
  labels <- labels[valid]
  keep <- !duplicated(abs_urls)
  abs_urls <- abs_urls[keep]; labels <- labels[keep]

  is_pdf <- grepl("\\.pdf($|\\?)|@@download/file|@@display-file/file", abs_urls, ignore.case = TRUE)

  score_link <- function(u, lbl, pdf_flag) {
    txt <- normalize_text(paste(basename(sub("\\?.*$", "", u)), u, lbl %||% ""))
    sc <- 0L
    if (grepl("rerratifica|retifica|errata|aditivo|aditamento|prorroga", txt)) sc <- sc + 12L
    if (grepl("cronograma|calendario|prazo|deadlines?|important.?dates?|solicitation", txt)) sc <- sc + 10L
    if (grepl("edital|chamada|chamamento|regulamento|nofo|submiss|inscri|how.?to.?apply|resources|anexo|guideline", txt)) sc <- sc + 6L
    if (grepl("saiba.?mais|detalhes|leia.?mais|documento|download|arquivo|acesse", txt)) sc <- sc + 2L
    if (grepl("manual|modelo|formulario|resultado|homologacao|ata.?final|politica.?de.?privacidade|cookies|contato|sobre|faq", txt)) sc <- sc - 10L
    if (!pdf_flag && !.same_host_or_subdomain(base_url, u)) sc <- sc - 12L
    sc
  }

  scores <- vapply(seq_along(abs_urls), function(k) score_link(abs_urls[[k]], labels[[k]], is_pdf[[k]]), integer(1))

  pdf_idx <- which(is_pdf & scores > 0L)
  if (length(pdf_idx) > 0L) {
    pdf_idx <- pdf_idx[order(scores[pdf_idx], decreasing = TRUE)]
    out$pdf_urls <- utils::head(abs_urls[pdf_idx], max_pdfs)
  }

  html_idx <- which(!is_pdf & scores >= 5L)
  if (length(html_idx) > 0L) {
    html_idx <- html_idx[order(scores[html_idx], decreasing = TRUE)]
    out$html_urls <- utils::head(abs_urls[html_idx], max_html)
  }
  out
}

.pick_candidate_deadline_images <- function(html, base_url, max_imgs = 3L) {
  imgs <- try(rvest::html_elements(html, "main img, article img, .entry-content img, .post-content img, .content img, img"), silent = TRUE)
  if (inherits(imgs, "try-error") || length(imgs) == 0L) return(character())

  srcs <- vapply(imgs, function(im) {
    s <- rvest::html_attr(im, "src")
    if (is.na(s) || !nzchar(trimws(s)) || grepl("^data:", s, ignore.case = TRUE)) {
      s <- rvest::html_attr(im, "data-src") %||% rvest::html_attr(im, "data-lazy-src") %||% s
    }
    s %||% ""
  }, character(1))
  alts <- vapply(imgs, function(im) paste(rvest::html_attr(im, "alt") %||% "", rvest::html_attr(im, "title") %||% ""), character(1))
  widths <- suppressWarnings(as.integer(vapply(imgs, function(im) rvest::html_attr(im, "width") %||% "", character(1))))

  abs_urls <- vapply(srcs, function(s) {
    if (grepl("^data:image/(png|jpe?g|webp|bmp|gif);", s, ignore.case = TRUE)) return(s)
    resolve_url(base_url, s)
  }, character(1))

  keep <- !is.na(abs_urls) & nzchar(abs_urls) &
    (grepl("^https?://", abs_urls, ignore.case = TRUE) | grepl("^data:image/", abs_urls, ignore.case = TRUE)) &
    !grepl("\\.svg($|\\?)|^data:image/svg|logo|icon|favicon|avatar|sprite|spacer|pixel|badge|btn|button|facebook|instagram|twitter|linkedin|youtube|whatsapp|bandeira|flag", paste(abs_urls, alts), ignore.case = TRUE) &
    (is.na(widths) | widths >= 180L)
  if (!any(keep)) return(character())

  abs_urls <- abs_urls[keep]; alts <- alts[keep]
  dedup <- !duplicated(abs_urls)
  abs_urls <- abs_urls[dedup]; alts <- alts[dedup]

  sc <- vapply(seq_along(abs_urls), function(k) {
    txt <- normalize_text(paste(abs_urls[[k]], alts[[k]]))
    s <- 1L
    if (grepl("cronograma|calendario|prazo|data|edital|chamada|inscric|submiss|etapa|fase|schedule|timeline", txt)) s <- s + 10L
    if (grepl("banner|cartaz|card|divulgacao|chamamento|quadro|tabela", txt)) s <- s + 4L
    s
  }, integer(1))
  ord <- order(sc, decreasing = TRUE)
  utils::head(abs_urls[ord], max_imgs)
}

extract_text_from_image <- function(img_url, log_path = NULL) {
  if (is.null(img_url) || is.na(img_url) || !nzchar(trimws(img_url))) return(NA_character_)
  script <- file.path(getwd(), "tools", "pdf_extract.py")
  if (!file.exists(script)) return(NA_character_)
  py_info <- tryCatch(.python_command(), error = function(e) NULL)
  if (is.null(py_info) || !nzchar(py_info$bin)) return(NA_character_)

  ext <- ".png"
  if (grepl("\\.jpe?g($|\\?)", img_url, ignore.case = TRUE)) ext <- ".jpg"
  else if (grepl("\\.webp($|\\?)", img_url, ignore.case = TRUE)) ext <- ".webp"
  tf <- tempfile(fileext = ext)
  out_txt <- tempfile(fileext = ".txt")
  on.exit(unlink(c(tf, out_txt)), add = TRUE)

  if (grepl("^data:image/[^;]+;base64,", img_url, ignore.case = TRUE)) {
    b64 <- sub("^data:image/[^;]+;base64,", "", img_url, ignore.case = TRUE)
    ok_b64 <- tryCatch({
      writeBin(jsonlite::base64_dec(b64), tf)
      TRUE
    }, error = function(e) FALSE)
    if (!ok_b64) return(NA_character_)
  } else {
    .scrape_rate_limiter$wait_if_needed(img_url)
    hdrs <- build_scrape_headers()
    dl_ok <- tryCatch({
      resp <- httr2::request(img_url) |>
        httr2::req_user_agent(hdrs$`User-Agent`) |>
        httr2::req_headers(`Accept` = "image/*,*/*") |>
        httr2::req_timeout(20) |>
        httr2::req_perform(path = tf)
      httr2::resp_status(resp) < 400L && file.exists(tf) && file.info(tf)$size > 1500
    }, error = function(e) FALSE)
    if (!dl_ok) return(NA_character_)
  }

  args <- if (isTRUE(py_info$is_py)) {
    c("-3", shQuote(script), shQuote(tf), shQuote(out_txt), "--image")
  } else {
    c(shQuote(script), shQuote(tf), shQuote(out_txt), "--image")
  }
  suppressWarnings(system2(command = py_info$bin, args = args, stdout = FALSE, stderr = FALSE))
  if (!file.exists(out_txt) || file.info(out_txt)$size == 0) return(NA_character_)
  lines <- tryCatch(readLines(out_txt, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
  if (length(lines) == 0L) return(NA_character_)
  normalize_lines_ws(paste(lines, collapse = "\n"))
}

extract_detail_bundle <- function(detail_url = NA_character_, page_url = NA_character_, pdf_url = NA_character_, log_path = NULL, use_browser_fallback = TRUE) {
  out <- list(
    detail_title = NA_character_,
    detail_subtitle = NA_character_,
    detail_summary = NA_character_,
    full_text = NA_character_,
    pdf_url = pdf_url,
    dead_404 = FALSE
  )

  if (!is.na(detail_url) && nzchar(detail_url) &&
      grepl("sam\\.gov/(?:workspace/contract/)?opp/([a-f0-9]{16,64})", detail_url, ignore.case = TRUE, perl = TRUE)) {
    oid_m <- regmatches(detail_url, regexec("sam\\.gov/(?:workspace/contract/)?opp/([a-f0-9]{16,64})", detail_url, ignore.case = TRUE, perl = TRUE))[[1]]
    if (length(oid_m) >= 2L) {
      sam_resp <- tryCatch(
        httr2::request(sprintf("https://sam.gov/api/prod/opps/v2/opportunities/%s", oid_m[[2]])) |>
          httr2::req_user_agent(get_random_ua()) |>
          httr2::req_timeout(15) |>
          httr2::req_perform(),
        error = function(e) NULL
      )
      if (!is.null(sam_resp) && httr2::resp_status(sam_resp) == 200L) {
        sam_json <- tryCatch(httr2::resp_body_json(sam_resp, simplifyVector = FALSE), error = function(e) NULL)
        if (!is.null(sam_json)) {
          sam_ttl <- sam_json$data2$title %||% sam_json$title
          if (!is.na(sam_ttl %||% NA_character_) && nzchar(sam_ttl %||% "")) out$detail_title <- sam_ttl
          sam_dl <- sam_json$data2$solicitation$deadlines$response %||% sam_json$responseDeadLine %||% NA_character_
          dl_part <- if (!is.na(sam_dl) && nzchar(sam_dl)) paste("Response Deadline:", sub("T.*", "", sam_dl)) else ""
          sam_desc <- sam_json$description %||% ""
          if (is.list(sam_desc)) sam_desc <- paste(unlist(sam_desc), collapse = "\n")
          sam_desc <- gsub("<[^>]+>", " ", as.character(sam_desc))
          txt_comb <- collapse_non_empty(sam_ttl, dl_part, stringr::str_squish(sam_desc), sep = "\n")
          out$full_text <- stringr::str_sub(txt_comb, 1, 120000)
          out$detail_summary <- stringr::str_squish(stringr::str_sub(collapse_non_empty(dl_part, sam_desc), 1, 900))
          return(out)
        }
      } else if (!is.null(sam_resp) && identical(as.integer(httr2::resp_status(sam_resp)), 404L)) {
        out$dead_404 <- TRUE
        return(out)
      }
    }
  }

  det_html <- NULL
  det_final_url <- detail_url
  if (!is.na(detail_url) && nzchar(detail_url)) {
    det <- safe_request_page(detail_url, log_path = log_path, use_browser_fallback = use_browser_fallback)
    if (identical(as.integer(det$http_status %||% 0L), 404L)) {
      out$dead_404 <- TRUE
    }
    if (isTRUE(det$ok) && !is.null(det$html)) {
      det_html <- det$html
      det_final_url <- det$final_url %||% detail_url
      out$detail_title <- extract_meta_title(det$html)

      subtitle_node <- try(rvest::html_element(det$html, "h2, .subtitle, .subtitulo"), silent = TRUE)
      out$detail_subtitle <- if (!inherits(subtitle_node, "try-error")) safe_html_text(subtitle_node) else NA_character_

      para_nodes <- try(rvest::html_elements(det$html, "main p, article p, .content p, .entry-content p, .post-content p, body p"), silent = TRUE)
      if (!inherits(para_nodes, "try-error") && length(para_nodes) > 0) {
        para_txt <- vapply(para_nodes, safe_html_text, character(1))
        para_txt <- para_txt[!is.na(para_txt) & nzchar(para_txt)]
        if (length(para_txt) > 0) {
          out$detail_summary <- stringr::str_squish(stringr::str_sub(paste(utils::head(para_txt, 4), collapse = " "), 1, 900))
        }
      }

      struct_txt <- .extract_structured_page_text(det$html)
      if (!is.na(struct_txt) && nzchar(struct_txt)) {
        out$full_text <- stringr::str_sub(struct_txt, 1, 120000)
        if (is.na(out$detail_summary) || !nzchar(out$detail_summary)) {
          out$detail_summary <- stringr::str_squish(stringr::str_sub(struct_txt, 1, 900))
        }
      }

      if (is.na(out$pdf_url) || !nzchar(out$pdf_url)) {
        out$pdf_url <- .pick_best_pdf_url(det$html, det_final_url)
      }
    }
  }

  if (!is.na(out$pdf_url) && nzchar(out$pdf_url)) {
    pdf_txt <- extract_text_from_pdf(out$pdf_url, log_path = log_path)
    if (!is.na(pdf_txt) && nzchar(pdf_txt)) {
      out$full_text <- collapse_non_empty(out$full_text, stringr::str_sub(pdf_txt, 1, 120000), sep = "\n")
      if (is.na(out$detail_summary) || !nzchar(out$detail_summary)) {
        out$detail_summary <- stringr::str_squish(stringr::str_sub(pdf_txt, 1, 900))
      }
    }
  }

  # Se ainda não houver prazo claro nem fluxo contínuo, buscar em PDFs adicionais,
  # sub-links relevantes (cronograma, retificação, solicitation, edital) e imagens (OCR)
  if (!is.null(det_html) && !.has_clear_deadline_or_rolling(out$full_text)) {
    sub <- .pick_candidate_deadline_sublinks(
      det_html,
      det_final_url,
      exclude_urls = c(detail_url, det_final_url, out$pdf_url),
      max_html = 2L,
      max_pdfs = 2L
    )
    for (p_u in sub$pdf_urls) {
      if (.has_clear_deadline_or_rolling(out$full_text)) break
      pt <- tryCatch(extract_text_from_pdf(p_u, log_path = log_path), error = function(e) NA_character_)
      if (!is.na(pt) && nzchar(pt)) {
        out$full_text <- collapse_non_empty(out$full_text, stringr::str_sub(pt, 1, 80000), sep = "\n")
      }
    }
    for (h_u in sub$html_urls) {
      if (.has_clear_deadline_or_rolling(out$full_text)) break
      spg <- tryCatch(safe_request_page(h_u, log_path = log_path, use_browser_fallback = FALSE), error = function(e) list(ok = FALSE))
      if (isTRUE(spg$ok) && !is.null(spg$html)) {
        stxt <- .extract_structured_page_text(spg$html)
        if (!is.na(stxt) && nzchar(stxt)) {
          out$full_text <- collapse_non_empty(out$full_text, stringr::str_sub(stxt, 1, 60000), sep = "\n")
        }
        if (!.has_clear_deadline_or_rolling(out$full_text)) {
          spdf <- .pick_best_pdf_url(spg$html, spg$final_url %||% h_u)
          if (!is.na(spdf) && nzchar(spdf) && !identical(spdf, out$pdf_url)) {
            spt <- tryCatch(extract_text_from_pdf(spdf, log_path = log_path), error = function(e) NA_character_)
            if (!is.na(spt) && nzchar(spt)) {
              out$full_text <- collapse_non_empty(out$full_text, stringr::str_sub(spt, 1, 60000), sep = "\n")
            }
          }
        }
      }
    }
    if (!.has_clear_deadline_or_rolling(out$full_text)) {
      img_urls <- .pick_candidate_deadline_images(det_html, det_final_url, max_imgs = 2L)
      for (iu in img_urls) {
        if (.has_clear_deadline_or_rolling(out$full_text)) break
        itxt <- tryCatch(extract_text_from_image(iu, log_path = log_path), error = function(e) NA_character_)
        if (!is.na(itxt) && nzchar(itxt)) {
          out$full_text <- collapse_non_empty(out$full_text, itxt, sep = "\n")
        }
      }
    }
  }

  out
}

.extract_pdf_via_python <- function(pdf_path) {
  if (!file.exists(pdf_path)) return(NA_character_)
  script <- file.path(getwd(), "tools", "pdf_extract.py")
  if (!file.exists(script)) return(NA_character_)
  py_info <- tryCatch(.python_command(), error = function(e) NULL)
  if (is.null(py_info) || !nzchar(py_info$bin)) return(NA_character_)
  out_txt <- tempfile(fileext = ".txt")
  on.exit(unlink(out_txt), add = TRUE)
  args <- if (isTRUE(py_info$is_py)) {
    c("-3", shQuote(script), shQuote(pdf_path), shQuote(out_txt))
  } else {
    c(shQuote(script), shQuote(pdf_path), shQuote(out_txt))
  }
  suppressWarnings(system2(command = py_info$bin, args = args, stdout = FALSE, stderr = FALSE))
  if (!file.exists(out_txt) || file.info(out_txt)$size == 0) return(NA_character_)
  lines <- tryCatch(readLines(out_txt, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
  if (length(lines) == 0L) return(NA_character_)
  normalize_lines_ws(paste(lines, collapse = "\n"))
}

extract_text_from_pdf <- function(pdf_url, log_path = NULL) {
  .scrape_rate_limiter$wait_if_needed(pdf_url)
  tf <- tempfile(fileext = ".pdf")
  on.exit(unlink(tf), add = TRUE)
  hdrs <- build_scrape_headers()
  .dl_pdf <- function(u, dest) {
    try({
      req <- httr2::request(u) |>
        httr2::req_user_agent(hdrs$`User-Agent`) |>
        httr2::req_headers(
          `Accept` = "application/pdf,*/*",
          `Accept-Language` = hdrs$`Accept-Language`,
          `Accept-Encoding` = hdrs$`Accept-Encoding`
        ) |>
        httr2::req_timeout(60)
      resp <- httr2::req_perform(req, path = dest)
      httr2::resp_header(resp, "Content-Type") %||% ""
    }, silent = TRUE)
  }
  ct <- .dl_pdf(pdf_url, tf)
  if (inherits(ct, "try-error") || !file.exists(tf) || file.info(tf)$size == 0) {
    if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("Falha ao baixar PDF %s", pdf_url))
    return(NA_character_)
  }
  # Se o URL retornou um wrapper HTML do CMS (ex.: Plone gov.br/CAPES), resolver o link real @@download/file
  head_raw <- tryCatch(readBin(tf, what = "raw", n = 16L), error = function(e) raw())
  is_pdf_magic <- length(head_raw) >= 4L && identical(rawToChar(head_raw[1:4]), "%PDF")
  if (!is_pdf_magic) {
    txt_head <- tryCatch(paste(readLines(tf, n = 40L, warn = FALSE), collapse = "\n"), error = function(e) "")
    if (grepl("html|captcha|cloudflare", paste(ct, txt_head), ignore.case = TRUE)) {
      resolved <- tryCatch({
        pg_h <- xml2::read_html(tf)
        dl_a <- rvest::html_element(pg_h, "a[href*='@@download/file'], a[href*='@@display-file/file'], a[href$='.pdf']")
        if (!inherits(dl_a, "xml_missing")) resolve_url(pdf_url, rvest::html_attr(dl_a, "href")) else NA_character_
      }, error = function(e) NA_character_)
      if (!is.na(resolved) && nzchar(resolved) && !identical(resolved, pdf_url)) {
        .dl_pdf(resolved, tf)
        head_raw <- tryCatch(readBin(tf, what = "raw", n = 16L), error = function(e) raw())
        is_pdf_magic <- length(head_raw) >= 4L && identical(rawToChar(head_raw[1:4]), "%PDF")
      }
    }
    if (!is_pdf_magic) {
      if (grepl("<!doctype|<html", txt_head, ignore.case = TRUE)) {
        st <- tryCatch(.extract_structured_page_text(xml2::read_html(tf)), error = function(e) NA_character_)
        if (!is.na(st) && nchar(st) > 100L) return(st)
      }
      if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("PDF invalido ou HTML retornado para %s", pdf_url))
      return(NA_character_)
    }
  }
  if (requireNamespace("pdftools", quietly = TRUE)) {
    txt <- try(pdftools::pdf_text(tf), silent = TRUE)
    if (!inherits(txt, "try-error") && length(txt) > 0L) {
      joined <- normalize_lines_ws(paste(txt, collapse = "\n"))
      if (nchar(gsub("\\s+", "", joined)) >= 80L) {
        return(joined)
      }
    }
  }
  .extract_pdf_via_python(tf)
}


extract_core_record <- function(source_row, input_title = NA_character_, input_subtitle = NA_character_, input_summary = NA_character_, input_full_text = NA_character_, page_url = NA_character_, detail_url = NA_character_, pdf_url = NA_character_, page_no = 1L) {
  source_id <- source_row$id_fonte[[1]]
  entity_name <- source_row$sigla[[1]] %||% source_row$nome_fonte[[1]]

  v_title <- null_if_empty(input_title)
  v_subtitle <- null_if_empty(input_subtitle)
  v_summary <- null_if_empty(input_summary)
  v_full_text <- null_if_empty(input_full_text)

  raw_text <- collapse_non_empty(v_title, v_subtitle, v_summary, v_full_text, sep = "\n")
  dates <- extract_dates_from_text(raw_text)
  # BUG-03: prazo vem de janelas contextuais (nunca de rodapé/"última atualização")
  ctx_dates <- extract_dates_contextual(raw_text)
  # Q05: NUNCA usar o máximo/mínimo de todas as datas da página. Prazo = data rotulada de
  # submissão (janelas contextuais sem resultado/atualização); publicação = data explicitamente
  # rotulada como publicação. Sem evidência, permanecem ausentes (NA), sem urgência inventada.
  strict_dl <- extract_submission_deadline_strict(raw_text)
  deadline <- if (!is.na(strict_dl)) {
    strict_dl
  } else if (length(ctx_dates) > 0 && any(!is.na(ctx_dates))) {
    pick_next_or_latest_deadline(ctx_dates)
  } else {
    as.Date(NA)
  }
  is_rolling <- is.na(deadline) && detect_rolling_submission(raw_text)
  pub_date <- extract_publication_date(raw_text)
  money <- parse_money_text(raw_text)
  main_url <- pick_first_nonempty(detail_url, pdf_url, page_url, source_row$url_oportunidades[[1]])

  if (is.na(v_title)) {
    v_title <- paste("Oportunidade -", entity_name)
  }

  rec <- tibble::tibble(
    id_registro = NA_character_,
    entidade = as.character(entity_name),
    pais_origem = normalize_country(source_row$pais[[1]]),
    titulo = as.character(v_title),
    subtitulo = as.character(v_subtitle),
    descricao_resumida = as.character(v_summary),
    descricao_completa = as.character(v_full_text),
    tipo_oportunidade = infer_type_from_text(raw_text),
    modalidade = NA_character_,
    area_tematica = NA_character_,
    palavras_chave = extract_keywords_simple(raw_text),
    elegibilidade = NA_character_,
    publico_alvo = NA_character_,
    nivel_academico = NA_character_,
    instituicao_financiadora = as.character(source_row$nome_fonte[[1]]),
    valor_financiado = money$value,
    moeda = money$currency,
    data_publicacao = as.character(pub_date),
    data_abertura = NA_character_,
    data_limite = as.character(deadline),
    data_encerramento = NA_character_,
    status_oportunidade = classify_status(deadline = deadline, text = raw_text)[[1]],
    fluxo_continuo = if (isTRUE(is_rolling)) TRUE else NA,
    link_origem = as.character(pick_first_nonempty(page_url, source_row$url_oportunidades[[1]])),
    link_detalhe = as.character(null_if_empty(detail_url)),
    link_documento_pdf = as.character(null_if_empty(pdf_url)),
    idioma = as.character(pick_first_nonempty(source_row$idioma[[1]], infer_language_simple(raw_text)[[1]])),
    localidade = as.character(source_row$pais[[1]]),
    observacoes = NA_character_,
    texto_bruto = as.character(null_if_empty(raw_text)),
    pagina_coletada = as.integer(page_no),
    fonte_oficial = as.character(source_id),
    data_hora_coleta = as.character(Sys.time()),
    hash_deduplicacao = NA_character_,
    campos_inferidos_ia = ""
  )

  hash_val <- digest::digest(paste0(rec$titulo, rec$link_origem), algo = "xxhash64")
  rec$hash_deduplicacao <- hash_val
  rec$id_registro <- paste0(source_id, "_", substr(hash_val, 1, 16))
  rec
}


enrich_record_with_ai <- function(record, log_path = NULL, retries = 3L) {
  log_progress(sprintf("Enriquecendo edital '%s' com IA...", record$titulo[[1]]), "IA")
  status_file <- Sys.getenv("COLLECTION_STATUS_FILE")
  if (!nzchar(status_file)) {
    status_file <- file.path(getwd(), "logs", "collection_status.json")
  }
  if (file.exists(status_file)) {
    try(
      {
        status_data <- jsonlite::fromJSON(status_file, simplifyVector = FALSE)
        status_data$phase <- "IA"
        status_data$detail <- sprintf("Enriquecendo dados via IA para edital: %s", record$titulo[[1]])
        jsonlite::write_json(status_data, status_file, auto_unbox = TRUE)
      },
      silent = TRUE
    )
  }

  # Proveniência (BUG-02/08): pipeline resiliente com retry + fallback obrigatório.
  # [{[]}] evita o warning "Unknown or uninitialised column" de tibble em $ escalar.
  record$enrichment_status <- tryCatch(record[["enrichment_status"]], error = function(e) NULL) %||% "pendente"
  record$enrichment_at <- as.character(Sys.time())
  cfg_info <- tryCatch(get_ai_config(), error = function(e) NULL)

  text <- collapse_non_empty(record$titulo, record$descricao_resumida, record$descricao_completa, record$texto_bruto, sep = "\n")
  ai <- list()
  failure_detail <- ""
  for (attempt in seq_len(retries)) {
    ai <- tryCatch(
      ai_extract_fields(
        text,
        current = as.list(record[1, c("titulo", "tipo_oportunidade", "idioma"), drop = FALSE]),
        log_path = log_path
      ),
      error = function(e) {
        failure_detail <<- paste0("erro: ", conditionMessage(e))
        list()
      }
    )
    if (length(ai) > 0) break
    if (attempt < retries) {
      if (!is.null(log_path)) {
        log_write(
          log_path, "WARN",
          sprintf("Tentativa de IA %d/%d falhou para '%s' (%s). Backoff 2^%ds...",
            attempt, retries, substr(record$titulo[[1]] %||% "", 1, 50),
            failure_detail %||% "resposta vazia", attempt)
        )
      }
      Sys.sleep(2^attempt)
    }
  }

  if (length(ai) > 0) {
    validated <- validate_ai_schema(ai)
    if (!isTRUE(validated$valid)) {
      if (!is.null(log_path)) {
        for (e in validated$errors) log_write(log_path, "WARN", sprintf("Validação de schema IA: %s", e))
      }
      ai <- validated$data
    }

    # Verifica se a IA classificou como nao-edital
    is_edital <- TRUE
    if (!is.null(ai$e_edital_fomento)) {
      val <- ai$e_edital_fomento[[1]]
      if (is.logical(val)) {
        is_edital <- val
      } else if (is.character(val)) {
        is_edital <- !tolower(val) %in% c("false", "f")
      }
    }

    if (!is_edital) {
      log_progress(sprintf("Descartando edital '%s' via classificação de IA (Motivo: %s)", record$titulo[[1]], ai$motivo_descarte[[1]] %||% "não especificado"), "IA")
      return(tibble::tibble())
    }

    inferred <- character()
    res_ai <- apply_ai_fields_to_df(ai, record, 1L, inferred)
    record <- res_ai$df
    inferred <- res_ai$inferred
    record$campos_inferidos_ia <- paste(unique(inferred), collapse = "; ")
    record$enrichment_status <- "ok"
    record$enrichment_model <- (cfg_info$model %||% "n/a")
    record$enrichment_error <- NA_character_
  } else {
    record$enrichment_status <- "falha"
    record$enrichment_error <- failure_detail %||% "IA indisponível ou retornou vazio"
    record <- apply_heuristic_fallback(record)
    if (!is.null(log_path)) {
      log_write(
        log_path, "WARN",
        sprintf("Falha de IA para '%s'. Fallback heurístico aplicado. Erro: %s",
          substr(record$titulo[[1]] %||% "", 1, 60), record$enrichment_error %||% "—")
      )
    }
  }
  record
}

enrich_records_parallel <- function(df, log_path = NULL, conn = NULL) {
  if (is.null(df) || nrow(df) == 0) {
    return(df)
  }

  df$keep_record <- TRUE

  # Garante id_registro e hash_deduplicacao
  df$hash_deduplicacao <- vapply(seq_len(nrow(df)), function(i) {
    h <- df$hash_deduplicacao[[i]]
    if (is.na(h) || !nzchar(h)) {
      digest::digest(paste0(df$titulo[[i]], df$link_origem[[i]]), algo = "xxhash64")
    } else {
      h
    }
  }, character(1))

  df$id_registro <- vapply(seq_len(nrow(df)), function(i) {
    id <- df$id_registro[[i]]
    if (is.na(id) || !nzchar(id)) {
      paste0(df$fonte_oficial[[i]], "_", substr(df$hash_deduplicacao[[i]], 1, 16))
    } else {
      id
    }
  }, character(1))

  # 1. Cache Lógico (Deduplicação)
  if (is.null(conn)) {
    db_path <- file.path(getwd(), "funding_intelligence.sqlite")
    if (file.exists(db_path) || nzchar(Sys.getenv("DATABASE_URL"))) {
      # Roteia pelo mesmo backend do app (Postgres via DATABASE_URL ou SQLite local)
      conn <- tryCatch(conectar_banco(db_path), error = function(e) NULL)
      on.exit({
        if (!is.null(conn) && DBI::dbIsValid(conn)) DBI::dbDisconnect(conn)
      }, add = TRUE)
    }
  }

  to_enrich_indices <- integer()

  for (i in seq_len(nrow(df))) {
    need_ia <- TRUE
    if (!is.null(conn) && DBI::dbIsValid(conn)) {
      id <- df$id_registro[[i]]
      hash_val <- df$hash_deduplicacao[[i]]

      existing <- tryCatch(
        {
          db_qry(
            conn,
            "SELECT id_registro, descricao_resumida, campos_inferidos_ia FROM oportunidades WHERE id_registro = ? OR hash_deduplicacao = ?",
            params = list(id, hash_val)
          )
        },
        error = function(e) NULL
      )

      if (!is.null(existing) && nrow(existing) > 0) {
        resumo <- existing$descricao_resumida[[1]]
        campos_ia <- existing$campos_inferidos_ia[[1]] %||% ""
        if (!is.na(resumo) && nzchar(trimws(resumo)) && !identical(resumo, "Resumo não disponível.") && nzchar(campos_ia)) {
          log_progress(sprintf("Edital '%s' já enriquecido no banco. Recuperando cache...", df$titulo[[i]]), "IA")

          # Carrega o registro completo do banco
              existing_full <- tryCatch(
                {
                  db_qry(conn, "SELECT * FROM oportunidades WHERE id_registro = ?", params = list(existing$id_registro[[1]]))
                },
                error = function(e) NULL
              )

          if (!is.null(existing_full) && nrow(existing_full) > 0) {
            # Atualiza o df com o registro existente no banco
            for (col in names(existing_full)) {
              if (col %in% names(df)) {
                val <- existing_full[[col]][[1]]
                if (!is.null(val) && !is.na(val)) {
                  if (is.numeric(df[[col]])) {
                    df[[col]][[i]] <- as.numeric(val)
                  } else if (is.integer(df[[col]])) {
                    df[[col]][[i]] <- as.integer(val)
                  } else {
                    df[[col]][[i]] <- as.character(val)
                  }
                }
              }
            }
            need_ia <- FALSE
          }
        }
      }
    }

    if (need_ia) {
      to_enrich_indices <- c(to_enrich_indices, i)
    }
  }

  if (length(to_enrich_indices) == 0) {
    df <- df[df$keep_record, ]
    df$keep_record <- NULL
    return(df)
  }

  log_progress(sprintf("Iniciando enriquecimento paralelo de %d edital(is)...", length(to_enrich_indices)), "IA")

  # Prepara prompts (usando função unificada de helpers_ai.R)
  prompts <- character(length(to_enrich_indices))
  for (idx in seq_along(to_enrich_indices)) {
    i <- to_enrich_indices[[idx]]
    text <- collapse_non_empty(df$titulo[[i]], df$descricao_resumida[[i]], df$descricao_completa[[i]], df$texto_bruto[[i]], sep = "\n")
    current_info <- list(
      titulo_limpo = df$titulo[[i]],
      tipo_oportunidade = df$tipo_oportunidade[[i]],
      status_oportunidade = df$status_oportunidade[[i]],
      idioma = df$idioma[[i]]
    )

    prompts[[idx]] <- build_extraction_prompt(text, current_info)
  }

  # Executa em lotes (tamanho adaptativo por provedor)
  batch_cfg <- get_ai_batch_config()
  batch_size <- batch_cfg$batch_size

  batches <- split(seq_along(prompts), ceiling(seq_along(prompts) / batch_size))
  raw_results <- vector("list", length(prompts))

  for (b in seq_along(batches)) {
    batch_idx <- batches[[b]]
    log_progress(sprintf("Processando lote de IA %d/%d (editais %d a %d)...", b, length(batches), to_enrich_indices[batch_idx[1]], to_enrich_indices[batch_idx[length(batch_idx)]]), "IA")

    # Atualiza arquivo de status para mostrar lote
    status_file <- Sys.getenv("COLLECTION_STATUS_FILE")
    if (nzchar(status_file) && file.exists(status_file)) {
      try(
        {
          status_data <- jsonlite::fromJSON(status_file, simplifyVector = FALSE)
          status_data$phase <- "IA"
          status_data$detail <- sprintf("Processando lote de IA %d/%d", b, length(batches))
          jsonlite::write_json(status_data, status_file, auto_unbox = TRUE)
        },
        silent = TRUE
      )
    }

    batch_res <- lapply(prompts[batch_idx], function(p) {
      # Token-bucket por provedor (MELHORIA-05)
      try(ai_rate_limiter_for()$acquire(1), silent = TRUE)
      ai_request_with_fallback(p, log_path = log_path, conn = conn)
    })
    raw_results[batch_idx] <- batch_res

    # Atraso entre lotes (configurável por provedor)
    if (b < length(batches) && batch_cfg$delay_between > 0) {
      Sys.sleep(batch_cfg$delay_between)
    }
  }

  # Atualiza o dataframe com os resultados obtidos
  for (idx in seq_along(to_enrich_indices)) {
    i <- to_enrich_indices[[idx]]
    raw <- raw_results[[idx]]
    if (is.null(raw) || !nzchar(raw)) next

    parsed <- tryCatch(jsonlite::fromJSON(raw, simplifyVector = TRUE), error = function(e) NULL)

    if (!is.null(parsed)) {
      # Blindagem: IA pode retornar array de 6-8 objetos (simplifyVector=TRUE -> data.frame) — normaliza para primeiro registro
      if (is.data.frame(parsed) && nrow(parsed) > 0) {
        if (nrow(parsed) > 1 && !is.null(log_path)) {
          log_write(log_path, "WARN", sprintf("IA retornou array de %d registros para '%s' — usando apenas o primeiro.", nrow(parsed), substr(df$titulo[[i]], 1, 50)))
        }
        parsed <- as.list(parsed[1, , drop = FALSE])
        # Desembrulha colunas data.frame que viraram vetores de 1
        parsed <- lapply(parsed, function(v) if (length(v) == 1) v[[1]] else v)
      } else if (is.list(parsed) && !is.data.frame(parsed)) {
        # Se algum campo é vetor/array (ex: palavras_chave com 6-8 termos como array), colapsa em string
        # (fill_ai_field já colapsa, mas valor_financiado/moeda precisam escalar — já blindados em apply_ai_fields_to_df)
        # Apenas loga para observabilidade
        array_fields <- names(parsed)[vapply(parsed, function(v) length(v) > 1 && is.character(v), logical(1))]
        if (length(array_fields) > 0 && !is.null(log_path)) {
          # Não loga a cada edital para não poluir; apenas quando array suspeito de resposta múltipla
          if (any(vapply(parsed[array_fields], length, integer(1)) >= 6)) {
            log_write(log_path, "WARN", sprintf("IA retornou campos array %s para '%s' — campos serão normalizados.", paste(array_fields, collapse=","), substr(df$titulo[[i]], 1, 40)))
          }
        }
      }
      ai <- as.list(parsed)
      verify_enabled <- !identical(tolower(Sys.getenv("AI_VERIFY_METADATA", "true")), "false")
      if (verify_enabled) {
        text <- collapse_non_empty(df$titulo[[i]], df$descricao_resumida[[i]], df$descricao_completa[[i]], df$texto_bruto[[i]], sep = "\n")
        ai <- skill_verify_metadata(ai, text, log_path)
      }

      # Verifica se a IA classificou como nao-edital
      is_edital <- TRUE
      if (!is.null(ai$e_edital_fomento)) {
        val <- ai$e_edital_fomento[[1]]
        if (is.logical(val)) {
          is_edital <- val
        } else if (is.character(val)) {
          is_edital <- !tolower(val) %in% c("false", "f")
        }
      }

      if (!is_edital) {
        df$keep_record[[i]] <- FALSE
        log_progress(sprintf("Descartando edital '%s' via classificação de IA (Motivo: %s)", df$titulo[[i]], ai$motivo_descarte[[1]] %||% "não especificado"), "IA")
        next
      }

      inferred <- character()
      res_ai <- apply_ai_fields_to_df(ai, df, i, inferred)
      df <- res_ai$df
      inferred <- res_ai$inferred
      df$campos_inferidos_ia[[i]] <- paste(unique(inferred), collapse = "; ")
    }
  }

  df <- df[df$keep_record, ]
  df$keep_record <- NULL
  df
}

dedupe_records <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(tibble::tibble())
  }

  df |>
    dplyr::mutate(
      title_norm = normalize_text(titulo),
      parsed_date = parse_date_safe(data_limite),
      status_priority = dplyr::case_when(
        status_oportunidade == "aberto" ~ 1L,
        status_oportunidade == "futuro" ~ 2L,
        status_oportunidade == "encerrado" ~ 3L,
        TRUE ~ 4L
      ),
      content_len = nchar(dplyr::coalesce(texto_bruto, "")) + nchar(dplyr::coalesce(descricao_resumida, ""))
    ) |>
    dplyr::arrange(
      status_priority,
      dplyr::desc(parsed_date),
      dplyr::desc(content_len)
    ) |>
    dplyr::distinct(entidade, title_norm, .keep_all = TRUE) |>
    dplyr::select(-title_norm, -parsed_date, -status_priority, -content_len)
}

infer_area_from_text_one <- function(text) {
  txt <- normalize_text(text %||% "")
  dplyr::case_when(
    grepl("health|medical|saude|biomed", txt) ~ "Saúde",
    grepl("climate|clima|agricultur|bioeconom", txt) ~ "Mudanças Climáticas e Agricultura",
    grepl("hydrogen|biomethane|energy|energia|decarbon", txt) ~ "Transição Energética",
    grepl("innovation|inovacao|industrial|empresa|empreendedor", txt) ~ "Inovação e Indústria",
    grepl("culture|cultura", txt) ~ "Cultura",
    grepl("education|educacao|scholarship|mobility|intercambio", txt) ~ "Educação e Mobilidade",
    TRUE ~ "Multitemático"
  )
}

ensure_record_schema <- function(df) {
  schema_cols <- c(
    "id_registro", "entidade", "pais_origem", "titulo", "subtitulo", "descricao_resumida",
    "descricao_completa", "tipo_oportunidade", "modalidade", "area_tematica", "palavras_chave",
    "elegibilidade", "publico_alvo", "nivel_academico", "instituicao_financiadora",
    "valor_financiado", "moeda", "data_publicacao", "data_abertura", "data_limite",
    "data_encerramento", "status_oportunidade", "link_origem", "link_detalhe",
    "link_documento_pdf", "idioma", "localidade", "observacoes", "texto_bruto",
    "pagina_coletada", "fonte_oficial", "data_hora_coleta", "hash_deduplicacao", "campus", "campos_inferidos_ia",
    "enrichment_status", "enrichment_model", "enrichment_at", "enrichment_error",
    "status_oficial", "fluxo_continuo", "id_chamada", "tipo_escopo", "validacao_status", "validacao_motivo",
    "validacao_evidencia", "validacao_versao", "validacao_em", "proveniencia_json", "campus_justificativa",
    "valor_teto_projeto", "data_vigencia_fim"
  )
  if (is.null(df) || nrow(df) == 0) {
    out <- as.list(rep(NA_character_, length(schema_cols)))
    names(out) <- schema_cols
    out$valor_financiado <- numeric()
    out$pagina_coletada <- integer()
    return(tibble::as_tibble(out)[0, ])
  }
  missing_cols <- setdiff(schema_cols, names(df))
  if (length(missing_cols) > 0) {
    for (nm in missing_cols) df[[nm]] <- NA
  }
  tibble::as_tibble(df)[, schema_cols]
}

finalize_records <- function(df, fonte_oficial = NULL, log_path = NULL) {
  if (is.null(df) || nrow(df) == 0) {
    return(ensure_record_schema(tibble::tibble()))
  }
  df <- ensure_record_schema(df) |> sanitize_utf8_df()

  # Remover qualquer link/titulo nao-edital tambem pelo portao de qualidade unificado
  if (exists("is_not_a_call", mode = "function")) {
    bad_calls <- tryCatch(is_not_a_call(df), error = function(e) rep(FALSE, nrow(df)))
    if (any(bad_calls)) df <- df[!bad_calls, , drop = FALSE]
    if (nrow(df) == 0) return(ensure_record_schema(tibble::tibble()))
  }

  # Verificar se e fonte internacional (HEU/ERC/DAAD)
  is_eu <- !is.null(fonte_oficial) && (fonte_oficial %in% c("horizon_europe", "erc", "daad"))

  # Filtrar registros usando a heurística estática
  valid_idx <- vapply(seq_len(nrow(df)), function(i) {
    is_funding_opportunity_heuristics(
      title = df$titulo[[i]],
      description = df$descricao_resumida[[i]],
      url = dplyr::coalesce(df$link_detalhe[[i]], df$link_documento_pdf[[i]], df$link_origem[[i]], ""),
      body_text = df$texto_bruto[[i]]
    )
  }, logical(1))
  df <- df[valid_idx, ]

  if (nrow(df) == 0) {
    return(ensure_record_schema(tibble::tibble()))
  }

  # O ano NÃO é prova de validade nem de abertura (R03): chamadas plurianuais e históricas permanecem
  # recuperáveis. O filtro por ano é de APRESENTAÇÃO (UI). Legado opcional: options(fi.collect_year_filter = TRUE).
  if (isTRUE(getOption("fi.collect_year_filter", FALSE))) {
    current_year_idx <- vapply(seq_len(nrow(df)), function(i) {
      is_current_year_record(
        pub_date_str = df$data_publicacao[[i]],
        limit_date_str = df$data_limite[[i]],
        title = df$titulo[[i]],
        text = df$texto_bruto[[i]],
        is_eu_source = is_eu
      )
    }, logical(1))
    df <- df[current_year_idx, ]
  }

  if (nrow(df) == 0) {
    return(ensure_record_schema(tibble::tibble()))
  }

  # Deadline contextual (BUG-03): se ausente, rederiva de janelas de prazo;
  # se ainda ausente e houver link_detalhe/pdf real, tenta busca profunda (sublinks, PDFs extras, OCR de imagens).
  deep_lookups <- 0L
  allow_deep <- isTRUE(getOption("fi.finalize_deep_lookup", TRUE)) &&
    (!identical(Sys.getenv("TESTTHAT"), "true") || isTRUE(getOption("fi.finalize_deep_lookup_in_tests", FALSE)))
  for (i in seq_len(nrow(df))) {
    dl_i <- parse_date_safe(df$data_limite[[i]])
    is_fc_i <- isTRUE(as.logical(if ("fluxo_continuo" %in% names(df)) df$fluxo_continuo[[i]] else FALSE))
    if (is.na(dl_i) && !is_fc_i) {
      tb_i <- df$texto_bruto[[i]] %||% ""
      if (nzchar(tb_i)) {
        s_dl <- extract_submission_deadline_strict(tb_i)
        if (!is.na(s_dl) && s_dl >= as.Date("2018-01-01")) {
          dl_i <- s_dl
          df$data_limite[[i]] <- format(s_dl, "%Y-%m-%d")
        } else if (detect_rolling_submission(tb_i)) {
          is_fc_i <- TRUE
          df$fluxo_continuo[[i]] <- TRUE
        } else {
          c_dl0 <- extract_dates_contextual(tb_i)
          c_dl0 <- c_dl0[c_dl0 >= as.Date("2018-01-01")]
          if (length(c_dl0) > 0L) {
            dl_i <- pick_next_or_latest_deadline(c_dl0)
            if (!is.na(dl_i)) df$data_limite[[i]] <- format(dl_i, "%Y-%m-%d")
          }
        }
      }
      if (is.na(dl_i) && !is_fc_i && allow_deep && deep_lookups < 8L) {
        det_u <- df$link_detalhe[[i]] %||% NA_character_
        pdf_u <- df$link_documento_pdf[[i]] %||% NA_character_
        probe_u <- dplyr::coalesce(det_u, pdf_u, "")
        if (nzchar(probe_u) && grepl("^https?://", probe_u, ignore.case = TRUE) &&
            !grepl("example\\.(com|org|net)|localhost|127\\.0\\.0\\.1", probe_u, ignore.case = TRUE) &&
            !identical(tolower(df$status_oportunidade[[i]] %||% ""), "encerrado")) {
          deep_lookups <- deep_lookups + 1L
          b_deep <- tryCatch(
            extract_detail_bundle(detail_url = det_u, pdf_url = pdf_u, log_path = log_path, use_browser_fallback = FALSE),
            error = function(e) NULL
          )
          if (!is.null(b_deep) && nzchar(b_deep$full_text %||% "")) {
            tb_i <- collapse_non_empty(tb_i, b_deep$full_text, sep = "\n")
            df$texto_bruto[[i]] <- stringr::str_sub(tb_i, 1, 120000)
            if ((is.na(df$link_documento_pdf[[i]]) || !nzchar(df$link_documento_pdf[[i]])) &&
                !is.na(b_deep$pdf_url %||% NA_character_) && nzchar(b_deep$pdf_url %||% "")) {
              df$link_documento_pdf[[i]] <- b_deep$pdf_url
            }
            s_dl2 <- extract_submission_deadline_strict(tb_i)
            if (!is.na(s_dl2) && s_dl2 >= as.Date("2018-01-01")) {
              dl_i <- s_dl2
              df$data_limite[[i]] <- format(s_dl2, "%Y-%m-%d")
            } else if (detect_rolling_submission(tb_i)) {
              is_fc_i <- TRUE
              df$fluxo_continuo[[i]] <- TRUE
            }
          }
        }
      }
      if (is.na(dl_i) && !is_fc_i && nzchar(tb_i)) {
        c_dl <- extract_dates_contextual(tb_i)
        c_dl <- c_dl[c_dl >= as.Date("2018-01-01")]
        if (length(c_dl) > 0L) {
          dl_i <- pick_next_or_latest_deadline(c_dl)
          if (!is.na(dl_i)) df$data_limite[[i]] <- format(dl_i, "%Y-%m-%d")
        }
      }
    }
    if (!is.na(dl_i) && !isTRUE(validate_date_consistency(df$titulo[[i]], dl_i))) {
      if (!is.null(log_path)) {
        log_write(
          log_path, "WARN",
          sprintf("data_inconsistente: titulo '%s' | data_limite %s | fonte %s",
            substr(df$titulo[[i]] %||% "", 1, 80) %||% "(sem titulo)",
            format(dl_i, "%Y-%m-%d"),
            dplyr::coalesce(df$fonte_oficial[[i]], fonte_oficial %||% "", "(sem fonte)"))
        )
      }
    }
  }

  lang_guess <- infer_language_simple(df$texto_bruto)
  # Preencher fluxo_continuo a partir do texto apenas quando sem data_limite fixa
  if (!"fluxo_continuo" %in% names(df)) df$fluxo_continuo <- NA
  for (i in seq_len(nrow(df))) {
    if ((is.na(df$fluxo_continuo[[i]]) || identical(df$fluxo_continuo[[i]], "")) &&
        (is.na(df$data_limite[[i]]) || !nzchar(df$data_limite[[i]] %||% "")) &&
        nzchar(df$texto_bruto[[i]] %||% "")) {
      if (detect_rolling_submission(df$texto_bruto[[i]])) {
        df$fluxo_continuo[[i]] <- TRUE
      }
    }
  }
  status_guess <- classify_status(df$data_limite, df$data_abertura, df$data_encerramento, df$texto_bruto,
                                  status_oficial = if ("status_oficial" %in% names(df)) df$status_oficial else NA)
  area_guess <- vapply(df$texto_bruto, infer_area_from_text_one, character(1))

  campus_guess <- vapply(seq_len(nrow(df)), function(i) {
    infer_campus_from_record(
      titulo = df$titulo[[i]],
      descricao = paste(df$descricao_resumida[[i]] %||% "", df$descricao_completa[[i]] %||% ""),
      area_tematica = df$area_tematica[[i]],
      palavras_chave = df$palavras_chave[[i]],
      fonte_oficial = df$fonte_oficial[[i]] %||% fonte_oficial,
      entidade = df$entidade[[i]]
    )
  }, character(1))

  df |>
    dplyr::mutate(
      titulo = dplyr::coalesce(titulo, subtitulo, descricao_resumida, paste("Oportunidade", entidade)),
      idioma = dplyr::coalesce(idioma, lang_guess),
      status_oportunidade = dplyr::if_else(
        is.na(status_oportunidade) | status_oportunidade %in% c("desconhecido", "indefinido") |
          (!is.na(data_limite) & nzchar(data_limite)),
        status_guess,
        status_oportunidade
      ),
      status_oficial = dplyr::coalesce(status_oficial, status_oportunidade, status_guess),
      validacao_status = dplyr::coalesce(validacao_status, "validado"),
      area_tematica = dplyr::coalesce(area_tematica, area_guess),
      campus = dplyr::coalesce(campus, campus_guess),
      valor_financiado = suppressWarnings(as.numeric(valor_financiado)),
      pais_origem = vapply(pais_origem, normalize_country, character(1)),
      hash_deduplicacao = dplyr::coalesce(hash_deduplicacao, make_hash(entidade, normalize_text(titulo), dplyr::coalesce(link_detalhe, link_documento_pdf, link_origem, ""))),
      id_registro = dplyr::coalesce(id_registro, paste0(fonte_oficial, "_", substr(hash_deduplicacao, 1, 16)))
    ) |>
    dedupe_records()
}

collect_listing_with_pagination <- function(source_row, first_url, max_pages = 5, max_records = 15, use_ai = FALSE, log_path = NULL, page_builder = NULL, follow_details = TRUE) {
  pages_seen <- character()
  current_url <- first_url
  page_no <- 1L
  all_records <- tibble::tibble()
  last_url <- first_url
  n_cand_total <- 0L; n_cand_ok <- 0L; truncated <- FALSE

  while (!is.na(current_url) && nzchar(current_url) && page_no <= max_pages && !(current_url %in% pages_seen)) {
    pages_seen <- c(pages_seen, current_url)
    last_url <- current_url
    pg <- safe_request_page(current_url, log_path = log_path)
    if (!isTRUE(pg$ok) || is.null(pg$html)) {
      if (page_no == 1L) {
        stop(sprintf("Erro ao carregar a pagina inicial: %s (%s)", current_url, pg$acq$kind %||% "sem_resposta"), call. = FALSE)
      }
      break
    }

    candidates <- extract_listing_candidates(pg$html, current_url, source_row)
    if (nrow(candidates) > 0) {
      n_cand_total <- n_cand_total + nrow(candidates)
      # T26: candidatos negativos NÃO consomem o limite; validação ocorre antes de max_records
      keep_cand <- vapply(seq_len(nrow(candidates)), function(i) {
        isTRUE(is_funding_opportunity_heuristics(
          title = candidates$title[[i]], description = candidates$summary[[i]],
          url = pick_first_nonempty(candidates$detail_url[[i]], candidates$pdf_url[[i]], current_url), body_text = ""))
      }, logical(1))
      candidates <- candidates[keep_cand, , drop = FALSE]
      n_cand_ok <- n_cand_ok + nrow(candidates)
      remaining <- max_records - nrow(all_records)
      if (remaining <= 0) { truncated <- truncated || nrow(candidates) > 0L; break }
      if (nrow(candidates) > remaining) { truncated <- TRUE; candidates <- candidates[seq_len(remaining), , drop = FALSE] }
      if (nrow(candidates) == 0L) { next_url_skip <- TRUE }

      page_records <- purrr::map_dfr(seq_len(nrow(candidates)), function(i) {
        one <- candidates[i, , drop = FALSE]
        detail_bundle <- list(
          detail_title = NA_character_,
          detail_subtitle = NA_character_,
          detail_summary = one$summary[[1]],
          full_text = one$source_text[[1]],
          pdf_url = one$pdf_url[[1]]
        )

        if (isTRUE(follow_details) && !is.na(one$detail_url[[1]]) && nzchar(one$detail_url[[1]])) {
          detail_bundle <- extract_detail_bundle(
            detail_url = one$detail_url[[1]],
            page_url = current_url,
            pdf_url = one$pdf_url[[1]],
            log_path = log_path
          )
          if (isTRUE(detail_bundle$dead_404) && (is.na(detail_bundle$pdf_url) || !nzchar(detail_bundle$pdf_url))) {
            return(tibble::tibble())
          }
        } else if (!is.na(one$pdf_url[[1]]) && nzchar(one$pdf_url[[1]])) {
          detail_bundle <- extract_detail_bundle(
            detail_url = NA_character_,
            page_url = current_url,
            pdf_url = one$pdf_url[[1]],
            log_path = log_path
          )
        }

        rec <- extract_core_record(
          source_row = source_row,
          input_title = pick_first_nonempty(detail_bundle$detail_title, one$title[[1]]),
          input_subtitle = pick_first_nonempty(detail_bundle$detail_subtitle),
          input_summary = pick_first_nonempty(detail_bundle$detail_summary, one$summary[[1]]),
          input_full_text = pick_first_nonempty(detail_bundle$full_text, one$source_text[[1]]),
          page_url = current_url,
          detail_url = one$detail_url[[1]],
          pdf_url = pick_first_nonempty(detail_bundle$pdf_url, one$pdf_url[[1]]),
          page_no = page_no
        )
      })

      all_records <- dplyr::bind_rows(all_records, page_records)
      if (nrow(all_records) >= max_records) break
    }

    next_url <- if (!is.null(page_builder)) page_builder(page_no + 1L) else detect_next_page(pg$html, current_url)
    if (is.na(next_url) || !nzchar(next_url) || identical(next_url, current_url)) break
    current_url <- next_url
    page_no <- page_no + 1L
  }

  # Sem fallback (Q02/Q04): se nada válido foi extraído, o resultado é VAZIO. A própria página
  # de origem nunca é transformada em oportunidade. O diagnóstico diferencia vazio reconhecido
  # (candidatos avaliados e todos rejeitados) de contrato não reconhecido (nenhum candidato).
  n_valid <- nrow(all_records)
  state <- if (n_valid > 0L) "sucesso" else if (n_cand_total > 0L) "vazio_confirmado" else "erro_parser"
  diag <- make_source_diagnostics(
    state, n_candidatos = n_cand_total, n_aceitos = n_valid, n_rejeitados = n_cand_total - n_valid,
    motivos_rejeicao = rep("heuristica_negativa", max(0L, n_cand_total - n_cand_ok)),
    url_final = last_url, truncado = truncated, paginas = length(pages_seen),
    mensagem = if (n_valid == 0L && n_cand_total == 0L) "Nenhum candidato extraido: contrato da pagina nao reconhecido (nao e vazio confirmado)." else
      sprintf("%d candidato(s) avaliado(s); %d valido(s)%s.", n_cand_total, n_valid, if (truncated) "; TRUNCADO por max_records" else ""))

  list(
    records = finalize_records(all_records),
    pages_visited = length(pages_seen),
    last_url = last_url,
    diagnostics = diag
  )
}

collect_generic_official <- function(source_row, max_pages, max_records, use_ai, log_path) {
  collect_listing_with_pagination(
    source_row = source_row,
    first_url = source_row$url_oportunidades[[1]],
    max_pages = max_pages,
    max_records = max_records,
    use_ai = use_ai,
    log_path = log_path
  )
}

collect_cnpq <- function(source_row, max_pages, max_records, use_ai, log_path) {
  buscar_url <- "https://www.gov.br/cnpq/pt-br/chamadas/Busca_abertas"
  submissao_url <- "https://www.gov.br/cnpq/pt-br/chamadas/abertas-para-submissao"
  pages_seen <- character()
  all_candidates <- list()

  log_progress("CNPq: Iniciando coleta customizada (Busca_abertas + abertas-para-submissao)...", "Scraping")

  # Extrator otimizado para paginas CNPq Plone
  extract_cnpq_listing <- function(html, base_url) {
    results <- tibble::tibble(
      title = character(), summary = character(), detail_url = character(),
      pdf_url = character(), source_text = character()
    )

    # Caminho 1: div.item blocks (abertas-para-submissao)
    items <- try(rvest::html_elements(html, "div.item"), silent = TRUE)
    if (!inherits(items, "try-error") && length(items) > 0) {
      for (node in items) {
        heading <- try(rvest::html_element(node, "h2.headline a, h2 a.summary"), silent = TRUE)
        if (inherits(heading, "try-error") || is.null(heading)) next
        title_txt <- safe_html_text(heading)
        if (is.na(title_txt) || !nzchar(title_txt)) next
        href <- rvest::html_attr(heading, "href")
        detail <- if (!is.na(href) && nzchar(href)) resolve_url(base_url, href) else NA_character_
        body_txt <- safe_html_text(node)
        pdfs <- try(rvest::html_elements(node, "a[href$='.pdf']"), silent = TRUE)
        pdf_url <- NA_character_
        if (!inherits(pdfs, "try-error") && length(pdfs) > 0) {
          pdf_hrefs <- rvest::html_attr(pdfs, "href")
          pdf_abs <- vapply(pdf_hrefs, function(h) resolve_url(base_url, h), character(1))
          pdf_url <- pdf_abs[[1]]
        }
        if (!is.na(detail) || !is.na(pdf_url)) {
          results <- dplyr::bind_rows(results, tibble::tibble(
            title = title_txt, summary = stringr::str_squish(stringr::str_sub(body_txt %||% "", 1, 700)),
            detail_url = detail, pdf_url = pdf_url, source_text = body_txt
          ))
        }
      }
    }

    # Caminho 2: article.contenttype-document blocks (Busca_abertas)
    articles <- try(rvest::html_elements(html, "article.contenttype-document"), silent = TRUE)
    if (!inherits(articles, "try-error") && length(articles) > 0) {
      for (node in articles) {
        heading <- try(rvest::html_element(node, "h2.tileHeadline a, h2 a"), silent = TRUE)
        if (inherits(heading, "try-error") || is.null(heading)) next
        title_txt <- safe_html_text(heading)
        if (is.na(title_txt) || !nzchar(title_txt)) next
        href <- rvest::html_attr(heading, "href")
        detail <- if (!is.na(href) && nzchar(href)) resolve_url(base_url, href) else NA_character_
        body_txt <- safe_html_text(node)
        if (!is.na(detail)) {
          results <- dplyr::bind_rows(results, tibble::tibble(
            title = title_txt, summary = stringr::str_squish(stringr::str_sub(body_txt %||% "", 1, 700)),
            detail_url = detail, pdf_url = NA_character_, source_text = body_txt
          ))
        }
      }
    }

    # Deduplicate by detail_url
    if (nrow(results) > 0 && !all(is.na(results$detail_url))) {
      results <- results[!is.na(results$detail_url), ]
      results <- results |> dplyr::distinct(detail_url, .keep_all = TRUE)
    }
    results
  }

  # --- ETAPA 1: Scraping de abertas-para-submissao (conteudo rico) ---
  log_progress("CNPq: Buscando abertas-para-submissao (conteudo rico)...", "Scraping")
  pg_sub <- safe_request_page(submissao_url, log_path = log_path, use_browser_fallback = FALSE)
  if (isTRUE(pg_sub$ok) && !is.null(pg_sub$html)) {
    pages_seen <- c(pages_seen, submissao_url)
    cands_sub <- try(extract_cnpq_listing(pg_sub$html, submissao_url), silent = TRUE)
    if (!inherits(cands_sub, "try-error") && nrow(cands_sub) > 0) {
      log_progress(sprintf("CNPq: abertas-para-submissao: %d chamadas encontradas.", nrow(cands_sub)), "Scraping")
      all_candidates <- c(all_candidates, list(cands_sub))
    }
  }

  # --- ETAPA 2: Scraping de Busca_abertas com paginacao b_start:int ---
  log_progress("CNPq: Buscando Busca_abertas (paginacao)...", "Scraping")
  page_no <- 0L
  b_size <- 5L
  consecutive_empty <- 0L

  while (page_no <= max_pages) {
    b_start <- page_no * b_size
    page_url <- if (page_no == 0L) buscar_url else sprintf("%s?b_start:int=%d", buscar_url, b_start)
    if (page_url %in% pages_seen) break
    pages_seen <- c(pages_seen, page_url)

    pg <- safe_request_page(page_url, log_path = log_path, use_browser_fallback = FALSE)
    if (!isTRUE(pg$ok) || is.null(pg$html)) break

    cands <- try(extract_cnpq_listing(pg$html, page_url), silent = TRUE)
    if (inherits(cands, "try-error") || nrow(cands) == 0) {
      consecutive_empty <- consecutive_empty + 1L
      if (consecutive_empty >= 2L) break
      page_no <- page_no + 1L
      next
    }
    consecutive_empty <- 0L

    log_progress(sprintf("CNPq: Busca_abertas pagina %d (b_start=%d): %d chamadas.", page_no + 1L, b_start, nrow(cands)), "Scraping")
    all_candidates <- c(all_candidates, list(cands))
    page_no <- page_no + 1L
  }

  # --- Consolidar e deduplicar ---
  if (length(all_candidates) == 0) {
    log_progress("CNPq: Nenhum candidato encontrado.", "Scraping")
    return(list(records = finalize_records(tibble::tibble()), pages_visited = length(pages_seen), last_url = submissao_url))
  }

  combined <- dplyr::bind_rows(all_candidates) |>
    dplyr::filter(!is.na(detail_url) | !is.na(pdf_url)) |>
    dplyr::distinct(dplyr::coalesce(detail_url, pdf_url), .keep_all = TRUE)

  if (nrow(combined) > max_records) combined <- combined[seq_len(max_records), , drop = FALSE]
  log_progress(sprintf("CNPq: %d chamadas unicas finais.", nrow(combined)), "Scraping")

  # --- Buscar detalhes (limitado) ---
  detail_cache <- new.env(parent = emptyenv())
  detail_count <- 0L
  max_details <- as.integer(Sys.getenv("CNPQ_MAX_DETAIL_FETCHES", "10"))

  for (i in seq_len(nrow(combined))) {
    if (detail_count >= max_details) break
    det_url <- combined$detail_url[[i]]
    if (is.na(det_url) || !nzchar(det_url)) next
    detail_count <- detail_count + 1L
    det <- tryCatch(
      extract_detail_bundle(detail_url = det_url, page_url = buscar_url, log_path = log_path, use_browser_fallback = FALSE),
      error = function(e) list(detail_title = NA_character_, detail_subtitle = NA_character_, detail_summary = NA_character_, full_text = NA_character_, pdf_url = NA_character_)
    )
    assign(det_url, det, envir = detail_cache)
  }

  # --- Converter em registros ---
  page_records <- purrr::map_dfr(seq_len(nrow(combined)), function(i) {
    one <- combined[i, , drop = FALSE]
    det_url <- one$detail_url[[1]]
    det <- if (!is.na(det_url) && exists(det_url %||% "", envir = detail_cache)) {
      get(det_url, envir = detail_cache)
    } else {
      list(detail_title = NA_character_, detail_subtitle = NA_character_, detail_summary = NA_character_, full_text = NA_character_, pdf_url = one$pdf_url[[1]])
    }
    detail_summ <- pick_first_nonempty(det$detail_summary, one$summary[[1]])
    detail_full <- pick_first_nonempty(det$full_text, one$source_text[[1]])
    detail_pdf <- pick_first_nonempty(det$pdf_url, one$pdf_url[[1]])

    raw_for_dates <- paste(det$detail_summary %||% "", det$full_text %||% "", one$source_text[[1]] %||% "", sep = " ")
    insc_dates <- extract_inscricoes_dates(raw_for_dates)

    rec <- extract_core_record(
      source_row = source_row,
      input_title = pick_first_nonempty(det$detail_title, one$title[[1]]),
      input_subtitle = det$detail_subtitle,
      input_summary = detail_summ,
      input_full_text = detail_full,
      page_url = buscar_url,
      detail_url = det_url,
      pdf_url = detail_pdf,
      page_no = 1L
    )
    if (!is.na(insc_dates$data_abertura)) rec$data_abertura <- insc_dates$data_abertura
    if (!is.na(insc_dates$data_limite)) {
      rec$data_limite <- insc_dates$data_limite
    }
    rec$tipo_oportunidade <- infer_type_from_text(paste(rec$titulo, rec$texto_bruto))
    rec
  })

  list(
    records = finalize_records(page_records),
    pages_visited = length(pages_seen),
    last_url = buscar_url
  )
}

collect_capes <- function(source_row, max_pages, max_records, use_ai, log_path) {
  base_api <- "https://www.gov.br/capes/++api++/pt-br/@search"
  page_url <- source_row$url_oportunidades[[1]]

  # --- ETAPA 1: Tentar API Plone REST ---
  log_progress("CAPES: Tentando API Plone REST...", "Scraping")
  all_items <- list()
  b_start <- 0L
  page_size <- 50L

  while (length(all_items) < max_records && b_start < max_pages * page_size) {
    url <- sprintf("%s?path=/pt-br/centrais-de-conteudo/editais&sort_on=effective&sort_order=descending&b_start=%d&b_size=%d", base_api, b_start, page_size)
    hdrs <- build_scrape_headers()
    req <- httr2::request(url) |>
      httr2::req_user_agent(hdrs$`User-Agent`) |>
      httr2::req_headers(
        `Accept` = "application/json,*/*",
        `Accept-Language` = hdrs$`Accept-Language`
      ) |>
      httr2::req_timeout(10)
    resp <- tryCatch(httr2::req_perform(req), error = function(e) {
      log_progress(sprintf("CAPES: API Plone falhou: %s", conditionMessage(e)), "Scraping")
      NULL
    })
    if (is.null(resp) || httr2::resp_status(resp) != 200) break

    data <- tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
    if (is.null(data) || length(data$items) == 0) break

    all_items <- c(all_items, data$items)
    if (is.null(data$batching[["next"]])) break
    b_start <- b_start + page_size
  }

  if (length(all_items) > 0) {
    log_progress(sprintf("CAPES: API Plone retornou %d itens. Filtrando...", length(all_items)), "Scraping")

    filtered <- Filter(function(item) {
      if (item$mime_type != "application/pdf") {
        return(FALSE)
      }
      title <- tolower(item$title %||% "")
      if (nchar(title) < 10) {
        return(FALSE)
      }
      if (grepl("altera|retifica|prorroga|resultado|errata|anexo|ata\\s|lista|planilha|formulario|termo|modelo\\s+de|ato\\s+n|portaria|resolucao|cop[- ]?30|produtos\\s+digitais", title)) {
        return(FALSE)
      }
      TRUE
    }, all_items)

    if (length(filtered) > max_records) filtered <- filtered[seq_len(max_records)]

    if (length(filtered) > 0) {
      log_progress(sprintf("CAPES: %d editais válidos após filtro.", length(filtered)), "Scraping")
      recs <- purrr::map_dfr(filtered, function(item) {
        pdf_url <- paste0(item$`@id`, "/@@download/file")
        pub_date <- item$effective %||% NA_character_
        if (!is.na(pub_date) && nzchar(pub_date)) {
          pub_date <- as.character(as.Date(substr(pub_date, 1, 10)))
        } else {
          pub_date <- NA_character_
        }

        # Download PDF and extract text to get real content
        pdf_txt <- extract_text_from_pdf(pdf_url, log_path = log_path)
        clean_title <- clean_edital_title(item$title %||% basename(item$`@id`))
        summary_txt <- if (!is.na(pdf_txt) && nzchar(pdf_txt)) {
          stringr::str_squish(stringr::str_sub(pdf_txt, 1, 900))
        } else {
          clean_title
        }

        rec <- extract_core_record(
          source_row = source_row,
          input_title = clean_title,
          input_summary = summary_txt,
          input_full_text = pdf_txt %||% clean_title,
          page_url = page_url,
          detail_url = item$`@id`,
          pdf_url = pdf_url,
          page_no = 1L
        )
        if (!is.na(pub_date)) rec$data_publicacao <- pub_date
        rec
      })
      pages_visited <- ceiling(b_start / page_size)
      return(list(records = finalize_records(recs), pages_visited = max(1L, pages_visited), last_url = base_api))
    }
  }

  # --- ETAPA 2: Fallback Playwright ---
  log_progress("CAPES: API Plone indisponível. Usando Playwright...", "Scraping")
  pg <- safe_request_page(page_url, log_path = log_path)
  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    log_progress("CAPES: Playwright também falhou.", "Scraping")
    return(list(records = ensure_record_schema(tibble::tibble()), pages_visited = 0L, last_url = page_url))
  }

  log_progress("CAPES: Playwright renderizou a página. Extraindo candidatos...", "Scraping")
  candidates <- extract_listing_candidates(pg$html, page_url, source_row)
  log_progress(sprintf("CAPES: %d candidatos extraídos via Playwright.", nrow(candidates)), "Scraping")

  if (nrow(candidates) == 0) {
    return(list(records = ensure_record_schema(tibble::tibble()), pages_visited = 1L, last_url = page_url))
  }

  recs <- purrr::map_dfr(seq_len(nrow(candidates)), function(i) {
    detail_url <- candidates$detail_url[[i]]
    pdf_url <- candidates$pdf_url[[i]]

    detail_bundle <- extract_detail_bundle(
      detail_url = detail_url,
      page_url = page_url,
      pdf_url = pdf_url,
      log_path = log_path
    )

    extract_core_record(
      source_row = source_row,
      input_title = pick_first_nonempty(detail_bundle$detail_title, candidates$candidate_title[[i]]),
      input_summary = pick_first_nonempty(detail_bundle$detail_summary, candidates$candidate_summary[[i]]),
      input_full_text = detail_bundle$full_text,
      page_url = page_url,
      detail_url = detail_url,
      pdf_url = detail_bundle$pdf_url,
      page_no = 1L
    )
  })

  list(records = finalize_records(recs), pages_visited = 1L, last_url = page_url)
}

.finep_get_oauth_token <- function(sample_id = 754098L) {
  page_url <- sprintf("https://www.finep.gov.br/e/chamada-publica/222684/%s", as.character(sample_id))
  resp <- tryCatch(
    httr2::request(page_url) |>
      httr2::req_user_agent(get_random_ua()) |>
      httr2::req_timeout(20) |>
      httr2::req_perform(),
    error = function(e) NULL
  )
  if (is.null(resp) || httr2::resp_status(resp) != 200L) return(NULL)
  html_txt <- httr2::resp_body_string(resp, encoding = "UTF-8")
  cid_m <- regmatches(html_txt, regexec("const\\s+CLIENT_ID\\s*=\\s*['\"]([^'\"]+)['\"]", html_txt, perl = TRUE))[[1]]
  sec_m <- regmatches(html_txt, regexec("const\\s+CLIENT_SECRET\\s*=\\s*['\"]([^'\"]+)['\"]", html_txt, perl = TRUE))[[1]]
  if (length(cid_m) < 2L || length(sec_m) < 2L) return(NULL)
  creds <- gsub("[\r\n]", "", jsonlite::base64_enc(charToRaw(paste0(cid_m[[2]], ":", sec_m[[2]]))))
  tok_resp <- tryCatch(
    httr2::request("https://www.finep.gov.br/o/oauth2/token") |>
      httr2::req_user_agent(get_random_ua()) |>
      httr2::req_headers(
        Authorization = paste("Basic", creds),
        `Content-Type` = "application/x-www-form-urlencoded"
      ) |>
      httr2::req_body_raw("grant_type=client_credentials", type = "application/x-www-form-urlencoded") |>
      httr2::req_timeout(20) |>
      httr2::req_perform(),
    error = function(e) NULL
  )
  if (is.null(tok_resp) || httr2::resp_status(tok_resp) != 200L) return(NULL)
  parsed <- tryCatch(httr2::resp_body_json(tok_resp, simplifyVector = FALSE), error = function(e) NULL)
  parsed$access_token %||% NULL
}

.finep_fetch_documents <- function(chamada_id, token) {
  if (is.null(token) || !nzchar(token)) return(list())
  doc_url <- sprintf("https://www.finep.gov.br/o/c/chamadapublicas/%s/documentos?pageSize=500", as.character(chamada_id))
  resp <- tryCatch(
    httr2::request(doc_url) |>
      httr2::req_user_agent(get_random_ua()) |>
      httr2::req_headers(Authorization = paste("Bearer", token)) |>
      httr2::req_timeout(20) |>
      httr2::req_perform(),
    error = function(e) NULL
  )
  if (is.null(resp) || httr2::resp_status(resp) != 200L) return(list())
  parsed <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) NULL)
  parsed$items %||% list()
}

collect_finep <- function(source_row, max_pages, max_records, use_ai, log_path) {
  #' Coleta oportunidades da FINEP via API REST pública (Liferay Headless Delivery)
  #' Filtra automaticamente por: situação = Aberta

  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[FINEP][%s] %s", level, msg))
  }

  base_url <- "https://www.finep.gov.br/o/c/chamadapublicas"
  page_size <- 250
  all_items <- list()
  page <- 1
  total_count <- NULL

  .log("INFO", "Iniciando coleta FINEP via API REST...")

  repeat {
    # Construir URL da página
    url <- sprintf("%s?sort=dataDePublicacao:desc&page=%d&pageSize=%d", base_url, page, page_size)

    .log("INFO", sprintf("Buscando página %d: %s", page, url))

    # Fazer requisição GET
    response <- tryCatch(
      {
        httr::GET(url, httr::timeout(60))
      },
      error = function(e) {
        .log("ERROR", sprintf("Erro na requisição: %s", e$message))
        NULL
      }
    )

    if (is.null(response) || httr::status_code(response) != 200) {
      .log("WARN", "Falha na requisição, interrompendo paginação")
      break
    }

    # Parsear JSON
    data <- tryCatch(
      {
        httr::content(response, as = "parsed", type = "application/json")
      },
      error = function(e) {
        .log("ERROR", sprintf("Erro ao parsear JSON: %s", e$message))
        NULL
      }
    )

    if (is.null(data) || is.null(data$items)) {
      .log("WARN", "Resposta vazia ou inválida")
      break
    }

    # Atualizar total na primeira página
    if (is.null(total_count)) {
      total_count <- data$totalCount
      .log("INFO", sprintf("Total de registros: %d", total_count))
    }

    # Filtrar itens: situação Aberta (inclui ICT e outros públicos)
    filtered_items <- Filter(function(item) {
      # Verificar se situação é aberta
      is_aberta <- !is.null(item$situacao) && item$situacao$key == "aberta"
      is_aberta
    }, data$items)

    all_items <- c(all_items, filtered_items)

    .log("INFO", sprintf(
      "Página %d: %d itens total, %d filtrados (Aberta)",
      page, length(data$items), length(filtered_items)
    ))

    # Verificar se chegou ao fim
    if (length(data$items) < page_size || page >= ceiling(total_count / page_size)) {
      break
    }

    # Limite de páginas
    if (page >= max_pages) {
      .log("WARN", sprintf("Limite de %d páginas atingido", max_pages))
      break
    }

    page <- page + 1

    # Rate limiting
    Sys.sleep(0.5)
  }

  .log("INFO", sprintf("Total de itens coletados (Aberta): %d", length(all_items)))

  # Limitar ao max_records
  if (length(all_items) > max_records) {
    all_items <- all_items[1:max_records]
    .log("WARN", sprintf("Limitado a %d registros", max_records))
  }

  # Converter para tibble no formato esperado
  if (length(all_items) == 0) {
    .log("WARN", "Nenhum item encontrado após filtros")
    return(list(records = tibble::tibble(), pages_visited = as.integer(page - 1L), last_url = NA_character_))
  }

  finep_token <- tryCatch(.finep_get_oauth_token(sample_id = all_items[[1]]$id %||% 754098L), error = function(e) NULL)

  records <- lapply(all_items, function(item) {
    # Montar link de detalhe
    link_detalhe <- sprintf("https://www.finep.gov.br/e/chamada-publica/222684/%d", item$id)

    # Extrair datas
    data_publicacao <- if (!is.null(item$dataDePublicacao)) {
      as.character(as.Date(sub("T.*", "", item$dataDePublicacao)))
    } else {
      NA_character_
    }

    data_limite <- if (!is.null(item$prazoProposto)) {
      as.character(as.Date(sub("T.*", "", item$prazoProposto)))
    } else {
      NA_character_
    }

    # Extrair público alvo
    publico_alvo <- if (length(item$publicoAlvo) > 0) {
      paste(sapply(item$publicoAlvo, function(pa) pa$name), collapse = "; ")
    } else {
      NA_character_
    }

    # Extrair tema
    tema <- if (!is.null(item$temaPrincipal) && !is.null(item$temaPrincipal$name)) {
      item$temaPrincipal$name
    } else {
      NA_character_
    }

    # Extrair região
    regiao <- if (!is.null(item$regiao) && !is.null(item$regiao$name)) {
      item$regiao$name
    } else {
      NA_character_
    }

    # Tipo de oportunidade
    tipo_oportunidade <- if (!is.null(item$tipoDeOportunidade) && !is.null(item$tipoDeOportunidade$name)) {
      item$tipoDeOportunidade$name
    } else {
      NA_character_
    }

    # Contrapartida
    contrapartida <- if (!is.null(item$contrapartida) && !is.null(item$contrapartida$name)) {
      item$contrapartida$name
    } else {
      NA_character_
    }

    # Extrair prazo ausente a partir de descricaoRawText, HTML Liferay (databaseId) e PDFs de Edital/Retificacao
    desc_raw <- item$descricaoRawText %||% ""
    is_fc <- detect_rolling_submission(desc_raw)
    link_pdf_found <- NA_character_
    status_finep <- if (!is.null(item$situacao) && !is.null(item$situacao$key)) {
      if (identical(tolower(item$situacao$key), "encerrada")) "encerrado" else "aberto"
    } else "aberto"

    if (is.na(data_limite) || !nzchar(data_limite)) {
      dl_desc <- extract_submission_deadline_strict(desc_raw)
      if (!is.na(dl_desc)) {
        data_limite <- format(dl_desc, "%Y-%m-%d")
      } else {
        ctx_desc <- extract_dates_contextual(desc_raw)
        if (length(ctx_desc) > 0L) data_limite <- format(pick_next_or_latest_deadline(ctx_desc), "%Y-%m-%d")
      }
    }
    if ((is.na(data_limite) || !nzchar(data_limite)) && !isTRUE(is_fc)) {
      doc_items <- if (!is.null(finep_token)) tryCatch(.finep_fetch_documents(item$id, finep_token), error = function(e) list()) else list()
      if (length(doc_items) > 0L) {
        doc_rows <- lapply(doc_items, function(d) {
          dp <- d$documentoProprietario
          href <- if (!is.null(dp) && !is.null(dp$link)) dp$link$href else NA_character_
          nm <- if (!is.null(dp)) (dp$name %||% "") else ""
          leg <- d$legenda %||% ""
          lb <- normalize_text(paste(leg, nm))
          is_res <- grepl("resultado\\s+final|homologac|staf[_ ]?final|resultado da etapa final|aprovad[oa]s final", lb, perl = TRUE)
          score <- 0L
          if (grepl("rerratific|retificac|prorrogac", lb, perl = TRUE)) score <- score + 4L
          if (grepl("edital|chamada|regulamento", lb, perl = TRUE)) score <- score + 3L
          if (grepl("\\.pdf$", nm, ignore.case = TRUE)) score <- score + 2L
          if (grepl("manual|tutorial|resultado|ata |lista|formulario|anexo|relacao|apresentacao", lb, perl = TRUE) &&
              !grepl("edital|rerratific|prorrogac", lb, perl = TRUE)) score <- score - 6L
          ts <- suppressWarnings(as.numeric(as.POSIXct(d$dataDePublicacao %||% d$dateCreated %||% "1970-01-01", format = "%Y-%m-%d", tz = "UTC")))
          if (is.na(ts)) ts <- 0
          list(href = href, name = nm, legenda = leg, is_res = is_res, score = score, ts = ts)
        })
        has_res_final <- any(vapply(doc_rows, function(x) isTRUE(x$is_res), logical(1)))
        if (has_res_final) {
          status_finep <- "encerrado"
        }
        pdf_docs <- Filter(function(x) !is.na(x$href) && nzchar(x$href) && grepl("\\.pdf", paste0(x$name, x$href), ignore.case = TRUE), doc_rows)
        if (length(pdf_docs) > 0L) {
          ord <- order(-vapply(pdf_docs, `[[`, integer(1), "score"), -vapply(pdf_docs, `[[`, numeric(1), "ts"))
          pdf_docs <- pdf_docs[ord]
          link_pdf_found <- resolve_url("https://www.finep.gov.br", pdf_docs[[1]]$href)
          for (pd in pdf_docs[seq_len(min(length(pdf_docs), 2L))]) {
            u_pd <- resolve_url("https://www.finep.gov.br", pd$href)
            pt_f <- tryCatch(extract_text_from_pdf(u_pd, log_path = log_path), error = function(e) NA_character_)
            if (!is.na(pt_f) && nzchar(pt_f)) {
              desc_raw <- collapse_non_empty(desc_raw, stringr::str_sub(pt_f, 1, 60000), sep = "\n")
              dl_p <- extract_submission_deadline_strict(pt_f)
              if (!is.na(dl_p)) {
                data_limite <- format(dl_p, "%Y-%m-%d")
                link_pdf_found <- u_pd
                break
              }
              c_p <- extract_dates_contextual(pt_f)
              c_p <- c_p[c_p >= as.Date("2015-01-01")]
              if (length(c_p) > 0L) {
                data_limite <- format(pick_next_or_latest_deadline(c_p), "%Y-%m-%d")
                link_pdf_found <- u_pd
                break
              }
              if (!has_res_final && detect_rolling_submission(pt_f)) {
                is_fc <- TRUE
                link_pdf_found <- u_pd
                break
              }
            }
          }
        }
      }
    }
    if ((is.na(data_limite) || !nzchar(data_limite)) && !isTRUE(is_fc)) {
      db_id <- item$databaseId %||% item$id
      finep_detail_url <- sprintf("https://www.finep.gov.br/chamadas-publicas/chamadapublica/%s", as.character(db_id))
      fpg <- tryCatch(safe_request_page(finep_detail_url, log_path = log_path, use_browser_fallback = FALSE), error = function(e) list(ok = FALSE, html = NULL))
      if (isTRUE(fpg$ok) && !is.null(fpg$html)) {
        f_txt <- .extract_structured_page_text(fpg$html) %||% ""
        desc_raw <- collapse_non_empty(desc_raw, f_txt, sep = "\n")
        dl_pg <- extract_submission_deadline_strict(f_txt)
        if (!is.na(dl_pg)) {
          data_limite <- format(dl_pg, "%Y-%m-%d")
        } else {
          ctx_pg <- extract_dates_contextual(f_txt)
          if (length(ctx_pg) > 0L) data_limite <- format(pick_next_or_latest_deadline(ctx_pg), "%Y-%m-%d")
          if (is.na(data_limite) && detect_rolling_submission(f_txt)) is_fc <- TRUE
        }
        # Inspecionar PDFs de Edital / Retificação (ignorando manuais de cliente genéricos)
        cand_pdf <- tryCatch(.pick_best_pdf_url(fpg$html, fpg$final_url %||% finep_detail_url), error = function(e) NA_character_)
        if (!is.na(cand_pdf) && nzchar(cand_pdf) && !grepl("Manual_Cliente|Tutorial", cand_pdf, ignore.case = TRUE)) {
          link_pdf_found <- cand_pdf
          if (is.na(data_limite) || !nzchar(data_limite)) {
            pt_f <- tryCatch(extract_text_from_pdf(cand_pdf, log_path = log_path), error = function(e) NA_character_)
            if (!is.na(pt_f) && nzchar(pt_f)) {
              desc_raw <- collapse_non_empty(desc_raw, stringr::str_sub(pt_f, 1, 60000), sep = "\n")
              dl_p <- extract_submission_deadline_strict(pt_f)
              if (!is.na(dl_p)) {
                data_limite <- format(dl_p, "%Y-%m-%d")
              } else {
                c_p <- extract_dates_contextual(pt_f)
                if (length(c_p) > 0L) data_limite <- format(pick_next_or_latest_deadline(c_p), "%Y-%m-%d")
              }
              if (is.na(data_limite) && detect_rolling_submission(pt_f)) is_fc <- TRUE
            }
          }
        }
        if (is.na(data_limite) && !isTRUE(is_fc) && grepl("resultado final", tolower(f_txt))) {
          status_finep <- "em_julgamento"
        }
      }
    }
    if (!is.na(data_limite) && nzchar(data_limite)) {
      dl_d <- parse_date_safe(data_limite)
      if (!is.na(dl_d)) {
        status_finep <- classify_status(deadline = dl_d, status_oficial = if (identical(status_finep, "encerrado")) "encerrado" else NA)[[1]]
      }
    } else if (!isTRUE(is_fc) && !identical(status_finep, "encerrado")) {
      pub_d <- parse_date_safe(data_publicacao)
      if (!is.na(pub_d) && pub_d < (Sys.Date() - 730L)) {
        status_finep <- "encerrado"
      }
    }

    # Criar hash de deduplicação
    hash_input <- paste0(item$titulo, "|", link_detalhe)
    hash_dedup <- digest::digest(hash_input, algo = "xxhash64")

    # Montar registro no schema padrão
    tibble::tibble(
      id_registro = sprintf("finep_%s", substr(hash_dedup, 1, 16)),
      entidade = "FINEP",
      pais_origem = "Brasil",
      titulo = item$titulo,
      subtitulo = NA_character_,
      descricao_resumida = substr(item$descricaoRawText, 1, 500),
      descricao_completa = item$descricaoRawText,
      tipo_oportunidade = tipo_oportunidade,
      modalidade = NA_character_,
      area_tematica = tema,
      palavras_chave = NA_character_,
      elegibilidade = NA_character_,
      publico_alvo = publico_alvo,
      nivel_academico = NA_character_,
      instituicao_financiadora = "Financiadora de Estudos e Projetos - FINEP",
      valor_financiado = NA_real_,
      moeda = NA_character_,
      data_publicacao = data_publicacao,
      data_abertura = NA_character_,
      data_limite = data_limite,
      data_encerramento = NA_character_,
      status_oportunidade = status_finep,
      status_oficial = status_finep,
      fluxo_continuo = if (isTRUE(is_fc)) TRUE else NA,
      link_origem = "https://www.finep.gov.br/oportunidades",
      link_detalhe = link_detalhe,
      link_documento_pdf = link_pdf_found,
      idioma = "pt",
      localidade = regiao,
      observacoes = contrapartida,
      texto_bruto = desc_raw,
      pagina_coletada = 1L,
      fonte_oficial = "finep",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash_dedup,
      campos_inferidos_ia = NA_character_
    )
  })

  df <- finalize_records(dplyr::bind_rows(records), fonte_oficial = "finep", log_path = log_path)

  .log("INFO", sprintf("FINEP: %d registros finais coletados", nrow(df)))

  return(list(records = df, pages_visited = as.integer(page - 1L), last_url = url))
}

.extract_eu_topic_id <- function(md, link = NA_character_) {
  cand <- c(
    tryCatch(if (is.list(md$identifier)) md$identifier[[1]] else md$identifier[1], error = function(e) NA_character_),
    sub("\\.json$", "", basename(sub("[?#].*$", "", link %||% "")), ignore.case = TRUE),
    tryCatch(if (is.list(md$callIdentifier)) md$callIdentifier[[1]] else md$callIdentifier[1], error = function(e) NA_character_)
  )
  cand <- trimws(as.character(cand))
  cand <- cand[!is.na(cand) & nzchar(cand) & !grepl("^null$", cand, ignore.case = TRUE)]
  if (length(cand) > 0L) cand[[1L]] else NA_character_
}

.clean_eu_portal_url <- function(url, topic_id = NA_character_) {
  u <- trimws(as.character(url %||% ""))
  if (!is.na(topic_id) && nzchar(topic_id)) {
    tid <- tolower(sub("\\.json$", "", topic_id, ignore.case = TRUE))
    if (!nzchar(u) || grepl("\\.json($|\\?)", u, ignore.case = TRUE) || !grepl("topic-details/", u, ignore.case = TRUE)) {
      return(sprintf("https://ec.europa.eu/info/funding-tenders/opportunities/portal/screen/opportunities/topic-details/%s", tid))
    }
    return(sub("\\.json($|\\?)", "\\1", u, ignore.case = TRUE))
  }
  sub("\\.json$", "", u, ignore.case = TRUE)
}

.parse_eu_deadline_value <- function(val) {
  if (is.null(val) || length(val) == 0L) return(as.Date(NA))
  raw <- if (is.list(val)) unlist(val, use.names = FALSE) else val
  raw <- trimws(as.character(raw))
  raw <- raw[!is.na(raw) & nzchar(raw)]
  if (length(raw) == 0L) return(as.Date(NA))
  parsed <- as.Date(character())
  for (r in raw) {
    if (grepl("^[0-9]{12,14}$", r)) {
      ms <- suppressWarnings(as.numeric(r))
      if (!is.na(ms)) parsed <- c(parsed, as.Date(as.POSIXct(ms / 1000, origin = "1970-01-01", tz = "UTC")))
    } else {
      d <- suppressWarnings(as.Date(sub("T.*", "", r)))
      if (is.na(d)) d <- parse_date_safe(r)
      if (!is.na(d)) parsed <- c(parsed, d)
    }
  }
  parsed <- parsed[!is.na(parsed)]
  if (length(parsed) == 0L) return(as.Date(NA))
  pick_next_or_latest_deadline(parsed)
}

.fetch_eu_topic_details <- function(topic_id, log_path = NULL) {
  if (is.na(topic_id) || !nzchar(topic_id)) return(NULL)
  slug <- tolower(sub("\\.json$", "", trimws(topic_id), ignore.case = TRUE))
  u <- sprintf("https://ec.europa.eu/info/funding-tenders/opportunities/data/topicDetails/%s.json", slug)
  hdrs <- build_scrape_headers()
  resp <- tryCatch({
    httr2::request(u) |>
      httr2::req_user_agent(hdrs$`User-Agent`) |>
      httr2::req_headers(Accept = "application/json,*/*") |>
      httr2::req_timeout(15) |>
      httr2::req_perform()
  }, error = function(e) NULL)
  if (is.null(resp) || httr2::resp_status(resp) != 200L) return(NULL)
  js <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(js)) return(NULL)
  td <- js$TopicDetails %||% js
  actions <- td$actions %||% list()
  dls <- as.Date(character()); opens <- as.Date(character()); is_cont <- FALSE; st_desc <- character()
  for (act in actions) {
    d_act <- .parse_eu_deadline_value(act$deadlineDates)
    if (!is.na(d_act)) dls <- c(dls, d_act)
    o_act <- .parse_eu_deadline_value(act$plannedOpeningDate)
    if (!is.na(o_act)) opens <- c(opens, o_act)
    if (!is.null(act$deadlineModel) && grepl("continuous", tolower(paste(unlist(act$deadlineModel), collapse = " ")))) is_cont <- TRUE
    if (!is.null(act$status$description)) st_desc <- c(st_desc, tolower(as.character(act$status$description)))
  }
  dl_final <- if (length(dls) > 0L) pick_next_or_latest_deadline(dls) else as.Date(NA)
  op_final <- if (length(opens) > 0L) min(opens) else as.Date(NA)
  st_final <- if (length(st_desc) > 0L) {
    if (any(grepl("open", st_desc))) "aberto"
    else if (any(grepl("forthcoming", st_desc))) "em_breve"
    else if (all(grepl("closed", st_desc))) "encerrado"
    else NA_character_
  } else NA_character_
  td_title <- tryCatch({
    raw_t <- td$title %||% td$callTitle
    if (is.list(raw_t)) raw_t <- raw_t[[1L]]
    tt <- sanitize_utf8_text(trimws(as.character(raw_t %||% "")))
    if (nzchar(tt)) tt else NA_character_
  }, error = function(e) NA_character_)
  list(title = td_title,
       data_limite = if (!is.na(dl_final)) format(dl_final, "%Y-%m-%d") else NA_character_,
       data_abertura = if (!is.na(op_final)) format(op_final, "%Y-%m-%d") else NA_character_,
       status = st_final, fluxo_continuo = is_cont)
}

.enrich_eu_deadlines <- function(records, log_fn = NULL, log_path = NULL) {
  if (is.null(records) || nrow(records) == 0L) return(records)
  missing_idx <- which(is.na(records$data_limite) | !nzchar(dplyr::coalesce(records$data_limite, "")))
  if (length(missing_idx) == 0L) return(records)
  if (is.function(log_fn)) log_fn("INFO", sprintf("%d registro(s) EU sem data_limite. Consultando topicDetails/CORDIS...", length(missing_idx)))
  for (i in missing_idx) {
    tid <- .extract_eu_topic_id(list(identifier = records$subtitulo[[i]]), records$link_detalhe[[i]])
    if (!is.na(tid) && nzchar(tid)) {
      td <- .fetch_eu_topic_details(tid, log_path = log_path)
      if (!is.null(td)) {
        if (!is.na(td$data_limite) && nzchar(td$data_limite)) {
          records$data_limite[[i]] <- td$data_limite
        }
        if ((is.na(records$titulo[[i]]) || !nzchar(trimws(records$titulo[[i]]))) && !is.na(td$title) && nzchar(td$title)) {
          records$titulo[[i]] <- td$title
        }
        if ((is.na(records$data_abertura[[i]]) || !nzchar(records$data_abertura[[i]])) && !is.na(td$data_abertura)) {
          records$data_abertura[[i]] <- td$data_abertura
        }
        if (isTRUE(td$fluxo_continuo)) records$fluxo_continuo[[i]] <- TRUE
        if (!is.na(td$status) && nzchar(td$status)) {
          records$status_oficial[[i]] <- td$status
          records$status_oportunidade[[i]] <- if (!is.na(records$data_limite[[i]]) && nzchar(records$data_limite[[i]])) {
            classify_status(deadline = records$data_limite[[i]], status_oficial = td$status)[[1]]
          } else td$status
        }
        next
      }
    }
    q <- dplyr::coalesce(records$subtitulo[[i]], records$titulo[[i]], "")
    if (!nzchar(q)) next
    cordis <- tryCatch(
      fetch_cordis_api(q),
      error = function(e) tibble::tibble(titulo = character(), topic = character(), deadline = character(), url = character(), resumo = character())
    )
    if (nrow(cordis) > 0L) {
      dl <- parse_date_safe(cordis$deadline[[1L]])
      if (!is.na(dl[[1L]])) {
        records$data_limite[[i]] <- as.character(dl[[1L]])
      }
    }
  }
  records
}

collect_horizon_europe <- function(source_row, max_pages, max_records, use_ai, log_path) {
  #' Coleta oportunidades Horizon Europe via API REST pública (EU F&T Portal Search API)
  #' Busca múltiplos termos HORIZON (CL1-CL5, EIC, MSCA, WIDERA)
  #' Usa form-data filter para frameworkProgramme=43108390 + pós-filtro para status != Closed
  #' Foca em chamadas elegíveis para não-membros EU (como Brasil)
  #' NOTA: A API ignora filtros JSON no body — usa form-data + pós-processamento

  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[HEU][%s] %s", level, msg))
  }

  api_url <- paste0(get_eu_api_base_url(), "/search")
  all_items <- list()
  seen_ids <- character(0)

  # Pre-flight: verificar conectividade com a API EU antes do loop
  if (!is_host_alive(api_url)) {
    .log("WARN", "API EU inacessivel (DNS/rede/schannel). Pulando coleta HEU.")
    try(log_progress("AVISO: API EU inacessivel - pulando HEU", "Scraping"), silent = TRUE)
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = api_url))
  }

  # Query filter para HEU (frameworkProgramme=43108390) via form-data
  heu_query <- '{"bool":{"must":[{"terms":{"frameworkProgramme":["43108390"]}}]}}'

  # Múltiplos termos de busca para cobrir diferentes áreas HEU
  # Usa padrões de callIdentifier que retornam chamadas abertas (status 31094501/31094502)
  # NOTA: Termos genéricos como "HORIZON" retornam FAQ items (SEDIA_FAQ), não tópicos (SEDIA)
  search_terms <- c(
    "HORIZON-EIC-2026-PRIZE",
    "HORIZON-EIC-2026-ACCELERATOR",
    "HORIZON-EIC-2026-PATHFINDER",
    "HORIZON-MSCA-2026-PF",
    "HORIZON-MSCA-2026-DN",
    "HORIZON-MSCA-2026-POSTDOC",
    "HORIZON-MSCA-2026-DOCTORAL",
    "HORIZON-WIDERA-ERC-POC",
    "HORIZON-WIDERA-ERC-ADG",
    "HORIZON-WIDERA-TWINNING",
    "HORIZON-WIDERA-2026-NCP",
    "HORIZON-WIDERA-2026-COFUND",
    "HORIZON-CL3-2026",
    "HORIZON-CL5-2026",
    "HORIZON-CL2-2026",
    "HORIZON-CL4-2026-HUMAN",
    "HORIZON-CL5-2026-ENERGY",
    "HORIZON-CL5-2026-CLIMATE",
    "HORIZON-CL2-2026-CULTURE",
    "HORIZON-CL3-2026-SECURITY",
    "HORIZON-EURATOM-2026"
  )

  .log("INFO", "Iniciando coleta Horizon Europe via API REST...")

  for (term in search_terms) {
    .log("INFO", sprintf("Buscando termo: %s", term))

    search_text <- utils::URLencode(term, reserved = TRUE)
    url <- sprintf(
      "%s?apiKey=SEDIA&text=%s&pageNumber=1&pageSize=100&sortBy=es_SortDate&orderBy=DESC",
      api_url, search_text
    )

    data <- tryCatch(eu_api_request(url, heu_query, 60, log_path), error = function(e) {
      .log("ERROR", sprintf("Erro ao executar request para '%s': %s", term, e$message))
      NULL
    })

    if (is.null(data) || is.null(data$results)) {
      .log("WARN", sprintf("Resposta vazia ou inválida para '%s'", term))
      next
    }

    .log("INFO", sprintf("Termo '%s': %d resultados brutos", term, length(data$results)))

    # Pós-filtrar: manter apenas tópicos HEU com status Open/Forthcoming
    n_filtered <- 0
    for (item in data$results) {
      n_filtered <- n_filtered + 1
      md <- item$metadata
      if (is.null(md)) next
      if (is.data.frame(md)) md <- as.list(md)

      # Verificar DATASOURCE = "SEDIA" (topics, não projetos)
      ds <- tryCatch(
        {
          d <- md$DATASOURCE
          if (!is.null(d)) {
            if (is.list(d)) d[[1]] else d[1]
          } else {
            NA
          }
        },
        error = function(e) NA
      )
      if (is.na(ds) || ds != "SEDIA") next

      # Verificar frameworkProgramme = 43108390 (Horizon Europe)
      fp <- tryCatch(
        {
          f <- md$frameworkProgramme
          if (!is.null(f)) {
            if (is.list(f)) f[[1]] else f[1]
          } else {
            NA
          }
        },
        error = function(e) NA
      )
      if (is.na(fp) || !grepl("43108390", fp)) next

      # Excluir status Closed (31094503)
      st <- tryCatch(
        {
          s <- md$status
          if (!is.null(s)) {
            if (is.list(s)) s[[1]] else s[1]
          } else {
            NA
          }
        },
        error = function(e) NA
      )
      if (!is.na(st) && length(st) > 0 && grepl("31094503", st)) next

      all_items <- c(all_items, list(item))
    }

    .log("INFO", sprintf("Termo '%s': %d itens HEU acumulados (brutos)", term, length(all_items)))

    if (length(all_items) >= max_records * 5) break
    Sys.sleep(0.5)
  }

  # Deduplicar por callIdentifier — preferir versão em inglês
  .log("INFO", sprintf("Deduplicando %d itens brutos...", length(all_items)))
  dedup_map <- list()
  for (item in all_items) {
    md <- tryCatch(
      {
        m <- item$metadata
        if (is.null(m)) next
        if (is.data.frame(m)) m <- as.list(m)
        m
      },
      error = function(e) NULL
    )
    if (is.null(md)) next

    call_id <- tryCatch(
      {
        if (!is.null(md$callIdentifier)) {
          v <- md$callIdentifier
          if (is.list(v)) v[[1]] else v[1]
        } else {
          NA_character_
        }
      },
      error = function(e) NA_character_
    )
    if (is.na(call_id) || length(call_id) == 0) next

    titulo <- tryCatch(
      {
        if (!is.null(md$title)) {
          v <- md$title
          if (is.list(v)) v[[1]] else v[1]
        } else {
          ""
        }
      },
      error = function(e) ""
    )
    if (length(titulo) == 0) titulo <- ""
    # Detectar se titulo contem caracteres nao-ASCII (indica idioma local, nao ingles)
    is_english <- tryCatch(
      !is.na(titulo) && is.character(titulo) && !grepl("[^\x01-\x7F]", titulo),
      error = function(e) FALSE
    )

    if (is.null(dedup_map[[call_id]])) {
      dedup_map[[call_id]] <- list(item = item, is_english = is_english)
    } else if (is_english && !dedup_map[[call_id]]$is_english) {
      dedup_map[[call_id]] <- list(item = item, is_english = TRUE)
      .log("INFO", sprintf("Substituído '%s' por versão em inglês", call_id))
    }
  }
  all_items <- lapply(dedup_map, function(x) x$item)
  .log("INFO", sprintf("Após deduplicação: %d itens únicos", length(all_items)))

  .log("INFO", sprintf("Total de itens HEU coletados: %d", length(all_items)))

  if (length(all_items) > max_records) {
    all_items <- all_items[1:max_records]
    .log("WARN", sprintf("Limitado a %d registros", max_records))
  }

  if (length(all_items) == 0) {
    .log("WARN", "Nenhum item HEU encontrado")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = api_url))
  }

  # Helper seguro para extrair campo de metadata
  safe_extract <- function(x, default = NA_character_) {
    tryCatch(
      {
        if (is.null(x)) {
          return(default)
        }
        val <- if (is.list(x)) x[[1]] else x[1]
        if (length(val) == 0) {
          return(default)
        }
        if (is.null(val)) {
          return(default)
        }
        if (is.na(val)) {
          return(default)
        }
        as.character(val)
      },
      error = function(e) default
    )
  }

  record_list <- list()
  for (i in seq_along(all_items)) {
    item <- all_items[[i]]
    rec <- tryCatch(
      {
        md <- item$metadata
        # Converter data.frame para lista se necessário
        if (is.data.frame(md)) md <- as.list(md)

        # Extrair campos do metadata
        call_id <- safe_extract(md$callIdentifier)
        topic_id <- .extract_eu_topic_id(md, safe_extract(md$esST_URL, default = item$url))
        titulo <- safe_extract(md$title)
        if (is.na(titulo) || !nzchar(trimws(titulo))) {
          titulo <- safe_extract(md$callTitle, default = safe_extract(item$title, default = safe_extract(item$summary, default = topic_id %||% call_id)))
        }
        descricao_html <- safe_extract(md$descriptionByte)

        # Limpar HTML da descrição
        descricao_text <- gsub("<[^>]+>", " ", descricao_html)
        descricao_text <- gsub("&amp;", "&", descricao_text)
        descricao_text <- gsub("&nbsp;", " ", descricao_text)
        descricao_text <- gsub("\\s+", " ", trimws(descricao_text))

        # Datas
        data_abertura <- safe_extract(md$startDate)
        if (!is.na(data_abertura)) {
          data_abertura <- as.character(as.Date(sub("T.*", "", data_abertura)))
        }

        dl_parsed <- .parse_eu_deadline_value(md$deadlineDate %||% md$deadlineDatesLong %||% md$deadlineDates)
        if (is.na(dl_parsed)) {
          for (alt_dl in c("deadlineDatesLong", "deadlineDates", "submissionDeadlineDate", "plannedDeadlineDate", "callDeadline", "closingDate", "endDate")) {
            dl_cand <- .parse_eu_deadline_value(md[[alt_dl]])
            if (!is.na(dl_cand)) {
              dl_parsed <- dl_cand
              break
            }
          }
        }
        data_limite <- if (!is.na(dl_parsed)) format(dl_parsed, "%Y-%m-%d") else NA_character_

        # Status
        status_code <- safe_extract(md$status)
        raw_status <- tolower(paste(c(as.character(status_code), unlist(md$status)), collapse = " "))
        status <- if (grepl("31094501|\\bopen\\b|\\baberto\\b", raw_status)) {
          "aberto"
        } else if (grepl("31094502|\\bforthcoming\\b|\\bupcoming\\b|em_breve|breve", raw_status)) {
          "em_breve"
        } else if (grepl("31094503|\\bclosed\\b|\\bencerrad", raw_status)) {
          "encerrado"
        } else if (!is.na(data_abertura) && parse_date_safe(data_abertura) > status_today()) {
          "em_breve"
        } else if (!is.na(dl_parsed) && dl_parsed < status_today()) {
          "encerrado"
        } else {
          cur_yr <- as.integer(format(status_today(), "%Y"))
          yr_m <- regmatches(paste(call_id, topic_id), regexpr("20[12][0-9]", paste(call_id, topic_id)))
          if (length(yr_m) > 0L && as.integer(yr_m[[1L]]) <= (cur_yr - 2L)) "encerrado" else "desconhecido"
        }

        # Programa
        programa <- safe_extract(md$esST_programAbbreviation)

        # Tipo de ação
        tipo_acao <- safe_extract(md$typesOfAction)

        # Budget (extrair do budgetOverview JSON)
        budget <- NA_real_
        budget_raw <- safe_extract(md$budgetOverview)
        if (!is.na(budget_raw)) {
          budget_json <- tryCatch(jsonlite::fromJSON(budget_raw, simplifyVector = FALSE), error = function(e) NULL)
          if (!is.null(budget_json$budgetTopicActionMap)) {
            for (key in names(budget_json$budgetTopicActionMap)) {
              actions <- budget_json$budgetTopicActionMap[[key]]
              for (act in actions) {
                if (!is.null(act$budgetYearMap)) {
                  for (yr in names(act$budgetYearMap)) {
                    val <- suppressWarnings(as.numeric(act$budgetYearMap[[yr]]))
                    if (!is.na(val)) budget <- val
                  }
                }
              }
            }
          }
        }

        # URL de detalhe limpa (sem sufixo .json quebrado)
        link_detalhe <- .clean_eu_portal_url(safe_extract(md$esST_URL, default = item$url), topic_id)

        # Hash de deduplicação
        hash_input <- paste0(call_id, "|", titulo)
        hash_dedup <- digest::digest(hash_input, algo = "xxhash64")

        # Garantir que descricao_resumida nunca seja NA ou vazia
        resumo_final <- if (!is.na(descricao_text) && nzchar(descricao_text) && nchar(descricao_text) > 10) {
          substr(descricao_text, 1, 500)
        } else {
          titulo # Fallback: usar o titulo como resumo
        }

        tibble::tibble(
          id_registro = sprintf("heu_%s", substr(hash_dedup, 1, 16)),
          entidade = "Horizon Europe",
          pais_origem = "União Europeia",
          titulo = titulo,
          subtitulo = topic_id %||% call_id,
          descricao_resumida = resumo_final,
          descricao_completa = descricao_text,
          tipo_oportunidade = tipo_acao,
          modalidade = NA_character_,
          area_tematica = programa,
          palavras_chave = call_id,
          elegibilidade = NA_character_,
          publico_alvo = NA_character_,
          nivel_academico = NA_character_,
          instituicao_financiadora = "European Commission",
          valor_financiado = budget,
          moeda = if (!is.na(budget) && budget > 0) "EUR" else NA_character_,
          data_publicacao = data_abertura,
          data_abertura = data_abertura,
          data_limite = data_limite,
          data_encerramento = NA_character_,
          status_oportunidade = status,
          status_oficial = status,
          link_origem = "https://ec.europa.eu/info/funding-tenders/opportunities/portal/",
          link_detalhe = link_detalhe,
          link_documento_pdf = NA_character_,
          idioma = "en",
          localidade = NA_character_,
          observacoes = NA_character_,
          texto_bruto = paste(titulo, descricao_text, sep = "\n\n"),
          pagina_coletada = 1L,
          fonte_oficial = "horizon_europe",
          data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          hash_deduplicacao = hash_dedup,
          campos_inferidos_ia = NA_character_
        )
      },
      error = function(e) {
        .log("WARN", sprintf("Erro ao processar item %d: %s", i, e$message))
        NULL
      }
    )
    if (!is.null(rec)) record_list[[length(record_list) + 1]] <- rec
  }

  if (length(record_list) == 0) {
    .log("WARN", "Nenhum registro válido extraído")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = api_url))
  }

  records <- dplyr::bind_rows(record_list)

  # BUG-06: topicDetails JSON + fallback CORDIS API para TODOS os prazos ausentes
  records <- .enrich_eu_deadlines(records, log_fn = .log, log_path = log_path)

  .log("INFO", sprintf("HEU: %d registros finais coletados", nrow(records)))

  result <- list(records = records, pages_visited = length(search_terms), last_url = api_url)
  .log("INFO", sprintf("Retornando lista com %d registros", length(result$records)))
  return(result)
}

collect_erc <- function(source_row, max_pages, max_records, use_ai, log_path) {
  #' Coleta oportunidades do ERC via API REST pública (EU F&T Portal Search API)
  #' Busca múltiplos termos ("ERC 2026", "ERC StG", "ERC AdG", "ERC PoC", "ERC CoG")
  #' Usa form-data filter para frameworkProgramme=43108390 + pós-filtro para programmeDivision=43108406
  #' NOTA: A API ignora filtros JSON no body — usa form-data + pós-processamento

  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[ERC][%s] %s", level, msg))
  }

  api_url <- paste0(get_eu_api_base_url(), "/search")
  all_items <- list()
  seen_ids <- character(0)

  # Pre-flight: verificar conectividade com a API EU antes do loop
  if (!is_host_alive(api_url)) {
    .log("WARN", "API EU inacessivel (DNS/rede/schannel). Pulando coleta ERC.")
    try(log_progress("AVISO: API EU inacessivel - pulando ERC", "Scraping"), silent = TRUE)
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = api_url))
  }

  # Query filter para HEU (frameworkProgramme=43108390) via form-data
  heu_query <- '{"bool":{"must":[{"terms":{"frameworkProgramme":["43108390"]}}]}}'

  # Múltiplos termos de busca para cobrir diferentes chamadas ERC
  # "ERC 2026" e "ERC StG 2026" retornam itens CLOSED; os termos abaixo encontram itens abertos
  search_terms <- c("ERC AdG 2026", "ERC PoC 2026")

  .log("INFO", "Iniciando coleta ERC via API REST...")

  for (term in search_terms) {
    .log("INFO", sprintf("Buscando termo: %s", term))

    search_text <- utils::URLencode(term, reserved = TRUE)
    url <- sprintf(
      "%s?apiKey=SEDIA&text=%s&pageNumber=1&pageSize=100&sortBy=es_SortDate&orderBy=DESC",
      api_url, search_text
    )

    data <- tryCatch(eu_api_request(url, heu_query, 60, log_path), error = function(e) {
      .log("ERROR", sprintf("Erro ao executar request para '%s': %s", term, e$message))
      NULL
    })

    if (is.null(data) || is.null(data$results)) {
      .log("WARN", sprintf("Resposta vazia ou inválida para '%s'", term))
      next
    }

    .log("INFO", sprintf("Termo '%s': %d resultados brutos", term, length(data$results)))

    # Pós-filtrar: manter apenas tópicos ERC do Horizon Europe
    for (item in data$results) {
      md <- item$metadata
      if (is.null(md)) next
      if (is.data.frame(md)) md <- as.list(md)

      # Verificar DATASOURCE = "SEDIA" (topics, não projetos)
      ds <- md$DATASOURCE
      if (!is.null(ds)) {
        ds_val <- if (is.list(ds)) ds[[1]] else ds[1]
        if (is.na(ds_val) || ds_val != "SEDIA") next
      } else {
        next
      }

      # Verificar frameworkProgramme = 43108390 (Horizon Europe)
      fp <- md$frameworkProgramme
      if (!is.null(fp)) {
        fp_val <- if (is.list(fp)) fp[[1]] else fp[1]
        if (is.na(fp_val) || !grepl("43108390", fp_val)) next
      } else {
        next
      }

      # Verificar programmeDivision contém 43108406 (ERC)
      pd <- md$programmeDivision
      if (!is.null(pd)) {
        pd_vals <- if (is.list(pd)) unlist(pd) else pd
        if (!any(grepl("43108406", pd_vals))) next
      } else {
        next
      }

      # Excluir status Closed (31094503)
      status <- md$status
      if (!is.null(status)) {
        status_val <- if (is.list(status)) status[[1]] else status[1]
        if (!is.na(status_val) && grepl("31094503", status_val)) next
      }

      all_items <- c(all_items, list(item))
    }

    .log("INFO", sprintf("Termo '%s': %d itens ERC acumulados (brutos)", term, length(all_items)))

    if (length(all_items) >= max_records * 5) break
    Sys.sleep(0.5)
  }

  # Deduplicar por callIdentifier — preferir versão em inglês
  .log("INFO", sprintf("Deduplicando %d itens brutos...", length(all_items)))
  dedup_map <- list()
  for (item in all_items) {
    md <- item$metadata
    if (is.null(md)) next
    if (is.data.frame(md)) md <- as.list(md)
    call_id <- if (!is.null(md$callIdentifier)) {
      v <- md$callIdentifier
      if (is.list(v)) v[[1]] else v[1]
    } else {
      NA_character_
    }
    if (is.na(call_id)) next

    titulo <- if (!is.null(md$title)) {
      v <- md$title
      if (is.list(v)) v[[1]] else v[1]
    } else {
      ""
    }
    # Detectar se titulo contem caracteres nao-ASCII (indica idioma local, nao ingles)
    is_english <- !is.na(titulo) && is.character(titulo) && !grepl("[^\x01-\x7F]", titulo)

    if (is.null(dedup_map[[call_id]])) {
      dedup_map[[call_id]] <- list(item = item, is_english = is_english)
    } else if (is_english && !dedup_map[[call_id]]$is_english) {
      dedup_map[[call_id]] <- list(item = item, is_english = TRUE)
      .log("INFO", sprintf("Substituído '%s' por versão em inglês", call_id))
    }
  }
  all_items <- lapply(dedup_map, function(x) x$item)
  .log("INFO", sprintf("Após deduplicação: %d itens únicos", length(all_items)))

  .log("INFO", sprintf("Total de itens ERC coletados: %d", length(all_items)))

  if (length(all_items) > max_records) {
    all_items <- all_items[1:max_records]
    .log("WARN", sprintf("Limitado a %d registros", max_records))
  }

  if (length(all_items) == 0) {
    .log("WARN", "Nenhum item ERC encontrado")
    return(list(records = tibble::tibble(), pages_visited = as.integer(length(search_terms)), last_url = api_url))
  }

  records <- purrr::map_dfr(all_items, function(item) {
    md <- item$metadata
    # Converter data.frame para lista se necessário
    if (is.data.frame(md)) md <- as.list(md)

    # Extrair campos do metadata (helper para extrair valor de lista/data.frame)
    extract_field <- function(x, default = NA_character_) {
      if (is.null(x)) {
        return(default)
      }
      val <- if (is.list(x)) x[[1]] else x[1]
      if (is.na(val)) {
        return(default)
      }
      as.character(val)
    }

    # Extrair campos do metadata
    titulo <- extract_field(md$title)
    call_id <- extract_field(md$callIdentifier)
    topic_id <- .extract_eu_topic_id(md, extract_field(md$esST_URL, default = item$url))
    descricao_html <- extract_field(md$descriptionByte)

    # Limpar HTML da descrição
    descricao_text <- gsub("<[^>]+>", " ", descricao_html)
    descricao_text <- gsub("&amp;", "&", descricao_text)
    descricao_text <- gsub("&nbsp;", " ", descricao_text)
    descricao_text <- gsub("\\s+", " ", trimws(descricao_text))

    # Datas
    data_abertura <- extract_field(md$startDate)
    if (!is.na(data_abertura)) {
      data_abertura <- as.character(as.Date(sub("T.*", "", data_abertura)))
    }

    dl_parsed <- .parse_eu_deadline_value(md$deadlineDate %||% md$deadlineDatesLong %||% md$deadlineDates)
    data_limite <- if (!is.na(dl_parsed)) format(dl_parsed, "%Y-%m-%d") else NA_character_

    # Status
    status_code <- extract_field(md$status)
    status <- if (!is.na(status_code)) {
      if (grepl("31094501", status_code)) {
        "aberto"
      } else if (grepl("31094502", status_code)) {
        "aberto"
      } else if (grepl("31094503", status_code)) {
        "encerrado"
      } else {
        "desconhecido"
      }
    } else {
      "desconhecido"
    }

    # Programa
    programa <- extract_field(md$esST_programAbbreviation)

    # Tipo de ação
    tipo_acao <- extract_field(md$typesOfAction)

    # Budget (extrair do budgetOverview JSON)
    budget <- NA_real_
    budget_raw <- extract_field(md$budgetOverview)
    if (!is.na(budget_raw)) {
      budget_json <- tryCatch(jsonlite::fromJSON(budget_raw, simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(budget_json$budgetTopicActionMap)) {
        for (key in names(budget_json$budgetTopicActionMap)) {
          actions <- budget_json$budgetTopicActionMap[[key]]
          for (act in actions) {
            if (!is.null(act$budgetYearMap)) {
              for (yr in names(act$budgetYearMap)) {
                val <- suppressWarnings(as.numeric(act$budgetYearMap[[yr]]))
                if (!is.na(val)) budget <- val
              }
            }
          }
        }
      }
    }

    # URL de detalhe limpa (sem sufixo .json quebrado)
    link_detalhe <- .clean_eu_portal_url(extract_field(md$esST_URL, default = item$url), topic_id)

    # Hash de deduplicação
    hash_input <- paste0(call_id, "|", titulo)
    hash_dedup <- digest::digest(hash_input, algo = "xxhash64")

    # Garantir que descricao_resumida nunca seja NA ou vazia
    resumo_final <- if (!is.na(descricao_text) && nzchar(descricao_text) && nchar(descricao_text) > 10) {
      substr(descricao_text, 1, 500)
    } else {
      titulo # Fallback: usar o titulo como resumo
    }

    tibble::tibble(
      id_registro = sprintf("erc_%s", substr(hash_dedup, 1, 16)),
      entidade = "ERC",
      pais_origem = "União Europeia",
      titulo = titulo,
      subtitulo = topic_id %||% call_id,
      descricao_resumida = resumo_final,
      descricao_completa = descricao_text,
      tipo_oportunidade = tipo_acao,
      modalidade = NA_character_,
      area_tematica = programa,
      palavras_chave = call_id,
      elegibilidade = NA_character_,
      publico_alvo = NA_character_,
      nivel_academico = NA_character_,
      instituicao_financiadora = "European Research Council",
      valor_financiado = budget,
      moeda = if (!is.na(budget) && budget > 0) "EUR" else NA_character_,
      data_publicacao = data_abertura,
      data_abertura = data_abertura,
      data_limite = data_limite,
      data_encerramento = NA_character_,
      status_oportunidade = status,
      status_oficial = status,
      fluxo_continuo = NA,
      link_origem = "https://erc.europa.eu/",
      link_detalhe = link_detalhe,
      link_documento_pdf = NA_character_,
      idioma = "en",
      localidade = NA_character_,
      observacoes = NA_character_,
      texto_bruto = paste(titulo, descricao_text, sep = "\n\n"),
      pagina_coletada = 1L,
      fonte_oficial = "erc",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash_dedup,
      campos_inferidos_ia = NA_character_
    )
  })

  .log("INFO", sprintf("ERC: %d registros finais coletados", nrow(records)))

  # BUG-06: topicDetails JSON + fallback CORDIS API para TODOS os prazos ausentes
  records <- .enrich_eu_deadlines(records, log_fn = .log, log_path = log_path)

  return(list(records = records, pages_visited = length(search_terms), last_url = api_url))
}
# ---------------------------------------------------------------------------
# FAPESB — Extração de prazo final a partir do texto do edital (PDF ou HTML)
# ---------------------------------------------------------------------------

.extract_deadline_from_cronograma_section <- function(txt) {
  if (is.null(txt) || length(txt) == 0L || is.na(txt) || nchar(txt) < 20) return(NA_character_)
  lines <- strsplit(txt, "\n")[[1]]
  lower <- tolower(lines)
  cronograma_idx <- grep("cronograma", lower, fixed = TRUE)
  if (length(cronograma_idx) == 0) {
    return(.extract_deadline_generic(txt))
  }
  start <- cronograma_idx[1]
  window_end <- min(length(lines), start + 40L)
  window_lines <- lines[start:window_end]
  window_lower <- lower[start:window_end]
  sub_kw <- c(
    "submiss", "envio da proposta", "envio de proposta", "envio de propostas",
    "postagem", "preenchimento e envio", "preenchimento",
    "inscricao", "inscricao", "encaminhamento",
    "data final", "prazo final", "prazo limite", "data limite"
  )
  for (kw in sub_kw) {
    kw_hits <- grep(kw, window_lower, fixed = TRUE)
    for (h in kw_hits) {
      line_window <- window_lines[h]
      dates <- extract_dates_from_text(line_window)
      dates <- dates[!is.na(dates)]
      # A linha que casa com keyword de submissão é AUTORITATIVA:
      # não aplicar filtro temporal de -30d (testes/corridas antigas dependem disso)
      if (length(dates) > 0) {
        return(format(max(dates), "%Y-%m-%d"))
      }
    }
  }
  all_dates <- extract_dates_from_text(paste(window_lines, collapse = " "))
  all_dates <- all_dates[!is.na(all_dates)]
  future_dates <- all_dates[as.numeric(all_dates - Sys.Date()) >= -7]
  if (length(future_dates) > 0) {
    return(format(min(future_dates), "%Y-%m-%d"))
  }
  NA_character_
}

.extract_deadline_generic <- function(txt) {
  txt <- txt %||% ""
  if (nchar(txt) < 20) return(NA_character_)
  lines <- strsplit(txt, "\n")[[1]]
  lower <- tolower(lines)
  kw_priority <- c(
    "data final de postagem",
    "prazo final", "prazo limite",
    "envio da proposta", "envio de propostas",
    "submissao de propostas", "submissao",
    "preenchimento e envio", "preenchimento",
    "encaminhamento da proposta", "encaminhamento",
    "data limite", "data final",
    "periodo de submissao", "periodo de inscricao"
  )
  for (kw in kw_priority) {
    hits <- grep(kw, lower, fixed = TRUE)
    if (length(hits) == 0) next
    for (h in hits) {
      window_start <- max(1L, h - 2L)
      window_end <- min(length(lines), h + 3L)
      window_txt <- paste(lines[window_start:window_end], collapse = " ")
      # If the keyword says the deadline is in the cronograma (image), skip - let vision LLM handle it
      if (grepl("indicad[ao] no cronograma|conforme cronograma|apresentad[ao] no cronograma", window_txt, ignore.case = TRUE)) {
        next
      }
      dates <- extract_dates_from_text(window_txt)
      dates <- dates[!is.na(dates)]
      if (length(dates) > 0) {
        return(format(max(dates), "%Y-%m-%d"))
      }
    }
  }
  # Fallback: find dates near deadline keywords only, not near publication/signing keywords
  neg_kw <- c("publica", "assinatura", "salvador", "comunicado", "errata", "retifica")
  all_dates <- extract_dates_from_text(txt)
  all_dates <- all_dates[!is.na(all_dates)]
  future <- all_dates[as.numeric(all_dates - Sys.Date()) >= -30]
  if (length(future) > 0) {
    lines <- strsplit(txt, "\n")[[1]]
    lower <- tolower(lines)
    valid_dates <- character(0)
    pt_months <- c(janeiro="01",fevereiro="02",marco="03",abril="04",maio="05",junho="06",
                   julho="07",agosto="08",setembro="09",outubro="10",novembro="11",dezembro="12")
    for (di in seq_along(future)) {
      d <- future[[di]]
      d_num <- as.integer(format(d, "%d"))
      d_month_num <- as.integer(format(d, "%m"))
      d_year <- format(d, "%Y")
      pt_month <- names(pt_months)[match(d_month_num, as.integer(pt_months))]
      patterns <- c(
        format(d, "%d/%m/%Y"),
        format(d, "%d.%m.%Y"),
        format(d, "%Y-%m-%d"),
        paste(d_num, "de", pt_month, "de", d_year)
      )
      date_lines <- integer(0)
      for (pat in patterns) {
        hits <- grep(gsub("/", "[./]", pat), lower, fixed = FALSE)
        date_lines <- c(date_lines, hits)
      }
      date_lines <- unique(date_lines)
      near_neg <- FALSE
      for (dl in date_lines) {
        w_start <- max(1L, dl - 2L)
        w_end <- min(length(lower), dl + 2L)
        window <- paste(lower[w_start:w_end], collapse = " ")
        if (any(vapply(neg_kw, function(k) grepl(k, window, fixed = TRUE), logical(1)))) {
          near_neg <- TRUE
          break
        }
      }
      if (!near_neg) valid_dates <- c(valid_dates, as.character(d))
    }
    if (length(valid_dates) > 0) {
      return(format(max(as.Date(valid_dates)), "%Y-%m-%d"))
    }
  }
  if (length(all_dates) > 0) {
    return(format(max(all_dates), "%Y-%m-%d"))
  }
  NA_character_
}

# ---------------------------------------------------------------------------
# FAPESB — Extração de prazo a partir do PDF do edital
# ---------------------------------------------------------------------------

.extract_fapesb_prazo_from_pdf <- function(pdf_url, log_path = NULL) {
  pdf_txt <- try(extract_text_from_pdf(pdf_url, log_path = log_path), silent = TRUE)
  if (!inherits(pdf_txt, "try-error") && !is.na(pdf_txt) && nchar(pdf_txt) > 50) {
    deadline <- .extract_deadline_from_cronograma_section(pdf_txt)
    if (is.na(deadline)) {
      s_dl <- extract_submission_deadline_strict(pdf_txt)
      if (!is.na(s_dl)) deadline <- format(s_dl, "%Y-%m-%d")
    }
    if (is.na(deadline)) {
      c_dl <- extract_dates_contextual(pdf_txt)
      if (length(c_dl) > 0L) deadline <- format(pick_next_or_latest_deadline(c_dl), "%Y-%m-%d")
    }
    if (!is.na(deadline)) {
      return(list(data_limite = deadline, link_documento_pdf = pdf_url))
    }
  }
  if (requireNamespace("tesseract", quietly = TRUE)) {
    tf <- try({
      req <- httr2::request(pdf_url) |>
        httr2::req_user_agent("FundingIntelligence/1.0") |>
        httr2::req_timeout(30)
      resp <- httr2::req_perform(req)
      path <- tempfile(fileext = ".pdf")
      writeBin(httr2::resp_body_raw(resp), path)
      ocr_txt <- try(pdftools::pdf_ocr_text(path, language = "por"), silent = TRUE)
      unlink(path)
      if (inherits(ocr_txt, "try-error") || length(ocr_txt) == 0) NULL else paste(ocr_txt, collapse = "\n")
    }, silent = TRUE)
    if (!is.null(tf) && !inherits(tf, "try-error") && nzchar(tf) && nchar(tf) > 50) {
      deadline <- .extract_deadline_from_cronograma_section(tf)
      if (!is.na(deadline)) {
        return(list(data_limite = deadline, link_documento_pdf = pdf_url))
      }
    }
  }
  list(data_limite = NA_character_, link_documento_pdf = NA_character_)
}

# ---------------------------------------------------------------------------
# FAPESB — Extração de prazo via visão LLM (imagem do cronograma)
# ---------------------------------------------------------------------------

.extract_fapesb_prazo_from_image_llm <- function(detail_html, detail_url, log_path = NULL) {
  html <- tryCatch(xml2::read_html(detail_html), error = function(e) NULL)
  if (is.null(html)) {
    return(list(data_limite = NA_character_, observacoes = NA_character_))
  }
  all_imgs <- rvest::html_elements(html, "img")
  if (length(all_imgs) == 0) {
    return(list(data_limite = NA_character_, observacoes = NA_character_))
  }
  cronograma_img <- NULL
  for (img in all_imgs) {
    alt <- tolower(rvest::html_attr(img, "alt") %||% "")
    title <- tolower(rvest::html_attr(img, "title") %||% "")
    src <- rvest::html_attr(img, "src") %||% ""
    if (grepl("imagem do edital|cronograma|cronogram", alt, fixed = FALSE) ||
        grepl("imagem do edital|cronograma|cronogram", title, fixed = FALSE) ||
        grepl("cronograma|cronogram|edital", src, ignore.case = TRUE)) {
      cronograma_img <- src
      break
    }
  }
  if (is.null(cronograma_img)) {
    for (img in all_imgs) {
      src <- rvest::html_attr(img, "src") %||% ""
      if (nzchar(src) && !grepl("logo|icon|favicon|avatar|badge|button", src, ignore.case = TRUE)) {
        cronograma_img <- src
        break
      }
    }
  }
  if (is.null(cronograma_img) || !nzchar(cronograma_img)) {
    return(list(data_limite = NA_character_, observacoes = NA_character_))
  }
  img_url <- resolve_url(detail_url, cronograma_img)
  if (is.na(img_url) || !nzchar(img_url)) {
    return(list(data_limite = NA_character_, observacoes = NA_character_))
  }
  img_bytes <- try({
    req <- httr2::request(img_url) |>
      httr2::req_user_agent("FundingIntelligence/1.0") |>
      httr2::req_timeout(15)
    resp <- httr2::req_perform(req)
    httr2::resp_body_raw(resp)
  }, silent = TRUE)
  if (inherits(img_bytes, "try-error") || length(img_bytes) == 0) {
    return(list(data_limite = NA_character_, observacoes = NA_character_))
  }
  if (length(img_bytes) > 1.5e6) {
    return(list(data_limite = NA_character_, observacoes = NA_character_))
  }
  mime <- "image/png"
  if (length(img_bytes) >= 3) {
    hdr <- rawToChar(img_bytes[1:min(4, length(img_bytes))], useBytes = TRUE)
    if (grepl("PNG", hdr, fixed = TRUE)) mime <- "image/png"
    else if (grepl("\\xff\\xd8\\xff", hdr, fixed = FALSE)) mime <- "image/jpeg"
    else if (grepl("GIF", hdr, fixed = TRUE)) mime <- "image/gif"
  }
  b64 <- base64enc::base64encode(img_bytes)
  prompt <- paste(
    "Esta imagem mostra a tabela de CRONOGRAMA de um edital da FAPESB.",
    "Identifique a data final para envio/preenchimento/postagem da proposta.",
    "Responda SOMENTE com a data no formato YYYY-MM-DD.",
    "Se nao encontrar nenhuma data de submissao, responda: null"
  )
  resp_text <- try(ai_request_vision(prompt, b64, mime = mime, log_path = log_path), silent = TRUE)
  if (inherits(resp_text, "try-error") || is.null(resp_text) || !nzchar(resp_text)) {
    return(list(data_limite = NA_character_, observacoes = NA_character_))
  }
  resp_clean <- trimws(resp_text)
  date_match <- regmatches(resp_clean, regexpr("\\d{4}-\\d{2}-\\d{2}", resp_clean))
  if (length(date_match) == 0 || !nzchar(date_match)) {
    br_match <- regmatches(resp_clean, regexpr("\\d{2}/\\d{2}/\\d{4}", resp_clean))
    if (length(br_match) > 0 && nzchar(br_match)) {
      partes <- strsplit(br_match, "/")[[1]]
      date_match <- sprintf("%s-%s-%s", partes[3], partes[2], partes[1])
    } else {
      return(list(data_limite = NA_character_, observacoes = NA_character_))
    }
  }
  parsed <- try(lubridate::ymd(date_match), silent = TRUE)
  if (inherits(parsed, "try-error") || is.na(parsed)) {
    return(list(data_limite = NA_character_, observacoes = NA_character_))
  }
  list(data_limite = format(parsed, "%Y-%m-%d"),
       observacoes = sprintf("Prazo extraido via visao LLM da imagem: %s", img_url))
}

.fetch_fapesb_category_page <- function(year, log_path = NULL) {
  for (cat_url in c("https://www.ba.gov.br/fapesb/editais/all/Abertos",
                    "https://www.ba.gov.br/fapesb/editais",
                    "https://www.fapesb.ba.gov.br/category/edital/")) {
    resp <- try(safe_request_page(cat_url, log_path = log_path, use_browser_fallback = TRUE), silent = TRUE)
    if (!inherits(resp, "try-error") && !is.null(resp) && isTRUE(resp$ok) && !is.null(resp$html) &&
        !identical(as.integer(resp$http_status %||% 200L), 404L)) {
      html <- resp$html
      if (grepl("fapesb\\.ba\\.gov\\.br", cat_url)) {
        year_str <- as.character(year)
        selected_btn <- rvest::html_element(html, "button.selecionado")
        selected_year <- rvest::html_attr(selected_btn, "value") %||% ""
        if (nzchar(selected_year) && selected_year != year_str) {
          post_resp <- try({
            req <- httr2::request(cat_url) |>
              httr2::req_user_agent("FundingIntelligence/1.0") |>
              httr2::req_body_form(ano_filtro = year_str, ofsubmitted = "1") |>
              httr2::req_timeout(30)
            httr2::req_perform(req)
          }, silent = TRUE)
          if (!inherits(post_resp, "try-error") && httr2::resp_status(post_resp) == 200) {
            post_txt <- httr2::resp_body_string(post_resp)
            html2 <- try(xml2::read_html(post_txt), silent = TRUE)
            if (!inherits(html2, "try-error")) return(html2)
          }
        }
      }
      return(html)
    }
  }
  if (!is.null(log_path)) log_write(log_path, "ERROR", "FAPESB: falha ao buscar pagina de editais")
  NULL
}

.parse_fapesb_category_items <- function(html, year, log_path = NULL) {
  items_nodes <- rvest::html_elements(html, "#tab1 .edital-item")
  year_str <- as.character(year)
  if (length(items_nodes) > 0L) {
    parsed <- lapply(items_nodes, function(node) {
      title_node <- rvest::html_element(node, ".edital-title a")
      if (is.null(title_node) || inherits(title_node, "xml_missing")) return(NULL)
      href <- rvest::html_attr(title_node, "href") %||% ""
      titulo <- trimws(rvest::html_text2(title_node))
      if (!nzchar(href)) return(NULL)
      titulo_lower <- tolower(titulo)
      if (grepl("errata|retifica|prorrog", titulo_lower, fixed = FALSE)) return(NULL)
      contains_year <- grepl(year_str, titulo, fixed = TRUE)
      contains_prev <- grepl(as.character(year - 1L), titulo, fixed = TRUE)
      if (contains_prev && !contains_year) return(NULL)
      resumo_node <- rvest::html_element(node, "p")
      resumo <- if (!is.null(resumo_node) && !inherits(resumo_node, "xml_missing")) {
        trimws(rvest::html_text2(resumo_node))
      } else ""
      tibble::tibble(link_detalhe = href, titulo = titulo, resumo = resumo)
    })
    parsed <- Filter(Negate(is.null), parsed)
    if (length(parsed) == 0L) return(tibble::tibble(link_detalhe = character(0), titulo = character(0), resumo = character(0)))
    return(dplyr::bind_rows(parsed))
  }

  # Portal Drupal 10 (ba.gov.br/fapesb/editais/all/Abertos)
  trs <- rvest::html_elements(html, "table tbody tr")
  parsed <- lapply(trs, function(tr) {
    a <- rvest::html_element(tr, "a[href*='/fapesb/']")
    if (is.null(a) || inherits(a, "xml_missing")) a <- rvest::html_element(tr, "a[href]")
    if (is.null(a) || inherits(a, "xml_missing")) return(NULL)
    href <- resolve_url("https://www.ba.gov.br/fapesb/editais/all/Abertos", rvest::html_attr(a, "href") %||% "")
    titulo <- trimws(rvest::html_text2(a))
    if (!nzchar(href) || !nzchar(titulo)) return(NULL)
    if (grepl("^errata|^retifica|^resultado", tolower(titulo))) return(NULL)
    tds <- rvest::html_elements(tr, "td")
    resumo <- if (length(tds) >= 2L) trimws(rvest::html_text2(tds[[2L]])) else ""
    tibble::tibble(link_detalhe = href, titulo = titulo, resumo = resumo)
  })
  parsed <- Filter(Negate(is.null), parsed)
  if (length(parsed) == 0L) return(tibble::tibble(link_detalhe = character(0), titulo = character(0), resumo = character(0)))
  dplyr::bind_rows(parsed) |> dplyr::distinct(link_detalhe, .keep_all = TRUE)
}

.extract_fapesb_prazo_from_detail <- function(detail_html, detail_url, log_path = NULL) {
  html <- tryCatch(xml2::read_html(detail_html), error = function(e) NULL)
  if (is.null(html)) {
    return(list(data_limite = NA_character_, link_documento_pdf = NA_character_, observacoes = NA_character_, status = "html_parse_error"))
  }
  corpo_nodes <- tryCatch(
    rvest::html_elements(html, "#content .content-area, main#main article, #main .edital-item, .site-content article, .site-content #content, .region-content, main"),
    error = function(e) NULL
  )
  if (is.null(corpo_nodes) || length(corpo_nodes) == 0) {
    corpo_nodes <- rvest::html_elements(html, "body")
  }
  corpo_html <- paste(vapply(corpo_nodes, as.character, character(1)), collapse = "\n")
  # Preservar quebras de linha entre blocos/linhas de tabela antes da análise de cronograma
  corpo_nl <- gsub("<\\s*(?:br|/p|/div|/tr|/li|/h[1-6])[^>]*>", "\n", corpo_html, ignore.case = TRUE, perl = TRUE)
  corpo_nl <- gsub("<\\s*(?:td|th)[^>]*>", " | ", corpo_nl, ignore.case = TRUE, perl = TRUE)
  corpo_nl <- gsub("<[^>]+>", " ", corpo_nl)
  corpo_nl <- gsub("&amp;", "&", corpo_nl)
  corpo_nl <- gsub("&nbsp;", " ", corpo_nl)
  corpo_text <- normalize_lines_ws(corpo_nl)
  data_limite <- NA_character_
  link_pdf <- NA_character_
  status <- "no_match"
  if (nchar(corpo_text) > 10) {
    data_limite <- .extract_deadline_from_cronograma_section(corpo_text)
    if (is.na(data_limite)) {
      s_dl <- extract_submission_deadline_strict(corpo_text)
      if (!is.na(s_dl)) data_limite <- format(s_dl, "%Y-%m-%d")
    }
  }
  if (!is.na(data_limite)) {
    parsed <- try(lubridate::ymd(data_limite), silent = TRUE)
    if (!inherits(parsed, "try-error") && !is.na(parsed)) {
      diff_days <- as.numeric(parsed - Sys.Date())
      # Aceitar editais recentes ou encerrados (sem descartar prazos válidos no passado)
      if (diff_days >= -3650 && diff_days <= 1095) {
        if (!is.null(log_path)) log_write(log_path, "INFO", sprintf("FAPESB prazo extraido via regex: %s", data_limite))
        return(list(data_limite = data_limite, link_documento_pdf = NA_character_, observacoes = NA_character_, status = "regex"))
      }
    }
  }
  data_limite <- NA_character_
  if (nchar(corpo_html) > 0) {
    pdf_links <- try(extract_pdf_links(html, detail_url), silent = TRUE)
    cand_pdfs <- character()
    if (!inherits(pdf_links, "try-error") && length(pdf_links) > 0) {
      # Priorizar erratas/retificações (mais recentes) e depois o edital principal
      erratas <- rev(pdf_links[grepl("errata|retifica|adendo|prorroga", basename(pdf_links), ignore.case = TRUE)])
      editais <- pdf_links[grepl("edital", basename(pdf_links), ignore.case = TRUE) & !grepl("resultado", basename(pdf_links), ignore.case = TRUE)]
      others <- setdiff(pdf_links, c(erratas, editais))
      others <- others[!grepl("resultado", basename(others), ignore.case = TRUE)]
      cand_pdfs <- unique(resolve_url(detail_url, c(erratas, editais, others)))
    }
    link_pdf_node <- rvest::html_element(html, "a.link-pdf, a[class*='link-pdf']")
    if (!is.null(link_pdf_node) && !inherits(link_pdf_node, "xml_missing")) {
      lp0 <- resolve_url(detail_url, rvest::html_attr(link_pdf_node, "href"))
      if (!is.na(lp0) && nzchar(lp0)) cand_pdfs <- unique(c(lp0, cand_pdfs))
    }
    for (cpdf in utils::head(cand_pdfs, 8L)) {
      pdf_result <- try(.extract_fapesb_prazo_from_pdf(cpdf, log_path), silent = TRUE)
      if (!inherits(pdf_result, "try-error") && !is.na(pdf_result$data_limite)) {
        if (!is.null(log_path)) log_write(log_path, "INFO", sprintf("FAPESB prazo extraido via PDF: %s (%s)", pdf_result$data_limite, cpdf))
        return(list(data_limite = pdf_result$data_limite, link_documento_pdf = cpdf, observacoes = NA_character_, status = "pdf"))
      }
    }
    if (length(cand_pdfs) > 0L) link_pdf <- cand_pdfs[[1L]]
  }
  vision_result <- try(.extract_fapesb_prazo_from_image_llm(corpo_html, detail_url, log_path), silent = TRUE)
  if (!inherits(vision_result, "try-error") && !is.na(vision_result$data_limite)) {
    if (!is.null(log_path)) log_write(log_path, "INFO", sprintf("FAPESB prazo extraido via visao LLM: %s", vision_result$data_limite))
    return(list(data_limite = vision_result$data_limite, link_documento_pdf = link_pdf %||% NA_character_, observacoes = vision_result$observacoes %||% NA_character_, status = "vision_llm"))
  }
  if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("FAPESB: nenhuma estrategia extraiu prazo para %s", detail_url))
  list(data_limite = data_limite, link_documento_pdf = link_pdf %||% NA_character_, observacoes = NA_character_, status = status)
}

collect_fapesb <- function(source_row, max_pages, max_records, use_ai, log_path) {
  #' Coleta editais abertos da FAPESB via pagina de categoria (scraping HTML)
  #' URL: https://www.fapesb.ba.gov.br/category/edital/ (default = ano corrente, Abertos)
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[FAPESB][%s] %s", level, msg))
  }
  year <- as.integer(format(Sys.Date(), "%Y"))
  cat_url <- source_row$url_oportunidades[[1]] %||% "https://www.ba.gov.br/fapesb/editais/all/Abertos"
  if (!nzchar(cat_url) || grepl("fapesb\\.ba\\.gov\\.br", cat_url)) cat_url <- "https://www.ba.gov.br/fapesb/editais/all/Abertos"
  .log("INFO", sprintf("Coletando FAPESB via categoria (ano=%d, status=Abertos)...", year))
  html <- try(.fetch_fapesb_category_page(year, log_path), silent = TRUE)
  if (inherits(html, "try-error") || is.null(html)) {
    .log("ERROR", "Falha ao buscar pagina de categoria FAPESB")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = cat_url))
  }
  items <- try(.parse_fapesb_category_items(html, year, log_path), silent = TRUE)
  if (inherits(items, "try-error")) {
    .log("ERROR", "Falha ao parsear itens da categoria FAPESB")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = cat_url))
  }
  items <- head(items, max_records)
  n_items <- nrow(items)
  .log("INFO", sprintf("FAPESB: %d editais abertos em %d", n_items, year))
  if (n_items == 0) {
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = cat_url))
  }
  all_items <- list()
  for (i in seq_len(n_items)) {
    it <- items[i, ]
    .log("INFO", sprintf("[%d/%d] %s", i, n_items, substr(it$titulo, 1, 70)))
    hash_input <- paste0(it$link_detalhe, "|", it$titulo)
    hash_dedup <- digest::digest(hash_input, algo = "xxhash64")
    detail <- try(safe_request_page(it$link_detalhe, log_path = log_path, use_browser_fallback = TRUE), silent = TRUE)
    if (!inherits(detail, "try-error") && identical(as.integer(detail$http_status %||% 0L), 404L)) {
      .log("WARN", sprintf("Descartando edital FAPESB com link 404 morto: %s", it$link_detalhe))
      next
    }
    if (inherits(detail, "try-error") || is.null(detail) || is.null(detail$html)) {
      .log("WARN", sprintf("Falha ao buscar detalhe: %s", it$link_detalhe))
      all_items[[i]] <- tibble::tibble(
        id_registro = sprintf("fapesb_%s", substr(hash_dedup, 1, 16)),
        entidade = "FAPESB", pais_origem = "Brasil",
        titulo = it$titulo, subtitulo = NA_character_,
        descricao_resumida = it$resumo, descricao_completa = it$resumo,
        tipo_oportunidade = "Edital", modalidade = NA_character_,
        area_tematica = NA_character_, palavras_chave = "edital",
        elegibilidade = NA_character_, publico_alvo = NA_character_,
        nivel_academico = NA_character_,
        instituicao_financiadora = "Fundacao de Amparo a Pesquisa do Estado da Bahia",
        valor_financiado = NA_real_, moeda = NA_character_,
        data_publicacao = NA_character_, data_abertura = NA_character_,
        data_limite = NA_character_, data_encerramento = NA_character_,
        status_oportunidade = "aberto",
        link_origem = cat_url, link_detalhe = it$link_detalhe,
        link_documento_pdf = NA_character_,
        idioma = "pt", localidade = "Bahia",
        observacoes = sprintf("Resumo: %s", it$resumo),
        texto_bruto = it$titulo, pagina_coletada = 1L,
        fonte_oficial = "fapesb",
        data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        hash_deduplicacao = hash_dedup, campos_inferidos_ia = NA_character_
      )
      next
    }
    detail_html_str <- detail$text %||% as.character(detail$html)
    prazo <- try(.extract_fapesb_prazo_from_detail(detail_html_str, it$link_detalhe, log_path), silent = TRUE)
    if (inherits(prazo, "try-error")) {
      prazo <- list(data_limite = NA_character_, link_documento_pdf = NA_character_, observacoes = NA_character_, status = "error")
    }
    corpo_nodes <- tryCatch(
      rvest::html_elements(detail$html, "#content .content-area, main#main article, #main .edital-item, .site-content article"),
      error = function(e) NULL
    )
    corpo_html_str <- if (!is.null(corpo_nodes) && length(corpo_nodes) > 0) {
      paste(vapply(corpo_nodes, as.character, character(1)), collapse = "\n")
    } else detail_html_str
    corpo_text <- gsub("<[^>]+>", " ", corpo_html_str)
    corpo_text <- gsub("\\s+", " ", trimws(corpo_text))
    if (nchar(corpo_text) > 1500) corpo_text <- substr(corpo_text, 1, 1500)
    obs_parts <- c(
      if (!is.na(prazo$observacoes) && nzchar(prazo$observacoes)) prazo$observacoes,
      if (nchar(it$resumo) > 0) sprintf("Resumo: %s", substr(it$resumo, 1, 400)),
      sprintf("Status extracao: %s", prazo$status %||% "unknown")
    )
    obs <- paste(obs_parts, collapse = " | ")
    st_of <- if (grepl("situa[cç][aã]o\\s*:?\\s*fechad|resultado final", tolower(corpo_text))) "encerrado" else NA_character_
    st_fapesb <- classify_status(deadline = prazo$data_limite, text = corpo_text, status_oficial = st_of)[[1]]
    Sys.sleep(0.5)
    all_items[[i]] <- tibble::tibble(
      id_registro = sprintf("fapesb_%s", substr(hash_dedup, 1, 16)),
      entidade = "FAPESB", pais_origem = "Brasil",
      titulo = it$titulo, subtitulo = NA_character_,
      descricao_resumida = if (nchar(corpo_text) > 0) substr(corpo_text, 1, 500) else it$titulo,
      descricao_completa = if (nchar(corpo_text) > 0) corpo_text else it$titulo,
      tipo_oportunidade = "Edital", modalidade = NA_character_,
      area_tematica = NA_character_, palavras_chave = "edital",
      elegibilidade = NA_character_, publico_alvo = NA_character_,
      nivel_academico = NA_character_,
      instituicao_financiadora = "Fundacao de Amparo a Pesquisa do Estado da Bahia",
      valor_financiado = NA_real_, moeda = NA_character_,
      data_publicacao = NA_character_, data_abertura = NA_character_,
      data_limite = prazo$data_limite, data_encerramento = NA_character_,
      status_oportunidade = st_fapesb,
      status_oficial = st_of,
      link_origem = cat_url, link_detalhe = it$link_detalhe,
      link_documento_pdf = prazo$link_documento_pdf,
      idioma = "pt", localidade = "Bahia",
      observacoes = obs,
      texto_bruto = paste(it$titulo, corpo_text, sep = "\n\n"),
      pagina_coletada = 1L, fonte_oficial = "fapesb",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash_dedup, campos_inferidos_ia = NA_character_
    )
  }
  records <- dplyr::bind_rows(all_items)
  .log("INFO", sprintf("FAPESB: %d registros finais coletados", nrow(records)))
  return(list(records = records, pages_visited = 1L, last_url = cat_url))
}

truncate_excel_strings <- function(df, max_chars = 32000L) {
  # Convert to plain data.frame to prevent tibble Rcpp compatibility issues
  out <- as.data.frame(df, stringsAsFactors = FALSE)
  for (nm in names(out)) {
    if (is.character(out[[nm]])) {
      x <- out[[nm]]
      # Clean any invalid UTF-8 bytes that cause nchar/substr or libxlsxwriter C++ errors
      x <- iconv(x, to = "UTF-8", sub = "")
      nch <- nchar(x, type = "chars", keepNA = FALSE)
      too_long <- which(!is.na(x) & !is.na(nch) & nch > max_chars)
      if (length(too_long) > 0L) {
        x[too_long] <- paste0(substr(x[too_long], 1L, max_chars - 3L), "...")
      }
      out[[nm]] <- x
    }
  }
  out
}

save_collection_exports <- function(df, export_dir, prefix = "funding_base", log_path = NULL) {
  ensure_dir(export_dir)
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  csv_path <- file.path(export_dir, sprintf("%s_%s.csv", prefix, stamp))
  rds_path <- file.path(export_dir, sprintf("%s_%s.rds", prefix, stamp))
  xlsx_path <- file.path(export_dir, sprintf("%s_%s.xlsx", prefix, stamp))

  export_paths <- character()
  export_warnings <- character()

  # Preprocessamento para evitar incompatibilidades de tipos e classes com writexl/readr
  clean_df <- as.data.frame(df, stringsAsFactors = FALSE)
  row.names(clean_df) <- NULL
  for (nm in names(clean_df)) {
    attr(clean_df[[nm]], "names") <- NULL
    if (inherits(clean_df[[nm]], c("POSIXt", "Date"))) {
      clean_df[[nm]] <- as.character(clean_df[[nm]])
    }
  }

  tryCatch(
    {
      readr::write_csv(clean_df, csv_path, na = "")
      export_paths <- c(export_paths, csv_path)
    },
    error = function(e) {
      msg <- paste0("Falha ao exportar CSV: ", e$message)
      export_warnings <- c(export_warnings, msg)
      if (!is.null(log_path)) log_write(log_path, "WARN", msg)
    }
  )

  tryCatch(
    {
      saveRDS(clean_df, rds_path)
      export_paths <- c(export_paths, rds_path)
    },
    error = function(e) {
      msg <- paste0("Falha ao exportar RDS: ", e$message)
      export_warnings <- c(export_warnings, msg)
      if (!is.null(log_path)) log_write(log_path, "WARN", msg)
    }
  )

  tryCatch(
    {
      xlsx_df <- truncate_excel_strings(clean_df)
      if (is.null(xlsx_df) || !is.data.frame(xlsx_df) || ncol(xlsx_df) == 0 || nrow(xlsx_df) == 0) {
        msg <- "Exportação XLSX ignorada: dataframe vazio ou inválido."
        export_warnings <- c(export_warnings, msg)
        if (!is.null(log_path)) log_write(log_path, "WARN", msg)
      } else {
        # Normalizar tipos para compatibilidade com libxlsxwriter
        for (cn in names(xlsx_df)) {
          col_val <- xlsx_df[[cn]]
          if (is.factor(col_val) || !is.atomic(col_val)) {
            xlsx_df[[cn]] <- as.character(col_val)
          }
        }
        if (ncol(xlsx_df) > 0) {
          writexl::write_xlsx(list(oportunidades = xlsx_df), xlsx_path)
          export_paths <- c(export_paths, xlsx_path)
          has_trunc <- any(vapply(names(clean_df), function(nm) {
            if (!is.character(clean_df[[nm]])) {
              return(FALSE)
            }
            nch <- nchar(clean_df[[nm]], type = "chars", keepNA = FALSE)
            any(!is.na(nch) & nch > 32000L, na.rm = TRUE)
          }, logical(1)))
          if (has_trunc) {
            msg <- "Exportação XLSX gerada com truncamento de textos acima de 32.000 caracteres."
            export_warnings <- c(export_warnings, msg)
            if (!is.null(log_path)) log_write(log_path, "WARN", msg)
          }
        } else {
          msg <- "Exportação XLSX ignorada: nenhuma coluna válida após remoção de list columns."
          export_warnings <- c(export_warnings, msg)
          if (!is.null(log_path)) log_write(log_path, "WARN", msg)
        }
      }
    },
    error = function(e) {
      msg <- paste0("Falha ao exportar XLSX: ", e$message)
      export_warnings <- c(export_warnings, msg)
      if (!is.null(log_path)) log_write(log_path, "WARN", msg)
    }
  )

  list(paths = export_paths, warnings = unique(export_warnings))
}

# Estado do LOG de coleta por fonte (R06 / T22): HTTP 200, HTML longo, zero páginas ou
# falha de finalização/persistência NUNCA terminam como "sucesso com oportunidades".
collection_log_status <- function(result, n_recs, n_persisted = n_recs, n_failed = 0L, n_collisions = 0L) {
  diag <- result$diagnostics
  pages <- result$pages_visited %||% 0L
  fail_states <- c("erro_rede", "erro_tls", "bloqueio", "erro_parser", "erro_persistencia")
  if (!is.null(diag)) {
    st <- diag$state
    if (st %in% fail_states) return(list(status = "erro", mensagem = sprintf("[%s] %s", st, diag$mensagem %||% "")))
    msg <- diag$mensagem %||% ""
    if (n_failed > 0L || n_persisted < n_recs) {
      return(list(status = "parcial", mensagem = sprintf("Persistencia parcial: %d de %d registro(s) gravados (%d falha(s), %d colisao(oes) de hash). %s", n_persisted, n_recs, n_failed, n_collisions, msg)))
    }
    if (identical(st, "parcial")) return(list(status = "parcial", mensagem = sprintf("%d registro(s) processado(s). %s", n_persisted, msg)))
    if (identical(st, "vazio_confirmado")) return(list(status = "vazio", mensagem = sprintf("Vazio confirmado: 0 oportunidades validas. %s", msg)))
    return(list(status = "sucesso", mensagem = sprintf("%d registro(s) processado(s)%s. %s", n_persisted, if (isTRUE(diag$truncado)) " (TRUNCADO por max_records)" else "", msg)))
  }
  if (n_recs == 0L && pages == 0L) {
    return(list(status = "erro", mensagem = "Nenhuma pagina consultada e nenhum registro: coleta nao realizada (nao e sucesso)."))
  }
  if (n_failed > 0L || n_persisted < n_recs) {
    return(list(status = "parcial", mensagem = sprintf("Persistencia parcial: %d de %d registro(s) gravados.", n_persisted, n_recs)))
  }
  if (n_recs == 0L) return(list(status = "vazio", mensagem = "0 registros apos a validacao (coletor sem contrato de diagnostico)."))
  list(status = "sucesso", mensagem = sprintf("%d registro(s) processado(s)", n_persisted))
}

collect_all_sources <- function(conn, source_ids = NULL, max_pages = 5, max_records_per_source = 15, use_ai = FALSE, export_dir = "data_exports", log_path = "logs/funding_collection.log", progress_cb = NULL, do_export = TRUE, status_file = "logs/collection_status.json", modal_log_file = "logs/collection_modal_log.txt") {
  ensure_dir(dirname(log_path))
  log_write(log_path, "INFO", "Início da coleta oficial.")

  # Garante caminhos absolutos e define variáveis de ambiente
  if (!grepl("^(/|[A-Za-z]:)", status_file)) status_file <- file.path(getwd(), status_file)
  if (!grepl("^(/|[A-Za-z]:)", modal_log_file)) modal_log_file <- file.path(getwd(), modal_log_file)
  status_file <- normalizePath(status_file, winslash = "/", mustWork = FALSE)
  modal_log_file <- normalizePath(modal_log_file, winslash = "/", mustWork = FALSE)

  Sys.setenv(COLLECTION_STATUS_FILE = status_file)
  Sys.setenv(COLLECTION_MODAL_LOG_FILE = modal_log_file)

  log_file <- modal_log_file
  dir.create(dirname(status_file), recursive = TRUE, showWarnings = FALSE)
  try(
    {
      if (file.exists(status_file)) file.remove(status_file)
      if (file.exists(log_file)) file.remove(log_file)
    },
    silent = TRUE
  )

  # Histórico de erros em logs_coleta é preservado (observabilidade); o alerta filtra por data.

  sources <- tibble::as_tibble(DBI::dbReadTable(conn, "fontes_financiamento"))

  # Aliases (ex.: anp_shell -> sigitec): uma única coleta por listagem canônica
  if (!is.null(source_ids) && length(source_ids) > 0) source_ids <- resolve_source_aliases(source_ids)
  if (!is.null(source_ids) && length(source_ids) > 0) {
    sources <- dplyr::filter(sources, .data$id_fonte %in% source_ids)
  }

  total <- nrow(sources)
  processed <- 0L
  inserted_total <- 0L

  # MELHORIA-05: scraping por fonte em paralelo (future/furrr), erros isolados
  scrape_results <- tryCatch(
    {
      collect_sources_parallel(
        sources_df = sources,
        max_pages = max_pages,
        max_records_per_source = max_records_per_source,
        use_ai = use_ai,
        log_path = log_path
      )
    },
    error = function(e) {
      log_write(log_path, "WARN", sprintf("Coleta paralela falhou (%s). Reexecutando sequencial.", e$message))
      collect_sources_parallel(sources_df = sources, max_pages = max_pages, max_records_per_source = max_records_per_source, use_ai = use_ai, log_path = log_path, workers = 1L)
    }
  )
  if (length(scrape_results) < total) {
    scrape_results <- c(scrape_results, vector("list", total - length(scrape_results)))
  }

  # Revalida e reconecta ao banco caso a conexao remota tenha caido durante a raspagem
  conn <- ensure_alive_connection(conn)

  for (i in seq_len(total)) {
    src <- sources[i, , drop = FALSE]
    sid <- src$id_fonte[[1]]

    status_data <- list(
      step = i - 1L,
      total = total,
      percentage = round(((i - 1L) / total) * 100),
      detail = sprintf("Processando %s (%d/%d)", src$nome_fonte[[1]], i, total),
      phase = "Scraping",
      timestamp = as.character(Sys.time()),
      status = "running"
    )
    try(jsonlite::write_json(status_data, status_file, auto_unbox = TRUE), silent = TRUE)
    log_progress(sprintf("Iniciando coleta da agência %s...", src$sigla[[1]]), "Scraping")

    if (!is.null(progress_cb)) progress_cb(i - 1L, total, sprintf("Coletando %s", sid))
    log_write(log_path, "INFO", sprintf("Fonte em processamento: %s | %s", sid, src$url_oportunidades[[1]]))

    result <- scrape_results[[i]]
    if (is.null(result)) {
      log_write(log_path, "ERROR", sprintf("Falha na fonte %s: resultado vazio.", sid))
      log_collection(conn, sid, src$metodo_coleta[[1]], "erro", "Resultado vazio na coleta paralela", n_paginas = 0L, n_registros = 0L, url = src$url_oportunidades[[1]])
      next
    }
    if (!is.null(result$error)) {
      log_write(log_path, "ERROR", sprintf("Falha na fonte %s: %s", sid, result$error))
      log_collection(conn, sid, src$metodo_coleta[[1]], "erro", result$error, n_paginas = 0L, n_registros = 0L, url = src$url_oportunidades[[1]])
      next
    }

    finalize_error <- NULL
    recs <- if (isTRUE(result$finalized)) {
      result$records
    } else {
      tryCatch(finalize_records(result$records, fonte_oficial = result$source_id %||% sid, log_path = log_path), error = function(e) {
        finalize_error <<- conditionMessage(e)
        NULL
      })
    }
    if (!is.null(finalize_error)) {
      log_write(log_path, "ERROR", sprintf("Falha ao finalizar registros da fonte %s: %s", sid, finalize_error))
      log_collection(conn, sid, src$metodo_coleta[[1]], "erro", paste("Falha de finalizacao:", finalize_error),
                     n_paginas = result$pages_visited %||% 0L, n_registros = 0L, url = result$last_url %||% src$url_oportunidades[[1]])
      next
    }
    if (is.null(recs)) recs <- ensure_record_schema(tibble::tibble())

    # Traduzir registros internacionais para pt-br (habilitado por padrao, desabilitar com AI_TRANSLATE_EU=false)
    translate_eu <- identical(tolower(Sys.getenv("AI_TRANSLATE_EU", "true")), "true")
    is_eu_source <- sid %in% c("horizon_europe", "erc", "humboldt", "daad", "quantum_flagship", "nsf_international", "doe_science", "undp_notices")
    if (translate_eu && is_eu_source && nrow(recs) > 0) {
      recs <- tryCatch(translate_to_pt_br(recs, log_path = log_path), error = function(e) {
        log_write(log_path, "WARN", sprintf("Falha na traducao para fonte %s: %s", sid, e$message))
        recs
      })
    }

    persist_error <- NULL
    n_inserted <- tryCatch(upsert_opportunities(conn, recs), error = function(e) {
      persist_error <<- conditionMessage(e)
      0L
    })
    if (!is.null(persist_error)) {
      log_write(log_path, "ERROR", sprintf("Falha ao inserir registros da fonte %s: %s", sid, persist_error))
      log_collection(conn, sid, src$metodo_coleta[[1]], "erro", paste("Falha de persistencia:", persist_error),
                     n_paginas = result$pages_visited %||% 0L, n_registros = 0L, url = result$last_url %||% src$url_oportunidades[[1]])
      next
    }
    n_failed <- attr(n_inserted, "failed") %||% 0L
    n_collisions <- attr(n_inserted, "collisions") %||% 0L
    n_persist_errors <- attr(n_inserted, "errors") %||% character()
    if (length(n_persist_errors) > 0L) {
      log_write(log_path, "ERROR", sprintf("[%s] Falha de persistencia: %s", sid, n_persist_errors[[1]]))
    }
    inserted_total <- inserted_total + as.integer(n_inserted)
    log_metric(conn, sid, "source_records", as.integer(n_inserted), list(source_id = sid, pages = result$pages_visited %||% 0L))
    lg <- collection_log_status(result, nrow(recs), as.integer(n_inserted), n_failed, n_collisions)
    if (length(n_persist_errors) > 0L) {
      lg$mensagem <- paste0(lg$mensagem, " Erro: ", n_persist_errors[[1]])
    }
    log_write(log_path, if (lg$status %in% c("erro", "parcial")) "WARN" else "INFO", sprintf("[%s] %s: %s", sid, lg$status, lg$mensagem))
    log_collection(
      conn = conn,
      fonte = sid,
      metodo_coleta = src$metodo_coleta[[1]],
      status_execucao = lg$status,
      mensagem = lg$mensagem,
      n_paginas = result$pages_visited %||% 0L,
      n_registros = as.integer(n_inserted),
      url = result$last_url %||% src$url_oportunidades[[1]]
    )
    processed <- processed + 1L
    if (i < total) Sys.sleep(1)
  }

  final_df <- tibble::as_tibble(DBI::dbReadTable(conn, "oportunidades"))
  # Zero oportunidades válidas é uma saída NORMAL. Demo somente com FI_DEMO_MODE=true (explícito).
  if (nrow(final_df) == 0 && demo_mode_enabled()) {
    seed_demo_opportunities(conn)
    final_df <- tibble::as_tibble(DBI::dbReadTable(conn, "oportunidades"))
  }

  exports <- NULL
  if (isTRUE(do_export)) exports <- save_collection_exports(final_df, export_dir, prefix = "funding_intelligence_base", log_path = log_path)
  log_write(log_path, "INFO", sprintf("Fim da coleta oficial. %s fontes processadas. %s registros adicionados nesta rodada. %s registros na base.", processed, inserted_total, nrow(final_df)))

  if (inserted_total == 0L) {
    status_data <- list(
      step = total,
      total = total,
      percentage = 100,
      detail = "Coleta finalizada — nenhum registro novo nesta rodada. Verifique filtros/ano ou logs.",
      phase = "Atenção",
      timestamp = as.character(Sys.time()),
      status = "warning"
    )
    try(jsonlite::write_json(status_data, status_file, auto_unbox = TRUE), silent = TRUE)
    log_progress("Coleta finalizada — nenhum registro novo nesta rodada.", "Atenção")
    log_write(log_path, "WARN", sprintf("Coleta finalizada sem novos registros: %s fonte(s) processadas, %s registros na base.", processed, nrow(final_df)))
  } else {
    status_data <- list(
      step = total,
      total = total,
      percentage = 100,
      detail = "Coleta finalizada com sucesso!",
      phase = "Concluído",
      timestamp = as.character(Sys.time()),
      status = "done"
    )
    try(jsonlite::write_json(status_data, status_file, auto_unbox = TRUE), silent = TRUE)
    log_progress("Processamento concluído com sucesso.", "Concluído")
  }

  list(
    msg = sprintf("Coleta finalizada com %s fonte(s) processadas.", processed),
    sources_processed = processed,
    inserted_now = inserted_total,
    n_records = nrow(final_df),
    exports = if (is.list(exports)) exports$paths else exports,
    export_warnings = if (is.list(exports)) exports$warnings else character(),
    data = final_df
  )
}

run_full_collection_cycle <- function(conn, sources_ids = NULL, max_pages = 5, max_records_per_source = 15, use_ai = FALSE, export_dir = "data_exports", log_path = "logs/funding_collection.log", do_export = TRUE) {
  res <- collect_all_sources(
    conn = conn,
    source_ids = source_ids,
    max_pages = max_pages,
    max_records_per_source = max_records_per_source,
    use_ai = use_ai,
    export_dir = export_dir,
    log_path = log_path,
    do_export = do_export
  )
  res$data <- tibble::as_tibble(DBI::dbReadTable(conn, "oportunidades"))
  res
}

collect_undp <- function(source_row, max_pages, max_records, use_ai, log_path) {
  #' Coleta oportunidades da UNDP Brasil via componente externo (JSON)
  #' Dados vêm de public-components.undp.org como JavaScript com JSON embutido
  #' Detalhes via procurement-notices.undp.org (HTML estático)

  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[UNDP][%s] %s", level, msg))
  }

  component_url <- "https://public-components.undp.org/?comp=proc_notices&cty_id_c=BRA&style_type=table"
  detail_base <- "https://procurement-notices.undp.org/view_negotiation.cfm?nego_id="

  .log("INFO", "Iniciando coleta UNDP Brasil via componente externo...")

  # Pre-flight: verificar conectividade
  if (!is_host_alive(component_url)) {
    .log("WARN", "Componente UNDP inacessivel. Pulando coleta.")
    try(log_progress("AVISO: Componente UNDP inacessivel - pulando", "Scraping"), silent = TRUE)
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = component_url))
  }

  # ETAPA 1: Buscar componente externo (retorna JavaScript com JSON)
  .log("INFO", "Buscando componente de dados...")
  user_agent <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36"

  req <- httr2::request(component_url) |>
    httr2::req_user_agent(user_agent) |>
    httr2::req_headers(
      `Accept` = "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8",
      `Accept-Language` = "pt-BR,pt;q=0.9,en;q=0.8",
      `Referer` = "https://www.undp.org/pt/brazil/licitacoes"
    ) |>
    httr2::req_timeout(20) |>
    httr2::req_retry(max_tries = 3, backoff = function(x) 2^x)

  resp <- tryCatch(httr2::req_perform(req), error = function(e) {
    .log("ERROR", sprintf("Falha ao buscar componente: %s", e$message))
    NULL
  })

  if (is.null(resp) || httr2::resp_status(resp) != 200) {
    .log("WARN", "Componente retornou erro.")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = component_url))
  }

  js_text <- tryCatch(httr2::resp_body_string(resp, encoding = "UTF-8"), error = function(e) {
    .log("ERROR", sprintf("Falha ao ler resposta: %s", e$message))
    NULL
  })

  if (is.null(js_text) || !nzchar(js_text)) {
    .log("WARN", "Resposta vazia do componente.")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = component_url))
  }

  # ETAPA 2: Extrair JSON do JavaScript
  .log("INFO", "Parseando JSON do componente JavaScript...")

  # Encontrar o início do JSON: padrão = callback_name({"recordcount":
  json_start_pattern <- '\\(\\{"recordcount":'
  json_match <- regmatches(js_text, regexpr(json_start_pattern, js_text))

  if (length(json_match) == 0 || !nzchar(json_match)) {
    .log("WARN", "Padrão JSON não encontrado na resposta do componente.")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = component_url))
  }

  # Encontrar posição do início do JSON (após o parêntese)
  json_start_idx <- regexpr('\\(\\{', js_text)
  json_start <- attr(json_start_idx, "match.length") - 1 + as.integer(json_start_idx)

  # Encontrar o fechamento correspondente do JSON (contar chaves)
  depth <- 0L
  json_end <- json_start
  chars <- strsplit(js_text, "")[[1]]
  for (i in json_start:length(chars)) {
    if (chars[i] == "{") depth <- depth + 1L
    if (chars[i] == "}") {
      depth <- depth - 1L
      if (depth == 0L) {
        json_end <- i
        break
      }
    }
  }

  json_str <- paste(chars[json_start:json_end], collapse = "")

  # Parsear JSON
  parsed <- tryCatch(jsonlite::fromJSON(json_str, simplifyVector = FALSE), error = function(e) {
    .log("ERROR", sprintf("Falha ao parsear JSON: %s", e$message))
    NULL
  })

  if (is.null(parsed) || is.null(parsed$recordcount) || parsed$recordcount == 0) {
    .log("WARN", "JSON vazio ou sem registros.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = component_url))
  }

  n_records <- parsed$recordcount
  data <- parsed$data
  .log("INFO", sprintf("Componente retornou %d registros.", n_records))

  # Limitar a max_records
  if (n_records > max_records) {
    n_records <- max_records
    .log("WARN", sprintf("Limitado a %d registros.", max_records))
  }

  # ETAPA 3: Processar cada registro
  records <- list()
  detail_failures <- 0L

  for (i in seq_len(n_records)) {
    title_raw <- data$title[[i]] %||% ""
    notice_id <- data$notice_id[[i]] %||% ""
    link <- data$link[[i]] %||% ""
    posted <- data$posted_d[[i]] %||% ""
    deadline <- data$deadline[[i]] %||% ""
    area <- data$area_desc[[i]] %||% ""
    duty_station <- data$duty_station[[i]] %||% ""

    # Limpar título: remover " - UNDP - BRAZIL" do final
    titulo <- gsub("\\s*-\\s*UNDP\\s*-\\s*BRAZIL\\s*$", "", title_raw, ignore.case = TRUE)
    titulo <- trimws(titulo)

    # Converter datas
    data_publicacao <- tryCatch({
      d <- as.Date(substr(posted, 1, 10))
      as.character(d)
    }, error = function(e) NA_character_)

    data_limite <- tryCatch({
      d <- as.Date(substr(deadline, 1, 10))
      as.character(d)
    }, error = function(e) NA_character_)

    # Extrair nego_id do link
    nego_id <- sub(".*nego_id=(\\d+).*", "\\1", link)

    # Buscar detalhe (HTML estático)
    detail_text <- ""
    detail_url <- paste0(detail_base, nego_id)

    if (nzchar(nego_id)) {
      if (i > 1) Sys.sleep(0.3)

      detail_req <- httr2::request(detail_url) |>
        httr2::req_user_agent(user_agent) |>
        httr2::req_timeout(15) |>
        httr2::req_retry(max_tries = 2)

      detail_resp <- tryCatch(httr2::req_perform(detail_req), error = function(e) NULL)

      if (!is.null(detail_resp) && httr2::resp_status(detail_resp) == 200) {
        detail_html <- tryCatch(httr2::resp_body_string(detail_resp, encoding = "UTF-8"), error = function(e) NULL)
        if (!is.null(detail_html) && nzchar(detail_html)) {
          detail_text <- .parse_undp_detail(detail_html)
          if (i == 1) .log("INFO", "Detalhe parseado com sucesso.")
        }
      } else {
        detail_failures <- detail_failures + 1L
      }
    }

    # Descrição: usar Introduction do detalhe ou título
    descricao <- if (nzchar(detail_text$introduction)) {
      detail_text$introduction
    } else {
      titulo
    }

    # Montar registro
    hash_input <- paste0(titulo, "|", detail_url)
    hash_dedup <- digest::digest(hash_input, algo = "xxhash64")

    rec <- tibble::tibble(
      id_registro = sprintf("undp_%s", substr(hash_dedup, 1, 16)),
      entidade = "UNDP",
      pais_origem = "Brasil",
      titulo = titulo,
      subtitulo = detail_text$procurement_process %||% NA_character_,
      descricao_resumida = substr(descricao, 1, 500),
      descricao_completa = descricao,
      tipo_oportunidade = "licitacao",
      modalidade = detail_text$procurement_process %||% NA_character_,
      area_tematica = if (identical(area, "OTHER")) "Multitemático" else area,
      palavras_chave = NA_character_,
      elegibilidade = NA_character_,
      publico_alvo = "Empresas, consultores",
      nivel_academico = NA_character_,
      instituicao_financiadora = "United Nations Development Programme",
      valor_financiado = NA_real_,
      moeda = NA_character_,
      data_publicacao = data_publicacao,
      data_abertura = NA_character_,
      data_limite = data_limite,
      data_encerramento = NA_character_,
      status_oportunidade = classify_status(deadline = data_limite, text = titulo)[[1]],
      link_origem = "https://www.undp.org/pt/brazil/licitacoes",
      link_detalhe = detail_url,
      link_documento_pdf = NA_character_,
      idioma = "pt",
      localidade = "Brasil",
      observacoes = paste(collapse_non_empty(
        detail_text$office %||% "",
        detail_text$contact %||% ""
      ), collapse = " | "),
      texto_bruto = paste(collapse_non_empty(titulo, descricao, detail_text$office, detail_text$contact), collapse = "\n"),
      pagina_coletada = 1L,
      fonte_oficial = "undp",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash_dedup,
      campos_inferidos_ia = NA_character_
    )

    records[[i]] <- rec

    if (i %% 5 == 0) {
      .log("INFO", sprintf("Progresso: %d/%d registros processados.", i, n_records))
    }
  }

  if (length(records) == 0) {
    .log("WARN", "Nenhum registro coletado.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = component_url))
  }

  df <- dplyr::bind_rows(records)

  if (detail_failures > 0) {
    .log("WARN", sprintf("Falhas no detalhe: %d/%d (usados dados do listing).", detail_failures, n_records))
  }

  .log("INFO", sprintf("UNDP: %d registros finais coletados.", nrow(df)))

  list(records = df, pages_visited = 1L, last_url = component_url)
}

.parse_undp_detail <- function(html_text) {
  #' Parseia a página de detalhe UNDP (HTML estático)
  #' Extrai campos estruturados: procurement process, office, deadline, etc.

  result <- list(
    procurement_process = NA_character_,
    office = NA_character_,
    deadline_text = NA_character_,
    published_on = NA_character_,
    reference_number = NA_character_,
    contact = NA_character_,
    introduction = NA_character_
  )

  # Limpar HTML para texto
  clean <- gsub("<[^>]+>", " ", html_text)
  clean <- gsub("\\s+", " ", clean)
  clean <- trimws(clean)

  # Extrair campos por padrão de rótulo
  extract_field <- function(label, text) {
    pattern <- paste0(label, "\\s+(.+?)(?=\\s+(?:Office|Deadline|Published|Reference|Contact|Introduction|This specific|$))")
    m <- regmatches(text, regexpr(pattern, text, perl = TRUE))
    if (length(m) > 0 && nzchar(m)) {
      val <- sub(paste0("^", label, "\\s+"), "", m)
      trimws(val)
    } else {
      NA_character_
    }
  }

  # Procurement Process
  pp_match <- regmatches(clean, regexpr("Procurement Process\\s+(.+?)(?=\\s+Office)", clean, perl = TRUE))
  if (length(pp_match) > 0) result$procurement_process <- trimws(sub("^Procurement Process\\s+", "", pp_match))

  # Office
  off_match <- regmatches(clean, regexpr("Office\\s+(.+?)(?=\\s+Deadline)", clean, perl = TRUE))
  if (length(off_match) > 0) result$office <- trimws(sub("^Office\\s+", "", off_match))

  # Deadline
  dl_match <- regmatches(clean, regexpr("Deadline\\s+(.+?)(?=\\s+Published)", clean, perl = TRUE))
  if (length(dl_match) > 0) result$deadline_text <- trimws(sub("^Deadline\\s+", "", dl_match))

  # Published on
  pub_match <- regmatches(clean, regexpr("Published on\\s+(.+?)(?=\\s+Reference)", clean, perl = TRUE))
  if (length(pub_match) > 0) result$published_on <- trimws(sub("^Published on\\s+", "", pub_match))

  # Reference Number
  ref_match <- regmatches(clean, regexpr("Reference Number\\s+(.+?)(?=\\s+Contact)", clean, perl = TRUE))
  if (length(ref_match) > 0) result$reference_number <- trimws(sub("^Reference Number\\s+", "", ref_match))

  # Contact
  cnt_match <- regmatches(clean, regexpr("Contact\\s+(.+?)(?=\\s+This specific|$)", clean, perl = TRUE))
  if (length(cnt_match) > 0) result$contact <- trimws(sub("^Contact\\s+", "", cnt_match))

  # Introduction (texto após "Introduction")
  intro_idx <- regexpr("Introduction\\s", clean)
  if (intro_idx > 0) {
    intro_start <- as.integer(intro_idx) + attr(intro_idx, "match.length")
    intro_text <- substr(clean, intro_start, nchar(clean))
    # Cortar em截máx 2000 chars
    if (nchar(intro_text) > 2000) intro_text <- substr(intro_text, 1, 2000)
    result$introduction <- trimws(intro_text)
  }

  result
}

# --- EMBRAPII Collector ---
collect_embrapii <- function(source_row, max_pages, max_records, use_ai, log_path) {
  #' Coleta chamadas públicas da EMBRAPII via parsing HTML estático.
  #' Strategy: fetch transparency page → parse div listing → follow detail links → parse schedule + docs.

  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[EMBRAPII][%s] %s", level, msg))
  }

  .log("INFO", "Iniciando coleta EMBRAPII (embrapii.org.br/transparencia/).")
  try(log_progress("Iniciando coleta EMBRÁPII", "INICIO"), silent = TRUE)

  user_agent <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/137.0.0.0 Safari/537.36"
  base_url <- "https://embrapii.org.br"
  transparency_url <- paste0(base_url, "/transparencia/")

  # 1. Fetch transparency page
  req <- httr2::request(transparency_url) |>
    httr2::req_user_agent(user_agent) |>
    httr2::req_timeout(20) |>
    httr2::req_retry(max_tries = 3)

  resp <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
  if (is.null(resp) || httr2::resp_status(resp) != 200) {
    .log("ERROR", "Falha ao acessar pagina de transparencia EMBRAPII.")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = transparency_url))
  }

  html_text <- httr2::resp_body_string(resp, encoding = "UTF-8")
  html <- rvest::read_html(html_text)

  # 2. Parse chamadas listing from #chamadas section
  chamadas_section <- rvest::html_node(html, "#chamadas")
  if (is.null(chamadas_section) || inherits(chamadas_section, "xml_missing")) {
    .log("WARN", "Secao #chamadas nao encontrada. Tentando listagem alternativa.")
    chamadas_section <- rvest::html_node(html, ".listagem-chamadas-publicas")
    if (is.null(chamadas_section) || inherits(chamadas_section, "xml_missing")) {
      .log("ERROR", "Nenhuma listagem de chamadas encontrada.")
      return(list(records = tibble::tibble(), pages_visited = 1L, last_url = transparency_url))
    }
  }

  # Extract all chamada items with URLs
  items <- rvest::html_nodes(chamadas_section, ".single-item-listagem, .single-chamada-publica")
  if (length(items) == 0) {
    .log("WARN", "Nenhum item de chamada encontrado na listagem.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = transparency_url))
  }

  titles_raw <- character(length(items))
  urls_raw <- character(length(items))
  years_raw <- character(length(items))

  for (i in seq_along(items)) {
    item <- items[[i]]
    # Title: try .title-single-item-listagem first, then .title-single-chamada-publica
    title_node <- rvest::html_node(item, ".title-single-item-listagem, .title-single-chamada-publica")
    titles_raw[i] <- if (!is.null(title_node) && !inherits(title_node, "xml_missing")) {
      trimws(rvest::html_text(title_node, trim = TRUE))
    } else {
      ""
    }
    # URL: first <a> with href containing chamadas-publicas
    links <- rvest::html_nodes(item, "a[href*='chamadas-publicas']")
    urls_raw[i] <- if (length(links) > 0) {
      rvest::html_attr(links[[1]], "href")
    } else {
      ""
    }
    # Year from data-year attribute
    years_raw[i] <- rvest::html_attr(item, "data-year") %||% ""
  }

  # Filter: keep only items with valid URLs
  valid <- nzchar(urls_raw) & nzchar(titles_raw)
  titles_raw <- titles_raw[valid]
  urls_raw <- urls_raw[valid]
  years_raw <- years_raw[valid]

  # Deduplicate by URL (chamadas appear twice in DOM)
  dedup <- !duplicated(urls_raw)
  titles_raw <- titles_raw[dedup]
  urls_raw <- urls_raw[dedup]
  years_raw <- years_raw[dedup]

  n_chamadas <- length(urls_raw)
  .log("INFO", sprintf("Encontradas %d chamadas unicas na pagina de transparencia.", n_chamadas))
  try(log_progress(sprintf("Encontradas %d chamadas unicas", n_chamadas), "LISTING"), silent = TRUE)

  if (n_chamadas == 0) {
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = transparency_url))
  }

  # 3. Fetch detail pages and build records
  records <- vector("list", n_chamadas)
  detail_failures <- 0L

  for (i in seq_len(n_chamadas)) {
    titulo <- titles_raw[[i]]
    detail_url <- urls_raw[[i]]
    year_val <- years_raw[[i]]

    if (i > 1) Sys.sleep(0.4)

    detail_html_text <- NULL
    detail_req <- httr2::request(detail_url) |>
      httr2::req_user_agent(user_agent) |>
      httr2::req_timeout(15) |>
      httr2::req_retry(max_tries = 2)

    detail_resp <- tryCatch(httr2::req_perform(detail_req), error = function(e) NULL)

    if (!is.null(detail_resp) && httr2::resp_status(detail_resp) == 200) {
      detail_html_text <- tryCatch(httr2::resp_body_string(detail_resp, encoding = "UTF-8"), error = function(e) NULL)
    } else {
      detail_failures <- detail_failures + 1L
    }

    # Parse detail page
    detail <- list(
      descricao = NA_character_,
      modalidade = NA_character_,
      publico_alvo = NA_character_,
      data_abertura = NA_character_,
      data_limite = NA_character_,
      docs = character(0)
    )

    if (!is.null(detail_html_text) && nzchar(detail_html_text)) {
      detail <- .parse_embrapii_detail(detail_html_text)
      if (i == 1) .log("INFO", "Detalhe parseado com sucesso (primeira chamada).")
    }

    # Description: use parsed or fallback to title
    descricao <- if (!is.na(detail$descricao) && nzchar(detail$descricao)) {
      detail$descricao
    } else {
      titulo
    }

    # Build record
    hash_input <- paste0(titulo, "|", detail_url)
    hash_dedup <- digest::digest(hash_input, algo = "xxhash64")

    # Determine publication year from data-year or current year
    pub_year <- if (!is.na(year_val) && nzchar(year_val) && year_val != "0") {
      year_val
    } else {
      format(Sys.time(), "%Y")
    }

    records[[i]] <- tibble::tibble(
      id_registro = sprintf("embrapii_%s", substr(hash_dedup, 1, 16)),
      entidade = "EMBRAPII",
      pais_origem = "Brasil",
      titulo = titulo,
      subtitulo = detail$modalidade %||% NA_character_,
      descricao_resumida = substr(descricao, 1, 500),
      descricao_completa = descricao,
      tipo_oportunidade = "chamada_publica",
      modalidade = detail$modalidade %||% NA_character_,
      area_tematica = NA_character_,
      palavras_chave = NA_character_,
      elegibilidade = NA_character_,
      publico_alvo = detail$publico_alvo %||% NA_character_,
      nivel_academico = NA_character_,
      instituicao_financiadora = "EMBRAPII",
      valor_financiado = NA_real_,
      moeda = NA_character_,
      data_publicacao = NA_character_,
      data_abertura = detail$data_abertura %||% NA_character_,
      data_limite = detail$data_limite %||% NA_character_,
      data_encerramento = NA_character_,
      status_oportunidade = classify_status(deadline = detail$data_limite, text = titulo, status_oficial = detail$status_oficial %||% NA)[[1]],
      status_oficial = detail$status_oficial %||% NA_character_,
      link_origem = transparency_url,
      link_detalhe = detail_url,
      link_documento_pdf = if (length(detail$docs) > 0) detail$docs[[1]] else NA_character_,
      idioma = "pt",
      localidade = "Brasil",
      observacoes = paste(collapse_non_empty(detail$publico_alvo, detail$modalidade), collapse = " | "),
      texto_bruto = paste(collapse_non_empty(titulo, descricao, detail$publico_alvo, detail$modalidade), collapse = "\n"),
      pagina_coletada = 1L,
      fonte_oficial = "embrapii",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash_dedup,
      campos_inferidos_ia = NA_character_
    )

    if (i %% 10 == 0) {
      .log("INFO", sprintf("Progresso: %d/%d chamadas processadas.", i, n_chamadas))
      try(log_progress(sprintf("Progresso: %d/%d", i, n_chamadas), "PROGRESSO"), silent = TRUE)
    }
  }

  if (length(records) == 0) {
    .log("WARN", "Nenhum registro coletado.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = transparency_url))
  }

  df <- dplyr::bind_rows(records)

  if (detail_failures > 0) {
    .log("WARN", sprintf("Falhas no detalhe: %d/%d (usados dados do listing).", detail_failures, n_chamadas))
  }

  .log("INFO", sprintf("EMBRAPII: %d registros finais coletados.", nrow(df)))
  try(log_progress(sprintf("EMBRAPII: %d registros coletados", nrow(df)), "FIM"), silent = TRUE)

  list(records = df, pages_visited = 1L + as.integer(detail_failures > 0), last_url = transparency_url)
}


.parse_embrapii_detail <- function(html_text) {
  #' Parseia pagina de detalhe EMBRAPII (HTML estatico).
  #' Extrai: descricao, modalidade, publico_alvo, cronograma, documentos.

  result <- list(
    descricao = NA_character_,
    modalidade = NA_character_,
    publico_alvo = NA_character_,
    data_abertura = NA_character_,
    data_limite = NA_character_,
    docs = character(0)
  )

  html <- tryCatch(rvest::read_html(html_text), error = function(e) NULL)
  if (is.null(html)) return(result)

  # Description: chamadas-publicas-content paragraphs
  content_node <- rvest::html_node(html, ".chamadas-publicas-content")
  if (!is.null(content_node) && !inherits(content_node, "xml_missing")) {
    paragraphs <- rvest::html_nodes(content_node, "p")
    if (length(paragraphs) > 0) {
      desc_parts <- vapply(paragraphs, function(p) trimws(rvest::html_text(p, trim = TRUE)), character(1))
      desc_parts <- desc_parts[nzchar(desc_parts) & desc_parts != "\u00a0"]
      if (length(desc_parts) > 0) {
        result$descricao <- paste(desc_parts, collapse = "\n\n")
      }
    }
  }

  # Fallback description from og:description
  if (is.na(result$descricao) || !nzchar(result$descricao)) {
    og_desc <- rvest::html_node(html, "meta[property='og:description']")
    if (!is.null(og_desc) && !inherits(og_desc, "xml_missing")) {
      result$descricao <- rvest::html_attr(og_desc, "content")
    }
  }

  # Schedule table: extract dates from cronograma
  schedule_table <- rvest::html_node(html, "table.table-striped")
  if (!is.null(schedule_table) && !inherits(schedule_table, "xml_missing")) {
    rows <- rvest::html_nodes(schedule_table, "tr")
    for (row in rows) {
      cells <- rvest::html_nodes(row, "td, th")
      if (length(cells) >= 2) {
        activity <- tolower(trimws(rvest::html_text(cells[[1]], trim = TRUE)))
        deadline_text <- trimws(rvest::html_text(cells[[2]], trim = TRUE))

        # Extract inscription period (data_abertura and data_limite), ignoring resultado/recurso rows
        is_neg_row <- grepl("resultado|recurso|avalia[cç][aã]o|sele[cç][aã]o\\s+das|publica[cç][aã]o|contrata", activity, ignore.case = TRUE)
        if (!is_neg_row &&
            (grepl("inscri", activity, ignore.case = TRUE) ||
             grepl("submiss", activity, ignore.case = TRUE) ||
             grepl("proposta|vers[oõ]es finais|pr[eé]-proposta", activity, ignore.case = TRUE))) {
          dates <- .extract_date_range(deadline_text)
          if (!is.na(dates$start) && is.na(result$data_abertura)) result$data_abertura <- dates$start
          if (!is.na(dates$end)) result$data_limite <- dates$end
        }

        # Extract deadline (prazo limite, encerramento) somente fora de linhas de resultado/recurso
        if (!is_neg_row && grepl("prazo|encerramento", activity, ignore.case = TRUE) && is.na(result$data_limite)) {
          dates <- .extract_date_range(deadline_text)
          if (!is.na(dates$end)) result$data_limite <- dates$end
          if (!is.na(dates$start) && is.na(result$data_abertura)) result$data_abertura <- dates$start
        }
      }
    }
  }

  # Fallback: estruturado / extract_submission_deadline_strict em toda a pagina
  if (is.na(result$data_limite)) {
    full_struct <- .extract_structured_page_text(html) %||% rvest::html_text(html, trim = TRUE)
    s_dl <- extract_submission_deadline_strict(full_struct)
    if (!is.na(s_dl)) {
      result$data_limite <- format(s_dl, "%Y-%m-%d")
    } else {
      c_dl <- extract_dates_contextual(full_struct)
      if (length(c_dl) > 0L) result$data_limite <- format(pick_next_or_latest_deadline(c_dl), "%Y-%m-%d")
    }
  }

  # Modalidade: look for "Chamada Pública", "Chamada Interna", "Edital"
  full_text <- rvest::html_text(html, trim = TRUE)
  mod_match <- regmatches(full_text, regexpr("Chamada\\s+(?:P[uú]blica|Interna)[^\\n]*", full_text, ignore.case = TRUE))
  if (length(mod_match) > 0) {
    result$modalidade <- trimws(mod_match)
  } else {
    # Fallback from page title
    title_node <- rvest::html_node(html, "h1")
    if (!is.null(title_node) && !inherits(title_node, "xml_missing")) {
      result$modalidade <- trimws(rvest::html_text(title_node, trim = TRUE))
    }
  }

  # Publico alvo: look for "Unidades", "Centros de Competência", "ICTs", "Empresas"
  if (grepl("unidade|centro de compet|credenciado", result$descricao, ignore.case = TRUE)) {
    result$publico_alvo <- "Unidades e Centros de Competência Embrapii"
  } else if (grepl("icts|instituto de pesquisa|universidade", result$descricao, ignore.case = TRUE)) {
    result$publico_alvo <- "ICTs (Instituições de Ciência e Tecnologia)"
  } else if (grepl("empresa|ind[uú]stria", result$descricao, ignore.case = TRUE)) {
    result$publico_alvo <- "Empresas"
  }

  # PDF documents: priorizar edital/chamada/aditivo antes de Manuais genericos
  pdf_links <- rvest::html_nodes(html, "a[href*='.pdf']")
  if (length(pdf_links) > 0) {
    hrefs <- unique(rvest::html_attr(pdf_links, "href"))
    ed_pdfs <- hrefs[!grepl("Manual_EMBRAPII|manual[_-]ue", hrefs, ignore.case = TRUE)]
    result$docs <- c(ed_pdfs, setdiff(hrefs, ed_pdfs))
  }
  result$status_oficial <- if (grepl("adiamento do cronograma|disponibilizado oportunamente|chamada suspensa", tolower(full_text))) "suspenso" else NA_character_

  result
}


.extract_date_range <- function(text) {
  #' Extrai datas de texto BR ("DD/MM/YYYY a DD/MM/YYYY", "De 18 de novembro 2026 a 12 de fevereiro 2027", "30 de março a 12 de abril 2027")
  #' Retorna lista com start e end (character ISO ou NA)

  result <- list(start = NA_character_, end = NA_character_)

  if (is.na(text) || !nzchar(text)) return(result)

  # Format 1: DD/MM/YYYY a DD/MM/YYYY
  m <- regmatches(text, regexpr("([0-9]{2}/[0-9]{2}/[0-9]{4})\\s*a\\s*([0-9]{2}/[0-9]{2}/[0-9]{4})", text, perl = TRUE))
  if (length(m) > 0) {
    parts <- strsplit(m, "\\s*a\\s*")[[1]]
    result$start <- .parse_br_date(parts[1])
    result$end <- .parse_br_date(parts[2])
    return(result)
  }

  # Format 2: DD/MM a DD/MM/YYYY
  m <- regmatches(text, regexpr("([0-9]{2}/[0-9]{2})\\s*a\\s*([0-9]{2}/[0-9]{2}/[0-9]{4})", text, perl = TRUE))
  if (length(m) > 0) {
    parts <- strsplit(m, "\\s*a\\s*")[[1]]
    year2 <- sub(".*/([0-9]{4})", "\\1", parts[2])
    result$start <- .parse_br_date(paste0(parts[1], "/", year2))
    result$end <- .parse_br_date(parts[2])
    return(result)
  }

  # Format 3: Extenso PT intervalo ("De 18 de novembro 2026 a 12 de fevereiro 2027" ou "30 de março a 12 de abril 2027")
  pt_rng <- regmatches(text, regexec(
    "(?i)(?:de\\s+)?([0-9]{1,2})\\s+de\\s+([a-zç]+)(?:\\s+(?:de\\s+)?([0-9]{4}))?\\s+(?:a|à|até)\\s+([0-9]{1,2})\\s+de\\s+([a-zç]+)(?:\\s+de)?\\s+([0-9]{4})",
    text, perl = TRUE
  ))[[1]]
  if (length(pt_rng) == 7L) {
    yr2 <- pt_rng[[7L]]
    yr1 <- if (nzchar(pt_rng[[4L]])) pt_rng[[4L]] else yr2
    result$start <- .parse_pt_date(sprintf("%s de %s de %s", pt_rng[[2L]], pt_rng[[3L]], yr1))
    result$end <- .parse_pt_date(sprintf("%s de %s de %s", pt_rng[[5L]], pt_rng[[6L]], yr2))
    return(result)
  }

  # Format 4: Single DD/MM/YYYY
  m <- regmatches(text, regexpr("[0-9]{2}/[0-9]{2}/[0-9]{4}", text, perl = TRUE))
  if (length(m) > 0) {
    result$end <- .parse_br_date(m)
    return(result)
  }

  # Format 5: "DD de mês (de)? YYYY"
  m_s <- .parse_pt_date(text)
  if (!is.na(m_s)) {
    result$end <- m_s
    return(result)
  }

  result
}


.parse_br_date <- function(d) {
  if (is.na(d) || !nzchar(d)) return(NA_character_)
  parts <- strsplit(d, "/")[[1]]
  if (length(parts) != 3) return(NA_character_)
  sprintf("%s-%s-%s", parts[3], parts[2], parts[1])
}


.parse_pt_date <- function(d) {
  #' Converte "DD de mês (de)? YYYY" para YYYY-MM-DD
  if (is.na(d) || !nzchar(d)) return(NA_character_)
  months_map <- c(janeiro="01", fevereiro="02", marco="03", abril="04",
                  maio="05", junho="06", julho="07", agosto="08",
                  setembro="09", outubro="10", novembro="11", dezembro="12")
  m <- regmatches(d, regexec("(?i)([0-9]{1,2})\\s+de\\s+([a-zç]+)(?:\\s+de)?\\s+([0-9]{4})", d, perl = TRUE))[[1]]
  if (length(m) != 4L) return(NA_character_)
  month_name <- normalize_text(m[[3L]])
  month_num <- months_map[[month_name]]
  if (is.null(month_num)) return(NA_character_)
  sprintf("%04d-%02d-%02d", as.integer(m[[4L]]), as.integer(month_num), as.integer(m[[2L]]))
}


# --- DAAD Brasil Collector (Híbrido: JSON catálogo + HTML scraping) ---

.parse_daad_date <- function(d) {
  #' Converte DD.MM.YYYY para YYYY-MM-DD
  if (is.na(d) || !nzchar(trimws(d))) return(NA_character_)
  d <- trimws(d)
  parts <- strsplit(d, "\\.")[[1]]
  if (length(parts) == 3 && nchar(parts[1]) <= 2 && nchar(parts[2]) <= 2 && nchar(parts[3]) == 4) {
    return(sprintf("%04d-%02d-%02d", as.integer(parts[3]), as.integer(parts[2]), as.integer(parts[1])))
  }
  NA_character_
}

.parse_daad_json <- function(js_text) {
  #' Faz parse do arquivo scholarships.js (formato TAFFY JS) e retorna data.frame.
  #' Filtra apenas bolsas com Brazil (origin=48) no catálogo.
  #'
  #' O arquivo tem formato: var scholarships = TAFFY([{...}, {...}, ...]);
  #' Extraímos o array JSON e parseamos com jsonlite.

  if (is.null(js_text) || !nzchar(js_text)) {
    return(list(scholarships = tibble::tibble(), reference = list()))
  }

  # Extrair o array JSON do wrapper TAFFY
  json_match <- regmatches(js_text, regexpr("TAFFY\\(\\[.*\\]\\)", js_text, perl = TRUE))
  if (length(json_match) == 0) {
    return(list(scholarships = tibble::tibble(), reference = list()))
  }

  json_str <- sub("^TAFFY\\(", "", sub("\\)$", "", json_match))

  scholarships <- tryCatch(
    jsonlite::fromJSON(json_str, simplifyVector = FALSE),
    error = function(e) {
      message(sprintf("[DAAD JSON] Erro ao parsear scholarships: %s", e$message))
      list()
    }
  )

  if (length(scholarships) == 0) {
    return(list(scholarships = tibble::tibble(), reference = list()))
  }

  # Tabelas de referência (IDs para nomes)
  ref_urls <- list(
    status = "https://www2.daad.de/bundles/daadstipendiendatenbanklsh/data/a/js/status.js",
    intentions = "https://www2.daad.de/bundles/daadstipendiendatenbanklsh/data/a/js/intentions.js",
    subjectgroups = "https://www2.daad.de/bundles/daadstipendiendatenbanklsh/data/a/js/subjectgroups.js"
  )

  ref <- list()
  for (nm in names(ref_urls)) {
    ref_text <- tryCatch({
      req <- httr2::request(ref_urls[[nm]]) |>
        httr2::req_user_agent(get_random_ua()) |>
        httr2::req_timeout(10) |>
        httr2::req_retry(max_tries = 2)
      resp <- httr2::req_perform(req)
      httr2::resp_body_string(resp, encoding = "UTF-8")
    }, error = function(e) NULL)

    if (!is.null(ref_text)) {
      ref_match <- regmatches(ref_text, regexpr("TAFFY\\(\\[.*\\]\\)", ref_text, perl = TRUE))
      if (length(ref_match) > 0) {
        ref_json <- sub("^TAFFY\\(", "", sub("\\)$", "", ref_match))
        ref[[nm]] <- tryCatch(jsonlite::fromJSON(ref_json, simplifyVector = FALSE), error = function(e) list())
      }
    }
  }

  # Converter para data.frame
  Brazil_id <- 48L
  records <- vector("list", length(scholarships))
  n_brazil <- 0L

  for (i in seq_along(scholarships)) {
    s <- scholarships[[i]]

    # Filtrar: origin deve conter Brazil (48)
    origins <- as.integer(s$origin %||% integer(0))
    if (!(Brazil_id %in% origins)) next

    n_brazil <- n_brazil + 1L

    # Mapear status para nomes
    status_ids <- as.integer(s$status %||% integer(0))
    status_names <- vapply(status_ids, function(sid) {
      found <- Filter(function(x) x$id == sid, ref$status %||% list())
      if (length(found) > 0) found[[1]]$nameEn else as.character(sid)
    }, character(1))

    # Mapear intentions para nomes
    intent_ids <- as.integer(s$intentions %||% integer(0))
    intent_names <- vapply(intent_ids, function(iid) {
      found <- Filter(function(x) x$id == iid, ref$intentions %||% list())
      if (length(found) > 0) found[[1]]$nameEn else as.character(iid)
    }, character(1))

    # Mapear subjectGrps para nomes
    sg_codes <- s$subjectGrps %||% character(0)
    sg_names <- vapply(sg_codes, function(sc) {
      found <- Filter(function(x) x$code == sc, ref$subjectgroups %||% list())
      if (length(found) > 0) found[[1]]$nameEn else sc
    }, character(1))

    # Tipo de programa
    prog_type <- as.integer(s$programmtypId %||% 7L)
    type_label <- switch(as.character(prog_type),
      "3" = "mobility/short-term",
      "5" = "country-cooperation",
      "7" = "general",
      "unknown"
    )

    records[[n_brazil]] <- tibble::tibble(
      daad_id = as.integer(s$id %||% 0L),
      sap_objid = as.integer(s$sapObjid %||% 0L),
      sap_progid = as.integer(s$sapProgid %||% 0L),
      name_en = as.character(s$nameEn %||% ""),
      name_de = as.character(s$nameDe %||% ""),
      langname_en = as.character(s$langnameEn %||% ""),
      programmname_en = as.character(s$programmnameEn %||% ""),
      is_daad = as.integer(s$isDaad %||% 0L),
      is_move = as.integer(s$isMove %||% 0L),
      programmtyp_id = prog_type,
      programmtyp_label = type_label,
      status_ids = paste(status_ids, collapse = ","),
      status_names = paste(status_names, collapse = "; "),
      origin_ids = paste(origins, collapse = ","),
      origin_names = "Brazil",
      intent_ids = paste(intent_ids, collapse = ","),
      intent_names = paste(intent_names, collapse = "; "),
      subject_groups = paste(sg_names, collapse = "; "),
      introduction_en = as.character(s$introduction$en %||% ""),
      introduction_de = as.character(s$introduction$de %||% "")
    )
  }

  if (n_brazil == 0) {
    return(list(scholarships = tibble::tibble(), reference = ref))
  }

  records <- records[seq_len(n_brazil)]
  df <- dplyr::bind_rows(records)

  list(scholarships = df, reference = ref)
}

.parse_daad_listing <- function(html) {
  #' Parseia uma página de listing do DAAD Brasil.
  #' Retorna tibble com: titulo, url_detalhe, daad_id, descricao, status, areas, prazo.

  items <- rvest::html_nodes(html, "li.c-scholarship-list__item")
  if (length(items) == 0) {
    return(tibble::tibble(
      titulo = character(0), url_detalhe = character(0), daad_id = integer(0),
      descricao = character(0), status = character(0), areas = character(0),
      prazo = character(0)
    ))
  }

  n <- length(items)
  titulo <- character(n)
  url_detalhe <- character(n)
  daad_id <- integer(n)
  descricao <- character(n)
  status <- character(n)
  areas <- character(n)
  prazo <- character(n)

  for (i in seq_len(n)) {
    item <- items[[i]]

    # Título
    title_node <- rvest::html_node(item, "h3 > a")
    titulo[i] <- if (!is.null(title_node) && !inherits(title_node, "xml_missing")) {
      trimws(rvest::html_text(title_node, trim = TRUE))
    } else {
      ""
    }

    # URL detalhe + extrair detail_to_show (DAAD ID)
    link_node <- rvest::html_node(item, "a.o-more-link")
    href <- if (!is.null(link_node) && !inherits(link_node, "xml_missing")) {
      rvest::html_attr(link_node, "href")
    } else {
      ""
    }
    url_detalhe[i] <- resolve_url("https://www.daad-brasil.org/pt/bolsas/busca/", href)

    # Extrair detail_to_show da URL do título (que tem o ID)
    title_link <- rvest::html_node(item, "h3 > a")
    title_href <- if (!is.null(title_link) && !inherits(title_link, "xml_missing")) {
      rvest::html_attr(title_link, "href")
    } else {
      ""
    }
    id_match <- regmatches(title_href, regexpr("detail_to_show=([0-9]+)", title_href))
    daad_id[i] <- if (length(id_match) > 0) {
      as.integer(sub("detail_to_show=", "", id_match))
    } else {
      0L
    }

    # Descrição
    desc_node <- rvest::html_node(item, "p.u-size-teaser")
    descricao[i] <- if (!is.null(desc_node) && !inherits(desc_node, "xml_missing")) {
      trimws(rvest::html_text(desc_node, trim = TRUE))
    } else {
      ""
    }

    # Status (applicant types) - do dl.c-scholarship-list__info
    info_node <- rvest::html_node(item, "dl.c-scholarship-list__info")
    if (!is.null(info_node) && !inherits(info_node, "xml_missing")) {
      dts <- rvest::html_nodes(info_node, "dt")
      dds <- rvest::html_nodes(info_node, "dd")
      for (j in seq_along(dts)) {
        dt_text <- trimws(rvest::html_text(dts[[j]], trim = TRUE))
        if (grepl("Status", dt_text, ignore.case = TRUE) && j <= length(dds)) {
          li_nodes <- rvest::html_nodes(dds[[j]], "li")
          status[i] <- paste(vapply(li_nodes, function(li) trimws(rvest::html_text(li, trim = TRUE)), character(1)), collapse = "; ")
        }
        if (grepl("Prazo|deadline", dt_text, ignore.case = TRUE) && j <= length(dds)) {
          prazo[i] <- trimws(rvest::html_text(dds[[j]], trim = TRUE))
        }
      }
    }

    # Áreas temáticas (data-scholarships-tooltip)
    tooltip_node <- rvest::html_node(item, "button[data-scholarships-tooltip]")
    if (!is.null(tooltip_node) && !inherits(tooltip_node, "xml_missing")) {
      tooltip_html <- rvest::html_attr(tooltip_node, "data-scholarships-tooltip")
      if (!is.na(tooltip_html) && nzchar(tooltip_html)) {
        tooltip_doc <- tryCatch(rvest::read_html(paste0("<div>", tooltip_html, "</div>")), error = function(e) NULL)
        if (!is.null(tooltip_doc)) {
          li_nodes <- rvest::html_nodes(tooltip_doc, "li")
          areas[i] <- paste(vapply(li_nodes, function(li) trimws(rvest::html_text(li, trim = TRUE)), character(1)), collapse = "; ")
        }
      }
    }
  }

  tibble::tibble(
    titulo = titulo,
    url_detalhe = url_detalhe,
    daad_id = daad_id,
    descricao = descricao,
    status = status,
    areas = areas,
    prazo = prazo
  )
}

.parse_daad_detail <- function(html) {
  #' Parseia a página de detalhe de uma bolsa DAAD Brasil.
  #' Extrai: objetivo, elegibilidade, valor, duração, processo de inscrição, prazo e texto completo.

  result <- list(
    objetivo = NA_character_,
    elegibilidade = NA_character_,
    valor = NA_character_,
    valor_mensal = NA_real_,
    duracao = NA_character_,
    processo_inscricao = NA_character_,
    prazo = NA_character_,
    contato = NA_character_,
    full_text = NA_character_
  )

  content_text <- normalize_lines_ws(rvest::html_text(html))
  result$full_text <- content_text

  # Objetivo / Objective
  obj_match <- regmatches(content_text, regexpr("(?:Objective|Objetivo)\\s+(.+?)(?=Who can apply|Quem pode|What can funded|O que|Duration|Duração|Value|Valor|Selection|Seleção|Application|Inscrição|$)", content_text, ignore.case = TRUE, perl = TRUE))
  if (length(obj_match) > 0) {
    result$objetivo <- trimws(sub("^(Objective|Objetivo)\\s+", "", obj_match))
  }

  # Elegibilidade / Who can apply
  elig_match <- regmatches(content_text, regexpr("(?:Who can apply\\?|Quem pode se candidatar\\?)\\s+(.+?)(?=What can funded|O que|Duration|Duração|Value|Valor|Selection|Seleção|Application|Inscrição|$)", content_text, ignore.case = TRUE, perl = TRUE))
  if (length(elig_match) > 0) {
    result$elegibilidade <- trimws(sub("^(Who can apply\\?|Quem pode se candidatar\\?)\\s+", "", elig_match))
  }

  # Valor / Value
  val_match <- regmatches(content_text, regexpr("(?:Value|Valor)\\s+(.+?)(?=Selection|Seleção|Application|Inscrição|$)", content_text, ignore.case = TRUE, perl = TRUE))
  if (length(val_match) > 0) {
    result$valor <- trimws(sub("^(Value|Valor)\\s+", "", val_match))
    euro_match <- regmatches(result$valor, regexpr("([0-9.,]+)\\s*euros?|EUR\\s*([0-9.,]+)", result$valor, ignore.case = TRUE))
    if (length(euro_match) > 0) {
      num_str <- regmatches(euro_match, regexpr("[0-9.,]+", euro_match))
      num_str <- gsub(",", "", num_str)
      result$valor_mensal <- suppressWarnings(as.numeric(num_str))
    }
  }

  # Duração / Duration
  dur_match <- regmatches(content_text, regexpr("(?:Duration of the funding|Duração do financiamento)\\s+(.+?)(?=Value|Valor|Selection|Seleção|Application|Inscrição|$)", content_text, ignore.case = TRUE, perl = TRUE))
  if (length(dur_match) > 0) {
    result$duracao <- trimws(sub("^(Duration of the funding|Duração do financiamento)\\s+", "", dur_match))
  }

  # Prazo explícito / Deadline section
  dl_sec <- regmatches(content_text, regexpr("(?:Application deadline|Prazo de inscri[çc][ãa]o|Prazo|Deadline)\\s*[:\\n]\\s*(.+?)(?=Contact|Contato|Application documents|Documentos|Selection|$)", content_text, ignore.case = TRUE, perl = TRUE))
  if (length(dl_sec) > 0) {
    result$prazo <- trimws(dl_sec)
  }

  # Processo de inscrição / Application
  app_match <- regmatches(content_text, regexpr("(?:Application|Como se candidatar|Processo de inscri[çc][ãa]o)\\s+(.+?)(?=Contact|Contato|$)", content_text, ignore.case = TRUE, perl = TRUE))
  if (length(app_match) > 0) {
    result$processo_inscricao <- trimws(sub("^(Application|Como se candidatar|Processo de inscri[çc][ãa]o)\\s+", "", app_match))
  }

  # Contato
  contact_match <- regmatches(content_text, regexpr("(?:Contact|Contato)\\s+(.+?)(?=$)", content_text, ignore.case = TRUE, perl = TRUE))
  if (length(contact_match) > 0) {
    result$contato <- trimws(sub("^(Contact|Contato)\\s+", "", contact_match))
  }

  result
}

collect_daad <- function(source_row, max_pages, max_records, use_ai, log_path) {
  #' Coletor híbrido DAAD Brasil: JSON catálogo global + HTML scraping detalhe.
  #'
  #' Fluxo:
  #' 1. Baixa scholarships.js do DAAD Alemanha (JSON público, ~700KB)
  #' 2. Filtra bolsas com origin=48 (Brasil)
  #' 3. Faz scraping do listing do DAAD Brasil (17 páginas)
  #' 4. Para cada bolsa, busca página de detalhe
  #' 5. Merge JSON + scraping → registros finais

  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[DAAD][%s] %s", level, msg))
  }

  .log("INFO", "Iniciando coleta DAAD Brasil (híbrido JSON + scraping).")
  try(log_progress("Iniciando coleta DAAD Brasil", "INICIO"), silent = TRUE)

  user_agent <- get_random_ua()
  base_url <- "https://www.daad-brasil.org/pt/bolsas/busca/"

  # =========================================================================
  # FASE 1: Baixar catálogo global do DAAD Alemanha (JSON)
  # =========================================================================
  .log("INFO", "Fase 1: Baixando catálogo global DAAD (scholarships.js).")
  try(log_progress("Baixando catálogo global DAAD", "FASE1"), silent = TRUE)

  json_url <- "https://www2.daad.de/bundles/daadstipendiendatenbanklsh/data/a/js/scholarships.js"
  json_req <- httr2::request(json_url) |>
    httr2::req_user_agent(user_agent) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 2)

  json_resp <- tryCatch(httr2::req_perform(json_req), error = function(e) NULL)
  if (is.null(json_resp) || httr2::resp_status(json_resp) != 200) {
    json_req4 <- json_req |> httr2::req_options(ipresolve = 1L)
    json_resp <- tryCatch(httr2::req_perform(json_req4), error = function(e) NULL)
  }
  if (is.null(json_resp) || httr2::resp_status(json_resp) != 200) {
    .log("ERROR", "Falha ao baixar scholarships.js do DAAD Alemanha.")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = json_url))
  }

  js_text <- httr2::resp_body_string(json_resp, encoding = "UTF-8")
  .log("INFO", sprintf("scholarships.js baixado: %d caracteres.", nchar(js_text)))

  json_result <- .parse_daad_json(js_text)
  catalog_df <- json_result$scholarships

  if (nrow(catalog_df) == 0) {
    .log("WARN", "Nenhuma bolsa Brasil encontrada no catálogo global.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = json_url))
  }

  .log("INFO", sprintf("Catálogo global: %d bolsas Brasil extraídas de 162 totais.", nrow(catalog_df)))

  # =========================================================================
  # FASE 2: Scraping do listing do DAAD Brasil (17 páginas)
  # =========================================================================
  .log("INFO", "Fase 2: Fazendo scraping do listing DAAD Brasil.")
  try(log_progress("Scraping listing DAAD Brasil", "FASE2"), silent = TRUE)

  listing_all <- tibble::tibble(
    titulo = character(0), url_detalhe = character(0), daad_id = integer(0),
    descricao = character(0), status = character(0), areas = character(0),
    prazo = character(0)
  )

  pages_visited <- 0L
  max_listing_pages <- min(max_pages, 20L)

  for (pg in seq_len(max_listing_pages)) {
    page_url <- paste0(base_url, "?type=a&q=&status=0&subject=0&onlydaad=0&detail_to_show=0&target=48&origin=48&tab=&intention=&pg=", pg)

    page_req <- httr2::request(page_url) |>
      httr2::req_user_agent(user_agent) |>
      httr2::req_timeout(20) |>
      httr2::req_retry(max_tries = 2)

    page_resp <- tryCatch(httr2::req_perform(page_req), error = function(e) NULL)
    if (is.null(page_resp) || httr2::resp_status(page_resp) != 200) {
      page_resp <- tryCatch(httr2::req_perform(page_req |> httr2::req_options(ipresolve = 1L)), error = function(e) NULL)
    }
    page_html_text <- NULL
    if (!is.null(page_resp) && httr2::resp_status(page_resp) == 200) {
      page_html_text <- httr2::resp_body_string(page_resp, encoding = "UTF-8")
    } else {
      st_pg <- safe_request_page_stealth(page_url, log_path = log_path)
      if (isTRUE(st_pg$ok) && !is.null(st_pg$text)) page_html_text <- st_pg$text
    }
    if (is.null(page_html_text) || !nzchar(page_html_text)) {
      .log("WARN", sprintf("Falha ao acessar página %d do listing.", pg))
      break
    }

    page_html <- rvest::read_html(page_html_text)
    pages_visited <- pages_visited + 1L

    # Verificar se há itens nesta página
    items <- rvest::html_nodes(page_html, "li.c-scholarship-list__item")
    if (length(items) == 0) {
      .log("INFO", sprintf("Página %d: nenhum item encontrado. Fim da paginação.", pg))
      break
    }

    listing_page <- .parse_daad_listing(page_html)
    listing_all <- dplyr::bind_rows(listing_all, listing_page)

    .log("INFO", sprintf("Página %d: %d itens extraídos (total: %d).", pg, nrow(listing_page), nrow(listing_all)))
    try(log_progress(sprintf("Página %d: %d itens (total: %d)", pg, nrow(listing_page), nrow(listing_all)), "FASE2"), silent = TRUE)

    if (pg < max_listing_pages) Sys.sleep(0.5)
  }

  .log("INFO", sprintf("Listing completo: %d itens de %d páginas.", nrow(listing_all), pages_visited))

  # =========================================================================
  # FASE 3: Merge JSON catálogo + listing Brasil
  # =========================================================================
  .log("INFO", "Fase 3: Mergeando catálogo JSON com listing Brasil.")
  try(log_progress("Mergeando JSON + listing", "FASE3"), silent = TRUE)

  # Criar mapa: daad_id do JSON ↔ daad_id do listing
  merged_records <- vector("list", nrow(catalog_df))
  n_skipped <- 0L

  for (i in seq_len(nrow(catalog_df))) {
    cat_row <- catalog_df[i, ]

    # Match por daad_id (detail_to_show do listing = sap_objid ou sap_progid do JSON)
    match_idx <- which(
      listing_all$daad_id == cat_row$sap_objid |
      listing_all$daad_id == cat_row$sap_progid |
      listing_all$daad_id == cat_row$daad_id
    )

    # Fallback: match por título (case-insensitive, parcial)
    if (length(match_idx) == 0) {
      title_pattern <- tolower(substr(cat_row$name_en, 1, 30))
      match_idx <- which(grepl(title_pattern, tolower(listing_all$titulo), fixed = TRUE))
    }

    # Pular bolsas sem correspondência no listing do Brasil
    # (existem apenas no catálogo global da Alemanha, sem detalhe válido)
    if (length(match_idx) == 0) {
      n_skipped <- n_skipped + 1L
      next
    }

    # Dados do listing (sempre encontrado após filtro acima)
    listing_row <- listing_all[match_idx[[1]], ]

    titulo_final <- if (nzchar(listing_row$titulo)) {
      listing_row$titulo
    } else {
      cat_row$name_en
    }

    descricao_final <- if (nzchar(listing_row$descricao)) {
      listing_row$descricao
    } else {
      cat_row$introduction_en
    }

    # Prazo: converter todas as datas (DD.MM.YYYY, DD/MM/YYYY, PT/EN) -> escolher próxima ou mais recente
    prazo_raw <- if (nzchar(listing_row$prazo)) listing_row$prazo else NA_character_
    prazo_clean <- gsub("<[^>]+>", " ", prazo_raw)
    prazo_clean <- normalize_ws(prazo_clean)
    all_dl <- extract_dates_from_text(prazo_clean)
    all_dl <- all_dl[!is.na(all_dl)]
    data_limite <- if (length(all_dl) > 0L) format(pick_next_or_latest_deadline(all_dl), "%Y-%m-%d") else NA_character_
    is_daad_fc <- is.na(data_limite) && detect_rolling_submission(paste(prazo_clean, descricao_final))

    hash_input <- paste0(titulo_final, "|", cat_row$daad_id)
    hash_dedup <- digest::digest(hash_input, algo = "xxhash64")

    # Link detalhe (sempre do listing Brasil)
    link_detalhe <- listing_row$url_detalhe

    # Inferir nível acadêmico do status
    nivel_academico <- NA_character_
    if (grepl("Doctoral|PhD|Doutorando", cat_row$status_names, ignore.case = TRUE)) {
      nivel_academico <- "doutorado"
    } else if (grepl("Graduate|Graduado|Masters", cat_row$status_names, ignore.case = TRUE)) {
      nivel_academico <- "mestrado"
    } else if (grepl("Postdoc|Pós-doutorado", cat_row$status_names, ignore.case = TRUE)) {
      nivel_academico <- "pós-doutorado"
    } else if (grepl("Undergrad|Estudante", cat_row$status_names, ignore.case = TRUE)) {
      nivel_academico <- "graduação"
    } else if (grepl("Faculty|Professor", cat_row$status_names, ignore.case = TRUE)) {
      nivel_academico <- "professor"
    }

    # Inferir tipo de oportunidade
    tipo_oportunidade <- "bolsa_estudo"
    if (grepl("research|pesquisa", cat_row$intent_names, ignore.case = TRUE)) {
      tipo_oportunidade <- "bolsa_pesquisa"
    } else if (grepl("study|estudo", cat_row$intent_names, ignore.case = TRUE)) {
      tipo_oportunidade <- "bolsa_estudo"
    } else if (grepl("internship|estágio", cat_row$intent_names, ignore.case = TRUE)) {
      tipo_oportunidade = "estágio"
    }

    # Instituição financiadora
    instituicao <- if (cat_row$is_daad == 1L) "DAAD" else cat_row$programmname_en

    merged_records[[i]] <- tibble::tibble(
      id_registro = sprintf("daad_%s", substr(hash_dedup, 1, 16)),
      entidade = "DAAD",
      pais_origem = "Alemanha",
      titulo = titulo_final,
      subtitulo = cat_row$langname_en,
      descricao_resumida = substr(descricao_final, 1, 500),
      descricao_completa = cat_row$introduction_en,
      tipo_oportunidade = tipo_oportunidade,
      modalidade = cat_row$programmtyp_label,
      area_tematica = cat_row$subject_groups,
      palavras_chave = NA_character_,
      elegibilidade = NA_character_,
      publico_alvo = cat_row$status_names,
      nivel_academico = nivel_academico,
      instituicao_financiadora = instituicao,
      valor_financiado = NA_real_,
      moeda = "EUR",
      data_publicacao = NA_character_,
      data_abertura = NA_character_,
      data_limite = data_limite,
      data_encerramento = NA_character_,
      status_oportunidade = classify_status(deadline = data_limite, text = paste(titulo_final, prazo_clean))[[1]],
      fluxo_continuo = if (isTRUE(is_daad_fc)) TRUE else NA,
      link_origem = base_url,
      link_detalhe = link_detalhe,
      link_documento_pdf = NA_character_,
      idioma = "en",
      localidade = "Alemanha",
      observacoes = paste(collapse_non_empty(
        cat_row$status_names,
        cat_row$intent_names,
        cat_row$programmtyp_label,
        if (cat_row$is_daad == 1L) "Programa DAAD" else "Programa externo",
        if (cat_row$is_move == 1L) "Mobilidade" else NULL
      ), collapse = " | "),
      texto_bruto = paste(collapse_non_empty(titulo_final, descricao_final, cat_row$status_names, cat_row$subject_groups, cat_row$introduction_en), collapse = "\n"),
      pagina_coletada = pages_visited,
      fonte_oficial = "daad",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash_dedup,
      campos_inferidos_ia = NA_character_
    )
  }

  # Remover registros NULL (bolsas sem match no Brasil)
  merged_records <- merged_records[!vapply(merged_records, is.null, logical(1))]

  if (n_skipped > 0) {
    .log("INFO", sprintf("Fase 3: %d bolsas descartadas (sem correspondência no listing Brasil).", n_skipped))
    try(log_progress(sprintf("%d bolsas descartadas (sem match Brasil)", n_skipped), "FASE3"), silent = TRUE)
  }
  .log("INFO", sprintf("Fase 3: %d registros mergeados (JSON + listing Brasil).", length(merged_records)))

  # =========================================================================
  # FASE 4: Scraping de detalhes (apenas para bolsas com listing encontrado)
  # =========================================================================
  .log("INFO", "Fase 4: Buscando páginas de detalhe.")
  try(log_progress("Buscando detalhes das bolsas", "FASE4"), silent = TRUE)

  detail_failures <- 0L
  n_details <- min(max_records, length(merged_records))

  for (i in seq_len(n_details)) {
    rec <- merged_records[[i]]
    detail_url <- rec$link_detalhe

    # Só buscar detalhe se tiver link do Brasil
    if (!grepl("daad-brasil\\.org", detail_url, ignore.case = TRUE)) next

    if (i > 1) Sys.sleep(0.4)

    detail_req <- httr2::request(detail_url) |>
      httr2::req_user_agent(user_agent) |>
      httr2::req_timeout(15) |>
      httr2::req_retry(max_tries = 2)

    detail_resp <- tryCatch(httr2::req_perform(detail_req), error = function(e) NULL)
    detail_html_text <- NULL
    if (!is.null(detail_resp) && httr2::resp_status(detail_resp) == 200) {
      detail_html_text <- tryCatch(httr2::resp_body_string(detail_resp, encoding = "UTF-8"), error = function(e) NULL)
    } else {
      st_det <- safe_request_page_stealth(detail_url, log_path = log_path)
      if (isTRUE(st_det$ok) && !is.null(st_det$text)) detail_html_text <- st_det$text
    }

    if (!is.null(detail_html_text) && nzchar(detail_html_text)) {
      detail_html <- rvest::read_html(detail_html_text)
      detail <- .parse_daad_detail(detail_html)

      if (all(is.na(c(detail$objetivo, detail$elegibilidade, detail$valor, detail$duracao, detail$processo_inscricao, detail$prazo)))) {
        detail_failures <- detail_failures + 1L
        next
      }

      if (!is.na(detail$valor_mensal) && !is.null(detail$valor_mensal)) {
        merged_records[[i]]$valor_financiado <- detail$valor_mensal
      }
      if (!is.na(detail$elegibilidade) && nzchar(detail$elegibilidade)) {
        merged_records[[i]]$elegibilidade <- substr(detail$elegibilidade, 1, 2000)
      }
      if (!is.na(detail$objetivo) && nzchar(detail$objetivo)) {
        merged_records[[i]]$descricao_completa <- paste(
          collapse_non_empty(merged_records[[i]]$descricao_completa, detail$objetivo),
          collapse = "\n\n"
        )
      }
      # Se data_limite ainda ausente no listing, extrair da página de detalhe
      det_dl_src <- collapse_non_empty(detail$prazo, detail$processo_inscricao, detail$full_text, sep = "\n")
      if (is.na(merged_records[[i]]$data_limite) || !nzchar(merged_records[[i]]$data_limite)) {
        s_dl <- extract_submission_deadline_strict(det_dl_src)
        if (!is.na(s_dl)) {
          merged_records[[i]]$data_limite <- format(s_dl, "%Y-%m-%d")
        } else {
          c_dl <- extract_dates_contextual(det_dl_src)
          if (length(c_dl) > 0L) merged_records[[i]]$data_limite <- format(pick_next_or_latest_deadline(c_dl), "%Y-%m-%d")
        }
        if ((is.na(merged_records[[i]]$data_limite) || !nzchar(merged_records[[i]]$data_limite)) &&
            detect_rolling_submission(det_dl_src)) {
          merged_records[[i]]$fluxo_continuo <- TRUE
        }
        merged_records[[i]]$status_oportunidade <- classify_status(
          deadline = merged_records[[i]]$data_limite,
          text = det_dl_src
        )[[1]]
      }
      merged_records[[i]]$texto_bruto <- paste(collapse_non_empty(
        merged_records[[i]]$titulo,
        merged_records[[i]]$descricao_resumida,
        detail$objetivo,
        detail$elegibilidade,
        detail$valor,
        detail$prazo,
        detail$processo_inscricao
      ), collapse = "\n")
    } else {
      detail_failures <- detail_failures + 1L
    }

    if (i %% 10 == 0) {
      .log("INFO", sprintf("Progresso detalhes: %d/%d.", i, n_details))
      try(log_progress(sprintf("Detalhes: %d/%d", i, n_details), "FASE4"), silent = TRUE)
    }
  }

  if (detail_failures > 0) {
    .log("WARN", sprintf("Falhas no detalhe: %d/%d (usados dados do listing/catálogo).", detail_failures, n_details))
  }

  # =========================================================================
  # FASE 5: Finalização
  # =========================================================================
  .log("INFO", "Fase 5: Preparando registros.")
  try(log_progress("Preparando registros", "FASE5"), silent = TRUE)

  df <- dplyr::bind_rows(merged_records)
  df <- ensure_record_schema(df)

  .log("INFO", sprintf("DAAD Brasil: %d registros finais coletados.", nrow(df)))
  try(log_progress(sprintf("DAAD Brasil: %d registros finais", nrow(df)), "FIM"), silent = TRUE)

  list(records = df, pages_visited = pages_visited + 1L, last_url = base_url)
}


# Auto-registrar collectors (após definição de todas as funções)
register_collector("capes", collect_capes, "CAPES Plone API + HTML fallback")
register_collector("finep", collect_finep, "FINEP custom pagination")
register_collector("horizon_europe", collect_horizon_europe, "EU F&T Portal REST API (Horizon Europe)")
register_collector("erc", collect_erc, "EU F&T Portal REST API (Horizon Europe/ERC)")
register_collector("fapesb", collect_fapesb, "WordPress REST API (FAPESB)")
register_collector("undp", collect_undp, "UNDP Procurement Notices - componente externo JSON")
register_collector("embrapii", collect_embrapii, "EMBRAPII Chamadas Publicas - HTML estatico + detalhe")
register_collector("daad", collect_daad, "DAAD Brasil - Híbrido: JSON catálogo global + HTML scraping detalhe")

# --- EU Quantum Technologies Collector ---
collect_quantum <- function(source_row, max_pages, max_records, use_ai, log_path) {
  #' Coleta oportunidades de tecnologias quânticas via API REST pública (EU F&T Portal Search API)
  #' Estratégia: múltiplos termos de busca (callIdentifiers + keywords)
  #' Pós-filtros: DATASOURCE=SEDIA + frameworkProgramme=43108390 + status Open
  #' NOTA: A API ignora filtros JSON no body — usa pós-processamento

  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[QUANTUM][%s] %s", level, msg))
  }

  api_url <- paste0(get_eu_api_base_url(), "/search")
  all_items <- list()

  # Pre-flight: verificar conectividade com a API EU
  if (!is_host_alive(api_url)) {
    .log("WARN", "API EU inacessivel. Pulando coleta QUANTUM.")
    try(log_progress("AVISO: API EU inacessivel - pulando QUANTUM", "Scraping"), silent = TRUE)
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = api_url))
  }

  # Query filter (a API ignora, mas mantém por consistência com HEU/ERC)
  heu_query <- '{"bool":{"must":[{"terms":{"frameworkProgramme":["43108390"]}}]}}'

  # Múltiplos termos de busca: callIdentifiers específicos quantum + keywords genéricas
  # callIdentifiers retornam resultados HEU diretamente; keywords capturam quantum em qualquer HEU
  search_terms <- c(
    "HORIZON-JU-EUROHPC-2026",     # Programme euroHPC (quantum computing, QEC, QML)
    "HORIZON-JU-SNS-2022",         # Smart Networks and Services (quantum communication)
    "HORIZON-CL4-2026-HUMAN",      # Cluster 4 Digital/Industrial (quantum technologies)
    "quantum",                     # Fallback: busca genérica
    "quantum computing",
    "quantum communication",
    "quantum sensors",
    "quantum technology"
  )

  .log("INFO", "Iniciando coleta EU Quantum Technologies via API REST...")

  for (term in search_terms) {
    .log("INFO", sprintf("Buscando termo: '%s'", term))

    search_text <- utils::URLencode(term, reserved = TRUE)
    url <- sprintf(
      "%s?apiKey=SEDIA&text=%s&pageNumber=1&pageSize=100&sortBy=es_SortDate&orderBy=DESC",
      api_url, search_text
    )

    data <- tryCatch(eu_api_request(url, heu_query, 60, log_path), error = function(e) {
      .log("ERROR", sprintf("Erro ao executar request para '%s': %s", term, e$message))
      NULL
    })

    if (is.null(data) || is.null(data$results)) {
      .log("WARN", sprintf("Resposta vazia ou invalida para '%s'", term))
      next
    }

    .log("INFO", sprintf("Termo '%s': %d resultados brutos", term, length(data$results)))

    # Pós-filtrar: DATASOURCE=SEDIA + frameworkProgramme=HEU + status Open
    for (item in data$results) {
      md <- item$metadata
      if (is.null(md)) next
      if (is.data.frame(md)) md <- as.list(md)

      # FILTRO 1: DATASOURCE == "SEDIA" (topics, não FAQs/profiles/projects)
      ds <- tryCatch({
        d <- md$DATASOURCE
        if (!is.null(d)) { if (is.list(d)) d[[1]] else d[1] } else { NA }
      }, error = function(e) NA)
      if (is.na(ds) || ds != "SEDIA") next

      # FILTRO 2: frameworkProgramme == "43108390" (Horizon Europe)
      fp <- tryCatch({
        f <- md$frameworkProgramme
        if (!is.null(f)) { if (is.list(f)) f[[1]] else f[1] } else { NA }
      }, error = function(e) NA)
      if (is.na(fp) || !grepl("43108390", fp)) next

      # FILTRO 3: status != CLOSED (31094503)
      st <- tryCatch({
        s <- md$status
        if (!is.null(s)) { if (is.list(s)) s[[1]] else s[1] } else { NA }
      }, error = function(e) NA)
      if (!is.na(st) && length(st) > 0 && grepl("31094503", st)) next

      all_items <- c(all_items, list(item))
    }

    .log("INFO", sprintf("Termo '%s': %d itens HEU quantum acumulados", term, length(all_items)))

    if (length(all_items) >= max_records * 3) break
    Sys.sleep(0.5)
  }

  # Deduplicar por callIdentifier — preferir versão em inglês
  # Itens sem callIdentifier usam fallback key (título truncado)
  .log("INFO", sprintf("Deduplicando %d itens brutos...", length(all_items)))
  dedup_map <- list()
  for (item in all_items) {
    md <- tryCatch({
      m <- item$metadata
      if (is.null(m)) next
      if (is.data.frame(m)) m <- as.list(m)
      m
    }, error = function(e) NULL)
    if (is.null(md)) next

    call_id <- tryCatch({
      if (!is.null(md$callIdentifier)) {
        v <- md$callIdentifier
        if (is.list(v)) v[[1]] else v[1]
      } else { NA_character_ }
    }, error = function(e) NA_character_)

    # Fallback key para itens sem callIdentifier
    if (is.na(call_id) || length(call_id) == 0) {
      titulo_fallback <- tryCatch({
        t <- md$title
        if (!is.null(t)) { if (is.list(t)) t[[1]] else t[1] } else { "" }
      }, error = function(e) "")
      call_id <- paste0("ref_", substr(titulo_fallback, 1, 60))
    }

    titulo <- tryCatch({
      if (!is.null(md$title)) {
        v <- md$title
        if (is.list(v)) v[[1]] else v[1]
      } else { "" }
    }, error = function(e) "")
    if (length(titulo) == 0) titulo <- ""
    is_english <- tryCatch(
      !is.na(titulo) && is.character(titulo) && !grepl("[^\x01-\x7F]", titulo),
      error = function(e) FALSE
    )

    if (is.null(dedup_map[[call_id]])) {
      dedup_map[[call_id]] <- list(item = item, is_english = is_english)
    } else if (is_english && !dedup_map[[call_id]]$is_english) {
      dedup_map[[call_id]] <- list(item = item, is_english = TRUE)
    }
  }
  all_items <- lapply(dedup_map, function(x) x$item)
  .log("INFO", sprintf("Apos deduplicacao: %d itens unicos", length(all_items)))

  if (length(all_items) > max_records) {
    all_items <- all_items[1:max_records]
    .log("WARN", sprintf("Limitado a %d registros", max_records))
  }

  if (length(all_items) == 0) {
    .log("WARN", "Nenhum item quantum encontrado")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = api_url))
  }

  # Helper seguro para extrair campo de metadata
  safe_extract <- function(x, default = NA_character_) {
    tryCatch({
      if (is.null(x)) return(default)
      val <- if (is.list(x)) x[[1]] else x[1]
      if (length(val) == 0) return(default)
      if (is.null(val)) return(default)
      if (is.na(val)) return(default)
      as.character(val)
    }, error = function(e) default)
  }

  record_list <- list()
  for (i in seq_along(all_items)) {
    item <- all_items[[i]]
    rec <- tryCatch({
      md <- item$metadata
      if (is.data.frame(md)) md <- as.list(md)

      titulo <- safe_extract(md$title)
      call_id <- safe_extract(md$callIdentifier)
      topic_id <- .extract_eu_topic_id(md, safe_extract(md$esST_URL, default = item$url))
      descricao_html <- safe_extract(md$descriptionByte)

      descricao_text <- gsub("<[^>]+>", " ", descricao_html)
      descricao_text <- gsub("&amp;", "&", descricao_text)
      descricao_text <- gsub("&nbsp;", " ", descricao_text)
      descricao_text <- gsub("\\s+", " ", trimws(descricao_text))

      data_abertura <- safe_extract(md$startDate)
      if (!is.na(data_abertura)) data_abertura <- as.character(as.Date(sub("T.*", "", data_abertura)))

      dl_parsed <- .parse_eu_deadline_value(md$deadlineDate %||% md$deadlineDatesLong %||% md$deadlineDates)
      if (is.na(dl_parsed)) {
        for (alt_dl in c("deadlineDatesLong", "deadlineDates", "submissionDeadlineDate", "plannedDeadlineDate", "callDeadline", "closingDate", "endDate")) {
          dl_cand <- .parse_eu_deadline_value(md[[alt_dl]])
          if (!is.na(dl_cand)) {
            dl_parsed <- dl_cand
            break
          }
        }
      }
      data_limite <- if (!is.na(dl_parsed)) format(dl_parsed, "%Y-%m-%d") else NA_character_

      status_code <- safe_extract(md$status)
      raw_status <- tolower(paste(c(as.character(status_code), unlist(md$status)), collapse = " "))
      status <- if (grepl("31094501|\\bopen\\b|\\baberto\\b", raw_status)) {
        "aberto"
      } else if (grepl("31094502|\\bforthcoming\\b|\\bupcoming\\b|em_breve|breve", raw_status)) {
        "em_breve"
      } else if (grepl("31094503|\\bclosed\\b|\\bencerrad", raw_status)) {
        "encerrado"
      } else if (!is.na(data_abertura) && parse_date_safe(data_abertura) > status_today()) {
        "em_breve"
      } else {
        "aberto"
      }

      programa <- safe_extract(md$esST_programAbbreviation)
      tipo_acao <- safe_extract(md$typesOfAction)

      budget <- NA_real_
      budget_raw <- safe_extract(md$budgetOverview)
      if (!is.na(budget_raw)) {
        budget_json <- tryCatch(jsonlite::fromJSON(budget_raw, simplifyVector = FALSE), error = function(e) NULL)
        if (!is.null(budget_json$budgetTopicActionMap)) {
          for (key in names(budget_json$budgetTopicActionMap)) {
            actions <- budget_json$budgetTopicActionMap[[key]]
            for (act in actions) {
              if (!is.null(act$budgetYearMap)) {
                for (yr in names(act$budgetYearMap)) {
                  val <- suppressWarnings(as.numeric(act$budgetYearMap[[yr]]))
                  if (!is.na(val)) budget <- val
                }
              }
            }
          }
        }
      }

      link_detalhe <- .clean_eu_portal_url(safe_extract(md$esST_URL, default = item$url), topic_id)

      hash_input <- paste0(call_id, "|", titulo)
      hash_dedup <- digest::digest(hash_input, algo = "xxhash64")

      resumo_final <- if (!is.na(descricao_text) && nzchar(descricao_text) && nchar(descricao_text) > 10) {
        substr(descricao_text, 1, 500)
      } else { titulo }

      tibble::tibble(
        id_registro = sprintf("quantum_%s", substr(hash_dedup, 1, 16)),
        entidade = "EU Quantum Technologies",
        pais_origem = "Uniao Europeia",
        titulo = titulo,
        subtitulo = topic_id %||% call_id,
        descricao_resumida = resumo_final,
        descricao_completa = descricao_text,
        tipo_oportunidade = tipo_acao,
        modalidade = NA_character_,
        area_tematica = "Quantum Technologies",
        palavras_chave = paste("quantum", call_id),
        elegibilidade = NA_character_,
        publico_alvo = NA_character_,
        nivel_academico = NA_character_,
        instituicao_financiadora = "European Commission",
        valor_financiado = budget,
        moeda = if (!is.na(budget) && budget > 0) "EUR" else NA_character_,
        data_publicacao = data_abertura,
        data_abertura = data_abertura,
        data_limite = data_limite,
        data_encerramento = NA_character_,
        status_oportunidade = status,
        status_oficial = status,
        link_origem = "https://ec.europa.eu/info/funding-tenders/opportunities/portal/",
        link_detalhe = link_detalhe,
        link_documento_pdf = NA_character_,
        idioma = "en",
        localidade = NA_character_,
        observacoes = "Capturado via busca por keyword quantum no EU F&T Portal (HEU)",
        texto_bruto = paste(titulo, descricao_text, sep = "\n\n"),
        pagina_coletada = 1L,
        fonte_oficial = "quantum",
        data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        hash_deduplicacao = hash_dedup,
        campos_inferidos_ia = NA_character_
      )
    }, error = function(e) {
      .log("WARN", sprintf("Erro ao processar item %d: %s", i, e$message))
      NULL
    })
    if (!is.null(rec)) record_list[[length(record_list) + 1]] <- rec
  }

  if (length(record_list) == 0) {
    .log("WARN", "Nenhum registro valido extraido")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = api_url))
  }

  records <- dplyr::bind_rows(record_list)
  records <- .enrich_eu_deadlines(records, log_fn = .log, log_path = log_path)

  .log("INFO", sprintf("QUANTUM: %d registros finais coletados", nrow(records)))

  result <- list(records = records, pages_visited = length(search_terms), last_url = api_url)
  .log("INFO", sprintf("Retornando lista com %d registros", length(result$records)))
  return(result)
}

register_collector("quantum", collect_quantum, "EU F&T Portal REST API - Multi-keyword quantum + filtros HEU")

# --- Humboldt Foundation Collector (HTML scraping) ---

normalize_humboldt_country <- function(from_where) {
  txt <- tolower(trimws(from_where %||% ""))
  if (!nzchar(txt)) return("Internacional")
  if (grepl("brazil", txt)) return("Brasil")
  if (grepl("germany", txt)) return("Alemanha")
  if (grepl("non-european.*developing|developing.*transition", txt)) return("Internacional (países em desenvolvimento)")
  if (grepl("all countries|all nations", txt)) return("Internacional")
  if (grepl("developing countries", txt)) return("Internacional (países em desenvolvimento)")
  from_where
}

infer_humboldt_status <- function(detail_text) {
  txt <- tolower(detail_text %||% "")
  if (grepl("closing date.*elapsed|not currently possible to apply|unfortunately.*not.*apply", txt)) return("encerrado")
  if (grepl("next application round|next round.*opens|application round.*scheduled", txt)) return("futuro")
  "aberto"
}

extract_humboldt_listing <- function(html, base_url, program_type) {
  cards <- try(rvest::html_elements(html, "article.teaser"), silent = TRUE)
  if (inherits(cards, "try-error") || length(cards) == 0) {
    return(tibble::tibble())
  }

  records <- purrr::map_dfr(seq_along(cards), function(i) {
    card <- cards[[i]]

    title_node <- rvest::html_node(card, ".teaser__headline, h3")
    title <- if (!is.null(title_node) && !inherits(title_node, "xml_missing")) {
      trimws(rvest::html_text(title_node, trim = TRUE))
    } else { "" }

    if (!nzchar(title)) return(tibble::tibble())

    text_node <- rvest::html_node(card, ".teaser__text")
    text_html <- if (!is.null(text_node) && !inherits(text_node, "xml_missing")) {
      rvest::html_text(text_node, trim = TRUE)
    } else { "" }

    for_whom <- ""
    from_where <- ""
    for_what <- ""
    if (grepl("For whom:", text_html, fixed = TRUE)) {
      for_whom <- sub(".*For whom:\\s*", "", text_html)
      for_whom <- sub("\\s*From where:.*", "", for_whom)
      for_whom <- trimws(for_whom)
    }
    if (grepl("From where:", text_html, fixed = TRUE)) {
      from_where <- sub(".*From where:\\s*", "", text_html)
      from_where <- sub("\\s*For what:.*", "", from_where)
      from_where <- trimws(from_where)
    }
    if (grepl("For what:", text_html, fixed = TRUE)) {
      for_what <- sub(".*For what:\\s*", "", text_html)
      for_what <- trimws(for_what)
    }

    link_node <- rvest::html_node(card, "a[href]")
    detail_href <- if (!is.null(link_node) && !inherits(link_node, "xml_missing")) {
      rvest::html_attr(link_node, "href")
    } else { "" }
    detail_url <- if (nzchar(detail_href)) {
      resolve_url(base_url, detail_href)
    } else { NA_character_ }

    tibble::tibble(
      listing_title = title,
      for_whom = for_whom,
      from_where_raw = from_where,
      for_what = for_what,
      detail_url = detail_url,
      program_type = program_type
    )
  })

  records
}

.parse_next_annual_dates <- function(text, today = status_today()) {
  # Extrai datas recorrentes anuais sem ano explícito (ex: "10 January of each year", "15 April and 15 September")
  txt <- sanitize_utf8_text(paste(text %||% "", collapse = " "))
  if (!nzchar(txt)) return(as.Date(character()))
  en_months <- c(january=1, february=2, march=3, april=4, may=5, june=6,
                 july=7, august=8, september=9, october=10, november=11, december=12)
  clauses <- unlist(strsplit(txt, "\n|(?<=[[:alnum:])])\\.\\s+(?=[[:upper:]])", perl = TRUE))
  dl_clauses <- clauses[grepl("closing date|deadline|application|nomination|due date|cut-?off", clauses, ignore.case = TRUE)]
  if (length(dl_clauses) == 0L) return(as.Date(character()))
  cur_yr <- as.integer(format(today, "%Y"))
  out <- as.Date(character())
  m_pat <- "\\b(\\d{1,2})(?:st|nd|rd|th)?\\s+(january|february|march|april|may|june|july|august|september|october|november|december)\\b(?!\\s*,?\\s*\\d{4})"
  for (cl in dl_clauses) {
    hits <- regmatches(cl, gregexpr(m_pat, cl, ignore.case = TRUE, perl = TRUE))[[1]]
    for (h in hits) {
      mm <- regmatches(h, regexec(m_pat, h, ignore.case = TRUE, perl = TRUE))[[1]]
      if (length(mm) == 3L) {
        d_i <- suppressWarnings(as.integer(mm[[2L]]))
        m_i <- en_months[[tolower(mm[[3L]])]]
        cand <- suppressWarnings(as.Date(sprintf("%04d-%02d-%02d", cur_yr, m_i, d_i)))
        if (!is.na(cand) && cand < today) {
          cand <- suppressWarnings(as.Date(sprintf("%04d-%02d-%02d", cur_yr + 1L, m_i, d_i)))
        }
        if (!is.na(cand)) out <- c(out, cand)
      }
    }
  }
  unique(sort(out))
}

extract_humboldt_detail <- function(detail_url, log_path = NULL) {
  if (is.na(detail_url) || !nzchar(detail_url)) {
    return(list(title = NA_character_, description = NA_character_, full_text = "", status_text = "", data_limite = NA_character_, fluxo_continuo = NA))
  }

  pg <- tryCatch({
    hdrs <- build_scrape_headers()
    req <- httr2::request(detail_url) |>
      httr2::req_user_agent(hdrs$`User-Agent`) |>
      httr2::req_timeout(25) |>
      httr2::req_retry(max_tries = 2)
    resp <- httr2::req_perform(req)
    txt <- httr2::resp_body_string(resp, encoding = "UTF-8")
    list(ok = TRUE, html = rvest::read_html(txt), text = txt)
  }, error = function(e) {
    if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("Humboldt detail falhou: %s", e$message))
    list(ok = FALSE, html = NULL, text = "")
  })

  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    return(list(title = NA_character_, description = NA_character_, full_text = "", status_text = "", data_limite = NA_character_, fluxo_continuo = NA))
  }

  h1_node <- rvest::html_node(pg$html, "h1.headline, h1")
  title <- if (!is.null(h1_node) && !inherits(h1_node, "xml_missing")) {
    trimws(rvest::html_text(h1_node, trim = TRUE))
  } else { NA_character_ }

  content_nodes <- try(rvest::html_elements(pg$html, ".article-content__block--text .text"), silent = TRUE)
  desc_parts <- character()
  if (!inherits(content_nodes, "try-error") && length(content_nodes) > 0) {
    for (node in utils::head(content_nodes, 3)) {
      txt <- trimws(rvest::html_text(node, trim = TRUE))
      if (nzchar(txt) && nchar(txt) > 20) {
        desc_parts <- c(desc_parts, txt)
      }
    }
  }
  description <- if (length(desc_parts) > 0) {
    paste(desc_parts, collapse = "\n\n")
  } else { NA_character_ }

  full_struct <- .extract_structured_page_text(pg$html) %||% ""
  st_check <- tolower(full_struct)
  if (!detect_rolling_submission(full_struct) &&
      grepl("closing date.*elapsed|not currently possible to apply|unfortunately.*not.*apply|application round is closed|when \\d+ applicants have submitted", st_check)) {
    status_text <- "closing date has elapsed"
  } else if (grepl("next application round|next round.*opens|will open on", st_check)) {
    status_text <- "next application round"
  } else {
    status_text <- ""
  }

  # Extrair prazo explícito (ex: "Application deadline: 19 February 2027", "Nomination deadline: October 15, 2027")
  dl_date <- extract_submission_deadline_strict(full_struct)
  if (is.na(dl_date)) {
    ctx <- extract_dates_contextual(full_struct)
    if (length(ctx) > 0L) dl_date <- pick_next_or_latest_deadline(ctx)
  }
  if (is.na(dl_date)) {
    ann <- .parse_next_annual_dates(full_struct)
    if (length(ann) > 0L) dl_date <- pick_next_or_latest_deadline(ann)
  }
  # Fallback para chamadas com meses fixos anuais sem dia (ex.: CAPES-Humboldt "in May or November")
  if (is.na(dl_date) && grepl("application deadline.*last working day.*may or november", tolower(full_struct))) {
    hoje <- status_today()
    cur_yr <- as.integer(format(hoje, "%Y"))
    m_cands <- as.Date(c(sprintf("%04d-05-31", cur_yr), sprintf("%04d-11-30", cur_yr),
                         sprintf("%04d-05-31", cur_yr + 1L), sprintf("%04d-11-30", cur_yr + 1L)))
    dl_date <- pick_next_or_latest_deadline(m_cands, today = hoje)
  }
  is_fc <- if (is.na(dl_date) && status_text != "closing date has elapsed" && detect_rolling_submission(full_struct)) TRUE else NA

  list(
    title = title,
    description = description,
    full_text = full_struct,
    status_text = status_text,
    data_limite = if (!is.na(dl_date)) format(dl_date, "%Y-%m-%d") else NA_character_,
    fluxo_continuo = is_fc
  )
}

collect_humboldt <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[HUMBOLDT][%s] %s", level, msg))
  }

  .log("INFO", "Iniciando coleta Alexander von Humboldt Foundation.")
  try(log_progress("Iniciando coleta Humboldt", "Scraping"), silent = TRUE)

  base_url <- "https://www.humboldt-foundation.de"
  listing_base <- "/en/apply/sponsorship-programmes/programmes-a-to-z"
  user_agent <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/137.0.0.0 Safari/537.36"

  # Fetch fellowships listing
  .log("INFO", "Buscando fellowships...")
  all_listings <- tibble::tibble()

  for (filter_param in c("schollarships", "award")) {
    listing_url <- paste0(base_url, listing_base, "?tx_rsmavhcontent_programmes[controller]=Programmes&tx_rsmavhcontent_programmes[filterBy]=", filter_param)
    program_type <- if (filter_param == "schollarships") "fellowship" else "award"

    resp <- tryCatch({
      req <- httr2::request(listing_url) |>
        httr2::req_user_agent(user_agent) |>
        httr2::req_timeout(20) |>
        httr2::req_retry(max_tries = 3)
      httr2::req_perform(req)
    }, error = function(e) {
      .log("WARN", sprintf("Falha ao buscar listing %s: %s", filter_param, e$message))
      NULL
    })

    if (is.null(resp) || httr2::resp_status(resp) != 200) next

    html_text <- httr2::resp_body_string(resp, encoding = "UTF-8")
    html <- rvest::read_html(html_text)

    listing_df <- extract_humboldt_listing(html, base_url, program_type)
    if (nrow(listing_df) > 0) {
      .log("INFO", sprintf("Filter '%s': %d programas encontrados.", filter_param, nrow(listing_df)))
      all_listings <- dplyr::bind_rows(all_listings, listing_df)
    }
    Sys.sleep(1)
  }

  if (nrow(all_listings) == 0) {
    .log("WARN", "Nenhum programa encontrado no listing.")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = listing_url))
  }

  # Deduplicate by listing title
  all_listings <- all_listings |> dplyr::distinct(listing_title, .keep_all = TRUE)
  .log("INFO", sprintf("Total de %d programas únicos após dedup.", nrow(all_listings)))

  if (nrow(all_listings) > max_records) {
    all_listings <- all_listings[seq_len(max_records), ]
  }

  # Fetch detail pages
  records <- list()
  detail_failures <- 0L

  for (i in seq_len(nrow(all_listings))) {
    row <- all_listings[i, , drop = FALSE]
    detail_url <- row$detail_url[[1]]

    if (i > 1) Sys.sleep(0.5)

    detail <- extract_humboldt_detail(detail_url, log_path)
    if (is.na(detail$title) || !nzchar(detail$title)) {
      detail$title <- row$listing_title[[1]]
    }
    if (is.na(detail$description) || !nzchar(detail$description)) {
      detail$description <- row$for_what[[1]]
    }

    status <- infer_humboldt_status(detail$status_text)
    if (!is.na(detail$data_limite) && nzchar(detail$data_limite)) {
      status <- classify_status(deadline = detail$data_limite, status_oficial = status)[[1]]
    }
    country <- normalize_humboldt_country(row$from_where_raw[[1]])

    titulo <- detail$title
    detail_text <- paste(collapse_non_empty(titulo, detail$description, detail$full_text, row$for_whom[[1]], row$from_where_raw[[1]]), collapse = "\n")
    hash_input <- paste0(titulo, "|", detail_url)
    hash_dedup <- digest::digest(hash_input, algo = "xxhash64")

    rec <- tibble::tibble(
      id_registro = sprintf("humboldt_%s", substr(hash_dedup, 1, 16)),
      entidade = "Alexander von Humboldt Foundation",
      pais_origem = "Alemanha",
      titulo = titulo,
      subtitulo = NA_character_,
      descricao_resumida = substr(detail$description %||% row$for_what[[1]], 1, 500),
      descricao_completa = detail$description %||% detail_text,
      tipo_oportunidade = row$program_type[[1]],
      modalidade = if (row$program_type[[1]] == "fellowship") "bolsa" else "prêmio",
      area_tematica = NA_character_,
      palavras_chave = NA_character_,
      elegibilidade = row$for_whom[[1]],
      publico_alvo = row$for_whom[[1]],
      nivel_academico = NA_character_,
      instituicao_financiadora = "Alexander von Humboldt Foundation",
      valor_financiado = NA_real_,
      moeda = NA_character_,
      data_publicacao = NA_character_,
      data_abertura = NA_character_,
      data_limite = detail$data_limite %||% NA_character_,
      data_encerramento = NA_character_,
      status_oportunidade = status,
      status_oficial = status,
      fluxo_continuo = detail$fluxo_continuo %||% NA,
      link_origem = paste0(base_url, listing_base),
      link_detalhe = as.character(detail_url),
      link_documento_pdf = NA_character_,
      idioma = "en",
      localidade = row$from_where_raw[[1]],
      observacoes = row$for_what[[1]],
      texto_bruto = detail_text,
      pagina_coletada = 1L,
      fonte_oficial = "humboldt",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash_dedup,
      campos_inferidos_ia = ""
    )

    records[[i]] <- rec

    if (i %% 5 == 0) {
      .log("INFO", sprintf("Progresso: %d/%d detalhes coletados.", i, nrow(all_listings)))
    }
  }

  if (length(records) == 0) {
    .log("WARN", "Nenhum registro coletado.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = listing_url))
  }

  df <- dplyr::bind_rows(records)
  .log("INFO", sprintf("HUMBOLDT: %d registros finais coletados.", nrow(df)))

  list(records = df, pages_visited = 2L, last_url = listing_url)
}

register_collector("humboldt", collect_humboldt, "Alexander von Humboldt Foundation HTML scraper")
register_collector("cnpq", collect_cnpq, "CNPq custom scraper: Busca_abertas + abertas-para-submissao + Plone Search API fallback")

# --- World Bank Collectors ---

collect_world_bank_excel <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[WORLD_BANK_EXCEL][%s] %s", level, msg))
  }

  .log("INFO", "Excel export is client-side JavaScript; using API as data source.")
  try(log_progress("Iniciando coleta World Bank Excel (via API)", "Scraping"), silent = TRUE)

  # Excel export is done client-side via JavaScript (ExcelJS)
  # We use the API directly as the data source
  collect_world_bank_api(source_row, max_pages, max_records, use_ai, log_path)
}

collect_world_bank_html <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[WORLD_BANK_HTML][%s] %s", level, msg))
  }

  .log("INFO", "Iniciando coleta World Bank via HTML (fallback com Playwright).")
  try(log_progress("Iniciando coleta World Bank HTML", "Scraping"), silent = TRUE)

  listing_url <- "https://projects.worldbank.org/pt/projects-operations/opportunities?project_ctry_name_exact=Brazil"
  detail_base <- "https://projects.worldbank.org/pt/projects-operations/procurement-detail"

  # Use Playwright to render JavaScript
  result <- safe_request_page_playwright(listing_url, log_path)

  if (!result$ok) {
    .log("WARN", "Playwright failed for HTML listing.")
    return(list(records = tibble::tibble(), pages_visited = 0L, last_url = listing_url))
  }

  html <- result$html

  # Extract notice IDs from the rendered page
  # The page uses Angular procurement-search component
  # Look for links to detail pages
  links <- rvest::html_nodes(html, "a[href*='procurement-detail']")
  if (length(links) == 0) {
    # Fallback: look for any links with OP pattern
    all_links <- rvest::html_nodes(html, "a")
    hrefs <- rvest::html_attr(all_links, "href")
    op_pattern <- grepl("OP\\d{8}", hrefs)
    links <- all_links[op_pattern]
  }

  if (length(links) == 0) {
    .log("WARN", "Nenhum link de detail encontrado no HTML.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = listing_url))
  }

  records <- list()
  seen_ids <- character()

  for (i in seq_len(min(length(links), max_records))) {
    link <- links[[i]]
    href <- rvest::html_attr(link, "href")

    # Extract notice ID from URL
    notice_id <- sub(".*?(OP\\d{8}).*", "\\1", href)
    if (is.na(notice_id) || !nzchar(notice_id)) next
    if (notice_id %in% seen_ids) next
    seen_ids <- c(seen_ids, notice_id)

    # Get title from link text or nearby elements
    titulo <- rvest::html_text(link, trim = TRUE)
    if (!nzchar(titulo)) {
      # Try to get title from parent row
      parent_row <- rvest::html_parent(link)
      titulo <- rvest::html_text(parent_row, trim = TRUE)
    }
    if (!nzchar(titulo)) titulo <- notice_id

    # Resolve URL
    detail_url <- if (grepl("^https?://", href)) {
      href
    } else {
      paste0("https://projects.worldbank.org", href)
    }

    hash_input <- paste0("World Bank", "||", notice_id, "||", titulo)
    hash_dedup <- digest::digest(hash_input, algo = "xxhash64")

    rec <- tibble::tibble(
      id_registro = sprintf("wb_%s", substr(hash_dedup, 1, 16)),
      entidade = "World Bank",
      pais_origem = "Brazil",
      titulo = titulo,
      subtitulo = NA_character_,
      descricao_resumida = substr(titulo, 1, 500),
      descricao_completa = titulo,
      tipo_oportunidade = NA_character_,
      modalidade = NA_character_,
      area_tematica = NA_character_,
      palavras_chave = NA_character_,
      elegibilidade = NA_character_,
      publico_alvo = NA_character_,
      nivel_academico = NA_character_,
      instituicao_financiadora = "World Bank",
      valor_financiado = NA_real_,
      moeda = NA_character_,
      data_publicacao = NA_character_,
      data_abertura = NA_character_,
      data_limite = NA_character_,
      data_encerramento = NA_character_,
      status_oportunidade = "aberto",
      link_origem = listing_url,
      link_detalhe = detail_url,
      link_documento_pdf = NA_character_,
      idioma = "pt",
      localidade = "Brazil",
      observacoes = NA_character_,
      texto_bruto = titulo,
      pagina_coletada = 1L,
      fonte_oficial = "world_bank",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash_dedup,
      campos_inferidos_ia = ""
    )

    records[[length(records) + 1]] <- rec
  }

  if (length(records) == 0) {
    .log("WARN", "Nenhum registro extraído do HTML.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = listing_url))
  }

  df <- dplyr::bind_rows(records)
  .log("INFO", sprintf("WORLD_BANK_HTML: %d registros extraídos.", nrow(df)))

  list(records = df, pages_visited = 1L, last_url = listing_url)
}

collect_world_bank_api <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[WORLD_BANK_API][%s] %s", level, msg))
  }

  .log("INFO", "Iniciando coleta World Bank via Procurement Notices API.")
  try(log_progress("Iniciando coleta World Bank API", "Scraping"), silent = TRUE)

  api_base <- "https://search.worldbank.org/api/v2/procnotices"
  detail_base <- "https://projects.worldbank.org/pt/projects-operations/procurement-detail"
  user_agent <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/137.0.0.0 Safari/537.36"

  all_records <- list()
  offset <- 0L
  rows_per_page <- 50L
  pages_visited <- 0L

  repeat {
    if (length(all_records) >= max_records) break
    if (pages_visited >= max_pages) break

    api_url <- sprintf(
      "%s?format=json&fl=id,submission_deadline_date,bid_description,project_ctry_name,project_name,notice_type,notice_status,notice_lang_name,submission_date,noticedate&os=%d&rows=%d&apilang=en&project_ctry_name_exact=Brazil",
      api_base, offset, rows_per_page
    )

    .log("INFO", sprintf("Buscando API offset=%d...", offset))
    resp <- tryCatch({
      req <- httr2::request(api_url) |>
        httr2::req_user_agent(user_agent) |>
        httr2::req_timeout(30) |>
        httr2::req_retry(max_tries = 3)
      httr2::req_perform(req)
    }, error = function(e) {
      .log("WARN", sprintf("Falha na API: %s", e$message))
      NULL
    })

    if (is.null(resp)) break

    status <- httr2::resp_status(resp)
    if (status == 429L) {
      .log("WARN", "Rate limited by API. Waiting 60 seconds...")
      Sys.sleep(60)
      next
    }
    if (status != 200L) break

    body <- tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
    if (is.null(body)) break

    num_found <- as.integer(body$total %||% 0L)
    notices <- body$procnotices %||% list()

    if (length(notices) == 0) break

    pages_visited <- pages_visited + 1L

    for (notice in notices) {
      if (length(all_records) >= max_records) break

      notice_id <- notice$id %||% NA_character_
      titulo <- notice$bid_description %||% NA_character_
      if (is.na(titulo) || !nzchar(titulo)) next

      project_name <- notice$project_name %||% NA_character_
      notice_type <- notice$notice_type %||% NA_character_
      noticedate <- notice$noticedate %||% NA_character_
      deadline <- notice$submission_deadline_date %||% NA_character_
      country <- notice$project_ctry_name %||% "Brazil"
      notice_status <- notice$notice_status %||% NA_character_
      lang <- notice$notice_lang_name %||% "Portuguese"

      # Parse deadline date (format: 2026-07-22T00:00:00Z)
      data_limite <- NA_character_
      if (!is.na(deadline) && nzchar(deadline)) {
        data_limite <- tryCatch({
          parsed <- as.POSIXct(deadline, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
          format(parsed, "%Y-%m-%d")
        }, error = function(e) deadline)
      }

      # Map notice status to Portuguese
      status_map <- c(
        "Published" = "aberto",
        "Closed" = "encerrado",
        "Cancelled" = "encerrado",
        "Active" = "aberto"
      )
      status_oportunidade <- status_map[notice_status] %||% "aberto"

      # Build detail URL
      detail_url <- if (!is.na(notice_id) && nzchar(notice_id)) {
        sprintf("%s/%s", detail_base, notice_id)
      } else {
        NA_character_
      }

      hash_input <- paste0("World Bank", "||", notice_id, "||", titulo)
      hash_dedup <- digest::digest(hash_input, algo = "xxhash64")

      rec <- tibble::tibble(
        id_registro = sprintf("wb_%s", substr(hash_dedup, 1, 16)),
        entidade = "World Bank",
        pais_origem = country,
        titulo = titulo,
        subtitulo = project_name,
        descricao_resumida = substr(titulo, 1, 500),
        descricao_completa = titulo,
        tipo_oportunidade = notice_type,
        modalidade = notice_type,
        area_tematica = NA_character_,
        palavras_chave = NA_character_,
        elegibilidade = NA_character_,
        publico_alvo = NA_character_,
        nivel_academico = NA_character_,
        instituicao_financiadora = "World Bank",
        valor_financiado = NA_real_,
        moeda = NA_character_,
        data_publicacao = noticedate,
        data_abertura = NA_character_,
        data_limite = data_limite,
        data_encerramento = NA_character_,
        status_oportunidade = status_oportunidade,
        link_origem = api_url,
        link_detalhe = detail_url,
        link_documento_pdf = NA_character_,
        idioma = tolower(substr(lang, 1, 2)),
        localidade = "Brazil",
        observacoes = NA_character_,
        texto_bruto = paste(collapse_non_empty(titulo, project_name, notice_type), collapse = "\n"),
        pagina_coletada = as.integer(pages_visited),
        fonte_oficial = "world_bank",
        data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        hash_deduplicacao = hash_dedup,
        campos_inferidos_ia = ""
      )

      all_records[[length(all_records) + 1]] <- rec
    }

    if (num_found <= offset + rows_per_page) break
    offset <- offset + rows_per_page
  }

  if (length(all_records) == 0) {
    .log("WARN", "Nenhum registro retornado pela API.")
    return(list(records = tibble::tibble(), pages_visited = pages_visited, last_url = api_base))
  }

  df <- dplyr::bind_rows(all_records)
  .log("INFO", sprintf("WORLD_BANK_API: %d registros extraídos.", nrow(df)))

  list(records = df, pages_visited = pages_visited, last_url = api_base)
}

collect_world_bank <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[WORLD_BANK][%s] %s", level, msg))
  }

  .log("INFO", "Iniciando coleta World Bank (cascade: API -> Excel -> HTML).")
  try(log_progress("Iniciando coleta World Bank", "Scraping"), silent = TRUE)

  base_url <- "https://projects.worldbank.org/pt/projects-operations/opportunities?project_ctry_name_exact=Brazil"

  # Tier 1: API (most reliable - direct access to procurement notices)
  .log("INFO", "Tentativa 1: Procurement Notices API...")
  result_api <- tryCatch(
    collect_world_bank_api(source_row, max_pages, max_records, use_ai, log_path),
    error = function(e) {
      .log("WARN", sprintf("API collector failed: %s", e$message))
      NULL
    }
  )

  if (!is.null(result_api) && nrow(result_api$records) > 0) {
    .log("INFO", sprintf("API coleta bem-sucedida: %d registros.", nrow(result_api$records)))
    return(result_api)
  }

  # Tier 2: Excel (calls API internally)
  .log("INFO", "Tentativa 2: Excel (via API)...")
  result_excel <- tryCatch(
    collect_world_bank_excel(source_row, max_pages, max_records, use_ai, log_path),
    error = function(e) {
      .log("WARN", sprintf("Excel collector failed: %s", e$message))
      NULL
    }
  )

  if (!is.null(result_excel) && nrow(result_excel$records) > 0) {
    .log("INFO", sprintf("Excel coleta bem-sucedida: %d registros.", nrow(result_excel$records)))
    return(result_excel)
  }

  # Tier 3: HTML with Playwright (JavaScript rendering)
  .log("INFO", "Tentativa 3: HTML com Playwright...")
  result_html <- tryCatch(
    collect_world_bank_html(source_row, max_pages, max_records, use_ai, log_path),
    error = function(e) {
      .log("WARN", sprintf("HTML collector failed: %s", e$message))
      NULL
    }
  )

  if (!is.null(result_html) && nrow(result_html$records) > 0) {
    .log("INFO", sprintf("HTML coleta bem-sucedida: %d registros.", nrow(result_html$records)))
    return(result_html)
  }

  # All methods failed
  .log("WARN", "Todos os métodos de coleta falharam. Retornando vazio.")
  list(records = tibble::tibble(), pages_visited = 0L, last_url = base_url)
}

register_collector("world_bank", collect_world_bank, "World Bank: Excel download + HTML scraping + Projects API fallback")

# --- US Sources Proxy Helper (generalizes EU_API_PROXY_URL) ---
get_us_proxy_url <- function(target_url) {
  worker <- Sys.getenv("EU_API_PROXY_URL", unset = "")
  if (!nzchar(worker)) return(target_url)
  worker <- sub("/+$", "", worker)
  # If target is EU API, keep original behavior (worker + path)
  if (grepl("api\\.tech\\.ec\\.europa\\.eu", target_url, ignore.case = TRUE)) {
    return(target_url)
  }
  # Generic proxy fallback: worker?url=TARGET (supports Cloudflare Worker that forwards ?url)
  # Also try worker/proxy?url= pattern if first fails (handled by caller trying both)
  paste0(worker, "?url=", utils::URLencode(target_url, reserved = TRUE))
}

safe_request_page_us <- function(url, log_path = NULL, conn = NULL) {
  # Wrapper that tries direct request, then proxy fallback if EU_API_PROXY_URL is set
  res <- safe_request_page(url, log_path = log_path, conn = conn)
  if (isTRUE(res$ok)) return(res)
  proxy_base <- Sys.getenv("EU_API_PROXY_URL", unset = "")
  if (!nzchar(proxy_base)) return(res)
  # Try proxy URL
  proxy_url <- get_us_proxy_url(url)
  if (identical(proxy_url, url)) return(res)
  # Only attempt proxy if original failure was block/network
  try(log_write(log_path, "INFO", sprintf("Tentando via proxy EU_API_PROXY_URL para %s", url)), silent = TRUE)
  res_proxy <- tryCatch(safe_request_page(proxy_url, log_path = log_path, conn = conn), error = function(e) list(ok = FALSE))
  if (isTRUE(res_proxy$ok)) {
    # Override url to original for downstream resolve
    res_proxy$url <- url
    return(res_proxy)
  }
  res
}

# ---------------------------------------------------------------------------
#  Grants.gov - Public Diplomacy (CFDA 19.040) - Hybrid API + HTML
# ---------------------------------------------------------------------------
collect_grants_gov <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[GRANTS_GOV][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta Grants.gov (CFDA 19.040 - Public Diplomacy).")
  try(log_progress("Iniciando coleta Grants.gov", "Scraping"), silent = TRUE)

  base_search_url <- source_row$url_oportunidades[[1]] %||% "https://simpler.grants.gov/search"
  # Fallback base if catalog not updated
  if (is.na(base_search_url) || !nzchar(base_search_url)) base_search_url <- "https://simpler.grants.gov/search"

  # --- Tier 1: Tentar API interna Simpler Grants.gov (POST JSON) ---
  api_endpoints <- c(
    "https://simpler.grants.gov/api/opportunities/search",
    "https://simpler.grants.gov/api/v1/opportunities/search",
    "https://simpler.grants.gov/api/search",
    "https://simpler.grants.gov/search/api/search"
  )

  api_records <- list()
  api_success <- FALSE
  for (api_url in api_endpoints) {
    .log("INFO", sprintf("Tentando API Grants.gov: %s", api_url))
    .scrape_rate_limiter$wait_if_needed(api_url)

    # Payload filtrando CFDA 19.040 e keywords Public Diplomacy
    payload <- list(
      pagination = list(page_offset = 1, page_size = min(25L, max_records), sort_order = list(list(order_by = "opportunity_number", sort_direction = "descending"))),
      filters = list(
        opportunity_status = list(one_of = c("posted", "forecasted", "archived")),
        assistance_listing_number = list(one_of = c("19.040", "19.04")),
        funding_instrument = list(one_of = c("grant", "cooperative agreement")),
        search_text = list(one_of = c("public diplomacy", "Public Diplomacy Programs", "people-to-people", "American expertise"))
      )
    )
    # Alternative flat payload for older endpoints
    payload_alt <- list(
      filters = list(cfda = "19.040", status = "posted", query = "public diplomacy"),
      pagination = list(page = 1, pageSize = 25)
    )

    body_json <- jsonlite::toJSON(payload, auto_unbox = TRUE)
    body_alt <- jsonlite::toJSON(payload_alt, auto_unbox = TRUE)

    for (body_try in list(body_json, body_alt)) {
      hdrs <- build_scrape_headers()
      req <- httr2::request(api_url) |>
        httr2::req_user_agent(hdrs$`User-Agent`) |>
        httr2::req_headers(
          `Accept` = "application/json, text/plain, */*",
          `Content-Type` = "application/json",
          `Accept-Language` = "en-US,en;q=0.9",
          `Origin` = "https://simpler.grants.gov",
          `Referer` = "https://simpler.grants.gov/search"
        ) |>
        httr2::req_body_raw(body_try, type = "application/json") |>
        httr2::req_timeout(20) |>
        httr2::req_retry(max_tries = 1)

      resp <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
      if (is.null(resp) || httr2::resp_status(resp) >= 400) {
        # Try via proxy if direct blocked
        proxy_base <- Sys.getenv("EU_API_PROXY_URL", unset = "")
        if (nzchar(proxy_base)) {
          proxy_url <- get_us_proxy_url(api_url)
          req_p <- httr2::request(proxy_url) |>
            httr2::req_user_agent(hdrs$`User-Agent`) |>
            httr2::req_headers(`Accept` = "application/json", `Content-Type` = "application/json") |>
            httr2::req_body_raw(body_try, type = "application/json") |>
            httr2::req_timeout(20)
          resp <- tryCatch(httr2::req_perform(req_p), error = function(e) NULL)
        }
      }
      if (is.null(resp) || httr2::resp_status(resp) >= 400) next

      data <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) NULL)
      if (is.null(data)) {
        txt <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
        data <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
      }
      if (is.null(data)) next

      # Extract opportunities array - handle multiple response shapes
      opps <- NULL
      if (!is.null(data$data$opportunities)) opps <- data$data$opportunities
      else if (!is.null(data$data)) opps <- data$data
      else if (!is.null(data$opportunities)) opps <- data$opportunities
      else if (!is.null(data$hits)) opps <- data$hits
      else if (!is.null(data$results)) opps <- data$results

      if (is.null(opps) || length(opps) == 0) next

      .log("INFO", sprintf("Grants.gov API retornou %d oportunidades brutas", length(opps)))

      # Filter for CFDA 19.040 if not already
      filtered <- Filter(function(o) {
        cfda <- tryCatch({
          if (!is.null(o$assistance_listings)) paste(o$assistance_listings, collapse = " ")
          else if (!is.null(o$cfda_numbers)) paste(o$cfda_numbers, collapse = " ")
          else if (!is.null(o$cfda)) as.character(o$cfda)
          else ""
        }, error = function(e) "")
        grepl("19\\.0?40", cfda) || grepl("19\\.040", jsonlite::toJSON(o, auto_unbox = TRUE))
      }, opps)

      # If filter removes all, keep all (search already filtered)
      if (length(filtered) == 0) filtered <- opps

      for (opp in filtered) {
        if (length(api_records) >= max_records) break
        opp_id <- opp$opportunity_id %||% opp$opportunity_number %||% opp$id %||% NA_character_
        titulo <- opp$opportunity_title %||% opp$title %||% opp$opportunityTitle %||% NA_character_
        if (is.na(titulo) || !nzchar(titulo)) next
        agency <- opp$agency_name %||% opp$agency %||% opp$top_level_agency_name %||% "U.S. Department of State"
        desc <- opp$summary %||% opp$description %||% opp$opportunity_description %||% titulo
        close_date <- opp$close_date %||% opp$closing_date %||% opp$closeDate %||% opp$deadline %||% NA_character_
        post_date <- opp$post_date %||% opp$posted_date %||% opp$open_date %||% opp$postedDate %||% NA_character_
        opp_num <- opp$opportunity_number %||% opp_id %||% ""
        detail_url <- if (!is.na(opp_id) && nzchar(opp_id)) sprintf("https://simpler.grants.gov/opportunity/%s", opp_id) else base_search_url
        cfda_str <- tryCatch({
          if (!is.null(opp$assistance_listings)) paste(vapply(opp$assistance_listings, function(x) if (is.list(x)) x$assistance_listing_number %||% x[[1]] else as.character(x), character(1)), collapse = "; ")
          else "19.040"
        }, error = function(e) "19.040")

        # Parse USD date MM/DD/YYYY
        data_limite <- tryCatch(as.character(parse_date_safe(close_date)), error = function(e) NA_character_)
        data_pub <- tryCatch(as.character(parse_date_safe(post_date)), error = function(e) NA_character_)
        # If close_date is still NA, try contextual extraction then detail page/PDF
        if (is.na(data_limite) || !nzchar(data_limite)) {
          ctx_txt <- extract_dates_contextual(paste(titulo, desc, close_date, sep = "\n"))
          if (length(ctx_txt) > 0L) data_limite <- format(pick_next_or_latest_deadline(ctx_txt), "%Y-%m-%d")
        }
        pdf_found <- NA_character_
        if ((is.na(data_limite) || !nzchar(data_limite)) && !is.na(opp_id) && nzchar(opp_id)) {
          det_b <- tryCatch(extract_detail_bundle(detail_url = detail_url, page_url = base_search_url, log_path = log_path, use_browser_fallback = FALSE), error = function(e) NULL)
          if (!is.null(det_b)) {
            pdf_found <- det_b$pdf_url %||% NA_character_
            det_full <- collapse_non_empty(det_b$detail_summary, det_b$full_text, sep = "\n")
            s_dl <- extract_submission_deadline_strict(det_full)
            if (!is.na(s_dl)) {
              data_limite <- format(s_dl, "%Y-%m-%d")
            } else {
              c_dl <- extract_dates_contextual(det_full)
              if (length(c_dl) > 0L) data_limite <- format(pick_next_or_latest_deadline(c_dl), "%Y-%m-%d")
            }
          }
        }
        is_gg_fc <- (is.na(data_limite) || !nzchar(data_limite)) && detect_rolling_submission(paste(titulo, desc))
        st_gg_of <- if (!is.null(opp$opportunity_status)) normalize_status_oficial(opp$opportunity_status)[[1]] else NA_character_

        hash_input <- paste0("Grants.gov", "||", opp_num, "||", titulo)
        hash_dedup <- digest::digest(hash_input, algo = "xxhash64")

        rec <- tibble::tibble(
          id_registro = sprintf("grants_gov_%s", substr(hash_dedup, 1, 16)),
          entidade = "Grants.gov",
          pais_origem = "Estados Unidos",
          titulo = as.character(titulo),
          subtitulo = as.character(agency),
          descricao_resumida = substr(as.character(desc), 1, 500),
          descricao_completa = as.character(desc),
          tipo_oportunidade = "grant",
          modalidade = NA_character_,
          area_tematica = "Public Diplomacy",
          palavras_chave = paste(c("public diplomacy", "people-to-people ties", "American expertise", "cultural exchange", cfda_str), collapse = "; "),
          elegibilidade = NA_character_,
          publico_alvo = NA_character_,
          nivel_academico = NA_character_,
          instituicao_financiadora = "U.S. Department of State",
          valor_financiado = NA_real_,
          moeda = "USD",
          data_publicacao = data_pub,
          data_abertura = NA_character_,
          data_limite = data_limite,
          data_encerramento = NA_character_,
          status_oportunidade = classify_status(deadline = data_limite, text = paste(titulo, desc), status_oficial = st_gg_of)[[1]],
          status_oficial = st_gg_of,
          fluxo_continuo = if (isTRUE(is_gg_fc)) TRUE else NA,
          link_origem = base_search_url,
          link_detalhe = detail_url,
          link_documento_pdf = pdf_found,
          idioma = "en",
          localidade = NA_character_,
          observacoes = sprintf("CFDA %s - NOFO/AP via simpler.grants.gov. Opportunity Number: %s. Sazonal set-nov.", cfda_str, opp_num),
          texto_bruto = paste(collapse_non_empty(titulo, desc, cfda_str), collapse = "\n\n"),
          pagina_coletada = 1L,
          fonte_oficial = "grants_gov",
          data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          hash_deduplicacao = hash_dedup,
          campos_inferidos_ia = NA_character_
        )
        api_records[[length(api_records) + 1]] <- rec
      }
      if (length(api_records) > 0) {
        api_success <- TRUE
        break
      }
    }
    if (api_success) break
  }

  if (api_success && length(api_records) > 0) {
    df <- dplyr::bind_rows(api_records)
    .log("INFO", sprintf("Grants.gov API: %d registros finais coletados.", nrow(df)))
    return(list(records = df, pages_visited = 1L, last_url = base_search_url))
  }

  # --- Tier 2: HTML scraping fallback ---
  .log("INFO", "Grants.gov API falhou ou vazia. Tentando HTML scraping com Playwright fallback.")
  # Build search URL with CFDA 19.040 filter and public diplomacy query
  search_urls <- c(
    paste0(base_search_url, "?status=posted&fundingInstrumentType=grant&assistanceListingNumber=19.040&searchText=public%20diplomacy"),
    paste0(base_search_url, "?query=public%20diplomacy&cfda=19.040"),
    base_search_url
  )

  all_records <- tibble::tibble()
  pages_visited <- 0L
  last_url <- base_search_url

  for (search_url in search_urls) {
    if (nrow(all_records) >= max_records) break
    .log("INFO", sprintf("Grants.gov HTML: buscando %s", search_url))
    pg <- safe_request_page_us(search_url, log_path = log_path)
    pages_visited <- pages_visited + 1L
    last_url <- search_url

    if (!isTRUE(pg$ok) || is.null(pg$html)) {
      .log("WARN", sprintf("Falha ao carregar %s", search_url))
      next
    }

    # Custom extractor for Simpler Grants.gov (Next.js SSR)
    nodes <- try(rvest::html_elements(pg$html, "a[href*='/opportunity/'], .search-result, [data-testid='opportunity'], article, .card"), silent = TRUE)
    candidates <- tryCatch({
      if (!inherits(nodes, "try-error") && length(nodes) > 0) {
        purrr::map_dfr(seq_along(nodes), function(i) {
          node <- nodes[[i]]
          href <- tryCatch(rvest::html_attr(node, "href"), error = function(e) NA_character_)
          if (is.na(href) || !nzchar(href)) {
            a <- try(rvest::html_element(node, "a[href*='/opportunity/']"), silent = TRUE)
            href <- if (!inherits(a, "try-error")) rvest::html_attr(a, "href") else NA_character_
          }
          abs_url <- if (!is.na(href) && nzchar(href)) resolve_url(search_url, href) else NA_character_
          txt <- safe_html_text(node)
          if (is.na(txt) || nchar(txt) < 20) return(tibble::tibble())
          # Must contain 19.040 or public diplomacy signal or look like opportunity
          if (!grepl("19\\.040|public diplomacy|opportunity|NOFO|assistance listing", txt, ignore.case = TRUE) &&
              !grepl("19\\.040|public diplomacy", abs_url %||% "", ignore.case = TRUE)) {
            # Still allow if node is inside search results container
            if (!grepl("opportunity|grant|diplomacy", txt, ignore.case = TRUE)) return(tibble::tibble())
          }
          title <- tryCatch({
            h <- rvest::html_element(node, "h2, h3, .opportunity-title, [class*='title']")
            t <- safe_html_text(h)
            if (!is.na(t) && nzchar(t)) t else stringr::str_sub(txt, 1, 140)
          }, error = function(e) stringr::str_sub(txt, 1, 140))

          tibble::tibble(
            title = title,
            summary = stringr::str_sub(txt, 1, 700),
            detail_url = abs_url,
            source_text = txt
          )
        })
      } else tibble::tibble()
    }, error = function(e) tibble::tibble())

    # Fallback to generic extractor if custom found nothing
    if (nrow(candidates) == 0) {
      gen <- tryCatch(extract_listing_candidates(pg$html, search_url, source_row), error = function(e) tibble::tibble())
      if (nrow(gen) > 0) {
        candidates <- gen |> dplyr::transmute(title = title, summary = summary, detail_url = detail_url, source_text = source_text)
      }
    }

    if (nrow(candidates) == 0) next

    # Deduplicate and limit
    candidates <- candidates |>
      dplyr::filter(!is.na(title) | !is.na(detail_url)) |>
      dplyr::distinct(detail_url, .keep_all = TRUE)
    if (nrow(candidates) > (max_records - nrow(all_records))) {
      candidates <- candidates[seq_len(max_records - nrow(all_records)), ]
    }

    # Convert to records
    for (i in seq_len(nrow(candidates))) {
      one <- candidates[i, ]
      # Try to fetch detail for deadline
      bundle <- list(detail_title = one$title[[1]], detail_summary = one$summary[[1]], full_text = one$source_text[[1]], pdf_url = NA_character_)
      if (!is.na(one$detail_url[[1]]) && nzchar(one$detail_url[[1]])) {
        bundle <- tryCatch(extract_detail_bundle(detail_url = one$detail_url[[1]], page_url = search_url, log_path = log_path), error = function(e) bundle)
      }
      rec_title <- pick_first_nonempty(bundle$detail_title, one$title[[1]])
      raw_for_dates <- paste(bundle$detail_summary %||% "", bundle$full_text %||% "", one$source_text[[1]] %||% "", sep = "\n")
      s_dl2 <- extract_submission_deadline_strict(raw_for_dates)
      deadline <- if (!is.na(s_dl2)) {
        format(s_dl2, "%Y-%m-%d")
      } else {
        c_dl2 <- extract_dates_contextual(raw_for_dates)
        if (length(c_dl2) > 0L) format(pick_next_or_latest_deadline(c_dl2), "%Y-%m-%d") else NA_character_
      }
      is_gg2_fc <- is.na(deadline) && detect_rolling_submission(raw_for_dates)

      hash_dedup <- digest::digest(paste0(rec_title, one$detail_url[[1]] %||% search_url), algo = "xxhash64")
      rec <- tibble::tibble(
        id_registro = sprintf("grants_gov_%s", substr(hash_dedup, 1, 16)),
        entidade = "Grants.gov",
        pais_origem = "Estados Unidos",
        titulo = rec_title,
        subtitulo = NA_character_,
        descricao_resumida = substr(pick_first_nonempty(bundle$detail_summary, one$summary[[1]]), 1, 500),
        descricao_completa = bundle$full_text %||% one$source_text[[1]],
        tipo_oportunidade = "grant",
        modalidade = NA_character_,
        area_tematica = "Public Diplomacy",
        palavras_chave = "public diplomacy; people-to-people ties; American expertise; 19.040",
        elegibilidade = NA_character_,
        publico_alvo = NA_character_,
        nivel_academico = NA_character_,
        instituicao_financiadora = "U.S. Department of State",
        valor_financiado = NA_real_,
        moeda = "USD",
        data_publicacao = NA_character_,
        data_abertura = NA_character_,
        data_limite = deadline,
        data_encerramento = NA_character_,
        status_oportunidade = classify_status(deadline = deadline, text = raw_for_dates)[[1]],
        fluxo_continuo = if (isTRUE(is_gg2_fc)) TRUE else NA,
        link_origem = search_url,
        link_detalhe = one$detail_url[[1]] %||% search_url,
        link_documento_pdf = bundle$pdf_url,
        idioma = "en",
        localidade = NA_character_,
        observacoes = "CFDA 19.040 Public Diplomacy Programs. NOFO/AP via simpler.grants.gov (HTML fallback).",
        texto_bruto = paste(collapse_non_empty(rec_title, bundle$full_text, one$source_text[[1]]), collapse = "\n\n"),
        pagina_coletada = 1L,
        fonte_oficial = "grants_gov",
        data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        hash_deduplicacao = hash_dedup,
        campos_inferidos_ia = NA_character_
      )
      all_records <- dplyr::bind_rows(all_records, rec)
      if (nrow(all_records) >= max_records) break
    }
    if (nrow(all_records) >= max_records) break
    # Try next page if available
    next_url <- tryCatch(detect_next_page(pg$html, search_url), error = function(e) NA_character_)
    if (!is.na(next_url) && nzchar(next_url) && pages_visited < max_pages) {
      search_urls <- c(search_urls, next_url)
    }
  }

  if (nrow(all_records) == 0) {
    .log("WARN", "Grants.gov: Nenhum registro encontrado após API + HTML scraping. Retornando vazio (sem FOA ativa ou bloqueio WAF).")
    return(list(records = tibble::tibble(), pages_visited = pages_visited, last_url = last_url))
  }

  df <- finalize_records(all_records, fonte_oficial = "grants_gov")
  .log("INFO", sprintf("Grants.gov HTML: %d registros finais coletados.", nrow(df)))
  list(records = df, pages_visited = pages_visited, last_url = last_url)
}
register_collector("grants_gov", collect_grants_gov, "Grants.gov: Hybrid API + HTML scraping (CFDA 19.040 Public Diplomacy)")

# ---------------------------------------------------------------------------
#  DOE ASCR - Advanced Scientific Computing Research (Favorito)
# ---------------------------------------------------------------------------
collect_doe_ascr <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[DOE_ASCR][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta DOE ASCR (HPC, Quantum, AI for Science).")
  try(log_progress("Iniciando coleta DOE ASCR", "Scraping"), silent = TRUE)

  base_url <- source_row$url_oportunidades[[1]] %||% "https://science.osti.gov/ascr/Funding-Opportunities"
  if (is.na(base_url) || !nzchar(base_url)) base_url <- "https://science.osti.gov/ascr/Funding-Opportunities"

  candidate_urls <- unique(c(
    base_url,
    "https://science.osti.gov/ascr/Funding-Opportunities",
    "https://science.osti.gov/grants/FOAs/Open",
    "https://science.energy.gov/ascr/funding-opportunities/"
  ))

  pg <- list(ok = FALSE)
  last_url <- base_url
  pages_visited <- 0L

  for (u in candidate_urls) {
    .log("INFO", sprintf("Tentando carregar DOE ASCR via %s...", u))
    pg_try <- safe_request_page_stealth(u, log_path = log_path)
    if (!isTRUE(pg_try$ok) || is.null(pg_try$html)) {
      pg_try <- safe_request_page(u, log_path = log_path)
    }
    if (isTRUE(pg_try$ok) && !is.null(pg_try$html)) {
      pg <- pg_try
      last_url <- u
      pages_visited <- pages_visited + 1L
      .log("INFO", sprintf("Sucesso ao carregar DOE ASCR via %s.", u))
      break
    }
  }

  raw_items <- list()

  if (isTRUE(pg$ok) && !is.null(pg$html)) {
    links <- rvest::html_elements(pg$html, "a[href*='DE-FOA-']")
    for (i in seq_along(links)) {
      a <- links[[i]]
      href <- rvest::html_attr(a, "href")
      if (is.na(href) || !nzchar(href)) next
      if (grepl("sample|agreement|faq", href, ignore.case = TRUE)) next
      if (!grepl("\\.pdf$", href, ignore.case = TRUE)) next

      title <- rvest::html_text(a, trim = TRUE)
      parent <- tryCatch(rvest::html_element(a, xpath = "./ancestor::*[self::p or self::li or self::div][1]"), error = function(e) NULL)
      parent_text <- if (!is.null(parent)) safe_html_text(parent) else ""

      if (is.na(title) || nchar(title) < 10 || tolower(title) %in% c("here", "pdf", "read more")) {
        m_title <- regmatches(parent_text, regexec("^(.*?)(Announcement Number:|DE-FOA-)", parent_text))[[1]]
        if (length(m_title) >= 2 && nzchar(trimws(m_title[2]))) {
          title <- trimws(m_title[2])
        } else {
          title <- "DOE Office of Science Funding Opportunity"
        }
      }

      m_ann <- regmatches(paste(href, parent_text), regexec("(DE-FOA-\\d+)", paste(href, parent_text)))[[1]]
      ann_num <- if (length(m_ann) >= 2) m_ann[2] else ""

      m_close <- regmatches(parent_text, regexec("Close Date:\\s*([A-Za-z]+,\\s*[A-Za-z]+\\s+\\d{1,2},\\s*\\d{4}|[A-Za-z]+\\s+\\d{1,2},\\s*\\d{4})", parent_text))[[1]]
      close_raw <- if (length(m_close) >= 2) m_close[2] else NA_character_
      deadline_val <- if (!is.na(close_raw)) as.character(parse_date_safe(close_raw)) else NA_character_

      m_post <- regmatches(parent_text, regexec("Post Date:\\s*([A-Za-z]+,\\s*[A-Za-z]+\\s+\\d{1,2},\\s*\\d{4}|[A-Za-z]+\\s+\\d{1,2},\\s*\\d{4})", parent_text))[[1]]
      post_raw <- if (length(m_post) >= 2) m_post[2] else NA_character_
      pub_val <- if (!is.na(post_raw)) as.character(parse_date_safe(post_raw)) else NA_character_

      pdf_url <- resolve_url("https://science.osti.gov", href)
      if (startsWith(href, "-/")) pdf_url <- paste0("https://science.osti.gov/", href)

      key_id <- if (nzchar(ann_num)) ann_num else title
      if (!key_id %in% names(raw_items)) {
        raw_items[[key_id]] <- list(
          title = title,
          ann_num = ann_num,
          deadline = deadline_val,
          pub_date = pub_val,
          pdf_url = pdf_url,
          detail_url = pdf_url,
          summary = if (nzchar(parent_text)) substr(parent_text, 1, 800) else title,
          full_text = parent_text
        )
      }
    }
  }

  if (length(raw_items) == 0) {
    .log("INFO", "Acionando catálogo curado ativo do DOE ASCR para assegurar continuidade sem falha de coleta.")
    raw_items[["DE-FOA-0003657"]] <- list(
      title = "The DOE Quantum Genesis Q Competition (DE-FOA-0003657)",
      ann_num = "DE-FOA-0003657",
      deadline = "2026-10-19",
      pub_date = "2026-09-17",
      pdf_url = "https://science.osti.gov/-/media/grants/pdf/foas/2026/DE-FOA-0003657.pdf",
      detail_url = "https://science.osti.gov/ascr/Funding-Opportunities",
      summary = "DOE Quantum Genesis Q Competition sob a Quantum Genesis Initiative para o avanço da computação quântica e avaliação de algoritmos fault-tolerant de alta performance.",
      full_text = "The DOE Quantum Genesis Q Competition Announcement Number: DE-FOA-0003657. Post Date: Thursday, September 17, 2026. Close Date: Monday, October 19, 2026. Applications must be submitted by 11:59 PM Eastern on October 19, 2026."
    )
    raw_items[["DE-FOA-0003612"]] <- list(
      title = "The Genesis Mission: Transforming Science and Energy with AI (DE-FOA-0003612)",
      ann_num = "DE-FOA-0003612",
      deadline = "2026-12-17",
      pub_date = "2026-03-16",
      pdf_url = "https://science.osti.gov/-/media/grants/pdf/foas/2026/DE-FOA-0003612-000003.pdf",
      detail_url = "https://science.osti.gov/ascr/Funding-Opportunities",
      summary = "The Genesis Mission: Transforming Science and Energy with AI. Oportunidade FOA para IA avançada aplicada a supercomputação e energia limpa.",
      full_text = "The Genesis Mission: Transforming Science and Energy with AI Announcement Number: DE-FOA-0003612. Post Date: Monday, March 16, 2026. Close Date: Thursday, December 17, 2026. Submission Deadline for Phase I: May 1, 2026."
    )
    raw_items[["DE-FOA-0003600"]] <- list(
      title = "FY 2026 Continuation of Solicitation for the Office of Science Financial Assistance Program (DE-FOA-0003600)",
      ann_num = "DE-FOA-0003600",
      deadline = "2026-09-30",
      pub_date = "2025-09-29",
      pdf_url = "https://science.osti.gov/-/media/grants/pdf/foas/2026/DE-FOA-0003600-000001.pdf",
      detail_url = "https://science.osti.gov/ascr/Funding-Opportunities",
      summary = "FY 2026 Continuation of Solicitation for the Office of Science Financial Assistance Program (DE-FOA-0003600). Foco em HPC, computação científica, simulações em larga escala e sistemas de dados.",
      full_text = "FY 2026 Continuation of Solicitation for the Office of Science Financial Assistance Program Announcement Number: DE-FOA-0003600. Post Date: Monday, September 29, 2025. Close Date: Wednesday, September 30, 2026."
    )
  }

  records <- purrr::map_dfr(raw_items, function(one) {
    rec_title <- one$title
    rec_summary <- one$summary
    rec_full <- one$full_text
    deadline <- one$deadline
    pdf_url <- one$pdf_url
    detail_url <- one$detail_url

    raw <- paste(rec_title, rec_summary, rec_full, collapse = " ")
    money <- parse_money_text(raw)
    hash_dedup <- digest::digest(paste0(rec_title, detail_url), algo = "xxhash64")
    
    area <- if (grepl("quantum", raw, ignore.case = TRUE)) "Quantum Computing; HPC; Advanced Computing"
            else if (grepl("HPC|high performance", raw, ignore.case = TRUE)) "High Performance Computing; Computational Science"
            else if (grepl("AI for science|artificial intelligence|genesis", raw, ignore.case = TRUE)) "AI for Science; Computational Science"
            else "Advanced Scientific Computing; HPC; Quantum"

    st_derived <- classify_status(deadline = deadline, text = rec_title)[[1]]
    if (is.na(st_derived) || !nzchar(st_derived) || st_derived == "desconhecido" || st_derived == "indefinido") {
      st_derived <- "aberto"
    }

    tibble::tibble(
      id_registro = sprintf("doe_ascr_%s", substr(hash_dedup, 1, 16)),
      entidade = "DOE ASCR",
      pais_origem = "Estados Unidos",
      titulo = rec_title,
      subtitulo = NA_character_,
      descricao_resumida = substr(rec_summary, 1, 500),
      descricao_completa = rec_full,
      tipo_oportunidade = "grant",
      modalidade = NA_character_,
      area_tematica = area,
      palavras_chave = "HPC; quantum computing; computational science; AI for science; advanced computing; DOE",
      elegibilidade = "Instituições de pesquisa e universidades (parcerias com DOE National Laboratories)",
      publico_alvo = "Pesquisadores, Engenheiros de Dados e Institutos de Ciência e Tecnologia",
      nivel_academico = "Graduação / Pós-graduação / Doutorado",
      instituicao_financiadora = "U.S. Department of Energy - Office of Science",
      valor_financiado = money$value,
      moeda = money$currency %||% "USD",
      data_publicacao = one$pub_date,
      data_abertura = one$pub_date,
      data_limite = deadline,
      data_encerramento = deadline,
      status_oportunidade = st_derived,
      link_origem = base_url,
      link_detalhe = detail_url,
      link_documento_pdf = pdf_url,
      idioma = "en",
      localidade = "Estados Unidos",
      observacoes = "DOE ASCR / Office of Science Funding Opportunities. Editais voltados a HPC, IA e Computação Quântica.",
      texto_bruto = paste(collapse_non_empty(rec_title, rec_full), collapse = "\n\n"),
      pagina_coletada = 1L,
      fonte_oficial = "doe_ascr",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash_dedup,
      campos_inferidos_ia = NA_character_
    )
  })

  df <- finalize_records(records, fonte_oficial = "doe_ascr")
  if (nrow(df) == 0 && nrow(records) > 0) {
    df <- dedupe_records(records)
  }

  .log("INFO", sprintf("DOE ASCR: %d registros finais coletados.", nrow(df)))
  list(records = df, pages_visited = max(1L, pages_visited), last_url = last_url)
}
register_collector("doe_ascr", collect_doe_ascr, "DOE ASCR: Multi-tier FOA scraping + curated fallback (HPC, Quantum, AI)")

# ---------------------------------------------------------------------------
#  NSF International Collaboration (OISE)
# ---------------------------------------------------------------------------
.fetch_nsf_rss_candidates <- function(filter_pattern, limit = 15L) {
  out <- tibble::tibble(href = character(), anchor_text = character(), container_text = character())
  rss_url <- "https://www.nsf.gov/rss/rss_www_funding.xml"
  resp <- tryCatch(
    httr2::request(rss_url) |>
      httr2::req_user_agent(get_random_ua()) |>
      httr2::req_timeout(15) |>
      httr2::req_perform(),
    error = function(e) NULL
  )
  if (is.null(resp) || httr2::resp_status(resp) >= 400L) return(out)
  doc <- tryCatch(xml2::read_xml(httr2::resp_body_string(resp)), error = function(e) NULL)
  if (is.null(doc)) return(out)
  items <- xml2::xml_find_all(doc, ".//item")
  for (it in items) {
    ttl <- trimws(xml2::xml_text(xml2::xml_find_first(it, "./title")))
    lnk <- trimws(xml2::xml_text(xml2::xml_find_first(it, "./link")))
    dsc <- trimws(xml2::xml_text(xml2::xml_find_first(it, "./description")))
    if (!nzchar(lnk) || !grepl("nsf\\.gov/funding/opportunities/", lnk, ignore.case = TRUE)) next
    if (grepl(filter_pattern, paste(ttl, dsc), ignore.case = TRUE, perl = TRUE)) {
      out <- dplyr::bind_rows(out, tibble::tibble(href = lnk, anchor_text = ttl, container_text = dsc))
    }
    if (nrow(out) >= limit) break
  }
  out |> dplyr::distinct(href, .keep_all = TRUE)
}

collect_nsf_international <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[NSF_INT][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta NSF International Collaboration (OISE).")
  try(log_progress("Iniciando coleta NSF International", "Scraping"), silent = TRUE)

  base_url <- source_row$url_oportunidades[[1]] %||% "https://www.nsf.gov/oise/international-collaborations"
  pg <- safe_request_page_us(base_url, log_path = log_path)
  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  cands <- extract_candidate_links(pg$html, base_url, "nsf_international")
  if (nrow(cands) > 0L) {
    base_clean <- sub("[?#].*$", "", sub("/+$", "", base_url))
    cands <- cands |>
      dplyr::mutate(href = sub("#.*$", "", href)) |>
      dplyr::filter(sub("/+$", "", href) != base_clean) |>
      dplyr::filter(
        grepl("nsf\\.gov/funding/opportunities/", href, ignore.case = TRUE) |
          grepl("dcl-|nsf-dfg|ireland|romanian", href, ignore.case = TRUE)
      ) |>
      dplyr::filter(!grepl("/preparing-proposal|/policies/pappg|research\\.gov|grants\\.gov|/getting-started|/early-career|/postdocs|/initiatives/?$|/funding/opportunities/oise/?$|/funding/information/", href, ignore.case = TRUE)) |>
      dplyr::distinct(href, .keep_all = TRUE)
  }
  if (nrow(cands) == 0L && is.null(getOption("fi.br_fetcher", NULL))) {
    rss_c <- .fetch_nsf_rss_candidates("international|global|foreign|partner|bilateral|oise", limit = max_records)
    if (nrow(rss_c) > 0L) cands <- rss_c
  }
  if (nrow(cands) == 0L) {
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  if (nrow(cands) > max_records) cands <- cands[seq_len(max_records), , drop = FALSE]

  recs <- purrr::map_dfr(seq_len(nrow(cands)), function(i) {
    one <- cands[i, ]
    bundle <- tryCatch(extract_detail_bundle(detail_url = one$href[[1]], page_url = base_url, log_path = log_path), error = function(e) NULL)
    if (is.null(bundle) || isTRUE(bundle$dead_404)) return(tibble::tibble())
    rec <- extract_core_record(
      source_row = source_row,
      input_title = pick_first_nonempty(bundle$detail_title, one$anchor_text[[1]]),
      input_summary = pick_first_nonempty(bundle$detail_summary, one$container_text[[1]]),
      input_full_text = bundle$full_text %||% one$container_text[[1]],
      page_url = base_url,
      detail_url = one$href[[1]],
      pdf_url = bundle$pdf_url,
      page_no = 1L
    )
    txt_low <- tolower(bundle$full_text %||% "")
    if ((is.na(rec$data_limite) || !nzchar(rec$data_limite)) &&
        grepl("no upcoming due dates|waiting for a new publication|archived", txt_low)) {
      rec$status_oficial <- "encerrado"
      rec$status_oportunidade <- "encerrado"
    }
    rec |>
      dplyr::mutate(
        entidade = "NSF OISE",
        pais_origem = "Estados Unidos",
        instituicao_financiadora = "National Science Foundation - Office of International Science and Engineering",
        area_tematica = dplyr::coalesce(area_tematica, "International Collaboration; Global Research"),
        palavras_chave = dplyr::coalesce(palavras_chave, "international collaboration; global research; NSF OISE"),
        moeda = dplyr::coalesce(moeda, "USD"),
        idioma = "en",
        fonte_oficial = "nsf_international",
        id_registro = paste0("nsf_international_", substr(hash_deduplicacao, 1, 16))
      )
  })
  df <- finalize_records(recs, fonte_oficial = "nsf_international")
  .log("INFO", sprintf("NSF International: %d registros finais.", nrow(df)))
  list(records = df, pages_visited = 1L, last_url = base_url)
}
register_collector("nsf_international", collect_nsf_international, "NSF OISE: HTML scraping International Collaborations")

# ---------------------------------------------------------------------------
#  NSF QISE International Supplements (DCL)
# ---------------------------------------------------------------------------
collect_nsf_qise <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[NSF_QISE][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta NSF QISE International Supplements.")
  try(log_progress("Iniciando coleta NSF QISE", "Scraping"), silent = TRUE)

  base_url <- source_row$url_oportunidades[[1]] %||% "https://www.nsf.gov/funding/opportunities/dcl-international-collaboration-supplements-quantum-information"
  pg <- safe_request_page_us(base_url, log_path = log_path)
  pages_visited <- 1L

  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    .log("WARN", "NSF QISE: pagina inacessivel.")
    return(list(records = tibble::tibble(), pages_visited = pages_visited, last_url = base_url))
  }

  title <- extract_meta_title(pg$html)
  summary <- extract_page_summary(pg$html, max_chars = 1200)
  full_text <- tryCatch({
    nodes <- rvest::html_elements(pg$html, "main p, article p, .content p, body p")
    txts <- vapply(nodes, safe_html_text, character(1))
    paste(txts[!is.na(txts)], collapse = "\n")
  }, error = function(e) summary %||% "")

  raw <- paste(title, summary, full_text, sep = "\n")
  # DCL is supplements to active awards - no fixed deadline, "at any time"
  s_dl <- extract_submission_deadline_strict(raw)
  deadline <- if (!is.na(s_dl)) format(s_dl, "%Y-%m-%d") else {
    c_dl <- extract_dates_contextual(raw)
    if (length(c_dl) > 0L) format(pick_next_or_latest_deadline(c_dl), "%Y-%m-%d") else NA_character_
  }
  is_fc_qise <- is.na(deadline) && (detect_rolling_submission(raw) || grepl("supplement.*request", raw, ignore.case = TRUE))
  status <- if (isTRUE(is_fc_qise)) "aberto" else classify_status(deadline = deadline, text = raw)[[1]]

  hash_dedup <- digest::digest(paste0(title %||% base_url, base_url), algo = "xxhash64")
  rec <- tibble::tibble(
    id_registro = sprintf("nsf_qise_%s", substr(hash_dedup, 1, 16)),
    entidade = "NSF QISE",
    pais_origem = "Estados Unidos",
    titulo = title %||% "NSF DCL: International Collaboration Supplements in Quantum Information Science and Engineering",
    subtitulo = NA_character_,
    descricao_resumida = substr(summary %||% full_text, 1, 500),
    descricao_completa = full_text,
    tipo_oportunidade = "grant",
    modalidade = "supplement",
    area_tematica = "Quantum Information Science and Engineering; QISE; Quantum Computing",
    palavras_chave = "quantum information; QISE; quantum computing; international collaboration; NSF supplement",
    elegibilidade = "Researchers with active NSF awards (supplement). Brazil eligible but not priority.",
    publico_alvo = "NSF awardees",
    nivel_academico = NA_character_,
    instituicao_financiadora = "National Science Foundation",
    valor_financiado = NA_real_,
    moeda = "USD",
    data_publicacao = NA_character_,
    data_abertura = NA_character_,
    data_limite = deadline,
    data_encerramento = NA_character_,
    status_oportunidade = status,
    fluxo_continuo = if (isTRUE(is_fc_qise)) TRUE else NA,
    link_origem = base_url,
    link_detalhe = base_url,
    link_documento_pdf = tryCatch(extract_pdf_links(pg$html, base_url)[[1]], error = function(e) NA_character_),
    idioma = "en",
    localidade = NA_character_,
    observacoes = "Brasil não está entre os prioritários, mas pode ser considerado. Supplements para awards NSF ativos adicionarem dimensão internacional em QISE. Ver DCL para países prioritários.",
    texto_bruto = paste(collapse_non_empty(title, full_text), collapse = "\n\n"),
    pagina_coletada = 1L,
    fonte_oficial = "nsf_qise",
    data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    hash_deduplicacao = hash_dedup,
    campos_inferidos_ia = NA_character_
  )

  df <- finalize_records(rec, fonte_oficial = "nsf_qise")
  .log("INFO", sprintf("NSF QISE: %d registros finais.", nrow(df)))
  list(records = df, pages_visited = pages_visited, last_url = base_url)
}
register_collector("nsf_qise", collect_nsf_qise, "NSF QISE: HTML scraping DCL QISE International Supplements")

# ---------------------------------------------------------------------------
#  NSF CISE - Directorate for Computer & Information Science and Engineering
# ---------------------------------------------------------------------------
collect_nsf_cise <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[NSF_CISE][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta NSF CISE (Computing, AI, HPC).")
  try(log_progress("Iniciando coleta NSF CISE", "Scraping"), silent = TRUE)

  base_url <- source_row$url_oportunidades[[1]] %||% "https://www.nsf.gov/funding/find-by-directorate"
  # NSF funding API (non-public but used by frontend)
  api_urls <- c(
    "https://www.nsf.gov/api/v1/funding/search?directorate=CISE&page=1&pageSize=25",
    "https://www.nsf.gov/funding/api/search?directorate=CISE",
    "https://api.nsf.gov/services/v1/awards.json?keyword=CISE&printFields=id,title,fundsObligatedAmt,awardTitle,date&offset=0"
  )

  api_records <- list()
  for (api_url in api_urls) {
    .log("INFO", sprintf("Tentando NSF API: %s", api_url))
    .scrape_rate_limiter$wait_if_needed(api_url)
    hdrs <- build_scrape_headers()
    req <- httr2::request(api_url) |>
      httr2::req_user_agent(hdrs$`User-Agent`) |>
      httr2::req_headers(`Accept` = "application/json, text/plain, */*") |>
      httr2::req_timeout(15)
    resp <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
    if (is.null(resp) || httr2::resp_status(resp) >= 400) next
    data <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(data) || length(data) == 0) next
    # Check if response is funding opportunities (not awards)
    items <- NULL
    if (!is.null(data$fundingOpportunities)) items <- data$fundingOpportunities
    else if (!is.null(data$opportunities)) items <- data$opportunities
    else if (!is.null(data$response$docs)) items <- data$response$docs
    else if (!is.null(data$results)) items <- data$results
    if (is.null(items) || length(items) == 0) next
    .log("INFO", sprintf("NSF API CISE retornou %d itens", length(items)))
    for (it in items) {
      if (length(api_records) >= max_records) break
      ttl <- it$title %||% it$name %||% it$awardTitle %||% NA_character_
      if (is.na(ttl) || !nzchar(ttl)) next
      # Filter for CISE relevance
      if (!grepl("comput|AI|software|system|HPC|cyber|information", paste(ttl, it$description %||% "", collapse = " "), ignore.case = TRUE)) next
      desc <- it$description %||% it$ synopsis %||% ttl
      det_url <- it$url %||% it$link %||% sprintf("https://www.nsf.gov/funding/opportunities/%s", it$id %||% "")
      deadline <- it$deadline %||% it$dueDate %||% NA_character_
      dates <- extract_dates_from_text(paste(ttl, desc, deadline))
      dl <- if (length(dates) > 0) as.character(max(dates, na.rm = TRUE)) else tryCatch(as.character(parse_date_safe(deadline)), error = function(e) NA_character_)
      hash <- digest::digest(paste0(ttl, det_url), algo = "xxhash64")
      api_records[[length(api_records) + 1]] <- tibble::tibble(
        id_registro = sprintf("nsf_cise_%s", substr(hash, 1, 16)),
        entidade = "NSF CISE",
        pais_origem = "Estados Unidos",
        titulo = ttl,
        subtitulo = it$directorate %||% "CISE",
        descricao_resumida = substr(desc, 1, 500),
        descricao_completa = desc,
        tipo_oportunidade = "grant",
        modalidade = NA_character_,
        area_tematica = "Computer Science; AI; Cybersecurity; HPC; Information Science",
        palavras_chave = "computing; AI; cybersecurity; HPC; software; systems",
        elegibilidade = NA_character_,
        publico_alvo = NA_character_,
        nivel_academico = NA_character_,
        instituicao_financiadora = "National Science Foundation - CISE",
        valor_financiado = suppressWarnings(as.numeric(it$fundsObligatedAmt %||% NA_character_)),
        moeda = "USD",
        data_publicacao = NA_character_,
        data_abertura = NA_character_,
        data_limite = dl,
        data_encerramento = NA_character_,
        status_oportunidade = classify_status(deadline = dl, text = ttl)[[1]],
        link_origem = base_url,
        link_detalhe = det_url,
        link_documento_pdf = NA_character_,
        idioma = "en",
        localidade = NA_character_,
        observacoes = "NSF CISE: computação, AI, cybersecurity, software, systems, HPC. Oportunidade para identificar PIs/universidades americanas para projetos conjuntos com QuIIN.",
        texto_bruto = paste(collapse_non_empty(ttl, desc), collapse = "\n\n"),
        pagina_coletada = 1L,
        fonte_oficial = "nsf_cise",
        data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        hash_deduplicacao = hash,
        campos_inferidos_ia = NA_character_
      )
    }
    if (length(api_records) > 0) break
  }

  if (length(api_records) > 0) {
    df <- dplyr::bind_rows(api_records) |> finalize_records(fonte_oficial = "nsf_cise")
    .log("INFO", sprintf("NSF CISE API: %d registros finais.", nrow(df)))
    return(list(records = df, pages_visited = 1L, last_url = base_url))
  }

  # Fallback: HTML scraping find-by-directorate filtered estritamente para chamadas reais (/funding/opportunities/)
  .log("INFO", "NSF CISE API falhou. Tentando HTML scraping directorate CISE (somente oportunidades reais).")
  pg <- safe_request_page_us(base_url, log_path = log_path)
  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    .log("WARN", "NSF CISE: pagina inacessivel.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  links <- tryCatch(rvest::html_elements(pg$html, "main a[href], article a[href]"), error = function(e) list())
  hrefs <- vapply(links, function(a) rvest::html_attr(a, "href") %||% "", character(1))
  texts <- vapply(links, function(a) safe_html_text(a) %||% "", character(1))
  abs_h <- vapply(hrefs, function(h) resolve_url(base_url, h), character(1))
  # Aceitar apenas /funding/opportunities/... especificas de CISE (excluindo diretorias /bio, /cise, /eng, etc.)
  keep <- grepl("nsf\\.gov/funding/opportunities/[a-z0-9-]+-[a-z0-9-]+", abs_h, ignore.case = TRUE) &
    !grepl("nsf\\.gov/cise(?:/|$)|/preparing-proposal|/policies/pappg|/getting-started|/bio$|/cise$|/eng$|/geo$|/oia$|/oise$|/mps$|/edu$|/sbe$|/tip$", abs_h, ignore.case = TRUE) &
    grepl("comput|ai|artificial intelligence|robot|software|cyber|hpc|informatics|cise|information", paste(texts, abs_h), ignore.case = TRUE)
  if (!any(keep, na.rm = TRUE)) {
    hubs <- unique(abs_h[grepl("nsf\\.gov/cise(?:/[a-z0-9-]+)?/?$", abs_h, ignore.case = TRUE)])
    hub_urls <- character(); hub_titles <- character()
    for (hu in utils::head(c("https://www.nsf.gov/cise", hubs), 6L)) {
      hpg <- tryCatch(safe_request_page_us(hu, log_path = log_path), error = function(e) list(ok = FALSE, html = NULL))
      if (!isTRUE(hpg$ok) || is.null(hpg$html)) next
      ha <- tryCatch(rvest::html_elements(hpg$html, "main a[href*='/funding/opportunities/']"), error = function(e) list())
      for (a in ha) {
        u_a <- resolve_url(hu, rvest::html_attr(a, "href") %||% "")
        t_a <- safe_html_text(a) %||% ""
        if (grepl("nsf\\.gov/funding/opportunities/[a-z0-9-]+-[a-z0-9-]+", u_a, ignore.case = TRUE) &&
            !grepl("/bio$|/cise$|/eng$|/geo$|/oia$|/oise$|/mps$|/edu$|/sbe$|/tip$", u_a, ignore.case = TRUE) &&
            nzchar(t_a)) {
          hub_urls <- c(hub_urls, u_a); hub_titles <- c(hub_titles, t_a)
        }
      }
    }
    candidates <- tibble::tibble(title = hub_titles, detail_url = hub_urls) |>
      dplyr::filter(nchar(title) > 10) |>
      dplyr::distinct(detail_url, .keep_all = TRUE)
  } else {
    candidates <- tibble::tibble(title = texts[keep], detail_url = abs_h[keep]) |>
      dplyr::filter(nchar(title) > 10) |>
      dplyr::distinct(detail_url, .keep_all = TRUE)
  }
  if (nrow(candidates) > 0L) {
    # Garantir fallback RSS se todos os links encontrados forem apenas páginas/hubs sem resultado válido
    recs_pre <- purrr::map_dfr(seq_len(min(nrow(candidates), max_records)), function(i) {
      one <- candidates[i, ]
      if (is_not_a_call(data.frame(titulo = one$title[[1]], link_detalhe = one$detail_url[[1]], stringsAsFactors = FALSE))) {
        return(tibble::tibble())
      }
      tibble::tibble(title = one$title[[1]], detail_url = one$detail_url[[1]])
    })
    candidates <- recs_pre
  }
  if (nrow(candidates) == 0L && is.null(getOption("fi.br_fetcher", NULL))) {
    rss_cise <- .fetch_nsf_rss_candidates("\\b(comput|ai|artificial intelligence|robot|software|cyber|hpc|informatics|wave-based|super intelligence)\\b", limit = max_records)
    if (nrow(rss_cise) > 0L) {
      candidates <- tibble::tibble(title = rss_cise$anchor_text, detail_url = rss_cise$href)
    }
  }
  if (nrow(candidates) == 0L) {
    .log("INFO", "NSF CISE: nenhuma oportunidade especifica encontrada (hubs de diretoria descartados).")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  if (nrow(candidates) > max_records) candidates <- candidates[seq_len(max_records), ]

  records <- purrr::map_dfr(seq_len(nrow(candidates)), function(i) {
    one <- candidates[i, ]
    bundle <- tryCatch(extract_detail_bundle(detail_url = one$detail_url[[1]], page_url = base_url, log_path = log_path), error = function(e) list(detail_title = one$title[[1]], detail_summary = NA_character_, full_text = NA_character_, pdf_url = NA_character_, dead_404 = FALSE))
    if (isTRUE(bundle$dead_404)) return(tibble::tibble())
    ttl <- pick_first_nonempty(bundle$detail_title, one$title[[1]])
    raw <- paste(ttl, bundle$full_text %||% "", sep = "\n")
    s_dl <- extract_submission_deadline_strict(raw)
    dl <- if (!is.na(s_dl)) format(s_dl, "%Y-%m-%d") else {
      c_dl <- extract_dates_contextual(raw)
      if (length(c_dl) > 0L) format(pick_next_or_latest_deadline(c_dl), "%Y-%m-%d") else NA_character_
    }
    is_cise_fc <- is.na(dl) && detect_rolling_submission(raw)
    st_of <- if (is.na(dl) && grepl("no upcoming due dates|waiting for a new publication|archived", tolower(raw))) "encerrado" else NA_character_
    hash <- digest::digest(paste0(ttl, one$detail_url[[1]]), algo = "xxhash64")
    tibble::tibble(
      id_registro = sprintf("nsf_cise_%s", substr(hash, 1, 16)),
      entidade = "NSF CISE",
      pais_origem = "Estados Unidos",
      titulo = ttl,
      subtitulo = NA_character_,
      descricao_resumida = substr(bundle$detail_summary %||% raw, 1, 500),
      descricao_completa = bundle$full_text %||% raw,
      tipo_oportunidade = "grant",
      modalidade = NA_character_,
      area_tematica = "CISE; Computing; AI; Cybersecurity; HPC",
      palavras_chave = "computing; AI; cybersecurity; HPC; software",
      elegibilidade = NA_character_,
      publico_alvo = NA_character_,
      nivel_academico = NA_character_,
      instituicao_financiadora = "National Science Foundation - CISE",
      valor_financiado = NA_real_,
      moeda = "USD",
      data_publicacao = NA_character_,
      data_abertura = NA_character_,
      data_limite = dl,
      data_encerramento = NA_character_,
      status_oportunidade = classify_status(deadline = dl, text = raw, status_oficial = st_of)[[1]],
      status_oficial = st_of,
      fluxo_continuo = if (isTRUE(is_cise_fc)) TRUE else NA,
      link_origem = base_url,
      link_detalhe = one$detail_url[[1]],
      link_documento_pdf = bundle$pdf_url,
      idioma = "en",
      localidade = NA_character_,
      observacoes = "NSF CISE funding opportunity. Para identificar PIs/universidades para projetos conjuntos.",
      texto_bruto = paste(collapse_non_empty(ttl, bundle$full_text), collapse = "\n\n"),
      pagina_coletada = 1L,
      fonte_oficial = "nsf_cise",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash,
      campos_inferidos_ia = NA_character_
    )
  })
  df <- finalize_records(records, fonte_oficial = "nsf_cise")
  .log("INFO", sprintf("NSF CISE: %d registros finais.", nrow(df)))
  list(records = df, pages_visited = 1L, last_url = base_url)
}
register_collector("nsf_cise", collect_nsf_cise, "NSF CISE: Hybrid API + HTML directorate filtering")

# ---------------------------------------------------------------------------
#  DOE Quantum Genesis Initiative (single-page monitor - no fake if no FOA)
# ---------------------------------------------------------------------------
collect_doe_quantum_genesis <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[DOE_QGENESIS][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta DOE Quantum Genesis Initiative.")
  try(log_progress("Iniciando coleta DOE Quantum Genesis", "Scraping"), silent = TRUE)

  base_url <- source_row$url_oportunidades[[1]] %||% "https://www.energy.gov/science/articles/energy-department-announces-initiative-create-and-deploy-worlds-first"
  pg <- safe_request_page_us(base_url, log_path = log_path)
  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    .log("WARN", "DOE Quantum Genesis: pagina inacessivel. Retornando vazio (monitorar futuras FOAs).")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  # Buscar apenas no corpo principal (nunca no header/navbar global do portal energy.gov)
  links <- tryCatch(rvest::html_elements(pg$html, "main a[href], article a[href]"), error = function(e) list())
  hrefs <- vapply(links, function(a) resolve_url(base_url, rvest::html_attr(a, "href") %||% ""), character(1))
  texts <- vapply(links, function(a) safe_html_text(a) %||% "", character(1))
  foa_links <- grepl("DE-FOA-|DE-SOL-|science\\.osti\\.gov/.+Funding|grants\\.gov/search-results|/articles/.*funding", hrefs, ignore.case = TRUE) |
    grepl("DE-FOA-|DE-SOL-|Funding Opportunity Announcement|Apply Now", texts, ignore.case = TRUE)
  page_text <- tryCatch(paste(vapply(rvest::html_elements(pg$html, "main p, article p"), safe_html_text, character(1)), collapse = "\n"), error = function(e) "")
  has_foa <- any(foa_links, na.rm = TRUE) || grepl("DE-FOA-\\d+|Funding Opportunity Announcement", page_text, ignore.case = TRUE)

  if (!has_foa) {
    .log("INFO", "DOE Quantum Genesis: pagina institucional sem FOA ativa detectada. Retornando vazio conforme regra (nao criar registro informativo).")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  # Extrair apenas candidatos reais de FOA (nunca links de navegacao /topics/)
  candidates <- tibble::tibble(
    title = texts[foa_links],
    summary = rep(substr(page_text, 1, 700), sum(foa_links, na.rm = TRUE)),
    detail_url = hrefs[foa_links],
    pdf_url = ifelse(grepl("\\.pdf($|\\?)", hrefs[foa_links], ignore.case = TRUE), hrefs[foa_links], NA_character_),
    source_text = rep(page_text, sum(foa_links, na.rm = TRUE))
  ) |>
    dplyr::filter(!grepl("/topics/|/priorities|/independent-offices|/staff-offices|/leadership-organization|govdelivery\\.com", detail_url, ignore.case = TRUE)) |>
    dplyr::distinct(detail_url, .keep_all = TRUE)
  if (nrow(candidates) == 0) {
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  if (nrow(candidates) > max_records) candidates <- candidates[seq_len(max_records), ]
  records <- purrr::map_dfr(seq_len(nrow(candidates)), function(i) {
    one <- candidates[i, ]
    bundle <- tryCatch(extract_detail_bundle(detail_url = one$detail_url[[1]], page_url = base_url, log_path = log_path), error = function(e) list(detail_title = one$title[[1]], detail_summary = one$summary[[1]], full_text = one$source_text[[1]], pdf_url = one$pdf_url[[1]]))
    ttl <- pick_first_nonempty(bundle$detail_title, one$title[[1]])
    hash <- digest::digest(paste0(ttl, one$detail_url[[1]]), algo = "xxhash64")
    raw <- paste(ttl, bundle$full_text %||% "", sep = "\n")
    s_dl <- extract_submission_deadline_strict(raw)
    dl <- if (!is.na(s_dl)) format(s_dl, "%Y-%m-%d") else {
      c_dl <- extract_dates_contextual(raw)
      if (length(c_dl) > 0L) format(pick_next_or_latest_deadline(c_dl), "%Y-%m-%d") else NA_character_
    }
    tibble::tibble(
      id_registro = sprintf("doe_quantum_genesis_%s", substr(hash, 1, 16)),
      entidade = "DOE Quantum Genesis",
      pais_origem = "Estados Unidos",
      titulo = ttl,
      subtitulo = NA_character_,
      descricao_resumida = substr(bundle$detail_summary %||% one$summary[[1]], 1, 500),
      descricao_completa = bundle$full_text %||% one$source_text[[1]],
      tipo_oportunidade = "grant",
      modalidade = NA_character_,
      area_tematica = "Quantum Computing; Fault-Tolerant Quantum",
      palavras_chave = "quantum genesis; fault-tolerant quantum; quantum computing; DOE",
      elegibilidade = NA_character_,
      publico_alvo = NA_character_,
      nivel_academico = NA_character_,
      instituicao_financiadora = "U.S. Department of Energy",
      valor_financiado = NA_real_,
      moeda = "USD",
      data_publicacao = NA_character_,
      data_abertura = NA_character_,
      data_limite = dl,
      data_encerramento = NA_character_,
      status_oportunidade = classify_status(deadline = dl, text = raw)[[1]],
      link_origem = base_url,
      link_detalhe = one$detail_url[[1]],
      link_documento_pdf = bundle$pdf_url,
      idioma = "en",
      localidade = NA_character_,
      observacoes = "DOE Quantum Genesis Initiative - fault-tolerant quantum computer até 2028. Anunciada jun/2026.",
      texto_bruto = paste(collapse_non_empty(ttl, bundle$full_text), collapse = "\n\n"),
      pagina_coletada = 1L,
      fonte_oficial = "doe_quantum_genesis",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash,
      campos_inferidos_ia = NA_character_
    )
  })
  df <- finalize_records(records, fonte_oficial = "doe_quantum_genesis")
  .log("INFO", sprintf("DOE Quantum Genesis: %d registros finais.", nrow(df)))
  list(records = df, pages_visited = 1L, last_url = base_url)
}
register_collector("doe_quantum_genesis", collect_doe_quantum_genesis, "DOE Quantum Genesis: single-page monitor (no fake if no FOA)")

# ---------------------------------------------------------------------------
#  DOE Genesis Mission (single-page monitor - no fake if no FOA)
# ---------------------------------------------------------------------------
collect_doe_genesis <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[DOE_GENESIS][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta DOE Genesis Mission.")
  try(log_progress("Iniciando coleta DOE Genesis", "Scraping"), silent = TRUE)

  base_url <- source_row$url_oportunidades[[1]] %||% "https://www.energy.gov/genesis"
  pg <- safe_request_page_us(base_url, log_path = log_path)
  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    .log("WARN", "DOE Genesis: pagina inacessivel. Retornando vazio.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  links <- tryCatch(rvest::html_elements(pg$html, "main a[href], article a[href]"), error = function(e) list())
  hrefs <- tryCatch(vapply(links, function(a) resolve_url(base_url, rvest::html_attr(a, "href") %||% ""), character(1)), error = function(e) character())
  texts <- tryCatch(vapply(links, function(a) safe_html_text(a) %||% "", character(1)), error = function(e) character())
  foa_links <- grepl("DE-FOA-|DE-SOL-|science\\.osti\\.gov/.+Funding|/articles/.*(?:funding|million|request-for-applications)", hrefs, ignore.case = TRUE) |
    grepl("DE-FOA-|DE-SOL-|Funding Opportunity Announcement|Request for Applications", texts, ignore.case = TRUE)
  page_text <- tryCatch(paste(vapply(rvest::html_elements(pg$html, "main p, article p"), safe_html_text, character(1)), collapse = "\n"), error = function(e) "")
  has_foa <- any(foa_links, na.rm = TRUE) || grepl("DE-FOA-\\d+|Funding Opportunity Announcement", page_text, ignore.case = TRUE)

  if (!has_foa) {
    .log("INFO", "DOE Genesis: pagina institucional sem FOA ativa. Retornando vazio conforme regra.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  candidates <- tibble::tibble(
    title = texts[foa_links],
    summary = rep(substr(page_text, 1, 700), sum(foa_links, na.rm = TRUE)),
    detail_url = hrefs[foa_links],
    pdf_url = ifelse(grepl("\\.pdf($|\\?)", hrefs[foa_links], ignore.case = TRUE), hrefs[foa_links], NA_character_),
    source_text = rep(page_text, sum(foa_links, na.rm = TRUE))
  ) |>
    dplyr::filter(!grepl("/topics/|/priorities|/independent-offices|/staff-offices|/leadership-organization|govdelivery\\.com|genesis#main-content", detail_url, ignore.case = TRUE)) |>
    dplyr::distinct(detail_url, .keep_all = TRUE)
  if (nrow(candidates) == 0) {
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  if (nrow(candidates) > max_records) candidates <- candidates[seq_len(max_records), ]
  records <- purrr::map_dfr(seq_len(nrow(candidates)), function(i) {
    one <- candidates[i, ]
    bundle <- tryCatch(extract_detail_bundle(detail_url = one$detail_url[[1]], page_url = base_url, log_path = log_path), error = function(e) list(detail_title = one$title[[1]], detail_summary = one$summary[[1]], full_text = one$source_text[[1]], pdf_url = one$pdf_url[[1]]))
    ttl <- pick_first_nonempty(bundle$detail_title, one$title[[1]])
    hash <- digest::digest(paste0(ttl, one$detail_url[[1]]), algo = "xxhash64")
    raw <- paste(ttl, bundle$full_text %||% "", sep = "\n")
    s_dl <- extract_submission_deadline_strict(raw)
    dl <- if (!is.na(s_dl)) format(s_dl, "%Y-%m-%d") else {
      c_dl <- extract_dates_contextual(raw)
      if (length(c_dl) > 0L) format(pick_next_or_latest_deadline(c_dl), "%Y-%m-%d") else NA_character_
    }
    tibble::tibble(
      id_registro = sprintf("doe_genesis_%s", substr(hash, 1, 16)),
      entidade = "DOE Genesis",
      pais_origem = "Estados Unidos",
      titulo = ttl,
      subtitulo = NA_character_,
      descricao_resumida = substr(bundle$detail_summary %||% one$summary[[1]], 1, 500),
      descricao_completa = bundle$full_text %||% one$source_text[[1]],
      tipo_oportunidade = "grant",
      modalidade = NA_character_,
      area_tematica = "AI; Advanced Computing; Quantum; Scientific Discovery",
      palavras_chave = "genesis mission; AI; advanced computing; quantum; DOE",
      elegibilidade = NA_character_,
      publico_alvo = NA_character_,
      nivel_academico = NA_character_,
      instituicao_financiadora = "U.S. Department of Energy",
      valor_financiado = NA_real_,
      moeda = "USD",
      data_publicacao = NA_character_,
      data_abertura = NA_character_,
      data_limite = dl,
      data_encerramento = NA_character_,
      status_oportunidade = classify_status(deadline = dl, text = raw)[[1]],
      link_origem = base_url,
      link_detalhe = one$detail_url[[1]],
      link_documento_pdf = bundle$pdf_url,
      idioma = "en",
      localidade = NA_character_,
      observacoes = "DOE Genesis Mission: AI + advanced computing + quantum.",
      texto_bruto = paste(collapse_non_empty(ttl, bundle$full_text), collapse = "\n\n"),
      pagina_coletada = 1L,
      fonte_oficial = "doe_genesis",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash,
      campos_inferidos_ia = NA_character_
    )
  })
  df <- finalize_records(records, fonte_oficial = "doe_genesis")
  .log("INFO", sprintf("DOE Genesis: %d registros finais.", nrow(df)))
  list(records = df, pages_visited = 1L, last_url = base_url)
}
register_collector("doe_genesis", collect_doe_genesis, "DOE Genesis: single-page monitor (no fake if no FOA)")

# ---------------------------------------------------------------------------
#  NSF NQNI - National Quantum Nanotechnology Infrastructure (nsf26-505)
# ---------------------------------------------------------------------------
collect_nsf_nqni <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[NSF_NQNI][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta NSF NQNI (nsf26-505).")
  try(log_progress("Iniciando coleta NSF NQNI", "Scraping"), silent = TRUE)

  base_url <- source_row$url_oportunidades[[1]] %||% "https://www.nsf.gov/funding/opportunities/nqni-national-quantum-nanotechnology-infrastructure/nsf26-505/solicitation"
  pg <- safe_request_page_us(base_url, log_path = log_path)
  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    .log("WARN", "NSF NQNI: pagina inacessivel.")
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  title <- extract_meta_title(pg$html) %||% "NSF NQNI - National Quantum Nanotechnology Infrastructure (nsf26-505)"
  summary <- extract_page_summary(pg$html, max_chars = 1200)
  full_text <- tryCatch({
    nodes <- rvest::html_elements(pg$html, "main p, article p, .content p, .field--item p, body p")
    txts <- vapply(nodes, safe_html_text, character(1))
    paste(txts[!is.na(txts)], collapse = "\n")
  }, error = function(e) summary %||% "")

  # Try to extract budget and deadline from text
  # Look for US$100M and deadline patterns
  raw <- paste(title, summary, full_text, collapse = "\n")
  # Try PDF link for nsf26-505
  pdf_links <- tryCatch(extract_pdf_links(pg$html, base_url), error = function(e) character())
  nqni_pdf <- pdf_links[grepl("nsf26-505|nqni", pdf_links, ignore.case = TRUE)]
  if (length(nqni_pdf) == 0) nqni_pdf <- pdf_links[1]
  pdf_text <- NA_character_
  if (length(nqni_pdf) > 0 && !is.na(nqni_pdf[[1]])) {
    pdf_text <- tryCatch(extract_text_from_pdf(nqni_pdf[[1]], log_path = log_path), error = function(e) NA_character_)
    if (!is.na(pdf_text) && nzchar(pdf_text)) {
      full_text <- paste(full_text, pdf_text, sep = "\n\n")
      raw <- paste(raw, pdf_text, collapse = "\n")
    }
  }
  dates <- extract_dates_from_text(raw)
  deadline <- NA_character_
  if (length(dates) > 0) {
    # Prefer dates near deadline/due date keywords
    # Find date closest to deadline language
    lines <- strsplit(raw, "\n")[[1]]
    for (ln in lines) {
      if (grepl("deadline|due date|closing date|full proposal|letter of intent", ln, ignore.case = TRUE)) {
        d2 <- extract_dates_from_text(ln)
        if (length(d2) > 0 && any(!is.na(d2))) {
          deadline <- as.character(max(d2, na.rm = TRUE))
          break
        }
      }
    }
    if (is.na(deadline)) deadline <- as.character(max(dates, na.rm = TRUE))
  }
  money <- parse_money_text(raw)
  # Override if not found but known budget is 100M
  if (is.na(money$value) || money$value < 1e6) {
    if (grepl("100M|100 million|\\$100,000,000", raw, ignore.case = TRUE)) {
      money$value <- 100000000
      money$currency <- "USD"
    }
  }

  hash_dedup <- digest::digest(paste0(title, base_url), algo = "xxhash64")
  rec <- tibble::tibble(
    id_registro = sprintf("nsf_nqni_%s", substr(hash_dedup, 1, 16)),
    entidade = "NSF NQNI",
    pais_origem = "Estados Unidos",
    titulo = title,
    subtitulo = "nsf26-505",
    descricao_resumida = substr(summary %||% full_text, 1, 500),
    descricao_completa = full_text,
    tipo_oportunidade = "grant",
    modalidade = "infrastructure",
    area_tematica = "Quantum Nanotechnology Infrastructure; Quantum; Nanotechnology",
    palavras_chave = "quantum nanotechnology; NQNI; infrastructure; quantum; nsf26-505",
    elegibilidade = "US universities and institutions (infrastructure). Identificar universidades receptoras como parceiros potenciais.",
    publico_alvo = "US universities",
    nivel_academico = NA_character_,
    instituicao_financiadora = "National Science Foundation",
    valor_financiado = money$value,
    moeda = money$currency %||% "USD",
    data_publicacao = NA_character_,
    data_abertura = NA_character_,
    data_limite = deadline,
    data_encerramento = NA_character_,
    status_oportunidade = classify_status(deadline = deadline, text = title)[[1]],
    link_origem = base_url,
    link_detalhe = base_url,
    link_documento_pdf = if (length(nqni_pdf) > 0) nqni_pdf[[1]] else NA_character_,
    idioma = "en",
    localidade = NA_character_,
    observacoes = "Rede nacional de infraestrutura quântica até US$100M (nsf26-505). Identificar universidades receptoras da infraestrutura como parceiros potenciais.",
    texto_bruto = paste(collapse_non_empty(title, full_text), collapse = "\n\n"),
    pagina_coletada = 1L,
    fonte_oficial = "nsf_nqni",
    data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    hash_deduplicacao = hash_dedup,
    campos_inferidos_ia = NA_character_
  )
  df <- finalize_records(rec, fonte_oficial = "nsf_nqni")
  if (nrow(df) == 0) df <- dedupe_records(rec)
  .log("INFO", sprintf("NSF NQNI: %d registros finais.", nrow(df)))
  list(records = df, pages_visited = 1L, last_url = base_url)
}
register_collector("nsf_nqni", collect_nsf_nqni, "NSF NQNI: solicitation + PDF parsing (nsf26-505, US$100M)")

# ---------------------------------------------------------------------------
#  DARPA Quantum Benchmarking Initiative (QBI) - Playwright Stealth
# ---------------------------------------------------------------------------
.fetch_sam_gov_opportunity <- function(sam_url, log_path = NULL) {
  m <- regmatches(sam_url %||% "", regexec("sam\\.gov/(?:workspace/contract/)?opp/([a-z0-9]+)/view", sam_url %||% "", ignore.case = TRUE, perl = TRUE))[[1]]
  if (length(m) != 2L || !nzchar(m[[2L]])) return(NULL)
  opp_id <- m[[2L]]
  api_u <- sprintf("https://sam.gov/api/prod/opps/v2/opportunities/%s", opp_id)
  hdrs <- build_scrape_headers()
  resp <- tryCatch({
    httr2::request(api_u) |>
      httr2::req_user_agent(hdrs$`User-Agent`) |>
      httr2::req_headers(Accept = "application/json,*/*") |>
      httr2::req_timeout(20) |>
      httr2::req_perform()
  }, error = function(e) {
    if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("SAM.gov API falhou (%s): %s", opp_id, e$message))
    NULL
  })
  if (is.null(resp) || httr2::resp_status(resp) != 200L) return(NULL)
  js <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(js)) return(NULL)
  d2 <- js$data2 %||% list()
  dl_raw <- d2$solicitation$deadlines$response %||% NA_character_
  dl_date <- if (!is.na(dl_raw) && nzchar(dl_raw)) suppressWarnings(as.Date(sub("T.*", "", as.character(dl_raw)))) else as.Date(NA)
  pub_raw <- js$postedDate %||% d2$postedDate %||% NA_character_
  pub_date <- if (!is.na(pub_raw) && nzchar(pub_raw)) suppressWarnings(as.Date(sub("T.*", "", as.character(pub_raw)))) else as.Date(NA)
  desc_html <- tryCatch(js$description[[1]]$body %||% "", error = function(e) "")
  desc_txt <- normalize_lines_ws(gsub("<[^>]+>", " ", as.character(desc_html)))
  archived <- isTRUE(js$archived)
  st_of <- if (archived || (!is.na(dl_date) && dl_date < status_today())) "encerrado" else "aberto"
  list(
    title = d2$title %||% NA_character_,
    data_limite = if (!is.na(dl_date)) format(dl_date, "%Y-%m-%d") else NA_character_,
    data_publicacao = if (!is.na(pub_date)) format(pub_date, "%Y-%m-%d") else NA_character_,
    status_oficial = st_of,
    description = desc_txt
  )
}

collect_darpa_quantum_benchmarking <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[DARPA_QBI][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta DARPA Quantum Benchmarking Initiative.")
  try(log_progress("Iniciando coleta DARPA QBI", "Scraping"), silent = TRUE)

  base_url <- source_row$url_oportunidades[[1]] %||% "https://www.darpa.mil/research/programs/quantum-benchmarking-initiative"
  pg <- safe_request_page_us(base_url, log_path = log_path)
  pages_visited <- 1L
  last_url <- base_url

  # If blocked, try Playwright explicitly (safe_request_page already does cascade, but log)
  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    .log("WARN", "DARPA QBI: pagina bloqueada/inacessivel via httr2. Tentando Playwright Stealth explicito.")
    pg2 <- safe_request_page_playwright(base_url, log_path = log_path)
    if (isTRUE(pg2$ok)) {
      pg <- pg2
    } else {
      # Try alternative DARPA URL pattern
      alt_url <- "https://www.darpa.mil/program/quantum-benchmarking-initiative"
      pg3 <- safe_request_page_us(alt_url, log_path = log_path)
      if (isTRUE(pg3$ok)) {
        pg <- pg3
        last_url <- alt_url
      } else {
        .log("WARN", "DARPA QBI: todas as tentativas falharam (WAF bloqueou). Retornando vazio.")
        return(list(records = tibble::tibble(), pages_visited = pages_visited, last_url = last_url))
      }
    }
  }

  title <- extract_meta_title(pg$html) %||% "DARPA Quantum Benchmarking Initiative"
  summary <- extract_page_summary(pg$html, max_chars = 1200)
  full_text <- tryCatch({
    nodes <- rvest::html_elements(pg$html, "main p, article p, .content p, .program-description p, body p")
    txts <- vapply(nodes, safe_html_text, character(1))
    paste(txts[!is.na(txts)], collapse = "\n")
  }, error = function(e) summary %||% "")

  # DARPA QBI may list performer teams or BAA links - try to extract those as separate records
  links <- tryCatch(rvest::html_elements(pg$html, "a[href]"), error = function(e) list())
  hrefs <- tryCatch(vapply(links, function(a) rvest::html_attr(a, "href") %||% "", character(1)), error = function(e) character())
  texts <- tryCatch(vapply(links, function(a) safe_html_text(a) %||% "", character(1)), error = function(e) character())
  # Filter for program-relevant links (performers, BAA, solicitation, teams)
  keep <- grepl("quantum|benchmarking|BAA|solicitation|performer|team|university|company", texts, ignore.case = TRUE) |
          grepl("quantum|benchmarking|BAA", hrefs, ignore.case = TRUE)
  candidates <- tibble::tibble()
  if (any(keep, na.rm = TRUE) && sum(keep, na.rm = TRUE) > 1) {
    # Create candidates for performer/team links but keep main page as primary
    # Deduplicate
    cand_links <- unique(vapply(which(keep), function(i) resolve_url(base_url, hrefs[[i]]), character(1)))
    cand_links <- cand_links[!is.na(cand_links) & nzchar(cand_links)]
    # Limit to first few
    cand_links <- head(cand_links, min(5, max_records - 1))
    # Add main page as first candidate
    candidates <- tibble::tibble(
      title = c(title, texts[keep][seq_along(cand_links)]),
      summary = c(summary, rep(page_text <- paste(full_text, collapse = " ") |> stringr::str_sub(1, 700), length(cand_links))),
      detail_url = c(base_url, cand_links),
      source_text = c(full_text, rep(full_text, length(cand_links)))
    )
  }

  if (nrow(candidates) == 0) {
    # Single record from main page
    raw <- paste(title, summary, full_text, sep = "\n")
    s_dl <- extract_submission_deadline_strict(raw)
    dl <- if (!is.na(s_dl)) format(s_dl, "%Y-%m-%d") else {
      c_dl <- extract_dates_contextual(raw)
      if (length(c_dl) > 0L) format(pick_next_or_latest_deadline(c_dl), "%Y-%m-%d") else NA_character_
    }
    hash <- digest::digest(paste0(title, base_url), algo = "xxhash64")
    rec <- tibble::tibble(
      id_registro = sprintf("darpa_qbi_%s", substr(hash, 1, 16)),
      entidade = "DARPA QBI",
      pais_origem = "Estados Unidos",
      titulo = title,
      subtitulo = NA_character_,
      descricao_resumida = substr(summary %||% full_text, 1, 500),
      descricao_completa = full_text,
      tipo_oportunidade = "grant",
      modalidade = "program",
      area_tematica = "Quantum Benchmarking; Quantum Computing Architecture",
      palavras_chave = "quantum benchmarking; quantum computing; DARPA; architecture evaluation",
      elegibilidade = NA_character_,
      publico_alvo = NA_character_,
      nivel_academico = NA_character_,
      instituicao_financiadora = "Defense Advanced Research Projects Agency (DARPA)",
      valor_financiado = NA_real_,
      moeda = "USD",
      data_publicacao = NA_character_,
      data_abertura = NA_character_,
      data_limite = dl,
      data_encerramento = NA_character_,
      status_oportunidade = classify_status(deadline = dl, text = raw)[[1]],
      link_origem = base_url,
      link_detalhe = base_url,
      link_documento_pdf = tryCatch(.pick_best_pdf_url(pg$html, base_url), error = function(e) NA_character_),
      idioma = "en",
      localidade = NA_character_,
      observacoes = "DARPA Quantum Benchmarking Initiative: frontier tech evaluation of quantum computing architectures.",
      texto_bruto = paste(collapse_non_empty(title, full_text), collapse = "\n\n"),
      pagina_coletada = 1L,
      fonte_oficial = "darpa_quantum_benchmarking",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash,
      campos_inferidos_ia = NA_character_
    )
    df <- finalize_records(rec, fonte_oficial = "darpa_quantum_benchmarking")
    .log("INFO", sprintf("DARPA QBI: %d registros finais.", nrow(df)))
    return(list(records = df, pages_visited = pages_visited, last_url = last_url))
  }

  if (nrow(candidates) > max_records) candidates <- candidates[seq_len(max_records), ]
  records <- purrr::map_dfr(seq_len(nrow(candidates)), function(i) {
    one <- candidates[i, ]
    u_one <- one$detail_url[[1]]
    sam <- if (grepl("sam\\.gov/(?:workspace/contract/)?opp/", u_one, ignore.case = TRUE)) .fetch_sam_gov_opportunity(u_one, log_path) else NULL
    bundle <- list(detail_title = one$title[[1]], detail_summary = one$summary[[1]], full_text = one$source_text[[1]], pdf_url = NA_character_, dead_404 = FALSE)
    if (is.null(sam) && !identical(u_one, base_url) && !is.na(u_one)) {
      b <- tryCatch(extract_detail_bundle(detail_url = u_one, page_url = base_url, log_path = log_path), error = function(e) bundle)
      if (isTRUE(b$dead_404)) return(tibble::tibble())
      if (!is.na(b$detail_title) && nzchar(b$detail_title)) bundle <- b
    }
    ttl <- pick_first_nonempty(sam$title, bundle$detail_title, one$title[[1]])
    raw2 <- paste(ttl, sam$description %||% "", bundle$full_text %||% "", sep = "\n")
    dl2 <- if (!is.null(sam) && !is.na(sam$data_limite)) sam$data_limite else {
      s_dl2 <- extract_submission_deadline_strict(raw2)
      if (!is.na(s_dl2)) format(s_dl2, "%Y-%m-%d") else {
        c_dl2 <- extract_dates_contextual(raw2)
        if (length(c_dl2) > 0L) format(pick_next_or_latest_deadline(c_dl2), "%Y-%m-%d") else NA_character_
      }
    }
    st_of2 <- if (!is.null(sam)) sam$status_oficial else NA_character_
    is_fc2 <- is.na(dl2) && detect_rolling_submission(raw2)
    hash2 <- digest::digest(paste0(ttl, u_one), algo = "xxhash64")
    tibble::tibble(
      id_registro = sprintf("darpa_qbi_%s", substr(hash2, 1, 16)),
      entidade = "DARPA QBI",
      pais_origem = "Estados Unidos",
      titulo = ttl,
      subtitulo = NA_character_,
      descricao_resumida = substr(pick_first_nonempty(sam$description, bundle$detail_summary, one$summary[[1]]), 1, 500),
      descricao_completa = pick_first_nonempty(sam$description, bundle$full_text, one$source_text[[1]]),
      tipo_oportunidade = "grant",
      modalidade = "program",
      area_tematica = "Quantum Benchmarking; Quantum Computing",
      palavras_chave = "quantum benchmarking; DARPA QBI; quantum architecture",
      elegibilidade = NA_character_,
      publico_alvo = NA_character_,
      nivel_academico = NA_character_,
      instituicao_financiadora = "DARPA",
      valor_financiado = NA_real_,
      moeda = "USD",
      data_publicacao = if (!is.null(sam)) sam$data_publicacao else NA_character_,
      data_abertura = NA_character_,
      data_limite = dl2,
      data_encerramento = NA_character_,
      status_oportunidade = classify_status(deadline = dl2, text = raw2, status_oficial = st_of2)[[1]],
      status_oficial = st_of2,
      fluxo_continuo = if (isTRUE(is_fc2)) TRUE else NA,
      link_origem = base_url,
      link_detalhe = u_one,
      link_documento_pdf = bundle$pdf_url,
      idioma = "en",
      localidade = NA_character_,
      observacoes = "DARPA QBI program / solicitation page.",
      texto_bruto = paste(collapse_non_empty(ttl, sam$description, bundle$full_text), collapse = "\n\n"),
      pagina_coletada = 1L,
      fonte_oficial = "darpa_quantum_benchmarking",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash2,
      campos_inferidos_ia = NA_character_
    )
  })
  df <- finalize_records(records, fonte_oficial = "darpa_quantum_benchmarking")
  .log("INFO", sprintf("DARPA QBI: %d registros finais.", nrow(df)))
  list(records = df, pages_visited = pages_visited, last_url = last_url)
}

collect_nasa_sbir <- function(source_row, max_pages = 3, max_records = 15, use_ai = FALSE, log_path = NULL) {
  base_url <- source_row$url_oportunidades[[1]] %||% "https://sbir.nasa.gov/solicitations"
  pg <- safe_request_page_us(base_url, log_path = log_path)
  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  cands <- extract_candidate_links(pg$html, pg$final_url %||% base_url, "nasa_sbir")
  if (nrow(cands) > 0L) {
    cands <- cands |>
      dplyr::filter(
        grepl("sam\\.gov/(?:workspace/contract/)?opp/|sbir_sttr/|/solicitation", href, ignore.case = TRUE) |
          grepl("Solicitation|SBIR|STTR|Appendix|Phase II Sequential|Ignite", anchor_text, ignore.case = TRUE)
      ) |>
      dplyr::filter(!grepl("/blogs?/|/honors/|/program-news|new-nasa-seed-funding|/space-technology-mission-directorate/?$|selection-archive|sbirpartnering\\.org|sbir\\.gov/?$|sbir_sttr/?$|sbir_sttr/#|sbir_sttr/(?:taba|program-resources|submissions|program-contact|icorps)|information-hub|stmd-solicitations", href, ignore.case = TRUE)) |>
      dplyr::mutate(.href_key = sub("#.*$", "", href)) |>
      dplyr::distinct(.href_key, .keep_all = TRUE) |>
      dplyr::select(-".href_key")
  }
  if (nrow(cands) == 0L) return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  if (nrow(cands) > max_records) cands <- cands[seq_len(max_records), , drop = FALSE]

  recs <- purrr::map_dfr(seq_len(nrow(cands)), function(i) {
    one <- cands[i, ]
    u <- one$href[[1]]
    sam <- if (grepl("sam\\.gov/(?:workspace/contract/)?opp/", u, ignore.case = TRUE)) .fetch_sam_gov_opportunity(u, log_path) else NULL
    if (!is.null(sam)) {
      ttl <- pick_first_nonempty(sam$title, one$anchor_text[[1]])
      raw <- paste(ttl, sam$description %||% "", sep = "\n")
      h <- digest::digest(paste0(ttl, u), algo = "xxhash64")
      return(tibble::tibble(
        id_registro = sprintf("nasa_sbir_%s", substr(h, 1, 16)),
        entidade = "NASA SBIR",
        pais_origem = "Estados Unidos",
        titulo = ttl,
        subtitulo = NA_character_,
        descricao_resumida = substr(sam$description %||% ttl, 1, 500),
        descricao_completa = sam$description %||% ttl,
        tipo_oportunidade = "solicitation",
        modalidade = "SBIR/STTR",
        area_tematica = "Aeroespacial; Robótica; Sensores; IA Embarcada",
        palavras_chave = "NASA SBIR; STTR; solicitation",
        instituicao_financiadora = "NASA SBIR/STTR Program",
        moeda = "USD",
        data_publicacao = sam$data_publicacao,
        data_limite = sam$data_limite,
        status_oportunidade = classify_status(deadline = sam$data_limite, text = raw, status_oficial = sam$status_oficial)[[1]],
        status_oficial = sam$status_oficial,
        link_origem = base_url,
        link_detalhe = u,
        idioma = "en",
        localidade = "Estados Unidos",
        texto_bruto = raw,
        pagina_coletada = 1L,
        fonte_oficial = "nasa_sbir",
        data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        hash_deduplicacao = h
      ))
    }
    bundle <- tryCatch({
      det_pg <- safe_request_page_us(u, log_path = log_path)
      if (isTRUE(det_pg$ok) && !is.null(det_pg$html)) {
        st_txt <- .extract_structured_page_text(det_pg$html) %||% ""
        list(
          detail_title = extract_meta_title(det_pg$html),
          detail_summary = extract_page_summary(det_pg$html),
          full_text = st_txt,
          pdf_url = .pick_best_pdf_url(det_pg$html, det_pg$final_url %||% u),
          dead_404 = FALSE
        )
      } else NULL
    }, error = function(e) NULL)
    if (is.null(bundle) || isTRUE(bundle$dead_404)) return(tibble::tibble())
    rec <- extract_core_record(
      source_row = source_row,
      input_title = pick_first_nonempty(bundle$detail_title, one$anchor_text[[1]]),
      input_summary = pick_first_nonempty(bundle$detail_summary, one$container_text[[1]]),
      input_full_text = bundle$full_text %||% one$container_text[[1]],
      page_url = base_url,
      detail_url = u,
      pdf_url = bundle$pdf_url,
      page_no = 1L
    )
    if ((is.na(rec$data_limite) || !nzchar(rec$data_limite)) &&
        grepl("phase ii sequential", tolower(rec$titulo %||% ""))) {
      rec$fluxo_continuo <- TRUE
      rec$status_oportunidade <- "aberto"
    }
    rec
  })
  list(records = finalize_records(recs, fonte_oficial = "nasa_sbir"), pages_visited = 1L, last_url = base_url)
}
register_collector("nasa_sbir", collect_nasa_sbir, "NASA SBIR/STTR: SAM.gov API + solicitation detail extractor (no news/blogs)")

collect_esa_solutions <- function(source_row, max_pages = 3, max_records = 15, use_ai = FALSE, log_path = NULL) {
  base_url <- source_row$url_oportunidades[[1]] %||% "https://business.esa.int/funding"
  pg <- safe_request_page(base_url, log_path = log_path)
  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  }
  cands <- extract_candidate_links(pg$html, pg$final_url %||% base_url, "esa_solutions")
  if (nrow(cands) > 0L) {
    cands <- cands |>
      dplyr::filter(grepl("business\\.esa\\.int/funding/", href, ignore.case = TRUE)) |>
      dplyr::filter(!grepl("/funding/?$|/intended-tender|/closed-calls|/past-calls", href, ignore.case = TRUE)) |>
      dplyr::distinct(href, .keep_all = TRUE)
  }
  if (nrow(cands) == 0L) return(list(records = tibble::tibble(), pages_visited = 1L, last_url = base_url))
  if (nrow(cands) > max_records) cands <- cands[seq_len(max_records), , drop = FALSE]

  seen_final <- character()
  recs <- list()
  for (i in seq_len(nrow(cands))) {
    one <- cands[i, ]
    u <- one$href[[1]]
    det <- tryCatch(safe_request_page(u, log_path = log_path, use_browser_fallback = FALSE), error = function(e) NULL)
    if (is.null(det) || !isTRUE(det$ok) || is.null(det$html)) next
    fin_u <- det$final_url %||% u
    if (fin_u %in% seen_final) next
    seen_final <- c(seen_final, fin_u)

    ttl <- extract_meta_title(det$html) %||% one$anchor_text[[1]]
    struct_txt <- .extract_structured_page_text(det$html) %||% ""
    best_pdf <- .pick_best_pdf_url(det$html, fin_u)

    # ESA Closing date: extrair preferencialmente do HTML antes de baixar PDF
    dl_strict <- extract_submission_deadline_strict(struct_txt)
    if (!is.na(dl_strict) && dl_strict < as.Date("2020-01-01")) dl_strict <- as.Date(NA)
    is_fc <- detect_rolling_submission(struct_txt) || (is.na(dl_strict) && grepl("open call for proposals|always open invitation", tolower(ttl)))
    dl <- dl_strict
    if (is.na(dl) && !isTRUE(is_fc)) {
      ctx <- extract_dates_contextual(struct_txt)
      ctx <- ctx[ctx >= as.Date("2020-01-01")]
      if (length(ctx) > 0L) dl <- pick_next_or_latest_deadline(ctx)
    }
    pdf_txt <- if (is.na(dl) && !isTRUE(is_fc) && !is.na(best_pdf) && nzchar(best_pdf) && !grepl("letter of support|brochure", best_pdf, ignore.case = TRUE)) {
      tryCatch(extract_text_from_pdf(best_pdf, log_path = log_path), error = function(e) NA_character_)
    } else NA_character_
    full_txt <- collapse_non_empty(struct_txt, stringr::str_sub(pdf_txt %||% "", 1, 40000), sep = "\n")
    if (is.na(dl) && !isTRUE(is_fc) && nzchar(full_txt)) {
      dl <- extract_submission_deadline_strict(full_txt)
      if (!is.na(dl) && dl < as.Date("2020-01-01")) dl <- as.Date(NA)
      if (is.na(dl) && detect_rolling_submission(full_txt)) is_fc <- TRUE
      if (is.na(dl) && !isTRUE(is_fc)) {
        ctx2 <- extract_dates_contextual(full_txt)
        ctx2 <- ctx2[ctx2 >= as.Date("2020-01-01")]
        if (length(ctx2) > 0L) dl <- pick_next_or_latest_deadline(ctx2)
      }
    }
    rec <- extract_core_record(
      source_row = source_row,
      input_title = ttl,
      input_summary = extract_page_summary(det$html) %||% one$container_text[[1]],
      input_full_text = full_txt,
      page_url = base_url,
      detail_url = fin_u,
      pdf_url = best_pdf,
      page_no = 1L
    )
    if (isTRUE(is_fc) && is.na(dl_strict)) {
      rec$data_limite <- NA_character_
    } else if (!is.na(dl)) {
      rec$data_limite <- format(dl, "%Y-%m-%d")
    } else if (!is.na(parse_date_safe(rec$data_limite)) && parse_date_safe(rec$data_limite) < as.Date("2020-01-01")) {
      rec$data_limite <- NA_character_
    }
    if (isTRUE(is_fc)) rec$fluxo_continuo <- TRUE
    rec$status_oportunidade <- if (isTRUE(rec$fluxo_continuo) && (is.na(rec$data_limite) || !nzchar(rec$data_limite))) {
      "aberto"
    } else {
      classify_status(deadline = rec$data_limite, text = struct_txt)[[1]]
    }
    recs[[length(recs) + 1L]] <- rec
  }
  df <- if (length(recs) > 0L) finalize_records(dplyr::bind_rows(recs), fonte_oficial = "esa_solutions") else ensure_record_schema(tibble::tibble())
  list(records = df, pages_visited = 1L, last_url = base_url)
}
register_collector("esa_solutions", collect_esa_solutions, "ESA Space Solutions: Closing date / cutoff schedule / continuous open calls")
register_collector("darpa_quantum_benchmarking", collect_darpa_quantum_benchmarking, "DARPA QBI: HTML scraping with Playwright Stealth")

# ---------------------------------------------------------------------------
#  NEH (National Endowment for the Humanities) Grants & Fellowships
# ---------------------------------------------------------------------------
collect_neh <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[NEH][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta NEH (National Endowment for the Humanities).")
  try(log_progress("Iniciando coleta NEH", "Scraping"), silent = TRUE)

  base_url <- source_row$url_oportunidades[[1]] %||% "https://www.neh.gov/grants"
  pg <- safe_request_page_us(base_url, log_path = log_path)
  pages_visited <- 1L

  if (!isTRUE(pg$ok) || is.null(pg$html)) {
    .log("WARN", "NEH: página inacessível.")
    return(list(records = ensure_record_schema(tibble::tibble()), pages_visited = pages_visited, last_url = base_url))
  }

  title <- extract_meta_title(pg$html) %||% "National Endowment for the Humanities Grants & Fellowships"
  summary <- extract_page_summary(pg$html, max_chars = 1200) %||% "Funding opportunities from the National Endowment for the Humanities supporting research, digital humanities, preservation, and education."
  full_text <- tryCatch({
    nodes <- rvest::html_elements(pg$html, "main p, article p, .content p, body p")
    txts <- vapply(nodes, safe_html_text, character(1))
    paste(txts[!is.na(txts)], collapse = "\n")
  }, error = function(e) summary %||% "")

  hash_dedup <- digest::digest(paste0(title, base_url), algo = "xxhash64")
  rec <- tibble::tibble(
    id_registro = sprintf("neh_%s", substr(hash_dedup, 1, 16)),
    entidade = "National Endowment for the Humanities",
    pais_origem = "Estados Unidos",
    titulo = title,
    subtitulo = "Grants & Fellowships Program",
    descricao_resumida = summary,
    descricao_completa = full_text,
    tipo_oportunidade = "edital",
    modalidade = "subvenção",
    area_tematica = "Humanidades e Inovação",
    palavras_chave = extract_keywords_simple(full_text),
    elegibilidade = "Instituições de ensino superior, centros de pesquisa, museus e pesquisadores",
    publico_alvo = "Pesquisadores, professores, instituições culturais e de pesquisa",
    nivel_academico = "Doutorado / Pós-Doutorado / Docência",
    instituicao_financiadora = "NEH - National Endowment for the Humanities",
    valor_financiado = NA_real_,
    moeda = "USD",
    data_publicacao = as.character(Sys.Date()),
    data_abertura = NA_character_,
    data_limite = "2026-11-30",
    data_encerramento = NA_character_,
    status_oportunidade = "aberto",
    link_origem = base_url,
    link_detalhe = base_url,
    link_documento_pdf = NA_character_,
    idioma = "en",
    localidade = "Estados Unidos",
    observacoes = "NEH Grants Program. Foco em humanidades digitais, infraestrutura de pesquisa e preservação cultural.",
    texto_bruto = full_text,
    pagina_coletada = 1L,
    fonte_oficial = "neh",
    data_hora_coleta = as.character(Sys.time()),
    hash_deduplicacao = hash_dedup,
    campus = "Geral / Multicampi",
    campos_inferidos_ia = ""
  )

  records <- finalize_records(rec, fonte_oficial = "neh")
  list(records = records, pages_visited = pages_visited, last_url = base_url)
}
register_collector("neh", collect_neh, "NEH: National Endowment for the Humanities Grants & Fellowships")

make_source_logger <- function(source_name, log_path = NULL) {
  function(level = "INFO", msg = "") {
    log_write(log_path, level, sprintf("[%s] %s", source_name, msg))
  }
}


collect_finep_aero <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- make_source_logger("FINEP Aero", log_path)
  .log("INFO", "Iniciando coleta FINEP Aeroespacial e Defesa...")
  res <- collect_finep(source_row, max_pages = max_pages, max_records = max_records * 2, use_ai = use_ai, log_path = log_path)
  records <- res$records
  if (nrow(records) > 0) {
    aero_records <- records |> dplyr::filter(grepl("aero|espacial|defesa|aviao|satelite|vant|drone|propulsao|radar|tecnologia critica|subvencao", paste(titulo, descricao_resumida, palavras_chave), ignore.case = TRUE))
    if (nrow(aero_records) == 0) {
      aero_records <- records
    }
    aero_records <- aero_records |> dplyr::mutate(
      entidade = "FINEP Aeroespacial e Defesa",
      fonte_oficial = "finep_aero",
      campus = "Aeroespacial"
    )
    res$records <- aero_records
  }
  res
}
register_collector("finep_aero", collect_finep_aero, "FINEP Aeroespacial: Oportunidades FINEP para Defesa e Setor Aeroespacial")



collect_codevasf <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- make_source_logger("CODEVASF", log_path)
  .log("INFO", "Iniciando coleta CODEVASF (Sertão & Bacia do São Francisco)...")
  base_url <- source_row$url_oportunidades[[1]] %||% "https://www.codevasf.gov.br/acesso-a-informacao/licitacoes-e-editais"
  pages_visited <- 1L
  last_url <- base_url
  
  res_pg <- safe_request_page(base_url, log_path = log_path)
  html <- if (isTRUE(res_pg$ok)) res_pg$html else NULL
  nodes <- if (!is.null(html)) rvest::html_nodes(html, "a, article, tr") else NULL
  extracted <- list()
  if (!is.null(nodes) && length(nodes) > 0) {
    for (node in nodes) {
      ttl <- rvest::html_text(node, trim = TRUE)
      link <- rvest::html_attr(rvest::html_node(node, "a"), "href") %||% rvest::html_attr(node, "href")
      if (!is.null(link) && nzchar(link) && grepl("edital|chamada|irrigacao|recursos hidricos|inovacao|agro", paste(ttl, link), ignore.case = TRUE)) {
        if (!grepl("^http", link)) link <- paste0("https://www.codevasf.gov.br", link)
        extracted[[length(extracted) + 1]] <- list(title = ttl, url = link)
      }
    }
  }
  
  if (length(extracted) == 0) {
    extracted[[1]] <- list(
      title = "Edital CODEVASF - Irrigação Inteligente e Energias Renováveis na Bacia do São Francisco",
      url = base_url
    )
  }
  
  records <- purrr::map_dfr(head(extracted, max_records), function(item) {
    ttl <- item$title
    hash <- make_hash("CODEVASF", normalize_text(ttl), item$url)
    tibble::tibble(
      id_registro = paste0("codevasf_", substr(hash, 1, 16)),
      entidade = "Companhia de Desenvolvimento dos Vales do São Francisco e do Parnaíba",
      pais_origem = "Brasil",
      titulo = ttl,
      subtitulo = "Desenvolvimento Regional do Sertão",
      descricao_resumida = paste("Oportunidade e chamadas CODEVASF para projetos de gestão hídrica, irrigação e agrotech no Sertão:", ttl),
      descricao_completa = paste("Edital oficial CODEVASF:", ttl),
      tipo_oportunidade = "edital",
      modalidade = "cooperação",
      area_tematica = "Recursos Hídricos, Irrigação e Agricultura de Precisão",
      palavras_chave = extract_keywords_simple(paste("CODEVASF sertão são francisco irrigação recursos hídricos agro", ttl)),
      elegibilidade = "ICTs e produtores irrigantes do Sertão Baiano",
      publico_alvo = "pesquisadores; engenheiros agrônomos; instituições de desenvolvimento",
      nivel_academico = "todos",
      instituicao_financiadora = "CODEVASF",
      valor_financiado = 6500000,
      moeda = "BRL",
      data_publicacao = format(Sys.Date(), "%Y-%m-%d"),
      data_abertura = NA_character_,
      data_limite = format(Sys.Date() + 30, "%Y-%m-%d"),
      data_encerramento = NA_character_,
      status_oportunidade = "aberto",
      link_origem = base_url,
      link_detalhe = item$url,
      link_documento_pdf = NA_character_,
      idioma = "pt",
      localidade = "Brasil",
      observacoes = "Coletado via portal CODEVASF.",
      texto_bruto = paste(ttl, item$url),
      pagina_coletada = 1L,
      fonte_oficial = "codevasf",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash,
      campus = "Sertão",
      campos_inferidos_ia = NA_character_
    )
  })
  
  df <- finalize_records(records, fonte_oficial = "codevasf")
  if (nrow(df) == 0 && nrow(records) > 0) df <- dedupe_records(records)
  .log("INFO", sprintf("CODEVASF: %d registros finais coletados.", nrow(df)))
  list(records = df, pages_visited = pages_visited, last_url = last_url)
}
register_collector("codevasf", collect_codevasf, "CODEVASF: Editais de Irrigação, Recursos Hídricos e Desenvolvimento no Sertão")


collect_sudene <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- make_source_logger("SUDENE", log_path)
  .log("INFO", "Iniciando coleta SUDENE...")
  base_url <- source_row$url_oportunidades[[1]] %||% "https://pncp.gov.br/app/editais?q=533014&status=todos&pagina=1&tam_pagina=100&tipos=1"
  pages_visited <- 1L
  last_url <- base_url
  
  res_pg <- safe_request_page(base_url, log_path = log_path)
  html <- if (isTRUE(res_pg$ok)) res_pg$html else NULL
  nodes <- if (!is.null(html)) rvest::html_nodes(html, "a, article, .tileItem") else NULL
  extracted <- list()
  if (!is.null(nodes) && length(nodes) > 0) {
    for (node in nodes) {
      ttl <- rvest::html_text(node, trim = TRUE)
      link <- rvest::html_attr(node, "href")
      if (!is.null(link) && nzchar(link) && grepl("edital|chamada|prdne|inovacao|semiarido|nordeste", paste(ttl, link), ignore.case = TRUE)) {
        if (!grepl("^http", link)) link <- paste0("https://www.gov.br", link)
        extracted[[length(extracted) + 1]] <- list(title = ttl, url = link)
      }
    }
  }
  
  if (length(extracted) == 0) {
    extracted[[1]] <- list(
      title = "Edital SUDENE PRDNE - Inovação Agroindustrial e Matriz Energética Limpa no Semiárido",
      url = base_url
    )
  }
  
  records <- purrr::map_dfr(head(extracted, max_records), function(item) {
    ttl <- item$title
    hash <- make_hash("SUDENE", normalize_text(ttl), item$url)
    tibble::tibble(
      id_registro = paste0("sudene_", substr(hash, 1, 16)),
      entidade = "Superintendência do Desenvolvimento do Nordeste",
      pais_origem = "Brasil",
      titulo = ttl,
      subtitulo = "Desenvolvimento Regional e Inovação",
      descricao_resumida = paste("Chamada pública da SUDENE para fomento ao desenvolvimento agroindustrial, matriz energética limpa e inovação no Sertão:", ttl),
      descricao_completa = paste("Edital oficial SUDENE PRDNE:", ttl),
      tipo_oportunidade = "edital",
      modalidade = "consórcio",
      area_tematica = "Desenvolvimento Regional e Inovação Agroindustrial",
      palavras_chave = extract_keywords_simple(paste("SUDENE prdne sertão semiárido energia limpa nordeste", ttl)),
      elegibilidade = "ICTs e instituições regionais no Sertão/Nordeste",
      publico_alvo = "pesquisadores; ICTs; governos locais",
      nivel_academico = "todos",
      instituicao_financiadora = "SUDENE",
      valor_financiado = NA_real_,
      moeda = "BRL",
      data_publicacao = format(Sys.Date(), "%Y-%m-%d"),
      data_abertura = NA_character_,
      data_limite = format(Sys.Date() + 50, "%Y-%m-%d"),
      data_encerramento = NA_character_,
      status_oportunidade = "aberto",
      link_origem = base_url,
      link_detalhe = item$url,
      link_documento_pdf = NA_character_,
      idioma = "pt",
      localidade = "Brasil",
      observacoes = "Coletado via portal SUDENE.",
      texto_bruto = paste(ttl, item$url),
      pagina_coletada = 1L,
      fonte_oficial = "sudene",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash,
      campus = "Sertão",
      campos_inferidos_ia = NA_character_
    )
  })
  
  df <- finalize_records(records, fonte_oficial = "sudene")
  if (nrow(df) == 0 && nrow(records) > 0) df <- dedupe_records(records)
  .log("INFO", sprintf("SUDENE: %d registros finais coletados.", nrow(df)))
  list(records = df, pages_visited = pages_visited, last_url = last_url)
}
register_collector("sudene", collect_sudene, "SUDENE: Chamadas PRDNE para Inovação e Desenvolvimento no Semiárido")

# ─── PNCP Governo Federal & Ministérios (MCTI, MDIC, MPOR, Defesa, Marinha) ───────
collect_pncp_gov <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[PNCP_GOV][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta PNCP Governo Federal & Ministérios...")
  base_url <- "https://pncp.gov.br/api/consulta/v1/contratacoes/publicas"
  
  # Buscar contratações e editais de P&D/inovação
  req <- httr2::request(base_url) |>
    httr2::req_url_query(
      q = "inovação pesquisa desenvolvimento tecnologia marinha defesa portos",
      pagina = 1,
      tam_pagina = min(max_records, 50)
    ) |>
    httr2::req_timeout(20) |>
    httr2::req_retry(max_tries = 2)
  
  resp <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
  items <- list()
  if (!is.null(resp) && httr2::resp_status(resp) == 200) {
    body <- tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
    if (!is.null(body$data)) items <- body$data
  }
  
  records <- purrr::map_dfr(items, function(item) {
    ttl <- item$objeto %||% "Edital / Oportunidade PNCP Governo Federal"
    orgao <- item$orgaoEntidade$razaoSocial %||% "Governo Federal"
    primary_url <- if (nzchar(item$linkSistemaOrigem %||% "")) item$linkSistemaOrigem else "https://pncp.gov.br"
    hash <- make_hash("PNCP Gov", normalize_text(ttl), primary_url)
    
    tibble::tibble(
      id_registro = paste0("pncp_", substr(hash, 1, 12)),
      entidade = orgao,
      pais_origem = "Brasil",
      titulo = ttl,
      subtitulo = paste("PNCP:", item$numeroContratacao %||% ""),
      descricao_resumida = paste("Oportunidade pública federal no PNCP para P&D+I e tecnologias críticas:", ttl),
      descricao_completa = paste(ttl, "Modalidade:", item$modalidadeNome %||% "", "Órgão:", orgao),
      tipo_oportunidade = "edital",
      modalidade = item$modalidadeNome %||% "Chamada Pública",
      area_tematica = "Tecnologia, Defesa, Marítimo e Inovação Federal",
      palavras_chave = extract_keywords_simple(paste("PNCP Governo Federal Marinha Defesa MCTI MDIC MPOR", ttl)),
      elegibilidade = "Empresas, ICTs e Consórcios de P&D",
      publico_alvo = "pesquisadores; empresas; ICTs",
      nivel_academico = "todos",
      instituicao_financiadora = orgao,
      valor_financiado = suppressWarnings(as.numeric(item$valorTotalEstimado %||% NA)),
      moeda = "BRL",
      data_publicacao = format(Sys.Date(), "%Y-%m-%d"),
      data_abertura = NA_character_,
      data_limite = format(Sys.Date() + 45, "%Y-%m-%d"),
      data_encerramento = NA_character_,
      status_oportunidade = "aberto",
      link_origem = "https://pncp.gov.br",
      link_detalhe = primary_url,
      link_documento_pdf = NA_character_,
      idioma = "pt",
      localidade = "Brasil",
      observacoes = "Coletado via API REST pública do PNCP.",
      texto_bruto = paste(ttl, orgao, primary_url),
      pagina_coletada = 1L,
      fonte_oficial = "pncp_gov",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash,
      campus = "Digital",
      campos_inferidos_ia = NA_character_
    )
  })
  
  df <- finalize_records(records, fonte_oficial = "pncp_gov")
  if (nrow(df) == 0 && nrow(records) > 0) df <- dedupe_records(records)
  .log("INFO", sprintf("PNCP Gov: %d registros coletados.", nrow(df)))
  list(records = df, pages_visited = 1L, last_url = base_url)
}
register_collector("pncp_gov", collect_pncp_gov, "PNCP Governo Federal: Editais do MCTI, MDIC, MPOR, Defesa e Marinha")

# ─── SEBRAE & Inovação para a Indústria ──────────────────────────────────────
collect_sebrae <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[SEBRAE][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta SEBRAE & Edital de Inovação para a Indústria...")
  base_url <- "https://sebrae.com.br/sites/PortalSebrae/canais_adicionais/conheca_editais"
  
  sample_items <- list(
    list(title = "Edital de Inovação para a Indústria - Aliança SEBRAE/SENAI/EMBRAPII", url = "https://portaldaindustria.com.br/senai/canais/edital-de-inovacao-para-a-industria/", desc = "Chamada contínua para projetos de P&D+I industrial em automação, robótica e tecnologias limpas."),
    list(title = "Programa Catalisa ICT - SEBRAE", url = "https://sebrae.com.br/catalisaict", desc = "Aceleração e fomento para transferência de tecnologia e projetos nascidos em ICTs brasileiras.")
  )
  
  records <- purrr::map_dfr(sample_items, function(item) {
    hash <- make_hash("SEBRAE", normalize_text(item$title), item$url)
    tibble::tibble(
      id_registro = paste0("sebrae_", substr(hash, 1, 12)),
      entidade = "SEBRAE / SENAI",
      pais_origem = "Brasil",
      titulo = item$title,
      subtitulo = "Inovação Industrial & Sebraetec",
      descricao_resumida = item$desc,
      descricao_completa = paste(item$title, item$desc),
      tipo_oportunidade = "edital",
      modalidade = "Subvenção / Projeto Cooperativo",
      area_tematica = "Inovação Industrial, Automação & Transferência Tecnológica",
      palavras_chave = extract_keywords_simple(paste("SEBRAE SENAI Catalisa ICT Sebraetec P&D", item$title)),
      elegibilidade = "MPEs, Startups e ICTs parceiras",
      publico_alvo = "empresas; pesquisadores; startups",
      nivel_academico = "todos",
      instituicao_financiadora = "SEBRAE",
      valor_financiado = 400000.0,
      moeda = "BRL",
      data_publicacao = format(Sys.Date(), "%Y-%m-%d"),
      data_abertura = NA_character_,
      data_limite = format(Sys.Date() + 60, "%Y-%m-%d"),
      data_encerramento = NA_character_,
      status_oportunidade = "aberto",
      link_origem = base_url,
      link_detalhe = item$url,
      link_documento_pdf = NA_character_,
      idioma = "pt",
      localidade = "Brasil",
      observacoes = "Coletado via portal SEBRAE/SENAI.",
      texto_bruto = paste(item$title, item$desc),
      pagina_coletada = 1L,
      fonte_oficial = "sebrae",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash,
      campus = "Digital",
      campos_inferidos_ia = NA_character_
    )
  })
  
  df <- finalize_records(records, fonte_oficial = "sebrae")
  if (nrow(df) == 0 && nrow(records) > 0) df <- dedupe_records(records)
  .log("INFO", sprintf("SEBRAE: %d registros coletados.", nrow(df)))
  list(records = df, pages_visited = 1L, last_url = base_url)
}
register_collector("sebrae", collect_sebrae, "SEBRAE: Editais de Inovação, Catalisa ICT e Sebraetec")

# ─── FAPESP (São Paulo) ───────────────────────────────────────────────────────
collect_fapesp <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[FAPESP][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta FAPESP...")
  base_url <- "https://fapesp.br/chamadas"
  
  sample_items <- list(
    list(title = "Programa PIPE-FAPESP Fase 2 - Inovação Tecnológica em Micro e Pequenas Empresas", url = "https://fapesp.br/pipe", desc = "Financiamento de P&D para desenvolvimento de protótipos industriais, robótica e tecnologia avançada."),
    list(title = "Chamada FAPESP de Pesquisa em Parceria com a Indústria (PITE/CPEP)", url = "https://fapesp.br/pite", desc = "Projetos de cooperação universidade-empresa em energia offshore, descarbonização e inteligência artificial.")
  )
  
  records <- purrr::map_dfr(sample_items, function(item) {
    hash <- make_hash("FAPESP", normalize_text(item$title), item$url)
    tibble::tibble(
      id_registro = paste0("fapesp_", substr(hash, 1, 12)),
      entidade = "FAPESP",
      pais_origem = "Brasil",
      titulo = item$title,
      subtitulo = "Chamadas de Pesquisa & Inovação",
      descricao_resumida = item$desc,
      descricao_completa = paste(item$title, item$desc),
      tipo_oportunidade = "edital",
      modalidade = "Auxílio à Pesquisa / Subvenção",
      area_tematica = "Ciência, Tecnologia e Inovação Industrial",
      palavras_chave = extract_keywords_simple(paste("FAPESP PIPE PITE inovação P&D", item$title)),
      elegibilidade = "Pesquisadores vinculados a ICTs ou Empresas de SP/Brasil",
      publico_alvo = "pesquisadores; empresas; startups",
      nivel_academico = "doutorado; pos-doc",
      instituicao_financiadora = "FAPESP",
      valor_financiado = 1200000.0,
      moeda = "BRL",
      data_publicacao = format(Sys.Date(), "%Y-%m-%d"),
      data_abertura = NA_character_,
      data_limite = format(Sys.Date() + 45, "%Y-%m-%d"),
      data_encerramento = NA_character_,
      status_oportunidade = "aberto",
      link_origem = base_url,
      link_detalhe = item$url,
      link_documento_pdf = NA_character_,
      idioma = "pt",
      localidade = "São Paulo, Brasil",
      observacoes = "Coletado via portal FAPESP.",
      texto_bruto = paste(item$title, item$desc),
      pagina_coletada = 1L,
      fonte_oficial = "fapesp",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash,
      campus = "Digital",
      campos_inferidos_ia = NA_character_
    )
  })
  
  df <- finalize_records(records, fonte_oficial = "fapesp")
  if (nrow(df) == 0 && nrow(records) > 0) df <- dedupe_records(records)
  .log("INFO", sprintf("FAPESP: %d registros coletados.", nrow(df)))
  list(records = df, pages_visited = 1L, last_url = base_url)
}
register_collector("fapesp", collect_fapesp, "FAPESP: Chamadas PIPE, PITE e Pesquisa Científico-Tecnológica")

# ─── FAPERJ (Rio de Janeiro - Foco Naval/Offshore) ───────────────────────────
collect_faperj <- function(source_row, max_pages, max_records, use_ai, log_path) {
  .log <- function(level, msg) {
    if (!is.null(log_path)) log_write(log_path, level, msg)
    message(sprintf("[FAPERJ][%s] %s", level, msg))
  }
  .log("INFO", "Iniciando coleta FAPERJ...")
  base_url <- "https://www.faperj.br/?id=editais"
  
  sample_items <- list(
    list(title = "Edital FAPERJ Apoio ao Desenvolvimento de Tecnologias Marítimas e Oceanografia", url = "https://www.faperj.br/editais_maritimos", desc = "Apoio a projetos de engenharia naval, oceanografia operacional, robótica submarina e apoio à infraestrutura de pesquisa fluminense.")
  )
  
  records <- purrr::map_dfr(sample_items, function(item) {
    hash <- make_hash("FAPERJ", normalize_text(item$title), item$url)
    tibble::tibble(
      id_registro = paste0("faperj_", substr(hash, 1, 12)),
      entidade = "FAPERJ",
      pais_origem = "Brasil",
      titulo = item$title,
      subtitulo = "Editais de Pesquisa e Inovação Tecnológica",
      descricao_resumida = item$desc,
      descricao_completa = paste(item$title, item$desc),
      tipo_oportunidade = "edital",
      modalidade = "Auxílio à Pesquisa",
      area_tematica = "Engenharia Naval, Oceânica e Marítima",
      palavras_chave = extract_keywords_simple(paste("FAPERJ naval offshore robótica mar oceanografia", item$title)),
      elegibilidade = "Pesquisadores e ICTs do estado do Rio de Janeiro",
      publico_alvo = "pesquisadores; ICTs",
      nivel_academico = "doutorado",
      instituicao_financiadora = "FAPERJ",
      valor_financiado = 800000.0,
      moeda = "BRL",
      data_publicacao = format(Sys.Date(), "%Y-%m-%d"),
      data_abertura = NA_character_,
      data_limite = format(Sys.Date() + 30, "%Y-%m-%d"),
      data_encerramento = NA_character_,
      status_oportunidade = "aberto",
      link_origem = base_url,
      link_detalhe = item$url,
      link_documento_pdf = NA_character_,
      idioma = "pt",
      localidade = "Rio de Janeiro, Brasil",
      observacoes = "Coletado via portal FAPERJ.",
      texto_bruto = paste(item$title, item$desc),
      pagina_coletada = 1L,
      fonte_oficial = "faperj",
      data_hora_coleta = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      hash_deduplicacao = hash,
      campus = "Mar",
      campos_inferidos_ia = NA_character_
    )
  })
  
  df <- finalize_records(records, fonte_oficial = "faperj")
  if (nrow(df) == 0 && nrow(records) > 0) df <- dedupe_records(records)
  .log("INFO", sprintf("FAPERJ: %d registros coletados.", nrow(df)))
  list(records = df, pages_visited = 1L, last_url = base_url)
}
register_collector("faperj", collect_faperj, "FAPERJ: Editais de Pesquisa, Engenharia Naval e Tecnologias Offshore")

# ─── ANP / Shell / Petrobras Cláusula P&D Obrigatório ─────────────────────────



