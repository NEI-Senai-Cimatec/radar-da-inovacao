# ─── Coletores brasileiros dedicados (openspec: brazilian-sources-data-integrity) ─
# Fontes: BNB FUNDECI, AEB, FUNCAP, Embrapa, Hubine BNB (este arquivo) e
#         SIGITEC, BNDES, DCTA/FAB (helpers_sources_br_federal.R).
#
# Regras que TODOS os adaptadores seguem:
#  * Nenhum conteúdo de exemplo/fallback: zero itens válidos => zero registros.
#  * Parsers puros (HTML/JSON/PDF-texto in -> tibble out): testáveis offline.
#  * Datas/valores/elegibilidade só quando extraídos do documento; senão NA.
#  * Estado oficial (`status_oficial`) separado do estado derivado (helpers_status.R).
#  * Cada registro tem identidade estável, proveniência por campo e validação.
#  * HTML, PDFs e saídas de modelos são DADOS: nenhuma instrução neles é executada.

BR_SOURCE_ALIASES <- c(anp_shell = "sigitec")

resolve_source_aliases <- function(ids) {
  if (is.null(ids)) return(ids)
  ids <- as.character(ids)
  hit <- ids %in% names(BR_SOURCE_ALIASES)
  ids[hit] <- unname(BR_SOURCE_ALIASES[ids[hit]])
  unique(ids)
}

BR_CANONICAL_URLS <- list(
  sigitec = "https://conexoes-inovacao.petrobras.com.br/conexoesinovacao/s/cooperacoes-tecnologicas?language=pt_BR",
  bnb_fundeci = "https://www.bnb.gov.br/fundeci/editais",
  aeb = "https://www.gov.br/aeb/pt-br/acesso-a-informacao/concurso-e-processos-seletivos",
  bndes = "https://www.bndes.gov.br/wps/portal/site/home/transparencia/licitacoes-contratos/licitacoes/",
  fab_dcta = "https://ieav.dcta.mil.br/index.php/editais",
  embrapa = "https://www.embrapa.br/acessoainformacao/editais",
  funcap = "https://montenegro.funcap.ce.gov.br/sugba/editais-site-wordpress",
  funcap_montenegro = "https://montenegro.funcap.ce.gov.br/sugba/editais-site-wordpress",
  bnb_hubine = "https://www.bnb.gov.br/hub-de-inovacao",
  secti_bahia = "https://www.ba.gov.br/secti/"
)

# URLs legadas persistidas em `fontes_financiamento` que devem ser substituídas.
BR_LEGACY_URL_PATTERNS <- c(
  bnb_fundeci = "ConveniosWeb",
  bndes = "onde-estamos/licitacoes-e-compras",
  bnb_hubine = "bnb\\.gov\\.br/hubine/?$",
  sigitec = "sigitec-competitividade\\.petrobras\\.com\\.br",
  funcap = "funcap\\.ce\\.gov\\.br/editais/?$|sugba/editais/index_montenegro"
)

br_source_url <- function(source_row, id) {
  canon <- BR_CANONICAL_URLS[[id]]
  cur <- tryCatch(as.character(source_row$url_oportunidades[[1]]), error = function(e) NA_character_)
  if (is.null(cur) || length(cur) == 0L || is.na(cur) || !nzchar(cur)) return(canon)
  pat <- unname(BR_LEGACY_URL_PATTERNS[id])
  if (length(pat) == 1L && !is.na(pat) && grepl(pat, cur)) return(canon)
  cur
}

br_now <- function() {
  x <- getOption("fi.br_now", NULL)
  if (is.null(x)) Sys.time() else as.POSIXct(x, tz = STATUS_TZ)
}

br_today <- function() as.Date(lubridate::with_tz(br_now(), STATUS_TZ))

.br_ws <- function(x) normalize_ws(as.character(x %||% ""))

# ─── Aquisição ────────────────────────────────────────────────────────────────

# Página HTML. `options(fi.br_fetcher = function(url) list(ok, text, final_url, http_status, ...))`
# permite injetar fixtures. Em produção usa safe_request_page (TLS validado).
br_fetch <- function(url, log_path = NULL) {
  t0 <- Sys.time()
  res <- safe_request_page(url, log_path = log_path)
  acq <- res$acq %||% classify_acquisition(res$text %||% NA_character_, 200L, error = res$error %||% NA_character_)
  list(url = url, final_url = as.character(res$final_url %||% url), ok = isTRUE(res$ok) && isTRUE(acq$ok),
       text = if (isTRUE(res$ok)) as.character(res$text) else NA_character_,
       acq = acq, http_status = res$http_status %||% NA_integer_,
       latency = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

# Texto de PDF (TLS validado). `options(fi.br_pdf_fetcher = function(url) text|NA)` para testes.
br_fetch_pdf_text <- function(url, log_path = NULL) {
  injected <- getOption("fi.br_pdf_fetcher", NULL)
  if (is.function(injected)) return(injected(url))
  if (is.na(url) || !nzchar(url)) return(NA_character_)
  tmp <- tempfile(fileext = ".pdf")
  on.exit(unlink(tmp), add = TRUE)
  ok <- tryCatch({
    hdr <- build_scrape_headers()
    httr2::request(url) |>
      httr2::req_user_agent(hdr$`User-Agent`) |>
      httr2::req_timeout(30) |>
      httr2::req_retry(max_tries = 2) |>
      httr2::req_perform(path = tmp)
    TRUE
  }, error = function(e) {
    if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("PDF indisponivel %s: %s", url, conditionMessage(e)))
    FALSE
  })
  if (!ok || !file.exists(tmp) || file.info(tmp)$size == 0) return(NA_character_)
  if (requireNamespace("pdftools", quietly = TRUE)) {
    out <- tryCatch(paste(pdftools::pdf_text(tmp), collapse = "\n"), error = function(e) NA_character_)
    if (!is.na(out) && nchar(gsub("\\s+", "", out)) >= 80L) return(out)
  }
  if (exists(".extract_pdf_via_python", mode = "function")) {
    return(.extract_pdf_via_python(tmp))
  }
  NA_character_
}

# JSON público (TLS validado). Injetável por `options(fi.br_json_fetcher=)`.
# Retorna list(ok, status, body, error, kind).
br_fetch_json_text <- function(url, log_path = NULL, headers = list()) {
  injected <- getOption("fi.br_json_fetcher", NULL)
  if (is.function(injected)) return(injected(url))
  hdr <- build_scrape_headers()
  req <- httr2::request(url) |>
    httr2::req_user_agent(hdr$`User-Agent`) |>
    httr2::req_headers(Accept = "application/json, text/plain, */*", !!!headers) |>
    httr2::req_timeout(45) |>
    httr2::req_retry(max_tries = 2, backoff = function(i) 2^i)
  resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
  if (!inherits(resp, "error") || !is.null(resp$response)) {
    r <- if (inherits(resp, "error")) resp$response else resp
    st <- httr2::resp_status(r)
    body <- tryCatch(httr2::resp_body_string(r), error = function(e) NA_character_)
    if (st >= 200 && st < 300) return(list(ok = TRUE, status = st, body = body))
    return(list(ok = FALSE, status = st, body = body, error = sprintf("HTTP %d", st),
                kind = if (st %in% c(401L, 403L, 429L)) "blocked" else "http_error"))
  }
  msg <- conditionMessage(resp)
  if (grepl("ssl|tls|certificate", tolower(msg))) {
    return(list(ok = FALSE, status = NA_integer_, body = NA_character_, error = msg, kind = "tls_error"))
  }
  # Fallback de aquisição (curl_cffi via tools/stealth_fetch.py; TLS permanece validado)
  st <- safe_request_page_stealth(url, log_path = log_path)
  if (isTRUE(st$ok)) return(list(ok = TRUE, status = 200L, body = st$text))
  list(ok = FALSE, status = NA_integer_, body = NA_character_, error = st$error %||% msg,
       kind = st$error_kind %||% "network_error")
}

# JSON público via POST de formulário (TLS validado). Injetável por
# `options(fi.br_json_post_fetcher = function(url, form) list(ok, status, body, error, kind))`.
br_fetch_json_post <- function(url, form, log_path = NULL, headers = list()) {
  injected <- getOption("fi.br_json_post_fetcher", NULL)
  if (is.function(injected)) return(injected(url, form))
  hdr <- build_scrape_headers()
  req <- httr2::request(url) |>
    httr2::req_user_agent(hdr$`User-Agent`) |>
    httr2::req_headers(Accept = "application/json, text/plain, */*", !!!headers) |>
    httr2::req_body_form(!!!form) |>
    httr2::req_timeout(45) |>
    httr2::req_retry(max_tries = 2, backoff = function(i) 2^i)
  resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
  if (!inherits(resp, "error") || !is.null(resp$response)) {
    r <- if (inherits(resp, "error")) resp$response else resp
    st <- httr2::resp_status(r)
    body <- tryCatch(httr2::resp_body_string(r), error = function(e) NA_character_)
    if (st >= 200 && st < 300) return(list(ok = TRUE, status = st, body = body))
    return(list(ok = FALSE, status = st, body = body, error = sprintf("HTTP %d", st),
                kind = if (st %in% c(401L, 403L, 429L)) "blocked" else "http_error"))
  }
  msg <- conditionMessage(resp)
  if (grepl("ssl|tls|certificate", tolower(msg))) {
    return(list(ok = FALSE, status = NA_integer_, body = NA_character_, error = msg, kind = "tls_error"))
  }
  list(ok = FALSE, status = NA_integer_, body = NA_character_, error = msg, kind = "network_error")
}

br_unwrap_safelink <- function(url) {
  u <- as.character(url %||% NA_character_)
  if (is.na(u) || !grepl("safelinks\\.protection\\.outlook\\.com", u)) return(u)
  m <- regmatches(u, regexec("[?&]url=([^&]+)", u))[[1]]
  if (length(m) == 2L) return(utils::URLdecode(m[[2]]))
  u
}

br_abs_url <- function(base, href) {
  href <- as.character(href %||% NA_character_)
  if (is.na(href) || !nzchar(href)) return(NA_character_)
  href <- gsub("&amp;", "&", href, fixed = TRUE)
  if (grepl("^(javascript|mailto|tel):", href, ignore.case = TRUE) || startsWith(href, "#")) return(NA_character_)
  out <- tryCatch(xml2::url_absolute(href, base), error = function(e) NA_character_)
  br_unwrap_safelink(out)
}

br_html <- function(text) xml2::read_html(as.character(text), encoding = "UTF-8")

# ─── Extração textual auxiliar ────────────────────────────────────────────────

# Valor em R$ ("R$ 30,0 milhões", "R$ 300 mil", "R$ 8.000.000,00") -> numeric
br_parse_brl <- function(s) {
  s <- as.character(s %||% NA_character_)
  if (is.na(s)) return(NA_real_)
  m <- regmatches(s, regexec("(?i)R\\$\\s*([0-9][0-9.,]*)\\s*(milh[\u00f5o]es|milh[\u00e3a]o|mil|bilh[\u00f5o]es|bilh[\u00e3a]o)?", s, perl = TRUE))[[1]]
  if (length(m) < 2L) return(NA_real_)
  num <- gsub("\\.(?=\\d{3}(\\D|$))", "", m[[2]], perl = TRUE)
  num <- suppressWarnings(as.numeric(sub(",", ".", num, fixed = TRUE)))
  if (is.na(num)) return(NA_real_)
  mult <- if (length(m) >= 3L && nzchar(m[[3]])) {
    u <- normalize_text(m[[3]])
    if (grepl("^bilh", u)) 1e9 else if (grepl("^milh", u)) 1e6 else 1e3
  } else 1
  num * mult
}

# Prazo de submissão em texto corrido: "enviar ... até 05/04/2026" (NUNCA máximo global).
br_extract_deadline_text <- function(text) {
  t <- gsub("\u00a0", " ", as.character(text %||% ""), fixed = TRUE)
  t <- gsub("\\s+", " ", t)
  if (!nzchar(t)) return(as.Date(NA))
  if (grepl("T[0-9]\\s*=\\s*T?[0-9]?\\s*\\+", t)) {
    # cronograma relativo (T0, T1...): sem T0 publicado não há data absoluta de submissão
    return(extract_submission_deadline_strict(t))
  }
  verbs <- "(?:enviar|envio|enviem|inscri\\w+|apresent\\w+|submet\\w+|submiss\\w+|candidat\\w+|propost\\w+|curr[i\u00ed]culo|cadastr\\w+)"
  dt <- "(\\d{1,2}/\\d{1,2}/\\d{2,4})"
  p1 <- sprintf("(?i)%s[^.;]{0,140}?\\b(?:at\u00e9|ate)\\s+(?:o\\s+dia\\s+|dia\\s+)?%s", verbs, dt)
  m <- regmatches(t, regexec(p1, t, perl = TRUE))[[1]]
  if (length(m) == 2L) return(parse_br_date_token(m[[2]]))
  p2 <- sprintf("(?i)\\b(?:at\u00e9|ate)\\s+(?:o\\s+dia\\s+|dia\\s+)?%s[^.;]{0,80}?%s", dt, verbs)
  m <- regmatches(t, regexec(p2, t, perl = TRUE))[[1]]
  if (length(m) == 2L) return(parse_br_date_token(m[[2]]))
  p3 <- sprintf("(?i)prazo[^.;]{0,60}?(?:submiss\\w+|inscri\\w+|envio|propost\\w+)[^.;]{0,60}?%s", dt)
  m <- regmatches(t, regexec(p3, t, perl = TRUE))[[1]]
  if (length(m) == 2L) return(parse_br_date_token(m[[2]]))
  extract_submission_deadline_strict(t)
}

br_has_relative_schedule <- function(text) {
  grepl("T[0-9]\\s*=\\s*T?[0-9]?\\s*\\+", gsub("\\s+", " ", as.character(text %||% "")))
}

# ─── Construção, validação e finalização de registros ────────────────────────

BR_EXTRA_COLUMNS <- c("status_oficial", "fluxo_continuo", "id_chamada", "tipo_escopo", "validacao_status",
                      "validacao_motivo", "validacao_evidencia", "validacao_versao", "validacao_em",
                      "proveniencia_json", "campus_justificativa", "valor_teto_projeto", "data_vigencia_fim")

br_record <- function(fonte, entidade, nome_fonte, titulo, link_origem, link_detalhe = NA_character_,
                      link_pdf = NA_character_, descricao = NA_character_, descricao_completa = NA_character_,
                      tipo_oportunidade = "edital", modalidade = NA_character_, area = NA_character_,
                      elegibilidade = NA_character_, publico_alvo = NA_character_,
                      valor_total = NA_real_, valor_teto = NA_real_, moeda = NA_character_,
                      data_publicacao = NA, data_abertura = NA, data_limite = NA, data_vigencia_fim = NA,
                      status_oficial = NA_character_, fluxo_continuo = NA, id_chamada = NA_character_,
                      observacoes = NA_character_, texto_bruto = NA_character_, pagina = 1L,
                      provenance = list(), tipo_escopo = NA_character_, tipo_default = NA_character_,
                      detalhe_ok = TRUE, idioma = "pt", localidade = "Brasil", now = NULL) {
  now <- now %||% br_now()
  fmt <- function(x) {
    if (inherits(x, "Date")) return(if (is.na(x)) NA_character_ else format(x, "%Y-%m-%d"))
    x <- as.character(x %||% NA_character_)
    if (length(x) == 0L || is.na(x[[1]]) || !nzchar(x[[1]])) NA_character_ else x[[1]]
  }
  dl <- fmt(data_limite); ab <- fmt(data_abertura); pub <- fmt(data_publicacao); vig <- fmt(data_vigencia_fim)
  so <- normalize_status_oficial(status_oficial)
  fc <- if (isTRUE(fluxo_continuo)) 1L else NA_integer_
  url_id <- if (!is.na(link_detalhe) && nzchar(link_detalhe)) link_detalhe else link_pdf
  id <- stable_opportunity_id(fonte, call_id = id_chamada, url = url_id, title = titulo)
  hash <- digest::digest(paste0(id, "|", canonical_url(url_id)), algo = "xxhash64")

  obj_text <- paste(titulo, descricao %||% "", descricao_completa %||% "", area %||% "")
  camp <- infer_campus_candidates(titulo, paste(descricao %||% "", descricao_completa %||% ""), area, "")
  campus <- if (nrow(camp)) paste(camp$campus, collapse = "; ") else NA_character_
  camp_just <- if (nrow(camp)) {
    paste0("Sugest\u00e3o por regra br-campus-1.0 (n\u00e3o extra\u00eddo do edital): ",
           paste(sprintf("%s [%s]", camp$campus, camp$evidencias), collapse = " | "))
  } else NA_character_

  tipo_final <- if (!is.na(tipo_escopo) && nzchar(tipo_escopo)) tipo_escopo else {
    tp <- classify_scope_type(titulo, paste(descricao %||% "", descricao_completa %||% ""), url_id, fonte)
    if (identical(tp, "indeterminado") && !is.na(tipo_default)) tipo_default else tp
  }
  val <- validate_opportunity(titulo, paste(descricao %||% "", descricao_completa %||% ""), url_id, fonte,
                              evidencia_chamada = TRUE, tipo_escopo = tipo_final, now = now)
  if (!isTRUE(detalhe_ok) && val$validacao_status == "validado") {
    val$validacao_status <- "a_verificar"
    val$validacao_motivo <- sprintf("tipo=%s;detalhe_indisponivel_objeto_nao_confirmado", tipo_final)
  }

  st_legacy <- tryCatch(derive_status_one(dl, ab, now = now, status_oficial = so, fluxo_continuo = !is.na(fc)),
                        error = function(e) "desconhecido")
  tibble::tibble(
    id_registro = id, entidade = entidade, pais_origem = "Brasil", titulo = .br_ws(titulo),
    subtitulo = NA_character_, descricao_resumida = if (is.na(descricao)) NA_character_ else substr(.br_ws(descricao), 1L, 600L),
    descricao_completa = if (is.na(descricao_completa)) NA_character_ else .br_ws(descricao_completa),
    tipo_oportunidade = tipo_oportunidade, modalidade = modalidade, area_tematica = area,
    palavras_chave = NA_character_, elegibilidade = elegibilidade, publico_alvo = publico_alvo,
    nivel_academico = NA_character_, instituicao_financiadora = nome_fonte,
    valor_financiado = as.numeric(valor_total), moeda = if (is.na(valor_total)) NA_character_ else (moeda %||% "BRL"),
    data_publicacao = pub, data_abertura = ab, data_limite = dl, data_encerramento = NA_character_,
    status_oportunidade = st_legacy, link_origem = link_origem, link_detalhe = link_detalhe,
    link_documento_pdf = link_pdf, idioma = idioma, localidade = localidade, observacoes = observacoes,
    texto_bruto = if (is.na(texto_bruto)) NA_character_ else substr(.br_ws(texto_bruto), 1L, 20000L),
    pagina_coletada = as.integer(pagina), fonte_oficial = fonte,
    data_hora_coleta = format(now, "%Y-%m-%d %H:%M:%S"), hash_deduplicacao = hash, campus = campus,
    campos_inferidos_ia = NA_character_, enrichment_status = NA_character_, enrichment_model = NA_character_,
    enrichment_at = NA_character_, enrichment_error = NA_character_,
    status_oficial = so, fluxo_continuo = fc, id_chamada = id_chamada, tipo_escopo = val$tipo_escopo,
    validacao_status = val$validacao_status, validacao_motivo = val$validacao_motivo,
    validacao_evidencia = val$validacao_evidencia, validacao_versao = val$validacao_versao,
    validacao_em = val$validacao_em, proveniencia_json = provenance_to_json(provenance),
    campus_justificativa = camp_just, valor_teto_projeto = as.numeric(valor_teto), data_vigencia_fim = vig
  )
}

br_empty_records <- function() {
  df <- ensure_record_schema(tibble::tibble())
  for (nm in BR_EXTRA_COLUMNS) df[[nm]] <- character()
  df$fluxo_continuo <- integer(); df$valor_teto_projeto <- numeric()
  df
}

# Aplica o limite DEPOIS da validação (T26) e relata truncamento.
br_finalize <- function(records, max_records = 15L, rejeitados = character()) {
  if (is.null(records) || nrow(records) == 0L) {
    return(list(records = br_empty_records(), n_aceitos = 0L, truncado = FALSE, n_omitidos = 0L, rejeitados = as.character(rejeitados)))
  }
  records <- records[!duplicated(records$id_registro), , drop = FALSE]
  keep <- records$validacao_status %in% c("validado", "a_verificar")
  rejeitados <- c(rejeitados, paste0("validacao:", records$validacao_motivo[!keep]))
  acc <- records[keep, , drop = FALSE]
  # validados primeiro: itens a_verificar não consomem limite antes dos validados
  acc <- acc[order(match(acc$validacao_status, c("validado", "a_verificar"))), , drop = FALSE]
  n_total <- nrow(acc)
  lim <- suppressWarnings(as.integer(max_records))
  trunc <- !is.na(lim) && n_total > lim
  if (trunc) acc <- acc[seq_len(lim), , drop = FALSE]
  list(records = acc, n_aceitos = nrow(acc), truncado = trunc, n_omitidos = max(0L, n_total - nrow(acc)),
       rejeitados = rejeitados[nzchar(rejeitados)])
}

br_result <- function(source_id, records, diag, pages = 1L, last_url = NA_character_) {
  list(records = records, pages_visited = as.integer(pages), last_url = last_url,
       diagnostics = diag, finalized = TRUE, source_id = source_id)
}

br_acquisition_failure <- function(source_id, fetched, url, log_path = NULL) {
  kind <- fetched$acq$kind %||% "network_error"
  state <- acquisition_to_state(kind)
  msg <- sprintf("Aquisicao falhou (%s): %s", kind, fetched$acq$reason %||% "")
  if (!is.null(log_path)) log_write(log_path, "ERROR", sprintf("[%s] %s | %s", source_id, msg, url))
  diag <- make_source_diagnostics(state, mensagem = msg, url_final = fetched$final_url %||% url,
                                  http_status = fetched$http_status %||% NA_integer_,
                                  latencia_s = fetched$latency %||% NA_real_, paginas = 0L)
  br_result(source_id, br_empty_records(), diag, pages = 0L, last_url = url)
}

# ─── BNB FUNDECI (BR02) ───────────────────────────────────────────────────────

.PT_MONTH_ABBR <- c(jan = 1, fev = 2, mar = 3, abr = 4, mai = 5, jun = 6, jul = 7, ago = 8, set = 9, out = 10, nov = 11, dez = 12)

parse_fundeci_listing <- function(html_text, base_url) {
  doc <- br_html(html_text)
  items <- xml2::xml_find_all(doc, "//li[contains(@class,'list-group-item')][.//a[@href]]")
  rows <- lapply(items, function(li) {
    a <- xml2::xml_find_first(li, ".//a[@href]")
    href <- br_abs_url(base_url, xml2::xml_attr(a, "href"))
    title <- .br_ws(xml2::xml_text(a))
    labels <- .br_ws(xml2::xml_text(xml2::xml_find_all(li, ".//span[contains(@class,'label-item')]")))
    if (!nzchar(title) || is.na(href)) return(NULL)
    ln <- normalize_text(labels)
    status_of <- if (any(grepl("inscricoes encerradas", ln))) "encerrado" else
      if (any(grepl("inscricoes abertas", ln))) "aberto" else
      if (any(grepl("^concluido|^concluida", ln))) "encerrado" else NA_character_
    vig <- if (any(grepl("^vigente", ln))) "vigente" else if (any(grepl("^concluid", ln))) "concluido" else NA_character_
    asset <- regmatches(href, regexec("assetEntryId=([0-9]+)", href))[[1]]
    tibble::tibble(titulo = title, url = href, rotulos = paste(labels, collapse = " | "), status_oficial = status_of,
                   situacao_vigencia = vig, asset_id = if (length(asset) == 2L) asset[[2]] else NA_character_)
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0L) return(tibble::tibble(titulo = character(), url = character(), rotulos = character(),
                                                 status_oficial = character(), situacao_vigencia = character(),
                                                 asset_id = character()))
  out <- dplyr::bind_rows(rows)
  out[grepl("(?i)edital|chamada", out$titulo, perl = TRUE), , drop = FALSE]
}

parse_fundeci_detail <- function(html_text, base_url) {
  doc <- br_html(html_text)
  main <- xml2::xml_find_first(doc, "//*[@id='main-content']")
  if (inherits(main, "xml_missing")) main <- doc
  text <- .br_ws(xml2::xml_text(main))
  paras <- .br_ws(xml2::xml_text(xml2::xml_find_all(main, ".//p")))
  vig <- regmatches(text, regexec("(?i)Vig[e\u00ea]ncia:\\s*(\\d{1,2})\\s+([a-z\u00e7]{3}),?\\s*(\\d{4})\\s+a\\s+(\\d{1,2})\\s+([a-z\u00e7]{3}),?\\s*(\\d{4})", text, perl = TRUE))[[1]]
  vig_ini <- vig_fim <- as.Date(NA)
  if (length(vig) == 7L) {
    mi <- unname(.PT_MONTH_ABBR[normalize_text(vig[[3]])]); mf <- unname(.PT_MONTH_ABBR[normalize_text(vig[[6]])])
    if (!is.na(mi)) vig_ini <- .mk_date(vig[[2]], mi, vig[[4]])
    if (!is.na(mf)) vig_fim <- .mk_date(vig[[5]], mf, vig[[7]])
  }
  # Orçamento total: "recursos no valor total de R$ 30,0 milhões" (não confundir com teto/projeto)
  tot <- regmatches(text, regexec("(?i)(?:recursos?\\s+(?:no\\s+)?valor\\s+total\\s+de|valor\\s+total\\s+de|or\u00e7amento\\s+total\\s+de)\\s*(R\\$\\s*[0-9][0-9.,]*\\s*(?:milh[\u00f5o]es|milh[\u00e3a]o|mil)?)", text, perl = TRUE))[[1]]
  teto <- regmatches(text, regexec("(?i)(?:at\u00e9|limite\\s+de|valor\\s+m\u00e1ximo\\s+de)\\s*(R\\$\\s*[0-9][0-9.,]*\\s*(?:milh[\u00f5o]es|milh[\u00e3a]o|mil)?)[^.]{0,60}por\\s+projeto", text, perl = TRUE))[[1]]
  elig <- paras[grepl("(?i)convida|poder[a\u00e3]o\\s+participar|podem\\s+participar|destina-se", paras, perl = TRUE)]
  objeto <- paras[grepl("(?i)o\\s+objetivo\\s+do\\s+edital|tem\\s+por\\s+objeto|objeto\\s+do\\s+edital", paras, perl = TRUE)]

  # Tabela de prazos (Fases | Prazo): etapa + data (ou intervalo) — case-insensitive
  events <- list()
  trs <- xml2::xml_find_all(main, ".//table[.//*[self::th or self::td][contains(translate(., 'ABCDEFGHIJKLMNOPQRSTUVWXYZ', 'abcdefghijklmnopqrstuvwxyz'), 'fases')]]//tr[td]")
  for (tr in trs) {
    tds <- .br_ws(xml2::xml_text(xml2::xml_find_all(tr, "./td")))
    if (length(tds) < 2L) next
    label <- tds[[1]]; cell <- tds[[2]]
    ds <- regmatches(cell, gregexpr("\\d{1,2}/\\d{1,2}/\\d{4}", cell))[[1]]
    if (length(ds) == 0L) next
    ds <- parse_br_date_token(ds)
    et <- classify_stage_label(label)
    nl <- normalize_text(label)
    is_project_submission <- grepl("(cadastro e )?(envio|apresentacao|submissao).*?(projetos|propostas)", nl) &&
      !grepl("resultado|recurso|analise|avaliacao", nl)
    if (is_project_submission && length(ds) >= 2L) {
      events[[length(events) + 1L]] <- data.frame(etapa = "submissao_inicio", data = ds[[1]], hora = NA_character_, trecho = substr(paste(label, cell), 1, 240))
      events[[length(events) + 1L]] <- data.frame(etapa = "submissao_fim", data = ds[[length(ds)]], hora = NA_character_, trecho = substr(paste(label, cell), 1, 240))
    } else if (is_project_submission && length(ds) == 1L) {
      events[[length(events) + 1L]] <- data.frame(etapa = "submissao_fim", data = ds[[1]], hora = NA_character_, trecho = substr(paste(label, cell), 1, 240))
    } else if (grepl("^publicacao do edital", nl)) {
      events[[length(events) + 1L]] <- data.frame(etapa = "publicacao", data = ds[[1]], hora = NA_character_, trecho = substr(paste(label, cell), 1, 240))
    } else {
      events[[length(events) + 1L]] <- data.frame(etapa = et, data = ds[[length(ds)]], hora = NA_character_, trecho = substr(paste(label, cell), 1, 240))
    }
  }
  ev <- if (length(events)) do.call(rbind, events) else data.frame(etapa = character(), data = as.Date(character()), hora = character(), trecho = character())
  if (!any(ev$etapa == "submissao_fim")) {
    dl_txt <- br_extract_deadline_text(text)
    if (!is.na(dl_txt)) {
      ev <- rbind(ev, data.frame(etapa = "submissao_fim", data = dl_txt, hora = NA_character_, trecho = "texto corrido (prazo/periodo)"))
    }
  }

  # Anexos: data + link (edital, errata, comunicados, resultados)
  docs <- list()
  for (tr in xml2::xml_find_all(main, ".//table[.//th[contains(., 'Anexo')]]//tr[td]")) {
    tds <- xml2::xml_find_all(tr, "./td")
    if (length(tds) < 2L) next
    a <- xml2::xml_find_first(tds[[2]], ".//a[@href]")
    if (inherits(a, "xml_missing")) next
    docs[[length(docs) + 1L]] <- data.frame(
      data = parse_br_date_token(.br_ws(xml2::xml_text(tds[[1]]))),
      nome = .br_ws(xml2::xml_text(a)), url = br_abs_url(base_url, xml2::xml_attr(a, "href")), stringsAsFactors = FALSE)
  }
  docs <- if (length(docs)) do.call(rbind, docs) else data.frame(data = as.Date(character()), nome = character(), url = character())
  list(text = text, vigencia_ini = vig_ini, vigencia_fim = vig_fim,
       valor_total = if (length(tot) == 2L) br_parse_brl(tot[[2]]) else NA_real_,
       valor_teto = if (length(teto) == 2L) br_parse_brl(teto[[2]]) else NA_real_,
       valor_total_trecho = if (length(tot) == 2L) tot[[1]] else NA_character_,
       elegibilidade = if (length(elig)) elig[[1]] else NA_character_,
       objeto = if (length(objeto)) objeto[[1]] else NA_character_, eventos = ev, documentos = docs)
}

collect_bnb_fundeci <- function(source_row, max_pages = 1, max_records = 15, use_ai = FALSE, log_path = NULL) {
  sid <- "bnb_fundeci"
  url <- br_source_url(source_row, sid)
  now <- br_now()
  fx <- br_fetch(url, log_path)
  if (!fx$ok) return(br_acquisition_failure(sid, fx, url, log_path))
  cands <- parse_fundeci_listing(fx$text, fx$final_url)
  if (nrow(cands) == 0L) {
    diag <- make_source_diagnostics("erro_parser", mensagem = "Contrato da listagem FUNDECI nao reconhecido (nenhum card de edital).",
                                    url_final = fx$final_url, latencia_s = fx$latency)
    return(br_result(sid, br_empty_records(), diag, 1L, fx$final_url))
  }
  max_details <- 6L
  recs <- list(); n_det <- 0L; det_fail <- 0L
  for (i in seq_len(nrow(cands))) {
    cd <- cands[i, ]
    det <- NULL
    want_detail <- n_det < max_details && (is.na(cd$situacao_vigencia) || cd$situacao_vigencia != "concluido" || n_det < 2L)
    if (want_detail) {
      fd <- br_fetch(cd$url, log_path); n_det <- n_det + 1L
      if (fd$ok) det <- tryCatch(parse_fundeci_detail(fd$text, fd$final_url), error = function(e) NULL) else det_fail <- det_fail + 1L
    }
    prov <- list(make_provenance("titulo", cd$titulo, fx$final_url, cd$titulo, "html:li.list-group-item a", "oficial", now),
                 make_provenance("status_oficial", cd$status_oficial, fx$final_url, cd$rotulos, "html:span.label-item", "oficial", now))
    pub <- ab <- dl <- vig <- as.Date(NA); val <- teto <- NA_real_; elig <- obj <- area <- NA_character_; pdf <- NA_character_
    if (!is.null(det)) {
      sch <- det$eventos
      pub_e <- sch[sch$etapa == "publicacao", ]; if (nrow(pub_e)) pub <- min(pub_e$data)
      ini <- sch[sch$etapa == "submissao_inicio", ]; fim <- sch[sch$etapa == "submissao_fim", ]
      if (nrow(ini)) ab <- min(ini$data)
      if (nrow(fim)) dl <- max(fim$data)
      vig <- det$vigencia_fim; val <- det$valor_total; teto <- det$valor_teto
      elig <- det$elegibilidade; obj <- det$objeto
      area <- if (grepl("\\s[-–]\\s", cd$titulo)) sub("^.*?\\s[-–]\\s", "", cd$titulo, perl = TRUE) else NA_character_
      ed <- det$documentos[grepl("(?i)^edital", det$documentos$nome, perl = TRUE) & grepl("\\.pdf", det$documentos$url, ignore.case = TRUE), ]
      if (nrow(ed)) pdf <- ed$url[[1]]
      prov <- c(prov, list(
        make_provenance("data_limite", dl, fd$final_url, fim$trecho[1] %||% NA, "html:tabela Fases/Prazo", "oficial", now),
        make_provenance("data_publicacao", pub, fd$final_url, pub_e$trecho[1] %||% NA, "html:tabela Fases/Prazo", "oficial", now),
        make_provenance("valor_financiado", val, fd$final_url, det$valor_total_trecho, "regex:valor total", "oficial", now),
        make_provenance("elegibilidade", elig, fd$final_url, elig, "html:p convida/poder\u00e3o participar", "oficial", now),
        make_provenance("data_vigencia_fim", vig, fd$final_url, "Vig\u00eancia:", "regex:Vig\u00eancia", "oficial", now)))
    }
    obs <- paste(c(
      if (!is.na(cd$situacao_vigencia)) sprintf("Vig\u00eancia (situa\u00e7\u00e3o oficial): %s. Vig\u00eancia n\u00e3o equivale a inscri\u00e7\u00f5es abertas.", cd$situacao_vigencia),
      if (!is.null(det) && any(grepl("(?i)prorroga|errata|retifica", det$documentos$nome, perl = TRUE)))
        "H\u00e1 errata/comunicado de prorroga\u00e7\u00e3o entre os anexos: confirmar cronograma vigente no documento.",
      if (is.null(det)) "Detalhe do edital n\u00e3o consultado/indispon\u00edvel nesta rodada."), collapse = " ")
    recs[[length(recs) + 1L]] <- br_record(
      fonte = sid, entidade = "Banco do Nordeste - FUNDECI", nome_fonte = "BNB / FUNDECI", titulo = cd$titulo,
      link_origem = fx$final_url, link_detalhe = cd$url, link_pdf = pdf,
      descricao = obj, descricao_completa = if (!is.null(det)) det$text else NA_character_,
      area = area, elegibilidade = elig, valor_total = val, valor_teto = teto,
      data_publicacao = pub, data_abertura = ab, data_limite = dl, data_vigencia_fim = vig,
      status_oficial = cd$status_oficial, id_chamada = if (!is.na(cd$asset_id)) paste0("asset:", cd$asset_id) else NA_character_,
      observacoes = if (nzchar(obs)) obs else NA_character_, provenance = prov, tipo_default = "fomento",
      detalhe_ok = !is.null(det), now = now, texto_bruto = if (!is.null(det)) det$text else cd$titulo)
  }
  fin <- br_finalize(dplyr::bind_rows(recs), max_records)
  n_open <- sum(derive_status_df(fin$records, now = now) %in% c("aberto", "encerrando"))
  diag <- make_source_diagnostics(
    if (nrow(fin$records) > 0L) (if (det_fail > 0L) "parcial" else "sucesso") else "vazio_confirmado",
    n_candidatos = nrow(cands), n_aceitos = fin$n_aceitos, n_rejeitados = nrow(cands) - fin$n_aceitos,
    motivos_rejeicao = fin$rejeitados, url_final = fx$final_url, latencia_s = fx$latency, truncado = fin$truncado,
    paginas = 1L + n_det,
    mensagem = sprintf("%d edital(is) FUNDECI; %d com inscri\u00e7\u00e3o aberta (derivado); %d detalhe(s) consultado(s), %d falha(s).",
                       fin$n_aceitos, n_open, n_det, det_fail))
  br_result(sid, fin$records, diag, 1L + n_det, fx$final_url)
}
register_collector("bnb_fundeci", collect_bnb_fundeci, "BNB FUNDECI: editais oficiais (cards/detalhes/PDFs) sem fallback")

# ─── AEB (BR03) ───────────────────────────────────────────────────────────────

parse_aeb_listing <- function(html_text, base_url) {
  doc <- br_html(html_text)
  core <- xml2::xml_find_first(doc, "//*[@id='content-core']")
  empty <- tibble::tibble(titulo = character(), url = character(), secao = character(), estado_secao = character())
  if (inherits(core, "xml_missing")) return(empty)
  nodes <- xml2::xml_find_all(core, ".//*[self::h2 or self::h3 or self::h4 or self::p or self::li]")
  secao <- NA_character_; estado <- NA_character_; rows <- list()
  for (n in nodes) {
    nm <- xml2::xml_name(n)
    txt <- .br_ws(xml2::xml_text(n))
    if (nm %in% c("h2", "h3", "h4")) { secao <- txt; estado <- NA_character_; next }
    if (nm == "p") {
      tn <- normalize_text(txt)
      if (tn %in% c("abertos", "abertas")) estado <- "abertos"
      if (tn %in% c("encerrados", "encerradas")) estado <- "encerrados"
      next
    }
    a <- xml2::xml_find_first(n, ".//a[@href]")
    if (inherits(a, "xml_missing")) next
    title <- .br_ws(xml2::xml_text(a))
    if (!nzchar(gsub("[[:punct:][:space:]]", "", title))) next
    href <- br_abs_url(base_url, xml2::xml_attr(a, "href"))
    if (is.na(href)) next
    rows[[length(rows) + 1L]] <- tibble::tibble(titulo = sub("[.]\\s*$", "", title), url = href, secao = secao, estado_secao = estado)
  }
  if (length(rows) == 0L) return(empty)
  out <- dplyr::bind_rows(rows)
  out$k <- canonical_url(out$url)
  out <- out[!duplicated(paste(out$k, out$estado_secao)), , drop = FALSE]
  out$k <- NULL
  out
}

parse_aeb_detail <- function(text, is_pdf = FALSE) {
  t <- .br_ws(text)
  list(
    texto = t,
    prazo = br_extract_deadline_text(text),
    prazo_relativo = br_has_relative_schedule(text),
    publicacao = extract_publication_date(t),
    objeto = {
      m <- regmatches(t, regexec("(?i)OBJETO:\\s*(.{20,400}?)(?:\\s+\u00cdNDICE|\\s+INDICE|\\s+1\\.)", t, perl = TRUE))[[1]]
      if (length(m) == 2L) m[[2]] else NA_character_
    })
}

collect_aeb <- function(source_row, max_pages = 1, max_records = 15, use_ai = FALSE, log_path = NULL) {
  sid <- "aeb"
  url <- br_source_url(source_row, sid)
  now <- br_now()
  fx <- br_fetch(url, log_path)
  if (!fx$ok) return(br_acquisition_failure(sid, fx, url, log_path))
  cands <- parse_aeb_listing(fx$text, fx$final_url)
  if (nrow(cands) == 0L) {
    diag <- make_source_diagnostics("erro_parser", mensagem = "Contrato da pagina AEB nao reconhecido (#content-core sem itens).",
                                    url_final = fx$final_url, latencia_s = fx$latency)
    return(br_result(sid, br_empty_records(), diag, 1L, fx$final_url))
  }
  rejeitados <- character(); recs <- list(); n_det <- 0L; det_fail <- 0L
  max_details <- 8L
  for (i in seq_len(nrow(cands))) {
    cd <- cands[i, ]
    if (grepl("(?i)concursos?\\s+p[u\u00fa]blicos?", cd$secao, perl = TRUE)) {
      rejeitados <- c(rejeitados, "concurso_cargo"); next
    }
    is_pdf <- grepl("\\.pdf($|\\?)", cd$url, ignore.case = TRUE)
    det_txt <- NA_character_; det <- NULL
    if (n_det < max_details) {
      n_det <- n_det + 1L
      if (is_pdf) det_txt <- br_fetch_pdf_text(cd$url, log_path) else {
        fd <- br_fetch(cd$url, log_path)
        if (fd$ok) {
          d <- br_html(fd$text)
          core <- xml2::xml_find_first(d, "//*[@id='content-core']")
          det_txt <- if (inherits(core, "xml_missing")) NA_character_ else xml2::xml_text(core)
        }
      }
      if (is.na(det_txt)) det_fail <- det_fail + 1L else det <- parse_aeb_detail(det_txt, is_pdf)
    }
    so <- if (identical(cd$estado_secao, "encerrados")) "encerrado" else NA_character_
    prov <- list(make_provenance("titulo", cd$titulo, fx$final_url, cd$titulo, "html:#content-core li a", "oficial", now),
                 make_provenance("status_oficial", so, fx$final_url, paste(cd$secao, cd$estado_secao), "html:secao Abertos/Encerrados", "oficial", now))
    dl <- pub <- as.Date(NA); obj <- NA_character_
    if (!is.null(det)) {
      dl <- det$prazo; pub <- det$publicacao; obj <- det$objeto
      prov <- c(prov, list(make_provenance("data_limite", dl, cd$url, "at\u00e9 <data> (envio de curr\u00edculo/candidatura)", "regex:prazo textual", "oficial", now)))
    }
    obs <- paste(c(
      if (identical(cd$estado_secao, "abertos")) "Listado em 'Abertos' na p\u00e1gina; estado de inscri\u00e7\u00e3o n\u00e3o assumido sem prazo confirmado no detalhe.",
      if (!is.null(det) && isTRUE(det$prazo_relativo) && is.na(dl)) "Cronograma relativo (T0+n) sem data de publica\u00e7\u00e3o absoluta: prazo n\u00e3o determinado.",
      if (is.null(det)) "Detalhe n\u00e3o consultado/indispon\u00edvel."), collapse = " ")
    recs[[length(recs) + 1L]] <- br_record(
      fonte = sid, entidade = "Ag\u00eancia Espacial Brasileira", nome_fonte = "AEB", titulo = cd$titulo,
      link_origem = fx$final_url, link_detalhe = cd$url,
      link_pdf = if (is_pdf) cd$url else NA_character_,
      descricao = obj, descricao_completa = if (!is.null(det)) det$texto else NA_character_,
      data_publicacao = pub, data_limite = dl, status_oficial = so,
      observacoes = if (nzchar(obs)) obs else NA_character_, provenance = prov,
      detalhe_ok = !is.null(det), now = now, texto_bruto = if (!is.null(det)) det$texto else cd$titulo)
  }
  fin <- br_finalize(dplyr::bind_rows(recs), max_records, rejeitados)
  diag <- make_source_diagnostics(
    if (fin$n_aceitos > 0L) (if (det_fail > 0L) "parcial" else "sucesso") else "vazio_confirmado",
    n_candidatos = nrow(cands), n_aceitos = fin$n_aceitos, n_rejeitados = length(fin$rejeitados %||% rejeitados),
    motivos_rejeicao = fin$rejeitados %||% rejeitados, url_final = fx$final_url, latencia_s = fx$latency,
    truncado = fin$truncado, paginas = 1L + n_det,
    mensagem = sprintf("%d item(ns) de processos seletivos; %d concurso(s) de cargo excluidos; %d detalhe(s), %d falha(s).",
                       fin$n_aceitos, sum(rejeitados == "concurso_cargo"), n_det, det_fail))
  br_result(sid, fin$records, diag, 1L + n_det, fx$final_url)
}
register_collector("aeb", collect_aeb, "AEB: processos seletivos/editais (secoes abertos/encerrados), sem fallback")

# ─── FUNCAP (BR07) ────────────────────────────────────────────────────────────

funcap_is_official_host <- function(url) {
  u <- sub("^https?://", "", tolower(as.character(url %||% "")))
  grepl("(^|\\.)funcap\\.ce\\.gov\\.br($|/)|(^|\\.)ce\\.gov\\.br/funcap($|/)", u)
}

# Plataforma Montenegro: seções "Editais Abertos" (tabela) e "Editais Encerrados" (blocos por ano).
# O DOM é usado (comentários HTML NÃO são conteúdo). Itens sob "Encerrados" => estado oficial encerrado.
parse_funcap_montenegro <- function(html_text, base_url) {
  doc <- br_html(html_text)
  rows_open <- xml2::xml_find_all(doc, "//table[@id='tabela-editais-abertos']//tr[td]")
  open_n <- length(rows_open)
  out <- list()
  blks <- xml2::xml_find_all(doc, "//div[contains(@class,'bloco-ano-edital')]")
  # Ordenar blocos do ano mais recente (ex.: 2026) para o mais antigo (2015)
  anos <- suppressWarnings(as.integer(sub("^bloco-ano-", "", xml2::xml_attr(blks, "id"))))
  if (length(blks) > 1L && any(!is.na(anos))) {
    blks <- blks[order(ifelse(is.na(anos), -1L, anos), decreasing = TRUE)]
  }
  for (blk in blks) {
    ano <- sub("^bloco-ano-", "", xml2::xml_attr(blk, "id"))
    current <- NULL; kind <- NA_character_
    for (tr in xml2::xml_find_all(blk, ".//tr[contains(@class,'linha-titulo-edital') or contains(@class,'linha-cabecalho-edital') or contains(@class,'linha-documento-edital')]")) {
      cls <- xml2::xml_attr(tr, "class")
      if (grepl("linha-titulo-edital", cls)) {
        if (!is.null(current)) out[[length(out) + 1L]] <- current
        current <- list(titulo = .br_ws(xml2::xml_text(tr)), ano = ano, docs = list())
        kind <- NA_character_
      } else if (grepl("linha-cabecalho-edital", cls)) {
        kind <- normalize_text(.br_ws(xml2::xml_text(xml2::xml_find_first(tr, ".//th"))))
      } else if (!is.null(current)) {
        a <- xml2::xml_find_first(tr, ".//a[@href]")
        tds <- .br_ws(xml2::xml_text(xml2::xml_find_all(tr, "./td")))
        dt <- regmatches(paste(tds, collapse = " "), regexpr("\\d{2}/\\d{2}/\\d{4}", paste(tds, collapse = " ")))
        current$docs[[length(current$docs) + 1L]] <- list(
          grupo = kind, nome = sub("^-\\s*", "", tds[[1]] %||% ""),
          url = if (inherits(a, "xml_missing")) NA_character_ else br_abs_url(base_url, xml2::xml_attr(a, "href")),
          data = if (length(dt)) parse_br_date_token(dt) else as.Date(NA))
      }
    }
    if (!is.null(current)) out[[length(out) + 1L]] <- current
  }
  list(abertos_n = open_n, itens = out, titulo_pagina = .br_ws(xml2::xml_text(xml2::xml_find_first(doc, "//title"))))
}

collect_funcap <- function(source_row, max_pages = 1, max_records = 15, use_ai = FALSE, log_path = NULL) {
  sid <- "funcap"
  primary <- br_source_url(source_row, sid)
  alt <- BR_CANONICAL_URLS$funcap_montenegro
  now <- br_now()
  fx <- br_fetch(primary, log_path)
  used <- primary; fallback_note <- NA_character_
  if (!fx$ok) {
    kind <- fx$acq$kind %||% "network_error"
    fallback_note <- sprintf("P\u00e1gina principal indispon\u00edvel (%s: %s); consultada plataforma oficial Montenegro.", kind, fx$acq$reason %||% "")
    if (!is.null(log_path)) log_write(log_path, "WARN", sprintf("[funcap] %s", fallback_note))
    fx2 <- br_fetch(alt, log_path)
    if (!fx2$ok) {
      res <- br_acquisition_failure(sid, fx, primary, log_path)
      res$diagnostics$mensagem <- paste(res$diagnostics$mensagem, "| alternativa Montenegro tambem falhou:", fx2$acq$reason %||% "")
      return(res)
    }
    fx <- fx2; used <- alt
  }
  if (!funcap_is_official_host(fx$final_url)) {
    diag <- make_source_diagnostics("erro_parser", mensagem = sprintf("Host nao vinculado ao dominio oficial funcap.ce.gov.br: %s", fx$final_url),
                                    url_final = fx$final_url)
    return(br_result(sid, br_empty_records(), diag, 1L, fx$final_url))
  }
  pg <- parse_funcap_montenegro(fx$text, fx$final_url)
  if (length(pg$itens) == 0L && pg$abertos_n == 0L) {
    diag <- make_source_diagnostics("erro_parser", mensagem = "Contrato da plataforma FUNCAP nao reconhecido.", url_final = fx$final_url,
                                    latencia_s = fx$latency)
    return(br_result(sid, br_empty_records(), diag, 1L, fx$final_url))
  }
  max_pdf_scan <- min(length(pg$itens), as.integer(max_records %||% 15L))
  recs <- list(); pdf_pages <- 0L
  for (idx in seq_len(min(length(pg$itens), max_pdf_scan * 2L))) {
    it <- pg$itens[[idx]]
    ed <- Filter(function(d) {
      g <- tolower(d$grupo %||% "")
      grepl("edital|chamada", g, perl = TRUE) && !grepl("resultado|lista|homolog|recurso", g, perl = TRUE)
    }, it$docs)
    ed_main <- if (length(ed)) ed[[1]] else NULL
    adendos <- Filter(function(d) grepl("(?i)adendo|errata|retifica|prorroga", d$nome %||% "", perl = TRUE), it$docs)
    pub <- if (!is.null(ed_main)) ed_main$data else as.Date(NA)

    # Extrair prazo dos PDFs do edital e adendos (apenas para os registros mais recentes até max_records)
    dl <- as.Date(NA); ab <- as.Date(NA); fc <- NA; pdf_txt_all <- ""
    sched_docs <- list()
    if (length(recs) < max_pdf_scan) {
      # Adendos ordenados cronologicamente + edital principal primeiro
      to_read <- c(if (!is.null(ed_main)) list(list(url = ed_main$url, nome = ed_main$nome, ret = FALSE, ord = 1L)) else list(),
                   lapply(seq_along(adendos), function(k) list(url = adendos[[k]]$url, nome = adendos[[k]]$nome, ret = TRUE, ord = 1L + k)))
      for (tdoc in to_read) {
        if (is.null(tdoc$url) || is.na(tdoc$url) || !grepl("\\.pdf($|\\?)", tdoc$url, ignore.case = TRUE)) next
        pt <- tryCatch(br_fetch_pdf_text(tdoc$url, log_path), error = function(e) NA_character_)
        pdf_pages <- pdf_pages + 1L
        if (!is.na(pt) && nchar(pt) > 40L) {
          pt_norm <- normalize_lines_ws(pt)
          pdf_txt_all <- collapse_non_empty(pdf_txt_all, pt_norm, sep = "\n")
          ev <- extract_labeled_events(pt_norm)
          # Adendos podem dizer "prorroga ... para o dia 24/11/2025" ou tabela cronograma
          if (!any(ev$etapa == "submissao_fim") && isTRUE(tdoc$ret)) {
            dl_ret <- br_extract_deadline_text(pt_norm)
            if (!is.na(dl_ret)) ev <- rbind(ev, data.frame(etapa = "submissao_fim", data = dl_ret, hora = NA_character_, trecho = "adendo"))
          }
          if (nrow(ev) > 0L) {
            sched_docs[[length(sched_docs) + 1L]] <- list(events = ev, retificado = tdoc$ret, nome = tdoc$url, ordem = tdoc$ord)
          }
        }
      }
      if (length(sched_docs) > 0L) {
        sched <- resolve_schedule(sched_docs, now = now)
        if (!is.na(sched$data_limite)) dl <- parse_date_safe(sched$data_limite)
        if (!is.na(sched$data_abertura)) ab <- parse_date_safe(sched$data_abertura)
      }
      if (is.na(dl) && nzchar(pdf_txt_all)) {
        dl_c <- tryCatch(.extract_deadline_from_cronograma_section(pdf_txt_all), error = function(e) NA_character_)
        if (!is.na(dl_c)) dl <- parse_date_safe(dl_c)
        if (is.na(dl)) {
          ctx_c <- extract_dates_contextual(pdf_txt_all)
          if (length(ctx_c) > 0L) dl <- pick_next_or_latest_deadline(ctx_c)
        }
      }
      if (is.na(dl) && nzchar(pdf_txt_all) && detect_rolling_submission(pdf_txt_all)) fc <- TRUE
    }

    has_res <- any(grepl("(?i)^resultado", vapply(it$docs, function(d) paste(d$grupo %||% "", d$nome %||% ""), character(1)), perl = TRUE))
    st_of <- if (!is.na(dl)) {
      if (dl >= br_today()) "aberto" else "encerrado"
    } else if (isTRUE(fc) && !has_res) {
      "aberto"
    } else {
      "encerrado"
    }
    prov <- list(make_provenance("titulo", it$titulo, fx$final_url, it$titulo, "html:tr.linha-titulo-edital", "oficial", now),
                 make_provenance("status_oficial", st_of, fx$final_url, "Se\u00e7\u00e3o 'Editais Encerrados' / PDF cronograma", "html:div.bloco-ano-edital", "oficial", now),
                 make_provenance("data_publicacao", pub, fx$final_url, if (!is.null(ed_main)) ed_main$nome else NA, "html:tr.linha-documento-edital", "oficial", now))
    if (!is.na(dl)) {
      prov <- c(prov, list(make_provenance("data_limite", dl, if (!is.null(ed_main)) ed_main$url else fx$final_url, "Cronograma PDF/Adendo", "pdf:cronograma", "oficial", now)))
    }
    obs <- paste(c(fallback_note,
                   if (!is.na(dl)) sprintf("Prazo extra\u00eddo do PDF/adendo (%s).", format(dl, "%d/%m/%Y"))
                   else "Prazo n\u00e3o leg\u00edvel em texto (PDF digitalizado ou fluxo cont\u00ednuo).",
                   if (length(adendos)) sprintf("%d adendo(s)/errata(s) considerados.", length(adendos))), collapse = " ")
    recs[[length(recs) + 1L]] <- br_record(
      fonte = sid, entidade = "FUNCAP", nome_fonte = "FUNCAP", titulo = it$titulo,
      link_origem = fx$final_url, link_detalhe = paste0(fx$final_url, "#", sanitize_id(it$titulo)),
      link_pdf = if (!is.null(ed_main)) ed_main$url else NA_character_,
      data_publicacao = pub, data_abertura = ab, data_limite = dl, fluxo_continuo = fc, status_oficial = st_of,
      id_chamada = { cid <- extract_call_id(it$titulo); if (is.na(cid)) NA_character_ else paste(cid, it$ano) },
      observacoes = obs, provenance = prov, tipo_default = "fomento", now = now,
      texto_bruto = collapse_non_empty(it$titulo, paste(vapply(it$docs, function(d) d$nome %||% "", character(1)), collapse = "; "), substr(pdf_txt_all, 1L, 12000L), sep = "\n"))
    if (is.na(extract_call_id(it$titulo)) && !is.null(ed_main) && !is.na(ed_main$url)) {
      recs[[length(recs)]]$id_registro <- stable_opportunity_id(sid, url = ed_main$url)
    }
  }
  fin <- br_finalize(dplyr::bind_rows(recs), max_records)
  diag <- make_source_diagnostics(
    if (fin$n_aceitos > 0L) (if (!is.na(fallback_note)) "parcial" else "sucesso") else "vazio_confirmado",
    n_candidatos = length(pg$itens), n_aceitos = fin$n_aceitos, n_rejeitados = length(pg$itens) - fin$n_aceitos,
    motivos_rejeicao = fin$rejeitados, url_final = fx$final_url, latencia_s = fx$latency, truncado = fin$truncado, paginas = 1L + pdf_pages,
    mensagem = sprintf("%d edital(is) na plataforma Montenegro (se\u00e7\u00e3o Abertos: %d linha(s), %d PDFs lidos); fonte usada: %s%s",
                       fin$n_aceitos, pg$abertos_n, pdf_pages, used, if (!is.na(fallback_note)) paste0(" | ", fallback_note) else ""))
  br_result(sid, fin$records, diag, 1L + pdf_pages, fx$final_url)
}
register_collector("funcap", collect_funcap, "FUNCAP: plataforma oficial de editais (TLS validado; sem bypass)")

# ─── Embrapa (BR06) ───────────────────────────────────────────────────────────

parse_embrapa_listing <- function(html_text, base_url) {
  doc <- br_html(html_text)
  items <- xml2::xml_find_all(doc, "//li[contains(@class,'embp-latest-news_item')]")
  rows <- lapply(items, function(li) {
    a <- xml2::xml_find_first(li, ".//a[@href]")
    if (inherits(a, "xml_missing")) return(NULL)
    dt <- regmatches(.br_ws(xml2::xml_text(xml2::xml_find_first(li, ".//div[contains(@class,'header')]"))),
                     regexpr("\\d{2}/\\d{2}/\\d{4}", .br_ws(xml2::xml_text(xml2::xml_find_first(li, ".//div[contains(@class,'header')]")))))
    tibble::tibble(titulo = .br_ws(xml2::xml_text(a)), url = br_abs_url(base_url, xml2::xml_attr(a, "href")),
                   data_listagem = if (length(dt)) parse_br_date_token(dt) else as.Date(NA))
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(tibble::tibble(titulo = character(), url = character(), data_listagem = as.Date(character())))
  dplyr::bind_rows(rows)
}

collect_embrapa <- function(source_row, max_pages = 1, max_records = 15, use_ai = FALSE, log_path = NULL) {
  sid <- "embrapa"
  url <- br_source_url(source_row, sid)
  now <- br_now()
  fx <- br_fetch(url, log_path)
  if (!fx$ok) return(br_acquisition_failure(sid, fx, url, log_path))
  cands <- parse_embrapa_listing(fx$text, fx$final_url)
  if (nrow(cands) == 0L) {
    diag <- make_source_diagnostics("erro_parser", mensagem = "Contrato da listagem Embrapa nao reconhecido.", url_final = fx$final_url)
    return(br_result(sid, br_empty_records(), diag, 1L, fx$final_url))
  }
  recs <- list()
  for (i in seq_len(nrow(cands))) {
    cd <- cands[i, ]
    recs[[i]] <- br_record(
      fonte = sid, entidade = "Embrapa", nome_fonte = "Embrapa", titulo = cd$titulo, link_origem = fx$final_url,
      link_detalhe = cd$url, data_publicacao = cd$data_listagem, id_chamada = extract_call_id(cd$titulo),
      provenance = list(make_provenance("titulo", cd$titulo, fx$final_url, cd$titulo, "html:li.embp-latest-news_item a", "oficial", now)),
      detalhe_ok = FALSE, now = now, texto_bruto = cd$titulo)
  }
  fin <- br_finalize(dplyr::bind_rows(recs), max_records)
  n_rej <- nrow(cands) - fin$n_aceitos
  diag <- make_source_diagnostics(
    if (fin$n_aceitos > 0L) "sucesso" else "vazio_confirmado",
    n_candidatos = nrow(cands), n_aceitos = fin$n_aceitos, n_rejeitados = n_rej,
    motivos_rejeicao = fin$rejeitados, url_final = fx$final_url, latencia_s = fx$latency, truncado = fin$truncado, paginas = 1L,
    mensagem = sprintf("Pagina oficial lista licitacoes administrativas: %d item(ns) avaliados, %d no escopo de fomento a pesquisa. Nenhuma URL alternativa foi assumida; procurar secao oficial de pesquisa/cooperacao/inovacao.",
                       nrow(cands), fin$n_aceitos))
  br_result(sid, fin$records, diag, 1L, fx$final_url)
}
register_collector("embrapa", collect_embrapa, "Embrapa: editais oficiais; licitacoes de compra sao rejeitadas por tipo/objeto")

# ─── Hubine BNB (BR08) ────────────────────────────────────────────────────────

# Conteúdo principal apenas (#main-content); menus/rodapé/redes sociais não são candidatos.
# Seleção concreta = link para edital/regulamento/chamada (PDF ou página de chamada) com participação possível.
parse_hubine_page <- function(html_text, base_url) {
  doc <- br_html(html_text)
  main <- xml2::xml_find_first(doc, "//*[@id='main-content']")
  nav <- xml2::xml_find_all(doc, "//a[@href]")
  nav_links <- tibble::tibble(
    texto = .br_ws(xml2::xml_text(nav)),
    url = vapply(xml2::xml_attr(nav, "href"), function(h) br_abs_url(base_url, h), character(1)))
  nav_links <- nav_links[!is.na(nav_links$url) & grepl("/hub-de-inovacao/", nav_links$url), , drop = FALSE]
  nav_links <- nav_links[!duplicated(nav_links$url), , drop = FALSE]
  cands <- tibble::tibble(titulo = character(), url = character())
  main_text <- NA_character_
  if (!inherits(main, "xml_missing")) {
    main_text <- .br_ws(xml2::xml_text(main))
    a <- xml2::xml_find_all(main, ".//a[@href]")
    t <- .br_ws(xml2::xml_text(a)); u <- vapply(xml2::xml_attr(a, "href"), function(h) br_abs_url(base_url, h), character(1))
    sel <- !is.na(u) & nzchar(t) &
      (grepl("(?i)\\.pdf($|\\?)", u, perl = TRUE) | grepl("(?i)edital|chamada|regulamento|sele[c\u00e7][a\u00e3]o|inscri", t, perl = TRUE)) &
      !grepl("(?i)instagram|youtube|facebook|linkedin|twitter", u, perl = TRUE)
    cands <- tibble::tibble(titulo = t[sel], url = u[sel])
    cands <- cands[!duplicated(cands$url), , drop = FALSE]
  }
  list(main_found = !inherits(main, "xml_missing"), main_text = main_text, candidatos = cands, links_hub = nav_links)
}

collect_bnb_hubine <- function(source_row, max_pages = 3, max_records = 15, use_ai = FALSE, log_path = NULL) {
  sid <- "bnb_hubine"
  url <- br_source_url(source_row, sid)
  now <- br_now()
  fx <- br_fetch(url, log_path)
  if (!fx$ok) return(br_acquisition_failure(sid, fx, url, log_path))
  top <- parse_hubine_page(fx$text, fx$final_url)
  if (!isTRUE(top$main_found)) {
    diag <- make_source_diagnostics("erro_parser", mensagem = "Contrato do portal BNB nao reconhecido (#main-content ausente).", url_final = fx$final_url)
    return(br_result(sid, br_empty_records(), diag, 1L, fx$final_url))
  }
  # Descobre subpáginas relevantes a partir dos links do hub (sem assumir caminhos antigos)
  rel <- top$links_hub[grepl("(?i)edital|aceleracao|selecao|chamada", top$links_hub$url, perl = TRUE), , drop = FALSE]
  rel <- rel[!grepl("(?i)coworking", rel$url, perl = TRUE), , drop = FALSE]
  pages <- list(list(url = fx$final_url, page = top, fx = fx))
  n_pg <- 1L; fails <- 0L
  for (u in utils::head(rel$url, max(0L, as.integer(max_pages) - 1L))) {
    fp <- br_fetch(u, log_path)
    if (!fp$ok) { fails <- fails + 1L; next }
    n_pg <- n_pg + 1L
    pages[[length(pages) + 1L]] <- list(url = fp$final_url, page = parse_hubine_page(fp$text, fp$final_url), fx = fp)
  }
  recs <- list(); n_cand <- 0L
  for (p in pages) {
    cd <- p$page$candidatos
    n_cand <- n_cand + nrow(cd)
    for (i in seq_len(nrow(cd))) {
      recs[[length(recs) + 1L]] <- br_record(
        fonte = sid, entidade = "Hubine BNB", nome_fonte = "Banco do Nordeste - Hubine", titulo = cd$titulo[[i]],
        link_origem = p$url, link_detalhe = cd$url[[i]],
        link_pdf = if (grepl("\\.pdf", cd$url[[i]], ignore.case = TRUE)) cd$url[[i]] else NA_character_,
        provenance = list(make_provenance("titulo", cd$titulo[[i]], p$url, cd$titulo[[i]], "html:#main-content a", "oficial", now)),
        detalhe_ok = FALSE, now = now, texto_bruto = cd$titulo[[i]])
    }
  }
  fin <- br_finalize(if (length(recs)) dplyr::bind_rows(recs) else NULL, max_records)
  diag <- make_source_diagnostics(
    if (fin$n_aceitos > 0L) (if (fails > 0L) "parcial" else "sucesso") else (if (fails > 0L) "parcial" else "vazio_confirmado"),
    n_candidatos = n_cand, n_aceitos = fin$n_aceitos, n_rejeitados = n_cand - fin$n_aceitos,
    motivos_rejeicao = fin$rejeitados, url_final = fx$final_url, latencia_s = fx$latency, paginas = n_pg,
    mensagem = sprintf("%d pagina(s) do Hubine analisadas (conteudo principal); %d selecao(oes) concreta(s) com documento; %d falha(s) de acesso. Paginas institucionais nao sao persistidas.",
                       n_pg, fin$n_aceitos, fails))
  br_result(sid, fin$records, diag, n_pg, fx$final_url)
}
register_collector("bnb_hubine", collect_bnb_hubine, "Hubine BNB: apenas selecoes concretas com documento; paginas institucionais rejeitadas")

# ─── SECTI Bahia (BR10) ───────────────────────────────────────────────────────

.SECTI_CALL_PAT <- "(?i)(edital|editais|chamada|chamamento|inovatec|sele[cç][aã]o|bahia-faz-ciencia|subven[cç][aã]o|tecnocentro|incubadora)"
.SECTI_EXCL_PAT <- "(?i)(licitac|pregao|preg[aã]o|dispensa-e-inexig|inexigibilidade|transparencia-ativa|agenda|leis-e-decretos|perguntas-frequentes|videocast|prestacao-de-contas|legislacao-inovatec|submissao-de-projetos|fale-conosco|carta-de-servicos|/noticias?/|/eventos?/|quem-e-quem|organograma|relatorio-de-gestao|sobre-a-secti|estrutura|competencias)"
.SECTI_ATTACH_PAT <- "\\.(pdf|docx?|xlsx?|odt|zip|csv|pptx?)($|\\?)"

.secti_root_url <- function(url) {
  u <- sub("/+$", "", trimws(as.character(url %||% "https://www.ba.gov.br/secti")))
  if (!nzchar(u)) return("https://www.ba.gov.br/secti")
  sub("(/secti)(/.*)?$", "\\1", u, perl = TRUE)
}

secti_is_official_host <- function(url) {
  u <- sub("^https?://", "", tolower(as.character(url %||% "")))
  grepl("^(www\\.)?ba\\.gov\\.br/secti($|/)|^(www\\.)?secti\\.ba\\.gov\\.br($|/)", u)
}

.secti_canon_vec <- function(urls) {
  vapply(as.character(urls), canonical_url, character(1), USE.NAMES = FALSE)
}

.secti_clean_candidate_url <- function(base_url, href) {
  u <- br_abs_url(base_url, href)
  if (is.na(u) || !nzchar(u)) return(NA_character_)
  u <- sub("#.*$", "", u)
  if (!secti_is_official_host(u)) return(NA_character_)
  if (grepl("(?i)^https?://(www\\.)?ba\\.gov\\.br/secti/?$", u)) return(NA_character_)
  if (grepl("(?i)/secti/editais/?$", u)) return(NA_character_)
  if (grepl("(?i)/secti/busca($|\\?)", u)) return(NA_character_)
  u
}

parse_secti_search_cards <- function(html_text, page_url) {
  empty <- tibble::tibble(titulo = character(), url = character(), secao = character())
  if (is.null(html_text) || !nzchar(trimws(html_text))) return(empty)
  doc <- br_html(html_text)
  sections <- xml2::xml_find_all(doc, "//section")
  cards <- list()
  if (length(sections) > 0L) {
    for (sec in sections) {
      hd_node <- xml2::xml_find_first(sec, ".//*[self::h2 or self::h3 or self::h4 or self::header][1]")
      hd_txt <- if (inherits(hd_node, "xml_missing")) "" else normalize_text(.br_ws(xml2::xml_text(hd_node)))
      # Exclui blocos editoriais de Notícias, Eventos e Legislação pura
      if (grepl("^(noticias?|eventos?|legislac|servicos?)", hd_txt)) next
      sec_cards <- xml2::xml_find_all(sec, ".//*[contains(@class,'card-search') or contains(@class,'views-row')]")
      if (length(sec_cards) > 0L) cards <- c(cards, as.list(sec_cards))
    }
  } else {
    cards <- as.list(xml2::xml_find_all(doc, "//*[contains(@class,'card-search') or contains(@class,'views-row')]"))
  }
  if (length(cards) == 0L) return(empty)

  rows <- list()
  for (cd in cards) {
    a <- xml2::xml_find_first(cd, ".//a[@href]")
    if (inherits(a, "xml_missing")) next
    u <- .secti_clean_candidate_url(page_url, xml2::xml_attr(a, "href"))
    if (is.na(u) || grepl(.SECTI_ATTACH_PAT, u, ignore.case = TRUE) || grepl(.SECTI_EXCL_PAT, u, perl = TRUE)) next
    t_node <- xml2::xml_find_first(cd, ".//*[self::h2 or self::h3 or self::h4 or contains(@class,'card-title')][1]")
    ttl <- if (!inherits(t_node, "xml_missing")) .br_ws(xml2::xml_text(t_node)) else .br_ws(xml2::xml_text(a))
    if (!nzchar(ttl)) ttl <- .br_ws(xml2::xml_text(cd))
    comb <- paste(ttl, u)
    if (!grepl(.SECTI_CALL_PAT, comb, perl = TRUE)) next
    if (grepl("(?i)(preg[aã]o|licita[cç][aã]o|dispensa|inexigibilidade)", comb, perl = TRUE)) next
    rows[[length(rows) + 1L]] <- tibble::tibble(titulo = ttl, url = u, secao = "busca")
  }
  if (length(rows) == 0L) return(empty)
  out <- dplyr::bind_rows(rows)
  out[!duplicated(.secti_canon_vec(out$url)), , drop = FALSE]
}

parse_secti_listing_links <- function(html_text, page_url, secao = "portal") {
  empty <- tibble::tibble(titulo = character(), url = character(), secao = character())
  if (is.null(html_text) || !nzchar(trimws(html_text))) return(empty)
  doc <- br_html(html_text)
  container <- xml2::xml_find_first(doc, "//div[contains(@class,'region-content')] | //main")
  if (inherits(container, "xml_missing")) container <- xml2::xml_find_first(doc, "//body")
  if (inherits(container, "xml_missing")) return(empty)
  links <- xml2::xml_find_all(container, ".//a[@href]")
  if (length(links) == 0L) return(empty)

  rows <- list()
  for (a in links) {
    u <- .secti_clean_candidate_url(page_url, xml2::xml_attr(a, "href"))
    if (is.na(u) || grepl(.SECTI_ATTACH_PAT, u, ignore.case = TRUE) || grepl(.SECTI_EXCL_PAT, u, perl = TRUE)) next
    ttl <- .br_ws(xml2::xml_text(a))
    comb <- paste(ttl, u)
    if (!grepl(.SECTI_CALL_PAT, comb, perl = TRUE)) next
    if (grepl("(?i)(preg[aã]o|licita[cç][aã]o|dispensa|inexigibilidade)", comb, perl = TRUE)) next
    rows[[length(rows) + 1L]] <- tibble::tibble(titulo = if (nzchar(ttl)) ttl else basename(u), url = u, secao = secao)
  }
  if (length(rows) == 0L) return(empty)
  out <- dplyr::bind_rows(rows)
  out[!duplicated(.secti_canon_vec(out$url)), , drop = FALSE]
}

.secti_pick_best_pdf <- function(pdf_entries) {
  if (length(pdf_entries) == 0L) return(list(best = NA_character_, all = character()))
  urls <- vapply(pdf_entries, `[[`, character(1), "url")
  labels <- vapply(pdf_entries, `[[`, character(1), "label")
  keep <- !duplicated(.secti_canon_vec(urls))
  urls <- urls[keep]; labels <- labels[keep]
  scores <- vapply(seq_along(urls), function(i) {
    txt <- paste(labels[[i]], basename(urls[[i]]))
    sc <- 0L
    if (grepl("(?i)(edital|chamada|chamamento|inovatec)", txt, perl = TRUE)) sc <- sc + 10L
    if (grepl("(?i)(errata|retific|aditivo|extrato|resumo_publicacao)", txt, perl = TRUE)) sc <- sc - 15L
    if (grepl("(?i)(resultado|homologac|relacao|lista|doe_)", txt, perl = TRUE)) sc <- sc - 10L
    if (grepl("(?i)(anexo|roteiro|checklist|passo|manual|decreto|lei)", txt, perl = TRUE)) sc <- sc - 5L
    sc
  }, integer(1))
  list(best = urls[[which.max(scores)]], all = urls)
}

.secti_extract_brl_near <- function(text, pattern) {
  m <- regmatches(text, regexec(pattern, text, perl = TRUE))[[1]]
  if (length(m) < 2L) return(NA_real_)
  val_str <- m[[length(m)]]
  v <- br_parse_brl(val_str)
  if (is.na(v) || v <= 0) NA_real_ else v
}

.secti_pick_description <- function(content_node, title) {
  blocks <- xml2::xml_find_all(content_node, ".//*[self::p or self::li]")
  paras <- character()
  for (b in blocks) {
    t <- .br_ws(xml2::xml_text(b))
    if (!nzchar(t) || nchar(t) < 35L) next
    if (identical(tolower(t), tolower(title))) next
    if (grepl("(?i)^(Copiado para a [aá]rea|Publicado:|Última atualiza|[UÚ]ltima atualiza|RESULTADO\\s|ERRATA\\s|PUBLICA[CÇ][AÃ]O\\s+DA\\s+ERRATA)", t, perl = TRUE)) next
    if (grepl("(?i)CLIQUE\\s+ABAIXO\\s*$", t, perl = TRUE) && nchar(t) < 130L) next
    paras <- c(paras, t)
  }
  paras <- unique(paras)
  if (length(paras) == 0L) return(NA_character_)
  obj_idx <- grep("(?i)(objetivo|objeto|finalidade|visando|benef[ií]cios\\s+financeiros|apoio\\s+financeiro|fomento|subven[cç][aã]o|programa\\s+contribui|sele[cç][aã]o\\s+de)", paras, perl = TRUE)
  chosen <- if (length(obj_idx)) paras[unique(c(obj_idx[[1L]], seq_len(min(2L, length(paras)))))] else head(paras, 2L)
  desc <- paste(chosen, collapse = " ")
  if (nchar(desc) > 650L) paste0(substr(desc, 1L, 647L), "...") else desc
}

parse_secti_detail <- function(html_text, detail_url, now = br_now()) {
  if (is.null(html_text) || !nzchar(trimws(html_text))) {
    return(list(ok = FALSE, reject_reason = "pagina_vazia"))
  }
  doc <- br_html(html_text)
  h1_field <- xml2::xml_find_first(doc, "//h1[contains(@class,'field--name-title')]")
  title <- if (!inherits(h1_field, "xml_missing")) .br_ws(xml2::xml_text(h1_field)) else ""
  if (!nzchar(title)) {
    for (n in xml2::xml_find_all(doc, "//h1")) {
      cand <- .br_ws(xml2::xml_text(n))
      if (nzchar(cand)) { title <- cand; break }
    }
  }
  if (!nzchar(title)) {
    t_node <- xml2::xml_find_first(doc, "//title")
    title <- if (!inherits(t_node, "xml_missing")) sub("\\s*\\|.*$", "", .br_ws(xml2::xml_text(t_node))) else ""
  }

  content_node <- xml2::xml_find_first(doc, "//div[contains(@class,'region-content')] | //main[@id='page-main'] | //main | //article")
  if (inherits(content_node, "xml_missing")) content_node <- xml2::xml_find_first(doc, "//body")
  if (inherits(content_node, "xml_missing")) return(list(ok = FALSE, reject_reason = "sem_conteudo"))

  raw_txt <- .br_ws(xml2::xml_text(content_node))
  raw_txt <- sub("^(?i).*?Copiado para a [aá]rea de transfer[eê]ncia\\s*", "", raw_txt, perl = TRUE)
  if (!nzchar(raw_txt) || nchar(raw_txt) < 80L) {
    return(list(ok = FALSE, reject_reason = "pagina_institucional"))
  }

  # Substitui títulos genéricos ("Editais") apenas se o próprio corpo começar com o título oficial do edital
  if (tolower(normalize_text(title)) %in% c("editais", "chamadas", "chamamentos")) {
    ps <- xml2::xml_find_all(content_node, ".//*[self::strong or self::b or self::h2 or self::h3 or self::p]")
    found_sub <- ""
    for (p in ps) {
      pt <- .br_ws(xml2::xml_text(p))
      if (grepl("(?i)^(EDITAL|CHAMADA)(\\s+DE)?\\s+(CHAMAMENTO|SELE[CÇ][AÃ]O|P[UÚ]BLIC)", pt, perl = TRUE) && nchar(pt) <= 180L) {
        found_sub <- pt; break
      }
    }
    if (!nzchar(found_sub)) {
      m_sub <- regmatches(raw_txt, regexec("(?i)((?:EDITAL|CHAMADA)\\s+DE\\s+(?:CHAMAMENTO|SELE[CÇ][AÃ]O|P[UÚ]BLICO)[^.\\n]{0,80}?[0-9]{1,4}/[0-9]{4})", substr(raw_txt, 1L, 500L), perl = TRUE))[[1]]
      if (length(m_sub) >= 2L) found_sub <- .br_ws(m_sub[[2L]])
    }
    if (nzchar(found_sub)) title <- found_sub
  }
  if (!nzchar(title)) return(list(ok = FALSE, reject_reason = "sem_titulo"))

  head_txt <- substr(raw_txt, 1L, 800L)
  ac <- classify_acquisition(title, head_txt)
  if (identical(ac, "compra_comum") ||
      grepl("(?i)(preg[aã]o|licita[cç][aã]o|dispensa de licita|inexigibilidade|registro de pre[cç]os|audi[eê]ncia p[uú]blica|consulta p[uú]blica)", title, perl = TRUE)) {
    return(list(ok = FALSE, reject_reason = "compra_comum"))
  }

  if (!grepl("(?i)(edital|chamada|chamamento|inovatec|subven[cç][aã]o|incentivo\\s+[aà]\\s+inova[cç][aã]o|benef[ií]cios?\\s+financeiros?|sele[cç][aã]o|fomento)",
             paste(title, substr(raw_txt, 1L, 2500L)), perl = TRUE)) {
    return(list(ok = FALSE, reject_reason = "pagina_institucional"))
  }

  # Extrai links de PDF com unwrap de SafeLinks via br_abs_url
  pdf_entries <- list()
  for (a in xml2::xml_find_all(content_node, ".//a[@href]")) {
    u <- br_abs_url(detail_url, xml2::xml_attr(a, "href"))
    if (!is.na(u) && grepl("\\.pdf($|\\?)", u, ignore.case = TRUE)) {
      pdf_entries[[length(pdf_entries) + 1L]] <- list(url = u, label = .br_ws(xml2::xml_text(a)))
    }
  }
  pdfs <- .secti_pick_best_pdf(pdf_entries)

  # Linhas de cronograma (<tr> e <p>/<li>) preservando separação entre fases
  line_nodes <- xml2::xml_find_all(content_node, ".//*[self::tr or self::p or self::li]")
  lines_txt <- unique(.br_ws(xml2::xml_text(line_nodes)))
  lines_txt <- lines_txt[nzchar(lines_txt)]

  # Prazo final: prioriza linha explícita de término/encerramento de envio de propostas (max entre original e erratas)
  dl_dates <- as.Date(character())
  pat_dl <- "(?i)(t[eé]rmino\\s+do\\s+prazo.*?(envio|submiss|proposta|inscri)|prazo\\s+(final|limite)\\s+para\\s+(envio|submiss|proposta|inscri)|encerramento\\s+das\\s+inscri|data\\s+limite\\s+(para\\s+)?(envio|submiss|inscri|proposta)|recebimento\\s+das\\s+propostas.*?at[eé]|inscri[cç][õo]es?\\s*(abertas?)?\\s*(de\\s+.*?)?at[eé])"
  for (ln in lines_txt) {
    if (!grepl(pat_dl, ln, perl = TRUE)) next
    if (grepl("(?i)resultado|recurso|impugna[cç][aã]o|parecer|julgamento|etapa\\s+[ii123]+", ln, perl = TRUE)) next
    ms <- regmatches(ln, gregexpr("\\d{2}/\\d{2}/\\d{4}", ln, perl = TRUE))[[1]]
    if (length(ms)) {
      ds <- parse_br_date_token(ms[[length(ms)]])
      if (!is.na(ds)) dl_dates <- c(dl_dates, ds)
    }
  }
  data_limite <- if (length(dl_dates)) max(dl_dates) else br_extract_deadline_text(raw_txt)

  # Data de publicação: prefere "Lançamento/Publicação do Edital" no cronograma; fallback "Publicado: dd/mm/yyyy"
  pub_dates <- as.Date(character())
  for (ln in lines_txt) {
    if (grepl("(?i)(lan[cç]amento\\s+do\\s+edital|publica[cç][aã]o\\s+do\\s+edital)", ln, perl = TRUE)) {
      ms <- regmatches(ln, gregexpr("\\d{2}/\\d{2}/\\d{4}", ln, perl = TRUE))[[1]]
      if (length(ms)) {
        ds <- parse_br_date_token(ms[[1L]])
        if (!is.na(ds)) pub_dates <- c(pub_dates, ds)
      }
    }
  }
  data_publicacao <- if (length(pub_dates)) min(pub_dates) else {
    m_pub <- regmatches(raw_txt, regexec("(?i)Publicado:\\s*(\\d{2}/\\d{2}/\\d{4})", raw_txt, perl = TRUE))[[1]]
    if (length(m_pub) == 2L) parse_br_date_token(m_pub[[2L]]) else extract_publication_date(raw_txt)
  }

  # Data de abertura
  ab_dates <- as.Date(character())
  for (ln in lines_txt) {
    if (grepl("(?i)(in[ií]cio\\s+do\\s+prazo\\s+para\\s+envio|abertura\\s+das\\s+inscri[cç][õo]es|in[ií]cio\\s+das\\s+submiss[õo]es)", ln, perl = TRUE)) {
      ms <- regmatches(ln, gregexpr("\\d{2}/\\d{2}/\\d{4}", ln, perl = TRUE))[[1]]
      if (length(ms)) {
        ds <- parse_br_date_token(ms[[1L]])
        if (!is.na(ds)) ab_dates <- c(ab_dates, ds)
      }
    }
  }
  data_abertura <- if (length(ab_dates)) min(ab_dates) else as.Date(NA)

  fluxo_cont <- grepl("(?i)(fluxo\\s+cont[ií]nuo|submiss[aã]o\\s+cont[ií]nua|a\\s+qualquer\\s+tempo)", raw_txt, perl = TRUE)

  # Valores financeiros (somente explícitos no texto)
  valor_total <- .secti_extract_brl_near(
    raw_txt,
    "(?i)(?:valor\\s+total|recursos?\\s+globais?|montante\\s+(?:global|total)|recurso\\s+financeiro\\s+total)\\s*(?:disponibilizado|de|[eé]|:)?\\s*(R\\$\\s*[0-9]{1,3}(?:\\.[0-9]{3})*(?:,[0-9]{2})?)"
  )
  valor_teto <- .secti_extract_brl_near(
    raw_txt,
    "(?i)(?:valor\\s+(?:m[aá]ximo|limite|teto)(?:\\s+(?:de|at[eé]))*|\\b(?:teto|limite\\s+m[aá]ximo)(?:\\s+(?:de|at[eé]))+|at[eé]\\s+o\\s+limite\\s+de|benef[ií]cios?\\s+(?:financeiros?\\s+)?(?:de\\s+)?at[eé]|por\\s+projeto.{0,30}?at[eé]|subven[cç][aã]o.{0,25}?at[eé])\\s*:?\\s*(R\\$\\s*[0-9]{1,3}(?:\\.[0-9]{3})*(?:,[0-9]{2})?)"
  )
  moeda <- if (!is.na(valor_total) || !is.na(valor_teto)) "BRL" else NA_character_

  status_oficial <- if (!is.na(data_limite)) {
    if (data_limite < br_today()) "encerrado" else "aberto"
  } else if (fluxo_cont) {
    "aberto"
  } else if (grepl("(?i)(^|\\s)(resultado(\\s+final|\\s+da\\s+chamada)?|homologa[cç][aã]o|chamada\\s+encerrada|inscri[cç][õo]es\\s+encerradas)", head_txt, perl = TRUE)) {
    "encerrado"
  } else {
    NA_character_
  }

  modalidade <- if (grepl("(?i)(subven[cç][aã]o|benef[ií]cio\\s+financeiro|incentivo\\s+[aà]\\s+inova[cç][aã]o|lei\\s+n[ºo°.]*\\s*9\\.833)", raw_txt, perl = TRUE)) {
    "Incentivo Financeiro / Subvenção à Inovação"
  } else if (grepl("(?i)(termo\\s+de\\s+colabora[cç][aã]o|mrosc)", raw_txt, perl = TRUE)) {
    "Termo de Colaboração (MROSC)"
  } else if (grepl("(?i)(incuba[cç][aã]o|parque\\s+tecnol[oó]gico|tecnocentro)", raw_txt, perl = TRUE)) {
    "Incubação / Ambiente de Inovação"
  } else {
    NA_character_
  }

  publico_alvo <- if (grepl("(?i)(entidades?\\s+p[uú]blicas?\\s+e\\s+privadas?|empresas?\\s+de\\s+base\\s+tecnol[oó]gica|organiza[cç][aã]o\\s+da\\s+sociedade\\s+civil)", raw_txt, perl = TRUE)) {
    m_pa <- regmatches(raw_txt, regexec("(?i)(entidades?\\s+p[uú]blicas?\\s+e\\s+privadas?[^.;]{0,60}|empresas?\\s+de\\s+base\\s+tecnol[oó]gica[^.;]{0,60}|organiza[cç][õo]es?\\s+da\\s+sociedade\\s+civil[^.;]{0,40})", raw_txt, perl = TRUE))[[1]]
    if (length(m_pa) >= 2L) .br_ws(m_pa[[2L]]) else NA_character_
  } else {
    NA_character_
  }

  descricao <- .secti_pick_description(content_node, title)
  descricao_completa <- if (nchar(raw_txt) > 2000L) paste0(substr(raw_txt, 1L, 1997L), "...") else raw_txt
  id_chamada <- extract_call_id(title)
  if (is.na(id_chamada)) {
    m_id <- regmatches(title, regexec("(?i)(edital|chamada|chamamento).*?(?:n[ºo°.]*\\s*)?([0-9]{1,4})\\s*/\\s*(20[0-9]{2})", title, perl = TRUE))[[1]]
    if (length(m_id) == 4L) {
      id_chamada <- sprintf("%s-%s/%s", toupper(normalize_text(m_id[[2L]])), m_id[[3L]], m_id[[4L]])
    }
  }

  obs_parts <- character()
  if (length(pdfs$all) > 1L) obs_parts <- c(obs_parts, sprintf("%d PDF(s) oficial(is) na pagina.", length(pdfs$all)))
  if (fluxo_cont && is.na(data_limite)) obs_parts <- c(obs_parts, "Programa estadual em fluxo continuo sem prazo unico de encerramento.")

  list(
    ok = TRUE,
    titulo = title,
    id_chamada = id_chamada,
    link_pdf = pdfs$best,
    descricao = descricao,
    descricao_completa = descricao_completa,
    modalidade = modalidade,
    publico_alvo = publico_alvo,
    valor_total = valor_total,
    valor_teto = valor_teto,
    moeda = moeda,
    data_publicacao = data_publicacao,
    data_abertura = data_abertura,
    data_limite = data_limite,
    fluxo_continuo = if (fluxo_cont) TRUE else NA,
    status_oficial = status_oficial,
    observacoes = if (length(obs_parts)) paste(obs_parts, collapse = " ") else NA_character_,
    texto_bruto = raw_txt,
    now = now
  )
}

collect_secti_bahia <- function(source_row, max_pages = 1, max_records = 15, use_ai = FALSE, log_path = NULL) {
  sid <- "secti_bahia"
  url <- br_source_url(source_row, sid)
  now <- br_now()
  fx <- br_fetch(url, log_path)
  if (!fx$ok) return(br_acquisition_failure(sid, fx, url, log_path))

  if (!secti_is_official_host(fx$final_url)) {
    diag <- make_source_diagnostics("erro_parser",
                                    mensagem = sprintf("Host nao vinculado ao dominio oficial ba.gov.br/secti: %s", fx$final_url),
                                    url_final = fx$final_url, http_status = fx$http_status %||% 200L, latencia_s = fx$latency)
    return(br_result(sid, br_empty_records(), diag, 1L, fx$final_url))
  }

  root <- .secti_root_url(fx$final_url)
  n_pages_fetched <- 1L
  cand_frames <- list(parse_secti_listing_links(fx$text, fx$final_url, secao = "home"))

  # Endpoints oficiais de descoberta do portal Drupal SECTI-BA
  listing_endpoints <- list(
    list(url = paste0(root, "/transparencia-ativa"), parser = "links", secao = "transparencia"),
    list(url = paste0(root, "/editais"), parser = "links", secao = "editais"),
    list(url = paste0(root, "/busca?search_api_fulltext=chamamento"), parser = "search", secao = "busca_chamamento"),
    list(url = paste0(root, "/busca?search_api_fulltext=edital"), parser = "search", secao = "busca_edital")
  )
  for (ep in listing_endpoints) {
    fe <- br_fetch(ep$url, log_path)
    n_pages_fetched <- n_pages_fetched + 1L
    if (!fe$ok) next
    parsed <- if (identical(ep$parser, "search")) {
      parse_secti_search_cards(fe$text, fe$final_url)
    } else {
      parse_secti_listing_links(fe$text, fe$final_url, secao = ep$secao)
    }
    if (nrow(parsed) > 0L) cand_frames[[length(cand_frames) + 1L]] <- parsed
  }

  cands <- dplyr::bind_rows(cand_frames)
  if (nrow(cands) > 0L) {
    cands <- cands[!duplicated(.secti_canon_vec(cands$url)), , drop = FALSE]
    # Prioriza editais/chamamentos recentes e o programa INOVATEC antes de selecoes historicas
    prio <- ifelse(grepl("202[5-9]|edital-de-chamamento|inovatec", cands$url, ignore.case = TRUE), 1L,
            ifelse(grepl("edital|chamada", cands$url, ignore.case = TRUE), 2L, 3L))
    cands <- cands[order(prio), , drop = FALSE]
  }

  if (nrow(cands) == 0L) {
    diag <- make_source_diagnostics("vazio_confirmado", n_candidatos = 0L, n_aceitos = 0L,
                                    http_status = fx$http_status %||% 200L, url_final = fx$final_url,
                                    latencia_s = fx$latency, paginas = n_pages_fetched,
                                    mensagem = "Nenhuma chamada publica ou edital ativo/listado no portal SECTI Bahia.")
    return(br_result(sid, br_empty_records(), diag, n_pages_fetched, fx$final_url))
  }

  max_det <- max(1L, min(as.integer(max_records %||% 15L), 15L))
  recs <- list(); rejeitados <- character(); n_det <- 0L; det_fail <- 0L

  for (i in seq_len(min(nrow(cands), max_det))) {
    cd <- cands[i, ]
    n_det <- n_det + 1L
    n_pages_fetched <- n_pages_fetched + 1L
    fd <- br_fetch(cd$url, log_path)
    if (!fd$ok) {
      det_fail <- det_fail + 1L
      rejeitados <- c(rejeitados, "detalhe_indisponivel")
      next
    }
    det <- parse_secti_detail(fd$text, fd$final_url, now = now)
    if (!isTRUE(det$ok)) {
      rejeitados <- c(rejeitados, det$reject_reason %||% "rejeitado")
      next
    }
    if (is.na(det$data_limite) && !isTRUE(det$fluxo_continuo) && !is.na(det$link_pdf) && nzchar(det$link_pdf)) {
      pt <- tryCatch(br_fetch_pdf_text(det$link_pdf, log_path), error = function(e) NA_character_)
      if (!is.na(pt) && nchar(pt) > 40L) {
        pt_norm <- normalize_lines_ws(pt)
        dl_pdf <- extract_submission_deadline_strict(pt_norm)
        if (is.na(dl_pdf) && exists(".extract_deadline_from_cronograma_section", mode = "function")) {
          c_str <- tryCatch(.extract_deadline_from_cronograma_section(pt_norm), error = function(e) NA_character_)
          if (!is.na(c_str)) dl_pdf <- parse_date_safe(c_str)
        }
        if (is.na(dl_pdf)) {
          ctx_pdf <- extract_dates_contextual(pt_norm)
          if (length(ctx_pdf) > 0L) dl_pdf <- pick_next_or_latest_deadline(ctx_pdf)
        }
        if (!is.na(dl_pdf)) {
          det$data_limite <- dl_pdf
          det$status_oficial <- if (dl_pdf < br_today()) "encerrado" else "aberto"
        } else if (detect_rolling_submission(pt_norm)) {
          det$fluxo_continuo <- TRUE
          det$status_oficial <- "aberto"
        }
      }
    }

    prov <- list(
      make_provenance("titulo", det$titulo, fd$final_url, det$titulo, "html:h1.field--name-title", "oficial", now),
      make_provenance("link_pdf", det$link_pdf, fd$final_url, det$link_pdf, "html:a[href$='.pdf']", "oficial", now),
      make_provenance("data_publicacao", det$data_publicacao, fd$final_url, as.character(det$data_publicacao), "html:cronograma/publicado", "oficial", now),
      make_provenance("data_limite", det$data_limite, fd$final_url, as.character(det$data_limite), "html:cronograma envio proposta", "oficial", now),
      make_provenance("valor_teto", det$valor_teto, fd$final_url, as.character(det$valor_teto), "regex:brl", "oficial", now),
      make_provenance("status_oficial", det$status_oficial, fd$final_url, det$status_oficial, "html:cronograma/status", "oficial", now)
    )

    recs[[length(recs) + 1L]] <- br_record(
      fonte = sid,
      entidade = "Secretaria de Ci\u00eancia, Tecnologia e Inova\u00e7\u00e3o da Bahia",
      nome_fonte = "SECTI-BA",
      titulo = det$titulo,
      link_origem = fx$final_url,
      link_detalhe = fd$final_url,
      link_pdf = det$link_pdf,
      descricao = det$descricao,
      descricao_completa = det$descricao_completa,
      tipo_oportunidade = "edital",
      modalidade = det$modalidade,
      publico_alvo = det$publico_alvo,
      valor_total = det$valor_total,
      valor_teto = det$valor_teto,
      moeda = det$moeda,
      data_publicacao = det$data_publicacao,
      data_abertura = det$data_abertura,
      data_limite = det$data_limite,
      status_oficial = det$status_oficial,
      fluxo_continuo = det$fluxo_continuo,
      id_chamada = det$id_chamada,
      observacoes = det$observacoes,
      texto_bruto = det$texto_bruto,
      pagina = 1L,
      provenance = prov,
      detalhe_ok = TRUE,
      now = now
    )
  }

  raw_df <- if (length(recs) > 0L) dplyr::bind_rows(recs) else br_empty_records()
  fin <- br_finalize(raw_df, max_records, rejeitados)
  all_rej <- fin$rejeitados %||% rejeitados
  state <- if (fin$n_aceitos > 0L) {
    if (det_fail > 0L) "parcial" else "sucesso"
  } else {
    "vazio_confirmado"
  }
  diag <- make_source_diagnostics(
    state,
    n_candidatos = nrow(cands),
    n_aceitos = fin$n_aceitos,
    n_rejeitados = length(all_rej),
    motivos_rejeicao = all_rej,
    http_status = fx$http_status %||% 200L,
    url_final = fx$final_url,
    latencia_s = fx$latency,
    truncado = fin$truncado,
    paginas = n_pages_fetched,
    mensagem = sprintf("SECTI-BA: %d candidato(s), %d detalhe(s) consultado(s), %d aceito(s), %d falha(s).",
                       nrow(cands), n_det, fin$n_aceitos, det_fail)
  )
  br_result(sid, fin$records, diag, n_pages_fetched, fx$final_url)
}
register_collector("secti_bahia", collect_secti_bahia, "SECTI Bahia: editais e chamamentos de CT&I e INOVATEC em www.ba.gov.br/secti/")
