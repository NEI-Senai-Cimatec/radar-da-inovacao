# ─── Semântica e extração determinística de prazos ───────────────────────────
# Camada 1/2/4: distingue prazo definido de ausência legítima (fluxo contínuo,
# previsão, recorrente, não informado, não aplicável) e de falha de extração.

prazo_status_levels <- function() {
  c(
    "definido", "fluxo_continuo", "previsao", "recorrente",
    "nao_informado", "nao_aplicavel", "nao_identificado", "revisar"
  )
}

normalize_prazo_status <- function(x) {
  vals <- tolower(trimws(as.character(x %||% "")))
  vals[is.na(vals)] <- ""
  vals[vals == "definido_suspeito"] <- "revisar"
  vals[vals == "continuo"] <- "fluxo_continuo"
  vals[vals == "previsto"] <- "previsao"
  vals[vals == "nao_informada"] <- "nao_informado"
  vals[vals == "nao_aplicavel"] <- "nao_aplicavel"
  vals[!(vals %in% prazo_status_levels()) & nzchar(vals)] <- "nao_identificado"
  vals[!nzchar(vals)] <- NA_character_
  vals
}

prazo_status_label <- function(x) {
  x <- normalize_prazo_status(x)
  labels <- c(
    definido = "Definido",
    fluxo_continuo = "Fluxo contínuo",
    previsao = "Previsão",
    recorrente = "Recorrente",
    nao_informado = "Não informado",
    nao_aplicavel = "Não aplicável",
    nao_identificado = "Não identificado",
    revisar = "A revisar"
  )
  out <- unname(labels[x])
  out[is.na(out)] <- "Não identificado"
  out
}

format_deadline_display <- function(data_limite = NA, prazo_status = NA) {
  n <- max(length(data_limite), length(prazo_status), 1L)
  dl <- rep_len(parse_date_safe(data_limite), n)
  ps <- rep_len(normalize_prazo_status(prazo_status), n)
  vapply(seq_len(n), function(i) {
    if (!is.na(dl[[i]])) return(format(dl[[i]], "%d/%m/%Y"))
    st <- ps[[i]]
    if (is.na(st)) st <- "nao_identificado"
    switch(
      st,
      fluxo_continuo = "Fluxo contínuo",
      previsao = "Previsão",
      recorrente = "Recorrente",
      nao_informado = "Não informado",
      nao_aplicavel = "Não aplicável",
      revisar = "A revisar",
      "-"
    )
  }, character(1))
}

.empty_deadline_info <- function(status = "nao_identificado") {
  list(
    data_limite = NA_character_,
    prazo_status = status,
    prazo_origem = NA_character_,
    prazo_evidencia = NA_character_,
    prazo_regra = NA_character_
  )
}

.month_num_lookup <- function(name) {
  key <- normalize_text(name %||% "")
  key <- gsub("\\.", "", key)
  map <- c(
    janeiro = "01", fevereiro = "02", marco = "03", abril = "04", maio = "05", junho = "06",
    julho = "07", agosto = "08", setembro = "09", outubro = "10", novembro = "11", dezembro = "12",
    jan = "01", fev = "02", mar = "03", abr = "04", mai = "05", jun = "06",
    jul = "07", ago = "08", set = "09", out = "10", nov = "11", dez = "12",
    january = "01", february = "02", march = "03", april = "04", may = "05", june = "06",
    july = "07", august = "08", september = "09", sept = "09", october = "10", oct = "10",
    november = "11", december = "12", dec = "12"
  )
  if (!nzchar(key) || !(key %in% names(map))) return(NA_character_)
  unname(map[[key]])
}

.month_token_re <- paste0(
  "(?:janeiro|fevereiro|mar[cç]o|abril|maio|junho|julho|agosto|setembro|outubro|novembro|dezembro|",
  "jan|fev|mar|abr|mai|jun|jul|ago|set|out|nov|dez|",
  "january|february|march|april|may|june|july|august|september|sept|october|oct|november|december|dec)"
)

.deadline_evidence_snippet <- function(txt, start = 1L, end = nchar(txt), max_chars = 280L) {
  if (is.null(txt) || !nzchar(txt)) return(NA_character_)
  s <- max(1L, as.integer(start))
  e <- min(nchar(txt), as.integer(end))
  if (e < s) return(NA_character_)
  out <- normalize_ws(substr(txt, s, e))
  if (nchar(out) > max_chars) out <- paste0(substr(out, 1L, max_chars - 1L), "…")
  if (!nzchar(out)) NA_character_ else out
}

.detect_forecasted <- function(txt) {
  ascii <- normalize_text(txt)
  grepl("forecasted\\s+(opportunity|application\\s+due\\s+date)|data\\s+prevista|previsao\\s+(de\\s+)?prazo", ascii, perl = TRUE)
}

.has_explicit_closing_label <- function(txt) {
  ascii <- normalize_text(txt)
  grepl("\\b(closing\\s+date|close\\s+date|closing|encerramento|prazo\\s+final|data\\s+limite)\\b", ascii, perl = TRUE)
}

.detect_continuous <- function(txt) {
  ascii <- normalize_text(txt)
  patterns <- c(
    "fluxo\\s+continuo",
    "em\\s+fluxo\\s+continuo",
    "propostas\\s+.*recebidas\\s+.*fluxo\\s+continuo",
    "accepted\\s+(at\\s+)?any\\s+time",
    "submitted\\s+(online\\s+)?at\\s+any\\s+time",
    "may\\s+be\\s+submitted\\s+at\\s+any\\s+time",
    "at\\s+any\\s+time",
    "no\\s+(fixed\\s+|closing\\s+|submission\\s+|application\\s+)?deadlines?",
    "no\\s+closing\\s+dates?",
    "without\\s+a\\s+(fixed\\s+)?deadline",
    "ongoing\\s+procedure",
    "accepted\\s+continuously",
    "continuous\\s+basis",
    "rolling\\s+(basis|deadline|admission)",
    "propostas\\s+aceitas\\s+a\\s+qualquer\\s+momento",
    "candidaturas\\s+.*fluxo\\s+continuo"
  )
  for (p in patterns) {
    if (grepl(p, ascii, perl = TRUE, ignore.case = TRUE)) return(TRUE)
  }
  FALSE
}

.continuous_evidence <- function(txt) {
  if (!nzchar(txt)) return(NA_character_)
  ascii <- normalize_text(txt)
  pats <- c(
    "fluxo\\s+continuo", "at\\s+any\\s+time", "no\\s+(fixed\\s+|closing\\s+|submission\\s+|application\\s+)?deadlines?",
    "no\\s+closing\\s+dates?", "ongoing\\s+procedure", "accepted\\s+continuously",
    "rolling\\s+(basis|deadline|admission)"
  )
  for (p in pats) {
    m <- regexpr(p, txt, ignore.case = TRUE, perl = TRUE)
    # regexpr em texto original pode falhar com acentos normalizados; usa fallback
    if (m[[1]] > 0) {
      return(.deadline_evidence_snippet(txt, max(1L, m[[1]] - 100L), m[[1]] + attr(m, "match.length") + 160L))
    }
  }
  # fallback: procura em ascii e devolve início do texto normalizado
  m2 <- regexpr(pats[1], ascii, perl = TRUE)
  if (m2[[1]] > 0) return(.deadline_evidence_snippet(txt, 1L, min(nchar(txt), 240L)))
  .deadline_evidence_snippet(txt, 1L, min(nchar(txt), 240L))
}

extract_recurring_deadline <- function(text, today = NULL) {
  txt <- normalize_ws(text %||% "")
  if (!nzchar(txt)) return(.empty_deadline_info())
  hoje <- if (!is.null(today)) as.Date(today) else status_today()

  # Quebra em frases mantendo também linhas sem pontuação.
  sentences <- unlist(strsplit(txt, "(?<=[.!?])\\s+|\\n+", perl = TRUE), use.names = FALSE)
  if (length(sentences) == 0L) sentences <- txt

  for (s in sentences) {
    s_norm <- normalize_ws(s)
    s_ascii <- normalize_text(s_norm)
    if (!nzchar(s_ascii)) next
    has_closing <- grepl("\\bclosing\\s+dates?\\b|\\bdeadlines?\\b|\\bprazos?\\b", s_ascii, perl = TRUE)
    has_periodic <- grepl("\\beach\\s+year\\b|\\bevery\\s+year\\b|\\bannual(ly)?\\b|\\bof\\s+each\\s+year\\b|\\banual(mente)?\\b|\\bcada\\s+ano\\b|\\btodos\\s+os\\s+anos\\b", s_ascii, perl = TRUE)
    plural_closing_dates <- grepl("\\bclosing\\s+dates\\b", s_ascii, perl = TRUE)
    if (!has_closing) next
    if (!(has_periodic || plural_closing_dates)) next

    rx <- sprintf("(?i)\\b(\\d{1,2})\\s+(?:de\\s+)?(%s)\\b", .month_token_re)
    ms <- gregexpr(rx, s_norm, perl = TRUE)[[1]]
    if (length(ms) == 0L || ms[[1]] < 0L) next
    pieces <- regmatches(s_norm, list(ms))[[1L]]
    if (length(pieces) == 0L) next

    candidates <- as.Date(character())
    for (piece in pieces) {
      mm <- regmatches(piece, regexec(rx, piece, ignore.case = TRUE, perl = TRUE))[[1]]
      if (length(mm) < 3L) next
      day <- suppressWarnings(as.integer(mm[[2]]))
      mo <- .month_num_lookup(mm[[3]])
      if (is.na(day) || is.na(mo)) next
      for (yr in c(as.integer(format(hoje, "%Y")), as.integer(format(hoje, "%Y")) + 1L)) {
        d <- tryCatch(as.Date(sprintf("%04d-%s-%02d", yr, mo, day)), error = function(e) as.Date(NA))
        if (!is.na(d)) {
          if (d >= hoje) {
            candidates <- c(candidates, d)
            break
          }
        }
      }
    }
    if (length(candidates) == 0L) next
    next_date <- min(candidates, na.rm = TRUE)
    return(list(
      data_limite = as.character(next_date),
      prazo_status = "recorrente",
      prazo_origem = NA_character_,
      prazo_evidencia = .deadline_evidence_snippet(s_norm, 1L, nchar(s_norm)),
      prazo_regra = .deadline_evidence_snippet(s_norm, 1L, nchar(s_norm))
    ))
  }
  .empty_deadline_info()
}

.extract_explicit_deadline <- function(txt, hoje) {
  if (!nzchar(txt)) return(.empty_deadline_info())
  # Rótulos fortes seguidos de data (prioridade sobre datas soltas).
  label_patterns <- c(
    "closing\\s+date\\s*[:\\-–]?\\s*",
    "close\\s+date\\s*[:\\-–]?\\s*",
    "closing\\s*[:\\-–]\\s*",
    "deadline\\s+(?:date|for\\s+[^:]{0,60})?\\s*[:\\-–]?\\s*",
    "due\\s+date\\s*[:\\-–]?\\s*",
    "due\\s+by\\s+",
    "apply\\s+by\\s+",
    "prazo(?:\\s+final|\\s+limite)?(?:\\s+para\\s+[^:]{0,60})?\\s*[:\\-–]?\\s*(?:até|ate)?\\s*",
    "data\\s+limite\\s*[:\\-–]?\\s*",
    "encerramento\\s*[:\\-–]?\\s*",
    "submiss[aã]o\\s*(?:de\\s+[^:]{0,60})?\\s*[:\\-–]?\\s*(?:até|ate)?\\s*"
  )
  for (pat in label_patterns) {
    m <- regexpr(pat, txt, ignore.case = TRUE, perl = TRUE)
    if (m[[1]] <= 0L) next
    start_pos <- m[[1]]
    match_len <- attr(m, "match.length") %||% nchar(pat)
    if (is.na(match_len) || match_len < 0L) match_len <- nchar(pat)
    # Evita capturar "forecasted application due date" como prazo definido.
    before <- substr(txt, max(1L, start_pos - 40L), start_pos - 1L)
    if (grepl("forecasted", before, ignore.case = TRUE)) next
    tail_txt <- substr(txt, start_pos, min(nchar(txt), start_pos + 180L))
    # Interrompe no fim do rótulo para procurar a data próxima
    date_txt <- substr(tail_txt, match_len + 1L, nchar(tail_txt))
    dates <- extract_dates_from_text(date_txt)
    dates <- dates[!is.na(dates)]
    if (length(dates) == 0L) next
    # Prioriza a data mais próxima do rótulo (primeira no texto), salvo intervalo
    # com duas datas: se houver "a"/"to"/"-" entre elas, retorna a mais tardia.
    d <- if (length(dates) == 1L) dates[[1]] else {
      first_date <- dates[[1]]
      between <- substr(date_txt, 1L, min(nchar(date_txt), 100L))
      interval <- grepl("\\b(a|to|até|ate|until)\\b", normalize_text(between), perl = TRUE)
      if (isTRUE(interval)) max(dates, na.rm = TRUE) else dates[[1]]
    }
    if (is.na(d)) next
    if (d < hoje - 730 || d > hoje + 730) next
    ev <- .deadline_evidence_snippet(txt, max(1L, start_pos - 40L), min(nchar(txt), start_pos + 180L))
    return(list(
      data_limite = as.character(d),
      prazo_status = "definido",
      prazo_origem = NA_character_,
      prazo_evidencia = ev,
      prazo_regra = NA_character_
    ))
  }
  .empty_deadline_info()
}

.extract_contextual_deadline <- function(txt, hoje, keywords) {
  if (!nzchar(txt)) return(.empty_deadline_info())
  ascii_txt <- tolower(txt)
  best <- NULL
  for (kw in keywords) {
    pat <- paste0("\\b", kw)
    ms <- gregexpr(pat, txt, ignore.case = TRUE, perl = TRUE)[[1]]
    if (length(ms) == 0L || ms[[1]] < 0L) next
    for (pos in ms) {
      if (is.na(pos) || pos <= 0L) next
      before <- substr(txt, max(1L, pos - 90L), max(1L, pos - 1L))
      # Ignora datas de rodapé/atualização/publicação/arquivamento.
      if (grepl("(?i)(última\\s+atualização|ultima\\s+atualizacao|last\\s+updated|posted\\s+date|archive\\s+date|data\\s+de\\s+publicação|data\\s+de\\s+publicacao|publication\\s+date|published\\s+on)", before, perl = TRUE)) {
        next
      }
      start <- max(1L, pos - 170L)
      end <- min(nchar(txt), pos + 220L)
      window <- substr(txt, start, end)
      # Se a janela contém apenas data de atualização, descarta.
      dates <- extract_dates_from_text(window)
      dates <- dates[!is.na(dates)]
      if (length(dates) == 0L) next
      dates <- dates[dates >= hoje - 730 & dates <= hoje + 730]
      if (length(dates) == 0L) next
      d <- max(dates, na.rm = TRUE)
      cand <- list(
        data_limite = as.character(d),
        prazo_status = "definido",
        prazo_origem = NA_character_,
        prazo_evidencia = .deadline_evidence_snippet(txt, start, end),
        prazo_regra = NA_character_
      )
      if (is.null(best)) best <- cand
      # Mantém a data mais relevante (mais tardia) entre janelas fortes
      if (!is.null(best) && cand$data_limite > best$data_limite) best <- cand
    }
  }
  if (is.null(best)) .empty_deadline_info() else best
}

.mask_ignored_date_contexts <- function(txt) {
  if (is.null(txt) || !nzchar(txt)) return(txt)
  neg <- paste0(
    "(?:última\\s+atualização|ultima\\s+atualizacao|last\\s+updated|posted\\s+date|posted\\s+on|",
    "archive\\s+date|data\\s+de\\s+publicação|data\\s+de\\s+publicacao|publication\\s+date|",
    "published(?:\\s+on)?|atualizado\\s+em)"
  )
  month <- .month_token_re
  date_pat <- paste0(
    "(?:\\d{4}-\\d{2}-\\d{2}|\\d{1,2}/\\d{1,2}/\\d{2,4}|\\d{1,2}\\.\\d{1,2}\\.\\d{4}|",
    "\\d{1,2}\\s+de\\s+", month, "(?:\\s+de)?\\s+\\d{4}|",
    month, "\\.?\\s+\\d{1,2}(?:st|nd|rd|th)?,?\\s+\\d{4}|",
    "\\d{1,2}(?:st|nd|rd|th)?\\s+", month, "\\.?,?\\s+\\d{4})"
  )
  pat <- paste0("(?i)(", neg, "[^\\n.;]{0,45}?)(", date_pat, ")")
  gsub(pat, "\\1 ", txt, perl = TRUE)
}

extract_deadline_from_text <- function(text, today = NULL, source = NULL, publication_date = NULL) {
  txt <- normalize_ws(text %||% "")
  if (!nzchar(txt)) return(.empty_deadline_info())
  txt <- .mask_ignored_date_contexts(txt)
  hoje <- if (!is.null(today)) as.Date(today) else status_today()

  # 1) Forecasted explícito sem rótulo de fechamento => previsão, não prazo.
  if (.detect_forecasted(txt) && !.has_explicit_closing_label(txt)) {
    info <- .empty_deadline_info("previsao")
    info$prazo_evidencia <- .deadline_evidence_snippet(txt, 1L, min(nchar(txt), 260L))
    return(info)
  }

  # 2) Rótulo forte seguido de data
  info <- .extract_explicit_deadline(txt, hoje)
  if (!is.na(info$data_limite)) return(info)

  # 3) Prazo recorrente (ex.: "10 January of each year", "15 April and 15 September")
  info <- extract_recurring_deadline(txt, today = hoje)
  if (!is.na(info$data_limite)) return(info)

  # 4) Janelas contextuais com palavras fortes de prazo
  strong_kw <- c(
    "prazo", "deadline", "closing", "submiss", "inscri", "candidat", "encerramento",
    "due\\s+date", "due\\s+by", "apply\\s+by", "data\\s+limite", "close\\s+date",
    "sele[cç][aã]o", "até", "ate"
  )
  info <- .extract_contextual_deadline(txt, hoje, strong_kw)
  if (!is.na(info$data_limite)) return(info)

  # 5) Ausência legítima declarada no texto
  if (.detect_continuous(txt)) {
    info <- .empty_deadline_info("fluxo_continuo")
    info$prazo_evidencia <- .continuous_evidence(txt)
    return(info)
  }

  # 6) Janelas mais fracas (propostas/applications/final)
  weak_kw <- c("propostas?", "applications?", "final")
  info <- .extract_contextual_deadline(txt, hoje, weak_kw)
  if (!is.na(info$data_limite)) return(info)

  # 7) data_publicacao explícita e prazo anterior: não aceita prazo inválido
  if (!is.na(info$data_limite) && !is.null(publication_date)) {
    pub <- parse_date_safe(publication_date)
    if (!is.na(pub) && as.Date(info$data_limite) < pub) return(.empty_deadline_info())
  }

  .empty_deadline_info()
}

deadline_has_text_evidence <- function(text, deadline) {
  dl <- parse_date_safe(deadline)
  if (length(dl) == 0L || is.na(dl[[1L]])) return(FALSE)
  d <- as.character(dl[[1L]])
  txt <- as.character(text %||% "")
  if (!nzchar(txt)) return(FALSE)
  txt <- .mask_ignored_date_contexts(normalize_ws(txt))
  dates <- tryCatch(extract_dates_from_text(txt), error = function(e) as.Date(character()))
  d %in% as.character(dates)
}

find_deadline_evidence <- function(text, deadline) {
  txt <- normalize_ws(text %||% "")
  dl <- parse_date_safe(deadline)
  if (!nzchar(txt) || is.na(dl[[1L]])) return(NA_character_)
  info <- extract_deadline_from_text(txt, today = status_today())
  if (!is.na(info$data_limite) && identical(info$data_limite, as.character(dl[[1L]]))) {
    return(info$prazo_evidencia)
  }
  # Fallback: frase que contém a data
  sentences <- unlist(strsplit(txt, "(?<=[.!?])\\s+|\\n+", perl = TRUE), use.names = FALSE)
  for (s in sentences) {
    if (deadline_has_text_evidence(s, dl[[1L]])) return(.deadline_evidence_snippet(s, 1L, nchar(s)))
  }
  NA_character_
}

classify_prazo_absence <- function(text = "", title = "", url = "", source = NULL, today = NULL) {
  txt <- normalize_ws(text %||% "")
  tit <- normalize_ws(title %||% "")
  u <- as.character(url %||% "")
  src <- tolower(as.character(source %||% ""))
  combo <- paste(tit, txt, u)
  ascii <- normalize_text(combo)

  non_opportunity <- FALSE
  if (identical(src, "nsf_cise")) non_opportunity <- TRUE
  if (identical(src, "darpa_quantum_benchmarking")) {
    non_opportunity <- !grepl("\\b(solicitation|baa|proposals?\\s+due|closing\\s+date|close\\s+date|deadline)\\b", ascii, perl = TRUE)
  }
  if (grepl("(program page|directorate page|funding\\s+via\\s+directorate|find-by-directorate|/news/|/research/programs/|#image-caption)", ascii, perl = TRUE)) {
    non_opportunity <- TRUE
  }
  if (identical(src, "nsf_international")) {
    titulo_url_ascii <- normalize_text(paste(tit, u))
    if (grepl("international\\s+collaboration\\s+opportunities|find-by-directorate|/news/|program\\s+status:\\s*archived|information\\s+for\\s+international\\s+travelers|about\\s+oise|research\\.gov|javascript\\s+is\\s+disabled", titulo_url_ascii, perl = TRUE)) {
      non_opportunity <- TRUE
    }
  }
  if (grepl("(portal\\s+institucional|program\\s+overview|newsroom|press\\s+release|not[íi]cia|página\\s+institucional)", ascii, perl = TRUE) &&
      !grepl("\\b(edital|chamada|solicitation|proposal|deadline|prazo)\\b", ascii, perl = TRUE)) {
    non_opportunity <- TRUE
  }
  if (non_opportunity) return("nao_aplicavel")

  if (.detect_forecasted(combo)) return("previsao")
  if (.detect_continuous(combo)) return("fluxo_continuo")
  if (identical(src, "finep")) return("nao_informado")
  "nao_identificado"
}

extract_visible_text_from_html <- function(html, max_chars = 30000L) {
  html_doc <- html
  if (is.character(html_doc)) {
    html_doc <- tryCatch(rvest::read_html(paste(html_doc, collapse = "\n")), error = function(e) NULL)
  }
  if (is.null(html_doc)) return(NA_character_)
  doc <- tryCatch(xml2::xml_clone(html_doc), error = function(e) html_doc)
  try(xml2::xml_remove(xml2::xml_find_all(doc, ".//script|.//style|.//noscript|.//svg|.//iframe")), silent = TRUE)
  body_node <- tryCatch(rvest::xml_find_first(doc, "//main|//article|//body"), error = function(e) NULL)
  if (is.null(body_node) || inherits(body_node, "xml_missing")) body_node <- doc
  txt <- normalize_ws(tryCatch(rvest::html_text2(body_node), error = function(e) ""))
  if (!nzchar(txt)) return(NA_character_)
  if (nchar(txt) > max_chars) txt <- substr(txt, 1L, max_chars)
  txt
}

extract_deadline_from_html <- function(html, source = NULL, url = NULL, today = NULL) {
  html_doc <- html
  if (is.character(html_doc)) {
    html_doc <- tryCatch(rvest::read_html(paste(html_doc, collapse = "\n")), error = function(e) NULL)
  }
  if (is.null(html_doc)) return(.empty_deadline_info())

  doc <- tryCatch(xml2::xml_clone(html_doc), error = function(e) html_doc)
  try(xml2::xml_remove(xml2::xml_find_all(doc, ".//script|.//style|.//noscript|.//svg|.//iframe")), silent = TRUE)

  # Bloco estruturado de due dates da NSF (prioridade)
  due_node <- tryCatch(rvest::xml_find_first(doc, "//*[contains(@class,'program-due-dates')]"), error = function(e) NULL)
  if (!is.null(due_node) && !inherits(due_node, "xml_missing")) {
    due_txt <- normalize_ws(rvest::html_text2(due_node))
    if (nzchar(due_txt)) {
      info <- extract_deadline_from_text(paste("Deadline date", due_txt), today = today)
      if (!is.na(info$data_limite)) return(info)
    }
  }

  body_node <- tryCatch(rvest::xml_find_first(doc, "//main|//article|//body"), error = function(e) NULL)
  if (is.null(body_node) || inherits(body_node, "xml_missing")) body_node <- doc
  page_text <- normalize_ws(tryCatch(rvest::html_text2(body_node), error = function(e) ""))
  if (!nzchar(page_text)) return(.empty_deadline_info())

  title_node <- tryCatch(rvest::xml_find_first(doc, "//title"), error = function(e) NULL)
  page_title <- if (!is.null(title_node) && !inherits(title_node, "xml_missing")) normalize_ws(rvest::html_text(title_node)) else ""

  info <- extract_deadline_from_text(page_text, today = today, source = source)
  if (!is.na(info$data_limite) || identical(info$prazo_status, "recorrente")) return(info)
  if (identical(info$prazo_status, "nao_identificado")) {
    info$prazo_status <- classify_prazo_absence(page_text, title = page_title, url = url, source = source, today = today)
  }
  info
}

# Resumo auditável para logs/métricas
summarize_deadline_status <- function(df) {
  if (is.null(df) || nrow(df) == 0L) {
    return(list(total = 0L, sem_prazo = 0L, por_status = integer()))
  }
  dl <- if ("data_limite" %in% names(df)) df$data_limite else rep(NA, nrow(df))
  ps <- if ("prazo_status" %in% names(df)) normalize_prazo_status(df$prazo_status) else rep(NA_character_, nrow(df))
  dl_chr <- as.character(dl %||% "")
  dl_chr[is.na(dl_chr)] <- ""
  has_deadline <- !is.na(parse_date_safe(dl)) & nzchar(trimws(dl_chr))
  sem_prazo <- sum(!has_deadline, na.rm = TRUE)
  status_eff <- ifelse(!is.na(ps) & nzchar(ps), ps, ifelse(has_deadline, "definido", "nao_identificado"))
  tab <- table(factor(status_eff, levels = prazo_status_levels()))
  por_status <- as.integer(tab)
  names(por_status) <- names(tab)
  por_status <- por_status[por_status > 0L]
  list(total = nrow(df), sem_prazo = as.integer(sem_prazo), por_status = por_status)
}

format_deadline_audit_message <- function(summary, source_label = "coleta") {
  if (is.null(summary)) return(sprintf("Prazos [%s]: sem dados", source_label))
  parts <- vapply(names(summary$por_status), function(nm) sprintf("%s=%d", nm, summary$por_status[[nm]]), character(1))
  sprintf(
    "Prazos [%s]: total=%d sem_prazo=%d | %s",
    source_label, summary$total %||% 0L, summary$sem_prazo %||% 0L,
    paste(parts, collapse = ", ")
  )
}

# Remove chamadas UE antigas (ex.: 2021-2024) sem prazo atual, mantendo atuais/futuras.
filter_current_eu_records <- function(df, today = NULL, log_path = NULL, source_label = "EU") {
  if (is.null(df) || nrow(df) == 0L) return(df)
  hoje <- if (!is.null(today)) as.Date(today) else status_today()
  ano_atual <- as.integer(format(hoje, "%Y"))
  keep <- rep(TRUE, nrow(df))
  for (i in seq_len(nrow(df))) {
    titulo <- as.character(df$titulo[[i]] %||% "")
    ano_titulo <- suppressWarnings(as.integer(stringr::str_extract(titulo, "\\b20[0-9]{2}\\b")))
    dl <- tryCatch(parse_date_safe(df$data_limite[[i]]), error = function(e) as.Date(NA))
    ano_dl <- if (!is.na(dl)) as.integer(format(dl, "%Y")) else NA_integer_
    pub <- tryCatch(parse_date_safe(df$data_publicacao[[i]]), error = function(e) as.Date(NA))
    ano_pub <- if (!is.na(pub)) as.integer(format(pub, "%Y")) else NA_integer_
    if (!is.na(ano_dl) && ano_dl >= ano_atual) next
    if (!is.na(ano_pub) && ano_pub >= ano_atual) next
    if (!is.na(ano_titulo) && ano_titulo <= ano_atual - 2L) {
      keep[[i]] <- FALSE
    } else if (!is.na(ano_pub) && ano_pub <= ano_atual - 2L && is.na(ano_dl)) {
      keep[[i]] <- FALSE
    }
  }
  dropped <- sum(!keep)
  if (dropped > 0L && !is.null(log_path)) {
    log_write(log_path, "INFO", sprintf("%s: %d registro(s) antigo(s) sem prazo atual descartado(s).", source_label, dropped))
  }
  df[keep, , drop = FALSE]
}
