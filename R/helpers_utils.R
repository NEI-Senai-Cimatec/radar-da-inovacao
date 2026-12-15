`%||%` <- function(x, y) {
  if (is.null(x)) {
    return(y)
  }
  if (length(x) == 0) {
    return(y)
  }
  if (is.function(x)) {
    return(y)
  }
  if (all(is.na(x))) {
    return(y)
  }
  if (is.character(x)) {
    xx <- trimws(x)
    xx[is.na(xx)] <- ""
    if (!any(nzchar(xx))) {
      return(y)
    }
  }
  x
}


ensure_dir <- function(path) {
  if (is.null(path) || !nzchar(path)) {
    return(invisible(path))
  }
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  invisible(path)
}

safe_split <- function(x, pattern = "[;,|]+") {
  if (length(x) == 0 || is.null(x) || all(is.na(x))) {
    return(character())
  }
  out <- unlist(strsplit(paste(stats::na.omit(as.character(x)), collapse = ";"), pattern, perl = TRUE), use.names = FALSE)
  out <- trimws(out)
  out[nzchar(out)]
}

collapse_non_empty <- function(..., sep = "; ") {
  vals <- unlist(list(...), use.names = FALSE)
  vals <- as.character(vals)
  vals <- vals[!is.na(vals) & nzchar(trimws(vals))]
  paste(vals, collapse = sep)
}

sanitize_id <- function(x) {
  x <- stringi::stri_trans_general(as.character(x %||% ""), "Latin-ASCII")
  x <- tolower(gsub("[^a-zA-Z0-9]+", "_", x))
  x <- gsub("(^_+|_+$)", "", x)
  x
}

normalize_text <- function(x) {
  if (is.function(x)) {
    return("")
  }
  x <- x %||% ""
  x <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  x <- tolower(x)
  x <- gsub("\\s+", " ", x, perl = TRUE)
  trimws(x)
}

normalize_ws <- function(x) {
  if (is.function(x)) {
    return("")
  }
  x <- x %||% ""
  x <- as.character(x)
  # Normaliza espaços Unicode comuns em páginas web, incluindo NBSP.
  x <- stringi::stri_replace_all_fixed(x, c(" ", " ", " "), " ", vectorize_all = FALSE)
  x <- stringi::stri_replace_all_regex(x, "\\p{Z}+", " ")
  x <- gsub("[[:space:]]+", " ", x, perl = TRUE)
  trimws(x)
}


normalize_lines_ws <- function(x) {
  if (is.function(x)) {
    return("")
  }
  x <- sanitize_utf8_text(x %||% "")
  x <- stringi::stri_replace_all_fixed(x, c("\u00a0", "\u2007", "\u202f"), " ", vectorize_all = FALSE)
  x <- gsub("\r\n?", "\n", x, perl = TRUE)
  x <- gsub("[ \t\f\v]+", " ", x, perl = TRUE)
  x <- gsub(" *\n *", "\n", x, perl = TRUE)
  x <- gsub("\n{3,}", "\n\n", x, perl = TRUE)
  trimws(x)
}

sanitize_utf8_text <- function(x) {
  if (is.null(x) || length(x) == 0L) return(character())
  x <- as.character(x)
  out <- vapply(x, function(s) {
    if (is.na(s)) return(NA_character_)
    s1 <- suppressWarnings(iconv(s, from = "UTF-8", to = "UTF-8", sub = ""))
    if (!is.na(s1) && validUTF8(s1)) return(s1)
    s2 <- suppressWarnings(iconv(s, from = "latin1", to = "UTF-8", sub = ""))
    if (!is.na(s2) && validUTF8(s2)) return(s2)
    suppressWarnings(iconv(s, to = "ASCII//TRANSLIT", sub = ""))
  }, character(1), USE.NAMES = FALSE)
  out
}

sanitize_utf8_df <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(df)
  for (nm in names(df)) {
    if (is.character(df[[nm]])) {
      df[[nm]] <- sanitize_utf8_text(df[[nm]])
    }
  }
  df
}

detect_rolling_submission <- function(text) {
  txt <- normalize_text(paste(text %||% "", collapse = " "))
  if (!nzchar(txt)) return(FALSE)
  grepl(paste0(
    "\\b(",
    "fluxos? continuos?|submissao continua|inscricoes continuas|chamada continua|recebimento continuo|",
    "continuo ao longo|(?:chamada|submissao|edital|inscricoes?)\\s+permanentes?|",
    "abert[oa]\\s+permanentemente|em carater permanente|",
    "(?:submetid[oa]s?|enviad[oa]s?|inscricoes?|propostas?|projetos?|apresentad[oa]s?|recebid[oa]s?|encaminhad[oa]s?|submissao|envio)\\s+(?:[a-z]+\\s+){0,4}(?:a qualquer tempo|a qualquer momento|em qualquer epoca)|",
    "(?:a qualquer tempo|a qualquer momento|em qualquer epoca)\\s+(?:[a-z]+\\s+){0,4}(?:propostas?|submissao|submetid|inscric|envio|apresent)|",
    "sem prazo limite|continuous submission|open continuously|continuously open|always open(?: invitation)?|always-open|permanently open|",
    "accepted anytime|accepted at any time|submit(?:ted)?(?: online)? at any time|",
    "submit(?:ted)? anytime|welcome at any time|welcome anytime|at any time throughout the year|anytime during the year|",
    "may be considered in the next fiscal year|",
    "rolling,? non-competitive basis|rolling basis|rolling deadline|no closing date|",
    "no deadline(?:s)?|applications? (?:are|is) accepted year-round",
    ")\\b"
  ), txt, perl = TRUE)
}

pick_next_or_latest_deadline <- function(dates, today = status_today()) {
  dates <- as.Date(dates)
  dates <- dates[!is.na(dates)]
  if (length(dates) == 0L) return(as.Date(NA))
  fut <- sort(dates[dates >= today])
  if (length(fut) > 0L) return(fut[[1L]])
  max(dates)
}

null_if_empty <- function(v) {
  if (is.function(v)) {
    return(NA_character_)
  }
  if (is.null(v)) {
    return(NA_character_)
  }
  if (length(v) == 0) {
    return(v)
  }

  out <- tryCatch(as.character(v), error = function(e) rep(NA_character_, length(v)))
  if (length(out) == 0) {
    return(out)
  }
  out <- normalize_ws(out)
  out[is.na(out) | !nzchar(out)] <- NA_character_
  out
}


safe_numeric <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_real_)
  }
  x <- normalize_ws(as.character(x))
  x <- stringi::stri_replace_all_fixed(x, c(" ", " ", " "), " ", vectorize_all = FALSE)
  x <- gsub("(?<=\\d)\\.(?=\\d{3}(\\D|$))", "", x, perl = TRUE)
  x <- gsub(",", ".", x, fixed = TRUE)
  x <- gsub("[^0-9.\\-]", "", x, perl = TRUE)
  suppressWarnings(as.numeric(x))
}

parse_date_safe <- function(x) {
  if (inherits(x, "Date")) {
    return(x)
  }
  if (inherits(x, "POSIXct")) {
    return(as.Date(x))
  }
  if (length(x) == 0 || all(is.na(x))) {
    return(as.Date(rep(NA, length(x))))
  }
  x <- as.character(x)
  x[!nzchar(trimws(x))] <- NA_character_
  cand_ymd <- suppressWarnings(lubridate::ymd(x, quiet = TRUE))
  cand_dmy <- suppressWarnings(lubridate::dmy(x, quiet = TRUE))
  cand_mdy <- suppressWarnings(lubridate::mdy(x, quiet = TRUE))
  out <- cand_ymd
  idx <- is.na(out)
  if (any(idx)) out[idx] <- cand_dmy[idx]
  idx <- is.na(out)
  if (any(idx)) out[idx] <- cand_mdy[idx]
  idx <- is.na(out)
  if (any(idx)) out[idx] <- as.Date(suppressWarnings(lubridate::ymd_hms(x[idx], quiet = TRUE)))
  idx <- is.na(out)
  if (any(idx)) out[idx] <- as.Date(suppressWarnings(lubridate::dmy_hms(x[idx], quiet = TRUE)))
  idx <- is.na(out)
  if (any(idx)) out[idx] <- as.Date(suppressWarnings(lubridate::ymd_hm(x[idx], quiet = TRUE)))
  idx <- is.na(out)
  if (any(idx)) out[idx] <- as.Date(suppressWarnings(lubridate::dmy_hm(x[idx], quiet = TRUE)))
  out <- as.Date(out)
  # Ambiguidade de formato (BUG-13): mais de um formato (DD/MM vs MM/DD vs YYYY/MM/DD)
  # produz uma data válida e distinta -> marcamos confiança baixa e auditamos.
  ambiguous <- vapply(seq_along(out), function(i) {
    if (is.na(out[[i]])) {
      return(FALSE)
    }
    vals <- unique(c(
      if (!is.na(cand_ymd[[i]])) cand_ymd[[i]],
      if (!is.na(cand_dmy[[i]])) cand_dmy[[i]],
      if (!is.na(cand_mdy[[i]])) cand_mdy[[i]],
      if (!is.na(out[[i]])) out[[i]]
    ))
    length(vals) >= 2L
  }, logical(1))
  if (any(ambiguous)) {
    attr(out, "confidence") <- "low"
    log_path_def <- file.path(getwd(), "logs", "funding_collection.log")
    for (i in which(ambiguous)) {
      try(log_write(log_path_def, "WARN", sprintf("Ambiguidade de data: '%s'", x[[i]])), silent = TRUE)
    }
  }
  out
}

parse_datetime_safe <- function(x) {
  if (inherits(x, "POSIXct")) {
    return(x)
  }
  if (length(x) == 0 || all(is.na(x))) {
    return(as.POSIXct(rep(NA, length(x)), origin = "1970-01-01", tz = "UTC"))
  }
  x <- as.character(x)
  x[!nzchar(trimws(x))] <- NA_character_
  out <- suppressWarnings(lubridate::ymd_hms(x, quiet = TRUE, tz = "UTC"))
  idx <- is.na(out)
  if (any(idx)) out[idx] <- suppressWarnings(lubridate::dmy_hms(x[idx], quiet = TRUE, tz = "UTC"))
  idx <- is.na(out)
  if (any(idx)) out[idx] <- suppressWarnings(lubridate::ymd(x[idx], quiet = TRUE, tz = "UTC"))
  idx <- is.na(out)
  if (any(idx)) out[idx] <- suppressWarnings(lubridate::dmy(x[idx], quiet = TRUE, tz = "UTC"))
  out
}

format_date_br <- function(x) {
  x <- parse_date_safe(x)
  ifelse(is.na(x), "-", format(x, "%d/%m/%Y"))
}

days_to_deadline <- function(x) {
  x <- parse_date_safe(x)
  as.integer(x - Sys.Date())
}

classify_status <- function(deadline = NA, start = NA, end = NA, text = NULL, today = NULL,
                            status_oficial = NA) {
  # Regra temporal única (R04): delega SEMPRE ao resolvedor de helpers_status.R.
  dl <- as.character(parse_date_safe(deadline))
  en <- as.character(parse_date_safe(end))
  ref <- ifelse(is.na(dl), en, dl)
  is_fc <- if (!is.null(text)) {
    vapply(as.character(text), detect_rolling_submission, logical(1), USE.NAMES = FALSE)
  } else {
    rep(FALSE, length(ref))
  }
  if (length(is_fc) == 1L && length(ref) > 1L) is_fc <- rep(is_fc, length(ref))
  # Se prazo não foi fornecido e não é fluxo contínuo, tentar extrair prazo estrito
  if (any(is.na(ref)) && !is.null(text)) {
    txt_all <- as.character(text)
    for (ti in seq_along(ref)) {
      fc_ti <- if (length(is_fc) >= ti) isTRUE(is_fc[[ti]]) else FALSE
      if (is.na(ref[ti]) && !fc_ti && length(txt_all) >= ti && nzchar(trimws(txt_all[ti]))) {
        ext_d <- tryCatch(extract_submission_deadline_strict(txt_all[ti]), error = function(e) as.Date(NA))
        if (!is.na(ext_d)) ref[ti] <- as.character(ext_d)
      }
    }
  }
  derive_status(data_limite = ref, data_abertura = as.character(parse_date_safe(start)),
                today = today, status_oficial = status_oficial, fluxo_continuo = is_fc)
}

normalize_country <- function(x) {
  if (is.na(x) || !nzchar(trimws(x))) {
    return(NA_character_)
  }
  key <- normalize_text(x)
  dict <- c(
    "brazil" = "Brasil", "brasil" = "Brasil", "brazilian" = "Brasil",
    "united states" = "Estados Unidos", "usa" = "Estados Unidos", "u.s." = "Estados Unidos",
    "canada" = "Canadá", "germany" = "Alemanha", "deutschland" = "Alemanha",
    "france" = "França", "european union" = "União Europeia", "eu" = "União Europeia",
    "uniao europeia" = "União Europeia",
    "international" = "Internacional", "global" = "Internacional", "multicountry" = "Internacional",
    "united kingdom" = "Reino Unido"
  )
  if (key %in% names(dict)) dict[[key]] else tools::toTitleCase(trimws(x))
}

infer_language_simple <- function(text) {
  vals <- as.character(text %||% NA_character_)
  vapply(vals, function(one) {
    if (length(one) == 0 || is.na(one)) {
      return(NA_character_)
    }
    txt <- normalize_text(substr(one, 1, 3000))
    if (!length(txt) || is.na(txt) || !nzchar(txt)) {
      return(NA_character_)
    }
    if (grepl("\\b(edital|chamada|fomento|bolsa|auxilio|inscricoes|prazo)\\b", txt, perl = TRUE, ignore.case = TRUE)) {
      return("pt")
    }
    if (grepl("\\b(call|grant|funding|scholarship|deadline|eligibility)\\b", txt, perl = TRUE, ignore.case = TRUE)) {
      return("en")
    }
    if (grepl("\\b(convocatoria|subvencion|beca|financiacion)\\b", txt, perl = TRUE, ignore.case = TRUE)) {
      return("es")
    }
    NA_character_
  }, character(1))
}

funding_lexicon <- function() {
  c(
    "edital", "chamada", "bolsa", "auxilio", "auxílio", "subvenção", "subvencao", "fomento",
    "grant", "funding", "fellowship", "scholarship", "call for proposals", "call for applications",
    "research funding", "research grant", "innovation funding", "innovation grant", "subsidy",
    "financial support", "research support", "innovation support", "award", "proposal"
  )
}

infer_type_from_text <- function(text) {
  txt <- normalize_text(text %||% "")
  dplyr::case_when(
    grepl("fellowship|scholarship|bolsa", txt) ~ "bolsa",
    grepl("subvenc|subsidy|financial support", txt) ~ "subvenção",
    grepl("call for proposals|call for applications|chamada", txt) ~ "chamada pública",
    grepl("grant|research grant|funding", txt) ~ "grant",
    grepl("award|premio|premio", txt) ~ "prêmio",
    grepl("edital", txt) ~ "edital",
    TRUE ~ "oportunidade"
  )
}

extract_keywords_simple <- function(text, top_n = 8) {
  txt <- normalize_text(text %||% "")
  if (!nzchar(txt)) {
    return(NA_character_)
  }
  tokens <- unlist(strsplit(txt, "[^a-z0-9]+", perl = TRUE), use.names = FALSE)
  tokens <- tokens[nchar(tokens) >= 4]
  stopwords <- unique(c(
    funding_lexicon(),
    # Pronomes, preposições, verbos e termos comuns de conexão
    "para", "with", "from", "that", "this", "will", "have", "your", "than", "como", "mais", "para", "com", "uma", "mais", "será", "pelo", "pela", "sobre", "entre", "onde", "quem", "seus", "suas",
    # Palavras administrativas/procedimentais genéricas em português
    "projeto", "projetos", "recurso", "recursos", "proposta", "propostas", "instituicao", "instituicoes", "instituição", "instituições", "bolsa", "bolsas", "execucao", "execução", "inovacao", "inovação", "proponente", "proponentes", "desenvolvimento", "desenvolvimentos", "tecnologia", "tecnologias", "apoio", "pesquisa", "pesquisas", "cientifico", "científico", "ciencia", "ciência", "chamada", "chamadas", "publica", "pública", "publico", "público", "fomento", "fomentos", "financiar", "financiamento", "financiamentos", "paragrafo", "parágrafo", "documento", "documentos", "beneficiaria", "beneficiária", "prazo", "prazos", "valor", "valores", "edital", "editais", "anexo", "anexos", "artigo", "artigos", "inciso", "incisos", "lei", "leis", "portaria", "portarias", "decreto", "decretos", "resolucao", "resolução", "pagina", "página", "paginas", "páginas", "site", "sites", "web", "link", "links", "email", "e-mail", "telefone", "telefones", "endereco", "endereço", "candidato", "candidatos", "candidatura", "candidaturas", "submissao", "submissão", "formulario", "formulário", "anual", "mensal", "diario", "diário", "devera", "deverá", "cada", "despesas", "despesa", "cientifica", "científica", "cooperacao", "cooperação", "sendo", "pode", "devem", "serao", "serão", "sobre", "pelas", "pelos", "caso", "seria", "serian", "seriam", "esta", "está", "estao", "estão",
    # Palavras administrativas genéricas em inglês
    "proposal", "proposals", "application", "applications", "research", "researches", "programa", "program", "programs", "state", "fapes", "cnpq", "capes", "finep", "funding", "fundings", "grant", "grants", "scholarship", "scholarships", "fellowship", "fellowships", "award", "awards", "call", "calls", "deadline", "deadlines", "eligible", "eligibility", "institution", "institutions", "candidate", "candidates", "submission", "submissions", "form", "forms", "annex", "annexes", "guideline", "guidelines", "notice", "notices", "budget", "budgets", "cost", "costs", "partner", "partners", "project", "projects", "support", "supports", "development", "developments"
  ))
  tokens <- tokens[!(tokens %in% normalize_text(stopwords))]
  if (length(tokens) == 0) {
    return(NA_character_)
  }
  freq <- sort(table(tokens), decreasing = TRUE)
  paste(names(freq)[seq_len(min(top_n, length(freq)))], collapse = "; ")
}

parse_money_text <- function(text) {
  txt <- normalize_ws(text %||% "")
  if (!nzchar(txt)) {
    return(list(value = NA_real_, currency = NA_character_))
  }
  currency <- dplyr::case_when(
    grepl("R\\$|reais|brl", txt, ignore.case = TRUE) ~ "BRL",
    grepl("US\\$|usd|dollars?", txt, ignore.case = TRUE) ~ "USD",
    grepl("€|eur|euros?", txt, ignore.case = TRUE) ~ "EUR",
    grepl("cad|canadian", txt, ignore.case = TRUE) ~ "CAD",
    grepl("gbp|£|pounds?", txt, ignore.case = TRUE) ~ "GBP",
    TRUE ~ NA_character_
  )
  value <- suppressWarnings({
    m <- stringr::str_extract(txt, "(R\\$|US\\$|USD|EUR|€|CAD|GBP|£)\\s*[0-9][0-9\\., ]+")
    safe_numeric(m)
  })
  list(value = value, currency = currency)
}

extract_dates_from_text <- function(text) {
  txt <- sanitize_utf8_text(text %||% "")
  txt <- gsub("\u00a0", " ", txt, fixed = TRUE)
  pats <- c(
    "\\b\\d{1,2}/\\d{1,2}/\\d{4}\\b",
    "\\b\\d{1,2}/\\d{1,2}/\\d{2}\\b",
    "\\b\\d{4}-\\d{2}-\\d{2}\\b",
    "\\b\\d{1,2}-\\d{1,2}-\\d{4}\\b",
    "\\b\\d{1,2}\\.\\d{1,2}\\.\\d{4}\\b",
    "\\b\\d{1,2}º?\\s+de\\s+[A-Za-zçãáàâéêíóôõú]+(?:\\s+de)?\\s+\\d{4}\\b",
    "\\b(?:Jan(?:uary)?|Feb(?:ruary)?|Mar(?:ch)?|Apr(?:il)?|May|Jun(?:e)?|Jul(?:y)?|Aug(?:ust)?|Sep(?:t(?:ember)?)?|Oct(?:ober)?|Nov(?:ember)?|Dec(?:ember)?)\\s+\\d{1,2}(?:st|nd|rd|th)?(?:,|\\s)\\s*\\d{4}\\b",
    "\\b\\d{1,2}(?:st|nd|rd|th)?\\s+(?:Jan(?:uary)?|Feb(?:ruary)?|Mar(?:ch)?|Apr(?:il)?|May|Jun(?:e)?|Jul(?:y)?|Aug(?:ust)?|Sep(?:t(?:ember)?)?|Oct(?:ober)?|Nov(?:ember)?|Dec(?:ember)?),?\\s+\\d{4}\\b",
    "\\b(?:janeiro|fevereiro|mar[çc]o|abril|maio|junho|julho|agosto|setembro|outubro|novembro|dezembro|jan(?:uary)?|feb(?:ruary)?|mar(?:ch)?|apr(?:il)?|may|jun(?:e)?|jul(?:y)?|aug(?:ust)?|sep(?:t(?:ember)?)?|oct(?:ober)?|nov(?:ember)?|dec(?:ember)?)\\s*/\\s*\\d{4}\\b"
  )
  hits <- unique(unlist(lapply(pats, function(p) stringr::str_extract_all(txt, stringr::regex(p, ignore_case = TRUE))[[1]]), use.names = FALSE))
  hits <- hits[nzchar(hits)]
  if (length(hits) == 0) {
    return(as.Date(character()))
  }
  month_map <- c(
    janeiro = "01", fevereiro = "02", marco = "03", março = "03", abril = "04", maio = "05", junho = "06",
    julho = "07", agosto = "08", setembro = "09", outubro = "10", novembro = "11", dezembro = "12",
    jan = "01", fev = "02", mar = "03", abr = "04", mai = "05", jun = "06",
    jul = "07", ago = "08", set = "09", out = "10", nov = "11", dez = "12",
    feb = "02", apr = "04", aug = "08", sep = "09", sept = "09", oct = "10", nov = "11", dec = "12",
    january = "01", february = "02", march = "03", april = "04", may = "05", june = "06",
    july = "07", august = "08", september = "09", october = "10", november = "11", december = "12"
  )
  normalize_pt_date <- function(x) {
    x <- trimws(x)
    # Formato longo EN MDY: "September 17, 2026" ou "January 25 2027"
    en_m <- regmatches(x, regexec("^([A-Za-z]+)\\s+(\\d{1,2})(?:st|nd|rd|th)?(?:,|\\s)\\s*(\\d{4})$", x, ignore.case = TRUE))[[1]]
    if (length(en_m) == 4) {
      mo_key <- tolower(en_m[2])
      if (mo_key %in% names(month_map)) {
        return(sprintf("%s-%s-%02d", en_m[4], month_map[[mo_key]], as.integer(en_m[3])))
      }
    }
    # Formato longo EN DMY: "27 November 2026" ou "15th October, 2026"
    en_d <- regmatches(x, regexec("^(\\d{1,2})(?:st|nd|rd|th)?\\s+([A-Za-z]+),?\\s+(\\d{4})$", x, ignore.case = TRUE))[[1]]
    if (length(en_d) == 4) {
      mo_key <- tolower(en_d[3])
      if (mo_key %in% names(month_map)) {
        return(sprintf("%s-%s-%02d", en_d[4], month_map[[mo_key]], as.integer(en_d[2])))
      }
    }
    # Formato DD-MM-YYYY (usado por ESA Solutions, etc.)
    dmy_dash <- regmatches(x, regexec("^(\\d{1,2})-(\\d{1,2})-(\\d{4})$", x))[[1]]
    if (length(dmy_dash) == 4) {
      return(sprintf("%s-%02d-%02d", dmy_dash[4], as.integer(dmy_dash[3]), as.integer(dmy_dash[2])))
    }
    key <- normalize_text(x)
    # Formato ordinal: "1º de setembro de 2026" -> normalizar para "1 de setembro de 2026"
    key <- gsub("º", "", key, fixed = TRUE)
    key <- trimws(key)
    # Formato "Mes/YYYY" -> dia 15
    month_year_match <- regmatches(key, regexec("^([a-z]+)\\s*/\\s*(\\d{4})$", key))[[1]]
    if (length(month_year_match) == 3) {
      mo_key <- month_year_match[2]
      if (mo_key %in% names(month_map)) {
        return(sprintf("%s-%s-15", month_year_match[3], month_map[[mo_key]]))
      }
    }
    # Formato longo PT: "1 de setembro de 2026" ou "12 de fevereiro 2027"
    if (grepl(" de ", key, fixed = TRUE)) {
      m <- regmatches(key, regexec("(\\d{1,2})\\s+de\\s+([a-z]+)(?:\\s+de)?\\s+(\\d{4})", key))[[1]]
      if (length(m) == 4) {
        mo_key <- m[3]
        if (mo_key %in% names(month_map)) {
          return(sprintf("%s-%s-%02d", m[4], month_map[[mo_key]], as.integer(m[2])))
        }
      }
    }
    # Formato DD.MM.YYYY
    if (grepl("\\.", x, fixed = TRUE)) {
      partes <- strsplit(x, "\\.")[[1]]
      if (length(partes) == 3 && nchar(partes[3]) == 4) {
        return(sprintf("%s-%02d-%02d", partes[3], as.integer(partes[2]), as.integer(partes[1])))
      }
    }
    x
  }
  parse_date_safe(vapply(hits, normalize_pt_date, character(1)))
}

make_hash <- function(...) digest::digest(paste(..., collapse = "||"), algo = "xxhash64")

safe_html_text <- function(node) {
  if (is.null(node) || length(node) == 0 || inherits(node, "xml_missing")) {
    return(NA_character_)
  }
  if (inherits(node, "xml_nodeset")) {
    if (length(node) == 0) {
      return(NA_character_)
    }
    node <- node[[1]]
  }
  # Clone para evitar mutação indesejada do DOM original
  node_copy <- tryCatch(xml2::xml_clone(node), error = function(e) node)
  try(
    {
      xml2::xml_remove(xml2::xml_find_all(node_copy, ".//script|.//style|.//iframe|.//noscript|.//svg"))
    },
    silent = TRUE
  )
  out <- tryCatch(rvest::html_text2(node_copy, preserve_nbsp = FALSE), error = function(e) NA_character_)
  normalize_ws(out)
}

safe_attr <- function(node, attr) {
  if (inherits(node, "xml_missing") || length(node) == 0 || is.null(node)) {
    return(NA_character_)
  }
  val <- rvest::html_attr(node, attr)
  if (length(val) == 0) {
    return(NA_character_)
  }
  val
}

resolve_url <- function(base_url, href) {
  if (is.null(href) || length(href) == 0) {
    return(NA_character_)
  }
  href <- as.character(href[[1]])
  if (is.na(href)) {
    return(NA_character_)
  }
  href <- trimws(href)
  if (!nzchar(href)) {
    return(NA_character_)
  }
  if (grepl("^(javascript:|mailto:|tel:)", href, ignore.case = TRUE)) {
    return(NA_character_)
  }
  if (grepl("^https?://", href, ignore.case = TRUE)) {
    return(href)
  }
  if (grepl("^//", href)) {
    scheme <- tryCatch(xml2::url_parse(base_url)$scheme, error = function(e) "https")
    scheme <- if (is.null(scheme) || !nzchar(scheme)) "https" else scheme
    return(paste0(scheme, ":", href))
  }
  href_enc <- tryCatch(utils::URLencode(href, repeated = FALSE), error = function(e) href)
  out <- tryCatch(xml2::url_absolute(href_enc, base_url), error = function(e) NA_character_)
  if (length(out) == 0 || is.na(out) || !nzchar(out)) {
    return(NA_character_)
  }
  out
}


pick_first_nonempty <- function(...) {
  vals <- list(...)
  for (v in vals) {
    if (is.null(v) || is.function(v) || length(v) == 0) next
    vv <- tryCatch(as.character(v), error = function(e) character())
    if (length(vv) == 0) next
    vv <- normalize_ws(vv)
    vv <- vv[!is.na(vv) & nzchar(vv)]
    if (length(vv) > 0) {
      return(vv[[1]])
    }
  }
  NA_character_
}


extract_pdf_links <- function(html, base_url) {
  hrefs <- rvest::html_elements(html, "a[href]") |> rvest::html_attr("href")
  hrefs <- hrefs[grepl("\\.pdf($|\\?)", hrefs, ignore.case = TRUE)]
  unique(vapply(hrefs, function(h) resolve_url(base_url, h), character(1)))
}

nearest_block_text <- function(node, max_levels = 4) {
  if (is.null(node) || length(node) == 0 || inherits(node, "xml_missing")) {
    return(NA_character_)
  }
  if (inherits(node, "xml_nodeset")) {
    if (length(node) == 0) {
      return(NA_character_)
    }
    node <- node[[1]]
  }
  cur <- node
  best <- safe_html_text(cur)
  if (is.na(best)) best <- ""
  for (i in seq_len(max_levels)) {
    cur <- tryCatch(xml2::xml_parent(cur), error = function(e) xml2::xml_missing())
    if (inherits(cur, "xml_missing") || length(cur) == 0 || is.null(cur)) break
    txt <- safe_html_text(cur)
    txt_len <- ifelse(is.na(txt), 0L, nchar(txt))
    best_len <- ifelse(is.na(best), 0L, nchar(best))
    if (txt_len > best_len && txt_len <= 2500) best <- txt
  }
  if (!nzchar(best)) NA_character_ else best
}

log_write <- function(log_path, level = "INFO", message = "") {
  if (is.null(log_path) || !nzchar(as.character(log_path %||% ""))) {
    message_flat <- gsub("[\r\n]+", " | ", as.character(message %||% ""))
    line <- sprintf("[%s] [%s] %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), level, message_flat)
    message(line)
    return(invisible(line))
  }
  ensure_dir(dirname(log_path))
  message_flat <- gsub("[\r\n]+", " | ", as.character(message %||% ""))
  line <- sprintf("[%s] [%s] %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), level, message_flat)
  cat(line, file = log_path, append = TRUE, sep = "\n")
  message(line)
  invisible(line)
}

badge_status_html <- function(status) {
  status <- tolower(status %||% "desconhecido")
  class_name <- switch(status,
    "aberto" = "badge-soft-open",
    "encerrando" = "badge-soft-warning",
    "em breve" = "badge-soft-info",
    "em_breve" = "badge-soft-info",
    "encerrado" = "badge-soft-closed",
    "cancelado" = "badge-soft-closed",
    "suspenso" = "badge-soft-warning",
    "em_julgamento" = "badge-soft-info",
    "badge-soft-neutral"
  )
  label <- switch(status,
    "em_breve" = "Em breve",
    "em_julgamento" = "Em julgamento",
    "desconhecido" = "Desconhecido",
    tools::toTitleCase(status)
  )
  sprintf("<span class='status-badge %s'>%s</span>", class_name, label)
}

dt_prazo_column_def <- function(targets) {
  list(
    targets = targets,
    type = "prazo-ymd",
    render = DT::JS("
      function(data, type, row, meta) {
        if (window.jQuery && jQuery.fn && jQuery.fn.dataTable && jQuery.fn.dataTable.ext && jQuery.fn.dataTable.ext.type && !jQuery.fn.dataTable.ext.type.order['prazo-ymd-asc']) {
          var parseYmd = function(val) {
            if (typeof val === 'number' && !isNaN(val)) return val;
            var s = String(val || '').replace(/<[^>]*>/g, ' ').trim();
            if (!s || s === '-') return 99999999;
            var mBr = s.match(/(\\d{2})\\/(\\d{2})\\/(\\d{4})/);
            if (mBr) return parseInt(mBr[3], 10) * 10000 + parseInt(mBr[2], 10) * 100 + parseInt(mBr[1], 10);
            var mIso = s.match(/(\\d{4})-(\\d{2})-(\\d{2})/);
            if (mIso) return parseInt(mIso[1], 10) * 10000 + parseInt(mIso[2], 10) * 100 + parseInt(mIso[3], 10);
            var n = parseInt(s, 10);
            return isNaN(n) ? 99999999 : n;
          };
          jQuery.fn.dataTable.ext.type.order['prazo-ymd-asc'] = function(a, b) {
            var va = parseYmd(a);
            var vb = parseYmd(b);
            return va < vb ? -1 : (va > vb ? 1 : 0);
          };
          jQuery.fn.dataTable.ext.type.order['prazo-ymd-desc'] = function(a, b) {
            var va = parseYmd(a);
            var vb = parseYmd(b);
            if (va === 99999999 && vb === 99999999) return 0;
            if (va === 99999999) return 1;
            if (vb === 99999999) return -1;
            return vb < va ? -1 : (vb > va ? 1 : 0);
          };
        }
        if (type === 'sort' || type === 'type') {
          var s = String(data || '').replace(/<[^>]*>/g, '').trim();
          if (!s || s === '-') return 99999999;
          var mBr = s.match(/(\\d{2})\\/(\\d{2})\\/(\\d{4})/);
          if (mBr) return parseInt(mBr[3], 10) * 10000 + parseInt(mBr[2], 10) * 100 + parseInt(mBr[1], 10);
          var mIso = s.match(/(\\d{4})-(\\d{2})-(\\d{2})/);
          if (mIso) return parseInt(mIso[1], 10) * 10000 + parseInt(mIso[2], 10) * 100 + parseInt(mIso[3], 10);
          return 99999999;
        }
        return data;
      }
    ")
  )
}

dt_status_column_def <- function(targets) {
  list(
    targets = targets,
    type = "status-edital",
    render = DT::JS("
      function(data, type, row, meta) {
        var rankStatus = function(val) {
          if (typeof val === 'number' && !isNaN(val)) return val;
          var s = String(val || '').replace(/<[^>]*>/g, '').trim().toLowerCase();
          if (s === 'aberto' || s === '10') return 10;
          if (s === 'encerrando' || s === '11') return 11;
          if (s === 'em breve' || s === 'em_breve' || s === '20') return 20;
          if (s === 'desconhecido' || s === 'a verificar' || s === 'a_verificar' || s === '30') return 30;
          if (s === 'encerrado' || s === '40') return 40;
          var n = parseInt(s, 10);
          return isNaN(n) ? 50 : n;
        };
        if (window.jQuery && jQuery.fn && jQuery.fn.dataTable && jQuery.fn.dataTable.ext && jQuery.fn.dataTable.ext.type && !jQuery.fn.dataTable.ext.type.order['status-edital-asc']) {
          jQuery.fn.dataTable.ext.type.order['status-edital-asc'] = function(a, b) {
            var va = rankStatus(a);
            var vb = rankStatus(b);
            return va < vb ? -1 : (va > vb ? 1 : 0);
          };
          jQuery.fn.dataTable.ext.type.order['status-edital-desc'] = function(a, b) {
            var va = rankStatus(a);
            var vb = rankStatus(b);
            return vb < va ? -1 : (vb > va ? 1 : 0);
          };
        }
        var raw = String(data || 'Desconhecido').replace(/<[^>]*>/g, '').trim();
        var status = raw.toLowerCase();
        if (status === 'a verificar' || status === 'a_verificar' || status === 'desconhecido') {
          raw = 'Desconhecido';
          status = 'desconhecido';
        }
        if (type === 'sort' || type === 'type') {
          return rankStatus(status);
        }
        if (type === 'display') {
          var cls = 'badge-soft-neutral';
          if (status === 'aberto') cls = 'badge-soft-open';
          else if (status === 'encerrando') cls = 'badge-soft-warning';
          else if (status === 'em breve' || status === 'em_breve') cls = 'badge-soft-info';
          else if (status === 'encerrado') cls = 'badge-soft-closed';
          return \"<span class='status-badge \" + cls + \"'>\" + raw + \"</span>\";
        }
        return raw;
      }
    ")
  )
}

adherence_band_info <- function(score) {
  sc <- round(pmax(pmin(suppressWarnings(as.numeric(score %||% 0)), 100), 0))
  sc[is.na(sc)] <- 0
  # Faixas respeitando ADHERENCE_LEVEL_CUTS (helpers_ai.R): Baixa < 30 <= Média < 55 <= Alta
  lvl <- ifelse(sc >= 55, "Alta", ifelse(sc >= 30, "Média", "Baixa"))
  badge_cls <- ifelse(sc >= 55, "badge-soft-open", ifelse(sc >= 30, "badge-soft-warning", "badge-soft-neutral"))
  row_cls <- ifelse(sc >= 55, "adherence-high", ifelse(sc >= 30, "adherence-med", "adherence-low"))
  list(score = sc, level = lvl, badge_cls = badge_cls, row_cls = row_cls)
}

score_bar_html <- function(score) {
  info <- adherence_band_info(score)
  sc <- info$score[[1L]]
  sprintf(
    "<div class='score-wrap %s' title='Percentual calculado de aderência (%s%%) — Faixas: Baixa (<30%%), Média (30%%–54%%), Alta (>=55%%)'><div class='score-top-row'><span class='score-label'>%s%%</span><span class='status-badge adherence-level-pill %s'>%s</span></div><div class='score-bar'><div class='score-bar-fill' style='width:%s%%;'></div></div></div>",
    info$row_cls[[1L]], sc, sc, info$badge_cls[[1L]], info$level[[1L]], sc
  )
}

dt_adherence_column_def <- function(targets) {
  list(
    targets = targets,
    type = "num",
    render = DT::JS("
      function(data, type, row, meta) {
        if (type === 'sort' || type === 'type') {
          var s = String(data || '').replace(/<[^>]*>/g, ' ').trim();
          var m = s.match(/(\\d+)\\s*%/);
          if (m) return parseInt(m[1], 10);
          var n = parseFloat(s);
          return isNaN(n) ? 0 : n;
        }
        return data;
      }
    ")
  )
}

format_deadline_cell_html <- function(data_limite, derived_status = NULL) {
  n <- length(data_limite)
  if (!n) return(character())
  formatted <- format_date_br(data_limite)
  st <- if (is.null(derived_status)) rep("", n) else tolower(as.character(derived_status))
  dl <- parse_date_safe(data_limite)
  today <- status_today()
  vapply(seq_len(n), function(i) {
    lbl <- formatted[[i]]
    d_i <- dl[[i]]
    is_urgent <- identical(st[[i]], "encerrando") ||
      (!is.na(d_i) && d_i >= today && as.integer(d_i - today) <= 14L)
    if (isTRUE(is_urgent)) {
      days_left <- if (!is.na(d_i)) as.integer(d_i - today) else NA_integer_
      tag_txt <- if (!is.na(days_left) && days_left == 0L) "Hoje"
                 else if (!is.na(days_left) && days_left > 0L) sprintf("Em %dd", days_left)
                 else "Próximo"
      sprintf(
        "<span class='deadline-urgent-wrap'><span class='deadline-date-strong'>%s</span><span class='deadline-urgent-pill' title='Prazo próximo (até 14 dias)'><i class='fa fa-clock'></i> %s</span></span>",
        lbl, tag_txt
      )
    } else {
      lbl
    }
  }, character(1))
}

make_click_button <- function(id_value, label = "Rastrear", class = "btn btn-sm btn-outline-primary action-link-btn") {
  sprintf(
    "<button class='%s' data-id='%s' onclick=\"Shiny.setInputValue('row_action', {id: '%s', nonce: Math.random()}, {priority: 'event'})\">%s</button>",
    class, id_value, id_value, label
  )
}

make_view_button <- function(id_value, label = "🔍", class = "btn btn-sm btn-outline-info action-view-btn") {
  sprintf(
    "<button class='%s' data-id='%s' onclick=\"Shiny.setInputValue('row_view', {id: '%s', nonce: Math.random()}, {priority: 'event'})\">%s</button>",
    class, id_value, id_value, label
  )
}

# Ações da linha: apenas "Consultar" (abre o detalhe completo da oportunidade).
# O argumento can_track é mantido só por compatibilidade e é ignorado.
make_actions_html <- function(id_value, can_track = FALSE) {
  btn_view <- sprintf(
    "<button class='btn btn-sm btn-outline-primary action-view-btn' style='padding: 2px 10px; font-size: 0.75rem;' onclick=\"Shiny.setInputValue('row_view', {id: '%s', nonce: Math.random()}, {priority: 'event'})\"><i class='fa fa-eye'></i> Consultar</button>",
    id_value
  )
  sprintf("<div style='display: flex; gap: 4px; white-space: nowrap;'>%s</div>", btn_view)
}

calculate_dynamic_adherence <- function(query, keywords, summary, title = "", subtitle = "", default_score = 0) {
  if (is.null(query) || !nzchar(trimws(query))) {
    return(as.integer(default_score %||% 0))
  }

  # Normalize and clean the query string
  query_clean <- tolower(query)
  # Remove boolean logic symbols and punctuation
  query_clean <- gsub("[()\"':;,!?|]", " ", query_clean)
  query_clean <- gsub("\\b(and|or|not|&&|\\|\\||!)\\b", " ", query_clean, perl = TRUE)

  # Split into unique terms
  words <- unlist(strsplit(query_clean, "\\s+"))
  words <- unique(trimws(words))
  words <- words[nzchar(words) & nchar(words) >= 3]

  if (length(words) == 0) {
    return(as.integer(default_score %||% 0))
  }

  # Text to search in: title, subtitle, keywords, and summary/object
  text_to_search <- tolower(paste(
    title %||% "",
    subtitle %||% "",
    keywords %||% "",
    summary %||% "",
    collapse = " "
  ))

  # Count matches
  matches <- vapply(words, function(w) {
    w_esc <- gsub("([^a-zA-Z0-9])", "\\\\\\1", w)
    grepl(paste0("\\b", w_esc, "\\b"), text_to_search, perl = TRUE) || grepl(w, text_to_search, fixed = TRUE)
  }, logical(1))

  # Calculate match percentage
  match_ratio <- sum(matches) / length(words)
  as.integer(round(match_ratio * 100))
}

link_html <- function(url, label = NULL) {
  if (is.na(url) || !nzchar(url)) {
    return("-")
  }
  label <- label %||% "Abrir"
  sprintf("<a href='%s' target='_blank' rel='noopener noreferrer'>%s</a>", url, label)
}

clean_edital_title <- function(title) {
  if (is.null(title) || is.na(title) || !nzchar(title)) {
    return(NA_character_)
  }

  # Se parecer um nome de arquivo (termina com extensões comuns ou não tem espaços e tem extensão)
  if (grepl("\\.(pdf|docx|xlsx|zip)$", title, ignore.case = TRUE) || !grepl(" ", title)) {
    # Remove extensão
    title <- tools::file_path_sans_ext(title)
    # Substitui underlines e hifens por espaços
    title <- gsub("[_-]", " ", title)
    # Insere espaço entre letras minúsculas/números e maiúsculas
    title <- gsub("([a-z0-9])([A-Z])", "\\1 \\2", title)
    # Insere espaço entre letras e números
    title <- gsub("([a-zA-Z])([0-9])", "\\1 \\2", title)
    title <- gsub("([0-9])([a-zA-Z])", "\\1 \\2", title)
    # Tenta separar preposições e conjunções em português que possam estar coladas
    # ex: "FamiliaePoliticas" -> "Familia e Politicas", "PublicasnoBrasil" -> "Publicas no Brasil"
    title <- gsub("(\\b[A-Za-z]+a)e(\\b|\\s|[A-Z])", "\\1 e \\2", title)
    title <- gsub("(\\b[A-Za-z]+o)e(\\b|\\s|[A-Z])", "\\1 e \\2", title)
    title <- gsub("(\\b[A-Za-z]+[a-z])no(\\b|\\s|[A-Z])", "\\1 no \\2", title)
    title <- gsub("(\\b[A-Za-z]+[a-z])na(\\b|\\s|[A-Z])", "\\1 na \\2", title)
    title <- gsub("(\\b[A-Za-z]+[a-z])de(\\b|\\s|[A-Z])", "\\1 de \\2", title)
    title <- gsub("(\\b[A-Za-z]+[a-z])do(\\b|\\s|[A-Z])", "\\1 do \\2", title)
    title <- gsub("(\\b[A-Za-z]+[a-z])da(\\b|\\s|[A-Z])", "\\1 da \\2", title)
    title <- gsub("(\\b[A-Za-z]+[a-z])para(\\b|\\s|[A-Z])", "\\1 para \\2", title)
    title <- gsub("(\\b[A-Za-z]+[a-z])em(\\b|\\s|[A-Z])", "\\1 em \\2", title)

    # Normaliza espaços
    title <- trimws(gsub("\\s+", " ", title))
  }

  title
}

is_current_year_record <- function(pub_date_str, limit_date_str, title, text, is_eu_source = FALSE) {
  current_year <- as.integer(format(Sys.Date(), "%Y"))

  # Heuristica rapida: se o titulo menciona explicitamente o ano corrente, aceitar
  year_pattern <- sprintf("\\b%d\\b", current_year)
  if (grepl(year_pattern, title %||% "")) {
    return(TRUE)
  }

  pub_date <- parse_date_safe(pub_date_str)
  limit_date <- parse_date_safe(limit_date_str)

  pub_year <- if (!is.na(pub_date)) as.integer(format(pub_date, "%Y")) else NA_integer_
  limit_year <- if (!is.na(limit_date)) as.integer(format(limit_date, "%Y")) else NA_integer_

  # Para fontes EU (HEU/ERC): work programmes sao plurianuais
  # Aceitar registros com deadline >= ano corrente
  if (is_eu_source) {
    if (!is.na(limit_year) && limit_year >= current_year) {
      return(TRUE)
    }
    if (!is.na(pub_year) && pub_year >= current_year) {
      return(TRUE)
    }
    year_pattern_future <- sprintf("\\b(%d|%d)\\b", current_year, current_year + 1)
    if (grepl(year_pattern_future, title %||% "")) {
      return(TRUE)
    }
    if (grepl(year_pattern_future, text %||% "")) {
      return(TRUE)
    }
    return(TRUE)
  }

  # Se tiver data limite, valida pelo ano corrente
  if (!is.na(limit_year)) {
    if (limit_year == current_year) {
      return(TRUE)
    }
    if (limit_year > current_year) {
      return(TRUE)
    }
  }

  # Se tiver data de publicacao, valida pelo ano corrente
  if (!is.na(pub_year)) {
    if (pub_year == current_year) {
      return(TRUE)
    }
    if (pub_year > current_year) {
      return(TRUE)
    }
  }

  # Heuristica: se mencionar o ano corrente no texto
  if (grepl(year_pattern, text %||% "")) {
    return(TRUE)
  }

  # Se mencionar anos passados recentes e nenhum sinal de ano corrente, consideramos edital antigo
  past_years <- (current_year - 2):(current_year - 1)
  past_patterns <- paste0("\\b", past_years, "\\b")
  has_past_year <- any(vapply(past_patterns, function(p) grepl(p, title %||% "") || grepl(p, text %||% ""), logical(1)))
  if (has_past_year) {
    return(FALSE)
  }

  TRUE
}

# ── Pool rotativo de User-Agents e headers centralizados ──────────────────────

.USER_AGENTS <- c(
  "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36",
  "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/130.0.0.0 Safari/537.36",
  "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36",
  "Mozilla/5.0 (Windows NT 10.0; Win64; x64; rv:133.0) Gecko/20100101 Firefox/133.0",
  "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36",
  "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36 Edg/131.0.0.0",
  "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/18.2 Safari/605.1.15",
  "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/130.0.0.0 Safari/537.36 Edg/130.0.0.0"
)

get_random_ua <- function() {
  sample(.USER_AGENTS, 1L)
}

build_scrape_headers <- function(ua = NULL) {
  if (is.null(ua)) ua <- get_random_ua()
  list(
    `User-Agent` = ua,
    `Accept` = "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,image/apng,*/*;q=0.8",
    `Accept-Language` = "pt-BR,pt;q=0.9,en-US;q=0.8,en;q=0.7",
    `Accept-Encoding` = "gzip, deflate",
    `Connection` = "keep-alive",
    `Upgrade-Insecure-Requests` = "1",
    `Sec-Fetch-Dest` = "document",
    `Sec-Fetch-Mode` = "navigate",
    `Sec-Fetch-Site` = "none",
    `Sec-Fetch-User` = "?1",
    `Cache-Control` = "max-age=0"
  )
}

# ── Função unificada de preenchimento de campos via IA ────────────────────────
# NOTA (BUG-02): o antigo contrato com `<<-` gerava "object 'target_df' not found"
# e o enriquecimento falhava silenciosamente. Agora as funções são puras:
# recebem df + campos inferidos e DEVOLVEM list(df, inferred).

# Preenche um campo com valor extraído pela IA.
# @return list(df, inferred) — data.frame atualizado + campos inferidos.
fill_ai_field <- function(field, value, overwrite = FALSE,
                          target_df, row_idx = 1L, inferred_fields) {
  if (is.null(value) || length(value) == 0) {
    return(list(df = target_df, inferred = inferred_fields))
  }
  if (length(value) > 1) {
    value <- paste(vapply(value, as.character, character(1)), collapse = "; ")
  } else {
    value <- as.character(value[[1]])
  }
  if (is.na(value) || !nzchar(trimws(value))) {
    return(list(df = target_df, inferred = inferred_fields))
  }

  if (field == "palavras_chave") {
    value <- gsub(",\\s*", "; ", value)
    value <- gsub(";+", ";", value)
  }

  if (!field %in% names(target_df)) {
    target_df[[field]] <- NA_character_
  }

  current <- target_df[[field]][[row_idx]]
  if (overwrite || is.null(current) || length(current) == 0 ||
    is.na(current) || !nzchar(trimws(as.character(current)))) {
    col <- target_df[[field]]
    col[[row_idx]] <- value
    target_df[[field]] <- col
    inferred_fields <- unique(c(inferred_fields, field))
  }
  list(df = target_df, inferred = inferred_fields)
}

# Aplica todos os campos de IA extraídos a um dataframe.
# @return list(df, inferred) — use o retorno (nunca confie em <<-).
apply_ai_fields_to_df <- function(ai, target_df, row_idx, inferred_fields) {
  st <- list(df = target_df, inferred = inferred_fields)
  step <- function(field, value, overwrite = FALSE) {
    st <<- fill_ai_field(field, value, overwrite = overwrite,
      target_df = st$df, row_idx = row_idx, inferred_fields = st$inferred)
  }

  step("titulo", ai$titulo_limpo, TRUE)
  step("descricao_resumida", ai$resumo, TRUE)
  step("palavras_chave", ai$palavras_chave, TRUE)
  step("elegibilidade", ai$elegibilidade, FALSE)
  step("area_tematica", ai$area_tematica, FALSE)
  step("tipo_oportunidade", ai$tipo_oportunidade, TRUE)
  # BUG-07: status_oportunidade NUNCA é preenchido por IA — o sistema deriva
  # por regra temporal (derive_status). O prompt v2 nem retorna esse campo.
  step("idioma", ai$idioma, TRUE)
  step("data_limite", ai$data_limite, TRUE)
  step("data_publicacao", ai$data_publicacao, TRUE)
  step("observacoes", ai$observacoes, FALSE)
  step("modalidade", ai$modalidade, TRUE)
  step("publico_alvo", ai$publico_alvo, TRUE)
  step("nivel_academico", ai$nivel_academico, TRUE)
  step("data_abertura", ai$data_abertura, TRUE)
  step("data_encerramento", ai$data_encerramento, TRUE)

  # valor_financiado e moeda (tipos especiais) — blindado contra vetores (IA retorna array)
  ai_val_raw <- ai$valor_financiado
  if (!is.null(ai_val_raw) && length(ai_val_raw) > 0) {
    v1 <- ai_val_raw[[1]]
    if (!is.na(v1)) {
      num <- suppressWarnings(as.numeric(v1))
      if (!is.na(num)) {
        if (!identical(st$df$valor_financiado[[row_idx]], num)) {
          vcol <- st$df$valor_financiado
          vcol[[row_idx]] <- num
          st$df$valor_financiado <- vcol
          st$inferred <- unique(c(st$inferred, "valor_financiado"))
        }
      }
    }
  }
  ai_curr_raw <- ai$moeda
  if (!is.null(ai_curr_raw) && length(ai_curr_raw) > 0) {
    c1 <- trimws(as.character(ai_curr_raw[[1]]))
    if (!is.na(c1) && nzchar(c1)) {
      if (!identical(st$df$moeda[[row_idx]], c1)) {
        mcol <- st$df$moeda
        mcol[[row_idx]] <- c1
        st$df$moeda <- mcol
        st$inferred <- unique(c(st$inferred, "moeda"))
      }
    }
  }

  invisible(st)
}


# --- Rate Limiting por Domínio ---

extract_domain <- function(url) {
  parsed <- tryCatch(xml2::url_parse(url), error = function(e) NULL)
  if (is.null(parsed) || length(parsed$server) == 0 || is.na(parsed$server[[1]]) || !nzchar(parsed$server[[1]])) {
    return("")
  }
  paste0(parsed$server[[1]], if (length(parsed$port) > 0 && !is.na(parsed$port[[1]])) paste0(":", parsed$port[[1]]))
}

DomainRateLimiter <- R6::R6Class("DomainRateLimiter",
  public = list(
    last_request = NULL,
    min_delay_same = NULL,
    min_delay_diff = NULL,
    last_domain = NULL,
    initialize = function(min_delay_same = 2.0, min_delay_diff = 0.5) {
      self$last_request <- new.env(parent = emptyenv())
      self$min_delay_same <- min_delay_same
      self$min_delay_diff <- min_delay_diff
      self$last_domain <- ""
    },
    wait_if_needed = function(url) {
      domain <- extract_domain(url)
      if (!nzchar(domain)) {
        return(invisible(NULL))
      }

      now <- as.numeric(Sys.time())
      last <- now
      if (exists(domain, envir = self$last_request, inherits = FALSE)) {
        last <- get(domain, envir = self$last_request, inherits = FALSE)
      }

      delay <- if (identical(domain, self$last_domain)) self$min_delay_same else self$min_delay_diff
      elapsed <- now - last
      if (elapsed < delay) {
        Sys.sleep(delay - elapsed)
      }

      assign(domain, as.numeric(Sys.time()), envir = self$last_request)
      self$last_domain <- domain
      invisible(NULL)
    }
  )
)

.scrape_rate_limiter <- DomainRateLimiter$new(
  min_delay_same = as.numeric(Sys.getenv("SCRAPE_DOMAIN_DELAY", "2.0")),
  min_delay_diff = as.numeric(Sys.getenv("SCRAPE_DIFF_DELAY", "0.5"))
)

is_plone_search_url <- function(url, current_url = NULL) {
  if (is.null(url) || !nzchar(url)) return(FALSE)
  u <- tolower(url)
  if (grepl("@@search", u, fixed = TRUE)) return(TRUE)
  if (grepl("/search\\?|/\\?q=|SearchableText=", u)) return(TRUE)
  if (!is.null(current_url) && nzchar(current_url)) {
    cu <- tolower(current_url)
    base_current <- sub("\\?.*", "", cu)
    base_target <- sub("\\?.*", "", u)
    if (identical(base_current, base_target)) return(FALSE)
  }
  FALSE
}

extract_inscricoes_dates <- function(text) {
  txt <- text %||% ""
  pattern <- "inscri[çc][õo]es?\\s*:\\s*(\\d{1,2}/\\d{1,2}/\\d{4})\\s*a\\s*(\\d{1,2}/\\d{1,2}/\\d{4})"
  m <- regmatches(txt, regexec(pattern, txt, ignore.case = TRUE))[[1]]
  if (length(m) == 3) {
    list(
      data_abertura = as.character(parse_date_safe(m[2])),
      data_limite = as.character(parse_date_safe(m[3]))
    )
  } else {
    list(data_abertura = NA_character_, data_limite = NA_character_)
  }
}

# ─── Extração contextual de datas (corrige BUG-03) ─────────────────────────────
# Datas de rodapé / "última atualização" / resultados não podem virar o prazo.
# Procuramos datas apenas em janelas de ±window chars em torno de keywords de prazo
# e filtramos por plausibilidade (hoje-2a .. hoje+2a).

extract_dates_contextual <- function(text, window = 120L, log_path = NULL) {
  txt <- normalize_lines_ws(text %||% "")
  if (!nzchar(txt)) {
    return(as.Date(character()))
  }
  # Reunir quebras de linha suaves dentro de datas em PT/EN (ex.: "17 de fevereiro\nde 2027")
  txt <- gsub("(?i)(\\b\\d{1,2}\\s+de\\s+[[:alpha:]\u00e7]+)\\s*\n\\s*(de\\s+\\d{4}\\b)", "\\1 \\2", txt, perl = TRUE)
  txt <- gsub("(?i)(at[\u00e9e](?:\\s+o\\s+dia)?)\\s*\n\\s*(\\d{1,2}\\b)", "\\1 \\2", txt, perl = TRUE)
  # Split cleanly per line/sentence first so sibling rows (e.g., Resultado on next line) never taint Submissao.
  clauses <- unlist(strsplit(txt, "\n|(?<=[[:alnum:])])\\.\\s+(?=[[:upper:]])", perl = TRUE))
  clauses <- trimws(clauses)
  clauses <- clauses[nzchar(clauses)]
  if (length(clauses) == 0L) {
    return(as.Date(character()))
  }
  kw_pat <- paste0(
    "(?:\\b(?:prazo|prazos|deadline|deadlines|submiss\\w*|inscri\\w*|until|due\\s*date|due|target\\s*date|",
    "closing\\s*date|closing|close\\s*date|closes\\s+on|closed\\s*:|t[eé]rmino|termino|encerramento|",
    "data\\s+final|data[-\\s]+limite|fechamento|postagem|cronograma|envio\\s+d[ae]s?\\s+proposta\\w*|",
    "apply\\s+by|candidat\\w*|nomination\\s+deadline|application\\s+deadline|bewerbungsfrist|frist|cutoff|apq)|at[eé]|ate)"
  )
  # Cláusulas puramente administrativas (resultado/atualização/publicação) sem menção de envio são descartadas.
  excl_only <- "atualiz|last updated|resultado|recurso|homologa|divulga|vigencia|publicad|published|posted date|archive date|emitid|assinad|impress|gabarito|classificad|award notif"
  strong_sub <- "envio d[ae]s? proposta|submiss\\w* d[ae]s? proposta|inscri\\w*.*at[eé]|prazo final|prazo limite|data[-\\s]+limite|data final|closing date|submission deadline|application deadline|nomination deadline|t[eé]rmino do prazo|closed\\s*:"
  kept <- character()
  n_cl <- length(clauses)
  for (ci in seq_len(n_cl)) {
    cl <- clauses[[ci]]
    if (!grepl(kw_pat, cl, ignore.case = TRUE, perl = TRUE)) next
    cl_norm <- normalize_text(cl)
    if (grepl(excl_only, cl_norm, perl = TRUE) && !grepl(strong_sub, cl_norm, perl = TRUE)) next
    # Se a linha introduz um rótulo forte de prazo (sem data própria nem pipe de tabela já preenchido), olhar a próxima linha não-excluída
    if (length(extract_dates_from_text(cl)) == 0L && grepl(strong_sub, cl_norm, perl = TRUE) && ci < n_cl) {
      nxt <- clauses[[ci + 1L]]
      nxt_n <- normalize_text(nxt)
      if (!grepl(excl_only, nxt_n, perl = TRUE) && !grepl("\\|", nxt)) {
        kept <- c(kept, substr(paste(cl, nxt), 1L, window * 2L + 80L))
      }
      next
    }
    if (nchar(cl) <= (window * 2L + 40L)) {
      kept <- c(kept, cl)
    } else {
      matches <- gregexpr(kw_pat, cl, ignore.case = TRUE, perl = TRUE)[[1]]
      if (length(matches) > 0L && matches[[1]] != -1L) {
        for (pos in matches) {
          start <- max(1L, pos - window)
          end <- min(nchar(cl), pos + window)
          sub_w <- substr(cl, start, end)
          sub_n <- normalize_text(sub_w)
          if (grepl(excl_only, sub_n, perl = TRUE) && !grepl(strong_sub, sub_n, perl = TRUE)) next
          kept <- c(kept, sub_w)
        }
      }
    }
  }
  if (length(kept) == 0L) {
    return(as.Date(character()))
  }
  all_dates <- unique(extract_dates_from_text(paste(kept, collapse = "\n")))
  all_dates <- all_dates[!is.na(all_dates)]
  hoje <- status_today()
  # Ignorar citações legais antigas (ex: Recomendação CE 2003); aceitar 10 anos até +3 anos, mínimo 2015
  min_dt <- max(as.Date("2015-01-01"), hoje - 3650)
  all_dates <- all_dates[all_dates >= min_dt & all_dates <= (hoje + 1095)]
  sort(all_dates)
}

assert_date_plausibility <- function(dates, log_path = NULL) {
  # Semântica do spec: datas fora de hoje-2a..hoje+2a são descartadas.
  if (length(dates) == 0L) {
    return(as.Date(character()))
  }
  hoje <- status_today()
  keep <- dates >= (hoje - 730) & dates <= (hoje + 730)
  out <- dates[!is.na(keep) & keep]
  if (!is.null(log_path) && any(!keep | is.na(keep))) {
    log_write(log_path, "WARN", sprintf("%d data(s) rejeitada(s) por janela de plausibilidade (hoje-2a..hoje+2a).", sum(!keep | is.na(keep))))
  }
  out
}

# Sanity check: ano do título (ex: "Nº 24/2026" -> 2026) vs ano do prazo (±1 ano).
validate_date_consistency <- function(titulo, data_limite) {
  if (is.null(titulo) || is.na(titulo) || !nzchar(as.character(titulo))) {
    return(TRUE)
  }
  dl <- parse_date_safe(data_limite)
  if (length(dl) > 1L) dl <- dl[[1L]]
  if (is.na(dl)) {
    return(TRUE)
  }
  ano_titulo <- suppressWarnings(as.numeric(stringr::str_extract(as.character(titulo), "\\b20[0-9]{2}\\b")))
  if (length(ano_titulo) == 0L || is.na(ano_titulo[[1]])) {
    return(TRUE)
  }
  ano_prazo <- as.integer(format(dl, "%Y"))
  if (is.na(ano_prazo)) {
    return(TRUE)
  }
  abs(ano_titulo[[1]] - ano_prazo) <= 1L
}

# ─── Camada de Qualidade de Dados (MELHORIA-02) ───────────────────────────────

compute_data_quality_score <- function(record) {
  score <- 100L
  flags <- character()
  titulo <- record$titulo %||% NA_character_
  dl <- parse_date_safe(record$data_limite %||% NA)
  if (length(dl) > 1L) dl <- dl[[1L]]
  dp <- parse_date_safe(record$data_publicacao %||% NA)
  if (length(dp) > 1L) dp <- dp[[1L]]

  if (is.na(dl)) {
    score <- max(0L, score - 30L)
    flags <- c(flags, "sem_data_limite")
  }
  if (!is.na(dl) && !isTRUE(validate_date_consistency(titulo, dl))) {
    score <- max(0L, score - 20L)
    flags <- c(flags, "data_inconsistente")
  }
  if (!is.na(dp) && !is.na(dl) && dp > dl) {
    score <- max(0L, score - 25L)
    flags <- c(flags, "pub_depois_prazo")
  }
  if (!is.na(dl)) {
    diff_days <- as.integer(dl - status_today())
    if (!is.na(diff_days) && (diff_days < -365L || diff_days > 730L)) {
      score <- max(0L, score - 15L)
      flags <- c(flags, "prazo_fora_janela")
    }
  }
  list(score = score, flags = unique(flags))
}

quality_badge_html <- function(quality) {
  if (is.null(quality)) {
    return("")
  }
  sc <- as.integer(quality$score %||% 100L)
  if (!is.na(sc) && sc >= 70L) {
    return("")
  }
  flags <- paste(quality$flags %||% character(), collapse = ", ")
  sprintf(
    "<span class='badge badge-warning' style='background:#f59e0b; color:#1c1917; border-radius:9999px; padding:2px 8px; font-size:0.7rem;' title='Flags: %s'>Qualidade: %d%%</span>",
    htmltools::htmlEscape(flags %||% ""),
    ifelse(is.na(sc), 0L, sc)
  )
}

# ─── Categorização e Inferência por Campi (Sertão, Aeroespacial, Mar, Digital, Park) ──

infer_campus_from_record <- function(titulo = "", descricao = "", area_tematica = "", palavras_chave = "", fonte_oficial = "", entidade = "") {
  # R05: evidência = OBJETO (título/descrição/área/palavras-chave). Fonte, entidade/financiador,
  # menus e rodapés NÃO são evidência de tema (parâmetros mantidos por compatibilidade, ignorados).
  # Sem evidência => NA ("Não classificado"); nunca força "Sede e Park".
  cand <- infer_campus_candidates(titulo, descricao, area_tematica, palavras_chave)
  if (nrow(cand) == 0L) return(NA_character_)
  paste(cand$campus, collapse = "; ")
}

campus_badge_html <- function(campus_str) {
  if (is.null(campus_str) || length(campus_str) == 0L || is.na(campus_str) || !nzchar(trimws(campus_str))) {
    return("<span class='badge bg-light text-secondary' style='font-size:0.75rem;' title='Sem evidência temática no objeto do edital'>Não classificado</span>")
  }
  parts <- safe_split(campus_str, pattern = "[;,]+")
  badges <- vapply(parts, function(c_name) {
    c_clean <- trimws(c_name)
    if (c_clean == "Aeroespacial") {
      "<span class='badge' style='background-color:#0284c7; color:white; font-size:0.75rem; margin-right:3px;'>🚀 Aeroespacial</span>"
    } else if (c_clean == "Sertão") {
      "<span class='badge' style='background-color:#15803d; color:white; font-size:0.75rem; margin-right:3px;'>🌾 Sertão</span>"
    } else if (c_clean == "Mar") {
      "<span class='badge' style='background-color:#0d9488; color:white; font-size:0.75rem; margin-right:3px;'>🌊 Mar</span>"
    } else if (c_clean == "Digital") {
      "<span class='badge' style='background-color:#4f46e5; color:white; font-size:0.75rem; margin-right:3px;'>💻 Digital</span>"
    } else if (c_clean %in% c("Park", "Sede e Park")) {
      "<span class='badge' style='background-color:#d97706; color:white; font-size:0.75rem; margin-right:3px;'><img src='logos/logo.png' alt='CIMATEC' style='height:12px; margin-right:4px; vertical-align:middle; filter: brightness(0) invert(1);'>Sede e Park</span>"
    } else if (c_clean %in% c("Startups", "Startup")) {
      "<span class='badge' style='background-color:#7c3aed; color:white; font-size:0.75rem; margin-right:3px;'>💡 Startups</span>"
    } else if (c_clean %in% c("Universidade", "Universidade SENAI CIMATEC")) {
      "<span class='badge' style='background-color:#0f766e; color:white; font-size:0.75rem; margin-right:3px;'>🎓 Universidade</span>"
    } else {
      cimatec_icon <- "<img src='logos/logo.png' alt='CIMATEC' style='height:12px; margin-right:4px; vertical-align:middle; filter: brightness(0) invert(1);'>"
      sprintf("<span class='badge bg-secondary' style='font-size:0.75rem; margin-right:3px;'>%s%s</span>", cimatec_icon, htmltools::htmlEscape(c_clean))
    }
  }, character(1))
  paste(badges, collapse = " ")
}


# ─── Tipologia padronizada de oportunidades (Radar da Inovação / NEI) ─────────
# As fontes gravam `tipo_oportunidade` em formatos heterogêneos ("grant",
# "edital", "chamada_publica", "Edital de Fomento", "bolsa_estudo", "award"...).
# Esta função converte qualquer valor bruto + título/descrição para a lista
# oficial de categorias definida pelo NEI:
TIPOS_OPORTUNIDADE <- c(
  "Bolsas",
  "Fomento à pesquisa",
  "Fomento a eventos",
  "Financiamento",
  "Subvenção econômica",
  "Prêmio",
  "Licitação",
  "Incentivos fiscais à PD&I",
  "Capital de risco",
  "Outros"
)

.tipo_norm <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- tolower(gsub("[_\\s]+", " ", x, perl = TRUE))
  trimws(x)
}

# tipo: valor bruto da coluna tipo_oportunidade
# texto: título (+ descrição) usado para desambiguar tipos genéricos
classify_tipo_oportunidade <- function(tipo, texto = "", titulo = texto, entidade = "") {
  n <- max(length(tipo), length(texto), length(titulo), length(entidade))
  if (n == 0L) return(character())
  tipo <- rep_len(as.character(tipo), n)
  texto <- rep_len(as.character(texto), n)
  t <- .tipo_norm(tipo)
  x <- .tipo_norm(texto)
  ttl <- .tipo_norm(rep_len(as.character(titulo), n))
  ent <- .tipo_norm(rep_len(as.character(entidade), n))
  both <- paste(t, x)

  out <- rep(NA_character_, n)
  set <- function(cond, val) {
    cond <- cond & is.na(out)
    cond[is.na(cond)] <- FALSE
    out[cond] <<- val
  }
  has <- function(s, pat) grepl(pat, s, perl = TRUE)

  # 0. Já está na tipologia oficial
  ja_ok <- match(.tipo_norm(tipo), .tipo_norm(TIPOS_OPORTUNIDADE))
  out[!is.na(ja_ok)] <- TIPOS_OPORTUNIDADE[ja_ok[!is.na(ja_ok)]]

  # 1. Pelo tipo informado pela fonte (sinais inequívocos)
  set(has(t, "licita|pregao|cpsi|encomenda tecnologica|compra publica|procurement|tender"), "Licitação")
  set(has(t, "premi|award|prize|recogni"), "Prêmio")
  set(has(t, "lei do bem|incentivo fiscal|tax"), "Incentivos fiscais à PD&I")
  set(has(t, "capital de risco|venture|equity|investimento"), "Capital de risco")
  set(has(t, "^subven|subvencao economica"), "Subvenção econômica")
  set(has(t, "bolsa|beca|fellowship|scholarship|msca|doctoral|estagio|pos-?doutor"), "Bolsas")
  set(has(t, "^financiamento|reembolsavel$") & !has(t, "nao reembolsavel"), "Financiamento")

  # 2. Pelo conteúdo (título/descrição), para tipos genéricos (edital, grant, chamada, vazio)
  set(has(x, "\\b(licitacao|pregao eletronico|pregao|tomada de precos|concorrencia publica|dispensa de licitacao|cpsi|contrato publico para solucao inovadora|encomenda tecnologica)\\b"), "Licitação")
  set(has(x, "\\b(premio|premiacao|prize)\\b") | has(ttl, "\\baward\\b") & !has(ttl, "manage your award"), "Prêmio")
  set(has(x, "\\b(lei do bem|incentivos? fisca(l|is)|rota 2030|programa mover|beneficio fiscal|deducao fiscal)\\b"), "Incentivos fiscais à PD&I")
  set(has(ttl, "^fip\\b|\\bfip ") | has(x, "\\b(capital de risco|venture capital|corporate venture|capital semente|seed capital|fundo de investimento|investimento em startups?|equity)\\b"), "Capital de risco")
  set(has(ttl, "\\b(apoio|promocao|realizacao|organizacao|participacao)( (a|de|em|para))? (eventos?|congressos?|seminarios?|simposios?|workshops?|conferencias?|feiras?|olimpiadas?|reunioes cientificas)\\b|\\b(paep|arc)\\b|support for (conferences?|workshops?|events?)|conference support|travel grants?"), "Fomento a eventos")
  set(has(x, "\\b(bolsas?|fellowships?|scholarships?|becas?|pos-?doutorado|postdoc(toral)?|doutorado sanduiche|mestrado|iniciacao cientifica|marie sklodowska|msca|estagio)\\b"), "Bolsas")
  set(has(x, "\\b(subvencao|subvencao economica|tecnova|centelha|catalisa|mais inovacao|pipe)\\b"), "Subvenção econômica")
  set(has(x, "\\b(financiamento reembolsavel|linha de credito|credito|emprestimo|reembolsavel|bndes (mais inovacao|fundo clima)|finame|loan)\\b") &
        !has(x, "nao reembolsavel|non-?reimbursable"), "Financiamento")

  # 3. Tipos genéricos de chamada de P&D => Fomento à pesquisa
  set(has(t, "^(edital|chamada|chamada publica|grant|grants|apoio institucional|nao reembolsavel|cooperacao|research)") |
        has(t, "fomento|pesquisa|desenvolvimento|cientific"), "Fomento à pesquisa")
  set(has(x, "\\b(chamada|edital|grant|funding opportunity|call for proposals|nofo|horizon|pesquisa|research|p&d|pd&i|inovacao)\\b"), "Fomento à pesquisa")

  # 4. Sem tipo informado, mas publicado por agência de fomento à pesquisa
  set(has(ent, "horizon|european commission|comissao europeia|\\berc\\b|\\beic\\b|cnpq|capes|\\bfap|finep|\\bnsf\\b|\\bdoe\\b|darpa|embrapii|grants\\.gov|daad|humboldt|undp|sigitec"), "Fomento à pesquisa")

  out[is.na(out)] <- "Outros"
  out
}

# Aplica a tipologia a um data.frame de oportunidades, preservando o valor bruto
# em `tipo_oportunidade_fonte` para auditoria.
normalize_tipo_oportunidade_df <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(df)
  if (!"tipo_oportunidade" %in% names(df)) df$tipo_oportunidade <- NA_character_
  col <- function(nm) if (nm %in% names(df)) as.character(df[[nm]]) else rep("", nrow(df))
  if (!"tipo_oportunidade_fonte" %in% names(df)) df$tipo_oportunidade_fonte <- df$tipo_oportunidade
  texto <- paste(col("titulo"), col("descricao_resumida"))
  df$tipo_oportunidade <- classify_tipo_oportunidade(
    df$tipo_oportunidade_fonte, texto,
    titulo = col("titulo"),
    entidade = paste(col("entidade"), col("fonte_oficial"))
  )
  df
}

# Texto curto para a coluna "Objeto de Financiamento" das abas temáticas:
# descreve o que o edital financia, a partir do resumo da oportunidade.
objeto_financiamento_curto <- function(descricao, max_chars = 220L) {
  x <- as.character(descricao)
  x[is.na(x)] <- ""
  x <- gsub("<[^>]+>", " ", x)
  x <- gsub("\\s+", " ", trimws(x))
  vazio <- !nzchar(x) | x %in% c("NA", "Resumo não disponível.", "Resumo não disponível")
  x <- ifelse(nchar(x) > max_chars, paste0(substr(x, 1L, max_chars - 3L), "..."), x)
  x <- htmltools::htmlEscape(x)
  x[vazio] <- "Consulte o edital para o objeto de financiamento."
  x
}


# ─── Palavras-chave de busca por campus (revisão NEI, nov/2026) ──────────────
# Consultas booleanas oficiais. Usadas (1) no filtro "Campi SENAI CIMATEC" do
# sidebar e no gerador de relatório e (2) como Buscas Salvas pré-cadastradas.
CAMPUS_SEARCH_QUERIES <- list(
  "Sertão" = "(semiárido OR \"semi-arid\" OR semiárido OR sertão OR seca OR drought OR sequía OR estiagem OR dessalinização OR desalination OR desalinización OR \"reúso de água\" OR \"water reuse\" OR \"reutilización de agua\" OR cisternas OR irrigação OR irrigation OR irrigación OR gotejamento OR \"drip irrigation\" OR \"riego por goteo\" OR \"agricultura familiar\" OR \"family farming\" OR \"agricultura familiar\" OR PRONAMP OR agroecologia OR agroecology OR agroecología OR caprino OR ovinocultura OR \"goat farming\" OR \"sheep farming\" OR apicultura OR beekeeping OR apicultura OR mandioca OR cassava OR yuca OR \"palma forrageira\" OR \"prickly pear\" OR \"convivência com o semiárido\" OR \"segurança alimentar\" OR \"food security\" OR \"seguridad alimentaria\" OR \"energia solar\" OR \"solar energy\" OR \"energía solar\" OR fotovoltaica OR photovoltaic OR fotovoltaica OR \"energia eólica\" OR \"wind energy\" OR \"energía eólica\" OR biomassa OR biomass OR biomasa OR biogás OR biogas OR biogás OR \"tecnologia social\" OR \"social technology\" OR \"tecnología social\" OR \"inclusão produtiva\" OR desertificação OR desertification OR desertificación OR caatinga OR fitoterapia OR phytotherapy OR fitoterapia OR \"plantas medicinais\" OR \"medicinal plants\" OR \"plantas medicinales\" OR \"cerâmica vermelha\" OR \"cooperativismo rural\" OR \"economia solidária\" OR \"solidarity economy\" OR \"economía solidaria\" OR \"saneamento rural\" OR \"rural sanitation\" OR \"saneamiento rural\" OR \"adaptação climática\" OR \"climate adaptation\" OR \"adaptación climática\" OR \"resiliência hídrica\" OR \"water resilience\" OR \"resiliencia hídrica\" OR \"barragem subterrânea\" OR \"captação de água de chuva\" OR \"rainwater harvesting\" OR \"cosecha de agua de lluvia\" OR \"poço artesiano\" OR \"pecuária de sequeiro\" OR \"dryland livestock\" OR silagem OR silage OR ensilaje OR fenação OR \"quintais produtivos\" OR umbu OR licuri OR sisal OR \"algodão agroecológico\" OR \"recarga de aquífero\" OR \"aquifer recharge\" OR \"recarga de acuífero\" OR \"São Francisco\" OR \"revitalização do São Francisco\" OR \"mandala produtiva\")",
  "Aeroespacial" = "(aeroespacial OR aerospace OR aeroespacial OR aviação OR aviation OR aviación OR aeronáutica OR aeronautics OR aeronáutica OR propulsão OR propulsion OR propulsión OR foguete OR rocket OR cohete OR lançador OR launcher OR lanzador OR satélite OR satellite OR satélite OR orbital OR suborbital OR \"compósitos aeroespaciais\" OR \"aerospace composites\" OR \"compuestos aeroespaciales\" OR \"fibra de carbono\" OR \"carbon fiber\" OR \"fibra de carbono\" OR \"manufatura aditiva aeroespacial\" OR \"aerospace additive manufacturing\" OR \"impressão 3D metálica\" OR \"metal 3D printing\" OR aviónica OR avionics OR aviónica OR drone OR drones OR VANT OR UAV OR UAS OR RPAS OR fuselagem OR fuselage OR fuselaje OR aerodinâmica OR aerodynamics OR aerodinámica OR aeroestruturas OR aerostructures OR aeroestructuras OR \"turbina aeronáutica\" OR \"aircraft turbine\" OR \"motor foguete\" OR \"rocket engine\" OR \"motor cohete\" OR \"propelente sólido\" OR \"solid propellant\" OR \"propelente líquido\" OR \"liquid propellant\" OR \"ensaios não destrutivos\" OR \"non-destructive testing\" OR NDT OR \"ensayos no destructivos\" OR \"certificação aeronáutica\" OR \"aeronautical certification\" OR \"certificación aeronáutica\" OR \"navegação inercial\" OR \"inertial navigation\" OR \"navegación inercial\" OR telemetria OR telemetry OR telemetría OR radar OR \"imageamento orbital\" OR \"orbital imaging\" OR \"guerra eletrônica\" OR \"electronic warfare\" OR \"guerra electrónica\" OR \"munição inteligente\" OR \"smart munition\" OR \"blindagem balística\" OR \"ballistic armor\" OR \"blindaje balístico\" OR C4ISR OR MRO OR \"manutenção aeronáutica\" OR \"aircraft maintenance\" OR \"mantenimiento aeronáutico\" OR microgravidade OR microgravity OR microgravedad OR \"observação da Terra\" OR \"Earth observation\" OR \"observación de la Tierra\" OR \"comunicação por satélite\" OR \"satellite communication\" OR \"comunicación por satélite\" OR Alcântara OR AEB OR DCTA OR INPE OR \"órbita LEO\" OR \"órbita GEO\" OR \"constelação de satélites\" OR \"satellite constellation\" OR \"constelación de satélites\" OR \"estação terrena\" OR \"ground station\" OR \"estación terrena\" OR GNSS OR payload OR \"carga útil\" OR \"controle de voo\" OR \"flight control\" OR \"control de vuelo\" OR \"veículo aéreo autônomo\" OR \"autonomous aerial vehicle\" OR \"vehículo aéreo autónomo\" OR \"proteção térmica\" OR \"thermal protection\" OR \"protección térmica\")",
  "Mar" = "(oceanografia OR oceanography OR oceanografía OR \"economia azul\" OR \"blue economy\" OR \"economía azul\" OR aquicultura OR aquaculture OR acuicultura OR maricultura OR mariculture OR maricultura OR \"biotecnologia marinha\" OR \"marine biotechnology\" OR \"biotecnología marina\" OR \"microalgas marinhas\" OR \"marine microalgae\" OR \"microalgas marinas\" OR manguezal OR mangrove OR manglar OR \"recifes de coral\" OR \"coral reefs\" OR \"arrecifes de coral\" OR \"energia maremotriz\" OR \"tidal energy\" OR \"energía mareomotriz\" OR \"eólica offshore\" OR \"offshore wind\" OR \"eólica offshore\" OR \"engenharia naval\" OR \"naval engineering\" OR \"ingeniería naval\" OR \"construção naval\" OR shipbuilding OR \"construcción naval\" OR \"plataforma offshore\" OR \"offshore platform\" OR \"plataforma offshore\" OR ROV OR AUV OR \"veículo subaquático\" OR \"underwater vehicle\" OR \"vehículo subacuático\" OR \"robótica submarina\" OR \"underwater robotics\" OR \"robótica submarina\" OR \"pré-sal\" OR \"pre-salt\" OR \"presal\" OR subsea OR \"dutos submarinos\" OR \"subsea pipelines\" OR \"ductos submarinos\" OR risers OR \"descomissionamento offshore\" OR \"offshore decommissioning\" OR \"desmantelamiento offshore\" OR \"sísmica marinha\" OR \"marine seismic\" OR \"sísmica marina\" OR hidrografia OR hydrography OR hidrografía OR batimetria OR bathymetry OR batimetría OR \"monitoramento costeiro\" OR \"coastal monitoring\" OR \"monitoreo costero\" OR \"poluição marinha\" OR \"marine pollution\" OR \"contaminación marina\" OR \"derramamento de óleo\" OR \"oil spill\" OR \"derrame de petróleo\" OR \"remediação marinha\" OR \"dessalinização de água do mar\" OR \"seawater desalination\" OR \"desalinización de agua de mar\" OR \"mineração submarina\" OR \"deep sea mining\" OR \"minería submarina\" OR \"erosão costeira\" OR \"coastal erosion\" OR \"erosión costera\" OR \"carbono azul\" OR \"blue carbon\" OR \"carbono azul\" OR sonar OR \"acústica submarina\" OR \"underwater acoustics\" OR \"acústica submarina\" OR \"cabos submarinos\" OR \"submarine cables\" OR \"cables submarinos\" OR carcinicultura OR \"shrimp farming\" OR camaronicultura OR \"piscicultura marinha\" OR \"marine fish farming\" OR \"piscicultura marina\" OR ostreicultura OR \"oyster farming\" OR ostricultura OR aquaponia OR aquaponics OR acuaponía OR \"terminal portuário\" OR \"port terminal\" OR \"terminal portuario\" OR dragagem OR dredging OR dragado OR \"cabotagem\" OR \"cabotage\" OR cabotaje OR FPSO OR FLNG OR \"umbilical submarino\" OR \"subsea umbilical\" OR \"árvore de natal molhada\" OR \"subsea christmas tree\" OR BOP OR \"blowout preventer\" OR \"perfuração offshore\" OR \"offshore drilling\" OR \"perforación offshore\" OR \"completação submarina\" OR \"subsea completion\" OR \"mergulho saturado\" OR \"saturation diving\" OR \"buceo de saturación\" OR \"plataforma continental\" OR \"continental shelf\" OR \"plataforma continental\" OR \"zona econômica exclusiva\" OR ZEE OR EEZ OR \"Amazônia Azul\" OR CIRM OR PROMAR OR \"biodiversidade marinha\" OR \"marine biodiversity\" OR \"biodiversidad marina\")",
  "Digital" = "(\"transformação digital\" OR \"digital transformation\" OR \"transformación digital\" OR \"indústria 4.0\" OR \"industry 4.0\" OR \"industria 4.0\" OR \"indústria 5.0\" OR \"industry 5.0\" OR \"industria 5.0\" OR \"IoT industrial\" OR \"industrial IoT\" OR IIoT OR \"inteligência artificial\" OR \"artificial intelligence\" OR \"inteligencia artificial\" OR \"machine learning\" OR \"aprendizado de máquina\" OR \"aprendizaje automático\" OR \"deep learning\" OR \"aprendizado profundo\" OR \"aprendizaje profundo\" OR \"redes neurais artificiais\" OR \"artificial neural networks\" OR \"redes neuronales artificiales\" OR \"visão computacional\" OR \"computer vision\" OR \"visión computacional\" OR \"processamento de linguagem natural\" OR \"natural language processing\" OR NLP OR \"ciência de dados\" OR \"data science\" OR \"ciencia de datos\" OR \"big data\" OR analytics OR \"computação em nuvem\" OR \"cloud computing\" OR \"computación en la nube\" OR \"edge computing\" OR \"cibersegurança industrial\" OR \"industrial cybersecurity\" OR \"ciberseguridad industrial\" OR \"segurança da informação\" OR \"information security\" OR \"seguridad de la información\" OR LGPD OR GDPR OR blockchain OR \"automação industrial\" OR \"industrial automation\" OR \"automatización industrial\" OR RPA OR cobot OR \"gêmeo digital\" OR \"digital twin\" OR \"gemelo digital\" OR \"realidade aumentada\" OR \"augmented reality\" OR \"realidad aumentada\" OR \"realidade virtual\" OR \"virtual reality\" OR \"realidad virtual\" OR \"5G industrial\" OR 6G OR \"computação quântica\" OR \"quantum computing\" OR \"computación cuántica\" OR semicondutores OR semiconductors OR semiconductores OR microeletrônica OR microelectronics OR microelectrónica OR FPGA OR \"manufatura inteligente\" OR \"smart manufacturing\" OR \"manufactura inteligente\" OR \"smart factory\" OR \"fábrica inteligente\" OR \"cidade inteligente\" OR \"smart city\" OR \"ciudad inteligente\" OR SCADA OR PLC OR CLP OR \"OPC UA\" OR MQTT OR \"data lake\" OR \"data warehouse\" OR MLOps OR \"IA generativa\" OR \"generative AI\" OR \"IA generativa\" OR LLM OR \"sistemas ciber-físicos\" OR \"cyber-physical systems\" OR \"sistemas ciberfísicos\" OR MES OR \"manutenção preditiva\" OR \"predictive maintenance\" OR \"mantenimiento predictivo\" OR \"manutenção prescritiva\" OR \"prescriptive maintenance\" OR \"machine vision\" OR \"rastreabilidade digital\" OR \"digital traceability\" OR \"trazabilidad digital\" OR \"digital thread\" OR \"fábrica conectada\" OR \"connected factory\" OR \"fábrica conectada\" OR \"integração OT-IT\" OR \"OT-IT integration\" OR \"integración OT-IT\" OR PROFINET OR \"EtherNet/IP\" OR TSN OR \"time sensitive networking\")",
  "SENAI CIMATEC (amplo)" = "(\"pesquisa aplicada\" OR \"applied research\" OR \"investigación aplicada\" OR \"desenvolvimento tecnológico\" OR \"technological development\" OR \"desarrollo tecnológico\" OR PD&I OR R&D OR I+D OR \"manufatura avançada\" OR \"advanced manufacturing\" OR \"manufactura avanzada\" OR \"manufatura aditiva\" OR \"additive manufacturing\" OR \"computação quântica\" OR \"quantum computing\" OR \"computación cuántica\" OR \"comunicação quântica\" OR \"quantum communication\" OR \"inteligência artificial\" OR \"artificial intelligence\" OR \"inteligencia artificial\" OR \"ciência de dados\" OR \"data science\" OR cibersegurança OR cybersecurity OR robótica OR robotics OR supercomputação OR HPC OR \"hidrogênio verde\" OR \"green hydrogen\" OR \"hidrógeno verde\" OR descarbonização OR decarbonization OR descarbonización OR \"economia circular\" OR \"circular economy\" OR \"economía circular\" OR \"economia azul\" OR \"blue economy\" OR \"economía azul\" OR bioeconomia OR bioeconomy OR bioeconomía OR \"veículos elétricos\" OR \"electric vehicles\" OR \"veículos autônomos\" OR petroquímica OR \"petróleo e gás\" OR ESG OR BIM OR TRL OR \"metrologia industrial\" OR \"industrial metrology\" OR \"ensaio laboratorial\" OR calibração OR prototipagem OR \"planta piloto\" OR \"transferência de tecnologia\" OR \"technology transfer\" OR \"transferencia de tecnología\" OR patente OR \"cátedra\" OR \"endowed chair\" OR \"research chair\" OR \"cátedra universitaria\" OR \"bolsa de pesquisa\" OR \"research grant\" OR \"research fellowship\" OR \"beca de investigación\" OR \"iniciação científica\" OR PIBIC OR \"undergraduate research\" OR \"iniciación científica\" OR \"iniciação tecnológica\" OR PIBITI OR \"iniciación tecnológica\" OR graduação OR undergraduate OR pregrado OR mestrado OR \"master's degree\" OR maestría OR doutorado OR PhD OR doctorado OR \"pós-doutorado\" OR postdoctoral OR postdoc OR posdoctorado OR MBA OR MBI OR MTI OR especialização OR specialization OR especialización OR \"cursos de línguas\" OR \"curso de idiomas\" OR \"language course\" OR \"foreign language\" OR \"enseñanza de idiomas\" OR \"mobilidade acadêmica\" OR \"academic mobility\" OR \"movilidad académica\" OR \"cooperação internacional\" OR EMBRAPII OR FINEP OR CNPq OR FAPESB OR SECTI OR INOVATEC OR BNDES OR MCTI OR GETEC OR MPDS OR \"subvenção econômica\" OR \"chamada pública\" OR \"public call\" OR \"convocatoria pública\" OR \"edital de inovação\" OR \"encomenda tecnológica\" OR ICT OR \"hub de inovação\" OR aceleradora OR incubadora OR startup OR \"spin-off\")",
  "Universidade" = "(universidade OR university OR universidad OR \"ensino superior\" OR \"higher education\" OR \"educación superior\" OR \"cátedra\" OR \"cátedra universitaria\" OR \"endowed chair\" OR \"research chair\" OR \"bolsa de pesquisa\" OR \"bolsas de pesquisa\" OR \"research grant\" OR \"research fellowship\" OR \"research scholarship\" OR \"beca de investigación\" OR \"becas de investigación\" OR \"bolsa de estudo\" OR \"bolsas de estudo\" OR scholarship OR fellowship OR \"beca de estudio\" OR stipend OR \"graduação\" OR \"graduacao\" OR undergraduate OR bachelor OR \"bachelor's\" OR \"undergraduate program\" OR pregrado OR \"grado universitario\" OR \"trilhas acadêmicas\" OR \"trilhas profissionais\" OR mestrado OR \"mestrado acadêmico\" OR \"mestrado profissional\" OR \"master's degree\" OR \"master degree\" OR \"graduate degree\" OR maestría OR máster OR \"stricto sensu\" OR doutorado OR \"doutorado industrial\" OR doctorate OR doctoral OR PhD OR doctorado OR \"pós-doutorado\" OR \"pós doutorado\" OR \"pós-doc\" OR \"pós doc\" OR posdoc OR postdoc OR postdoctoral OR posdoctorado OR \"post-doctoral\" OR MBA OR MBI OR MTI OR \"executive MBA\" OR \"business school\" OR especialização OR especializacao OR specialization OR \"pós-graduação\" OR \"lato sensu\" OR postgraduate OR posgrado OR especialización OR \"iniciação científica\" OR \"iniciacao cientifica\" OR PIBIC OR \"undergraduate research\" OR \"early career research\" OR \"iniciación científica\" OR \"semillero de investigación\" OR \"iniciação tecnológica\" OR \"iniciacao tecnologica\" OR PIBITI OR \"technological initiation\" OR \"iniciación tecnológica\" OR \"cursos de línguas\" OR \"curso de línguas\" OR \"cursos de idiomas\" OR \"curso de idiomas\" OR \"ensino de idiomas\" OR \"núcleo de idiomas\" OR \"language course\" OR \"language courses\" OR \"language training\" OR \"foreign language\" OR \"english proficiency\" OR \"enseñanza de idiomas\" OR \"cursos de lenguas\" OR \"proficiência em idiomas\" OR \"mobilidade acadêmica\" OR \"academic mobility\" OR \"movilidad académica\" OR intercâmbio OR \"student exchange\" OR \"visiting researcher\" OR \"pesquisador visitante\" OR \"cooperação internacional\" OR \"international cooperation\" OR \"cooperación internacional\" OR \"modelagem computacional\" OR \"gestão e tecnologia industrial\" OR \"desenvolvimento sustentável\" OR \"computação quântica\" OR \"quantum computing\" OR \"ciência de dados\" OR \"data science\" OR \"inteligência artificial\" OR \"artificial intelligence\" OR cibersegurança OR cybersecurity OR robótica OR robotics OR \"hidrogênio verde\" OR \"green hydrogen\" OR descarbonização OR decarbonization OR \"economia circular\" OR \"circular economy\" OR \"economia azul\" OR \"blue economy\" OR \"manufatura aditiva\" OR \"additive manufacturing\" OR \"veículos elétricos\" OR \"electric vehicles\" OR \"sistemas complexos\" OR \"petróleo e gás\" OR \"processamento mineral\" OR ESG OR BIM OR TRL)"
)

# Vocabulário institucional de alta precisão do Ecossistema SENAI CIMATEC
# (extraído dos portais senaicimatec.com.br e universidadesenaicimatec.edu.br)
# Usado como assinatura base para o cálculo de "Aderência ao CIMATEC" (score_aderencia).
CIMATEC_INSTITUTIONAL_KEYWORDS <- c(
  "inteligencia artificial", "ciencia de dados", "computacao quantica",
  "comunicacao quantica", "ciberseguranca", "supercomputacao",
  "industria 4.0", "manufatura avancada", "manufatura aditiva",
  "robotica", "automacao industrial", "hidrogenio verde",
  "descarbonizacao", "economia circular", "economia azul",
  "energias renovaveis", "veiculos eletricos", "bioeconomia",
  "aeroespacial", "offshore", "subsea", "semiarido",
  "modelagem computacional", "pesquisa aplicada", "desenvolvimento tecnologico",
  "transferencia de tecnologia", "subvencao economica", "trl",
  "catedra", "bolsa de pesquisa", "iniciacao cientifica",
  "iniciacao tecnologica", "pibic", "pibiti", "graduacao",
  "mestrado", "doutorado", "pos-doutorado", "postdoctoral",
  "mba", "especializacao", "curso de idiomas", "cursos de linguas",
  "language course", "mobilidade academica", "cooperacao internacional",
  "research grant", "beca de investigacion", "startup"
)

CIMATEC_INSTITUTIONAL_AREAS <- c(
  "Inteligência Artificial e Ciência de Dados",
  "Tecnologias Quânticas e Supercomputação",
  "Manufatura Avançada, Robótica e Indústria 4.0",
  "Energias Renováveis, Hidrogênio Verde e Descarbonização",
  "Economia Azul, Naval e Offshore",
  "Aeroespacial e Defesa",
  "Bioeconomia, Agro e Semiárido",
  "Ensino Superior, Bolsas, Cátedras e Pós-Graduação",
  "Startups e Inovação Aberta"
)

# Lista de padrões (um por termo) de uma consulta booleana de campus (cacheada).
.campus_pattern_cache <- new.env(parent = emptyenv())
campus_query_patterns <- function(query) {
  key <- digest::digest(query)
  if (!is.null(.campus_pattern_cache[[key]])) return(.campus_pattern_cache[[key]])
  # As consultas de campus são listas "termo OR termo OR ...": tokeniza sem montar a AST
  # (o parser recursivo estoura a pilha com centenas de termos).
  tokens <- tokenize_boolean_query(query)
  terms <- tokens[!tokens %in% c("AND", "OR", "NOT", "(", ")")]
  terms <- unique(normalize_text(gsub('^"|"$', "", terms)))
  terms <- terms[nzchar(trimws(terms))]
  # Termo inteiro (ou frase inteira) com limite de palavra nas duas pontas
  pats <- vapply(terms, function(t) paste0("(?<![a-z0-9])", regex_escape(t), "(?![a-z0-9])"), character(1))
  names(pats) <- terms
  .campus_pattern_cache[[key]] <- pats
  pats
}

# Quais termos da consulta aparecem em cada texto (vetorizado por termo)
campus_query_hits <- function(query, search_txt) {
  pats <- campus_query_patterns(query)
  hit <- matrix(FALSE, nrow = length(search_txt), ncol = length(pats), dimnames = list(NULL, names(pats)))
  for (j in seq_along(pats)) hit[, j] <- stringi::stri_detect_regex(search_txt, pats[[j]])
  hit
}

# TRUE para os registros que pertencem a algum dos campi selecionados:
# campus classificado no registro OU palavras-chave oficiais do campus no texto.
campus_match_mask <- function(df, sel_campi, search_txt = NULL) {
  n <- nrow(df)
  if (is.null(n) || n == 0L || !length(sel_campi)) return(rep(TRUE, n %||% 0L))
  campus_col <- if ("campus" %in% names(df)) as.character(df$campus) else rep("", n)
  campus_col[is.na(campus_col)] <- ""
  mask <- rep(FALSE, n)
  for (sc in sel_campi) {
    tags_ok <- vapply(strsplit(campus_col, "[;,]"), function(v) sc %in% trimws(v), logical(1))
    mask <- mask | tags_ok
    q <- CAMPUS_SEARCH_QUERIES[[sc]]
    if (!is.null(q)) {
      if (is.null(search_txt)) search_txt <- build_search_text(df, text_cols = c("titulo", "subtitulo", "descricao_resumida", "palavras_chave", "area_tematica"))
      mask <- mask | (rowSums(campus_query_hits(q, search_txt)) > 0)
    }
  }
  mask
}


# ─── Região das fontes ────────────────────────────────────────────────────────
REGION_CHOICES <- c("Todas", "Brasileiras", "Europeias", "Demais regiões")
EUROPEAN_COUNTRIES <- c(
  "União Europeia", "Europa", "Alemanha", "França", "Espanha", "Portugal", "Itália",
  "Reino Unido", "Holanda", "Países Baixos", "Bélgica", "Suíça", "Áustria", "Irlanda",
  "Noruega", "Suécia", "Finlândia", "Dinamarca", "Islândia", "Polônia", "República Tcheca",
  "Tchéquia", "Hungria", "Grécia", "Romênia", "Bulgária", "Croácia", "Eslovênia",
  "Eslováquia", "Estônia", "Letônia", "Lituânia", "Luxemburgo", "Malta", "Chipre"
)

# TRUE para as linhas cujo país pertence à região escolhida no filtro.
# Valores antigos ("Ambas", "Internacionais") de buscas salvas continuam funcionando.
region_matches <- function(pais, region) {
  region <- as.character(region %||% "Todas")
  if (!length(region) || is.na(region[[1]])) region <- "Todas"
  region <- region[[1]]
  p <- trimws(as.character(pais))
  is_br <- !is.na(p) & p %in% c("Brasil", "Brazil")
  is_eu <- !is.na(p) & tolower(p) %in% tolower(c(EUROPEAN_COUNTRIES, "European Union", "Germany", "Europe"))
  switch(region,
    "Brasileiras" = is_br,
    "Europeias" = is_eu,
    "Demais regiões" = !is_br & !is_eu,
    "Internacionais" = !is_br,
    rep(TRUE, length(p))
  )
}
