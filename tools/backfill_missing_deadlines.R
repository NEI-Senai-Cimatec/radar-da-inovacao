#!/usr/bin/env Rscript
# Idempotent database backfill & sanitization for missing deadlines and non-edital records.
# Updates local funding_intelligence.sqlite cleanly (and optionally syncs to Supabase if requested).

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(dplyr)
  library(tibble)
  library(httr2)
  library(jsonlite)
  source("tests/helper-sources.R")
})

readRenviron(".Renviron")
db_path <- "funding_intelligence.sqlite"
conn <- conectar_banco(db_path)
on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

msg <- function(...) cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), paste0(...)))

# ---------------------------------------------------------------------------
# 1. Merge any Supabase-only rows (e.g. from recent GitHub Actions cron) into SQLite
# ---------------------------------------------------------------------------
supa_url <- sub("/+$", "", Sys.getenv("SUPABASE_URL", ""))
supa_key <- Sys.getenv("SUPABASE_ANON_KEY", "")
if (nzchar(supa_url) && nzchar(supa_key)) {
  msg("Checking Supabase for rows missing from local SQLite...")
  s_resp <- tryCatch(
    httr2::request(sprintf("%s/rest/v1/oportunidades?select=*&limit=1500", supa_url)) |>
      httr2::req_headers(apikey = supa_key, Authorization = paste("Bearer", supa_key)) |>
      httr2::req_timeout(30) |>
      httr2::req_perform(),
    error = function(e) NULL
  )
  if (!is.null(s_resp) && httr2::resp_status(s_resp) == 200L) {
    s_df <- tryCatch(jsonlite::fromJSON(httr2::resp_body_string(s_resp, encoding = "UTF-8"), flatten = FALSE), error = function(e) NULL)
    if (is.data.frame(s_df) && nrow(s_df) > 0L) {
      local_ids <- DBI::dbGetQuery(conn, "SELECT id_registro FROM oportunidades")$id_registro
      only_s <- s_df[!(s_df$id_registro %in% local_ids), , drop = FALSE]
      msg("  Supabase total=", nrow(s_df), " | new-only-in-Supabase=", nrow(only_s))
      if (nrow(only_s) > 0L) {
        upsert_opportunities(conn, only_s)
      }
    }
  }
}

# ---------------------------------------------------------------------------
# 2. Run live updated collectors to refresh key open/fixed sources
# ---------------------------------------------------------------------------
cat_df <- source_catalog()
live_sources <- c("finep", "embrapii", "esa_solutions", "bnb_fundeci", "bndes", "fab_dcta", "nsf_international", "nsf_cise", "fapesb", "humboldt", "nasa_sbir")
for (sid in live_sources) {
  row <- cat_df[cat_df$id_fonte == sid, , drop = FALSE]
  if (nrow(row) == 0L) next
  lim <- if (sid %in% c("finep", "embrapii", "nsf_international")) 60L else 25L
  msg("Running updated collector: ", sid, " (max_records=", lim, ")...")
  res <- tryCatch(source_dispatch(row, max_pages = 3L, max_records = lim, use_ai = FALSE, log_path = NULL), error = function(e) {
    msg("  ERROR ", sid, ": ", conditionMessage(e)); NULL
  })
  if (!is.null(res) && is.data.frame(res$records) && nrow(res$records) > 0L) {
    fin <- tryCatch(finalize_records(res$records, fonte_oficial = sid), error = function(e) res$records)
    msg("  -> ", sid, " collected ", nrow(fin), " final rows (with dl=", sum(!is.na(fin$data_limite) & nzchar(fin$data_limite)), ")")
    upsert_opportunities(conn, fin)
  }
}

# ---------------------------------------------------------------------------
# 3. Clean validation gate on existing DB records + deduplicate stale variants
# ---------------------------------------------------------------------------
all_df <- tibble::as_tibble(DBI::dbReadTable(conn, "oportunidades")) |> sanitize_utf8_df()
bad_mask <- is_not_a_call(all_df)
bad_ids <- all_df$id_registro[bad_mask]
msg("is_not_a_call matched ", length(bad_ids), " rows in DB -> marking validacao_status='rejeitado'")
if (length(bad_ids) > 0L) {
  for (id in bad_ids) {
    DBI::dbExecute(conn, "UPDATE oportunidades SET validacao_status = 'rejeitado', validacao_motivo = 'portao_nao_edital' WHERE id_registro = ? AND COALESCE(validacao_motivo,'') NOT LIKE 'manual:%'", params = list(id))
  }
}

# Fix EMBRAPII Economia Circular old duplicate records pointing to the same URL/Manual PDF
ec_url <- "https://embrapii.org.br/chamadas-publicas/chamada-publica-n02-2026-para-projetos-de-alto-impacto-em-economia-circular/"
ec_rows <- all_df[!is.na(all_df$link_detalhe) & all_df$link_detalhe == ec_url, , drop = FALSE]
if (nrow(ec_rows) > 1L) {
  best_ec <- ec_rows[!is.na(ec_rows$data_limite) & nzchar(ec_rows$data_limite) & !grepl("Manual_EMBRAPII", ec_rows$link_documento_pdf %||% ""), , drop = FALSE]
  if (nrow(best_ec) > 0L) {
    # Ensure screenshot id embrapii_50c723e5650eeafa itself gets the fresh deadline + pdf if present, and reject extra dups
    keep_id <- if ("embrapii_50c723e5650eeafa" %in% ec_rows$id_registro) "embrapii_50c723e5650eeafa" else best_ec$id_registro[[1]]
    src_b <- best_ec[1, ]
    DBI::dbExecute(conn, "UPDATE oportunidades SET data_limite = ?, status_oportunidade = ?, link_documento_pdf = ?, validacao_status = 'validado' WHERE id_registro = ?",
      params = list(src_b$data_limite[[1]], src_b$status_oportunidade[[1]], src_b$link_documento_pdf[[1]], keep_id))
    for (dup_id in setdiff(ec_rows$id_registro, keep_id)) {
      DBI::dbExecute(conn, "UPDATE oportunidades SET validacao_status = 'rejeitado', validacao_motivo = 'duplicata_embrapii' WHERE id_registro = ?", params = list(dup_id))
    }
    msg("Normalized EMBRAPII Economia Circular -> kept ", keep_id, " with dl=", src_b$data_limite[[1]])
  }
}

# CAPES OBEDUC-EI duplicate (scanned PDF capes_0319a54fe3ef5f85 mirrors HTML capes_214a35625856dd4a)
obeduc_main <- DBI::dbGetQuery(conn, "SELECT data_limite, status_oportunidade FROM oportunidades WHERE id_registro = 'capes_214a35625856dd4a'")
if (nrow(obeduc_main) == 1L && !is.na(obeduc_main$data_limite[[1]]) && nzchar(obeduc_main$data_limite[[1]])) {
  DBI::dbExecute(conn, "UPDATE oportunidades SET data_limite = ?, status_oportunidade = ?, status_oficial = ?, validacao_status = 'validado' WHERE id_registro = 'capes_0319a54fe3ef5f85'",
    params = list(obeduc_main$data_limite[[1]], obeduc_main$status_oportunidade[[1]], obeduc_main$status_oportunidade[[1]]))
  msg("Updated CAPES OBEDUC-EI (capes_0319a54fe3ef5f85) -> ", obeduc_main$data_limite[[1]])
}

# ---------------------------------------------------------------------------
# 4. Targeted resolution of EVERY remaining visible row lacking data_limite
# ---------------------------------------------------------------------------
targets <- tibble::as_tibble(DBI::dbGetQuery(conn, "
  SELECT * FROM oportunidades
  WHERE (data_limite IS NULL OR data_limite = '')
    AND COALESCE(fluxo_continuo, 0) = 0
    AND COALESCE(validacao_status, 'validado') != 'rejeitado'
")) |> sanitize_utf8_df()

msg("Targeted resolution for ", nrow(targets), " remaining non-rejected missing-deadline rows...")

update_row <- function(id, dl = NA_character_, fc = NA, st = NA_character_, link_det = NA_character_, link_pdf = NA_character_, title_fix = NA_character_, val_st = NA_character_, val_mot = NA_character_) {
  sets <- character(); params <- list()
  if (!is.na(dl) && nzchar(dl)) { sets <- c(sets, "data_limite = ?"); params <- c(params, list(dl)) }
  if (!is.na(fc)) { sets <- c(sets, "fluxo_continuo = ?"); params <- c(params, list(if (isTRUE(fc)) 1L else 0L)) }
  if (!is.na(st) && nzchar(st)) { sets <- c(sets, "status_oportunidade = ?", "status_oficial = ?"); params <- c(params, list(st, st)) }
  if (!is.na(link_det) && nzchar(link_det)) { sets <- c(sets, "link_detalhe = ?"); params <- c(params, list(link_det)) }
  if (!is.na(link_pdf) && nzchar(link_pdf)) { sets <- c(sets, "link_documento_pdf = ?"); params <- c(params, list(link_pdf)) }
  if (!is.na(title_fix) && nzchar(title_fix)) { sets <- c(sets, "titulo = ?"); params <- c(params, list(title_fix)) }
  if (!is.na(val_st) && nzchar(val_st)) { sets <- c(sets, "validacao_status = ?"); params <- c(params, list(val_st)) }
  if (!is.na(val_mot) && nzchar(val_mot)) { sets <- c(sets, "validacao_motivo = ?"); params <- c(params, list(val_mot)) }
  if (length(sets) == 0L) return(invisible(FALSE))
  sql <- sprintf("UPDATE oportunidades SET %s WHERE id_registro = ?", paste(sets, collapse = ", "))
  params <- c(params, list(id))
  DBI::dbExecute(conn, sql, params = params)
  invisible(TRUE)
}

# Fetch FINEP OAuth token once if needed
finep_tok <- NULL
if (any(targets$fonte_oficial == "finep")) {
  finep_tok <- tryCatch(.finep_get_oauth_token(754098L), error = function(e) NULL)
}

# Build active FAPESB lookup from refreshed DB rows
fapesb_fresh <- tibble::as_tibble(DBI::dbGetQuery(conn, "
  SELECT titulo, link_detalhe, link_documento_pdf, data_limite, status_oportunidade
  FROM oportunidades
  WHERE fonte_oficial = 'fapesb' AND data_limite IS NOT NULL AND data_limite != ''
")) |> sanitize_utf8_df()

for (i in seq_len(nrow(targets))) {
  r <- targets[i, ]
  id <- r$id_registro[[1]]
  src <- r$fonte_oficial[[1]]
  ttl <- r$titulo[[1]] %||% ""
  det <- r$link_detalhe[[1]] %||% ""
  pdf <- r$link_documento_pdf[[1]] %||% ""

  # 4A. EU (horizon_europe / quantum) via EC topicDetails JSON API
  if (src %in% c("horizon_europe", "quantum")) {
    slug <- NA_character_
    if (grepl("topic-details/([^/?#]+)", det, ignore.case = TRUE)) {
      slug <- sub(".*topic-details/([^/?#]+).*", "\\1", det, ignore.case = TRUE)
      slug <- sub("\\.json$", "", slug, ignore.case = TRUE)
    } else if (grepl("topicDetails/([^/?#]+)\\.json", det, ignore.case = TRUE)) {
      slug <- sub(".*topicDetails/([^/?#]+)\\.json.*", "\\1", det, ignore.case = TRUE)
    } else if (grepl("^(HORIZON|ERC|EURATOM|DIGITAL|CEF|LIFE|CERV)-[A-Z0-9-]+", ttl)) {
      slug <- regmatches(ttl, regexpr("^(HORIZON|ERC|EURATOM|DIGITAL|CEF|LIFE|CERV)-[A-Z0-9-]+", ttl))
    }
    if (is.na(slug) || !nzchar(slug)) {
      update_row(id, val_st = "rejeitado", val_mot = "eu_sem_codigo_topico")
      next
    }
    api_u <- sprintf("https://ec.europa.eu/info/funding-tenders/opportunities/data/topicDetails/%s.json", tolower(slug))
    resp <- tryCatch(httr2::request(api_u) |> httr2::req_user_agent(get_random_ua()) |> httr2::req_timeout(15) |> httr2::req_perform(), error = function(e) NULL)
    if (is.null(resp) || httr2::resp_status(resp) != 200L) {
      # Generic umbrella topic like HORIZON-JU-SNS-2023 -> not a single call
      if (!grepl("-[0-9]{2}(?:-[0-9]{2})?$", slug)) {
        update_row(id, val_st = "rejeitado", val_mot = "eu_umbrella_sem_topico")
      }
      next
    }
    td <- tryCatch(jsonlite::fromJSON(httr2::resp_body_string(resp, encoding = "UTF-8"), simplifyVector = FALSE), error = function(e) NULL)
    det_obj <- td$TopicDetails
    if (is.null(det_obj)) {
      update_row(id, val_st = "rejeitado", val_mot = "eu_payload_vazio")
      next
    }
    dl_epochs <- numeric()
    for (act in (det_obj$actions %||% list())) {
      for (d_val in (act$deadlineDates %||% list())) {
        num <- suppressWarnings(as.numeric(d_val))
        if (!is.na(num) && num > 1e12) num <- num / 1000
        if (!is.na(num) && num > 946684800) dl_epochs <- c(dl_epochs, num)
      }
    }
    dl_dates <- if (length(dl_epochs) > 0L) as.Date(as.POSIXct(dl_epochs, origin = "1970-01-01", tz = "UTC")) else as.Date(character())
    best_dl <- if (length(dl_dates) > 0L) format(pick_next_or_latest_deadline(dl_dates), "%Y-%m-%d") else NA_character_
    eu_st_raw <- tolower(det_obj$actions[[1]]$status$description %||% det_obj$status$description %||% "")
    st_eu <- if (grepl("closed", eu_st_raw)) "encerrado" else if (grepl("forthcoming", eu_st_raw)) "em_breve" else if (grepl("open", eu_st_raw)) "aberto" else NA_character_
    if (!is.na(best_dl)) {
      st_eu <- classify_status(deadline = best_dl, status_oficial = st_eu)[[1]]
    }
    clean_portal <- sprintf("https://ec.europa.eu/info/funding-tenders/opportunities/portal/screen/opportunities/topic-details/%s", toupper(slug))
    update_row(id, dl = best_dl, st = st_eu, link_det = clean_portal, val_st = "validado")
    msg("  [EU] ", slug, " -> dl=", best_dl %||% "NA", " | st=", st_eu %||% "NA")
    next
  }

  # 4B. SAM.gov (darpa_quantum_benchmarking / nasa_sbir)
  if (grepl("sam\\.gov/(?:workspace/contract/)?opp/([a-f0-9]{16,64})", det, ignore.case = TRUE)) {
    b <- tryCatch(extract_detail_bundle(det, det), error = function(e) NULL)
    if (!is.null(b) && !isTRUE(b$dead_404) && nzchar(b$full_text %||% "")) {
      dl_sam <- extract_submission_deadline_strict(b$full_text)
      if (!is.na(dl_sam)) {
        dl_s <- format(dl_sam, "%Y-%m-%d")
        st_s <- classify_status(deadline = dl_s)[[1]]
        update_row(id, dl = dl_s, st = st_s, title_fix = if (tolower(ttl) %in% c("solicitation", "solicitation | iv&v", "solicitation | stage a", "sam.gov", "sam acquisition 360")) b$detail_title else NA_character_, val_st = "validado")
        msg("  [SAM] ", id, " -> dl=", dl_s, " | st=", st_s)
        next
      }
    }
  }

  # 4C. FINEP old rows not in top 50 API
  if (src == "finep" && grepl("/([0-9]{4,8})$", det)) {
    cid <- sub(".*/([0-9]{4,8})$", "\\1", det)
    docs <- if (!is.null(finep_tok)) tryCatch(.finep_fetch_documents(cid, finep_tok), error = function(e) list()) else list()
    has_res <- any(vapply(docs, function(d) {
      lb <- normalize_text(paste(d$legenda %||% "", if (!is.null(d$documentoProprietario)) d$documentoProprietario$name else ""))
      grepl("resultado\\s+final|homologac|staf[_ ]?final|aprovad[oa]s final", lb, perl = TRUE)
    }, logical(1)))
    pdfs <- Filter(function(d) !is.null(d$documentoProprietario$link$href) && grepl("\\.pdf", paste0(d$documentoProprietario$name, d$documentoProprietario$link$href), ignore.case = TRUE), docs)
    dl_f <- NA_character_; pdf_u <- NA_character_; fc_f <- NA
    if (length(pdfs) > 0L) {
      scores <- vapply(pdfs, function(d) {
        lb <- normalize_text(paste(d$legenda %||% "", d$documentoProprietario$name %||% ""))
        s <- 0L
        if (grepl("rerratific|retificac|prorrogac", lb, perl = TRUE)) s <- s + 4L
        if (grepl("edital|chamada|regulamento", lb, perl = TRUE)) s <- s + 3L
        if (grepl("manual|tutorial|resultado|ata |lista|formulario|anexo|relacao|apresentacao", lb, perl = TRUE) && !grepl("edital|rerratific|prorrogac", lb, perl = TRUE)) s <- s - 6L
        s
      }, integer(1))
      pdfs <- pdfs[order(-scores)]
      for (pd in pdfs[seq_len(min(length(pdfs), 2L))]) {
        u_pd <- resolve_url("https://www.finep.gov.br", pd$documentoProprietario$link$href)
        pt <- tryCatch(extract_text_from_pdf(u_pd), error = function(e) NA_character_)
        if (!is.na(pt) && nzchar(pt)) {
          dl_p <- extract_submission_deadline_strict(pt)
          if (!is.na(dl_p)) { dl_f <- format(dl_p, "%Y-%m-%d"); pdf_u <- u_pd; break }
          c_p <- extract_dates_contextual(pt); c_p <- c_p[c_p >= as.Date("2015-01-01")]
          if (length(c_p) > 0L) { dl_f <- format(pick_next_or_latest_deadline(c_p), "%Y-%m-%d"); pdf_u <- u_pd; break }
          if (!has_res && detect_rolling_submission(pt)) { fc_f <- TRUE; pdf_u <- u_pd; break }
        }
      }
    }
    st_f <- if (has_res) "encerrado" else if (!is.na(dl_f)) classify_status(deadline = dl_f)[[1]] else if (isTRUE(fc_f)) "aberto" else NA_character_
    if (is.na(st_f)) {
      pub_d <- parse_date_safe(r$data_publicacao[[1]])
      if ((!is.na(pub_d) && pub_d < (Sys.Date() - 730L)) || grepl("201[0-9]|202[0-3]", ttl)) st_f <- "encerrado"
    }
    if (!is.na(dl_f) || !is.na(st_f) || isTRUE(fc_f)) {
      update_row(id, dl = dl_f, fc = fc_f, st = st_f, link_pdf = pdf_u, val_st = "validado")
      msg("  [FINEP] ", cid, " -> dl=", dl_f %||% "NA", " | st=", st_f %||% "NA")
    }
    next
  }

  # 4D. FAPESB old www.fapesb.ba.gov.br rows
  if (src == "fapesb") {
    # Try matching refreshed ba.gov.br rows by normalized numero (e.g. 018/2026 or 11/2026 PROFIX)
    matched <- FALSE
    for (k in seq_len(nrow(fapesb_fresh))) {
      nt1 <- normalize_text(ttl); nt2 <- normalize_text(fapesb_fresh$titulo[[k]])
      if ((grepl("018.?2026", nt1) && grepl("018.?2026", nt2)) ||
          (grepl("profix", nt1) && grepl("profix", nt2))) {
        update_row(id, dl = format(parse_date_safe(fapesb_fresh$data_limite[[k]]), "%Y-%m-%d"),
                   st = fapesb_fresh$status_oportunidade[[k]],
                   link_det = fapesb_fresh$link_detalhe[[k]],
                   link_pdf = fapesb_fresh$link_documento_pdf[[k]],
                   val_st = "validado")
        msg("  [FAPESB] matched fresh -> ", id, " dl=", fapesb_fresh$data_limite[[k]])
        matched <- TRUE; break
      }
    }
    if (!matched) {
      # Try mapped ba.gov.br/fapesb URL
      slug <- sub("/+$", "", basename(det))
      ba_u <- paste0("https://www.ba.gov.br/fapesb/", slug)
      pg <- tryCatch(safe_request_page(ba_u, use_browser_fallback = FALSE), error = function(e) list(ok = FALSE, http_status = 404L))
      if (!isTRUE(pg$ok) || identical(as.integer(pg$http_status %||% 0L), 404L)) {
        update_row(id, val_st = "rejeitado", val_mot = "fapesb_url_404_removida")
        msg("  [FAPESB] 404 removed -> rejeitado: ", id)
      }
    }
    next
  }

  # 4E. Embrapa broken AssetPublisher check
  if (src == "embrapa") {
    pg <- tryCatch(safe_request_page(det, use_browser_fallback = FALSE), error = function(e) NULL)
    txt_em <- if (!is.null(pg$html)) .extract_structured_page_text(pg$html) %||% "" else ""
    if (grepl("conte[uú]do n[aã]o p[oô]de ser encontrado|erro:", tolower(txt_em))) {
      update_row(id, val_st = "rejeitado", val_mot = "embrapa_conteudo_nao_encontrado")
      msg("  [EMBRAPII/EMBRAPA] dead Liferay page rejected: ", id)
    }
    next
  }

  # 4F. CAPES / FAB_DCTA / SECTI_BAHIA / FUNCAP / EMBRAPII PDF extraction (with WinRT OCR!)
  pdf_target <- pick_first_nonempty(pdf, if (grepl("\\.pdf($|\\?|/@@)", det, ignore.case = TRUE)) det else NA_character_)
  if (!is.na(pdf_target) && nzchar(pdf_target) && src %in% c("capes", "fab_dcta", "secti_bahia", "funcap")) {
    pt <- tryCatch(extract_text_from_pdf(pdf_target), error = function(e) NA_character_)
    dl_p <- if (!is.na(pt) && nzchar(pt)) extract_submission_deadline_strict(pt) else as.Date(NA)
    if (is.na(dl_p) && !is.na(pt) && nzchar(pt)) {
      ctx <- extract_dates_contextual(pt); ctx <- ctx[ctx >= as.Date("2012-01-01")]
      if (length(ctx) > 0L) dl_p <- pick_next_or_latest_deadline(ctx)
    }
    title_new <- NA_character_
    if (identical(tolower(trimws(ttl)), "oportunidade - capes") && !is.na(pt) && nzchar(pt)) {
      lines_p <- trimws(unlist(strsplit(pt, "\n")))
      lines_p <- lines_p[nzchar(lines_p) & nchar(lines_p) > 12L]
      ed_line <- lines_p[grepl("edital|chamada|programa", tolower(lines_p))][1]
      if (!is.na(ed_line) && nzchar(ed_line)) title_new <- substr(ed_line, 1L, 140L)
    }
    dl_s <- if (!is.na(dl_p)) format(dl_p, "%Y-%m-%d") else NA_character_
    st_s <- if (!is.na(dl_s)) classify_status(deadline = dl_s)[[1]] else if (grepl("201[0-9]|202[0-4]", paste(ttl, det, pdf_target))) "encerrado" else NA_character_
    if (!is.na(dl_s) || !is.na(st_s) || !is.na(title_new)) {
      update_row(id, dl = dl_s, st = st_s, title_fix = title_new, val_st = "validado")
      msg("  [PDF ", src, "] ", id, " -> dl=", dl_s %||% "NA", " | st=", st_s %||% "NA")
    }
    next
  }

  # 4G. NSF / Humboldt / remaining HTML pages (with /solicitation + elapsed closing status)
  if (src %in% c("nsf_international", "nsf_cise", "humboldt", "darpa_quantum_benchmarking", "doe_genesis")) {
    b <- tryCatch(extract_detail_bundle(det, det, use_browser_fallback = FALSE), error = function(e) NULL)
    if (!is.null(b) && isTRUE(b$dead_404)) {
      update_row(id, val_st = "rejeitado", val_mot = "url_404_removida")
      next
    }
    txt_b <- b$full_text %||% ""
    if (nzchar(txt_b)) {
      dl_b <- extract_submission_deadline_strict(txt_b)
      fc_b <- is.na(dl_b) && detect_rolling_submission(txt_b)
      if (is.na(dl_b) && !fc_b) {
        ctx <- extract_dates_contextual(txt_b); ctx <- ctx[ctx >= as.Date("2020-01-01")]
        if (length(ctx) > 0L) dl_b <- pick_next_or_latest_deadline(ctx)
      }
      dl_s <- if (!is.na(dl_b)) format(dl_b, "%Y-%m-%d") else NA_character_
      txt_low <- tolower(txt_b)
      st_s <- if (!is.na(dl_s)) {
        classify_status(deadline = dl_s, text = txt_b)[[1]]
      } else if (isTRUE(fc_b)) {
        "aberto"
      } else if (grepl("no upcoming due dates|waiting for a new publication|archived|closing date.*has elapsed|not currently open|currently closed", txt_low)) {
        "encerrado"
      } else NA_character_
      if (!is.na(dl_s) || isTRUE(fc_b) || !is.na(st_s)) {
        update_row(id, dl = dl_s, fc = if (isTRUE(fc_b)) TRUE else NA, st = st_s, val_st = "validado")
        msg("  [HTML ", src, "] ", id, " -> dl=", dl_s %||% "NA", " | fc=", fc_b, " | st=", st_s %||% "NA")
      }
    }
    next
  }
}

# ---------------------------------------------------------------------------
# 5. Recompute derived status across ALL SQLite rows so nothing keeps stale status
# ---------------------------------------------------------------------------
final_all <- tibble::as_tibble(DBI::dbReadTable(conn, "oportunidades")) |> sanitize_utf8_df()
final_all$derived_status <- derive_status_df(final_all)
changed <- 0L
for (i in seq_len(nrow(final_all))) {
  dst <- final_all$derived_status[[i]]
  ost <- final_all$status_oportunidade[[i]] %||% ""
  if (!is.na(dst) && nzchar(dst) && !identical(dst, ost)) {
    DBI::dbExecute(conn, "UPDATE oportunidades SET status_oportunidade = ? WHERE id_registro = ?", params = list(dst, final_all$id_registro[[i]]))
    changed <- changed + 1L
  }
}
msg("Recomputed status_oportunidade on ", changed, " rows in SQLite.")

# ---------------------------------------------------------------------------
# 6. Summary check on read_app_data(only_validated = TRUE) + Screenshot 10 rows
# ---------------------------------------------------------------------------
app_d <- read_app_data(conn, only_validated = TRUE)
opps <- app_d$opportunities
miss_after <- opps[(is.na(opps$data_limite) | opps$data_limite == "") & !vapply(opps$fluxo_continuo, isTRUE, logical(1)), , drop = FALSE]
miss_open <- miss_after[!(miss_after$status_oportunidade %in% c("encerrado", "cancelado", "suspenso")), , drop = FALSE]
msg(sprintf("SUMMARY SQLITE (validated): total=%d | missing_dl_all=%d | missing_dl_not_closed=%d",
            nrow(opps), nrow(miss_after), nrow(miss_open)))
if (nrow(miss_open) > 0L) {
  print(miss_open[, c("id_registro", "fonte_oficial", "titulo", "status_oportunidade")])
}

shot_ids <- c(
  "heu_62cd8a0b2ed905d0", "capes_e2cbf7c42ad4024c", "capes_aa11dc5321a9e09a",
  "nsf_international_efbe4858b366a3c4", "embrapii_50c723e5650eeafa",
  "bndes_15419438052c78c8", "fapema_492fd0b9a551e3e1",
  "capes_0319a54fe3ef5f85", "heu_6879dd63c01f41b5", "capes_4bfa2c96db22e91a"
)
msg("Screenshot 10 IDs status in SQLite:")
for (sid in shot_ids) {
  r <- final_all[final_all$id_registro == sid, , drop = FALSE]
  if (nrow(r) == 0L) {
    cat(sprintf("  %s -> NOT FOUND\n", sid))
  } else {
    cat(sprintf("  %s -> val=%s | dl=%s | fc=%s | st=%s | %s\n",
                sid, r$validacao_status[[1]] %||% "NULL",
                as.character(r$data_limite[[1]] %||% "NA"),
                as.character(r$fluxo_continuo[[1]] %||% "NA"),
                r$status_oportunidade[[1]] %||% "NA",
                substr(r$titulo[[1]] %||% "", 1L, 45L)))
  }
}
