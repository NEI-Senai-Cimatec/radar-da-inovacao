#!/usr/bin/env Rscript
# Backfill: fallback documental de prazos (PDF -> Markdown -> análise).
#
# Uso (a partir da raiz do projeto):
#   Rscript migrations/2026-12-16_prazos_por_anexos.R --dry-run
#   Rscript migrations/2026-12-16_prazos_por_anexos.R [caminho/base.sqlite] [--limit=N] [--no-ai]
#
# Elegíveis: oportunidades com data_limite ausente e prazo_status em
# nao_identificado/nao_informado. Cria backup da base SQLite antes de alterar.
# --dry-run apenas lista a contagem de elegíveis e URLs de anexos já conhecidas.
# --limit=N processa no máximo N registros. --no-ai executa somente extração
# determinística a partir do Markdown.

args <- commandArgs(trailingOnly = TRUE)
dry_run <- "--dry-run" %in% args
no_ai <- "--no-ai" %in% args
limit_arg <- grep("^--limit=", args, value = TRUE)
limit_n <- if (length(limit_arg) > 0L) {
  suppressWarnings(as.integer(sub("^--limit=", "", limit_arg[[1L]])))
} else NA_integer_
if (is.na(limit_n) || limit_n <= 0L) limit_n <- NA_integer_
args_posicionais <- args[!grepl("^--", args)]

root <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
for (i in 1:5) {
  if (file.exists(file.path(root, "app.R"))) break
  root <- dirname(root)
}
if (!file.exists(file.path(root, "app.R"))) {
  stop("Execute a partir da raiz do projeto (app.R não encontrado).", call. = FALSE)
}
setwd(root)

for (f in c("helpers_utils.R", "helpers_taxonomy.R", "helpers_status.R",
            "helpers_deadlines.R", "helpers_documents.R", "helpers_db.R",
            "helpers_ai.R")) {
  source(file.path(root, "R", f), encoding = "UTF-8")
}

is_postgres <- nzchar(data_base_url())
if (is_postgres) {
  db_path <- NA_character_
  u <- httr::parse_url(data_base_url())
  target_desc <- sprintf("Postgres/Neon: %s/%s", u$hostname, u$path)
} else {
  db_path <- if (length(args_posicionais) >= 1L) args_posicionais[[1]] else file.path(root, "funding_intelligence.sqlite")
  if (!file.exists(db_path)) stop(sprintf("Base não encontrada: %s", db_path), call. = FALSE)
  db_path <- normalizePath(db_path, winslash = "/", mustWork = TRUE)
  target_desc <- sprintf("Base SQLite: %s", db_path)
}
cat(target_desc, "\n")

conn <- get_db_connection(if (is_postgres) "ignored.sqlite" else db_path)
on.exit(DBI::dbDisconnect(conn), add = TRUE)

rows <- db_get_query(
  conn,
  "SELECT id_registro, entidade, titulo, data_publicacao, data_limite, prazo_status,
          link_origem, link_detalhe, link_documento_pdf, fonte_oficial, texto_bruto
     FROM oportunidades"
)
if (is.null(rows) || nrow(rows) == 0L) {
  cat("Nenhum registro na base.\n")
  quit(status = 0L)
}
eligible <- vapply(seq_len(nrow(rows)), function(i) {
  record_eligible_for_document_fallback(as.list(rows[i, , drop = FALSE]))
}, logical(1))
sel <- rows[eligible, , drop = FALSE]
if (!is.na(limit_n) && nrow(sel) > limit_n) sel <- sel[seq_len(limit_n), , drop = FALSE]
cat(sprintf("Elegíveis: %d | Selecionados para esta execução: %d\n", sum(eligible), nrow(sel)))

if (isTRUE(dry_run)) {
  for (i in seq_len(nrow(sel))) {
    cat(sprintf("  %s | %s | %s\n", sel$id_registro[[i]], substr(sel$entidade[[i]] %||% "", 1, 28),
                substr(sel$titulo[[i]] %||% "", 1, 70)))
  }
  cat("Dry-run concluído; nenhuma alteração realizada.\n")
  quit(status = 0L)
}

ensure_document_tables(conn)

if (!is_postgres) {
  backup_dir <- file.path(root, "backups")
  ensure_dir(backup_dir)
  backup_path <- file.path(backup_dir, sprintf(
    "%s.pre_prazos_anexos_%s.sqlite",
    tools::file_path_sans_ext(basename(db_path)),
    format(Sys.time(), "%Y%m%d_%H%M%S")
  ))
  backup_path_sql <- normalizePath(backup_path, winslash = "/", mustWork = FALSE)
  ok <- tryCatch({
    DBI::dbExecute(conn, sprintf("VACUUM INTO '%s'", gsub("'", "''", backup_path_sql)))
    TRUE
  }, error = function(e) {
    message(sprintf("Backup via VACUUM INTO falhou (%s); tentando cópia simples.", conditionMessage(e)))
    tryCatch({
      DBI::dbExecute(conn, "PRAGMA wal_checkpoint(FULL)")
      file.copy(db_path, backup_path, overwrite = FALSE)
    }, error = function(e2) FALSE)
  })
  if (!isTRUE(ok)) stop("Não foi possível criar backup; execução abortada.", call. = FALSE)
  cat(sprintf("Backup: %s\n", backup_path))
} else {
  cat("Backup: Neon (use branch/snapshot do projeto para rollback).\n")
}

log_dir <- file.path(root, "logs")
ensure_dir(log_dir)
log_path <- file.path(log_dir, sprintf("prazos_anexos_%s.log", format(Sys.time(), "%Y%m%d_%H%M%S")))
cfg <- document_fallback_config(list(use_ai = !isTRUE(no_ai)))

recovered <- 0L
processed <- 0L
for (i in seq_len(nrow(sel))) {
  rec <- as.list(sel[i, , drop = FALSE])
  rec <- lapply(rec, function(v) if (length(v) == 0L) NULL else v[[1L]])
  processed <- processed + 1L
  res <- tryCatch(
    recover_deadline_from_documents(rec, conn = conn, log_path = log_path, config = cfg),
    error = function(e) {
      log_write(log_path, "WARN", sprintf("Erro no backfill documental [%s]: %s",
                                          rec$id_registro %||% "?", conditionMessage(e)))
      list(updated = FALSE, reason = conditionMessage(e))
    }
  )
  if (isTRUE(res$updated)) {
    recovered <- recovered + 1L
    cat(sprintf("  OK  %s | %s | %s\n", rec$id_registro %||% "?", res$record$prazo_status %||% "", res$record$data_limite %||% "-"))
  } else {
    cat(sprintf("  --  %s | %s\n", rec$id_registro %||% "?", res$reason %||% "sem resultado"))
  }
}
cat(sprintf("\nProcessados: %d | Prazos recuperados: %d\nLog: %s\n", processed, recovered, log_path))
quit(status = 0L)
