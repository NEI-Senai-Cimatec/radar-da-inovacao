#!/usr/bin/env Rscript
# Migração/backfill: semântica explícita de prazos (Camada 4).
#
# Uso (a partir da raiz do projeto):
#   Rscript migrations/2026-12-15_prazos_semanticos.R
#   Rscript migrations/2026-12-15_prazos_semanticos.R caminho/para/base.sqlite
#
# Adiciona as colunas prazo_status/prazo_origem/prazo_evidencia/prazo_regra
# (idempotente), reclassifica ausências legítimas (fluxo contínuo, previsão,
# não aplicável, não informado), recupera datas presentes no texto armazenado
# e marca prazos de IA sem evidência textual como "revisar" sem apagá-los.
# Para SQLite, cria backup em backups/ antes de alterar a base.

args <- commandArgs(trailingOnly = TRUE)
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

source(file.path(root, "R", "helpers_utils.R"), encoding = "UTF-8")
source(file.path(root, "R", "helpers_taxonomy.R"), encoding = "UTF-8")
source(file.path(root, "R", "helpers_status.R"), encoding = "UTF-8")
source(file.path(root, "R", "helpers_deadlines.R"), encoding = "UTF-8")
source(file.path(root, "R", "helpers_db.R"), encoding = "UTF-8")

is_postgres <- nzchar(data_base_url())

if (is_postgres) {
  db_path <- NA_character_
  u <- httr::parse_url(data_base_url())
  target_desc <- sprintf("Postgres/Neon: %s/%s", u$hostname, u$path)
} else {
  db_path <- if (length(args_posicionais) >= 1L) {
    args_posicionais[[1]]
  } else {
    file.path(root, "funding_intelligence.sqlite")
  }
  if (!file.exists(db_path)) {
    stop(sprintf("Base não encontrada: %s", db_path), call. = FALSE)
  }
  db_path <- normalizePath(db_path, winslash = "/", mustWork = TRUE)
  target_desc <- sprintf("Base SQLite: %s", db_path)
}

cat(target_desc, "\n\n")

conn <- get_db_connection(if (is_postgres) "ignored.sqlite" else db_path)
on.exit(DBI::dbDisconnect(conn), add = TRUE)

if (!is_postgres) {
  backup_dir <- file.path(root, "backups")
  ensure_dir(backup_dir)
  backup_path <- file.path(
    backup_dir,
    sprintf(
      "%s.pre_prazos_%s.sqlite",
      tools::file_path_sans_ext(basename(db_path)),
      format(Sys.time(), "%Y%m%d_%H%M%S")
    )
  )
  backup_path_sql <- normalizePath(backup_path, winslash = "/", mustWork = FALSE)
  backup_ok <- tryCatch(
    {
      DBI::dbExecute(conn, sprintf("VACUUM INTO '%s'", gsub("'", "''", backup_path_sql)))
      TRUE
    },
    error = function(e) {
      message(sprintf("Backup via VACUUM INTO falhou (%s); tentando cópia simples.", conditionMessage(e)))
      tryCatch(
        {
          DBI::dbExecute(conn, "PRAGMA wal_checkpoint(FULL)")
          file.copy(db_path, backup_path, overwrite = FALSE)
        },
        error = function(e2) {
          message(sprintf("Backup também falhou: %s", conditionMessage(e2)))
          FALSE
        }
      )
    }
  )
  if (isTRUE(backup_ok)) {
    cat(sprintf("Backup: %s\n", backup_path))
  } else {
    stop("Não foi possível criar o backup; migração abortada.", call. = FALSE)
  }
} else {
  cat("Backup: Neon (use branch/snapshot do projeto para rollback).\n")
}

tryCatch(migrate_deadline_columns(conn), error = function(e) {
  message(sprintf("Falha ao adicionar colunas de prazo: %s", conditionMessage(e)))
  quit(status = 1L)
})

res <- tryCatch(
  backfill_deadline_semantics(conn),
  error = function(e) {
    message(sprintf("Falha no backfill de prazos: %s", conditionMessage(e)))
    quit(status = 1L)
  }
)

log_dir <- file.path(root, "logs")
ensure_dir(log_dir)
log_path <- file.path(log_dir, sprintf("prazos_backfill_%s.log", format(Sys.time(), "%Y%m%d_%H%M%S")))
linhas <- c(
  sprintf("Backfill de prazos (%s)", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  sprintf("Alvo: %s", target_desc),
  sprintf("Registros atualizados: %d/%d", res$updated, res$total),
  sprintf("Registros sem prazo: %d", res$summary$sem_prazo),
  "Por status:",
  sprintf("  %s: %d", names(res$summary$por_status), as.integer(res$summary$por_status))
)
writeLines(enc2utf8(linhas), log_path, useBytes = TRUE)
invisible(try(set_migration_marker(conn, "prazos_semanticos_v1"), silent = TRUE))

cat(sprintf("Registros atualizados: %d/%d\n", res$updated, res$total))
cat(sprintf("Registros sem prazo: %d\n", res$summary$sem_prazo))
cat("Por status:\n")
if (length(res$summary$por_status) == 0L) {
  cat("  (nenhum)\n")
} else {
  for (i in seq_along(res$summary$por_status)) {
    cat(sprintf("  %-18s %d\n", names(res$summary$por_status)[[i]], as.integer(res$summary$por_status[[i]])))
  }
}
cat(sprintf("\nLog: %s\n", log_path))
cat("\nBackfill concluído.\n")
