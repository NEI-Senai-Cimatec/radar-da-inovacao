# ─── Motor de Status Derivado (Fonte Única da Verdade) ────────────────────────
# Corrige BUG-01/05/11: o status é rederivado a cada render a partir de
# data_limite / data_abertura / prazo_status, nunca lido do campo congelado.

status_today <- function() {
  # Data de referência no fuso do Brasil (America/Sao_Paulo), conforme DoD.
  as.Date(lubridate::with_tz(Sys.time(), "America/Sao_Paulo"))
}

.normalize_status_oficial <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NA_character_)
  v <- as.character(x[[1L]])
  if (is.na(v) || !nzchar(trimws(v))) return(NA_character_)
  txt <- normalize_text(v)
  if (grepl("cancelad|cancelado|cancelled|canceled", txt)) return("cancelado")
  if (grepl("suspens", txt)) return("suspenso")
  if (grepl("encerrad|closed|finalizad|inscri[cç][oõ]es encerradas", txt)) return("encerrado")
  if (grepl("^abert|aberta|aberto|vigente|open", txt)) return("aberto")
  NA_character_
}

derive_status_one <- function(data_limite = NA, data_abertura = NA, texto_bruto = "", today = NULL,
                              prazo_status = NA_character_, fluxo_continuo = FALSE,
                              status_oficial = NA_character_, now = NULL) {
  hoje <- if (!is.null(today)) as.Date(today) else if (!is.null(now)) as.Date(now, tz = "America/Sao_Paulo") else status_today()
  dl <- parse_date_safe(data_limite)
  if (length(dl) > 1L) dl <- dl[[1L]]
  ab <- parse_date_safe(data_abertura)
  if (length(ab) > 1L) ab <- ab[[1L]]
  txt <- as.character(texto_bruto %||% "")
  txt <- if (length(txt) > 1L) txt[[1L]] else txt

  of <- .normalize_status_oficial(status_oficial)
  if (!is.na(of) && of %in% c("cancelado", "suspenso")) return(of)

  ps <- NA_character_
  if (!is.null(prazo_status) && length(prazo_status) > 0L && !all(is.na(prazo_status))) {
    ps <- normalize_prazo_status(prazo_status[[1L]])
  }
  eh_continuo <- isTRUE(fluxo_continuo) || identical(ps, "fluxo_continuo")

  if (!is.na(dl)) {
    diff_days <- as.integer(dl - hoje)
    if (!is.na(diff_days) && diff_days < 0) return("encerrado")
    if (!is.na(diff_days) && diff_days <= 14) return("encerrando")
    if (!is.na(ab) && ab > hoje) return("em_breve")
    return("aberto")
  }

  if (!is.na(of) && of == "encerrado") return("encerrado")
  if (eh_continuo) return("aberto")
  if (identical(ps, "previsao")) return("em_breve")
  if (identical(ps, "recorrente")) return("aberto")
  if (!is.na(ps) && ps %in% c("nao_informado", "nao_aplicavel", "revisar")) return("desconhecido")

  # Fallback heurístico para texto (compatibilidade com registros legados)
  txt_norm <- normalize_text(txt)
  if (grepl("encerrad|closed|expired|finalizad", txt_norm)) return("encerrado")
  if (grepl("fluxo continuo|at any time|no deadline|no closing date|rolling|ongoing procedure", txt_norm, perl = TRUE)) return("aberto")
  if (grepl("forecasted|previsao|coming soon|em breve|upcoming", txt_norm)) return("em_breve")
  if (grepl("open|abert|ongoing|em andamento", txt_norm)) return("aberto")
  "desconhecido"
}

derive_status <- function(data_limite = NA, data_abertura = NA, texto_bruto = "", today = NULL,
                          prazo_status = NA_character_, fluxo_continuo = FALSE,
                          status_oficial = NA_character_) {
  n <- max(length(data_limite), length(data_abertura), length(texto_bruto), length(prazo_status), 1L)
  dl <- rep_len(parse_date_safe(data_limite), n)
  ab <- rep_len(parse_date_safe(data_abertura), n)
  txt <- rep_len(as.character(texto_bruto %||% ""), n)
  ps <- rep_len(prazo_status, n)
  fc <- rep_len(fluxo_continuo, n)
  of <- rep_len(status_oficial, n)
  vapply(seq_len(n), function(i) {
    derive_status_one(dl[[i]], ab[[i]], txt[[i]], today = today,
                      prazo_status = ps[[i]], fluxo_continuo = fc[[i]], status_oficial = of[[i]])
  }, character(1))
}

derive_status_vec <- function(data_limite = NA, data_abertura = NA, texto_bruto = "", today = NULL,
                              prazo_status = NA_character_, fluxo_continuo = FALSE,
                              status_oficial = NA_character_) {
  derive_status(
    data_limite = data_limite, data_abertura = data_abertura, texto_bruto = texto_bruto,
    today = today, prazo_status = prazo_status, fluxo_continuo = fluxo_continuo,
    status_oficial = status_oficial
  )
}

# Contagem de urgentes (14 dias) para KPI — deriva, nunca lê coluna congelada.
count_urgent_status <- function(data_limite = NA, data_abertura = NA, texto_bruto = "", today = NULL,
                                prazo_status = NA_character_) {
  st <- derive_status(data_limite, data_abertura, texto_bruto, today = today, prazo_status = prazo_status)
  sum(st %in% "encerrando", na.rm = TRUE)
}

# Rótulo amigável para o enum da UI (derivado).
status_display_label <- function(status) {
  labels <- c(
    "aberto" = "Aberto",
    "encerrando" = "Encerrando",
    "em_breve" = "Em breve",
    "encerrado" = "Encerrado",
    "cancelado" = "Cancelado",
    "suspenso" = "Suspenso",
    "desconhecido" = "A verificar"
  )
  unname(labels[status] %||% tools::toTitleCase(status %||% "Desconhecido"))
}
