# ─── Motor de Status Derivado (Fonte Única da Verdade) ────────────────────────
# Contrato (openspec/changes/brazilian-sources-data-integrity, R03/R04):
#  - O estado operacional de INSCRIÇÃO é sempre DERIVADO a cada render; nunca é
#    lido do campo congelado `status_oportunidade`.
#  - O estado OFICIAL informado pela fonte (`status_oficial`) é um insumo separado.
#  - Funções puras com relógio injetável (`today` Date ou `now` POSIXct).
#  - Referência de fuso: America/Sao_Paulo. Prazo sem hora encerra no fim do dia.
#  - Texto livre (`texto_bruto`) NÃO é evidência de estado: menus e rodapés contêm
#    "aberto"/"encerrado". O parâmetro é mantido apenas por compatibilidade.
#
# Precedência:
#   1. cancelado / suspenso / encerrado oficial (aplicável à submissão)
#   2. abertura futura                       -> em_breve
#   3. prazo confiável já vencido            -> encerrado
#   4. janela de encerramento (<= 14 dias)   -> encerrando
#   5. prazo futuro, aberto oficial ou fluxo contínuo declarado -> aberto
#   6. caso contrário                        -> desconhecido (sem badge verde)
#   Conflito (oficial "aberto" com prazo vencido) -> desconhecido + conflito.

STATUS_TZ <- "America/Sao_Paulo"
STATUS_URGENT_DAYS <- 14L
STATUS_ENUM <- c("aberto", "encerrando", "em_breve", "encerrado", "em_julgamento",
                 "suspenso", "cancelado", "desconhecido")

status_today <- function() {
  as.Date(lubridate::with_tz(Sys.time(), STATUS_TZ))
}

status_now <- function() {
  lubridate::with_tz(Sys.time(), STATUS_TZ)
}

# Normaliza o estado oficial da fonte para o enum interno (NA se ausente/desconhecido).
normalize_status_oficial <- function(x) {
  x <- tolower(trimws(as.character(x %||% NA_character_)))
  x <- chartr("áàâãéêíóôõúç", "aaaaeeiooouc", x)
  x <- gsub("[ -]+", "_", x)
  out <- rep(NA_character_, length(x))
  out[grepl("^(cancelad|revogad|anulad)", x)] <- "cancelado"
  out[grepl("^(suspens|suspend)", x)] <- "suspenso"
  out[grepl("^(encerrad|inscricoes_encerradas|fechad|closed|concluid|finalizad|expirad)", x)] <- "encerrado"
  out[grepl("^(em_julgamento|julgamento|em_avaliacao|resultado)", x)] <- "em_julgamento"
  out[grepl("^(em_breve|futur|upcoming|previst)", x)] <- "em_breve"
  out[grepl("^(aberto|aberta|open|inscricoes_abertas|em_andamento_inscricoes)", x)] <- "aberto"
  out
}

# Parser vetorizado de instantes (prazo limite ou abertura) preservando fallback para parse_date_safe.
.parse_status_instant_vec <- function(x, default_time = " 23:59:59", try_dmy_hms = TRUE) {
  x <- as.character(x %||% NA_character_)
  n <- length(x)
  out <- as.POSIXct(rep(NA_real_, n), origin = "1970-01-01", tz = STATUS_TZ)
  if (n == 0L) return(out)

  xi <- trimws(x)
  non_empty <- which(!is.na(xi) & nzchar(xi))
  if (length(non_empty) == 0L) return(out)

  vals <- xi[non_empty]
  has_time <- grepl("[0-9]{1,2}:[0-9]{2}", vals)
  if (any(has_time)) {
    ht_idx <- which(has_time)
    ht_vals <- vals[ht_idx]
    p <- suppressWarnings(lubridate::ymd_hms(ht_vals, quiet = TRUE, tz = STATUS_TZ))
    miss <- is.na(p)
    if (any(miss)) p[miss] <- suppressWarnings(lubridate::ymd_hm(ht_vals[miss], quiet = TRUE, tz = STATUS_TZ))
    if (isTRUE(try_dmy_hms)) {
      miss <- is.na(p)
      if (any(miss)) p[miss] <- suppressWarnings(lubridate::dmy_hms(ht_vals[miss], quiet = TRUE, tz = STATUS_TZ))
    }
    miss <- is.na(p)
    if (any(miss)) p[miss] <- suppressWarnings(lubridate::dmy_hm(ht_vals[miss], quiet = TRUE, tz = STATUS_TZ))
    ok_ht <- !is.na(p)
    if (any(ok_ht)) {
      out[non_empty[ht_idx[ok_ht]]] <- p[ok_ht]
    }
  }

  need_date <- non_empty[is.na(out[non_empty])]
  if (length(need_date) > 0L) {
    d <- parse_date_safe(xi[need_date])
    ok_d <- !is.na(d)
    if (any(ok_d)) {
      out[need_date[ok_d]] <- as.POSIXct(
        paste0(format(d[ok_d], "%Y-%m-%d"), default_time),
        tz = STATUS_TZ
      )
    }
  }
  out
}

# Instante-limite: usa a hora publicada quando existir; senão, fim do dia (23:59:59).
parse_deadline_instant <- function(x) {
  .parse_status_instant_vec(x, default_time = " 23:59:59", try_dmy_hms = TRUE)
}

parse_opening_instant <- function(x) {
  .parse_status_instant_vec(x, default_time = " 00:00:00", try_dmy_hms = FALSE)
}

.resolve_now <- function(today = NULL, now = NULL) {
  if (!is.null(now)) return(lubridate::with_tz(as.POSIXct(now, tz = STATUS_TZ), STATUS_TZ))
  if (!is.null(today)) {
    return(as.POSIXct(paste0(format(as.Date(today), "%Y-%m-%d"), " 00:00:00"), tz = STATUS_TZ))
  }
  status_now()
}

# Resolvedor completo: retorna estado + conflito + motivo (para auditoria/UI).
resolve_submission_status <- function(data_limite = NA, data_abertura = NA, status_oficial = NA,
                                      fluxo_continuo = FALSE, today = NULL, now = NULL) {
  nw <- .resolve_now(today, now)
  off <- normalize_status_oficial(status_oficial)[[1]]
  dl <- parse_deadline_instant(data_limite)[[1]]
  ab <- parse_opening_instant(data_abertura)[[1]]
  conflito <- FALSE
  mk <- function(st, motivo, conf = conflito) list(status = st, conflito = conf, motivo = motivo)

  if (!is.na(off) && off %in% c("cancelado", "suspenso")) return(mk(off, "oficial"))
  if (!is.na(off) && off == "encerrado") {
    conf <- !is.na(dl) && dl > nw
    return(mk("encerrado", if (conf) "oficial_prevalece_sobre_prazo_futuro" else "oficial", conf))
  }
  if (!is.na(off) && off == "em_julgamento") return(mk("em_julgamento", "oficial"))
  if (!is.na(ab) && ab > nw) return(mk("em_breve", "abertura_futura"))
  if (!is.na(off) && off == "em_breve" && (is.na(dl) || dl > nw) && is.na(ab)) {
    return(mk("em_breve", "oficial"))
  }
  if (!is.na(dl)) {
    if (dl < nw) {
      # Prazo já expirado: o edital está encerrado para submissões.
      conf <- !is.na(off) && off == "aberto"
      return(mk("encerrado", if (conf) "prazo_vencido_prevalece_sobre_oficial" else "prazo_vencido", conf))
    }
    dias <- as.numeric(difftime(as.POSIXct(format(dl, "%Y-%m-%d"), tz = STATUS_TZ),
                                as.POSIXct(format(nw, "%Y-%m-%d"), tz = STATUS_TZ), units = "days"))
    if (!is.na(dias) && dias <= STATUS_URGENT_DAYS) return(mk("encerrando", "janela_de_encerramento"))
    return(mk("aberto", "prazo_futuro"))
  }
  if (isTRUE(fluxo_continuo)) return(mk("aberto", "fluxo_continuo"))
  if (!is.na(off) && off %in% c("aberto", "encerrando")) return(mk("aberto", "oficial"))
  if (!is.na(off) && off == "em_breve") return(mk("em_breve", "oficial"))
  if (!is.na(off) && off == "encerrado") return(mk("encerrado", "oficial"))
  mk("desconhecido", "sem_evidencia")
}

derive_status_one <- function(data_limite = NA, data_abertura = NA, texto_bruto = "", today = NULL,
                              status_oficial = NA, fluxo_continuo = FALSE, now = NULL) {
  resolve_submission_status(data_limite, data_abertura, status_oficial, fluxo_continuo, today, now)$status
}

.recycle <- function(x, n) {
  if (length(x) == 0L) x <- NA
  rep_len(x, n)
}

derive_status <- function(data_limite = NA, data_abertura = NA, texto_bruto = "", today = NULL,
                          status_oficial = NA, fluxo_continuo = FALSE, now = NULL) {
  n <- max(length(data_limite), length(data_abertura), length(status_oficial),
           length(fluxo_continuo), 1L)
  if (length(data_limite) == 0L && length(data_abertura) == 0L) n <- 1L
  dl_raw <- .recycle(as.character(data_limite), n)
  ab_raw <- .recycle(as.character(data_abertura), n)
  so_raw <- .recycle(as.character(status_oficial), n)
  fc <- .recycle(as.logical(fluxo_continuo), n)
  fc[is.na(fc)] <- FALSE

  nw <- .resolve_now(today, now)
  nw_day <- as.POSIXct(format(nw, "%Y-%m-%d"), tz = STATUS_TZ)
  off <- normalize_status_oficial(so_raw)
  dl <- parse_deadline_instant(dl_raw)
  ab <- parse_opening_instant(ab_raw)

  out <- rep(NA_character_, n)
  m1 <- !is.na(off) & off %in% c("cancelado", "suspenso")
  out[m1] <- off[m1]

  rem <- is.na(out)
  m2 <- rem & !is.na(off) & off == "encerrado"
  out[m2] <- "encerrado"

  rem <- is.na(out)
  m3 <- rem & !is.na(off) & off == "em_julgamento"
  out[m3] <- "em_julgamento"

  rem <- is.na(out)
  m4 <- rem & !is.na(ab) & (ab > nw)
  out[m4] <- "em_breve"

  rem <- is.na(out)
  m5 <- rem & !is.na(off) & off == "em_breve" & (is.na(dl) | dl > nw) & is.na(ab)
  out[m5] <- "em_breve"

  rem <- is.na(out)
  m6 <- rem & !is.na(dl)
  if (any(m6)) {
    m6_exp <- m6 & (dl < nw)
    out[m6_exp] <- "encerrado"

    m6_ok <- m6 & !(dl < nw)
    if (any(m6_ok)) {
      dl_days <- as.POSIXct(format(dl[m6_ok], "%Y-%m-%d"), tz = STATUS_TZ)
      dias <- as.numeric(difftime(dl_days, nw_day, units = "days"))
      idx_ok <- which(m6_ok)
      urg <- !is.na(dias) & dias <= STATUS_URGENT_DAYS
      out[idx_ok[urg]] <- "encerrando"
      out[idx_ok[!urg]] <- "aberto"
    }
  }

  rem <- is.na(out)
  m7 <- rem & fc
  out[m7] <- "aberto"

  rem <- is.na(out)
  m8 <- rem & !is.na(off) & off %in% c("aberto", "encerrando")
  out[m8] <- "aberto"

  rem <- is.na(out)
  m9 <- rem & !is.na(off) & off == "em_breve"
  out[m9] <- "em_breve"

  rem <- is.na(out)
  m10 <- rem & !is.na(off) & off == "encerrado"
  out[m10] <- "encerrado"

  out[is.na(out)] <- "desconhecido"
  out
}

derive_status_vec <- function(data_limite = NA, data_abertura = NA, texto_bruto = "", today = NULL,
                              status_oficial = NA, fluxo_continuo = FALSE, now = NULL) {
  derive_status(data_limite = data_limite, data_abertura = data_abertura, texto_bruto = texto_bruto,
                today = today, status_oficial = status_oficial, fluxo_continuo = fluxo_continuo, now = now)
}

# Conveniência: aplica o resolvedor único a um data.frame de oportunidades.
derive_status_df <- function(df, today = NULL, now = NULL) {
  if (is.null(df) || nrow(df) == 0L) return(character())
  col <- function(nm) if (nm %in% names(df)) df[[nm]] else rep(NA, nrow(df))
  
  # Coalesce status_oficial com status_oportunidade para garantir que o status
  # levantado pelos coletores seja considerado mesmo se status_oficial for NA
  so_raw <- if ("status_oficial" %in% names(df) && "status_oportunidade" %in% names(df)) {
    dplyr::coalesce(as.character(col("status_oficial")), as.character(col("status_oportunidade")))
  } else if ("status_oficial" %in% names(df)) {
    as.character(col("status_oficial"))
  } else if ("status_oportunidade" %in% names(df)) {
    as.character(col("status_oportunidade"))
  } else rep(NA_character_, nrow(df))
  
  # Auto-detecção de fluxo contínuo
  fc <- col("fluxo_continuo")
  comb <- paste(col("titulo") %||% "", col("descricao_resumida") %||% "",
                col("observacoes") %||% "", col("texto_bruto") %||% "")
  is_fc_txt <- grepl("\\b(fluxo cont[ií]nuo|submiss[aã]o cont[ií]nua|inscri[cç][oõ]es cont[ií]nuas|continuous submission|open continuously|accepted at any time|submit(ted)? at any time|rolling basis|sem prazo limite|permanente|ao longo do ano)\\b", comb, ignore.case = TRUE)
  fc <- dplyr::coalesce(as.logical(fc), is_fc_txt)
  
  # Tentativa de extração contextual de prazo para registros sem data_limite
  dl_col <- as.character(col("data_limite"))
  missing_dl <- which(is.na(dl_col) | !nzchar(trimws(dl_col)))
  if (length(missing_dl) > 0) {
    for (idx in missing_dl) {
      if (!isTRUE(fc[[idx]])) {
        txt_i <- comb[[idx]]
        if (nzchar(trimws(txt_i))) {
          extracted_d <- tryCatch(extract_submission_deadline_strict(txt_i), error = function(e) as.Date(NA))
          if (!is.na(extracted_d)) {
            dl_col[[idx]] <- as.character(extracted_d)
          }
        }
      }
    }
  }

  derive_status(dl_col, col("data_abertura"), today = today,
                status_oficial = so_raw, fluxo_continuo = fc, now = now)
}

# Contagem de urgentes (14 dias) para KPI — deriva, nunca lê coluna congelada.
count_urgent_status <- function(data_limite = NA, data_abertura = NA, texto_bruto = "", today = NULL,
                                status_oficial = NA) {
  st <- derive_status(data_limite, data_abertura, today = today, status_oficial = status_oficial)
  sum(st %in% "encerrando", na.rm = TRUE)
}

# Rótulo amigável para o enum da UI (derivado).
status_display_label <- function(status) {
  labels <- c(
    "aberto" = "Aberto",
    "encerrando" = "Encerrando",
    "em_breve" = "Em breve",
    "encerrado" = "Encerrado",
    "em_julgamento" = "Em julgamento",
    "suspenso" = "Suspenso",
    "cancelado" = "Cancelado",
    "desconhecido" = "Desconhecido"
  )
  out <- unname(labels[status])
  # Guarda: em algumas versões do R, toTitleCase(character(0)) devolve list(),
  # o que transformava `out` em lista e quebrava a tabela de resultados.
  miss <- is.na(out)
  if (any(miss)) out[miss] <- as.character(tools::toTitleCase(as.character(status)[miss]))
  out
}

# Chave numérica de ordenação para Status:
# 1. Aberto / Encerrando -> 2. Em breve -> 3. Desconhecido / A verificar -> 4. Encerrado
status_sort_rank <- function(status) {
  if (length(status) == 0) return(integer(0))
  s <- tolower(trimws(as.character(status)))
  s[is.na(s) | !nzchar(s)] <- "desconhecido"
  dplyr::case_when(
    s == "aberto" ~ 10L,
    s == "encerrando" ~ 11L,
    s %in% c("em_breve", "em breve") ~ 20L,
    s %in% c("desconhecido", "a verificar", "a_verificar") ~ 30L,
    s == "encerrado" ~ 40L,
    TRUE ~ 50L
  )
}

# Chave numérica de ordenação para Data (Ano -> Mês -> Dia como inteiro YYYYMMDD).
# Datas ausentes recebem 99999999L para ficarem sempre ao final.
date_sort_key_ymd <- function(x) {
  if (length(x) == 0) return(integer(0))
  d <- parse_date_safe(x)
  out <- rep(99999999L, length(d))
  ok <- !is.na(d)
  if (any(ok)) {
    out[ok] <- suppressWarnings(as.integer(format(d[ok], "%Y%m%d")))
    out[is.na(out)] <- 99999999L
  }
  out
}

# ─── Regras Únicas de Classificação (Padrão v12 / Descritivo) ─────────────────
# Fonte única da verdade para Visão Geral, Oportunidades, Unidades, Financiadores,
# Boletins e Exportações.

format_br_number <- function(x, digits = 0L) {
  val <- suppressWarnings(as.numeric(x))
  if (length(val) == 0L) return(character())
  out <- rep("Não informado", length(val))
  ok <- !is.na(val) & is.finite(val)
  if (any(ok)) {
    out[ok] <- formatC(val[ok], format = "f", digits = digits, big.mark = ".", decimal.mark = ",")
  }
  out
}

format_date_ddmmyyyy <- function(x) {
  d <- parse_date_safe(x)
  out <- rep("Não informado", length(d))
  ok <- !is.na(d)
  if (any(ok)) out[ok] <- format(d[ok], "%d/%m/%Y")
  out
}

format_valor_display <- function(valor = NA_real_, valor_texto = NA_character_, moeda = "BRL") {
  n <- max(length(valor), length(valor_texto), length(moeda), 1L)
  v <- .recycle(suppressWarnings(as.numeric(valor)), n)
  vt <- .recycle(trimws(as.character(valor_texto %||% "")), n)
  m <- .recycle(toupper(trimws(as.character(moeda %||% "BRL"))), n)
  out <- rep("Não informado", n)
  has_txt <- !is.na(vt) & nzchar(vt) & !(tolower(vt) %in% c("na", "nao informado", "não informado", "-"))
  out[has_txt] <- vt[has_txt]
  has_num <- !has_txt & !is.na(v) & is.finite(v) & v > 0
  if (any(has_num)) {
    sym <- ifelse(m[has_num] == "USD", "US$ ", ifelse(m[has_num] == "EUR", "€ ", "R$ "))
    out[has_num] <- paste0(sym, format_br_number(v[has_num], digits = 2L))
  }
  out
}

deadline_days_remaining <- function(data_limite, today = NULL) {
  ref <- if (is.null(today)) status_today() else as.Date(today)
  d <- parse_date_safe(data_limite)
  if (length(d) == 0L) return(integer())
  out <- rep(NA_integer_, length(d))
  ok <- !is.na(d)
  if (any(ok)) out[ok] <- as.integer(d[ok] - ref)
  out
}

deadline_band_vec <- function(data_limite, derived_status = NULL, today = NULL) {
  dias <- deadline_days_remaining(data_limite, today = today)
  n <- length(dias)
  out <- rep("x", n)
  open_ok <- if (is.null(derived_status)) rep(TRUE, n) else tolower(as.character(derived_status)) %in% c("aberto", "encerrando")
  ok <- open_ok & !is.na(dias) & dias >= 0L
  out[ok & dias < 15L] <- "u"
  out[ok & dias >= 15L & dias <= 45L] <- "m"
  out[ok & dias > 45L] <- "l"
  out
}

deadline_light_html <- function(data_limite, derived_status = NULL, today = NULL) {
  dias <- deadline_days_remaining(data_limite, today = today)
  band <- deadline_band_vec(data_limite, derived_status = derived_status, today = today)
  vapply(seq_along(band), function(i) {
    b <- band[[i]]
    d <- dias[[i]]
    if (b == "u") "<span class=\"lz lzo\" title=\"Vence em menos de 15 dias\"></span>"
    else if (b == "m") "<span class=\"lz lzb\" title=\"Vence entre 15 e 45 dias\"></span>"
    else if (b == "l") "<span class=\"lz lzg\" title=\"Vence em mais de 45 dias\"></span>"
    else {
      ttl <- if (is.na(d)) "Sem data" else "Encerrado"
      sprintf("<span class=\"lz lzx\" title=\"%s\"></span>", ttl)
    }
  }, character(1))
}

v12_adherence_level <- function(score = NA_real_, stored_level = NA_character_) {
  n <- max(length(score), length(stored_level), 1L)
  sc <- .recycle(suppressWarnings(as.numeric(score)), n)
  lv <- .recycle(trimws(as.character(stored_level %||% "")), n)
  out <- rep("Não calculada", n)
  has_sc <- !is.na(sc) & is.finite(sc)
  out[has_sc & sc >= 75] <- "Muito alta"
  out[has_sc & sc >= 55 & sc < 75] <- "Alta"
  out[has_sc & sc >= 30 & sc < 55] <- "Média"
  out[has_sc & sc < 30] <- "Baixa"
  no_sc <- !has_sc & !is.na(lv) & nzchar(lv)
  if (any(no_sc)) {
    lvn <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", lv[no_sc]))
    mapped <- ifelse(grepl("muito", lvn), "Muito alta",
      ifelse(grepl("^alt", lvn), "Alta",
      ifelse(grepl("^med", lvn), "Média",
      ifelse(grepl("^baix", lvn), "Baixa", "Não calculada"))))
    out[no_sc] <- mapped
  }
  out
}

standardize_funder_name <- function(entidade, fonte_oficial = "", titulo = "") {
  n <- max(length(entidade), length(fonte_oficial), length(titulo), 1L)
  ent <- .recycle(trimws(as.character(entidade %||% "")), n)
  fid <- .recycle(tolower(trimws(as.character(fonte_oficial %||% ""))), n)
  tit <- .recycle(tolower(trimws(as.character(titulo %||% ""))), n)
  ent_l <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", ent))
  out <- ent
  out[fid == "cnpq" | grepl("\\bcnpq\\b|conselho nacional de desenvolvimento", ent_l)] <- "CNPq"
  out[fid == "capes" | grepl("\\bcapes\\b|coordenacao de aperfeicoamento", ent_l)] <- "CAPES"
  out[fid == "codevasf" | grepl("codevasf", ent_l)] <- "Codevasf"
  out[grepl("^doe_", fid) | grepl("department of energy|\\bdoe\\b", ent_l)] <- "DOE (EUA)"
  out[fid == "embrapii" | grepl("embrapii", ent_l)] <- "Embrapii"
  out[fid == "faperj" | grepl("faperj", ent_l)] <- "FAPERJ"
  out[fid == "fapesb" | grepl("fapesb", ent_l)] <- "FAPESB"
  out[fid == "fapesp" | grepl("fapesp", ent_l)] <- "FAPESP"
  out[fid == "fapemig" | grepl("fapemig", ent_l)] <- "FAPEMIG"
  out[fid == "fapesc" | grepl("fapesc", ent_l)] <- "FAPESC"
  out[fid == "fapema" | grepl("fapema", ent_l)] <- "FAPEMA"
  out[fid == "fapeal" | grepl("fapeal", ent_l)] <- "FAPEAL"
  out[fid == "facepe" | grepl("facepe", ent_l)] <- "FACEPE"
  out[fid == "funcap" | grepl("funcap", ent_l)] <- "FUNCAP"
  out[fid %in% c("finep", "finep_aero") | grepl("\\bfinep\\b", ent_l)] <- "Finep"
  out[fid == "nasa_sbir" | grepl("\\bnasa\\b", ent_l)] <- "NASA (EUA)"
  out[grepl("office of naval research|\\bonr\\b", paste(ent_l, tit))] <- "ONR (EUA)"
  out[fid == "sigitec" | grepl("petrobras|sigitec", ent_l)] <- "Petrobras"
  out[fid == "undp" | grepl("\\bpnud\\b|\\bundp\\b|united nations development", ent_l)] <- "PNUD"
  out[fid == "sebrae" | grepl("sebrae", ent_l)] <- "Sebrae e SENAI"
  out[fid == "secti_bahia" | grepl("secti", ent_l)] <- "SECTI-BA"
  out[fid %in% c("nsf_international", "nsf_qise", "nsf_cise", "nsf_nqni") | grepl("\\bnsf\\b|national science foundation", ent_l)] <- "NSF (EUA)"
  out[fid == "darpa_quantum_benchmarking" | grepl("\\bdarpa\\b", ent_l)] <- "DARPA (EUA)"
  out[fid == "neh" | grepl("national endowment for the humanities|\\bneh\\b", ent_l)] <- "NEH (EUA)"
  out[fid %in% c("horizon_europe", "quantum") | grepl("horizon|european commission", ent_l)] <- "Horizon Europe"
  out[fid == "erc" | grepl("european research council", ent_l)] <- "ERC (UE)"
  out[fid == "esa_solutions" | grepl("esa space|european space agency", ent_l)] <- "ESA (UE)"
  out[fid == "daad" | grepl("daad", ent_l)] <- "DAAD Brasil"
  out[fid == "humboldt" | grepl("humboldt", ent_l)] <- "Humboldt (Alemanha)"
  out[fid == "bndes" | grepl("\\bbndes\\b", ent_l)] <- "BNDES"
  out[fid %in% c("bnb_fundeci", "bnb_hubine") | grepl("banco do nordeste|\\bbnb\\b|fundeci", ent_l)] <- "BNB"
  out[fid == "fab_dcta" | grepl("dcta|fab|comando da aeronautica", ent_l)] <- "DCTA/FAB"
  out[fid == "aeb" | grepl("agencia espacial brasileira|\\baeb\\b", ent_l)] <- "AEB"
  out[fid == "embrapa" | grepl("embrapa", ent_l)] <- "Embrapa"
  out[fid == "sudene" | grepl("sudene", ent_l)] <- "SUDENE"
  out[fid == "softex" | grepl("softex", ent_l)] <- "Softex"
  out[fid == "grants_gov" & out == ent & !grepl("office of naval research", tit)] <- "Grants.gov (EUA)"
  out[!nzchar(out) | is.na(out)] <- "Não informado"
  out
}

classify_abrangencia_nivel <- function(pais_origem, localidade = "", titulo = "", entidade = "") {
  n <- max(length(pais_origem), length(localidade), length(titulo), length(entidade), 1L)
  p <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", trimws(as.character(.recycle(pais_origem %||% "", n)))))
  loc <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", trimws(as.character(.recycle(localidade %||% "", n)))))
  tit <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", trimws(as.character(.recycle(titulo %||% "", n)))))
  ent <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", trimws(as.character(.recycle(entidade %||% "", n)))))
  comb <- paste(p, loc, tit, ent)
  is_ba <- grepl("\\bfapesb\\b|\\bsecti[- ]?ba\\b|\\bbahia\\b|\\bsalvador\\b", comb)
  is_br <- is_ba | grepl("brasil|brazil", p) | ent %in% c("cnpq", "capes", "finep", "embrapii", "codevasf", "petrobras", "sebrae e senai", "faperj", "fapesp", "fapemig", "fapesc", "fapema", "fapeal", "facepe", "funcap", "bndes", "bnb", "aeb", "dcta/fab", "embrapa", "sudene", "softex")
  ifelse(is_ba, "Bahia", ifelse(is_br, "Brasil", "Internacional"))
}

detect_contratacao_servico <- function(titulo = "", tipo_oportunidade = "", entidade = "", fonte_oficial = "") {
  n <- max(length(titulo), length(tipo_oportunidade), length(entidade), length(fonte_oficial), 1L)
  tit <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", as.character(.recycle(titulo %||% "", n))))
  tp <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", as.character(.recycle(tipo_oportunidade %||% "", n))))
  ent <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", as.character(.recycle(entidade %||% "", n))))
  fid <- tolower(as.character(.recycle(fonte_oficial %||% "", n)))
  is_pnud <- fid == "undp" | grepl("\\bpnud\\b|\\bundp\\b", ent)
  is_petro_op <- grepl("petrobras", ent) & grepl("^op\\d{3,4}\\b", tit)
  has_svc_kw <- grepl("contratacao de (empresa|servico)|aquisicao de licenca|pregao|tomada de preco|cotacao eletr|rfp|request for proposal|procurement notice|consultoria individual|\\bic\\b.*avaliacao", tit)
  (tp == "contratacao de servico") | is_pnud | is_petro_op | has_svc_kw
}

detect_restricao_elegibilidade <- function(titulo = "", entidade = "", elegibilidade = "", texto_bruto = "", tipo_oportunidade = "", fonte_oficial = "") {
  n <- max(length(titulo), length(entidade), length(elegibilidade), length(tipo_oportunidade), length(fonte_oficial), 1L)
  tit <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", as.character(.recycle(titulo %||% "", n))))
  ent <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", as.character(.recycle(entidade %||% "", n))))
  elg <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", as.character(.recycle(elegibilidade %||% "", n))))
  tp <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", as.character(.recycle(tipo_oportunidade %||% "", n))))
  fid <- tolower(as.character(.recycle(fonte_oficial %||% "", n)))

  inel <- rep(FALSE, n)
  motivo <- rep(NA_character_, n)

  m_nasa_sbir <- (fid == "nasa_sbir" | grepl("\\bnasa\\b", ent)) & grepl("\\bsbir\\b|\\bsttr\\b", paste(tit, tp))
  inel[m_nasa_sbir] <- TRUE
  motivo[m_nasa_sbir] <- "Restrita a pequenas empresas dos EUA"

  m_fip <- grepl("\\bfip\\b|selecao de gestor de fundo|gestor(es)? de fundo", paste(tit, tp)) | grepl("gestores de fundos registrados na cvm|administradores de carteiras registrados na cvm", elg)
  inel[m_fip] <- TRUE
  motivo[m_fip] <- "Destinada a gestores de fundos registrados na CVM"

  list(elegivel = !inel, motivo = motivo)
}

classify_categoria_pesquisa <- function(tipo_contratacao_servico = FALSE, abrangencia_nivel = "Brasil", titulo = "", entidade = "") {
  n <- max(length(tipo_contratacao_servico), length(abrangencia_nivel), length(titulo), 1L)
  svc <- as.logical(.recycle(tipo_contratacao_servico, n))
  abr <- as.character(.recycle(abrangencia_nivel, n))
  tit <- tolower(as.character(.recycle(titulo %||% "", n)))
  ifelse(
    !is.na(svc) & svc,
    "Contratação de serviço",
    ifelse(
      abr == "Internacional" | grepl("colabora[cç][aã]o internacional|coopera[cç][aã]o internacional|bilateral|international collaboration", tit),
      "Colaboração internacional em projetos de pesquisa",
      "Financiamento de atividades acadêmicas"
    )
  )
}
