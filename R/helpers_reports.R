# R/helpers_reports.R
# Módulo de Geradores do Boletim Semanal e Revisão Mensal de Oportunidades

#' Extrai o link mais específico e direto para o edital/oportunidade
get_effective_edital_link <- function(row) {
  link_d <- if ("link_detalhe" %in% names(row)) row$link_detalhe[[1]] %||% "" else ""
  link_o <- if ("link_origem" %in% names(row)) row$link_origem[[1]] %||% "" else ""

  link_d <- trimws(as.character(link_d))
  link_o <- trimws(as.character(link_o))

  is_invalid <- function(l) {
    !nzchar(l) || is.na(l) || grepl("linkedin\\.com|facebook\\.com|instagram\\.com|youtube\\.com|/sobre|/about|/contato", l, ignore.case = TRUE)
  }

  if (!is_invalid(link_d)) return(link_d)
  if (!is_invalid(link_o)) return(link_o)

  if (nzchar(link_d) && !is.na(link_d)) return(link_d)
  if (nzchar(link_o) && !is.na(link_o)) return(link_o)

  "https://www.google.com"
}

generate_v12_bulletin <- function(conn, tipo = "sem", reference_date = status_today(), opps_pre = NULL) {
  if (is.character(reference_date)) reference_date <- as.Date(reference_date)
  tipo <- if (identical(tipo, "men")) "men" else "sem"

  opps <- if (!is.null(opps_pre)) {
    opps_pre
  } else {
    filter_validated(tibble::as_tibble(read_table(conn, "oportunidades")))
  }
  if (nrow(opps) == 0L) {
    empty_tit <- if (tipo == "sem") "Boletim Semanal de Oportunidades" else "Revisão Mensal de Oportunidades"
    return(list(title = empty_tit, count = 0L, opps = tibble::tibble(), markdown = "Nenhuma chamada aberta no período.", html = "<p>Nenhuma chamada aberta no período.</p>"))
  }

  if (!"derived_status" %in% names(opps)) opps$derived_status <- derive_status_df(opps, today = reference_date)
  if (!"entidade_std" %in% names(opps)) opps <- enrich_v12_opportunities_df(opps)
  eco_list <- row_eco_units(opps)

  has_unit <- vapply(eco_list, length, integer(1)) > 0L
  is_open_elig <- (opps$derived_status %in% c("aberto", "encerrando")) &
    (!isTRUE(opps$tipo_contratacao_servico) & !opps$tipo_contratacao_servico) &
    opps$elegivel & has_unit

  opps$primary_unit <- vapply(eco_list, function(v) if (length(v) > 0L) v[[1L]] else NA_character_, character(1))
  dl_dates <- parse_date_safe(opps$data_limite)
  dias <- deadline_days_remaining(opps$data_limite, today = reference_date)

  used_fallback_note <- ""
  if (tipo == "sem") {
    # Última segunda-feira (wday: 1 = Domingo, 2 = Segunda ... 7 = Sábado)
    wd <- as.POSIXlt(reference_date)$wday # 0=Sun, 1=Mon
    back_days <- if (wd == 0L) 6L else wd - 1L
    last_monday <- reference_date - back_days
    cap_dates <- parse_date_safe(opps$data_hora_coleta)
    idx <- which(is_open_elig & !is.na(cap_dates) & cap_dates >= last_monday)
    if (length(idx) == 0L) {
      idx <- which(is_open_elig & !is.na(dias) & dias >= 0L & dias <= 45L)
      used_fallback_note <- "Critério aplicado: chamadas abertas elegíveis com prazo nos próximos 45 dias (nenhuma captura nova desde a segunda-feira anterior ou filtro por prazo ativo)."
    } else {
      used_fallback_note <- sprintf("Critério aplicado: chamadas abertas elegíveis identificadas ou atualizadas desde %s.", format(last_monday, "%d/%m/%Y"))
    }
  } else {
    ref_ym <- format(reference_date, "%Y-%m")
    idx <- which(is_open_elig & !is.na(dl_dates) & format(dl_dates, "%Y-%m") == ref_ym)
    if (length(idx) == 0L) {
      next_m <- seq(as.Date(format(reference_date, "%Y-%m-01")), by = "1 month", length.out = 2L)[2L]
      next_ym <- format(next_m, "%Y-%m")
      idx <- which(is_open_elig & !is.na(dl_dates) & format(dl_dates, "%Y-%m") == next_ym)
      used_fallback_note <- sprintf("Consolidado das chamadas abertas com prazo em %s.", format(next_m, "%m/%Y"))
    } else {
      used_fallback_note <- sprintf("Consolidado das chamadas abertas com prazo em %s.", format(reference_date, "%m/%Y"))
    }
  }

  sel_df <- opps[idx, , drop = FALSE]
  tit <- if (tipo == "sem") "Boletim Semanal de Oportunidades" else "Revisão Mensal de Oportunidades"

  if (nrow(sel_df) == 0L) {
    return(list(
      title = tit,
      count = 0L,
      opps = sel_df,
      markdown = paste0("# ", tit, "\n\nNenhuma chamada elegível encontrada para o período.\n"),
      html = '<p class="ph">Nenhuma chamada elegível encontrada para o período selecionado.</p>'
    ))
  }

  md <- sprintf("# %s\n\n_%s_\n", tit, used_fallback_note)
  html_parts <- character()

  for (u in ECO_ORDER) {
    u_rows <- which(sel_df$primary_unit == u)
    if (length(u_rows) == 0L) next
    u_dl <- parse_date_safe(sel_df$data_limite[u_rows])
    u_rows <- u_rows[order(u_dl, na.last = TRUE)]
    u_name <- unit_display_name(u, for_subtab = FALSE)
    u_icon <- unit_icon_html(u)
    ideia_pr <- UNIT_META[[u]]$ideia[[1L]]
    ideia_cs <- UNIT_META[[u]]$ideia[[2L]]
    ideia_txt <- sprintf(
      "%s. Consórcio recomendado: %s.",
      if (grepl("^projeto", ideia_pr, ignore.case = TRUE)) {
        paste0(toupper(substr(ideia_pr, 1L, 1L)), substr(ideia_pr, 2L, nchar(ideia_pr)))
      } else {
        paste("Projeto de", ideia_pr)
      },
      ideia_cs
    )

    md <- paste0(md, sprintf("\n## %s\n", u_name))
    cards_html <- character()

    for (ri in u_rows) {
      r <- sel_df[ri, , drop = FALSE]
      obj <- if (isTRUE(r$objeto_extraido[[1]])) r$objeto_display[[1]] else "Descrição não extraída da fonte. Consulte o edital."
      pz <- if (is.na(parse_date_safe(r$data_limite[[1]]))) "Não informado" else format_date_ddmmyyyy(r$data_limite[[1]])
      val <- r$valor_display[[1]]
      eff_url <- get_effective_edital_link(r)

      md <- paste0(md, sprintf(
        "\n### %s\n%s\n\n- **Financiador:** %s\n- **Prazo limite de submissão:** %s\n- **Valor:** %s\n- **Ideia de projeto / consórcio:** %s\n- **Link:** %s\n",
        r$titulo[[1]], obj, r$entidade_std[[1]], pz, val, ideia_txt, eff_url
      ))

      cards_html <- c(cards_html, sprintf(
        '<div class="bcard">
           <h5><a href="%s" target="_blank" rel="noopener" style="color:inherit;text-decoration:none">%s</a></h5>
           <p class="ds">%s</p>
           <div class="mt"><span><b>Financiador:</b> %s</span><span><b>Prazo limite de submissão:</b> %s</span><span><b>Valor:</b> %s</span></div>
           <div class="id"><b>Ideia de projeto / consórcio:</b> %s</div>
         </div>',
        htmltools::htmlEscape(eff_url),
        htmltools::htmlEscape(r$titulo[[1]]),
        htmltools::htmlEscape(obj),
        htmltools::htmlEscape(r$entidade_std[[1]]),
        htmltools::htmlEscape(pz),
        htmltools::htmlEscape(val),
        htmltools::htmlEscape(ideia_txt)
      ))
    }

    html_parts <- c(
      html_parts,
      sprintf('<div class="bgrp">%s%s</div>%s', u_icon, htmltools::htmlEscape(u_name), paste(cards_html, collapse = ""))
    )
  }

  note_html <- sprintf(
    '<div class="note">%s Ideias de projeto e consórcio geradas por regra, para discussão com os núcleos. Fonte: Radar da Inovação, NEI/SENAI CIMATEC.</div>',
    htmltools::htmlEscape(used_fallback_note)
  )
  body_html <- paste0('<div style="margin-top:6px">', paste(html_parts, collapse = ""), note_html, '</div>')

  list(
    title = tit,
    count = nrow(sel_df),
    opps = sel_df,
    markdown = md,
    html = body_html
  )
}

generate_weekly_bulletin <- function(conn, reference_date = status_today(), opps_pre = NULL) {
  generate_v12_bulletin(conn, tipo = "sem", reference_date = reference_date, opps_pre = opps_pre)
}

generate_monthly_review <- function(conn, reference_date = status_today(), opps_pre = NULL) {
  generate_v12_bulletin(conn, tipo = "men", reference_date = reference_date, opps_pre = opps_pre)
}
