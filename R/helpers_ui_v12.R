# R/helpers_ui_v12.R
# Módulo central com metadados visuais, SVG do Radar animado, listas, eixos,
# financiadores e detalhe deslizante seguindo o protótipo v12 e descritivo.

AGAVE_SVG <- '<svg viewBox="0 0 24 24" aria-hidden="true"><g fill="#2e9e44"><path d="M12 22 10.5 8 12 1.5 13.5 8z"/><path d="M12 22 7.2 9.8 4.8 3.8 9.6 9.4z"/><path d="M12 22 16.8 9.8 19.2 3.8 14.4 9.4z"/><path d="M12 22 4.6 14.2 1 10.6 6.6 12.6z"/><path d="M12 22 19.4 14.2 23 10.6 17.4 12.6z"/></g><rect x="5.5" y="21" width="13" height="2" rx="1" fill="#2e9e44"/></svg>'
ROCKET_SVG <- '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 1.5c3.1 2.3 4.7 5.8 4.7 9.9V16H7.3v-4.6C7.3 7.3 8.9 3.8 12 1.5z" fill="#E8710A"/><circle cx="12" cy="9.3" r="2.1" fill="#0047B6"/><path d="M7.3 12.4 4.2 15.6V19.4l3.1-2.1zM16.7 12.4l3.1 3.2v3.8l-3.1-2.1z" fill="#0047B6"/><path d="M9.6 17h4.8l-.9 3.1L12 22.4l-1.5-2.3z" fill="#E8710A" opacity=".85"/></svg>'

ECO_ORDER <- c("Mar", "Sertão", "Aeroespacial", "Digital", "Park", "Startups", "Universidade")

UNIT_META <- list(
  "Mar" = list(
    short = "CIMATEC Mar",
    full = "CIMATEC Mar",
    subtab = "CIMATEC Mar",
    tone = "#1476FF",
    logo = "unit_logos/mar.webp",
    eixo_label = "Eixo Temático Naval/Offshore",
    table_title = "Oportunidades do Setor Marítimo",
    ideia = c("solução em engenharia naval, robótica submarina ou energia offshore", "CIMATEC Mar + empresa do setor marítimo ou offshore + ICT parceira"),
    eixos = list(
      "Defesa & Marinha do Brasil" = "defesa|marinha|naval research|navy",
      "Energia Marítima & Offshore" = "offshore|energia|descarboniz|hidrato|riser|flowline|eolica",
      "Engenharia Naval e Oceânica" = "naval|oceanograf|oceanic|maritim|navio|embarcac",
      "Infraestrutura de Ensaio" = "infraestrutura|ensaio|laborat|tanque",
      "Inteligência Artificial Marítima" = "inteligencia artificial|\\bia\\b|\\bai\\b",
      "Portos & Logística Marítima" = "porto|portuari|logistic|cabotag",
      "ROV / AUV / USV" = "rov|auv|usv|robotica submarina|subsea|pig|coiled"
    )
  ),
  "Sertão" = list(
    short = "CIMATEC Sertão",
    full = "CIMATEC Sertão",
    subtab = "CIMATEC Sertão",
    tone = "#1A8BFF",
    logo = "unit_logos/sertao.webp",
    eixo_label = "Eixo temático",
    table_title = "Oportunidades do Sertão",
    ideia = c("tecnologia para convivência com o semiárido, água ou agricultura familiar", "CIMATEC Sertão + cooperativa ou associação de produtores + órgão estadual"),
    eixos = list(
      "Água e dessalinização" = "agua|water|dessaliniz|desalin|irriga|reuso|cisterna",
      "Agricultura e agroindústria" = "agric|agro|irriga|pecuaria|apicult|mandioca|silagem",
      "Convivência com o semiárido" = "semiarido|semi-arid|sertao|sao francisco|seca|caatinga|drought",
      "Energias renováveis" = "renovav|solar|eolic|fotovoltaic|biogas|biomassa|wind|energia"
    )
  ),
  "Aeroespacial" = list(
    short = "CIMATEC Aeroespacial",
    full = "CIMATEC Aeroespacial",
    subtab = "CIMATEC Aeroespacial",
    tone = "#1E96FF",
    logo = "unit_logos/aeroespacial.webp",
    eixo_label = "Eixo temático",
    table_title = "Oportunidades do Setor Aeroespacial",
    ideia = c("aplicação em sistemas aeronáuticos, espaciais ou de defesa", "CIMATEC Aeroespacial + empresa do setor + instituto de pesquisa"),
    eixos = list(
      "Aeronáutica e aviação" = "aeronaut|aviac|aviation|aircraft|evtol|uav|vant|drone",
      "Defesa" = "defesa|defense|militar|dcta|fab|radar|guerra eletronica",
      "Espaço e satélites" = "espac|satelit|space|nasa|esa|orbital|lancador|foguete|aeb",
      "Materiais e manufatura avançada" = "materia|compost|manufatura|fibra de carbono|propuls"
    )
  ),
  "Digital" = list(
    short = "CIMATEC Digital e Criativo",
    full = "CIMATEC Digital e Criativo",
    subtab = "CIMATEC Digital e Criativo",
    tone = "#22A6FF",
    logo = "unit_logos/digital.webp",
    eixo_label = "Eixo temático",
    table_title = "Oportunidades do Setor Digital e Criativo",
    ideia = c("aplicação de inteligência artificial, dados ou indústria 4.0", "CIMATEC Digital e Criativo + empresa demandante + ICT parceira"),
    eixos = list(
      "Dados e sistemas de informação" = "dados|sistemas de informac|data|cloud|nuvem|cibersegur|software|hpc",
      "Economia criativa" = "criativ|cultura|design|games|audiovisual",
      "Indústria 4.0" = "industria 4|robotica|automac|iot|gemeo digital|digital twin|5g|6g",
      "Inteligência artificial" = "inteligencia artificial|\\bia\\b|\\bai\\b|machine learning|deep learning|llm",
      "Tecnologias quânticas" = "quantic|quantum|qise|nqni"
    )
  ),
  "Park" = list(
    short = "CIMATEC Park",
    full = "CIMATEC Park",
    subtab = "CIMATEC Park",
    tone = "#4AB6FF",
    logo = "unit_logos/park.webp",
    eixo_label = "Eixo temático",
    table_title = "Oportunidades do CIMATEC Park",
    ideia = c("projeto de desenvolvimento tecnológico com empresa residente", "CIMATEC Park + empresa âncora"),
    eixos = list(
      "Desenvolvimento tecnológico" = "desenvolvimento|tecnolog|inovac|prototip|planta piloto|pd&i",
      "Infraestrutura tecnológica" = "infraestrutura|laborat|ensaio|metrolog|calibrac",
      "Pesquisa aplicada" = "pesquisa aplicada|applied research|manufatura|materiais|hidrogenio|descarboniz|economia circular"
    )
  ),
  "Startups" = list(
    short = "CIMATEC Startups",
    full = "CIMATEC Startups",
    subtab = "CIMATEC Startups",
    tone = "#70C7FF",
    logo = "unit_logos/startups.webp",
    eixo_label = "Eixo Temático Startups e Inovação Aberta",
    table_title = "Oportunidades para Startups",
    ideia = c("projeto de inovação com startup ou pequena empresa de base tecnológica", "Startup ou MPE proponente + CIMATEC como ICT parceira"),
    eixos = list(
      "Aceleração e incubação" = "aceler|incuba|catalisa|centelha|spin-off",
      "Inovação aberta" = "inovacao aberta|open innovation|desafio|parceria|matchmaking",
      "Subvenção econômica" = "subvencao|nao reembolsavel|pipe|tecnova|economica",
      "Venture capital e fundos" = "fundo|fip|invest|venture|seed|capital semente|anjo"
    )
  ),
  "Universidade" = list(
    short = "Universidade CIMATEC",
    full = "Universidade CIMATEC",
    subtab = "Universidade SENAI CIMATEC",
    tone = "#9AD8FF",
    logo = "unit_logos/universidade.webp",
    eixo_label = "Nível de formação",
    table_title = "Oportunidades para a Universidade",
    ideia = c("projeto de pesquisa com formação de mestres e doutores", "Universidade SENAI CIMATEC + grupo de pesquisa + empresa parceira"),
    eixos = list(
      "Bolsas de pesquisa" = "bolsa|fellowship|scholarship|produtividade|pibic|pibiti|mobilidade",
      "Formação de mestres e doutores" = "mestr|doutor|phd|graduate|pos-doc|postdoc|pos-graduac",
      "Projetos de pesquisa" = "pesquisa|projeto|research|grant|chamada",
      "Transferência de tecnologia" = "transferencia|ict|incuba|cooperac|patente"
    )
  )
)

unit_icon_html <- function(u) {
  if (identical(u, "Sertão")) return(sprintf('<span class="ci">%s</span>', AGAVE_SVG))
  if (identical(u, "Startups")) return(sprintf('<span class="ci">%s</span>', ROCKET_SVG))
  cls <- switch(u,
    "Mar" = "fa-anchor",
    "Aeroespacial" = "fa-plane",
    "Digital" = "fa-lightbulb",
    "Park" = "fa-industry",
    "Universidade" = "fa-graduation-cap",
    "fa-layer-group"
  )
  sprintf('<i class="fa-solid %s" style="color:#0047B6"></i>', cls)
}

unit_display_name <- function(u, for_subtab = FALSE) {
  m <- UNIT_META[[u]]
  if (is.null(m)) return(as.character(u))
  if (isTRUE(for_subtab)) m$subtab else m$full
}

# Mapeamento de grupos institucionais para aba Financiadores
FUNDER_GROUPS <- list(
  "Governo federal" = list(color = "#0047B6", bg = "#e6eefb", types = c("Agência federal", "Empresa pública federal", "Organização social federal")),
  "Fundações estaduais" = list(color = "#0F9F8F", bg = "#e3f5f2", types = c("Fundação estadual de amparo à pesquisa", "Secretaria estadual")),
  "Empresas e Sistema S" = list(color = "#7C5CC4", bg = "#f0ebfb", types = c("Empresa", "Sistema S")),
  "Internacionais" = list(color = "#E8710A", bg = "#fdf0e4", types = c("Organismo multilateral", "Governo estrangeiro"))
)

infer_funder_type <- function(entidade_std, pais = "Brasil") {
  el <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", trimws(as.character(entidade_std %||% ""))))
  pl <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", trimws(as.character(pais %||% ""))))
  if (el %in% c("fapesb", "faperj", "fapesp", "fapemig", "fapesc", "fapema", "fapeal", "facepe", "funcap")) {
    return("Fundação estadual de amparo à pesquisa")
  }
  if (grepl("secti", el)) return("Secretaria estadual")
  if (el %in% c("embrapii", "softex")) return("Organização social federal")
  if (el %in% c("codevasf", "bndes", "bnb", "embrapa", "sudene")) return("Empresa pública federal")
  if (el %in% c("petrobras")) return("Empresa")
  if (grepl("sebrae|senai", el)) return("Sistema S")
  if (el %in% c("pnud", "horizon europe", "erc (ue)", "esa (ue)")) return("Organismo multilateral")
  if (grepl("\\(eua\\)|alemanha", el) || !(grepl("brasil|brazil", pl))) return("Governo estrangeiro")
  "Agência federal"
}

funder_group_from_type <- function(tp) {
  for (gn in names(FUNDER_GROUPS)) {
    if (tp %in% FUNDER_GROUPS[[gn]]$types) {
      g <- FUNDER_GROUPS[[gn]]
      return(list(group = gn, color = g$color, bg = g$bg))
    }
  }
  list(group = "Governo federal", color = "#0047B6", bg = "#e6eefb")
}

funder_logo_path <- function(entidade_std) {
  slug <- tolower(chartr("áàâãéêíóôõúç", "aaaaeeiooouc", trimws(as.character(entidade_std %||% ""))))
  slug <- gsub("\\s*\\([^)]*\\)", "", slug)
  slug <- gsub("[^a-z0-9]+", "-", slug)
  slug <- gsub("(^-|-$)", "", slug)
  for (cand in c(paste0(slug, ".png"), paste0(slug, ".webp"), paste0(slug, ".jpg"), paste0(gsub("-", "_", slug), ".png"))) {
    if (file.exists(file.path("logos", cand))) return(paste0("logos/", cand))
  }
  NULL
}

# Enriquece o data.frame de oportunidades uma única vez no load/refresh com todas as colunas v12
enrich_v12_opportunities_df <- function(df) {
  if (is.null(df) || nrow(df) == 0L) return(df)
  n <- nrow(df)
  col <- function(nm, def = NA_character_) if (nm %in% names(df)) df[[nm]] else rep(def, n)

  ent_raw <- col("entidade", "")
  fid_raw <- col("fonte_oficial", "")
  tit_raw <- col("titulo", "")
  pais_raw <- col("pais_origem", "")
  loc_raw <- col("localidade", "")
  elg_raw <- col("elegibilidade", "")
  tp_raw <- col("tipo_oportunidade", "")
  desc_raw <- col("descricao_resumida", "")
  desc_full <- col("descricao_completa", "")

  df$entidade_std <- standardize_funder_name(ent_raw, fid_raw, tit_raw)
  df$abrangencia_nivel <- classify_abrangencia_nivel(pais_raw, loc_raw, tit_raw, df$entidade_std)
  df$abrangencia_display <- ifelse(
    df$abrangencia_nivel == "Bahia", "Brasil · Bahia",
    ifelse(nzchar(trimws(as.character(pais_raw %||% ""))), as.character(pais_raw), df$abrangencia_nivel)
  )

  df$tipo_contratacao_servico <- detect_contratacao_servico(tit_raw, tp_raw, df$entidade_std, fid_raw)
  el_res <- detect_restricao_elegibilidade(tit_raw, df$entidade_std, elg_raw, col("texto_bruto", ""), tp_raw, fid_raw)
  df$elegivel <- as.logical(el_res$elegivel)
  df$motivo_inelegibilidade <- el_res$motivo

  df$categoria_pesquisa <- classify_categoria_pesquisa(df$tipo_contratacao_servico, df$abrangencia_nivel, tit_raw, df$entidade_std)

  val_num <- if ("valor" %in% names(df)) suppressWarnings(as.numeric(df$valor)) else suppressWarnings(as.numeric(col("valor_financiado", NA_real_)))
  val_txt <- if ("valor_texto" %in% names(df)) as.character(df$valor_texto) else rep(NA_character_, n)
  moeda_col <- if ("moeda" %in% names(df)) as.character(df$moeda) else rep("BRL", n)
  df$valor_num <- val_num
  df$valor_display <- format_valor_display(val_num, val_txt, moeda_col)

  desc_clean <- trimws(as.character(dplyr::coalesce(desc_raw, desc_full, "")))
  desc_clean[is.na(desc_clean) | tolower(desc_clean) %in% c("", "na", "resumo não disponível.", "resumo não disponível")] <- ""
  df$objeto_display <- desc_clean
  df$objeto_extraido <- nzchar(desc_clean)

  df$condicao_participacao <- ifelse(
    !df$elegivel & !is.na(df$motivo_inelegibilidade),
    as.character(df$motivo_inelegibilidade),
    ifelse(
      !is.na(elg_raw) & nzchar(trimws(as.character(elg_raw))) & nchar(trimws(as.character(elg_raw))) <= 180L,
      trimws(as.character(elg_raw)),
      NA_character_
    )
  )
  df
}

# Extrai vetor canônico de unidades aderentes (ECO_ORDER) a partir da coluna `campus` + match textual
row_eco_units <- function(df) {
  n <- nrow(df)
  if (is.null(n) || n == 0L) return(list())
  # Constrói máscara booleana por unidade usando campus_match_mask (inclui Sede e Park!)
  unit_masks <- lapply(ECO_ORDER, function(u) {
    if (identical(u, "Park")) {
      campus_match_mask(df, c("Park", "Sede e Park"))
    } else if (identical(u, "Startups")) {
      m <- campus_match_mask(df, "Startups")
      comb <- normalize_text(paste(df$titulo %||% "", df$descricao_resumida %||% "", df$palavras_chave %||% "", df$tipo_oportunidade %||% ""))
      m | grepl("startup|incubad|acelerac|subvencao economica|pipe|tecnova|catalisa", comb)
    } else {
      campus_match_mask(df, u)
    }
  })
  names(unit_masks) <- ECO_ORDER
  lapply(seq_len(n), function(i) {
    ECO_ORDER[vapply(ECO_ORDER, function(u) isTRUE(unit_masks[[u]][[i]]), logical(1))]
  })
}

# Normaliza rótulos legados do campo campus para padrão por extenso do descritivo
format_campi_extenso <- function(units_vec) {
  if (length(units_vec) == 0L) return(character())
  vapply(units_vec, function(u) unit_display_name(u, for_subtab = FALSE), character(1))
}

# ─── Radar Animado SVG (idêntico ao protótipo v12) ───────────────────────────
.radar_frac <- function(d) {
  d <- pmax(0, suppressWarnings(as.numeric(d)))
  ifelse(d <= 14, 0.10 + 0.22 * d / 14,
    ifelse(d <= 30, 0.32 + 0.23 * (d - 14) / 16,
      ifelse(d <= 60, 0.55 + 0.23 * (d - 30) / 30,
        0.78 + 0.17 * pmin(1, (d - 60) / 120))))
}

.radar_marker_svg <- function(abr_nivel, x, y, r, col) {
  if (identical(abr_nivel, "Bahia")) {
    sprintf('<path class="core" d="M%.2f %.2f L%.2f %.2f L%.2f %.2fZ" fill="%s"/>',
            x, y - r * 1.25, x + r * 1.15, y + r * 0.85, x - r * 1.15, y + r * 0.85, col)
  } else if (identical(abr_nivel, "Brasil")) {
    sprintf('<circle class="core" cx="%.2f" cy="%.2f" r="%.1f" fill="%s"/>', x, y, r, col)
  } else {
    sprintf('<rect class="core" x="%.2f" y="%.2f" width="%.2f" height="%.2f" fill="%s"/>',
            x - r * 0.9, y - r * 0.9, r * 1.8, r * 1.8, col)
  }
}

build_svg_radar_html <- function(open_elig_df, eco_list, vf_band = "", vf_abr = "") {
  C <- 300; R <- 205; N <- length(ECO_ORDER); SP <- 360 / N; T_sec <- 8
  P <- function(a) c(C + R * sin(a * pi / 180), C - R * cos(a * pi / 180))

  # Filtra para pontos no radar (precisam ter data_limite >= hoje e >= 1 unidade aderente)
  dias_all <- deadline_days_remaining(open_elig_df$data_limite)
  band_all <- deadline_band_vec(open_elig_df$data_limite, open_elig_df$derived_status)
  has_date <- !is.na(dias_all) & dias_all >= 0L & band_all %in% c("u", "m", "l")
  abr_code <- ifelse(open_elig_df$abrangencia_nivel == "Bahia", "BA", ifelse(open_elig_df$abrangencia_nivel == "Brasil", "BR", "INT"))

  keep_filter <- has_date &
    (!nzchar(vf_band) | band_all == vf_band) &
    (!nzchar(vf_abr) | abr_code == vf_abr)

  rings_svg <- paste(vapply(c(0.32, 0.55, 0.78, 1), function(f) {
    is_outer <- f == 1
    sprintf('<circle cx="%d" cy="%d" r="%.1f" fill="none" stroke="rgba(255,255,255,%.2f)" stroke-width="1" %s/>',
            C, C, R * f, if (is_outer) 0.35 else 0.16, if (!is_outer) 'stroke-dasharray="3 4"' else "")
  }, character(1)), collapse = "")

  spokes_svg <- paste(vapply(seq_len(N) - 1L, function(i) {
    xy <- P(i * SP)
    sprintf('<line x1="%d" y1="%d" x2="%.2f" y2="%.2f" stroke="rgba(255,255,255,.14)"/>', C, C, xy[1], xy[2])
  }, character(1)), collapse = "")

  ring_labels <- paste(c(
    sprintf('<text x="%d" y="%.1f" fill="rgba(255,255,255,.55)" font-size="10" font-family="Arial">14 d</text>', C + 4, C - R * 0.32 + 12),
    sprintf('<text x="%d" y="%.1f" fill="rgba(255,255,255,.55)" font-size="10" font-family="Arial">30 d</text>', C + 4, C - R * 0.55 + 12),
    sprintf('<text x="%d" y="%.1f" fill="rgba(255,255,255,.55)" font-size="10" font-family="Arial">60 d</text>', C + 4, C - R * 0.78 + 12),
    sprintf('<text x="%d" y="%d" text-anchor="middle" fill="rgba(255,255,255,.7)" font-size="9.5" font-weight="700" font-family="Arial" letter-spacing="1">HOJE</text>', C, C + 4)
  ), collapse = "")

  sweep_paths <- paste(vapply(0:11, function(k) {
    p1 <- P(-k * 4); p2 <- P(-(k + 1) * 4)
    sprintf('<path d="M%d,%d L%.2f,%.2f A%d,%d 0 0 0 %.2f,%.2f Z" fill="rgba(42,168,242,%.3f)"/>',
            C, C, p1[1], p1[2], R, R, p2[1], p2[2], 0.30 * (1 - k / 12))
  }, character(1)), collapse = "")
  sweep_svg <- sprintf('<g class="sweep">%s<line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#7fd0ff" stroke-width="2"/></g>', sweep_paths, C, C, C, C - R)

  blips <- character()
  counts <- setNames(integer(N), ECO_ORDER)
  for (i in seq_len(N)) {
    u <- ECO_ORDER[[i]]
    idx_u <- which(keep_filter & vapply(eco_list, function(v) u %in% v, logical(1)))
    counts[[u]] <- length(idx_u)
    if (length(idx_u) > 0L) {
      idx_u <- idx_u[order(dias_all[idx_u])]
      m_u <- length(idx_u)
      for (k in seq_len(m_u)) {
        row_i <- idx_u[[k]]
        ang <- (i - 1) * SP + SP * k / (m_u + 1) + (if (k %% 2L == 1L) 2.5 else -2.5)
        d <- dias_all[[row_i]]
        r_px <- R * .radar_frac(d)
        x <- C + r_px * sin(ang * pi / 180)
        y <- C - r_px * cos(ang * pi / 180)
        col <- if (d < 15L) "#ff9f43" else if (d <= 45L) "#2aa8f2" else "#3ecf8e"
        del <- sprintf("%.2f", -(T_sec - ang / 360 * T_sec))
        b_code <- band_all[[row_i]]
        a_code <- abr_code[[row_i]]
        id_reg <- htmltools::htmlEscape(open_elig_df$id_registro[[row_i]])
        tit_esc <- htmltools::htmlEscape(open_elig_df$titulo[[row_i]])
        fin_esc <- htmltools::htmlEscape(open_elig_df$entidade_std[[row_i]])
        abr_esc <- htmltools::htmlEscape(open_elig_df$abrangencia_display[[row_i]])
        prazo_str <- format_date_ddmmyyyy(open_elig_df$data_limite[[row_i]])
        dias_lbl <- if (d == 0L) "vence hoje" else if (d == 1L) "1 dia" else sprintf("%d dias", d)
        val_esc <- htmltools::htmlEscape(open_elig_df$valor_display[[row_i]])
        sc_raw <- if ("score_aderencia" %in% names(open_elig_df)) suppressWarnings(as.numeric(open_elig_df$score_aderencia[[row_i]])) else NA_real_
        ad_str <- if (!is.na(sc_raw) && is.finite(sc_raw)) sprintf("%.0f%%", sc_raw) else "Não calculada"

        blips <- c(blips, sprintf(
          '<g class="bl" data-b="%s" data-a="%s" data-blip="%s" data-open-id="%s" data-c="%s" data-tip-title="%s" data-tip-fin="%s" data-tip-unit="%s" data-tip-abr="%s" data-tip-prazo="%s (%s)" data-tip-val="%s" data-tip-ad="%s" style="--d:%ss"><circle class="halo" cx="%.2f" cy="%.2f" r="6.5" fill="%s"/>%s</g>',
          b_code, a_code, id_reg, id_reg, htmltools::htmlEscape(u),
          tit_esc, fin_esc, htmltools::htmlEscape(unit_display_name(u)),
          abr_esc, prazo_str, dias_lbl, val_esc, ad_str,
          del, x, y, col, .radar_marker_svg(open_elig_df$abrangencia_nivel[[row_i]], x, y, 6.5, col)
        ))
      }
    }
  }

  labels_html <- paste(vapply(seq_len(N), function(i) {
    u <- ECO_ORDER[[i]]
    a <- (i - 0.5) * SP
    rl <- R + 40
    x <- C + rl * sin(a * pi / 180)
    y <- C - rl * cos(a * pi / 180)
    cnt <- counts[[u]]
    sprintf(
      '<div class="rlab %s" data-radar-unit="%s" style="left:%.2f%%;top:%.2f%%" title="%s: %d oportunidade(s) aberta(s) aderente(s)">%s%s<b>%s</b></div>',
      if (cnt > 0L) "" else "z",
      htmltools::htmlEscape(u),
      x / 6, y / 6,
      htmltools::htmlEscape(unit_display_name(u)),
      cnt,
      unit_icon_html(u),
      htmltools::htmlEscape(UNIT_META[[u]]$short),
      format_br_number(cnt)
    )
  }, character(1)), collapse = "")

  svg <- sprintf(
    '<svg viewBox="0 0 600 600" role="img" aria-label="Radar de oportunidades abertas por campus e prazo"><defs><radialGradient id="rbg" cx="50%%" cy="50%%" r="50%%"><stop offset="0" stop-color="#0b3f8f"/><stop offset="1" stop-color="#062456"/></radialGradient></defs><circle cx="%d" cy="%d" r="%d" fill="url(#rbg)"/>%s%s%s%s%s</svg>%s',
    C, C, R, rings_svg, spokes_svg, ring_labels, sweep_svg, paste(blips, collapse = ""), labels_html
  )
  svg
}

build_chamadas_abertas_html <- function(open_elig_df, vf_band = "", vf_abr = "") {
  dias_all <- deadline_days_remaining(open_elig_df$data_limite)
  band_all <- deadline_band_vec(open_elig_df$data_limite, open_elig_df$derived_status)
  abr_code <- ifelse(open_elig_df$abrangencia_nivel == "Bahia", "BA", ifelse(open_elig_df$abrangencia_nivel == "Brasil", "BR", "INT"))

  keep <- !is.na(dias_all) & dias_all >= 0L & band_all %in% c("u", "m", "l") &
    (!nzchar(vf_band) | band_all == vf_band) &
    (!nzchar(vf_abr) | abr_code == vf_abr)

  bands <- list(
    list(k = "u", label = "Urgente · menos de 15 dias", color = "#ff9f43"),
    list(k = "m", label = "Próximo · 15 a 45 dias", color = "#2aa8f2"),
    list(k = "l", label = "Planejável · mais de 45 dias", color = "#3ecf8e")
  )
  if (nzchar(vf_band)) {
    bands <- Filter(function(b) b$k == vf_band, bands)
  }

  parts <- vapply(bands, function(b) {
    idx <- which(keep & band_all == b$k)
    if (length(idx) > 0L) idx <- idx[order(dias_all[idx])]
    is_open <- (b$k == "u") || nzchar(vf_band)
    rows_html <- if (length(idx) == 0L) {
      '<div class="em">Nenhuma chamada nesta faixa com os filtros atuais.</div>'
    } else {
      paste(vapply(idx, function(i) {
        d <- dias_all[[i]]
        id_reg <- htmltools::htmlEscape(open_elig_df$id_registro[[i]])
        tit_esc <- htmltools::htmlEscape(open_elig_df$titulo[[i]])
        fin_esc <- htmltools::htmlEscape(open_elig_df$entidade_std[[i]])
        prazo_str <- format_date_ddmmyyyy(open_elig_df$data_limite[[i]])
        val_str <- htmltools::htmlEscape(open_elig_df$valor_display[[i]])
        dd_cls <- if (d < 15L) "dd u" else "dd"
        dd_txt <- if (d == 0L) "hoje" else paste0(d, " d")
        sprintf(
          '<div class="pz" data-open-id="%s" data-pz="%s"><div><div class="tt">%s</div><div class="ms">%s · prazo %s · %s</div></div><div class="rt"><span class="%s">%s</span><button type="button" class="cons" data-open-id="%s">Consultar</button></div></div>',
          id_reg, id_reg, tit_esc, fin_esc, prazo_str, val_str, dd_cls, dd_txt, id_reg
        )
      }, character(1)), collapse = "")
    }
    sprintf(
      '<div class="pg2 %s"><button type="button" data-pg-toggle="%s"><span><i class="d" style="background:%s"></i>%s (%s)</span><i class="fa-solid fa-chevron-down cv"></i></button><div class="bd">%s</div></div>',
      if (is_open) "op" else "", b$k, b$color, b$label, format_br_number(length(idx)), rows_html
    )
  }, character(1))
  paste(parts, collapse = "")
}

build_detail_drawer_html <- function(row, units_vec, is_tracked = FALSE) {
  if (is.null(row) || nrow(row) == 0L) return("<p>Oportunidade não encontrada.</p>")
  st <- row$derived_status[[1]] %||% "desconhecido"
  st_lbl <- status_display_label(st)
  st_cls <- if (st %in% c("aberto", "encerrando")) "ab" else if (st == "encerrado") "en" else "n"

  sc <- if ("score_aderencia" %in% names(row)) suppressWarnings(as.numeric(row$score_aderencia[[1]])) else NA_real_
  niv <- v12_adherence_level(sc, if ("aderencia_nivel" %in% names(row)) row$aderencia_nivel[[1]] else NA_character_)
  tg_c <- switch(niv, "Muito alta" = "ma", "Alta" = "a", "Média" = "m", "Baixa" = "b", "n")
  bar_col <- switch(niv, "Muito alta" = "#0b2a5b", "Alta" = "#0b2a5b", "Média" = "#2f5fb3", "#9ca3af")
  ader_html <- if (!is.na(sc) && is.finite(sc)) {
    sprintf('<div class="abar"><b>%.0f%%</b><div class="t"><i style="width:%.0f%%;background:%s"></i></div><span class="tg %s">%s</span></div>',
            sc, pmin(100, pmax(0, sc)), bar_col, tg_c, toupper(niv))
  } else {
    sprintf('<span class="tg %s">%s</span>', tg_c, toupper(niv))
  }

  inel_badge <- if (!isTRUE(row$elegivel[[1]])) '<span class="tg" style="background:#fde8e8;color:#991b1b">Não elegível</span>' else ""

  campi_html <- if (length(units_vec) > 0L) {
    paste0('<div class="camp">', paste(vapply(units_vec, function(u) {
      sprintf('<span>%s%s</span>', unit_icon_html(u), htmltools::htmlEscape(unit_display_name(u)))
    }, character(1)), collapse = ""), '</div>')
  } else {
    '<div class="v na">Nenhum campus identificado pela busca de aderência</div>'
  }

  cond <- row$condicao_participacao[[1]] %||% NA_character_
  cond_html <- if (!is.na(cond) && nzchar(cond)) {
    sprintf('<div style="grid-column:1/3"><div class="k">Condição de participação</div><div class="v">%s</div></div>', htmltools::htmlEscape(cond))
  } else ""

  obj <- row$objeto_display[[1]] %||% ""
  obj_html <- if (nzchar(obj)) {
    sprintf('<div class="k" style="font-size:10px;font-weight:700;color:#6b7280;margin-top:10px">OBJETO DE FINANCIAMENTO</div><p style="margin:4px 0 14px;line-height:1.5;color:#1f2937">%s</p>', htmltools::htmlEscape(obj))
  } else {
    '<div class="k" style="font-size:10px;font-weight:700;color:#6b7280;margin-top:10px">OBJETO DE FINANCIAMENTO</div><p class="na" style="margin:4px 0 14px">Não informado</p>'
  }

  eff_url <- trimws(as.character(dplyr::coalesce(row$link_detalhe[[1]], row$link_origem[[1]], "")))
  open_btn <- if (nzchar(eff_url) && grepl("^https?://", eff_url, ignore.case = TRUE)) {
    sprintf('<a class="b p" href="%s" target="_blank" rel="noopener" style="text-decoration:none"><i class="fa-solid fa-arrow-up-right-from-square"></i>Abrir edital</a>', htmltools::htmlEscape(eff_url))
  } else {
    '<button type="button" class="b" disabled>Link não informado</button>'
  }

  id_reg <- htmltools::htmlEscape(row$id_registro[[1]])
  star_btn <- sprintf(
    '<button type="button" class="b %s" data-toggle-star="%s">%s</button>',
    if (isTRUE(is_tracked)) "on" else "",
    id_reg,
    if (isTRUE(is_tracked)) "★ Acompanhando" else "☆ Acompanhar"
  )

  prazo_txt <- if (is.na(parse_date_safe(row$data_limite[[1]]))) "Não informado" else format_date_ddmmyyyy(row$data_limite[[1]])
  tipo_txt <- if (nzchar(trimws(as.character(row$tipo_oportunidade[[1]] %||% "")))) row$tipo_oportunidade[[1]] else "Não informado"

  sprintf(
    '<h3>%s</h3>
     <div style="display:flex;gap:10px;flex-wrap:wrap;align-items:center;margin:8px 0 12px"><span class="tg %s">%s</span>%s%s</div>
     <div class="dg">
       <div><div class="k">Instituição financiadora</div><div class="v">%s</div></div>
       <div><div class="k">Tipo de oportunidade</div><div class="v">%s</div></div>
       <div><div class="k">Abrangência</div><div class="v">%s</div></div>
       <div><div class="k">Prazo de inscrição</div><div class="v">%s</div></div>
       <div><div class="k">Valor</div><div class="v %s">%s</div></div>
       <div><div class="k">Categoria de pesquisa</div><div class="v">%s</div></div>
       <div style="grid-column:1/3"><div class="k">Campi aderentes à chamada</div>%s</div>
       %s
     </div>
     %s
     <div style="display:flex;gap:8px;flex-wrap:wrap;margin-top:12px">%s%s</div>',
    htmltools::htmlEscape(row$titulo[[1]]),
    st_cls, htmltools::htmlEscape(st_lbl), ader_html, inel_badge,
    htmltools::htmlEscape(row$entidade_std[[1]]),
    htmltools::htmlEscape(tipo_txt),
    htmltools::htmlEscape(row$abrangencia_display[[1]]),
    htmltools::htmlEscape(prazo_txt),
    if (identical(row$valor_display[[1]], "Não informado")) "na" else "",
    htmltools::htmlEscape(row$valor_display[[1]]),
    htmltools::htmlEscape(row$categoria_pesquisa[[1]]),
    campi_html,
    cond_html,
    obj_html,
    star_btn, open_btn
  )
}
