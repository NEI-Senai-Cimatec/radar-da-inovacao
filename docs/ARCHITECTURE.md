# Arquitetura — Motor de Status e Pipeline de Enriquecimento (v2.0)

Diagramas e decisões estruturais introduzidos pelo change OpenSpec
`funding-hub-v2-hardening` (BUG-01..14 / MELHORIA-01..05).

## 1. Motor de Status Derivado (fonte única da verdade)

Estado antes: `classify_status()` calculava o status **uma vez na coleta** e o
campo congelado `status_oportunidade` era renderizado diretamente — prazos
futuros apareciam como ENCERRADO e prazos passados como ABERTO.

Estado depois:

```
                  +---------------------------+
  SQLite ------> |      read_app_data()      |      (Dados crus + status legado)
                  +-------------+-------------+
                                |
                                v
                       +------------------+
  Sys.Date() (tz) ---> |  derive_status()  |  <-- puro, rederivado a CADA render
  America/Sao_Paulo    |  (helpers_status) |        (data_limite, data_abertura,
                       +------------------+         texto_bruto, today)
                                |
            +-------------------+-------------------+
            v                   v                   v
  Tabela (badge)          Modal (Ficha Rápida)   KPI "Urgentes (14 dias)"
  Filtro "somente         +------> derive_status <------+--------------------+
  urgentes"               |      +------> recomendações gating (derivado != encerrado)
                          |  count_urgent_status (somente "encerrando")
```

**Invariantes:** (I-1) nenhuma superfície lê `status_oportunidade` para
render; (I-2) o campo armazenado é informativo de coleta; (I-3) regra temporal
única: `diff < 0 → encerrado`, `0 ≤ diff ≤ 14 → encerrando`,
`data_abertura > hoje → em_breve`, senão `aberto`; sem data → heurística de
texto; sem sinal → `desconhecido`.

## 2. Pipeline de Enriquecimento Resiliente

```
                          ┌────────────────────────────────┐
   Record coletado ──────>│ enrichment_status = "pendente" │
                          └───────────────┬────────────────┘
                                          v
                        ┌─────────────────────────────────┐
                        │ trim_for_ai (4k + janelas + 2k) │  BUG-09
                        └────────────────┬────────────────┘
                                         v
                        ┌─────────────────────────────────┐
                        │ tentativas (até 3) + backoff 2^n │  BUG-02
                        └───────────────┬─────────────────┘
                    sucesso ──┐       ┌─|─ falha/após tentativas
                              v       v
                 ┌─────────────────────┐   ┌──────────────────────────────┐
                 │ validate_ai_schema  │   │ enrichment_status = "falha"   │
                 │ (enums, 5 keywords, │   │ + enrichment_error            │
                 │  datas, R3 no‑status)│  │ + apply_heuristic_fallback() │
                 └──────────┬──────────┘   └──────────────┬───────────────┘
                            v                             v
                 ┌─────────────────────┐   ┌──────────────────────────────┐
                 │ campos preenchidos   │   │ WARN audit: campo por origem  │
                 │ + provenance ok      │   │ (helpers_utils/log_write)     │
                 └──────────┬──────────┘   └──────────────┬───────────────┘
                            └───────────────┬─────────────┘
                                            v
                     upsert_opportunities (38 colunas, provenance persistida)
```

**Proveniência (BUG-08/MH-03):** `enrichment_status`, `enrichment_model`,
`enrichment_at`, `enrichment_error` — migração idempotente em `helpers_db.R`
(`migrate_enrichment_columns`, `migration_flags`).

## 3. Datas e Qualidade

- **BUG-03:** `extract_dates_contextual` — janelas ±120 chars em torno de
  keywords de prazo + filtro `hoje±2 anos`; `extract_core_record`/finalização
  nunca mais usam `max()` global de todas as datas.
- **BUG-13:** `parse_date_safe` marca `attr(..., "confidence") = "low"` quando
  DD/MM vs MM/DD produzem datas distintas + WARN auditado.
- **MH-02:** `compute_data_quality_score` (100 − 30 sem prazo − 20 ano
  inconsistente − 25 pub após prazo − 15 prazo fora de janela) + badge
  `Qualidade: N%` na tabela/modal.

## 4. Adesão (score) — single source of truth

```
search_query ──> collect_interest_signature(conn, query) ──> interest_sig (reactiveVal)
                                                                 │
                                    +──────────┬─────────────────┤
                                    v          v                 v
                             base_results   modal (score + chips)  recomendações
                             (lista)        matched_keywords()
```

## 5. Coleta e Performance (MH-05, BUG-06, BUG-12)

```
fontes_financiamento ──> collect_sources_parallel (future/multisession,
                         SCRAPE_WORKERS=4, erros isolados por fonte)
                              │
                              v
                   source_dispatch ──> needs_headless(url) ──> Playwright/chromote
                              │                              (portais JS/CDN)
                              v
              EU (horizon_europe/erc/quantum): detalhe oficial do tópico (fallback)
                              │
               finalize_records (hash sem data_limite + date_confidence WARN)
                              │
               upsert_opportunities (hash UNIQUE estável BUG-12)
```

## 6. Campos alterados / migração

| Tabela | Alteração | Migração |
|---|---|---|
| `oportunidades` | +4 colunas (`enrichment_*`) → 38 colunas (34 base + 4) | `migrate_enrichment_columns` (idempotente) |
| `migration_flags` | nova tabela de marcas | `CREATE TABLE IF NOT EXISTS` |
| `hash_deduplicacao` | fórmula sem `data_limite` | `migrate_dedup_hashes` (marca `dedup_hash_v2` v1) |

## 7. Segurança

- Chave Gemini: `x-goog-api-key` header — sem `?key=` na URL (BUG-10).
- `redact_keys_in_text` aplicado em mensagens de log para nunca vazar material
  de API key.

## 8. Semântica e extração de prazos

- **Colunas de proveniência:** `prazo_status` (`definido`, `fluxo_continuo`,
  `previsao`, `recorrente`, `nao_informado`, `nao_aplicavel`,
  `nao_identificado`, `revisar`), `prazo_origem`, `prazo_evidencia` e
  `prazo_regra` (migração idempotente `migrate_deadline_columns`).
- **Extração determinística:** `extract_deadline_from_text()` e
  `extract_deadline_from_html()` reconhecem datas PT/EN, intervalos, rótulos
  de fechamento, prazos recorrentes e sinais de fluxo contínuo/previsão,
  ignorando “última atualização”/“last updated”. `extract_dates_from_text()`
  cobre meses em inglês e o formato EMBRAPII “DD de mês YYYY a DD de mês YYYY”.
- **Coleta:** EMBRAPII, Grants.gov, NSF (`.program-due-dates`), Humboldt (FAQ/
  acordeões e prazos recorrentes), EU F&T (detalhe oficial do tópico e filtro de
  chamadas antigas) e FINEP (detalhe oficial quando `prazoProposto` ausente)
  preenchem a semântica de prazo; páginas de programa/notícia/listagem são
  classificadas como `nao_aplicavel`.
- **Guarda de IA:** `validate_ai_schema(..., raw_text, data_publicacao)` e
  `apply_ai_fields_to_df()` nunca sobrescrevem prazo determinístico, rejeitam
  data sem evidência literal no texto bruto ou anterior à publicação e não
  preenchem ausências legítimas.
- **Qualidade/UI:** ausências legítimas não penalizam o score; `sem_data_limite`
  e `prazo_ia_sem_evidencia` exibem badge; status derivado considera
  `prazo_status` (fluxo contínuo → aberto, previsão → em breve).
- **Observabilidade/backfill:** coleta registra métrica `missing_deadline` e
  resumo por status com WARN por registro ausente; script
  `migrations/2026-12-15_prazos_semanticos.R` aplica colunas e backfill
  idempotente com backup da base SQLite.

## 9. Fallback documental de prazos (PDF → Markdown → IA)

Executado após scraping + enriquecimento IA quando a oportunidade permanece
sem prazo (`data_limite` ausente e `prazo_status` em `nao_identificado`/
`nao_informado`), sem rodar para ausências legítimas (`fluxo_continuo`,
`previsao`, `nao_aplicavel`, `recorrente`).

```
registro sem prazo
  -> descoberta de anexos (link_documento_pdf + HTML da página/detalhe)
  -> allowlist/SSRF + download (timeout, limite de bytes, assinatura %PDF, SHA-256)
  -> conversão PDF → Markdown por anexo (texto/OCR) em data/documents/<id>/
  -> análise individual do Markdown (regras + IA estruturada)
  -> validação de evidência literal, coerência com publicação e status
  -> consolidação (retificação > edital > cronograma; data mais tardia)
  -> persistência em oportunidade_documentos / oportunidade_documento_extracoes
     e atualização de data_limite/prazo_status/prazo_origem/prazo_evidencia/prazo_regra
```

- **Módulo:** `R/helpers_documents.R` (`extract_attachment_urls`,
  `is_safe_attachment_url`, `download_pdf_attachment`,
  `convert_pdf_to_markdown`, `split_markdown_for_ai`,
  `extract_markdown_deadline_candidates`, `validate_document_deadline_candidate`,
  `analyze_markdown_document`, `consolidate_deadline_candidates`,
  `recover_deadline_from_documents`, `recover_missing_deadlines_from_documents`).
- **Tabelas:** `oportunidade_documentos` e `oportunidade_documento_extracoes`
  criadas de forma idempotente em `create_tables()`.
- **Configuração:** `DOCUMENT_FALLBACK_ENABLED` (default `true`),
  `DOCUMENT_FALLBACK_USE_AI` (default `true`), `DOCUMENTS_DIR`,
  `DOCUMENTS_MAX_BYTES`, `DOCUMENTS_MAX_PAGES`, `DOCUMENT_MAX_DOCS`,
  `DOCUMENT_AI_MAX_CHARS`, `DOCUMENT_AI_MAX_CHUNKS`, `DOCUMENT_HTTP_TIMEOUT`,
  `DOCUMENT_OCR_LANG`.
- **Proveniência:** `prazo_origem` = `pdf_markdown_ia` ou `pdf_markdown_regra`;
  `prazo_evidencia` inclui `[doc:<id> pag:<n>] <trecho literal>`.
- **Segurança:** bloqueio de localhost/IPs privados/link-local e esquemas não
  HTTP(S), validação de assinatura `%PDF`, limites de tamanho/páginas/documentos;
  conteúdo Markdown tratado como dado não confiável contra prompt injection.
- **Backfill operacional:** `migrations/2026-12-16_prazos_por_anexos.R`
  (`--dry-run`, `--limit=N`, `--no-ai`), com backup automático no SQLite.
