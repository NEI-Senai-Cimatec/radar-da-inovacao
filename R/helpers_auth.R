# ─── Módulo de Autenticação e Controle de Acesso (Supabase Auth) ───────────────
# Suporta autenticação via Supabase GoTrue REST API com controle de permissões (RBAC)
# Desenvolvedores / Diretoria: Acesso total (inclui 'Atualizar base', 'Buscas salvas', 'Logs')
# Usuários normais: Visualização e busca de editais ('Resultados', 'Por financiador')

if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
}

# Obtém as configurações do Supabase a partir das variáveis de ambiente
supabase_get_config <- function() {
  url <- Sys.getenv("SUPABASE_URL", "")
  key <- Sys.getenv("SUPABASE_ANON_KEY", Sys.getenv("SUPABASE_KEY", ""))
  dev_emails_str <- Sys.getenv("SUPABASE_DEV_EMAILS", Sys.getenv("ADMIN_EMAILS", ""))
  
  dev_emails <- unlist(strsplit(dev_emails_str, "[,; ]+"))
  dev_emails <- tolower(trimws(dev_emails))
  dev_emails <- dev_emails[nzchar(dev_emails)]
  
  raw_url <- trimws(url)
  clean_url <- sub("/rest/v1/?$", "", raw_url, ignore.case = TRUE)
  clean_url <- sub("/+$", "", clean_url)
  
  list(
    url = clean_url,
    anon_key = trimws(key),
    dev_emails = dev_emails,
    is_configured = nzchar(clean_url) && nzchar(key)
  )
}

# Verifica se o Supabase está configurado no ambiente
supabase_is_configured <- function() {
  cfg <- supabase_get_config()
  isTRUE(cfg$is_configured)
}

# Autentica o usuário com email e senha na API REST do Supabase
supabase_authenticate <- function(email, password, conn = NULL) {
  email <- trimws(as.character(email %||% ""))
  password <- as.character(password %||% "")
  
  if (!nzchar(email) || !nzchar(password)) {
    return(list(
      success = FALSE,
      message = "Por favor, informe tanto o e-mail quanto a senha."
    ))
  }
  
  cfg <- supabase_get_config()
  
  if (!isTRUE(cfg$is_configured)) {
    return(list(
      success = FALSE,
      message = paste0(
        "Configuração do Supabase ausente. Defina SUPABASE_URL e SUPABASE_ANON_KEY no arquivo .Renviron ",
        "para habilitar a autenticação na plataforma."
      )
    ))
  }
  
  endpoint <- paste0(cfg$url, "/auth/v1/token?grant_type=password")
  
  resp <- tryCatch({
    httr2::request(endpoint) |>
      httr2::req_headers(
        "apikey" = cfg$anon_key,
        "Content-Type" = "application/json"
      ) |>
      httr2::req_body_json(list(email = email, password = password)) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_timeout(15) |>
      httr2::req_perform()
  }, error = function(e) {
    return(list(
      success = FALSE,
      message = sprintf("Não foi possível conectar ao servidor de autenticação Supabase: %s", e$message)
    ))
  })
  
  if (is.list(resp) && !inherits(resp, "httr2_response")) {
    return(resp)
  }
  
  status <- httr2::resp_status(resp)
  body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
  body_json <- tryCatch(jsonlite::fromJSON(body_text, simplifyVector = FALSE), error = function(e) NULL)
  
  if (status == 200 && !is.null(body_json$access_token)) {
    user <- body_json$user %||% list(email = email)
    access_tok <- body_json$access_token
    
    # Opção 3: Obtém a permissão do usuário diretamente na tabela 'public.perfis' do Supabase
    user$cargo <- supabase_resolve_role(user, access_token = access_tok, conn = conn)
    is_dev <- role_has_full_access(user$cargo)
    is_developer <- role_is_developer(user$cargo)
    
    return(list(
      success = TRUE,
      access_token = access_tok,
      refresh_token = body_json$refresh_token,
      user = user,
      is_dev = is_dev,
      is_developer = is_developer,
      cargo = user$cargo,
      message = "Autenticação realizada com sucesso."
    ))
  }
  
  # Tratamento amigável de erros retornados pelo Supabase
  raw_msg <- body_json$msg %||% body_json$error_description %||% body_json$message %||% ""
  
  err_msg <- if (grepl("invalid login credentials|invalid_grant|invalid password", tolower(raw_msg))) {
    "E-mail ou senha incorretos. Por favor, verifique suas credenciais."
  } else if (grepl("email not confirmed", tolower(raw_msg))) {
    "E-mail cadastrado, porém ainda não confirmado no Supabase. Verifique sua caixa de entrada."
  } else if (grepl("too many requests|rate limit", tolower(raw_msg))) {
    "Muitas tentativas consecutivas de login. Aguarde alguns instantes e tente novamente."
  } else if (nzchar(raw_msg)) {
    raw_msg
  } else {
    sprintf("Falha na autenticação (Código HTTP %s).", status)
  }
  
  list(
    success = FALSE,
    message = err_msg,
    status_code = status
  )
}

# Cadastra um novo usuário no Supabase Auth
supabase_sign_up <- function(email, password) {
  email <- tolower(trimws(as.character(email %||% "")))
  password <- as.character(password %||% "")
  
  if (!nzchar(email) || !nzchar(password)) {
    return(list(
      success = FALSE,
      message = "Por favor, preencha o e-mail institucional e defina uma senha."
    ))
  }
  
  if (nchar(password) < 6) {
    return(list(
      success = FALSE,
      message = "A senha deve ter no mínimo 6 caracteres."
    ))
  }
  
  cfg <- supabase_get_config()
  if (!isTRUE(cfg$is_configured)) {
    return(list(
      success = FALSE,
      message = "Configuração do Supabase ausente. Defina SUPABASE_URL e SUPABASE_ANON_KEY no arquivo .Renviron."
    ))
  }
  
  endpoint <- paste0(cfg$url, "/auth/v1/signup")
  
  resp <- tryCatch({
    httr2::request(endpoint) |>
      httr2::req_headers(
        "apikey" = cfg$anon_key,
        "Content-Type" = "application/json"
      ) |>
      httr2::req_body_json(list(email = email, password = password)) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_timeout(15) |>
      httr2::req_perform()
  }, error = function(e) {
    return(list(
      success = FALSE,
      message = sprintf("Não foi possível conectar ao servidor Supabase: %s", e$message)
    ))
  })
  
  if (is.list(resp) && !inherits(resp, "httr2_response")) {
    return(resp)
  }
  
  status <- httr2::resp_status(resp)
  body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
  body_json <- tryCatch(jsonlite::fromJSON(body_text, simplifyVector = FALSE), error = function(e) NULL)
  
  if (status %in% c(200, 201)) {
    user <- body_json$user %||% body_json
    has_token <- !is.null(body_json$access_token) && nzchar(as.character(body_json$access_token))
    access_tok <- if (has_token) body_json$access_token else NULL
    refresh_tok <- if (has_token) body_json$refresh_token else NULL
    
    msg <- if (has_token) {
      "Conta criada com sucesso! Acesso concedido como Leitor."
    } else {
      "Conta criada com sucesso! Caso a confirmação de e-mail esteja ativada no seu Supabase, verifique sua caixa de entrada antes de entrar."
    }
    
    return(list(
      success = TRUE,
      user = user,
      access_token = access_tok,
      refresh_token = refresh_tok,
      auto_login = has_token,
      message = msg
    ))
  }
  
  raw_msg <- body_json$msg %||% body_json$error_description %||% body_json$message %||% ""
  
  err_msg <- if (grepl("already registered|user already exists|email already in use", tolower(raw_msg))) {
    "Este e-mail já está cadastrado no sistema. Por favor, acesse a aba 'Entrar' para fazer login."
  } else if (grepl("at least 6 characters|weak_password", tolower(raw_msg))) {
    "A senha deve conter no mínimo 6 caracteres."
  } else if (grepl("valid email|invalid email", tolower(raw_msg))) {
    "Por favor, informe um endereço de e-mail institucional válido."
  } else if (grepl("signups not allowed", tolower(raw_msg))) {
    "Novos cadastros públicos estão desabilitados na configuração do projeto Supabase."
  } else if (nzchar(raw_msg)) {
    raw_msg
  } else {
    sprintf("Não foi possível concluir o cadastro (Código HTTP %s).", status)
  }
  
  list(
    success = FALSE,
    message = err_msg,
    status_code = status
  )
}

# Encerra a sessão no Supabase (logout)
supabase_sign_out <- function(access_token) {
  if (is.null(access_token) || !nzchar(access_token)) return(invisible(FALSE))
  cfg <- supabase_get_config()
  if (!isTRUE(cfg$is_configured)) return(invisible(FALSE))
  
  endpoint <- paste0(cfg$url, "/auth/v1/logout")
  tryCatch({
    httr2::request(endpoint) |>
      httr2::req_headers(
        "apikey" = cfg$anon_key,
        "Authorization" = paste("Bearer", access_token)
      ) |>
      httr2::req_method("POST") |>
      httr2::req_timeout(8) |>
      httr2::req_perform()
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

# Solicita envio de e-mail de recuperação de senha no Supabase Auth
supabase_request_password_reset <- function(email, redirect_to = NULL) {
  email <- tolower(trimws(as.character(email %||% "")))
  
  if (!nzchar(email)) {
    return(list(
      success = FALSE,
      message = "Por favor, informe seu e-mail institucional para recuperar a senha."
    ))
  }
  
  cfg <- supabase_get_config()
  if (!isTRUE(cfg$is_configured)) {
    return(list(
      success = FALSE,
      message = "Configuração do Supabase ausente. Defina SUPABASE_URL e SUPABASE_ANON_KEY no arquivo .Renviron."
    ))
  }
  
  endpoint <- paste0(cfg$url, "/auth/v1/recover")
  if (!is.null(redirect_to) && nzchar(redirect_to)) {
    endpoint <- paste0(endpoint, "?redirect_to=", utils::URLencode(redirect_to, reserved = TRUE))
  }
  
  body_data <- list(email = email)
  if (!is.null(redirect_to) && nzchar(redirect_to)) {
    body_data$redirect_to <- redirect_to
    body_data$redirectTo <- redirect_to
  }
  
  resp <- tryCatch({
    httr2::request(endpoint) |>
      httr2::req_headers(
        "apikey" = cfg$anon_key,
        "Authorization" = paste("Bearer", cfg$anon_key),
        "Content-Type" = "application/json"
      ) |>
      httr2::req_body_json(body_data) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_timeout(15) |>
      httr2::req_perform()
  }, error = function(e) {
    return(list(
      success = FALSE,
      message = sprintf("Não foi possível conectar ao servidor Supabase: %s", e$message)
    ))
  })
  
  if (is.list(resp) && !inherits(resp, "httr2_response")) {
    return(resp)
  }
  
  status <- httr2::resp_status(resp)
  body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
  body_json <- tryCatch(jsonlite::fromJSON(body_text, simplifyVector = FALSE), error = function(e) NULL)
  
  if (status %in% c(200, 201, 204)) {
    return(list(
      success = TRUE,
      message = "Link de recuperação enviado com sucesso! Verifique sua caixa de entrada (e pasta de spam) para redefinir sua senha."
    ))
  }
  
  raw_msg <- body_json$msg %||% body_json$error_description %||% body_json$message %||% ""
  
  err_msg <- if (grepl("too many requests|rate limit", tolower(raw_msg))) {
    "Muitas tentativas consecutivas de recuperação. Aguarde alguns instantes e tente novamente."
  } else if (grepl("user not found", tolower(raw_msg))) {
    "E-mail não encontrado no sistema. Por favor, verifique o endereço digitado."
  } else if (nzchar(raw_msg)) {
    raw_msg
  } else {
    sprintf("Não foi possível solicitar a recuperação de senha (Código HTTP %s).", status)
  }
  
  list(
    success = FALSE,
    message = err_msg,
    status_code = status
  )
}

# Atualiza a senha do usuário utilizando o access_token de recuperação
supabase_update_password <- function(access_token, new_password) {
  access_token <- as.character(access_token %||% "")
  new_password <- as.character(new_password %||% "")
  
  if (!nzchar(access_token)) {
    return(list(
      success = FALSE,
      message = "Token de recuperação ausente ou expirado. Por favor, solicite um novo link de recuperação."
    ))
  }
  
  if (!nzchar(new_password) || nchar(new_password) < 6) {
    return(list(
      success = FALSE,
      message = "A nova senha deve conter no mínimo 6 caracteres."
    ))
  }
  
  cfg <- supabase_get_config()
  if (!isTRUE(cfg$is_configured)) {
    return(list(
      success = FALSE,
      message = "Configuração do Supabase ausente. Defina SUPABASE_URL e SUPABASE_ANON_KEY no arquivo .Renviron."
    ))
  }
  
  # Se o token não for um JWT clássico (não contiver 2 pontos), tenta trocar via /auth/v1/verify
  is_jwt <- grepl("^[A-Za-z0-9_-]+\\.[A-Za-z0-9_-]+\\.[A-Za-z0-9_-]+$", access_token)
  if (!is_jwt) {
    verify_endpoint <- paste0(cfg$url, "/auth/v1/verify")
    verify_body <- list(type = "recovery")
    if (nchar(access_token) == 64 || !grepl("-", access_token)) {
      verify_body$token_hash <- access_token
    } else {
      verify_body$token <- access_token
    }
    
    verify_resp <- tryCatch({
      httr2::request(verify_endpoint) |>
        httr2::req_headers(
          "apikey" = cfg$anon_key,
          "Content-Type" = "application/json"
        ) |>
        httr2::req_body_json(verify_body) |>
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_timeout(10) |>
        httr2::req_perform()
    }, error = function(e) NULL)
    
    if (!is.null(verify_resp) && httr2::resp_status(verify_resp) %in% c(200, 201)) {
      v_text <- tryCatch(httr2::resp_body_string(verify_resp), error = function(e) "")
      v_json <- tryCatch(jsonlite::fromJSON(v_text, simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(v_json$access_token) && nzchar(as.character(v_json$access_token))) {
        access_token <- as.character(v_json$access_token)
      }
    }
  }
  
  endpoint <- paste0(cfg$url, "/auth/v1/user")
  
  resp <- tryCatch({
    httr2::request(endpoint) |>
      httr2::req_headers(
        "apikey" = cfg$anon_key,
        "Authorization" = paste("Bearer", access_token),
        "Content-Type" = "application/json"
      ) |>
      httr2::req_method("PUT") |>
      httr2::req_body_json(list(password = new_password)) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_timeout(15) |>
      httr2::req_perform()
  }, error = function(e) {
    return(list(
      success = FALSE,
      message = sprintf("Não foi possível conectar ao servidor Supabase: %s", e$message)
    ))
  })
  
  if (is.list(resp) && !inherits(resp, "httr2_response")) {
    return(resp)
  }
  
  status <- httr2::resp_status(resp)
  body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
  body_json <- tryCatch(jsonlite::fromJSON(body_text, simplifyVector = FALSE), error = function(e) NULL)
  
  if (status %in% c(200, 204)) {
    return(list(
      success = TRUE,
      user = body_json,
      message = "Senha redefinida com sucesso! Você já pode entrar com sua nova senha."
    ))
  }
  
  raw_msg <- body_json$msg %||% body_json$error_description %||% body_json$message %||% ""
  
  err_msg <- if (grepl("weak_password|at least 6 characters", tolower(raw_msg))) {
    "A nova senha deve conter no mínimo 6 caracteres."
  } else if (grepl("same_password|different from the old|should be different|different from", tolower(raw_msg))) {
    "A nova senha deve ser diferente da senha anterior."
  } else if (grepl("expired|invalid_token|jwt", tolower(raw_msg))) {
    "O link de recuperação expirou ou é inválido. Por favor, solicite uma nova recuperação."
  } else if (nzchar(raw_msg)) {
    raw_msg
  } else {
    sprintf("Não foi possível redefinir a senha (Código HTTP %s).", status)
  }
  
  list(
    success = FALSE,
    message = err_msg,
    status_code = status
  )
}

# ─── Sessão Persistente (Validação e Renovação de Token) ───────────────────────

# Obtém os dados do usuário a partir de um access_token JWT válido
supabase_get_user <- function(access_token) {
  if (is.null(access_token) || !nzchar(as.character(access_token))) {
    return(list(success = FALSE, message = "Token de acesso não fornecido."))
  }
  cfg <- supabase_get_config()
  if (!isTRUE(cfg$is_configured)) {
    return(list(success = FALSE, message = "Configuração do Supabase ausente."))
  }
  
  endpoint <- paste0(cfg$url, "/auth/v1/user")
  resp <- tryCatch({
    httr2::request(endpoint) |>
      httr2::req_headers(
        "apikey" = cfg$anon_key,
        "Authorization" = paste("Bearer", access_token)
      ) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_timeout(15) |>
      httr2::req_perform()
  }, error = function(e) NULL)
  
  if (is.null(resp)) return(list(success = FALSE, message = "Falha de rede ao validar sessão."))
  
  status <- httr2::resp_status(resp)
  if (status == 200) {
    body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
    body_json <- tryCatch(jsonlite::fromJSON(body_text, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(body_json) && !is.null(body_json$email)) {
      return(list(success = TRUE, user = body_json))
    }
  }
  
  list(success = FALSE, status_code = status)
}

# Renova o par de tokens (access e refresh) usando um refresh_token válido
supabase_refresh_session <- function(refresh_token) {
  if (is.null(refresh_token) || !nzchar(as.character(refresh_token))) {
    return(list(success = FALSE, message = "Refresh token ausente."))
  }
  cfg <- supabase_get_config()
  if (!isTRUE(cfg$is_configured)) {
    return(list(success = FALSE, message = "Configuração do Supabase ausente."))
  }
  
  endpoint <- paste0(cfg$url, "/auth/v1/token?grant_type=refresh_token")
  resp <- tryCatch({
    httr2::request(endpoint) |>
      httr2::req_headers(
        "apikey" = cfg$anon_key,
        "Content-Type" = "application/json"
      ) |>
      httr2::req_body_json(list(refresh_token = as.character(refresh_token))) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_timeout(15) |>
      httr2::req_perform()
  }, error = function(e) NULL)
  
  if (is.null(resp)) return(list(success = FALSE, message = "Falha de rede ao renovar sessão."))
  
  status <- httr2::resp_status(resp)
  if (status == 200) {
    body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
    body_json <- tryCatch(jsonlite::fromJSON(body_text, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(body_json$access_token)) {
      return(list(
        success = TRUE,
        access_token = body_json$access_token,
        refresh_token = body_json$refresh_token %||% refresh_token,
        user = body_json$user
      ))
    }
  }
  
  list(success = FALSE, status_code = status)
}

# Restaura uma sessão a partir de dados salvos no localStorage (access_token / refresh_token)
supabase_restore_session <- function(session_data, conn = NULL) {
  if (!is.list(session_data)) return(list(success = FALSE, is_invalid = TRUE))
  access_tok <- as.character(session_data$access_token %||% "")
  refresh_tok <- as.character(session_data$refresh_token %||% "")
  # SEGURANÇA: os dados de usuário salvos no navegador (session_data$user) NUNCA são
  # usados para autenticar nem para definir cargo — podem ser editados por qualquer um.
  # A identidade vem exclusivamente do Supabase a partir de um token válido.
  
  # 1. Tenta validar o access_token atual na API GoTrue do Supabase
  user_res <- if (nzchar(access_tok)) {
    supabase_get_user(access_tok)
  } else {
    list(success = FALSE, status_code = 401)
  }
  
  if (isTRUE(user_res$success)) {
    user <- user_res$user
    user$cargo <- supabase_resolve_role(user, access_token = access_tok, conn = conn)
    is_dev <- role_has_full_access(user$cargo)
    is_developer <- role_is_developer(user$cargo)
    return(list(
      success = TRUE,
      user = user,
      access_token = access_tok,
      refresh_token = refresh_tok,
      is_dev = is_dev,
      is_developer = is_developer,
      updated = FALSE
    ))
  }
  
  # 2. Se o access_token expirou, renova silenciosamente usando o refresh_token
  ref_res <- if (nzchar(refresh_tok)) {
    supabase_refresh_session(refresh_tok)
  } else {
    list(success = FALSE, status_code = NULL)
  }
  
  if (isTRUE(ref_res$success)) {
    user <- ref_res$user
    if (is.null(user) || is.null(user$email)) {
      fresh <- supabase_get_user(ref_res$access_token)
      user <- if (isTRUE(fresh$success)) fresh$user else NULL
    }
    if (!is.null(user)) {
      user$cargo <- NULL
      user$cargo <- supabase_resolve_role(user, access_token = ref_res$access_token, conn = conn)
      is_dev <- role_has_full_access(user$cargo)
      is_developer <- role_is_developer(user$cargo)
      return(list(
        success = TRUE,
        user = user,
        access_token = ref_res$access_token,
        refresh_token = ref_res$refresh_token,
        is_dev = is_dev,
        is_developer = is_developer,
        updated = TRUE
      ))
    }
  }
  
  # 3. Sem token válido: NÃO autentica. Se o Supabase recusou explicitamente os tokens
  # (HTTP 4xx), a sessão salva é inválida e deve ser apagada. Se foi falha de rede,
  # preserva a sessão salva para nova tentativa no próximo carregamento.
  rejected <- function(res) !is.null(res$status_code) && res$status_code >= 400 && res$status_code < 500
  access_rejected <- !nzchar(access_tok) || rejected(user_res)
  refresh_rejected <- !nzchar(refresh_tok) || rejected(ref_res)
  
  list(success = FALSE, is_invalid = isTRUE(access_rejected && refresh_rejected))
}

# ─── Opção 3: Consulta de Permissões na Tabela 'public.perfis' do Supabase ───────

# Consulta a role/cargo do usuário diretamente na tabela 'public.perfis' do Supabase via REST API
supabase_get_user_role_from_db <- function(user, access_token = NULL) {
  if (is.null(user)) return(NULL)
  
  user_id <- as.character(user$id %||% "")
  user_email <- tolower(trimws(as.character(user$email %||% "")))
  
  if (!nzchar(user_id) && !nzchar(user_email)) return(NULL)
  
  cfg <- supabase_get_config()
  if (!isTRUE(cfg$is_configured)) return(NULL)
  
  endpoint <- paste0(cfg$url, "/rest/v1/perfis")
  
  headers <- list(
    "apikey" = cfg$anon_key,
    "Accept" = "application/json"
  )
  if (!is.null(access_token) && nzchar(access_token)) {
    headers[["Authorization"]] <- paste("Bearer", access_token)
  }
  
  query_params <- if (nzchar(user_id)) {
    list(id = paste0("eq.", user_id), select = "cargo")
  } else {
    list(email = paste0("eq.", user_email), select = "cargo")
  }
  
  resp <- tryCatch({
    req <- httr2::request(endpoint) |>
      httr2::req_headers(!!!headers) |>
      httr2::req_url_query(!!!query_params) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_timeout(10)
    
    httr2::req_perform(req)
  }, error = function(e) NULL)
  
  if (is.null(resp)) return(NULL)
  
  status <- httr2::resp_status(resp)
  if (status >= 200 && status < 300) {
    body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
    body_json <- tryCatch(jsonlite::fromJSON(body_text, simplifyVector = TRUE), error = function(e) NULL)
    
    if (is.data.frame(body_json) && nrow(body_json) > 0 && "cargo" %in% names(body_json)) {
      cargo_val <- tolower(trimws(as.character(body_json$cargo[[1]] %||% "")))
      if (nzchar(cargo_val)) return(cargo_val)
    } else if (is.list(body_json) && length(body_json) > 0) {
      first_item <- body_json[[1]]
      if (is.list(first_item) && !is.null(first_item$cargo)) {
        cargo_val <- tolower(trimws(as.character(first_item$cargo %||% "")))
        if (nzchar(cargo_val)) return(cargo_val)
      }
    }
  }
  
  NULL
}

# Extrai mensagem amigável de erro de respostas REST/RPC do Supabase
supabase_extract_error_message <- function(body_text, fallback = "Erro inesperado na comunicação com o Supabase.") {
  body_json <- tryCatch(jsonlite::fromJSON(body_text %||% "", simplifyVector = FALSE), error = function(e) NULL)
  if (is.list(body_json)) {
    msg <- body_json$message %||% body_json$msg %||% body_json$error_description %||% body_json$details %||% body_json$hint %||% ""
    msg <- trimws(as.character(msg %||% ""))
    if (nzchar(msg)) return(msg)
  }
  txt <- trimws(as.character(body_text %||% ""))
  if (nzchar(txt) && nchar(txt) <= 300) return(txt)
  fallback
}

# Normaliza colunas retornadas pelas consultas de perfis no Supabase
normalize_supabase_profiles_df <- function(df) {
  if (!is.data.frame(df) || nrow(df) == 0) {
    return(tibble::tibble(
      id = character(),
      email = character(),
      cargo = character(),
      criado_em = character(),
      atualizado_em = character(),
      ultimo_acesso_em = character()
    ))
  }
  out <- tibble::as_tibble(df)
  for (col in c("id", "email", "cargo", "criado_em", "atualizado_em", "ultimo_acesso_em")) {
    if (!col %in% names(out)) {
      out[[col]] <- NA_character_
    } else {
      out[[col]] <- as.character(out[[col]])
    }
  }
  out[, c("id", "email", "cargo", "criado_em", "atualizado_em", "ultimo_acesso_em")]
}

# Consulta todos os perfis cadastrados no Supabase (para visualização no painel de gestão)
supabase_get_all_profiles <- function(access_token = NULL) {
  cfg <- supabase_get_config()
  if (!isTRUE(cfg$is_configured)) return(tibble::tibble())
  
  endpoint <- paste0(cfg$url, "/rest/v1/perfis")
  headers <- list(
    "apikey" = cfg$anon_key,
    "Accept" = "application/json"
  )
  if (!is.null(access_token) && nzchar(access_token)) {
    headers[["Authorization"]] <- paste("Bearer", access_token)
  }
  
  resp <- tryCatch({
    httr2::request(endpoint) |>
      httr2::req_headers(!!!headers) |>
      httr2::req_url_query(select = "id,email,cargo,criado_em", order = "email.asc") |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_timeout(8) |>
      httr2::req_perform()
  }, error = function(e) NULL)
  
  if (is.null(resp)) return(tibble::tibble())
  
  status <- httr2::resp_status(resp)
  if (status >= 200 && status < 300) {
    body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
    body_df <- tryCatch(jsonlite::fromJSON(body_text, simplifyDataFrame = TRUE), error = function(e) NULL)
    if (is.data.frame(body_df)) {
      return(tibble::as_tibble(body_df))
    }
  }
  
  tibble::tibble()
}

# Lista usuários via RPC dev_listar_usuarios (exclusiva de Desenvolvedores) com fallback para public.perfis
supabase_dev_list_users <- function(access_token = NULL) {
  cfg <- supabase_get_config()
  if (!isTRUE(cfg$is_configured)) {
    return(list(
      success = FALSE,
      users = normalize_supabase_profiles_df(NULL),
      rpc_available = FALSE,
      source = "unconfigured",
      message = "Supabase não configurado no arquivo .Renviron."
    ))
  }
  tok <- trimws(as.character(access_token %||% ""))
  if (!nzchar(tok)) {
    return(list(
      success = FALSE,
      users = normalize_supabase_profiles_df(NULL),
      rpc_available = FALSE,
      source = "unauthenticated",
      message = "Sessão Supabase ausente. Faça login novamente."
    ))
  }

  rpc_endpoint <- paste0(cfg$url, "/rest/v1/rpc/dev_listar_usuarios")
  resp <- tryCatch({
    httr2::request(rpc_endpoint) |>
      httr2::req_headers(
        "apikey" = cfg$anon_key,
        "Authorization" = paste("Bearer", tok),
        "Content-Type" = "application/json",
        "Accept" = "application/json"
      ) |>
      httr2::req_body_raw("{}", type = "application/json") |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_timeout(10) |>
      httr2::req_perform()
  }, error = function(e) e)

  if (inherits(resp, "error")) {
    return(list(
      success = FALSE,
      users = normalize_supabase_profiles_df(NULL),
      rpc_available = FALSE,
      source = "network_error",
      message = sprintf("Falha ao consultar usuários no Supabase: %s", conditionMessage(resp))
    ))
  }

  status <- httr2::resp_status(resp)
  body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")

  if (status >= 200 && status < 300) {
    body_df <- tryCatch(jsonlite::fromJSON(body_text, simplifyDataFrame = TRUE), error = function(e) NULL)
    return(list(
      success = TRUE,
      users = normalize_supabase_profiles_df(body_df),
      rpc_available = TRUE,
      source = "rpc",
      message = NULL
    ))
  }

  err_msg <- supabase_extract_error_message(body_text, sprintf("Erro HTTP %s ao listar usuários.", status))
  is_missing_rpc <- !(status %in% c(401L, 403L)) && (status == 404 || grepl("dev_listar_usuarios|pgrst202|could not find the function", tolower(paste(body_text, err_msg))))

  if (is_missing_rpc) {
    fallback_df <- supabase_get_all_profiles(access_token = tok)
    return(list(
      success = TRUE,
      users = normalize_supabase_profiles_df(fallback_df),
      rpc_available = FALSE,
      source = "table",
      message = "As funções SQL do Painel do Desenvolvedor ainda não foram aplicadas no Supabase (execute sql/setup_supabase_perfis.sql)."
    ))
  }

  list(
    success = FALSE,
    users = normalize_supabase_profiles_df(NULL),
    rpc_available = FALSE,
    source = "error",
    status_code = as.integer(status),
    message = err_msg
  )
}

# Atualiza o cargo de um usuário no Supabase via RPC dev_atualizar_cargo_usuario (exclusivo de Desenvolvedores)
supabase_dev_update_user_role <- function(access_token, target_user_id, new_cargo) {
  tok <- trimws(as.character(access_token %||% ""))
  target_id <- trimws(as.character(target_user_id %||% ""))
  norm_cargo <- canonical_role(new_cargo)

  if (!norm_cargo %in% c("leitor", "diretoria", "superintendencia", "desenvolvedor")) {
    return(list(
      success = FALSE,
      message = sprintf("Nível de acesso inválido: '%s'.", as.character(new_cargo %||% ""))
    ))
  }
  if (!nzchar(target_id)) {
    return(list(success = FALSE, message = "Identificador do usuário alvo não informado."))
  }
  if (!nzchar(tok)) {
    return(list(success = FALSE, message = "Sessão Supabase ausente. Faça login novamente."))
  }

  cfg <- supabase_get_config()
  if (!isTRUE(cfg$is_configured)) {
    return(list(success = FALSE, message = "Configuração do Supabase ausente no arquivo .Renviron."))
  }

  rpc_endpoint <- paste0(cfg$url, "/rest/v1/rpc/dev_atualizar_cargo_usuario")
  resp <- tryCatch({
    httr2::request(rpc_endpoint) |>
      httr2::req_headers(
        "apikey" = cfg$anon_key,
        "Authorization" = paste("Bearer", tok),
        "Content-Type" = "application/json",
        "Accept" = "application/json"
      ) |>
      httr2::req_body_json(list(
        p_target_user_id = target_id,
        p_novo_cargo = norm_cargo
      ), auto_unbox = TRUE) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_timeout(10) |>
      httr2::req_perform()
  }, error = function(e) e)

  if (inherits(resp, "error")) {
    return(list(
      success = FALSE,
      message = sprintf("Erro de conexão ao atualizar nível no Supabase: %s", conditionMessage(resp))
    ))
  }

  status <- httr2::resp_status(resp)
  body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")

  if (status >= 200 && status < 300) {
    return(list(
      success = TRUE,
      cargo = norm_cargo,
      message = "Nível de acesso atualizado no Supabase com sucesso."
    ))
  }

  err_msg <- supabase_extract_error_message(body_text, sprintf("Falha ao atualizar cargo (HTTP %s).", status))
  is_missing_rpc <- !(status %in% c(401L, 403L)) && (status == 404 || grepl("dev_atualizar_cargo_usuario|pgrst202|could not find the function", tolower(paste(body_text, err_msg))))

  if (is_missing_rpc) {
    patch_endpoint <- paste0(cfg$url, "/rest/v1/perfis?id=eq.", utils::URLencode(target_id, reserved = TRUE))
    patch_resp <- tryCatch({
      httr2::request(patch_endpoint) |>
        httr2::req_headers(
          "apikey" = cfg$anon_key,
          "Authorization" = paste("Bearer", tok),
          "Content-Type" = "application/json",
          "Accept" = "application/json",
          "Prefer" = "return=representation"
        ) |>
        httr2::req_method("PATCH") |>
        httr2::req_body_json(list(cargo = norm_cargo), auto_unbox = TRUE) |>
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_timeout(10) |>
        httr2::req_perform()
    }, error = function(e) NULL)

    if (!is.null(patch_resp) && httr2::resp_status(patch_resp) %in% c(200, 201)) {
      p_body <- tryCatch(httr2::resp_body_string(patch_resp), error = function(e) "[]")
      p_json <- tryCatch(jsonlite::fromJSON(p_body, simplifyDataFrame = TRUE), error = function(e) NULL)
      if (is.data.frame(p_json) && nrow(p_json) > 0) {
        return(list(
          success = TRUE,
          cargo = norm_cargo,
          message = "Nível de acesso atualizado no Supabase com sucesso."
        ))
      }
    }

    return(list(
      success = FALSE,
      missing_sql = TRUE,
      message = "Não foi possível salvar no Supabase porque as regras SQL de edição ainda não foram aplicadas. Execute sql/setup_supabase_perfis.sql no SQL Editor do Supabase."
    ))
  }

  list(success = FALSE, status_code = as.integer(status), message = err_msg)
}

# Consulta a trilha de auditoria de alterações de cargo no Supabase (exclusivo de Desenvolvedores)
supabase_dev_list_audit_logs <- function(access_token = NULL, limit = 50) {
  tok <- trimws(as.character(access_token %||% ""))
  if (!nzchar(tok)) return(tibble::tibble())
  cfg <- supabase_get_config()
  if (!isTRUE(cfg$is_configured)) return(tibble::tibble())

  endpoint <- paste0(cfg$url, "/rest/v1/perfis_audit_logs")
  resp <- tryCatch({
    httr2::request(endpoint) |>
      httr2::req_headers(
        "apikey" = cfg$anon_key,
        "Authorization" = paste("Bearer", tok),
        "Accept" = "application/json"
      ) |>
      httr2::req_url_query(
        select = "id,ator_email,alvo_email,cargo_anterior,cargo_novo,criado_em",
        order = "criado_em.desc",
        limit = as.integer(limit)
      ) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_timeout(8) |>
      httr2::req_perform()
  }, error = function(e) NULL)

  if (is.null(resp) || httr2::resp_status(resp) < 200 || httr2::resp_status(resp) >= 300) {
    return(tibble::tibble())
  }
  body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
  body_df <- tryCatch(jsonlite::fromJSON(body_text, simplifyDataFrame = TRUE), error = function(e) NULL)
  if (is.data.frame(body_df)) tibble::as_tibble(body_df) else tibble::tibble()
}

# ─── Cargos com acesso total ──────────────────────────────────────────────────
# Diretoria, Superintendência e Desenvolvedores têm exatamente os mesmos acessos;
# muda apenas o nome exibido. Os valores aceitos na coluna `cargo` da tabela
# public.perfis são: diretoria, superintendencia, desenvolvedor, leitor
# (acentos e maiúsculas são ignorados: "Superintendência" também funciona).
normalize_role <- function(x) {
  x <- tolower(trimws(as.character(x %||% "")))
  if (!length(x) || is.na(x[[1]])) return("")
  x <- iconv(x[[1]], from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  gsub("[^a-z/]", "", tolower(x %||% ""))
}

ROLE_FULL_ACCESS <- list(
  diretoria = c("diretoria", "diretor", "diretora", "admin", "administrator", "administrador",
                "curador", "coordenacao", "coordenador", "diretoria/dev"),
  superintendencia = c("superintendencia", "superintendente"),
  desenvolvedor = c("desenvolvedor", "desenvolvedores", "desenvolvedora", "dev", "developer")
)
ROLE_FULL_ACCESS_ALL <- unique(unlist(ROLE_FULL_ACCESS, use.names = FALSE))
ROLE_READER <- c("leitor", "usuario", "user", "viewer", "pesquisador")

# Converte qualquer variação para o cargo canônico: diretoria/superintendencia/desenvolvedor/leitor
canonical_role <- function(x) {
  r <- normalize_role(x)
  if (!nzchar(r)) return("")
  for (nm in names(ROLE_FULL_ACCESS)) if (r %in% ROLE_FULL_ACCESS[[nm]]) return(nm)
  if (r %in% ROLE_READER) return("leitor")
  ""
}

role_has_full_access <- function(x) canonical_role(x) %in% names(ROLE_FULL_ACCESS)

# Verifica se o cargo é estritamente Desenvolvedor (único perfil que altera acessos de outros usuários)
role_is_developer <- function(x) identical(canonical_role(x), "desenvolvedor")

# Nome exibido na interface
role_display_name <- function(x) {
  switch(canonical_role(x),
    diretoria = "Diretoria",
    superintendencia = "Superintendência",
    desenvolvedor = "Desenvolvedores",
    leitor = "Leitor / Pesquisador",
    "Leitor / Pesquisador"
  )
}

# Resolve o cargo canônico do usuário (mesma ordem de consulta de antes)
supabase_resolve_role <- function(user, access_token = NULL, conn = NULL) {
  if (is.null(user)) return("leitor")
  cached <- canonical_role(user$cargo)
  if (nzchar(cached)) return(cached)

  email <- tolower(trimws(as.character(user$email %||% "")))
  cfg <- supabase_get_config()

  # Cargo gravado na tabela public.perfis do Supabase tem prioridade (define o nome exibido)
  sb_role <- tryCatch(canonical_role(supabase_get_user_role_from_db(user, access_token = access_token)),
                      error = function(e) "")
  if (nzchar(sb_role)) {
    # E-mail na lista SUPABASE_DEV_EMAILS nunca perde o acesso total
    if (identical(sb_role, "leitor") && nzchar(email) && email %in% (cfg$dev_emails %||% character())) return("diretoria")
    return(sb_role)
  }
  if (nzchar(email) && length(cfg$dev_emails) > 0 && email %in% cfg$dev_emails) return("diretoria")

  if (!is.null(conn)) {
    qry_fn <- if (exists("db_qry", mode = "function")) db_qry else DBI::dbGetQuery
    db_role <- tryCatch({
      res <- qry_fn(conn, "SELECT role FROM user_permissions WHERE lower(email) = lower(?)", params = list(email))
      if (nrow(res) > 0) canonical_role(res$role[[1]]) else ""
    }, error = function(e) "")
    if (db_role %in% names(ROLE_FULL_ACCESS)) return(db_role)
  }

  for (meta in list(user$app_metadata$role, user$user_metadata$role)) {
    r <- canonical_role(meta)
    if (r %in% names(ROLE_FULL_ACCESS)) return(r)
  }
  if (isTRUE(user$user_metadata$is_admin) || isTRUE(user$user_metadata$is_dev) ||
      isTRUE(user$app_metadata$is_admin) || isTRUE(user$app_metadata$is_dev)) return("diretoria")
  "leitor"
}

# Determina se o usuário possui acesso total (Diretoria, Superintendência ou Desenvolvedores)
supabase_is_dev_or_diretoria <- function(user, access_token = NULL, conn = NULL) {
  role_has_full_access(supabase_resolve_role(user, access_token = access_token, conn = conn))
}

# Determina se o usuário possui estritamente o perfil Desenvolvedor
supabase_is_developer <- function(user, access_token = NULL, conn = NULL) {
  role_is_developer(supabase_resolve_role(user, access_token = access_token, conn = conn))
}

# Retorna a descrição amigável do nível de acesso
get_user_role_label <- function(user, is_dev = NULL, conn = NULL, access_token = NULL) {
  if (is.null(user)) return("Não autenticado")
  r <- canonical_role(user$cargo)
  if (!nzchar(r)) r <- supabase_resolve_role(user, access_token = access_token, conn = conn)
  role_display_name(r)
}

# Garante que as tabelas de auditoria e de permissões existam no banco SQLite/PostgreSQL
ensure_auth_db_table <- function(conn) {
  if (is.null(conn)) return(invisible(FALSE))
  is_pg <- exists("db_is_postgres", mode = "function") && isTRUE(db_is_postgres(conn))
  exec_fn <- if (exists("db_exec", mode = "function")) db_exec else DBI::dbExecute
  tryCatch({
    id_col <- if (is_pg) "INTEGER GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY" else "INTEGER PRIMARY KEY AUTOINCREMENT"
    ts_def <- if (is_pg) "TEXT DEFAULT CURRENT_TIMESTAMP" else "TEXT DEFAULT (datetime('now', 'localtime'))"
    exec_fn(conn, sprintf("
      CREATE TABLE IF NOT EXISTS user_access_logs (
        id %s,
        user_id TEXT,
        email TEXT,
        role TEXT,
        action TEXT,
        details TEXT,
        timestamp %s
      )
    ", id_col, ts_def))
    exec_fn(conn, "
      CREATE TABLE IF NOT EXISTS user_permissions (
        email TEXT PRIMARY KEY,
        role TEXT DEFAULT 'usuario',
        updated_at TEXT
      )
    ")
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

# Salva ou atualiza a permissão de um usuário no banco local (fallback)
set_user_permission <- function(conn, email, role = "usuario") {
  if (is.null(conn) || !nzchar(trimws(email %||% ""))) return(invisible(FALSE))
  email <- tolower(trimws(email))
  role <- tolower(trimws(role))
  now_str <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  exec_fn <- if (exists("db_exec", mode = "function")) db_exec else DBI::dbExecute
  
  tryCatch({
    exec_fn(
      conn,
      "INSERT INTO user_permissions (email, role, updated_at) VALUES (?, ?, ?)
       ON CONFLICT(email) DO UPDATE SET role = excluded.role, updated_at = excluded.updated_at",
      params = list(email, role, now_str)
    )
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

# Remove uma permissão customizada da tabela local
remove_user_permission <- function(conn, email) {
  if (is.null(conn) || !nzchar(trimws(email %||% ""))) return(invisible(FALSE))
  email <- tolower(trimws(email))
  exec_fn <- if (exists("db_exec", mode = "function")) db_exec else DBI::dbExecute
  tryCatch({
    exec_fn(conn, "DELETE FROM user_permissions WHERE lower(email) = lower(?)", params = list(email))
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

# Obtém a lista de todas as permissões cadastradas no banco local
get_user_permissions <- function(conn) {
  if (is.null(conn)) return(tibble::tibble(email = character(), role = character(), updated_at = character()))
  qry_fn <- if (exists("db_qry", mode = "function")) db_qry else DBI::dbGetQuery
  tryCatch({
    res <- qry_fn(conn, "SELECT email, role, updated_at FROM user_permissions ORDER BY email ASC")
    tibble::as_tibble(res)
  }, error = function(e) tibble::tibble(email = character(), role = character(), updated_at = character()))
}

# Registra uma ação de auditoria de usuário no banco de dados SQLite ou PostgreSQL
log_user_access <- function(conn, user, action, details = "") {
  if (is.null(conn)) return(invisible(FALSE))
  
  user_id <- as.character(user$id %||% "anônimo")
  email <- as.character(user$email %||% "anônimo")
  role <- if (nzchar(canonical_role(user$cargo))) {
    canonical_role(user$cargo)
  } else if (identical(action, "RECUPERAR_SENHA") || identical(action, "CADASTRO") || identical(email, "recuperado")) {
    "leitor"
  } else {
    supabase_resolve_role(user, conn = conn)
  }
  if (identical(role, "leitor")) role <- "usuario"
  now_str <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  
  tryCatch({
    db_exec(
      conn,
      "INSERT INTO user_access_logs (user_id, email, role, action, details, timestamp) VALUES (?, ?, ?, ?, ?, ?)",
      params = list(user_id, email, role, as.character(action), as.character(details %||% ""), now_str)
    )
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

# Obtém os registros recentes de auditoria de acesso
get_user_access_logs <- function(conn, limit = 200) {
  if (is.null(conn)) return(tibble::tibble())
  tryCatch({
    res <- db_qry(
      conn,
      sprintf("SELECT id, timestamp, email, role, action, details FROM user_access_logs ORDER BY id DESC LIMIT %d", as.integer(limit))
    )
    tibble::as_tibble(res)
  }, error = function(e) tibble::tibble())
}

# Converte imagem de www/ para Data URI base64 (evita erro 404 no Republish do RStudio/Posit Connect)
auth_img_data_uri <- function(filename, mime = "image/png") {
  candidates <- c(
    file.path("www", filename),
    filename
  )
  found <- Filter(file.exists, candidates)
  if (length(found) > 0L) {
    p <- found[[1]]
    sz <- file.info(p)$size
    if (!is.na(sz) && sz > 0 && sz < 2 * 1024 * 1024) {
      raw_b <- readBin(p, what = "raw", n = sz)
      b64 <- gsub("[\r\n]", "", jsonlite::base64_enc(raw_b))
      return(paste0("data:", mime, ";base64,", b64))
    }
  }
  filename
}

# Renderiza a tela de login em tela cheia (Overlay que bloqueia visualização de editais)
render_login_overlay <- function(error_msg = NULL, success_msg = NULL, initial_mode = "login") {
  cfg <- supabase_get_config()
  radar_logo_src <- auth_img_data_uri("radar_inovacao_logo.png", "image/png")
  cimatec_logo_src <- auth_img_data_uri("logotipo-SENAI-CIMATEC-Vjul2025 1.png", "image/png")
  
  htmltools::tags$div(
    id = "auth_overlay_root",
    class = "auth-overlay-backdrop",
    htmltools::tags$video(
      id = "auth_bg_video",
      class = "auth-bg-video",
      autoplay = NA,
      loop = NA,
      muted = NA,
      playsinline = NA,
      preload = "auto",
      poster = "login_bg.jpg",
      htmltools::tags$source(src = "login_bg.mp4", type = "video/mp4")
    ),
    # Layout inspirado no login do SIG QuIIN: fundo tecnológico, identificação
    # institucional no canto superior e faixa de logos no rodapé.
    htmltools::tags$div(
      class = "auth-corner-text",
      htmltools::tags$div("SENAI CIMATEC"),
      htmltools::tags$div("Superintendência de Planejamento e Novos Negócios"),
      htmltools::tags$div("NEI - Núcleo de Economia Industrial"),
      htmltools::tags$div("RADAR DA INOVAÇÃO")
    ),
    htmltools::tags$div(
      class = "auth-footer-logos",
      htmltools::tags$img(src = cimatec_logo_src, alt = "SENAI CIMATEC")
    ),
    htmltools::tags$div(
      class = "auth-card",
      
      # Cabeçalho com a marca do Radar da Inovação
      htmltools::tags$div(
        class = "auth-header",
        htmltools::tags$img(src = radar_logo_src, class = "auth-logo-img auth-logo-radar", alt = "RADAR DA INOVAÇÃO - Plataforma de Inteligência em Fomento à Ciência, Tecnologia, Inovação e Negócios do Ecossistema SENAI CIMATEC")
      ),
      
      # Alerta se o Supabase não estiver configurado no .Renviron
      if (!isTRUE(cfg$is_configured)) {
        htmltools::tags$div(
          class = "auth-alert auth-alert-warning",
          htmltools::tags$i(class = "fa fa-exclamation-triangle", style = "margin-top: 2px;"),
          htmltools::tags$div(
            htmltools::tags$strong("Configuração do Supabase pendente:"),
            htmltools::tags$br(),
            "Defina as variáveis ", htmltools::tags$code("SUPABASE_URL"), " e ", htmltools::tags$code("SUPABASE_ANON_KEY"),
            " no arquivo ", htmltools::tags$code(".Renviron"), " e reinicie a aplicação."
          )
        )
      },
      
      # Mensagem de sucesso (ex.: conta criada)
      if (!is.null(success_msg) && nzchar(success_msg)) {
        htmltools::tags$div(
          class = "auth-alert auth-alert-success",
          htmltools::tags$i(class = "fa fa-circle-check", style = "margin-top: 2px;"),
          htmltools::tags$div(success_msg)
        )
      },
      
      # Mensagem de erro de autenticação ou cadastro (se houver)
      if (!is.null(error_msg) && nzchar(error_msg)) {
        htmltools::tags$div(
          class = "auth-alert auth-alert-danger",
          htmltools::tags$i(class = "fa fa-circle-exclamation", style = "margin-top: 2px;"),
          htmltools::tags$div(error_msg)
        )
      },
      
      # Proteção Instantânea contra Flash de Tela:
      # Se houver indício de recuperação na URL ou token salvo, oculta formulários normais e exibe o estado de 'Aguarde...'.
      # Se houver sessão salva legítima no localStorage (e URL NÃO é de recuperação), oculta os formulários e exibe o spinner de restauração.
      htmltools::tags$script(htmltools::HTML("
        (function() {
          try {
            var h = window.location.hash || '';
            var s = window.location.search || '';
            var hasRecoveryUrl = (h.indexOf('type=recovery') !== -1) || (s.indexOf('type=recovery') !== -1) || (h.indexOf('token_hash=') !== -1) || (s.indexOf('token_hash=') !== -1);
            var storedToken = null;
            try {
              storedToken = sessionStorage.getItem('quiin_pending_recovery_token');
            } catch(e) {}
            var hasRecoveryStorage = !!((storedToken && storedToken.length > 5) || (sessionStorage.getItem('quiin_em_redefinicao_senha') === '1'));

            var isRecovery = hasRecoveryUrl || hasRecoveryStorage;

            var hasSavedSession = false;
            try {
              var saved = localStorage.getItem('quiin_auth_session');
              if (saved) {
                var parsed = JSON.parse(saved);
                hasSavedSession = !!(parsed && (parsed.access_token || parsed.refresh_token || parsed.user));
              }
            } catch(e) {}

            if (isRecovery) {
              var sNode = document.createElement('style');
              sNode.id = 'quiin_recovery_instant_css';
              sNode.textContent = '#auth_form_login, .auth-tabs-nav, #auth_form_signup, #auth_form_forgot, #auth_form_reset_password, #auth_restoring_state { display: none !important; } #auth_recovery_loading_state { display: block !important; }';
              document.head.appendChild(sNode);

              // Failsafe absoluto de recuperação: após 2.5s destrava a tela de nova senha com exclusão mútua rigorosa
              setTimeout(function() {
                var el = document.getElementById('quiin_recovery_instant_css');
                if (el) el.remove();
                var recLoad = document.getElementById('auth_recovery_loading_state');
                var recForm = document.getElementById('auth_form_reset_password');
                var loginForm = document.getElementById('auth_form_login');
                var tabs = document.querySelector('.auth-tabs-nav');
                if (recLoad) recLoad.style.setProperty('display', 'none', 'important');
                if (recForm && (hasRecoveryUrl || hasRecoveryStorage)) {
                  if (loginForm) loginForm.style.setProperty('display', 'none', 'important');
                  if (tabs) tabs.style.setProperty('display', 'none', 'important');
                  recForm.style.setProperty('display', 'block', 'important');
                  var inp = document.getElementById('reset_password_new');
                  if (inp) inp.focus();
                } else if (loginForm) {
                  if (recForm) recForm.style.setProperty('display', 'none', 'important');
                  loginForm.style.setProperty('display', 'block', 'important');
                  if (tabs) tabs.style.setProperty('display', 'flex', 'important');
                }
              }, 2500);
            } else if (hasSavedSession) {
              var sNode = document.createElement('style');
              sNode.id = 'quiin_restore_instant_css';
              sNode.textContent = '#auth_form_login, .auth-tabs-nav, #auth_form_signup, #auth_form_forgot, #auth_form_reset_password, #auth_recovery_loading_state { display: none !important; } #auth_restoring_state { display: block !important; }';
              document.head.appendChild(sNode);
              setTimeout(function() {
                var el = document.getElementById('quiin_restore_instant_css');
                if (el && !(document.body && document.body.classList.contains('authenticated'))) {
                  el.remove();
                  var r = document.getElementById('auth_restoring_state');
                  var l = document.getElementById('auth_form_login');
                  var t = document.querySelector('.auth-tabs-nav');
                  if (r) r.style.display = 'none';
                  if (l) l.style.display = 'block';
                  if (t) t.style.display = 'flex';
                }
              }, 45000);
            }
          } catch(e) {}
        })();
      ")),

      # Alternador de Abas (Entrar vs Criar Conta)
      htmltools::tags$div(
        class = "auth-tabs-nav",
        htmltools::tags$button(
          id = "auth_tab_login",
          type = "button",
          class = if (identical(initial_mode, "signup")) "auth-tab-btn" else "auth-tab-btn active",
          `data-mode` = "login",
          onclick = "window.switchAuthTab && window.switchAuthTab('login')",
          htmltools::tags$i(class = "fa fa-right-to-bracket"),
          htmltools::tags$span("Entrar")
        ),
        htmltools::tags$button(
          id = "auth_tab_signup",
          type = "button",
          class = if (identical(initial_mode, "signup")) "auth-tab-btn active" else "auth-tab-btn",
          `data-mode` = "signup",
          onclick = "window.switchAuthTab && window.switchAuthTab('signup')",
          htmltools::tags$i(class = "fa fa-user-plus"),
          htmltools::tags$span("Criar Conta")
        )
      ),
      
      # Estado de Aguarde para Recuperação de Senha (Visível apenas enquanto prepara a tela de nova senha)
      htmltools::tags$div(
        id = "auth_recovery_loading_state",
        style = "display: none; text-align: center; padding: 2.5rem 1rem;",
        htmltools::tags$i(class = "fa fa-circle-notch fa-spin", style = "font-size: 2.2rem; color: #004691; margin-bottom: 1.25rem;"),
        htmltools::tags$h4(style = "color: #0f172a; font-size: 1.2rem; font-weight: 700; margin-bottom: 0.5rem;", "Aguarde..."),
        htmltools::tags$p(style = "color: #64748b; font-size: 0.9rem; margin: 0 0 1.25rem 0;", "Carregando a tela de alteração de senha."),
        htmltools::tags$button(
          id = "btn_unlock_login_from_wait",
          type = "button",
          class = "btn btn-sm btn-link text-muted",
          onclick = "window.forceUnlockLogin && window.forceUnlockLogin();",
          style = "font-size: 0.8rem; text-decoration: none; color: #94a3b8; padding: 4px 8px;",
          htmltools::tags$i(class = "fa fa-arrow-left", style = "margin-right: 5px;"),
          htmltools::tags$span("Demorando? Ir para o Login")
        )
      ),
      
      # Estado de Restauração de Sessão (Visível quando restaurando sessão salva no localStorage)
      htmltools::tags$div(
        id = "auth_restoring_state",
        style = "display: none; text-align: center; padding: 2rem 1rem;",
        htmltools::tags$i(class = "fa fa-circle-notch fa-spin", style = "font-size: 2.2rem; color: #004691; margin-bottom: 1rem;"),
        htmltools::tags$h4(style = "color: #0f172a; font-size: 1.15rem; font-weight: 700; margin-bottom: 0.5rem;", "Restaurando sua sessão..."),
        htmltools::tags$p(style = "color: #64748b; font-size: 0.85rem; margin: 0 0 1rem 0;", "Validando credenciais salvas no navegador."),
        htmltools::tags$button(
          id = "btn_cancel_restore",
          type = "button",
          class = "btn btn-sm btn-outline-secondary",
          onclick = "window.cancelRestoreSession && window.cancelRestoreSession()",
          style = "border-radius: 8px; font-size: 0.8rem; padding: 6px 14px; border-color: #cbd5e1; color: #64748b;",
          htmltools::tags$i(class = "fa fa-arrow-left", style = "margin-right: 6px;"),
          htmltools::tags$span("Entrar com outra conta")
        )
      ),
      
      # ─── Formulário 1: Login ───────────────────────────────────────────────
      htmltools::tags$div(
        id = "auth_form_login",
        style = if (identical(initial_mode, "signup")) "display: none;" else "display: block;",
        
        htmltools::tags$div(
          class = "auth-form-group",
          htmltools::tags$label(class = "auth-form-label", "E-mail institucional:"),
          htmltools::tags$div(
            class = "auth-input-wrapper",
            htmltools::tags$i(class = "fa fa-envelope auth-input-icon"),
            shiny::tags$input(
              id = "login_email",
              type = "email",
              class = "auth-input",
              placeholder = "seu.email@fieb.org.br",
              autocomplete = "username",
              onkeydown = "if (event.key === 'Enter' || event.keyCode === 13) { event.preventDefault(); window.submitLoginForm && window.submitLoginForm(); }"
            )
          )
        ),
        
        htmltools::tags$div(
          class = "auth-form-group",
          htmltools::tags$label(class = "auth-form-label", "Senha:"),
          htmltools::tags$div(
            class = "auth-input-wrapper",
            htmltools::tags$i(class = "fa fa-lock auth-input-icon"),
            shiny::tags$input(
              id = "login_password",
              type = "password",
              class = "auth-input",
              placeholder = "••••••••",
              autocomplete = "current-password",
              style = "padding-right: 2.5rem;",
              onkeydown = "if (event.key === 'Enter' || event.keyCode === 13) { event.preventDefault(); window.submitLoginForm && window.submitLoginForm(); }"
            ),
            htmltools::tags$button(
              type = "button",
              class = "btn-toggle-pwd",
              `data-target` = "login_password",
              style = "position: absolute; right: 0.75rem; background: none; border: none; color: #94a3b8; cursor: pointer; padding: 4px;",
              title = "Mostrar/ocultar senha",
              htmltools::tags$i(class = "fa fa-eye")
            )
          )
        ),
        
        # Link 'Esqueci a senha'
        htmltools::tags$div(
          style = "display: flex; justify-content: flex-end; margin-top: -0.4rem; margin-bottom: 1.15rem;",
          htmltools::tags$a(
            id = "link_forgot_password",
            href = "#",
            class = "auth-link-forgot",
            onclick = "window.switchAuthTab && window.switchAuthTab('forgot'); return false;",
            htmltools::tags$i(class = "fa fa-key", style = "margin-right: 4px; font-size: 0.75rem;"),
            "Esqueci a senha"
          )
        ),
        
        # Alerta de erro dinâmico instantâneo via JavaScript
        htmltools::tags$div(
          id = "auth_login_error_box",
          class = "auth-alert auth-alert-danger",
          style = "display: none; margin-bottom: 1rem;",
          htmltools::tags$i(class = "fa fa-circle-exclamation", style = "margin-top: 2px;"),
          htmltools::tags$div(id = "auth_login_error_text", "")
        ),
        
        # Alerta de sucesso dinâmico instantâneo (ex.: após redefinição de senha)
        htmltools::tags$div(
          id = "auth_login_success_box",
          class = "auth-alert auth-alert-success",
          style = "display: none; margin-bottom: 1rem;",
          htmltools::tags$i(class = "fa fa-circle-check", style = "margin-top: 2px;"),
          htmltools::tags$div(id = "auth_login_success_text", "")
        ),
        
        htmltools::tags$button(
          id = "btn_login_submit",
          type = "button",
          class = "auth-btn-primary",
          onclick = "window.submitLoginForm && window.submitLoginForm()",
          htmltools::tags$i(class = "fa fa-right-to-bracket", style = "margin-right: 8px;"),
          htmltools::tags$span("Entrar na Plataforma")
        ),
        
        htmltools::tags$div(
          style = "text-align: center; margin-top: 1rem; font-size: 0.8rem; color: #64748b;",
          "Ainda não tem uma conta? ",
          htmltools::tags$a(
            href = "#",
            style = "color: #004691; font-weight: 600; text-decoration: none;",
            onclick = "window.switchAuthTab && window.switchAuthTab('signup'); return false;",
            "Cadastre-se aqui"
          )
        )
      ),
      
      # ─── Formulário 2: Cadastro / Criar Conta ──────────────────────────────
      htmltools::tags$div(
        id = "auth_form_signup",
        style = if (identical(initial_mode, "signup")) "display: block;" else "display: none;",
        
        htmltools::tags$div(
          class = "auth-form-group",
          htmltools::tags$label(class = "auth-form-label", "E-mail institucional:"),
          htmltools::tags$div(
            class = "auth-input-wrapper",
            htmltools::tags$i(class = "fa fa-envelope auth-input-icon"),
            shiny::tags$input(
              id = "signup_email",
              type = "email",
              class = "auth-input",
              placeholder = "seu.email@fieb.org.br",
              autocomplete = "email"
            )
          )
        ),
        
        htmltools::tags$div(
          class = "auth-form-group",
          htmltools::tags$label(class = "auth-form-label", "Criar senha (mínimo 6 caracteres):"),
          htmltools::tags$div(
            class = "auth-input-wrapper",
            htmltools::tags$i(class = "fa fa-lock auth-input-icon"),
            shiny::tags$input(
              id = "signup_password",
              type = "password",
              class = "auth-input",
              placeholder = "••••••••",
              autocomplete = "new-password",
              style = "padding-right: 2.5rem;"
            ),
            htmltools::tags$button(
              type = "button",
              class = "btn-toggle-pwd",
              `data-target` = "signup_password",
              style = "position: absolute; right: 0.75rem; background: none; border: none; color: #94a3b8; cursor: pointer; padding: 4px;",
              title = "Mostrar/ocultar senha",
              htmltools::tags$i(class = "fa fa-eye")
            )
          )
        ),
        
        htmltools::tags$div(
          class = "auth-form-group",
          htmltools::tags$label(class = "auth-form-label", "Confirmar senha:"),
          htmltools::tags$div(
            class = "auth-input-wrapper",
            htmltools::tags$i(class = "fa fa-check-double auth-input-icon"),
            shiny::tags$input(
              id = "signup_password_confirm",
              type = "password",
              class = "auth-input",
              placeholder = "••••••••",
              autocomplete = "new-password",
              style = "padding-right: 2.5rem;"
            ),
            htmltools::tags$button(
              type = "button",
              class = "btn-toggle-pwd",
              `data-target` = "signup_password_confirm",
              style = "position: absolute; right: 0.75rem; background: none; border: none; color: #94a3b8; cursor: pointer; padding: 4px;",
              title = "Mostrar/ocultar senha",
              htmltools::tags$i(class = "fa fa-eye")
            )
          )
        ),
        
        htmltools::tags$div(
          style = "font-size: 0.75rem; color: #64748b; background: #f8fafc; border: 1px solid #e2e8f0; border-radius: 6px; padding: 0.5rem 0.75rem; margin-bottom: 1.25rem;",
          htmltools::tags$i(class = "fa fa-info-circle", style = "color: #004691; margin-right: 4px;"),
          "Novos cadastros recebem permissão de ",
          htmltools::tags$strong("Leitor"),
          " para consulta e pesquisa de editais."
        ),
        
        # Alerta de erro dinâmico de cadastro instantâneo via JavaScript
        htmltools::tags$div(
          id = "auth_signup_error_box",
          class = "auth-alert auth-alert-danger",
          style = "display: none; margin-bottom: 1rem;",
          htmltools::tags$i(class = "fa fa-circle-exclamation", style = "margin-top: 2px;"),
          htmltools::tags$div(id = "auth_signup_error_text", "")
        ),
        
        # Alerta de sucesso dinâmico de cadastro instantâneo via JavaScript
        htmltools::tags$div(
          id = "auth_signup_success_box",
          class = "auth-alert auth-alert-success",
          style = "display: none; margin-bottom: 1rem;",
          htmltools::tags$i(class = "fa fa-circle-check", style = "margin-top: 2px;"),
          htmltools::tags$div(id = "auth_signup_success_text", "")
        ),
        
        htmltools::tags$button(
          id = "btn_signup_submit",
          type = "button",
          class = "auth-btn-primary",
          style = "background: #0284c7;",
          onclick = "window.submitSignupForm && window.submitSignupForm()",
          htmltools::tags$i(class = "fa fa-user-check", style = "margin-right: 8px;"),
          htmltools::tags$span("Cadastrar e Criar Conta")
        ),
        
        htmltools::tags$div(
          style = "text-align: center; margin-top: 1rem; font-size: 0.8rem; color: #64748b;",
          "Já possui uma conta? ",
          htmltools::tags$a(
            href = "#",
            style = "color: #004691; font-weight: 600; text-decoration: none;",
            onclick = "$('.auth-tab-btn[data-mode=\"login\"]').click(); return false;",
            "Faça login aqui"
          )
        )
      ),
      
      # ─── Formulário 3: Esqueci a Senha / Solicitação de Recuperação ────────
      htmltools::tags$div(
        id = "auth_form_forgot",
        style = "display: none;",
        
        htmltools::tags$div(
          style = "text-align: center; margin-bottom: 1.35rem;",
          htmltools::tags$div(
            style = "width: 52px; height: 52px; border-radius: 50%; background: #eff6ff; border: 1px solid #bfdbfe; color: #004691; display: inline-flex; align-items: center; justify-content: center; font-size: 1.35rem; margin-bottom: 0.75rem; box-shadow: 0 2px 8px rgba(0, 70, 145, 0.1);",
            htmltools::tags$i(class = "fa fa-key")
          ),
          htmltools::tags$h3(style = "font-size: 1.25rem; font-weight: 800; color: #0f172a; margin: 0 0 0.35rem 0;", "Recuperar Senha"),
          htmltools::tags$p(style = "font-size: 0.85rem; color: #64748b; margin: 0; line-height: 1.45;", "Digite seu e-mail institucional cadastrado. Enviaremos um link seguro para você redefinir sua senha de acesso.")
        ),
        
        htmltools::tags$div(
          class = "auth-form-group",
          htmltools::tags$label(class = "auth-form-label", "E-mail institucional:"),
          htmltools::tags$div(
            class = "auth-input-wrapper",
            htmltools::tags$i(class = "fa fa-envelope auth-input-icon"),
            shiny::tags$input(
              id = "recovery_email",
              type = "email",
              class = "auth-input",
              placeholder = "seu.email@fieb.org.br",
              autocomplete = "email",
              onkeydown = "if (event.key === 'Enter' || event.keyCode === 13) { event.preventDefault(); window.submitRecoveryForm && window.submitRecoveryForm(); }"
            )
          )
        ),
        
        # Alerta de erro dinâmico de recuperação
        htmltools::tags$div(
          id = "auth_recovery_error_box",
          class = "auth-alert auth-alert-danger",
          style = "display: none; margin-bottom: 1rem;",
          htmltools::tags$i(class = "fa fa-circle-exclamation", style = "margin-top: 2px;"),
          htmltools::tags$div(id = "auth_recovery_error_text", "")
        ),
        
        # Alerta de sucesso dinâmico de recuperação
        htmltools::tags$div(
          id = "auth_recovery_success_box",
          class = "auth-alert auth-alert-success",
          style = "display: none; margin-bottom: 1rem;",
          htmltools::tags$i(class = "fa fa-circle-check", style = "margin-top: 2px;"),
          htmltools::tags$div(id = "auth_recovery_success_text", "")
        ),
        
        htmltools::tags$button(
          id = "btn_recovery_submit",
          type = "button",
          class = "auth-btn-primary",
          onclick = "window.submitRecoveryForm && window.submitRecoveryForm()",
          htmltools::tags$i(class = "fa fa-paper-plane", style = "margin-right: 8px;"),
          htmltools::tags$span("Enviar Link de Recuperação")
        ),
        
        htmltools::tags$div(
          style = "text-align: center; margin-top: 1.25rem; font-size: 0.825rem;",
          htmltools::tags$a(
            id = "link_back_to_login",
            href = "#",
            class = "auth-link-back",
            onclick = "window.switchAuthTab && window.switchAuthTab('login'); return false;",
            htmltools::tags$i(class = "fa fa-arrow-left"),
            htmltools::tags$span("Voltar para o Login")
          )
        )
      ),
      
      # ─── Formulário 4: Redefinir Nova Senha (via link do e-mail) ────────────
      htmltools::tags$div(
        id = "auth_form_reset_password",
        style = "display: none;",
        
        htmltools::tags$div(
          style = "text-align: center; margin-bottom: 1.35rem;",
          htmltools::tags$div(
            style = "width: 52px; height: 52px; border-radius: 50%; background: #eff6ff; border: 1px solid #bfdbfe; color: #004691; display: inline-flex; align-items: center; justify-content: center; font-size: 1.35rem; margin-bottom: 0.75rem; box-shadow: 0 2px 8px rgba(0, 70, 145, 0.1);",
            htmltools::tags$i(class = "fa fa-key")
          ),
          htmltools::tags$h3(style = "font-size: 1.25rem; font-weight: 800; color: #0f172a; margin: 0 0 0.35rem 0;", "Criar Nova Senha"),
          htmltools::tags$p(style = "font-size: 0.85rem; color: #64748b; margin: 0; line-height: 1.45;", "Defina uma nova senha para acessar sua conta na plataforma.")
        ),
        
        htmltools::tags$div(
          class = "auth-form-group",
          htmltools::tags$label(class = "auth-form-label", "Senha:"),
          htmltools::tags$div(
            class = "auth-input-wrapper",
            htmltools::tags$i(class = "fa fa-lock auth-input-icon"),
            shiny::tags$input(
              id = "reset_password_new",
              type = "password",
              class = "auth-input",
              placeholder = "••••••••",
              autocomplete = "new-password",
              style = "padding-right: 2.5rem;",
              onkeydown = "if (event.key === 'Enter' || event.keyCode === 13) { event.preventDefault(); window.submitResetPasswordForm && window.submitResetPasswordForm(); }"
            ),
            htmltools::tags$button(
              type = "button",
              class = "btn-toggle-pwd",
              `data-target` = "reset_password_new",
              style = "position: absolute; right: 0.75rem; background: none; border: none; color: #94a3b8; cursor: pointer; padding: 4px;",
              title = "Mostrar/ocultar senha",
              htmltools::tags$i(class = "fa fa-eye")
            )
          )
        ),
        
        htmltools::tags$div(
          class = "auth-form-group",
          htmltools::tags$label(class = "auth-form-label", "Confirme a senha:"),
          htmltools::tags$div(
            class = "auth-input-wrapper",
            htmltools::tags$i(class = "fa fa-check-double auth-input-icon"),
            shiny::tags$input(
              id = "reset_password_confirm",
              type = "password",
              class = "auth-input",
              placeholder = "••••••••",
              autocomplete = "new-password",
              style = "padding-right: 2.5rem;",
              onkeydown = "if (event.key === 'Enter' || event.keyCode === 13) { event.preventDefault(); window.submitResetPasswordForm && window.submitResetPasswordForm(); }"
            ),
            htmltools::tags$button(
              type = "button",
              class = "btn-toggle-pwd",
              `data-target` = "reset_password_confirm",
              style = "position: absolute; right: 0.75rem; background: none; border: none; color: #94a3b8; cursor: pointer; padding: 4px;",
              title = "Mostrar/ocultar senha",
              htmltools::tags$i(class = "fa fa-eye")
            )
          )
        ),
        
        # Alerta de erro dinâmico de redefinição
        htmltools::tags$div(
          id = "auth_reset_error_box",
          class = "auth-alert auth-alert-danger",
          style = "display: none; margin-bottom: 1rem;",
          htmltools::tags$i(class = "fa fa-circle-exclamation", style = "margin-top: 2px;"),
          htmltools::tags$div(id = "auth_reset_error_text", "")
        ),
        
        htmltools::tags$button(
          id = "btn_reset_password_submit",
          type = "button",
          class = "auth-btn-primary",
          style = "background: linear-gradient(135deg, #16a34a 0%, #15803d 100%); margin-top: 0.5rem;",
          onclick = "window.submitResetPasswordForm && window.submitResetPasswordForm()",
          htmltools::tags$i(class = "fa fa-check", style = "margin-right: 8px;"),
          htmltools::tags$span("Salvar Nova Senha")
        ),
        
        # Link para desistir da recuperação e voltar ao login (padrão nei-js)
        htmltools::tags$p(
          class = "auth-switch-link",
          style = "text-align: center; margin-top: 1.15rem; margin-bottom: 0.25rem; font-size: 0.85rem; color: #64748b;",
          "Deseja cancelar? ",
          htmltools::tags$button(
            id = "btn_cancelar_nova_senha",
            type = "button",
            class = "auth-switch-btn",
            style = "background: none; border: none; color: #004691; font-weight: 600; cursor: pointer; font-size: 0.85rem; padding: 0; text-decoration: underline;",
            onclick = "window.cancelarRedefinicaoSenha && window.cancelarRedefinicaoSenha()",
            "Voltar ao login"
          )
        )
      ),
      
      # Rodapé Informativo
      htmltools::tags$div(
        class = "auth-footer",
        htmltools::tags$p(style = "margin: 0;", "Apenas usuários autorizados podem visualizar os editais e chamadas de fomento.")
      )
    )
  )
}

# Renderiza a barra de usuário no header (com status de sincronização, badge de permissão e botão sair)
render_header_user_bar <- function(user, is_dev = FALSE, drive_status = "idle", scraping_status = "idle") {
  if (is.null(user)) return(NULL)
  
  # Status do GDrive e Scraping
  status_info <- if (isTRUE(drive_status == "uploading")) {
    list(icon = "sync fa-spin status-syncing", label = "Sincronizando GDrive...", class = "status-syncing")
  } else if (isTRUE(scraping_status == "running")) {
    list(icon = "robot fa-spin status-active", label = "Coleta Ativa", class = "status-active")
  } else {
    list(icon = "check-circle status-success", label = "Base Sincronizada", class = "status-success")
  }
  
  email_str <- as.character(user$email %||% "Usuário")
  
  badge_ui <- if (isTRUE(is_dev)) {
    htmltools::tags$span(
      class = "badge",
      style = "background: #fef3c7; color: #92400e; border: 1px solid #fde68a; font-size: 0.7rem; font-weight: 700; padding: 2px 6px; border-radius: 4px;",
      htmltools::tags$i(class = "fa fa-shield-halved", style = "margin-right: 3px;"),
      role_display_name(if (nzchar(canonical_role(user$cargo))) user$cargo else "diretoria")
    )
  } else {
    htmltools::tags$span(
      class = "badge",
      style = "background: #e0f2fe; color: #0369a1; border: 1px solid #bae6fd; font-size: 0.7rem; font-weight: 700; padding: 2px 6px; border-radius: 4px;",
      htmltools::tags$i(class = "fa fa-user-check", style = "margin-right: 3px;"),
      "Leitor"
    )
  }
  
  htmltools::tags$div(
    style = "display: flex; align-items: center; gap: 0.75rem;",
    
    # Widget de Status de Sincronização (exibido para perfil gestor/dev ou durante coleta ativa)
    if (isTRUE(is_dev) || isTRUE(scraping_status == "running")) {
      htmltools::tags$button(
        id = "btn_header_status",
        class = sprintf("btn header-status-widget %s", status_info$class),
        onclick = "Shiny.setInputValue('click_header_status', Math.random(), {priority: 'event'})",
        htmltools::tags$i(class = sprintf("fa fa-%s", status_info$icon)),
        htmltools::tags$span(class = "status-label", style = "margin-left: 6px;", status_info$label)
      )
    },
    
    # Perfil do Usuário Logado
    htmltools::tags$div(
      class = "user-header-profile",
      htmltools::tags$i(class = "fa fa-circle-user", style = "font-size: 1.35rem; color: #004691;"),
      htmltools::tags$div(
        class = "user-header-info",
        htmltools::tags$span(class = "user-header-email", title = email_str, email_str),
        badge_ui
      ),
      shiny::downloadLink(
        outputId = "btn_download_user_manual",
        label = htmltools::tagList(
          htmltools::tags$i(class = "fa fa-book"),
          htmltools::tags$span("Manual")
        ),
        class = "btn-header-change-pwd",
        style = "background: none; border: 1px solid #cbd5e1; border-radius: 4px; padding: 4px 8px; font-size: 0.75rem; color: #475569; text-decoration: none; cursor: pointer; display: inline-flex; align-items: center; gap: 4px; transition: all 0.2s;",
        title = "Baixar Manual do Usuário (.docx)"
      ),
      htmltools::tags$button(
        id = "btn_header_change_password",
        class = "btn-header-change-pwd",
        style = "background: none; border: 1px solid #cbd5e1; border-radius: 4px; padding: 4px 8px; font-size: 0.75rem; color: #475569; cursor: pointer; display: inline-flex; align-items: center; gap: 4px; transition: all 0.2s;",
        onclick = "if (!this.disabled) { var b = this; b.disabled = true; $(b).find('i').removeClass('fa-key').addClass('fa-spinner fa-spin'); Shiny.setInputValue('btn_header_change_password', Date.now(), {priority: 'event'}); setTimeout(function(){ b.disabled = false; $(b).find('i').removeClass('fa-spinner fa-spin').addClass('fa-key'); }, 800); }",
        title = "Alterar minha senha de acesso",
        htmltools::tags$i(class = "fa fa-key"),
        htmltools::tags$span("Alterar Senha")
      ),
      htmltools::tags$button(
        id = "btn_header_logout",
        class = "btn-header-logout",
        onclick = "Shiny.setInputValue('btn_header_logout', Math.random(), {priority: 'event'})",
        title = "Sair da conta e encerrar sessão",
        htmltools::tags$i(class = "fa fa-arrow-right-from-bracket"),
        htmltools::tags$span("Sair")
      )
    )
  )
}

# Modal dedicado para Criação e Redefinição de Nova Senha (disparado via link ou botão)
show_reset_password_modal <- function(session, access_token = "", is_logged_in = FALSE, error_msg = NULL, success_msg = NULL) {
  shiny::showModal(
    shiny::modalDialog(
      title = htmltools::tags$div(
        style = "display: flex; align-items: center; justify-content: space-between; width: 100%; gap: 12px;",
        htmltools::tags$div(
          style = "display: flex; align-items: center; gap: 12px;",
          htmltools::tags$div(
            style = "background: #eff6ff; color: #004691; width: 40px; height: 40px; border-radius: 8px; display: flex; align-items: center; justify-content: center; font-size: 1.25rem;",
            htmltools::tags$i(class = "fa fa-key")
          ),
          htmltools::tags$div(
            htmltools::tags$h4(style = "margin: 0; color: #004691; font-weight: 700; font-size: 1.2rem;", "🔑 Criar Nova Senha"),
            htmltools::tags$span(style = "font-size: 0.8rem; color: #64748b;", "RADAR DA INOVAÇÃO — SENAI CIMATEC")
          )
        ),
        htmltools::tags$div(
          style = "display: inline-flex; align-items: center; gap: 6px; font-size: 0.75rem; color: #94a3b8; background: #f8fafc; border: 1px dashed #cbd5e1; padding: 4px 10px; border-radius: 20px; user-select: none;",
          title = "Clique e arraste este cabeçalho para reposicionar o modal onde preferir",
          htmltools::tags$i(class = "fa fa-up-down-left-right"),
          htmltools::tags$span("Arrastável")
        )
      ),
      size = "m",
      easyClose = isTRUE(is_logged_in),
      footer = htmltools::tags$div(
        style = "display: flex; justify-content: flex-end; gap: 10px; width: 100%;",
        if (isTRUE(is_logged_in)) {
          shiny::actionButton(
            "btn_modal_cancel_recovery",
            label = "Cancelar",
            class = "btn btn-outline-secondary",
            style = "font-size: 0.85rem;",
            onclick = "window.cancelRecoveryModal && window.cancelRecoveryModal();"
          )
        },
        shiny::actionButton(
          "btn_modal_submit_new_password",
          label = "Salvar Nova Senha",
          class = "btn btn-primary",
          style = "background: linear-gradient(135deg, #16a34a 0%, #15803d 100%); border: none; font-weight: 600; padding: 8px 18px;",
          icon = shiny::icon("check"),
          onclick = "window.submitModalPasswordReset && window.submitModalPasswordReset();"
        )
      ),
      htmltools::tags$div(
        style = "padding: 8px 0;",
        htmltools::tags$p(
          style = "color: #334155; font-size: 0.95rem; margin-bottom: 16px; line-height: 1.5;",
          "Defina uma nova senha para sua conta institucional no RADAR DA INOVAÇÃO. A nova senha deve conter no mínimo 6 caracteres."
        ),
        shiny::uiOutput("modal_reset_password_error_ui"),
        htmltools::tags$div(
          class = "mb-3",
          htmltools::tags$label(class = "form-label fw-bold text-secondary", style = "font-size: 0.85rem;", "Senha:"),
          htmltools::tags$div(
            class = "form-group shiny-input-container",
            style = "position: relative; width: 100%; margin-bottom: 0;",
            shiny::tags$input(
              id = "modal_reset_password_new",
              type = "password",
              class = "shiny-input-password form-control",
              placeholder = "••••••••",
              autocomplete = "new-password",
              `data-lpignore` = "true",
              `data-form-type` = "other",
              value = "",
              style = "padding-right: 2.75rem;",
              onkeydown = "if (event.key === 'Enter' || event.keyCode === 13) { event.preventDefault(); window.submitModalPasswordReset && window.submitModalPasswordReset(); }"
            ),
            htmltools::tags$button(
              type = "button",
              class = "btn-toggle-pwd",
              `data-target` = "modal_reset_password_new",
              style = "position: absolute; right: 0.75rem; top: 7px; background: none; border: none; color: #94a3b8; cursor: pointer; padding: 4px; z-index: 10;",
              title = "Mostrar/ocultar senha",
              htmltools::tags$i(class = "fa fa-eye")
            )
          )
        ),
        htmltools::tags$div(
          class = "mb-3",
          htmltools::tags$label(class = "form-label fw-bold text-secondary", style = "font-size: 0.85rem;", "Confirme a senha:"),
          htmltools::tags$div(
            class = "form-group shiny-input-container",
            style = "position: relative; width: 100%; margin-bottom: 0;",
            shiny::tags$input(
              id = "modal_reset_password_confirm",
              type = "password",
              class = "shiny-input-password form-control",
              placeholder = "••••••••",
              autocomplete = "new-password",
              `data-lpignore` = "true",
              `data-form-type` = "other",
              value = "",
              style = "padding-right: 2.75rem;",
              onkeydown = "if (event.key === 'Enter' || event.keyCode === 13) { event.preventDefault(); window.submitModalPasswordReset && window.submitModalPasswordReset(); }"
            ),
            htmltools::tags$button(
              type = "button",
              class = "btn-toggle-pwd",
              `data-target` = "modal_reset_password_confirm",
              style = "position: absolute; right: 0.75rem; top: 7px; background: none; border: none; color: #94a3b8; cursor: pointer; padding: 4px; z-index: 10;",
              title = "Mostrar/ocultar senha",
              htmltools::tags$i(class = "fa fa-eye")
            )
          )
        ),
        htmltools::tags$div(
          style = "font-size: 0.8rem; color: #64748b; margin-top: 5px;",
          htmltools::tags$i(class = "fa fa-info-circle", style = "margin-right: 4px;"),
          "Após atualizar, sua nova senha passará a valer imediatamente para os próximos logins."
        )
      )
    )
  )
}
