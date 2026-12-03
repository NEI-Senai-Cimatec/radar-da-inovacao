# Guia Oficial: Autenticação Supabase & Controle de Acesso (RBAC)
## Radar da Inovação – SENAI CIMATEC

Este documento é o guia definitivo para configurar o **Supabase** e gerenciar permissões no **Radar da Inovação** através da **Opção 3: Supabase Table Editor** (interface tipo Excel / planilha diretamente no painel do Supabase).

---

## 1. Níveis de Acesso e Regras de Negócio

| Recurso / Funcionalidade | Usuário Não Autenticado | Usuário Padrão (`leitor`) | Diretoria / Superintendência | Desenvolvedor (`desenvolvedor`) |
| :--- | :---: | :---: | :---: | :---: |
| **Tela de Acesso** | **Bloqueio Total (Tela de Login)** | Acesso liberado | Acesso liberado | Acesso liberado |
| **Aba "Resultados"** | ❌ Não visualiza | ✅ **Visível** | ✅ **Visível** | ✅ **Visível** |
| **Aba "Por financiador"** | ❌ Não visualiza | ✅ **Visível** | ✅ **Visível** | ✅ **Visível** |
| **Botão "Atualizar base"** | ❌ Ocultado | ❌ **Ocultado** | ✅ **Visível e Executável** | ✅ **Visível e Executável** |
| **Aba "Buscas salvas"** | ❌ Ocultada | ❌ **Ocultada** | ✅ **Visível** | ✅ **Visível** |
| **Aba "Logs & Auditoria"** | ❌ Ocultada | ❌ **Ocultada** | ✅ **Visível** | ✅ **Visível** |
| **Aba "Painel do Desenvolvedor"** | ❌ Ocultada | ❌ **Ocultada** | ❌ **Ocultada** | ✅ **Exclusivo (Altera cargos no Supabase)** |

> **Sigilo e Segurança:** Nenhum edital, oportunidade ou dado é enviado pelo servidor Shiny enquanto o usuário não realizar o login com sucesso (`req(rv$user)`).

---

## 2. Configuração no Supabase (Opção 3: Table Editor)

Com a **Opção 3**, você não precisa digitar e-mails em arquivos de configuração e nem mexer em JSONs complexos. O gerenciamento é feito em uma tabela visual (tipo planilha) dentro do Supabase.

### Passo 1: Executar o Script SQL no Supabase
1. Acesse o painel do seu projeto no [Supabase](https://supabase.com).
2. No menu lateral esquerdo, clique no ícone **SQL Editor** (ou pressione a tecla de atalho correspondente).
3. Clique em **"New query"**.
4. Copie e cole o conteúdo completo de `sql/setup_supabase_perfis.sql` na query do SQL Editor. Esse script cria:
   - `public.perfis` com gatilho automático para novos cadastros (`leitor`).
   - `public.eh_desenvolvedor_radar()` e política RLS + gatilho `bloquear_alteracao_cargo_nao_dev()` impedindo que usuários comuns alterem o próprio cargo ou de terceiros via API.
   - `public.perfis_audit_logs` para trilha imutável de auditoria das alterações de nível de acesso.
   - RPCs `public.dev_listar_usuarios()` e `public.dev_atualizar_cargo_usuario(uuid, text)` usadas diretamente pela aba **Painel do Desenvolvedor**.

5. Clique no botão verde **"Run"** (ou aperte `Ctrl + Enter`).
6. A mensagem **"Success. No rows returned"** (ou a tabela com seus 2 usuários já cadastrados) será exibida.

---

### Passo 2: Gerenciar Permissões pelo Painel do Desenvolvedor (ou Table Editor)

Após promover o primeiro desenvolvedor na tabela `public.perfis` (`cargo = 'desenvolvedor'`), todo o controle de acesso passa a ser feito diretamente na plataforma:

1. Faça login no **Radar da Inovação** com uma conta que possua cargo `desenvolvedor`.
2. Acesse a aba exclusiva **Painel do Desenvolvedor** no menu principal.
3. Na sub-aba **Controle de Acessos**, utilize o seletor da coluna **Nível de acesso** de cada usuário para alternar entre `Leitor / Pesquisador`, `Diretoria`, `Superintendência` e `Desenvolvedor`.
4. Todas as alterações são gravadas em `public.perfis` e auditadas em `public.perfis_audit_logs` (visível em **Auditoria de Permissões**). Por segurança, o desenvolvedor não pode remover o próprio acesso de desenvolvedor pelo painel.

> **Alternativa via Supabase Studio:** caso precise promover o primeiro usuário manualmente, acesse **Table Editor -> `perfis`** no Supabase e defina `cargo = 'desenvolvedor'` (ou execute o `UPDATE` comentado ao final de `sql/setup_supabase_perfis.sql`).

---

## 3. Configuração das Chaves no `.Renviron`

Para o Radar da Inovação conectar ao seu projeto Supabase:

1. No Supabase, vá em **Project Settings** (ícone de engrenagem) -> **API**.
2. Copie:
   - **Project URL** (ex.: `https://xyzcompany.supabase.co`)
   - **Project API keys** -> chave **`anon` / `public`** (chave longa que inicia com `eyJ...`)
3. No projeto do Radar (`funding_intelligence`), abra o arquivo `.Renviron` e preencha:

```env
# Supabase Auth
SUPABASE_URL=https://SEU_PROJETO.supabase.co
SUPABASE_ANON_KEY=eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9...
```

4. Reinicie a aplicação Shiny.

---

## 4. Auditoria de Acessos (`user_access_logs`)

Todas as ações realizadas pelos usuários logados são registradas no banco de dados local com data, hora, e-mail e perfil:
- `LOGIN` (com o cargo resolvido do Supabase)
- `LOGOUT`
- `BUSCA` (termos pesquisados)
- `VISUALIZAR_EDITAL` (edital consultado)
- `EXPORTAR` (planilhas baixadas)
- `ATUALIZAR_BASE` (coletas oficiais disparadas)

Desenvolvedores e membros da Diretoria podem acompanhar esses logs em tempo real na aba **Logs** -> sub-aba **Auditoria de Acessos**.

---

## 5. Prevenção de Pausa por Inatividade (Keep-Alive Automático)

Projetos Supabase no plano gratuito (Free Tier) são automaticamente pausados após **7 dias sem requisições**.

Para evitar pausas indesejadas sem exigir que ninguém faça alterações manuais na base de dados, o Radar da Inovação conta com uma rotina automatizada no GitHub Actions:

- **Workflow:** `.github/workflows/keep_alive_supabase.yml`
- **Frequência:** Executa todos os dias às 06:00 UTC (03:00 Horário de Brasília).
- **Mecanismo:** Envia uma requisição HTTP via PostgREST para a tabela `public.perfis` e um ping no serviço GoTrue Auth. Isso aciona o PostgreSQL e reseta automaticamente a contagem regressiva de inatividade de 7 dias do Supabase.
- **Disparo Manual:** Na aba **Actions** do GitHub, selecione **"Manter Supabase Ativo (Keep-Alive)"** e clique em **"Run workflow"** para disparar um ping sob demanda.
- **Teste Local:** Execute `python tools/test_supabase_ping.py` para testar os endpoints e checar se o projeto está ativo.

