# Manual Passo a Passo — Perfil Gerência / Superintendência
## Radar da Inovação (SENAI CIMATEC – NEI)

Este documento descreve o fluxo completo de uso do **Radar da Inovação** para os perfis de gestão estratégica: **Diretoria** (`diretoria`) e **Superintendência** (`superintendencia`). Ele detalha, passo a passo e sem pular etapas, tanto a rotina de consulta e geração de relatórios executivos quanto as funcionalidades exclusivas de gestão e auditoria.

---

## Visão Geral dos Perfis Gerência (`diretoria`) e Superintendência (`superintendencia`)

Os perfis **Diretoria** e **Superintendência** possuem exatamente o mesmo conjunto de permissões funcionais na plataforma (alterando apenas o selo exibido no cabeçalho: **`Diretoria`** ou **`Superintendência`**):

- **Tudo o que o Leitor já faz:**
  - Login, alteração de senha e encerramento de sessão.
  - Filtros rápidos na barra lateral (`Ecossistema SENAI CIMATEC`, `Financiador`, `Status do Edital`, `Tipo de Oportunidade`).
  - Busca booleana, filtro por região, **Filtros avançados**, inspeção completa de editais (`Visualizar`), consulta nas 6 abas de núcleos (`Cimatec Mar`, `Cimatec Sertão`, `Cimatec Aeroespacial`, `Cimatec Digital`, `Cimatec Park`, `Cimatec Startups`) e análise em **Por Financiador**.
  - Exportações (**XLSX**, **CSV**) e **Gerar Relatório** (**PDF Oficial**, **DOCX**, **TXT**, **MD**, **Copiar Texto**).
- **Recursos exclusivos para Gerência / Superintendência (não visíveis ao Leitor):**

  ![IMG-01 — Abas Exclusivas de Gestão no Menu Superior](img/gerencia/IMG-01.png)

  ![IMG-02 — Barra de Busca Principal com Botão Atualizar Base](img/gerencia/IMG-02.png)

  1. Botão **`Atualizar base`** na barra principal, para disparar coleta das fontes oficiais com enriquecimento por IA e acompanhar o progresso em tempo real.
  2. Aba **`Buscas Salvas`**, para consultar, filtrar por campus e copiar expressões de busca estratégicas da organização, além de cadastrar novas buscas com **`Salvar busca`**.
  3. Aba **`Logs & Auditoria`**, com duas sub-abas:
     - **`Coletores & Scraping`**: histórico de execução das coletas automáticas e manuais por fonte.
     - **`Auditoria de Acessos`**: rastreabilidade de logins, buscas, exportações e atualizações da base realizadas pelos usuários.

---

## Fluxo Passo a Passo do Usuário (Gerência / Superintendência)

### Etapa 1 — Acessar a plataforma com perfil de gestão

1. Acesse o endereço do **Radar da Inovação** no navegador.
2. Na tela de login, informe seu **E-mail institucional** e **Senha**.
   - *(Observação: contas novas criadas pelo botão `Criar Conta` entram inicialmente como `Leitor`. A promoção para `Diretoria` ou `Superintendência` é feita pela equipe de desenvolvimento.)*
3. Clique em **`Entrar na Plataforma`**.

   ![IMG-03 — Tela de Login](img/gerencia/IMG-03.png)

4. Caso esqueça sua senha, clique em **`Esqueci a senha`**, preencha o **E-mail Institucional** e clique em **`Enviar Link de Recuperação`**.

   ![IMG-04 — Tela de Recuperação de Senha](img/gerencia/IMG-04.png)

---

### Etapa 2 — Identificar os recursos de gestão na tela inicial

Ao entrar, o usuário visualiza a aba **`Resultados & Editais`**, porém com elementos adicionais exclusivos de gestão:

1. Visão inicial do painel autenticado:

   ![IMG-05 — Painel Inicial de Gerência / Superintendência](img/gerencia/IMG-05.png)

2. Confira os pontos-chave da interface:
   - **No cabeçalho:** ao lado do seu e-mail, aparece o selo âmbar **`Diretoria`** ou **`Superintendência`**, junto aos botões **`Alterar Senha`** e **`Sair`**.
   - **Na barra de busca:** além de `Buscar`, `Limpar busca`, `Filtros avançados` e `Salvar busca`, aparece o botão vermelho **`Atualizar base`**.
   - **Nos 4 KPIs de resumo:** **`Oportunidades mapeadas`**, **`Fontes monitoradas`**, **`Urgentes (14 dias)`** e **`Última atualização`**.
   - **No menu de abas:** além das abas de consulta (`Resultados & Editais`, os 6 núcleos/campi e `Por Financiador`), estão liberadas **`Buscas Salvas`** e **`Logs & Auditoria`**.

---

### Etapa 3 — Filtrar oportunidades vigentes para tomada de decisão

> **Fluxo recomendado para reuniões de comitê ou prospecção por diretoria:** filtre primeiro por status e campus antes de analisar ou exportar.

1. Na barra lateral esquerda (**`Filtros Rápidos`**):
   - Em **`Status do Edital`**, selecione **`Abertos`**.
   - Em **`Ecossistema SENAI CIMATEC`**, escolha um ou mais campi/núcleos sob sua gestão (ex.: **`🚀 Aeroespacial`** e **`🌾 Sertão`**).
   - Use **`Financiador`** e **`Tipo de Oportunidade`** se quiser focar em uma agência (ex.: FINEP, EMBRAPII, Horizon Europe) ou modalidade (ex.: `Subvenção econômica`, `Fomento à pesquisa`).

   ![IMG-06 — Filtros Rápidos Aplicados para Prospecção](img/gerencia/IMG-06.png)

2. Para remover todos os filtros da barra lateral de uma só vez, clique em **`Limpar Filtros`**.

---

### Etapa 4 — Realizar buscas temáticas e avançadas

1. No campo **`Barra de busca principal`**, digite termos ou expressões booleanas com operadores em **MAIÚSCULAS** (`AND`, `OR`, `NOT`, aspas `"..."` e parênteses `( )`).
   - Clique no ícone **`?`** ao lado do título para abrir o **`Guia de Busca Booleana`** sempre que precisar conferir exemplos.
2. Escolha a abrangência geográfica em **`Abrangência geográfica`** (`Todas`, `Brasileiras`, `Europeias`, `Demais regiões`).
3. Clique em **`Buscar`**.

   ![IMG-07 — Pesquisa Booleana na Barra Principal](img/gerencia/IMG-07.png)

4. Para refinar por critérios estruturados (país específico, tipo, financiador, elegibilidade institucional, nível de maturidade da pesquisa ou intervalo de prazo):
   - Clique em **`Filtros avançados`**.
   - Preencha os filtros desejados na janela modal e clique em **`Aplicar`**.

   ![IMG-08 — Modal Busca Avançada](img/gerencia/IMG-08.png)

5. Para limpar o texto da busca, restaurar a região para **`Todas`** e voltar à lista completa, clique em **`Limpar busca`**.

---

### Etapa 5 — Salvar uma busca estratégica e utilizar a aba `Buscas Salvas` (Exclusivo)

1. Com uma busca e/ou filtros estratégicos aplicados na tela principal, clique em **`Salvar busca`**.
2. No modal **`Salvar busca atual`**:
   - Digite um nome descritivo em **`Nome da busca`** (ex.: `Editais IA e Indústria 4.0`).
   - Selecione o **`Campus associado`** (`Aeroespacial`, `Sertão`, `Mar`, `Digital`, `Sede e Park` ou `Startups`).
   - Mantenha marcada a caixa **`Preparar alerta semanal`** se aplicável.

   ![IMG-09 — Modal Salvar Busca Atual](img/gerencia/IMG-09.png)

3. Clique em **`Salvar`**.
4. Agora clique na aba **`Buscas Salvas`** no menu de abas principal.
5. Na aba **`Buscas Salvas`** (`Buscas Salvas por Campus`):
   - A tabela exibe todas as buscas cadastradas por campus (incluindo as buscas oficiais de cada campus e as novas que você acabou de salvar), com as colunas `ID`, `Nome`, `Campus`, `Consulta`, `Alerta`, `Criada em` e `Última execução`.
   - **Filtrar por campus:** se você selecionar um ou mais campi em **`Ecossistema SENAI CIMATEC`** na barra lateral, a lista de buscas salvas se ajusta automaticamente para aquele campus.
   - **Reutilizar uma busca salva:** clique no botão **`Copiar`** dentro da coluna **`Consulta`** da linha desejada, volte à aba **`Resultados & Editais`**, cole a expressão na **`Barra de busca principal`** e clique em **`Buscar`**.

   ![IMG-10 — Aba Buscas Salvas por Campus](img/gerencia/IMG-10.png)

---

### Etapa 6 — Avaliar detalhadamente um edital

1. Na aba **`Resultados & Editais`** (ou em qualquer aba temática de núcleo), clique em **`Visualizar`** na linha do edital escolhido.

   ![IMG-11 — Tabela de Editais e Botão Visualizar](img/gerencia/IMG-11.png)

2. Analise os pontos críticos para decisão gerencial no modal:
   - **`Elegibilidade`** (quadro laranja à direita): valida rapidamente se o SENAI CIMATEC, empresas parceiras ou startups podem concorrer.
   - **`Ficha Rápida`**: mostra `Campus SENAI CIMATEC`, `Status`, `Prazo Limite`, `Área Temática`, `Tipo de Oportunidade`, `Modalidade de Fomento`, `Público-Alvo`, `Nível Acadêmico`, datas de abertura/encerramento, país e **`Orçamento Estimado`**.
   - **`Aderência por Núcleo Estratégico & Campi`**: apresenta a avaliação para os 6 núcleos, a justificativa técnica e uma **`💡 Ideia de Projeto / Consórcio`** sugerida.
   - **`Documentos e Links Oficiais`**: acesso imediato ao portal oficial, página de detalhes e PDF original do edital.
   - **`Conteúdo Bruto (Auditoria)`**: clique em **`Mostrar Texto`** para auditar o texto integral extraído da fonte.

   ![IMG-12 — Ficha Detalhada do Edital (Visão Executiva)](img/gerencia/IMG-12.png)

3. Clique em **`Fechar`** para retornar à listagem.

---

### Etapa 7 — Acompanhar aderência nas 6 abas de Núcleos e em `Por Financiador`

1. Para acompanhar o portfólio de chamadas por unidade estratégica, navegue pelas abas:
   - **`Cimatec Mar`**
   - **`Cimatec Sertão`**
   - **`Cimatec Aeroespacial`**
   - **`Cimatec Digital`**
   - **`Cimatec Park`**
   - **`Cimatec Startups`**
2. Em cada aba, ajuste **`Eixo Temático`** e **`Filtrar por Nível de Aderência`** (padrão `Média ou superior`) para priorizar os editais mais aderentes daquele núcleo.

   ![IMG-13 — Aba Temática de Núcleo (Cimatec Sertão)](img/gerencia/IMG-13.png)

3. Na aba **`Por Financiador`**:
   - Consulte o gráfico **`Top financiadores`**, selecione uma **`Instituição financiadora`** para ver sua ficha e analise a tabela.

   ![IMG-14 — Aba Por Financiador](img/gerencia/IMG-14.png)

---

### Etapa 8 — Gerar relatórios executivos (PDF Oficial / DOCX) e exportar planilhas

1. Volte à aba **`Resultados & Editais`**, aplique os filtros que delimitam o recorte desejado (por exemplo, `Status = Abertos` e `Abrangência geográfica = Brasil`).

   ![IMG-15 — Filtros Aplicados para Exportação e Relatório](img/gerencia/IMG-15.png)

2. Na barra **`Exportar:`**, escolha:
   - **`XLSX`** ou **`CSV`** para extrair a base filtrada em planilha.
   - **`Gerar Relatório`** para montar o boletim executivo com os **até 3 editais abertos de maior aderência** de um campus.

   ![IMG-16 — Barra de Exportação (XLSX, CSV e Gerar Relatório)](img/gerencia/IMG-16.png)

3. Dentro do modal **`Gerador de Relatório de Editais Abertos`**:
   - Selecione obrigatoriamente o campus em **`Selecione o Campus CIMATEC (Obrigatório)`**.
   - Clique em **`Gerar Relatório de Editais Abertos`**.
   - Revise os cards gerados e escolha o formato de saída: **`Copiar Texto`**, **`Baixar PDF (Oficial)`**, **`Baixar DOCX`**, **`Baixar TXT`** ou **`Baixar MD`**.

   ![IMG-17 — Modal Gerador de Relatório com Botões PDF/DOCX](img/gerencia/IMG-17.png)

4. Clique em **`Fechar`** para sair do modal.

---

### Etapa 9 — Atualizar a base de editais sob demanda

> **Quando usar:** quando a gestão precisar buscar imediatamente novas publicações nas agências financiadoras sem esperar a rotina agendada automática.

1. Na barra de ações principal, clique no botão vermelho **`Atualizar base`**.
2. No modal **`Atualizar base a partir das fontes oficiais`**:
   - Em **`Fontes a coletar`**, revise as agências pré-selecionadas (respeitando o filtro de `Abrangência geográfica` ativo) e remova ou adicione fontes conforme necessário.
   - Ajuste **`Máx. páginas por fonte`** e **`Máx. registros por fonte`**.
   - Marque ou desmarque **`Usar IA para enriquecimento`** e **`Salvar CSV, RDS e XLSX ao final`**.

   ![IMG-18 — Modal de Configuração da Coleta Oficial](img/gerencia/IMG-18.png)

3. Clique em **`Executar coleta`**.
4. O modal **`🔄 Atualização da Base de Dados`** é exibido automaticamente mostrando:
   - Detalhe da etapa atual, barra de progresso e selo **`Fase Atual: ...`** (`Scraping`, `IA`, `Concluído` ou `Atenção`).
   - **`Log de Execução em Tempo Real`**.

   ![IMG-19 — Modal de Progresso da Coleta em Tempo Real](img/gerencia/IMG-19.png)

5. Você tem duas opções durante a execução:
   - Clicar em **`Minimizar (Rodar em 2º Plano)`** para continuar navegando no site enquanto a coleta termina em segundo plano (o selo no topo muda para **`Coleta Ativa`**, e clicar nele reabre o modal de progresso).
   - Aguardar até aparecer **`Coleta concluída!`**, onde ficam disponíveis **`Baixar XLSX`**, **`Baixar CSV`** e **`Concluir`**.

---

### Etapa 10 — Auditar coletas e acessos na aba `Logs & Auditoria`

1. No menu de abas principal, clique em **`Logs & Auditoria`**.
2. **Sub-aba 1 — `Coletores & Scraping`:**
   - Exibe a tabela, ordenada do registro mais recente para o mais antigo, mostrando para cada execução de coleta: a fonte, o método utilizado, o status (`sucesso`, `falha`, etc.), a mensagem, o número de páginas/registros e a data/hora.

   ![IMG-20 — Aba Logs & Auditoria > Coletores & Scraping](img/gerencia/IMG-20.png)

3. **Sub-aba 2 — `Auditoria de Acessos`:**
   - Clique na sub-aba **`Auditoria de Acessos`**.
   - Exibe a tabela com as colunas **`Data/Hora`**, **`E-mail`**, **`Perfil`**, **`Ação`** (`LOGIN`, `SESSAO_RESTAURADA`, `BUSCA`, `EXPORTAR`, `ATUALIZAR_BASE`, `LOGOUT`, etc.) e **`Detalhes`**.
   - Use este histórico para acompanhar adesão à plataforma, temas pesquisados e rastreabilidade de exportações.

   ![IMG-21 — Aba Logs & Auditoria > Auditoria de Acessos](img/gerencia/IMG-21.png)

---

### Etapa 11 — Alterar senha e encerrar a sessão

1. Para trocar sua senha a qualquer momento, clique em **`Alterar Senha`** no cabeçalho, preencha os dois campos de senha no modal **`🔑 Criar Nova Senha`** e clique em **`Salvar Nova Senha`**.

   ![IMG-22 — Modal Alterar Senha](img/gerencia/IMG-22.png)

2. Ao concluir o trabalho, clique em **`Sair`** no cabeçalho para encerrar a sessão com segurança e registrar o evento de `LOGOUT` na auditoria.
