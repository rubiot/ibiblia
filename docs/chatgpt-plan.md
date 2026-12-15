# ChatGPT no iBíblia · ChatGPT in iBiblia

## Português

### Entrar e escolher uma conta

Na versão de teste para Windows, abra **Opções de IA**, selecione **ChatGPT - meu plano** e clique em **Continuar com ChatGPT**. Autorize no navegador e volte ao iBíblia. A conta e o espaço de trabalho precisam permitir o acesso. **Testar conexão** atualiza os modelos disponíveis para a conta sem enviar versículos. Uma chave de API é configurada em outro provedor.

O Windows protege as sessões salvas para o usuário atual. Uma sessão temporária pode exigir nova entrada. Trocar a conta afeta imediatamente todos os projetos. Para remover a sessão local da conta selecionada, use **Sair**. Confira o provedor e o modelo nas configurações do projeto e da modalidade, que podem ter prioridade sobre os padrões do computador.

### Personalizar um projeto

Com um projeto aberto, **Configuração deste projeto** mostra a conexão em uso. Clique em **Personalizar para este projeto…** para editar o provedor e o modelo. Para voltar aos padrões do computador, abra **Configurações avançadas** e marque os ajustes que deseja herdar. Confirme com **OK** e salve o projeto.

Em **Associação** e **Tradução**, use **Alterar…** para ver as opções de conexão específicas da modalidade. **Instruções adicionais…** abre o editor. Você pode recolhê-lo sem apagar o texto. Se a sobrescrita estiver ativa, a aba **Tradução** mantém um aviso visível mesmo com os controles avançados recolhidos.

### Comparar modelos de associação

1. Em **Padrões deste computador**, clique em **Configurações avançadas → Avaliação avançada…**. Comece com um modelo e uma modalidade. Para comparar dois modelos, marque ambos no mesmo teste. **Ver casos** mostra os exemplos antes do envio.
2. Escolha **Associar do zero** ou **Completar associações faltantes**, ou marque as duas opções. Cada modalidade tem seu próprio ranking. **Iniciar comparação** mostra a conta, os modelos e o máximo de chamadas. A confirmação autoriza o uso da franquia ou dos créditos do plano apenas para essa execução.
3. Em **Se um teste básico falhar**, o padrão é aumentar o esforço até o nível médio. O teste envia exemplos sintéticos à OpenAI. Cada aumento de esforço consome chamadas extras e começa pelo caso que falhou. Todos os casos básicos precisam passar no mesmo nível. Você também pode permitir o nível máximo, parar na primeira falha ou repetir uma vez no mesmo nível. Acertar só na repetição no mesmo nível indica instabilidade e deixa o modelo fora do ranking. A nota é a média das pontuações F1 dos casos adicionais no primeiro nível aprovado.
4. Clique nos cabeçalhos para ordenar os aprovados por nota, tempo mediano por caso ou tokens. Um traço indica contagem incompleta. **Plano ChatGPT** identifica a origem do consumo. Para comparar preços de API, abra uma avaliação separada com o provedor por chave.
5. Em **Ver detalhes**, escolha a tentativa para examinar suas respostas. O ranking usa apenas as medições do nível aprovado. **Usar modelo selecionado** leva o modelo e o esforço da modalidade exibida à aba atual das opções. Confirme com **OK** para salvar. Confira a qualidade em uma cópia do seu projeto, pois os exemplos do teste podem diferir dos idiomas e estilos que você usa.

### Confirmações ao associar um capítulo

A janela de associação mostra quantos versículos serão enviados, a conta e o modelo. Ao clicar em **Processar**, você autoriza o consumo indicado para esse lote. Na revisão, confira as propostas e clique em **Aplicar**. A barra de status da janela principal informa quantos versículos foram alterados.

Em lotes concluídos sem falhas que preservam as associações, marque **Não perguntar novamente** para dispensar a confirmação extra nas próximas aplicações. A escolha fica salva após a aplicação bem-sucedida e vale para seus projetos neste usuário do Windows. Para reativar o aviso, abra **Padrões deste computador → Configurações avançadas → Restaurar confirmações** e clique em **OK**.

O iBíblia continua pedindo confirmação para refazer associações, aplicar lotes incompletos, descartar resultados ou trocar o plano por uma API paga.

### Pausa, retomada e consumo

**Pausar** aguarda a chamada atual. Se faltar franquia ou uma chamada for interrompida, a avaliação afetada fica inconclusiva e os demais modelos aguardam. Use **Gerenciar uso** e **Retomar** para conferir e autorizar apenas os casos pendentes. Entre novamente com a mesma conta se necessário. Uma chamada interrompida pode ter consumido créditos. Fechar a janela encerra a comparação.

Lotes de associação e tradução enviam à OpenAI os textos necessários, as instruções e os exemplos configurados, um versículo por vez. Mantenha a janela aberta para revisar propostas e retomar os pendentes. Em um lote pausado, **Continuar com chave de API...** exige confirmação de cobrança separada. A estimativa, quando disponível, pode diferir do valor cobrado. Essa escolha vale só para os versículos restantes do lote.

## English

### Sign in and choose an account

In the Windows test build, open **LLM Options**, choose the ChatGPT plan provider and click **Continue with ChatGPT**. Authorize in your browser and return to iBiblia. Your account and workspace must allow access. **Test connection** refreshes the account's model list without sending verses. API keys use a separate provider.

Windows protects saved sessions for the current user. Temporary sessions may require another sign-in. Switching accounts takes effect immediately across projects. **Sign out** removes the selected account's local session. Check the provider and model in the project and flow settings, which may override the machine defaults.

### Customize a project

With a project open, **This project** shows the active connection. Click **Customize for this project…** to edit the provider and model. To go back to the machine defaults, open **Advanced settings** and check the settings you want to inherit. Click **OK** and save the project.

Under **Association** or **Translation**, click **Change…** to see the connection options for that flow. **Additional instructions…** opens an editor you can collapse without losing your text. When overwriting is enabled, **Translation** keeps a warning visible even when advanced settings are collapsed.

### Compare association models

1. Under **Machine defaults**, select **Advanced settings → Advanced evaluation…**. Start with one model and one mode. For a direct comparison, select both models in one test. **Review cases** previews the examples before sending.
2. Choose **Associate from scratch**, **Complete missing associations** or both. Each mode has a separate ranking. **Start comparison** lists the account, models and maximum calls. Confirm to use the plan allowance or credits for this run.
3. **If a basic case fails** defaults to increasing reasoning effort up to medium. The test sends synthetic examples to OpenAI. Each increase uses extra calls and starts with the failed case. All basic cases must pass at the same effort. You can also allow maximum effort, stop at the first failure or retry once at the same effort. Passing only on a same-level retry marks the model unstable and excludes it from the ranking. The score is the mean F1 across the additional cases at the first qualifying level.
4. Sort qualified models by score, median time per case or tokens. A dash means the token count is incomplete. **ChatGPT plan** identifies how the test is billed. To compare estimated API prices, start a separate evaluation with an API key provider.
5. In **View details**, select an attempt to inspect its responses. The ranking uses only measurements at the qualifying level. **Use selected model** applies the model and the displayed mode’s effort to the current options tab. Click **OK** to save. Check the quality on a project copy because your languages and style may differ from the synthetic examples.

### Confirming chapter associations

The association window shows the verse count, account and model. **Process** authorizes the displayed usage for this batch. Review the proposals and click **Apply**. The main window's status bar shows how many verses changed.

For completed batches without errors that preserve existing associations, check **Do not ask again** to skip the extra prompt on future applications. This choice is saved after a successful application and applies to all projects for this Windows user. To restore the prompt, choose **Machine defaults → Advanced settings → Restore confirmations** and click **OK**.

iBiblia still asks before replacing associations, applying incomplete batches, discarding results or switching from the plan to a paid API.

### Pause, resume and usage

**Pause** waits for the current call. If a plan limit or interruption stops a comparison, the affected evaluation remains inconclusive and the other models wait. Choose **Manage usage** and **Resume** to review and approve the pending cases. Sign in again with the same account if prompted. An interrupted call may have used credits. Closing the window ends the comparison.

Association and translation batches send the required texts, instructions and configured examples to OpenAI one verse at a time. Keep the window open to review proposals and resume pending verses. **Continue with API key...** in a paused batch requires separate approval for API charges. The actual amount may differ from the estimate. This choice applies only to the remaining verses in that batch.
