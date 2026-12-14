# Catálogo de modelos e tarifas

O iBíblia usa a lista de modelos do provedor e da conta selecionada. O [Models.dev](https://github.com/anomalyco/models.dev#experimental-v2) complementa os dados dos modelos com o mesmo identificador naquele provedor. A presença no catálogo não garante acesso ao modelo nem aprovação nos testes de associação.

## Atualização

Em **Opções de IA → Avaliar associações → Atualizar Models.dev**, o iBíblia consulta o índice público e verifica o arquivo do provedor selecionado. A atualização ocorre em segundo plano e não exige uma chamada de avaliação. O pedido público não inclui chaves, identificadores da conta, modelos selecionados ou conteúdo do projeto. A consulta aos resultados salvos continua disponível offline.

Os arquivos distribuídos na pasta `modelsdev` são cópias da API experimental v2.0 de 14/12/2026. O identificador para o plano ChatGPT é `openai-chatgpt`, separado de `openai`. O botão consulta o [índice](https://models.dev/experimental/v2.0/index.json) com a opção `include=openai-chatgpt` somente para esse plano. Confere o tamanho e o prefixo SHA-256 antes de aceitar o arquivo. Se já existir uma cópia idêntica, não baixa o arquivo de novo.

No Windows, a atualização grava uma cópia por provedor em `%LOCALAPPDATA%\iBiblia\modelsdev`. Uma atualização inválida preserva a última cópia válida. Se faltar o arquivo ou ele estiver ilegível, o aplicativo tenta a cópia distribuída. Os provedores personalizados mantêm suas configurações próprias.

## Ajustes locais

- Em `iBiblia.models.json`, a combinação de `provider` e `name` identifica uma configuração. Se `supports_struct_output` estiver presente, o valor tem prioridade. Essa chave controla o pedido de JSON nativo. O aplicativo continua validando o formato das associações recebidas.
- Para a resposta rápida, `fast_effort` admite `none` na OpenAI, `disabled` na DeepSeek e `default` para deixar o esforço a cargo do provedor. Sem esse campo, a aplicação só desliga o raciocínio quando o catálogo informa um controle compatível. O plano ChatGPT continua usando os parâmetros do plano. A preferência não ativa tarifas prioritárias.
- Em `iBiblia.pricing.json`, uma tarifa válida com `"override": true` na linha do modelo tem prioridade sobre o Models.dev. As demais tarifas locais são usadas quando faltam dados compatíveis no catálogo. O valor informado diretamente pelo provedor para a chamada prevalece sobre as estimativas. O plano ChatGPT fica fora do ranking em dólares.

As estimativas consideram texto, tarifa padrão global e requisições individuais. As regras suportadas incluem limites de contexto, datas, leitura de cache e gravação de 30 minutos quando há várias durações. A DeepSeek usa os horários de pico em UTC sem calendário de feriados chineses. Os resultados salvos conservam os custos estimados no momento do teste.

## Verificação

Os testes `TModelsDevTests` usam arquivos e respostas simuladas em diretório isolado. O teste opcional `TModelsDevLiveTests` é registrado quando `IBIBLIA_TEST_MODELSDEV=1`. Ele baixa os quatro arquivos públicos com o cliente real do aplicativo, sem credenciais, e descarta as cópias temporárias. A licença da base está em [modelsdev/LICENSE.txt](../modelsdev/LICENSE.txt).
