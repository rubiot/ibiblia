# Catálogo de modelos e tarifas

O iBíblia usa a lista de modelos do provedor e da conta selecionada. O [Models.dev](https://github.com/anomalyco/models.dev#experimental-v2) complementa os dados dos modelos com o mesmo identificador naquele provedor. A presença no catálogo não garante acesso ao modelo nem aprovação nos testes de associação.

## Atualização

Em **Opções de IA → Avaliação avançada… → Atualizar Models.dev**, o iBíblia consulta o índice público e verifica o arquivo do provedor selecionado. A atualização ocorre em segundo plano e não exige uma chamada de avaliação. O pedido público não inclui chaves, identificadores da conta, modelos selecionados ou conteúdo do projeto. A consulta aos resultados salvos continua disponível offline.

Os arquivos distribuídos na pasta `modelsdev` são cópias da API experimental v2.0 de 14/12/2026. O identificador para o plano ChatGPT é `openai-chatgpt`, separado de `openai`. O botão consulta o [índice](https://models.dev/experimental/v2.0/index.json) com a opção `include=openai-chatgpt` somente para esse plano. Confere o tamanho e o prefixo SHA-256 antes de aceitar o arquivo. Se já existir uma cópia idêntica, não baixa o arquivo de novo.

No Windows, a atualização grava uma cópia por provedor em `%LOCALAPPDATA%\iBiblia\modelsdev`. Uma atualização inválida preserva a última cópia válida. Se faltar o arquivo ou ele estiver ilegível, o aplicativo tenta a cópia distribuída. Os provedores personalizados mantêm suas configurações próprias.

## Esforço de raciocínio na avaliação de associações

Em **Se um teste básico falhar**, a opção inicial é **Aumentar até o nível médio**. O iBíblia começa pelo menor nível compatível indicado para o modelo. Se um caso básico falhar, o programa testa esse caso primeiro no próximo nível. Só há aprovação quando todos os casos básicos passam no mesmo nível. A pontuação vem dos casos adicionais, executados uma única vez no primeiro nível aprovado. Uma nota baixa nesses casos não inicia outra tentativa.

**Aumentar até o nível máximo** permite testar também os níveis maiores. Por exemplo, se houver apenas os níveis desligado, baixo e alto, a opção até médio termina em baixo e a opção até máximo permite chegar a alto. Quando o modelo só permite desligar ou usar um orçamento dinâmico, a tentativa dinâmica fica reservada à opção até máximo. Se o aplicativo não conhecer um controle compatível, faz o teste com o padrão do provedor. A opção de parar e a de repetir uma vez usam a configuração de resposta rápida habitual. Um acerto só na repetição, sem mudar de nível, indica instabilidade.

O limite de chamadas inclui os casos básicos de cada nível e uma rodada de pontuação por modalidade. Com quatro casos básicos, seis adicionais e três níveis, são até 18 chamadas para associar do zero. Uma aprovação no primeiro nível usa dez. Falhas de conexão ou de cota não aumentam o esforço. A estimativa inicial usa 450 tokens de entrada e 50 de saída por chamada. O custo real pode ser maior, sobretudo com raciocínio.

O ranking mostra o tempo, os tokens e o custo do nível aprovado. O rodapé soma as chamadas de toda a comparação, inclusive as tentativas descartadas. Em **Ver detalhes**, escolha uma tentativa para conferir suas respostas. **Resultados salvos** conserva localmente a última avaliação concluída de cada provedor, modelo, modalidade e nível.

**Usar modelo selecionado** leva o modelo e o esforço da modalidade exibida à aba atual das opções. Confirme com **OK** para salvar. Passe o mouse sobre o resumo da conexão para consultar os níveis escolhidos. A preferência de esforço da associação tem precedência sobre a do projeto, seguida pela do computador, para o mesmo provedor e modelo. Em lotes mistos, um versículo sem associações usa o nível de **Associar do zero**. Versículos com associações a preservar usam o nível de **Completar associações faltantes**. A tradução não usa essas preferências de esforço.

## Ajustes locais

O arquivo opcional `iBiblia.overrides.json`, ao lado do executável, reúne sugestões e exceções por provedor e identificador exato de modelo. O iBíblia recarrega os ajustes ao abrir as opções de IA. A atualização do Models.dev mantém o arquivo intacto. Guarde as chaves de API nas opções do aplicativo.

O exemplo abaixo usa um modelo fictício e tarifas ilustrativas.

```json
{
  "schema": 1,
  "providers": {
    "OpenAI": {
      "modelo-exemplo": {
        "suggest": true,
        "supports_struct_output": false,
        "fast_effort": "default",
        "pricing": {"input": 1, "output": 3, "cached": 0.1}
      }
    }
  }
}
```

- `suggest: true` inclui o nome nas sugestões locais para OpenAI, Google ou DeepSeek quando a lista da conta está indisponível. O provedor determina o acesso. Uma entrada apenas com preço ou capacidade não acrescenta o modelo à lista. O plano ChatGPT usa os modelos da conta conectada.
- Se `supports_struct_output` estiver presente, o valor booleano tem prioridade sobre o Models.dev. Essa chave controla o pedido de JSON nativo. O aplicativo continua validando o formato das associações recebidas.
- Para a resposta rápida, `fast_effort` admite `none` na OpenAI, `disabled` na DeepSeek e `default` para deixar o esforço a cargo do provedor. O valor explícito `default` desativa a progressão para essa configuração. Sem o campo, a aplicação só desliga o raciocínio quando o catálogo informa um controle compatível. O plano ChatGPT usa seu próprio catálogo de níveis na avaliação adaptativa. A preferência não ativa tarifas prioritárias.
- `pricing` indica dólares por milhão de tokens. `input` e `output` são obrigatórios quando se cadastra uma tarifa. `cached` e `cache_write` cobrem leitura e gravação do cache. O custo informado pelo provedor para a chamada prevalece sobre as estimativas. Nas estimativas, uma tarifa válida com `"override": true` dentro de `pricing` tem prioridade sobre o Models.dev. As demais tarifas locais são usadas quando faltam dados compatíveis no catálogo. O plano ChatGPT fica fora do ranking em dólares.

### Aproveitar ajustes de versões anteriores

Se nunca personalizou os arquivos, use o pacote como recebido. Se tiver alterações próprias, preserve a pasta antiga. Para cada modelo de `iBiblia.models.json`, use o provedor como chave de `providers` e o nome como chave dentro do provedor. Marque `suggest` como verdadeiro para manter a sugestão. Copie os ajustes necessários de `supports_struct_output` e `fast_effort`. Para preços personalizados, copie o objeto da tarifa de `iBiblia.pricing.json` para a chave `pricing` desse mesmo modelo.

O iBíblia só consulta os arquivos antigos quando `iBiblia.overrides.json` está ausente. Os arquivos antigos permanecem intactos. Se o novo arquivo existir com JSON inválido ou versão incompatível, os ajustes locais ficam indisponíveis. A lista do provedor, a digitação manual e os dados do Models.dev continuam disponíveis. Uma tarifa desconhecida aparece como um traço.

As estimativas consideram texto, tarifa padrão global e requisições individuais. As regras suportadas incluem limites de contexto, datas, leitura de cache e gravação de 30 minutos quando há várias durações. A DeepSeek usa os horários de pico em UTC sem calendário de feriados chineses. Os resultados salvos conservam os custos estimados no momento do teste.

## Verificação

Os testes `TModelsDevTests` usam arquivos e respostas simuladas em diretório isolado. O teste opcional `TModelsDevLiveTests` é registrado quando `IBIBLIA_TEST_MODELSDEV=1`. Ele baixa os quatro arquivos públicos com o cliente real do aplicativo, sem credenciais, e descarta as cópias temporárias. A licença da base está em [modelsdev/LICENSE.txt](../modelsdev/LICENSE.txt).
