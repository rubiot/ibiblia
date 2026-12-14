# Manutenção das avaliações do iBíblia

O `catalog_tool.exe` para Windows x64 usa os mesmos exemplos sintéticos, prompts, testes eliminatórios, cálculo de notas e critérios de recomendação do iBíblia. Pode ser usado sem abrir projeto. Os comandos abaixo partem da pasta do utilitário no PowerShell 7.

## Conferir o catálogo sem usar créditos

```powershell
.\catalog_tool.exe check .\iBiblia.evaluations.json
.\catalog_tool.exe profiles .\iBiblia.evaluations.json
```

`check` valida o arquivo e mostra o resultado por modelo, modalidade e esforço. `profiles` mostra os perfis usando somente esse arquivo, sem filtrar pela conta e sem juntar o histórico pessoal. As tarifas e os esforços dependem dos metadados disponíveis no computador. O plano ChatGPT não recebe preço de API.

Cada modalidade precisa de três aprovações independentes no mesmo nível de esforço, sem reprovação nesse nível. Se o modelo passou em níveis diferentes, três rodadas podem não bastar para uma conclusão. A recomendação exige ainda 80 pontos e até 5 de diferença para a melhor nota do provedor na modalidade.

## Pendência da primeira edição de 14/12/2026

As seis rodadas terminaram em 16 combinações de provedor e modelo. O Google devolveu HTTP 429 durante a avaliação de `gemini-3-flash-preview`. O catálogo inclui uma rodada válida de **Associar do zero** e nenhuma de **Completar associações faltantes** para esse modelo. A medição é inconclusiva. O Flash Lite tem a bateria completa.

Depois de verificar o limite da conta Google, use uma cópia para retomar somente as duas rodadas de associação do zero e as três de completar associações. A prévia abaixo não faz chamadas. Se `candidato.json` já existir, o comando preserva o progresso salvo.

```powershell
if (-not (Test-Path .\candidato.json)) { Copy-Item .\iBiblia.evaluations.json .\candidato.json }
.\catalog_tool.exe run Google gemini-3-flash-preview .\candidato.json --interval-ms=6500
```

Acrescente `--execute --max-calls=81` ao último comando para autorizar as gerações. Confira o resultado com `check` e `profiles` antes de distribuir a cópia. O limite indicado corresponde à primeira edição e pode mudar com as capacidades do modelo.

## Renovar a bateria

Use o catálogo anterior como lista de modelos. Escolha um novo arquivo para a próxima série. A prévia é local e exibe o número de chamadas pendentes. O exemplo restringe a comparação à API da OpenAI. Retire `-Provider OpenAI` para incluir todos os provedores ou acrescente `-Model` para selecionar um modelo.

```powershell
$opcoes = @{
    SourceCatalog = '.\iBiblia.evaluations.json'
    OutputFile = '.\nova-serie.json'
    Provider = 'OpenAI'
    Rounds = 3
    Mode = 'both'
    Effort = 'medium'
}
.\Refresh-Catalog.ps1 @opcoes
```

Para enviar os casos e consumir créditos ou franquia, confira os modelos mostrados e informe o limite da execução. O script recusa um limite inferior à previsão máxima da bateria. Em caso de erro, ele para no modelo afetado. Use os mesmos parâmetros para retomar.

```powershell
$limite = [int](Read-Host 'Máximo de chamadas de geração autorizado')
.\Refresh-Catalog.ps1 @opcoes -Execute -MaxCalls $limite
```

- Os provedores aceitos são `OpenAI`, `Google`, `DeepSeek` e `ChatGPT`. As variáveis do processo `OPENAI_API_KEY`, `GEMINI_API_KEY` ou `GOOGLE_API_KEY` e `DEEPSEEK_API_KEY` têm prioridade sobre as respectivas chaves salvas nos padrões do iBíblia. O utilitário não lê arquivos de segredos nem aceita chaves como argumentos.
- Para `ChatGPT`, entre pelo iBíblia e salve a sessão. O utilitário usa a conta ativa ou a única sessão disponível. Se o plano atingir o limite, verifique o uso no aplicativo antes de retomar. O utilitário não troca o plano por uma API paga.
- Cada execução real consulta primeiro os modelos da conta e atualiza a lista local do provedor. Só os pedidos de geração contam para o limite. As estimativas usam 450 tokens de entrada e 50 de saída por chamada. A fatura real varia com o uso, inclusive raciocínio e cache.
- `Rounds` é a meta total de rodadas por modalidade naquele arquivo. `Mode` aceita `both`, `new` ou `complete`. `Effort` aceita `fast` para parar na primeira falha, `medium` para subir até médio e `maximum` para permitir todos os níveis compatíveis. A bateria começa no menor nível disponível da política e pontua o primeiro a passar nos quatro testes básicos.
- A retomada conta as medições do esforço inicial, inclusive reprovações. Use a mesma política e os mesmos metadados ao continuar uma série. O formato público guarda cada nível alcançado, sem registrar a política que o escolheu. Se alterar a política ou quiser repetir as medições do zero, escolha outro arquivo.
- Uma rodada concluída salva todos os níveis testados daquela modalidade. Interrupções e falhas técnicas descartam somente a rodada em curso. As chamadas já feitas podem ter consumido créditos. `-Retries` aceita de 0 a 3 repetições por chamada para HTTP 500, 502, 503 ou 504. O padrão é zero. Repetições consomem o limite e não entram na nota. O script inclui todas as repetições possíveis no cálculo do limite.
- Se houver limite por minuto, use `-IntervalMS 6500` ou `--interval-ms=6500` em `run` para separar o início das chamadas do mesmo modelo por pelo menos 6,5 segundos. A espera fica fora do tempo medido. O intervalo padrão é zero. Ao receber HTTP 429, o utilitário interrompe a execução para que você confira o limite da conta antes de retomar.
- O tempo de espera de rede do cliente é de 60 segundos por padrão. Para uma conexão lenta, `-TimeoutSeconds 120` ou `--timeout-seconds=120` em `run` ajusta a espera para 120 segundos. A duração da resposta entra na medição normalmente.

## Adicionar modelos e combinar arquivos

```powershell
.\catalog_tool.exe list OpenAI
.\catalog_tool.exe run OpenAI gpt-6-luna .\luna.json
.\catalog_tool.exe run OpenAI gpt-6-luna .\luna.json --execute --max-calls=99
.\catalog_tool.exe merge .\candidato.json .\nova-serie.json .\luna.json
.\catalog_tool.exe check .\candidato.json
.\catalog_tool.exe profiles .\candidato.json
```

`list` consulta a conta, sem gerar texto. A primeira chamada de `run` é uma prévia. A segunda autoriza medições reais. Substitua o modelo e o limite pelos da sua comparação. Também são aceitas as opções `--mode=both`, `--rounds=3`, `--effort=medium` e `--retries=0`. O limite é por invocação e inclui eventuais repetições. A reserva de chamadas para repetições é opcional em `run`.

`merge` preserva as medições existentes no destino, elimina duplicatas e recusa dados conflitantes. Não execute dois processos de escrita sobre o mesmo arquivo. Use uma saída por série e mantenha as reprovações ao revisar o conjunto. Para substituir uma série inteira, revise o novo arquivo separadamente. Incluir o histórico anterior no destino também inclui seus resultados na classificação.

Antes de distribuir, confira os modelos, datas, versões e procedência em **Ferramentas → Configurações de IA → Resultados salvos**. O JSON contém métricas e identificadores públicos. Chaves, conteúdo dos casos, respostas, contas e erros ficam de fora. Atualizar o arquivo do repositório e publicá-lo são operações separadas.

## Compilar a partir do repositório

Na raiz do checkout, use o Lazarus configurado para o iBíblia. Aponte `-RuntimeDirectory` para uma distribuição Win64 extraída com as dependências do manifesto da branch.

```powershell
.\tools\catalog\Build-CatalogTool.ps1 -RuntimeDirectory C:\caminho\iBiblia
.\tools\catalog\Test-CatalogTool.ps1
.\outputs\catalog-tool\catalog_tool.exe check .\iBiblia.evaluations.json
```

A compilação prepara `outputs\catalog-tool` e preserva as avaliações existentes. O teste de linha de comando usa um arquivo sintético temporário. A suíte FPCUnit `TCatalogRunnerTests` cobre os casos de avaliação com transporte simulado.
