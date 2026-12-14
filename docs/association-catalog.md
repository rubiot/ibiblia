# Catálogo de avaliações de associação

O iBíblia oferece três fontes em **Opções de IA → Resultados salvos**. Selecione o provedor nas opções e a origem dos resultados no alto da janela. A consulta funciona offline. Você pode alternar entre **Associar do zero** e **Completar associações faltantes**.

| Fonte | Conteúdo | Onde fica no Windows |
|---|---|---|
| Minhas avaliações | Última avaliação concluída de cada configuração, com os casos, prompts e respostas | `%LOCALAPPDATA%\iBiblia\association-history` |
| Catálogo do iBíblia | Avaliações incluídas na distribuição | `iBiblia.evaluations.json`, ao lado do executável |
| Catálogo importado | Cópia local de um arquivo selecionado pelo usuário | `%LOCALAPPDATA%\iBiblia\association-catalog\imported.json` |

A primeira distribuição do catálogo contém uma lista vazia. A ausência de uma configuração significa que não há dados publicados sobre ela. Os modelos de provedores personalizados continuam disponíveis em **Minhas avaliações**. A troca de catálogos aceita apenas os provedores integrados OpenAI, ChatGPT, Google e DeepSeek.

## Como comparar sem consumir créditos

1. Em **Resultados salvos**, clique em **Importar catálogo…** e escolha o arquivo JSON. Confira a origem e o número de execuções. Um arquivo pode incluir vários provedores, inclusive o plano ChatGPT.
2. Confirme a importação. A cópia importada anterior de todos os provedores é substituída. O histórico pessoal e o arquivo que acompanha o programa ficam intactos. Cancelar ou escolher um arquivo vazio, inválido ou incompatível preserva a cópia anterior.
3. Selecione a modalidade e clique nos cabeçalhos para ordenar. Em **Ver detalhes**, confira as versões do teste e do prompt, a data e o resumo dos resultados.
4. Para aproveitar uma configuração aprovada disponível na conexão atual, clique em **Usar modelo selecionado** e confirme com **OK** nas opções. A consulta não altera as preferências. A opção de uso exige que o modelo esteja disponível no provedor. O esforço é aplicado à modalidade escolhida.

O programa valida a estrutura dos arquivos importados. A procedência e a independência das medições precisam ser verificadas por quem prepara ou recebe o catálogo. O indicador de aprovação mede o desempenho nos casos sintéticos. Confira o resultado nos idiomas do projeto antes de usar em grande escala.

## Como gerar ou atualizar um catálogo

1. Em **Avaliar associações…**, selecione as modalidades, os modelos e a política de esforço. **Iniciar comparação** realiza chamadas reais e pode consumir créditos. Veja [como funciona o esforço adaptativo](models-dev.md).
2. Após a comparação, clique em **Exportar…** para registrar todos os níveis concluídos nessa rodada, inclusive os que falharam nos testes básicos. Como alternativa, abra **Resultados salvos → Minhas avaliações → Exportar resultados…** para incluir os últimos resultados do provedor nas duas modalidades.
3. Escolha um arquivo novo ou um catálogo já existente e confira o resumo. No segundo caso, a exportação acrescenta as novas execuções e preserva as anteriores, mesmo as de outros provedores. Exportar duas vezes a mesma avaliação não gera outra medição. Dados em conflito na mesma execução impedem a gravação.
4. Para testar consistência, repita a comparação e exporte após **cada rodada** para o mesmo arquivo. O histórico pessoal guarda só o último resultado por configuração. Não é possível recuperar uma rodada pessoal já substituída.
5. Importe o arquivo para revisar a classificação. Para distribuir resultados com o aplicativo, revise as alterações em `iBiblia.evaluations.json` na raiz do repositório. A exportação é local. O programa não publica arquivos automaticamente.

A exportação inclui identificadores de modelos, provedor, forma de acesso, modalidade, esforço, versões, data UTC, situação, nota, número de chamadas, tempos e quantidades de tokens. Confira se os nomes de modelos podem ser compartilhados. O arquivo não inclui conta, chaves, endpoints, título dos casos, textos, prompts, respostas ou mensagens de erro. Tentativas interrompidas, falhas de transporte e avaliações pessoais de versões anteriores ficam de fora.

## Critérios do ranking

- Cada grupo combina provedor, modelo, modalidade, esforço e versões do teste e do prompt. A OpenAI por chave e o plano ChatGPT têm grupos independentes.
- Uma configuração entra no ranking de catálogo quando passa em **pelo menos três execuções distintas e em todas as execuções do grupo**. Uma ou duas aprovações são inconclusivas. Uma mistura de aprovações e reprovações ou qualquer resultado instável indica instabilidade. Se todas as execuções reprovarem, o grupo fica reprovado.
- Apenas as versões atuais e os esforços compatíveis concorrem. O histórico pessoal conserva o resultado original de cada avaliação, mesmo com uma única execução.
- Nota e tokens representam médias por bateria aprovada. O tempo é a mediana dos tempos medianos por chamada de cada execução aprovada. A coluna de data mostra a medição mais recente. O custo médio de API é recalculado com as tarifas disponíveis no computador, usando os totais de entrada, saída e cache de cada bateria. Tarifas que variam conforme o tamanho de cada chamada podem produzir diferenças. Um traço indica valor desconhecido. O plano ChatGPT não recebe um preço em dólares.

## Arquivo

O formato 1 contém `schema` igual a `1` e a lista `runs`. Cada execução tem data `evaluated_utc` em UTC com milissegundos, usada junto com os campos de agrupamento para identificar repetições. Os tempos são expressos em milissegundos. Quantidades de entrada, saída ou total desconhecidas usam `-1`. Não edite o arquivo para simular novas execuções.

O limite por arquivo é de 8 MiB e 10.000 execuções. O leitor rejeita campos extras, combinações inválidas e formatos desconhecidos. O arquivo distribuído pode ser validado pela suíte `TEvaluationCatalogTests`. A suíte `TEvaluationSummaryTests` verifica o agrupamento e as regras de qualificação.
