# Catálogo de avaliações de associação

Abra **Ferramentas → Configurações de IA…** e selecione o provedor em **Padrões deste computador**. Clique em **Configurações avançadas → Resultados salvos…** e escolha uma das três fontes no alto da janela. A consulta funciona offline. Você pode alternar entre **Associar do zero** e **Completar associações faltantes**.

| Fonte | Conteúdo | Onde fica no Windows |
|---|---|---|
| Minhas avaliações | Última avaliação concluída de cada configuração, com os casos, prompts e respostas | `%LOCALAPPDATA%\iBiblia\association-history` |
| Catálogo do iBíblia | Avaliações publicadas no repositório ou incluídas na distribuição | `%LOCALAPPDATA%\iBiblia\association-catalog\official-b1-p1.json` ou `iBiblia.evaluations.json`, ao lado do executável |
| Catálogo importado | Cópia local de um arquivo selecionado pelo usuário | `%LOCALAPPDATA%\iBiblia\association-catalog\imported.json` |

O arquivo distribuído contém medições reais dos casos sintéticos. Uma configuração ausente ainda não tem medições publicadas. Os modelos de provedores personalizados continuam disponíveis em **Minhas avaliações**. A troca de catálogos aceita apenas os provedores integrados OpenAI, ChatGPT, Google e DeepSeek.

Para repetir as rodadas pela linha de comando, consulte o guia do utilitário de manutenção em `tools/catalog/README.md` no repositório.

## Atualizar o catálogo oficial

Em **Opções de IA → Recomendações…**, selecione **iBíblia e minhas avaliações** ou **Catálogo do iBíblia** e clique em **Atualizar catálogo**. O botão também aparece em **Resultados salvos → Catálogo do iBíblia**. A atualização é manual. Abrir essas telas e consultar avaliações locais funciona offline.

O iBíblia baixa [o arquivo público da branch master](https://raw.githubusercontent.com/rubiot/ibiblia/master/iBiblia.evaluations.json) por HTTPS. O pedido é o mesmo para todos os provedores e não inclui chaves, identificadores da conta, textos do projeto ou resultados pessoais. Não há chamadas de avaliação. É possível continuar navegando ou fechar a janela enquanto o download termina. Se o aplicativo permanecer aberto, o resultado estará disponível na próxima consulta.

O programa verifica formato, tamanho, conteúdo e versões do teste e do prompt antes de gravar. A cópia local é separada por versão do teste (`b`) e do prompt (`p`). O arquivo distribuído com o executável, o histórico pessoal e o catálogo importado ficam intactos.

- Sem publicação, sem conexão, com arquivo inválido ou sem medições compatíveis, o programa mantém os dados locais.
- Entre o arquivo distribuído e o baixado, prevalece aquele com a execução compatível mais recente. Uma cópia baixada com a mesma data pode trazer correções. Se a cópia local for ilegível, o aplicativo recorre ao arquivo distribuído.
- A atualização substitui o catálogo oficial local por inteiro. Ela não combina execuções de publicações diferentes. A data considerada é a da execução mais recente no catálogo, independentemente do provedor. O resultado de cada modelo continua separado por modalidade, esforço e versão.

## Escolher um modelo pelas recomendações

Em **Padrões deste computador**, a indicação abaixo do modelo informa para qual modalidade de associação ele é recomendado. Se ainda não houver uma escolha salva ou digitada, o iBíblia pode preencher o campo com a opção **Equilibrado** para novas associações. Para isso, o modelo precisa constar na lista atual da conta e o esforço avaliado precisa corresponder ao padrão. A sugestão só é salva ao clicar em **OK**. Se o modelo precisar de outro esforço, use **Recomendações…** para conferir e aplicar a configuração.

1. Clique em **Recomendações…** ao lado do modelo. Para escolher um modelo só para o projeto, abra **Configuração deste projeto → Personalizar para este projeto…**. Para usá-lo só na associação, abra **Associação → Alterar…** e ative a conexão específica desse fluxo. Nas recomendações, selecione **Associar do zero** ou **Completar associações faltantes**. A consulta funciona sem consumir créditos.
2. A origem padrão combina o catálogo do iBíblia e suas avaliações. Para o mesmo modelo, modalidade e esforço, vale o resultado conclusivo mais recente. Em caso de empate na data, prevalece o pessoal. Uma reprovação ou instabilidade mais recente retira a configuração da lista. O catálogo importado só participa ao selecionar **Catálogo importado**. Provedores personalizados usam apenas o histórico pessoal.
3. Confira os perfis ou clique em **Ver comparação** para ordenar todas as configurações aprovadas, inclusive as que ficaram abaixo do limite de recomendação. **Resultados salvos…** mostra a medição de origem e permite importar um catálogo.
4. Clique em **Usar este modelo** e confirme com **OK** nas opções. A escolha atualiza o modelo da aba e aplica o esforço à modalidade selecionada. Se nenhum dos aprovados constar na lista de modelos da conexão, a janela permite apenas consulta. Confira a conexão e atualize os modelos nas opções antes de tentar novamente.

### Como são atribuídos os perfis

Só concorrem configurações aprovadas com pelo menos **80/100** e até **5 pontos** de diferença para a melhor nota disponível. Uma mesma combinação de modelo e esforço pode receber vários perfis. Esforços diferentes aparecem separadamente.

| Perfil | Critério entre os concorrentes |
|---|---|
| Equilibrado | Até 60 pontos pela nota, 20 pela velocidade e 20 pelo custo |
| Econômico | Menor custo estimado conhecido por bateria |
| Rápido | Menor tempo mediano conhecido por chamada |
| Maior precisão | Maior nota nos casos sintéticos |

O perfil equilibrado soma `60 × nota/100`, `20 × menor tempo/tempo` e `20 × menor custo/custo`. Quando falta uma medida para algum concorrente, a parcela correspondente sai do cálculo para todos. Se houver custo zero confirmado, os gratuitos recebem os 20 pontos dessa parcela e os pagos recebem zero. Os perfis Rápido e Econômico exigem pelo menos uma medição conhecida da respectiva grandeza. O plano ChatGPT dispensa o custo e o perfil Econômico. Em caso de empate, a prioridade é maior nota, mais execuções, menor esforço e avaliação mais recente.

As recomendações usam os preços disponíveis no computador no momento da consulta. Para o histórico pessoal, a estimativa é refeita por chamada. **Resultados salvos → Minhas avaliações** preserva o custo registrado no teste. O resultado sintético não garante a mesma qualidade nos idiomas do projeto.

## Como comparar sem consumir créditos

1. Em **Resultados salvos**, clique em **Importar catálogo…** e escolha o arquivo JSON. Confira a origem e o número de execuções. Um arquivo pode incluir vários provedores, inclusive o plano ChatGPT.
2. Confirme a importação. A cópia importada anterior de todos os provedores é substituída. O histórico pessoal e o arquivo que acompanha o programa ficam intactos. Cancelar ou escolher um arquivo vazio, inválido ou incompatível preserva a cópia anterior.
3. Selecione a modalidade e clique nos cabeçalhos para ordenar. Em **Ver detalhes**, confira as versões do teste e do prompt, a data e o resumo dos resultados.
4. Para aproveitar uma configuração aprovada disponível na conexão atual, clique em **Usar modelo selecionado** e confirme com **OK** nas opções. A consulta não altera as preferências. A opção de uso exige que o modelo esteja disponível no provedor. O esforço é aplicado à modalidade escolhida.

O programa valida a estrutura dos arquivos importados. A procedência e a independência das medições precisam ser verificadas por quem prepara ou recebe o catálogo. O indicador de aprovação mede o desempenho nos casos sintéticos. Confira o resultado nos idiomas do projeto antes de usar em grande escala.

## Como gerar ou atualizar um catálogo

1. Em **Avaliação avançada…**, selecione as modalidades, os modelos e a política de esforço. **Iniciar comparação** realiza chamadas reais e pode consumir créditos. Veja [como funciona o esforço adaptativo](models-dev.md).
2. Após a comparação, clique em **Exportar…** para registrar todos os níveis concluídos nessa rodada, inclusive os que falharam nos testes básicos. Como alternativa, abra **Resultados salvos → Minhas avaliações → Exportar resultados…** para incluir os últimos resultados do provedor nas duas modalidades.
3. Escolha um arquivo novo ou um catálogo já existente e confira o resumo. No segundo caso, a exportação acrescenta as novas execuções e preserva as anteriores, mesmo as de outros provedores. Exportar duas vezes a mesma avaliação não gera outra medição. Dados em conflito na mesma execução impedem a gravação.
4. Para testar consistência, repita a comparação e exporte após **cada rodada** para o mesmo arquivo. O histórico pessoal guarda só o último resultado por configuração. Não é possível recuperar uma rodada pessoal já substituída.
5. Importe o arquivo para revisar a classificação. Para publicar, revise o catálogo completo de todos os provedores em `iBiblia.evaluations.json` na raiz do repositório. Confira as datas, as versões e se há resultados simulados ou identificadores privados. A exportação é local. A atualização só ficará disponível aos usuários depois que o arquivo revisado estiver na branch pública `master` de `rubiot/ibiblia`. Uma nova versão do executável é dispensável enquanto o formato, os testes e os prompts permanecerem compatíveis.

A exportação inclui identificadores de modelos, provedor, forma de acesso, modalidade, esforço, versões, data UTC, situação, nota, número de chamadas, tempos e quantidades de tokens. Confira se os nomes de modelos podem ser compartilhados. O arquivo não inclui conta, chaves, endpoints, título dos casos, textos, prompts, respostas ou mensagens de erro. Tentativas interrompidas, falhas de transporte e avaliações pessoais de versões anteriores ficam de fora.

## Critérios do ranking

- Cada grupo combina provedor, modelo, modalidade, esforço e versões do teste e do prompt. A OpenAI por chave e o plano ChatGPT têm grupos independentes.
- Uma configuração entra no ranking de catálogo quando passa em **pelo menos três execuções distintas e em todas as execuções do grupo**. Uma ou duas aprovações são inconclusivas. Uma mistura de aprovações e reprovações ou qualquer resultado instável indica instabilidade. Se todas as execuções reprovarem, o grupo fica reprovado.
- Apenas as versões atuais e os esforços compatíveis concorrem. O histórico pessoal conserva o resultado original de cada avaliação, mesmo com uma única execução.
- Nota e tokens representam médias por bateria aprovada. O tempo é a mediana dos tempos medianos por chamada de cada execução aprovada. A coluna de data mostra a medição mais recente. O custo médio de API é recalculado com as tarifas disponíveis no computador, usando os totais de entrada, saída e cache de cada bateria. Tarifas que variam conforme o tamanho de cada chamada podem produzir diferenças. Um traço indica valor desconhecido. O plano ChatGPT não recebe um preço em dólares.

## Arquivo

O formato 1 contém `schema` igual a `1` e a lista `runs`. Cada execução tem data `evaluated_utc` em UTC com milissegundos, usada junto com os campos de agrupamento para identificar repetições. Os tempos são expressos em milissegundos. Quantidades de entrada, saída ou total desconhecidas usam `-1`. Não edite o arquivo para simular novas execuções.

O limite por arquivo é de 8 MiB e 10.000 execuções. O leitor rejeita campos extras, combinações inválidas e formatos desconhecidos. O arquivo distribuído pode ser validado pela suíte `TEvaluationCatalogTests`. A suíte `TEvaluationSummaryTests` verifica o agrupamento e as regras de qualificação.
