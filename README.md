# iBiblia

[Português](#português) · [English](#english)

## Português

**Versão de teste para Windows** · Quem tem uma conta elegível também pode usar o plano ChatGPT para associar, traduzir e avaliar modelos. Consulte o [guia do plano ChatGPT](docs/chatgpt-plan.md#português) para entrar, comparar modelos e retomar lotes.

O iBiblia prepara módulos bíblicos anotados para o [theWord](https://www.theword.net/). Associe sintagmas do texto origem aos do texto destino para transferir números de Strong e morfologia, produzir interlineares e gerar concordâncias. Projetos de tradução permitem começar com o destino vazio e escrevê-lo no próprio aplicativo.

A versão **1.1.0 para Windows 10/11 x64** inclui editor visual de versículos e notas, memória de tradução com ocorrências, revisão por estados, Salvar como, integração com theWord 7 e fluxos opcionais de tradução/associação por IA. A IA é **experimental**; exige internet e uma chave de API própria de um provedor suportado.

- [Baixar a versão publicada](https://github.com/rubiot/ibiblia/releases)
- [Instalação e atualização](https://github.com/rubiot/ibiblia/wiki/Instala%C3%A7%C3%A3o-e-atualiza%C3%A7%C3%A3o-(Portugu%C3%AAs))
- [Manual de utilização](https://github.com/rubiot/ibiblia/wiki/Manual-de-utiliza%C3%A7%C3%A3o-(Portugu%C3%AAs))
- [Novidades da versão 1.1.0 (English)](docs/releases/1.1.0.md)

Extraia o ZIP inteiro para uma pasta em que seu usuário possa gravar e execute `iBiblia.exe`. Mantenha todos os arquivos fornecidos juntos. Antes de atualizar, salve e feche o projeto, preserve um backup do `.bib` e instale a nova versão em outra pasta. O pacote contém [instruções portáteis](docs/README-portable.md). Projetos e preferências pessoais não fazem parte do pacote.

## English

**Windows test build** · Eligible accounts can also use a ChatGPT plan for association, translation and model comparisons. See the [ChatGPT plan guide](docs/chatgpt-plan.md#english) for sign-in, model evaluation and batch recovery.

iBiblia prepares annotated Bible modules for [theWord](https://www.theword.net/). Associate source and destination Syntagms to transfer Strong's numbers and morphology, produce interlinears and generate concordances. Translation projects let you start with an empty destination and write it inside the application.

**Version 1.1.0 for Windows 10/11 x64** adds visual verse/note editing, translation-memory occurrences, status review, Save As, theWord 7 integration and optional AI translation/Association workflows. AI is **experimental** and requires internet access and your own supported-provider API key.

- [Download the published release](https://github.com/rubiot/ibiblia/releases)
- [Installation and updating](https://github.com/rubiot/ibiblia/wiki/Installation-and-updating-(English))
- [User manual](https://github.com/rubiot/ibiblia/wiki/User-manual-(English))
- [What's new in 1.1.0](docs/releases/1.1.0.md) · [Changelog](CHANGELOG.md)

Extract the complete ZIP into a folder your user can write to and run `iBiblia.exe`. Keep all supplied files together. Before updating, save and close your project, preserve a `.bib` backup and extract the new version into another folder. The package includes [portable instructions](docs/README-portable.md). Personal projects and settings are not included.

## Formats and model catalog

Use **Tools → AI configuration…** to review association recommendations. The [evaluation catalog](docs/association-catalog.md) stores synthetic benchmark measurements separately from model metadata. Maintainers can [repeat and validate the measurements](tools/catalog/README.md) without opening a Bible project.

Bible imports use unlocked theWord `.ont`, `.nt` and `.ot` files, preferably UTF-8. Encrypted modules are unsupported. Dictionary imports require unencrypted, uncompressed `.dct.twm` modules with RTF content. Projects remain `.bib` files. See the manuals for scope, import rules and export options.

For providers that use API keys, select a provider in LLM Options, use **Get API key** to open its key portal and choose a model. The dialog retrieves the account's model list in the background and caches it for 24 hours. **Refresh models** requests a new list. You can also type a model ID. **Test** sends a short generation request using the settings on the current tab.

Machine defaults support OpenAI, DeepSeek, Google Gemini and custom OpenAI-compatible endpoints. When adding a custom provider, choose Chat Completions or Responses and enter the API base URL including any version path. Remote endpoints require HTTPS. A local server can use HTTP and can operate without a key. Projects and individual flows can override the machine defaults.

The bundled Models.dev catalogs provide model capabilities and pricing. Use the optional `iBiblia.overrides.json` next to the executable for local suggestions, corrections and missing rates. This example adds a suggested model with structured JSON enabled and illustrative fallback rates in USD per million tokens.

```json
{
  "schema": 1,
  "providers": {
    "OpenAI": {
      "example-model": {
        "suggest": true,
        "supports_struct_output": true,
        "pricing": {"input": 1, "output": 3}
      }
    }
  }
}
```

Only `suggest: true` adds a local suggestion. The provider determines actual account access. If the overrides file is absent, iBiblia can read the old `iBiblia.models.json` and `iBiblia.pricing.json` files. An existing overrides file takes precedence as a whole. Preserve custom entries when upgrading. Keep API keys in the application settings. See [model settings](docs/models-dev.md) for details.

## Development and support

This is a Lazarus/Free Pascal desktop application. [Release preparation](docs/releasing.md) describes the clean-source build, dependency lock, tests, portable packaging and publication checks. Repository agent guidance is in [AGENTS.md](AGENTS.md); domain terminology is in [CONTEXT.md](CONTEXT.md).

Report reproducible problems through [GitHub Issues](https://github.com/rubiot/ibiblia/issues), including version, steps and a small non-private example. Omit API keys. The portable package includes third-party notices and licenses for its bundled components.
