# iBiblia 1.1.0 — portable Windows x64 package

## English

For Windows 10/11 x64. Extract the complete ZIP into a writable folder and run `iBiblia.exe`. Keep the supplied executable, DLLs, `cacert.pem`, model catalog, languages, notices and licenses together. No installer is required.

Before updating, save and close iBiblia, back up the closed `.bib` project and keep the previous application folder. Extract this package into a new folder. Copy your old `iBiblia.ini` if you want to retain local preferences. If you customized model suggestions or prices, merge those changes into `iBiblia.overrides.json` using `docs/models-dev.md`. The two older files are read only when the new one is absent. Open a project copy and check representative verses/exports before continuing. New saved metadata and credential migrations may not be understood by older versions.

Projects remain `.bib` files. Global AI defaults are local to the Windows user. API secrets use Windows Credential Manager and do not travel with project copies. AI is optional and experimental. Running an AI task requires internet access and a provider key or supported account. It sends relevant texts, instructions and examples to the selected provider. Review results and check any applicable charges.

Keep `iBiblia.evaluations.json` next to the executable. You can review the bundled association evaluations offline, separately from your personal results. See `docs/association-catalog.md` for import and export instructions.

- Manual: https://github.com/rubiot/ibiblia/wiki/User-manual-(English)
- Installation/update: https://github.com/rubiot/ibiblia/wiki/Installation-and-updating-(English)
- Releases/support: https://github.com/rubiot/ibiblia/releases and https://github.com/rubiot/ibiblia/issues

The accompanying `release-manifest.json` identifies the source commit and package contents. Compare the ZIP with the SHA-256 file published on the release page. Third-party details are in `THIRD-PARTY-NOTICES.txt` and `licenses/`.

## Português

Para Windows 10/11 x64. Extraia o ZIP inteiro para uma pasta em que possa gravar e execute `iBiblia.exe`. Mantenha executável, DLLs, `cacert.pem`, catálogo de modelos, idiomas, avisos e licenças juntos. Não é necessário instalador.

Antes de atualizar, salve e feche o iBiblia, faça backup do projeto `.bib` fechado e mantenha a pasta da versão anterior. Extraia este pacote para uma pasta nova. Copie seu antigo `iBiblia.ini` para manter preferências. Se você personalizou sugestões ou preços, incorpore as alterações em `iBiblia.overrides.json` conforme `docs/models-dev.md`. Os dois arquivos antigos só são lidos quando o novo está ausente. Abra uma cópia do projeto e confira versículos e exportações antes de prosseguir. Metadados novos e migrações de credenciais podem não ser entendidos por versões antigas.

Projetos continuam sendo arquivos `.bib`. Os padrões globais de IA são locais ao usuário do Windows. As chaves ficam no Gerenciador de Credenciais e não acompanham cópias do projeto. A IA é opcional e experimental. Executar uma tarefa de IA exige internet e uma chave de provedor ou conta compatível. A tarefa envia textos, instruções e exemplos pertinentes ao provedor escolhido. Revise os resultados e confira se há cobrança pelo uso.

Mantenha `iBiblia.evaluations.json` junto ao executável. Você pode consultar as avaliações de associação do pacote sem internet, separadamente dos resultados pessoais. Veja como importar e exportar em `docs/association-catalog.md`.

- Manual: https://github.com/rubiot/ibiblia/wiki/Manual-de-utiliza%C3%A7%C3%A3o-(Portugu%C3%AAs)
- Instalação/atualização: https://github.com/rubiot/ibiblia/wiki/Instala%C3%A7%C3%A3o-e-atualiza%C3%A7%C3%A3o-(Portugu%C3%AAs)
- Versões/ajuda: https://github.com/rubiot/ibiblia/releases e https://github.com/rubiot/ibiblia/issues

O arquivo `release-manifest.json` identifica o commit de origem e o conteúdo do pacote. Compare o ZIP com o SHA-256 publicado na página da versão. Informações de terceiros estão em `THIRD-PARTY-NOTICES.txt` e `licenses/`.
